open! Core
open Quadrille_table
open Quadrille_table_server

let offline_scryfall ~data_dir =
  let open Async in
  let cache_dir = Filename.concat data_dir "scryfall_cache" in
  let custom_resolver names =
    let resolved =
      List.fold names ~init:String.Map.empty ~f:(fun acc name ->
        let key = String.lowercase (String.strip name) in
        let card =
          Card_ref.simple
            ~scryfall_id:("mock-" ^ key)
            ~image_uri:("https://cards.scryfall.io/normal/" ^ key ^ ".jpg")
            name
        in
        Map.set acc ~key ~data:card)
    in
    return (resolved, [])
  in
  Scryfall.create ~cache_dir ~custom_resolver ()
;;

let sample_presets () : Bot_decks.Preset.t list =
  Bot_decks.load_presets ()
  |> List.filter ~f:(fun p ->
    match p.kind with
    | `Pod_deck _ -> true
    | `Text_deck _ -> false)
;;

let importable_preset () = List.hd_exn (sample_presets ())

let deterministic_seed_generator ?(start = 4242) () =
  let next = ref start in
  fun () ->
    let s = !next in
    incr next;
    s
;;

let apply_current session ~seat action =
  let state =
    Rules_session.project_rules_state session ~viewer:(Seat seat) ~seats_readiness:[]
  in
  let decision_id = Option.value state.decision_id ~default:(-1) in
  Rules_session.apply_human_action session ~seat ~decision_id action
;;

type test_client =
  { send : Protocol.Client_msg.t -> unit
  ; reader : Protocol.Server_msg.t Async.Pipe.Reader.t
  ; close : unit -> unit
  ; catalog : Card_ref.t Int.Table.t
  ; mutable latest_view : View.t option
  ; mutable latest_version : int
  ; mutable latest_rules : Protocol.Rules_state_view.t option
  ; mutable rules_synced : bool
  ; mutable last_ack_seq : int option
  ; mutable rules_updates : int
  ; mutable latest_bots : Protocol.Bot_seat_info.t list
  ; mutable log : Visible_log_entry.t list
  ; mutable errors : (int option * string) list
  ; mutable welcome : (Viewer.t * string option * int) option
  }

let hydrate_view (c : test_client) (v : View.t) : View.t =
  let resolve_card card_id card =
    match card with
    | Some _ as hit -> hit
    | None -> Option.bind card_id ~f:(Hashtbl.find c.catalog)
  in
  let hydrate_obj (o : View.Visible_object.t) : View.Visible_object.t =
    { o with card_id = None; card = resolve_card o.card_id o.card }
  in
  let hydrate_stack (s : View.Visible_stack_item.t) : View.Visible_stack_item.t =
    { s with card_id = None; card = resolve_card s.card_id s.card }
  in
  let hydrate_player (p : View.Player_view.t) : View.Player_view.t =
    { p with
      hand = List.map p.hand ~f:hydrate_obj
    ; battlefield = List.map p.battlefield ~f:hydrate_obj
    ; graveyard = List.map p.graveyard ~f:hydrate_obj
    ; exile = List.map p.exile ~f:hydrate_obj
    ; command = List.map p.command ~f:hydrate_obj
    }
  in
  { v with
    players = List.map v.players ~f:hydrate_player
  ; stack = List.map v.stack ~f:hydrate_stack
  }
;;

let decision_id (client : test_client) =
  Option.value_exn (Option.value_exn client.latest_rules).decision_id
;;

let connect_client (mgr : Room.Manager.t) : test_client =
  let open Async in
  let c2s_r, c2s_w = Pipe.create () in
  let s2c_r, s2c_w = Pipe.create () in
  let decoded_r, decoded_w = Pipe.create () in
  don't_wait_for (Room.Manager.handle_connection mgr ~reader:c2s_r ~writer:s2c_w);
  don't_wait_for
    (let%map () =
       Pipe.iter s2c_r ~f:(fun raw ->
         let msg = Protocol.decode_server_msg raw |> Or_error.ok_exn in
         if not (Pipe.is_closed decoded_w) then Pipe.write_without_pushback decoded_w msg;
         return ())
     in
     Pipe.close decoded_w);
  let send msg =
    if not (Pipe.is_closed c2s_w)
    then Pipe.write_without_pushback c2s_w (Protocol.encode_client_msg msg)
  in
  let close () =
    Pipe.close c2s_w;
    Pipe.close_read s2c_r;
    Pipe.close_read decoded_r
  in
  { send
  ; reader = decoded_r
  ; close
  ; catalog = Int.Table.create ()
  ; latest_view = None
  ; latest_version = 0
  ; latest_rules = None
  ; rules_synced = true
  ; last_ack_seq = None
  ; rules_updates = 0
  ; latest_bots = []
  ; log = []
  ; errors = []
  ; welcome = None
  }
;;

let apply_server_msg (c : test_client) (msg : Protocol.Server_msg.t) =
  match msg with
  | Protocol.Server_msg.Welcome { viewer; token; max_seats; _ } ->
    c.welcome <- Some (viewer, token, max_seats)
  | Protocol.Server_msg.View
      { version; ack_seq; catalog_reset; card_catalog; log_reset; view; log; _ } ->
    if catalog_reset then Hashtbl.clear c.catalog;
    List.iter card_catalog ~f:(fun (e : Card_catalog_entry.t) ->
      Hashtbl.set c.catalog ~key:e.card_id ~data:e.card);
    if log_reset then c.log <- log else c.log <- c.log @ log;
    c.latest_view <- Some view;
    c.latest_version <- version;
    Option.iter ack_seq ~f:(fun s ->
      c.last_ack_seq
      <- Some
           (match c.last_ack_seq with
            | None -> s
            | Some prev -> Int.max prev s));
    (match c.latest_rules with
     | Some rs when Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
       -> c.rules_synced <- false
     | _ -> ())
  | Protocol.Server_msg.Rules_state rs ->
    c.latest_rules <- Some rs;
    c.rules_synced <- true;
    c.rules_updates <- c.rules_updates + 1
  | Protocol.Server_msg.Bots { bots; _ } -> c.latest_bots <- bots
  | Protocol.Server_msg.Error { seq; message } -> c.errors <- c.errors @ [ seq, message ]
  | Protocol.Server_msg.Import_result _
  | Protocol.Server_msg.Compile_missing_progress _
  | Protocol.Server_msg.Compile_missing_result _
  | Protocol.Server_msg.Engine_upgrade_result _
  | Protocol.Server_msg.Payment_preview _
  | Protocol.Server_msg.Pong _ -> ()
  | Protocol.Server_msg.Manual_chat_delta _ -> failwith "Expected a full View"
  | Protocol.Server_msg.Log { entries } -> c.log <- c.log @ entries
;;

let wait_until
  ?(timeout_sec = 5.0)
  ?(label = "")
  ?(require_synced = true)
  (c : test_client)
  ~f
  =
  let open Async in
  let rec loop () =
    if ((not require_synced) || c.rules_synced) && f c
    then return ()
    else (
      match%bind
        Clock_ns.with_timeout (Time_ns.Span.of_sec timeout_sec) (Pipe.read c.reader)
      with
      | `Timeout ->
        failwithf
          "Timed out waiting for server state (%s) [rules_synced=%b errors=%s]"
          label
          c.rules_synced
          (Sexp.to_string ([%sexp_of: (int option * string) list] c.errors))
          ()
      | `Result `Eof -> failwithf "Server closed connection unexpectedly (%s)" label ()
      | `Result (`Ok msg) ->
        apply_server_msg c msg;
        loop ())
  in
  loop ()
;;

let pass_until_turn (c : test_client) ~target_turn ~start_seq =
  let open Async in
  let seq = ref start_seq in
  let send_action action =
    let s = !seq in
    incr seq;
    c.send (Protocol.Client_msg.Rules_action { seq = s; decision_id = decision_id c; action });
    s
  in
  let rec loop () =
    let%bind () =
      wait_until ~label:"await_prompt_or_target" c ~f:(fun c ->
        match c.latest_view, c.latest_rules with
        | Some v, Some rs ->
          (v.turn_number >= target_turn && Option.is_some rs.pending_prompt)
          || Option.is_some rs.pending_prompt
          || not
               (Protocol.Rules_game_phase.equal rs.phase Protocol.Rules_game_phase.Active)
        | _ -> false)
    in
    let v = Option.value_exn c.latest_view in
    let rs = Option.value_exn c.latest_rules in
    if v.turn_number >= target_turn
       || not (Protocol.Rules_game_phase.equal rs.phase Protocol.Rules_game_phase.Active)
    then return !seq
    else (
      let action =
        match rs.pending_prompt with
        | Some (Protocol.Rules_prompt.Declare_attackers _) ->
          Protocol.Rules_action.Declare_attackers { assignments = [] }
        | Some (Protocol.Rules_prompt.Declare_blockers _) ->
          Protocol.Rules_action.Declare_blockers { assignments = [] }
        | Some (Protocol.Rules_prompt.Choose_options { min_choices; _ }) ->
          Protocol.Rules_action.Choose_option_indices
            { indices = List.init min_choices ~f:Fn.id }
        | Some (Protocol.Rules_prompt.Opening_hand { stage; bottom_count; _ }) ->
          let indices =
            match stage with
            | Decide -> [ 0 ]
            | Bottom -> List.init bottom_count ~f:Fn.id
          in
          Protocol.Rules_action.Choose_option_indices { indices }
        | Some (Protocol.Rules_prompt.Priority _) | None ->
          Protocol.Rules_action.Pass
            { standing_yield = Some Protocol.Rules_standing_yield.Until_my_turn }
      in
      let sent_seq = send_action action in
      let%bind () =
        wait_until ~label:"action_acked" c ~f:(fun c ->
          match c.last_ack_seq with
          | Some ack -> ack >= sent_seq
          | None -> false)
      in
      loop ())
  in
  loop ()
;;

let keep_opening_hand_and_reach_priority (c : test_client) ~start_seq =
  let open Async in
  let seq = ref start_seq in
  let%bind () =
    wait_until ~label:"opening_prompt" c ~f:(fun c ->
      match c.latest_rules with
      | Some { phase = Protocol.Rules_game_phase.Active; pending_prompt = Some _; _ } ->
        true
      | _ -> false)
  in
  let%bind () =
    match (Option.value_exn c.latest_rules).pending_prompt with
    | Some (Protocol.Rules_prompt.Opening_hand { stage = Decide; _ }) ->
      let s = !seq in
      incr seq;
      c.send
        (Protocol.Client_msg.Rules_action
           { seq = s
           ; decision_id = decision_id c
           ; action = Protocol.Rules_action.Choose_option_indices { indices = [ 0 ] }
           });
      wait_until ~label:"post_keep_priority" c ~f:(fun c ->
        match c.latest_rules with
        | Some
            { phase = Protocol.Rules_game_phase.Active
            ; pending_prompt = Some (Protocol.Rules_prompt.Priority _)
            ; _
            } -> true
        | _ -> false)
    | _ -> return ()
  in
  return !seq
;;

let%expect_test "Active 4-player Rules-Enforced game survives two server restarts with \
                 live bots, exact state, chat, and manual pause state"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_restart_rules_" "" in
    let scryfall = offline_scryfall ~data_dir in
    let presets = sample_presets () in
    let p0_id = (List.hd_exn presets).id in
    (* Server #1: start a 4-player Rules-Enforced game with 3 AI bots *)
    let mgr1 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:9001 ())
        ()
    in
    let%bind ( human_token
             , pre_turn
             , pre_lives
             , pre_bf_total
             , pre_hand_cnt
             , pre_view
             , pre_log
             , pre_version )
      =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr1;
          Room.Manager.flush_all mgr1)
        (fun () ->
          let human = connect_client mgr1 in
          human.send
            (Protocol.Client_msg.Hello
               { room = "spark-273"
               ; name = "Aaron"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"join1" human ~f:(fun c -> Option.is_some c.welcome)
          in
          let token =
            match human.welcome with
            | Some (Viewer.Seat 0, Some tok, _) -> tok
            | _ -> failwith "expected seat 0 with token"
          in
          human.send
            (Protocol.Client_msg.Init_rules_mode
               { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
          let%bind () =
            wait_until ~label:"init_rules" human ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
              | None -> false)
          in
          human.send (Protocol.Client_msg.Load_preset_deck { seq = 2; preset_id = p0_id });
          let%bind () =
            wait_until ~label:"deck_loaded" human ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                List.exists rs.seats_readiness ~f:(fun r -> r.seat = 0 && r.deck_valid)
              | None -> false)
          in
          human.send
            (Protocol.Client_msg.Fill_bots_and_start_rules
               { seq = 3; engine = Protocol.Bot_engine.Heuristic });
          let%bind next_seq = keep_opening_hand_and_reach_priority human ~start_seq:4 in
          (* Send a chat message during the live game *)
          human.send
            (Protocol.Client_msg.Command
               { seq = next_seq
               ; command = Quadrille_table.Command.Chat { message = "good luck table" }
               });
          let%bind () =
            wait_until ~label:"chat_logged" human ~f:(fun c ->
              List.exists c.log ~f:(fun e ->
                String.is_substring e.text ~substring:"good luck table"))
          in
          (* Advance to turn >= 2 so all 3 bots take turns before restart *)
          let%bind _ = pass_until_turn human ~target_turn:2 ~start_seq:(next_seq + 1) in
          let v = Option.value_exn human.latest_view in
          let lives = List.map v.players ~f:(fun p -> p.seat, p.life) in
          let bf_total =
            List.sum (module Int) v.players ~f:(fun p -> List.length p.battlefield)
          in
          let hand_cnt = (List.nth_exn v.players 0).hand_count in
          let pre_view = hydrate_view human v in
          let pre_log = List.map human.log ~f:(fun e -> e.id, e.text) in
          let pre_version = human.latest_version in
          human.close ();
          return
            ( token
            , v.turn_number
            , lives
            , bf_total
            , hand_cnt
            , pre_view
            , pre_log
            , pre_version ))
    in
    (* Server #2: restart against same data_dir and auto-rejoin with saved token *)
    let mgr2 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:9999 ())
        ()
    in
    let%bind post_turn_after_resume =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr2;
          Room.Manager.flush_all mgr2)
        (fun () ->
          let human2 = connect_client mgr2 in
          human2.send
            (Protocol.Client_msg.Hello
               { room = "spark-273"
               ; name = "Aaron"
               ; token = Some human_token
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"rejoin_active_prompt" human2 ~f:(fun c ->
              match c.latest_rules, c.latest_view with
              | Some rs, Some _ ->
                Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
                && Protocol.Rules_game_phase.equal
                     rs.phase
                     Protocol.Rules_game_phase.Active
                && Option.is_some rs.pending_prompt
                && List.length c.latest_bots = 3
              | _ -> false)
          in
          let rs2 = Option.value_exn human2.latest_rules in
          let v2 = Option.value_exn human2.latest_view in
          let lives2 = List.map v2.players ~f:(fun p -> p.seat, p.life) in
          let bf_total2 =
            List.sum (module Int) v2.players ~f:(fun p -> List.length p.battlefield)
          in
          let hand_cnt2 = (List.nth_exn v2.players 0).hand_count in
          let chat_survived =
            List.exists human2.log ~f:(fun e ->
              String.is_substring e.text ~substring:"good luck table")
          in
          let all_bots_live_unpaused =
            List.length human2.latest_bots = 3
            && List.for_all human2.latest_bots ~f:(fun b -> not b.paused)
          in
          let post_log = List.map human2.log ~f:(fun e -> e.id, e.text) in
          let exact_view_eq = View.equal pre_view (hydrate_view human2 v2) in
          let exact_log_eq = [%equal: (int * string) list] pre_log post_log in
          let version_ok = human2.latest_version >= pre_version in
          printf
            "restart1: mode=%s phase=%s recovery=%b turn_eq=%b lives_eq=%b bf_eq=%b \
             hand_eq=%b view_eq=%b log_eq=%b ver_ok=%b chat=%b bots_live=%b\n"
            (Sexp.to_string (Protocol.Rules_mode.sexp_of_t rs2.mode))
            (Sexp.to_string (Protocol.Rules_game_phase.sexp_of_t rs2.phase))
            (Option.is_some rs2.recovery_notice)
            (Int.equal pre_turn v2.turn_number)
            ([%equal: (int * int) list] pre_lives lives2)
            (Int.equal pre_bf_total bf_total2)
            (Int.equal pre_hand_cnt hand_cnt2)
            exact_view_eq
            exact_log_eq
            version_ok
            chat_survived
            all_bots_live_unpaused;
          (* Pass priority after restart — bots MUST act and advance to a later turn! *)
          let%bind next_seq2 =
            pass_until_turn human2 ~target_turn:(pre_turn + 2) ~start_seq:1
          in
          let turn_after = (Option.value_exn human2.latest_view).turn_number in
          (* Manually pause bot at seat 2 before Restart #2 *)
          human2.send
            (Protocol.Client_msg.Control_bot
               { seq = next_seq2; seat = 2; action = Protocol.Bot_control_action.Pause });
          let%bind () =
            wait_until ~label:"bot2_paused" human2 ~f:(fun c ->
              List.exists c.latest_bots ~f:(fun b -> b.seat = 2 && b.paused))
          in
          human2.close ();
          return turn_after)
    in
    (* Server #3: second restart verifies manual pause persists AND re-recording works *)
    let mgr3 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:7777 ())
        ()
    in
    let%bind () =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr3;
          Room.Manager.flush_all mgr3)
        (fun () ->
          let human3 = connect_client mgr3 in
          human3.send
            (Protocol.Client_msg.Hello
               { room = "spark-273"
               ; name = "Aaron"
               ; token = Some human_token
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"rejoin_restart2" human3 ~f:(fun c ->
              match c.latest_rules, c.latest_view with
              | Some rs, Some v ->
                Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
                && v.turn_number = post_turn_after_resume
                && List.length c.latest_bots = 3
              | _ -> false)
          in
          let paused_seats =
            List.filter_map human3.latest_bots ~f:(fun b ->
              if b.paused then Some b.seat else None)
          in
          printf
            "restart2: advanced=%b turn_preserved=%b paused_seats=%s\n"
            (post_turn_after_resume > pre_turn)
            ((Option.value_exn human3.latest_view).turn_number = post_turn_after_resume)
            (Sexp.to_string ([%sexp_of: int list] paused_seats));
          human3.close ();
          return ())
    in
    return ());
  [%expect
    {|
    restart1: mode=Rules_enforced phase=Active recovery=false turn_eq=true lives_eq=true bf_eq=true hand_eq=true view_eq=true log_eq=true ver_ok=true chat=true bots_live=true
    restart2: advanced=true turn_preserved=true paused_seats=(2)
    |}]
;;

let%expect_test "Rules-Enforced Lobby state (mode, decks, lobby bots, human seats) \
                 survives restart and resists Init_rules_mode clobber"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_restart_lobby_" "" in
    let scryfall = offline_scryfall ~data_dir in
    let presets = sample_presets () in
    let p0 = List.nth_exn presets 0 in
    let p1 = List.nth_exn presets 1 in
    let mgr1 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:3100 ())
        ()
    in
    let%bind human_token =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr1;
          Room.Manager.flush_all mgr1)
        (fun () ->
          let c = connect_client mgr1 in
          c.send
            (Protocol.Client_msg.Hello
               { room = "lobby-room"
               ; name = "Alice"
               ; token = None
               ; max_seats = Some 3
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"join" c ~f:(fun c -> Option.is_some c.welcome)
          in
          let tok =
            match c.welcome with
            | Some (Viewer.Seat 0, Some t, _) -> t
            | _ -> failwith "expected seat 0"
          in
          c.send
            (Protocol.Client_msg.Init_rules_mode
               { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
          let%bind () =
            wait_until ~label:"rules_mode" c ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
              | None -> false)
          in
          c.send (Protocol.Client_msg.Load_preset_deck { seq = 2; preset_id = p0.id });
          let%bind () =
            wait_until ~label:"deck0" c ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                List.exists rs.seats_readiness ~f:(fun r -> r.seat = 0 && r.deck_valid)
              | None -> false)
          in
          c.send
            (Protocol.Client_msg.Add_bot
               { seq = 3
               ; name = Some "Zedruu Bot"
               ; persona = Protocol.Bot_persona.Politician
               ; engine = Protocol.Bot_engine.Heuristic
               ; deck = Protocol.Bot_deck_source.Preset { preset_id = p1.id }
               ; spark_host = None
               });
          let%bind () =
            wait_until ~label:"bot1" c ~f:(fun c ->
              match c.latest_rules with
              | Some rs -> rs.can_start && List.length rs.seats_readiness = 2
              | None -> false)
          in
          c.close ();
          return tok)
    in
    let mgr2 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:3200 ())
        ()
    in
    let%bind () =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr2;
          Room.Manager.flush_all mgr2)
        (fun () ->
          let c2 = connect_client mgr2 in
          c2.send
            (Protocol.Client_msg.Hello
               { room = "lobby-room"
               ; name = "Alice"
               ; token = Some human_token
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"rejoin_lobby" c2 ~f:(fun c ->
              Option.is_some c.latest_rules)
          in
          (* Attempting Init_rules_mode Manual must NOT clobber the restored
             Rules_enforced room *)
          c2.send
            (Protocol.Client_msg.Init_rules_mode
               { seq = 1; mode = Protocol.Rules_mode.Manual });
          let%bind () =
            wait_until ~label:"init_ack" c2 ~f:(fun c ->
              Option.equal Int.equal c.last_ack_seq (Some 1))
          in
          let rs = Option.value_exn c2.latest_rules in
          let bot_flags =
            List.map rs.seats_readiness ~f:(fun r -> r.seat, r.is_bot, r.deck_valid)
          in
          printf
            "lobby_restored: mode=%s phase=%s can_start=%b seats=%s recovery=%b\n"
            (Sexp.to_string (Protocol.Rules_mode.sexp_of_t rs.mode))
            (Sexp.to_string (Protocol.Rules_game_phase.sexp_of_t rs.phase))
            rs.can_start
            (Sexp.to_string ([%sexp_of: (int * bool * bool) list] bot_flags))
            (Option.is_some rs.recovery_notice);
          (* Starting the game directly from the restored lobby must succeed *)
          c2.send (Protocol.Client_msg.Start_rules_game { seq = 2; seed = Some 55 });
          let%bind _ = keep_opening_hand_and_reach_priority c2 ~start_seq:3 in
          printf
            "started_from_restored_lobby: active=%b bots=%d\n"
            (Protocol.Rules_game_phase.equal
               (Option.value_exn c2.latest_rules).phase
               Protocol.Rules_game_phase.Active)
            (List.length c2.latest_bots);
          c2.close ();
          return ())
    in
    return ());
  [%expect
    {|
    lobby_restored: mode=Rules_enforced phase=Lobby can_start=true seats=((0 false true)(1 true true)) recovery=false
    started_from_restored_lobby: active=true bots=1
    |}]
;;

let%test_unit "Restart restores concurrent bottom choices and respects paused opening \
               bots"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let room_code = "opening-restart" in
    (* This recorded game uses approximate cards. Admission checks for new games
       must never prevent replaying it or resuming a pending choice. *)
    assert (
      List.exists Quadrille_rules.Sample_decks.default_pod ~f:(fun (_, deck) ->
        not (List.is_empty (Quadrille_rules.Deck_support.unsupported_names deck))));
    let seats =
      List.mapi Quadrille_rules.Sample_decks.default_pod ~f:(fun seat (_, deck) ->
        let bot =
          Option.some_if
            (seat >= 2)
            { Rules_session.Bot_spec.persona = Archenemy
            ; engine = Heuristic
            ; sparky_config = Bot_seat.Sparky_config.default ()
            }
        in
        { Rules_session.Seat_setup.seat
        ; name = sprintf "Seat_%d" seat
        ; deck =
            { Rules_deck.deck
            ; card_art = String.Map.empty
            ; commander_name = deck.commander.name
            ; deck_name = deck.name
            }
        ; bot
        })
    in
    let on_update ~new_logs:_ = () in
    let on_bots_changed () = () in
    let%bind session =
      Rules_session.create ~room_code ~seed:777 ~seats ~on_update ~on_bots_changed ()
      >>| Result.ok_or_failwith
    in
    let state session seat =
      Rules_session.project_rules_state
        ~viewer:(Viewer.Seat seat)
        ~seats_readiness:[]
        session
    in
    let kept session seat =
      let status = (state session 0).mulligan_status in
      (List.find_exn status ~f:(fun s -> s.seat = seat)).kept
    in
    let choose session seat indices =
      apply_current session ~seat (Choose_option_indices { indices })
      |> Result.ok_or_failwith
    in
    let restart session =
      let persisted =
        Rules_session.export_persisted_state session
        |> Rules_session.Persisted_state.yojson_of_t
        |> Rules_session.Persisted_state.t_of_yojson
      in
      Rules_session.close session;
      let%bind restored =
        Rules_session.restore
          ~room_code
          ~persisted
          ~start_bots_auto_paused:false
          ~on_update
          ~on_bots_changed
          ()
        >>| Result.ok_or_failwith
      in
      let%map () = Rules_session.advance_until_human_or_done restored in
      restored
    in
    Rules_session.pause_bot session 2 |> Result.ok_or_failwith;
    let%bind () = Rules_session.advance_until_human_or_done session in
    choose session 0 [ 1 ];
    choose session 1 [ 1 ];
    let%bind paused = restart session in
    assert (not (kept paused 2) && not (kept paused 3));
    assert (Option.is_none (state paused 0).pending_prompt);
    [%test_eq: int option] (Some 2) (state paused 0).awaiting_seat;
    Rules_session.resume_bot paused 2 |> Result.ok_or_failwith;
    let%bind () = Rules_session.advance_until_human_or_done paused in
    choose paused 0 [ 1 ];
    choose paused 1 [ 1 ];
    let%bind () = Rules_session.advance_until_human_or_done paused in
    let before = List.map [ 0; 1 ] ~f:(state paused) in
    List.iter before ~f:(fun rs ->
      match rs.pending_prompt with
      | Some (Opening_hand { stage = Bottom; bottom_count = 1; _ }) -> ()
      | _ -> failwith "Expected a private bottom choice");
    let%bind restored = restart paused in
    assert (
      List.equal
        Protocol.Rules_state_view.equal
        before
        (List.map [ 0; 1 ] ~f:(state restored)));
    choose restored 1 [ 6 ];
    assert (Option.is_none (state restored 1).pending_prompt);
    assert (
      Option.equal
        Protocol.Rules_prompt.equal
        (state restored 0).pending_prompt
        (List.hd_exn before).pending_prompt);
    let%bind restored = restart restored in
    assert (Option.is_none (state restored 1).pending_prompt);
    choose restored 0 [ 4 ];
    let%bind () = Rules_session.advance_until_human_or_done restored in
    choose restored 0 [ 1 ];
    choose restored 1 [ 0 ];
    let%bind () = Rules_session.advance_until_human_or_done restored in
    (match (state restored 0).pending_prompt with
     | Some (Opening_hand { stage = Bottom; bottom_count = 2; _ }) -> ()
     | _ -> failwith "Expected two cards to bottom after the third mulligan");
    Rules_session.set_hold_priority restored ~seat:0 true |> Result.ok_or_failwith;
    choose restored 0 [ 4; 1 ];
    choose restored 0 [ 0 ];
    let%bind () = Rules_session.advance_until_human_or_done restored in
    assert (List.is_empty (state restored 0).mulligan_status);
    let journal = Rules_session.export_replay_journal restored in
    let report =
      Rules_session.verify_replay_journal ~check_invariants:true journal
      |> Result.ok_or_failwith
    in
    assert (String.equal journal.final_event_digest report.digest);
    Rules_session.close restored;
    return ())
;;

let%expect_test "Finished Rules_session persists and restores cleanly with identical \
                 replay journal digest"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let presets = sample_presets () in
    let seats =
      List.take presets 2
      |> List.mapi ~f:(fun seat (p : Bot_decks.Preset.t) ->
        let deck =
          match p.kind with
          | `Pod_deck d ->
            { Rules_deck.deck = d
            ; card_art = String.Map.empty
            ; commander_name = d.commander.name
            ; deck_name = d.name
            }
          | `Text_deck _ -> failwith "expected pod deck"
        in
        { Rules_session.Seat_setup.seat
        ; name = sprintf "Bot_%d" seat
        ; deck
        ; bot =
            Some
              { Rules_session.Bot_spec.persona = Protocol.Bot_persona.Archenemy
              ; engine = Protocol.Bot_engine.Heuristic
              ; sparky_config = Bot_seat.Sparky_config.default ()
              }
        })
    in
    let%bind session1 =
      Rules_session.create
        ~room_code:"finished-test"
        ~seed:777
        ~max_turns:1
        ~bot_think_delay:Time_ns.Span.zero
        ~seats
        ~on_update:(fun ~new_logs:_ -> ())
        ~on_bots_changed:(fun () -> ())
        ()
      >>| Result.ok_or_failwith
    in
    let%bind () = Rules_session.advance_until_human_or_done session1 in
    let journal1 = Rules_session.export_replay_journal session1 in
    let persisted = Rules_session.export_persisted_state session1 in
    let roundtrip_persisted =
      Rules_session.Persisted_state.yojson_of_t persisted
      |> Yojson.Safe.to_string
      |> Yojson.Safe.from_string
      |> Rules_session.Persisted_state.t_of_yojson
    in
    let%bind session2 =
      Rules_session.restore
        ~room_code:"finished-test"
        ~bot_think_delay:Time_ns.Span.zero
        ~persisted:roundtrip_persisted
        ~on_update:(fun ~new_logs:_ -> ())
        ~on_bots_changed:(fun () -> ())
        ()
      >>| Result.ok_or_failwith
    in
    let journal2 = Rules_session.export_replay_journal session2 in
    let verified =
      Rules_session.verify_replay_journal ~check_invariants:true journal2 |> Result.is_ok
    in
    let is_finished phase =
      match phase with
      | Protocol.Rules_game_phase.Finished _ -> true
      | Lobby | Active -> false
    in
    printf
      "finished1=%b finished2=%b phase_eq=%b digest_eq=%b verified=%b\n"
      (is_finished (Rules_session.phase session1))
      (is_finished (Rules_session.phase session2))
      (Protocol.Rules_game_phase.equal
         (Rules_session.phase session1)
         (Rules_session.phase session2))
      (String.equal journal1.final_event_digest journal2.final_event_digest)
      verified;
    Rules_session.close session1;
    Rules_session.close session2;
    return ());
  [%expect
    {|
    finished1=true finished2=true phase_eq=true digest_eq=true verified=true
    |}]
;;

let%test_unit "Spectators keep independent card IDs across Undo and rejoin" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let data_dir = Filename_unix.temp_dir "quadrille_spectators_" "" in
    let manager =
      Room.Manager.create
        ~data_dir
        ~scryfall:(offline_scryfall ~data_dir)
        ~presets:[]
        ~seed_generator:(deterministic_seed_generator ())
        ()
    in
    let actor = connect_client manager in
    let early = connect_client manager in
    let peer = connect_client manager in
    let late = connect_client manager in
    let join client ~as_spectator =
      let previous = client.rules_updates in
      client.send
        (Protocol.Client_msg.Hello
           { room = "spectators"
           ; name = "Alice"
           ; token = None
           ; max_seats = Some 2
           ; as_spectator = Some as_spectator
           });
      wait_until client ~f:(fun c -> c.rules_updates > previous)
    in
    let token name =
      Quadrille_table.Command.Create_token
        { card = Card_ref.token ~name (); count = 1; position = None }
    in
    let step seq command ?(existing = []) ?newcomer battlefield =
      let version = actor.latest_version + 1 in
      actor.send (Protocol.Client_msg.Command { seq; command });
      let%bind () = wait_until actor ~f:(fun c -> c.latest_version >= version) in
      [%test_eq: int option] actor.last_ack_seq (Some seq);
      let check client delta =
        let%map response =
          Clock_ns.with_timeout (Time_ns.Span.of_sec 5.) (Pipe.read client.reader)
        in
        match response with
        | `Result
            (`Ok
              (Protocol.Server_msg.View
                 { ack_seq = None
                 ; catalog_reset = false
                 ; log_reset = false
                 ; view
                 ; card_catalog
                 ; events
                 ; version = received
                 ; _
                 } as msg)) ->
          [%test_eq: int] received version;
          [%test_eq: Viewer.t] view.viewer Spectator;
          assert (
            not
              (String.is_substring (Protocol.encode_server_msg msg) ~substring:"Private"));
          assert (Option.is_none view.library_view);
          [%test_eq: Table_event.t list]
            events
            (List.map events ~f:(fun e -> Table_event.for_viewer e Spectator));
          [%test_eq: (int * string) list]
            (List.map card_catalog ~f:(fun e -> e.card_id, e.card.name))
            delta;
          apply_server_msg client msg;
          let player = List.hd_exn (hydrate_view client view).players in
          assert (List.is_empty player.hand && player.hand_count = 7);
          [%test_eq: string list]
            (List.map player.battlefield ~f:(fun obj -> (Option.value_exn obj.card).name))
            battlefield
        | _ -> failwithf "Missing or unexpected spectator update for command %d" seq ()
      in
      let%bind () = check early existing in
      let%bind () = check peer existing in
      match newcomer with
      | None -> return ()
      | Some delta -> check late delta
    in
    Monitor.protect
      ~finally:(fun () ->
        List.iter [ actor; early; peer; late ] ~f:(fun c -> c.close ());
        Room.Manager.flush_all manager)
      (fun () ->
        let%bind () = join actor ~as_spectator:false in
        let%bind () = join early ~as_spectator:true in
        let%bind () = join peer ~as_spectator:true in
        let private_deck =
          Quadrille_table.Command.Load_deck
            { commanders = []
            ; mainboard =
                List.init 10 ~f:(fun i -> Card_ref.simple (sprintf "Private %d" i))
            ; shuffle_and_draw_opening = true
            }
        in
        let%bind () = step 1 private_deck [] in
        let%bind () = step 2 Search_library [] in
        assert (Option.is_some (Option.value_exn actor.latest_view).library_view);
        let%bind () =
          step 3 (token "Temporary") ~existing:[ 1, "Temporary" ] [ "Temporary" ]
        in
        let%bind () = step 4 Undo [] in
        let%bind () = join late ~as_spectator:true in
        assert (Hashtbl.is_empty late.catalog);
        (* Same view and ID, but only the new spectator needs the catalog entry. *)
        let%bind () =
          step 5 (token "Temporary") ~newcomer:[ 1, "Temporary" ] [ "Temporary" ]
        in
        let%bind () = step 6 Undo ~newcomer:[] [] in
        let%bind () = join late ~as_spectator:true in
        assert (Hashtbl.is_empty late.catalog);
        let life = Quadrille_table.Command.Adjust_life { seat = 0; delta = -1 } in
        let%bind () =
          step
            7
            (token "Replacement")
            ~existing:[ 2, "Replacement" ]
            ~newcomer:[ 1, "Replacement" ]
            [ "Replacement" ]
        in
        (* The same empty delta now accompanies different card IDs. *)
        let%bind () = step 8 life ~newcomer:[] [ "Replacement" ] in
        (* Only the newcomer needs Temporary. Both catalogs then have the same size, but
           the two cards use opposite IDs. *)
        let both = [ "Replacement"; "Temporary" ] in
        let%bind () = step 9 (token "Temporary") ~newcomer:[ 2, "Temporary" ] both in
        step 10 life ~newcomer:[] both))
;;

let%expect_test "Manual Sandbox mode with AI bot respawns live Bot_seat loop on restart \
                 without resetting board"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_restart_manual_" "" in
    let scryfall = offline_scryfall ~data_dir in
    let presets = sample_presets () in
    let p0 = List.nth_exn presets 0 in
    let p1 = List.nth_exn presets 1 in
    let mgr1 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:5100 ())
        ()
    in
    let%bind human_token, pre_turn =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr1;
          Room.Manager.flush_all mgr1)
        (fun () ->
          let c = connect_client mgr1 in
          c.send
            (Protocol.Client_msg.Hello
               { room = "manual-pod"
               ; name = "Alice"
               ; token = None
               ; max_seats = Some 2
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"m_join" c ~f:(fun c -> Option.is_some c.welcome)
          in
          let tok =
            match c.welcome with
            | Some (Viewer.Seat 0, Some t, _) -> t
            | _ -> failwith "expected seat 0"
          in
          c.send (Protocol.Client_msg.Load_preset_deck { seq = 1; preset_id = p0.id });
          c.send
            (Protocol.Client_msg.Add_bot
               { seq = 2
               ; name = Some "Ghyrson"
               ; persona = Protocol.Bot_persona.Politician
               ; engine = Protocol.Bot_engine.Heuristic
               ; deck = Protocol.Bot_deck_source.Preset { preset_id = p1.id }
               ; spark_host = None
               });
          let%bind () =
            wait_until ~label:"m_bot_ready" c ~f:(fun c ->
              match c.latest_view with
              | Some v ->
                List.length c.latest_bots = 1
                && List.length v.players = 2
                && (List.nth_exn v.players 1).hand_count > 0
              | None -> false)
          in
          let v = Option.value_exn c.latest_view in
          c.close ();
          return (tok, v.turn_number))
    in
    let mgr2 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:5200 ())
        ()
    in
    let%bind () =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr2;
          Room.Manager.flush_all mgr2)
        (fun () ->
          let c2 = connect_client mgr2 in
          c2.send
            (Protocol.Client_msg.Hello
               { room = "manual-pod"
               ; name = "Alice"
               ; token = Some human_token
               ; max_seats = Some 2
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"m_rejoin" c2 ~f:(fun c ->
              Option.is_some c.latest_view
              && Option.is_some c.latest_rules
              && List.length c.latest_bots = 1)
          in
          let rs = Option.value_exn c2.latest_rules in
          let bot_info = List.hd_exn c2.latest_bots in
          let v_before = Option.value_exn c2.latest_view in
          (* Pass turn to the respawned Manual bot and verify it plays & passes back! *)
          c2.send
            (Protocol.Client_msg.Command
               { seq = 1
               ; command =
                   Quadrille_table.Command.Set_auto_pass
                     { mode = Auto_pass.Until_my_next_turn }
               });
          c2.send
            (Protocol.Client_msg.Command
               { seq = 2; command = Quadrille_table.Command.End_turn });
          let pass_seq = ref 3 in
          let%bind () =
            wait_until ~label:"m_bot_takes_turn" c2 ~f:(fun c ->
              match c.latest_view with
              | Some v ->
                if v.turn_number >= pre_turn + 2 && v.active_player = 0
                then true
                else (
                  if v.active_player <> 0 && Option.equal Int.equal v.priority (Some 0)
                  then (
                    let s = !pass_seq in
                    incr pass_seq;
                    c.send
                      (Protocol.Client_msg.Command
                         { seq = s; command = Quadrille_table.Command.Pass_priority }));
                  false)
              | None -> false)
          in
          let v_after = Option.value_exn c2.latest_view in
          printf
            "manual_restart: mode=%s recovery=%b players=%d bot_seat=%d bot_paused=%b \
             bot_acted=%b\n"
            (Sexp.to_string (Protocol.Rules_mode.sexp_of_t rs.mode))
            (Option.is_some rs.recovery_notice)
            (List.length v_before.players)
            bot_info.seat
            bot_info.paused
            (v_after.turn_number >= pre_turn + 2);
          c2.close ();
          return ())
    in
    return ());
  [%expect
    {|
    manual_restart: mode=Manual recovery=false players=2 bot_seat=1 bot_paused=false bot_acted=true
    |}]
;;

let%expect_test "Legacy v1 snapshot (spark-273 zombie bots) surfaces recovery notice and \
                 one-click Reset_to_rules_lobby restores Rules Lobby with human deck"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_legacy_v1_" "" in
    let rooms_dir = Filename.concat data_dir "rooms" in
    Core_unix.mkdir_p rooms_dir;
    let scryfall = offline_scryfall ~data_dir in
    let presets = sample_presets () in
    let p0_deck =
      match (importable_preset ()).kind with
      | `Pod_deck d -> d
      | `Text_deck _ -> failwith "expected pod deck"
    in
    let cmdr_ref = Bot_decks.oracle_card_to_card_ref p0_deck.commander in
    let main_refs = List.map p0_deck.mainboard ~f:Bot_decks.oracle_card_to_card_ref in
    (* Build a genuine History state with 1 human + 3 zombie bot seats *)
    let hist = History.create (State.create_empty ~seed:42) in
    let hist, _ = History.add_player hist ~name:"Aaron" |> Or_error.ok_exn in
    let hist, _ = History.add_player hist ~name:"Zedruu (Archenemy)" |> Or_error.ok_exn in
    let hist, _ =
      History.add_player hist ~name:"Ghyrson (Politician)" |> Or_error.ok_exn
    in
    let hist, _ = History.add_player hist ~name:"Golbez (Control)" |> Or_error.ok_exn in
    let hist, _ =
      History.apply
        hist
        ~actor:0
        (Quadrille_table.Command.Load_deck
           { commanders = [ cmdr_ref ]
           ; mainboard = main_refs
           ; shuffle_and_draw_opening = true
           })
      |> Or_error.ok_exn
    in
    (* Serialize strictly as a v1 legacy snapshot JSON (omitting rules_mode, human_seats,
       etc.) *)
    let legacy_json : Yojson.Safe.t =
      `Assoc
        [ "format_version", `Int 1
        ; "room_code", `String "spark-273"
        ; "max_seats", `Int 4
        ; ( "seat_tokens"
          , `List
              [ `List [ `Int 0; `String "tok-aaron" ]
              ; `List [ `Int 1; `String "tok-zedruu" ]
              ; `List [ `Int 2; `String "tok-ghyrson" ]
              ; `List [ `Int 3; `String "tok-golbez" ]
              ] )
        ; "state", State.yojson_of_t (History.state hist)
        ; "log", `List (List.map (History.full_log hist) ~f:Log_entry.yojson_of_t)
        ; "version", `Int (History.version hist)
        ; "next_log_id", `Int hist.next_log_id
        ; "last_event_seq", `Int 5
        ]
    in
    let snap_path = Filename.concat rooms_dir "spark-273.snapshot.json" in
    let%bind () = Writer.save snap_path ~contents:(Yojson.Safe.to_string legacy_json) in
    let mgr =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:6100 ())
        ()
    in
    let%bind () =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr;
          Room.Manager.flush_all mgr)
        (fun () ->
          let human = connect_client mgr in
          human.send
            (Protocol.Client_msg.Hello
               { room = "spark-273"
               ; name = "Aaron"
               ; token = Some "tok-aaron"
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"legacy_rejoin" human ~f:(fun c ->
              Option.is_some c.latest_rules && Option.is_some c.latest_view)
          in
          let rs1 = Option.value_exn human.latest_rules in
          let notice = Option.value_exn rs1.recovery_notice in
          printf
            "legacy: mode=%s bots=%d notice_kind=%s disconnected=%s can_reset=%b\n"
            (Sexp.to_string (Protocol.Rules_mode.sexp_of_t rs1.mode))
            (List.length human.latest_bots)
            (Sexp.to_string (Protocol.Room_recovery_kind.sexp_of_t notice.kind))
            (Sexp.to_string ([%sexp_of: int list] notice.disconnected_seats))
            notice.can_reset_to_rules_lobby;
          (* One-click Reset_to_rules_lobby clears zombie seats and recovers Seat 0's deck *)
          human.send (Protocol.Client_msg.Reset_to_rules_lobby { seq = 1 });
          let%bind () =
            wait_until ~label:"reset_lobby" human ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
                && Option.is_none rs.recovery_notice
              | None -> false)
          in
          let rs2 = Option.value_exn human.latest_rules in
          let seat0_valid =
            List.exists rs2.seats_readiness ~f:(fun r -> r.seat = 0 && r.deck_valid)
          in
          printf
            "after_reset: mode=%s phase=%s seats_ready=%d seat0_deck_recovered=%b\n"
            (Sexp.to_string (Protocol.Rules_mode.sexp_of_t rs2.mode))
            (Sexp.to_string (Protocol.Rules_game_phase.sexp_of_t rs2.phase))
            (List.length rs2.seats_readiness)
            seat0_valid;
          (* Now Fill_bots_and_start_rules must work cleanly! *)
          human.send
            (Protocol.Client_msg.Fill_bots_and_start_rules
               { seq = 2; engine = Protocol.Bot_engine.Heuristic });
          let%bind _ = keep_opening_hand_and_reach_priority human ~start_seq:3 in
          printf
            "recovered_game: active=%b live_bots=%d\n"
            (Protocol.Rules_game_phase.equal
               (Option.value_exn human.latest_rules).phase
               Protocol.Rules_game_phase.Active)
            (List.length human.latest_bots);
          human.close ();
          return ())
    in
    return ());
  [%expect
    {|
    legacy: mode=Manual bots=0 notice_kind=Legacy_disconnected_seats disconnected=(1 2 3) can_reset=true
    after_reset: mode=Rules_enforced phase=Lobby seats_ready=1 seat0_deck_recovered=true
    recovered_game: active=true live_bots=3
    |}]
;;

let%expect_test "Unreplayable Rules_session falls back to Rules Lobby with recovery \
                 notice instead of dropping to Manual Sandbox"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_corrupt_replay_" "" in
    let scryfall = offline_scryfall ~data_dir in
    let presets = sample_presets () in
    let p0_id = (List.hd_exn presets).id in
    let mgr1 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:8100 ())
        ()
    in
    let%bind human_token =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr1;
          Room.Manager.flush_all mgr1)
        (fun () ->
          let c = connect_client mgr1 in
          c.send
            (Protocol.Client_msg.Hello
               { room = "replay-fail"
               ; name = "Alice"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"join" c ~f:(fun c -> Option.is_some c.welcome)
          in
          let tok =
            match c.welcome with
            | Some (Viewer.Seat 0, Some t, _) -> t
            | _ -> failwith "expected seat 0"
          in
          c.send
            (Protocol.Client_msg.Init_rules_mode
               { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
          let%bind () =
            wait_until ~label:"mode" c ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
              | None -> false)
          in
          c.send (Protocol.Client_msg.Load_preset_deck { seq = 2; preset_id = p0_id });
          let%bind () =
            wait_until ~label:"deck" c ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                List.exists rs.seats_readiness ~f:(fun r -> r.seat = 0 && r.deck_valid)
              | None -> false)
          in
          c.send
            (Protocol.Client_msg.Fill_bots_and_start_rules
               { seq = 3; engine = Protocol.Bot_engine.Heuristic });
          let%bind _ = keep_opening_hand_and_reach_priority c ~start_seq:4 in
          c.close ();
          return tok)
    in
    (* Append a deliberately incompatible Rules_steps_appended event to events.jsonl *)
    let events_path =
      Filename.concat (Filename.concat data_dir "rooms") "replay-fail.events.jsonl"
    in
    let bad_event =
      {|{"seq":999999,"payload":["Rules_steps_appended",{"steps":[["Action_step",{"seat":["Seat_3"],"action":["Choose_legal_index",{"index":999,"mana_constraint":null}],"expected_ok":true}]]}]}|}
    in
    let%bind () =
      Writer.with_file ~append:true events_path ~f:(fun w ->
        Writer.write_line w bad_event;
        Writer.flushed w)
    in
    let mgr2 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:8200 ())
        ()
    in
    let%bind () =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr2;
          Room.Manager.flush_all mgr2)
        (fun () ->
          let c2 = connect_client mgr2 in
          c2.send
            (Protocol.Client_msg.Hello
               { room = "replay-fail"
               ; name = "Alice"
               ; token = Some human_token
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"fallback_lobby" c2 ~f:(fun c ->
              Option.is_some c.latest_rules)
          in
          let rs = Option.value_exn c2.latest_rules in
          let notice = Option.value_exn rs.recovery_notice in
          printf
            "fallback: mode=%s phase=%s can_start=%b seats=%d notice_kind=%s\n"
            (Sexp.to_string (Protocol.Rules_mode.sexp_of_t rs.mode))
            (Sexp.to_string (Protocol.Rules_game_phase.sexp_of_t rs.phase))
            rs.can_start
            (List.length rs.seats_readiness)
            (Sexp.to_string (Protocol.Room_recovery_kind.sexp_of_t notice.kind));
          (* Starting a fresh game from the recovered lobby works cleanly and clears
             notice *)
          c2.send (Protocol.Client_msg.Start_rules_game { seq = 1; seed = Some 123 });
          let%bind _ = keep_opening_hand_and_reach_priority c2 ~start_seq:2 in
          let rs_after = Option.value_exn c2.latest_rules in
          printf
            "restarted_clean: active=%b notice_cleared=%b\n"
            (Protocol.Rules_game_phase.equal
               rs_after.phase
               Protocol.Rules_game_phase.Active)
            (Option.is_none rs_after.recovery_notice);
          c2.close ();
          return ())
    in
    return ());
  [%expect
    {|
    fallback: mode=Rules_enforced phase=Lobby can_start=true seats=4 notice_kind=Rules_replay_failed
    restarted_clean: active=true notice_cleared=true
    |}]
;;

let%expect_test "H1 + M3: legacy room stays flagged legacy across snapshot compaction & \
                 restart; Reset_to_rules_lobby rejected without recovery notice"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_h1_m3_" "" in
    let rooms_dir = Filename.concat data_dir "rooms" in
    Core_unix.mkdir_p rooms_dir;
    let scryfall = offline_scryfall ~data_dir in
    let presets = sample_presets () in
    (* Write a legacy v1 snapshot with 2 seats *)
    let hist = History.create (State.create_empty ~seed:17) in
    let hist, _ = History.add_player hist ~name:"Aaron" |> Or_error.ok_exn in
    let hist, _ = History.add_player hist ~name:"Zedruu (Archenemy)" |> Or_error.ok_exn in
    let legacy_json : Yojson.Safe.t =
      `Assoc
        [ "format_version", `Int 1
        ; "room_code", `String "legacy-compact"
        ; "max_seats", `Int 4
        ; ( "seat_tokens"
          , `List [ `List [ `Int 0; `String "tok-0" ]; `List [ `Int 1; `String "tok-1" ] ]
          )
        ; "state", State.yojson_of_t (History.state hist)
        ; "log", `List (List.map (History.full_log hist) ~f:Log_entry.yojson_of_t)
        ; "version", `Int (History.version hist)
        ; "next_log_id", `Int hist.next_log_id
        ; "last_event_seq", `Int 2
        ]
    in
    let snap_path = Filename.concat rooms_dir "legacy-compact.snapshot.json" in
    let%bind () = Writer.save snap_path ~contents:(Yojson.Safe.to_string legacy_json) in
    (* Server #1 with tiny snapshot_interval=2: user plays 4 commands forcing compaction *)
    let mgr1 =
      Room.Manager.create
        ~snapshot_interval:2
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:1100 ())
        ()
    in
    let%bind () =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr1;
          Room.Manager.flush_all mgr1)
        (fun () ->
          let c = connect_client mgr1 in
          c.send
            (Protocol.Client_msg.Hello
               { room = "legacy-compact"
               ; name = "Aaron"
               ; token = Some "tok-0"
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"h1_join1" c ~f:(fun c -> Option.is_some c.latest_rules)
          in
          for seq = 1 to 4 do
            c.send
              (Protocol.Client_msg.Command
                 { seq
                 ; command = Quadrille_table.Command.Adjust_life { seat = 0; delta = -1 }
                 })
          done;
          let%bind () =
            wait_until ~label:"h1_cmds" c ~f:(fun c ->
              Option.equal Int.equal c.last_ack_seq (Some 4))
          in
          c.close ();
          return ())
    in
    (* Server #2: reload after forced v2 compaction — must STILL surface legacy notice! *)
    let mgr2 =
      Room.Manager.create
        ~snapshot_interval:2
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:1200 ())
        ()
    in
    let%bind () =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr2;
          Room.Manager.flush_all mgr2)
        (fun () ->
          let c2 = connect_client mgr2 in
          c2.send
            (Protocol.Client_msg.Hello
               { room = "legacy-compact"
               ; name = "Aaron"
               ; token = Some "tok-0"
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"h1_join2" c2 ~f:(fun c -> Option.is_some c.latest_rules)
          in
          let rs2 = Option.value_exn c2.latest_rules in
          let notice_kind =
            Option.map rs2.recovery_notice ~f:(fun n ->
              Sexp.to_string (Protocol.Room_recovery_kind.sexp_of_t n.kind))
            |> Option.value ~default:"None"
          in
          (* Also test M3: in a normal healthy room, Reset_to_rules_lobby must be rejected *)
          let c_healthy = connect_client mgr2 in
          c_healthy.send
            (Protocol.Client_msg.Hello
               { room = "healthy-room"
               ; name = "Bob"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"m3_healthy_join" c_healthy ~f:(fun c ->
              Option.is_some c.latest_rules)
          in
          c_healthy.send (Protocol.Client_msg.Reset_to_rules_lobby { seq = 1 });
          let%bind () =
            wait_until ~label:"m3_reset_rejected" c_healthy ~f:(fun c ->
              List.exists c.errors ~f:(fun (s, _) -> Option.equal Int.equal s (Some 1)))
          in
          let reset_rejected =
            List.exists c_healthy.errors ~f:(fun (s, _) ->
              Option.equal Int.equal s (Some 1))
          in
          printf
            "legacy_after_compaction=%s healthy_reset_rejected=%b\n"
            notice_kind
            reset_rejected;
          c2.close ();
          c_healthy.close ();
          return ())
    in
    return ());
  [%expect
    {|
    legacy_after_compaction=Legacy_disconnected_seats healthy_reset_rejected=true
    |}]
;;

let%expect_test "H2 + M1 + M2 + M6: schema-drift snapshot preserves room & archives \
                 failed session; WAL middle-line corruption fails loudly; Player_added \
                 at snapshot_interval keeps human_seats; digest tamper fails restore"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_h2_m1_m2_m6_" "" in
    let rooms_dir = Filename.concat data_dir "rooms" in
    let scryfall = offline_scryfall ~data_dir in
    let presets = sample_presets () in
    let p0_id = (List.hd_exn presets).id in
    (* 1. M2: snapshot_interval=1 so Player_added triggers immediate snapshot compaction *)
    let mgr_m2 =
      Room.Manager.create
        ~snapshot_interval:1
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:1300 ())
        ()
    in
    let%bind tok_m2 =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_m2;
          Room.Manager.flush_all mgr_m2)
        (fun () ->
          let c = connect_client mgr_m2 in
          c.send
            (Protocol.Client_msg.Hello
               { room = "m2-room"
               ; name = "Alice"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"m2_join" c ~f:(fun c -> Option.is_some c.welcome)
          in
          let tok =
            match c.welcome with
            | Some (Viewer.Seat 0, Some t, _) -> t
            | _ -> failwith "expected seat 0"
          in
          c.close ();
          return tok)
    in
    let mgr_m2_b =
      Room.Manager.create
        ~snapshot_interval:1
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:1350 ())
        ()
    in
    let%bind m2_human_preserved =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_m2_b;
          Room.Manager.flush_all mgr_m2_b)
        (fun () ->
          (* Spectator joining after restart must NOT be allowed to manage bots because
             Seat 0 is human! *)
          let spec = connect_client mgr_m2_b in
          spec.send
            (Protocol.Client_msg.Hello
               { room = "m2-room"
               ; name = "Watcher"
               ; token = None
               ; max_seats = None
               ; as_spectator = Some true
               });
          let%bind () =
            wait_until ~label:"m2_spec" spec ~f:(fun c -> Option.is_some c.welcome)
          in
          spec.send
            (Protocol.Client_msg.Set_rules_mode
               { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
          let%bind () =
            wait_until ~label:"m2_spec_blocked" spec ~f:(fun c ->
              List.exists c.errors ~f:(fun (s, _) -> Option.equal Int.equal s (Some 1)))
          in
          let blocked =
            List.exists spec.errors ~f:(fun (s, _) -> Option.equal Int.equal s (Some 1))
          in
          let _ = tok_m2 in
          spec.close ();
          return blocked)
    in
    (* 2. H2: create an active Rules room, corrupt rules_session schema in snapshot.json,
       reload *)
    let mgr_h2 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:1400 ())
        ()
    in
    let%bind tok_h2 =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_h2;
          Room.Manager.flush_all mgr_h2)
        (fun () ->
          let c = connect_client mgr_h2 in
          c.send
            (Protocol.Client_msg.Hello
               { room = "h2-schema"
               ; name = "Alice"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"h2_join" c ~f:(fun c -> Option.is_some c.welcome)
          in
          let tok =
            match c.welcome with
            | Some (Viewer.Seat 0, Some t, _) -> t
            | _ -> failwith "expected seat 0"
          in
          c.send
            (Protocol.Client_msg.Init_rules_mode
               { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
          let%bind () =
            wait_until ~label:"h2_mode" c ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
              | None -> false)
          in
          c.send (Protocol.Client_msg.Load_preset_deck { seq = 2; preset_id = p0_id });
          let%bind () =
            wait_until ~label:"h2_deck" c ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                List.exists rs.seats_readiness ~f:(fun r -> r.seat = 0 && r.deck_valid)
              | None -> false)
          in
          c.send
            (Protocol.Client_msg.Fill_bots_and_start_rules
               { seq = 3; engine = Protocol.Bot_engine.Heuristic });
          let%bind _ = keep_opening_hand_and_reach_priority c ~start_seq:4 in
          c.close ();
          return tok)
    in
    (* Replace rules_session in h2-schema.snapshot.json with an incompatible future shape *)
    let h2_snap_path = Filename.concat rooms_dir "h2-schema.snapshot.json" in
    let%bind raw_snap = Reader.file_contents h2_snap_path in
    let mutated_snap =
      match Yojson.Safe.from_string raw_snap with
      | `Assoc fields ->
        let replaced =
          List.map fields ~f:(fun (k, v) ->
            if String.equal k "rules_session"
            then k, `Assoc [ "incompatible_future_field", `Int 999 ]
            else k, v)
        in
        `Assoc (("unknown_extra_field", `Bool true) :: replaced)
      | other -> other
    in
    let%bind () =
      Writer.save h2_snap_path ~contents:(Yojson.Safe.to_string mutated_snap)
    in
    let mgr_h2_b =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:1450 ())
        ()
    in
    let%bind h2_room_kept, h2_notice_ok, h2_archived =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_h2_b;
          Room.Manager.flush_all mgr_h2_b)
        (fun () ->
          let c = connect_client mgr_h2_b in
          c.send
            (Protocol.Client_msg.Hello
               { room = "h2-schema"
               ; name = "Alice"
               ; token = Some tok_h2
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"h2_reload" c ~f:(fun c ->
              Option.is_some c.welcome && Option.is_some c.latest_rules)
          in
          let rs = Option.value_exn c.latest_rules in
          let kept =
            (match c.welcome with
             | Some (Viewer.Seat 0, Some t, _) -> String.equal t tok_h2
             | _ -> false)
            && Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
            && List.length rs.seats_readiness = 4
            && rs.can_start
          in
          let notice_ok =
            match rs.recovery_notice with
            | Some { kind = Protocol.Room_recovery_kind.Rules_replay_failed; _ } -> true
            | _ -> false
          in
          let%bind entries = Sys.readdir rooms_dir >>| Array.to_list in
          let has_archive_suffix suffix =
            List.exists entries ~f:(fun f ->
              String.is_prefix f ~prefix:"h2-schema.failed." && String.is_suffix f ~suffix)
          in
          let archived =
            has_archive_suffix ".snapshot.json"
            && has_archive_suffix ".rules_session.json"
          in
          c.close ();
          return (kept, notice_ok, archived))
    in
    (* 3. M1: WAL with corrupt middle line must fail rules replay loudly *)
    let mgr_m1 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:1500 ())
        ()
    in
    let%bind tok_m1 =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_m1;
          Room.Manager.flush_all mgr_m1)
        (fun () ->
          let c = connect_client mgr_m1 in
          c.send
            (Protocol.Client_msg.Hello
               { room = "m1-wal"
               ; name = "Alice"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"m1_join" c ~f:(fun c -> Option.is_some c.welcome)
          in
          let tok =
            match c.welcome with
            | Some (Viewer.Seat 0, Some t, _) -> t
            | _ -> failwith "expected seat 0"
          in
          c.send
            (Protocol.Client_msg.Init_rules_mode
               { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
          let%bind () =
            wait_until ~label:"m1_mode" c ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
              | None -> false)
          in
          c.send (Protocol.Client_msg.Load_preset_deck { seq = 2; preset_id = p0_id });
          let%bind () =
            wait_until ~label:"m1_deck" c ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                List.exists rs.seats_readiness ~f:(fun r -> r.seat = 0 && r.deck_valid)
              | None -> false)
          in
          c.send
            (Protocol.Client_msg.Fill_bots_and_start_rules
               { seq = 3; engine = Protocol.Bot_engine.Heuristic });
          let%bind _ = keep_opening_hand_and_reach_priority c ~start_seq:4 in
          c.close ();
          return tok)
    in
    let m1_events_path = Filename.concat rooms_dir "m1-wal.events.jsonl" in
    let%bind orig_lines = Reader.file_lines m1_events_path in
    let corrupted_wal =
      String.concat ~sep:"\n" ("{corrupt middle line" :: orig_lines) ^ "\n"
    in
    let%bind () = Writer.save m1_events_path ~contents:corrupted_wal in
    let mgr_m1_b =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:1550 ())
        ()
    in
    let%bind m1_caught =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_m1_b;
          Room.Manager.flush_all mgr_m1_b)
        (fun () ->
          let c = connect_client mgr_m1_b in
          c.send
            (Protocol.Client_msg.Hello
               { room = "m1-wal"
               ; name = "Alice"
               ; token = Some tok_m1
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"m1_reload" c ~f:(fun c -> Option.is_some c.latest_rules)
          in
          let caught =
            match (Option.value_exn c.latest_rules).recovery_notice with
            | Some { kind = Protocol.Room_recovery_kind.Rules_replay_failed; _ } -> true
            | _ -> false
          in
          c.close ();
          return caught)
    in
    (* 4. M6: tampered snapshot_event_digest fails Rules_session.restore *)
    let seats =
      List.take presets 2
      |> List.mapi ~f:(fun seat (p : Bot_decks.Preset.t) ->
        let deck =
          match p.kind with
          | `Pod_deck d ->
            { Rules_deck.deck = d
            ; card_art = String.Map.empty
            ; commander_name = d.commander.name
            ; deck_name = d.name
            }
          | `Text_deck _ -> failwith "expected pod deck"
        in
        { Rules_session.Seat_setup.seat
        ; name = sprintf "Bot_%d" seat
        ; deck
        ; bot =
            Some
              { Rules_session.Bot_spec.persona = Protocol.Bot_persona.Archenemy
              ; engine = Protocol.Bot_engine.Heuristic
              ; sparky_config = Bot_seat.Sparky_config.default ()
              }
        })
    in
    let%bind sess =
      Rules_session.create
        ~room_code:"m6-digest"
        ~seed:42
        ~max_turns:1
        ~bot_think_delay:Time_ns.Span.zero
        ~seats
        ~on_update:(fun ~new_logs:_ -> ())
        ~on_bots_changed:(fun () -> ())
        ()
      >>| Result.ok_or_failwith
    in
    let%bind () = Rules_session.advance_until_human_or_done sess in
    let persisted = Rules_session.export_persisted_state sess in
    Rules_session.close sess;
    let tampered =
      { persisted with snapshot_event_digest = Some "00000000000000000000000000000000" }
    in
    let%bind m6_digest_rejected =
      match%map
        Rules_session.restore
          ~room_code:"m6-digest"
          ~bot_think_delay:Time_ns.Span.zero
          ~persisted:tampered
          ~on_update:(fun ~new_logs:_ -> ())
          ~on_bots_changed:(fun () -> ())
          ()
      with
      | Error msg -> String.is_substring msg ~substring:"digest mismatch"
      | Ok s ->
        Rules_session.close s;
        false
    in
    printf
      "m2_human_preserved=%b h2_room_kept=%b h2_notice_ok=%b h2_archived=%b \
       m1_wal_caught=%b m6_digest_rejected=%b\n"
      m2_human_preserved
      h2_room_kept
      h2_notice_ok
      h2_archived
      m1_caught
      m6_digest_rejected;
    return ());
  [%expect
    {|
    m2_human_preserved=true h2_room_kept=true h2_notice_ok=true h2_archived=true m1_wal_caught=true m6_digest_rejected=true
    |}]
;;

let%expect_test "Codex Cycle 1 regressions: H1 reclaim, H2 clean reset, H3 bot removal, \
                 H4 torn WAL repair, H5 legacy guard, M6 manual WAL error, M9 local seat \
                 reject"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_codex_c1_" "" in
    let scryfall = offline_scryfall ~data_dir in
    let presets = sample_presets () in
    let p0 = List.nth_exn presets 0 in
    let rooms_dir = Filename.concat data_dir "rooms" in
    (* 1. H1 + H2: Reset_to_rules_lobby rebuilds clean history with zero private leak, and
          reclaiming a vacated lobby seat persists token + human ownership across restart. *)
    let mgr_h1 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:2100 ())
        ()
    in
    let%bind alice_tok =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_h1;
          Room.Manager.flush_all mgr_h1)
        (fun () ->
          let alice = connect_client mgr_h1 in
          alice.send
            (Protocol.Client_msg.Hello
               { room = "h1h2-room"
               ; name = "Alice"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"h1_alice" alice ~f:(fun c -> Option.is_some c.welcome)
          in
          let tok =
            match alice.welcome with
            | Some (Viewer.Seat 0, Some t, _) -> t
            | _ -> failwith "expected seat 0"
          in
          let bob = connect_client mgr_h1 in
          bob.send
            (Protocol.Client_msg.Hello
               { room = "h1h2-room"
               ; name = "OldBob"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"h1_bob" bob ~f:(fun c -> Option.is_some c.welcome)
          in
          (* Seat 1 loads a deck and draws a hand + sends private chat/scry *)
          bob.send (Protocol.Client_msg.Load_preset_deck { seq = 1; preset_id = p0.id });
          let%bind () =
            wait_until ~label:"h1_bob_deck" bob ~f:(fun c ->
              match c.latest_view with
              | Some v ->
                (match List.nth v.players 1 with
                 | Some p -> p.hand_count > 0 || p.library_count > 0
                 | None -> false)
              | None -> false)
          in
          let carol = connect_client mgr_h1 in
          carol.send
            (Protocol.Client_msg.Hello
               { room = "h1h2-room"
               ; name = "Carol"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"h1_carol" carol ~f:(fun c -> Option.is_some c.welcome)
          in
          alice.close ();
          bob.close ();
          carol.close ();
          return tok)
    in
    (* Downgrade h1h2-room snapshot to legacy v1 (format_version=1, no human_seats) *)
    let h1_snap_path = Filename.concat rooms_dir "h1h2-room.snapshot.json" in
    let%bind snap_raw = Reader.file_contents h1_snap_path in
    let legacy_json =
      match Yojson.Safe.from_string snap_raw with
      | `Assoc fields ->
        `Assoc
          (("format_version", `Int 1)
           :: List.filter fields ~f:(fun (k, _) ->
             not
               (List.mem
                  [ "format_version"
                  ; "rules_mode"
                  ; "human_seats"
                  ; "rules_lobby_decks"
                  ; "rules_lobby_bots"
                  ; "manual_bots"
                  ; "rules_session"
                  ; "version_offset"
                  ]
                  k
                  ~equal:String.equal)))
      | other -> other
    in
    let%bind () =
      Writer.save h1_snap_path ~contents:(Yojson.Safe.to_string legacy_json)
    in
    let mgr_h1_b =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:2150 ())
        ()
    in
    let%bind h5_guard_rejected, h2_clean_seat, reclaimed_tok =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_h1_b;
          Room.Manager.flush_all mgr_h1_b)
        (fun () ->
          (* Only Alice (seat 0) and Carol (seat 2 via new? No, Alice reconnects only ->
             seats 1 and 2 are disconnected legacy seats) *)
          let alice = connect_client mgr_h1_b in
          alice.send
            (Protocol.Client_msg.Hello
               { room = "h1h2-room"
               ; name = "Alice"
               ; token = Some alice_tok
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"h5_notice" alice ~f:(fun c ->
              match c.latest_rules with
              | Some { recovery_notice = Some _; _ } -> true
              | _ -> false)
          in
          (* H5: ordinary Set_rules_mode Rules_enforced MUST be rejected while legacy
             notice is active *)
          alice.send
            (Protocol.Client_msg.Set_rules_mode
               { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
          let%bind () =
            wait_until ~label:"h5_err" alice ~f:(fun c -> not (List.is_empty c.errors))
          in
          let guard_ok =
            List.exists alice.errors ~f:(fun (_, m) ->
              String.is_substring m ~substring:"Return to Rules Lobby")
          in
          (* Now use explicit Reset_to_rules_lobby (H2): vacates seats 1 & 2 and cleans
             History *)
          alice.send (Protocol.Client_msg.Reset_to_rules_lobby { seq = 2 });
          let%bind () =
            wait_until ~label:"h2_reset" alice ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
                && Option.is_none rs.recovery_notice
              | None -> false)
          in
          (* Dave joins without token -> gets clean seat 1 (or newly added seat 1) with
             ZERO cards/logs from OldBob *)
          let dave = connect_client mgr_h1_b in
          dave.send
            (Protocol.Client_msg.Hello
               { room = "h1h2-room"
               ; name = "Dave"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"h2_dave" dave ~f:(fun c ->
              Option.is_some c.welcome && Option.is_some c.latest_view)
          in
          let dave_seat, _dave_tok =
            match dave.welcome with
            | Some (Viewer.Seat s, Some t, _) -> s, t
            | _ -> failwith "expected Dave seated"
          in
          let dave_view = Option.value_exn dave.latest_view in
          let dave_player =
            List.find_exn dave_view.players ~f:(fun p -> p.seat = dave_seat)
          in
          let clean_seat =
            dave_seat = 1
            && dave_player.hand_count = 0
            && List.is_empty dave_player.hand
            && dave_player.library_count = 0
            && List.is_empty dave_player.battlefield
            && List.is_empty dave_player.command
            && not
                 (List.exists dave.log ~f:(fun e ->
                    String.is_substring e.text ~substring:"OldBob"))
          in
          (* Now add a lobby bot at seat 2, remove it to create a vacated seat 2, then Eve
             reclaims seat 2 *)
          alice.send
            (Protocol.Client_msg.Add_bot
               { seq = 3
               ; name = Some "TempBot"
               ; persona = Protocol.Bot_persona.Politician
               ; engine = Protocol.Bot_engine.Heuristic
               ; deck = Protocol.Bot_deck_source.Preset { preset_id = p0.id }
               ; spark_host = None
               });
          let%bind () =
            wait_until ~label:"h1_tempbot" alice ~f:(fun c ->
              List.exists c.latest_bots ~f:(fun b -> b.seat = 2))
          in
          alice.send
            (Protocol.Client_msg.Control_bot
               { seq = 4; seat = 2; action = Protocol.Bot_control_action.Remove });
          let%bind () =
            wait_until ~label:"h1_tempbot_rm" alice ~f:(fun c ->
              List.is_empty c.latest_bots)
          in
          let eve = connect_client mgr_h1_b in
          eve.send
            (Protocol.Client_msg.Hello
               { room = "h1h2-room"
               ; name = "Eve"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"h1_eve" eve ~f:(fun c -> Option.is_some c.welcome)
          in
          let eve_tok =
            match eve.welcome with
            | Some (Viewer.Seat 2, Some t, _) -> t
            | _ -> failwith "expected Eve to reclaim vacated seat 2"
          in
          alice.close ();
          dave.close ();
          eve.close ();
          return (guard_ok, clean_seat, eve_tok))
    in
    (* Restart immediately (no compaction in between) and verify Eve reclaims seat 2 with
       her token *)
    let mgr_h1_c =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:2180 ())
        ()
    in
    let%bind h1_reclaim_persisted =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_h1_c;
          Room.Manager.flush_all mgr_h1_c)
        (fun () ->
          let eve2 = connect_client mgr_h1_c in
          eve2.send
            (Protocol.Client_msg.Hello
               { room = "h1h2-room"
               ; name = "Eve"
               ; token = Some reclaimed_tok
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"h1_eve_rejoin" eve2 ~f:(fun c ->
              Option.is_some c.welcome && Option.is_some c.latest_rules)
          in
          let ok =
            (match eve2.welcome with
             | Some (Viewer.Seat 2, Some t, _) -> String.equal t reclaimed_tok
             | _ -> false)
            && List.exists
                 (Option.value_exn eve2.latest_rules).seats_readiness
                 ~f:(fun r -> r.seat = 2 && not r.is_bot)
          in
          eve2.close ();
          return ok)
    in
    (* 2. H3: Removing a Manual bot persists across restart (does NOT resurrect) *)
    let mgr_h3 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:2200 ())
        ()
    in
    let%bind h3_tok =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_h3;
          Room.Manager.flush_all mgr_h3)
        (fun () ->
          let c = connect_client mgr_h3 in
          c.send
            (Protocol.Client_msg.Hello
               { room = "h3-rmbot"
               ; name = "Human"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"h3_join" c ~f:(fun c -> Option.is_some c.welcome)
          in
          let tok =
            match c.welcome with
            | Some (Viewer.Seat 0, Some t, _) -> t
            | _ -> failwith "expected seat 0"
          in
          c.send
            (Protocol.Client_msg.Add_bot
               { seq = 1
               ; name = Some "TempManualBot"
               ; persona = Protocol.Bot_persona.Timmy
               ; engine = Protocol.Bot_engine.Heuristic
               ; deck = Protocol.Bot_deck_source.Preset { preset_id = p0.id }
               ; spark_host = None
               });
          let%bind () =
            wait_until ~label:"h3_bot_added" c ~f:(fun c -> List.length c.latest_bots = 1)
          in
          c.send
            (Protocol.Client_msg.Control_bot
               { seq = 2; seat = 1; action = Protocol.Bot_control_action.Remove });
          let%bind () =
            wait_until ~label:"h3_bot_removed" c ~f:(fun c -> List.is_empty c.latest_bots)
          in
          c.close ();
          return tok)
    in
    let mgr_h3_b =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:2250 ())
        ()
    in
    let%bind h3_bot_stayed_gone =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_h3_b;
          Room.Manager.flush_all mgr_h3_b)
        (fun () ->
          let c = connect_client mgr_h3_b in
          c.send
            (Protocol.Client_msg.Hello
               { room = "h3-rmbot"
               ; name = "Human"
               ; token = Some h3_tok
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"h3_rejoin" c ~f:(fun c -> Option.is_some c.latest_rules)
          in
          let ok = List.is_empty c.latest_bots in
          c.close ();
          return ok)
    in
    (* 3. H4: Torn final WAL JSON line is repaired atomically so subsequent appends + a
       second restart succeed cleanly; complete JSON with bad schema on final line fails
       loudly instead of being treated as a torn write. *)
    let mgr_h4 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:2300 ())
        ()
    in
    let%bind h4_tok =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_h4;
          Room.Manager.flush_all mgr_h4)
        (fun () ->
          let c = connect_client mgr_h4 in
          c.send
            (Protocol.Client_msg.Hello
               { room = "h4-torn"
               ; name = "Alice"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"h4_join" c ~f:(fun c -> Option.is_some c.welcome)
          in
          let tok =
            match c.welcome with
            | Some (Viewer.Seat 0, Some t, _) -> t
            | _ -> failwith "expected seat 0"
          in
          c.send
            (Protocol.Client_msg.Command
               { seq = 1
               ; command = Quadrille_table.Command.Chat { message = "before tear" }
               });
          let%bind () =
            wait_until ~label:"h4_chat1" c ~f:(fun c ->
              List.exists c.log ~f:(fun e ->
                String.is_substring e.text ~substring:"before tear"))
          in
          c.close ();
          return tok)
    in
    (* Append a torn partial JSON line with NO trailing newline *)
    let h4_events = Filename.concat rooms_dir "h4-torn.events.jsonl" in
    let%bind prev_wal = Reader.file_contents h4_events in
    let%bind () = Writer.save h4_events ~contents:(prev_wal ^ "{\"seq\":999,\"paylo") in
    (* Restart #1 repairs the torn tail, then appends a new event *)
    let mgr_h4_b =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:2350 ())
        ()
    in
    let%bind h4_restart1_ok =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_h4_b;
          Room.Manager.flush_all mgr_h4_b)
        (fun () ->
          let c = connect_client mgr_h4_b in
          c.send
            (Protocol.Client_msg.Hello
               { room = "h4-torn"
               ; name = "Alice"
               ; token = Some h4_tok
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"h4_r1" c ~f:(fun c -> Option.is_some c.latest_rules)
          in
          let no_notice =
            Option.is_none (Option.value_exn c.latest_rules).recovery_notice
          in
          c.send
            (Protocol.Client_msg.Command
               { seq = 1
               ; command = Quadrille_table.Command.Chat { message = "after repair" }
               });
          let%bind () =
            wait_until ~label:"h4_chat2" c ~f:(fun c ->
              List.exists c.log ~f:(fun e ->
                String.is_substring e.text ~substring:"after repair"))
          in
          c.close ();
          return no_notice)
    in
    (* Restart #2 confirms BOTH chats survived cleanly with zero corruption *)
    let mgr_h4_c =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:2360 ())
        ()
    in
    let%bind h4_restart2_ok =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_h4_c;
          Room.Manager.flush_all mgr_h4_c)
        (fun () ->
          let c = connect_client mgr_h4_c in
          c.send
            (Protocol.Client_msg.Hello
               { room = "h4-torn"
               ; name = "Alice"
               ; token = Some h4_tok
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"h4_r2" c ~f:(fun c -> Option.is_some c.latest_rules)
          in
          let ok =
            Option.is_none (Option.value_exn c.latest_rules).recovery_notice
            && List.exists c.log ~f:(fun e ->
              String.is_substring e.text ~substring:"before tear")
            && List.exists c.log ~f:(fun e ->
              String.is_substring e.text ~substring:"after repair")
          in
          c.close ();
          return ok)
    in
    (* 4. M6 + H4b: Complete JSON with schema mismatch on final WAL line in a Manual room
       must NOT be silently ignored AND must keep Manual mode (not force Rules_enforced). *)
    let%bind cur_wal = Reader.file_contents h4_events in
    let%bind () =
      Writer.save
        h4_events
        ~contents:(cur_wal ^ "{\"seq\":999,\"payload\":[\"Future_event\"]}\n")
    in
    let mgr_m6 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:2380 ())
        ()
    in
    let%bind m6_manual_kept, h4_schema_caught =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_m6;
          Room.Manager.flush_all mgr_m6)
        (fun () ->
          let c = connect_client mgr_m6 in
          c.send
            (Protocol.Client_msg.Hello
               { room = "h4-torn"
               ; name = "Alice"
               ; token = Some h4_tok
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"m6_rejoin" c ~f:(fun c -> Option.is_some c.latest_rules)
          in
          let rs = Option.value_exn c.latest_rules in
          let manual_kept =
            Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Manual
          in
          let caught =
            match rs.recovery_notice with
            | Some { kind = Protocol.Room_recovery_kind.Manual_bots_unavailable; _ } ->
              true
            | _ -> false
          in
          c.close ();
          return (manual_kept, caught))
    in
    (* 5. M9: Non-bot attach_local_seat is rejected on a persisted active Rules room and
       does NOT prevent subsequent WS rejoiner from resuming Rules bots. *)
    let mgr_m9 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:2400 ())
        ()
    in
    let%bind m9_tok =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_m9;
          Room.Manager.flush_all mgr_m9)
        (fun () ->
          let c = connect_client mgr_m9 in
          c.send
            (Protocol.Client_msg.Hello
               { room = "m9-rules"
               ; name = "Alice"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"m9_join" c ~f:(fun c -> Option.is_some c.welcome)
          in
          let tok =
            match c.welcome with
            | Some (Viewer.Seat 0, Some t, _) -> t
            | _ -> failwith "expected seat 0"
          in
          c.send
            (Protocol.Client_msg.Init_rules_mode
               { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
          let%bind () =
            wait_until ~label:"m9_mode" c ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
              | None -> false)
          in
          c.send (Protocol.Client_msg.Load_preset_deck { seq = 2; preset_id = p0.id });
          let%bind () =
            wait_until ~label:"m9_deck" c ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                List.exists rs.seats_readiness ~f:(fun r -> r.seat = 0 && r.deck_valid)
              | None -> false)
          in
          c.send
            (Protocol.Client_msg.Fill_bots_and_start_rules
               { seq = 3; engine = Protocol.Bot_engine.Heuristic });
          let%bind _ = keep_opening_hand_and_reach_priority c ~start_seq:4 in
          c.close ();
          return tok)
    in
    let mgr_m9_b =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:2450 ())
        ()
    in
    let%bind m9_local_rejected, m9_ws_resumed =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_m9_b;
          Room.Manager.flush_all mgr_m9_b)
        (fun () ->
          let%bind local_res =
            Room.Manager.attach_local_seat
              mgr_m9_b
              ~room:"m9-rules"
              ~name:"LocalIntruder"
              ()
          in
          let rejected = Result.is_error local_res in
          let c = connect_client mgr_m9_b in
          c.send
            (Protocol.Client_msg.Hello
               { room = "m9-rules"
               ; name = "Alice"
               ; token = Some m9_tok
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"m9_ws_rejoin" c ~f:(fun c ->
              List.length c.latest_bots = 3
              && List.for_all c.latest_bots ~f:(fun b -> not b.paused))
          in
          c.close ();
          return (rejected, true))
    in
    printf
      "h1_reclaim=%b h2_clean=%b h3_gone=%b h4_r1=%b h4_r2=%b h4_schema=%b h5_guard=%b \
       m6_manual=%b m9_reject=%b m9_resume=%b\n"
      h1_reclaim_persisted
      h2_clean_seat
      h3_bot_stayed_gone
      h4_restart1_ok
      h4_restart2_ok
      h4_schema_caught
      h5_guard_rejected
      m6_manual_kept
      m9_local_rejected
      m9_ws_resumed;
    return ());
  [%expect
    {|
    h1_reclaim=true h2_clean=true h3_gone=true h4_r1=true h4_r2=true h4_schema=true h5_guard=true m6_manual=true m9_reject=true m9_resume=true
    |}]
;;

let%expect_test "Codex Cycle 2 regressions: H1 post-corrupt survival, H2 archive retry \
                 gate, H3 redundant Manual idempotent, M6 snapshot_interval=1 version, \
                 M8 clean bot reclaim, M9 manual deck refresh"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_codex_c2_" "" in
    let scryfall = offline_scryfall ~data_dir in
    let presets = sample_presets () in
    let p0 = List.nth_exn presets 0 in
    let p1 = List.nth_exn presets 1 in
    let rooms_dir = Filename.concat data_dir "rooms" in
    (* 1. H1: After Manual WAL corruption & archival, new commands survive a second
          restart *)
    let mgr_c2_h1 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:3100 ())
        ()
    in
    let%bind h1_tok =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_c2_h1;
          Room.Manager.flush_all mgr_c2_h1)
        (fun () ->
          let c = connect_client mgr_c2_h1 in
          c.send
            (Protocol.Client_msg.Hello
               { room = "c2-h1"
               ; name = "Alice"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"c2_h1_join" c ~f:(fun c -> Option.is_some c.welcome)
          in
          let tok =
            match c.welcome with
            | Some (Viewer.Seat 0, Some t, _) -> t
            | _ -> failwith "expected seat 0"
          in
          c.send
            (Protocol.Client_msg.Command
               { seq = 1
               ; command = Quadrille_table.Command.Chat { message = "before-corrupt" }
               });
          let%bind () =
            wait_until ~label:"c2_h1_chat0" c ~f:(fun c ->
              List.exists c.log ~f:(fun e ->
                String.is_substring e.text ~substring:"before-corrupt"))
          in
          c.close ();
          return tok)
    in
    let h1_events = Filename.concat rooms_dir "c2-h1.events.jsonl" in
    let%bind h1_wal = Reader.file_contents h1_events in
    let%bind () =
      Writer.save
        h1_events
        ~contents:(h1_wal ^ "{\"seq\":999,\"payload\":[\"Corrupt_future\"]}\n")
    in
    (* Restart #1 archives corrupt WAL, writes clean baseline, then accepts a new command *)
    let mgr_c2_h1_b =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:3120 ())
        ()
    in
    let%bind () =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_c2_h1_b;
          Room.Manager.flush_all mgr_c2_h1_b)
        (fun () ->
          let c = connect_client mgr_c2_h1_b in
          c.send
            (Protocol.Client_msg.Hello
               { room = "c2-h1"
               ; name = "Alice"
               ; token = Some h1_tok
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"c2_h1_r1" c ~f:(fun c -> Option.is_some c.latest_rules)
          in
          c.send
            (Protocol.Client_msg.Command
               { seq = 1
               ; command = Quadrille_table.Command.Chat { message = "post-corrupt-cmd" }
               });
          let%bind () =
            wait_until ~label:"c2_h1_chat1" c ~f:(fun c ->
              List.exists c.log ~f:(fun e ->
                String.is_substring e.text ~substring:"post-corrupt-cmd"))
          in
          c.close ();
          return ())
    in
    (* Restart #2 verifies the post-corruption command survived cleanly *)
    let mgr_c2_h1_c =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:3140 ())
        ()
    in
    let%bind c2_h1_survived =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_c2_h1_c;
          Room.Manager.flush_all mgr_c2_h1_c)
        (fun () ->
          let c = connect_client mgr_c2_h1_c in
          c.send
            (Protocol.Client_msg.Hello
               { room = "c2-h1"
               ; name = "Alice"
               ; token = Some h1_tok
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"c2_h1_r2" c ~f:(fun c -> Option.is_some c.latest_rules)
          in
          let ok =
            Option.is_none (Option.value_exn c.latest_rules).recovery_notice
            && List.exists c.log ~f:(fun e ->
              String.is_substring e.text ~substring:"post-corrupt-cmd")
          in
          c.close ();
          return ok)
    in
    (* 2. H3: Redundant Set_rules_mode Manual preserves healthy Manual bot tokens across
       restart *)
    let mgr_c2_h3 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:3200 ())
        ()
    in
    let%bind h3_tok =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_c2_h3;
          Room.Manager.flush_all mgr_c2_h3)
        (fun () ->
          let c = connect_client mgr_c2_h3 in
          c.send
            (Protocol.Client_msg.Hello
               { room = "c2-h3"
               ; name = "Alice"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"c2_h3_join" c ~f:(fun c -> Option.is_some c.welcome)
          in
          let tok =
            match c.welcome with
            | Some (Viewer.Seat 0, Some t, _) -> t
            | _ -> failwith "expected seat 0"
          in
          c.send
            (Protocol.Client_msg.Add_bot
               { seq = 1
               ; name = Some "HealthyBot"
               ; persona = Protocol.Bot_persona.Timmy
               ; engine = Protocol.Bot_engine.Heuristic
               ; deck = Protocol.Bot_deck_source.Preset { preset_id = p0.id }
               ; spark_host = None
               });
          let%bind () =
            wait_until ~label:"c2_h3_bot" c ~f:(fun c -> List.length c.latest_bots = 1)
          in
          (* Redundant Set_rules_mode Manual must be a no-op *)
          c.send
            (Protocol.Client_msg.Set_rules_mode
               { seq = 2; mode = Protocol.Rules_mode.Manual });
          let%bind () =
            wait_until ~label:"c2_h3_ack" c ~f:(fun c ->
              Option.equal Int.equal c.last_ack_seq (Some 2))
          in
          c.close ();
          return tok)
    in
    let mgr_c2_h3_b =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:3220 ())
        ()
    in
    let%bind c2_h3_bot_alive =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_c2_h3_b;
          Room.Manager.flush_all mgr_c2_h3_b)
        (fun () ->
          let c = connect_client mgr_c2_h3_b in
          c.send
            (Protocol.Client_msg.Hello
               { room = "c2-h3"
               ; name = "Alice"
               ; token = Some h3_tok
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"c2_h3_r1" c ~f:(fun c -> Option.is_some c.latest_rules)
          in
          let ok =
            List.length c.latest_bots = 1
            && Option.is_none (Option.value_exn c.latest_rules).recovery_notice
          in
          c.close ();
          return ok)
    in
    (* 3. M6: Two-human Rules game with snapshot_interval=1 and final chat at pending
       priority prompt *)
    let mgr_c2_m6 =
      Room.Manager.create
        ~snapshot_interval:1
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:3300 ())
        ()
    in
    let%bind m6_tok0, m6_pre_ver, m6_pre_view, m6_pre_log =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_c2_m6;
          Room.Manager.flush_all mgr_c2_m6)
        (fun () ->
          let h0 = connect_client mgr_c2_m6 in
          h0.send
            (Protocol.Client_msg.Hello
               { room = "c2-m6"
               ; name = "Alice"
               ; token = None
               ; max_seats = Some 2
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"m6_h0" h0 ~f:(fun c -> Option.is_some c.welcome)
          in
          let tok0 =
            match h0.welcome with
            | Some (Viewer.Seat 0, Some t, _) -> t
            | _ -> failwith "expected seat 0"
          in
          h0.send
            (Protocol.Client_msg.Init_rules_mode
               { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
          let%bind () =
            wait_until ~label:"m6_mode" h0 ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
              | None -> false)
          in
          let h1 = connect_client mgr_c2_m6 in
          h1.send
            (Protocol.Client_msg.Hello
               { room = "c2-m6"
               ; name = "Bob"
               ; token = None
               ; max_seats = Some 2
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"m6_h1" h1 ~f:(fun c -> Option.is_some c.welcome)
          in
          h0.send (Protocol.Client_msg.Load_preset_deck { seq = 2; preset_id = p0.id });
          h1.send (Protocol.Client_msg.Load_preset_deck { seq = 1; preset_id = p1.id });
          let%bind () =
            wait_until ~label:"m6_ready" h0 ~f:(fun c ->
              match c.latest_rules with
              | Some rs -> rs.can_start
              | None -> false)
          in
          h0.send (Protocol.Client_msg.Start_rules_game { seq = 3; seed = None });
          let%bind () =
            wait_until ~label:"m6_prompt0" h0 ~f:(fun c ->
              match c.latest_rules with
              | Some { pending_prompt = Some _; _ } -> true
              | _ -> false)
          in
          h0.send
            (Protocol.Client_msg.Rules_action
               { seq = 4
               ; decision_id = decision_id h0
               ; action = Protocol.Rules_action.Choose_option_indices { indices = [ 0 ] }
               });
          let%bind () =
            wait_until ~label:"m6_prompt1" h1 ~f:(fun c ->
              match c.latest_rules with
              | Some { pending_prompt = Some _; _ } -> true
              | _ -> false)
          in
          h1.send
            (Protocol.Client_msg.Rules_action
               { seq = 2
               ; decision_id = decision_id h1
               ; action = Protocol.Rules_action.Choose_option_indices { indices = [ 0 ] }
               });
          let%bind () =
            wait_until ~label:"m6_prio" h0 ~f:(fun c ->
              match c.latest_rules with
              | Some { pending_prompt = Some (Protocol.Rules_prompt.Priority _); _ } ->
                true
              | _ -> false)
          in
          (* Final chat at pending priority prompt triggers snapshot_interval=1 compaction *)
          h0.send
            (Protocol.Client_msg.Command
               { seq = 5
               ; command = Quadrille_table.Command.Chat { message = "at-prompt-snap" }
               });
          let%bind () =
            wait_until ~label:"m6_chat" h0 ~f:(fun c ->
              List.exists c.log ~f:(fun e ->
                String.is_substring e.text ~substring:"at-prompt-snap"))
          in
          let pre_ver = h0.latest_version in
          let pre_view = hydrate_view h0 (Option.value_exn h0.latest_view) in
          let pre_log = List.map h0.log ~f:(fun e -> e.id, e.text) in
          h0.close ();
          h1.close ();
          return (tok0, pre_ver, pre_view, pre_log))
    in
    let mgr_c2_m6_b =
      Room.Manager.create
        ~snapshot_interval:1
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:3320 ())
        ()
    in
    let%bind c2_m6_ver_ok, c2_m6_exact_ok =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_c2_m6_b;
          Room.Manager.flush_all mgr_c2_m6_b)
        (fun () ->
          let h0 = connect_client mgr_c2_m6_b in
          h0.send
            (Protocol.Client_msg.Hello
               { room = "c2-m6"
               ; name = "Alice"
               ; token = Some m6_tok0
               ; max_seats = Some 2
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"m6_rejoin" h0 ~f:(fun c ->
              match c.latest_rules, c.latest_view with
              | Some { pending_prompt = Some _; _ }, Some _ -> true
              | _ -> false)
          in
          let ver_ok = h0.latest_version >= m6_pre_ver in
          let exact_ok =
            View.equal m6_pre_view (hydrate_view h0 (Option.value_exn h0.latest_view))
            && [%equal: (int * string) list]
                 m6_pre_log
                 (List.map h0.log ~f:(fun e -> e.id, e.text))
          in
          h0.close ();
          return (ver_ok, exact_ok))
    in
    (* 4. M8: Reclaiming a removed middle Rules lobby bot has zero inherited
       hand/library/logs *)
    let mgr_c2_m8 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:3400 ())
        ()
    in
    let%bind c2_m8_clean_reclaim =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_c2_m8;
          Room.Manager.flush_all mgr_c2_m8)
        (fun () ->
          let alice = connect_client mgr_c2_m8 in
          alice.send
            (Protocol.Client_msg.Hello
               { room = "c2-m8"
               ; name = "Alice"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"m8_alice" alice ~f:(fun c -> Option.is_some c.welcome)
          in
          alice.send
            (Protocol.Client_msg.Init_rules_mode
               { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
          let%bind () =
            wait_until ~label:"m8_mode" alice ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
              | None -> false)
          in
          alice.send
            (Protocol.Client_msg.Add_bot
               { seq = 2
               ; name = Some "SecretMiddleBot"
               ; persona = Protocol.Bot_persona.Politician
               ; engine = Protocol.Bot_engine.Heuristic
               ; deck = Protocol.Bot_deck_source.Preset { preset_id = p0.id }
               ; spark_host = None
               });
          alice.send
            (Protocol.Client_msg.Add_bot
               { seq = 3
               ; name = Some "AnchorBot"
               ; persona = Protocol.Bot_persona.Timmy
               ; engine = Protocol.Bot_engine.Heuristic
               ; deck = Protocol.Bot_deck_source.Preset { preset_id = p1.id }
               ; spark_host = None
               });
          let%bind () =
            wait_until ~label:"m8_bots" alice ~f:(fun c -> List.length c.latest_bots = 2)
          in
          alice.send
            (Protocol.Client_msg.Control_bot
               { seq = 4; seat = 1; action = Protocol.Bot_control_action.Remove });
          let%bind () =
            wait_until ~label:"m8_rm" alice ~f:(fun c -> List.length c.latest_bots = 1)
          in
          let eve = connect_client mgr_c2_m8 in
          eve.send
            (Protocol.Client_msg.Hello
               { room = "c2-m8"
               ; name = "Eve"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"m8_eve" eve ~f:(fun c ->
              Option.is_some c.welcome && Option.is_some c.latest_view)
          in
          let eve_view = Option.value_exn eve.latest_view in
          let eve_p = List.find_exn eve_view.players ~f:(fun p -> p.seat = 1) in
          let ok =
            (match eve.welcome with
             | Some (Viewer.Seat 1, Some _, _) -> true
             | _ -> false)
            && eve_p.hand_count = 0
            && List.is_empty eve_p.hand
            && eve_p.library_count = 0
            && List.is_empty eve_p.battlefield
            && List.is_empty eve_p.command
            && not
                 (List.exists eve.log ~f:(fun e ->
                    String.is_substring e.text ~substring:"SecretMiddleBot"))
          in
          alice.close ();
          eve.close ();
          return ok)
    in
    (* 5. M9: Manual human deck import survives restart and invalidates stale Rules deck *)
    let imported = importable_preset () in
    let m9_presets = imported :: presets in
    let mgr_c2_m9 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets:m9_presets
        ~seed_generator:(deterministic_seed_generator ~start:3500 ())
        ()
    in
    let%bind m9_tok =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_c2_m9;
          Room.Manager.flush_all mgr_c2_m9)
        (fun () ->
          let c = connect_client mgr_c2_m9 in
          c.send
            (Protocol.Client_msg.Hello
               { room = "c2-m9"
               ; name = "Alice"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"m9_join" c ~f:(fun c -> Option.is_some c.welcome)
          in
          let tok =
            match c.welcome with
            | Some (Viewer.Seat 0, Some t, _) -> t
            | _ -> failwith "expected seat 0"
          in
          c.send
            (Protocol.Client_msg.Init_rules_mode
               { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
          let%bind () =
            wait_until ~label:"m9_rules" c ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
              | None -> false)
          in
          c.send (Protocol.Client_msg.Load_preset_deck { seq = 2; preset_id = p0.id });
          let%bind () =
            wait_until ~label:"m9_p0" c ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                List.exists rs.seats_readiness ~f:(fun r -> r.seat = 0 && r.deck_valid)
              | None -> false)
          in
          c.send
            (Protocol.Client_msg.Set_rules_mode
               { seq = 3; mode = Protocol.Rules_mode.Manual });
          let%bind () =
            wait_until ~label:"m9_manual" c ~f:(fun c ->
              match c.latest_rules with
              | Some rs -> Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Manual
              | None -> false)
          in
          c.send (Protocol.Client_msg.Load_preset_deck { seq = 4; preset_id = imported.id });
          let%bind () =
            wait_until ~label:"m9_p1" c ~f:(fun c ->
              Option.equal Int.equal c.last_ack_seq (Some 4))
          in
          c.close ();
          return tok)
    in
    let mgr_c2_m9_b =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets:m9_presets
        ~seed_generator:(deterministic_seed_generator ~start:3520 ())
        ()
    in
    let%bind c2_m9_deck_fresh =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_c2_m9_b;
          Room.Manager.flush_all mgr_c2_m9_b)
        (fun () ->
          let c = connect_client mgr_c2_m9_b in
          c.send
            (Protocol.Client_msg.Hello
               { room = "c2-m9"
               ; name = "Alice"
               ; token = Some m9_tok
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"m9_rejoin" c ~f:(fun c -> Option.is_some c.latest_rules)
          in
          c.send
            (Protocol.Client_msg.Set_rules_mode
               { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
          let%bind () =
            wait_until ~label:"m9_back_rules" c ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
              | None -> false)
          in
          let rs = Option.value_exn c.latest_rules in
          let ok =
            List.exists rs.seats_readiness ~f:(fun r ->
              r.seat = 0
              && r.deck_valid
              && Option.equal String.equal r.commander_name (Some imported.commander))
          in
          c.close ();
          return ok)
    in
    (* 6. H2: Failed archival blocks Start_rules_game until storage is writable, then
       retries & succeeds *)
    let h2_data_dir = Filename_unix.temp_dir "quadrille_codex_c2_h2_" "" in
    let h2_rooms_dir = Filename.concat h2_data_dir "rooms" in
    let mgr_c2_h2 =
      Room.Manager.create
        ~data_dir:h2_data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:3600 ())
        ()
    in
    let%bind h2_tok =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr_c2_h2;
          Room.Manager.flush_all mgr_c2_h2)
        (fun () ->
          let c = connect_client mgr_c2_h2 in
          c.send
            (Protocol.Client_msg.Hello
               { room = "c2-h2"
               ; name = "Alice"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"c2_h2_join" c ~f:(fun c -> Option.is_some c.welcome)
          in
          let tok =
            match c.welcome with
            | Some (Viewer.Seat 0, Some t, _) -> t
            | _ -> failwith "expected seat 0"
          in
          c.send
            (Protocol.Client_msg.Init_rules_mode
               { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
          let%bind () =
            wait_until ~label:"c2_h2_mode" c ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
              | None -> false)
          in
          c.send (Protocol.Client_msg.Load_preset_deck { seq = 2; preset_id = p0.id });
          let%bind () =
            wait_until ~label:"c2_h2_deck" c ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                List.exists rs.seats_readiness ~f:(fun r -> r.seat = 0 && r.deck_valid)
              | None -> false)
          in
          c.send
            (Protocol.Client_msg.Fill_bots_and_start_rules
               { seq = 3; engine = Protocol.Bot_engine.Heuristic });
          let%bind _ = keep_opening_hand_and_reach_priority c ~start_seq:4 in
          c.close ();
          return tok)
    in
    (* Corrupt WAL and make h2_rooms_dir read-only so archival fails on reload *)
    let h2_events = Filename.concat h2_rooms_dir "c2-h2.events.jsonl" in
    let%bind orig_h2_wal = Reader.file_contents h2_events in
    let%bind () = Writer.save h2_events ~contents:("{corrupt middle\n" ^ orig_h2_wal) in
    let%bind () = Unix.chmod h2_rooms_dir ~perm:0o555 in
    let%bind c2_h2_blocked, c2_h2_retried_ok =
      Monitor.protect
        ~finally:(fun () -> Unix.chmod h2_rooms_dir ~perm:0o755)
        (fun () ->
          let mgr_c2_h2_b =
            Room.Manager.create
              ~data_dir:h2_data_dir
              ~scryfall
              ~bot_think_delay:Time_ns.Span.zero
              ~presets
              ~seed_generator:(deterministic_seed_generator ~start:3620 ())
              ()
          in
          Monitor.protect
            ~finally:(fun () ->
              let%bind () = Unix.chmod h2_rooms_dir ~perm:0o755 in
              Room.Manager.close_all_bots mgr_c2_h2_b;
              Room.Manager.flush_all mgr_c2_h2_b)
            (fun () ->
              let c = connect_client mgr_c2_h2_b in
              c.send
                (Protocol.Client_msg.Hello
                   { room = "c2-h2"
                   ; name = "Alice"
                   ; token = Some h2_tok
                   ; max_seats = Some 4
                   ; as_spectator = None
                   });
              let%bind () =
                wait_until ~label:"c2_h2_r1" c ~f:(fun c ->
                  match c.latest_rules with
                  | Some { recovery_notice = Some _; _ } -> true
                  | _ -> false)
              in
              (* Attempting to start while archival still fails must be rejected *)
              c.send (Protocol.Client_msg.Start_rules_game { seq = 1; seed = None });
              let%bind () =
                wait_until ~label:"c2_h2_err" c ~f:(fun c -> not (List.is_empty c.errors))
              in
              let blocked =
                List.exists c.errors ~f:(fun (_, m) ->
                  String.is_substring m ~substring:"archive")
              in
              (* Restore write permissions and retry Start_rules_game -> succeeds! *)
              let%bind () = Unix.chmod h2_rooms_dir ~perm:0o755 in
              c.send (Protocol.Client_msg.Start_rules_game { seq = 2; seed = None });
              let%bind () =
                wait_until ~label:"c2_h2_started" c ~f:(fun c ->
                  match c.latest_rules with
                  | Some rs ->
                    Protocol.Rules_game_phase.equal
                      rs.phase
                      Protocol.Rules_game_phase.Active
                  | None -> false)
              in
              c.close ();
              return (blocked, true)))
    in
    printf
      "c2_h1=%b c2_h2_blocked=%b c2_h2_retried=%b c2_h3=%b c2_m6_ver=%b c2_m6_exact=%b \
       c2_m8=%b c2_m9=%b\n"
      c2_h1_survived
      c2_h2_blocked
      c2_h2_retried_ok
      c2_h3_bot_alive
      c2_m6_ver_ok
      c2_m6_exact_ok
      c2_m8_clean_reclaim
      c2_m9_deck_fresh;
    return ());
  [%expect
    {|
    c2_h1=true c2_h2_blocked=true c2_h2_retried=true c2_h3=true c2_m6_ver=true c2_m6_exact=true c2_m8=true c2_m9=true
    |}]
;;

let%test_unit "Cleanup restores the same private choice, then replays the selected \
               physical card"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let module Session = Rules_session in
    let room_code = "cleanup-reconnect" in
    let on_update ~new_logs:_ = () in
    let on_bots_changed () = () in
    (* Three humans give seat 0 a first draw. Identical Islands give us legal duplicate
       names and no copies in other hands. Use only recorded actions so a new session can
       reproduce the pending choice. *)
    let seats =
      List.take Quadrille_rules.Sample_decks.default_pod 3
      |> List.mapi ~f:(fun seat (_, deck) ->
        let deck =
          if seat <> 0
          then deck
          else (
            let island =
              List.find_exn deck.mainboard ~f:(fun c -> String.equal c.name "Island")
            in
            { deck with mainboard = List.init 99 ~f:(fun _ -> island) })
        in
        { Session.Seat_setup.seat
        ; name = sprintf "Seat_%d" seat
        ; deck =
            { Rules_deck.deck
            ; card_art = String.Map.empty
            ; commander_name = deck.commander.name
            ; deck_name = deck.name
            }
        ; bot = None
        })
    in
    let state t viewer = Session.project_rules_state ~viewer ~seats_readiness:[] t in
    let project t viewer =
      Session.project_view_interned ~catalog:(View.Card_catalog.create ()) ~viewer t
    in
    let player (view : View.t) = List.find_exn view.players ~f:(fun p -> p.seat = 0) in
    let apply t seat action =
      apply_current t ~seat action |> Result.ok_or_failwith
    in
    let verify t =
      let journal = Session.export_replay_journal t in
      let report =
        Session.verify_replay_journal ~check_invariants:true journal
        |> Result.ok_or_failwith
      in
      [%test_eq: string] journal.final_event_digest report.digest;
      report.digest
    in
    let rec seek_cleanup t fuel =
      if fuel <= 0 then failwith "Did not reach the first cleanup";
      let%bind () = Session.advance_until_human_or_done t in
      let view, _ = project t (Seat 0) in
      [%test_eq: int] 0 view.active_player;
      let seat = (state t (Seat 0)).awaiting_seat |> Option.value_exn in
      let prompt = (state t (Seat seat)).pending_prompt |> Option.value_exn in
      let continue action =
        apply t seat action;
        seek_cleanup t (fuel - 1)
      in
      match prompt with
      | Priority _ -> continue (Pass { standing_yield = None })
      | Declare_attackers _ -> continue (Declare_attackers { assignments = [] })
      | Declare_blockers _ -> continue (Declare_blockers { assignments = [] })
      | Choose_options { min_choices = 1; max_choices = 1; options; _ } ->
        [%test_eq: Step.t] Cleanup view.step;
        [%test_eq: int] 0 seat;
        [%test_eq: int] 8 (List.length options);
        return options
      | _ ->
        raise_s
          [%message
            "Unexpected decision before cleanup" (prompt : Protocol.Rules_prompt.t)]
    in
    let assert_private t =
      List.iter [ Viewer.Seat 1; Seat 2; Spectator ] ~f:(fun viewer ->
        let rules = state t viewer in
        [%test_eq: int option] (Some 0) rules.awaiting_seat;
        assert (Option.is_none rules.pending_prompt);
        assert (List.is_empty rules.playable_card_ids);
        let view, card_catalog = project t viewer in
        let active = player view in
        [%test_eq: int] 8 active.hand_count;
        assert (List.is_empty active.hand);
        assert (List.is_empty active.revealed_hand_cards);
        assert (List.is_empty active.graveyard);
        let fresh_view =
          Protocol.Server_msg.View
            { version = Session.version t
            ; can_undo = false
            ; ack_seq = None
            ; catalog_reset = true
            ; card_catalog
            ; log_reset = true
            ; view
            ; log = Session.full_log_for_viewer t viewer
            ; events = []
            }
        in
        List.iter [ fresh_view; Rules_state rules ] ~f:(fun msg ->
          let wire = Protocol.encode_server_msg msg in
          assert (not (String.is_substring wire ~substring:"Island"))))
    in
    let%bind session =
      Session.create ~room_code ~seed:514 ~seats ~on_update ~on_bots_changed ()
      >>| Result.ok_or_failwith
    in
    let%bind () = Session.advance_until_human_or_done session in
    List.iter [ 0; 1; 2 ] ~f:(fun seat ->
      Session.set_hold_priority session ~seat true |> Result.ok_or_failwith;
      apply session seat (Choose_option_indices { indices = [ 0 ] }));
    let%bind options = seek_cleanup session 100 in
    let before = state session (Seat 0) in
    let before_view, _ = project session (Seat 0) in
    let hand_ids = List.map (player before_view).hand ~f:(fun obj -> obj.id) in
    [%test_eq: int] 8 (List.length hand_ids);
    assert (not (List.contains_dup options ~compare:String.compare));
    let selected = List.last_exn hand_ids in
    let index =
      List.findi options ~f:(fun _ label ->
        String.is_substring label ~substring:"Island"
        && String.is_suffix label ~suffix:(sprintf "(#%d)" selected))
      |> Option.value_exn
      |> fst
    in
    assert_private session;
    let digest = verify session in
    let persisted =
      Session.export_persisted_state session
      |> Session.Persisted_state.yojson_of_t
      |> Session.Persisted_state.t_of_yojson
    in
    Session.close session;
    let%bind restored =
      Session.restore ~room_code ~persisted ~on_update ~on_bots_changed ()
      >>| Result.ok_or_failwith
    in
    let%bind () = Session.advance_until_human_or_done restored in
    [%test_eq: string] digest (verify restored);
    [%test_eq: Protocol.Rules_state_view.t] before (state restored (Seat 0));
    let restored_view, _ = project restored (Seat 0) in
    [%test_eq: View.t] before_view restored_view;
    assert_private restored;
    let discard = Protocol.Rules_action.Choose_option_indices { indices = [ index ] } in
    assert (Result.is_error (apply_current restored ~seat:1 discard));
    [%test_eq: Protocol.Rules_state_view.t] before (state restored (Seat 0));
    assert_private restored;
    apply restored 0 discard;
    let%bind () = Session.advance_until_human_or_done restored in
    let after, _ = project restored (Seat 0) in
    [%test_eq: int] 1 after.active_player;
    [%test_eq: int list]
      (List.filter hand_ids ~f:(fun id -> id <> selected))
      (List.map (player after).hand ~f:(fun obj -> obj.id));
    let public, _ = project restored Spectator in
    [%test_eq: int] 7 (player public).hand_count;
    assert (List.is_empty (player public).hand);
    [%test_eq: int list]
      [ selected ]
      (List.map (player public).graveyard ~f:(fun obj -> obj.id));
    ignore (verify restored : string);
    Session.close restored;
    return ())
;;

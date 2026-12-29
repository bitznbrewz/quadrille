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

let deterministic_seed_generator ?(start = 2026) () =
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
  ; mutable latest_rules : Protocol.Rules_state_view.t option
  ; mutable rules_synced : bool
  ; mutable last_ack_seq : int option
  ; mutable rules_updates : int
  ; mutable latest_bots : Protocol.Bot_seat_info.t list
  ; mutable log : Visible_log_entry.t list
  ; mutable errors : (int option * string) list
  ; mutable import_results : (int * int) list
  ; mutable welcome : (Viewer.t * string option) option
  ; mutable welcome_max_seats : int option
  }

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
  ; latest_rules = None
  ; rules_synced = true
  ; last_ack_seq = None
  ; rules_updates = 0
  ; latest_bots = []
  ; log = []
  ; errors = []
  ; import_results = []
  ; welcome = None
  ; welcome_max_seats = None
  }
;;

let ack_reached (c : test_client) (seq : int) =
  match c.last_ack_seq with
  | Some s -> s >= seq
  | None -> false
;;

let apply_server_msg (c : test_client) (msg : Protocol.Server_msg.t) =
  match msg with
  | Protocol.Server_msg.Welcome { viewer; token; max_seats; _ } ->
    c.welcome <- Some (viewer, token);
    c.welcome_max_seats <- Some max_seats
  | Protocol.Server_msg.View
      { ack_seq; catalog_reset; card_catalog; log_reset; view; log; _ } ->
    if catalog_reset then Hashtbl.clear c.catalog;
    List.iter card_catalog ~f:(fun (e : Card_catalog_entry.t) ->
      Hashtbl.set c.catalog ~key:e.card_id ~data:e.card);
    if log_reset then c.log <- log else c.log <- c.log @ log;
    c.latest_view <- Some view;
    Option.iter ack_seq ~f:(fun s ->
      c.last_ack_seq
      <- Some
           (match c.last_ack_seq with
            | None -> s
            | Some prev -> Int.max prev s));
    (match c.latest_rules with
     | Some rs
       when Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced ->
       c.rules_synced <- false
     | _ -> ())
  | Protocol.Server_msg.Rules_state rs ->
    c.latest_rules <- Some rs;
    c.rules_synced <- true;
    c.rules_updates <- c.rules_updates + 1
  | Protocol.Server_msg.Bots { bots; _ } -> c.latest_bots <- bots
  | Protocol.Server_msg.Error { seq; message } -> c.errors <- c.errors @ [ seq, message ]
  | Protocol.Server_msg.Import_result { seq; imported_cards; _ } ->
    c.import_results <- c.import_results @ [ seq, imported_cards ]
  | Protocol.Server_msg.Compile_missing_progress _
  | Protocol.Server_msg.Compile_missing_result _
  | Protocol.Server_msg.Engine_upgrade_result _ -> ()
  | Protocol.Server_msg.Log { entries } -> c.log <- c.log @ entries
  | Protocol.Server_msg.Payment_preview _
  | Protocol.Server_msg.Pong _ -> ()
;;

let wait_until ?(timeout_sec = 5.0) ?(label = "") ?(require_synced = true) (c : test_client) ~f =
  let open Async in
  let rec loop () =
    if ((not require_synced) || c.rules_synced) && f c
    then return ()
    else (
      match%bind Clock_ns.with_timeout (Time_ns.Span.of_sec timeout_sec) (Pipe.read c.reader) with
      | `Timeout ->
        failwithf
          "Timed out waiting for expected server state (%s) [rules_synced=%b last_ack=%s errors=%s]"
          label
          c.rules_synced
          (Sexp.to_string ([%sexp_of: int option] c.last_ack_seq))
          (Sexp.to_string ([%sexp_of: (int option * string) list] c.errors))
          ()
      | `Result `Eof -> failwith "Server closed connection unexpectedly"
      | `Result (`Ok msg) ->
        apply_server_msg c msg;
        loop ())
  in
  loop ()
;;

let drain_now (c : test_client) =
  let open Async in
  let rec loop () =
    match Pipe.read_now c.reader with
    | `Ok msg ->
      apply_server_msg c msg;
      loop ()
    | `Nothing_available | `Eof -> ()
  in
  loop ()
;;

let find_play_land_choice (rs : Protocol.Rules_state_view.t) =
  match rs.pending_prompt with
  | Some (Protocol.Rules_prompt.Priority { choices }) ->
    List.find_map choices ~f:(fun ch ->
      match ch.kind with
      | Protocol.Rules_legal_choice.Play_land { card_id; card_name } ->
        Some (ch.index, card_id, card_name)
      | _ -> None)
  | _ -> None
;;

let has_play_land_choice (rs : Protocol.Rules_state_view.t) =
  Option.is_some (find_play_land_choice rs)
;;

let%test_unit "Manual decks stay out of rules state until rules mode is enabled" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let data_dir = Filename_unix.temp_dir "quadrille_manual_readiness_" "" in
    let preset = List.hd_exn (sample_presets ()) in
    let engine_upgrade_config =
      Engine_upgrade.Config.create
        ~webhook_url:"https://example.invalid/upgrade"
        ~hmac_secret:(String.make 32 'x')
        ()
      |> Or_error.ok_exn
    in
    let mgr =
      Room.Manager.create
        ~data_dir
        ~scryfall:(offline_scryfall ~data_dir)
        ~presets:[ preset ]
        ~engine_upgrade_config
        ~allow_seated_engine_upgrade:true
        ~seed_generator:(deterministic_seed_generator ())
        ()
    in
    let host = connect_client mgr in
    let spectator = connect_client mgr in
    let state c = Option.value_exn c.latest_rules in
    let join c name ~watch =
      c.send
        (Hello
           { room = "manual-readiness"
           ; name
           ; token = None
           ; max_seats = Some 4
           ; as_spectator = Some watch
           });
      wait_until ~label:name c ~f:(fun c -> Option.is_some c.latest_rules)
    in
    let lobby_coverage c =
      let%map () =
        wait_until c ~f:(fun c -> Protocol.Rules_mode.equal (state c).mode Rules_enforced)
      in
      let rs = state c in
      assert ((not rs.can_start) && Option.is_some rs.start_blocker);
      let seat = List.find_exn rs.seats_readiness ~f:(fun r -> r.seat = 0) in
      assert seat.deck_valid;
      Option.value_exn seat.coverage
    in
    Monitor.protect
      ~finally:(fun () ->
        host.close ();
        spectator.close ();
        Room.Manager.flush_all mgr)
      (fun () ->
        let%bind () = join host "Host" ~watch:false in
        let empty = state host in
        assert (
          Protocol.Rules_mode.equal empty.mode Manual
          && List.is_empty empty.seats_readiness);
        let updates = host.rules_updates in
        host.send (Load_preset_deck { seq = 1; preset_id = preset.id });
        let%bind () =
          wait_until host ~f:(fun c ->
            c.rules_updates > updates && not (List.is_empty c.import_results))
        in
        [%test_eq: Protocol.Rules_state_view.t] empty (state host);
        let%bind () = join spectator "Watcher" ~watch:true in
        [%test_eq: Protocol.Rules_state_view.t] empty (state spectator);
        host.send (Set_rules_mode { seq = 2; mode = Rules_enforced });
        let%bind own = lobby_coverage host in
        let%map watched = lobby_coverage spectator in
        assert (own.total_unique > 0 && own.upgrade_webhook_configured);
        [%test_eq: Protocol.Deck_coverage_summary.t]
          { own with upgrade_webhook_configured = false }
          watched))
;;

let%test_unit "Fill bots shuffles both deck sources and prefers distinct commanders" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let presets = Bot_decks.load_presets () in
    let pod, text =
      List.partition_tf presets ~f:(fun p ->
        match p.kind with
        | `Pod_deck _ -> true
        | `Text_deck _ -> false)
    in
    let host = List.hd_exn pod in
    let text_commanders = String.Set.of_list (List.map text ~f:(fun p -> p.commander)) in
    let module Catalog = Quadrille_core.Catalog in
    let catalog =
      Catalog.load_sexp_file "../../catalogs/edh_staples.sexp" |> Or_error.ok_exn
    in
    let custom_resolver names =
      (* Preserve the commanders' costs and basic land subtypes for deck validation. *)
      let cards =
        List.filter_map names ~f:(fun name ->
          match Catalog.find catalog name with
          | Some c when Set.mem text_commanders name || Catalog.Entry.is_basic_land c ->
            let type_line =
              Quadrille_core.Card_metadata.Type_line.to_string
                { supertypes = c.supertypes; card_types = c.card_types; subtypes = c.subtypes }
            in
            let mana_cost = Quadrille_core.Mana.Cost.to_string c.mana_cost in
            Some (name, Card_ref.simple ~type_line ~mana_cost name)
          | _ -> None)
        |> String.Map.of_alist_exn
      in
      return (cards, [])
    in
    let draw ?(as_spectator = false) ?presets seed =
      let bot_count = if as_spectator then 4 else 3 in
      let data_dir = Filename_unix.temp_dir "quadrille_rules_draw_" "" in
      let scryfall = Scryfall.create ~cache_dir:data_dir ~custom_resolver () in
      let mgr =
        Room.Manager.create
          ~data_dir
          ~scryfall
          ?presets
          ~seed_generator:(fun () -> seed)
          ()
      in
      let human = connect_client mgr in
      Monitor.protect
        ~finally:(fun () ->
          human.close ();
          Room.Manager.close_all_bots mgr;
          Room.Manager.flush_all mgr)
        (fun () ->
          human.send
            (Protocol.Client_msg.Hello
               { room = "draw"
               ; name = "Host"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = Some as_spectator
               });
          let%bind () = wait_until human ~f:(fun c -> Option.is_some c.latest_rules) in
          human.send
            (Protocol.Client_msg.Init_rules_mode { seq = 1; mode = Rules_enforced });
          let%bind () = wait_until human ~f:(fun c -> ack_reached c 1) in
          let%bind () =
            if as_spectator
            then return ()
            else (
              human.send
                (Protocol.Client_msg.Load_preset_deck { seq = 2; preset_id = host.id });
              wait_until human ~f:(fun c -> not (List.is_empty c.import_results)))
          in
          human.send
            (Protocol.Client_msg.Fill_bots_and_start_rules { seq = 3; engine = Heuristic });
          let%map () =
            wait_until ~label:"randomized_fill" human ~f:(fun c ->
              ack_reached c 3 && List.length c.latest_bots = bot_count)
          in
          let state = Option.value_exn human.latest_rules in
          assert (Protocol.Rules_game_phase.equal state.phase Active);
          let commanders =
            List.filter_map state.seats_readiness ~f:(fun seat ->
              assert seat.deck_valid;
              if seat.is_bot then seat.commander_name else None)
          in
          let personas = List.map human.latest_bots ~f:(fun bot -> bot.persona) in
          assert (List.length commanders = bot_count);
          assert (not (List.contains_dup personas ~compare:Protocol.Bot_persona.compare));
          commanders, personas)
    in
    (* Keep the seeded draws stable as new text decks are added. The spectator game below
       uses the full default catalog. *)
    let unsupported, supported =
      List.partition_tf text ~f:(fun p ->
        List.mem [ "Aesi, Tyrant of Gyre Strait"; "Prosper, Tome-Bound" ]
          p.commander ~equal:String.equal)
    in
    assert (List.length unsupported = 2);
    (* Use the same two commander fixtures regardless of directory order.
       The mock resolver above preserves printed costs but omits rules text,
       including colored mana symbols in abilities. *)
    let fixtures =
      List.map [ "deck_aurelia_boros_aggro"; "deck_grand_arbiter_azorius_control" ]
        ~f:(fun id -> List.find_exn supported ~f:(fun p -> String.equal id p.id))
    in
    let pool = pod @ fixtures in
    let%bind draws =
      Deferred.List.map (List.range 1 9) ~how:`Sequential ~f:(draw ~presets:pool)
    in
    let%bind replay = draw ~presets:pool 1 in
    assert ([%equal: string list * Protocol.Bot_persona.t list] replay (List.hd_exn draws));
    let decks, personas = List.unzip draws in
    let in_pool pool name =
      List.exists pool ~f:(fun (p : Bot_decks.Preset.t) -> String.equal p.commander name)
    in
    List.iter decks ~f:(fun commanders ->
      assert (
        not (List.contains_dup (host.commander :: commanders) ~compare:String.compare)));
    [%test_eq: string list]
      (List.concat decks |> List.dedup_and_sort ~compare:String.compare)
      (List.tl_exn pool
       |> List.map ~f:(fun p -> p.commander)
       |> List.sort ~compare:String.compare);
    (* Three other pod commanders could fill every seat. Both sources must still win the
       first seat across seeds, so neither can be a reserve tier. *)
    let first_picks = List.map decks ~f:List.hd_exn in
    assert (List.exists first_picks ~f:(in_pool pod));
    assert (List.exists first_picks ~f:(in_pool text));
    let varied lists ~compare =
      let sets = List.map lists ~f:(List.sort ~compare) in
      List.length (List.dedup_and_sort sets ~compare:(List.compare compare)) > 1
    in
    assert (varied decks ~compare:String.compare);
    assert (varied personas ~compare:Protocol.Bot_persona.compare);
    assert (
      List.for_all Protocol.Bot_persona.all ~f:(fun p ->
        List.mem (List.concat personas) p ~equal:Protocol.Bot_persona.equal));
    let%bind all_bots, _ = draw ~as_spectator:true 42 in
    assert (not (List.contains_dup all_bots ~compare:String.compare));
    assert (List.for_all all_bots ~f:(in_pool presets));
    let first = List.nth_exn pod 1 in
    let second = List.nth_exn pod 2 in
    let%bind strict, _ = draw ~presets:(host :: first :: unsupported) 42 in
    [%test_eq: string list] strict [ first.commander; host.commander; first.commander ];
    let third = List.hd_exn fixtures in
    let invalid =
      { third with
        id = "invalid"
      ; commander = "Unresolvable Commander"
      ; kind = `Text_deck "Commander:\n1 Unresolvable Commander\n\nDeck:\n99 Forest\n"
      }
    in
    let%bind distinct, _ =
      draw
        ~presets:[ host; invalid; first; { first with id = "duplicate" }; second; third ]
        42
    in
    [%test_eq: string list]
      (List.sort distinct ~compare:String.compare)
      (List.sort
         [ first.commander; second.commander; third.commander ]
         ~compare:String.compare);
    let%map scarce, _ = draw ~presets:[ host; first ] 42 in
    [%test_eq: string list] scarce [ first.commander; host.commander; first.commander ])
;;

let%expect_test "Rules-Enforced end-to-end: lobby, Fill_bots_and_start_rules, land play, cheat rejection, hidden-info isolation, multi-turn bot play, hold priority & standing yield" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_rules_mode_" "" in
    let scryfall = offline_scryfall ~data_dir in
    let presets = sample_presets () in
    let mgr =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ~start:42 ())
        ()
    in
    let human = connect_client mgr in
    let spectator = connect_client mgr in
    Monitor.protect
      ~finally:(fun () ->
        human.close ();
        spectator.close ();
        Room.Manager.close_all_bots mgr;
        Room.Manager.flush_all mgr)
      (fun () ->
        (* 1. Human joins room and switches to Rules_enforced *)
        human.send
          (Protocol.Client_msg.Hello
             { room = "rules_pod"
             ; name = "Alice"
             ; token = None
             ; max_seats = Some 4
             ; as_spectator = None
             });
        let%bind () =
          wait_until human ~f:(fun c ->
            Option.is_some c.welcome
            && Option.is_some c.latest_view
            && Option.is_some c.latest_rules)
        in
        let human_seat =
          match human.welcome with
          | Some (Viewer.Seat s, _) -> s
          | _ -> failwith "expected human to get a seat"
        in
        let init_mode = (Option.value_exn human.latest_rules).mode in
        printf "initial_seat=%d initial_mode=%s\n"
          human_seat
          (Sexp.to_string (Protocol.Rules_mode.sexp_of_t init_mode));
        (* Spectator also joins *)
        spectator.send
          (Protocol.Client_msg.Hello
             { room = "rules_pod"
             ; name = "Watcher"
             ; token = None
             ; max_seats = None
             ; as_spectator = Some true
             });
        let%bind () =
          wait_until spectator ~f:(fun c ->
            Option.is_some c.welcome && Option.is_some c.latest_rules)
        in
        (* Switch to Rules_enforced *)
        human.send
          (Protocol.Client_msg.Set_rules_mode
             { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
        let%bind () =
          wait_until human ~f:(fun c ->
            match c.latest_rules with
            | Some rs -> Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
            | None -> false)
        in
        (* Attempting Fill_bots_and_start_rules before loading a deck returns a clear error *)
        human.send
          (Protocol.Client_msg.Fill_bots_and_start_rules
             { seq = 2; engine = Protocol.Bot_engine.Heuristic });
        let%bind () =
          wait_until human ~f:(fun c ->
            List.exists c.errors ~f:(fun (s, _) -> [%equal: int option] s (Some 2)))
        in
        let no_deck_err =
          List.find_map_exn human.errors ~f:(fun (s, msg) ->
            if [%equal: int option] s (Some 2) then Some msg else None)
        in
        printf "start_without_deck_err=%s\n" no_deck_err;
        (* 2. Load a preset deck for Alice *)
        let first_preset = List.hd_exn presets in
        human.send (Protocol.Client_msg.Load_preset_deck { seq = 3; preset_id = first_preset.id });
        let%bind () =
          wait_until human ~f:(fun c ->
            List.exists c.import_results ~f:(fun (s, _) -> s = 3)
            &&
            match c.latest_rules with
            | Some rs ->
              List.exists rs.seats_readiness ~f:(fun r -> r.seat = human_seat && r.deck_valid)
            | None -> false)
        in
        (* 3. Fill bots and start rules game -> enters opening hand mulligan prompt *)
        human.send
          (Protocol.Client_msg.Fill_bots_and_start_rules
             { seq = 4; engine = Protocol.Bot_engine.Heuristic });
        let%bind () =
          wait_until human ~f:(fun c ->
            match c.latest_rules with
            | Some rs ->
              Protocol.Rules_game_phase.equal rs.phase Protocol.Rules_game_phase.Active
              && [%equal: int option] rs.awaiting_seat (Some human_seat)
              && Option.is_some rs.pending_prompt
            | None -> false)
        in
        let rs_opening = Option.value_exn human.latest_rules in
        (match rs_opening.pending_prompt with
         | Some
             (Protocol.Rules_prompt.Opening_hand
                { stage = Decide
                ; mulligans_taken = 0
                ; next_mulligan_free = true
                ; can_mulligan = true
                ; bottom_count = 0
                ; hand_card_ids
                }) ->
           assert (List.length hand_card_ids = 7);
           assert (List.length rs_opening.mulligan_status = 4)
         | other ->
           failwithf
             "Expected initial Opening_hand Decide prompt, got %s"
             (Sexp.to_string ([%sexp_of: Protocol.Rules_prompt.t option] other))
             ());
        (* Keep opening hand and reach Turn 1 Main 1 Priority. *)
        human.send
          (Protocol.Client_msg.Rules_action
             { seq = 5
             ; decision_id = decision_id human
             ; action = Protocol.Rules_action.Choose_option_indices { indices = [ 0 ] }
             });
        let%bind () =
          wait_until ~label:"post_keep_priority" human ~f:(fun c ->
            ack_reached c 5
            &&
            match c.latest_rules with
            | Some rs ->
              Protocol.Rules_game_phase.equal rs.phase Protocol.Rules_game_phase.Active
              && [%equal: int option] rs.awaiting_seat (Some human_seat)
              &&
              (match rs.pending_prompt with
               | Some (Protocol.Rules_prompt.Priority _) -> true
               | _ -> false)
            | None -> false)
        in
        let rs_start = Option.value_exn human.latest_rules in
        assert (List.is_empty rs_start.mulligan_status);
        let view_start = Option.value_exn human.latest_view in
        let is_priority_prompt =
          match rs_start.pending_prompt with
          | Some (Protocol.Rules_prompt.Priority _) -> true
          | _ -> false
        in
        printf
          "active=%b awaiting_human=%b is_priority=%b playable_nonempty=%b castable_matches=%b auto_passes_gt_0=%b step=%s\n"
          (Protocol.Rules_game_phase.equal rs_start.phase Protocol.Rules_game_phase.Active)
          ([%equal: int option] rs_start.awaiting_seat (Some human_seat))
          is_priority_prompt
          (not (List.is_empty rs_start.playable_card_ids))
          ([%equal: int list] view_start.castable_ids rs_start.playable_card_ids)
          (rs_start.auto_passes_compressed > 0)
          (Step.to_string view_start.step);
        (* Check spectator hidden-info isolation: spectator NEVER gets pending_prompt or playable_card_ids or opponent hands *)
        let%bind () =
          wait_until spectator ~f:(fun c ->
            match c.latest_rules, c.latest_view with
            | Some rs, Some v ->
              Protocol.Rules_game_phase.equal rs.phase Protocol.Rules_game_phase.Active
              && [%equal: int option] rs.awaiting_seat (Some human_seat)
              && List.length v.players = 4
            | _ -> false)
        in
        let spec_rs = Option.value_exn spectator.latest_rules in
        let spec_view = Option.value_exn spectator.latest_view in
        let spec_sees_any_hand =
          List.exists spec_view.players ~f:(fun p -> not (List.is_empty p.hand))
        in
        printf
          "spectator_prompt_hidden=%b spectator_playable_empty=%b spectator_hands_hidden=%b\n"
          (Option.is_none spec_rs.pending_prompt)
          (List.is_empty spec_rs.playable_card_ids)
          (not spec_sees_any_hand);
        (* 4. Verify manual cheat commands are rejected while Chat works *)
        let sample_hand_id =
          let me = List.find_exn view_start.players ~f:(fun p -> p.seat = human_seat) in
          (List.hd_exn me.hand).id
        in
        human.send
          (Protocol.Client_msg.Command
             { seq = 6
             ; command =
                 Quadrille_table.Command.Move_object
                   { object_id = sample_hand_id
                   ; destination = Zone_destination.Battlefield { seat = human_seat; position = None }
                   ; face_down = None
                   }
             });
        human.send
          (Protocol.Client_msg.Command
             { seq = 7
             ; command = Quadrille_table.Command.Cast { object_id = sample_hand_id; targets = [] }
             });
        let%bind () =
          wait_until human ~f:(fun c ->
            List.exists c.errors ~f:(fun (s, _) -> [%equal: int option] s (Some 6))
            && List.exists c.errors ~f:(fun (s, _) -> [%equal: int option] s (Some 7)))
        in
        let err5 =
          List.find_map_exn human.errors ~f:(fun (s, m) ->
            if [%equal: int option] s (Some 6) then Some m else None)
        in
        printf "cheat_rejected=%b\n" (String.is_substring err5 ~substring:"Rules-Enforced mode is active");
        human.send
          (Protocol.Client_msg.Command
             { seq = 8; command = Quadrille_table.Command.Chat { message = "Good luck everyone!" } });
        let%bind () =
          wait_until human ~f:(fun c ->
            List.exists c.log ~f:(fun e ->
              Log_kind.equal e.kind Log_kind.Chat
              && String.is_substring e.text ~substring:"Good luck everyone!"))
        in
        printf "chat_allowed=true\n";
        (* 5. Play a land on the first turn where Alice has a land in hand *)
        let next_seq = ref 10 in
        let alloc_seq () =
          let s = !next_seq in
          incr next_seq;
          s
        in
        let send_action action =
          let s = alloc_seq () in
          human.send (Protocol.Client_msg.Rules_action { seq = s; decision_id = decision_id human; action });
          s
        in
        (* Helper: advance until human has a Play_land choice (usually Turn 1 Main1 right now!) *)
        let rec ensure_land_choice attempts =
          let rs = Option.value_exn human.latest_rules in
          match find_play_land_choice rs with
          | Some hit -> return hit
          | None ->
            if attempts <= 0
            then failwith "Expected a Play_land choice within first few turns"
            else (
              let sent_seq =
                match rs.pending_prompt with
                | Some (Protocol.Rules_prompt.Priority _) ->
                  Some (send_action (Protocol.Rules_action.Pass { standing_yield = None }))
                | Some (Declare_attackers _) ->
                  Some
                    (send_action
                       (Protocol.Rules_action.Declare_attackers { assignments = [] }))
                | Some (Declare_blockers _) ->
                  Some
                    (send_action
                       (Protocol.Rules_action.Declare_blockers { assignments = [] }))
                | Some (Choose_options { min_choices; _ }) ->
                  Some
                    (send_action
                       (Protocol.Rules_action.Choose_option_indices
                          { indices = List.init min_choices ~f:Fn.id }))
                | Some (Opening_hand { stage; bottom_count; _ }) ->
                  let indices =
                    match stage with
                    | Decide -> [ 0 ]
                    | Bottom -> List.init bottom_count ~f:Fn.id
                  in
                  Some (send_action (Protocol.Rules_action.Choose_option_indices { indices }))
                | None -> None
              in
              let%bind () =
                wait_until ~label:"ensure_land_choice" human ~f:(fun c ->
                  Option.value_map sent_seq ~default:true ~f:(ack_reached c)
                  &&
                  match c.latest_rules with
                  | Some rs' ->
                    [%equal: int option] rs'.awaiting_seat (Some human_seat)
                    && Option.is_some rs'.pending_prompt
                  | None -> false)
              in
              ensure_land_choice (attempts - 1))
        in
        let%bind land_choice_idx, land_card_id, _land_name = ensure_land_choice 12 in
        (* Hold priority so Alice stays in the same Main phase even if she has no 1-drop spells *)
        let hold_on_seq = alloc_seq () in
        human.send
          (Protocol.Client_msg.Set_rules_hold_priority
             { seq = hold_on_seq; hold_priority = true });
        let%bind () =
          wait_until ~label:"hold_priority_on" human ~f:(fun c ->
            ack_reached c hold_on_seq
            &&
            match c.latest_rules with
            | Some rs -> rs.my_hold_priority
            | None -> false)
        in
        let hold_meta_ok =
          List.exists (Option.value_exn human.latest_rules).players_meta ~f:(fun pm ->
            pm.seat = human_seat && pm.hold_priority)
        in
        printf "hold_priority_enabled=%b\n" hold_meta_ok;
        let view_before_land = Option.value_exn human.latest_view in
        let land_turn = view_before_land.turn_number in
        let bf_before =
          let me = List.find_exn view_before_land.players ~f:(fun p -> p.seat = human_seat) in
          List.length me.battlefield
        in
        let land_seq =
          send_action (Protocol.Rules_action.Choose_legal_index { index = land_choice_idx })
        in
        let%bind () =
          wait_until ~label:"land_entered_bf" human ~f:(fun c ->
            ack_reached c land_seq
            &&
            match c.latest_view, c.latest_rules with
            | Some v, Some rs ->
              let me = List.find_exn v.players ~f:(fun p -> p.seat = human_seat) in
              List.length me.battlefield > bf_before
              && [%equal: int option] rs.awaiting_seat (Some human_seat)
              && Option.is_some rs.pending_prompt
            | _ -> false)
        in
        let view_after_land = Option.value_exn human.latest_view in
        let rs_after_land = Option.value_exn human.latest_rules in
        let me_after_land =
          List.find_exn view_after_land.players ~f:(fun p -> p.seat = human_seat)
        in
        let land_obj =
          List.find_exn me_after_land.battlefield ~f:(fun o -> o.id = land_card_id)
        in
        let land_in_bottom_lane =
          Float.(land_obj.position.y >= 2.7 && land_obj.position.x >= 0.2 && land_obj.position.x <= 10.8)
        in
        printf
          "land_entered_bf=%b same_turn=%b stack_empty=%b land_lane_ok=%b second_land_disallowed=%b\n"
          true
          (view_after_land.turn_number = land_turn)
          (List.is_empty view_after_land.stack)
          land_in_bottom_lane
          (not (has_play_land_choice rs_after_land));
        (* Turn hold_priority back off so normal auto-passing resumes *)
        let hold_off_seq = alloc_seq () in
        human.send
          (Protocol.Client_msg.Set_rules_hold_priority
             { seq = hold_off_seq; hold_priority = false });
        let%bind () =
          wait_until ~label:"hold_priority_off" human ~f:(fun c ->
            ack_reached c hold_off_seq
            &&
            match c.latest_rules with
            | Some rs -> not rs.my_hold_priority
            | None -> false)
        in
        (* 7. Test Set_rules_standing_yield (Some Until_my_turn): immediately passes & advances through bots *)
        let turn_before_yield = (Option.value_exn human.latest_view).turn_number in
        let seen_yield_active = ref false in
        let yield_seq = alloc_seq () in
        human.send
          (Protocol.Client_msg.Set_rules_standing_yield
             { seq = yield_seq
             ; standing_yield = Some Protocol.Rules_standing_yield.Until_my_turn
             });
        let rec wait_yield_to_next_turn ~required_seq attempts =
          let%bind () =
            wait_until ~label:"standing_yield" human ~f:(fun c ->
              (match c.latest_rules with
               | Some rs ->
                 if [%equal: Protocol.Rules_standing_yield.t option]
                      rs.my_standing_yield
                      (Some Protocol.Rules_standing_yield.Until_my_turn)
                 then seen_yield_active := true
               | None -> ());
              ack_reached c required_seq
              &&
              match c.latest_rules, c.latest_view with
              | Some rs, Some v ->
                (match rs.phase with
                 | Protocol.Rules_game_phase.Finished _ -> true
                 | Active ->
                   [%equal: int option] rs.awaiting_seat (Some human_seat)
                   && Option.is_some rs.pending_prompt
                   && ((v.turn_number > turn_before_yield && v.active_player = human_seat)
                       || not
                            (match rs.pending_prompt with
                             | Some (Protocol.Rules_prompt.Priority _) -> true
                             | _ -> false))
                 | Lobby -> false)
              | _ -> false)
          in
          let rs = Option.value_exn human.latest_rules in
          let v = Option.value_exn human.latest_view in
          match rs.phase with
          | Protocol.Rules_game_phase.Finished _ | Lobby -> return ()
          | Active ->
            if v.turn_number > turn_before_yield && v.active_player = human_seat
            then return ()
            else if attempts <= 0
            then failwith "Exceeded intermediate prompt limit during standing yield"
            else (
              let next_required_seq =
                match rs.pending_prompt with
                | Some (Declare_attackers _) ->
                  send_action (Protocol.Rules_action.Declare_attackers { assignments = [] })
                | Some (Declare_blockers _) ->
                  send_action (Protocol.Rules_action.Declare_blockers { assignments = [] })
                | Some (Choose_options { min_choices; _ }) ->
                  send_action
                    (Protocol.Rules_action.Choose_option_indices
                       { indices = List.init min_choices ~f:Fn.id })
                | Some (Opening_hand { stage; bottom_count; _ }) ->
                  let indices =
                    match stage with
                    | Decide -> [ 0 ]
                    | Bottom -> List.init bottom_count ~f:Fn.id
                  in
                  send_action (Protocol.Rules_action.Choose_option_indices { indices })
                | Some (Priority _) | None ->
                  send_action
                    (Protocol.Rules_action.Pass
                       { standing_yield = Some Protocol.Rules_standing_yield.Until_my_turn })
              in
              wait_yield_to_next_turn ~required_seq:next_required_seq (attempts - 1))
        in
        let%bind () = wait_yield_to_next_turn ~required_seq:yield_seq 12 in
        printf
          "standing_yield_observed=%b advanced_to_next_human_turn=%b yield_cleared_on_turn=%b\n"
          !seen_yield_active
          ((Option.value_exn human.latest_view).turn_number > turn_before_yield)
          (Option.is_none (Option.value_exn human.latest_rules).my_standing_yield);
        (* 8. Advance several more turns so bots cast spells & enter combat *)
        let target_turn = (Option.value_exn human.latest_view).turn_number + 4 in
        let rec play_until_turn () =
          let rs = Option.value_exn human.latest_rules in
          let v = Option.value_exn human.latest_view in
          match rs.phase with
          | Protocol.Rules_game_phase.Finished _ -> return ()
          | Lobby -> return ()
          | Active ->
            if v.turn_number >= target_turn
            then return ()
            else (
              let sent_seq =
                match rs.pending_prompt with
                | Some (Protocol.Rules_prompt.Priority _) ->
                  (match find_play_land_choice rs with
                   | Some (idx, _, _) ->
                     Some (send_action (Protocol.Rules_action.Choose_legal_index { index = idx }))
                   | None ->
                     Some
                       (send_action
                          (Protocol.Rules_action.Pass
                             { standing_yield = Some Protocol.Rules_standing_yield.Until_my_turn })))
                | Some (Declare_attackers _) ->
                  Some
                    (send_action
                       (Protocol.Rules_action.Declare_attackers { assignments = [] }))
                | Some (Declare_blockers _) ->
                  Some
                    (send_action
                       (Protocol.Rules_action.Declare_blockers { assignments = [] }))
                | Some (Choose_options { min_choices; _ }) ->
                  Some
                    (send_action
                       (Protocol.Rules_action.Choose_option_indices
                          { indices = List.init min_choices ~f:Fn.id }))
                | Some (Opening_hand { stage; bottom_count; _ }) ->
                  let indices =
                    match stage with
                    | Decide -> [ 0 ]
                    | Bottom -> List.init bottom_count ~f:Fn.id
                  in
                  Some (send_action (Protocol.Rules_action.Choose_option_indices { indices }))
                | None -> None
              in
              let%bind () =
                wait_until ~label:"play_until_turn" human ~f:(fun c ->
                  Option.value_map sent_seq ~default:true ~f:(ack_reached c)
                  &&
                  match c.latest_rules with
                  | Some rs' ->
                    (match rs'.phase with
                     | Protocol.Rules_game_phase.Finished _ -> true
                     | Active ->
                       [%equal: int option] rs'.awaiting_seat (Some human_seat)
                       && Option.is_some rs'.pending_prompt
                     | Lobby -> false)
                  | None -> false)
              in
              play_until_turn ())
        in
        let%bind () = play_until_turn () in
        drain_now human;
        let final_view = Option.value_exn human.latest_view in
        let bot_spell_or_land =
          List.exists human.log ~f:(fun e ->
            (match e.actor with
             | Some s -> s <> human_seat
             | None -> false)
            && (String.is_substring e.text ~substring:" casts "
                || String.is_substring e.text ~substring:" plays "))
        in
        let any_resolution =
          List.exists human.log ~f:(fun e ->
            String.is_substring e.text ~substring:"Resolves:")
        in
        let any_bot_board_presence =
          List.exists final_view.players ~f:(fun p ->
            p.seat <> human_seat && not (List.is_empty p.battlefield))
        in
        (* Hidden-info check on draws: opponents' draw logs MUST be exactly "<name> draws a card." *)
        let opponent_draw_leaked =
          List.exists human.log ~f:(fun e ->
            match e.actor with
            | Some s when s <> human_seat ->
              String.is_substring e.text ~substring:" draws "
              && not (String.is_suffix e.text ~suffix:" draws a card.")
            | _ -> false)
        in
        let human_draw_revealed =
          List.exists human.log ~f:(fun e ->
            match e.actor with
            | Some s when s = human_seat ->
              String.is_substring e.text ~substring:" draws "
              && not (String.is_suffix e.text ~suffix:" draws a card.")
            | _ -> false)
        in
        (* Check that spectator NEVER sees Alice's drawn card names either! *)
        drain_now spectator;
        let spectator_draw_leaked =
          List.exists spectator.log ~f:(fun e ->
            String.is_substring e.text ~substring:" draws "
            && not (String.is_suffix e.text ~suffix:" draws a card."))
        in
        printf
          "multi_turn_ok=%b bot_acted=%b spell_resolved=%b bot_permanents=%b opp_draw_leaked=%b human_draw_private=%b spec_draw_leaked=%b\n"
          (final_view.turn_number >= target_turn
           || not
                (Protocol.Rules_game_phase.equal
                   (Option.value_exn human.latest_rules).phase
                   Protocol.Rules_game_phase.Active))
          bot_spell_or_land
          any_resolution
          any_bot_board_presence
          opponent_draw_leaked
          human_draw_revealed
          spectator_draw_leaked;
        return ()));
  [%expect
    {|
    initial_seat=0 initial_mode=Manual
    start_without_deck_err=Load a deck (or pick a preset) for your seat before starting.
    active=true awaiting_human=true is_priority=true playable_nonempty=true castable_matches=true auto_passes_gt_0=true step=Main 1
    spectator_prompt_hidden=true spectator_playable_empty=true spectator_hands_hidden=true
    cheat_rejected=true
    chat_allowed=true
    hold_priority_enabled=true
    land_entered_bf=true same_turn=true stack_empty=true land_lane_ok=true second_land_disallowed=true
    standing_yield_observed=true advanced_to_next_human_turn=true yield_cleared_on_turn=true
    multi_turn_ok=true bot_acted=true spell_resolved=true bot_permanents=true opp_draw_leaked=false human_draw_private=true spec_draw_leaked=false
    |}]
;;

let%expect_test "Rules-Enforced Add_bot + Start_rules_game with deterministic seed + Control_bot Pause/Resume" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_rules_seed_" "" in
    let scryfall = offline_scryfall ~data_dir in
    let presets = sample_presets () in
    let mgr =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ())
        ()
    in
    let human = connect_client mgr in
    Monitor.protect
      ~finally:(fun () ->
        human.close ();
        Room.Manager.close_all_bots mgr;
        Room.Manager.flush_all mgr)
      (fun () ->
        human.send
          (Protocol.Client_msg.Hello
             { room = "seeded_pod"
             ; name = "Bob"
             ; token = None
             ; max_seats = Some 4
             ; as_spectator = None
             });
        let%bind () =
          wait_until human ~f:(fun c ->
            Option.is_some c.welcome && Option.is_some c.latest_rules)
        in
        human.send
          (Protocol.Client_msg.Set_rules_mode
             { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
        let%bind () =
          wait_until human ~f:(fun c ->
            match c.latest_rules with
            | Some rs -> Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
            | None -> false)
        in
        let p0 = List.nth_exn presets 0 in
        let p1 = List.nth_exn presets 1 in
        let p2 = List.nth_exn presets 2 in
        let p3 = List.nth_exn presets 3 in
        human.send (Protocol.Client_msg.Load_preset_deck { seq = 2; preset_id = p0.id });
        let%bind () =
          wait_until human ~f:(fun c ->
            List.exists c.import_results ~f:(fun (s, _) -> s = 2))
        in
        (* Add 3 Rules-lobby bots explicitly via Add_bot *)
        List.iteri
          [ p1, Protocol.Bot_persona.Archenemy
          ; p2, Protocol.Bot_persona.Politician
          ; p3, Protocol.Bot_persona.Control
          ]
          ~f:(fun i (preset, persona) ->
            human.send
              (Protocol.Client_msg.Add_bot
                 { seq = 10 + i
                 ; name = None
                 ; persona
                 ; engine = Protocol.Bot_engine.Heuristic
                 ; deck = Protocol.Bot_deck_source.Preset { preset_id = preset.id }
                 ; spark_host = None
                 }));
        let%bind () =
          wait_until human ~f:(fun c ->
            match c.latest_rules with
            | Some rs -> rs.can_start && List.length rs.seats_readiness = 4
            | None -> false)
        in
        printf
          "lobby_ready=%b lobby_bots=%d\n"
          (Option.value_exn human.latest_rules).can_start
          (List.length human.latest_bots);
        (* Start game with deterministic seed *)
        human.send (Protocol.Client_msg.Start_rules_game { seq = 20; seed = Some 1337 });
        let%bind () =
          wait_until human ~f:(fun c ->
            match c.latest_rules with
            | Some rs ->
              Protocol.Rules_game_phase.equal rs.phase Protocol.Rules_game_phase.Active
              && [%equal: int option] rs.awaiting_seat (Some 0)
              && Option.is_some rs.pending_prompt
            | None -> false)
        in
        (* Pause bot at seat 1, verify Bots broadcast reflects paused=true *)
        human.send
          (Protocol.Client_msg.Control_bot
             { seq = 21; seat = 1; action = Protocol.Bot_control_action.Pause });
        let%bind () =
          wait_until human ~f:(fun c ->
            List.exists c.latest_bots ~f:(fun b -> b.seat = 1 && b.paused))
        in
        (* Resume bot at seat 1, verify Bots broadcast reflects paused=false *)
        human.send
          (Protocol.Client_msg.Control_bot
             { seq = 22; seat = 1; action = Protocol.Bot_control_action.Resume });
        let%bind () =
          wait_until human ~f:(fun c ->
            List.exists c.latest_bots ~f:(fun b -> b.seat = 1 && not b.paused))
        in
        (* Verify Remove bot during active rules game is cleanly rejected *)
        human.send
          (Protocol.Client_msg.Control_bot
             { seq = 23; seat = 1; action = Protocol.Bot_control_action.Remove });
        let%bind () =
          wait_until human ~f:(fun c ->
            List.exists c.errors ~f:(fun (s, _) -> [%equal: int option] s (Some 23)))
        in
        (* Verify Set_rules_mode while active is cleanly rejected *)
        human.send
          (Protocol.Client_msg.Set_rules_mode
             { seq = 24; mode = Protocol.Rules_mode.Manual });
        let%bind () =
          wait_until human ~f:(fun c ->
            List.exists c.errors ~f:(fun (s, _) -> [%equal: int option] s (Some 24)))
        in
        printf "pause_resume_ok=true remove_active_rejected=true mode_switch_active_rejected=true\n";
        return ()));
  [%expect
    {|
    lobby_ready=true lobby_bots=3
    pause_resume_ok=true remove_active_rejected=true mode_switch_active_rejected=true
    |}]
;;

let%expect_test "Rules-Enforced hidden-info catalog firewall and lobby Import_deck validation" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_rules_firewall_" "" in
    let scryfall = offline_scryfall ~data_dir in
    let presets = sample_presets () in
    let mgr =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ())
        ()
    in
    let human = connect_client mgr in
    let spectator = connect_client mgr in
    Monitor.protect
      ~finally:(fun () ->
        human.close ();
        spectator.close ();
        Room.Manager.close_all_bots mgr;
        Room.Manager.flush_all mgr)
      (fun () ->
        human.send
          (Protocol.Client_msg.Hello
             { room = "fw_pod"
             ; name = "Alice"
             ; token = None
             ; max_seats = Some 4
             ; as_spectator = None
             });
        spectator.send
          (Protocol.Client_msg.Hello
             { room = "fw_pod"
             ; name = "Spec"
             ; token = None
             ; max_seats = None
             ; as_spectator = Some true
             });
        let%bind () =
          wait_until human ~f:(fun c -> Option.is_some c.latest_rules)
        in
        let%bind () =
          wait_until spectator ~f:(fun c -> Option.is_some c.latest_rules)
        in
        human.send
          (Protocol.Client_msg.Set_rules_mode
             { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
        let%bind () =
          wait_until human ~f:(fun c ->
            match c.latest_rules with
            | Some rs -> Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
            | None -> false)
        in
        (* Import an invalid tiny decklist -> Rules_state records deck_valid=false & deck_error=Some _ *)
        let prev_rules = human.rules_updates in
        human.send
          (Protocol.Client_msg.Import_deck
             { seq = 2
             ; decklist_text = "Commander:\n1 Sol Ring\nDeck:\n1 Forest\n"
             ; shuffle_and_draw_opening = true
             });
        let%bind () =
          wait_until human ~f:(fun c ->
            c.rules_updates > prev_rules
            && List.exists c.import_results ~f:(fun (s, _) -> s = 2))
        in
        let seat0_after_bad =
          List.find_exn (Option.value_exn human.latest_rules).seats_readiness ~f:(fun r ->
            r.seat = 0)
        in
        printf
          "bad_import_valid=%b bad_import_has_err=%b\n"
          seat0_after_bad.deck_valid
          (Option.is_some seat0_after_bad.deck_error);
        (* Load valid preset and start game *)
        human.send
          (Protocol.Client_msg.Load_preset_deck
             { seq = 3; preset_id = (List.hd_exn presets).id });
        let%bind () =
          wait_until human ~f:(fun c ->
            List.exists c.import_results ~f:(fun (s, _) -> s = 3))
        in
        human.send
          (Protocol.Client_msg.Fill_bots_and_start_rules
             { seq = 4; engine = Protocol.Bot_engine.Heuristic });
        let%bind () =
          wait_until human ~f:(fun c ->
            match c.latest_rules with
            | Some rs ->
              Protocol.Rules_game_phase.equal rs.phase Protocol.Rules_game_phase.Active
              && [%equal: int option] rs.awaiting_seat (Some 0)
            | None -> false)
        in
        let%bind () =
          wait_until spectator ~f:(fun c ->
            match c.latest_rules, c.latest_view with
            | Some rs, Some v ->
              Protocol.Rules_game_phase.equal rs.phase Protocol.Rules_game_phase.Active
              && List.length v.players = 4
            | _ -> false)
        in
        (* Verify spectator catalog contains ONLY public zone cards (commanders on Turn 1 Main1), NEVER any hidden hand/library cards *)
        let spec_view = Option.value_exn spectator.latest_view in
        let public_card_ids =
          List.concat_map spec_view.players ~f:(fun p ->
            (p.battlefield @ p.graveyard @ p.exile @ p.command)
            |> List.filter_map ~f:(fun o -> o.card_id))
          @ List.filter_map spec_view.stack ~f:(fun s -> s.card_id)
          |> Int.Set.of_list
        in
        let catalog_keys = Hashtbl.keys spectator.catalog |> Int.Set.of_list in
        let leaked_extra_cards = Set.diff catalog_keys public_card_ids in
        let human_hand_size =
          let v = Option.value_exn human.latest_view in
          (List.find_exn v.players ~f:(fun p -> p.seat = 0)).hand |> List.length
        in
        printf
          "human_hand_size=%d spec_catalog_leaked=%d spec_catalog_count=%d\n"
          human_hand_size
          (Set.length leaked_extra_cards)
          (Set.length catalog_keys);
        return ()));
  [%expect
    {|
    bad_import_valid=false bad_import_has_err=true
    human_hand_size=7 spec_catalog_leaked=0 spec_catalog_count=4
    |}]
;;

let%expect_test "Review Cycle 1 regressions: Init_rules_mode safety, 4-seat cap & late spectator, vacated seat reuse, and yield/hold redaction" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_rules_cycle1_" "" in
    let scryfall = offline_scryfall ~data_dir in
    let presets = sample_presets () in
    let mgr =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ())
        ()
    in
    Monitor.protect
      ~finally:(fun () ->
        Room.Manager.close_all_bots mgr;
        Room.Manager.flush_all mgr)
      (fun () ->
          (* 1. Existing Manual room with 2 players: Init_rules_mode MUST NOT clobber mode *)
          let m_p0 = connect_client mgr in
          let m_p1 = connect_client mgr in
          m_p0.send
            (Protocol.Client_msg.Hello
               { room = "existing-manual"
               ; name = "Alice"
               ; token = None
               ; max_seats = Some 6
               ; as_spectator = None
               });
          let%bind () = wait_until m_p0 ~f:(fun c -> Option.is_some c.latest_rules) in
          m_p1.send
            (Protocol.Client_msg.Hello
               { room = "existing-manual"
               ; name = "Bob"
               ; token = None
               ; max_seats = None
               ; as_spectator = None
               });
          let%bind () =
            wait_until m_p1 ~f:(fun c ->
              Option.is_some c.latest_rules && Option.is_some c.latest_view)
          in
          let prev_rules = m_p1.rules_updates in
          m_p1.send
            (Protocol.Client_msg.Init_rules_mode
               { seq = 10; mode = Protocol.Rules_mode.Rules_enforced });
          let%bind () = wait_until m_p1 ~f:(fun c -> c.rules_updates > prev_rules) in
          let existing_stayed_manual =
            Protocol.Rules_mode.equal
              (Option.value_exn m_p1.latest_rules).mode
              Protocol.Rules_mode.Manual
          in
          (* 2. Fresh room: Init_rules_mode initializes Rules_enforced and caps max_seats to 4 *)
          let p0 = connect_client mgr in
          p0.send
            (Protocol.Client_msg.Hello
               { room = "fresh-rules"
               ; name = "Hero"
               ; token = None
               ; max_seats = Some 6
               ; as_spectator = None
               });
          let%bind () = wait_until p0 ~f:(fun c -> Option.is_some c.latest_rules) in
          p0.send
            (Protocol.Client_msg.Init_rules_mode
               { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
          let%bind () =
            wait_until p0 ~f:(fun c ->
              match c.latest_rules with
              | Some rs -> Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
              | None -> false)
          in
          (* Add a lobby bot, then remove it -> seat must disappear from seats_readiness and be claimable by a human *)
          p0.send
            (Protocol.Client_msg.Add_bot
               { seq = 2
               ; name = Some "TempBot"
               ; persona = Protocol.Bot_persona.Timmy
               ; engine = Protocol.Bot_engine.Heuristic
               ; deck = Protocol.Bot_deck_source.Preset { preset_id = (List.nth_exn presets 1).id }
               ; spark_host = None
               });
          let%bind () =
            wait_until p0 ~f:(fun c ->
              match c.latest_rules with
              | Some rs -> List.length rs.seats_readiness = 2
              | None -> false)
          in
          p0.send
            (Protocol.Client_msg.Control_bot
               { seq = 3; seat = 1; action = Protocol.Bot_control_action.Remove });
          let%bind () =
            wait_until p0 ~f:(fun c ->
              match c.latest_rules with
              | Some rs -> List.length rs.seats_readiness = 1
              | None -> false)
          in
          let vacated_dropped =
            List.length (Option.value_exn p0.latest_rules).seats_readiness = 1
          in
          (* Second human joins and claims vacated Seat 1 *)
          let p1 = connect_client mgr in
          p1.send
            (Protocol.Client_msg.Hello
               { room = "fresh-rules"
               ; name = "Friend"
               ; token = None
               ; max_seats = None
               ; as_spectator = None
               });
          let%bind () = wait_until p1 ~f:(fun c -> Option.is_some c.welcome) in
          let friend_reclaimed_seat1 =
            Viewer.equal (fst (Option.value_exn p1.welcome)) (Viewer.Seat 1)
          in
          (* Load decks for both humans and Fill_bots_and_start_rules *)
          p0.send
            (Protocol.Client_msg.Load_preset_deck
               { seq = 4; preset_id = (List.nth_exn presets 0).id });
          p1.send
            (Protocol.Client_msg.Load_preset_deck
               { seq = 1; preset_id = (List.nth_exn presets 1).id });
          let%bind () = wait_until ~label:"p0_load" p0 ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                List.count rs.seats_readiness ~f:(fun r -> r.deck_valid) = 2
              | None -> false)
          in
          p0.send
            (Protocol.Client_msg.Fill_bots_and_start_rules
               { seq = 5; engine = Protocol.Bot_engine.Heuristic });
          let%bind () =
            wait_until ~label:"p0_active" p0 ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                Protocol.Rules_game_phase.equal rs.phase Protocol.Rules_game_phase.Active
                && Option.is_some rs.awaiting_seat
              | None -> false)
          in
          (* 3. Late joiner during active rules game MUST be seated as Spectator *)
          let late = connect_client mgr in
          late.send
            (Protocol.Client_msg.Hello
               { room = "fresh-rules"
               ; name = "LateJoiner"
               ; token = None
               ; max_seats = None
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"late_join" late ~f:(fun c ->
              Option.is_some c.welcome && Option.is_some c.latest_rules)
          in
          let late_is_spectator =
            Viewer.equal (fst (Option.value_exn late.welcome)) Viewer.Spectator
          in
          (* Ensure p1 has also caught up to Active before checking M3 redaction *)
          let%bind () =
            wait_until ~label:"p1_active" p1 ~f:(fun c ->
              match c.latest_rules with
              | Some rs ->
                Protocol.Rules_game_phase.equal rs.phase Protocol.Rules_game_phase.Active
              | None -> false)
          in
          (* 4. M3: Seat 0 enables hold_priority -> visible to Seat 0, redacted for Seat 1 and Spectator *)
          let prev_p1_rules = p1.rules_updates in
          let prev_late_rules = late.rules_updates in
          p0.send
            (Protocol.Client_msg.Set_rules_hold_priority { seq = 6; hold_priority = true });
          let%bind () =
            wait_until ~label:"p0_hp" p0 ~f:(fun c ->
              ack_reached c 6
              &&
              match c.latest_rules with
              | Some rs -> rs.my_hold_priority
              | None -> false)
          in
          let%bind () = wait_until ~label:"p1_hp_update" p1 ~f:(fun c -> c.rules_updates > prev_p1_rules) in
          let%bind () = wait_until ~label:"late_hp_update" late ~f:(fun c -> c.rules_updates > prev_late_rules) in
          let meta_hp (rs : Protocol.Rules_state_view.t) seat =
            (List.find_exn rs.players_meta ~f:(fun m -> m.seat = seat)).hold_priority
          in
          let p0_sees_own_hp = meta_hp (Option.value_exn p0.latest_rules) 0 in
          let p1_sees_p0_hp = meta_hp (Option.value_exn p1.latest_rules) 0 in
          let late_sees_p0_hp = meta_hp (Option.value_exn late.latest_rules) 0 in
          printf
            "existing_stayed_manual=%b vacated_dropped=%b friend_reclaimed_seat1=%b late_is_spectator=%b p0_own_hp=%b p1_redacted=%b spec_redacted=%b\n"
            existing_stayed_manual
            vacated_dropped
            friend_reclaimed_seat1
            late_is_spectator
            p0_sees_own_hp
            (not p1_sees_p0_hp)
            (not late_sees_p0_hp);
          return ()));
  [%expect
    {|
    existing_stayed_manual=true vacated_dropped=true friend_reclaimed_seat1=true late_is_spectator=true p0_own_hp=true p1_redacted=true spec_redacted=true
    |}]
;;

let%expect_test "Review Cycle 2 regressions: Rules->Manual->Rules clears former bot decks (no ghost seats) and reconnect resumes idle-paused bots" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_rules_cycle2_" "" in
    let scryfall = offline_scryfall ~data_dir in
    let presets = sample_presets () in
    let mgr =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ())
        ()
    in
    Monitor.protect
      ~finally:(fun () ->
        Room.Manager.close_all_bots mgr;
        Room.Manager.flush_all mgr)
      (fun () ->
        (* 1. H1: Join Rules_enforced, load deck, add 3 lobby bots, toggle Manual -> Rules_enforced *)
        let p0 = connect_client mgr in
        p0.send
          (Protocol.Client_msg.Hello
             { room = "mode-toggle-room"
             ; name = "Alice"
             ; token = None
             ; max_seats = Some 4
             ; as_spectator = None
             });
        let%bind () =
          wait_until ~label:"join" p0 ~f:(fun c ->
            Option.is_some c.welcome && Option.is_some c.latest_rules)
        in
        let p0_token = snd (Option.value_exn p0.welcome) in
        p0.send
          (Protocol.Client_msg.Set_rules_mode
             { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
        let%bind () =
          wait_until ~label:"rules_mode" p0 ~f:(fun c ->
            match c.latest_rules with
            | Some rs -> Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
            | None -> false)
        in
        p0.send
          (Protocol.Client_msg.Load_preset_deck
             { seq = 2; preset_id = (List.nth_exn presets 0).id });
        let%bind () =
          wait_until ~label:"p0_deck" p0 ~f:(fun c ->
            List.exists c.import_results ~f:(fun (s, _) -> s = 2))
        in
        List.iteri [ 1; 2; 3 ] ~f:(fun idx pidx ->
          p0.send
            (Protocol.Client_msg.Add_bot
               { seq = 3 + idx
               ; name = Some (sprintf "LobbyBot%d" pidx)
               ; persona = Protocol.Bot_persona.Politician
               ; engine = Protocol.Bot_engine.Heuristic
               ; deck =
                   Protocol.Bot_deck_source.Preset
                     { preset_id = (List.nth_exn presets pidx).id }
               ; spark_host = None
               }));
        let%bind () =
          wait_until ~label:"4_ready" p0 ~f:(fun c ->
            match c.latest_rules with
            | Some rs -> List.length rs.seats_readiness = 4 && rs.can_start
            | None -> false)
        in
        (* Toggle to Manual and back to Rules_enforced *)
        p0.send
          (Protocol.Client_msg.Set_rules_mode { seq = 10; mode = Protocol.Rules_mode.Manual });
        let%bind () =
          wait_until ~label:"back_manual" p0 ~f:(fun c ->
            match c.latest_rules with
            | Some rs -> Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Manual
            | None -> false)
        in
        p0.send
          (Protocol.Client_msg.Set_rules_mode
             { seq = 11; mode = Protocol.Rules_mode.Rules_enforced });
        let%bind () =
          wait_until ~label:"back_rules" p0 ~f:(fun c ->
            match c.latest_rules with
            | Some rs -> Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
            | None -> false)
        in
        let rs_after_toggle = Option.value_exn p0.latest_rules in
        let seats_after_toggle = List.length rs_after_toggle.seats_readiness in
        let can_start_after_toggle = rs_after_toggle.can_start in
        (* Now Fill_bots_and_start_rules must cleanly seat 3 real bots and start Active *)
        p0.send
          (Protocol.Client_msg.Fill_bots_and_start_rules
             { seq = 12; engine = Protocol.Bot_engine.Heuristic });
        let%bind () =
          wait_until ~label:"active_after_toggle" p0 ~f:(fun c ->
            match c.latest_rules with
            | Some rs ->
              Protocol.Rules_game_phase.equal rs.phase Protocol.Rules_game_phase.Active
              && List.length c.latest_bots = 3
            | None -> false)
        in
        let bots_running_before_drop =
          List.for_all p0.latest_bots ~f:(fun b -> not b.paused)
        in
        (* 2. M2: Human disconnects (room goes idle -> bots auto-pause), then reconnects with token -> bots auto-resume *)
        p0.close ();
        let%bind () = Clock_ns.after (Time_ns.Span.of_ms 50.) in
        let p0_re = connect_client mgr in
        p0_re.send
          (Protocol.Client_msg.Hello
             { room = "mode-toggle-room"
             ; name = "Alice"
             ; token = p0_token
             ; max_seats = None
             ; as_spectator = None
             });
        let%bind () =
          wait_until ~label:"reconnected_resumed" p0_re ~f:(fun c ->
            List.length c.latest_bots = 3
            && List.for_all c.latest_bots ~f:(fun b -> not b.paused))
        in
        let bots_resumed_after_reconnect =
          List.for_all p0_re.latest_bots ~f:(fun b -> not b.paused)
        in
        p0_re.close ();
        printf
          "seats_after_toggle=%d can_start_after_toggle=%b bots_before_drop=%b bots_resumed=%b\n"
          seats_after_toggle
          can_start_after_toggle
          bots_running_before_drop
          bots_resumed_after_reconnect;
        return ()));
  [%expect
    {|
    seats_after_toggle=1 can_start_after_toggle=false bots_before_drop=true bots_resumed=true
    |}]
;;

let%expect_test "Variable player counts (2-player and 3-player Rules-Enforced rooms and Set_max_seats)" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_rules_varplayers_" "" in
    let scryfall = offline_scryfall ~data_dir in
    let presets = sample_presets () in
    let mgr =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ())
        ()
    in
    Monitor.protect
      ~finally:(fun () ->
        Room.Manager.close_all_bots mgr;
        Room.Manager.flush_all mgr)
      (fun () ->
        (* 1. Create a 2-player Rules-Enforced room, fill bots & start -> must run a 2-player game *)
        let p0 = connect_client mgr in
        p0.send
          (Protocol.Client_msg.Hello
             { room = "duel-rules"
             ; name = "Duelist"
             ; token = None
             ; max_seats = Some 2
             ; as_spectator = None
             });
        let%bind () = wait_until ~label:"p0_join" p0 ~f:(fun c -> Option.is_some c.latest_rules) in
        p0.send
          (Protocol.Client_msg.Init_rules_mode
             { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
        let%bind () =
          wait_until ~label:"p0_rules" p0 ~f:(fun c ->
            match c.latest_rules with
            | Some rs -> Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
            | None -> false)
        in
        p0.send
          (Protocol.Client_msg.Load_preset_deck
             { seq = 2; preset_id = (List.nth_exn presets 0).id });
        let%bind () =
          wait_until ~label:"p0_deck" p0 ~f:(fun c ->
            List.exists c.import_results ~f:(fun (s, _) -> s = 2))
        in
        p0.send
          (Protocol.Client_msg.Fill_bots_and_start_rules
             { seq = 3; engine = Protocol.Bot_engine.Heuristic });
        let%bind () =
          wait_until ~label:"duel_active" p0 ~f:(fun c ->
            match c.latest_rules, c.latest_view with
            | Some rs, Some v ->
              Protocol.Rules_game_phase.equal rs.phase Protocol.Rules_game_phase.Active
              && List.length v.players = 2
              && List.length c.latest_bots = 1
            | _ -> false)
        in
        let duel_players = List.length (Option.value_exn p0.latest_view).players in
        let duel_meta = List.length (Option.value_exn p0.latest_rules).players_meta in
        let duel_bots = List.length p0.latest_bots in
        p0.close ();
        (* 2. Create a 4-seat room, shrink via Set_max_seats to 3, seat 1 bot -> can_start=true with 2 seated,
              then Fill_bots_and_start_rules fills up to 3 players! *)
        let q0 = connect_client mgr in
        q0.send
          (Protocol.Client_msg.Hello
             { room = "trio-rules"
             ; name = "Host"
             ; token = None
             ; max_seats = Some 4
             ; as_spectator = None
             });
        let%bind () = wait_until ~label:"q0_join" q0 ~f:(fun c -> Option.is_some c.latest_rules) in
        q0.send
          (Protocol.Client_msg.Init_rules_mode
             { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
        let%bind () =
          wait_until ~label:"q0_rules" q0 ~f:(fun c ->
            match c.latest_rules with
            | Some rs -> Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
            | None -> false)
        in
        q0.send (Protocol.Client_msg.Set_max_seats { seq = 2; max_seats = 3 });
        let%bind () =
          wait_until ~label:"q0_shrink3" q0 ~f:(fun c ->
            List.exists c.errors ~f:(fun (s, _) -> Option.equal Int.equal s (Some 2))
            || c.rules_updates >= 2)
        in
        q0.send
          (Protocol.Client_msg.Load_preset_deck
             { seq = 3; preset_id = (List.nth_exn presets 0).id });
        let%bind () =
          wait_until ~label:"q0_deck" q0 ~f:(fun c ->
            List.exists c.import_results ~f:(fun (s, _) -> s = 3))
        in
        q0.send
          (Protocol.Client_msg.Add_bot
             { seq = 4
             ; name = Some "BotTwo"
             ; persona = Protocol.Bot_persona.Timmy
             ; engine = Protocol.Bot_engine.Heuristic
             ; deck = Protocol.Bot_deck_source.Preset { preset_id = (List.nth_exn presets 1).id }
             ; spark_host = None
             });
        let%bind () =
          wait_until ~label:"q0_2ready" q0 ~f:(fun c ->
            match c.latest_rules with
            | Some rs -> List.length rs.seats_readiness = 2 && rs.can_start
            | None -> false)
        in
        let can_start_with_2_of_3 = (Option.value_exn q0.latest_rules).can_start in
        (* Invalid Set_max_seats (5 in Rules mode) should return an error *)
        q0.send (Protocol.Client_msg.Set_max_seats { seq = 5; max_seats = 5 });
        let%bind () =
          wait_until ~label:"q0_err5" q0 ~f:(fun c ->
            List.exists c.errors ~f:(fun (s, _) -> Option.equal Int.equal s (Some 5)))
        in
        let rejected_5_seats =
          List.exists q0.errors ~f:(fun (s, _) -> Option.equal Int.equal s (Some 5))
        in
        (* Fill_bots_and_start_rules fills remaining open seat (Seat 3) -> 3-player game! *)
        q0.send
          (Protocol.Client_msg.Fill_bots_and_start_rules
             { seq = 6; engine = Protocol.Bot_engine.Heuristic });
        let%bind () =
          wait_until ~label:"trio_active" q0 ~f:(fun c ->
            match c.latest_rules, c.latest_view with
            | Some rs, Some v ->
              Protocol.Rules_game_phase.equal rs.phase Protocol.Rules_game_phase.Active
              && List.length v.players = 3
              && List.length c.latest_bots = 2
            | _ -> false)
        in
        let trio_players = List.length (Option.value_exn q0.latest_view).players in
        let trio_bots = List.length q0.latest_bots in
        let personas = List.map q0.latest_bots ~f:(fun bot -> bot.persona) in
        assert (List.mem personas Timmy ~equal:Protocol.Bot_persona.equal);
        assert (not (List.contains_dup personas ~compare:Protocol.Bot_persona.compare));
        q0.close ();
        printf
          "duel: players=%d meta=%d bots=%d | trio: can_start_at_2=%b rejected_5=%b players=%d bots=%d\n"
          duel_players
          duel_meta
          duel_bots
          can_start_with_2_of_3
          rejected_5_seats
          trio_players
          trio_bots;
        return ()));
  [%expect
    {|
    duel: players=2 meta=2 bots=1 | trio: can_start_at_2=true rejected_5=true players=3 bots=2
    |}]
;;

let%expect_test "Start_rules_game with 2 of 4 seats (no bot fill), Set_max_seats guards, and persistence" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_rules_maxseats_guards_" "" in
    let scryfall = offline_scryfall ~data_dir in
    let presets = sample_presets () in
    let mgr =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ())
        ()
    in
    let%bind shrink_blocked, spec_blocked, active_blocked, direct_2p_players =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr;
          Room.Manager.flush_all mgr)
        (fun () ->
          let host = connect_client mgr in
          host.send
            (Protocol.Client_msg.Hello
               { room = "guard-room"
               ; name = "Host"
               ; token = None
               ; max_seats = Some 4
               ; as_spectator = None
               });
          let%bind () =
            wait_until ~label:"host_join" host ~f:(fun c -> Option.is_some c.latest_rules)
          in
          host.send
            (Protocol.Client_msg.Init_rules_mode
               { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
          let%bind () =
            wait_until ~label:"host_rules" host ~f:(fun c ->
              match c.latest_rules with
              | Some rs -> Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced
              | None -> false)
          in
          (* Spectator joins and tries to call Set_max_seats -> must be rejected *)
          let spec = connect_client mgr in
          spec.send
            (Protocol.Client_msg.Hello
               { room = "guard-room"
               ; name = "Watcher"
               ; token = None
               ; max_seats = None
               ; as_spectator = Some true
               });
          let%bind () =
            wait_until ~label:"spec_join" spec ~f:(fun c -> Option.is_some c.welcome)
          in
          spec.send (Protocol.Client_msg.Set_max_seats { seq = 1; max_seats = 2 });
          let%bind () =
            wait_until ~label:"spec_err" spec ~f:(fun c ->
              List.exists c.errors ~f:(fun (s, _) -> Option.equal Int.equal s (Some 1)))
          in
          let spec_blocked =
            List.exists spec.errors ~f:(fun (s, _) -> Option.equal Int.equal s (Some 1))
          in
          spec.close ();
          (* Host loads deck and adds 2 bots (seats 0, 1, 2 occupied); shrinking to 2 must fail *)
          host.send
            (Protocol.Client_msg.Load_preset_deck
               { seq = 2; preset_id = (List.nth_exn presets 0).id });
          let%bind () =
            wait_until ~label:"host_deck" host ~f:(fun c ->
              List.exists c.import_results ~f:(fun (s, _) -> s = 2))
          in
          host.send
            (Protocol.Client_msg.Add_bot
               { seq = 3
               ; name = Some "BotA"
               ; persona = Protocol.Bot_persona.Timmy
               ; engine = Protocol.Bot_engine.Heuristic
               ; deck = Protocol.Bot_deck_source.Preset { preset_id = (List.nth_exn presets 1).id }
               ; spark_host = None
               });
          host.send
            (Protocol.Client_msg.Add_bot
               { seq = 4
               ; name = Some "BotB"
               ; persona = Protocol.Bot_persona.Control
               ; engine = Protocol.Bot_engine.Heuristic
               ; deck = Protocol.Bot_deck_source.Preset { preset_id = (List.nth_exn presets 2).id }
               ; spark_host = None
               });
          let%bind () =
            wait_until ~label:"3_seated" host ~f:(fun c ->
              match c.latest_rules with
              | Some rs -> List.length rs.seats_readiness = 3
              | None -> false)
          in
          host.send (Protocol.Client_msg.Set_max_seats { seq = 5; max_seats = 2 });
          let%bind () =
            wait_until ~label:"shrink_err" host ~f:(fun c ->
              List.exists c.errors ~f:(fun (s, _) -> Option.equal Int.equal s (Some 5)))
          in
          let shrink_blocked =
            List.exists host.errors ~f:(fun (s, _) -> Option.equal Int.equal s (Some 5))
          in
          (* Remove BotB (Seat 2), shrink table to 3 (persisted via journal), then Start_rules_game
             directly with 2 seated players out of 3 (no Fill_bots)! *)
          host.send
            (Protocol.Client_msg.Control_bot
               { seq = 6; seat = 2; action = Protocol.Bot_control_action.Remove });
          let%bind () =
            wait_until ~label:"2_seated" host ~f:(fun c ->
              match c.latest_rules with
              | Some rs -> List.length rs.seats_readiness = 2 && rs.can_start
              | None -> false)
          in
          let prev_updates = host.rules_updates in
          host.send (Protocol.Client_msg.Set_max_seats { seq = 7; max_seats = 3 });
          let%bind () =
            wait_until ~label:"shrink_to_3" host ~f:(fun c -> c.rules_updates > prev_updates)
          in
          host.send (Protocol.Client_msg.Start_rules_game { seq = 8; seed = Some 77 });
          let%bind () =
            wait_until ~label:"direct_2p_active" host ~f:(fun c ->
              match c.latest_rules, c.latest_view with
              | Some rs, Some v ->
                Protocol.Rules_game_phase.equal rs.phase Protocol.Rules_game_phase.Active
                && List.length v.players = 2
              | _ -> false)
          in
          let direct_2p_players = List.length (Option.value_exn host.latest_view).players in
          (* Changing max_seats while a rules game is active must fail *)
          host.send (Protocol.Client_msg.Set_max_seats { seq = 9; max_seats = 4 });
          let%bind () =
            wait_until ~label:"active_err" host ~f:(fun c ->
              List.exists c.errors ~f:(fun (s, _) -> Option.equal Int.equal s (Some 9)))
          in
          let active_blocked =
            List.exists host.errors ~f:(fun (s, _) -> Option.equal Int.equal s (Some 9))
          in
          host.close ();
          return (shrink_blocked, spec_blocked, active_blocked, direct_2p_players))
    in
    (* Reload persisted room in a fresh Manager and verify max_seats=3 survived restart! *)
    let mgr2 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~bot_think_delay:Time_ns.Span.zero
        ~presets
        ~seed_generator:(deterministic_seed_generator ())
        ()
    in
    let%bind persisted_max_seats =
      Monitor.protect
        ~finally:(fun () ->
          Room.Manager.close_all_bots mgr2;
          Room.Manager.flush_all mgr2)
        (fun () ->
          let c = connect_client mgr2 in
          c.send
            (Protocol.Client_msg.Hello
               { room = "guard-room"
               ; name = "CheckReload"
               ; token = None
               ; max_seats = None
               ; as_spectator = Some true
               });
          let%bind () =
            wait_until ~label:"reload_welcome" c ~f:(fun c -> Option.is_some c.welcome)
          in
          let persisted = Option.value c.welcome_max_seats ~default:(-1) in
          c.close ();
          return persisted)
    in
    printf
      "shrink_blocked=%b spec_blocked=%b active_blocked=%b direct_2p_players=%d persisted_max=%d\n"
      shrink_blocked
      spec_blocked
      active_blocked
      direct_2p_players
      persisted_max_seats;
    return ());
  [%expect
    {|
    shrink_blocked=true spec_blocked=true active_blocked=true direct_2p_players=2 persisted_max=3
    |}]
;;

let%expect_test "Rules_session export_replay_journal: multi-turn human + bot game with hold_priority, standing_yield, and rejected action verifies bit-identically" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let prepared_of_pod (deck : Quadrille_rules.Deck.t) : Rules_deck.prepared_deck =
      { deck
      ; card_art = String.Map.empty
      ; commander_name = deck.commander.name
      ; deck_name = deck.name
      }
    in
    let personas =
      [| Protocol.Bot_persona.Politician
       ; Protocol.Bot_persona.Archenemy
       ; Protocol.Bot_persona.Timmy
       ; Protocol.Bot_persona.Control
      |]
    in
    let seats =
      List.mapi Quadrille_rules.Sample_decks.default_pod ~f:(fun idx (_ps, deck) ->
        let bot =
          if idx = 0
          then None
          else
            Some
              { Rules_session.Bot_spec.persona = personas.(idx)
              ; engine = Protocol.Bot_engine.Heuristic
              ; sparky_config = Bot_seat.Sparky_config.default ()
              }
        in
        { Rules_session.Seat_setup.seat = idx
        ; name = if idx = 0 then "Human" else sprintf "Bot_%d" idx
        ; deck = prepared_of_pod deck
        ; bot
        })
    in
    let%bind session =
      Rules_session.create
        ~room_code:"replay-vtt-test"
        ~seed:2027
        ~max_turns:20
        ~bot_think_delay:Time_ns.Span.zero
        ~seats
        ~on_update:(fun ~new_logs:_ -> ())
        ~on_bots_changed:(fun () -> ())
        ()
      >>| Result.ok_or_failwith
    in
    let get_state () =
      Rules_session.project_rules_state
        ~viewer:(Viewer.Seat 0)
        ~seats_readiness:[]
        session
    in
    let get_turn () =
      let catalog = View.Card_catalog.create () in
      let view, _ =
        Rules_session.project_view_interned ~catalog ~viewer:(Viewer.Seat 0) session
      in
      view.turn_number
    in
    let%bind () = Rules_session.advance_until_human_or_done session in
    (* Toggle hold_priority on while at prompt *)
    Rules_session.set_hold_priority session ~seat:0 true |> Result.ok_or_failwith;
    (* Submit one intentionally invalid action to ensure rejected actions replay cleanly *)
    let illegal_rejected =
      apply_current
        session
        ~seat:0
        (Protocol.Rules_action.Choose_legal_index { index = 999 })
      |> Result.is_error
    in
    (* Play a land or pass on Turn 1 *)
    let play_one_human_decision () =
      let rs = get_state () in
      let action =
        match rs.pending_prompt with
        | Some (Protocol.Rules_prompt.Priority { choices }) ->
          (match
             List.find_map choices ~f:(fun ch ->
               match ch.kind with
               | Protocol.Rules_legal_choice.Play_land _ -> Some ch.index
               | _ -> None)
           with
           | Some idx -> Protocol.Rules_action.Choose_legal_index { index = idx }
           | None -> Protocol.Rules_action.Pass { standing_yield = None })
        | Some (Declare_attackers _) ->
          Protocol.Rules_action.Declare_attackers { assignments = [] }
        | Some (Declare_blockers _) ->
          Protocol.Rules_action.Declare_blockers { assignments = [] }
        | Some (Choose_options { min_choices; _ }) ->
          Protocol.Rules_action.Choose_option_indices
            { indices = List.init min_choices ~f:Fn.id }
        | Some (Opening_hand { stage; bottom_count; _ }) ->
          let indices =
            match stage with
            | Decide -> [ 0 ]
            | Bottom -> List.init bottom_count ~f:Fn.id
          in
          Protocol.Rules_action.Choose_option_indices { indices }
        | None -> Protocol.Rules_action.Pass { standing_yield = None }
      in
      apply_current session ~seat:0 action |> Result.ok_or_failwith
    in
    play_one_human_decision ();
    let%bind () = Rules_session.advance_until_human_or_done session in
    (* Turn hold_priority back off and set standing_yield = Some Until_my_turn *)
    Rules_session.set_hold_priority session ~seat:0 false |> Result.ok_or_failwith;
    Rules_session.set_standing_yield
      session
      ~seat:0
      (Some Protocol.Rules_standing_yield.Until_my_turn)
    |> Result.ok_or_failwith;
    let%bind () = Rules_session.advance_until_human_or_done session in
    (* Verify mid-game snapshot #1 *)
    let journal_mid = Rules_session.export_replay_journal session in
    let mid_ok =
      match Rules_session.verify_replay_journal ~check_invariants:true journal_mid with
      | Ok _ -> true
      | Error err -> failwithf "Mid-game replay verify failed: %s" err ()
    in
    (* Advance several more turns with human + bot interaction and toggle yield again *)
    let rec play_turns remaining =
      if remaining <= 0
         || not
              (Protocol.Rules_game_phase.equal
                 (Rules_session.phase session)
                 Protocol.Rules_game_phase.Active)
      then return ()
      else (
        play_one_human_decision ();
        let%bind () = Rules_session.advance_until_human_or_done session in
        play_turns (remaining - 1))
    in
    let%bind () = play_turns 8 in
    let final_turn = get_turn () in
    let journal_later = Rules_session.export_replay_journal session in
    let later_ok =
      match Rules_session.verify_replay_journal ~check_invariants:true journal_later with
      | Ok _ -> true
      | Error err -> failwithf "Later replay verify failed: %s" err ()
    in
    Rules_session.close session;
    printf
      "illegal_rejected=%b mid_verified=%b later_verified=%b advanced_turns=%b\n"
      illegal_rejected
      mid_ok
      later_ok
      (final_turn >= 2);
    return ());
  [%expect
    {|
    illegal_rejected=true mid_verified=true later_verified=true advanced_turns=true
    |}]
;;

let%expect_test "Rules_session H1: between-prompt and out-of-turn rejected human actions preserve replay verification" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let prepared_of_pod (deck : Quadrille_rules.Deck.t) : Rules_deck.prepared_deck =
      { deck
      ; card_art = String.Map.empty
      ; commander_name = deck.commander.name
      ; deck_name = deck.name
      }
    in
    let personas =
      [| Protocol.Bot_persona.Politician
       ; Protocol.Bot_persona.Archenemy
       ; Protocol.Bot_persona.Timmy
       ; Protocol.Bot_persona.Control
      |]
    in
    let seats =
      List.mapi Quadrille_rules.Sample_decks.default_pod ~f:(fun idx (_ps, deck) ->
        let bot =
          if idx = 0
          then None
          else
            Some
              { Rules_session.Bot_spec.persona = personas.(idx)
              ; engine = Protocol.Bot_engine.Heuristic
              ; sparky_config = Bot_seat.Sparky_config.default ()
              }
        in
        { Rules_session.Seat_setup.seat = idx
        ; name = if idx = 0 then "Human" else sprintf "Bot_%d" idx
        ; deck = prepared_of_pod deck
        ; bot
        })
    in
    let%bind session =
      Rules_session.create
        ~room_code:"replay-h1-test"
        ~seed:31415
        ~max_turns:12
        ~bot_think_delay:Time_ns.Span.zero
        ~seats
        ~on_update:(fun ~new_logs:_ -> ())
        ~on_bots_changed:(fun () -> ())
        ()
      >>| Result.ok_or_failwith
    in
    (* 1. Opening prompts are live at creation, but cannot be answered with a Pass. *)
    let pre_advance_err =
      apply_current
        session
        ~seat:0
        (Protocol.Rules_action.Pass { standing_yield = None })
    in
    let pre_advance_blocked =
      Result.is_error pre_advance_err
      && (match Rules_session.project_rules_state ~viewer:(Viewer.Seat 0) ~seats_readiness:[] session with
          | { pending_prompt = Some (Opening_hand { stage = Decide; _ }); _ } -> true
          | _ -> false)
    in
    let%bind () = Rules_session.advance_until_human_or_done session in
    (* Keep opening hand and enter Turn 1 Main 1 Priority. *)
    apply_current
      session
      ~seat:0
      (Protocol.Rules_action.Choose_option_indices { indices = [ 0 ] })
    |> Result.ok_or_failwith;
    let%bind () = Rules_session.advance_until_human_or_done session in
    (* Pause bots 1..3 so advancing stops with a bot seat holding the prompt *)
    List.iter [ 1; 2; 3 ] ~f:(fun b ->
      Rules_session.pause_bot session b |> Result.ok_or_failwith);
    (* Human passes priority until next turn; immediately submit a second pipelined action while pending_prompt = None *)
    apply_current
      session
      ~seat:0
      (Protocol.Rules_action.Pass
         { standing_yield = Some Protocol.Rules_standing_yield.Until_my_turn })
    |> Result.ok_or_failwith;
    let pipelined_between_prompt_blocked =
      match
        apply_current
          session
          ~seat:0
          (Protocol.Rules_action.Pass { standing_yield = None })
      with
      | Error msg -> String.equal msg "No pending decision expected"
      | Ok () -> false
    in
    (* Advance to paused bot seat (responding to any Turn 1 cleanup discard prompt for Seat 0) *)
    let rec advance_to_bot attempts =
      let%bind () = Rules_session.advance_until_human_or_done session in
      let rs =
        Rules_session.project_rules_state ~viewer:(Viewer.Seat 0) ~seats_readiness:[] session
      in
      match rs.awaiting_seat with
      | Some s when s <> 0 -> return true
      | Some 0 when attempts > 0 ->
        let action =
          match rs.pending_prompt with
          | Some (Protocol.Rules_prompt.Choose_options { min_choices; _ }) ->
            Protocol.Rules_action.Choose_option_indices
              { indices = List.init min_choices ~f:Fn.id }
          | Some (Opening_hand { stage; bottom_count; _ }) ->
            let indices =
              match stage with
              | Decide -> [ 0 ]
              | Bottom -> List.init bottom_count ~f:Fn.id
            in
            Protocol.Rules_action.Choose_option_indices { indices }
          | Some (Declare_attackers _) ->
            Protocol.Rules_action.Declare_attackers { assignments = [] }
          | Some (Declare_blockers _) ->
            Protocol.Rules_action.Declare_blockers { assignments = [] }
          | Some (Priority _) | None ->
            Protocol.Rules_action.Pass
              { standing_yield = Some Protocol.Rules_standing_yield.Until_my_turn }
        in
        apply_current session ~seat:0 action |> Result.ok_or_failwith;
        advance_to_bot (attempts - 1)
      | _ -> return false
    in
    let%bind bot_holds_prompt = advance_to_bot 5 in
    (* 2. Out-of-turn human action while bot seat holds pending_prompt *)
    let out_of_turn_rejected =
      match
        apply_current
          session
          ~seat:0
          (Protocol.Rules_action.Pass { standing_yield = None })
      with
      | Error msg -> String.is_substring msg ~substring:"Out-of-turn"
      | Ok () -> false
    in
    (* Resume bots and continue to next human prompt *)
    List.iter [ 1; 2; 3 ] ~f:(fun b ->
      Rules_session.resume_bot session b |> Result.ok_or_failwith);
    let%bind () = Rules_session.advance_until_human_or_done session in
    let journal = Rules_session.export_replay_journal session in
    let replay_ok =
      match Rules_session.verify_replay_journal ~check_invariants:true journal with
      | Ok _ -> true
      | Error err -> failwithf "H1 replay verify failed: %s" err ()
    in
    Rules_session.close session;
    printf
      "pre_advance_blocked=%b pipelined_blocked=%b bot_holds_prompt=%b out_of_turn_rejected=%b replay_ok=%b\n"
      pre_advance_blocked
      pipelined_between_prompt_blocked
      bot_holds_prompt
      out_of_turn_rejected
      replay_ok;
    return ());
  [%expect
    {|
    pre_advance_blocked=true pipelined_blocked=true bot_holds_prompt=true out_of_turn_rejected=true replay_ok=true
    |}]
;;

let%test_unit "Rules room orders public declarations and shows each hand only to its owner" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_simultaneous_opening_" "" in
    let presets = sample_presets () in
    let mgr =
      Room.Manager.create
        ~data_dir
        ~scryfall:(offline_scryfall ~data_dir)
        ~bot_think_delay:(Time_ns.Span.of_sec 30.)
        ~presets
        ~seed_generator:(deterministic_seed_generator ())
        ()
    in
    let first = connect_client mgr in
    let second = connect_client mgr in
    let spectator = connect_client mgr in
    let clients = [ first; second; spectator ] in
    let watching = connect_client mgr in
    let state c = Option.value_exn c.latest_rules in
    let view c = Option.value_exn c.latest_view in
    let join ?token c name ~watch =
      c.send
        (Hello
           { room = "simultaneous"
           ; name
           ; token
           ; max_seats = Some 4
           ; as_spectator = Some watch
           });
      wait_until ~label:name c ~f:(fun c -> Option.is_some c.latest_rules)
    in
    let choose c seq index =
      c.send
        (Rules_action { seq; decision_id = decision_id c; action = Choose_option_indices { indices = [ index ] } });
      wait_until ~label:"opening ack" c ~f:(fun c -> ack_reached c seq)
    in
    let check_hand c seat mulls =
      let rs = state c in
      assert (Option.equal Int.equal rs.awaiting_seat (Some seat));
      assert (Option.equal Int.equal (view c).priority rs.awaiting_seat);
      assert (List.is_empty rs.playable_card_ids);
      match rs.pending_prompt with
      | Some (Opening_hand { stage = Decide; hand_card_ids; mulligans_taken; _ }) ->
        assert (mulligans_taken = mulls && List.length hand_card_ids = 7);
        List.iter (view c).players ~f:(fun p ->
          let expected = if p.seat = seat then hand_card_ids else [] in
          assert (List.equal Int.equal (List.map p.hand ~f:(fun obj -> obj.id)) expected);
          assert (List.is_empty p.revealed_hand_cards));
        hand_card_ids
      | _ -> failwith "Expected a private opening hand"
    in
    Monitor.protect
      ~finally:(fun () ->
        List.iter (watching :: clients) ~f:(fun c -> c.close ());
        Room.Manager.close_all_bots mgr;
        Room.Manager.flush_all mgr)
      (fun () ->
        let%bind () = join first "First" ~watch:false in
        first.send (Init_rules_mode { seq = 1; mode = Rules_enforced });
        let%bind () =
          wait_until first ~f:(fun c ->
            Protocol.Rules_mode.equal (state c).mode Rules_enforced)
        in
        let%bind () = join second "Second" ~watch:false in
        let%bind () = join spectator "Spectator" ~watch:true in
        List.iteri [ first; second ] ~f:(fun seat c ->
          c.send
            (Load_preset_deck { seq = 2; preset_id = (List.nth_exn presets seat).id }));
        let%bind () =
          wait_until ~label:"both decks" first ~f:(fun c ->
            List.count (state c).seats_readiness ~f:(fun r -> r.deck_valid) = 2)
        in
        first.send (Fill_bots_and_start_rules { seq = 3; engine = Heuristic });
        let%bind () =
          Deferred.List.iter clients ~how:`Sequential ~f:(fun c ->
            wait_until ~label:"first declaration" c ~f:(fun c ->
              let rs = state c in
              List.length rs.mulligan_status = 4
              && Option.equal Int.equal rs.awaiting_seat (Some 0)))
        in
        let initial_first = check_hand first 0 0 in
        let own_hand c seat =
          let p = List.find_exn (view c).players ~f:(fun p -> p.seat = seat) in
          List.map p.hand ~f:(fun obj -> obj.id)
        in
        let initial_second = own_hand second 1 in
        assert (List.length initial_second = 7);
        assert (Option.is_none (state second).pending_prompt);
        assert (Option.is_none (state spectator).pending_prompt);
        assert (List.for_all (view spectator).players ~f:(fun p -> List.is_empty p.hand));
        (* A saved seat token must not override an explicit request to watch. *)
        let token = Option.value_exn (snd (Option.value_exn first.welcome)) in
        let%bind () = join ~token watching "Watching" ~watch:true in
        assert (match watching.welcome with Some (Spectator, None) -> true | _ -> false);
        assert (Option.is_none (state watching).decision_id);
        assert (Option.is_none (state watching).pending_prompt);
        assert (List.for_all (view watching).players ~f:(fun p -> List.is_empty p.hand));
        watching.send
          (Rules_action
             { seq = 1
             ; decision_id = decision_id first
             ; action = Choose_option_indices { indices = [ 1 ] }
             });
        let%bind () = wait_until watching ~f:(fun c ->
          List.exists c.errors ~f:(fun (seq, _) -> [%equal: int option] seq (Some 1))) in
        [%test_eq: int list] initial_first (check_hand first 0 0);
        let%bind () = choose first 4 1 in
        let%bind () =
          wait_until ~label:"second declaration" second ~f:(fun c ->
            Option.is_some (state c).pending_prompt)
        in
        [%test_eq: int list] initial_first (own_hand first 0);
        [%test_eq: int list] initial_second (check_hand second 1 0);
        assert (Option.is_none (state first).pending_prompt);
        assert (List.for_all (state second).mulligan_status ~f:(fun s ->
          not s.kept && s.mulligans_taken = (if s.seat = 0 then 1 else 0)));
        let%bind () = choose second 3 1 in
        let%bind () =
          wait_until ~label:"first redraw" first ~f:(fun c ->
            Option.is_some (state c).pending_prompt)
        in
        assert (not (List.equal Int.equal initial_first (check_hand first 0 1)));
        let%bind () = choose first 5 0 in
        let%bind () =
          wait_until ~label:"second redraw" second ~f:(fun c ->
            Option.is_some (state c).pending_prompt)
        in
        assert (not (List.equal Int.equal initial_second (check_hand second 1 1)));
        let%bind () = choose second 4 0 in
        let%bind () =
          wait_until ~label:"turn 1 priority" first ~f:(fun c ->
            match (state c).pending_prompt with
            | Some (Priority _) -> true
            | _ -> false)
        in
        assert ((view first).turn_number = 1);
        Deferred.List.iter clients ~how:`Sequential ~f:(fun c ->
          let%map () =
            wait_until c ~f:(fun c -> List.is_empty (state c).mulligan_status)
          in
          assert (List.is_empty c.errors))))
;;

let%expect_test "Rules_session London Mulligan: free #1, mulligan #2 + bottom 1, instant bot opening decisions, and replay verification" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let prepared_of_pod (deck : Quadrille_rules.Deck.t) : Rules_deck.prepared_deck =
      { deck
      ; card_art = String.Map.empty
      ; commander_name = deck.commander.name
      ; deck_name = deck.name
      }
    in
    let personas =
      [| Protocol.Bot_persona.Politician
       ; Protocol.Bot_persona.Archenemy
       ; Protocol.Bot_persona.Timmy
       ; Protocol.Bot_persona.Control
      |]
    in
    let seats =
      List.mapi Quadrille_rules.Sample_decks.default_pod ~f:(fun idx (_ps, deck) ->
        let bot =
          if idx = 0
          then None
          else
            Some
              { Rules_session.Bot_spec.persona = personas.(idx)
              ; engine = Protocol.Bot_engine.Heuristic
              ; sparky_config = Bot_seat.Sparky_config.default ()
              }
        in
        { Rules_session.Seat_setup.seat = idx
        ; name = if idx = 0 then "Alice" else sprintf "Bot_%d" idx
        ; deck = prepared_of_pod deck
        ; bot
        })
    in
    (* Deliberately use a non-zero bot_think_delay to verify bots skip think delay during opening mulligans! *)
    let%bind session =
      Rules_session.create
        ~room_code:"mulligan-vtt-test"
        ~seed:7777
        ~max_turns:10
        ~bot_think_delay:(Time_ns.Span.of_sec 5.0)
        ~seats
        ~on_update:(fun ~new_logs:_ -> ())
        ~on_bots_changed:(fun () -> ())
        ()
      >>| Result.ok_or_failwith
    in
    let get_state () =
      Rules_session.project_rules_state ~viewer:(Viewer.Seat 0) ~seats_readiness:[] session
    in
    let get_hand_ids () =
      let catalog = View.Card_catalog.create () in
      let view, _ =
        Rules_session.project_view_interned ~catalog ~viewer:(Viewer.Seat 0) session
      in
      let p0 = List.find_exn view.players ~f:(fun p -> p.seat = 0) in
      List.map p0.hand ~f:(fun o -> o.id)
    in
    let%bind () = Rules_session.advance_until_human_or_done session in
    let rs1 = get_state () in
    let r1_ok =
      match rs1.pending_prompt with
      | Some
          (Opening_hand
             { stage = Decide
             ; mulligans_taken = 0
             ; next_mulligan_free = true
             ; can_mulligan = true
             ; bottom_count = 0
             ; hand_card_ids
             }) -> [%equal: int list] hand_card_ids (get_hand_ids ()) && List.length hand_card_ids = 7
      | _ -> false
    in
    (* Take free mulligan #1 *)
    apply_current
      session
      ~seat:0
      (Choose_option_indices { indices = [ 1 ] })
    |> Result.ok_or_failwith;
    let%bind () = Rules_session.advance_until_human_or_done session in
    let rs2 = get_state () in
    let r2_ok =
      match rs2.pending_prompt with
      | Some
          (Opening_hand
             { stage = Decide
             ; mulligans_taken = 1
             ; next_mulligan_free = false
             ; can_mulligan = true
             ; bottom_count = 0
             ; hand_card_ids
             }) -> List.length hand_card_ids = 7
      | _ -> false
    in
    (* Take mulligan #2 (non-free) *)
    apply_current
      session
      ~seat:0
      (Choose_option_indices { indices = [ 1 ] })
    |> Result.ok_or_failwith;
    let%bind () = Rules_session.advance_until_human_or_done session in
    let rs3 = get_state () in
    let r3_ok =
      match rs3.pending_prompt with
      | Some
          (Opening_hand
             { stage = Bottom
             ; mulligans_taken = 2
             ; next_mulligan_free = false
             ; can_mulligan = false
             ; bottom_count = 1
             ; hand_card_ids
             }) -> [%equal: int list] hand_card_ids (get_hand_ids ()) && List.length hand_card_ids = 7
      | _ -> false
    in
    let hand = get_hand_ids () in
    apply_current session ~seat:0 (Choose_option_indices { indices = [ 3 ] })
    |> Result.ok_or_failwith;
    let%bind () = Rules_session.advance_until_human_or_done session in
    let rs4 = get_state () in
    let r4_ok =
      match rs4.pending_prompt with
      | Some (Opening_hand { stage = Decide; mulligans_taken = 2; can_mulligan = true;
                             bottom_count = 0; hand_card_ids; _ }) ->
        [%equal: int list] hand_card_ids (get_hand_ids ())
        && [%equal: int list] hand_card_ids (List.filteri hand ~f:(fun i _ -> i <> 3))
      | _ -> false
    in
    (* Keeping six advances to turn one. The normal draw makes seven. *)
    apply_current session ~seat:0 (Choose_option_indices { indices = [ 0 ] })
    |> Result.ok_or_failwith;
    let%bind () = Rules_session.advance_until_human_or_done session in
    let rs5 = get_state () in
    let in_priority =
      match rs5.pending_prompt with
      | Some (Priority _) -> List.is_empty rs5.mulligan_status
      | _ -> false
    in
    let hand_after_t1_draw = List.length (get_hand_ids ()) in
    let logs = Rules_session.full_log_for_viewer session Viewer.Spectator in
    let has_free_log =
      List.exists logs ~f:(fun l -> String.equal l.text "Alice takes a free mulligan.")
    in
    let has_m2_log =
      List.exists logs ~f:(fun l -> String.equal l.text "Alice mulligans (mulligan #2).")
    in
    let has_kept6_log =
      List.exists logs ~f:(fun l -> String.equal l.text "Alice keeps 6 cards (bottomed 1).")
    in
    let journal = Rules_session.export_replay_journal session in
    let replay_ok =
      Rules_session.verify_replay_journal ~check_invariants:true journal |> Result.is_ok
    in
    Rules_session.close session;
    printf
      "r1=%b r2=%b r3=%b r4=%b priority=%b t1_hand=%d logs=(%b,%b,%b) replay_ok=%b\n"
      r1_ok
      r2_ok
      r3_ok
      r4_ok
      in_priority
      hand_after_t1_draw
      has_free_log
      has_m2_log
      has_kept6_log
      replay_ok;
    return ());
  [%expect
    {|
    r1=true r2=true r3=true r4=true priority=true t1_hand=7 logs=(true,true,true) replay_ok=true
    |}]
;;

let%test_unit "Strict readiness, direct start and fill reject the selected deck by name" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let data_dir = Filename_unix.temp_dir "quadrille_strict_import_" "" in
    let catalog =
      Quadrille_core.Catalog.load_sexp_file "../../catalogs/edh_staples.sexp" |> Or_error.ok_exn
    in
    let deck =
      Quadrille_core.Decklist.of_string
        "Commander: Prosper, Tome-Bound\nDeck:\n96 Swamp\n1 Abrade\n1 Scrap Mastery\n1 Phyrexian Obliterator\n"
      |> Or_error.ok_exn
      |> Quadrille_rules.Deck.of_decklist ~catalog
      |> Result.ok_or_failwith
    in
    let opponent = List.hd_exn (sample_presets ()) in
    let preset =
      { opponent with id = "strict"; name = deck.name; commander = deck.commander.name
                    ; kind = `Pod_deck deck }
    in
    let mgr =
      Room.Manager.create ~data_dir ~scryfall:(offline_scryfall ~data_dir)
        ~presets:[ preset; opponent ] ()
    in
    let c = connect_client mgr in
    let state () = Option.value_exn c.latest_rules in
    Monitor.protect
      ~finally:(fun () ->
        c.close ();
        Room.Manager.close_all_bots mgr;
        Room.Manager.flush_all mgr)
      (fun () ->
        c.send (Hello { room = "strict"; name = "Host"; token = None; max_seats = Some 4
                      ; as_spectator = None });
        let%bind () = wait_until c ~f:(fun c -> Option.is_some c.latest_rules) in
        c.send (Init_rules_mode { seq = 1; mode = Rules_enforced });
        let%bind () = wait_until c ~f:(fun c -> ack_reached c 1) in
        c.send (Load_preset_deck { seq = 2; preset_id = preset.id });
        let%bind () = wait_until c ~f:(fun c -> not (List.is_empty c.import_results)) in
        c.send (Add_bot { seq = 3; name = None; persona = Timmy; engine = Heuristic
                        ; deck = Preset { preset_id = opponent.id }; spark_host = None });
        let%bind () =
          wait_until c ~f:(fun _ -> List.length (state ()).seats_readiness = 2)
        in
        let host = List.hd_exn (state ()).seats_readiness in
        assert (not (state ()).can_start && not host.deck_valid);
        let names = [ "Phyrexian Obliterator"; "Prosper, Tome-Bound"; "Scrap Mastery" ] in
        [%test_eq: string list]
          (List.sort (Option.value_exn host.coverage).missing_rules_cards ~compare:String.compare)
          names;
        let check message =
          List.iter names ~f:(fun name -> assert (String.is_substring message ~substring:name))
        in
        check (Option.value_exn host.deck_error);
        check (Option.value_exn (state ()).start_blocker);
        let reject seq command =
          c.send command;
          let error c = List.Assoc.find c.errors (Some seq) ~equal:(Option.equal Int.equal) in
          let%map () = wait_until c ~f:(fun c -> Option.is_some (error c)) in
          check (Option.value_exn (error c));
          assert (Protocol.Rules_game_phase.equal (state ()).phase Lobby);
          [%test_eq: int] 2 (List.length (state ()).seats_readiness);
          [%test_eq: string option] (Some preset.commander)
            (List.hd_exn (state ()).seats_readiness).commander_name
        in
        let%bind () = reject 4 (Start_rules_game { seq = 4; seed = Some 42 }) in
        reject 5 (Fill_bots_and_start_rules { seq = 5; engine = Heuristic })))
;;

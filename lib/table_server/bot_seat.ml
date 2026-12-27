open! Core
open Async
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Quadrille_table
module P_action = Quadrille_protocol.Action
module P_ids = Quadrille_protocol.Ids
module P_rpc = Quadrille_protocol.Rpc_protocol
module P_talk = Quadrille_protocol.Table_talk

module Sparky_config = struct
  type t =
    { host : string
    ; port : int
    ; model : string
    ; api_key : string option [@sexp_drop_if fun _ -> true]
    ; allow_lan_http : bool
    ; http_timeout : Time_ns.Span.t
    ; cooldown : Time_ns.Span.t
    }
  [@@deriving sexp_of]

  let default
        ?(host = "127.0.0.1")
        ?(port = Quadrille_pod.Openai_agent.Endpoint_config.default_port)
        ?(model = Quadrille_pod.Openai_agent.Endpoint_config.default_model)
        ?api_key
        ?(allow_lan_http = false)
        ?(http_timeout = Time_ns.Span.of_sec 8.0)
        ?(cooldown = Time_ns.Span.of_sec 30.0)
        ()
    =
    { host; port; model; api_key; allow_lan_http; http_timeout; cooldown }
  ;;

  let validate_host = Quadrille_pod.Llm_http.validate_host
end

module Transport = struct
  type incoming =
    | View_update of
        { version : int
        ; view : View.t
        ; log : Visible_log_entry.t list
        ; log_reset : bool
        ; events : Table_event.t list
        }
    | Batch_acked of
        { batch_id : int
        ; any_failed : bool
        }

  type t =
    { seat : Seat.t
    ; send_batch : batch_id:int -> Command.t list -> unit
    ; incoming : incoming Pipe.Reader.t
    ; close : unit -> unit
    }

  let of_local_seat ~seat ~updates ~unpack ~send_command ~detach : t =
    let incoming_reader, incoming_writer = Pipe.create () in
    let first_update = ref true in
    let forward u =
      if not (Pipe.is_closed incoming_writer)
      then (
        let version, view, log, events = unpack u in
        let log_reset = !first_update in
        first_update := false;
        Pipe.write_without_pushback
          incoming_writer
          (View_update { version; view; log; log_reset; events }))
    in
    let rec drain_now () =
      match Pipe.read_now updates with
      | `Ok u ->
        forward u;
        drain_now ()
      | `Nothing_available | `Eof -> ()
    in
    let rec pump () =
      match%bind Pipe.values_available updates with
      | `Eof ->
        drain_now ();
        Pipe.close incoming_writer;
        return ()
      | `Ok ->
        drain_now ();
        pump ()
    in
    don't_wait_for (pump ());
    let send_batch ~batch_id cmds =
      don't_wait_for
        (let%map any_failed =
           Deferred.List.fold cmds ~init:false ~f:(fun failed cmd ->
             match%map send_command cmd with
             | Ok () -> failed
             | Error _ -> true)
         in
         drain_now ();
         if not (Pipe.is_closed incoming_writer)
         then
           Pipe.write_without_pushback
             incoming_writer
             (Batch_acked { batch_id; any_failed }))
    in
    let close () =
      detach ();
      Pipe.close_read updates;
      Pipe.close_read incoming_reader
    in
    { seat; send_batch; incoming = incoming_reader; close }
  ;;

  let of_json_pipe_connection ~room_code ~name ~attach_connection : t Deferred.Or_error.t =
    let c2s_reader, c2s_writer = Pipe.create () in
    let s2c_reader, s2c_writer = Pipe.create () in
    let send_client (msg : Protocol.Client_msg.t) =
      if not (Pipe.is_closed c2s_writer)
      then Pipe.write_without_pushback c2s_writer (Protocol.encode_client_msg msg)
    in
    don't_wait_for (attach_connection ~reader:c2s_reader ~writer:s2c_writer);
    send_client
      (Protocol.Client_msg.Hello
         { room = room_code
         ; name
         ; token = None
         ; max_seats = None
         ; as_spectator = Some false
         });
    let rec wait_welcome () =
      match%bind Pipe.read s2c_reader with
      | `Eof -> return (Or_error.error_string "Bot pipe closed before Welcome")
      | `Ok raw ->
        (match Protocol.decode_server_msg raw with
         | Ok (Protocol.Server_msg.Welcome { viewer = Viewer.Seat seat; _ }) ->
           return (Ok seat)
         | Ok (Protocol.Server_msg.Welcome { viewer = Viewer.Spectator; _ }) ->
           return (Or_error.error_string "No empty seats available in this room")
         | Ok (Protocol.Server_msg.Error { message; _ }) ->
           return (Or_error.error_string message)
         | _ -> wait_welcome ())
    in
    match%bind wait_welcome () with
    | Error err ->
      Pipe.close c2s_writer;
      Pipe.close_read s2c_reader;
      return (Error err)
    | Ok seat ->
      let incoming_reader, incoming_writer = Pipe.create () in
      let catalog = Int.Table.create () in
      let hydrate_obj (o : View.Visible_object.t) : View.Visible_object.t =
        match o.card, o.card_id with
        | Some _, _ | None, None -> o
        | None, Some cid -> { o with card = Hashtbl.find catalog cid }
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
      let hydrate_stack (s : View.Visible_stack_item.t) : View.Visible_stack_item.t =
        match s.card, s.card_id with
        | Some _, _ | None, None -> s
        | None, Some cid -> { s with card = Hashtbl.find catalog cid }
      in
      let current_batch_failed = ref false in
      don't_wait_for
        (let%map () =
           Pipe.iter s2c_reader ~f:(fun raw ->
             (if not (Pipe.is_closed incoming_writer)
              then (
                match Protocol.decode_server_msg raw with
                | Ok
                    (Protocol.Server_msg.View
                      { version; catalog_reset; card_catalog; log_reset; view; log; events; _ })
                  ->
                  if catalog_reset then Hashtbl.clear catalog;
                  List.iter card_catalog ~f:(fun (e : Card_catalog_entry.t) ->
                    Hashtbl.set catalog ~key:e.card_id ~data:e.card);
                  let hydrated_view =
                    { view with
                      players = List.map view.players ~f:hydrate_player
                    ; stack = List.map view.stack ~f:hydrate_stack
                    }
                  in
                  Pipe.write_without_pushback
                    incoming_writer
                    (View_update { version; view = hydrated_view; log; log_reset; events })
                | Ok (Protocol.Server_msg.Error _) ->
                  current_batch_failed := true
                | Ok (Protocol.Server_msg.Pong { ts }) ->
                  let any_failed = !current_batch_failed in
                  current_batch_failed := false;
                  Pipe.write_without_pushback
                    incoming_writer
                    (Batch_acked { batch_id = ts; any_failed })
                | _ -> ()));
             return ())
         in
         Pipe.close incoming_writer);
      let seq = ref 1 in
      let send_batch ~batch_id cmds =
        List.iter cmds ~f:(fun command ->
          let s = !seq in
          incr seq;
          send_client (Protocol.Client_msg.Command { seq = s; command }));
        send_client (Protocol.Client_msg.Ping { ts = batch_id })
      in
      let close () =
        Pipe.close c2s_writer;
        Pipe.close_read s2c_reader;
        Pipe.close_read incoming_reader
      in
      return (Ok { seat; send_batch; incoming = incoming_reader; close })
  ;;
end

module Turn_bookkeeping = struct
  type t =
    { last_turn_key : (int * Seat.t) option [@yojson.default None]
    ; land_played_this_turn : bool [@yojson.default false]
    ; attacked_this_turn : bool [@yojson.default false]
    ; summoning_sick_ids : int list [@yojson.default []]
    }
  [@@deriving sexp_of, compare, equal, yojson]

  let empty =
    { last_turn_key = None
    ; land_played_this_turn = false
    ; attacked_this_turn = false
    ; summoning_sick_ids = []
    }
  ;;
end

type t =
  { seat : Seat.t
  ; name : string
  ; persona : Protocol.Bot_persona.t
  ; engine : Protocol.Bot_engine.t
  ; deck_name : string
  ; mutable paused : bool
  ; mutable stopped : bool
  ; mutable on_stop_fired : bool
  ; mutable status : string
  ; transport : Transport.t
  ; wakeup : unit Ivar.t ref
  ; on_status_change : seat:Seat.t -> status:string -> paused:bool -> unit
  ; on_stop : seat:Seat.t -> unit
  ; turn_bookkeeping_fn : unit -> Turn_bookkeeping.t
  }

let seat t = t.seat
let is_stopped t = t.stopped
let turn_bookkeeping t = t.turn_bookkeeping_fn ()

let info t : Protocol.Bot_seat_info.t =
  { seat = t.seat
  ; name = t.name
  ; persona = t.persona
  ; engine = t.engine
  ; deck_name = t.deck_name
  ; paused = t.paused
  ; status = t.status
  }
;;

let wake t =
  let iv = !(t.wakeup) in
  if Ivar.is_empty iv then Ivar.fill_exn iv ()
;;

let notify_stopped t =
  if not t.on_stop_fired
  then (
    t.on_stop_fired <- true;
    t.on_stop ~seat:t.seat)
;;

let set_status t new_status =
  if (not t.stopped) && (not t.paused) && not (String.equal t.status new_status)
  then (
    t.status <- new_status;
    t.on_status_change ~seat:t.seat ~status:t.status ~paused:t.paused)
;;

let pause t =
  if (not t.stopped) && not t.paused
  then (
    t.paused <- true;
    t.status <- "Paused";
    t.on_status_change ~seat:t.seat ~status:t.status ~paused:true)
;;

let resume t =
  if (not t.stopped) && t.paused
  then (
    t.paused <- false;
    t.status <-
      (match t.engine with
       | Protocol.Bot_engine.Heuristic -> "Ready (Heuristic)"
       | Protocol.Bot_engine.Sparky_llm -> "Ready (Sparky)");
    t.on_status_change ~seat:t.seat ~status:t.status ~paused:false;
    wake t)
;;

let stop t =
  if not t.stopped
  then (
    t.stopped <- true;
    t.paused <- true;
    t.status <- "Removed";
    t.transport.close ();
    wake t;
    notify_stopped t)
;;

let is_deal_message ~bot_name (text : string) =
  let lower = String.lowercase text in
  let bot_lower = String.lowercase (String.strip bot_name) in
  let mentions_me =
    (not (String.is_empty bot_lower)) && String.is_substring lower ~substring:bot_lower
  in
  let deal_keywords =
    [ "truce"; "deal"; "alliance"; "don't attack"; "dont attack"; "team up"; "spare"; "peace" ]
  in
  let has_deal_kw =
    List.exists deal_keywords ~f:(fun kw -> String.is_substring lower ~substring:kw)
  in
  mentions_me || has_deal_kw
;;

let apply_mana_constraint_to_macro
      ~(my_player_opt : View.Player_view.t option)
      ~summoning_sick_ids
      ~(mana_constraint : P_action.Mana_constraint.t option)
      (macro : Bot_macros.Macro.t)
  =
  match mana_constraint, macro, my_player_opt with
  | ( Some { leave_open }
    , Bot_macros.Macro.Cast_from_hand
        ({ object_id; card_name; from_command_zone; _ } as cast)
    , Some me )
    when not (List.is_empty leave_open) ->
    let zone = if from_command_zone then me.command else me.hand in
    (match List.find zone ~f:(fun o -> o.id = object_id) with
     | Some obj ->
       (match Bot_macros.active_face_opt obj with
        | Some face ->
          let tax =
            if from_command_zone && obj.is_commander
            then
              List.find me.commander_casts ~f:(fun c ->
                String.equal c.commander_name card_name)
              |> Option.value_map ~default:0 ~f:(fun c -> c.count * 2)
            else 0
          in
          let core_leave = List.map leave_open ~f:Quadrille_protocol.Card.Color.to_core in
          (match
             Bot_macros.solve_mana_payment_with_reservation
               ~leave_open:core_leave
               ~battlefield:me.battlefield
               ~summoning_sick_ids
               ~mana_cost:face.mana_cost
               ~extra_generic:tax
           with
           | Some tap_ids -> Bot_macros.Macro.Cast_from_hand { cast with tap_ids }
           | None -> macro)
        | None -> macro)
     | None -> macro)
  | _ -> macro
;;

let is_own_strategic_step = function
  | Step.First_main | Step.Second_main | Step.Declare_attackers -> true
  | _ -> false
;;

let reseq_deed ~seq = function
  | P_talk.Public_deed.Combat_damage d -> P_talk.Public_deed.Combat_damage { d with seq }
  | P_talk.Public_deed.Destroyed_permanent d ->
    P_talk.Public_deed.Destroyed_permanent { d with seq }
  | P_talk.Public_deed.Countered_spell d -> P_talk.Public_deed.Countered_spell { d with seq }
  | P_talk.Public_deed.Spell_damage d -> P_talk.Public_deed.Spell_damage { d with seq }
;;

let max_recent_log = 64
let max_pending_event_batches = 256

let spawn_with_transport
      ~room_code
      ~name
      ~persona
      ~engine
      ~deck_name
      ~deck_primer
      ~commanders
      ~mainboard
      ~(sparky_config : Sparky_config.t)
      ?(think_delay = Time_ns.Span.of_ms 450.0)
      ?(load_deck_on_spawn = true)
      ?(initial_turn_bookkeeping = Turn_bookkeeping.empty)
      ~(transport : Transport.t)
      ~on_status_change
      ?(on_stop = fun ~seat:_ -> ())
      ()
  : t Deferred.t
  =
  let my_seat = transport.seat in
  let next_batch_id = ref 1 in
  let in_flight_batch : int option ref = ref None in
  let pending_failed_batch = ref false in
  let send_commands (cmds : Command.t list) =
    if not (List.is_empty cmds)
    then (
      let bid = !next_batch_id in
      incr next_batch_id;
      in_flight_batch := Some bid;
      transport.send_batch ~batch_id:bid cmds)
  in
  let send_macros (macros : Bot_macros.Macro.t list) =
    List.concat_map macros ~f:(Bot_macros.to_commands ~seat:my_seat) |> send_commands
  in
  (* Load the bot's deck immediately through the typed local transport unless we are
     re-attaching to a restored seat whose deck & board are already persisted. *)
  if load_deck_on_spawn
  then
    send_commands
      [ Command.Load_deck { commanders; mainboard; shuffle_and_draw_opening = true } ];
  let pod_persona = Protocol.Bot_persona.to_pod_persona persona in
  let heuristic_agent = Quadrille_pod.Heuristic_agent.create ~name ~persona:pod_persona () in
  let telemetry = Quadrille_pod.Openai_agent.Telemetry.create () in
  let llm_agent_opt =
    match engine with
    | Protocol.Bot_engine.Heuristic -> None
    | Protocol.Bot_engine.Sparky_llm ->
      let tier_1 =
        Quadrille_pod.Openai_agent.Endpoint_config.sparky_flare_default
          ~host:sparky_config.host
          ~port:sparky_config.port
          ~model:sparky_config.model
          ?api_key:sparky_config.api_key
          ~allow_lan_http:sparky_config.allow_lan_http
          ~reasoning_effort:"none"
          ~max_tokens:384
          ()
      in
      let tier_2 =
        Quadrille_pod.Openai_agent.Endpoint_config.sparky_flare_default
          ~host:sparky_config.host
          ~port:sparky_config.port
          ~model:sparky_config.model
          ?api_key:sparky_config.api_key
          ~allow_lan_http:sparky_config.allow_lan_http
          ~reasoning_effort:"low"
          ~max_tokens:768
          ()
      in
      Some
        (Quadrille_pod.Openai_agent.create
           ~name
           ~persona:pod_persona
           ~tier_1
           ~tier_2
           ~http_timeout:sparky_config.http_timeout
           ~telemetry
           ())
  in
  let initial_status =
    match engine with
    | Protocol.Bot_engine.Heuristic -> "Ready (Heuristic)"
    | Protocol.Bot_engine.Sparky_llm -> "Ready (Sparky)"
  in
  let last_turn_key : (int * Seat.t) option ref =
    ref initial_turn_bookkeeping.last_turn_key
  in
  let land_played_this_turn = ref initial_turn_bookkeeping.land_played_this_turn in
  let attacked_this_turn = ref initial_turn_bookkeeping.attacked_this_turn in
  let known_bf_ids = ref Int.Set.empty in
  let summoning_sick_ids =
    ref (Int.Set.of_list initial_turn_bookkeeping.summoning_sick_ids)
  in
  let t =
    { seat = my_seat
    ; name
    ; persona
    ; engine
    ; deck_name
    ; paused = false
    ; stopped = false
    ; on_stop_fired = false
    ; status = initial_status
    ; transport
    ; wakeup = ref (Ivar.create ())
    ; on_status_change
    ; on_stop
    ; turn_bookkeeping_fn =
        (fun () ->
          { Turn_bookkeeping.last_turn_key = !last_turn_key
          ; land_played_this_turn = !land_played_this_turn
          ; attacked_this_turn = !attacked_this_turn
          ; summoning_sick_ids = Set.to_list !summoning_sick_ids
          })
    }
  in
  let game_id = P_ids.Game_id.of_int (Int.abs (String.hash room_code)) in
  let full_primer =
    sprintf "%s %s" (Protocol.Bot_persona.tabletop_flavor_blurb persona) deck_primer
  in
  (* Permanent protocol seat for this bot: 0..3 stay in their direct slot, 4..5 map to Seat_0 *)
  let my_proto_seat = Bot_bridge.Seat_mapping.stable_proto_seat_for my_seat in
  let%bind () =
    heuristic_agent.on_seat_assigned
      ~game_id
      ~seat:my_proto_seat
      ~deck_name
      ~deck_primer:full_primer
  in
  let%bind () =
    match llm_agent_opt with
    | None -> return ()
    | Some llm ->
      llm.on_seat_assigned
        ~game_id
        ~seat:my_proto_seat
        ~deck_name
        ~deck_primer:full_primer
  in
  let latest_state : (int * View.t) option ref = ref None in
  let recent_log : Visible_log_entry.t Queue.t = Queue.create () in
  let recent_log_ids : Int.Hash_set.t = Int.Hash_set.create () in
  let pending_events : (int * View.t * Table_event.t list) Queue.t = Queue.create () in
  let sparky_backoff_until : Time_ns.t option ref = ref None in
  let sparky_available () =
    match llm_agent_opt, !sparky_backoff_until with
    | None, _ -> false
    | Some _, None -> true
    | Some _, Some until_ts -> Time_ns.(now () >= until_ts)
  in
  let run_decide ~decision_id ~tier ~seat_view ~prompt =
    match llm_agent_opt with
    | Some llm when sparky_available () ->
      set_status t "Thinking (Sparky)…";
      let before_fb = Quadrille_pod.Openai_agent.Telemetry.fallbacks telemetry in
      let%map action, meta =
        llm.decide ~decision_id ~tier ~view:seat_view ~prompt ~retry_error:None
      in
      let after_fb = Quadrille_pod.Openai_agent.Telemetry.fallbacks telemetry in
      if after_fb > before_fb
      then (
        sparky_backoff_until := Some (Time_ns.add (Time_ns.now ()) sparky_config.cooldown);
        set_status t "Heuristic fallback (Sparky asleep)")
      else (
        sparky_backoff_until := None;
        set_status t "Ready (Sparky)");
      action, meta
    | Some _ ->
      set_status t "Heuristic fallback (Sparky asleep)";
      heuristic_agent.decide ~decision_id ~tier ~view:seat_view ~prompt ~retry_error:None
    | None ->
      set_status t "Ready (Heuristic)";
      heuristic_agent.decide ~decision_id ~tier ~view:seat_view ~prompt ~retry_error:None
  in
  let run_speak ~window_id ~trigger ~seat_view =
    match llm_agent_opt with
    | Some llm when sparky_available () ->
      let before_fb = Quadrille_pod.Openai_agent.Telemetry.fallbacks telemetry in
      let%map res = llm.speak ~window_id ~trigger ~view:seat_view ~max_chars:160 in
      let after_fb = Quadrille_pod.Openai_agent.Telemetry.fallbacks telemetry in
      if after_fb > before_fb
      then (
        sparky_backoff_until := Some (Time_ns.add (Time_ns.now ()) sparky_config.cooldown);
        set_status t "Heuristic fallback (Sparky asleep)")
      else sparky_backoff_until := None;
      res
    | _ -> heuristic_agent.speak ~window_id ~trigger ~view:seat_view ~max_chars:160
  in
  (* Background reader: stores newest View snapshot (monotonic version guard),
     maintains rolling recent_log buffer, buffers bounded snapshotted Table_events,
     and tracks FIFO batch acks & command failure signals. *)
  don't_wait_for
    (let%map () =
       Pipe.iter transport.incoming ~f:(fun ev ->
         (match ev with
          | Transport.View_update { version; view; log; log_reset; events } ->
            let should_update =
              match !latest_state with
              | None -> true
              | Some (prev_ver, _) -> version >= prev_ver
            in
            if should_update then latest_state := Some (version, view);
            if log_reset
            then (
              Queue.clear recent_log;
              Hash_set.clear recent_log_ids);
            List.iter log ~f:(fun (e : Visible_log_entry.t) ->
              if not (Hash_set.mem recent_log_ids e.id)
              then (
                Hash_set.add recent_log_ids e.id;
                Queue.enqueue recent_log e;
                while Queue.length recent_log > max_recent_log do
                  match Queue.dequeue recent_log with
                  | Some old -> Hash_set.remove recent_log_ids old.id
                  | None -> ()
                done));
            if not (List.is_empty events)
            then (
              if Queue.length pending_events >= max_pending_event_batches
              then ignore (Queue.dequeue pending_events);
              Queue.enqueue pending_events (version, view, events));
            wake t
          | Transport.Batch_acked { batch_id; any_failed } ->
            if Option.equal Int.equal !in_flight_batch (Some batch_id)
            then (
              in_flight_batch := None;
              if any_failed then pending_failed_batch := true;
              wake t));
         return ())
     in
     t.stopped <- true;
     t.paused <- true;
     t.status <- "Removed";
     wake t;
     notify_stopped t);
  (* Per-bot actor loop (coalesced, strictly driven by View.t) *)
  let decision_seq = ref 1 in
  let talk_seq = ref 1 in
  let deed_seq = ref 0 in
  let last_acted_version = ref (-1) in
  let last_fallback_pass_version = ref (-1) in
  let seat_mapping_ref : Bot_bridge.Seat_mapping.t option ref = ref None in
  let social_ledger = ref (P_talk.Social_ledger.empty ~self:my_proto_seat) in
  let last_reconciled_log_id = ref 0 in
  let last_replied_event_ver = ref 0 in
  let last_replied_log_id = ref 0 in
  let seeded_restore_watermarks = ref load_deck_on_spawn in
  let talked_turn_key : (int * Seat.t) option ref = ref None in
  let talked_combat_key : (int * Seat.t) option ref = ref None in
  let talked_stack_ids = ref Int.Set.empty in
  let is_superseded ~version =
    match !latest_state with
    | Some (v', _) -> v' <> version
    | None -> true
  in
  let should_abort ~version = t.stopped || t.paused || is_superseded ~version in
  let wait_for_wakeup () =
    let iv = !(t.wakeup) in
    let%map () = Ivar.read iv in
    t.wakeup := Ivar.create ()
  in
  let emit_talk ~is_aborted ~mapping ~seat_view ~trigger ~(view : View.t) ~record_deal =
    let wid = P_ids.Talk_window_id.of_int !talk_seq in
    incr talk_seq;
    let%map res = run_speak ~window_id:wid ~trigger ~seat_view in
    if is_aborted ()
    then []
    else (
      let sanitized = P_talk.Submission.sanitize ~max_chars:160 res.submission in
      match sanitized with
      | P_talk.Submission.Silent -> []
      | P_talk.Submission.Speak { text; _ } ->
        if (not (String.is_empty (String.strip text)))
           && not (P_talk.Submission.is_echo ~recent:seat_view.recent_talk ~candidate:text)
        then (
          (if record_deal
           then (
             match res.intent, trigger with
             | Some (P_talk.Deal_intent.Accept { proposer }), P_talk.Trigger.Deal_reply _ ->
               let deal : P_talk.Deal_entry.t =
                 { proposer
                 ; counterparty = Bot_bridge.Seat_mapping.my_proto_seat mapping
                 ; kind = P_talk.Deal_kind.Truce
                 ; summary = text
                 ; turn_made = view.turn_number
                 ; expires_turn = view.turn_number + 2
                 ; status = P_talk.Deal_status.Active
                 ; created_seq = !deed_seq
                 }
               in
               social_ledger := P_talk.Social_ledger.record_deal !social_ledger deal;
               heuristic_agent.on_deal_agreed ~deal;
               Option.iter llm_agent_opt ~f:(fun a -> a.on_deal_agreed ~deal)
             | _ -> ()));
          [ Bot_macros.Macro.Table_talk { message = text } ])
        else [])
  in
  let rec actor_loop () =
    if t.stopped
    then return ()
    else if Option.is_some !in_flight_batch
    then (
      let%bind () = wait_for_wakeup () in
      actor_loop ())
    else (
      match !latest_state with
      | None ->
        let%bind () = wait_for_wakeup () in
        actor_loop ()
      | Some (version, view) ->
        let rolling_log = Queue.to_list recent_log in
        let turn_key = view.turn_number, view.active_player in
        let my_player_opt = List.find view.players ~f:(fun p -> p.seat = my_seat) in
        if not !seeded_restore_watermarks
        then (
          seeded_restore_watermarks := true;
          let current_bf_ids =
            match my_player_opt with
            | Some me -> List.map me.battlefield ~f:(fun o -> o.id) |> Int.Set.of_list
            | None -> Int.Set.empty
          in
          known_bf_ids := current_bf_ids;
          let restored_same_turn =
            match initial_turn_bookkeeping.last_turn_key with
            | Some prev -> Tuple2.equal ~eq1:Int.equal ~eq2:Int.equal prev turn_key
            | None -> false
          in
          if restored_same_turn
          then (
            last_turn_key := Some turn_key;
            land_played_this_turn := initial_turn_bookkeeping.land_played_this_turn;
            attacked_this_turn := initial_turn_bookkeeping.attacked_this_turn;
            summoning_sick_ids
            := Set.inter
                 current_bf_ids
                 (Int.Set.of_list initial_turn_bookkeeping.summoning_sick_ids))
          else (
            last_turn_key := Some turn_key;
            land_played_this_turn := false;
            summoning_sick_ids := Int.Set.empty;
            attacked_this_turn
            := Int.equal view.active_player my_seat
               &&
               match view.step with
               | Step.Declare_blockers
               | Step.Combat_damage
               | Step.End_of_combat
               | Step.Second_main
               | Step.End_step
               | Step.Cleanup -> true
               | Step.Untap
               | Step.Upkeep
               | Step.Draw
               | Step.First_main
               | Step.Beginning_of_combat
               | Step.Declare_attackers -> false);
          let max_hist_id =
            List.fold rolling_log ~init:0 ~f:(fun acc e -> Int.max acc e.id)
          in
          last_reconciled_log_id := max_hist_id;
          last_replied_log_id := max_hist_id;
          last_replied_event_ver := version);
        (* Update local battlefield / turn / summoning sickness tracking from View.t *)
        (match !last_turn_key with
         | Some prev when Tuple2.equal ~eq1:Int.equal ~eq2:Int.equal prev turn_key -> ()
         | _ ->
           last_turn_key := Some turn_key;
           land_played_this_turn := false;
           attacked_this_turn := false;
           summoning_sick_ids := Int.Set.empty);
        (match my_player_opt with
         | Some me ->
           let current_bf_ids =
             List.map me.battlefield ~f:(fun o -> o.id) |> Int.Set.of_list
           in
           let newly_entered = Set.diff current_bf_ids !known_bf_ids in
           if not (Set.is_empty newly_entered)
           then summoning_sick_ids := Set.union !summoning_sick_ids newly_entered;
           known_bf_ids := current_bf_ids
         | None -> ());
        let mapping =
          Bot_bridge.Seat_mapping.create
            ?previous:!seat_mapping_ref
            ~my_seat
            ~players:view.players
            ()
        in
        seat_mapping_ref := Some mapping;
        (* Reconcile public deeds with private Social_ledger directly from structured
           redacted [Table_event.t list] using each batch's snapshotted [View.t] and
           a dedicated monotonic bot-local [deed_seq] counter (falling back to log
           entries only when no structured event batches arrived). *)
        let drained_event_batches = Queue.to_list pending_events in
        Queue.clear pending_events;
        let max_rolling_log_id =
          List.fold rolling_log ~init:!last_reconciled_log_id ~f:(fun acc e ->
            Int.max acc e.id)
        in
        let new_log_entries =
          List.filter rolling_log ~f:(fun e -> e.id > !last_reconciled_log_id)
        in
        last_reconciled_log_id := max_rolling_log_id;
        let deeds =
          if not (List.is_empty drained_event_batches)
          then
            List.concat_map drained_event_batches ~f:(fun (_ev_ver, ev_view, evs) ->
              let ds =
                Bot_bridge.Deed_extractor.of_events
                  ~mapping
                  ~seq:(!deed_seq + 1)
                  ~view:ev_view
                  evs
              in
              if not (List.is_empty ds) then incr deed_seq;
              ds)
          else if not (List.is_empty new_log_entries)
          then
            Bot_bridge.Deed_extractor.of_visible_log
              ~mapping
              ~players:view.players
              new_log_entries
            |> List.map ~f:(fun d ->
              incr deed_seq;
              reseq_deed ~seq:!deed_seq d)
          else []
        in
        if (not (List.is_empty deeds)) || not (List.is_empty !social_ledger.active_deals)
        then (
          let ledger', verdicts =
            P_talk.Social_ledger.reconcile_with_deeds
              !social_ledger
              ~self:(Bot_bridge.Seat_mapping.my_proto_seat mapping)
              ~current_turn:view.turn_number
              ~max_seq:!deed_seq
              ~deeds
          in
          social_ledger := ledger';
          List.iter verdicts ~f:(fun (deal, culprit, reason) ->
            heuristic_agent.on_deal_status_changed ~deal ~culprit ~reason;
            Option.iter llm_agent_opt ~f:(fun a ->
              a.on_deal_status_changed ~deal ~culprit ~reason)));
        let deck_loaded =
          match my_player_opt with
          | None -> false
          | Some me ->
            me.hand_count > 0
            || me.library_count > 0
            || not (List.is_empty me.command)
        in
        let enough_players = List.length view.players >= 2 in
        (* Check for incoming deal/table-talk directed at this bot via structured
           [Table_event.Chat_posted] (or log fallback), with strictly separate
           version vs log-id watermarks. *)
        let%bind () =
          if t.paused || (not deck_loaded) || not enough_players
          then return ()
          else (
            let event_deal =
              List.rev drained_event_batches
              |> List.find_map ~f:(fun (ev_ver, _ev_view, evs) ->
                if ev_ver <= !last_replied_event_ver
                then None
                else
                  List.rev evs
                  |> List.find_map ~f:(function
                    | Table_event.Chat_posted { seat = actor; message }
                      when actor <> my_seat && is_deal_message ~bot_name:name message ->
                      Some (`Event ev_ver, actor, message)
                    | _ -> None))
            in
            let incoming_deal =
              match event_deal with
              | Some _ as hit -> hit
              | None ->
                if not (List.is_empty drained_event_batches)
                then (
                  (* Structured events are active; advance log reply watermark past
                     entries already covered by these updates so they don't re-trigger. *)
                  last_replied_log_id := Int.max !last_replied_log_id max_rolling_log_id;
                  None)
                else
                  List.rev rolling_log
                  |> List.find_map ~f:(fun e ->
                    match e.kind, e.actor with
                    | Log_kind.Chat, Some actor
                      when e.id > !last_replied_log_id
                           && actor <> my_seat
                           && is_deal_message ~bot_name:name e.text ->
                      Some (`Log e.id, actor, e.text)
                    | _ -> None)
            in
            match incoming_deal with
            | None -> return ()
            | Some (wm, actor_seat, offer_text) ->
              (match wm with
               | `Event ev_ver ->
                 last_replied_event_ver := Int.max !last_replied_event_ver ev_ver;
                 last_replied_log_id := Int.max !last_replied_log_id max_rolling_log_id
               | `Log log_id ->
                 last_replied_log_id := Int.max !last_replied_log_id log_id);
              let mapped_proposer = Bot_bridge.Seat_mapping.to_proto mapping actor_seat in
              let proposer, record_deal =
                match mapped_proposer with
                | Some p -> p, true
                | None ->
                  (* Unprojected 5th/6th seat addressed us: reply in chat without
                     mis-attributing a formal Social_ledger deal to another seat. *)
                  Bot_bridge.Seat_mapping.fallback_opponent_proto_seat mapping, false
              in
              let seat_view =
                Bot_bridge.build_seat_view
                  ~game_id
                  ~mapping
                  ~my_seat
                  ~deck_name
                  ~summoning_sick_ids:!summoning_sick_ids
                  ~log:rolling_log
                  view
              in
              let trigger =
                P_talk.Trigger.Deal_reply
                  { proposer; offer_text; allow_counter = false }
              in
              let%map talk_macros =
                emit_talk
                  ~is_aborted:(fun () -> t.stopped || t.paused)
                  ~mapping
                  ~seat_view
                  ~trigger
                  ~view
                  ~record_deal
              in
              if (not t.stopped) && not t.paused then send_macros talk_macros)
        in
        if Option.is_some !in_flight_batch
        then (
          let%bind () = wait_for_wakeup () in
          actor_loop ())
        else if t.stopped
        then return ()
        else if is_superseded ~version
        then actor_loop ()
        else if t.paused
        then (
          if version > !last_acted_version then pending_failed_batch := false;
          let%bind () = wait_for_wakeup () in
          actor_loop ())
        else (
          let has_priority =
            match view.priority with
            | Some s -> s = my_seat
            | None -> false
          in
          let had_failed_batch = !pending_failed_batch in
          if (not t.paused) || version > !last_acted_version
          then pending_failed_batch := false;
          (* If the previous command batch failed and we STILL hold priority at the
             same version, fall back to Pass_priority once so the table never deadlocks. *)
          if had_failed_batch
             && (not t.stopped)
             && (not t.paused)
             && deck_loaded
             && enough_players
             && has_priority
             && version = !last_acted_version
             && version > !last_fallback_pass_version
          then (
            last_fallback_pass_version := version;
            send_macros [ Bot_macros.Macro.Pass_priority ];
            actor_loop ())
          else (
            (* Smart default Auto_pass: whenever it's an opponent's turn with an empty stack
               and our auto-pass is Off, immediately arm Until_my_next_turn so humans NEVER
               wait on bot round-trips at trivial priority windows. (State.apply automatically
               wakes us on opponent Cast / Add_stack_placeholder and resets at our Untap.) *)
            let need_proactive_autopass =
              (not t.paused)
              && deck_loaded
              && enough_players
              && version > !last_acted_version
              && view.active_player <> my_seat
              && List.is_empty view.stack
              && Option.value_map my_player_opt ~default:false ~f:(fun me ->
                Auto_pass.equal me.auto_pass Auto_pass.Off)
            in
            if need_proactive_autopass
            then (
              last_acted_version := version;
              send_macros
                [ Bot_macros.Macro.Set_auto_pass { mode = Auto_pass.Until_my_next_turn } ];
              actor_loop ())
            else if
              t.paused
              || (not deck_loaded)
              || (not enough_players)
              || (not has_priority)
              || version <= !last_acted_version
            then (
              let%bind () = wait_for_wakeup () in
              actor_loop ())
            else (
              (* Opponent's turn with priority (woken by a stack item):
                 Zero LLM latency unless we actually hold a castable instant/flash response! *)
              if view.active_player <> my_seat
              then (
                let can_respond =
                  (not (List.is_empty view.stack))
                  && Bot_bridge.has_castable_instant_response
                       ~mapping
                       ~my_seat
                       ~summoning_sick_ids:!summoning_sick_ids
                       view
                in
                if not can_respond
                then (
                  last_acted_version := version;
                  send_macros
                    [ Bot_macros.Macro.Set_auto_pass { mode = Auto_pass.Until_my_next_turn } ];
                  actor_loop ())
                else (
                  let delay =
                    if Time_ns.Span.(think_delay <= zero)
                    then Time_ns.Span.zero
                    else Time_ns.Span.min think_delay (Time_ns.Span.of_ms 140.0)
                  in
                  let%bind () =
                    if Time_ns.Span.(delay > zero) then Clock_ns.after delay else return ()
                  in
                  if should_abort ~version
                  then actor_loop ()
                  else (
                    let seat_view =
                      Bot_bridge.build_seat_view
                        ~game_id
                        ~mapping
                        ~my_seat
                        ~deck_name
                        ~summoning_sick_ids:!summoning_sick_ids
                        ~log:rolling_log
                        view
                    in
                    let stack_talk_id_opt =
                      match view.stack with
                      | top :: _
                        when top.controller <> my_seat
                             && (not (Set.mem !talked_stack_ids top.id))
                             && Option.value_map top.card ~default:false ~f:(fun c ->
                               c.cmc >= 5
                               || String.is_substring
                                    (String.lowercase c.oracle_text)
                                    ~substring:"destroy all") -> Some top
                      | _ -> None
                    in
                    let%bind talk_macros =
                      match stack_talk_id_opt with
                      | Some top ->
                        let caster =
                          Bot_bridge.Seat_mapping.to_proto mapping top.controller
                          |> Option.value
                               ~default:
                                 (Bot_bridge.Seat_mapping.fallback_opponent_proto_seat
                                    mapping)
                        in
                        emit_talk
                          ~is_aborted:(fun () -> should_abort ~version)
                          ~mapping
                          ~seat_view
                          ~trigger:
                            (P_talk.Trigger.High_leverage_stack
                               { caster; spell_name = top.label })
                          ~view
                          ~record_deal:false
                      | None -> return []
                    in
                    if should_abort ~version
                    then actor_loop ()
                    else (
                      let choices =
                        Bot_bridge.legal_priority_choices
                          ~mapping
                          ~my_seat
                          ~land_played_this_turn:true
                          ~summoning_sick_ids:!summoning_sick_ids
                          view
                      in
                      match choices with
                      | [] | [ _ ] ->
                        Option.iter stack_talk_id_opt ~f:(fun top ->
                          talked_stack_ids := Set.add !talked_stack_ids top.id);
                        last_acted_version := version;
                        send_macros
                          (talk_macros
                           @ [ Bot_macros.Macro.Set_auto_pass
                                 { mode = Auto_pass.Until_my_next_turn }
                             ]);
                        actor_loop ()
                      | _ ->
                        let did = P_ids.Decision_id.of_int !decision_seq in
                        incr decision_seq;
                        let prompt =
                          P_action.Prompt_kind.Priority (List.map choices ~f:fst)
                        in
                        let%bind action, _meta =
                          run_decide
                            ~decision_id:did
                            ~tier:P_rpc.Decision_tier.Tier_2_strategic
                            ~seat_view
                            ~prompt
                        in
                        if should_abort ~version
                        then actor_loop ()
                        else (
                          Option.iter stack_talk_id_opt ~f:(fun top ->
                            talked_stack_ids := Set.add !talked_stack_ids top.id);
                          let chosen_macro =
                            match action with
                            | P_action.Choose_legal_index { index; mana_constraint } ->
                              (match List.nth choices index with
                               | Some (_, m) ->
                                 apply_mana_constraint_to_macro
                                   ~my_player_opt
                                   ~summoning_sick_ids:!summoning_sick_ids
                                   ~mana_constraint
                                   m
                               | None -> Bot_macros.Macro.Pass_priority)
                            | P_action.Pass _ | _ -> Bot_macros.Macro.Pass_priority
                          in
                          last_acted_version := version;
                          send_macros (talk_macros @ [ chosen_macro ]);
                          actor_loop ())))))
              else (
                (* Bot's own turn *)
                (* Tier-0 non-strategic steps (Upkeep, Draw, Begin_combat, Blockers, Damage,
                   End_combat, End_step, Cleanup): pass immediately with zero LLM latency
                   when stack is empty (or no instant response). On End_step with empty stack,
                   arm Until_my_next_turn so all upcoming opponent turns auto-pass seamlessly. *)
                let non_strategic_no_response =
                  (not (is_own_strategic_step view.step))
                  && (List.is_empty view.stack
                      || not
                           (Bot_bridge.has_castable_instant_response
                              ~mapping
                              ~my_seat
                              ~summoning_sick_ids:!summoning_sick_ids
                              view))
                in
                if non_strategic_no_response
                then (
                  last_acted_version := version;
                  let macro =
                    if Step.equal view.step Step.End_step && List.is_empty view.stack
                    then
                      Bot_macros.Macro.Set_auto_pass
                        { mode = Auto_pass.Until_my_next_turn }
                    else Bot_macros.Macro.Pass_priority
                  in
                  send_macros [ macro ];
                  actor_loop ())
                else (
                  (* Pace strategic plays gently so humans can follow along on the tabletop *)
                  let%bind () =
                    if Time_ns.Span.(think_delay > zero)
                    then Clock_ns.after think_delay
                    else return ()
                  in
                  if should_abort ~version
                  then actor_loop ()
                  else (
                    let seat_view =
                      Bot_bridge.build_seat_view
                        ~game_id
                        ~mapping
                        ~my_seat
                        ~deck_name
                        ~summoning_sick_ids:!summoning_sick_ids
                        ~log:rolling_log
                        view
                    in
                    let%bind () =
                      (* Case 1: Declare Attackers step on bot's own turn *)
                      if Step.equal view.step Step.Declare_attackers
                         && List.is_empty view.stack
                         && not !attacked_this_turn
                      then (
                        let eligible_attackers, legal_defenders =
                          Bot_bridge.eligible_attackers
                            ~mapping
                            ~my_seat
                            ~summoning_sick_ids:!summoning_sick_ids
                            view
                        in
                        if List.is_empty eligible_attackers || List.is_empty legal_defenders
                        then (
                          attacked_this_turn := true;
                          last_acted_version := version;
                          send_macros [ Bot_macros.Macro.Pass_priority ];
                          return ())
                        else (
                          let should_talk_combat =
                            not
                              (Option.equal
                                 (Tuple2.equal ~eq1:Int.equal ~eq2:Int.equal)
                                 !talked_combat_key
                                 (Some turn_key))
                          in
                          let%bind talk_macros =
                            if not should_talk_combat
                            then return []
                            else
                              emit_talk
                                ~is_aborted:(fun () -> should_abort ~version)
                                ~mapping
                                ~seat_view
                                ~trigger:
                                  (P_talk.Trigger.Attack_bargaining
                                     { attacker =
                                         Bot_bridge.Seat_mapping.my_proto_seat mapping
                                     })
                                ~view
                                ~record_deal:false
                          in
                          if should_abort ~version
                          then return ()
                          else (
                            let did = P_ids.Decision_id.of_int !decision_seq in
                            incr decision_seq;
                            let prompt =
                              P_action.Prompt_kind.Declare_attackers
                                { eligible_attackers; legal_defenders }
                            in
                            let%map action, _meta =
                              run_decide
                                ~decision_id:did
                                ~tier:P_rpc.Decision_tier.Tier_2_strategic
                                ~seat_view
                                ~prompt
                            in
                            if not (should_abort ~version)
                            then (
                              if should_talk_combat then talked_combat_key := Some turn_key;
                              attacked_this_turn := true;
                              last_acted_version := version;
                              let atk_macros =
                                match action with
                                | P_action.Declare_attackers assignments ->
                                  (match
                                     Bot_bridge.attack_assignments_to_macro
                                       ~mapping
                                       ~my_seat
                                       ~summoning_sick_ids:!summoning_sick_ids
                                       view
                                       assignments
                                   with
                                   | Some m -> [ m; Bot_macros.Macro.Pass_priority ]
                                   | None -> [ Bot_macros.Macro.Pass_priority ])
                                | _ -> [ Bot_macros.Macro.Pass_priority ]
                              in
                              send_macros (talk_macros @ atk_macros)))))
                      else (
                        (* Case 2: Main phase or responding to a stack item on bot's own turn *)
                        let should_talk_turn =
                          List.is_empty view.stack
                          && Step.equal view.step Step.First_main
                          && view.turn_number >= 2
                          && not
                               (Option.equal
                                  (Tuple2.equal ~eq1:Int.equal ~eq2:Int.equal)
                                  !talked_turn_key
                                  (Some turn_key))
                        in
                        let%bind talk_macros =
                          if not should_talk_turn
                          then return []
                          else
                            emit_talk
                              ~is_aborted:(fun () -> should_abort ~version)
                              ~mapping
                              ~seat_view
                              ~trigger:
                                (P_talk.Trigger.Start_of_turn
                                   { active =
                                       Bot_bridge.Seat_mapping.my_proto_seat mapping
                                   })
                              ~view
                              ~record_deal:false
                        in
                        if should_abort ~version
                        then return ()
                        else (
                          let choices =
                            Bot_bridge.legal_priority_choices
                              ~mapping
                              ~my_seat
                              ~land_played_this_turn:!land_played_this_turn
                              ~summoning_sick_ids:!summoning_sick_ids
                              view
                          in
                          match choices with
                          | [] | [ _ ] ->
                            if should_talk_turn then talked_turn_key := Some turn_key;
                            last_acted_version := version;
                            send_macros (talk_macros @ [ Bot_macros.Macro.Pass_priority ]);
                            return ()
                          | [ _; (P_action.Legal_choice.Play_land _, land_macro) ] ->
                            if should_talk_turn then talked_turn_key := Some turn_key;
                            land_played_this_turn := true;
                            last_acted_version := version;
                            send_macros (talk_macros @ [ land_macro ]);
                            return ()
                          | _ ->
                            let did = P_ids.Decision_id.of_int !decision_seq in
                            incr decision_seq;
                            let tier =
                              if not (List.is_empty view.stack)
                              then P_rpc.Decision_tier.Tier_2_strategic
                              else P_rpc.Decision_tier.Tier_1_routine
                            in
                            let prompt =
                              P_action.Prompt_kind.Priority (List.map choices ~f:fst)
                            in
                            let%map action, _meta =
                              run_decide ~decision_id:did ~tier ~seat_view ~prompt
                            in
                            if not (should_abort ~version)
                            then (
                              if should_talk_turn then talked_turn_key := Some turn_key;
                              let chosen_macro =
                                match action with
                                | P_action.Choose_legal_index { index; mana_constraint } ->
                                  (match List.nth choices index with
                                   | Some (_, m) ->
                                     apply_mana_constraint_to_macro
                                       ~my_player_opt
                                       ~summoning_sick_ids:!summoning_sick_ids
                                       ~mana_constraint
                                       m
                                   | None -> Bot_macros.Macro.Pass_priority)
                                | P_action.Pass _ | _ -> Bot_macros.Macro.Pass_priority
                              in
                              (match chosen_macro with
                               | Bot_macros.Macro.Play_land _ -> land_played_this_turn := true
                               | _ -> ());
                              last_acted_version := version;
                              send_macros (talk_macros @ [ chosen_macro ]))))
                    in
                    actor_loop ())))))))
  in
  don't_wait_for (actor_loop ());
  return t
;;

let spawn
      ~room_code
      ~name
      ~persona
      ~engine
      ~deck_name
      ~deck_primer
      ~commanders
      ~mainboard
      ~sparky_config
      ?think_delay
      ?load_deck_on_spawn
      ~attach_connection
      ~on_status_change
      ?on_stop
      ()
  : t Deferred.Or_error.t
  =
  match%bind Transport.of_json_pipe_connection ~room_code ~name ~attach_connection with
  | Error err -> return (Error err)
  | Ok transport ->
    let%map t =
      spawn_with_transport
        ~room_code
        ~name
        ~persona
        ~engine
        ~deck_name
        ~deck_primer
        ~commanders
        ~mainboard
        ~sparky_config
        ?think_delay
        ?load_deck_on_spawn
        ~transport
        ~on_status_change
        ?on_stop
        ()
    in
    Ok t
;;

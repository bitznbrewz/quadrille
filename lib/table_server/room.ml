open! Core
open Async
open Quadrille_table
open Room_types
open Room_persistence
open Room_broadcast
module Local_update = Room_types.Local_update
module Local_seat = Room_types.Local_seat

module Manager = struct
  type t = manager_state

  let default_max_rooms = default_max_rooms
  let max_inbound_message_bytes = max_inbound_message_bytes
  let max_outbound_queue = max_outbound_queue

  let default_catalog_candidates =
    [ "catalogs/edh_staples.sexp"
    ; "../catalogs/edh_staples.sexp"
    ; "../../catalogs/edh_staples.sexp"
    ]
  ;;

  let load_base_catalog catalog_path =
    let load path =
      match Quadrille_core.Catalog.load_sexp_file path with
      | Ok c -> c
      | Error _ -> Quadrille_core.Catalog.empty ()
    in
    match catalog_path with
    | Some path -> load path
    | None ->
      (match
         List.find default_catalog_candidates ~f:(fun p ->
           match Sys_unix.file_exists p with
           | `Yes -> true
           | `No | `Unknown -> false)
       with
       | Some path -> load path
       | None -> Quadrille_core.Catalog.empty ())
  ;;

  let create
    ?(max_rooms = default_max_rooms)
    ?(snapshot_interval = default_snapshot_interval)
    ?(debounce_snapshot_delay = Time_ns.Span.of_sec 30.0)
    ~data_dir
    ~scryfall
    ?(sparky_config = Bot_seat.Sparky_config.default ())
    ?(allow_spark_host_override = false)
    ?(bot_think_delay = Time_ns.Span.of_ms 450.0)
    ?presets
    ?catalog_path
    ?custom_card_compiler
    ?(seed_generator = generate_seed)
    ()
    =
    let rooms_dir = Filename.concat data_dir "rooms" in
    ensure_dir rooms_dir;
    let catalog_overlay_path = Filename.concat data_dir "catalog_overlay.sexp" in
    let cr_dsl_overlay_path = Filename.concat data_dir "cr_dsl_overlay.sexp" in
    let presets =
      Option.value_or_thunk presets ~default:(fun () -> Bot_decks.load_presets ())
    in
    let preset_summaries =
      List.map presets ~f:(fun p ->
        { Protocol.Bot_preset_deck.id = p.id
        ; name = p.name
        ; commander = p.commander
        ; source_label = p.source_label
        })
    in
    let bracket_catalog = load_base_catalog catalog_path in
    let catalog_overlay_entries = load_catalog_overlay catalog_overlay_path in
    Map.iter catalog_overlay_entries ~f:(fun entry ->
      Quadrille_core.Catalog.add bracket_catalog entry);
    let cr_dsl_overlay = load_cr_dsl_overlay cr_dsl_overlay_path in
    let card_compiler =
      Card_compiler.create ~sparky_config ?custom_compiler:custom_card_compiler ()
    in
    { data_dir
    ; rooms_dir
    ; catalog_overlay_path
    ; cr_dsl_overlay_path
    ; scryfall
    ; sparky_config
    ; allow_spark_host_override
    ; bot_think_delay
    ; presets
    ; preset_summaries
    ; rooms = String.Table.create ()
    ; room_op_sequencer = Throttle.Sequencer.create ~continue_on_error:true ()
    ; next_conn_id = ref 1
    ; max_rooms = Int.max 1 max_rooms
    ; snapshot_interval = Int.max 1 snapshot_interval
    ; debounce_snapshot_delay
    ; bracket_catalog
    ; catalog_overlay_entries
    ; cr_dsl_overlay
    ; card_compiler
    ; overlay_save_sequencer = Throttle.Sequencer.create ~continue_on_error:true ()
    ; seed_generator
    }
  ;;

  let preset_summaries t = t.preset_summaries
  let sparky_default_host = sparky_default_host
  let catalog_snapshot t = Quadrille_core.Catalog.copy t.bracket_catalog
  let cr_dsl_overlay_snapshot t = t.cr_dsl_overlay

  let close_all_bots t =
    Hashtbl.iter t.rooms ~f:(fun room ->
      let bots = Hashtbl.data room.bots in
      Hashtbl.clear room.bots;
      List.iter bots ~f:Bot_seat.stop;
      Option.iter room.rules_session ~f:Rules_session.close)
  ;;

  let maybe_evict_idle_room t =
    let idle_code =
      Hashtbl.fold t.rooms ~init:None ~f:(fun ~key ~data acc ->
        match acc with
        | Some _ -> acc
        | None -> if is_room_idle data then Some (key, data) else None)
    in
    match idle_code with
    | None -> return false
    | Some (code, room) ->
      (* Immediately neutralize any sleeping debounced snapshot before draining *)
      let%map () = flush_room room in
      if is_room_idle room
      then (
        close_room room;
        (match Hashtbl.find t.rooms code with
         | Some cur when phys_equal cur room -> Hashtbl.remove t.rooms code
         | _ -> ());
        true)
      else false
  ;;

  let with_or_create_room t ~room_code ~max_seats ~f =
    Throttle.enqueue t.room_op_sequencer (fun () ->
      let code = sanitize_room_code room_code in
      match Hashtbl.find t.rooms code with
      | Some room when not room.closed -> return (f room)
      | _ ->
        let%bind can_add =
          if Hashtbl.length t.rooms < t.max_rooms
          then return true
          else maybe_evict_idle_room t
        in
        if not can_add
        then
          return
            (Or_error.errorf
               "Server room capacity reached (maximum %d active rooms)"
               t.max_rooms)
        else (
          match%map try_load_room t code with
          | Some loaded ->
            Hashtbl.set t.rooms ~key:code ~data:loaded;
            f loaded
          | None ->
            let clamped_seats =
              Option.value max_seats ~default:4
              |> Int.clamp_exn ~min:Seat.min_seats ~max:Seat.max_seats
            in
            let init_state = State.create_empty ~seed:(t.seed_generator ()) in
            (* Note: Do NOT write anything to disk here; wait until a valid seat joins. *)
            let room =
              { room_code = code
              ; max_seats = clamped_seats
              ; seat_tokens = []
              ; history = History.create init_state
              ; clients = Int.Table.create ()
              ; local_seats = Int.Table.create ()
              ; bots = Int.Table.create ()
              ; human_seats = Int.Hash_set.create ()
              ; save_sequencer = Throttle.Sequencer.create ~continue_on_error:true ()
              ; persisted_initialized = false
              ; next_event_seq = 1
              ; events_since_snapshot = 0
              ; debounce_gen = 0
              ; closed = false
              ; rules_mode = Protocol.Rules_mode.Manual
              ; rules_lobby_decks = Array.create ~len:4 None
              ; rules_lobby_deck_errors = Array.create ~len:4 None
              ; rules_lobby_bots = Array.create ~len:4 None
              ; rules_session = None
              ; rules_starting = false
              ; last_imported_decks = Array.create ~len:6 None
              ; compiling_cards = false
              ; version_offset = 0
              ; pending_rules_acks = Int.Table.create ()
              }
            in
            Hashtbl.set t.rooms ~key:code ~data:room;
            f room))
  ;;

  let join_room t ~room ~conn_id ~writer ~name ~token ~as_spectator =
    let clean_name = sanitize_player_name name in
    let existing_seat_by_token =
      match token with
      | None -> None
      | Some tok ->
        List.find_map room.seat_tokens ~f:(fun (s, t_val) ->
          if String.equal t_val tok then Some s else None)
    in
    let viewer, issued_token, changed_state =
      match existing_seat_by_token with
      | Some seat ->
        let changed =
          if not (String.is_empty clean_name)
          then (
            match History.rename_player room.history ~seat ~name:clean_name with
            | Ok next_history ->
              if not
                   (State.equal (History.state next_history) (History.state room.history))
              then (
                ensure_persisted_initialized t room;
                room.history <- next_history;
                record_journal_event
                  t
                  room
                  (Journal_event.Player_renamed { seat; name = clean_name });
                true)
              else false
            | Error _ -> false)
          else false
        in
        Viewer.Seat seat, token, changed
      | None ->
        if Option.value as_spectator ~default:false || Option.is_some room.rules_session
        then Viewer.Spectator, None, false
        else (
          let current_state = History.state room.history in
          let vacated_rules_seat =
            if Protocol.Rules_mode.equal
                 room.rules_mode
                 Protocol.Rules_mode.Rules_enforced
            then
              List.find (rules_seat_indices room) ~f:(fun s ->
                s < State.player_count current_state && is_vacated_rules_lobby_seat room s)
            else None
          in
          match vacated_rules_seat with
          | Some seat ->
            (match History.rename_player room.history ~seat ~name:clean_name with
             | Ok next_history ->
               ensure_persisted_initialized t room;
               let tok = generate_token () in
               room.seat_tokens
               <- (seat, tok)
                  :: List.filter room.seat_tokens ~f:(fun (s, _) ->
                    not (Int.equal s seat));
               room.history <- next_history;
               record_journal_event
                 t
                 room
                 (Journal_event.Player_renamed { seat; name = clean_name });
               Viewer.Seat seat, Some tok, true
             | Error _ -> Viewer.Spectator, None, false)
          | None ->
            let effective_max_seats =
              if Protocol.Rules_mode.equal
                   room.rules_mode
                   Protocol.Rules_mode.Rules_enforced
              then rules_target_seats room
              else room.max_seats
            in
            if State.player_count current_state < effective_max_seats
            then (
              match History.add_player room.history ~name:clean_name with
              | Ok (next_history, seat) ->
                (* Capture initial pre-join snapshot before mutating history so replay of
                   Player_added reconstructs cleanly. *)
                ensure_persisted_initialized t room;
                let tok = generate_token () in
                room.seat_tokens <- room.seat_tokens @ [ seat, tok ];
                room.history <- next_history;
                record_journal_event
                  t
                  room
                  (Journal_event.Player_added { seat; name = clean_name; token = tok });
                Viewer.Seat seat, Some tok, true
              | Error _ -> Viewer.Spectator, None, false)
            else Viewer.Spectator, None, false)
    in
    let was_idle = is_room_idle room in
    let had_humans = has_non_bot_seated_player room in
    (match viewer with
     | Viewer.Seat seat -> Hash_set.add room.human_seats seat
     | Viewer.Spectator -> ());
    let client =
      { id = conn_id
      ; viewer
      ; writer
      ; card_catalog = View.Card_catalog.create ()
      ; sent_card_ids = Int.Set.empty
      ; has_sent_initial_view = false
      }
    in
    Hashtbl.set room.clients ~key:conn_id ~data:client;
    ignore
      (send_msg_bounded
         writer
         (Protocol.Server_msg.Welcome
            { room = room.room_code
            ; viewer
            ; token = issued_token
            ; max_seats = room.max_seats
            }));
    if changed_state
    then broadcast_room room ~new_logs:[] ~new_events:[] ~ack_for_conn:None
    else if not
              (send_view_to_client room client ~new_logs:[] ~new_events:[] ~ack_seq:None)
    then Hashtbl.remove room.clients conn_id;
    if (not had_humans) && has_non_bot_seated_player room
    then broadcast_bots t room
    else ignore (send_msg_bounded writer (bots_msg t room));
    if changed_state
       && Protocol.Rules_mode.equal room.rules_mode Protocol.Rules_mode.Rules_enforced
    then broadcast_rules_state t room
    else ignore (send_rules_state_to_client t room client);
    if was_idle
    then Option.iter room.rules_session ~f:Rules_session.resume_auto_paused_bots;
    client
  ;;

  let apply_room_command_core t ~room ~actor ~ack_for_conn cmd =
    if room.closed
    then Or_error.error_string "Room has been closed"
    else (
      match History.apply_with_events room.history ~actor cmd with
      | Error _ as err -> err
      | Ok (next_history, new_logs, new_events) ->
        ensure_persisted_initialized t room;
        room.history <- next_history;
        (* Broadcast immediately — NEVER block broadcast on disk I/O! *)
        broadcast_room room ~new_logs ~new_events ~ack_for_conn;
        record_journal_event
          t
          room
          (Journal_event.Command_applied { actor; command = cmd });
        Ok ())
  ;;

  let attach_local_seat_in_room t ~room ~name ?token ~is_bot () =
    if not (is_active_room t room)
    then Or_error.error_string "Room has been closed"
    else (
      let clean_name = sanitize_player_name name in
      let existing_seat_by_token =
        match token with
        | None -> None
        | Some tok ->
          List.find_map room.seat_tokens ~f:(fun (s, t_val) ->
            if String.equal t_val tok then Some (s, t_val) else None)
      in
      let seat_result =
        match existing_seat_by_token with
        | Some (seat, tok) ->
          let changed =
            if not (String.is_empty clean_name)
            then (
              match History.rename_player room.history ~seat ~name:clean_name with
              | Ok next_history
                when not
                       (State.equal
                          (History.state next_history)
                          (History.state room.history)) ->
                ensure_persisted_initialized t room;
                room.history <- next_history;
                record_journal_event
                  t
                  room
                  (Journal_event.Player_renamed { seat; name = clean_name });
                true
              | _ -> false)
            else false
          in
          Ok (seat, tok, changed)
        | None ->
          let current_state = History.state room.history in
          if State.player_count current_state >= room.max_seats
          then
            Or_error.errorf
              "Room %s is full (maximum %d seats)"
              room.room_code
              room.max_seats
          else (
            match History.add_player room.history ~name:clean_name with
            | Error _ as err -> err
            | Ok (next_history, seat) ->
              ensure_persisted_initialized t room;
              let tok = generate_token () in
              room.seat_tokens <- room.seat_tokens @ [ seat, tok ];
              room.history <- next_history;
              record_journal_event
                t
                room
                (Journal_event.Player_added { seat; name = clean_name; token = tok });
              Ok (seat, tok, true))
      in
      match seat_result with
      | Error _ as err ->
        cleanup_room_if_unused t room;
        err
      | Ok (seat, tok, changed_state) ->
        let had_humans = has_non_bot_seated_player room in
        if not is_bot then Hash_set.add room.human_seats seat;
        let conn_id = !(t.next_conn_id) in
        incr t.next_conn_id;
        let updates_reader, updates_writer = Pipe.create () in
        let detached = ref false in
        let local_conn =
          { id = conn_id; seat; is_bot; writer = updates_writer; detached }
        in
        Hashtbl.set room.local_seats ~key:conn_id ~data:local_conn;
        if changed_state
        then (
          (* Notify existing WS clients & other local seats; send full initial snapshot to
             new local seat *)
          Hashtbl.remove room.local_seats conn_id;
          broadcast_room room ~new_logs:[] ~new_events:[] ~ack_for_conn:None;
          Hashtbl.set room.local_seats ~key:conn_id ~data:local_conn);
        if (not had_humans) && has_non_bot_seated_player room then broadcast_bots t room;
        let initial_update : Local_update.t =
          { version = History.version room.history
          ; can_undo = History.can_undo room.history
          ; view = View.for_viewer (History.state room.history) (Viewer.Seat seat)
          ; log = History.log_for_viewer room.history (Viewer.Seat seat)
          ; events = []
          }
        in
        if not (send_local_bounded updates_writer initial_update)
        then (
          detached := true;
          Hashtbl.remove room.local_seats conn_id);
        let detach_fn () =
          if not !detached
          then (
            detached := true;
            Hashtbl.remove room.local_seats conn_id;
            Pipe.close updates_writer;
            maybe_pause_abandoned_bots room;
            cleanup_room_if_unused t room)
        in
        let send_command_fn cmd =
          if !detached
          then return (Or_error.error_string "Local seat has been detached")
          else return (apply_room_command_core t ~room ~actor:seat ~ack_for_conn:None cmd)
        in
        Ok
          { Local_seat.room_code = room.room_code
          ; seat
          ; token = tok
          ; updates = updates_reader
          ; send_command_fn
          ; detach_fn
          })
  ;;

  let attach_local_seat t ~room:room_code ~name ?token ?max_seats () =
    with_or_create_room t ~room_code ~max_seats ~f:(fun room ->
      attach_local_seat_in_room t ~room ~name ?token ~is_bot:false ())
  ;;

  let handle_connection t ~reader ~writer =
    let callbacks : Room_ws_dispatch.Callbacks.t =
      { with_or_create_room =
          (fun ~room_code ~max_seats ~f -> with_or_create_room t ~room_code ~max_seats ~f)
      ; join_room =
          (fun ~room ~conn_id ~writer ~name ~token ~as_spectator ->
            join_room t ~room ~conn_id ~writer ~name ~token ~as_spectator)
      ; apply_room_command_core =
          (fun ~room ~actor ~ack_for_conn cmd ->
            apply_room_command_core t ~room ~actor ~ack_for_conn cmd)
      ; attach_local_seat_in_room =
          (fun ~room ~name ~is_bot -> attach_local_seat_in_room t ~room ~name ~is_bot ())
      }
    in
    Room_ws_dispatch.handle_connection t ~callbacks ~reader ~writer
  ;;

  let flush_all = flush_all
end

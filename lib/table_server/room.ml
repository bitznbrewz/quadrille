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
    ?engine_upgrade_config
    ?(allow_seated_engine_upgrade = false)
    ?(seed_generator = generate_seed)
    ()
    =
    let rooms_dir = Filename.concat data_dir "rooms" in
    ensure_dir rooms_dir;
    let catalog_overlay_path = Filename.concat data_dir "catalog_overlay.sexp" in
    let cr_dsl_overlay_path = Filename.concat data_dir "cr_dsl_overlay.sexp" in
    let cr_dsl_overlay_meta_path = Filename.concat data_dir "cr_dsl_overlay.meta.json" in
    let cr_dsl_ir_cache_path = Filename.concat data_dir "cr_dsl_ir_cache.json" in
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
    let cr_dsl_ir_generation, cr_dsl_ir_cache, quarantined_ir_keys =
      load_cr_dsl_ir_cache cr_dsl_ir_cache_path
    in
    let cr_dsl_overlay =
      load_cr_dsl_overlay
        ~ir_cache:cr_dsl_ir_cache
        ~ir_generation:cr_dsl_ir_generation
        ~quarantined_ir_keys
        ~meta_path:cr_dsl_overlay_meta_path
        cr_dsl_overlay_path
    in
    let card_compiler =
      Card_compiler.create ~sparky_config ?custom_compiler:custom_card_compiler ()
    in
    let engine_upgrade = Engine_upgrade.create ?config:engine_upgrade_config () in
    { data_dir
    ; rooms_dir
    ; catalog_overlay_path
    ; cr_dsl_overlay_path
    ; cr_dsl_overlay_meta_path
    ; cr_dsl_ir_cache_path
    ; scryfall
    ; sparky_config
    ; allow_spark_host_override
    ; allow_seated_engine_upgrade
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
    ; cr_dsl_ir_cache
    ; cr_dsl_ir_generation
    ; last_compile_failures = String.Table.create ()
    ; last_compile_failure_order = Queue.create ()
    ; card_compiler
    ; engine_upgrade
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

  let apply_room_command_core t ~room ~actor ~ack_for_conn cmd =
    if room.closed
    then Or_error.error_string "Room has been closed"
    else if room.pending_archive_before_compaction
    then
      Or_error.error_string
        "Room storage is temporarily read-only until failed recovery files can be archived"
    else (
      match History.apply_with_events room.history ~actor cmd with
      | Error _ as err -> err
      | Ok (next_history, new_logs, new_events) ->
        ensure_persisted_initialized t room;
        room.history <- next_history;
        (match cmd with
         | Command.Load_deck { commanders; mainboard; _ } ->
           if actor >= 0 && actor < Array.length room.last_imported_decks
           then room.last_imported_decks.(actor) <- Some (commanders, mainboard);
           if Protocol.Rules_mode.equal room.rules_mode Protocol.Rules_mode.Manual
              && Option.is_none room.rules_session
              && actor >= 0
              && actor < 4
           then (
             room.rules_lobby_decks.(actor) <- None;
             room.rules_lobby_deck_errors.(actor) <- None)
         | _ -> ());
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
    else if Option.is_some room.rules_session
            || ((not is_bot)
                && Protocol.Rules_mode.equal
                     room.rules_mode
                     Protocol.Rules_mode.Rules_enforced)
    then
      Or_error.error_string
        "Local seats are only supported in Manual Sandbox rooms without an active Rules \
         session"
    else (
      let clean_name = sanitize_player_name name in
      let existing_seat_by_token =
        match token with
        | None -> None
        | Some tok ->
          List.find_map room.seat_tokens ~f:(fun (s, t_val) ->
            if String.equal t_val tok then Some (s, t_val) else None)
      in
      let had_humans = has_non_bot_seated_player room in
      let seat_result =
        match existing_seat_by_token with
        | Some (seat, tok) ->
          if not is_bot then Hash_set.add room.human_seats seat;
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
              (* For non-bot seats, capture initial pre-join snapshot BEFORE mutating
                 history so WAL replay of Player_added does not duplicate seat 0.
                 For Manual bots ([is_bot = true]), defer persistence until the caller
                 finishes spawning and populates [manual_bot_configs], then writes one
                 atomic snapshot so a crash mid-spawn never leaves an unowned seat on disk. *)
              if not is_bot then ensure_persisted_initialized t room;
              let tok = generate_token () in
              room.seat_tokens <- room.seat_tokens @ [ seat, tok ];
              room.history <- next_history;
              if not is_bot
              then (
                Hash_set.add room.human_seats seat;
                record_journal_event
                  t
                  room
                  (Journal_event.Player_added
                     { seat; name = clean_name; token = tok; is_bot = false }));
              Ok (seat, tok, true))
      in
      match seat_result with
      | Error _ as err ->
        cleanup_room_if_unused t room;
        err
      | Ok (seat, tok, changed_state) ->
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
          else if Option.is_some room.rules_session
          then
            return
              (Or_error.error_string
                 "Manual sandbox commands are disabled while a Rules-Enforced session is \
                  active")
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

  let set_rules_replay_failed_notice (room : room) =
    room.rules_mode <- Protocol.Rules_mode.Rules_enforced;
    room.recovery_notice
    <- Some
         { Protocol.Room_recovery_notice.kind =
             Protocol.Room_recovery_kind.Rules_replay_failed
         ; message =
             "The in-progress Rules-Enforced game could not be resumed after server \
              restart. Your table and decks are ready in the Rules Lobby to start a new \
              game."
         ; disconnected_seats = []
         ; can_reset_to_rules_lobby = false
         }
  ;;

  let hydrate_loaded_room (t : manager_state) (loaded : loaded_room) : unit Deferred.t =
    let room = loaded.room in
    match loaded.rules_recovery_error with
    | Some err ->
      Log.Global.error
        "Persisted rules recovery fallback for room %s: %s"
        room.room_code
        err;
      set_rules_replay_failed_notice room;
      return ()
    | None ->
      (match loaded.persisted_rules_session with
       | Some persisted ->
         let%bind res =
           Monitor.try_with (fun () ->
             Room_rules_lobby.restore_rules_session_in_room t ~room ~persisted)
         in
         (match res with
          | Ok (Ok ()) ->
            (* Persist a migrated snapshot immediately and await its completion before
               any new live actions can be appended to the WAL whenever opening-mulligan
               format, face-down ID encoding, or the pre-Track-B rules boundary was
               migrated on load (Review #13 P1 #1). *)
            let migrated_rules_metadata =
              match room.rules_session with
              | None -> false
              | Some sess ->
                let exp = Rules_session.export_persisted_state sess in
                not
                  (Option.equal
                     Quadrille_pod.Replay_journal.Face_down_id_encoding.equal
                     persisted.face_down_id_encoding
                     exp.face_down_id_encoding
                   && Option.equal
                        Int.equal
                        persisted.legacy_pre_track_b_until_step
                        exp.legacy_pre_track_b_until_step)
            in
            if (not persisted.round_mulligans) || migrated_rules_metadata
            then (
              match%map persist_room_snapshot_sync t room with
              | Ok () -> ()
              | Error err -> Error.raise err)
            else return ()
          | Ok (Error err) ->
            Log.Global.error
              "Failed to replay persisted Rules_session for room %s: %s"
              room.room_code
              err;
            let%map archive_res =
              archive_failed_room_files
                t
                ~code:room.room_code
                ~extra_rules_json:(Rules_session.Persisted_state.yojson_of_t persisted)
                ()
            in
            (match archive_res with
             | Ok () -> persist_room_snapshot t room
             | Error _ -> room.pending_archive_before_compaction <- true);
            set_rules_replay_failed_notice room
          | Error exn ->
            Log.Global.error
              "Exception while restoring Rules_session for room %s: %s"
              room.room_code
              (Exn.to_string exn);
            let%map archive_res =
              archive_failed_room_files
                t
                ~code:room.room_code
                ~extra_rules_json:(Rules_session.Persisted_state.yojson_of_t persisted)
                ()
            in
            (match archive_res with
             | Ok () -> persist_room_snapshot t room
             | Error _ -> room.pending_archive_before_compaction <- true);
            set_rules_replay_failed_notice room)
       | None ->
         if Protocol.Rules_mode.equal room.rules_mode Protocol.Rules_mode.Manual
         then (
           let failed_seats = ref [] in
           let%map () =
             Deferred.List.iter
               ~how:`Sequential
               loaded.persisted_manual_bots
               ~f:(fun mb ->
                 match
                   List.find_map room.seat_tokens ~f:(fun (s, tok) ->
                     if Int.equal s mb.seat then Some tok else None)
                 with
                 | None ->
                   Log.Global.error
                     "Missing seat token for Manual bot seat %d in room %s; refusing to \
                      allocate a duplicate seat"
                     mb.seat
                     room.room_code;
                   failed_seats := mb.seat :: !failed_seats;
                   return ()
                 | Some token ->
                   (match
                      attach_local_seat_in_room
                        t
                        ~room
                        ~name:mb.name
                        ~token
                        ~is_bot:true
                        ()
                    with
                    | Error err ->
                      Log.Global.error
                        "Failed to re-attach Manual bot seat %d in room %s: %s"
                        mb.seat
                        room.room_code
                        (Error.to_string_hum err);
                      failed_seats := mb.seat :: !failed_seats;
                      return ()
                    | Ok local_seat ->
                      let transport =
                        Bot_seat.Transport.of_local_seat
                          ~seat:(Local_seat.seat local_seat)
                          ~updates:(Local_seat.updates local_seat)
                          ~unpack:(fun (u : Local_update.t) ->
                            u.version, u.view, u.log, u.events)
                          ~send_command:(Local_seat.send_command local_seat)
                          ~detach:(fun () -> Local_seat.detach local_seat)
                      in
                      let sparky_config =
                        resolve_restored_sparky_config t mb.sparky_config
                      in
                      (match%map
                         Monitor.try_with (fun () ->
                           Bot_seat.spawn_with_transport
                             ~room_code:room.room_code
                             ~name:mb.name
                             ~persona:mb.persona
                             ~engine:mb.engine
                             ~deck_name:mb.deck_name
                             ~deck_primer:mb.deck_primer
                             ~commanders:mb.commanders
                             ~mainboard:mb.mainboard
                             ~sparky_config
                             ~think_delay:t.bot_think_delay
                             ~load_deck_on_spawn:false
                             ~initial_turn_bookkeeping:mb.turn_bookkeeping
                             ~transport
                             ~on_status_change:(fun ~seat:_ ~status:_ ~paused:_ ->
                               if not room.closed then broadcast_bots t room)
                             ~on_stop:(fun ~seat ->
                               if Hashtbl.mem room.bots seat
                               then (
                                 Hashtbl.remove room.bots seat;
                                 if not room.closed then broadcast_bots t room))
                             ())
                       with
                       | Error exn ->
                         Local_seat.detach local_seat;
                         Log.Global.error
                           "Exception respawning Manual bot seat %d in room %s: %s"
                           mb.seat
                           room.room_code
                           (Exn.to_string exn);
                         failed_seats := mb.seat :: !failed_seats
                       | Ok bot ->
                         if (not (is_active_room t room)) || Bot_seat.is_stopped bot
                         then (
                           Bot_seat.stop bot;
                           failed_seats := mb.seat :: !failed_seats)
                         else (
                           if mb.paused then Bot_seat.pause bot;
                           Hashtbl.set room.bots ~key:(Bot_seat.seat bot) ~data:bot))))
           in
           let seats = List.sort !failed_seats ~compare:Int.compare in
           match seats, loaded.manual_recovery_error with
           | [], None -> ()
           | _, manual_err ->
             Option.iter manual_err ~f:(fun err ->
               Log.Global.error
                 "Manual room %s persistence recovery warning: %s"
                 room.room_code
                 err);
             let message =
               match seats, manual_err with
               | _ :: _, Some _ ->
                 sprintf
                   "Some persisted Manual Sandbox history could not be replayed and %d \
                    bot seat(s) could not respawn after server restart. You can reset to \
                    the Rules Lobby or start a new room."
                   (List.length seats)
               | _ :: _, None ->
                 sprintf
                   "Could not respawn %d bot seat(s) after server restart. You can reset \
                    to the Rules Lobby or start a new room."
                   (List.length seats)
               | [], Some _ ->
                 "Some persisted Manual Sandbox history or bot metadata could not be \
                  replayed after server restart. You can continue in Manual Sandbox, \
                  reset to the Rules Lobby, or start a new room."
               | [], None -> ""
             in
             room.recovery_notice
             <- Some
                  { Protocol.Room_recovery_notice.kind =
                      Protocol.Room_recovery_kind.Manual_bots_unavailable
                  ; message
                  ; disconnected_seats = seats
                  ; can_reset_to_rules_lobby = true
                  })
         else return ())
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
          match%bind try_load_room t code with
          | Some loaded ->
            Hashtbl.set t.rooms ~key:code ~data:loaded.room;
            (match%map Monitor.try_with (fun () -> hydrate_loaded_room t loaded) with
             | Ok () -> f loaded.room
             | Error exn ->
               Log.Global.error
                 "Unexpected error hydrating room %s: %s"
                 code
                 (Exn.to_string exn);
               close_room loaded.room;
               (match Hashtbl.find t.rooms code with
                | Some cur when phys_equal cur loaded.room -> Hashtbl.remove t.rooms code
                | _ -> ());
               Or_error.error_string "Failed to restore persisted room after restart")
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
              ; manual_bot_configs = Int.Table.create ()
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
              ; restored_from_disk = false
              ; restored_from_legacy = false
              ; recovery_notice = None
              ; pending_archive_before_compaction = false
              }
            in
            Hashtbl.set t.rooms ~key:code ~data:room;
            return (f room)))
  ;;

  let join_room t ~room ~conn_id ~writer ~name ~token ~as_spectator =
    let clean_name = sanitize_player_name name in
    let was_idle = is_room_idle room in
    let had_humans = has_non_bot_seated_player room in
    let watch = Option.value as_spectator ~default:false in
    let existing_seat_by_token =
      match watch, token with
      | true, _ | _, None -> None
      | false, Some tok ->
        List.find_map room.seat_tokens ~f:(fun (s, t_val) ->
          if String.equal t_val tok then Some s else None)
    in
    let viewer, issued_token, changed_state =
      match existing_seat_by_token with
      | Some seat ->
        Hash_set.add room.human_seats seat;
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
        if watch || Option.is_some room.rules_session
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
               let tok = generate_token () in
               room.seat_tokens
               <- (seat, tok)
                  :: List.filter room.seat_tokens ~f:(fun (s, _) ->
                    not (Int.equal s seat));
               room.history <- next_history;
               Hash_set.add room.human_seats seat;
               (* Persist an atomic snapshot so the new seat token and human ownership
                  survive a restart even before WAL compaction. *)
               persist_room_snapshot t room;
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
                   Player_added reconstructs cleanly, and record human_seats before the
                   journal event so a snapshot triggered at snapshot_interval includes it. *)
                ensure_persisted_initialized t room;
                let tok = generate_token () in
                room.seat_tokens <- room.seat_tokens @ [ seat, tok ];
                room.history <- next_history;
                Hash_set.add room.human_seats seat;
                record_journal_event
                  t
                  room
                  (Journal_event.Player_added
                     { seat; name = clean_name; token = tok; is_bot = false });
                Viewer.Seat seat, Some tok, true
              | Error _ -> Viewer.Spectator, None, false)
            else Viewer.Spectator, None, false)
    in
    let resumed_rules_bots =
      if was_idle
      then
        (* Unpause auto-paused Rules_session bots BEFORE sending the initial Bots frame so
           rejoining clients immediately see live bot states (and manually paused bots stay
           paused). Manual-mode bots stay paused on idle disconnect per existing contract. *)
        Option.value_map
          room.rules_session
          ~default:false
          ~f:Rules_session.resume_auto_paused_bots
      else false
    in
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
    if (changed_state
        && Protocol.Rules_mode.equal room.rules_mode Protocol.Rules_mode.Rules_enforced)
       || (room.restored_from_legacy && Hashtbl.length room.clients > 1)
    then broadcast_rules_state t room
    else ignore (send_rules_state_to_client t room client);
    if was_idle && not resumed_rules_bots
    then
      Option.iter room.rules_session ~f:(fun sess ->
        if Protocol.Rules_game_phase.equal
             (Rules_session.phase sess)
             Protocol.Rules_game_phase.Active
           && not (Rules_session.has_pending_prompt sess)
        then Rules_session.schedule_advance sess);
    client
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

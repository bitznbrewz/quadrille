open! Core
open Async
open Quadrille_table
open Room_types

type loaded_room =
  { room : room
  ; persisted_rules_session : Rules_session.Persisted_state.t option
  ; persisted_manual_bots : Persisted_manual_bot.t list
  ; rules_recovery_error : string option
  ; manual_recovery_error : string option
  }

let snapshot_file_path (t : manager_state) code =
  Filename.concat t.rooms_dir (code ^ ".snapshot.json")
;;

let events_file_path (t : manager_state) code =
  Filename.concat t.rooms_dir (code ^ ".events.jsonl")
;;

let next_archive_id = ref 0

let write_file_atomic ~path ~contents : unit Deferred.Or_error.t =
  let tmp = path ^ ".tmp" in
  Monitor.try_with_or_error (fun () ->
    let%bind () = Writer.save tmp ~contents in
    Unix.rename ~src:tmp ~dst:path)
;;

let copy_file_if_exists_atomic ~src ~dst : unit Deferred.Or_error.t =
  match%bind Sys.file_exists src with
  | `No | `Unknown -> return (Ok ())
  | `Yes ->
    (match%bind Monitor.try_with_or_error (fun () -> Reader.file_contents src) with
     | Error _ as err -> return err
     | Ok contents -> write_file_atomic ~path:dst ~contents)
;;

let archive_failed_room_files
  (t : manager_state)
  ~code
  ?extra_rules_json
  ()
  : unit Deferred.Or_error.t
  =
  incr next_archive_id;
  let ts_ns = Time_ns.now () |> Time_ns.to_int63_ns_since_epoch |> Int63.to_int64 in
  let archive_id = sprintf "%Ld-%d" ts_ns !next_archive_id in
  let snap_src = snapshot_file_path t code in
  let events_src = events_file_path t code in
  let snap_dst =
    Filename.concat t.rooms_dir (sprintf "%s.failed.%s.snapshot.json" code archive_id)
  in
  let events_dst =
    Filename.concat t.rooms_dir (sprintf "%s.failed.%s.events.jsonl" code archive_id)
  in
  let%bind snap_res = copy_file_if_exists_atomic ~src:snap_src ~dst:snap_dst in
  let%bind events_res = copy_file_if_exists_atomic ~src:events_src ~dst:events_dst in
  let%map extra_res =
    match extra_rules_json with
    | None -> return (Ok ())
    | Some json ->
      let extra_dst =
        Filename.concat
          t.rooms_dir
          (sprintf "%s.failed.%s.rules_session.json" code archive_id)
      in
      write_file_atomic ~path:extra_dst ~contents:(Yojson.Safe.to_string json)
  in
  let combined = Or_error.combine_errors_unit [ snap_res; events_res; extra_res ] in
  (match combined with
   | Ok () -> ()
   | Error err ->
     Log.Global.error
       "Room %s failed to archive recovery files (id=%s): %s"
       code
       archive_id
       (Error.to_string_hum err));
  combined
;;

let resolve_restored_sparky_config
  (t : manager_state)
  (w : Rules_session.Persisted_state.Sparky_config_wire.t)
  : Bot_seat.Sparky_config.t
  =
  let base = t.sparky_config in
  let host =
    if t.allow_spark_host_override && not (String.is_empty (String.strip w.host))
    then (
      match Bot_seat.Sparky_config.validate_host w.host with
      | Ok valid_host -> valid_host
      | Error _ -> base.host)
    else base.host
  in
  { base with host }
;;

let capture_snapshot (room : room) ~last_event_seq : Room_snapshot.t =
  (* Preserve legacy unknown-seat-origins status across debounced/compacted snapshots
     until the user explicitly recovers or switches modes. *)
  let human_seats =
    if room.restored_from_legacy
    then None
    else Some (Hash_set.to_list room.human_seats |> List.sort ~compare:Int.compare)
  in
  let rules_lobby_decks =
    Array.to_list room.rules_lobby_decks
    |> List.filter_mapi ~f:(fun seat opt ->
      Option.map opt ~f:(fun prepared ->
        seat, Rules_session.Persisted_state.Deck_wire.of_prepared prepared))
  in
  let rules_lobby_bots =
    Array.to_list room.rules_lobby_bots
    |> List.filter_mapi ~f:(fun seat opt ->
      Option.map opt ~f:(fun (lb : rules_lobby_bot) ->
        { Persisted_rules_lobby_bot.seat
        ; persona = lb.persona
        ; engine = lb.engine
        ; name = lb.name
        ; deck = Rules_session.Persisted_state.Deck_wire.of_prepared lb.deck
        ; sparky_config =
            Rules_session.Persisted_state.Sparky_config_wire.of_config lb.sparky_config
        }))
  in
  let manual_bots =
    Hashtbl.data room.manual_bot_configs
    |> List.map ~f:(fun mb ->
      match Hashtbl.find room.bots mb.seat with
      | Some bot -> { mb with turn_bookkeeping = Bot_seat.turn_bookkeeping bot }
      | None -> mb)
    |> List.sort ~compare:(fun a b -> Int.compare a.seat b.seat)
  in
  let last_imported_decks =
    Array.to_list room.last_imported_decks
    |> List.filter_mapi ~f:(fun seat opt -> Option.map opt ~f:(fun cards -> seat, cards))
  in
  let rules_session =
    Option.map room.rules_session ~f:Rules_session.export_persisted_state
  in
  { format_version = snapshot_format_version
  ; room_code = room.room_code
  ; max_seats = room.max_seats
  ; seat_tokens = room.seat_tokens
  ; state = History.state room.history
  ; log = History.full_log room.history
  ; version = History.version room.history
  ; next_log_id = room.history.next_log_id
  ; last_event_seq
  ; rules_mode = room.rules_mode
  ; human_seats
  ; rules_lobby_decks
  ; rules_lobby_bots
  ; manual_bots
  ; last_imported_decks
  ; rules_session
  ; version_offset = room.version_offset
  }
;;

let write_snapshot_atomic ~snap_path (snap : Room_snapshot.t) =
  let contents = Room_snapshot.yojson_of_t snap |> Yojson.Safe.to_string in
  let tmp = snap_path ^ ".tmp" in
  let%bind () = Writer.save tmp ~contents in
  Unix.rename ~src:tmp ~dst:snap_path
;;

let truncate_events_atomic ~events_path =
  let tmp = events_path ^ ".tmp" in
  let%bind () = Writer.save tmp ~contents:"" in
  Unix.rename ~src:tmp ~dst:events_path
;;

let write_event_lines_atomic ~events_path (lines : string list) =
  let contents =
    if List.is_empty lines then "" else String.concat ~sep:"\n" lines ^ "\n"
  in
  let tmp = events_path ^ ".tmp" in
  let%bind () = Writer.save tmp ~contents in
  Unix.rename ~src:tmp ~dst:events_path
;;

let append_event_line ~events_path (ev : Journal_event.t) =
  let line = Journal_event.yojson_of_t ev |> Yojson.Safe.to_string in
  Writer.with_file ~append:true events_path ~f:(fun w ->
    Writer.write_line w line;
    Writer.flushed w)
;;

let write_clean_baseline_now (t : manager_state) (room : room) : unit Deferred.Or_error.t =
  let snap_path = snapshot_file_path t room.room_code in
  let events_path = events_file_path t room.room_code in
  let snap = capture_snapshot room ~last_event_seq:(room.next_event_seq - 1) in
  Throttle.enqueue room.save_sequencer (fun () ->
    Monitor.try_with_or_error (fun () ->
      let%bind () = write_snapshot_atomic ~snap_path snap in
      truncate_events_atomic ~events_path))
;;

let ensure_archive_ready_for_write (t : manager_state) (room : room)
  : unit Deferred.Or_error.t
  =
  if not room.pending_archive_before_compaction
  then return (Ok ())
  else (
    match%bind archive_failed_room_files t ~code:room.room_code () with
    | Error _ as err -> return err
    | Ok () ->
      (match%map write_clean_baseline_now t room with
       | Error _ as err -> err
       | Ok () ->
         room.pending_archive_before_compaction <- false;
         room.events_since_snapshot <- 0;
         room.debounce_gen <- room.debounce_gen + 1;
         Ok ()))
;;

let ensure_persisted_initialized (t : manager_state) (room : room) =
  if (not room.closed) && not room.persisted_initialized
  then (
    room.persisted_initialized <- true;
    let snap = capture_snapshot room ~last_event_seq:(room.next_event_seq - 1) in
    let snap_path = snapshot_file_path t room.room_code in
    don't_wait_for
      (Throttle.enqueue room.save_sequencer (fun () ->
         Monitor.try_with (fun () -> write_snapshot_atomic ~snap_path snap) >>| ignore)))
;;

let persist_room_snapshot (t : manager_state) (room : room) =
  if room.closed
  then ()
  else if room.pending_archive_before_compaction
  then
    Log.Global.error
      "Room %s skipping destructive snapshot compaction because prior recovery archival failed"
      room.room_code
  else (
    room.persisted_initialized <- true;
    room.events_since_snapshot <- 0;
    room.debounce_gen <- room.debounce_gen + 1;
    let snap = capture_snapshot room ~last_event_seq:(room.next_event_seq - 1) in
    let snap_path = snapshot_file_path t room.room_code in
    let events_path = events_file_path t room.room_code in
    don't_wait_for
      (Throttle.enqueue room.save_sequencer (fun () ->
         Monitor.try_with (fun () ->
           let%bind () = write_snapshot_atomic ~snap_path snap in
           truncate_events_atomic ~events_path)
         >>| ignore)))
;;

let schedule_debounced_snapshot (t : manager_state) (room : room) =
  if room.closed || room.pending_archive_before_compaction
  then ()
  else (
    room.debounce_gen <- room.debounce_gen + 1;
    let my_gen = room.debounce_gen in
    don't_wait_for
      (let%bind () = Clock_ns.after t.debounce_snapshot_delay in
       if (not room.closed)
          && (not room.pending_archive_before_compaction)
          && room.debounce_gen = my_gen
          && room.persisted_initialized
          && room.events_since_snapshot >= Int.max 20 (t.snapshot_interval / 2)
       then (
         let snap = capture_snapshot room ~last_event_seq:(room.next_event_seq - 1) in
         room.events_since_snapshot <- 0;
         let snap_path = snapshot_file_path t room.room_code in
         let events_path = events_file_path t room.room_code in
         Throttle.enqueue room.save_sequencer (fun () ->
           if room.closed || room.pending_archive_before_compaction || room.debounce_gen <> my_gen
           then return ()
           else
             Monitor.try_with (fun () ->
               let%bind () = write_snapshot_atomic ~snap_path snap in
               truncate_events_atomic ~events_path)
             >>| ignore))
       else return ()))
;;

let record_journal_event
  (t : manager_state)
  (room : room)
  (payload : Journal_event.payload)
  =
  if room.closed
  then ()
  else (
    let seq = room.next_event_seq in
    room.next_event_seq <- seq + 1;
    room.events_since_snapshot <- room.events_since_snapshot + 1;
    let ev : Journal_event.t = { seq; payload } in
    let events_path = events_file_path t room.room_code in
    let is_undo =
      match payload with
      | Journal_event.Command_applied { command = Command.Undo; _ } -> true
      | _ -> false
    in
    let should_snapshot =
      (not room.pending_archive_before_compaction)
      && (is_undo || room.events_since_snapshot >= t.snapshot_interval)
    in
    let snap_opt =
      if should_snapshot
      then (
        room.events_since_snapshot <- 0;
        room.debounce_gen <- room.debounce_gen + 1;
        Some (capture_snapshot room ~last_event_seq:seq))
      else None
    in
    let snap_path = snapshot_file_path t room.room_code in
    don't_wait_for
      (Throttle.enqueue room.save_sequencer (fun () ->
         Monitor.try_with (fun () ->
           match snap_opt with
           | Some snap ->
             let%bind () = write_snapshot_atomic ~snap_path snap in
             truncate_events_atomic ~events_path
           | None ->
             if room.pending_archive_before_compaction
             then return ()
             else append_event_line ~events_path ev)
         >>| ignore));
    if not should_snapshot then schedule_debounced_snapshot t room)
;;

let replay_journal_event (room : room) (ev : Journal_event.t) =
  match ev.payload with
  | Journal_event.Player_added { seat; name; token; is_bot } ->
    (match History.add_player room.history ~name with
     | Ok (next_history, actual_seat) ->
       let seat_key = if actual_seat = seat then seat else actual_seat in
       room.seat_tokens <- room.seat_tokens @ [ seat_key, token ];
       room.history <- next_history;
       if (not is_bot)
          && (not room.restored_from_legacy)
          && (not (Hashtbl.mem room.manual_bot_configs seat_key))
          && not
               (seat_key >= 0
                && seat_key < 4
                && Option.is_some room.rules_lobby_bots.(seat_key))
       then Hash_set.add room.human_seats seat_key
     | Error _ -> ())
  | Journal_event.Player_renamed { seat; name } ->
    (match History.rename_player room.history ~seat ~name with
     | Ok next_history -> room.history <- next_history
     | Error _ -> ())
  | Journal_event.Command_applied { actor; command } ->
    (match History.apply room.history ~actor command with
     | Ok (next_history, _logs) ->
       room.history <- next_history;
       (match command with
        | Command.Load_deck { commanders; mainboard; _ } ->
          if actor >= 0 && actor < Array.length room.last_imported_decks
          then room.last_imported_decks.(actor) <- Some (commanders, mainboard);
          if Protocol.Rules_mode.equal room.rules_mode Protocol.Rules_mode.Manual
             && actor >= 0
             && actor < 4
          then (
            room.rules_lobby_decks.(actor) <- None;
            room.rules_lobby_deck_errors.(actor) <- None)
        | _ -> ())
     | Error _ -> ())
  | Journal_event.Max_seats_changed { max_seats } ->
    room.max_seats <- Int.clamp_exn max_seats ~min:Seat.min_seats ~max:Seat.max_seats
  | Journal_event.Rules_steps_appended _
  | Journal_event.Rules_chat_added _
  | Journal_event.Rules_bot_paused _
  | Journal_event.Rules_session_finished _ -> ()
;;

type mutable_persisted_rules =
  { base : Rules_session.Persisted_state.t
  ; mutable steps_rev : Quadrille_pod.Replay_journal.Recorded_step.t list
  ; mutable chat_messages_rev : Rules_session.Persisted_state.Chat_message.t list
  ; bot_paused_overrides : bool Int.Table.t
  ; mutable expected_outcome : Quadrille_protocol.Event.Game_outcome.t option
  ; mutable current_version : int option
  }

let bump_acc_version (acc : mutable_persisted_rules) v =
  acc.current_version
  <- Some
       (match acc.current_version with
        | None -> v
        | Some prev -> Int.max prev v)
;;

let apply_rules_journal_event (acc : mutable_persisted_rules) (ev : Journal_event.t) =
  match ev.payload with
  | Journal_event.Rules_steps_appended { steps; version } ->
    List.iter steps ~f:(fun step -> acc.steps_rev <- step :: acc.steps_rev);
    (* Live [advance_loop] bumps version once more when entering the next human/paused
       prompt after the final step, so preserve [v + 1] to keep versions monotonic. *)
    Option.iter version ~f:(fun v -> bump_acc_version acc (v + 1))
  | Journal_event.Rules_chat_added
      { after_step_count; after_engine_event_seq; seat; message; version } ->
    acc.chat_messages_rev
    <- { Rules_session.Persisted_state.Chat_message.after_step_count
       ; after_engine_event_seq
       ; seat
       ; message
       }
       :: acc.chat_messages_rev;
    Option.iter version ~f:(bump_acc_version acc)
  | Journal_event.Rules_bot_paused { seat; paused } ->
    Hashtbl.set acc.bot_paused_overrides ~key:seat ~data:paused
  | Journal_event.Rules_session_finished { outcome; version } ->
    acc.expected_outcome <- Some outcome;
    Option.iter version ~f:(bump_acc_version acc)
  | Journal_event.Player_added _
  | Journal_event.Player_renamed _
  | Journal_event.Command_applied _
  | Journal_event.Max_seats_changed _ -> ()
;;

let finalize_persisted_rules (acc : mutable_persisted_rules)
  : Rules_session.Persisted_state.t
  =
  let seats =
    List.map acc.base.seats ~f:(fun s ->
      let bot =
        Option.map s.bot ~f:(fun b ->
          match Hashtbl.find acc.bot_paused_overrides s.seat with
          | Some paused -> { b with paused }
          | None -> b)
      in
      { s with bot })
  in
  { acc.base with
    seats
  ; steps = List.rev acc.steps_rev
  ; chat_messages = List.rev acc.chat_messages_rev
  ; expected_outcome = acc.expected_outcome
  ; current_version = acc.current_version
  }
;;

let preview_cards_of_prepared (prepared : Rules_deck.prepared_deck)
  : Card_ref.t list * Card_ref.t list
  =
  let cmdr =
    Rules_deck.lookup_card_ref ~art_by_name:prepared.card_art prepared.deck.commander
  in
  let main =
    List.map
      prepared.deck.mainboard
      ~f:(Rules_deck.lookup_card_ref ~art_by_name:prepared.card_art)
  in
  [ cmdr ], main
;;

let quarantine_if_exists path =
  match%bind Sys.file_exists path with
  | `Yes ->
    Monitor.try_with (fun () -> Unix.rename ~src:path ~dst:(path ^ ".corrupt")) >>| ignore
  | `No | `Unknown -> return ()
;;

let is_rules_journal_payload = function
  | Journal_event.Rules_steps_appended _
  | Journal_event.Rules_chat_added _
  | Journal_event.Rules_bot_paused _
  | Journal_event.Rules_session_finished _ -> true
  | Journal_event.Player_added _
  | Journal_event.Player_renamed _
  | Journal_event.Command_applied _
  | Journal_event.Max_seats_changed _ -> false
;;

let core_snapshot_keys =
  String.Set.of_list
    [ "format_version"
    ; "room_code"
    ; "max_seats"
    ; "seat_tokens"
    ; "state"
    ; "log"
    ; "version"
    ; "next_log_id"
    ; "last_event_seq"
    ; "rules_mode"
    ; "human_seats"
    ; "version_offset"
    ]
;;

let decode_snapshot_defensive (json : Yojson.Safe.t)
  : (Room_snapshot.t * string option * Yojson.Safe.t option) Or_error.t
  =
  match Or_error.try_with (fun () -> Room_snapshot.t_of_yojson json) with
  | Ok snap -> Ok (snap, None, None)
  | Error full_err ->
    (match json with
     | `Assoc fields ->
       let raw_rules_session =
         List.Assoc.find fields ~equal:String.equal "rules_session"
         |> Option.bind ~f:(function
           | `Null -> None
           | other -> Some other)
       in
       (* Tier 1 fallback: drop only [rules_session] (and unknown future fields) while
          keeping lobby decks, lobby bots, manual bots, mode, seats, and board intact. *)
       let known_without_session =
         Set.union
           core_snapshot_keys
           (String.Set.of_list
              [ "rules_lobby_decks"
              ; "rules_lobby_bots"
              ; "manual_bots"
              ; "last_imported_decks"
              ])
       in
       let tier1_json =
         `Assoc
           (List.filter fields ~f:(fun (k, _) -> Set.mem known_without_session k))
       in
       (match Or_error.try_with (fun () -> Room_snapshot.t_of_yojson tier1_json) with
        | Ok snap ->
          let err_msg =
            sprintf
              "Failed to decode persisted rules_session: %s"
              (Error.to_string_hum full_err)
          in
          Ok (snap, Some err_msg, raw_rules_session)
        | Error _ ->
          (* Tier 2 fallback: keep core room board, seat tokens, mode, and human_seats;
             drop incompatible v2 rules/bot sub-objects rather than quarantining the room. *)
          let tier2_json =
            `Assoc (List.filter fields ~f:(fun (k, _) -> Set.mem core_snapshot_keys k))
          in
          (match Or_error.try_with (fun () -> Room_snapshot.t_of_yojson tier2_json) with
           | Ok snap ->
             let err_msg =
               sprintf
                 "Failed to decode persisted rules/bot metadata: %s"
                 (Error.to_string_hum full_err)
             in
             Ok (snap, Some err_msg, raw_rules_session)
           | Error _ -> Error full_err))
     | _ -> Error full_err)
;;

let try_load_room (t : manager_state) code : loaded_room option Deferred.t =
  let snap_path = snapshot_file_path t code in
  let events_path = events_file_path t code in
  match%bind Sys.file_exists snap_path with
  | `No | `Unknown ->
    let%map () = quarantine_if_exists events_path in
    None
  | `Yes ->
    (match%bind
       Monitor.try_with (fun () ->
         let%bind contents = Reader.file_contents snap_path in
         let raw_json = Yojson.Safe.from_string contents in
         let snap, snap_decode_err, raw_failed_session =
           decode_snapshot_defensive raw_json |> Or_error.ok_exn
         in
         Option.iter snap_decode_err ~f:(fun err_msg ->
           Log.Global.error "Room %s snapshot v2 decode fallback: %s" code err_msg);
         let history =
           History.restore
             ~state:snap.state
             ~log:snap.log
             ~version:snap.version
             ~next_log_id:snap.next_log_id
         in
         let restored_from_legacy = Option.is_none snap.human_seats in
         let rules_lobby_decks = Array.create ~len:4 None in
         let rules_lobby_bots = Array.create ~len:4 None in
         let last_imported_decks = Array.create ~len:6 None in
         List.iter snap.last_imported_decks ~f:(fun (seat, cards) ->
           if seat >= 0 && seat < Array.length last_imported_decks
           then last_imported_decks.(seat) <- Some cards);
         List.iter snap.rules_lobby_decks ~f:(fun (seat, deck_wire) ->
           if seat >= 0 && seat < 4
           then (
             let prepared = Rules_session.Persisted_state.Deck_wire.to_prepared deck_wire in
             rules_lobby_decks.(seat) <- Some prepared;
             if Option.is_none last_imported_decks.(seat)
             then last_imported_decks.(seat) <- Some (preview_cards_of_prepared prepared)));
         List.iter snap.rules_lobby_bots ~f:(fun lb ->
           if lb.seat >= 0 && lb.seat < 4
           then (
             let prepared = Rules_session.Persisted_state.Deck_wire.to_prepared lb.deck in
             rules_lobby_bots.(lb.seat)
             <- Some
                  { persona = lb.persona
                  ; engine = lb.engine
                  ; name = lb.name
                  ; deck = prepared
                  ; sparky_config = resolve_restored_sparky_config t lb.sparky_config
                  };
             if Option.is_none rules_lobby_decks.(lb.seat)
             then rules_lobby_decks.(lb.seat) <- Some prepared;
             if Option.is_none last_imported_decks.(lb.seat)
             then
               last_imported_decks.(lb.seat) <- Some (preview_cards_of_prepared prepared)));
         let manual_bot_configs = Int.Table.create () in
         List.iter snap.manual_bots ~f:(fun mb ->
           let sanitized_sparky =
             resolve_restored_sparky_config t mb.sparky_config
             |> Rules_session.Persisted_state.Sparky_config_wire.of_config
           in
           let mb = { mb with sparky_config = sanitized_sparky } in
           Hashtbl.set manual_bot_configs ~key:mb.seat ~data:mb;
           if mb.seat >= 0 && mb.seat < Array.length last_imported_decks
           then last_imported_decks.(mb.seat) <- Some (mb.commanders, mb.mainboard));
         let human_seats = Int.Hash_set.create () in
         Option.iter snap.human_seats ~f:(fun seats ->
           List.iter seats ~f:(Hash_set.add human_seats));
         let room =
           { room_code = snap.room_code
           ; max_seats = snap.max_seats
           ; seat_tokens = snap.seat_tokens
           ; history
           ; clients = Int.Table.create ()
           ; local_seats = Int.Table.create ()
           ; bots = Int.Table.create ()
           ; manual_bot_configs
           ; human_seats
           ; save_sequencer = Throttle.Sequencer.create ~continue_on_error:true ()
           ; persisted_initialized = true
           ; next_event_seq = snap.last_event_seq + 1
           ; events_since_snapshot = 0
           ; debounce_gen = 0
           ; closed = false
           ; rules_mode = snap.rules_mode
           ; rules_lobby_decks
           ; rules_lobby_deck_errors = Array.create ~len:4 None
           ; rules_lobby_bots
           ; rules_session = None
           ; rules_starting = false
           ; last_imported_decks
           ; compiling_cards = false
           ; version_offset = snap.version_offset
           ; pending_rules_acks = Int.Table.create ()
           ; restored_from_disk = true
           ; restored_from_legacy
           ; recovery_notice = None
           ; pending_archive_before_compaction = false
           }
         in
         let persisted_rules_acc =
           Option.map snap.rules_session ~f:(fun base ->
             { base
             ; steps_rev = List.rev base.steps
             ; chat_messages_rev = List.rev base.chat_messages
             ; bot_paused_overrides = Int.Table.create ()
             ; expected_outcome = base.expected_outcome
             ; current_version = base.current_version
             })
         in
         let wal_corrupt_error = ref None in
         let rules_only_wal_error = ref None in
         let saw_rules_wal_event = ref false in
         let%bind () =
           match%bind Sys.file_exists events_path with
           | `No | `Unknown -> return ()
           | `Yes ->
             let%bind raw_contents = Reader.file_contents events_path in
             let missing_trailing_newline =
               (not (String.is_empty raw_contents))
               && not (String.is_suffix raw_contents ~suffix:"\n")
             in
             let non_empty_lines =
               String.split_lines raw_contents
               |> List.filter_map ~f:(fun raw_line ->
                 let line = String.strip raw_line in
                 if String.is_empty line then None else Some line)
             in
             let total_lines = List.length non_empty_lines in
             let max_seq = ref snap.last_event_seq in
             let expected_next_seq = ref (snap.last_event_seq + 1) in
             let replayed = ref 0 in
             let valid_lines_rev = ref [] in
             let had_truncated_tail = ref false in
             List.iteri non_empty_lines ~f:(fun line_idx line ->
               let is_final_line = Int.equal line_idx (total_lines - 1) in
               match Or_error.try_with (fun () -> Yojson.Safe.from_string line) with
               | Error json_err ->
                 if is_final_line
                 then (
                   had_truncated_tail := true;
                   Log.Global.info
                     "Room %s WAL has truncated final line %d/%d; repairing tail"
                     code
                     (line_idx + 1)
                     total_lines)
                 else (
                   let msg =
                     sprintf
                       "Corrupt WAL JSON at line %d/%d: %s"
                       (line_idx + 1)
                       total_lines
                       (Error.to_string_hum json_err)
                   in
                   if Option.is_none !wal_corrupt_error
                   then wal_corrupt_error := Some msg)
               | Ok json ->
                 (match Or_error.try_with (fun () -> Journal_event.t_of_yojson json) with
                  | Error schema_err ->
                    (* Complete JSON failing schema decode is not a torn write, even on
                       the final line. *)
                    let msg =
                      sprintf
                        "Incompatible or corrupt WAL event at line %d/%d: %s"
                        (line_idx + 1)
                        total_lines
                        (Error.to_string_hum schema_err)
                    in
                    if Option.is_none !wal_corrupt_error
                    then wal_corrupt_error := Some msg
                  | Ok ev ->
                    valid_lines_rev := line :: !valid_lines_rev;
                    if ev.seq > snap.last_event_seq
                    then (
                      if ev.seq <> !expected_next_seq
                      then (
                        let msg =
                          sprintf
                            "WAL sequence gap (expected seq %d, got %d)"
                            !expected_next_seq
                            ev.seq
                        in
                        if Option.is_none !wal_corrupt_error
                        then wal_corrupt_error := Some msg);
                      expected_next_seq := ev.seq + 1;
                      if is_rules_journal_payload ev.payload
                      then (
                        saw_rules_wal_event := true;
                        if Option.is_none persisted_rules_acc
                           && Option.is_none !rules_only_wal_error
                        then
                          rules_only_wal_error
                          := Some "WAL contains rules events without a base rules session");
                      if Option.is_none !wal_corrupt_error
                      then (
                        replay_journal_event room ev;
                        if Option.is_none !rules_only_wal_error
                        then
                          Option.iter persisted_rules_acc ~f:(fun acc ->
                            apply_rules_journal_event acc ev);
                        max_seq := Int.max !max_seq ev.seq;
                        incr replayed))));
             room.next_event_seq <- !max_seq + 1;
             room.events_since_snapshot <- !replayed;
             (* Atomically strip a torn final line (or normalize missing trailing
                newline) when the prefix is clean so future appends never concatenate
                onto or cement a damaged tail. *)
             let prefix_clean =
               Option.is_none snap_decode_err
               && Option.is_none !wal_corrupt_error
               && Option.is_none !rules_only_wal_error
             in
             if prefix_clean && (!had_truncated_tail || missing_trailing_newline)
             then (
               match%map
                 Monitor.try_with_or_error (fun () ->
                   write_event_lines_atomic
                     ~events_path
                     (List.rev !valid_lines_rev))
               with
               | Ok () -> ()
               | Error repair_err ->
                 wal_corrupt_error
                 := Some
                      (sprintf
                         "Failed to repair truncated WAL tail: %s"
                         (Error.to_string_hum repair_err)))
             else return ()
         in
         if restored_from_legacy
         then
           (* Legacy v1 snapshots do not record bot vs human seat origins; conservatively
              mark all restored seats as human so spectators remain read-only, while
              [restored_from_legacy = true] enables non-silent recovery banners. *)
           List.iter (History.state room.history).players ~f:(fun p ->
             Hash_set.add room.human_seats p.seat);
         let combined_error =
           Option.first_some
             snap_decode_err
             (Option.first_some !wal_corrupt_error !rules_only_wal_error)
         in
         let is_rules_related =
           Protocol.Rules_mode.equal room.rules_mode Protocol.Rules_mode.Rules_enforced
           || Option.is_some snap.rules_session
           || !saw_rules_wal_event
           || Option.is_some raw_failed_session
         in
         let%map persisted_rules_session, rules_recovery_error, manual_recovery_error =
           match combined_error with
           | Some err_msg ->
             let extra_rules_json =
               Option.first_some
                 raw_failed_session
                 (Option.map persisted_rules_acc ~f:(fun acc ->
                    finalize_persisted_rules acc
                    |> Rules_session.Persisted_state.yojson_of_t))
             in
             let%bind archive_res =
               archive_failed_room_files t ~code ?extra_rules_json ()
             in
             let%map () =
               match archive_res with
               | Error _ ->
                 room.pending_archive_before_compaction <- true;
                 return ()
               | Ok () ->
                 (* Archive succeeded: immediately establish a clean compacted snapshot +
                    empty WAL so subsequent commands never append behind a corrupt WAL
                    record and get silently lost on the next restart. *)
                 (match%map write_clean_baseline_now t room with
                  | Ok () -> room.events_since_snapshot <- 0
                  | Error err ->
                    Log.Global.error
                      "Room %s failed to write clean post-recovery baseline: %s"
                      code
                      (Error.to_string_hum err);
                    room.pending_archive_before_compaction <- true)
             in
             if is_rules_related
             then None, Some err_msg, None
             else None, None, Some err_msg
           | None ->
             return
               (Option.map persisted_rules_acc ~f:finalize_persisted_rules, None, None)
         in
         let persisted_manual_bots =
           Hashtbl.data room.manual_bot_configs
           |> List.sort ~compare:(fun a b -> Int.compare a.seat b.seat)
         in
         { room
         ; persisted_rules_session
         ; persisted_manual_bots
         ; rules_recovery_error
         ; manual_recovery_error
         })
     with
     | Ok loaded -> return (Some loaded)
     | Error exn ->
       let corrupt_snap = snap_path ^ ".corrupt" in
       let%bind () = quarantine_if_exists snap_path in
       let%map () = quarantine_if_exists events_path in
       Log.Global.error
         "Failed to load room snapshot %s (quarantined to %s): %s"
         snap_path
         corrupt_snap
         (Exn.to_string exn);
       None)
;;

let flush_room (room : room) =
  room.debounce_gen <- room.debounce_gen + 1;
  Throttle.enqueue room.save_sequencer (fun () -> return ())
;;

let flush_all (t : manager_state) =
  let rooms = Hashtbl.data t.rooms in
  List.iter rooms ~f:(fun room -> room.debounce_gen <- room.debounce_gen + 1);
  let%bind () =
    Deferred.List.iter ~how:`Parallel rooms ~f:(fun room ->
      Throttle.enqueue room.save_sequencer (fun () -> return ()))
  in
  Throttle.enqueue t.overlay_save_sequencer (fun () -> return ())
;;

let load_sexps_defensive (path : string) : Sexp.t list =
  match Sys_unix.file_exists path with
  | `No | `Unknown -> []
  | `Yes ->
    (try Sexp.load_sexps path with
     | _ ->
       (* Fallback line-by-line parse so a single corrupt line doesn't wipe valid entries *)
       (try
          In_channel.read_lines path
          |> List.filter_map ~f:(fun line ->
            let s = String.strip line in
            if String.is_empty s
            then None
            else (
              try Some (Sexp.of_string s) with
              | _ -> None))
        with
        | _ -> []))
;;

let load_catalog_overlay (path : string) : Quadrille_core.Catalog.Entry.t String.Map.t =
  load_sexps_defensive path
  |> List.fold ~init:String.Map.empty ~f:(fun acc sexp ->
    match Or_error.try_with (fun () -> Quadrille_core.Catalog.Entry.t_of_sexp sexp) with
    | Error _ -> acc
    | Ok entry ->
      let key = String.lowercase (String.strip entry.name) in
      if String.is_empty key then acc else Map.set acc ~key ~data:entry)
;;

let load_cr_dsl_overlay (path : string)
  : Quadrille_rules.Cr_card_dsl.Card_def.t String.Map.t
  =
  let module Dsl = Quadrille_rules.Cr_card_dsl in
  match Sys_unix.file_exists path with
  | `No -> String.Map.empty
  | `Yes | `Unknown ->
    (try
       Sexp.load_sexps path
       |> List.map ~f:(fun sexp ->
         let def = Dsl.Card_def.t_of_sexp sexp in
         Dsl.normalize_name def.name, def)
       |> String.Map.of_alist_exn
       |> Dsl.normalize_extra_defs
     with exn ->
       failwithf "Cannot load %s. Recompile the card overlay. %s" path (Exn.to_string exn) ())
;;

let write_sexp_lines_atomic ~path (sexps : Sexp.t list) : unit Deferred.t =
  ensure_dir (Filename.dirname path);
  let contents =
    List.map sexps ~f:Sexp.to_string_mach
    |> String.concat ~sep:"\n"
    |> fun body -> if String.is_empty body then "" else body ^ "\n"
  in
  let tmp = path ^ ".tmp" in
  let%bind () = Writer.save tmp ~contents in
  Unix.rename ~src:tmp ~dst:path
;;

let persist_catalog_overlay (t : manager_state) : unit Deferred.t =
  let entries =
    Map.to_alist t.catalog_overlay_entries
    |> List.sort ~compare:(fun (k1, _) (k2, _) -> String.compare k1 k2)
    |> List.map ~f:(fun (_, e) -> Quadrille_core.Catalog.Entry.sexp_of_t e)
  in
  Throttle.enqueue t.overlay_save_sequencer (fun () ->
    Monitor.try_with (fun () ->
      write_sexp_lines_atomic ~path:t.catalog_overlay_path entries)
    >>| ignore)
;;

let persist_cr_dsl_overlay (t : manager_state) : unit Deferred.t =
  let module Dsl = Quadrille_rules.Cr_card_dsl in
  let deduped =
    Map.data t.cr_dsl_overlay
    |> List.fold ~init:String.Map.empty ~f:(fun acc (d : Dsl.Card_def.t) ->
      let key = Dsl.normalize_name d.name in
      if String.is_empty key then acc else Map.set acc ~key ~data:d)
  in
  let defs =
    Map.to_alist ~key_order:`Increasing deduped
    |> List.map ~f:(fun (_, d) -> Dsl.Card_def.sexp_of_t d)
  in
  Throttle.enqueue t.overlay_save_sequencer (fun () ->
    Monitor.try_with (fun () ->
      write_sexp_lines_atomic ~path:t.cr_dsl_overlay_path defs)
    >>| ignore)
;;

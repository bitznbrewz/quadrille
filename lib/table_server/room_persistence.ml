open! Core
open Async
open Quadrille_table
open Room_types

let snapshot_file_path (t : manager_state) code =
  Filename.concat t.rooms_dir (code ^ ".snapshot.json")
;;

let events_file_path (t : manager_state) code =
  Filename.concat t.rooms_dir (code ^ ".events.jsonl")
;;

let capture_snapshot (room : room) ~last_event_seq : Room_snapshot.t =
  { format_version = snapshot_format_version
  ; room_code = room.room_code
  ; max_seats = room.max_seats
  ; seat_tokens = room.seat_tokens
  ; state = History.state room.history
  ; log = History.full_log room.history
  ; version = History.version room.history
  ; next_log_id = room.history.next_log_id
  ; last_event_seq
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

let append_event_line ~events_path (ev : Journal_event.t) =
  let line = Journal_event.yojson_of_t ev |> Yojson.Safe.to_string in
  Writer.with_file ~append:true events_path ~f:(fun w ->
    Writer.write_line w line;
    Writer.flushed w)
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

let schedule_debounced_snapshot (t : manager_state) (room : room) =
  if room.closed
  then ()
  else (
    room.debounce_gen <- room.debounce_gen + 1;
    let my_gen = room.debounce_gen in
    don't_wait_for
      (let%bind () = Clock_ns.after t.debounce_snapshot_delay in
       if (not room.closed)
          && room.debounce_gen = my_gen
          && room.persisted_initialized
          && room.events_since_snapshot >= Int.max 20 (t.snapshot_interval / 2)
       then (
         let snap = capture_snapshot room ~last_event_seq:(room.next_event_seq - 1) in
         room.events_since_snapshot <- 0;
         let snap_path = snapshot_file_path t room.room_code in
         let events_path = events_file_path t room.room_code in
         Throttle.enqueue room.save_sequencer (fun () ->
           if room.closed || room.debounce_gen <> my_gen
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
    let should_snapshot = is_undo || room.events_since_snapshot >= t.snapshot_interval in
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
           | None -> append_event_line ~events_path ev)
         >>| ignore));
    if not should_snapshot then schedule_debounced_snapshot t room)
;;

let replay_journal_event (room : room) (ev : Journal_event.t) =
  match ev.payload with
  | Journal_event.Player_added { seat; name; token } ->
    (match History.add_player room.history ~name with
     | Ok (next_history, actual_seat) ->
       let seat_key = if actual_seat = seat then seat else actual_seat in
       room.seat_tokens <- room.seat_tokens @ [ seat_key, token ];
       room.history <- next_history
     | Error _ -> ())
  | Journal_event.Player_renamed { seat; name } ->
    (match History.rename_player room.history ~seat ~name with
     | Ok next_history -> room.history <- next_history
     | Error _ -> ())
  | Journal_event.Command_applied { actor; command } ->
    (match History.apply room.history ~actor command with
     | Ok (next_history, _logs) -> room.history <- next_history
     | Error _ -> ())
  | Journal_event.Max_seats_changed { max_seats } ->
    room.max_seats <- Int.clamp_exn max_seats ~min:Seat.min_seats ~max:Seat.max_seats
;;

let quarantine_if_exists path =
  match%bind Sys.file_exists path with
  | `Yes ->
    Monitor.try_with (fun () -> Unix.rename ~src:path ~dst:(path ^ ".corrupt")) >>| ignore
  | `No | `Unknown -> return ()
;;

let try_load_room (t : manager_state) code =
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
         let snap = Yojson.Safe.from_string contents |> Room_snapshot.t_of_yojson in
         let history =
           History.restore
             ~state:snap.state
             ~log:snap.log
             ~version:snap.version
             ~next_log_id:snap.next_log_id
         in
         let room =
           { room_code = snap.room_code
           ; max_seats = snap.max_seats
           ; seat_tokens = snap.seat_tokens
           ; history
           ; clients = Int.Table.create ()
           ; local_seats = Int.Table.create ()
           ; bots = Int.Table.create ()
           ; human_seats = Int.Hash_set.create ()
           ; save_sequencer = Throttle.Sequencer.create ~continue_on_error:true ()
           ; persisted_initialized = true
           ; next_event_seq = snap.last_event_seq + 1
           ; events_since_snapshot = 0
           ; debounce_gen = 0
           ; closed = false
           ; rules_mode = Protocol.Rules_mode.Manual
           ; rules_lobby_decks = Array.create ~len:4 None
           ; rules_lobby_deck_errors = Array.create ~len:4 None
           ; rules_lobby_bots = Array.create ~len:4 None
           ; rules_session = None
           ; rules_starting = false
           ; version_offset = 0
           ; pending_rules_acks = Int.Table.create ()
           }
         in
         let%map () =
           match%bind Sys.file_exists events_path with
           | `No | `Unknown -> return ()
           | `Yes ->
             let%map lines = Reader.file_lines events_path in
             let max_seq = ref snap.last_event_seq in
             let replayed = ref 0 in
             List.iter lines ~f:(fun raw_line ->
               let line = String.strip raw_line in
               if not (String.is_empty line)
               then (
                 match
                   Or_error.try_with (fun () ->
                     Yojson.Safe.from_string line |> Journal_event.t_of_yojson)
                 with
                 | Error _ -> ()
                 | Ok ev ->
                   if ev.seq > snap.last_event_seq
                   then (
                     replay_journal_event room ev;
                     max_seq := Int.max !max_seq ev.seq;
                     incr replayed)));
             room.next_event_seq <- !max_seq + 1;
             room.events_since_snapshot <- !replayed
         in
         (* Persisted rooms do not record bot vs human seat origins; conservatively mark
            all restored seats as human so spectators remain read-only. *)
         List.iter (History.state room.history).players ~f:(fun p ->
           Hash_set.add room.human_seats p.seat);
         room)
     with
     | Ok room -> return (Some room)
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
  Deferred.List.iter ~how:`Parallel rooms ~f:(fun room ->
    Throttle.enqueue room.save_sequencer (fun () -> return ()))
;;

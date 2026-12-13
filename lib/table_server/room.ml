open! Core
open Async
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Quadrille_table

module Local_update = struct
  type t =
    { version : int
    ; can_undo : bool
    ; view : View.t
    ; log : Visible_log_entry.t list
    ; events : Table_event.t list
    }
end

module Journal_event = struct
  type payload =
    | Player_added of
        { seat : Seat.t
        ; name : string
        ; token : string
        }
    | Player_renamed of
        { seat : Seat.t
        ; name : string
        }
    | Command_applied of
        { actor : Seat.t
        ; command : Command.t
        }
  [@@deriving sexp, compare, equal, yojson]

  type t =
    { seq : int
    ; payload : payload
    }
  [@@deriving sexp, compare, equal, yojson]
end

module Room_snapshot = struct
  (* Current-state-only snapshot: ZERO undo_stack history is ever persisted here! *)
  type t =
    { format_version : int
    ; room_code : string
    ; max_seats : int
    ; seat_tokens : (int * string) list
    ; state : State.t
    ; log : Log_entry.t list
    ; version : int
    ; next_log_id : int
    ; last_event_seq : int
    }
  [@@deriving sexp, compare, equal, yojson]
end

let snapshot_format_version = 1
let default_max_rooms = 64
let default_snapshot_interval = 50
let max_inbound_message_bytes = 256 * 1024
let max_outbound_queue = 64

type client_conn =
  { id : int
  ; viewer : Viewer.t
  ; writer : string Pipe.Writer.t
  ; card_catalog : View.Card_catalog.t
  ; mutable sent_card_ids : Int.Set.t
  ; mutable has_sent_initial_view : bool
  }

type local_conn =
  { id : int
  ; seat : Seat.t
  ; is_bot : bool
  ; writer : Local_update.t Pipe.Writer.t
  ; detached : bool ref
  }

type room =
  { room_code : string
  ; max_seats : int
  ; mutable seat_tokens : (int * string) list
  ; mutable history : History.t
  ; clients : client_conn Int.Table.t
  ; local_seats : local_conn Int.Table.t
  ; bots : Bot_seat.t Int.Table.t
  ; human_seats : Int.Hash_set.t
  ; save_sequencer : unit Throttle.Sequencer.t
  ; mutable persisted_initialized : bool
  ; mutable next_event_seq : int
  ; mutable events_since_snapshot : int
  ; mutable debounce_gen : int
  ; mutable closed : bool
  }

let has_non_bot_local_seat (room : room) =
  Hashtbl.exists room.local_seats ~f:(fun lc -> not lc.is_bot)
;;

let is_room_idle (room : room) =
  Hashtbl.is_empty room.clients && not (has_non_bot_local_seat room)
;;

let maybe_pause_abandoned_bots (room : room) =
  if is_room_idle room && not (Hashtbl.is_empty room.bots)
  then Hashtbl.iter room.bots ~f:Bot_seat.pause
;;

let has_non_bot_seated_player (room : room) =
  not (Hash_set.is_empty room.human_seats)
;;

let can_manage_bots (room : room) (client : client_conn) =
  match client.viewer with
  | Viewer.Seat _ -> true
  | Viewer.Spectator -> not (has_non_bot_seated_player room)
;;

let close_room (room : room) =
  room.closed <- true;
  room.debounce_gen <- room.debounce_gen + 1;
  let bots = Hashtbl.data room.bots in
  Hashtbl.clear room.bots;
  List.iter bots ~f:Bot_seat.stop
;;

let ensure_dir dir =
  let rec loop d =
    match Sys_unix.file_exists d with
    | `Yes -> ()
    | `No | `Unknown ->
      let parent = Filename.dirname d in
      if not (String.equal parent d) then loop parent;
      (try Core_unix.mkdir d ~perm:0o755 with
       | Core_unix.Unix_error (Core_unix.EEXIST, _, _) -> ())
  in
  loop dir
;;

let random_bytes n =
  let buf = Bytes.create n in
  try
    let fd = Core_unix.openfile "/dev/urandom" ~mode:[ Core_unix.O_RDONLY ] in
    Exn.protect
      ~f:(fun () ->
        let rec read_all off =
          if off < n
          then (
            let k = Core_unix.read fd ~buf ~pos:off ~len:(n - off) in
            if k > 0 then read_all (off + k))
        in
        read_all 0)
      ~finally:(fun () -> Core_unix.close fd);
    buf
  with
  | _ ->
    let rng = Random.State.make_self_init () in
    for i = 0 to n - 1 do
      Bytes.set buf i (Char.of_int_exn (Random.State.int rng 256))
    done;
    buf
;;

let generate_token () =
  let bytes = random_bytes 16 in
  let buf = Buffer.create 32 in
  for i = 0 to Bytes.length bytes - 1 do
    bprintf buf "%02x" (Char.to_int (Bytes.get bytes i))
  done;
  Buffer.contents buf
;;

let generate_seed () =
  let bytes = random_bytes 4 in
  let acc = ref 0 in
  for i = 0 to 3 do
    acc := (!acc lsl 8) lor Char.to_int (Bytes.get bytes i)
  done;
  Int.abs !acc + 1
;;

let sanitize_room_code raw =
  let cleaned =
    String.strip raw
    |> String.lowercase
    |> String.filter ~f:(fun c -> Char.is_alphanum c || Char.equal c '-' || Char.equal c '_')
  in
  if String.is_empty cleaned then "lobby" else String.prefix cleaned 48
;;

let sanitize_player_name raw =
  String.filter raw ~f:(fun c ->
    let code = Char.to_int c in
    code >= 32 && code <> 127)
  |> String.strip
  |> fun s -> String.prefix s 32
;;

(* Bounded outbound write: disconnects slow clients rather than queuing unboundedly. *)
let send_msg_bounded (writer : string Pipe.Writer.t) (msg : Protocol.Server_msg.t) : bool =
  if Pipe.is_closed writer
  then false
  else if Pipe.length writer >= max_outbound_queue
  then (
    Pipe.close writer;
    false)
  else (
    Pipe.write_without_pushback writer (Protocol.encode_server_msg msg);
    true)
;;

let send_local_bounded (writer : Local_update.t Pipe.Writer.t) (update : Local_update.t)
  : bool
  =
  if Pipe.is_closed writer
  then false
  else if Pipe.length writer >= max_outbound_queue
  then (
    Pipe.close writer;
    false)
  else (
    Pipe.write_without_pushback writer update;
    true)
;;

let send_view_to_client
  room
  (client : client_conn)
  ~new_logs
  ~new_events
  ~ack_seq
  : bool
  =
  let state = History.state room.history in
  let view, visible_entries =
    View.for_viewer_interned ~catalog:client.card_catalog state client.viewer
  in
  let catalog_reset, card_catalog, log_reset, log, events =
    if not client.has_sent_initial_view
    then (
      client.has_sent_initial_view <- true;
      client.sent_card_ids
      <- List.map visible_entries ~f:(fun e -> e.card_id) |> Int.Set.of_list;
      ( true
      , visible_entries
      , true
      , History.log_for_viewer room.history client.viewer
      , [] ))
    else (
      let delta_catalog =
        List.filter visible_entries ~f:(fun e ->
          not (Set.mem client.sent_card_ids e.card_id))
      in
      client.sent_card_ids
      <- List.fold delta_catalog ~init:client.sent_card_ids ~f:(fun acc e ->
           Set.add acc e.card_id);
      let delta_logs =
        List.map new_logs ~f:(fun e -> Log_entry.for_viewer e client.viewer)
      in
      let delta_events =
        List.map new_events ~f:(fun e -> Table_event.for_viewer e client.viewer)
      in
      false, delta_catalog, false, delta_logs, delta_events)
  in
  send_msg_bounded
    client.writer
    (Protocol.Server_msg.View
       { version = History.version room.history
       ; can_undo = History.can_undo room.history
       ; ack_seq
       ; catalog_reset
       ; card_catalog
       ; log_reset
       ; view
       ; log
       ; events
       })
;;

let broadcast_room room ~new_logs ~new_events ~ack_for_conn =
  let dead_ws = ref [] in
  Hashtbl.iter room.clients ~f:(fun client ->
    let ack_seq =
      match ack_for_conn with
      | Some (cid, seq) when cid = client.id -> Some seq
      | _ -> None
    in
    if not (send_view_to_client room client ~new_logs ~new_events ~ack_seq)
    then dead_ws := client.id :: !dead_ws);
  List.iter !dead_ws ~f:(Hashtbl.remove room.clients);
  let state = History.state room.history in
  let version = History.version room.history in
  let can_undo = History.can_undo room.history in
  let dead_local = ref [] in
  Hashtbl.iter room.local_seats ~f:(fun local ->
    let viewer = Viewer.Seat local.seat in
    let update : Local_update.t =
      { version
      ; can_undo
      ; view = View.for_viewer state viewer
      ; log = List.map new_logs ~f:(fun e -> Log_entry.for_viewer e viewer)
      ; events = List.map new_events ~f:(fun e -> Table_event.for_viewer e viewer)
      }
    in
    if not (send_local_bounded local.writer update)
    then (
      local.detached := true;
      dead_local := local.id :: !dead_local));
  List.iter !dead_local ~f:(Hashtbl.remove room.local_seats);
  if (not (List.is_empty !dead_ws)) || not (List.is_empty !dead_local)
  then maybe_pause_abandoned_bots room
;;

module Local_seat = struct
  type t =
    { room_code : string
    ; seat : Seat.t
    ; token : string
    ; updates : Local_update.t Pipe.Reader.t
    ; send_command_fn : Command.t -> unit Deferred.Or_error.t
    ; detach_fn : unit -> unit
    }

  let room_code t = t.room_code
  let seat t = t.seat
  let token t = t.token
  let updates t = t.updates
  let send_command t cmd = t.send_command_fn cmd
  let detach t = t.detach_fn ()
end

let short_commander_name (full : string) =
  let clean = String.strip full in
  match String.lsplit2 clean ~on:',' with
  | Some (prefix, _) when not (String.is_empty (String.strip prefix)) ->
    String.strip prefix
  | _ ->
    (match String.split clean ~on:' ' with
     | first :: _ when not (String.is_empty first) -> first
     | _ -> "Bot")
;;

module Manager = struct
  type t =
    { rooms_dir : string
    ; scryfall : Scryfall.t
    ; sparky_config : Bot_seat.Sparky_config.t
    ; allow_spark_host_override : bool
    ; bot_think_delay : Time_ns.Span.t
    ; presets : Bot_decks.Preset.t list
    ; preset_summaries : Protocol.Bot_preset_deck.t list
    ; rooms : room String.Table.t
    ; room_op_sequencer : unit Throttle.Sequencer.t
    ; next_conn_id : int ref
    ; max_rooms : int
    ; snapshot_interval : int
    ; debounce_snapshot_delay : Time_ns.Span.t
    }

  let default_max_rooms = default_max_rooms
  let max_inbound_message_bytes = max_inbound_message_bytes
  let max_outbound_queue = max_outbound_queue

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
        ()
    =
    let rooms_dir = Filename.concat data_dir "rooms" in
    ensure_dir rooms_dir;
    let presets = Option.value_or_thunk presets ~default:(fun () -> Bot_decks.load_presets ()) in
    let preset_summaries =
      List.map presets ~f:(fun p ->
        { Protocol.Bot_preset_deck.id = p.id
        ; name = p.name
        ; commander = p.commander
        ; source_label = p.source_label
        })
    in
    { rooms_dir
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
    }
  ;;

  let preset_summaries t = t.preset_summaries

  let sparky_default_host t =
    if t.allow_spark_host_override then t.sparky_config.host else ""
  ;;

  let close_all_bots t =
    Hashtbl.iter t.rooms ~f:(fun room ->
      let bots = Hashtbl.data room.bots in
      Hashtbl.clear room.bots;
      List.iter bots ~f:Bot_seat.stop)
  ;;

  let bots_msg t (room : room) : Protocol.Server_msg.t =
    let bots =
      Hashtbl.data room.bots
      |> List.map ~f:Bot_seat.info
      |> List.sort ~compare:(fun a b -> Int.compare a.seat b.seat)
    in
    Protocol.Server_msg.Bots
      { bots
      ; max_seats = room.max_seats
      ; sparky_default_host = sparky_default_host t
      ; presets = t.preset_summaries
      ; has_human_players = has_non_bot_seated_player room
      }
  ;;

  let broadcast_bots t (room : room) =
    let msg = bots_msg t room in
    Hashtbl.iter room.clients ~f:(fun client -> ignore (send_msg_bounded client.writer msg))
  ;;

  let snapshot_file_path t code = Filename.concat t.rooms_dir (code ^ ".snapshot.json")
  let events_file_path t code = Filename.concat t.rooms_dir (code ^ ".events.jsonl")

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

  let ensure_persisted_initialized t (room : room) =
    if (not room.closed) && not room.persisted_initialized
    then (
      room.persisted_initialized <- true;
      let snap = capture_snapshot room ~last_event_seq:(room.next_event_seq - 1) in
      let snap_path = snapshot_file_path t room.room_code in
      don't_wait_for
        (Throttle.enqueue room.save_sequencer (fun () ->
           Monitor.try_with (fun () -> write_snapshot_atomic ~snap_path snap) >>| ignore)))
  ;;

  let schedule_debounced_snapshot t (room : room) =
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

  let record_journal_event t (room : room) (payload : Journal_event.payload) =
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
        is_undo || room.events_since_snapshot >= t.snapshot_interval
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
  ;;

  let quarantine_if_exists path =
    match%bind Sys.file_exists path with
    | `Yes ->
      Monitor.try_with (fun () -> Unix.rename ~src:path ~dst:(path ^ ".corrupt"))
      >>| ignore
    | `No | `Unknown -> return ()
  ;;

  let try_load_room t code =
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
           (* Persisted rooms do not record bot vs human seat origins; conservatively
              mark all restored seats as human so spectators remain read-only. *)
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

  let is_active_room t (room : room) =
    (not room.closed)
    &&
    match Hashtbl.find t.rooms room.room_code with
    | Some cur -> phys_equal cur room
    | None -> false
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
      room.debounce_gen <- room.debounce_gen + 1;
      let%map () = Throttle.enqueue room.save_sequencer (fun () -> return ()) in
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
            let init_state = State.create_empty ~seed:(generate_seed ()) in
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
              }
            in
            Hashtbl.set t.rooms ~key:code ~data:room;
            f room))
  ;;

  let cleanup_room_if_unused t (room : room) =
    if is_room_idle room && not room.persisted_initialized
    then (
      close_room room;
      match Hashtbl.find t.rooms room.room_code with
      | Some cur when phys_equal cur room -> Hashtbl.remove t.rooms room.room_code
      | _ -> ())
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
              if not (State.equal (History.state next_history) (History.state room.history))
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
        if Option.value as_spectator ~default:false
        then Viewer.Spectator, None, false
        else (
          let current_state = History.state room.history in
          if State.player_count current_state < room.max_seats
          then (
            match History.add_player room.history ~name:clean_name with
            | Ok (next_history, seat) ->
              (* Capture initial pre-join snapshot before mutating history so replay
                 of Player_added reconstructs cleanly. *)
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
    else (
      if not
           (send_view_to_client
              room
              client
              ~new_logs:[]
              ~new_events:[]
              ~ack_seq:None)
      then Hashtbl.remove room.clients conn_id);
    if (not had_humans) && has_non_bot_seated_player room
    then broadcast_bots t room
    else ignore (send_msg_bounded writer (bots_msg t room));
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
        record_journal_event t room (Journal_event.Command_applied { actor; command = cmd });
        Ok ())
  ;;

  let apply_room_command_ws t ~room ~conn_id ~actor ~seq ~writer cmd =
    match apply_room_command_core t ~room ~actor ~ack_for_conn:(Some (conn_id, seq)) cmd with
    | Ok () -> ()
    | Error err ->
      ignore
        (send_msg_bounded
           writer
           (Protocol.Server_msg.Error { seq = Some seq; message = Error.to_string_hum err }))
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
          (* Notify existing WS clients & other local seats; send full initial snapshot to new local seat *)
          Hashtbl.remove room.local_seats conn_id;
          broadcast_room room ~new_logs:[] ~new_events:[] ~ack_for_conn:None;
          Hashtbl.set room.local_seats ~key:conn_id ~data:local_conn);
        if (not had_humans) && has_non_bot_seated_player room
        then broadcast_bots t room;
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
          else
            return
              (apply_room_command_core
                 t
                 ~room
                 ~actor:seat
                 ~ack_for_conn:None
                 cmd)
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
    let conn_id = !(t.next_conn_id) in
    incr t.next_conn_id;
    let joined : (room * client_conn) option ref = ref None in
    let detach () =
      match !joined with
      | Some (room, client) ->
        Hashtbl.remove room.clients client.id;
        joined := None;
        maybe_pause_abandoned_bots room;
        cleanup_room_if_unused t room
      | None -> ()
    in
    let resolve_bot_deck (deck : Protocol.Bot_deck_source.t) =
      match deck with
      | Protocol.Bot_deck_source.Preset { preset_id } ->
        (match List.find t.presets ~f:(fun p -> String.equal p.id preset_id) with
         | None ->
           return (Or_error.errorf "Unknown bot preset deck '%s'" preset_id)
         | Some preset ->
           (match%map Bot_decks.resolve_preset ~scryfall:t.scryfall preset with
            | Error err -> Error err
            | Ok (commanders, mainboard, _warnings) ->
              Ok (preset.name, preset.commander, preset.primer, commanders, mainboard)))
      | Protocol.Bot_deck_source.Custom_decklist { decklist_text } ->
        (match%map Scryfall.resolve_decklist t.scryfall decklist_text with
         | Error err -> Error err
         | Ok (commanders, mainboard, _warnings) ->
           let commander_name =
             match commanders with
             | first :: _ -> first.name
             | [] -> "Custom Deck"
           in
           let deck_name =
             match commanders with
             | first :: _ -> first.name
             | [] -> "Custom Deck"
           in
           let primer = sprintf "Custom Commander deck led by %s." commander_name in
           Ok (deck_name, commander_name, primer, commanders, mainboard))
    in
    Monitor.protect
      ~finally:(fun () ->
        detach ();
        return ())
      (fun () ->
        Pipe.iter reader ~f:(fun raw ->
          if String.length raw > max_inbound_message_bytes
          then (
            ignore
              (send_msg_bounded
                 writer
                 (Protocol.Server_msg.Error
                    { seq = None
                    ; message =
                        sprintf
                          "Message exceeds maximum size (%d bytes)"
                          max_inbound_message_bytes
                    }));
            return ())
          else (
            match Protocol.decode_client_msg raw with
            | Error err ->
              ignore
                (send_msg_bounded
                   writer
                   (Protocol.Server_msg.Error
                      { seq = None
                      ; message = sprintf "Invalid message JSON: %s" (Error.to_string_hum err)
                      }));
              return ()
            | Ok (Protocol.Client_msg.Ping { ts }) ->
              ignore (send_msg_bounded writer (Protocol.Server_msg.Pong { ts }));
              return ()
            | Ok (Protocol.Client_msg.List_bot_presets { seq = _ }) ->
              (match !joined with
               | Some (room, _) -> ignore (send_msg_bounded writer (bots_msg t room))
               | None ->
                 ignore
                   (send_msg_bounded
                      writer
                      (Protocol.Server_msg.Bots
                         { bots = []
                         ; max_seats = 4
                         ; sparky_default_host = sparky_default_host t
                         ; presets = t.preset_summaries
                         ; has_human_players = false
                         })));
              return ()
            | Ok
                (Protocol.Client_msg.Hello
                  { room = room_code; name; token; max_seats; as_spectator }) ->
              detach ();
              (match%map
                 with_or_create_room t ~room_code ~max_seats ~f:(fun room ->
                   let client =
                     join_room t ~room ~conn_id ~writer ~name ~token ~as_spectator
                   in
                   Ok (room, client))
               with
               | Error err ->
                 ignore
                   (send_msg_bounded
                      writer
                      (Protocol.Server_msg.Error
                         { seq = None; message = Error.to_string_hum err }))
               | Ok (room, client) -> joined := Some (room, client))
            | Ok (Protocol.Client_msg.Command { seq; command }) ->
              (match !joined with
               | None ->
                 ignore
                   (send_msg_bounded
                      writer
                      (Protocol.Server_msg.Error
                         { seq = Some seq; message = "Must send Hello before commands" }));
                 return ()
               | Some (room, client) ->
                 (match client.viewer with
                  | Viewer.Spectator ->
                    ignore
                      (send_msg_bounded
                         writer
                         (Protocol.Server_msg.Error
                            { seq = Some seq; message = "Spectators cannot execute commands" }));
                    return ()
                  | Viewer.Seat actor ->
                    apply_room_command_ws t ~room ~conn_id ~actor ~seq ~writer command;
                    return ()))
            | Ok
                (Protocol.Client_msg.Import_deck
                  { seq; decklist_text; shuffle_and_draw_opening }) ->
              (match !joined with
               | None ->
                 ignore
                   (send_msg_bounded
                      writer
                      (Protocol.Server_msg.Error
                         { seq = Some seq
                         ; message = "Must send Hello before importing a deck"
                         }));
                 return ()
               | Some (room, client) ->
                 (match client.viewer with
                  | Viewer.Spectator ->
                    ignore
                      (send_msg_bounded
                         writer
                         (Protocol.Server_msg.Error
                            { seq = Some seq; message = "Spectators cannot import decks" }));
                    return ()
                  | Viewer.Seat actor ->
                    (match%map Scryfall.resolve_decklist t.scryfall decklist_text with
                     | Error err ->
                       ignore
                         (send_msg_bounded
                            writer
                            (Protocol.Server_msg.Error
                               { seq = Some seq; message = Error.to_string_hum err }))
                     | Ok (commanders, mainboard, warnings) ->
                       let total = List.length commanders + List.length mainboard in
                       let cmd =
                         Command.Load_deck
                           { commanders; mainboard; shuffle_and_draw_opening }
                       in
                       (match
                          apply_room_command_core
                            t
                            ~room
                            ~actor
                            ~ack_for_conn:(Some (conn_id, seq))
                            cmd
                        with
                        | Ok () ->
                          ignore
                            (send_msg_bounded
                               writer
                               (Protocol.Server_msg.Import_result
                                  { seq; imported_cards = total; warnings }))
                        | Error err ->
                          ignore
                            (send_msg_bounded
                               writer
                               (Protocol.Server_msg.Error
                                  { seq = Some seq; message = Error.to_string_hum err }))))))
            | Ok (Protocol.Client_msg.Add_bot { seq; name; persona; engine; deck; spark_host }) ->
              (match !joined with
               | None ->
                 ignore
                   (send_msg_bounded
                      writer
                      (Protocol.Server_msg.Error
                         { seq = Some seq; message = "Must join a room before adding a bot" }));
                 return ()
               | Some (room, client) ->
                 let send_err msg =
                   ignore
                     (send_msg_bounded
                        writer
                        (Protocol.Server_msg.Error { seq = Some seq; message = msg }))
                 in
                 if not (is_active_room t room)
                 then (
                   send_err "Room has been closed";
                   return ())
                 else if not (can_manage_bots room client)
                 then (
                   send_err "Spectators cannot add bots while human players are seated";
                   return ())
                 else (
                   let sparky_config_res =
                     match spark_host with
                     | None | Some "" -> Ok t.sparky_config
                     | Some raw ->
                       (match Bot_seat.Sparky_config.validate_host raw with
                        | Error _ as err -> err
                        | Ok valid_host ->
                          if t.allow_spark_host_override
                          then Ok { t.sparky_config with host = valid_host }
                          else
                            Or_error.error_string
                              "Client-supplied spark_host overrides are disabled on this server")
                   in
                   match sparky_config_res with
                   | Error err ->
                     send_err (Error.to_string_hum err);
                     return ()
                   | Ok sparky_config ->
                     if State.player_count (History.state room.history) >= room.max_seats
                     then (
                       send_err "No empty seats available in this room";
                       return ())
                     else (
                       match%bind resolve_bot_deck deck with
                       | Error err ->
                         send_err (Error.to_string_hum err);
                         return ()
                       | Ok (deck_name, commander_name, deck_primer, commanders, mainboard) ->
                         let bot_name =
                           match Option.map name ~f:String.strip with
                           | Some s when not (String.is_empty s) -> s
                           | _ ->
                             sprintf
                               "%s (%s)"
                               (short_commander_name commander_name)
                               (Protocol.Bot_persona.to_label persona)
                         in
                         let%bind local_seat_res =
                           Throttle.enqueue t.room_op_sequencer (fun () ->
                             if not (is_active_room t room)
                             then return (Or_error.error_string "Room has been closed")
                             else if not (can_manage_bots room client)
                             then
                               return
                                 (Or_error.error_string
                                    "Spectators cannot add bots while human players are seated")
                             else
                               return
                                 (attach_local_seat_in_room
                                    t
                                    ~room
                                    ~name:bot_name
                                    ~is_bot:true
                                    ()))
                         in
                         (match local_seat_res with
                          | Error err ->
                            send_err (Error.to_string_hum err);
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
                            let%map bot =
                              Bot_seat.spawn_with_transport
                                ~room_code:room.room_code
                                ~name:bot_name
                                ~persona
                                ~engine
                                ~deck_name
                                ~deck_primer
                                ~commanders
                                ~mainboard
                                ~sparky_config
                                ~think_delay:t.bot_think_delay
                                ~transport
                                ~on_status_change:(fun ~seat:_ ~status:_ ~paused:_ ->
                                  if not room.closed then broadcast_bots t room)
                                ~on_stop:(fun ~seat ->
                                  if Hashtbl.mem room.bots seat
                                  then (
                                    Hashtbl.remove room.bots seat;
                                    if not room.closed then broadcast_bots t room))
                                ()
                            in
                            if not (is_active_room t room)
                            then (
                              Bot_seat.stop bot;
                              send_err "Room has been closed")
                            else if Bot_seat.is_stopped bot
                            then send_err "Bot stopped before initialization completed"
                            else (
                              Hashtbl.set room.bots ~key:(Bot_seat.seat bot) ~data:bot;
                              maybe_pause_abandoned_bots room;
                              broadcast_bots t room)))))
            | Ok (Protocol.Client_msg.Control_bot { seq; seat; action }) ->
              (match !joined with
               | None ->
                 ignore
                   (send_msg_bounded
                      writer
                      (Protocol.Server_msg.Error
                         { seq = Some seq; message = "Must join a room before controlling bots" }));
                 return ()
               | Some (room, client) ->
                 if not (is_active_room t room)
                 then (
                   ignore
                     (send_msg_bounded
                        writer
                        (Protocol.Server_msg.Error
                           { seq = Some seq; message = "Room has been closed" }));
                   return ())
                 else if not (can_manage_bots room client)
                 then (
                   ignore
                     (send_msg_bounded
                        writer
                        (Protocol.Server_msg.Error
                           { seq = Some seq
                           ; message =
                               "Spectators cannot control bots while human players are seated"
                           }));
                   return ())
                 else (
                   match Hashtbl.find room.bots seat with
                   | None ->
                     ignore
                       (send_msg_bounded
                          writer
                          (Protocol.Server_msg.Error
                             { seq = Some seq
                             ; message = sprintf "No active bot at seat %d" (seat + 1)
                             }));
                     return ()
                   | Some bot ->
                     (match action with
                      | Protocol.Bot_control_action.Pause ->
                        Bot_seat.pause bot;
                        broadcast_bots t room
                      | Protocol.Bot_control_action.Resume ->
                        Bot_seat.resume bot;
                        broadcast_bots t room
                      | Protocol.Bot_control_action.Remove ->
                        Bot_seat.stop bot;
                        if Hashtbl.mem room.bots seat
                        then (
                          Hashtbl.remove room.bots seat;
                          broadcast_bots t room));
                     return ()))
            | Ok
                (Protocol.Client_msg.Set_rules_mode { seq; _ }
                | Protocol.Client_msg.Load_preset_deck { seq; _ }
                | Protocol.Client_msg.Fill_bots_and_start_rules { seq; _ }
                | Protocol.Client_msg.Start_rules_game { seq; _ }
                | Protocol.Client_msg.Rules_action { seq; _ }
                | Protocol.Client_msg.Set_rules_standing_yield { seq; _ }
                | Protocol.Client_msg.Set_rules_hold_priority { seq; _ }) ->
              ignore
                (send_msg_bounded
                   writer
                   (Protocol.Server_msg.Error
                      { seq = Some seq; message = "Rules mode not wired yet" }));
              return ())))
  ;;

  let flush_all t =
    let rooms = Hashtbl.data t.rooms in
    List.iter rooms ~f:(fun room -> room.debounce_gen <- room.debounce_gen + 1);
    Deferred.List.iter ~how:`Parallel rooms ~f:(fun room ->
      Throttle.enqueue room.save_sequencer (fun () -> return ()))
  ;;
end

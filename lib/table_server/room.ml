open! Core
open Async
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Quadrille_table

module Recorded_command = struct
  type t =
    { index : int
    ; actor : Seat.t
    ; command : Command.t
    }
  [@@deriving sexp, compare, equal, yojson]
end

module Persisted_room = struct
  type t =
    { room_code : string
    ; max_seats : int
    ; seat_tokens : (int * string) list
    ; history : History.t
    ; command_log : Recorded_command.t list
    }
  [@@deriving sexp, compare, equal, yojson]
end

type client_conn =
  { id : int
  ; viewer : Viewer.t
  ; writer : string Pipe.Writer.t
  }

type room =
  { room_code : string
  ; max_seats : int
  ; mutable seat_tokens : (int * string) list
  ; mutable history : History.t
  ; mutable command_log : Recorded_command.t list
  ; clients : client_conn Int.Table.t
  ; save_sequencer : unit Throttle.Sequencer.t
  }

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

let send_msg writer (msg : Protocol.Server_msg.t) =
  if not (Pipe.is_closed writer)
  then Pipe.write_without_pushback writer (Protocol.encode_server_msg msg)
;;

let send_view_to_client room (client : client_conn) =
  let view = History.view_for_viewer room.history client.viewer in
  let log = History.log_for_viewer room.history client.viewer in
  send_msg
    client.writer
    (Protocol.Server_msg.View
       { version = History.version room.history
       ; can_undo = History.can_undo room.history
       ; view
       ; log
       })
;;

let broadcast_views_and_logs room ~new_logs =
  Hashtbl.iter room.clients ~f:(fun client ->
    send_view_to_client room client;
    if not (List.is_empty new_logs)
    then (
      let visible =
        List.map new_logs ~f:(fun e -> Log_entry.for_viewer e client.viewer)
      in
      send_msg client.writer (Protocol.Server_msg.Log { entries = visible })))
;;

module Manager = struct
  type t =
    { rooms_dir : string
    ; scryfall : Scryfall.t
    ; rooms : room String.Table.t
    ; next_conn_id : int ref
    }

  let create ~data_dir ~scryfall =
    let rooms_dir = Filename.concat data_dir "rooms" in
    ensure_dir rooms_dir;
    { rooms_dir
    ; scryfall
    ; rooms = String.Table.create ()
    ; next_conn_id = ref 1
    }
  ;;

  let room_file_path t code = Filename.concat t.rooms_dir (code ^ ".json")

  let save_room t (room : room) =
    let snapshot : Persisted_room.t =
      { room_code = room.room_code
      ; max_seats = room.max_seats
      ; seat_tokens = room.seat_tokens
      ; history = room.history
      ; command_log = room.command_log
      }
    in
    let contents = Persisted_room.yojson_of_t snapshot |> Yojson.Safe.to_string in
    let path = room_file_path t room.room_code in
    let tmp = path ^ ".tmp" in
    Throttle.enqueue room.save_sequencer (fun () ->
      let%bind () = Writer.save tmp ~contents in
      Unix.rename ~src:tmp ~dst:path)
  ;;

  let try_load_room t code =
    let path = room_file_path t code in
    match%bind Sys.file_exists path with
    | `No | `Unknown -> return None
    | `Yes ->
      (match%map
         Monitor.try_with (fun () ->
           let%map contents = Reader.file_contents path in
           let persisted =
             Yojson.Safe.from_string contents |> Persisted_room.t_of_yojson
           in
           { room_code = persisted.room_code
           ; max_seats = persisted.max_seats
           ; seat_tokens = persisted.seat_tokens
           ; history = persisted.history
           ; command_log = persisted.command_log
           ; clients = Int.Table.create ()
           ; save_sequencer = Throttle.Sequencer.create ~continue_on_error:true ()
           })
       with
       | Ok room -> Some room
       | Error _ -> None)
  ;;

  let get_or_create_room t ~room_code ~max_seats =
    let code = sanitize_room_code room_code in
    match Hashtbl.find t.rooms code with
    | Some room -> return room
    | None ->
      (match%bind try_load_room t code with
       | Some loaded ->
         Hashtbl.set t.rooms ~key:code ~data:loaded;
         return loaded
       | None ->
         let clamped_seats =
           Option.value max_seats ~default:4
           |> Int.clamp_exn ~min:Seat.min_seats ~max:Seat.max_seats
         in
         let init_state = State.create_empty ~seed:(generate_seed ()) in
         let room =
           { room_code = code
           ; max_seats = clamped_seats
           ; seat_tokens = []
           ; history = History.create init_state
           ; command_log = []
           ; clients = Int.Table.create ()
           ; save_sequencer = Throttle.Sequencer.create ~continue_on_error:true ()
           }
         in
         Hashtbl.set t.rooms ~key:code ~data:room;
         let%map () = save_room t room in
         room)
  ;;

  let join_room t ~room ~conn_id ~writer ~name ~token ~as_spectator =
    let existing_seat_by_token =
      match token with
      | None -> None
      | Some tok ->
        List.find_map room.seat_tokens ~f:(fun (s, t_val) ->
          if String.equal t_val tok then Some s else None)
    in
    let%bind viewer, issued_token, changed_state =
      match existing_seat_by_token with
      | Some seat ->
        let clean = String.strip name in
        let changed =
          if not (String.is_empty clean)
          then (
            match State.rename_player (History.state room.history) ~seat ~name:clean with
            | Ok st' ->
              if not (State.equal st' (History.state room.history))
              then (
                room.history <- History.update_state room.history st';
                true)
              else false
            | Error _ -> false)
          else false
        in
        return (Viewer.Seat seat, token, changed)
      | None ->
        if Option.value as_spectator ~default:false
        then return (Viewer.Spectator, None, false)
        else (
          let current_state = History.state room.history in
          if State.player_count current_state < room.max_seats
          then (
            match State.add_player current_state ~name with
            | Ok (st', seat) ->
              let tok = generate_token () in
              room.seat_tokens <- room.seat_tokens @ [ seat, tok ];
              room.history <- History.update_state room.history st';
              return (Viewer.Seat seat, Some tok, true)
            | Error _ -> return (Viewer.Spectator, None, false))
          else return (Viewer.Spectator, None, false))
    in
    let client = { id = conn_id; viewer; writer } in
    Hashtbl.set room.clients ~key:conn_id ~data:client;
    let%bind () = if changed_state then save_room t room else return () in
    send_msg
      writer
      (Protocol.Server_msg.Welcome
         { room = room.room_code
         ; viewer
         ; token = issued_token
         ; max_seats = room.max_seats
         });
    if changed_state
    then broadcast_views_and_logs room ~new_logs:[]
    else send_view_to_client room client;
    return client
  ;;

  let apply_room_command t ~room ~actor ~seq ~writer cmd =
    match History.apply room.history ~actor cmd with
    | Error err ->
      send_msg
        writer
        (Protocol.Server_msg.Error { seq = Some seq; message = Error.to_string_hum err });
      return ()
    | Ok (next_history, new_logs) ->
      room.history <- next_history;
      let rec_cmd : Recorded_command.t =
        { index = List.length room.command_log; actor; command = cmd }
      in
      room.command_log <- room.command_log @ [ rec_cmd ];
      let%map () = save_room t room in
      broadcast_views_and_logs room ~new_logs
  ;;

  let handle_connection t ~reader ~writer =
    let conn_id = !(t.next_conn_id) in
    incr t.next_conn_id;
    let joined : (room * client_conn) option ref = ref None in
    let detach () =
      match !joined with
      | Some (room, client) ->
        Hashtbl.remove room.clients client.id;
        joined := None
      | None -> ()
    in
    Monitor.protect
      ~finally:(fun () ->
        detach ();
        return ())
      (fun () ->
        Pipe.iter reader ~f:(fun raw ->
          match Protocol.decode_client_msg raw with
          | Error err ->
            send_msg
              writer
              (Protocol.Server_msg.Error
                 { seq = None
                 ; message = sprintf "Invalid message JSON: %s" (Error.to_string_hum err)
                 });
            return ()
          | Ok (Protocol.Client_msg.Ping { ts }) ->
            send_msg writer (Protocol.Server_msg.Pong { ts });
            return ()
          | Ok (Protocol.Client_msg.Hello { room = room_code; name; token; max_seats; as_spectator })
            ->
            detach ();
            let%bind room = get_or_create_room t ~room_code ~max_seats in
            let%map client =
              join_room t ~room ~conn_id ~writer ~name ~token ~as_spectator
            in
            joined := Some (room, client)
          | Ok (Protocol.Client_msg.Command { seq; command }) ->
            (match !joined with
             | None ->
               send_msg
                 writer
                 (Protocol.Server_msg.Error
                    { seq = Some seq; message = "Must send Hello before commands" });
               return ()
             | Some (room, client) ->
               (match client.viewer with
                | Viewer.Spectator ->
                  send_msg
                    writer
                    (Protocol.Server_msg.Error
                       { seq = Some seq; message = "Spectators cannot execute commands" });
                  return ()
                | Viewer.Seat actor ->
                  apply_room_command t ~room ~actor ~seq ~writer command))
          | Ok (Protocol.Client_msg.Import_deck { seq; decklist_text; shuffle_and_draw_opening }) ->
            (match !joined with
             | None ->
               send_msg
                 writer
                 (Protocol.Server_msg.Error
                    { seq = Some seq; message = "Must send Hello before importing a deck" });
               return ()
             | Some (room, client) ->
               (match client.viewer with
                | Viewer.Spectator ->
                  send_msg
                    writer
                    (Protocol.Server_msg.Error
                       { seq = Some seq; message = "Spectators cannot import decks" });
                  return ()
                | Viewer.Seat actor ->
                  (match%bind Scryfall.resolve_decklist t.scryfall decklist_text with
                   | Error err ->
                     send_msg
                       writer
                       (Protocol.Server_msg.Error
                          { seq = Some seq; message = Error.to_string_hum err });
                     return ()
                   | Ok (commanders, mainboard, warnings) ->
                     let total = List.length commanders + List.length mainboard in
                     let cmd =
                       Command.Load_deck
                         { commanders; mainboard; shuffle_and_draw_opening }
                     in
                     let%map () = apply_room_command t ~room ~actor ~seq ~writer cmd in
                     send_msg
                       writer
                       (Protocol.Server_msg.Import_result
                          { seq; imported_cards = total; warnings }))))))
  ;;
end

open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Types

module Undo_frame = struct
  type t =
    { previous_state : State.t
    ; actor : Seat.t
    ; command : Command.t
    ; revealed_hidden_info_to : Seat.t list
    }
  [@@deriving sexp, compare, equal, yojson]
end

type t =
  { current : State.t
  ; undo_stack : Undo_frame.t list
  ; log : Log_entry.t list
  ; version : int
  ; next_log_id : int
  }
[@@deriving sexp, compare, equal, yojson]

let max_undo_depth = 200

let create state =
  { current = state
  ; undo_stack = []
  ; log = []
  ; version = 1
  ; next_log_id = state.next_log_id
  }
;;

let state t = t.current
let version t = t.version
let can_undo t = not (List.is_empty t.undo_stack)
let full_log t = t.log

let update_state t new_state =
  { t with
    current = new_state
  ; version = t.version + 1
  ; next_log_id = Int.max t.next_log_id new_state.next_log_id
  }
;;

let player_name (state : State.t) seat =
  match State.find_player state seat with
  | Some p -> p.name
  | None -> Seat.to_string seat
;;

let renumber_logs ~start_id entries =
  let next = ref start_id in
  let out =
    List.map entries ~f:(fun (e : Log_entry.t) ->
      let id = !next in
      incr next;
      { e with id })
  in
  out, !next
;;

let undo t ~actor =
  match State.find_player t.current actor with
  | None -> Or_error.errorf "Unknown actor seat %d" actor
  | Some _ ->
    (match t.undo_stack with
     | [] -> Or_error.error_string "Nothing to undo"
     | frame :: rest ->
       let actor_name = player_name frame.previous_state actor in
       let orig_actor_name = player_name frame.previous_state frame.actor in
       let desc = Command.short_description frame.command in
       let hidden_note =
         match frame.revealed_hidden_info_to with
         | [] -> ""
         | seats ->
           let who =
             List.dedup_and_sort ~compare:Int.compare seats
             |> List.map ~f:(player_name frame.previous_state)
             |> String.concat ~sep:", "
           in
           sprintf " [NOTE: undone action had shown hidden information to %s]" who
       in
       let undo_entry =
         Log_entry.make
           ~id:t.next_log_id
           ~actor
           ~kind:Log_kind.Undo
           (sprintf
              "%s undid %s's action (%s).%s"
              actor_name
              orig_actor_name
              desc
              hidden_note)
       in
       let t' =
         { current = frame.previous_state
         ; undo_stack = rest
         ; log = t.log @ [ undo_entry ]
         ; version = t.version + 1
         ; next_log_id = t.next_log_id + 1
         }
       in
       Ok (t', [ undo_entry ]))
;;

let apply t ~actor cmd =
  match cmd with
  | Command.Undo -> undo t ~actor
  | Command.Chat _ ->
    (* Chat lines do not push onto the game-state undo stack *)
    (match State.apply t.current ~actor cmd with
     | Error _ as err -> err
     | Ok (next_state, raw_logs) ->
       let new_logs, next_log_id = renumber_logs ~start_id:t.next_log_id raw_logs in
       let t' =
         { t with
           current = next_state
         ; log = t.log @ new_logs
         ; version = t.version + 1
         ; next_log_id
         }
       in
       Ok (t', new_logs))
  | _ ->
    (match State.apply t.current ~actor cmd with
     | Error _ as err -> err
     | Ok (next_state, raw_logs) ->
       let new_logs, next_log_id = renumber_logs ~start_id:t.next_log_id raw_logs in
       let revealed_hidden_info_to =
         List.concat_map new_logs ~f:(fun l -> l.revealed_hidden_info_to)
         |> List.dedup_and_sort ~compare:Int.compare
       in
       let frame : Undo_frame.t =
         { previous_state = t.current
         ; actor
         ; command = cmd
         ; revealed_hidden_info_to
         }
       in
       let undo_stack = List.take (frame :: t.undo_stack) max_undo_depth in
       let t' =
         { current = next_state
         ; undo_stack
         ; log = t.log @ new_logs
         ; version = t.version + 1
         ; next_log_id
         }
       in
       Ok (t', new_logs))
;;

let view_for_viewer t viewer = View.for_viewer t.current viewer
let log_for_viewer t viewer = List.map t.log ~f:(fun e -> Log_entry.for_viewer e viewer)

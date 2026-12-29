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
  [@@deriving sexp_of, compare, equal, yojson]
end

module Log = struct
  (* Store newest first so appending a batch shares the entire previous log.
     All external representations and comparisons are oldest first. *)
  type t = Log_entry.t list [@@deriving equal]

  let of_list entries = List.rev entries
  let to_list t = List.rev t
  let append t entries = List.rev_append entries t

  let compare a b =
    (* Align the oldest entries without copying either log. Walking backwards,
       each earlier difference overrides the later ones. Length breaks prefix ties. *)
    let diff = List.length a - List.length b in
    let a, b = if diff > 0 then List.drop a diff, b else a, List.drop b (-diff) in
    List.fold2_exn a b ~init:(Int.compare diff 0) ~f:(fun order left right ->
      let cmp = Log_entry.compare left right in
      if cmp = 0 then order else cmp)
  ;;

  let sexp_of_t t = Sexp.List (List.rev_map t ~f:Log_entry.sexp_of_t)
  let yojson_of_t t = `List (List.rev_map t ~f:Log_entry.yojson_of_t)
  let t_of_yojson json = of_list (list_of_yojson Log_entry.t_of_yojson json)
  let for_viewer t viewer = List.rev_map t ~f:(fun e -> Log_entry.for_viewer e viewer)
end

type t =
  { current : State.t
  ; undo_stack : Undo_frame.t list
  ; log : Log.t
  ; version : int
  ; next_log_id : int
  }
[@@deriving sexp_of, compare, equal, yojson]

let max_undo_depth = 200

let create state =
  { current = state
  ; undo_stack = []
  ; log = Log.of_list []
  ; version = 1
  ; next_log_id = state.next_log_id
  }
;;

let restore ~state ~log ~version ~next_log_id =
  { current = state
  ; undo_stack = []
  ; log = Log.of_list log
  ; version
  ; next_log_id = Int.max next_log_id state.next_log_id
  }
;;

let state t = t.current
let version t = t.version
let can_undo t = not (List.is_empty t.undo_stack)
let undo_depth t = List.length t.undo_stack
let full_log t = Log.to_list t.log

let splice_player_into_state (st : State.t) (player : Player.t) : State.t =
  if List.exists st.players ~f:(fun p -> p.seat = player.seat)
  then st
  else (
    let players =
      (st.players @ [ player ])
      |> List.sort ~compare:(fun a b -> Int.compare a.seat b.seat)
    in
    let priority =
      if Option.is_none st.priority && player.seat = 0 then Some 0 else st.priority
    in
    { st with players; priority })
;;

let rename_player_in_state (st : State.t) ~seat ~name : State.t =
  match State.rename_player st ~seat ~name with
  | Ok st' -> st'
  | Error _ -> st
;;

let add_player t ~name =
  match State.add_player t.current ~name with
  | Error _ as err -> err
  | Ok (st', seat) ->
    let new_player = State.find_player st' seat |> Option.value_exn in
    let undo_stack =
      List.map t.undo_stack ~f:(fun frame ->
        { frame with
          previous_state = splice_player_into_state frame.previous_state new_player
        })
    in
    let t' =
      { t with
        current = st'
      ; undo_stack
      ; version = t.version + 1
      ; next_log_id = Int.max t.next_log_id st'.next_log_id
      }
    in
    Ok (t', seat)
;;

let rename_player t ~seat ~name =
  match State.rename_player t.current ~seat ~name with
  | Error _ as err -> err
  | Ok st' ->
    let undo_stack =
      List.map t.undo_stack ~f:(fun frame ->
        { frame with
          previous_state = rename_player_in_state frame.previous_state ~seat ~name
        })
    in
    let t' =
      { t with
        current = st'
      ; undo_stack
      ; version = t.version + 1
      ; next_log_id = Int.max t.next_log_id st'.next_log_id
      }
    in
    Ok t'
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

let move_position_object_ids = function
  | Command.Move_position { object_id; _ } -> Some (Int.Set.singleton object_id)
  | Command.Move_positions { moves } ->
    let s = List.map moves ~f:fst |> Int.Set.of_list in
    if Set.is_empty s then None else Some s
  | _ -> None
;;

let can_coalesce_undo_frame (top : Undo_frame.t) ~actor (cmd : Command.t) =
  if top.actor <> actor
  then false
  else (
    match move_position_object_ids top.command, move_position_object_ids cmd with
    | Some s1, Some s2 -> Set.equal s1 s2
    | _ -> false)
;;

let undo_with_events t ~actor =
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
       let new_logs = [ undo_entry ] in
       let t' =
         { current = frame.previous_state
         ; undo_stack = rest
         ; log = Log.append t.log new_logs
         ; version = t.version + 1
         ; next_log_id = t.next_log_id + 1
         }
       in
       Ok (t', new_logs, []))
;;

let undo t ~actor =
  match undo_with_events t ~actor with
  | Error _ as err -> err
  | Ok (t', logs, _events) -> Ok (t', logs)
;;

let apply_with_events t ~actor cmd =
  match cmd with
  | Command.Undo -> undo_with_events t ~actor
  | Command.Chat _ ->
    (* Chat lines do not push onto the game-state undo stack *)
    (match State.apply_with_events t.current ~actor cmd with
     | Error _ as err -> err
     | Ok (next_state, raw_logs, events) ->
       let new_logs, next_log_id = renumber_logs ~start_id:t.next_log_id raw_logs in
       let t' =
         { t with
           current = next_state
         ; log = Log.append t.log new_logs
         ; version = t.version + 1
         ; next_log_id
         }
       in
       Ok (t', new_logs, events))
  | Command.Set_auto_pass _ ->
    (* Proactive auto-pass toggling that does not immediately advance priority/steps/stack
       does not pollute the game-state undo stack; if run_auto_pass caused state transitions
       (non-empty events or revealed hidden info), push an undo frame as normal. *)
    (match State.apply_with_events t.current ~actor cmd with
     | Error _ as err -> err
     | Ok (next_state, raw_logs, events) ->
       let new_logs, next_log_id = renumber_logs ~start_id:t.next_log_id raw_logs in
       let revealed_hidden_info_to =
         List.concat_map new_logs ~f:(fun l -> l.revealed_hidden_info_to)
         |> List.dedup_and_sort ~compare:Int.compare
       in
       let undo_stack =
         if List.is_empty events && List.is_empty revealed_hidden_info_to
         then t.undo_stack
         else (
           let frame : Undo_frame.t =
             { previous_state = t.current
             ; actor
             ; command = cmd
             ; revealed_hidden_info_to
             }
           in
           List.take (frame :: t.undo_stack) max_undo_depth)
       in
       let t' =
         { current = next_state
         ; undo_stack
         ; log = Log.append t.log new_logs
         ; version = t.version + 1
         ; next_log_id
         }
       in
       Ok (t', new_logs, events))
  | _ ->
    (match State.apply_with_events t.current ~actor cmd with
     | Error _ as err -> err
     | Ok (next_state, raw_logs, events) ->
       let new_logs, next_log_id = renumber_logs ~start_id:t.next_log_id raw_logs in
       let revealed_hidden_info_to =
         List.concat_map new_logs ~f:(fun l -> l.revealed_hidden_info_to)
         |> List.dedup_and_sort ~compare:Int.compare
       in
       let undo_stack =
         match t.undo_stack with
         | top :: rest when can_coalesce_undo_frame top ~actor cmd ->
           (* Consecutive Move_position / Move_positions by same seat on same object(s):
              keep original previous_state so one Undo restores the pre-drag position. *)
           { top with command = cmd } :: rest
         | _ ->
           let frame : Undo_frame.t =
             { previous_state = t.current
             ; actor
             ; command = cmd
             ; revealed_hidden_info_to
             }
           in
           List.take (frame :: t.undo_stack) max_undo_depth
       in
       let t' =
         { current = next_state
         ; undo_stack
         ; log = Log.append t.log new_logs
         ; version = t.version + 1
         ; next_log_id
         }
       in
       Ok (t', new_logs, events))
;;

let apply t ~actor cmd =
  match apply_with_events t ~actor cmd with
  | Error _ as err -> err
  | Ok (t', logs, _events) -> Ok (t', logs)
;;

let log_for_viewer t viewer = Log.for_viewer t.log viewer

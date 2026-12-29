(** Immutable command history with exact state undo and public hidden-info audit logging. *)

open! Core
open Types

module Undo_frame : sig
  type t =
    { previous_state : State.t
    ; actor : Seat.t
    ; command : Command.t
    ; revealed_hidden_info_to : Seat.t list
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

(** Immutable log storage. Both conversions use chronological order. *)
module Log : sig
  type t

  val of_list : Log_entry.t list -> t
  val to_list : t -> Log_entry.t list
end

type t =
  { current : State.t
  ; undo_stack : Undo_frame.t list
  ; log : Log.t
  ; version : int
  ; next_log_id : int
  }
[@@deriving sexp_of, compare, equal, yojson]

val create : State.t -> t

(** Reconstruct history from a persisted current-state snapshot and chronological log.
    Starts with an empty undo stack. *)
val restore
  :  state:State.t
  -> log:Log_entry.t list
  -> version:int
  -> next_log_id:int
  -> t

val state : t -> State.t
val version : t -> int
val can_undo : t -> bool
val undo_depth : t -> int

(** Materialize all entries in chronological order in O(n) time and space. *)
val full_log : t -> Log_entry.t list

(** Apply a command (including [Command.Undo]) and return updated history and new log entries. *)
val apply
  :  t
  -> actor:Seat.t
  -> Command.t
  -> (t * Log_entry.t list, Error.t) Result.t

(** Apply a command (including [Command.Undo]) and return updated history, new log entries,
    and structured table events (unredacted; project through [Table_event.for_viewer]). *)
val apply_with_events
  :  t
  -> actor:Seat.t
  -> Command.t
  -> (t * Log_entry.t list * Table_event.t list, Error.t) Result.t

(** Explicitly undo the most recent command, restoring the exact prior [State.t]
    including its RNG state, while appending a public undo log entry (noting if
    the undone command had exposed hidden information). *)
val undo : t -> actor:Seat.t -> (t * Log_entry.t list, Error.t) Result.t

(** Register a new player and splice them into every [undo_stack] frame so Undo never
    deletes newly joined players or creates seat-token collisions. *)
val add_player : t -> name:string -> (t * Seat.t, Error.t) Result.t

(** Rename a player in current state and across every [undo_stack] frame so Undo
    preserves player display names consistently. *)
val rename_player : t -> seat:Seat.t -> name:string -> (t, Error.t) Result.t

val log_for_viewer : t -> Viewer.t -> Visible_log_entry.t list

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

val create : State.t -> t
val state : t -> State.t
val version : t -> int
val can_undo : t -> bool
val full_log : t -> Log_entry.t list

(** Apply a command (including [Command.Undo]) and return updated history and new log entries. *)
val apply
  :  t
  -> actor:Seat.t
  -> Command.t
  -> (t * Log_entry.t list, Error.t) Result.t

(** Explicitly undo the most recent command, restoring the exact prior [State.t]
    including its RNG state, while appending a public undo log entry (noting if
    the undone command had exposed hidden information). *)
val undo : t -> actor:Seat.t -> (t * Log_entry.t list, Error.t) Result.t

(** Replace current state directly for seat registration / room setup (clears no log). *)
val update_state : t -> State.t -> t

val view_for_viewer : t -> Viewer.t -> View.t
val log_for_viewer : t -> Viewer.t -> Visible_log_entry.t list

(** Pure, immutable game state and command transition engine for [quadrille.table]. *)

open! Core
open Types

module Reopen_snapshot : sig
  type t =
    { turn_number : int
    ; active_player : Seat.t
    ; step : Step.t
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

type t =
  { rng : Rng.t
  ; players : Player.t list
  ; objects : Table_object.t list
  ; stack : Stack_item.t list
  ; arrows : Arrow.t list
  ; turn_number : int
  ; active_player : Seat.t
  ; step : Step.t
  ; priority : Seat.t option
  ; passed_seats : Seat.t list
  ; reopen_snapshot : Reopen_snapshot.t option
  ; library_views : Library_view_spec.t list
  ; next_object_id : int
  ; next_stack_item_id : int
  ; next_log_id : int
  ; next_z_index : int
  }
[@@deriving sexp_of, compare, equal, yojson]

include Invariant.S with type t := t

(** Create a game state with 2 to 6 seats. *)
val create : seed:int -> player_names:string list -> t Or_error.t

(** Create an empty lobby state (0 players) to be populated via [add_player] up to 6 seats. *)
val create_empty : seed:int -> t

(** Add a new player seat (up to [Seat.max_seats]). *)
val add_player : t -> name:string -> (t * Seat.t) Or_error.t

(** Rename an existing seat. *)
val rename_player : t -> seat:Seat.t -> name:string -> t Or_error.t

val player_count : t -> int
val find_player : t -> Seat.t -> Player.t option
val find_object : t -> int -> Table_object.t option
val objects_in_zone : t -> Zone.t -> Table_object.t list

(** Pure deterministic state transition. Returns updated state and newly produced log entries. *)
val apply
  :  t
  -> actor:Seat.t
  -> Command.t
  -> (t * Log_entry.t list, Error.t) Result.t

(** Pure deterministic state transition returning updated state, log entries, and structured
    table events (unredacted; project through [Table_event.for_viewer] before sending). *)
val apply_with_events
  :  t
  -> actor:Seat.t
  -> Command.t
  -> (t * Log_entry.t list * Table_event.t list, Error.t) Result.t

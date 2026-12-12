open! Core

(** Four-player Commander table seat. Illegal seat indices are unrepresentable. *)
type t =
  | Seat_0
  | Seat_1
  | Seat_2
  | Seat_3
[@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]

include Comparable.S_binable with type t := t
include Hashable.S_binable with type t := t

val to_int : t -> int
val of_int : int -> t option
val to_string : t -> string
val of_prefix : string -> t option

(** Next seat clockwise in turn / APNAP priority order. *)
val next : t -> t

(** All 4 seats in APNAP priority order starting from [active]. *)
val apnap_order : active:t -> t list

(** The 3 opponents of a seat in clockwise order. *)
val opponents : t -> t list

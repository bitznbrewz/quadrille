(** Canonical Magic: The Gathering mana colors (WUBRG order). *)

open! Core

type t =
  | White
  | Blue
  | Black
  | Red
  | Green
[@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]

include Comparable.S_binable with type t := t
include Hashable.S_binable with type t := t

(** Single-letter MTG color symbol: ['W'], ['U'], ['B'], ['R'], ['G']. *)
val to_char : t -> char

(** Single-letter MTG color symbol as a string: ["W"], ["U"], ["B"], ["R"], ["G"]. *)
val to_symbol : t -> string

(** Full English color name: ["White"], ["Blue"], ["Black"], ["Red"], ["Green"]. *)
val to_string : t -> string

(** Parse a single-letter color symbol (case-insensitive). *)
val of_char : char -> t option

(** Parse either a single-letter symbol (["W"]) or full name (["White"]), case-insensitive. *)
val of_string_opt : string -> t option

(** Parse a color string, returning a descriptive error on invalid input. *)
val of_string : string -> t Or_error.t

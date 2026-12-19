open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives

(** Public rule information shared by the engine seat view and the virtual tabletop. A
    hidden deck contributes only a count. No hidden card IDs cross this boundary. *)

type visit =
  { rolls : int list
  ; result : int
  ; attractions : string list
  }
[@@deriving sexp, bin_io, compare, equal, hash, yojson]

type player_status =
  { attraction_deck_count : int
  ; junkyard : string list
  ; visits_this_turn : int
  ; last_visit : visit option
  ; wishboard_count : int
  ; tickets : int
  ; ring_level : int
  ; restricted_mana : (string * string list) list
  }
[@@deriving sexp, bin_io, compare, equal, hash, yojson]

type object_status =
  { attraction_lights : int list
  ; midway : string list
  ; ring_bearer : bool
  ; class_level : int option
  ; foretold : bool
  ; suspended : int option
  }
[@@deriving sexp, bin_io, compare, equal, hash, yojson]

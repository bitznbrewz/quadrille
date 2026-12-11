open! Core

type t =
  | Untap
  | Upkeep
  | Draw
  | Precombat_main
  | Begin_combat
  | Declare_attackers
  | Declare_blockers
  | Combat_damage
  | End_combat
  | Postcombat_main
  | End_step
  | Cleanup
[@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]

val next : t -> t option
val is_main : t -> bool
val has_priority : t -> bool
val to_string : t -> string

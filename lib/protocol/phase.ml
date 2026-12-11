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

let next = function
  | Untap -> Some Upkeep
  | Upkeep -> Some Draw
  | Draw -> Some Precombat_main
  | Precombat_main -> Some Begin_combat
  | Begin_combat -> Some Declare_attackers
  | Declare_attackers -> Some Declare_blockers
  | Declare_blockers -> Some Combat_damage
  | Combat_damage -> Some End_combat
  | End_combat -> Some Postcombat_main
  | Postcombat_main -> Some End_step
  | End_step -> Some Cleanup
  | Cleanup -> None
;;

let is_main = function
  | Precombat_main | Postcombat_main -> true
  | _ -> false
;;

let has_priority = function
  | Untap | Cleanup -> false
  | _ -> true
;;

let to_string t = Sexp.to_string (sexp_of_t t)

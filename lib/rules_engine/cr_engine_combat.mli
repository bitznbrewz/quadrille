(** Combat rules (attack taxes, blocking legality, first strike, combat damage) and
    phase/turn progression. *)

open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state

val attack_tax_against : t -> defender:Seat.t -> num_attackers:int -> int
val attack_tax_against_planeswalker : t -> defender:Seat.t -> num_attackers:int -> int

val can_block
  :  blocker:Cr_object.t
  -> blocker_ev:Evaluated_characteristics.t
  -> attacker_ev:Evaluated_characteristics.t
  -> bool

val has_first_strike_in_combat : t -> bool
val resolve_combat_damage_step : t -> first_strike_only:bool -> unit
val advance_phase : t -> unit
val perform_untap_step : t -> unit

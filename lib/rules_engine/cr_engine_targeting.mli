(** Spell cost computation, exact payment solver integration, target enumeration, and
    legal priority action enumeration. *)

open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state

val effective_spell_cost
  :  t
  -> Seat.t
  -> Cr_object.t
  -> from_command_zone:bool
  -> use_overload:bool
  -> use_flashback:bool
  -> free_commander:bool
  -> Cr_mana_cost.t * int

val solve_spell_payment
  :  t
  -> Seat.t
  -> Cr_object.t
  -> cost:Cr_mana_cost.t
  -> extra_life:int
  -> x:int
  -> leave_open:Card.Color.t list
  -> Cr_mana.Payment_plan.t option

val solve_ability_activation_payment
  :  t
  -> seat:Seat.t
  -> obj:Cr_object.t
  -> ab:Cr_card_dsl.Activated_ability_def.t
  -> x:int
  -> (Cr_mana.Payment_plan.t * Ids.Card_instance_id.t list) option

val enumerate_targets_for_spec
  :  t
  -> caster:Seat.t
  -> ?is_instant:bool
  -> ?exclude_id:Ids.Card_instance_id.t
  -> Target_spec.t
  -> Action.Target.t option list

val legal_priority_choices_with_internal
  :  t
  -> Seat.t
  -> (Action.Legal_choice.t * internal_action) list

(** Spell cost computation, exact payment solver integration, target enumeration, and
    legal priority action enumeration. *)

open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state

type spell_cost =
  { mana : Cr_mana_cost.t
  ; life_payments : int list
  ; reduction : int
  }

val effective_spell_cost
  :  t
  -> Seat.t
  -> Cr_object.t
  -> Cr_card_dsl.Cast_plan.t
  -> spell_cost

val payable_life : player_state -> int

val solve_mana_cost
  :  ?sources:Cr_mana.Mana_source.t list
  -> t
  -> Seat.t
  -> Cr_mana_cost.t
  -> Cr_mana.Payment_plan.t option

val trigger_payment_cost : Cr_card_dsl.Trigger_payment.t -> Cr_mana_cost.t

val solve_spell_payment
  :  ?delve_options:Ids.Card_instance_id.t list
  -> t
  -> Seat.t
  -> Cr_object.t
  -> face:Cr_card_dsl.Face_def.selected
  -> cost:Cr_mana_cost.t
  -> extra_life:int
  -> leave_open:Card.Color.t list
  -> Cr_mana.Payment_plan.t option

type x_choices = Fixed | Variable of int list

type additional_payment =
  { retrace_lands : Ids.Card_instance_id.t list option
  ; discardable : Ids.Card_instance_id.t list
  ; life_or_discard : int option
  ; required_life : int
  ; pay_x_life : bool
  }

val additional_payment : t -> Seat.t -> Cr_card_dsl.Cast_plan.t -> additional_payment
val mana_at : Cr_mana_cost.t -> chosen_x:int option -> reduction:int -> Cr_mana_cost.t
val spell_x_choices
  : t -> Seat.t -> Cr_card_dsl.Cast_plan.t -> leave_open:Card.Color.t list
  -> (x_choices * int) option
val activation_x_choices
  : t -> Seat.t -> Cr_object.t -> Cr_card_dsl.Activated_ability_def.t -> x_choices option
val additional_options
  : Cr_card_dsl.Additional_cost.t list -> (Cr_card_dsl.Additional_cost.t list * string) list
val spell_targets
  : t -> caster:Seat.t -> obj_id:Ids.Card_instance_id.t
  -> Cr_card_dsl.Face_def.selected -> Cr_card_dsl.Alt_cost.t option
  -> Action.Target.t option list

val enumerate_targets_for_spec
  :  t
  -> caster:Seat.t
  -> ?is_instant:bool
  -> ?exclude_id:Ids.Card_instance_id.t
  -> Target_spec.t
  -> Action.Target.t option list

val legal_modes
  :  t
  -> caster:Seat.t
  -> is_instant:bool
  -> obj_id:Ids.Card_instance_id.t
  -> (string * Cr_card_dsl.Effect.t) list
  -> (string * Cr_card_dsl.Effect.t) list

val land_count : t -> Seat.t -> int
val primary_candidates : t -> stack_item -> Action.Target.t list
val donation_rule
  : [ `Trader | `Zedruu | `Defector | `Stiltzkin | `Yes_man ] -> Target_spec.t
val activation_life_cost : player_state -> Cr_card_dsl.Activated_ability_def.t -> int
val solve_activation
  : ?reserved:Ids.Card_instance_id.t list -> t -> Seat.t -> Cr_object.t -> Cr_card_dsl.Activated_ability_def.t -> chosen_x:int option
  -> Cr_mana.Payment_plan.t option
val attacking : t -> Ids.Card_instance_id.t -> bool
val crew_power : t -> Ids.Card_instance_id.t -> int
val activation_options
  : t -> Seat.t -> Cr_object.t -> Cr_card_dsl.Activated_ability_def.t
  -> (int * int * (string * payment_option) list) option

val activation_payment_valid
  : t -> Seat.t -> Cr_object.t -> Cr_card_dsl.Activated_ability_def.t -> payment_option list -> bool

val offer_activation_payment
  : t -> Seat.t -> Cr_object.t -> activation_plan
  -> int * int * (string * payment_option) list -> unit

val legal_priority_choices_with_internal
  :  t
  -> Seat.t
  -> (Action.Legal_choice.t * internal_action) list

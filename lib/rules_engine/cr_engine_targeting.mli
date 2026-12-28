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

val cast_keywords : t -> Seat.t -> Dsl.Cast_plan.t -> Cr_keyword.t list

val effective_spell_cost
  :  t
  -> Seat.t
  -> Cr_object.t
  -> Cr_card_dsl.Cast_plan.t
  -> spell_cost

val payable_life : player_state -> int

val library_top_visibility
  :  t
  -> eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t
  -> Seat.t
  -> [ `Hidden | `Private | `Public ]

val solve_mana_cost
  :  ?sources:Cr_mana.Mana_source.t list
  -> ?leave_open:Card.Color.t list
  -> t
  -> Seat.t
  -> Cr_mana_cost.t
  -> Cr_mana.Payment_plan.t option

val improvise_candidates
  :  t -> Seat.t -> Cr_object.t -> face:Cr_card_dsl.Face_def.selected -> Ids.Card_instance_id.t list

val solve_spell_payment
  :  ?reserved:Ids.Card_instance_id.t list
  -> ?delve_options:Ids.Card_instance_id.t list
  -> ?improvise:Ids.Card_instance_id.t list
  -> ?improvise_bound:Cr_mana.improvise_bound
  -> t
  -> Seat.t
  -> Cr_object.t
  -> face:Cr_card_dsl.Face_def.selected
  -> cost:Cr_mana_cost.t
  -> extra_life:int
  -> leave_open:Card.Color.t list
  -> Cr_mana.Payment_plan.t option

(** The first [min] cards form a valid cost payment. *)
val spell_sacrifice_range
  : t -> Seat.t -> Cr_object.t -> face:Cr_card_dsl.Face_def.selected
  -> cost:Cr_mana_cost.t -> extra_life:int -> leave_open:Card.Color.t list
  -> generic:int -> cards:card_id list -> (int * int * card_id list) option

type x_choices = Fixed | Variable of int list


val additional_payment : t -> Seat.t -> Cr_card_dsl.Cast_plan.t -> additional_payment
val mana_at : Cr_mana_cost.t -> chosen_x:int option -> reduction:int -> Cr_mana_cost.t
val spell_x_choices
  : t -> Seat.t -> Cr_card_dsl.Cast_plan.t -> leave_open:Card.Color.t list
  -> (x_choices * int) option
val activation_x_choices
  : t -> Seat.t -> activation_plan -> x_choices option
val additional_options
  : Cr_card_dsl.Additional_cost.t list -> (Cr_card_dsl.Additional_cost.t list * string) list
val spell_targets
  : t -> caster:Seat.t -> obj_id:Ids.Card_instance_id.t
  -> ?x:int -> Cr_card_dsl.Face_def.selected -> Cr_card_dsl.Alt_cost.t option
  -> Action.Target.t option list

val legal_modes
  :  t
  -> caster:Seat.t
  -> is_instant:bool
  -> obj_id:Ids.Card_instance_id.t
  -> ?x:int
  -> (string * Cr_card_dsl.Core_effect.t) list
  -> (string * Cr_card_dsl.Core_effect.t) list

val land_count : t -> Seat.t -> int
val candidates_for_item : t -> stack_item -> Target_spec.t -> Action.Target.t list
val primary_candidates : t -> stack_item -> Action.Target.t list
val activation_life_cost : player_state -> Cr_card_dsl.Activated_ability_def.t -> int
val solve_activation
  :  ?reserved:Ids.Card_instance_id.t list
  -> ?leave_open:Card.Color.t list
  -> t
  -> Seat.t
  -> Cr_object.t
  -> Cr_card_dsl.Activated_ability_def.t
  -> chosen_x:int option
  -> Cr_mana.Payment_plan.t option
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

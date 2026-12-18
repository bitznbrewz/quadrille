(** CR 613 continuous-effects layer evaluation, CR 614–616 replacement effect collection,
    and mana-source enumeration. *)

open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state

val summoning_sick : Cr_object.t -> Evaluated_characteristics.t -> bool

val is_effect_currently_active : t -> Cr_layers.Continuous_effect.t -> bool
val eval_cache_key_now : t -> eval_cache_key
val evaluate_battlefield : t -> Evaluated_characteristics.t Ids.Card_instance_id.Map.t

val power_outside_battlefield
  :  t
  -> controller:Seat.t
  -> ?casting_from_hand:bool
  -> Card.Oracle_card.t
  -> int

(** Evaluate a prospective entrant alongside the current battlefield, without
    changing either the game state or its cached battlefield evaluation. *)
val evaluate_entry : t -> Cr_object.t -> Evaluated_characteristics.t

val has_active_static
  :  t
  -> ?controller:Seat.t
  -> (Cr_card_dsl.Static_def.t -> bool)
  -> bool

val attacking : t -> Ids.Card_instance_id.t -> bool
val filter_world
  : t -> Evaluated_characteristics.t Ids.Card_instance_id.Map.t -> Eval_filter.world
val eval_context
  : t -> Evaluated_characteristics.t Ids.Card_instance_id.Map.t -> Cr_layers.Eval_context.t
val filter_source : t -> ability_source -> Cr_object.t
val filter_context
  :  ?source:Cr_object.t
  -> ?affected:Seat.t
  -> ?x:int
  -> ?trigger_amount:int
  -> t
  -> eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t
  -> controller:Seat.t
  -> Eval_filter.context
val active_rules : t -> Evaluated_characteristics.t -> Cr_card_dsl.Card_def.t
val has_static : t -> Evaluated_characteristics.t -> Cr_card_dsl.Static_def.t -> bool
val turn_up_rules : t -> Cr_object.t -> Cr_card_dsl.Face_def.t
val off_battlefield_face : Cr_object.t -> Card.Oracle_card.t
val characteristics : t -> Cr_object.t -> Evaluated_characteristics.t
val spell_characteristics
  : t -> controller:Seat.t -> Cr_card_dsl.Cast_plan.t -> Cr_object.t * Evaluated_characteristics.t

val collect_replacement_rules
  :  t
  -> ?entrant:(Ids.Card_instance_id.t * Evaluated_characteristics.t)
  -> ?return_commander:bool
  -> unit
  -> Cr_replacement.Rule.t list

val counter_mana_ability
  : Cr_card_dsl.Card_def.t -> (Counter_kind.t * int * Mana_symbol.t * int) option

val adjusted_life_gain : t -> Seat.t -> int -> int
val mana_damage_loss : t -> Seat.t -> Ids.Card_instance_id.t -> int -> int
val mana_source_has_lifelink : t -> Ids.Card_instance_id.t -> bool

val untapped_mana_sources
  :  ?exclude_ids:Ids.Card_instance_id.Set.t
  -> ?assume_tapped:Ids.Card_instance_id.Set.t
  -> t
  -> Seat.t
  -> Cr_mana.Mana_source.t list

val can_equip
  :  t
  -> Evaluated_characteristics.t Ids.Card_instance_id.Map.t
  -> Cr_object.t
  -> Ids.Card_instance_id.t
  -> bool

val can_target_permanent
  :  caster:Seat.t
  -> is_instant:bool
  -> ev:Evaluated_characteristics.t
  -> bool

val matches_permanent
  :  t
  -> caster:Seat.t
  -> ?source:Cr_object.t
  -> Target_spec.permanent
  -> Cr_object.t
  -> Evaluated_characteristics.t
  -> bool

val enumerate_targets_for_spec
  :  t
  -> caster:Seat.t
  -> ?is_instant:bool
  -> ?exclude_id:Ids.Card_instance_id.t
  -> ?source:Cr_object.t
  -> ?affected:Seat.t
  -> ?x:int
  -> ?trigger_amount:int
  -> Target_spec.t
  -> Action.Target.t option list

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

val controls_attraction : eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t -> Seat.t -> bool

val static_condition
  : Eval_filter.context -> value:(Quantity.t -> int) -> Cr_card_dsl.Static_condition.t -> bool
val concrete_mod
  : value:(Quantity.t -> int) -> Cr_card_dsl.Static_mod.t -> Cr_layers.Modification.t
val proposed_spell
  : t -> controller:Seat.t -> Cr_object.t -> Cr_card_dsl.Face_def.selected
  -> Cr_object.t * Evaluated_characteristics.t
val is_spell_rule_static : Cr_card_dsl.Static_def.t -> bool
val is_grant_cast_keyword_static : Cr_card_dsl.Static_def.t -> bool
val is_activation_discount_static : Cr_card_dsl.Static_def.t -> bool
val is_library_top_static : Cr_card_dsl.Static_def.t -> bool
val is_attack_tax_static : Cr_card_dsl.Static_def.t -> bool
val is_untap_on_others_steps_static : Cr_card_dsl.Static_def.t -> bool

val iter_statics
  :  ?controller:Seat.t
  -> ?matches_static:(Cr_card_dsl.Static_def.t -> bool)
  -> ?independent_worlds:bool
  -> t
  -> eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t
  -> f:(Eval_filter.context -> Cr_card_dsl.Static_def.t -> unit)
  -> unit
val has_spell_rule
  : t -> eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t -> bool
val has_grant_cast_keyword
  : t -> eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t -> bool
val has_krrik
  : t -> eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t -> Seat.t -> bool
val has_spend_as_any_color
  : t -> eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t -> Seat.t -> bool
val has_activation_discount
  : t -> eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t -> bool
val has_library_top
  : t -> eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t -> bool
val has_paying_for_mana
  : t -> eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t -> bool
val grant_play
  :  ?mode:Play_permission.mode -> t -> player:Seat.t -> lands:bool -> zone:Zone.t -> scope:Play_permission.scope
  -> duration:Dsl.Permission_duration.t -> free_cast:bool -> stack_exit:Cr_object.stack_exit -> unit
val grant_card
  :  ?mode:Play_permission.mode -> t -> player:Seat.t -> lands:bool -> zone:Zone.t -> Cr_object.t
  -> duration:Dsl.Permission_duration.t -> free_cast:bool -> stack_exit:Cr_object.stack_exit -> unit
val permission_applies
  : t -> seat:Seat.t -> Cr_object.t -> Evaluated_characteristics.t -> Play_permission.t -> bool
val has_play_permission : t -> Seat.t -> Cr_object.t -> bool

(** Evaluate a prospective entrant alongside the current battlefield, without
    changing either the game state or its cached battlefield evaluation. *)
val evaluate_entry : t -> Cr_object.t -> Evaluated_characteristics.t

val has_active_static
  :  t
  -> ?eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t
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
val prepared_spell_name : t -> Cr_object.t -> string option
val prepared_spell : t -> Cr_object.t -> Dsl.Face_def.selected option
val set_prepared : t -> Cr_object.t -> bool -> unit
val turn_up_rules : t -> Cr_object.t -> Cr_card_dsl.Face_def.t
val off_battlefield_face : Cr_object.t -> Card.Oracle_card.t
val characteristics : t -> Cr_object.t -> Evaluated_characteristics.t
val spell_characteristics
  : t -> controller:Seat.t -> Cr_card_dsl.Cast_plan.t -> Cr_object.t * Evaluated_characteristics.t

val collect_replacement_rules
  :  t
  -> ?eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t
  -> ?entrant:(Ids.Card_instance_id.t * Evaluated_characteristics.t)
  -> ?return_commander:bool
  -> unit
  -> Cr_replacement.Rule.t list

val counter_mana_ability
  : ?tap:bool -> Cr_card_dsl.Card_def.t -> (Counter_kind.t * int * Mana_symbol.t * int) option

val adjusted_life_gain
  : ?eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t -> t -> Seat.t -> int -> int
val mana_damage_loss
  : ?eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t
  -> t -> Seat.t -> Ids.Card_instance_id.t -> int -> int
val mana_source_has_lifelink
  : ?eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t
  -> t -> Ids.Card_instance_id.t -> bool

val mana_on_tap
  : t -> eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t
  -> Cr_object.t -> Evaluated_characteristics.t -> Mana_symbol.t list

val untapped_mana_sources
  :  ?eval:Evaluated_characteristics.t Ids.Card_instance_id.Map.t
  -> ?paying_for:(Cr_object.t * Evaluated_characteristics.t)
  -> ?exclude_ids:Ids.Card_instance_id.Set.t
  -> ?assume_tapped:Ids.Card_instance_id.Set.t
  -> ?ignore_tapped_and_sick:bool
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

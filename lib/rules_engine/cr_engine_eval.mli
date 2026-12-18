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

val has_active_perm_named : t -> ?controller:Seat.t -> string -> bool

val collect_replacement_rules
  :  t
  -> ?etb_obj_id:Ids.Card_instance_id.t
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
  -> Target_spec.permanent
  -> Cr_object.t
  -> Evaluated_characteristics.t
  -> bool

val enumerate_targets_for_spec
  :  t
  -> caster:Seat.t
  -> ?is_instant:bool
  -> ?exclude_id:Ids.Card_instance_id.t
  -> Target_spec.t
  -> Action.Target.t option list

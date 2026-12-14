(** CR 613 continuous-effects layer evaluation, CR 614–616 replacement effect collection,
    and mana-source enumeration. *)

open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state

val is_effect_currently_active : t -> Cr_layers.Continuous_effect.t -> bool
val eval_cache_key_now : t -> eval_cache_key
val evaluate_battlefield : t -> Evaluated_characteristics.t Ids.Card_instance_id.Map.t

val has_active_static
  :  t
  -> ?controller:Seat.t
  -> (Cr_card_dsl.Static_def.t -> bool)
  -> bool

val has_active_perm_named : t -> ?controller:Seat.t -> string -> bool

val collect_replacement_rules
  :  t
  -> ?etb_obj_id:Ids.Card_instance_id.t
  -> unit
  -> Cr_replacement.Rule.t list

val untapped_mana_sources : t -> Seat.t -> Cr_mana.Mana_source.t list

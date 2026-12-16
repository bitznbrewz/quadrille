(** Card effect resolution engine ([resolve_effect]). *)

open! Core
open Quadrille_protocol
open Cr_engine_state

val resolve_effect
  :  ?choice:spell_choice
  -> t
  -> controller:Seat.t
  -> source_id:Ids.Card_instance_id.t
  -> source_name:string
  -> target:Action.Target.t option
  -> x_value:int
  -> trigger_amount:int
  -> affected_seat:Seat.t option
  -> Cr_card_dsl.Effect.t
  -> string

(** Card effect resolution engine ([resolve_effect]). *)

open! Core
open Quadrille_protocol
open Cr_engine_state

val record_cast : t -> unit

val resolve_effect
  :  ?item:stack_item
  -> ?event_subject:Action.Target.t
  -> t
  -> controller:Seat.t
  -> source_id:Ids.Card_instance_id.t
  -> source_name:string
  -> target:Action.Target.t option
  -> chosen_x:int option
  -> trigger_amount:int
  -> affected_seat:Seat.t option
  -> Cr_card_dsl.Effect.t
  -> string

val effect_step : t -> Effect_frame.context -> Effect_frame.step -> unit

val resume_effect_choice
  :  t
  -> Seat.t
  -> Effect_frame.context
  -> Effect_frame.choice
  -> int list
  -> (unit, string) Result.t

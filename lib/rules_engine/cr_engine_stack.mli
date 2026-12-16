(** Stack lifecycle: stack resolution,
    spell casting, and ability activation. *)

open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state

val resolve_top_of_stack : t -> unit

val finish_cast_spell
  :  t
  -> seat:Seat.t
  -> obj:Cr_object.t
  -> from_zone:Zone.t
  -> target:Action.Target.t option
  -> use_overload:bool
  -> use_flashback:bool
  -> use_retrace:bool
  -> pay_with_citadel_life:bool
  -> free_commander:bool
  -> leave_open:Card.Color.t list
  -> chosen_x:int
  -> (unit, string) Result.t

val finish_activate_ability
  :  t
  -> seat:Seat.t
  -> obj:Cr_object.t
  -> ability:Cr_card_dsl.Activated_ability_def.t
  -> payment:payment_option list
  -> target:Action.Target.t option
  -> chosen_x:int
  -> (unit, string) Result.t

(** CR 706. Roll modifiers form one event. Choices suspend that event before any result,
    trigger, or visit becomes observable. *)
open! Core

open Quadrille_protocol
open Cr_engine_state

type result = (Zone_frame.roll * int) option

val start : t -> roller:Seat.t -> sides:int -> Zone_frame.roll_purpose -> result

val resume
  :  t
  -> pay:(t -> Seat.t -> Cr_mana.Payment_plan.t -> unit)
  -> add_effects:(t -> Cr_layers.Continuous_effect.t list -> unit)
  -> Zone_frame.choice
  -> int list
  -> result

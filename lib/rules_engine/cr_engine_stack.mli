(** Stack lifecycle: stack resolution,
    spell casting, and ability activation. *)

open! Core
open Quadrille_protocol
open Cr_engine_state

val resolve_top_of_stack : t -> unit

val start_x_action : t -> seat:Seat.t -> x_action -> (unit, string) Result.t
val finish_x_action : t -> seat:Seat.t -> x_action -> int option -> (unit, string) Result.t

val finish_activate_ability
  :  ?leave_open:Card.Color.t list
  -> t
  -> seat:Seat.t
  -> plan:activation_plan
  -> payment:payment_option list
  -> (unit, string) Result.t

val stack_step : t -> Stack_frame.step -> unit

val resume_stack_choice
  :  t
  -> Seat.t
  -> Stack_frame.choice
  -> int list
  -> (unit, string) Result.t

val resolve_trigger : t -> stack_item -> Action.Target.t option -> string

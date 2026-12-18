(** Stack lifecycle: stack resolution,
    spell casting, and ability activation. *)

open! Core
open Quadrille_protocol
open Cr_engine_state

val resolve_top_of_stack : t -> unit

val start_x_action : t -> seat:Seat.t -> x_action -> (unit, string) Result.t
val finish_x_action : t -> seat:Seat.t -> x_action -> int option -> (unit, string) Result.t

val finish_activate_ability
  :  t
  -> seat:Seat.t
  -> plan:activation_plan
  -> payment:payment_option list
  -> (unit, string) Result.t

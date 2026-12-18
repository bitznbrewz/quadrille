open! Core
open Quadrille_protocol
open Cr_engine_state

(** Copy one spell as a single event, including replacements and target choices. *)
val start : t -> controller:Seat.t -> storm:bool -> stack_item -> int -> int

val resume : t -> Stack_frame.copying -> Action.Target.t option -> unit

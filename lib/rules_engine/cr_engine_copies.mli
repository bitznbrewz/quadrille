open! Core
open Quadrille_protocol
open Cr_engine_state

(** Copy one spell as a single event, including replacements and target choices. *)
val start : t -> controller:Seat.t -> storm:bool -> stack_item -> int -> int

val copy_controlled_stack : t -> controller:Seat.t -> int -> unit
val copy_group : t -> [ `Order | `Copy ] -> stack_item list -> int -> unit

val describe : t -> viewer:Seat.t option -> Action.Target.t -> string
val choose_new_targets : t -> controller:Seat.t -> stack_item -> unit
val resume : t -> Stack_frame.copying -> Action.Target.t option -> unit

(** CR 707.12. Announce copies of exiled cards through the normal casting path. *)
val cast_options
  :  t
  -> controller:Seat.t
  -> cost:Cr_types.Cr_mana_cost.t
  -> copy:bool
  -> matches:(Cr_types.Cr_object.t -> Cr_types.Evaluated_characteristics.t -> bool)
  -> Cr_types.Cr_object.t
  -> (string * Dsl.Cast_plan.t) list

val offer_copies : t -> Seat.t -> ability_source list -> unit

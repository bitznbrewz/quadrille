(** Convert rules-engine [Quadrille_protocol.Event.t] entries into hidden-information-safe
    [Quadrille_table.Log_entry.t] records for the tabletop event log. *)

open! Core
open Quadrille_table

(** Convert a single rules-engine event into a hidden-info-safe [Log_entry.t].
    Returns [None] for noisy internal events ([Auto_pass_compressed], [Decision_recorded])
    and empty combat/blocker declarations. *)
val event_to_log_entry
  :  id:int
  -> seat_names:(Quadrille_protocol.Seat.t -> string)
  -> object_name:(Quadrille_protocol.Ids.Card_instance_id.t -> string option)
  -> Quadrille_protocol.Event.t
  -> Log_entry.t option

(** Same as [event_to_log_entry], with an optional resolver for targeted stack items. *)
val event_to_log_entry_with_stack
  :  id:int
  -> seat_names:(Quadrille_protocol.Seat.t -> string)
  -> object_name:(Quadrille_protocol.Ids.Card_instance_id.t -> string option)
  -> stack_name:(Quadrille_protocol.Ids.Stack_item_id.t -> string option)
  -> Quadrille_protocol.Event.t
  -> Log_entry.t option

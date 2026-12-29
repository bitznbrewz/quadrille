(** Bounded WebSocket and local-seat delivery, rules readiness and state projection, and
    per-viewer room/bot state broadcasting. *)

open! Core
open Async
open Quadrille_table

val send_msg_bounded : string Pipe.Writer.t -> Protocol.Server_msg.t -> bool

val send_local_bounded
  :  Room_types.Local_update.t Pipe.Writer.t
  -> Room_types.Local_update.t
  -> bool

val compute_deck_coverage
  :  Room_types.manager_state
  -> Card_ref.t list
  -> Protocol.Deck_coverage_summary.t

val seat_deck_cards
  :  Room_types.room
  -> Seat.t
  -> (Card_ref.t list * Card_ref.t list) option

val compute_seats_readiness
  :  Room_types.manager_state
  -> Room_types.room
  -> Protocol.Rules_seat_readiness.t list

val effective_recovery_notice
  :  Room_types.room
  -> Protocol.Room_recovery_notice.t option

val project_room_rules_state
  :  Room_types.manager_state
  -> Room_types.room
  -> viewer:Viewer.t
  -> Protocol.Rules_state_view.t

val send_rules_state_to_client
  :  Room_types.manager_state
  -> Room_types.room
  -> Room_types.client_conn
  -> bool

val broadcast_rules_state : Room_types.manager_state -> Room_types.room -> unit

val send_view_to_client
  :  Room_types.room
  -> Room_types.client_conn
  -> new_logs:Log_entry.t list
  -> new_events:Table_event.t list
  -> ack_seq:int option
  -> bool

val broadcast_room
  :  ?ack_by_conn:int Int.Map.t
  -> ?applied_command:Command.t
  -> Room_types.room
  -> new_logs:Log_entry.t list
  -> new_events:Table_event.t list
  -> ack_for_conn:(int * int) option
  -> unit

val bots_msg : Room_types.manager_state -> Room_types.room -> Protocol.Server_msg.t
val broadcast_bots : Room_types.manager_state -> Room_types.room -> unit

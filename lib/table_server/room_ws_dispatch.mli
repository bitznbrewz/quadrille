(** WebSocket client connection lifecycle, inbound message decoding/size checks, and
    dispatch across manual, deck-import, bot-management, and rules-mode handlers. *)

open! Core
open Async
open Quadrille_table

module Callbacks : sig
  type t =
    { with_or_create_room :
        'a.
        room_code:string
        -> max_seats:int option
        -> f:(Room_types.room -> 'a Or_error.t)
        -> 'a Deferred.Or_error.t
    ; join_room :
        room:Room_types.room
        -> conn_id:int
        -> writer:string Pipe.Writer.t
        -> name:string
        -> token:string option
        -> as_spectator:bool option
        -> Room_types.client_conn
    ; apply_room_command_core :
        room:Room_types.room
        -> actor:Seat.t
        -> ack_for_conn:(int * int) option
        -> Command.t
        -> unit Or_error.t
    ; attach_local_seat_in_room :
        room:Room_types.room
        -> name:string
        -> is_bot:bool
        -> Room_types.Local_seat.t Or_error.t
    }
end

val handle_connection
  :  Room_types.manager_state
  -> callbacks:Callbacks.t
  -> reader:string Pipe.Reader.t
  -> writer:string Pipe.Writer.t
  -> unit Deferred.t

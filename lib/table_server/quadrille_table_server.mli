(** Quadrille Table Async HTTP + WebSocket server. *)

open! Core
open Async

module Protocol = Protocol
module Scryfall = Scryfall
module Room = Room

type t

(** Validate the WebSocket [Origin] header against localhost/127.0.0.1, same-host,
    and explicitly configured [allowed_origins]. Absent [Origin] (non-browser clients)
    is permitted. *)
val check_origin : allowed_origins:string list -> Cohttp.Header.t -> unit Or_error.t

val start
  :  ?host:string (** Default: ["127.0.0.1"] *)
  -> port:int
  -> static_dir:string
  -> data_dir:string
  -> ?allowed_origins:string list
  -> ?max_rooms:int
  -> ?snapshot_interval:int
  -> ?scryfall_resolver:Scryfall.resolver
  -> unit
  -> t Deferred.t

val listening_port : t -> int
val listening_address : t -> Socket.Address.Inet.t
val room_manager : t -> Room.Manager.t
val close : t -> unit Deferred.t
val close_finished : t -> unit Deferred.t

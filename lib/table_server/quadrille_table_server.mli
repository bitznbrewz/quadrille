(** Quadrille Table Async HTTP + WebSocket server. *)

open! Core
open Async

module Protocol = Protocol
module Scryfall = Scryfall
module Room = Room

type t

val start
  :  port:int
  -> static_dir:string
  -> data_dir:string
  -> ?scryfall_resolver:Scryfall.resolver
  -> unit
  -> t Deferred.t

val listening_port : t -> int
val close : t -> unit Deferred.t
val close_finished : t -> unit Deferred.t

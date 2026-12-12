open! Core
open Async

type t

val start
  :  port:int
  -> static_dir:string
  -> data_dir:string
  -> t Deferred.t

val listening_port : t -> int
val close : t -> unit Deferred.t
val close_finished : t -> unit Deferred.t

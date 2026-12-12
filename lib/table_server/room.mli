(** Room management, seat token authentication, per-viewer WebSocket broadcasting,
    and disk persistence for Quadrille Table. *)

open! Core
open Async

module Manager : sig
  type t

  val create : data_dir:string -> scryfall:Scryfall.t -> t

  (** Handle a single WebSocket client lifecycle until disconnect. *)
  val handle_connection
    :  t
    -> reader:string Pipe.Reader.t
    -> writer:string Pipe.Writer.t
    -> unit Deferred.t
end

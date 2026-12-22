(** Optional access control for an invitation-only game behind an HTTPS tunnel.
    Independent of room seat tokens and owner-only refinement. *)
open! Core

open Async

type t

val load : allowed_origins:string list -> string -> t Or_error.t

(** Check every route before dispatch, including WebSocket handshakes. *)
val check
  :  t
  -> Cohttp.Request.t
  -> [ `Allow | `Respond of (Cohttp.Response.t * Cohttp_async.Body.t) Deferred.t ]

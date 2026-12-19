(** Shared transport for OpenAI-compatible model endpoints. *)
open! Core

val validate_host : string -> string Or_error.t

(** Select HTTPS for every keyed request and every non-loopback host. The resulting URI
    never contains credentials. *)
val endpoint
  :  host:string
  -> port:int
  -> path:string
  -> api_key:string option
  -> (Uri.t, string) Result.t

(** Verify the TLS trust chain and peer identity. Never follow redirects. *)
val post_json
  :  host:string
  -> port:int
  -> path:string
  -> ?api_key:string
  -> timeout:Time_ns.Span.t
  -> body_json:Yojson.Safe.t
  -> unit
  -> (Yojson.Safe.t, string) Result.t Async.Deferred.t

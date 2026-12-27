(** Shared transport for OpenAI-compatible model endpoints and signed webhooks. *)
open! Core

val validate_host : string -> string Or_error.t

(** True only for literal private/LAN IP addresses (RFC 1918, Tailscale/CGNAT
    100.64.0.0/10, IPv4 loopback 127.0.0.0/8, and [::1]). Excludes link-local
    169.254.0.0/16, public IPs, and all DNS hostnames. *)
val is_private_lan_ip : string -> bool

(** Select HTTPS for every keyed request and every non-loopback host. The
    resulting URI never contains credentials. *)
val endpoint
  :  host:string
  -> port:int
  -> path:string
  -> api_key:string option
  -> (Uri.t, string) Result.t

(** Like [endpoint], except when [allow_lan_http] is explicitly [true] (server
    CLI opt-in only), literal private LAN IPs may use HTTP even with an
    [api_key]. Public IPs, link-local 169.254/16, and DNS hostnames still
    require verified HTTPS. *)
val endpoint_for_transport
  :  allow_lan_http:bool
  -> host:string
  -> port:int
  -> path:string
  -> api_key:string option
  -> (Uri.t, string) Result.t

(** Verify the TLS trust chain and peer identity when using HTTPS. Never follow
    redirects. *)
val post_json
  :  host:string
  -> port:int
  -> path:string
  -> ?api_key:string
  -> ?allow_lan_http:bool
  -> timeout:Time_ns.Span.t
  -> body_json:Yojson.Safe.t
  -> unit
  -> (Yojson.Safe.t, string) Result.t Async.Deferred.t

(** Send a pre-serialized JSON body to an explicit HTTPS webhook URI (or pinned
    loopback HTTP only when [allow_loopback_http] is explicitly [true] in tests)
    with verified TLS, no redirects, cancellable end-to-end deadlines, and
    bounded response-body reading. Returns [(http_status, response_body)]. *)
val post_webhook_json
  :  ?allow_loopback_http:bool
  -> ?max_response_bytes:int
  -> uri:Uri.t
  -> ?extra_headers:(string * string) list
  -> timeout:Time_ns.Span.t
  -> body_string:string
  -> unit
  -> (int * string, string) Result.t Async.Deferred.t

(** Perform an HTTPS GET or POST request with verified TLS (including explicit
    certificate hostname verification), no redirects, cancellable end-to-end
    deadlines covering connect/headers/body, and a bounded response size. *)
val request_https
  :  meth:[ `GET | `POST ]
  -> uri:Uri.t
  -> ?headers:(string * string) list
  -> ?body_string:string
  -> ?max_response_bytes:int
  -> timeout:Time_ns.Span.t
  -> unit
  -> (int * string, string) Result.t Async.Deferred.t

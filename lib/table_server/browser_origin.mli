(** Browser defense for both the HTTP API and game WebSocket. Missing Origin is allowed
    for non-browser clients and never authenticates a request. *)
val check : allowed_origins:string list -> Cohttp.Header.t -> unit Core.Or_error.t

open! Core

module Endpoint_config : sig
  type t =
    { host : string
    ; port : int
    ; path : string
    ; model : string
    ; api_key : string option
    ; reasoning_effort : string option
    ; thinking_token_budget : int option
    ; use_json_object : bool
    ; temperature : float
    ; talk_temperature : float
    ; max_tokens : int
    }
  [@@deriving sexp]

  (** Preset targeting native Windows 11 [llama-server.exe] (port 8080, strict json_schema). *)
  val rtx_spark_default : host:string -> ?port:int -> ?model:string -> unit -> t

  (** Preset targeting NVIDIA Flare v0.7.3 on Sparky ([192.168.1.179:8000],
      model [inkling-2-mini], [json_object] mode + explicit [thinking_token_budget]). *)
  val sparky_flare_default
    :  ?host:string
    -> ?port:int
    -> ?model:string
    -> ?thinking_token_budget:int
    -> ?max_tokens:int
    -> unit
    -> t
end

module Telemetry : sig
  type t

  val create : unit -> t
  val summary_string : t -> string
  val calls : t -> int
  val fallbacks : t -> int
end

(** Salvage ["speak"] and ["text"] from a partially truncated JSON talk response
    (exposed for unit/expect testing). *)
val salvage_talk_json : string -> (bool * string * string option) option

(** Creates an OpenAI-compatible HTTP LLM seat agent with:
    - Tier-1 / Tier-2 endpoint routing (defaults Tier-2 to Tier-1 if unset)
    - Flare [json_object] or llama.cpp full [json_schema] mode
    - Per-seat [Social_ledger], anti-echo talk prompts, and partial JSON salvage
    - Honest per-decision [Decision_meta.t] telemetry & error histogram *)
val create
  :  ?name:string
  -> persona:Heuristic_agent.Persona.t
  -> tier_1:Endpoint_config.t
  -> ?tier_2:Endpoint_config.t
  -> ?http_timeout:Time_ns.Span.t
  -> ?telemetry:Telemetry.t
  -> unit
  -> Seat_agent.t

open! Core
open Quadrille_protocol

(** Remote endpoints and requests with [api_key] always use verified HTTPS.
    Only keyless loopback model servers use HTTP. Supply a bare [host].
    Serialized configurations omit the API key. Supply it again at runtime. *)
module Endpoint_config : sig
  type t =
    { host : string
    ; port : int
    ; path : string
    ; model : string
    ; api_key : string option [@default None] [@sexp_drop_if fun _ -> true]
    ; reasoning_effort : string option
    ; thinking_token_budget : int option
    ; use_json_object : bool
    ; temperature : float
    ; talk_temperature : float
    ; max_tokens : int
    }
  [@@deriving sexp]

  (** Preset targeting native Windows 11 [llama-server.exe] (port 8080, strict json_schema). *)
  val rtx_spark_default : host:string -> ?port:int -> ?model:string -> ?api_key:string -> unit -> t

  (** Preset targeting NVIDIA Flare v0.7.3 on Sparky ([127.0.0.1:8000],
      model [inkling-2-mini], strict [json_schema] mode by default + explicit
      [thinking_token_budget]; pass [~use_json_object:true] to fall back to
      unconstrained [json_object] mode). *)
  val sparky_flare_default
    :  ?host:string
    -> ?port:int
    -> ?model:string
    -> ?api_key:string
    -> ?thinking_token_budget:int
    -> ?max_tokens:int
    -> ?use_json_object:bool
    -> unit
    -> t
end

module Telemetry : sig
  type t

  val create : unit -> t
  val summary_string : t -> string
  val calls : t -> int
  val ok_calls : t -> int
  val fallbacks : t -> int
  val salvaged : t -> int
  val prompt_tokens : t -> int
  val cached_prompt_tokens : t -> int
end

(** Salvage ["speak"] and ["text"] from a partially truncated JSON talk response
    (exposed for unit/expect testing). *)
val salvage_talk_json : string -> (bool * string * string option) option

(** Parse optional main-phase follow-up turn-plan steps from structured JSON
    (exposed for unit/expect testing). *)
val parse_turn_plan_json : Yojson.Safe.t -> Action.Turn_plan_step.t list

(** Creates an OpenAI-compatible LLM seat agent with:
    - Tier-1 / Tier-2 endpoint routing (defaults Tier-2 to Tier-1 if unset)
    - Flare / llama.cpp strict [json_schema] or optional [json_object] mode
    - Main-phase turn-plan batching, sequential offer->reply bargaining
    - Transactional per-seat delta glossary/log prompts in a 12-turn KV-cached priority thread
    - Live per-seat [Social_ledger] updated from authoritative runner verdicts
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

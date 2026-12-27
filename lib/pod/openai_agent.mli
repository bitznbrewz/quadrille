open! Core

(** Remote endpoints and requests with [api_key] always use verified HTTPS unless
    [allow_lan_http] is explicitly enabled for a literal private LAN IP. Supply a
    bare [host]. Serialized configurations omit the API key. Supply it again at
    runtime. *)
module Endpoint_config : sig
  type t =
    { host : string
    ; port : int
    ; path : string
    ; model : string
    ; api_key : string option [@default None] [@sexp_drop_if fun _ -> true]
    ; allow_lan_http : bool [@default false] [@sexp_drop_default.equal]
    ; reasoning_effort : string option
    ; thinking_token_budget : int option
    ; use_json_object : bool
    ; temperature : float
    ; talk_temperature : float
    ; max_tokens : int
    }
  [@@deriving sexp]

  val default_model : string
  val default_port : int

  (** Preset targeting native Windows 11 [llama-server.exe] (port 8080, strict json_schema). *)
  val rtx_spark_default
    :  host:string
    -> ?port:int
    -> ?model:string
    -> ?api_key:string
    -> ?allow_lan_http:bool
    -> unit
    -> t

  (** Default OpenAI-compatible preset targeting TensorFold ([NemoChonk-Nano-95B-A7B-Preview],
      port 18655, [reasoning_effort = Some "none"] unless overridden or
      [thinking_token_budget] is passed). *)
  val sparky_flare_default
    :  ?host:string
    -> ?port:int
    -> ?model:string
    -> ?api_key:string
    -> ?allow_lan_http:bool
    -> ?reasoning_effort:string
    -> ?thinking_token_budget:int
    -> ?max_tokens:int
    -> ?use_json_object:bool
    -> unit
    -> t

  (** Shared Tier-1 / Tier-2 endpoint pair constructor ensuring consistent TensorFold
      defaults ([none]/384 for Tier-1 routine plays, [low]/768 for Tier-2 strategic &
      table-talk plays) and mutually exclusive legacy [thinking_t1]/[thinking_t2]
      overrides across [pod sim], [pod agent], [Evaluator], and [External_pilot]. *)
  val sparky_flare_tier_pair
    :  ?host:string
    -> ?port:int
    -> ?model:string
    -> ?api_key:string
    -> ?allow_lan_http:bool
    -> ?thinking_t1:int
    -> ?thinking_t2:int
    -> ?use_json_object:bool
    -> unit
    -> t * t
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
end

(** Salvage ["speak"] and ["text"] from a partially truncated JSON talk response
    (exposed for unit/expect testing). *)
val salvage_talk_json : string -> (bool * string * string option) option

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

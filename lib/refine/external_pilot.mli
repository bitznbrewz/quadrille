(** External agent pilot bridge allowing T3 Code subagents, Antigravity [agy]
    threads, or custom NDJSON subprocesses to pilot Seat 0 against Sparky Flare
    ([inkling-2-mini]) or heuristic opponents in Fourtop pods and Stage 3 runs. *)

open! Core
open Async
module Bracket = Quadrille_core.Bracket
module Catalog = Quadrille_core.Catalog
module Decklist = Quadrille_core.Decklist
module Match_runner = Quadrille_pod.Match_runner
module Seat_agent = Quadrille_pod.Seat_agent
module P_action = Quadrille_protocol.Action

(** Decode a simplified or raw-protocol JSON decision reply against [prompt].
    Supported shapes:
    - [{"choice_index": 2}] (for [Priority])
    - [{"pass": true}] (for [Priority])
    - [{"attackers": [{"attacker": 12, "defender": "Seat_1"}]}]
    - [{"blockers": [{"blocker": 14, "attacker": 12}]}]
    - [{"option_indices": [0]}]
    - [{"action": <Action.t yojson>}] *)
val parse_decision_json
  :  prompt:P_action.Prompt_kind.t
  -> Yojson.Safe.t
  -> (P_action.t, string) Result.t

(** Decode an NDJSON talk reply ([{"speak": false}] or
    [{"speak": true, "text": "...", "private_plan": "..."}]). *)
val parse_talk_json : Yojson.Safe.t -> Seat_agent.Speak_result.t

(** Create a [Seat_agent.t] backed by a line-delimited JSON (NDJSON) subprocess
    started via [prog] + [args]. Each turn/talk prompt is written as one JSON line
    to the subprocess stdin and one JSON reply line is read from stdout. The
    subprocess is closed and reaped on [on_game_over]. *)
val create_subprocess_agent
  :  prog:string
  -> args:string list
  -> ?name:string
  -> ?timeout:Time_ns.Span.t
  -> unit
  -> Seat_agent.t

(** Run a single hybrid Stage 3 game where Seat 0 is piloted by an external
    remote agent connecting over NDJSON TCP ([json_port]) or [Async_rpc]
    ([rpc_port]), while Seats 1–3 are piloted by Sparky Flare ([inkling-2-mini])
    when [spark_host] is provided (or heuristic bots otherwise). *)
val run_hybrid_remote_stage_3
  :  catalog:Catalog.t
  -> target_bracket:Bracket.Tier.t
  -> engine:Match_runner.Engine_kind.t
  -> ?rpc_port:int
  -> ?json_port:int
  -> ?seed:int
  -> ?max_turns:int
  -> ?decision_timeout:Time_ns.Span.t
  -> ?spark_host:string
  -> ?spark_port:int
  -> ?model:string
  -> ?thinking_t1:int
  -> ?thinking_t2:int
  -> ?use_json_object:bool
  -> ?benchmark_pod_path:string
  -> ?on_listening:(rpc_port:int -> json_port:int -> unit)
  -> Decklist.t
  -> Types.Stage_3_report.t Deferred.Or_error.t

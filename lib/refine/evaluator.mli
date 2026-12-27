(** Staged evaluation engine for Quadrille deck refinement:
    - Stage 0: Static Commander Bracket audit, catalog coverage, Cr_card_dsl coverage
    - Stage 1: Solitaire Monte Carlo goldfish simulation + CRN swap comparison
    - Stage 2: Fourtop 4-player heuristic pod simulation (with Wilson 95% CI)
    - Stage 3: Fourtop 4-player LLM pod simulation (Sparky Flare / hybrid seat pilots) *)

open! Core
open Async
module Bracket = Quadrille_core.Bracket
module Catalog = Quadrille_core.Catalog
module Decklist = Quadrille_core.Decklist
module Match_runner = Quadrille_pod.Match_runner

(** Wilson score 95% confidence interval [(low, high)] for [wins] out of [games]. *)
val wilson_ci95 : wins:int -> games:int -> float * float

(** Shared status and diagnostics for local and hybrid Stage 3 pilots.
    Simultaneous elimination is reported independently of warning status. *)
val pilot_diagnostics
  :  matches:Match_runner.Match_result.t list
  -> failed_games:int
  -> max_turns:int
  -> dead_cards:Types.Card_play_telemetry.t list
  -> Types.Stage_status.t * string list

(** Extract per-card draw/play/stranded telemetry for [candidate_deck_name] across
    a batch of completed Fourtop matches (returns [(dead_cards, key_cards)]). *)
val extract_card_telemetry
  :  candidate_deck_name:string
  -> Match_runner.Match_result.t list
  -> Types.Card_play_telemetry.t list * Types.Card_play_telemetry.t list

(** Load a 4-deck benchmark pod from [benchmark_pod_path] (defaulting to
    [data/playgroup_pod.json] when present, else [Sample_decks.default_pod]). *)
val load_benchmark_pod
  :  ?benchmark_pod_path:string
  -> unit
  -> (string * (Quadrille_protocol.Seat.t * Quadrille_rules.Deck.t) list, string) Result.t

(** Stage 0: instant static legality, Commander Bracket floor/estimate,
    goldfish catalog coverage, and [Cr_card_dsl] rules coverage. *)
val run_stage_0
  :  catalog:Catalog.t
  -> target_bracket:Bracket.Tier.t
  -> ?extra_defs:Quadrille_rules.Cr_card_dsl.Card_def.t String.Map.t
  -> Decklist.t
  -> Types.Stage_0_report.t

(** Stage 1: multi-domain Monte Carlo goldfish simulation + velocity-adjusted
    Commander Bracket check. *)
val run_stage_1
  :  catalog:Catalog.t
  -> target_bracket:Bracket.Tier.t
  -> ?num_games:int
  -> ?turn_limit:int
  -> ?base_seed:int
  -> ?domains:int
  -> ?strategy:(module Quadrille_goldfish.Strategy.STRATEGY)
  -> Decklist.t
  -> Types.Stage_1_report.t Or_error.t

(** Common Random Numbers (identical seeds) A/B comparison of a single candidate
    deck edit on Bracket score + goldfish consistency/velocity metrics. *)
val compare_swap_goldfish
  :  catalog:Catalog.t
  -> ?num_games:int
  -> ?turn_limit:int
  -> ?base_seed:int
  -> before:Decklist.t
  -> after:Decklist.t
  -> unit
  -> Types.Swap_delta.t Or_error.t

(** Named approximations for the entire simulated pod, including opponents. *)
val pod_fallback_diagnostics
  :  ?extra_defs:Quadrille_rules.Cr_card_dsl.Card_def.t String.Map.t
  -> (Quadrille_protocol.Seat.t * Quadrille_rules.Deck.t) list
  -> string list

(** Stage 2: Fourtop 4-player heuristic bot simulation with seat rotation and
    Wilson 95% confidence interval on candidate win rate. *)
val run_stage_2
  :  catalog:Catalog.t
  -> target_bracket:Bracket.Tier.t
  -> engine:Match_runner.Engine_kind.t
  -> ?extra_defs:Quadrille_rules.Cr_card_dsl.Card_def.t String.Map.t
  -> ?benchmark_pod_path:string
  -> ?verify_replays:bool
  -> ?num_games:int
  -> ?max_turns:int
  -> ?base_seed:int
  -> ?concurrency:int
  -> ?enable_talk:bool
  -> Decklist.t
  -> Types.Stage_2_report.t Deferred.Or_error.t

(** Stage 3: Fourtop 4-player LLM pod simulation across the 4 distinct play
    personas (Politician, Aggro_police, Stack_watcher, Ramp_value), collecting
    political deal metrics, dead/key card telemetry, and transcript highlights.

    When [spark_host] is [None] and [make_seat_0_agent] is [None], falls back to
    heuristic pilots (tagged [pilot_mode = "heuristic-dry-run"]) for offline tests. *)
val run_stage_3
  :  catalog:Catalog.t
  -> target_bracket:Bracket.Tier.t
  -> engine:Match_runner.Engine_kind.t
  -> ?extra_defs:Quadrille_rules.Cr_card_dsl.Card_def.t String.Map.t
  -> ?spark_host:string
  -> ?spark_port:int
  -> ?model:string
  -> ?api_key:string
  -> ?allow_lan_http:bool
  -> ?thinking_t1:int
  -> ?thinking_t2:int
  -> ?use_json_object:bool
  -> ?pilot_mode:string
  -> ?make_seat_0_agent:(unit -> Quadrille_pod.Seat_agent.t)
  -> ?benchmark_pod_path:string
  -> ?verify_replays:bool
  -> ?num_games:int
  -> ?max_turns:int
  -> ?decision_timeout:Time_ns.Span.t
  -> ?base_seed:int
  -> ?concurrency:int
  -> Decklist.t
  -> Types.Stage_3_report.t Deferred.Or_error.t

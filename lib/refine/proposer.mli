(** Grounded Commander deck swap proposal engine (programmatic catalog-backed
    proposer + optional Sparky Flare LLM critic + validated manual/agent swaps). *)

open! Core
open Async
module Bracket = Quadrille_core.Bracket
module Catalog = Quadrille_core.Catalog
module Decklist = Quadrille_core.Decklist

(** Generate deterministic, legality-checked 1-for-1 swap proposals backed by
    [catalog] and optionally scored with Common-Random-Numbers goldfish deltas. *)
val propose_programmatic
  :  catalog:Catalog.t
  -> target_bracket:Bracket.Tier.t
  -> locked_cards:string list
  -> ?stage_0:Types.Stage_0_report.t
  -> ?stage_1:Types.Stage_1_report.t
  -> ?stage_2:Types.Stage_2_report.t
  -> ?stage_3:Types.Stage_3_report.t
  -> ?max_swaps:int
  -> ?evaluate_deltas:bool
  -> ?delta_games:int
  -> ?base_seed:int
  -> Decklist.t
  -> Types.Swap_proposal.t list

(** Validate and CRN-evaluate a single swap proposed by a human or external
    coding agent (e.g. T3 Code / [agy]). *)
val build_validated_proposal
  :  catalog:Catalog.t
  -> target_bracket:Bracket.Tier.t
  -> locked_cards:string list
  -> decklist:Decklist.t
  -> id:string
  -> cut:string
  -> add:string
  -> ?category:string
  -> reason:string
  -> source:string
  -> ?evaluate_delta:bool
  -> ?delta_games:int
  -> ?base_seed:int
  -> unit
  -> (Types.Swap_proposal.t, string) Result.t

(** Uses verified HTTPS for remote hosts or when [api_key] is supplied unless
    [allow_lan_http] is enabled for a literal private LAN IP.
    Ask an OpenAI-compatible LLM endpoint (defaulting to TensorFold
    [NemoChonk-Nano-95B-A7B-Preview]) to review the current stage telemetry and
    suggest swaps grounded in legal shortlisted catalog candidates. Every
    returned swap is validated against [Deck_patch.validate_swap] before being
    returned. *)
val critique_with_llm
  :  catalog:Catalog.t
  -> target_bracket:Bracket.Tier.t
  -> locked_cards:string list
  -> host:string
  -> ?port:int
  -> ?model:string
  -> ?api_key:string
  -> ?allow_lan_http:bool
  -> ?thinking_token_budget:int
  -> ?timeout:Time_ns.Span.t
  -> ?stage_0:Types.Stage_0_report.t
  -> ?stage_1:Types.Stage_1_report.t
  -> ?stage_2:Types.Stage_2_report.t
  -> ?stage_3:Types.Stage_3_report.t
  -> ?max_swaps:int
  -> ?evaluate_deltas:bool
  -> ?delta_games:int
  -> ?base_seed:int
  -> Decklist.t
  -> (string * Types.Swap_proposal.t list, string) Result.t Deferred.t

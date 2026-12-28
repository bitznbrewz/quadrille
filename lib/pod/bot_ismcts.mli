open! Core
open Quadrille_protocol
open Quadrille_rules

(** Phase 3: Truncated [Max^n] Single-Observer Information-Set MCTS (SO-ISMCTS) directly
    on [Cr_engine].

    Key architectural properties:
    - **Hidden-information firewall:** Every iteration samples a fresh detached
      determinization via [Bot_determinizer.determinize] (which scrubs all unrevealed
      opponent zones, face-down permanents, foretell permissions, and attraction decks and
      canonically reshuffles hidden libraries from [seed]). Two engine states with
      identical authorized observations ([Cr_engine.project_for_seat engine observer] and
      [Cr_engine.Inspect.public_seen_card_names engine ~observer]) yield bit-identical
      search trees and chosen actions.
    - **Legality & reservation integrity:** Root moves are pre-validated on a detached
      determinization (rejecting goad/tax violations before search), illegal internal
      edges are never credited during backpropagation, rollout fallbacks use
      [Cr_engine.fallback_action], and [Bot_planner] mana reservations
      ([Action.Mana_constraint.t]) are preserved.
    - **Availability-aware UCB1 ([Max^n]):** Each information-set tree edge tracks
      per-action visits [n_a], availability counts [n'_a], and a 4-seat win-probability
      vector sum ([float Seat.Map.t]). Each acting seat maximizes its own component.
    - **Zero double-counting:** Depth-limited rollouts execute
      [Heuristic_agent.decide_sync ~use_analytical_risk:false], and non-terminal leaves
      are evaluated strictly by the raw 4-seat [Bot_state_eval.win_probabilities] vector
      (exact 1.0 / 0.0 on terminal [Finished] states).
    - **Combat macro-actions & pact policy:** [Declare_attackers] branches over
      [Bot_combat.candidate_attack_plans] instead of exponential subsets, and
      [Bot_politics] pact penalties guard active table agreements while exempting
      game-winning plays.
    - **Strictly deterministic & cooperatively yieldable:** Zero ambient RNG or wall-clock
      checks; callers in Async servers can step [Session.t] in small deterministic batches
      and yield between iterations. *)

module Config : sig
  type t =
    { iterations : int
    ; max_tree_depth : int
    ; max_rollout_plies : int
    ; exploration_c : float
    ; max_root_actions : int
    ; max_internal_actions : int
    }
  [@@deriving sexp, compare, equal]

  val default : t

  (** Snappy real-time configuration tuned for Rules-mode VTT Tier-2 decisions. *)
  val vtt_default : t
end

module Search_result : sig
  type t =
    { action : Action.t
    ; used_search : bool
    ; iterations_run : int
    ; root_stats : (string * int * float) list
    }
  [@@deriving sexp, compare, equal]
end

(** Steppable deterministic SO-ISMCTS session so Async callers (e.g. [Rules_session]) can
    yield to the scheduler between deterministic iteration batches without blocking
    unrelated rooms or risking thread races. Produces bit-identical results to [search]. *)
module Session : sig
  type t

  (** Create a steppable search session for [observer]. If [observer_view] is supplied to
      avoid re-projecting [engine], it MUST be a fresh projection of the exact current
      state of [engine] for [observer] (same [game_id], [for_seat], [turn], [phase], and
      [active_seat], with no intervening mutations). *)
  val create
    :  ?config:Config.t
    -> ?observer_view:View.Seat_view.t
    -> engine:Cr_engine.t
    -> observer:Seat.t
    -> persona:Heuristic_agent.Persona.t
    -> ledger:Table_talk.Social_ledger.t
    -> prompt:Action.Prompt_kind.t
    -> unit
    -> t

  val is_done : t -> bool
  val step_batch : t -> max_iters:int -> unit
  val finish : t -> Search_result.t
end

(** Run Truncated [Max^n] SO-ISMCTS from [engine]'s current pending decision for
    [observer]. Falls back cleanly to Phase 1+2 [Heuristic_agent.decide_sync] when the
    decision is trivial (0–1 legal actions, forced plays, [Choose_options], or
    [Declare_blockers]). Does not mutate [engine]. *)
val search
  :  ?config:Config.t
  -> ?observer_view:View.Seat_view.t
  -> engine:Cr_engine.t
  -> observer:Seat.t
  -> persona:Heuristic_agent.Persona.t
  -> ledger:Table_talk.Social_ledger.t
  -> prompt:Action.Prompt_kind.t
  -> unit
  -> Search_result.t

module For_testing : sig
  val outcome_value_and_winner
    :  start_turn_id:int
    -> Cr_engine.t
    -> Event.Game_outcome.t
    -> float Seat.Map.t * Seat.t option
end

open! Core
open Quadrille_protocol

(** 2-ply combat solver with step-by-step MTG damage resolution:
    - Resolves First Strike / Double Strike damage and player elimination globally BEFORE
      normal-speed damage (and normal-speed lifelink).
    - Models Menace, Horsemanship, Unblockable, Trample (including excess damage over
      lethally marked indestructible blockers), Deathtouch, Lifelink, Indestructible, and
      owner-indexed 21-commander damage.
    - Optimal blocker assignment supporting survival-first chump-blocking,
      damage-absorbing gang-blocks (including against indestructible tramplers), and
      explicit [exact] search reporting.
    - Cached adversary-aware attacker solver with inclusion-minimal lethal search across
      1-, 2-, and 3-defender combinations, attack-tax feasibility accounting for
      non-vigilant mana-dork attackers, crack-back budgeting, and [candidate_attack_plans]
      macro generation for Phase 3 SO-ISMCTS. *)

module Config : sig
  type t =
    { aggression : float
    ; crackback_caution : float
    ; hold_mana_for_interaction : int
    ; blocker_node_budget : int
    ; lookahead_blocker_node_budget : int
    }
  [@@deriving sexp, compare, equal]

  val default : t
end

module Combat_outcome : sig
  type t =
    { defender_life_after : int
    ; defender_eliminated : bool
    ; eliminated_in_first_strike : bool
    ; damage_to_defender : int
    ; lifelink_to_attacker : int
    ; lifelink_to_defender : int
    ; attackers_killed_value : float
    ; blockers_killed_value : float
    ; commander_damage_by_attacker : (Ids.Card_instance_id.t * int) list
    }
  [@@deriving sexp, compare, equal]
end

module Blocker_solution : sig
  type t =
    { assignments : Action.Block_assignment.t list
    ; outcome : Combat_outcome.t
    ; exact : bool
    }
  [@@deriving sexp, compare, equal]
end

module Attack_plan : sig
  type t =
    { label : string
    ; assignments : Action.Attack_assignment.t list
    ; score : float
    ; wins_game : bool
    }
  [@@deriving sexp, compare, equal]
end

(** Compute the defender-optimal blocking assignment against [incoming_attackers] using
    [eligible_blockers], returning assignments, simulated step-by-step combat outcome, and
    whether the search was [exact]. *)
val solve_blockers_detailed
  :  ?node_budget:int
  -> View.Seat_view.t
  -> defender:Seat.t
  -> incoming_attackers:Ids.Card_instance_id.t list
  -> eligible_blockers:Ids.Card_instance_id.t list
  -> Blocker_solution.t

(** Convenience wrapper returning [(assignments, outcome)]. *)
val solve_blockers_with_outcome
  :  View.Seat_view.t
  -> defender:Seat.t
  -> incoming_attackers:Ids.Card_instance_id.t list
  -> eligible_blockers:Ids.Card_instance_id.t list
  -> Action.Block_assignment.t list * Combat_outcome.t

(** Compute the optimal [Action.Declare_blockers] assignments for [view.for_seat]. *)
val solve_blockers
  :  View.Seat_view.t
  -> incoming_attackers:Ids.Card_instance_id.t list
  -> eligible_blockers:Ids.Card_instance_id.t list
  -> Action.Block_assignment.t list

(** Generate ranked candidate macro attack plans (game-winning 1/2/3-seat minimal lethal
    splits, single-seat kills, leader pressure, value trades, vigilance-only safe pokes,
    and hold-all). Used directly by Phase 1 and as the combat macro-action space for Phase
    3 SO-ISMCTS. *)
val candidate_attack_plans
  :  ?config:Config.t
  -> ?max_exact_attackers:int
  -> ?total_blocker_budget:int
  -> View.Seat_view.t
  -> ledger:Table_talk.Social_ledger.t
  -> eligible_attackers:Ids.Card_instance_id.t list
  -> legal_defenders:Seat.t list
  -> Attack_plan.t list

(** Pick the highest-scoring attack declaration for [view.for_seat]. *)
val solve_attackers
  :  ?config:Config.t
  -> ?max_exact_attackers:int
  -> ?total_blocker_budget:int
  -> View.Seat_view.t
  -> ledger:Table_talk.Social_ledger.t
  -> eligible_attackers:Ids.Card_instance_id.t list
  -> legal_defenders:Seat.t list
  -> Action.Attack_assignment.t list

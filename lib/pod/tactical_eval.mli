open! Core
open Quadrille_protocol

(** Offline deterministic tactical & political evaluation harness for Commander seat
    agents. Constructs self-validated [Cr_engine] decision points (with
    [Cr_engine.invariant] enabled) paired with [Table_talk.Social_ledger.t] context—zero
    LLM or network calls. *)

module Category : sig
  type t =
    | Combo_interruption
    | Combat_and_lethal
    | Stack_and_removal
    | Political_pacts
    | Resource_and_tempo
  [@@deriving sexp, compare, equal, enumerate, yojson]

  include Comparable.S with type t := t

  val to_string : t -> string
  val of_string : string -> t option
  val display_name : t -> string
end

module Grade : sig
  type t =
    | Optimal
    | Acceptable
    | Suboptimal
    | Pact_violation
    | Illegal
  [@@deriving sexp, compare, equal, enumerate, yojson]

  val to_string : t -> string
  val is_legal : t -> bool
  val is_optimal : t -> bool
  val is_acceptable_or_better : t -> bool
end

module Scenario : sig
  type t

  val id : t -> string
  val title : t -> string
  val category : t -> Category.t
  val description : t -> string
  val acting_seat : t -> Seat.t
  val has_active_pact : t -> bool

  (** Build a fresh [Cr_engine.t] for [t], run [Cr_engine.invariant], verify the engine is
      paused at [Needs_decision] for [acting_seat], and verify that at least one legal
      [Optimal] action exists and applies cleanly. Returns the count of verified [Optimal]
      reference actions on success. *)
  val validate : t -> (int, string) Result.t
end

module Scenario_result : sig
  type t =
    { scenario_id : string
    ; title : string
    ; category : Category.t
    ; acting_seat : Seat.t
    ; has_active_pact : bool
    ; grade : Grade.t
    ; chosen_action : Action.t
    ; chosen_action_desc : string
    ; rationale : string
    }
  [@@deriving sexp, compare, equal, yojson]
end

module Category_summary : sig
  type t =
    { category : Category.t
    ; total : int
    ; legal_count : int
    ; optimal_count : int
    ; acceptable_or_better_count : int
    ; pact_violation_count : int
    ; legal_rate : float
    ; optimal_rate : float
    ; acceptable_or_better_rate : float
    }
  [@@deriving sexp, compare, equal, yojson]
end

module Report : sig
  type t =
    { evaluator_name : string
    ; total_scenarios : int
    ; legal_count : int
    ; optimal_count : int
    ; acceptable_or_better_count : int
    ; pact_scenario_count : int
    ; pact_violation_count : int
    ; legal_rate : float
    ; optimal_rate : float
    ; acceptable_or_better_rate : float
    ; pact_honoring_rate : float
    ; by_category : Category_summary.t list
    ; results : Scenario_result.t list
    }
  [@@deriving sexp, compare, equal, yojson]

  val to_summary_string : ?verbose:bool -> t -> string
  val to_json_string : ?pretty:bool -> t -> string
end

(** Curated registry of 20 deterministic Commander scenarios (4 per category), covering
    combo interruption, combat/lethal math, stack & removal discipline, political pacts &
    grudges, and resource/tempo fundamentals. *)
val default_scenarios : unit -> Scenario.t list

(** Evaluate an arbitrary synchronous decision callback over [scenarios] (optionally
    filtered by [categories]). Each scenario is constructed fresh with
    [Cr_engine.set_check_invariants engine true], and the returned action is validated
    through [Cr_engine.apply_action] before grading. *)
val evaluate
  :  ?evaluator_name:string
  -> ?categories:Category.t list
  -> scenarios:Scenario.t list
  -> decide:
       (View.Seat_view.t
        -> Action.Prompt_kind.t
        -> Table_talk.Social_ledger.t
        -> Action.t)
  -> unit
  -> Report.t

(** Evaluate the built-in deterministic [Heuristic_agent] (default persona: [Politician])
    over [scenarios] (default: [default_scenarios ()]). *)
val evaluate_heuristic
  :  ?persona:Heuristic_agent.Persona.t
  -> ?categories:Category.t list
  -> ?scenarios:Scenario.t list
  -> unit
  -> Report.t

(** Core domain types for Quadrille's multi-stage iterative Commander deck
    refinement and bracket-targeting pipeline. *)

open! Core
module Bracket = Quadrille_core.Bracket
module Catalog = Quadrille_core.Catalog
module Match_runner = Quadrille_pod.Match_runner

module Stage : sig
  type t =
    | Stage_0_static
    | Stage_1_goldfish
    | Stage_2_pod_heuristic
    | Stage_3_pod_llm
  [@@deriving sexp, compare, equal, enumerate, yojson]

  val to_int : t -> int
  val of_int_opt : int -> t option
  val to_string : t -> string
  val label : t -> string
end

module Stage_status : sig
  type t =
    | Not_run
    | Passed
    | Needs_refinement
    | Warning
  [@@deriving sexp, compare, equal, enumerate, yojson]

  val to_string : t -> string
end

module Dsl_coverage : sig
  type t =
    { total_cards : int
    ; unique_cards : int
    ; full_cards : int
    ; partial_cards : int
    ; fallback_cards : int
    ; unique_full : int
    ; unique_partial : int
    ; unique_fallback : int
    ; coverage_ratio : float
    ; fallback_names : string list
    }
  [@@deriving sexp, compare, equal, yojson]

  val of_report : Quadrille_rules.Cr_card_dsl.Coverage_report.t -> t
end

module Stage_0_report : sig
  type t =
    { target_bracket : Bracket.Tier.t
    ; bracket : Bracket.Report.t
    ; catalog_audit : Catalog.Audit_report.t
    ; dsl_coverage : Dsl_coverage.t
    ; legality_issues : string list
    ; status : Stage_status.t
    ; diagnostics : string list
    }
  [@@deriving sexp, yojson]
end

module Stage_1_report : sig
  type t =
    { num_games : int
    ; turn_limit : int
    ; base_seed : int
    ; strategy : string
    ; target_bracket : Bracket.Tier.t
    ; bracket_with_velocity : Bracket.Report.t
    ; keep_opening_seven_rate : float
    ; avg_mulligans : float
    ; turn_3_lands_mean : float option
    ; turn_5_lands_mean : float option
    ; turn_3_mana_mean : float option
    ; turn_5_mana_mean : float option
    ; turn_5_hand_size_mean : float option
    ; commander_cast_rate : float
    ; commander_cast_turn_mean : float option
    ; fastest_combo_turn_median : float option
    ; status : Stage_status.t
    ; diagnostics : string list
    }
  [@@deriving sexp, yojson]
end

module Stage_2_report : sig
  type t =
    { engine : Match_runner.Engine_kind.t
    ; benchmark_pod_label : string
    ; target_bracket : Bracket.Tier.t
    ; games_played : int
    ; decisive_games : int
    ; failed_games : int
    ; draws : int
    ; candidate_wins : int
    ; candidate_win_rate : float
    ; decisive_win_rate : float
    ; ci95_low : float
    ; ci95_high : float
    ; avg_turns : float
    ; wins_by_deck : (string * int) list
    ; dsl_coverage : Dsl_coverage.t
    ; status : Stage_status.t
    ; diagnostics : string list
    }
  [@@deriving sexp, yojson]
end

module Card_play_telemetry : sig
  type t =
    { card_name : string
    ; times_drawn : int
    ; times_cast : int
    ; times_stranded : int
    }
  [@@deriving sexp, compare, equal, yojson]
end

module Stage_3_report : sig
  type t =
    { engine : Match_runner.Engine_kind.t
    ; model : string
    ; pilot_mode : string
    ; benchmark_pod_label : string
    ; target_bracket : Bracket.Tier.t
    ; games_played : int
    ; failed_games : int
    ; draws : int
    ; candidate_wins : int
    ; candidate_win_rate : float
    ; avg_turns : float
    ; avg_utterances_per_game : float
    ; deals_agreed : int
    ; deals_honored : int
    ; deals_broken : int
    ; wins_by_deck : (string * int) list
    ; dead_cards : Card_play_telemetry.t list
    ; key_cards : Card_play_telemetry.t list
    ; llm_critique : string option
    ; sample_transcript_lines : string list
    ; status : Stage_status.t
    ; diagnostics : string list
    }
  [@@deriving sexp, yojson]
end

module Swap_delta : sig
  type t =
    { bracket_before : Bracket.Tier.t
    ; bracket_after : Bracket.Tier.t
    ; minimum_bracket_before : Bracket.Tier.t
    ; minimum_bracket_after : Bracket.Tier.t
    ; power_score_before : float
    ; power_score_after : float
    ; keep_rate_delta : float
    ; turn_3_mana_delta : float
    ; turn_5_mana_delta : float
    ; commander_turn_delta : float option
    ; avg_cmc_delta : float
    }
  [@@deriving sexp, yojson]
end

module Swap_proposal : sig
  type t =
    { id : string
    ; cut : string
    ; add : string
    ; category : string
    ; reason : string
    ; source : string
    ; delta : Swap_delta.t option
    ; approved : bool
    }
  [@@deriving sexp, yojson]
end

module Revision : sig
  type t =
    { version : int
    ; created_at_iso : string
    ; deck_name : string
    ; deck_text : string
    ; applied_swaps : Swap_proposal.t list
    ; note : string
    ; stage_0 : Stage_0_report.t option
    ; stage_1 : Stage_1_report.t option
    ; stage_2 : Stage_2_report.t option
    ; stage_3 : Stage_3_report.t option
    ; llm_critique : string option
    ; proposals : Swap_proposal.t list
    }
  [@@deriving sexp, yojson]
end

module Session : sig
  type t =
    { id : string
    ; deck_name : string
    ; target_bracket : Bracket.Tier.t
    ; locked_cards : string list
    ; benchmark_pod_path : string option
    ; engine : Match_runner.Engine_kind.t
    ; primer : string option
    ; card_metadata : (string * Quadrille_core.Card_metadata.t) list
    ; current_version : int
    ; revisions : Revision.t list
    }
  [@@deriving sexp, yojson]

  val current_revision : t -> Revision.t
  val format_summary : t -> string
end

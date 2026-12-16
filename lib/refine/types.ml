open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
module Bracket = Quadrille_core.Bracket
module Catalog = Quadrille_core.Catalog
module Match_runner = Quadrille_pod.Match_runner

module Stage = struct
  type t =
    | Stage_0_static
    | Stage_1_goldfish
    | Stage_2_pod_heuristic
    | Stage_3_pod_llm
  [@@deriving sexp, compare, equal, enumerate, yojson]

  let to_int = function
    | Stage_0_static -> 0
    | Stage_1_goldfish -> 1
    | Stage_2_pod_heuristic -> 2
    | Stage_3_pod_llm -> 3
  ;;

  let of_int_opt = function
    | 0 -> Some Stage_0_static
    | 1 -> Some Stage_1_goldfish
    | 2 -> Some Stage_2_pod_heuristic
    | 3 -> Some Stage_3_pod_llm
    | _ -> None
  ;;

  let to_string = function
    | Stage_0_static -> "stage_0"
    | Stage_1_goldfish -> "stage_1"
    | Stage_2_pod_heuristic -> "stage_2"
    | Stage_3_pod_llm -> "stage_3"
  ;;

  let label = function
    | Stage_0_static -> "Stage 0: Static & Bracket Audit"
    | Stage_1_goldfish -> "Stage 1: Solitaire Goldfish Monte Carlo"
    | Stage_2_pod_heuristic -> "Stage 2: Fourtop 4-Player Heuristic Pod"
    | Stage_3_pod_llm -> "Stage 3: Fourtop 4-Player LLM Pod"
  ;;
end

module Stage_status = struct
  type t =
    | Not_run
    | Passed
    | Needs_refinement
    | Warning
  [@@deriving sexp, compare, equal, enumerate, yojson]

  let to_string = function
    | Not_run -> "not_run"
    | Passed -> "passed"
    | Needs_refinement -> "needs_refinement"
    | Warning -> "warning"
  ;;
end

module Dsl_coverage = struct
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

  let of_report (r : Quadrille_rules.Cr_card_dsl.Coverage_report.t) : t =
    let coverage_ratio =
      if r.unique_cards = 0
      then 1.0
      else Float.of_int (r.unique_full + r.unique_partial) /. Float.of_int r.unique_cards
    in
    { total_cards = r.total_cards
    ; unique_cards = r.unique_cards
    ; full_cards = r.full_cards
    ; partial_cards = r.partial_cards
    ; fallback_cards = r.fallback_cards
    ; unique_full = r.unique_full
    ; unique_partial = r.unique_partial
    ; unique_fallback = r.unique_fallback
    ; coverage_ratio
    ; fallback_names = r.fallback_names
    }
  ;;
end

module Stage_0_report = struct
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

module Stage_1_report = struct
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

module Stage_2_report = struct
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

module Card_play_telemetry = struct
  type t =
    { card_name : string
    ; times_drawn : int
    ; times_cast : int
    ; times_stranded : int
    }
  [@@deriving sexp, compare, equal, yojson]
end

module Stage_3_report = struct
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

module Swap_delta = struct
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

module Swap_proposal = struct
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

module Revision = struct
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
    ; llm_critique : string option [@yojson.default None]
    ; proposals : Swap_proposal.t list
    }
  [@@deriving sexp, yojson]
end

module Session = struct
  type t =
    { id : string
    ; deck_name : string
    ; target_bracket : Bracket.Tier.t
    ; locked_cards : string list
    ; benchmark_pod_path : string option
    ; engine : Match_runner.Engine_kind.t
    ; primer : string option [@yojson.default None]
    ; card_metadata : (string * Quadrille_core.Card_metadata.t) list [@yojson.default []]
    ; current_version : int
    ; revisions : Revision.t list
    }
  [@@deriving sexp, yojson]

  let current_revision t =
    match List.find t.revisions ~f:(fun r -> r.version = t.current_version) with
    | Some r -> r
    | None -> List.last_exn t.revisions
  ;;

  let format_summary t =
    let rev = current_revision t in
    let buf = Buffer.create 512 in
    let add fmt = ksprintf (Buffer.add_string buf) fmt in
    let diagnostics lines =
      List.iter lines ~f:(fun line -> add "    - %s\n" line)
    in
    add
      "Refinement Session %s — %s (v%d)\n"
      t.id
      t.deck_name
      rev.version;
    add
      "Target: %s | Engine: %s | Locked cards: %d\n"
      (Bracket.Tier.label t.target_bracket)
      (Match_runner.Engine_kind.to_string t.engine)
      (List.length t.locked_cards);
    (match rev.stage_0 with
     | None -> add "  Stage 0 (Static/Bracket): not run\n"
     | Some s0 ->
       add
         "  Stage 0 (Static/Bracket): [%s] est=%s floor=%s score=%.1f | catalog=%.0f%% | CR-DSL=%d/%d full (%d fallback)\n"
         (Stage_status.to_string s0.status)
         (Bracket.Tier.short_label s0.bracket.estimated_bracket)
         (Bracket.Tier.short_label s0.bracket.minimum_bracket)
         s0.bracket.power_score
         (s0.catalog_audit.coverage_rate *. 100.0)
         s0.dsl_coverage.unique_full
         s0.dsl_coverage.unique_cards
         s0.dsl_coverage.unique_fallback;
       diagnostics s0.diagnostics);
    (match rev.stage_1 with
     | None -> add "  Stage 1 (Goldfish):       not run\n"
     | Some s1 ->
       add
         "  Stage 1 (Goldfish):       [%s] %d games | keep7=%.1f%% | T3 mana=%.2f | T5 mana=%.2f | cmdr=%.1f%% (T%s) | est=%s\n"
         (Stage_status.to_string s1.status)
         s1.num_games
         (s1.keep_opening_seven_rate *. 100.0)
         (Option.value s1.turn_3_mana_mean ~default:0.0)
         (Option.value s1.turn_5_mana_mean ~default:0.0)
         (s1.commander_cast_rate *. 100.0)
         (Option.value_map s1.commander_cast_turn_mean ~default:"?" ~f:(sprintf "%.2f"))
         (Bracket.Tier.short_label s1.bracket_with_velocity.estimated_bracket);
       diagnostics s1.diagnostics);
    (match rev.stage_2 with
     | None -> add "  Stage 2 (4p Heuristic):   not run\n"
     | Some s2 ->
       add
         "  Stage 2 (4p Heuristic):   [%s] %d games (%d decisive, %s) | win=%.1f%% (decisive %.1f%%, 95%% CI %.1f%%–%.1f%%) | draws=%d | avg_turns=%.1f\n"
         (Stage_status.to_string s2.status)
         s2.games_played
         s2.decisive_games
         s2.benchmark_pod_label
         (s2.candidate_win_rate *. 100.0)
         (s2.decisive_win_rate *. 100.0)
         (s2.ci95_low *. 100.0)
         (s2.ci95_high *. 100.0)
         s2.draws
         s2.avg_turns;
       diagnostics s2.diagnostics);
    (match rev.stage_3 with
     | None -> add "  Stage 3 (4p LLM Pod):     not run\n"
     | Some s3 ->
       add
         "  Stage 3 (4p LLM Pod):     [%s] %d games (%s, %s) | win=%.1f%% | turns=%.1f | talk=%.1f/g | deals=%d\n"
         (Stage_status.to_string s3.status)
         s3.games_played
         s3.model
         s3.pilot_mode
         (s3.candidate_win_rate *. 100.0)
         s3.avg_turns
         s3.avg_utterances_per_game
         s3.deals_agreed;
       diagnostics s3.diagnostics);
    if not (List.is_empty rev.proposals)
    then (
      add "  Pending Proposals (%d):\n" (List.length rev.proposals);
      List.iter rev.proposals ~f:(fun p ->
        let delta_str =
          match p.delta with
          | None -> ""
          | Some d ->
            sprintf
              " [est %s->%s, score %.1f->%.1f, keep %+.1f%%, T3m %+.2f]"
              (Bracket.Tier.short_label d.bracket_before)
              (Bracket.Tier.short_label d.bracket_after)
              d.power_score_before
              d.power_score_after
              (d.keep_rate_delta *. 100.0)
              d.turn_3_mana_delta
        in
        add
          "    [%s] -%s -> +%s (%s, %s)%s — %s\n"
          p.id
          p.cut
          p.add
          p.category
          p.source
          delta_str
          p.reason));
    Buffer.contents buf
  ;;
end

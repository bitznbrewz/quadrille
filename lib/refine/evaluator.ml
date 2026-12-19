open! Core
open Async
module Bracket = Quadrille_core.Bracket
module Catalog = Quadrille_core.Catalog
module Decklist = Quadrille_core.Decklist
module Gf = Quadrille_goldfish
module Match_runner = Quadrille_pod.Match_runner
module Heuristic_agent = Quadrille_pod.Heuristic_agent
module Openai_agent = Quadrille_pod.Openai_agent
module P_seat = Quadrille_protocol.Seat
module P_event = Quadrille_protocol.Event
module R_deck = Quadrille_rules.Deck
module R_dsl = Quadrille_rules.Cr_card_dsl

let default_playgroup_pod_path = "data/playgroup_pod.json"

let wilson_ci95 ~wins ~games =
  if games <= 0
  then 0.0, 0.0
  else (
    let clamped_wins = Int.clamp_exn wins ~min:0 ~max:games in
    let n = Float.of_int games in
    let p = Float.of_int clamped_wins /. n in
    let z = 1.959963984540054 in
    let z2 = z *. z in
    let denom = 1.0 +. (z2 /. n) in
    let center = (p +. (z2 /. (2.0 *. n))) /. denom in
    let half =
      z
      *. Float.sqrt (Float.max 0.0 (((p *. (1.0 -. p)) +. (z2 /. (4.0 *. n))) /. n))
      /. denom
    in
    ( Float.clamp_exn (center -. half) ~min:0.0 ~max:1.0
    , Float.clamp_exn (center +. half) ~min:0.0 ~max:1.0 ))
;;

let load_benchmark_pod ?benchmark_pod_path () =
  match benchmark_pod_path with
  | Some path ->
    (match R_deck.load_pod_json path with
     | Ok pod -> Ok (Filename.basename path, pod)
     | Error e -> Error e)
  | None ->
    if Stdlib.Sys.file_exists default_playgroup_pod_path
    then (
      match R_deck.load_pod_json default_playgroup_pod_path with
      | Ok pod -> Ok (Filename.basename default_playgroup_pod_path, pod)
      | Error _ -> Ok ("sample_default_pod", Quadrille_rules.Sample_decks.default_pod))
    else Ok ("sample_default_pod", Quadrille_rules.Sample_decks.default_pod)
;;

let rules_deck ~catalog dl =
  let allow_wishboard = Quadrille_rules.Deck_support.wishboard_enabled dl in
  R_deck.of_decklist ~allow_wishboard ~catalog dl
;;

let candidate_dsl_coverage
      ~catalog
      ?(extra_defs = String.Map.empty)
      (dl : Decklist.t)
  : Types.Dsl_coverage.t
  =
  match rules_deck ~catalog dl with
  | Error _ ->
    { total_cards = 0
    ; unique_cards = 0
    ; full_cards = 0
    ; partial_cards = 0
    ; fallback_cards = 0
    ; unique_full = 0
    ; unique_partial = 0
    ; unique_fallback = 0
    ; coverage_ratio = 0.0
    ; fallback_names = []
    }
  | Ok r_deck ->
    R_dsl.Coverage_report.compute ~extra_defs [ P_seat.Seat_0, r_deck ]
    |> Types.Dsl_coverage.of_report
;;

let validate_commander_deck_legality ~catalog (dl : Decklist.t) : string list =
  let issues = Queue.create () in
  if List.is_empty dl.commanders
  then Queue.enqueue issues "Decklist has no commander";
  if not (List.is_empty dl.attractions && List.is_empty dl.sideboard)
  then (
    match rules_deck ~catalog dl with
    | Error message -> Queue.enqueue issues message
    | Ok _ -> ());
  let total = Decklist.total_cards dl in
  if total <> 100
  then Queue.enqueue issues (sprintf "Deck has %d cards (expected 100 for Commander)" total);
  let counts = String.Table.create () in
  List.iter (dl.commanders @ dl.mainboard) ~f:(fun e ->
    if e.quantity > 0
    then (
      let k = Deck_patch.normalize_name e.name in
      Hashtbl.update counts k ~f:(function
        | None -> e.name, e.quantity
        | Some (orig, n) -> orig, n + e.quantity)));
  Hashtbl.to_alist counts
  |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
  |> List.iter ~f:(fun (_, (name, count)) ->
    if count > 1 && not (Deck_patch.is_basic_land_name name)
    then
      Queue.enqueue
        issues
        (sprintf "Non-basic card %S appears %d times (Commander is singleton)" name count));
  (match Deck_patch.commander_color_identity ~catalog dl with
   | None -> ()
   | Some allowed ->
     List.iter dl.mainboard ~f:(fun e ->
       if e.quantity > 0
       then (
         let cols =
           match Deck_patch.basic_land_color_identity e.name with
           | Some cs -> Some cs
           | None ->
             (match e.metadata with
              | Some m -> Some (Quadrille_core.Color_identity.to_list m.color_identity)
              | None ->
                Catalog.find catalog e.name |> Option.map ~f:Catalog.Entry.color_identity)
         in
         Option.iter cols ~f:(fun cs ->
           let offending = List.filter cs ~f:(fun c -> not (Set.mem allowed c)) in
           if not (List.is_empty offending)
           then
             Queue.enqueue
               issues
               (sprintf
                  "Card %S has colors (%s) outside commander's color identity"
                  e.name
                  (List.map offending ~f:Quadrille_core.Color.to_symbol
                   |> String.concat ~sep:","))))));
  Queue.to_list issues
;;

let fallback_diagnostics = function
  | [] -> []
  | names -> [ "Approximate rules fallback for " ^ String.concat ~sep:", " names ]
;;

let pod_fallback_diagnostics ?extra_defs decks =
  fallback_diagnostics (R_dsl.Coverage_report.compute ?extra_defs decks).fallback_names
;;

let run_stage_0
      ~catalog
      ~(target_bracket : Bracket.Tier.t)
      ?(extra_defs = String.Map.empty)
      (dl : Decklist.t)
  : Types.Stage_0_report.t
  =
  let bracket = Bracket.evaluate_decklist ~catalog dl in
  let catalog_audit = Catalog.audit_decklist catalog dl in
  let dsl_coverage = candidate_dsl_coverage ~catalog ~extra_defs dl in
  let legality_issues = validate_commander_deck_legality ~catalog dl in
  let diagnostics = Queue.create () in
  let target_int = Bracket.Tier.to_int target_bracket in
  let floor_int = Bracket.Tier.to_int bracket.minimum_bracket in
  let est_int = Bracket.Tier.to_int bracket.estimated_bracket in
  if not (List.is_empty legality_issues)
  then
    Queue.enqueue
      diagnostics
      (sprintf "Deck has %d legality issue(s)" (List.length legality_issues));
  if floor_int > target_int
  then
    Queue.enqueue
      diagnostics
      (sprintf
         "Bracket floor %s exceeds target %s (must resolve structural triggers)"
         (Bracket.Tier.short_label bracket.minimum_bracket)
         (Bracket.Tier.short_label target_bracket));
  if est_int > target_int
  then
    Queue.enqueue
      diagnostics
      (sprintf
         "Estimated bracket %s is above target %s (power score %.1f)"
         (Bracket.Tier.short_label bracket.estimated_bracket)
         (Bracket.Tier.short_label target_bracket)
         bracket.power_score)
  else if est_int < target_int
  then
    Queue.enqueue
      diagnostics
      (sprintf
         "Estimated bracket %s is below target %s (power score %.1f)"
         (Bracket.Tier.short_label bracket.estimated_bracket)
         (Bracket.Tier.short_label target_bracket)
         bracket.power_score);
  if bracket.metrics.lands < 34
  then
    Queue.enqueue
      diagnostics
      (sprintf "Low land count (%d lands; recommend 35-38)" bracket.metrics.lands)
  else if bracket.metrics.lands > 41
  then
    Queue.enqueue
      diagnostics
      (sprintf "High land count (%d lands)" bracket.metrics.lands);
  if bracket.metrics.ramp_count < 8
  then
    Queue.enqueue
      diagnostics
      (sprintf "Low ramp density (%d ramp sources; recommend 8-12)" bracket.metrics.ramp_count);
  if bracket.metrics.card_draw_count < 8
  then
    Queue.enqueue
      diagnostics
      (sprintf "Low card draw (%d draw engines; recommend 8-12)" bracket.metrics.card_draw_count);
  if bracket.metrics.interaction_count < 7
  then
    Queue.enqueue
      diagnostics
      (sprintf
         "Low interaction (%d pieces; recommend 7-12)"
         bracket.metrics.interaction_count);
  if Float.(catalog_audit.coverage_rate < 0.85)
  then
    Queue.enqueue
      diagnostics
      (sprintf
         "Catalog coverage is %.0f%% (%d missing cards; consider compiling with tools/compile_catalog.py)"
         (catalog_audit.coverage_rate *. 100.0)
         (List.length catalog_audit.missing_cards));
  if Float.(dsl_coverage.coverage_ratio < 0.60)
  then
    Queue.enqueue
      diagnostics
      (sprintf
         "CR-Engine DSL coverage is %.0f%% (%d/%d unique cards fallback; Stage 2/3 pod sim may under-represent custom triggers)"
         (dsl_coverage.coverage_ratio *. 100.0)
         dsl_coverage.unique_fallback
         dsl_coverage.unique_cards);
  let status : Types.Stage_status.t =
    if (not (List.is_empty legality_issues)) || floor_int > target_int || est_int <> target_int
    then Needs_refinement
    else if bracket.metrics.lands < 34
            || bracket.metrics.ramp_count < 7
            || bracket.metrics.card_draw_count < 7
    then Needs_refinement
    else if Float.(dsl_coverage.coverage_ratio < 0.60)
            || Float.(catalog_audit.coverage_rate < 0.85)
    then Warning
    else Passed
  in
  { target_bracket
  ; bracket
  ; catalog_audit
  ; dsl_coverage
  ; legality_issues
  ; status
  ; diagnostics = fallback_diagnostics dsl_coverage.fallback_names @ Queue.to_list diagnostics
  }
;;

let turn_metric (summary : Gf.Stats.Simulation_summary.t) idx f =
  if summary.num_games > 0 && Array.length summary.by_turn > idx
  then Some (f summary.by_turn.(idx))
  else None
;;

let run_goldfish_with_combos
      ~catalog
      ~num_games
      ~turn_limit
      ~base_seed
      ~domains
      ~strategy
      (dl : Decklist.t)
  =
  let open Or_error.Let_syntax in
  let%map gf_deck = Gf.Deck.of_decklist ~catalog dl in
  let all_names = Decklist.expanded_names dl in
  let combos = Bracket.detect_combos all_names in
  let combo_goals =
    List.map combos ~f:(fun c ->
      let goal_name = sprintf "bracket-combo:%s+%s" c.card_a c.card_b in
      Gf.Simulator.goal_combo
        ~name:goal_name
        ~zone:`In_hand_or_play
        [ [ c.card_a ]; [ c.card_b ] ])
  in
  let combo_goal_names = List.map combo_goals ~f:(fun g -> g.name) in
  let config =
    { Gf.Simulator.default_config with
      num_games
    ; turn_limit
    ; base_seed
    ; domains
    ; goals =
        [ Gf.Simulator.goal_commander_cast
        ; Gf.Simulator.goal_mana_threshold 6
        ; Gf.Simulator.goal_lands_threshold 5
        ]
        @ combo_goals
    }
  in
  let summary = Gf.Simulator.simulate ~strategy ~config gf_deck in
  let velocity = Gf.Bracket_eval.velocity_of_simulation ~combo_goal_names summary in
  let bracket_with_velocity = Bracket.evaluate_decklist ~catalog ~velocity dl in
  summary, velocity, bracket_with_velocity
;;

let run_stage_1
      ~catalog
      ~(target_bracket : Bracket.Tier.t)
      ?(num_games = 1000)
      ?(turn_limit = 8)
      ?(base_seed = 42)
      ?(domains = 1)
      ?(strategy = (module Gf.Strategy.Greedy_curve : Gf.Strategy.STRATEGY))
      (dl : Decklist.t)
  : Types.Stage_1_report.t Or_error.t
  =
  let open Or_error.Let_syntax in
  let%map summary, velocity, bracket_with_velocity =
    run_goldfish_with_combos
      ~catalog
      ~num_games
      ~turn_limit
      ~base_seed
      ~domains
      ~strategy
      dl
  in
  let turn_3_lands_mean = turn_metric summary 2 (fun t -> t.lands.mean) in
  let turn_5_lands_mean = turn_metric summary 4 (fun t -> t.lands.mean) in
  let turn_3_mana_mean = velocity.turn_3_mana_mean in
  let turn_5_mana_mean = velocity.turn_5_mana_mean in
  let turn_5_hand_size_mean = turn_metric summary 4 (fun t -> t.cards_in_hand.mean) in
  let diagnostics = Queue.create () in
  let target_int = Bracket.Tier.to_int target_bracket in
  let floor_int = Bracket.Tier.to_int bracket_with_velocity.minimum_bracket in
  let est_int = Bracket.Tier.to_int bracket_with_velocity.estimated_bracket in
  if floor_int > target_int
  then
    Queue.enqueue
      diagnostics
      (sprintf
         "Bracket floor %s still exceeds target %s"
         (Bracket.Tier.short_label bracket_with_velocity.minimum_bracket)
         (Bracket.Tier.short_label target_bracket));
  if est_int <> target_int
  then
    Queue.enqueue
      diagnostics
      (sprintf
         "Velocity-adjusted bracket is %s (target %s, power score %.1f)"
         (Bracket.Tier.short_label bracket_with_velocity.estimated_bracket)
         (Bracket.Tier.short_label target_bracket)
         bracket_with_velocity.power_score);
  if Float.(summary.keep_opening_seven_rate < 0.72)
  then
    Queue.enqueue
      diagnostics
      (sprintf
         "Low keep-7 rate (%.1f%%; target >= 72%% — consider more lands or cheaper curve)"
         (summary.keep_opening_seven_rate *. 100.0));
  Option.iter turn_3_lands_mean ~f:(fun l3 ->
    if Float.(l3 < 2.65)
    then
      Queue.enqueue
        diagnostics
        (sprintf "Missing Turn-3 land drops (mean %.2f lands; target >= 2.65)" l3));
  Option.iter turn_3_mana_mean ~f:(fun m3 ->
    let min_m3 = if target_int >= 3 then 3.2 else 2.8 in
    if Float.(m3 < min_m3)
    then
      Queue.enqueue
        diagnostics
        (sprintf "Slow Turn-3 mana development (mean %.2f; target >= %.1f)" m3 min_m3));
  Option.iter turn_5_hand_size_mean ~f:(fun h5 ->
    if Float.(h5 < 3.0)
    then
      Queue.enqueue
        diagnostics
        (sprintf "Running out of gas by Turn 5 (mean %.2f cards in hand; add card draw)" h5));
  if Float.(summary.commander_cast_rate < 0.75)
  then
    Queue.enqueue
      diagnostics
      (sprintf
         "Commander only cast in %.1f%% of games by Turn %d (check color fixing / ramp)"
         (summary.commander_cast_rate *. 100.0)
         turn_limit);
  let status : Types.Stage_status.t =
    if floor_int > target_int
       || est_int <> target_int
       || Float.(summary.keep_opening_seven_rate < 0.70)
       || Float.(summary.commander_cast_rate < 0.70)
    then Needs_refinement
    else if Queue.length diagnostics > 0
    then Warning
    else Passed
  in
  let (module S) = strategy in
  { Types.Stage_1_report.num_games
  ; turn_limit
  ; base_seed
  ; strategy = S.name
  ; target_bracket
  ; bracket_with_velocity
  ; keep_opening_seven_rate = summary.keep_opening_seven_rate
  ; avg_mulligans = summary.mulligans.mean
  ; turn_3_lands_mean
  ; turn_5_lands_mean
  ; turn_3_mana_mean
  ; turn_5_mana_mean
  ; turn_5_hand_size_mean
  ; commander_cast_rate = summary.commander_cast_rate
  ; commander_cast_turn_mean = velocity.commander_cast_turn_mean
  ; fastest_combo_turn_median = velocity.fastest_combo_turn_median
  ; status
  ; diagnostics = Queue.to_list diagnostics
  }
;;

let compare_swap_goldfish
      ~catalog
      ?(num_games = 300)
      ?(turn_limit = 8)
      ?(base_seed = 42)
      ~(before : Decklist.t)
      ~(after : Decklist.t)
      ()
  : Types.Swap_delta.t Or_error.t
  =
  let open Or_error.Let_syntax in
  let strategy = (module Gf.Strategy.Greedy_curve : Gf.Strategy.STRATEGY) in
  let%bind sum_b, vel_b, br_b =
    run_goldfish_with_combos
      ~catalog
      ~num_games
      ~turn_limit
      ~base_seed
      ~domains:1
      ~strategy
      before
  in
  let%map sum_a, vel_a, br_a =
    run_goldfish_with_combos
      ~catalog
      ~num_games
      ~turn_limit
      ~base_seed
      ~domains:1
      ~strategy
      after
  in
  let opt_diff a b =
    Option.value a ~default:0.0 -. Option.value b ~default:0.0
  in
  let commander_turn_delta =
    match vel_a.commander_cast_turn_mean, vel_b.commander_cast_turn_mean with
    | Some a, Some b -> Some (a -. b)
    | _ -> None
  in
  { Types.Swap_delta.bracket_before = br_b.estimated_bracket
  ; bracket_after = br_a.estimated_bracket
  ; minimum_bracket_before = br_b.minimum_bracket
  ; minimum_bracket_after = br_a.minimum_bracket
  ; power_score_before = br_b.power_score
  ; power_score_after = br_a.power_score
  ; keep_rate_delta = sum_a.keep_opening_seven_rate -. sum_b.keep_opening_seven_rate
  ; turn_3_mana_delta = opt_diff vel_a.turn_3_mana_mean vel_b.turn_3_mana_mean
  ; turn_5_mana_delta = opt_diff vel_a.turn_5_mana_mean vel_b.turn_5_mana_mean
  ; commander_turn_delta
  ; avg_cmc_delta = br_a.metrics.avg_nonland_cmc -. br_b.metrics.avg_nonland_cmc
  }
;;

let default_personas =
  [ P_seat.Seat_0, Heuristic_agent.Persona.Politician
  ; P_seat.Seat_1, Heuristic_agent.Persona.Aggro_police
  ; P_seat.Seat_2, Heuristic_agent.Persona.Ramp_value
  ; P_seat.Seat_3, Heuristic_agent.Persona.Stack_watcher
  ]
;;

let unique_candidate_name ~(pod : (P_seat.t * R_deck.t) list) (base_name : string) =
  let other_names =
    List.filter_map pod ~f:(fun (seat, d) ->
      if P_seat.equal seat P_seat.Seat_0 then None else Some d.name)
  in
  if List.mem other_names base_name ~equal:String.equal
  then base_name ^ " [Candidate]"
  else base_name
;;

let extract_card_telemetry
      ~candidate_deck_name
      (matches : Match_runner.Match_result.t list)
  =
  let drawn_total = String.Table.create () in
  let cast_total = String.Table.create () in
  let stranded_total = String.Table.create () in
  List.iter matches ~f:(fun m ->
    match
      List.find m.decks ~f:(fun (_, dname) -> String.equal dname candidate_deck_name)
    with
    | None -> ()
    | Some (cand_seat, _) ->
      let drawn_game = String.Table.create () in
      let played_game = String.Table.create () in
      List.iter m.events ~f:(fun ev ->
        match ev.payload with
        | P_event.Payload.Card_drawn { seat; card_name_private }
          when P_seat.equal seat cand_seat ->
          Hashtbl.incr drawn_game card_name_private;
          Hashtbl.incr drawn_total card_name_private
        | P_event.Payload.Spell_cast { seat; card_name; _ }
          when P_seat.equal seat cand_seat ->
          Hashtbl.incr played_game card_name;
          Hashtbl.incr cast_total card_name
        | P_event.Payload.Land_played { seat; card_name; _ }
          when P_seat.equal seat cand_seat ->
          Hashtbl.incr played_game card_name;
          Hashtbl.incr cast_total card_name
        | _ -> ());
      Hashtbl.iteri drawn_game ~f:(fun ~key:name ~data:d_cnt ->
        let p_cnt = Hashtbl.find played_game name |> Option.value ~default:0 in
        let stranded = Int.max 0 (d_cnt - p_cnt) in
        if stranded > 0
        then
          Hashtbl.update stranded_total name ~f:(function
            | None -> stranded
            | Some prev -> prev + stranded)));
  let all_names =
    String.Set.union_list
      [ String.Set.of_list (Hashtbl.keys drawn_total)
      ; String.Set.of_list (Hashtbl.keys cast_total)
      ]
  in
  let rows =
    Set.to_list all_names
    |> List.map ~f:(fun card_name ->
      { Types.Card_play_telemetry.card_name
      ; times_drawn = Hashtbl.find drawn_total card_name |> Option.value ~default:0
      ; times_cast = Hashtbl.find cast_total card_name |> Option.value ~default:0
      ; times_stranded = Hashtbl.find stranded_total card_name |> Option.value ~default:0
      })
  in
  let min_stranded = if List.length matches <= 1 then 1 else 2 in
  let dead_cards =
    rows
    |> List.filter ~f:(fun r ->
         r.times_stranded >= min_stranded
         && r.times_cast = 0
         && not (Deck_patch.is_basic_land_name r.card_name))
    |> List.sort ~compare:(fun a b ->
      match Int.descending a.times_stranded b.times_stranded with
      | 0 -> String.compare a.card_name b.card_name
      | c -> c)
    |> Fn.flip List.take 10
  in
  let key_cards =
    rows
    |> List.filter ~f:(fun r -> r.times_cast > 0)
    |> List.sort ~compare:(fun a b ->
      match Int.descending a.times_cast b.times_cast with
      | 0 -> String.compare a.card_name b.card_name
      | c -> c)
    |> Fn.flip List.take 10
  in
  dead_cards, key_cards
;;

(* Both local and remote pilots use the same classification. A legitimate
   draw is useful context, but is not a failed simulation. *)
let pilot_diagnostics ~matches ~failed_games ~max_turns
      ~(dead_cards : Types.Card_play_telemetry.t list) =
  let module Match = Match_runner.Match_result in
  let warnings = Queue.create () in
  Option.iter (Match.loop_diagnostic matches) ~f:(Queue.enqueue warnings);
  let capped = Match.count_draws matches Turn_limit in
  if capped > 0 && List.for_all matches ~f:(fun m -> Option.is_some (Match.draw_reason m))
  then Queue.enqueue warnings
    (sprintf "%d of %d pilot games reached the turn limit (%d)"
       capped (List.length matches) max_turns);
  if not (List.is_empty dead_cards) then (
    let names =
      List.take dead_cards 5
      |> List.map ~f:(fun c -> sprintf "%s (stranded %dx)" c.card_name c.times_stranded)
      |> String.concat ~sep:", "
    in
    Queue.enqueue warnings (sprintf "Stranded/dead cards observed: %s" names));
  let status : Types.Stage_status.t =
    if failed_games > 0 then Warning
    else if List.length dead_cards >= 5 then Needs_refinement
    else if not (Queue.is_empty warnings) then Warning
    else Passed
  in
  let info = Option.to_list (Match.no_survivors_diagnostic matches) in
  status, Queue.to_list warnings @ info
;;

let run_stage_2
      ~catalog
      ~(target_bracket : Bracket.Tier.t)
      ~engine
      ?(extra_defs = String.Map.empty)
      ?benchmark_pod_path
      ?(verify_replays = false)
      ?(num_games = 40)
      ?(max_turns = 20)
      ?(base_seed = 1000)
      ?(concurrency = 4)
      ?(enable_talk = false)
      (dl : Decklist.t)
  : Types.Stage_2_report.t Deferred.Or_error.t
  =
  match load_benchmark_pod ?benchmark_pod_path (), rules_deck ~catalog dl with
  | Error e, _ | _, Error e -> return (Or_error.error_string e)
  | Ok (pod_label, base_pod), Ok raw_candidate ->
    let cand_name = unique_candidate_name ~pod:base_pod raw_candidate.name in
    let candidate = { raw_candidate with name = cand_name } in
    let dsl_coverage =
      R_dsl.Coverage_report.compute ~extra_defs [ P_seat.Seat_0, candidate ]
      |> Types.Dsl_coverage.of_report
    in
    let decks = R_deck.replace_seat base_pod ~seat:P_seat.Seat_0 ~deck:candidate in
    let make_agents () =
      List.map default_personas ~f:(fun (seat, persona) ->
        seat, Heuristic_agent.create ~persona ())
    in
    (match%map
       Match_runner.run_batch_with_engine
         ~engine
         ~verify_replays
         ~num_games
         ~base_seed
         ~max_concurrency:(Int.max 1 concurrency)
         ~max_turns
         ~enable_talk
         ~extra_defs
         ~rotate_seats:true
         ~decision_timeout:(Time_ns.Span.of_sec 15.0)
         ~live_log:false
         ~decks
         ~make_agents
         ()
     with
     | Error e -> Or_error.error_string e
     | Ok (summary, matches) ->
       let candidate_wins =
         List.Assoc.find summary.wins_by_deck cand_name ~equal:String.equal
         |> Option.value ~default:0
       in
       let decisive_games = Int.max 0 (summary.games_played - summary.draws) in
       let candidate_win_rate =
         if summary.games_played = 0
         then 0.0
         else Float.of_int candidate_wins /. Float.of_int summary.games_played
       in
       let decisive_win_rate =
         if decisive_games = 0
         then 0.0
         else Float.of_int candidate_wins /. Float.of_int decisive_games
       in
       let ci95_low, ci95_high =
         wilson_ci95 ~wins:candidate_wins ~games:decisive_games
       in
       let diagnostics = Queue.create () in
       Option.iter (Match_runner.Match_result.loop_diagnostic matches)
         ~f:(Queue.enqueue diagnostics);
       if summary.failed_games > 0
       then
         Queue.enqueue
           diagnostics
           (sprintf "%d pod simulation game(s) failed" summary.failed_games);
       let high_draw_rate = summary.draws * 2 > summary.games_played in
       let capped = Match_runner.Match_result.count_draws matches Turn_limit in
       if capped * 2 > summary.games_played
       then
         Queue.enqueue
           diagnostics
           (sprintf
              "High draw rate (%d/%d games reached the turn limit of %d)"
              capped
              summary.games_played
              max_turns);
       if Float.(dsl_coverage.coverage_ratio < 0.60)
       then
         Queue.enqueue
           diagnostics
           (sprintf
              "Candidate CR-DSL coverage is %.0f%% (%d fallback cards); interpret win rate cautiously"
              (dsl_coverage.coverage_ratio *. 100.0)
              dsl_coverage.unique_fallback);
       let balance_signal_reliable = decisive_games >= 8 && not high_draw_rate in
       if balance_signal_reliable
       then (
         if Float.(ci95_low > 0.35)
         then
           Queue.enqueue
             diagnostics
             (sprintf
                "Deck appears overpowered for %s benchmark pod (decisive win rate %.1f%%, 95%% CI %.1f%%-%.1f%% > 35%%)"
                pod_label
                (decisive_win_rate *. 100.0)
                (ci95_low *. 100.0)
                (ci95_high *. 100.0))
         else if Float.(ci95_high < 0.15)
         then
           Queue.enqueue
             diagnostics
             (sprintf
                "Deck appears underpowered for %s benchmark pod (decisive win rate %.1f%%, 95%% CI %.1f%%-%.1f%% < 15%%)"
                pod_label
                (decisive_win_rate *. 100.0)
                (ci95_low *. 100.0)
                (ci95_high *. 100.0)));
       let status : Types.Stage_status.t =
         if balance_signal_reliable
            && (Float.(ci95_low > 0.35) || Float.(ci95_high < 0.15))
         then Needs_refinement
         else if Queue.length diagnostics > 0
         then Warning
         else Passed
       in
       (* Simultaneous elimination is a legitimate draw. Report it without
          changing the stage status. *)
       Option.iter (Match_runner.Match_result.no_survivors_diagnostic matches)
         ~f:(Queue.enqueue diagnostics);
       Ok
         { Types.Stage_2_report.engine
         ; benchmark_pod_label = pod_label
         ; target_bracket
         ; games_played = summary.games_played
         ; decisive_games
         ; failed_games = summary.failed_games
         ; draws = summary.draws
         ; candidate_wins
         ; candidate_win_rate
         ; decisive_win_rate
         ; ci95_low
         ; ci95_high
         ; avg_turns = summary.avg_turns
         ; wins_by_deck = summary.wins_by_deck
         ; dsl_coverage
         ; status
         ; diagnostics = pod_fallback_diagnostics ~extra_defs decks @ Queue.to_list diagnostics
         })
;;

let run_stage_3
      ~catalog
      ~(target_bracket : Bracket.Tier.t)
      ~engine
      ?(extra_defs = String.Map.empty)
      ?spark_host
      ?(spark_port = 8000)
      ?(model = "inkling-2-mini")
      ?(thinking_t1 = 48)
      ?(thinking_t2 = 128)
      ?(use_json_object = false)
      ?pilot_mode
      ?make_seat_0_agent
      ?benchmark_pod_path
      ?(verify_replays = false)
      ?(num_games = 4)
      ?(max_turns = 16)
      ?decision_timeout
      ?(base_seed = 2026)
      ?(concurrency = 3)
      (dl : Decklist.t)
  : Types.Stage_3_report.t Deferred.Or_error.t
  =
  match load_benchmark_pod ?benchmark_pod_path (), rules_deck ~catalog dl with
  | Error e, _ | _, Error e -> return (Or_error.error_string e)
  | Ok (pod_label, base_pod), Ok raw_candidate ->
    let cand_name = unique_candidate_name ~pod:base_pod raw_candidate.name in
    let candidate = { raw_candidate with name = cand_name } in
    let decks = R_deck.replace_seat base_pod ~seat:P_seat.Seat_0 ~deck:candidate in
    (* Sparky Flare has max_concurrency = 16 (4 seats/pod => max 4 pods concurrently) *)
    let safe_concurrency = Int.clamp_exn concurrency ~min:1 ~max:4 in
    let resolved_pilot_mode =
      match pilot_mode with
      | Some m -> m
      | None ->
        (match make_seat_0_agent, spark_host with
         | Some _, Some _ -> "hybrid-custom-seat0+sparky"
         | Some _, None -> "hybrid-custom-seat0+heuristic"
         | None, Some _ -> "sparky-4-seats"
         | None, None -> "heuristic-dry-run")
    in
    let make_seat_agent ~seat ~persona =
      match seat, make_seat_0_agent with
      | P_seat.Seat_0, Some mk -> mk ()
      | _ ->
        (match spark_host with
         | None -> Heuristic_agent.create ~persona ()
         | Some host ->
           let tier_1 =
             Openai_agent.Endpoint_config.sparky_flare_default
               ~host
               ~port:spark_port
               ~model
               ~thinking_token_budget:thinking_t1
               ~max_tokens:(thinking_t1 + 320)
               ~use_json_object
               ()
           in
           let tier_2 =
             Openai_agent.Endpoint_config.sparky_flare_default
               ~host
               ~port:spark_port
               ~model
               ~thinking_token_budget:thinking_t2
               ~max_tokens:(thinking_t2 + 384)
               ~use_json_object
               ()
           in
           Openai_agent.create ~persona ~tier_1 ~tier_2 ())
    in
    let make_agents () =
      List.map default_personas ~f:(fun (seat, persona) ->
        seat, make_seat_agent ~seat ~persona)
    in
    let decision_timeout =
      match decision_timeout with
      | Some dt -> dt
      | None ->
        if Option.is_some spark_host || Option.is_some make_seat_0_agent
        then Time_ns.Span.of_sec 45.0
        else Time_ns.Span.of_sec 15.0
    in
    (match%map
       Match_runner.run_batch_with_engine
         ~engine
         ~verify_replays
         ~num_games
         ~base_seed
         ~max_concurrency:safe_concurrency
         ~max_turns
         ~enable_talk:true
         ~extra_defs
         ~rotate_seats:true
         ~decision_timeout
         ~live_log:false
         ~decks
         ~make_agents
         ()
     with
     | Error e -> Or_error.error_string e
     | Ok (summary, matches) ->
       let candidate_wins =
         List.Assoc.find summary.wins_by_deck cand_name ~equal:String.equal
         |> Option.value ~default:0
       in
       let candidate_win_rate =
         if summary.games_played = 0
         then 0.0
         else Float.of_int candidate_wins /. Float.of_int summary.games_played
       in
       let dead_cards, key_cards =
         extract_card_telemetry ~candidate_deck_name:cand_name matches
       in
       let sample_transcript_lines =
         match matches with
         | [] -> []
         | first :: _ ->
           first.events
           |> List.filter_map ~f:(P_event.to_transcript_line ~reveal_private:false)
           |> Fn.flip List.take 40
       in
       let status, diagnostics =
         pilot_diagnostics ~matches ~failed_games:summary.failed_games ~dead_cards ~max_turns
       in
       Ok
         { Types.Stage_3_report.engine
         ; model =
             if Option.is_some spark_host
             then model
             else if Option.is_some make_seat_0_agent
             then "external+heuristic"
             else "heuristic"
         ; pilot_mode = resolved_pilot_mode
         ; benchmark_pod_label = pod_label
         ; target_bracket
         ; games_played = summary.games_played
         ; failed_games = summary.failed_games
         ; draws = summary.draws
         ; candidate_wins
         ; candidate_win_rate
         ; avg_turns = summary.avg_turns
         ; avg_utterances_per_game = summary.avg_utterances_per_game
         ; deals_agreed = summary.total_deals_agreed
         ; deals_honored = summary.total_deals_honored
         ; deals_broken = summary.total_deals_broken
         ; wins_by_deck = summary.wins_by_deck
         ; dead_cards
         ; key_cards
         ; llm_critique = None
         ; sample_transcript_lines
         ; status
         ; diagnostics = pod_fallback_diagnostics ~extra_defs decks @ diagnostics
         })
;;

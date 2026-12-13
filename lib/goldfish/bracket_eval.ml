open! Core
module Bracket = Quadrille_core.Bracket

let default_sim_config =
  { Simulator.default_config with num_games = 500; turn_limit = 8; base_seed = 42 }
;;

let velocity_of_simulation ?(combo_goal_names = []) (s : Stats.Simulation_summary.t)
  : Bracket.Velocity_metrics.t
  =
  let turn_mana idx =
    if s.num_games > 0 && Array.length s.by_turn > idx
    then Some s.by_turn.(idx).mana_available.mean
    else None
  in
  let commander_cast_turn_mean =
    if s.commander_cast_count > 0 then Some s.commander_cast_turn.mean else None
  in
  let combo_goal_set = String.Set.of_list combo_goal_names in
  let combo_summaries =
    List.filter s.goals ~f:(fun g ->
      Set.mem combo_goal_set g.goal_name && Float.( >= ) g.reached_rate 0.10)
  in
  let fastest_combo_turn_median =
    List.map combo_summaries ~f:(fun g -> g.turn_reached.median)
    |> List.min_elt ~compare:Float.compare
  in
  let fastest_combo_turn_p25 =
    List.map combo_summaries ~f:(fun g -> g.turn_reached.p25)
    |> List.min_elt ~compare:Float.compare
  in
  { Bracket.Velocity_metrics.num_games = s.num_games
  ; turn_3_mana_mean = turn_mana 2
  ; turn_5_mana_mean = turn_mana 4
  ; commander_cast_turn_mean
  ; commander_cast_rate = s.commander_cast_rate
  ; keep_opening_seven_rate = s.keep_opening_seven_rate
  ; fastest_combo_turn_median
  ; fastest_combo_turn_p25
  }
;;

let is_synthetic_fallback_card (c : Card.t) =
  let fb = Card_db.fallback_card c.name in
  Card.equal c fb
;;

let card_inputs_of_deck ?catalog ?oracle_by_name (deck : Deck.t) =
  let lookup_oracle name =
    match oracle_by_name with
    | None -> None
    | Some map ->
      let key = String.lowercase (String.strip name) in
      Option.first_some
        (Map.find map key)
        (Map.find map (String.lowercase (Card.front_face_name name)))
  in
  let mk ~is_commander (c : Card.t) =
    let resolved_entry =
      match Card_db.find ?catalog c.name with
      | Some e -> Some e
      | None -> if is_synthetic_fallback_card c then None else Some c
    in
    Bracket.Card_input.make
      ~name:c.name
      ~is_commander
      ?oracle_text:(lookup_oracle c.name)
      ?entry:resolved_entry
      ()
  in
  mk ~is_commander:true deck.commander
  :: List.map deck.mainboard ~f:(mk ~is_commander:false)
;;

let simulate_velocity ~sim_config ~strategy ~all_names (deck : Deck.t) =
  if List.length deck.mainboard < 40 || sim_config.Simulator.num_games <= 0
  then None
  else (
    let combos = Bracket.detect_combos all_names in
    let combo_goals =
      List.map combos ~f:(fun c ->
        let goal_name = sprintf "bracket-combo:%s+%s" c.card_a c.card_b in
        Simulator.goal_combo
          ~name:goal_name
          ~zone:`In_hand_or_play
          [ [ c.card_a ]; [ c.card_b ] ])
    in
    let combo_goal_names = List.map combo_goals ~f:(fun g -> g.name) in
    let config = { sim_config with goals = sim_config.goals @ combo_goals } in
    let summary = Simulator.simulate ~strategy ~config deck in
    Some (velocity_of_simulation ~combo_goal_names summary))
;;

let evaluate_deck
      ?catalog
      ?(simulate = false)
      ?(sim_config = default_sim_config)
      ?(strategy = (module Strategy.Greedy_curve : Strategy.STRATEGY))
      ?oracle_by_name
      (deck : Deck.t)
  : Bracket.Report.t
  =
  let cards = card_inputs_of_deck ?catalog ?oracle_by_name deck in
  let velocity =
    if not simulate
    then None
    else (
      let all_names = deck.commander.name :: List.map deck.mainboard ~f:(fun c -> c.name) in
      simulate_velocity ~sim_config ~strategy ~all_names deck)
  in
  Bracket.evaluate_cards ~deck_name:deck.name ?catalog ?velocity cards
;;

let evaluate_decklist
      ?catalog
      ?(simulate = false)
      ?(sim_config = default_sim_config)
      ?(strategy = (module Strategy.Greedy_curve : Strategy.STRATEGY))
      (dl : Quadrille_core.Decklist.t)
  : Bracket.Report.t Or_error.t
  =
  let open Or_error.Let_syntax in
  let%map velocity =
    if not simulate
    then Ok None
    else (
      let%map deck = Deck.of_decklist ?catalog dl in
      let all_names = Quadrille_core.Decklist.expanded_names dl in
      simulate_velocity ~sim_config ~strategy ~all_names deck)
  in
  (* Evaluate directly from [Decklist.t] so partner commanders, embedded pod
     [Card_metadata.t], and honest catalog coverage are preserved verbatim. *)
  Bracket.evaluate_decklist ?catalog ?velocity dl
;;

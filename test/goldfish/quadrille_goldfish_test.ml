(** Jane Street-style expect tests and invariant checks for [Quadrille_goldfish]. *)

open! Core
open Expect_test_helpers_core
open Quadrille_goldfish

let edh_staples_catalog =
  lazy (Card_db.load_sexp_catalog "../../catalogs/edh_staples.sexp" |> Or_error.ok_exn)
;;

let%expect_test "mana cost parsing and flexible pool payment" =
  let c1 = Mana.Cost.of_string_exn "{4}{G}{U}" in
  let c2 = Mana.Cost.of_string_exn "2UG" in
  print_s
    [%message
      "parsed costs"
        ~aesi:(Mana.Cost.to_string c1)
        ~aesi_cmc:(Mana.Cost.cmc c1 : int)
        ~compact:(Mana.Cost.to_string c2)
        ~compact_cmc:(Mana.Cost.cmc c2 : int)];
  let pool =
    Mana.Pool.empty
    |> Mana.Pool.add ~amount:2 Colorless
    |> Mana.Pool.add (Choice [ Green; Blue ])
    |> Mana.Pool.add (Fixed Green)
  in
  let pool_any = Mana.Pool.add Any_color pool in
  let after_1g = Mana.Pool.pay pool_any (Mana.Cost.of_string_exn "{1}{G}") in
  print_s
    [%message
      "pool payments"
        ~can_pay_2ug:(Mana.Pool.can_pay pool c2 : bool)
        ~can_pay_uug_without_any:(Mana.Pool.can_pay pool (Mana.Cost.of_string_exn "{U}{U}{G}") : bool)
        ~can_pay_uug_with_any:(Mana.Pool.can_pay pool_any (Mana.Cost.of_string_exn "{U}{U}{G}") : bool)
        ~remaining_after_1g:(after_1g : Mana.Pool.t option)];
  [%expect {|
    ("parsed costs"
      (aesi        {4}{U}{G})
      (aesi_cmc    6)
      (compact     {2}{U}{G})
      (compact_cmc 4))
    ("pool payments"
      (can_pay_2ug             true)
      (can_pay_uug_without_any false)
      (can_pay_uug_with_any    true)
      (remaining_after_1g ((
        (white     0)
        (blue      0)
        (black     0)
        (red       0)
        (green     0)
        (colorless 1)
        (any       1)
        (choices ((Green Blue)))))))
    |}]

let%expect_test "deck parsing, inline specs, sexp roundtrip, and validation errors" =
  let raw =
    {|
      // Mini deck with inline custom card spec
      Commander:
      1 Aesi, Tyrant of Gyre Strait

      Deck:
      1 Sol Ring
      1x Arcane Signet
      1 Custom Ramp Sprite # {1}{G} | Creature - Faerie | mana:G, draw:1
      3 Forest
      2 Island
    |}
  in
  let deck = Deck.of_string ~name:"Mini" raw |> Or_error.ok_exn in
  let sprite =
    List.find_exn deck.mainboard ~f:(fun c -> String.equal c.name "Custom Ramp Sprite")
  in
  (* Verify sexp round-trip for Card.t (used for offline catalog serialization) *)
  let roundtripped = Card.sexp_of_t sprite |> Card.t_of_sexp in
  require_equal (module Card) sprite roundtripped;
  print_s
    [%message
      "parsed mini deck"
        ~commander:deck.commander.name
        ~mainboard_count:(List.length deck.mainboard : int)
        ~warnings:(deck.warnings : string list)
        ~custom_card:(sprite : Card.t)
        ~valid_at_8:(Deck.validate ~expected_mainboard:8 deck : Deck.Validation_issue.t list)];
  let bad =
    {|
      Commander: 1 Aesi, Tyrant of Gyre Strait
      2 Sol Ring
      1 Dark Ritual
    |}
    |> Deck.of_string
    |> Or_error.ok_exn
  in
  print_s
    [%message
      "validation issues on illegal deck"
        (Deck.validate ~expected_mainboard:3 bad : Deck.Validation_issue.t list)];
  [%expect {|
    ("parsed mini deck"
      (commander       "Aesi, Tyrant of Gyre Strait")
      (mainboard_count 8)
      (warnings ())
      (custom_card (
        (name "Custom Ramp Sprite")
        (mana_cost (
          (generic   1)
          (white     0)
          (blue      0)
          (black     0)
          (red       0)
          (green     1)
          (colorless 0)))
        (cmc 2)
        (supertypes ())
        (card_types (Creature))
        (subtypes   (Faerie))
        (abilities (
          (Mana_producer (produces (Fixed Green)) (amount 1)) (Card_draw 1)))
        (power     ())
        (toughness ())))
      (valid_at_8 ()))
    ("validation issues on illegal deck" (
      "Deck.validate ~expected_mainboard:3 bad" (
        (Duplicate_nonbasic
          (card_name "Sol Ring")
          (count     2))
        (Off_color_identity (card_name "Dark Ritual") (offending (Black))))))
    |}]

let%expect_test "sample 100-card decks on disk validate cleanly" =
  let inspect_file path =
    let deck = Deck.of_file path |> Or_error.ok_exn in
    let issues = Deck.validate deck in
    let summary = Deck.summarize deck in
    print_s
      [%message
        path
          ~commander:deck.commander.name
          ~warnings:(deck.warnings : string list)
          ~issues:(issues : Deck.Validation_issue.t list)
          ~summary:(summary : Deck.Summary.t)]
  in
  inspect_file "../../decks/aesi_simic_ramp.txt";
  inspect_file "../../decks/prosper_rakdos_treasure.txt";
  [%expect {|
    (../../decks/aesi_simic_ramp.txt
      (commander "Aesi, Tyrant of Gyre Strait")
      (warnings ())
      (issues   ())
      (summary (
        (total              100)
        (lands              38)
        (ramp               30)
        (card_draw          15)
        (tutors             4)
        (interaction        11)
        (creatures          21)
        (artifacts          6)
        (instants_sorceries 31)
        (avg_cmc_nonland    2.596774193548387)
        (cmc_histogram (
          (0 0)
          (1 16)
          (2 21)
          (3 13)
          (4 5)
          (5 2)
          (6 2)
          (7 3))))))
    (../../decks/prosper_rakdos_treasure.txt
      (commander "Prosper, Tome-Bound")
      (warnings ())
      (issues   ())
      (summary (
        (total              100)
        (lands              36)
        (ramp               21)
        (card_draw          20)
        (tutors             4)
        (interaction        13)
        (creatures          20)
        (artifacts          15)
        (instants_sorceries 28)
        (avg_cmc_nonland    2.703125)
        (cmc_histogram (
          (0 0)
          (1 8)
          (2 23)
          (3 21)
          (4 7)
          (5 2)
          (6 3)
          (7 0))))))
    |}]

let%expect_test "distribution percentiles and summary statistics" =
  let d = Stats.Distribution.of_ints [ 1; 2; 3; 4; 5; 6; 7; 8; 9; 10 ] in
  print_s [%sexp (d : Stats.Distribution.t)];
  print_endline (Stats.Distribution.to_string d);
  [%expect {|
    ((count   10)
     (mean    5.5)
     (std_dev 2.8722813232690143)
     (min     1)
     (p10     1.9)
     (p25     3.25)
     (median  5.5)
     (p75     7.75)
     (p90     9.1)
     (max     10))
    mean 5.50 | med 5.5 | p25 3.2 | p75 7.8 | p90 9.1 (min 1, max 10)
    |}]

let%expect_test "multiplayer pod initialization and turn-order rotation" =
  let deck = Deck.of_file "../../decks/aesi_simic_ramp.txt" |> Or_error.ok_exn in
  let pod = Game_state.init_multiplayer ~seed:7 [ deck; deck; deck; deck ] in
  let seats =
    List.init 6 ~f:(fun step ->
        let st = Fn.apply_n_times ~n:step Game_state.advance_active_player pod in
        st.active_player)
  in
  print_s
    [%message
      "4-player pod"
        ~num_players:(Array.length pod.players : int)
        ~starting_life:(pod.players.(0).life : int)
        ~library_size:(List.length pod.players.(0).library : int)
        ~seat_rotation:(seats : int list)];
  [%expect {|
    ("4-player pod"
      (num_players   4)
      (starting_life 40)
      (library_size  99)
      (seat_rotation (0 1 2 3 0 1)))
    |}]

let%expect_test "deterministic single-game snapshot trace" =
  let deck = Deck.of_file "../../decks/aesi_simic_ramp.txt" |> Or_error.ok_exn in
  let config =
    {
      Simulator.default_config with
      turn_limit = 5;
      goals = [ Simulator.goal_commander_cast; Simulator.goal_mana_threshold 6 ];
    }
  in
  let record =
    Simulator.run_single_game (module Strategy.Ramp_first) config deck ~seed:42
  in
  print_s [%sexp (record : Stats.Game_record.t)];
  [%expect {|
    ((seed                42)
     (mulligans_taken     0)
     (opening_hand_size   7)
     (kept_opening_seven  true)
     (kept_at_seven_cards true)
     (commander_cast_turn (4))
     (turns (
       ((turn                  1)
        (lands                 1)
        (mana_available        1)
        (mana_spent            0)
        (mana_held_interaction 0)
        (cards_in_hand         7)
        (permanents            1)
        (commander_in_play     false))
       ((turn                  2)
        (lands                 2)
        (mana_available        3)
        (mana_spent            2)
        (mana_held_interaction 0)
        (cards_in_hand         6)
        (permanents            3)
        (commander_in_play     false))
       ((turn                  3)
        (lands                 4)
        (mana_available        6)
        (mana_spent            4)
        (mana_held_interaction 0)
        (cards_in_hand         4)
        (permanents            6)
        (commander_in_play     false))
       ((turn                  4)
        (lands                 6)
        (mana_available        8)
        (mana_spent            6)
        (mana_held_interaction 2)
        (cards_in_hand         4)
        (permanents            9)
        (commander_in_play     true))
       ((turn                  5)
        (lands                 6)
        (mana_available        8)
        (mana_spent            4)
        (mana_held_interaction 4)
        (cards_in_hand         3)
        (permanents            11)
        (commander_in_play     true))))
     (goals_reached (
       (commander-cast (4))
       (mana>=6        (3)))))
    |}]

let%expect_test "reproducibility, OCaml 5 Domain parity, and strategy head-to-head" =
  let deck = Deck.of_file "../../decks/aesi_simic_ramp.txt" |> Or_error.ok_exn in
  let custom_goal : Simulator.goal_predicate =
    {
      name = "aesi-or-6-mana";
      check =
        (fun st ->
          let pid = st.active_player in
          Game_state.total_mana_capacity st pid >= 6
          || Game_state.commander_on_battlefield st pid);
    }
  in
  let cfg_1 =
    {
      Simulator.default_config with
      num_games = 300;
      turn_limit = 7;
      base_seed = 2026;
      domains = 1;
      goals = [ Simulator.goal_commander_cast; custom_goal ];
    }
  in
  let cfg_4 = { cfg_1 with domains = 4 } in
  let greedy_1 =
    Simulator.simulate ~strategy:(module Strategy.Greedy_curve) ~config:cfg_1 deck
  in
  let greedy_repeat =
    Simulator.simulate ~strategy:(module Strategy.Greedy_curve) ~config:cfg_1 deck
  in
  let greedy_4 =
    Simulator.simulate ~strategy:(module Strategy.Greedy_curve) ~config:cfg_4 deck
  in
  require_equal (module Stats.Simulation_summary) greedy_1 greedy_repeat;
  require_equal (module Stats.Simulation_summary) greedy_1 greedy_4;
  let ramp =
    Simulator.simulate ~strategy:(module Strategy.Ramp_first) ~config:cfg_4 deck
  in
  let hold =
    Simulator.simulate ~strategy:(module Strategy.Hold_interaction) ~config:cfg_4 deck
  in
  require Float.(ramp.mulligans.mean > greedy_1.mulligans.mean);
  require Float.(ramp.commander_cast_turn.mean < greedy_1.commander_cast_turn.mean);
  require
    Float.(
      hold.by_turn.(3).interaction_held_rate
      > greedy_1.by_turn.(3).interaction_held_rate);
  print_string (Stats.format_comparison greedy_1 hold);
  [%expect {|
    ==============================================================================
     HEAD-TO-HEAD COMPARISON (300 games | 7 turns | seed 2026)
       [A] aesi_simic_ramp (Aesi, Tyrant of Gyre Strait) — strategy: greedy-curve
       [B] aesi_simic_ramp (Aesi, Tyrant of Gyre Strait) — strategy: hold-interaction
    ==============================================================================

      Metric                         | Run A          | Run B          | Delta (B-A)
      -------------------------------+----------------+----------------+-------------
      Keep opening 7 (0 mulls)       |  85.3%         |  77.7%         | -7.7pp
      Keep at 7 cards (<=1 mull)     |  98.3%         |  96.7%         | -1.7pp
      Avg mulligans taken            | 0.16           | 0.26           | +0.09
      Commander cast rate            |  97.7%         |  91.3%         | -6.3pp
      Commander cast turn (mean)     | 4.46 (med 4.0) | 5.16 (med 5.0) | +0.70
      T3 mean lands                  | 4.32           | 3.56           | -0.76
      T3 mean mana available         | 5.27           | 4.31           | -0.96
      T3 mean cards in hand          | 4.88           | 5.67           | +0.79
      T3 interaction held up         |  19.0%         |  64.0%         | +45.0pp
      T5 mean lands                  | 7.91           | 7.06           | -0.84
      T5 mean mana available         | 9.57           | 8.69           | -0.88
      T5 mean cards in hand          | 4.93           | 5.17           | +0.24
      T5 interaction held up         |  29.0%         |  76.3%         | +47.3pp
      T7 mean lands                  | 14.26          | 12.75          | -1.51
      T7 mean mana available         | 17.30          | 15.84          | -1.46
      T7 mean cards in hand          | 5.37           | 5.28           | -0.09
      T7 interaction held up         |  58.7%         |  91.0%         | +32.3pp

      Goal Predicates                | Run A (med)    | Run B (med)    | Delta (B-A)
      -------------------------------+----------------+----------------+---------------
      commander-cast                 |  97.7% (T4.0)  |  91.3% (T5.0)  | -6.3pp (+1.0T)
      aesi-or-6-mana                 |  99.3% (T4.0)  |  97.7% (T4.0)  | -1.7pp (+0.0T)
    |}]

let%expect_test "combo goal spec parsing (AND +, OR |, in-play, labels, errors)" =
  let specs =
    [
      "combo:Exquisite Blood+Sanguine Bond";
      "combo-in-play:Exquisite Blood+Sanguine Bond";
      "combo:Exquisite Blood+Sanguine Bond|Vito, Thorn of the Dusk Rose|Marauding Blight-Priest";
      "combo[blood-bond]:Exquisite Blood + Sanguine Bond";
      "combo-in-play[blood-bond-bf]: Exquisite Blood + Sanguine Bond | Vito, Thorn of the Dusk Rose";
      "combo:";
      "combo:Exquisite Blood+";
      "combo:Exquisite Blood+|Sanguine Bond";
      "combo[]:Exquisite Blood+Sanguine Bond";
    ]
  in
  List.iter specs ~f:(fun spec ->
      match Simulator.parse_goal_spec spec with
      | Ok g ->
          let slots = Simulator.combo_slots_of_goal g in
          print_s
            [%message
              "ok"
                (spec : string)
                ~name:g.name
                (slots : string list list)]
      | Error err ->
          print_s [%message "error" (spec : string) ~is_error:(Error.to_string_hum err |> String.is_empty |> not : bool)]);
  [%expect {|
    (ok
      (spec "combo:Exquisite Blood+Sanguine Bond")
      (name "combo:Exquisite Blood+Sanguine Bond")
      (slots (
        ("Exquisite Blood")
        ("Sanguine Bond"))))
    (ok
      (spec "combo-in-play:Exquisite Blood+Sanguine Bond")
      (name "combo-in-play:Exquisite Blood+Sanguine Bond")
      (slots (
        ("Exquisite Blood")
        ("Sanguine Bond"))))
    (ok
      (spec
       "combo:Exquisite Blood+Sanguine Bond|Vito, Thorn of the Dusk Rose|Marauding Blight-Priest")
      (name
       "combo:Exquisite Blood+Sanguine Bond|Vito, Thorn of the Dusk Rose|Marauding Blight-Priest")
      (slots (
        ("Exquisite Blood")
        ("Sanguine Bond" "Vito, Thorn of the Dusk Rose" "Marauding Blight-Priest"))))
    (ok
      (spec "combo[blood-bond]:Exquisite Blood + Sanguine Bond")
      (name blood-bond)
      (slots (
        ("Exquisite Blood")
        ("Sanguine Bond"))))
    (ok
      (spec
       "combo-in-play[blood-bond-bf]: Exquisite Blood + Sanguine Bond | Vito, Thorn of the Dusk Rose")
      (name blood-bond-bf)
      (slots (
        ("Exquisite Blood") ("Sanguine Bond" "Vito, Thorn of the Dusk Rose"))))
    (error
      (spec     combo:)
      (is_error true))
    (error
      (spec     "combo:Exquisite Blood+")
      (is_error true))
    (error
      (spec     "combo:Exquisite Blood+|Sanguine Bond")
      (is_error true))
    (error
      (spec     "combo[]:Exquisite Blood+Sanguine Bond")
      (is_error true))
    |}]

let%expect_test "combo assembly detection in hand vs battlefield, case, DFC front-face, and distinct slots" =
  let cost = Mana.Cost.of_string_exn in
  let cmdr =
    Card.make ~name:"Liesa, Shroud of Dusk" ~mana_cost:(cost "{2}{W}{W}{B}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ()
  in
  let exq =
    Card.make ~name:"Exquisite Blood" ~mana_cost:(cost "{4}{B}")
      ~card_types:[ Enchantment ] ()
  in
  let bond =
    Card.make ~name:"Sanguine Bond" ~mana_cost:(cost "{3}{B}{B}")
      ~card_types:[ Enchantment ] ()
  in
  let dfc =
    Card.make ~name:"Revival // Revenge" ~mana_cost:(cost "{W}{B}")
      ~card_types:[ Sorcery ] ()
  in
  let deck : Deck.t =
    { name = "ComboTest"; commander = cmdr; mainboard = [ exq; bond; dfc ]; warnings = [] }
  in
  let g_hand_or_play =
    Simulator.goal_combo ~zone:`In_hand_or_play
      [ [ "exquisite blood" ]; [ "sanguine bond"; "Vito, Thorn of the Dusk Rose" ] ]
  in
  let g_in_play =
    Simulator.goal_combo ~zone:`On_battlefield
      [ [ "Exquisite Blood" ]; [ "Sanguine Bond" ] ]
  in
  let g_dfc =
    Simulator.goal_combo ~zone:`In_hand_or_play [ [ "revival" ]; [ "Exquisite Blood" ] ]
  in
  let g_overlap =
    Simulator.goal_combo ~zone:`In_hand_or_play
      [ [ "Exquisite Blood"; "Sanguine Bond" ]; [ "Sanguine Bond"; "Vito" ] ]
  in
  let st0 =
    let base = Game_state.init_solitaire ~seed:1 deck in
    Game_state.update_player base 0 ~f:(fun p -> { p with library = []; hand = [ exq ] })
  in
  let st_both_in_hand =
    Game_state.update_player st0 0 ~f:(fun p -> { p with hand = [ exq; bond ] })
  in
  let st_split =
    let st = Game_state.enter_battlefield st0 0 exq in
    Game_state.update_player st 0 ~f:(fun p -> { p with hand = [ bond ] })
  in
  let st_both_in_play =
    let st = Game_state.enter_battlefield st0 0 exq in
    let st = Game_state.enter_battlefield st 0 bond in
    Game_state.update_player st 0 ~f:(fun p -> { p with hand = [] })
  in
  let st_with_dfc =
    Game_state.update_player st0 0 ~f:(fun p -> { p with hand = [ exq; dfc ] })
  in
  let st_single_overlap =
    Game_state.update_player st0 0 ~f:(fun p -> { p with hand = [ bond ] })
  in
  print_s
    [%message
      "combo checks"
        ~only_one_in_hand:(g_hand_or_play.check st0 : bool)
        ~both_in_hand_combo:(g_hand_or_play.check st_both_in_hand : bool)
        ~both_in_hand_in_play:(g_in_play.check st_both_in_hand : bool)
        ~split_hand_bf_combo:(g_hand_or_play.check st_split : bool)
        ~split_hand_bf_in_play:(g_in_play.check st_split : bool)
        ~both_in_play_combo:(g_hand_or_play.check st_both_in_play : bool)
        ~both_in_play_in_play:(g_in_play.check st_both_in_play : bool)
        ~dfc_front_face_match:(g_dfc.check st_with_dfc : bool)
        ~overlap_single_card_fails:(g_overlap.check st_single_overlap : bool)
        ~overlap_two_cards_passes:(g_overlap.check st_both_in_hand : bool)];
  [%expect {|
    ("combo checks"
      (only_one_in_hand          false)
      (both_in_hand_combo        true)
      (both_in_hand_in_play      false)
      (split_hand_bf_combo       true)
      (split_hand_bf_in_play     false)
      (both_in_play_combo        true)
      (both_in_play_in_play      true)
      (dfc_front_face_match      true)
      (overlap_single_card_fails false)
      (overlap_two_cards_passes  true))
    |}]

let%expect_test "combo-aware tutoring prioritizes missing combo piece" =
  let cost = Mana.Cost.of_string_exn in
  let cmdr =
    Card.make ~name:"Liesa, Shroud of Dusk" ~mana_cost:(cost "{2}{W}{W}{B}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ()
  in
  let exq =
    Card.make ~name:"Exquisite Blood" ~mana_cost:(cost "{4}{B}")
      ~card_types:[ Enchantment ] ()
  in
  let bond =
    Card.make ~name:"Sanguine Bond" ~mana_cost:(cost "{3}{B}{B}")
      ~card_types:[ Enchantment ] ()
  in
  let vito =
    Card.make ~name:"Vito, Thorn of the Dusk Rose" ~mana_cost:(cost "{2}{B}")
      ~card_types:[ Creature ] ()
  in
  let sol_ring = Card_db.find "Sol Ring" |> Option.value_exn in
  let nights_whisper = Card_db.find "Night's Whisper" |> Option.value_exn in
  let demonic_tutor = Card_db.find "Demonic Tutor" |> Option.value_exn in
  let swamp = Card_db.find "Swamp" |> Option.value_exn in
  let deck : Deck.t =
    {
      name = "TutorCombo";
      commander = cmdr;
      mainboard = [ exq; bond; vito; sol_ring; nights_whisper; demonic_tutor; swamp; swamp ];
      warnings = [];
    }
  in
  (* 1. With Exquisite Blood in hand and priority_tutor_targets set, Demonic Tutor grabs Sanguine Bond over Sol Ring *)
  let st_any =
    let base =
      Game_state.init_solitaire ~seed:10
        ~priority_tutor_targets:[ [ "Exquisite Blood" ]; [ "Sanguine Bond" ] ]
        deck
    in
    let st = { base with turn_number = 2 } in
    let st = Game_state.enter_battlefield st 0 swamp in
    let st = Game_state.enter_battlefield st 0 swamp in
    Game_state.update_player st 0 ~f:(fun p ->
        {
          p with
          hand = [ exq; demonic_tutor ];
          library = [ sol_ring; nights_whisper; bond ];
        })
  in
  let after_any = Game_state.cast_from_hand st_any 0 1 |> Option.value_exn in
  let hand_names_any =
    List.map (Game_state.player after_any 0).hand ~f:(fun c -> c.name)
  in
  (* 2. With OR-slot [Sanguine Bond; Vito], prefers cheaper Vito (CMC 3 < CMC 5) *)
  let after_or =
    let st =
      Game_state.update_player st_any 0 ~f:(fun p ->
          { p with hand = [ exq ]; library = [ sol_ring; bond; vito ] })
    in
    Game_state.resolve_tutor
      ~priority_tutor_targets:
        [ [ "Exquisite Blood" ]; [ "Sanguine Bond"; "Vito, Thorn of the Dusk Rose" ] ]
      st 0 ~target:Any ~to_hand:true
  in
  let hand_names_or =
    List.map (Game_state.player after_or 0).hand ~f:(fun c -> c.name)
  in
  (* 3. Creature tutor grabs Vito even when Exquisite Blood (Enchantment) is also missing *)
  let after_creature_tutor =
    let st =
      Game_state.update_player st_any 0 ~f:(fun p ->
          { p with hand = []; library = [ sol_ring; exq; vito ] })
    in
    Game_state.resolve_tutor
      ~priority_tutor_targets:
        [ [ "Exquisite Blood" ]; [ "Sanguine Bond"; "Vito, Thorn of the Dusk Rose" ] ]
      st 0 ~target:Creature ~to_hand:true
  in
  let hand_names_creature =
    List.map (Game_state.player after_creature_tutor 0).hand ~f:(fun c -> c.name)
  in
  (* 4. Without priority targets, Demonic Tutor on turn 2 with 2 lands in play & 0 in hand keeps default behavior (Sol Ring or land) *)
  let after_no_combo =
    let st =
      { st_any with priority_tutor_targets = [] }
      |> fun s ->
      Game_state.update_player s 0 ~f:(fun p ->
          { p with hand = [ exq; swamp ]; library = [ sol_ring; bond ] })
    in
    Game_state.resolve_tutor st 0 ~target:Any ~to_hand:true
  in
  let hand_names_default =
    List.map (Game_state.player after_no_combo 0).hand ~f:(fun c -> c.name)
  in
  (* 5. End-to-end Simulator.run_single_game automatically derives priority targets from combo goals *)
  let mini_deck : Deck.t =
    {
      name = "AutoTutor";
      commander = cmdr;
      mainboard =
        [
          swamp; swamp; swamp; swamp; swamp;
          exq; demonic_tutor; bond; sol_ring; nights_whisper;
        ];
      warnings = [];
    }
  in
  let combo_goal =
    Simulator.parse_goal_spec "combo[bb]:Exquisite Blood+Sanguine Bond" |> Or_error.ok_exn
  in
  let sim_cfg =
    {
      Simulator.default_config with
      turn_limit = 4;
      goals = [ combo_goal ];
    }
  in
  let rec_auto =
    Simulator.run_single_game (module Strategy.Greedy_curve) sim_cfg mini_deck ~seed:42
  in
  print_s
    [%message
      "combo-aware tutoring"
        (hand_names_any : string list)
        (hand_names_or : string list)
        (hand_names_creature : string list)
        (hand_names_default : string list)
        ~auto_sim_goals:(rec_auto.goals_reached : (string * int option) list)];
  [%expect {|
    ("combo-aware tutoring"
      (hand_names_any ("Exquisite Blood" "Sanguine Bond"))
      (hand_names_or ("Exquisite Blood" "Vito, Thorn of the Dusk Rose"))
      (hand_names_creature ("Vito, Thorn of the Dusk Rose"))
      (hand_names_default ("Exquisite Blood" Swamp "Sol Ring"))
      (auto_sim_goals ((bb (2)))))
    |}]

let%expect_test "cumulative reached_by_turn calculation and format_summary table" =
  let empty_turn t : Stats.Turn_snapshot.t =
    {
      turn = t;
      lands = t;
      mana_available = t;
      mana_spent = t;
      mana_held_interaction = 0;
      cards_in_hand = 5;
      permanents = t;
      commander_in_play = t >= 4;
    }
  in
  let mk_record seed combo_t bf_t : Stats.Game_record.t =
    {
      seed;
      mulligans_taken = 0;
      opening_hand_size = 7;
      kept_opening_seven = true;
      kept_at_seven_cards = true;
      commander_cast_turn = Some 4;
      turns = Array.init 5 ~f:(fun i -> empty_turn (i + 1));
      goals_reached =
        [
          ("combo:Exquisite Blood+Sanguine Bond", combo_t);
          ("combo-in-play:Exquisite Blood+Sanguine Bond", bf_t);
        ];
    }
  in
  let records =
    [|
      mk_record 1 (Some 2) (Some 5);
      mk_record 2 (Some 3) None;
      mk_record 3 (Some 3) (Some 4);
      mk_record 4 None None;
    |]
  in
  let summary =
    Stats.summarize ~deck_name:"Liesa" ~commander_name:"Liesa, Shroud of Dusk"
      ~strategy_name:"greedy-curve" ~turn_limit:5 ~base_seed:42
      ~goal_names:
        [
          "combo:Exquisite Blood+Sanguine Bond";
          "combo-in-play:Exquisite Blood+Sanguine Bond";
        ]
      records
  in
  let roundtripped =
    Stats.Simulation_summary.sexp_of_t summary
    |> Stats.Simulation_summary.t_of_sexp
  in
  require_equal (module Stats.Simulation_summary) summary roundtripped;
  List.iter summary.goals ~f:(fun g ->
      print_s
        [%message
          g.goal_name
            ~reached_by_turn:(g.reached_by_turn : float array)]);
  print_string (Stats.format_summary summary);
  [%expect {|
    ("combo:Exquisite Blood+Sanguine Bond" (
      reached_by_turn (0 0.25 0.75 0.75 0.75)))
    ("combo-in-play:Exquisite Blood+Sanguine Bond"
     (reached_by_turn (0 0 0 0.25 0.5)))
    ==============================================================================
     Deck:      Liesa (Commander: Liesa, Shroud of Dusk)
     Strategy:  greedy-curve
     Config:    4 games | 5 turns | seed 42
    ==============================================================================

    Mulligan & Opening Hand
      Kept opening 7 (0 mulls):   100.0%
      Kept at 7 cards (<=1 mull): 100.0%
      Mulligans taken:            mean 0.00 (med 0.0, p90 0.0, max 0)
      Opening hand size kept:     mean 7.00 (med 7.0, p10 7.0)

    Commander Cast Timing
      Cast within 5 turns:        100.0% (4/4 games)
      Cast turn (when cast):      mean 4.00 | med 4.0 | p25 4.0 | p75 4.0 | p90 4.0 (min 4, max 4)

    Turn-by-Turn Progression
      Turn | Lands (mean/med) | Mana Avail (mean/med/p90) | Mana Spent | Hand (mean/med) | Cmdr Out | Inter Up
      -----+------------------+---------------------------+------------+-----------------+----------+---------
       T1  |  1.00 /  1.0     |  1.00 /  1.0 /  1.0       |  1.00      |  5.00 /  5.0    |   0.0%   |   0.0%
       T2  |  2.00 /  2.0     |  2.00 /  2.0 /  2.0       |  2.00      |  5.00 /  5.0    |   0.0%   |   0.0%
       T3  |  3.00 /  3.0     |  3.00 /  3.0 /  3.0       |  3.00      |  5.00 /  5.0    |   0.0%   |   0.0%
       T4  |  4.00 /  4.0     |  4.00 /  4.0 /  4.0       |  4.00      |  5.00 /  5.0    | 100.0%   |   0.0%
       T5  |  5.00 /  5.0     |  5.00 /  5.0 /  5.0       |  5.00      |  5.00 /  5.0    | 100.0%   |   0.0%

    Custom Goal Predicates
      combo:Exquisite Blood+Sanguine Bond          75.0% (3/4) | mean 2.67 | med 3.0 | p25 2.5 | p75 3.0 | p90 3.0 (min 2, max 3)
      combo-in-play:Exquisite Blood+Sanguine Bond  50.0% (2/4) | mean 4.50 | med 4.5 | p25 4.2 | p75 4.8 | p90 4.9 (min 4, max 5)

    Turn-by-Turn Goal / Combo Assembly Rate (Cumulative %)
      Goal                                        |     T1 |     T2 |     T3 |     T4 |     T5
      --------------------------------------------+--------+--------+--------+--------+-------
      combo:Exquisite Blood+Sanguine Bond         |   0.0% |  25.0% |  75.0% |  75.0% |  75.0%
      combo-in-play:Exquisite Blood+Sanguine Bond |   0.0% |   0.0% |   0.0% |  25.0% |  50.0%
    |}]

let%expect_test "loading, validating, and goldfishing all 4 Bracket 3 playgroup pod decks" =
  let catalog = force edh_staples_catalog in
  let pod_decks =
    Deck.all_of_pod_file ~catalog "../../data/playgroup_pod.json" |> Or_error.ok_exn
  in
  (* Also verify seat & commander lookup helpers *)
  let by_seat =
    Deck.of_pod_file ~catalog ~seat:2 "../../data/playgroup_pod.json" |> Or_error.ok_exn
  in
  let by_cmdr =
    Deck.of_pod_file ~catalog ~commander:"Ghyrson" "../../data/playgroup_pod.json"
    |> Or_error.ok_exn
  in
  require_equal (module Deck) by_seat by_cmdr;
  let cfg = { Simulator.default_config with turn_limit = 6 } in
  List.iter pod_decks ~f:(fun (seat_name, deck) ->
      let issues = Deck.validate deck in
      let sum = Deck.summarize deck in
      let rec_game =
        Simulator.run_single_game (module Strategy.Greedy_curve) cfg deck ~seed:42
      in
      print_s
        [%message
          seat_name
            ~deck:deck.name
            ~commander:deck.commander.name
            ~issues:(issues : Deck.Validation_issue.t list)
            ~lands:(sum.lands : int)
            ~ramp:(sum.ramp : int)
            ~draw:(sum.card_draw : int)
            ~interaction:(sum.interaction : int)
            ~cmdr_cast_turn:(rec_game.commander_cast_turn : int option)
            ~t5_mana:(rec_game.turns.(4).mana_available : int)]);
  [%expect {|
    (Seat_0
      (deck      "Zedruu Group Hug & Politics")
      (commander "Zedruu the Greathearted")
      (issues ())
      (lands       34)
      (ramp        15)
      (draw        29)
      (interaction 18)
      (cmdr_cast_turn ())
      (t5_mana 5))
    (Seat_1
      (deck      "Liesa Orzhov Life Manipulation")
      (commander "Liesa, Shroud of Dusk")
      (issues ())
      (lands       34)
      (ramp        11)
      (draw        16)
      (interaction 24)
      (cmdr_cast_turn (3))
      (t5_mana 7))
    (Seat_2
      (deck      "Ghyrson Starn Izzet Pingers")
      (commander "Ghyrson Starn, Kelermorph")
      (issues ())
      (lands       35)
      (ramp        11)
      (draw        23)
      (interaction 27)
      (cmdr_cast_turn (3))
      (t5_mana 4))
    (Seat_3
      (deck      "Golbez Dimir Artifacts")
      (commander "Golbez, Crystal Collector")
      (issues ())
      (lands       33)
      (ramp        13)
      (draw        23)
      (interaction 24)
      (cmdr_cast_turn (2))
      (t5_mana 4))
    |}]

let%expect_test "regressions: partner surplus to mainboard, tight Creature-Elf inline spec, inferred pod warning, and multi-color hold-interaction" =
  (* 1. Partner / multi-commander keeps first commander and moves surplus to mainboard *)
  let partner_raw =
    {|
      Commander:
      1 Aesi, Tyrant of Gyre Strait
      1 Sol Ring

      Deck:
      98 Forest
    |}
  in
  let partner_deck = Deck.of_string ~name:"PartnerSurplus" partner_raw |> Or_error.ok_exn in
  let has_sol_ring_in_main =
    List.exists partner_deck.mainboard ~f:(fun c -> String.equal c.name "Sol Ring")
  in
  (* 2. Tight hyphen inline spec: Creature-Elf parses as Creature with subtype Elf *)
  let tight_raw =
    {|
      Commander: Aesi, Tyrant of Gyre Strait
      1 Tight Elf # {G} | Creature-Elf | mana:G
      98 Forest
    |}
  in
  let tight_deck = Deck.of_string ~name:"TightInline" tight_raw |> Or_error.ok_exn in
  let tight_elf =
    List.find_exn tight_deck.mainboard ~f:(fun c -> String.equal c.name "Tight Elf")
  in
  (* 3. Loading pod deck without --catalog warns with inferred card count *)
  let pod_no_cat =
    Deck.of_pod_file ~seat:0 "../../data/playgroup_pod.json" |> Or_error.ok_exn
  in
  let has_inferred_warning =
    List.exists pod_no_cat.warnings ~f:(fun w ->
        String.is_substring w ~substring:"not found in catalog")
  in
  (* 4. Multi-color hold-interaction pins Choice-before-Any pool preservation *)
  let catalog = force edh_staples_catalog in
  let zedruu =
    Deck.of_pod_file ~catalog ~commander:"Zedruu" "../../data/playgroup_pod.json"
    |> Or_error.ok_exn
  in
  let cfg =
    {
      Simulator.default_config with
      num_games = 300;
      turn_limit = 8;
      base_seed = 42;
      goals = [ Simulator.goal_commander_cast ];
    }
  in
  let zedruu_hold =
    Simulator.simulate ~strategy:(module Strategy.Hold_interaction) ~config:cfg zedruu
  in
  print_s
    [%message
      "goldfish regressions"
        ~partner_total:(Deck.total_cards partner_deck : int)
        ~partner_cmdr:partner_deck.commander.name
        (has_sol_ring_in_main : bool)
        ~partner_warnings:(List.length partner_deck.warnings : int)
        ~tight_elf_is_creature:(Card.is_creature tight_elf : bool)
        ~tight_elf_subtypes:(tight_elf.subtypes : string list)
        ~tight_elf_ramp:(Card.is_ramp tight_elf : bool)
        (has_inferred_warning : bool)
        ~zedruu_hold_cmdr_rate:(Float.round_decimal ~decimal_digits:4 zedruu_hold.commander_cast_rate : float)
        ~zedruu_hold_t5_cmdr_out:(Float.round_decimal ~decimal_digits:4 zedruu_hold.by_turn.(4).commander_out_rate : float)
        ~zedruu_hold_t5_inter_up:(Float.round_decimal ~decimal_digits:4 zedruu_hold.by_turn.(4).interaction_held_rate : float)];
  [%expect {|
    ("goldfish regressions"
      (partner_total         100)
      (partner_cmdr          "Aesi, Tyrant of Gyre Strait")
      (has_sol_ring_in_main  true)
      (partner_warnings      1)
      (tight_elf_is_creature true)
      (tight_elf_subtypes (Elf))
      (tight_elf_ramp          true)
      (has_inferred_warning    true)
      (zedruu_hold_cmdr_rate   0.83)
      (zedruu_hold_t5_cmdr_out 0.4667)
      (zedruu_hold_t5_inter_up 0.6333))
    |}]

let%expect_test "catalog mana sources contribute only their spendable output" =
  let catalog = force edh_staples_catalog in
  let deck =
    Deck.of_pod_file ~catalog ~seat:0 "../../data/playgroup_pod.json" |> Or_error.ok_exn
  in
  let base = Game_state.init_solitaire ~seed:42 deck in
  let available name =
    let source = Card_db.find ~catalog name |> Option.value_exn in
    let state = Game_state.enter_battlefield ~tapped_override:false base 0 source in
    Game_state.potential_mana_pool state 0
  in
  let total name = Mana.Pool.total (available name) in
  require_equal (module Int) 1 (total "Talisman of Creativity");
  require_equal (module Int) 1 (total "Izzet Signet");
  require_equal (module Int) 2 (total "Ancient Tomb");
  require_equal (module Int) 0 (total "Eye of Ugin");
  require_equal (module Int) 0 (total "Imprisoned in the Moon");
  require_equal (module Int) 0 (total "Minimus Containment");
  (* Return a tapped land so the pool measures the Chamber after untapping,
     without any mana floating from the returned land. *)
  let find name = Card_db.find ~catalog name |> Option.value_exn in
  let st = Game_state.enter_battlefield ~tapped_override:true base 0 (find "Forest") in
  let st = Game_state.enter_battlefield st 0 (find "Simic Growth Chamber") in
  require_equal (module Int) 0 (Mana.Pool.total (Game_state.potential_mana_pool st 0));
  let chamber = Game_state.potential_mana_pool (Game_state.start_turn st) 0 in
  require_equal (module Int) 2 (Mana.Pool.total chamber);
  require (Mana.Pool.can_pay chamber (Mana.Cost.of_string_exn "{G}{U}"));
  require (not (Mana.Pool.can_pay chamber (Mana.Cost.of_string_exn "{G}{G}")));
  [%expect {| |}]
;;

let%expect_test "Bracket_eval: goldfish velocity tie-in populates mana & combo clocks" =
  let cat = force edh_staples_catalog in
  let pod = Quadrille_core.Decklist.Pod.of_file "../../data/playgroup_pod.json" |> Or_error.ok_exn in
  let liesa_seat =
    Quadrille_core.Decklist.Pod.select pod ~commander:"Liesa" () |> Or_error.ok_exn
  in
  let sim_config =
    { Bracket_eval.default_sim_config with num_games = 200; turn_limit = 8; base_seed = 42 }
  in
  let report =
    Bracket_eval.evaluate_decklist
      ~catalog:cat
      ~simulate:true
      ~sim_config
      liesa_seat.deck
    |> Or_error.ok_exn
  in
  let vel = Option.value_exn report.velocity in
  let t3_mana_positive =
    Option.value_map vel.turn_3_mana_mean ~default:false ~f:(fun x -> Float.( > ) x 2.5)
  in
  let t5_mana_positive =
    Option.value_map vel.turn_5_mana_mean ~default:false ~f:(fun x -> Float.( > ) x 4.5)
  in
  (* Short turn_limit (-t 3) must leave turn_5_mana_mean = None with no bogus T5 penalty *)
  let short_cfg =
    { Bracket_eval.default_sim_config with num_games = 50; turn_limit = 3; base_seed = 42 }
  in
  let short_report =
    Bracket_eval.evaluate_decklist
      ~catalog:cat
      ~simulate:true
      ~sim_config:short_cfg
      liesa_seat.deck
    |> Or_error.ok_exn
  in
  let short_vel = Option.value_exn short_report.velocity in
  let short_has_t5_signal =
    List.exists short_report.signals ~f:(fun s -> String.equal s.label "Goldfish T5 Mana")
  in
  (* Partner commanders and unknown cards keep honest commanders & coverage under --simulate *)
  let partner_dl =
    Quadrille_core.Decklist.of_string
      ~name:"Partner Sim"
      ("Commander:\n1 Tymna the Weaver\n1 Kraum, Ludevic's Opus\n\nDeck:\n"
       ^ "1 Unknown Homebrew Card XYZ\n1 Sol Ring\n48 Island\n48 Swamp\n")
    |> Or_error.ok_exn
  in
  let partner_report =
    Bracket_eval.evaluate_decklist
      ~catalog:cat
      ~simulate:true
      ~sim_config:short_cfg
      partner_dl
    |> Or_error.ok_exn
  in
  print_s
    [%message
      "bracket velocity eval"
        ~est:(Quadrille_core.Bracket.Tier.short_label report.estimated_bracket)
        ~min:(Quadrille_core.Bracket.Tier.short_label report.minimum_bracket)
        ~num_games:(vel.num_games : int)
        (t3_mana_positive : bool)
        (t5_mana_positive : bool)
        ~combos:(List.length report.two_card_combos : int)
        ~game_changers:(report.game_changers : string list)
        ~short_t5_is_none:(Option.is_none short_vel.turn_5_mana_mean : bool)
        (short_has_t5_signal : bool)
        ~partner_cmdrs:(partner_report.commanders : string list)
        ~partner_coverage_under_1:(Float.( < ) partner_report.metrics.catalog_coverage 1.0 : bool)];
  [%expect {|
    ("bracket velocity eval"
      (est              B4)
      (min              B4)
      (num_games        200)
      (t3_mana_positive true)
      (t5_mana_positive true)
      (combos           1)
      (game_changers ("Bolas's Citadel" Farewell))
      (short_t5_is_none    true)
      (short_has_t5_signal false)
      (partner_cmdrs ("Tymna the Weaver" "Kraum, Ludevic's Opus"))
      (partner_coverage_under_1 true))
    |}]

let%expect_test "multidomain Simulator.run_games bit-identity (domains:4 vs domains:1) with combo goals and Catalog.Snapshot" =
  let catalog = force edh_staples_catalog in
  let liesa =
    Deck.of_pod_file ~catalog ~commander:"Liesa" "../../data/playgroup_pod.json"
    |> Or_error.ok_exn
  in
  let zedruu =
    Deck.of_pod_file ~catalog ~commander:"Zedruu" "../../data/playgroup_pod.json"
    |> Or_error.ok_exn
  in
  let combo_hand_or_play =
    Simulator.parse_goal_spec
      "combo[blood-bond]:Exquisite Blood|Vito, Thorn of the Dusk Rose+Sanguine Bond"
    |> Or_error.ok_exn
  in
  let combo_in_play =
    Simulator.parse_goal_spec "combo-in-play:Exquisite Blood+Sanguine Bond"
    |> Or_error.ok_exn
  in
  let custom_portable_goal : Simulator.goal_predicate =
    {
      name = "lands>=4-and-mana>=6";
      check =
        (fun st ->
          let pid = st.active_player in
          List.length (Game_state.player_lands st pid) >= 4
          && Game_state.total_mana_capacity st pid >= 6);
    }
  in
  (* Non-divisible game count (137) exercises uneven chunk boundaries across 4 domains *)
  let liesa_cfg_1 =
    {
      Simulator.default_config with
      num_games = 137;
      turn_limit = 8;
      base_seed = 777;
      domains = 1;
      goals =
        [
          Simulator.goal_commander_cast;
          combo_hand_or_play;
          combo_in_play;
          custom_portable_goal;
        ];
    }
  in
  let liesa_cfg_4 = { liesa_cfg_1 with domains = 4 } in
  let liesa_greedy_1 =
    Simulator.run_games ~strategy:(module Strategy.Greedy_curve)
      ~config:liesa_cfg_1 liesa
  in
  let liesa_greedy_4 =
    Simulator.run_games ~strategy:(module Strategy.Greedy_curve)
      ~config:liesa_cfg_4 liesa
  in
  let liesa_ramp_1 =
    Simulator.run_games ~strategy:(module Strategy.Ramp_first)
      ~config:liesa_cfg_1 liesa
  in
  let liesa_ramp_4 =
    Simulator.run_games ~strategy:(module Strategy.Ramp_first)
      ~config:liesa_cfg_4 liesa
  in
  let zedruu_cfg_1 =
    {
      Simulator.default_config with
      num_games = 137;
      turn_limit = 8;
      base_seed = 9001;
      domains = 1;
      goals =
        [
          Simulator.goal_commander_cast;
          Simulator.goal_mana_threshold 6;
          Simulator.goal_lands_threshold 5;
          Simulator.goal_permanents 7;
        ];
    }
  in
  let zedruu_cfg_4 = { zedruu_cfg_1 with domains = 4 } in
  let zedruu_hold_1 =
    Simulator.run_games ~strategy:(module Strategy.Hold_interaction)
      ~config:zedruu_cfg_1 zedruu
  in
  let zedruu_hold_4 =
    Simulator.run_games ~strategy:(module Strategy.Hold_interaction)
      ~config:zedruu_cfg_4 zedruu
  in
  let eq_records a b = [%equal: Stats.Game_record.t array] a b in
  require (eq_records liesa_greedy_1 liesa_greedy_4);
  require (eq_records liesa_ramp_1 liesa_ramp_4);
  require (eq_records zedruu_hold_1 zedruu_hold_4);
  (* Verify immutable Catalog.Snapshot crosses [portable] & [contended] via Domain.Safe.spawn *)
  let snap = Quadrille_core.Catalog.Snapshot.of_catalog catalog in
  let query_names =
    [
      "Sol Ring";
      "Liesa, Shroud of Dusk";
      "Exquisite Blood";
      "Sanguine Bond";
      "Zedruu the Greathearted";
      "Nonexistent Card XYZ";
    ]
  in
  let expected_hits =
    List.map query_names ~f:(fun name ->
        Quadrille_core.Catalog.find catalog name)
  in
  let worker : (unit -> Quadrille_core.Catalog.Entry.t option list) @ portable once =
   fun () ->
    List.map query_names ~f:(fun name ->
        Quadrille_core.Catalog.Snapshot.find snap name)
  in
  let h = (Stdlib.Domain.Safe.spawn [@alert "-do_not_spawn_domains"]) worker in
  let domain_hits = Stdlib.Domain.join h in
  let snapshot_matches =
    [%equal: Quadrille_core.Catalog.Entry.t option list] expected_hits domain_hits
  in
  require snapshot_matches;
  let combo_hits =
    Array.count liesa_greedy_4 ~f:(fun r ->
        List.exists r.goals_reached ~f:(fun (name, turn_opt) ->
            String.equal name "blood-bond" && Option.is_some turn_opt))
  in
  print_s
    [%message
      "multidomain parity"
        ~liesa_greedy_identical:(eq_records liesa_greedy_1 liesa_greedy_4 : bool)
        ~liesa_ramp_identical:(eq_records liesa_ramp_1 liesa_ramp_4 : bool)
        ~zedruu_hold_identical:(eq_records zedruu_hold_1 zedruu_hold_4 : bool)
        ~liesa_games:(Array.length liesa_greedy_4 : int)
        ~zedruu_games:(Array.length zedruu_hold_4 : int)
        ~combo_hits_positive:(combo_hits > 0 : bool)
        ~snapshot_size_matches:
          (Int.equal
             (Quadrille_core.Catalog.size catalog)
             (Quadrille_core.Catalog.Snapshot.size snap)
            : bool)
        (snapshot_matches : bool)];
  [%expect {|
    ("multidomain parity"
      (liesa_greedy_identical true)
      (liesa_ramp_identical   true)
      (zedruu_hold_identical  true)
      (liesa_games            137)
      (zedruu_games           137)
      (combo_hits_positive    true)
      (snapshot_size_matches  true)
      (snapshot_matches       true))
    |}]

let%test_unit "all ten color pairs in each dual land cycle match the built-in catalog" =
  (* Read raw entries. Loading an overlay with a fallback hides missing rows. *)
  let read path = Sexp.load_sexps path |> List.map ~f:Card.t_of_sexp in
  let abilities (card : Card.t) = List.sort card.abilities ~compare:Card.Ability.compare in
  let check (card : Card.t) =
    let builtin = Card_db.find card.name |> Option.value_exn ~message:card.name in
    if not (List.equal Card.Ability.equal (abilities builtin) (abilities card))
    then raise_s [%message "Mismatched land" (card : Card.t) (builtin : Card.t)]
  in
  List.iter (read "land_catalog.sexp") ~f:check;
  let entries = read "../../catalogs/edh_staples.sexp" in
  let cycle matches =
    let pairs =
      List.filter_map entries ~f:(fun card ->
        if not (List.exists card.abilities ~f:matches) then None
        else (
          check card;
          let colors =
            Card.mana_productions card
            |> List.concat_map ~f:(fun (production, _) -> Mana.Production.colors production)
            |> List.dedup_and_sort ~compare:Mana.Color.compare
          in
          [%test_eq: int] (List.length colors) 2;
          Some colors))
    in
    [%test_eq: int] (List.length pairs) 10;
    assert (not (List.contains_dup pairs ~compare:[%compare: Mana.Color.t list]))
  in
  cycle (function Enters_tapped_after 2 -> true | _ -> false);
  cycle (function Enters_tapped_unless_reveal [ _; _ ] -> true | _ -> false);
  cycle (function Return_land_on_entry -> true | _ -> false)
;;

let check_land_catalogs test =
  let overlay = force edh_staples_catalog in
  let compiled = Card_db.load_sexp_catalog "land_catalog.sexp" |> Or_error.ok_exn in
  List.iter [ Card_db.default_catalog; overlay; compiled ] ~f:(fun catalog ->
    let find name = Card_db.find ~catalog name |> Option.value_exn in
    let deck : Deck.t =
      { name = "Land entry"
      ; commander = Card.make ~name:"Test commander" ~card_types:[ Creature ] ()
      ; mainboard = List.init 10 ~f:(fun _ -> find "Island")
      ; warnings = []
      }
    in
    let empty = Game_state.init_solitaire ~seed:42 deck in
    let hand cards = Game_state.update_player empty 0 ~f:(fun p -> { p with hand = cards }) in
    test find hand)
;;

let%test_unit "Ancient Tomb produces two colorless mana in all land catalogs" =
  check_land_catalogs (fun find _ ->
    match Card.mana_productions (find "Ancient Tomb") with
    | [ Colorless, 2 ] -> ()
    | _ -> failwith "Ancient Tomb must produce {C}{C}")
;;

let%test_unit "goldfish fast lands and Snarls check the battlefield and hand at entry" =
  check_land_catalogs (fun find hand ->
    let tapped st name =
      let st = Game_state.play_land_from_hand st 0 0 |> Option.value_exn in
      let permanent = List.last_exn (Game_state.player_lands st 0) in
      assert (String.equal permanent.card.name name);
      permanent.tapped
    in
    let shores = find "Darkslick Shores" in
    List.iter [ 0; 2; 3; 4 ] ~f:(fun count ->
      let st = Fn.apply_n_times ~n:count (fun st ->
        Game_state.enter_battlefield st 0 (find "Island")) (hand [ shores ]) in
      assert (Bool.equal (tapped st shores.name) (count > 2)));
    let snarl = find "Frostboil Snarl" in
    List.iter
      [ "Mountain", false; "Island", false; "Steam Vents", false
      ; "Forest", true; "Izzet Boilerworks", true ]
      ~f:(fun (other, expected) ->
        assert (Bool.equal (tapped (hand [ snarl; find other ]) snarl.name) expected));
    assert (tapped (hand [ snarl ]) snarl.name))
;;

let%test_unit "goldfish Boilerworks bounces one land and provides exactly blue plus red" =
  check_land_catalogs (fun find hand ->
    let permanent = find "Izzet Boilerworks" in
    let play st = Game_state.play_land_from_hand st 0 0 |> Option.value_exn in
    let alone = play (hand [ permanent ]) in
    assert (List.is_empty (Game_state.player_lands alone 0));
    assert (String.equal (List.hd_exn (Game_state.player alone 0).hand).name permanent.name);
    assert (not (Game_state.can_play_land alone 0));
    let island = find "Island" in
    let with_land = Game_state.enter_battlefield (hand [ permanent ]) 0 island in
    let st = play with_land in
    let in_play = Game_state.player_lands st 0 in
    assert (List.length in_play = 1 && (List.hd_exn in_play).tapped);
    assert (String.equal (List.hd_exn (Game_state.player st 0).hand).name island.name);
    assert (Game_state.total_mana_capacity st 0 = 2);
    let can_pay st cost =
      Mana.Pool.can_pay (Game_state.potential_mana_pool st 0) (Mana.Cost.of_string_exn cost)
    in
    assert (can_pay st "{U}" && not (can_pay st "{U}{R}"));
    let st = Game_state.start_turn st in
    assert (can_pay st "{U}{R}" && not (can_pay st "{U}{U}") && not (can_pay st "{R}{R}")))
;;

let%test_unit "a ramp spell can force tapped entry but cannot override a land's own condition" =
  check_land_catalogs (fun find hand ->
    let fetched ~tapped ~name =
      let spell =
        Card.make ~name:"Find a land" ~card_types:[ Sorcery ]
          ~abilities:[ Ramp { lands_fetched = 1; tapped; basic_only = false; to_hand = 0 } ] ()
      in
      let st = Game_state.update_player (hand [ spell ]) 0 ~f:(fun p ->
        { p with library = [ find name ] }) in
      let st = Game_state.cast_from_hand st 0 0 |> Option.value_exn in
      (List.hd_exn (Game_state.player_lands st 0)).tapped
    in
    assert (fetched ~tapped:false ~name:"Frostboil Snarl");
    assert (fetched ~tapped:false ~name:"Temple of Mystery");
    assert (not (fetched ~tapped:false ~name:"Island"));
    assert (fetched ~tapped:true ~name:"Island"))
;;

let%test_unit "solitaire avoids first-turn Boilerworks when it could keep a land in play" =
  check_land_catalogs (fun find hand ->
    let st = hand [ find "Izzet Boilerworks"; find "Island" ] in
    assert (Option.equal Int.equal (Strategy.Greedy_curve.choose_land_drop st) (Some 1)))
;;

let%test_unit "Boilerworks returns the tapped land and cannot float mana from it" =
  check_land_catalogs (fun find hand ->
    let st = hand [ find "Izzet Boilerworks" ] in
    let st = Game_state.enter_battlefield st 0 (find "Island") in
    let st = Game_state.enter_battlefield ~tapped_override:true st 0 (find "Mountain") in
    let st = Game_state.play_land_from_hand st 0 0 |> Option.value_exn in
    assert (String.equal (List.hd_exn (Game_state.player st 0).hand).name "Mountain");
    let pool = Game_state.potential_mana_pool st 0 in
    assert (Mana.Pool.can_pay pool (Mana.Cost.of_string_exn "{U}"));
    assert (not (Mana.Pool.can_pay pool (Mana.Cost.of_string_exn "{R}"))))
;;

let%test_unit "goldfish choice-mana tapping preserves pool precedence for follow-up spells" =
  let ub_dual =
    Card.make ~name:"UB Dual" ~card_types:[ Land ]
      ~abilities:[ Mana_producer { produces = Choice [ Blue; Black ]; amount = 1 } ] ()
  in
  let ur_dual_2 =
    Card.make ~name:"UR Double" ~card_types:[ Land ]
      ~abilities:[ Mana_producer { produces = Choice [ Blue; Red ]; amount = 2 } ] ()
  in
  let spell_1u =
    Card.make ~name:"Spell 1U" ~mana_cost:(Mana.Cost.of_string_exn "{1}{U}")
      ~card_types:[ Sorcery ] ()
  in
  let spell_r =
    Card.make ~name:"Spell R" ~mana_cost:(Mana.Cost.of_string_exn "{R}")
      ~card_types:[ Sorcery ] ()
  in
  let deck : Deck.t =
    { name = "Choice precedence"
    ; commander = Card.make ~name:"Cmdr" ~card_types:[ Creature ] ()
    ; mainboard = [ ub_dual; ur_dual_2; spell_1u; spell_r ]
    ; warnings = []
    }
  in
  let st = Game_state.init_solitaire ~seed:1 deck in
  let st = Game_state.enter_battlefield ~tapped_override:false st 0 ub_dual in
  let st = Game_state.enter_battlefield ~tapped_override:false st 0 ur_dual_2 in
  let st =
    Game_state.update_player st 0 ~f:(fun p -> { p with hand = [ spell_1u; spell_r ] })
  in
  let st = Game_state.cast_from_hand st 0 0 |> Option.value_exn in
  (* Paying {1}{U} must spend the earlier UB dual + one UR mana, leaving one {U}/{R} floating
     so the follow-up {R} spell remains castable. *)
  assert (Option.is_some (Game_state.cast_from_hand st 0 0))
;;

open! Core
open Quadrille_protocol
open Quadrille_rules
open Quadrille_pod

let make_land ~col name : Card.Oracle_card.t =
  { name
  ; mana_cost = Card.Mana_cost.zero
  ; types = [ Land ]
  ; is_legendary = false
  ; color_identity = [ col ]
  ; oracle_text = sprintf "{T}: Add %s." (Card.Color.to_symbol col)
  ; power = None
  ; toughness = None
  ; keywords = []
  ; effect_spec = Basic_or_dual_land [ col ]
  }
;;

let make_creature ?(generic = 2) ?(colored = []) ?(keywords = []) ~p ~t name
  : Card.Oracle_card.t
  =
  { name
  ; mana_cost = Card.Mana_cost.make ~generic colored
  ; types = [ Creature ]
  ; is_legendary = false
  ; color_identity = colored
  ; oracle_text = ""
  ; power = Some p
  ; toughness = Some t
  ; keywords
  ; effect_spec = Vanilla_creature
  }
;;

let sol_ring : Card.Oracle_card.t =
  { name = "Sol Ring"
  ; mana_cost = Card.Mana_cost.make ~generic:1 []
  ; types = [ Artifact ]
  ; is_legendary = false
  ; color_identity = []
  ; oracle_text = "{T}: Add {C}{C}."
  ; power = None
  ; toughness = None
  ; keywords = []
  ; effect_spec = Mana_rock { produces = []; amount = 2 }
  }
;;

let arcane_signet : Card.Oracle_card.t =
  { name = "Arcane Signet"
  ; mana_cost = Card.Mana_cost.make ~generic:2 []
  ; types = [ Artifact ]
  ; is_legendary = false
  ; color_identity = []
  ; oracle_text = "{T}: Add one mana of any color in your commander's color identity."
  ; power = None
  ; toughness = None
  ; keywords = []
  ; effect_spec = Mana_rock { produces = [ W; U; B; R; G ]; amount = 1 }
  }
;;

let command_tower : Card.Oracle_card.t =
  { name = "Command Tower"
  ; mana_cost = Card.Mana_cost.zero
  ; types = [ Land ]
  ; is_legendary = false
  ; color_identity = []
  ; oracle_text = "{T}: Add one mana of any color in your commander's color identity."
  ; power = None
  ; toughness = None
  ; keywords = []
  ; effect_spec = Basic_or_dual_land [ W; U; B; R; G ]
  }
;;

let azorius_signet ~amount : Card.Oracle_card.t =
  { name = "Azorius Signet"
  ; mana_cost = Card.Mana_cost.make ~generic:2 []
  ; types = [ Artifact ]
  ; is_legendary = false
  ; color_identity = [ W; U ]
  ; oracle_text = "{1}, {T}: Add {W}{U}."
  ; power = None
  ; toughness = None
  ; keywords = []
  ; effect_spec = Mana_rock { produces = [ W; U ]; amount }
  }
;;

let izzet_signet : Card.Oracle_card.t =
  { name = "Izzet Signet"
  ; mana_cost = Card.Mana_cost.make ~generic:2 []
  ; types = [ Artifact ]
  ; is_legendary = false
  ; color_identity = [ U; R ]
  ; oracle_text = "{1}, {T}: Add {U}{R}."
  ; power = None
  ; toughness = None
  ; keywords = []
  ; effect_spec = Mana_rock { produces = [ R; U ]; amount = 1 }
  }
;;

let counterspell : Card.Oracle_card.t =
  { name = "Counterspell"
  ; mana_cost = Card.Mana_cost.make [ U; U ]
  ; types = [ Instant ]
  ; is_legendary = false
  ; color_identity = [ U ]
  ; oracle_text = "Counter target spell."
  ; power = None
  ; toughness = None
  ; keywords = []
  ; effect_spec = Counter_target_spell { noncreature_only = false }
  }
;;

let wrath_of_god : Card.Oracle_card.t =
  { name = "Wrath of God"
  ; mana_cost = Card.Mana_cost.make ~generic:2 [ W; W ]
  ; types = [ Sorcery ]
  ; is_legendary = false
  ; color_identity = [ W ]
  ; oracle_text = "Destroy all creatures. They can't be regenerated."
  ; power = None
  ; toughness = None
  ; keywords = []
  ; effect_spec = Board_wipe_creatures
  }
;;

let make_perm
  ~id
  ~controller
  ?owner
  ?(is_commander = false)
  ?(is_token = false)
  ?(tapped = false)
  oracle
  : Card.Permanent_view.t
  =
  { instance_id = Ids.Card_instance_id.of_int id
  ; oracle
  ; owner = Option.value owner ~default:controller
  ; controller
  ; is_commander
  ; is_token
  ; tapped
  ; prepared_spell = None
  ; rules_status = None
  ; evaluated_mana = None
  ; summoning_sick = false
  ; plus_one_counters = 0
  ; damage_marked = 0
  }
;;

let make_player
  ~seat
  ?(alive = true)
  ?(life = 40)
  ?(hand_count = 4)
  ?(library_count = 85)
  ?(graveyard_top_cards = [])
  ?(open_mana_sources = 4)
  ?(floating_mana = [])
  ?(command_zone = [])
  ()
  : View.Public_player_summary.t
  =
  { seat
  ; deck_name = "Test"
  ; alive
  ; life
  ; hand_count
  ; library_count
  ; graveyard_top =
      List.map graveyard_top_cards ~f:(fun (c : Card.Oracle_card.t) -> c.name)
  ; graveyard_top_cards
  ; command_zone
  ; commander_color_identity = []
  ; has_commander_identity = false
  ; commander_casts = []
  ; emblems = []
  ; rules_status = None
  ; commander_damage_taken = []
  ; open_mana_sources
  ; floating_mana
  }
;;

let make_view
  ?(turn = 4)
  ?(battlefield = [])
  ?(my_hand = [])
  ?(privately_revealed_to_me = [])
  ?(revealed_card_zones = [])
  ~players
  ()
  : View.Seat_view.t
  =
  { game_id = Ids.Game_id.of_int 42
  ; for_seat = Seat_0
  ; turn
  ; active_seat = Seat_0
  ; priority_seat = Seat_0
  ; phase = Precombat_main
  ; players
  ; battlefield
  ; stack = []
  ; my_hand
  ; privately_revealed_to_me
  ; revealed_card_zones
  ; recent_talk = []
  ; recent_public_log = []
  }
;;

let%expect_test "Bot_belief: exact hypergeometric bounds, Bayesian open-mana update, \
                 private reveals, and end-to-end play-around decision"
  =
  (* 1. Hypergeometric exact boundaries *)
  let p0 = Bot_belief.hypergeometric_at_least_one ~population:90 ~successes:0 ~draws:5 in
  let p_cert =
    Bot_belief.hypergeometric_at_least_one ~population:10 ~successes:4 ~draws:7
  in
  let p_mid =
    Bot_belief.hypergeometric_at_least_one ~population:92 ~successes:8 ~draws:4
  in
  printf
    "hg: zero=%.2f certain=%.2f mid_in_range=%b\n"
    p0
    p_cert
    Float.(p_mid > 0.25 && p_mid < 0.40);
  (* 2. Blue opponent tapped out vs holding 2 Islands open vs privately revealed
     Counterspell in hand *)
  let island = make_land ~col:U "Island" in
  let plains = make_land ~col:W "Plains" in
  let forest = make_land ~col:G "Forest" in
  let players_u ~s1_open =
    [ make_player ~seat:Seat_0 ~open_mana_sources:5 ()
    ; make_player ~seat:Seat_1 ~hand_count:4 ~open_mana_sources:s1_open ()
    ; make_player ~seat:Seat_2 ~hand_count:4 ~open_mana_sources:0 ()
    ; make_player ~seat:Seat_3 ~hand_count:4 ~open_mana_sources:0 ()
    ]
  in
  let v_tapped =
    make_view
      ~players:(players_u ~s1_open:0)
      ~battlefield:
        [ make_perm ~id:1 ~controller:Seat_1 ~tapped:true island
        ; make_perm ~id:2 ~controller:Seat_1 ~tapped:true island
        ]
      ()
  in
  let v_open =
    make_view
      ~players:(players_u ~s1_open:2)
      ~battlefield:
        [ make_perm ~id:1 ~controller:Seat_1 ~tapped:false island
        ; make_perm ~id:2 ~controller:Seat_1 ~tapped:false island
        ]
      ()
  in
  let cs_id = Ids.Card_instance_id.of_int 99 in
  let v_revealed =
    { v_open with
      privately_revealed_to_me =
        [ Seat_1, { instance_id = cs_id; oracle = counterspell } ]
    ; revealed_card_zones = [ cs_id, Hand ]
    }
  in
  let b_tapped = Bot_belief.infer v_tapped in
  let b_open = Bot_belief.infer v_open in
  let b_rev = Bot_belief.infer v_revealed in
  let s1_open_belief = Map.find_exn b_open.opponents Seat_1 in
  let role_sum = List.sum (module Float) s1_open_belief.unseen_role_weights ~f:snd in
  printf
    "cs_prob: tapped=%.2f open_gt_tapped=%b revealed=%.2f weights_sum_1=%b\n"
    b_tapped.max_counterspell_prob
    Float.(b_open.max_counterspell_prob > 0.35)
    b_rev.max_counterspell_prob
    Float.(abs (role_sum -. 1.0) < 1e-6);
  (* 3. Mono-green commander with Forest + Command Tower NEVER inflates identity to blue *)
  let mono_g_cmd =
    { (make_creature ~generic:2 ~colored:[ G; G ] ~p:4 ~t:4 "Green Warden") with
      is_legendary = true
    }
  in
  let v_mono_g =
    make_view
      ~players:
        [ make_player ~seat:Seat_0 ~open_mana_sources:4 ()
        ; make_player
            ~seat:Seat_1
            ~hand_count:5
            ~open_mana_sources:2
            ~command_zone:
              [ { instance_id = Ids.Card_instance_id.of_int 500; oracle = mono_g_cmd } ]
            ()
        ; make_player ~seat:Seat_2 ~hand_count:4 ~open_mana_sources:0 ()
        ; make_player ~seat:Seat_3 ~hand_count:4 ~open_mana_sources:0 ()
        ]
      ~battlefield:
        [ make_perm ~id:1 ~controller:Seat_1 forest
        ; make_perm ~id:2 ~controller:Seat_1 command_tower
        ]
      ()
  in
  let b_mono_g = Bot_belief.infer v_mono_g in
  let s1_g = Map.find_exn b_mono_g.opponents Seat_1 in
  printf
    "mono_g_cmd_tower: colors_only_g=%b cs_prob=%.2f\n"
    (Card.Color.Set.equal s1_g.inferred_colors (Card.Color.Set.singleton G))
    s1_g.p_counterspell;
  (* 4. Soundness of wipe probability: wrong-color known Wrath vs empty-hand topdeck vs
     late-game unseen-pool shrinkage. *)
  let wrath_id = Ids.Card_instance_id.of_int 88 in
  let v_wrong_color_only =
    make_view
      ~players:
        [ make_player ~seat:Seat_0 ~open_mana_sources:4 ()
        ; make_player ~seat:Seat_1 ~hand_count:1 ~open_mana_sources:3 ()
        ; make_player ~seat:Seat_2 ~hand_count:0 ~library_count:0 ~open_mana_sources:0 ()
        ; make_player ~seat:Seat_3 ~hand_count:0 ~library_count:0 ~open_mana_sources:0 ()
        ]
      ~battlefield:
        [ make_perm ~id:1 ~controller:Seat_1 island
        ; make_perm ~id:2 ~controller:Seat_1 island
        ; make_perm ~id:3 ~controller:Seat_1 island
        ]
      ~privately_revealed_to_me:
        [ Seat_1, { instance_id = wrath_id; oracle = wrath_of_god } ]
      ~revealed_card_zones:[ wrath_id, Hand ]
      ()
  in
  let v_wrong_color_wrath =
    make_view
      ~players:
        [ make_player ~seat:Seat_0 ~open_mana_sources:4 ()
        ; make_player ~seat:Seat_1 ~hand_count:4 ~open_mana_sources:3 ()
        ; make_player ~seat:Seat_2 ~hand_count:4 ~open_mana_sources:0 ()
        ; make_player ~seat:Seat_3 ~hand_count:4 ~open_mana_sources:0 ()
        ]
      ~battlefield:
        [ make_perm ~id:1 ~controller:Seat_1 island
        ; make_perm ~id:2 ~controller:Seat_1 island
        ; make_perm ~id:3 ~controller:Seat_1 island
        ]
      ~privately_revealed_to_me:
        [ Seat_1, { instance_id = wrath_id; oracle = wrath_of_god } ]
      ~revealed_card_zones:[ wrath_id, Hand ]
      ()
  in
  let v_empty_hand_plains =
    make_view
      ~players:
        [ make_player ~seat:Seat_0 ~open_mana_sources:4 ()
        ; make_player ~seat:Seat_1 ~hand_count:0 ~library_count:85 ~open_mana_sources:4 ()
        ; make_player ~seat:Seat_2 ~hand_count:0 ~library_count:0 ~open_mana_sources:0 ()
        ; make_player ~seat:Seat_3 ~hand_count:0 ~library_count:0 ~open_mana_sources:0 ()
        ]
      ~battlefield:
        [ make_perm ~id:1 ~controller:Seat_1 plains
        ; make_perm ~id:2 ~controller:Seat_1 plains
        ; make_perm ~id:3 ~controller:Seat_1 plains
        ; make_perm ~id:4 ~controller:Seat_1 plains
        ]
      ()
  in
  let b_wrong_only = Bot_belief.infer v_wrong_color_only in
  let b_wrong_wrath = Bot_belief.infer v_wrong_color_wrath in
  let b_empty_plains = Bot_belief.infer v_empty_hand_plains in
  let p_wrong_multi =
    (Map.find_exn b_wrong_wrath.opponents Seat_1).p_board_wipe_next_turn
  in
  let p_empty_wipe =
    (Map.find_exn b_empty_plains.opponents Seat_1).p_board_wipe_next_turn
  in
  let v_late_game =
    make_view
      ~turn:12
      ~players:
        [ make_player ~seat:Seat_0 ~open_mana_sources:6 ()
        ; make_player ~seat:Seat_1 ~hand_count:2 ~library_count:8 ~open_mana_sources:4 ()
        ; make_player ~seat:Seat_2 ~hand_count:0 ~library_count:0 ~open_mana_sources:0 ()
        ; make_player ~seat:Seat_3 ~hand_count:0 ~library_count:0 ~open_mana_sources:0 ()
        ]
      ~battlefield:
        [ make_perm ~id:1 ~controller:Seat_1 island
        ; make_perm ~id:2 ~controller:Seat_1 island
        ]
      ()
  in
  let b_late = Bot_belief.infer v_late_game in
  let p_late_cs = (Map.find_exn b_late.opponents Seat_1).p_counterspell in
  printf
    "wipe_soundness: wrong_color_only=%.2f wrong_color_multi_lt15=%b \
     empty_hand_topdeck_gt0=%b late_cs_lt1=%b\n"
    (Map.find_exn b_wrong_only.opponents Seat_1).p_board_wipe_next_turn
    Float.(p_wrong_multi < 0.15)
    Float.(p_empty_wipe > 0.0)
    Float.(p_late_cs < 1.0);
  (* 5. End-to-end decision test: 3 friendly creatures + revealed castable Wrath of God
     with [Pass; Extra Bear] -> risk-enabled holds back (Pass), risk-disabled casts Bear! *)
  let my_bear = make_creature ~p:3 ~t:3 "Extra Bear" in
  let v_wipe =
    make_view
      ~players:
        [ make_player ~seat:Seat_0 ~open_mana_sources:4 ()
        ; make_player ~seat:Seat_1 ~hand_count:6 ~open_mana_sources:4 ()
        ; make_player ~seat:Seat_2 ~hand_count:4 ~open_mana_sources:0 ()
        ; make_player ~seat:Seat_3 ~hand_count:4 ~open_mana_sources:0 ()
        ]
      ~battlefield:
        [ make_perm ~id:10 ~controller:Seat_0 (make_creature ~p:3 ~t:3 "B1")
        ; make_perm ~id:11 ~controller:Seat_0 (make_creature ~p:3 ~t:3 "B2")
        ; make_perm ~id:12 ~controller:Seat_0 (make_creature ~p:3 ~t:3 "B3")
        ; make_perm ~id:20 ~controller:Seat_1 plains
        ; make_perm ~id:21 ~controller:Seat_1 plains
        ; make_perm ~id:22 ~controller:Seat_1 plains
        ; make_perm ~id:23 ~controller:Seat_1 plains
        ]
      ~my_hand:[ { instance_id = Ids.Card_instance_id.of_int 30; oracle = my_bear } ]
      ~privately_revealed_to_me:
        [ Seat_1, { instance_id = wrath_id; oracle = wrath_of_god } ]
      ~revealed_card_zones:[ wrath_id, Hand ]
      ()
  in
  let cast_extra : Action.Legal_choice.t =
    Cast_spell
      { card_id = Ids.Card_instance_id.of_int 30
      ; card_name = "Extra Bear"
      ; from_command_zone = false
      ; effective_mana_value = 2
      ; target = None
      }
  in
  let prompt = Action.Prompt_kind.Priority [ Pass; cast_extra ] in
  let act_with_risk =
    Heuristic_agent.decide_sync
      ~use_analytical_risk:true
      ~persona:Politician
      ~ledger:(Table_talk.Social_ledger.empty ~self:Seat_0)
      ~view:v_wipe
      ~prompt
      ~retry_error:None
      ()
  in
  let act_no_risk =
    Heuristic_agent.decide_sync
      ~use_analytical_risk:false
      ~persona:Politician
      ~ledger:(Table_talk.Social_ledger.empty ~self:Seat_0)
      ~view:v_wipe
      ~prompt
      ~retry_error:None
      ()
  in
  let is_pass = function
    | Action.Pass _ | Action.Choose_legal_index { index = 0; _ } -> true
    | _ -> false
  in
  let is_cast_bear = function
    | Action.Choose_legal_index { index = 1; _ } -> true
    | _ -> false
  in
  printf
    "overextend_decision: with_risk_passes=%b no_risk_casts=%b\n"
    (is_pass act_with_risk)
    (is_cast_bear act_no_risk);
  [%expect
    {|
    hg: zero=0.00 certain=1.00 mid_in_range=true
    cs_prob: tapped=0.00 open_gt_tapped=true revealed=1.00 weights_sum_1=true
    mono_g_cmd_tower: colors_only_g=true cs_prob=0.00
    wipe_soundness: wrong_color_only=0.00 wrong_color_multi_lt15=true empty_hand_topdeck_gt0=true late_cs_lt1=true
    overextend_decision: with_risk_passes=true no_risk_casts=true
    |}]
;;

let%expect_test "Bot_belief Cr_engine regressions: Courser library-top reveal provenance \
                 and unprimed Izzet Signet open mana"
  =
  (* 1. Courser of Kruphix + 2 Islands + Counterspell on TOP of Seat_1's library: must
        keep unknown_hand_count=7, revealed_hand_cards=[], revealed_library_top=Some CS,
        and p_counterspell strictly < 1.0! *)
  let eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 701)
      ~seed:11
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng true;
  let courser : Card.Oracle_card.t =
    { name = "Courser of Kruphix"
    ; mana_cost = Card.Mana_cost.make ~generic:1 [ G; G ]
    ; types = [ Enchantment; Creature ]
    ; is_legendary = false
    ; color_identity = [ G ]
    ; oracle_text = "Play with the top card of your library revealed."
    ; power = Some 2
    ; toughness = Some 4
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
  in
  let island = make_land ~col:U "Island" in
  ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 courser);
  ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 island);
  ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 island);
  ignore (Cr_engine.Inspect.put_on_top_of_library eng ~owner:Seat_1 counterspell);
  Cr_engine.invariant eng;
  Cr_engine.Inspect.check_hidden_info_invariant eng;
  let view = Cr_engine.project_for_seat eng Seat_0 in
  let belief = Bot_belief.infer view in
  let s1 = Map.find_exn belief.opponents Seat_1 in
  printf
    "courser_top: unknown_hand=%d rev_hand=%d rev_lib_top=%s cs_lt_1=%b\n"
    s1.unknown_hand_count
    (List.length s1.revealed_hand_cards)
    (Option.value_map s1.revealed_library_top ~default:"none" ~f:(fun c -> c.oracle.name))
    Float.(s1.p_counterspell < 1.0);
  (* 2. Unprimed Izzet Signet alone on Seat_1's battlefield: engine reports 0 open mana,
     belief MUST NOT override it upward and MUST report p_counterspell = 0.00! *)
  let eng2 =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 702)
      ~seed:12
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng2 true;
  ignore (Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_1 izzet_signet);
  Cr_engine.invariant eng2;
  let view2 = Cr_engine.project_for_seat eng2 Seat_0 in
  let belief2 = Bot_belief.infer view2 in
  let s1_sig = Map.find_exn belief2.opponents Seat_1 in
  printf
    "unprimed_signet: open_mana=%d cs_prob=%.2f\n"
    s1_sig.open_mana_sources
    s1_sig.p_counterspell;
  [%expect
    {|
    courser_top: unknown_hand=7 rev_hand=0 rev_lib_top=Counterspell cs_lt_1=true
    unprimed_signet: open_mana=0 cs_prob=0.00
    |}]
;;

let%expect_test "Bot_mulligan: Signet mana exactness, cumulative paid mulligan depth, \
                 color screw, fast-mana 1-lander, London bottoming, colorless prior, and \
                 Cr_engine opening"
  =
  let plains = make_land ~col:W "Plains" in
  let island = make_land ~col:U "Island" in
  let forest = make_land ~col:G "Forest" in
  (* 0. Exact Signet payment tests matching Astra's Cycle 1 counterexamples *)
  let cost_wu = Card.Mana_cost.make [ W; U ] in
  let cost_uu = Card.Mana_cost.make [ U; U ] in
  let sig_amt1 = azorius_signet ~amount:1 in
  let sig_amt2 = azorius_signet ~amount:2 in
  printf
    "signet_pay: forest_amt1_wu=%b forest_amt2_wu=%b island_amt2_uu=%b\n"
    (Bot_mulligan.For_testing.can_pay_from_oracles [ forest; sig_amt1 ] cost_wu)
    (Bot_mulligan.For_testing.can_pay_from_oracles [ forest; sig_amt2 ] cost_wu)
    (Bot_mulligan.For_testing.can_pay_from_oracles [ island; sig_amt2 ] cost_uu);
  let uu_spell = make_creature ~generic:0 ~colored:[ U; U ] ~p:2 ~t:2 "Blue Mage" in
  let u_2drop = make_creature ~generic:1 ~colored:[ U ] ~p:2 ~t:2 "Sea Sprite" in
  let u_3drop = make_creature ~generic:2 ~colored:[ U ] ~p:3 ~t:3 "Sky Drake" in
  let u_4drop = make_creature ~generic:3 ~colored:[ U ] ~p:4 ~t:4 "Cloud Giant" in
  let clunky_8 = make_creature ~generic:6 ~colored:[ U; U ] ~p:7 ~t:7 "Leviathan" in
  let azorius_cmd =
    { (make_creature ~generic:2 ~colored:[ W; U ] ~p:3 ~t:4 "Azorius Commander") with
      is_legendary = true
    }
  in
  let balanced_deck =
    List.init 18 ~f:(fun _ -> island)
    @ List.init 18 ~f:(fun _ -> plains)
    @ [ sol_ring; arcane_signet ]
    @ List.init 20 ~f:(fun _ -> u_2drop)
    @ List.init 20 ~f:(fun _ -> u_3drop)
    @ List.init 15 ~f:(fun _ -> u_4drop)
    @ List.init 6 ~f:(fun _ -> clunky_8)
  in
  let mk_hand_view ~cmd cards =
    let hand_entries =
      List.mapi cards ~f:(fun i o : View.Hand_card_view.t ->
        { instance_id = Ids.Card_instance_id.of_int (100 + i); oracle = o })
    in
    let ids = List.map hand_entries ~f:(fun c -> c.instance_id) in
    let view =
      make_view
        ~turn:1
        ~players:
          [ make_player
              ~seat:Seat_0
              ~hand_count:(List.length cards)
              ~library_count:(99 - List.length cards)
              ~command_zone:
                [ { instance_id = Ids.Card_instance_id.of_int 999; oracle = cmd } ]
              ()
          ; make_player ~seat:Seat_1 ()
          ; make_player ~seat:Seat_2 ()
          ; make_player ~seat:Seat_3 ()
          ]
        ~my_hand:hand_entries
        ()
    in
    view, ids
  in
  (* 1. Color-screwed hand: 3 Plains + 4 {U}{U} spells -> MUST MULLIGAN (free first mull)! *)
  let v_screw, ids_screw =
    mk_hand_view
      ~cmd:azorius_cmd
      [ plains; plains; plains; uu_spell; uu_spell; uu_spell; clunky_8 ]
  in
  let eval_screw_1 =
    Bot_mulligan.evaluate_opening_hand
      ~known_deck:balanced_deck
      ~next_mulligan_free:true
      v_screw
      ~mulligans_taken:0
      ~bottom_if_keep:0
      ~can_mulligan:true
      ~hand_card_ids:ids_screw
  in
  let eval_screw_2 =
    Bot_mulligan.evaluate_opening_hand
      ~known_deck:balanced_deck
      ~next_mulligan_free:true
      v_screw
      ~mulligans_taken:0
      ~bottom_if_keep:0
      ~can_mulligan:true
      ~hand_card_ids:ids_screw
  in
  assert (Bot_mulligan.Hand_evaluation.equal eval_screw_1 eval_screw_2);
  (* 2. Paid mulligan depth regression: a 6-card hand after 2 mulligans (bottom_if_keep =
     0 because bottoming already happened) MUST evaluate mulliganing as bottoming 2 cards
     (strictly lower expected_mull_ev than a 7-card post-free mulligan that bottoms 1),
     and keeps a solid 6-card hand! *)
  let v_mull1_7, ids_mull1_7 =
    mk_hand_view
      ~cmd:azorius_cmd
      [ island; island; plains; u_3drop; u_4drop; u_4drop; clunky_8 ]
  in
  let eval_mull1_7 =
    Bot_mulligan.evaluate_opening_hand
      ~known_deck:balanced_deck
      ~next_mulligan_free:false
      v_mull1_7
      ~mulligans_taken:1
      ~bottom_if_keep:0
      ~can_mulligan:true
      ~hand_card_ids:ids_mull1_7
  in
  let v_mull6, ids_mull6 =
    mk_hand_view ~cmd:azorius_cmd [ island; island; plains; u_3drop; u_4drop; clunky_8 ]
  in
  let eval_mull6 =
    Bot_mulligan.evaluate_opening_hand
      ~known_deck:balanced_deck
      ~bottomed_cards:[ clunky_8 ]
      ~next_mulligan_free:false
      v_mull6
      ~mulligans_taken:2
      ~bottom_if_keep:0
      ~can_mulligan:true
      ~hand_card_ids:ids_mull6
  in
  let mull6_ev_lt_mull1 =
    Float.(eval_mull6.expected_mull_ev < eval_mull1_7.expected_mull_ev)
  in
  (* 3. Explosive 1-land fast-mana hand: Island + Sol Ring + Arcane Signet + curve ->
     KEEP! *)
  let v_fast, ids_fast =
    mk_hand_view
      ~cmd:azorius_cmd
      [ island; sol_ring; arcane_signet; u_2drop; u_3drop; u_4drop; u_3drop ]
  in
  let eval_fast =
    Bot_mulligan.evaluate_opening_hand
      ~known_deck:balanced_deck
      ~next_mulligan_free:true
      v_fast
      ~mulligans_taken:0
      ~bottom_if_keep:0
      ~can_mulligan:true
      ~hand_card_ids:ids_fast
  in
  (* 4. London bottoming: 3 Islands + Plains + Sol Ring + 2-drop + 8-drop (index 6),
     bottom 1 -> must bottom index 6 (clunky 8-drop)! *)
  let v_bot, ids_bot =
    mk_hand_view
      ~cmd:azorius_cmd
      [ island; island; island; plains; sol_ring; u_2drop; clunky_8 ]
  in
  let act_bot =
    Bot_mulligan.decide_opening_hand
      ~known_deck:balanced_deck
      v_bot
      ~mulligans_taken:2
      ~bottom_if_keep:1
      ~can_mulligan:false
      ~hand_card_ids:ids_bot
      (`Bottom 1)
  in
  (* 5. Colorless commander synthetic prior (no known_deck) evaluates cleanly without U/G
     bias *)
  let colorless_cmd =
    { (make_creature ~generic:6 ~colored:[] ~p:6 ~t:6 "Colorless Titan") with
      is_legendary = true
    }
  in
  let wastes : Card.Oracle_card.t =
    { name = "Wastes"
    ; mana_cost = Card.Mana_cost.zero
    ; types = [ Land ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text = "{T}: Add {C}."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Basic_or_dual_land []
    }
  in
  let c_2drop = make_creature ~generic:2 ~colored:[] ~p:2 ~t:2 "Myr" in
  let v_colorless, ids_colorless =
    mk_hand_view
      ~cmd:colorless_cmd
      [ wastes; wastes; wastes; sol_ring; c_2drop; c_2drop; c_2drop ]
  in
  let eval_colorless =
    Bot_mulligan.evaluate_opening_hand
      ~next_mulligan_free:true
      v_colorless
      ~mulligans_taken:0
      ~bottom_if_keep:0
      ~can_mulligan:true
      ~hand_card_ids:ids_colorless
  in
  printf
    "deterministic=true screw_mull=%b mull6_keep=%b mull6_ev_lt_mull1=%b \
     fast_1land_keep=%b bottomed_8drop=%b colorless_keep=%b\n"
    (not eval_screw_1.should_keep)
    eval_mull6.should_keep
    mull6_ev_lt_mull1
    eval_fast.should_keep
    (Action.equal act_bot (Action.Choose_option_indices [ 6 ]))
    eval_colorless.should_keep;
  (* 6. Real Cr_engine opening-mulligan end-to-end invariant check *)
  let eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 601)
      ~seed:303
      ~opening_mulligans:true
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng true;
  let rec resolve_opening steps =
    if steps > 40
    then failwith "Opening mulligans did not terminate"
    else (
      match Cr_engine.advance eng with
      | Needs_decision { seat; _ } ->
        (match Cr_engine.Inspect.opening_prompt eng seat with
         | Some
             (Keep_or_mull
               { mulligans_taken
               ; next_mulligan_free
               ; bottom_if_keep
               ; can_mulligan
               ; hand_card_ids
               }) ->
           let view = Cr_engine.project_for_seat eng seat in
           let act =
             Heuristic_agent.decide_opening_hand
               ~next_mulligan_free
               view
               ~mulligans_taken
               ~bottom_if_keep
               ~can_mulligan
               ~hand_card_ids
               `Keep_or_mull
           in
           Cr_engine.apply_action eng seat act |> Result.ok_or_failwith;
           resolve_opening (steps + 1)
         | Some (Bottom { mulligans_taken; bottom_count; hand_card_ids }) ->
           let view = Cr_engine.project_for_seat eng seat in
           let act =
             Heuristic_agent.decide_opening_hand
               ~next_mulligan_free:false
               view
               ~mulligans_taken
               ~bottom_if_keep:bottom_count
               ~can_mulligan:false
               ~hand_card_ids
               (`Bottom bottom_count)
           in
           Cr_engine.apply_action eng seat act |> Result.ok_or_failwith;
           resolve_opening (steps + 1)
         | None ->
           Cr_engine.invariant eng;
           printf "cr_engine_opening_resolved_ok=true\n")
      | Needs_talk { trigger; seats_to_ask } ->
        List.iter seats_to_ask ~f:(fun s -> Cr_engine.record_speech eng s trigger Silent);
        resolve_opening (steps + 1)
      | Finished _ -> printf "cr_engine_opening_resolved_ok=true\n")
  in
  resolve_opening 0;
  [%expect
    {|
    signet_pay: forest_amt1_wu=true forest_amt2_wu=true island_amt2_uu=false
    deterministic=true screw_mull=true mull6_keep=true mull6_ev_lt_mull1=true fast_1land_keep=true bottomed_8drop=true colorless_keep=true
    cr_engine_opening_resolved_ok=true
    |}]
;;

let%expect_test "Phase 2 Cycle 2 regressions: chained Signets, catalog-loaded empty-text \
                 cards, colorless Tower, known wrong-color land, smooth marginalization, \
                 floating mana, and token/graveyard role provenance"
  =
  let forest = make_land ~col:G "Forest" in
  let island = make_land ~col:U "Island" in
  let plains = make_land ~col:W "Plains" in
  (* 1. Chained Signets: Forest + Azorius Signet + Izzet Signet -> pays [{U}][{U}] and
        [{W}][{U}][{R}], and Bot_belief detects revealed Counterspell with p = 1.00! *)
  let sig_wu = azorius_signet ~amount:1 in
  let chained_uu =
    Bot_mulligan.For_testing.can_pay_from_oracles
      [ forest; sig_wu; izzet_signet ]
      (Card.Mana_cost.make [ U; U ])
  in
  let chained_wur =
    Bot_mulligan.For_testing.can_pay_from_oracles
      [ forest; sig_wu; izzet_signet ]
      (Card.Mana_cost.make [ W; U; R ])
  in
  let cs_id = Ids.Card_instance_id.of_int 501 in
  let v_chained =
    make_view
      ~players:
        [ make_player ~seat:Seat_0 ~open_mana_sources:4 ()
        ; make_player ~seat:Seat_1 ~hand_count:4 ~open_mana_sources:3 ()
        ; make_player ~seat:Seat_2 ~hand_count:0 ~library_count:0 ~open_mana_sources:0 ()
        ; make_player ~seat:Seat_3 ~hand_count:0 ~library_count:0 ~open_mana_sources:0 ()
        ]
      ~battlefield:
        [ make_perm ~id:1 ~controller:Seat_1 forest
        ; make_perm ~id:2 ~controller:Seat_1 sig_wu
        ; make_perm ~id:3 ~controller:Seat_1 izzet_signet
        ]
      ~privately_revealed_to_me:[ Seat_1, { instance_id = cs_id; oracle = counterspell } ]
      ~revealed_card_zones:[ cs_id, Hand ]
      ()
  in
  let b_chained = Map.find_exn (Bot_belief.infer v_chained).opponents Seat_1 in
  printf
    "chained_signets: uu=%b wur=%b belief_u=%d belief_cs=%.2f\n"
    chained_uu
    chained_wur
    b_chained.open_blue_sources
    b_chained.p_counterspell;
  (* 2. Catalog-loaded cards with empty oracle_text + colorless commander Command Tower /
     Arcane Signet restriction *)
  let mk_empty_text_card ~types ~effect_spec name : Card.Oracle_card.t =
    { name
    ; mana_cost = Card.Mana_cost.make ~generic:2 []
    ; types
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text = ""
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec
    }
  in
  let cat_izzet =
    mk_empty_text_card
      ~types:[ Artifact ]
      ~effect_spec:(Mana_rock { produces = [ U; R ]; amount = 1 })
      "Izzet Signet"
  in
  let cat_tower =
    mk_empty_text_card
      ~types:[ Land ]
      ~effect_spec:(Basic_or_dual_land [ W; U; B; R; G ])
      "Command Tower"
  in
  let cat_arcane =
    mk_empty_text_card
      ~types:[ Artifact ]
      ~effect_spec:(Mana_rock { produces = [ W; U; B; R; G ]; amount = 1 })
      "Arcane Signet"
  in
  let mono_g = Card.Color.Set.singleton G in
  let cost_u = Card.Mana_cost.make [ U ] in
  let cost_1 = Card.Mana_cost.make ~generic:1 [] in
  printf
    "catalog_empty_text: izzet_u=%b tower_g_u=%b arcane_g_u=%b colorless_tower_1=%b \
     colorless_arcane_1=%b\n"
    (Bot_mulligan.For_testing.can_pay_from_oracles
       ~commander_identity:mono_g
       [ cat_izzet ]
       cost_u)
    (Bot_mulligan.For_testing.can_pay_from_oracles
       ~commander_identity:mono_g
       [ cat_tower ]
       cost_u)
    (Bot_mulligan.For_testing.can_pay_from_oracles
       ~commander_identity:mono_g
       [ cat_arcane ]
       cost_u)
    (Bot_mulligan.For_testing.can_pay_from_oracles
       ~commander_identity:Card.Color.Set.empty
       [ command_tower ]
       cost_1)
    (Bot_mulligan.For_testing.can_pay_from_oracles
       ~commander_identity:Card.Color.Set.empty
       [ arcane_signet ]
       cost_1);
  (* 3. Known wrong-color land on top: 1 Plains + 2 Islands, revealed Wrath of God in
     hand, revealed Island on top, 0 unknown hand cards -> wipe prob 0.00 and casts 4th
     Bear! *)
  let wrath_id = Ids.Card_instance_id.of_int 601 in
  let top_island_id = Ids.Card_instance_id.of_int 602 in
  let my_bear = make_creature ~p:3 ~t:3 "Extra Bear" in
  let v_known_wrong_land =
    make_view
      ~players:
        [ make_player ~seat:Seat_0 ~open_mana_sources:4 ()
        ; make_player ~seat:Seat_1 ~hand_count:1 ~library_count:20 ~open_mana_sources:3 ()
        ; make_player ~seat:Seat_2 ~hand_count:0 ~library_count:0 ~open_mana_sources:0 ()
        ; make_player ~seat:Seat_3 ~hand_count:0 ~library_count:0 ~open_mana_sources:0 ()
        ]
      ~battlefield:
        [ make_perm ~id:10 ~controller:Seat_0 (make_creature ~p:3 ~t:3 "B1")
        ; make_perm ~id:11 ~controller:Seat_0 (make_creature ~p:3 ~t:3 "B2")
        ; make_perm ~id:12 ~controller:Seat_0 (make_creature ~p:3 ~t:3 "B3")
        ; make_perm ~id:20 ~controller:Seat_1 plains
        ; make_perm ~id:21 ~controller:Seat_1 island
        ; make_perm ~id:22 ~controller:Seat_1 island
        ]
      ~my_hand:[ { instance_id = Ids.Card_instance_id.of_int 30; oracle = my_bear } ]
      ~privately_revealed_to_me:
        [ Seat_1, { instance_id = wrath_id; oracle = wrath_of_god }
        ; Seat_1, { instance_id = top_island_id; oracle = island }
        ]
      ~revealed_card_zones:[ wrath_id, Hand; top_island_id, Library_top ]
      ()
  in
  let b_kwl = Map.find_exn (Bot_belief.infer v_known_wrong_land).opponents Seat_1 in
  let cast_extra : Action.Legal_choice.t =
    Cast_spell
      { card_id = Ids.Card_instance_id.of_int 30
      ; card_name = "Extra Bear"
      ; from_command_zone = false
      ; effective_mana_value = 2
      ; target = None
      }
  in
  let act_kwl =
    Heuristic_agent.decide_sync
      ~use_analytical_risk:true
      ~persona:Politician
      ~ledger:(Table_talk.Social_ledger.empty ~self:Seat_0)
      ~view:v_known_wrong_land
      ~prompt:(Priority [ Pass; cast_extra ])
      ~retry_error:None
      ()
  in
  let casts_bear =
    match act_kwl with
    | Action.Choose_legal_index { index = 1; _ } -> true
    | _ -> false
  in
  printf
    "known_wrong_land: wipe_prob=%.2f casts_4th_bear=%b\n"
    b_kwl.p_board_wipe_next_turn
    casts_bear;
  (* 4. Smooth marginalization without rounding discontinuities (5, 6, 7 unknown hand
     cards with 1 revealed Island left in library): 0 < p5 < p6 < p7 < 1 *)
  let p_for_hand hand_count =
    let top_id = Ids.Card_instance_id.of_int 700 in
    let v =
      make_view
        ~players:
          [ make_player ~seat:Seat_0 ~open_mana_sources:4 ()
          ; make_player ~seat:Seat_1 ~hand_count ~library_count:1 ~open_mana_sources:2 ()
          ; make_player
              ~seat:Seat_2
              ~hand_count:0
              ~library_count:0
              ~open_mana_sources:0
              ()
          ; make_player
              ~seat:Seat_3
              ~hand_count:0
              ~library_count:0
              ~open_mana_sources:0
              ()
          ]
        ~battlefield:
          [ make_perm ~id:1 ~controller:Seat_1 island
          ; make_perm ~id:2 ~controller:Seat_1 island
          ]
        ~privately_revealed_to_me:[ Seat_1, { instance_id = top_id; oracle = island } ]
        ~revealed_card_zones:[ top_id, Library_top ]
        ()
    in
    (Map.find_exn (Bot_belief.infer v).opponents Seat_1).p_counterspell
  in
  let p5, p6, p7 = p_for_hand 5, p_for_hand 6, p_for_hand 7 in
  printf
    "smooth_marginalization: monotone_interior=%b\n"
    Float.(p5 > 0.0 && p5 < p6 && p6 < p7 && p7 < 1.0);
  (* 5. Real Cr_engine floating {U}{U} mana + revealed Counterspell -> open_blue=2, cs=1.00 *)
  let eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 750)
      ~seed:19
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng true;
  Cr_engine.Inspect.add_mana eng Seat_1 (Cr_types.Mana_symbol.Color U) 2;
  let cs_obj = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_1 counterspell in
  cs_obj.visibility <- Public;
  Cr_engine.invariant eng;
  let b_float =
    Map.find_exn
      (Bot_belief.infer (Cr_engine.project_for_seat eng Seat_0)).opponents
      Seat_1
  in
  printf
    "floating_mana: open=%d blue=%d cs=%.2f\n"
    b_float.open_mana_sources
    b_float.open_blue_sources
    b_float.p_counterspell;
  (* 6. Role conditioning provenance: graveyard Command Tower reduces Land (not
     Mana_ramp), and battlefield tokens do NOT reduce Creature_threat! *)
  let weight_of (ob : Bot_belief.Opponent_belief.t) role =
    List.Assoc.find ob.unseen_role_weights role ~equal:Bot_state_eval.Card_role.equal
    |> Option.value ~default:0.0
  in
  let v_base =
    make_view
      ~players:
        [ make_player ~seat:Seat_0 ()
        ; make_player ~seat:Seat_1 ~open_mana_sources:0 ()
        ; make_player ~seat:Seat_2 ()
        ; make_player ~seat:Seat_3 ()
        ]
      ()
  in
  let v_gy_tower =
    make_view
      ~players:
        [ make_player ~seat:Seat_0 ()
        ; make_player
            ~seat:Seat_1
            ~graveyard_top_cards:[ command_tower ]
            ~open_mana_sources:0
            ()
        ; make_player ~seat:Seat_2 ()
        ; make_player ~seat:Seat_3 ()
        ]
      ()
  in
  let v_tokens =
    make_view
      ~players:
        [ make_player ~seat:Seat_0 ()
        ; make_player ~seat:Seat_1 ~open_mana_sources:0 ()
        ; make_player ~seat:Seat_2 ()
        ; make_player ~seat:Seat_3 ()
        ]
      ~battlefield:
        (List.init 10 ~f:(fun i ->
           make_perm
             ~id:(800 + i)
             ~controller:Seat_1
             ~is_token:true
             (make_creature ~p:1 ~t:1 "Goblin")))
      ()
  in
  let ob_base = Map.find_exn (Bot_belief.infer v_base).opponents Seat_1 in
  let ob_gy = Map.find_exn (Bot_belief.infer v_gy_tower).opponents Seat_1 in
  let ob_tok = Map.find_exn (Bot_belief.infer v_tokens).opponents Seat_1 in
  printf
    "provenance: gy_tower_reduces_land=%b gy_tower_keeps_ramp=%b \
     tokens_preserve_weights=%b\n"
    Float.(weight_of ob_gy Land < weight_of ob_base Land)
    Float.(weight_of ob_gy Mana_ramp >= weight_of ob_base Mana_ramp)
    (List.equal
       (fun (r1, w1) (r2, w2) ->
         Bot_state_eval.Card_role.equal r1 r2 && Float.(abs (w1 -. w2) < 1e-9))
       ob_tok.unseen_role_weights
       ob_base.unseen_role_weights);
  [%expect
    {|
    chained_signets: uu=true wur=true belief_u=2 belief_cs=1.00
    catalog_empty_text: izzet_u=false tower_g_u=false arcane_g_u=false colorless_tower_1=false colorless_arcane_1=false
    known_wrong_land: wipe_prob=0.00 casts_4th_bear=true
    smooth_marginalization: monotone_interior=true
    floating_mana: open=2 blue=2 cs=1.00
    provenance: gy_tower_reduces_land=true gy_tower_keeps_ramp=true tokens_preserve_weights=true
    |}]
;;

let%expect_test "Phase 2 Cycle 3 regressions: conditional land ETB, evaluated Blood Moon \
                 / Riverpyre Verge mana, stable commander identity, behavioral vs \
                 revealed role weights, and duel Turn-1 draw skip"
  =
  let island = make_land ~col:U "Island" in
  let plains = make_land ~col:W "Plains" in
  (* 1. Conditional land entry: Concealed Courtyard with 3 lands already on board enters
        tapped, so 1 Plains + 2 Islands + revealed Wrath + Concealed Courtyard on top ->
        0.00! *)
  let concealed_courtyard : Card.Oracle_card.t =
    { name = "Concealed Courtyard"
    ; mana_cost = Card.Mana_cost.zero
    ; types = [ Land ]
    ; is_legendary = false
    ; color_identity = [ W; B ]
    ; oracle_text =
        "Concealed Courtyard enters tapped unless you control two or fewer other lands. \
         {T}: Add {W} or {B}."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Basic_or_dual_land [ W; B ]
    }
  in
  let wrath_id = Ids.Card_instance_id.of_int 901 in
  let cc_id = Ids.Card_instance_id.of_int 902 in
  let v_cc =
    make_view
      ~players:
        [ make_player ~seat:Seat_0 ~open_mana_sources:4 ()
        ; make_player ~seat:Seat_1 ~hand_count:1 ~library_count:30 ~open_mana_sources:3 ()
        ; make_player ~seat:Seat_2 ~hand_count:0 ~library_count:0 ~open_mana_sources:0 ()
        ; make_player ~seat:Seat_3 ~hand_count:0 ~library_count:0 ~open_mana_sources:0 ()
        ]
      ~battlefield:
        [ make_perm ~id:1 ~controller:Seat_1 plains
        ; make_perm ~id:2 ~controller:Seat_1 island
        ; make_perm ~id:3 ~controller:Seat_1 island
        ]
      ~privately_revealed_to_me:
        [ Seat_1, { instance_id = wrath_id; oracle = wrath_of_god }
        ; Seat_1, { instance_id = cc_id; oracle = concealed_courtyard }
        ]
      ~revealed_card_zones:[ wrath_id, Hand; cc_id, Library_top ]
      ()
  in
  let p_cc_wipe =
    (Map.find_exn (Bot_belief.infer v_cc).opponents Seat_1).p_board_wipe_next_turn
  in
  let sea_of_clouds_duel_tapped =
    Bot_belief.enters_tapped_in_context
      ~controlled_lands:0
      ~controlled_basic_types:[]
      ~controlled_basic_land_count:0
      ~num_alive_opponents:1
      ~turn:1
      ~life:40
      { (make_land ~col:U "Sea of Clouds") with color_identity = [ W; U ] }
  in
  printf
    "cond_etb: courtyard_3lands_wipe=%.2f sea_of_clouds_duel_tapped=%b\n"
    p_cc_wipe
    sea_of_clouds_duel_tapped;
  (* 2. Evaluated engine mana capabilities:
     - Island + Riverpyre Verge + revealed Counterspell -> p_counterspell = 1.00!
     - Blood Moon + Island + Command Tower + revealed Counterspell -> p_counterspell <
       1.00! *)
  let riverpyre_verge : Card.Oracle_card.t =
    { name = "Riverpyre Verge"
    ; mana_cost = Card.Mana_cost.zero
    ; types = [ Land ]
    ; is_legendary = false
    ; color_identity = [ U; R ]
    ; oracle_text =
        "{T}: Add {R}. {T}: Add {U}. Activate only if you control an Island or a \
         Mountain."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Basic_or_dual_land [ R ]
    }
  in
  let blood_moon : Card.Oracle_card.t =
    { name = "Blood Moon"
    ; mana_cost = Card.Mana_cost.make ~generic:2 [ R ]
    ; types = [ Enchantment ]
    ; is_legendary = false
    ; color_identity = [ R ]
    ; oracle_text = "Nonbasic lands are Mountains."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
  in
  let eng_verge =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 801)
      ~seed:21
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_verge true;
  ignore (Cr_engine.Inspect.put_on_battlefield eng_verge ~owner:Seat_1 island);
  ignore (Cr_engine.Inspect.put_on_battlefield eng_verge ~owner:Seat_1 riverpyre_verge);
  let cs1 = Cr_engine.Inspect.put_in_hand eng_verge ~owner:Seat_1 counterspell in
  cs1.visibility <- Public;
  Cr_engine.invariant eng_verge;
  let b_verge =
    Map.find_exn
      (Bot_belief.infer (Cr_engine.project_for_seat eng_verge Seat_0)).opponents
      Seat_1
  in
  let eng_bm =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 802)
      ~seed:22
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_bm true;
  ignore (Cr_engine.Inspect.put_on_battlefield eng_bm ~owner:Seat_0 blood_moon);
  ignore (Cr_engine.Inspect.put_on_battlefield eng_bm ~owner:Seat_1 island);
  ignore (Cr_engine.Inspect.put_on_battlefield eng_bm ~owner:Seat_1 command_tower);
  let cs2 = Cr_engine.Inspect.put_in_hand eng_bm ~owner:Seat_1 counterspell in
  cs2.visibility <- Public;
  Cr_engine.invariant eng_bm;
  let b_bm =
    Map.find_exn
      (Bot_belief.infer (Cr_engine.project_for_seat eng_bm Seat_0)).opponents
      Seat_1
  in
  printf
    "eval_mana: verge_blue=%d verge_cs=%.2f blood_moon_blue=%d blood_moon_cs_lt_1=%b\n"
    b_verge.open_blue_sources
    b_verge.p_counterspell
    b_bm.open_blue_sources
    Float.(b_bm.p_counterspell < 1.0);
  (* 3. Stable commander identity even when command_zone and battlefield have no commander *)
  let v_cmd_on_stack =
    make_view
      ~players:
        [ make_player ~seat:Seat_0 ()
        ; { (make_player ~seat:Seat_1 ~hand_count:4 ~open_mana_sources:2 ()) with
            commander_color_identity = [ W; U ]
          ; has_commander_identity = true
          }
        ; make_player ~seat:Seat_2 ()
        ; make_player ~seat:Seat_3 ()
        ]
      ~battlefield:
        [ make_perm ~id:1 ~controller:Seat_1 island
        ; make_perm ~id:2 ~controller:Seat_1 island
        ]
      ()
  in
  let b_stack_cmd = Map.find_exn (Bot_belief.infer v_cmd_on_stack).opponents Seat_1 in
  (* 4. Revealing the ONLY card in hand as Counterspell strictly DECREASES unseen CS
     weight! *)
  let v_unrev_1 =
    make_view
      ~players:
        [ make_player ~seat:Seat_0 ()
        ; { (make_player ~seat:Seat_1 ~hand_count:1 ~open_mana_sources:2 ()) with
            commander_color_identity = [ W; U ]
          ; has_commander_identity = true
          }
        ; make_player ~seat:Seat_2 ()
        ; make_player ~seat:Seat_3 ()
        ]
      ~battlefield:
        [ make_perm ~id:1 ~controller:Seat_1 island
        ; make_perm ~id:2 ~controller:Seat_1 island
        ]
      ()
  in
  let cs_only_id = Ids.Card_instance_id.of_int 910 in
  let v_rev_1 =
    { v_unrev_1 with
      privately_revealed_to_me =
        [ Seat_1, { instance_id = cs_only_id; oracle = counterspell } ]
    ; revealed_card_zones = [ cs_only_id, Hand ]
    }
  in
  let cs_w v =
    let ob = Map.find_exn (Bot_belief.infer v).opponents Seat_1 in
    List.Assoc.find
      ob.unseen_role_weights
      Counterspell
      ~equal:Bot_state_eval.Card_role.equal
    |> Option.value ~default:0.0
  in
  printf
    "stable_cmd_and_weights: cmd_wu=%b cs_gt_0=%b rev_decreases_unseen_cs=%b\n"
    (Card.Color.Set.equal b_stack_cmd.inferred_colors (Card.Color.Set.of_list [ W; U ]))
    Float.(b_stack_cmd.p_counterspell > 0.0)
    Float.(cs_w v_rev_1 < cs_w v_unrev_1);
  (* 5. Duel starting-player Turn-1 draw skip lowers keep_ev vs on-the-draw duel *)
  let u_2drop = make_creature ~generic:1 ~colored:[ U ] ~p:2 ~t:2 "Sea Sprite" in
  let duel_deck =
    List.init 36 ~f:(fun _ -> island) @ List.init 63 ~f:(fun _ -> u_2drop)
  in
  let hand_entries =
    List.mapi
      [ island; island; u_2drop; u_2drop; u_2drop; u_2drop; u_2drop ]
      ~f:(fun i o : View.Hand_card_view.t ->
        { instance_id = Ids.Card_instance_id.of_int (950 + i); oracle = o })
  in
  let hand_ids = List.map hand_entries ~f:(fun c -> c.instance_id) in
  let mk_duel_view ~active_seat =
    { (make_view
         ~turn:1
         ~players:
           [ make_player ~seat:Seat_0 ~hand_count:7 ~library_count:92 ()
           ; make_player ~seat:Seat_1 ~hand_count:7 ~library_count:92 ()
           ]
         ~my_hand:hand_entries
         ())
      with
      active_seat
    }
  in
  let ev_on_play =
    (Bot_mulligan.evaluate_opening_hand
       ~known_deck:duel_deck
       ~next_mulligan_free:false
       (mk_duel_view ~active_seat:Seat_0)
       ~mulligans_taken:0
       ~bottom_if_keep:0
       ~can_mulligan:false
       ~hand_card_ids:hand_ids)
      .keep_ev
  in
  let ev_on_draw =
    (Bot_mulligan.evaluate_opening_hand
       ~known_deck:duel_deck
       ~next_mulligan_free:false
       (mk_duel_view ~active_seat:Seat_1)
       ~mulligans_taken:0
       ~bottom_if_keep:0
       ~can_mulligan:false
       ~hand_card_ids:hand_ids)
      .keep_ev
  in
  printf "duel_t1_draw_skip: on_play_lt_on_draw=%b\n" Float.(ev_on_play < ev_on_draw);
  [%expect
    {|
    cond_etb: courtyard_3lands_wipe=0.00 sea_of_clouds_duel_tapped=true
    eval_mana: verge_blue=2 verge_cs=1.00 blood_moon_blue=1 blood_moon_cs_lt_1=true
    stable_cmd_and_weights: cmd_wu=true cs_gt_0=true rev_decreases_unseen_cs=true
    duel_t1_draw_skip: on_play_lt_on_draw=true
    |}]
;;

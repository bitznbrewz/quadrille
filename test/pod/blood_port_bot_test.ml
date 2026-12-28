open! Core
open Quadrille_protocol
open Quadrille_rules
open Quadrille_pod

let playgroup_pod () =
  Deck.load_pod_json "../../data/playgroup_pod.json" |> Result.ok_or_failwith
;;

let find_playgroup name =
  playgroup_pod ()
  |> List.concat_map ~f:(fun (_, (d : Deck.t)) -> d.commander :: d.mainboard)
  |> List.find_exn ~f:(fun c -> String.equal c.name name)
;;

let find_curated name =
  Bot_determinizer.For_testing.curated_spell_cards
  |> List.find_exn ~f:(fun c -> String.equal c.name name)
;;

let advance_to_decision eng =
  let rec loop guard =
    if guard <= 0
    then failwith "advance_to_decision guard exceeded"
    else (
      match Cr_engine.advance eng with
      | Needs_decision { seat; prompt; _ } -> seat, prompt
      | Needs_talk { trigger; seats_to_ask } ->
        List.iter seats_to_ask ~f:(fun s -> Cr_engine.record_speech eng s trigger Silent);
        loop (guard - 1)
      | Finished o -> raise_s [%message "Unexpected Finished" (o : Event.Game_outcome.t)])
  in
  loop 64
;;

let%test_unit "#01: Noncreatures never classify as Creature_threat, Playgroup matches \
               curated roles & reactive reservations, and Overload modes stay distinct"
  =
  let pod = playgroup_pod () in
  let all_playgroup =
    List.concat_map pod ~f:(fun (_, (d : Deck.t)) -> d.commander :: d.mainboard)
  in
  let misclassified =
    List.filter all_playgroup ~f:(fun c ->
      (not (Card.Oracle_card.is_creature c))
      && Bot_state_eval.Card_role.equal
           (Bot_state_eval.Card_role.classify_oracle c)
           Creature_threat)
  in
  [%test_eq: string list] [] (List.map misclassified ~f:(fun c -> c.name));
  let eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 1)
      ~seed:79000
      ~opening_mulligans:true
      ~decks:pod
      ()
    |> Result.ok_or_failwith
  in
  let base_view = Cr_engine.project_for_seat eng Seat_0 in
  let one_card_view (o : Card.Oracle_card.t) : View.Seat_view.t =
    { base_view with
      my_hand =
        [ { View.Hand_card_view.instance_id = Ids.Card_instance_id.of_int 9001
          ; oracle = o
          }
        ]
    }
  in
  let check_pair name ~expected_role ~expected_reserve =
    let pg = find_playgroup name in
    let cur = find_curated name in
    [%test_eq: Bot_state_eval.Card_role.t]
      expected_role
      (Bot_state_eval.Card_role.classify_oracle pg);
    [%test_eq: Bot_state_eval.Card_role.t]
      expected_role
      (Bot_state_eval.Card_role.classify_oracle cur);
    [%test_eq: int * Card.Color.t list]
      expected_reserve
      (Bot_planner.reactive_mana_reservation (one_card_view pg));
    [%test_eq: int * Card.Color.t list]
      expected_reserve
      (Bot_planner.reactive_mana_reservation (one_card_view cur))
  in
  check_pair "Generous Gift" ~expected_role:Spot_removal ~expected_reserve:(3, [ W ]);
  check_pair "Despark" ~expected_role:Spot_removal ~expected_reserve:(2, [ W; B ]);
  check_pair "Go for the Throat" ~expected_role:Spot_removal ~expected_reserve:(2, [ B ]);
  check_pair "Sign in Blood" ~expected_role:Card_draw ~expected_reserve:(0, []);
  check_pair "Cyclonic Rift" ~expected_role:Spot_removal ~expected_reserve:(2, [ U ]);
  check_pair "Damn" ~expected_role:Spot_removal ~expected_reserve:(0, []);
  (* Base vs Overloaded cast classification for Cyclonic Rift and Damn *)
  let rift = find_playgroup "Cyclonic Rift" in
  let damn = find_playgroup "Damn" in
  [%test_eq: Bot_state_eval.Card_role.t]
    Spot_removal
    (Bot_state_eval.Card_role.classify_cast_choice
       ~oracle:(Some rift)
       ~card_name:"Cyclonic Rift");
  [%test_eq: Bot_state_eval.Card_role.t]
    Board_wipe
    (Bot_state_eval.Card_role.classify_cast_choice
       ~oracle:(Some rift)
       ~card_name:"Cyclonic Rift [Overload]");
  [%test_eq: Bot_state_eval.Card_role.t]
    Spot_removal
    (Bot_state_eval.Card_role.classify_cast_choice ~oracle:(Some damn) ~card_name:"Damn");
  [%test_eq: Bot_state_eval.Card_role.t]
    Board_wipe
    (Bot_state_eval.Card_role.classify_cast_choice
       ~oracle:(Some damn)
       ~card_name:"Damn [Overload]");
  assert (Option.is_some (Bot_state_eval.Card_role.overload_wipe_cost rift));
  assert (Option.is_some (Bot_state_eval.Card_role.overload_wipe_cost damn))
;;

let%test_unit "#02: Determinizer authorized observation includes full public exclusions \
               and is invariant to unrevealed permutations"
  =
  let pod = playgroup_pod () in
  let plains = find_playgroup "Plains" in
  let swamp = find_playgroup "Swamp" in
  let read_the_bones = find_curated "Read the Bones" in
  let mk_buried_gy buried =
    let eng =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 1)
        ~seed:79000
        ~opening_mulligans:true
        ~decks:pod
        ()
      |> Result.ok_or_failwith
    in
    ignore
      (Cr_engine.Inspect.put_in_graveyard eng ~owner:Seat_1 buried : Cr_types.Cr_object.t);
    for _ = 1 to 5 do
      ignore
        (Cr_engine.Inspect.put_in_graveyard eng ~owner:Seat_1 plains
         : Cr_types.Cr_object.t)
    done;
    eng
  in
  let eng_rtb = mk_buried_gy read_the_bones in
  let eng_swamp = mk_buried_gy swamp in
  let v_rtb = Cr_engine.project_for_seat eng_rtb Seat_0 in
  let v_swamp = Cr_engine.project_for_seat eng_swamp Seat_0 in
  assert (View.Seat_view.equal v_rtb v_swamp);
  let pub_rtb = Cr_engine.Inspect.public_seen_card_names eng_rtb ~observer:Seat_0 in
  let pub_swamp = Cr_engine.Inspect.public_seen_card_names eng_swamp ~observer:Seat_0 in
  assert (Set.mem (Map.find_exn pub_rtb Seat_1) "Read the Bones");
  assert (not (Set.mem (Map.find_exn pub_swamp Seat_1) "Read the Bones"));
  let det_rtb =
    Bot_determinizer.determinize ~engine:eng_rtb ~observer:Seat_0 ~seed:1 ()
  in
  let det_swamp =
    Bot_determinizer.determinize ~engine:eng_swamp ~observer:Seat_0 ~seed:1 ()
  in
  let names_of eng seat =
    List.map
      (Cr_engine.Inspect.hand eng seat @ Cr_engine.Inspect.library eng seat)
      ~f:Cr_types.Cr_object.physical_name
  in
  assert (not (List.mem (names_of det_rtb Seat_1) "Read the Bones" ~equal:String.equal));
  ignore (names_of det_swamp Seat_1 : string list);
  (* Permute ONLY unrevealed cards of Seat_1 while keeping authorized observation fixed:
     sampled worlds, search stats, and chosen action must be bit-identical. *)
  let mk_permuted ~reverse_seat1 =
    let decks =
      List.map pod ~f:(fun (s, (d : Deck.t)) ->
        if reverse_seat1 && Seat.equal s Seat_1
        then s, { d with mainboard = List.rev d.mainboard }
        else s, d)
    in
    let eng =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 7)
        ~seed:79000
        ~opening_mulligans:false
        ~decks
        ()
      |> Result.ok_or_failwith
    in
    ignore
      (Cr_engine.Inspect.put_in_graveyard eng ~owner:Seat_1 swamp : Cr_types.Cr_object.t);
    eng
  in
  let e1 = mk_permuted ~reverse_seat1:false in
  let e2 = mk_permuted ~reverse_seat1:true in
  let s1, p1 = advance_to_decision e1 in
  let s2, p2 = advance_to_decision e2 in
  [%test_eq: Seat.t] Seat_0 s1;
  [%test_eq: Seat.t] Seat_0 s2;
  assert (
    View.Seat_view.equal
      (Cr_engine.project_for_seat e1 Seat_0)
      (Cr_engine.project_for_seat e2 Seat_0));
  assert (
    Map.equal
      String.Set.equal
      (Cr_engine.Inspect.public_seen_card_names e1 ~observer:Seat_0)
      (Cr_engine.Inspect.public_seen_card_names e2 ~observer:Seat_0));
  let d1 = Bot_determinizer.determinize ~engine:e1 ~observer:Seat_0 ~seed:17 () in
  let d2 = Bot_determinizer.determinize ~engine:e2 ~observer:Seat_0 ~seed:17 () in
  [%test_eq: string list] (names_of d1 Seat_1) (names_of d2 Seat_1);
  let ledger = Table_talk.Social_ledger.empty ~self:Seat_0 in
  let cfg = { Bot_ismcts.Config.vtt_default with iterations = 6 } in
  let r1 =
    Bot_ismcts.search
      ~config:cfg
      ~engine:e1
      ~observer:Seat_0
      ~persona:Politician
      ~ledger
      ~prompt:p1
      ()
  in
  let r2 =
    Bot_ismcts.search
      ~config:cfg
      ~engine:e2
      ~observer:Seat_0
      ~persona:Politician
      ~ledger
      ~prompt:p2
      ()
  in
  [%test_eq: Bot_ismcts.Search_result.t] r1 r2
;;

let%test_unit "#15: Quoted tap abilities, fetch lands, and Untapped_if_control (Mystic \
               Sanctuary)"
  =
  let imprisoned = find_playgroup "Imprisoned in the Moon" in
  let tarn = find_playgroup "Scalding Tarn" in
  let sanctuary = find_playgroup "Mystic Sanctuary" in
  let island = find_playgroup "Island" in
  let mountain = find_playgroup "Mountain" in
  let plains = find_playgroup "Plains" in
  let id0 = Ids.Card_instance_id.of_int 1 in
  (* Registered cards with empty mana_abilities produce zero direct mana sources *)
  assert (
    Option.is_none
      (Bot_belief.mana_source_of_oracle
         ~source_id:id0
         ~commander_identity:Card.Color.Set.empty
         ~has_commander:false
         imprisoned));
  assert (
    Option.is_none
      (Bot_belief.mana_source_of_oracle
         ~source_id:id0
         ~commander_identity:Card.Color.Set.empty
         ~has_commander:false
         tarn));
  let imp_prio, imp_cols, imp_has_mana =
    Bot_mulligan.For_testing.card_info_summary imprisoned
  in
  [%test_eq: int] 57 imp_prio;
  [%test_eq: Card.Color.t list] [] imp_cols;
  assert (not imp_has_mana);
  (* Scalding Tarn with no legal Island/Mountain in deck produces ZERO mana *)
  let _, tarn_no_find_cols, tarn_no_find_has =
    Bot_mulligan.For_testing.card_info_summary ~deck_lands:[ plains ] tarn
  in
  [%test_eq: Card.Color.t list] [] tarn_no_find_cols;
  assert (not tarn_no_find_has);
  (* Scalding Tarn with Island & Mountain in deck produces ONLY U/R (not 5 colors) *)
  let _, tarn_ur_cols, tarn_ur_has =
    Bot_mulligan.For_testing.card_info_summary
      ~deck_lands:[ island; mountain; plains ]
      tarn
  in
  assert tarn_ur_has;
  [%test_eq: Card.Color.t list] [ U; R ] tarn_ur_cols;
  (* Mystic Sanctuary requires 3 other Islands: tapped with 2 Islands, untapped with 2
     Islands + Thundering Falls (which has Island + Mountain basic types). *)
  let two_islands : Cr_types.Basic_land_type.t list = [ Island; Island ] in
  let two_islands_plus_falls : Cr_types.Basic_land_type.t list =
    [ Island; Island; Island; Mountain ]
  in
  assert (
    Bot_mulligan.For_testing.land_enters_tapped
      ~controlled_lands:2
      ~controlled_basic_types:two_islands
      ~controlled_basic_land_count:2
      ~num_alive_opponents:3
      ~turn:3
      sanctuary);
  assert (
    not
      (Bot_mulligan.For_testing.land_enters_tapped
         ~controlled_lands:3
         ~controlled_basic_types:two_islands_plus_falls
         ~controlled_basic_land_count:2
         ~num_alive_opponents:3
         ~turn:4
         sanctuary));
  assert (
    not
      (Bot_belief.enters_tapped_in_context
         ~controlled_lands:3
         ~controlled_basic_types:two_islands_plus_falls
         ~controlled_basic_land_count:2
         ~num_alive_opponents:3
         ~turn:4
         ~life:40
         sanctuary))
;;

let%test_unit "#18: Monotonic turn_id distinguishes same-turn wins from next-player \
               same-round, round-wrap, and extra-turn wins"
  =
  let eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 1)
      ~seed:79000
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  List.iter Seat.all ~f:(fun s -> Cr_engine.Inspect.set_hold_priority eng s true);
  let start_turn_id = Cr_engine.Inspect.turn_id eng in
  let start_round = Cr_engine.Inspect.turn eng in
  let _, same_turn_win =
    Bot_ismcts.For_testing.outcome_value_and_winner ~start_turn_id eng (Winner Seat_0)
  in
  [%test_eq: Seat.t option] (Some Seat_0) same_turn_win;
  let advance_to_next_turn () =
    let prev_id = Cr_engine.Inspect.turn_id eng in
    Cr_engine.Inspect.set_phase eng ~active:(Cr_engine.Inspect.active_seat eng) End_step;
    let rec step guard =
      if guard <= 0
      then failwith "Did not reach next turn"
      else if Cr_engine.Inspect.turn_id eng > prev_id
      then ()
      else (
        let s, p = advance_to_decision eng in
        Cr_engine.apply_action eng s (Cr_engine.fallback_action eng p)
        |> Result.ok_or_failwith;
        step (guard - 1))
    in
    step 40
  in
  (* 1. Next player's turn within SAME round (round=1, Seat_1 active): NOT an immediate
        win *)
  advance_to_next_turn ();
  [%test_eq: int] start_round (Cr_engine.Inspect.turn eng);
  [%test_eq: Seat.t] Seat_1 (Cr_engine.Inspect.active_seat eng);
  assert (Cr_engine.Inspect.turn_id eng = start_turn_id + 1);
  let _, next_player_same_round =
    Bot_ismcts.For_testing.outcome_value_and_winner ~start_turn_id eng (Winner Seat_0)
  in
  [%test_eq: Seat.t option] None next_player_same_round;
  (* 2. Extra turn for SAME player (Seat_1 takes an extra turn in same round): NOT
     immediate *)
  let tid_before_extra = Cr_engine.Inspect.turn_id eng in
  Cr_engine.Inspect.grant_extra_turn eng Seat_1;
  advance_to_next_turn ();
  [%test_eq: Seat.t] Seat_1 (Cr_engine.Inspect.active_seat eng);
  [%test_eq: int] start_round (Cr_engine.Inspect.turn eng);
  assert (Cr_engine.Inspect.turn_id eng = tid_before_extra + 1);
  let _, extra_turn_win =
    Bot_ismcts.For_testing.outcome_value_and_winner
      ~start_turn_id:tid_before_extra
      eng
      (Winner Seat_1)
  in
  [%test_eq: Seat.t option] None extra_turn_win;
  (* 3. Advance through remaining seats to round wrap (Seat_0 in round 2) *)
  while Cr_engine.Inspect.turn eng = start_round do
    advance_to_next_turn ()
  done;
  [%test_eq: int] (start_round + 1) (Cr_engine.Inspect.turn eng);
  let _, round_wrap_win =
    Bot_ismcts.For_testing.outcome_value_and_winner ~start_turn_id eng (Winner Seat_0)
  in
  [%test_eq: Seat.t option] None round_wrap_win
;;

let%test_unit "#19: Special and mass-minus board wipes classify as Board_wipe on stack" =
  let check_stack ?(overloaded = false) name expected =
    let def = Cr_card_dsl.lookup_by_name name |> Option.value_exn in
    [%test_eq: Bot_state_eval.Card_role.t]
      expected
      (Bot_belief.For_testing.role_of_stack_spell ~overloaded def)
  in
  check_stack "Toxic Deluge" Board_wipe;
  check_stack "Promise of Loyalty" Board_wipe;
  check_stack "Starfall Invocation" Board_wipe;
  check_stack "Blasphemous Act" Board_wipe;
  check_stack "Farewell" Board_wipe;
  check_stack "Despark" Spot_removal;
  check_stack "Damn" Spot_removal;
  check_stack ~overloaded:true "Damn" Board_wipe;
  check_stack "Cyclonic Rift" Spot_removal;
  check_stack ~overloaded:true "Cyclonic Rift" Board_wipe
;;

let%test_unit "#20: Dawn's Truce promises gift against Fumigate (independent of \
               labels/order) and declines against targeted exile, Toxic Deluge, and \
               Promise of Loyalty"
  =
  let pod = playgroup_pod () in
  let trader_card = find_playgroup "Bazaar Trader" in
  let dawns_truce_card = find_playgroup "Dawn's Truce" in
  let fumigate_card = find_playgroup "Fumigate" in
  let eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 1)
      ~seed:79000
      ~opening_mulligans:false
      ~enable_talk:false
      ~decks:pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng true;
  Cr_engine.Inspect.set_phase eng ~active:Seat_1 Precombat_main;
  let trader = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 trader_card in
  let truce = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 dawns_truce_card in
  let fumigate = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_1 fumigate_card in
  Cr_engine.Inspect.add_mana eng Seat_0 (Color W) 2;
  Cr_engine.Inspect.add_mana eng Seat_1 (Color W) 5;
  let s1, p1 = advance_to_decision eng in
  [%test_eq: Seat.t] Seat_1 s1;
  let fum_idx =
    match p1 with
    | Priority cs ->
      List.find_mapi_exn cs ~f:(fun i -> function
        | Cast_spell { card_id; _ } when Ids.Card_instance_id.equal card_id fumigate.id ->
          Some i
        | _ -> None)
    | _ -> failwith "Expected Priority for Seat_1"
  in
  Cr_engine.apply_action
    eng
    Seat_1
    (Choose_legal_index { index = fum_idx; mana_constraint = None })
  |> Result.ok_or_failwith;
  let rec reach_seat0_priority guard =
    if guard <= 0
    then failwith "Did not reach Seat_0 priority"
    else (
      let s, p = advance_to_decision eng in
      if Seat.equal s Seat_0
      then p
      else (
        Cr_engine.apply_action eng s (Pass { standing_yield = None })
        |> Result.ok_or_failwith;
        reach_seat0_priority (guard - 1)))
  in
  let p0 = reach_seat0_priority 16 in
  let truce_idx =
    match p0 with
    | Priority cs ->
      List.find_mapi_exn cs ~f:(fun i -> function
        | Cast_spell { card_id; _ } when Ids.Card_instance_id.equal card_id truce.id ->
          Some i
        | _ -> None)
    | _ -> failwith "Expected Priority for Seat_0"
  in
  Cr_engine.apply_action
    eng
    Seat_0
    (Choose_legal_index { index = truce_idx; mana_constraint = None })
  |> Result.ok_or_failwith;
  let gift_seat, gift_prompt = advance_to_decision eng in
  [%test_eq: Seat.t] Seat_0 gift_seat;
  let header, min_choices, max_choices, options =
    match gift_prompt with
    | Choose_options { header; min_choices; max_choices; options } ->
      header, min_choices, max_choices, options
    | _ -> failwith "Expected Promise a gift? prompt"
  in
  let view0 = Cr_engine.project_for_seat eng Seat_0 in
  let chosen =
    Bot_planner.choose_options view0 ~header ~min_choices ~max_choices ~options
  in
  let chosen_idx = List.hd_exn chosen in
  assert (chosen_idx > 0);
  let chosen_opt = List.nth_exn options chosen_idx in
  let recipient =
    List.find_exn Seat.all ~f:(fun s -> String.equal (Seat.to_string s) chosen_opt)
  in
  (* Reordering options & relabeling "No gift" must select the same recipient seat! *)
  let rev_options =
    List.rev_map options ~f:(fun o ->
      if String.equal o "No gift" then "Decline offering" else o)
  in
  let rev_chosen =
    Bot_planner.choose_options
      view0
      ~header
      ~min_choices
      ~max_choices
      ~options:rev_options
  in
  [%test_eq: string] chosen_opt (List.nth_exn rev_options (List.hd_exn rev_chosen));
  (* Applying chosen gift: recipient draws a card AND Bazaar Trader survives Fumigate! *)
  let recipient_hand_before = List.length (Cr_engine.Inspect.hand eng recipient) in
  Cr_engine.apply_action eng Seat_0 (Choose_option_indices chosen)
  |> Result.ok_or_failwith;
  let rec resolve_all guard =
    if guard <= 0 || List.is_empty (Cr_engine.Inspect.stack_entries eng)
    then ()
    else (
      let s, p = advance_to_decision eng in
      Cr_engine.apply_action eng s (Cr_engine.fallback_action eng p)
      |> Result.ok_or_failwith;
      resolve_all (guard - 1))
  in
  resolve_all 32;
  [%test_eq: Cr_types.Zone.t] Battlefield trader.zone;
  [%test_eq: int]
    (recipient_hand_before + 1)
    (List.length (Cr_engine.Inspect.hand eng recipient));
  (* Against targeted exile, Toxic Deluge, or Promise of Loyalty: decline gift (index 0) *)
  let mk_stack_item name : View.Stack_entry_view.t =
    { stack_id = Ids.Stack_item_id.of_int 50
    ; source_card_id = Ids.Card_instance_id.of_int 50
    ; controller = Seat_1
    ; owner = Some Seat_1
    ; is_copy = false
    ; is_commander = false
    ; card_name = name
    ; oracle_text = ""
    ; target = None
    ; additional_targets = []
    ; announcements = []
    }
  in
  let truce_top = List.hd_exn view0.stack in
  List.iter
    [ "Swords to Plowshares"; "Toxic Deluge"; "Promise of Loyalty" ]
    ~f:(fun threat ->
      let v = { view0 with stack = [ truce_top; mk_stack_item threat ] } in
      let pick =
        Bot_planner.choose_options v ~header ~min_choices ~max_choices ~options
      in
      [%test_eq: int list] [ 0 ] pick)
;;

let%test_unit "#21: Opponent life total constrains belief payment queries (1 vs 2 life)" =
  let counterspell = find_curated "Counterspell" in
  let fumigate = find_playgroup "Fumigate" in
  let pain_u_cap =
    [ Card.Mana_capability.Choice
        { colors = []
        ; colorless = true
        ; amount = 1
        ; activation_generic = 0
        ; life_cost = 0
        ; sacrifice_self = false
        }
    ; Card.Mana_capability.Choice
        { colors = [ U ]
        ; colorless = false
        ; amount = 1
        ; activation_generic = 0
        ; life_cost = 1
        ; sacrifice_self = false
        }
    ]
  in
  let pain_w_cap =
    [ Card.Mana_capability.Choice
        { colors = []
        ; colorless = true
        ; amount = 1
        ; activation_generic = 0
        ; life_cost = 0
        ; sacrifice_self = false
        }
    ; Card.Mana_capability.Choice
        { colors = [ W ]
        ; colorless = false
        ; amount = 1
        ; activation_generic = 0
        ; life_cost = 1
        ; sacrifice_self = false
        }
    ]
  in
  let mk_perm id name caps : Card.Permanent_view.t =
    { instance_id = Ids.Card_instance_id.of_int id
    ; owner = Seat_1
    ; controller = Seat_1
    ; oracle =
        { name
        ; mana_cost = Card.Mana_cost.zero
        ; types = [ Land ]
        ; is_legendary = false
        ; color_identity = []
        ; oracle_text = ""
        ; power = None
        ; toughness = None
        ; keywords = []
        ; effect_spec = External
        }
    ; tapped = false
    ; prepared_spell = None
    ; rules_status = None
    ; summoning_sick = false
    ; plus_one_counters = 0
    ; damage_marked = 0
    ; is_token = false
    ; is_commander = false
    ; evaluated_mana = Some caps
    }
  in
  let mk_view ~opp_life ~revealed_card ~perms : View.Seat_view.t =
    { game_id = Ids.Game_id.of_int 1
    ; for_seat = Seat_0
    ; turn = 5
    ; active_seat = Seat_0
    ; priority_seat = Seat_0
    ; phase = Precombat_main
    ; players =
        [ { seat = Seat_0
          ; deck_name = "S0"
          ; life = 40
          ; alive = true
          ; hand_count = 0
          ; library_count = 50
          ; graveyard_top = []
          ; graveyard_top_cards = []
          ; command_zone = []
          ; commander_casts = []
          ; emblems = []
          ; rules_status = None
          ; commander_damage_taken = []
          ; has_commander_identity = true
          ; commander_color_identity = [ W ]
          ; open_mana_sources = 0
          ; floating_mana = []
          }
        ; { seat = Seat_1
          ; deck_name = "S1"
          ; life = opp_life
          ; alive = true
          ; hand_count = 1
          ; library_count = 0
          ; graveyard_top = []
          ; graveyard_top_cards = []
          ; command_zone = []
          ; commander_casts = []
          ; emblems = []
          ; rules_status = None
          ; commander_damage_taken = []
          ; has_commander_identity = true
          ; commander_color_identity = [ W; U ]
          ; open_mana_sources = List.length perms
          ; floating_mana = []
          }
        ]
    ; my_hand = []
    ; battlefield = perms
    ; stack = []
    ; privately_revealed_to_me =
        [ ( Seat_1
          , { View.Hand_card_view.instance_id = Ids.Card_instance_id.of_int 700
            ; oracle = revealed_card
            } )
        ]
    ; revealed_card_zones = [ Ids.Card_instance_id.of_int 700, Hand ]
    ; recent_talk = []
    ; recent_public_log = []
    }
  in
  let cs_perms =
    [ mk_perm 1 "Horizon U1" pain_u_cap; mk_perm 2 "Horizon U2" pain_u_cap ]
  in
  let b_cs_1 =
    Bot_belief.infer (mk_view ~opp_life:1 ~revealed_card:counterspell ~perms:cs_perms)
  in
  let b_cs_2 =
    Bot_belief.infer (mk_view ~opp_life:2 ~revealed_card:counterspell ~perms:cs_perms)
  in
  let opp_cs_1 = Map.find_exn b_cs_1.opponents Seat_1 in
  let opp_cs_2 = Map.find_exn b_cs_2.opponents Seat_1 in
  [%test_eq: int] 1 opp_cs_1.open_blue_sources;
  [%test_eq: int] 2 opp_cs_2.open_blue_sources;
  assert (Float.(opp_cs_1.p_counterspell = 0.0));
  assert (Float.(opp_cs_2.p_counterspell = 1.0));
  (* Fumigate costs {3}{W}{W}: 3 colorless lands + 2 pay-1-life white lands *)
  let colorless_cap =
    [ Card.Mana_capability.Choice
        { colors = []
        ; colorless = true
        ; amount = 1
        ; activation_generic = 0
        ; life_cost = 0
        ; sacrifice_self = false
        }
    ]
  in
  let fum_perms =
    [ mk_perm 10 "Wastes 1" colorless_cap
    ; mk_perm 11 "Wastes 2" colorless_cap
    ; mk_perm 12 "Wastes 3" colorless_cap
    ; mk_perm 13 "Horizon W1" pain_w_cap
    ; mk_perm 14 "Horizon W2" pain_w_cap
    ]
  in
  let b_fum_1 =
    Bot_belief.infer (mk_view ~opp_life:1 ~revealed_card:fumigate ~perms:fum_perms)
  in
  let b_fum_2 =
    Bot_belief.infer (mk_view ~opp_life:2 ~revealed_card:fumigate ~perms:fum_perms)
  in
  let opp_fum_1 = Map.find_exn b_fum_1.opponents Seat_1 in
  let opp_fum_2 = Map.find_exn b_fum_2.opponents Seat_1 in
  assert (Float.(opp_fum_1.p_board_wipe_next_turn = 0.0));
  assert (Float.(opp_fum_2.p_board_wipe_next_turn = 1.0))
;;

let%test_unit "#25: Shockland life-for-entry depends on castable play and forced-tapped \
               status, never button order or labels"
  =
  let pod = playgroup_pod () in
  let sol_ring = find_playgroup "Sol Ring" in
  let fumigate = find_playgroup "Fumigate" in
  let eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 1)
      ~seed:79003
      ~opening_mulligans:false
      ~decks:pod
      ()
    |> Result.ok_or_failwith
  in
  let base_view = Cr_engine.project_for_seat eng Seat_0 in
  let mk_hand_view cards =
    { base_view with
      turn = 1
    ; active_seat = Seat_0
    ; priority_seat = Seat_0
    ; phase = Precombat_main
    ; my_hand =
        List.mapi cards ~f:(fun i o ->
          { View.Hand_card_view.instance_id = Ids.Card_instance_id.of_int (500 + i)
          ; oracle = o
          })
    }
  in
  let v_with_1drop = mk_hand_view [ sol_ring ] in
  let v_no_1drop = mk_hand_view [ fumigate ] in
  let opts_normal = [ "Enter tapped"; "Pay 2 life to enter untapped" ] in
  let opts_swapped = [ "Pay 2 life to enter untapped"; "Enter tapped" ] in
  let opts_decline = [ "Decline"; "Pay 2 life to enter untapped" ] in
  let opts_forced = [ "Enter tapped"; "Pay 2 life (still enters tapped)" ] in
  (* Castable 1-drop: pay 2 life regardless of label or option order *)
  [%test_eq: int list]
    [ 1 ]
    (Bot_planner.choose_options
       v_with_1drop
       ~header:"Steam Vents"
       ~min_choices:1
       ~max_choices:1
       ~options:opts_normal);
  [%test_eq: int list]
    [ 0 ]
    (Bot_planner.choose_options
       v_with_1drop
       ~header:"Steam Vents"
       ~min_choices:1
       ~max_choices:1
       ~options:opts_swapped);
  [%test_eq: int list]
    [ 1 ]
    (Bot_planner.choose_options
       v_with_1drop
       ~header:"Steam Vents"
       ~min_choices:1
       ~max_choices:1
       ~options:opts_decline);
  (* No immediate 1-drop play: enter tapped regardless of label or option order *)
  [%test_eq: int list]
    [ 0 ]
    (Bot_planner.choose_options
       v_no_1drop
       ~header:"Steam Vents"
       ~min_choices:1
       ~max_choices:1
       ~options:opts_normal);
  [%test_eq: int list]
    [ 1 ]
    (Bot_planner.choose_options
       v_no_1drop
       ~header:"Steam Vents"
       ~min_choices:1
       ~max_choices:1
       ~options:opts_swapped);
  [%test_eq: int list]
    [ 0 ]
    (Bot_planner.choose_options
       v_no_1drop
       ~header:"Steam Vents"
       ~min_choices:1
       ~max_choices:1
       ~options:opts_decline);
  (* Forced tapped by another effect: never pay life even with a 1-drop! *)
  [%test_eq: int list]
    [ 0 ]
    (Bot_planner.choose_options
       v_with_1drop
       ~header:"Steam Vents"
       ~min_choices:1
       ~max_choices:1
       ~options:opts_forced)
;;

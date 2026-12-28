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
       ~options:opts_forced);
  (* P2 #7: Steam Vents ([{U}]/[{R}]) with 0 existing mana and only Swords to Plowshares
     ([{W}]) in hand cannot cast Swords — must choose "Enter tapped", NOT pay 2 life! *)
  let swords = find_playgroup "Swords to Plowshares" in
  let v_off_color = mk_hand_view [ swords ] in
  [%test_eq: int list]
    [ 0 ]
    (Bot_planner.choose_options
       v_off_color
       ~header:"Steam Vents"
       ~min_choices:1
       ~max_choices:1
       ~options:opts_normal)
;;

let%test_unit "Astra Review #3 bot & replay regressions: P1 #5 (Shared_card_allocator \
               journal), P1 #6 (Damn Overload reservation), P2 #3 (stack creature \
               roles), P2 #4 (fetch conditional target), P2 #5 (Vandalblast vs \
               non-artifact), P2 #6 (projected shockland + pain life)"
  =
  let pod = playgroup_pod () in
  (* 1. P1 #5: Historical journals with actual Foretell + Disguise combat blockers verify
        cleanly under BOTH Shared_card_no_foretell (9751750) AND Disjoint_no_foretell
        (57281db), and re-export preserves their encoding! *)
  let falcon = find_playgroup "Coveted Falcon" in
  let island = find_playgroup "Island" in
  let sol_ring = find_playgroup "Sol Ring" in
  let plains = find_playgroup "Plains" in
  let swamp = find_playgroup "Swamp" in
  let mountain =
    List.find_exn
      (Sample_decks.default_pod
       |> List.concat_map ~f:(fun (_, (d : Deck.t)) -> d.commander :: d.mainboard))
      ~f:(fun c -> String.equal c.name "Mountain")
  in
  let dbf : Card.Oracle_card.t =
    { name = "Delayed Blast Fireball"
    ; mana_cost = Card.Mana_cost.make ~generic:1 [ R; R ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ R ]
    ; oracle_text = "Foretell {4}{R}{R}"
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = External
    }
  in
  let zedruu_cmd = (List.hd_exn pod |> snd).commander in
  let disguise_decks =
    let d0 : Deck.t =
      { name = "DisguiseRec"
      ; commander = zedruu_cmd
      ; partner = None
      ; mainboard =
          List.init 33 ~f:(fun _ -> island)
          @ List.init 22 ~f:(fun _ -> sol_ring)
          @ List.init 22 ~f:(fun _ -> dbf)
          @ List.init 22 ~f:(fun _ -> falcon)
      ; attractions = []
      ; wishboard = []
      ; primer = ""
      }
    in
    let bears_deck : Deck.t =
      { name = "BlockerRec"
      ; commander = zedruu_cmd
      ; partner = None
      ; mainboard =
          List.init 50 ~f:(fun _ -> mountain)
          @ List.init 49 ~f:(fun _ -> find_playgroup "Bazaar Trader")
      ; attractions = []
      ; wishboard = []
      ; primer = ""
      }
    in
    [ Seat.Seat_0, d0; Seat.Seat_1, bears_deck ]
  in
  let record_disguise_combat ~allocator ~unversioned_public_flag ~encoding_opt =
    let eng_rec =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 801)
        ~seed:11
        ~max_turns:8
        ~enable_talk:false
        ~opening_mulligans:false
        ~decks:disguise_decks
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.Inspect.set_public_id_allocator eng_rec allocator;
    let recorder =
      Replay_journal.Recorder.create
        ~game_id:(Ids.Game_id.of_int 801)
        ~seed:11
        ~max_turns:8
        ~enable_talk:false
        ~opening_mulligans:false
        ~decks:disguise_decks
        ()
    in
    let saw_foretell = ref false in
    let saw_disguise_block = ref false in
    let rec_act seat action =
      let ok = Result.is_ok (Cr_engine.apply_action eng_rec seat action) in
      Replay_journal.Recorder.record_action recorder ~seat ~action ~expected_ok:ok;
      assert ok
    in
    let rec drive steps =
      if steps >= 180 || !saw_disguise_block
      then ()
      else (
        match Cr_engine.advance eng_rec with
        | Finished _ | Needs_talk _ -> ()
        | Needs_decision { seat; prompt; _ } ->
          let action =
            match prompt with
            | Priority choices ->
              let find_idx f =
                List.find_mapi choices ~f:(fun i c -> Option.some_if (f c) i)
              in
              (match
                 find_idx (function
                   | Play_land _ -> true
                   | _ -> false)
               with
               | Some i -> Action.Choose_legal_index { index = i; mana_constraint = None }
               | None ->
                 (match
                    find_idx (function
                      | Special_action { action = `Foretell; _ } -> not !saw_foretell
                      | _ -> false)
                  with
                  | Some i ->
                    saw_foretell := true;
                    Choose_legal_index { index = i; mana_constraint = None }
                  | None ->
                    (match
                       find_idx (function
                         | Cast_spell { card_name; _ } ->
                           String.is_substring card_name ~substring:"Sol Ring"
                           || (!saw_foretell
                               && String.is_substring card_name ~substring:"Disguise")
                           || String.is_substring card_name ~substring:"Bazaar Trader"
                         | _ -> false)
                     with
                     | Some i -> Choose_legal_index { index = i; mana_constraint = None }
                     | None -> Pass { standing_yield = None })))
            | Declare_attackers { eligible_attackers; legal_defenders } ->
              (match eligible_attackers, legal_defenders with
               | a :: _, d :: _ when Seat.equal seat Seat_0 ->
                 Declare_attackers [ { attacker = a; defender = d } ]
               | _ -> Declare_attackers [])
            | Declare_blockers { incoming_attackers; eligible_blockers } ->
              (match incoming_attackers, eligible_blockers with
               | atk :: _, blk :: _ ->
                 saw_disguise_block := true;
                 Declare_blockers [ { blocker = blk; attacker = atk } ]
               | _ -> Declare_blockers [])
            | _ -> Cr_engine.fallback_action eng_rec prompt
          in
          rec_act seat action;
          drive (steps + 1))
    in
    drive 0;
    assert !saw_foretell;
    assert !saw_disguise_block;
    let base =
      Replay_journal.Recorder.finalize ~events:(Cr_engine.events eng_rec) recorder
    in
    { base with
      public_face_down_ids = unversioned_public_flag
    ; face_down_id_encoding = encoding_opt
    ; legacy_pre_track_b_until_step = None
    }
  in
  let j_9751750 =
    record_disguise_combat
      ~allocator:`Shared_card_no_foretell
      ~unversioned_public_flag:false
      ~encoding_opt:None
  in
  let j_57281db =
    record_disguise_combat
      ~allocator:`Disjoint_no_foretell
      ~unversioned_public_flag:true
      ~encoding_opt:None
  in
  let j_ba0d59a =
    record_disguise_combat
      ~allocator:`Disjoint_all
      ~unversioned_public_flag:true
      ~encoding_opt:(Some Replay_journal.Face_down_id_encoding.Disjoint_public_ids)
  in
  let j_v2 =
    record_disguise_combat
      ~allocator:`Disjoint_all
      ~unversioned_public_flag:true
      ~encoding_opt:(Some Replay_journal.Face_down_id_encoding.Disjoint_public_ids_v2)
  in
  assert (Result.is_ok (Replay_journal.verify ~check_invariants:true j_9751750));
  assert (Result.is_ok (Replay_journal.verify ~check_invariants:true j_57281db));
  assert (Result.is_ok (Replay_journal.verify ~check_invariants:true j_ba0d59a));
  assert (Result.is_ok (Replay_journal.verify ~check_invariants:true j_v2));
  (* 2. P1 #6: Two Plains, three Swamps, Damn + Swords in hand, 6 opposing creatures, and
     NO land drop left -> planner MUST select Damn [Overload] with mana_constraint = None,
     accepted by engine! *)
  let damn = find_playgroup "Damn" in
  let swords = find_playgroup "Swords to Plowshares" in
  let bears = find_playgroup "Bazaar Trader" in
  let eng_damn2 =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 803)
      ~seed:1
      ~opening_mulligans:false
      ~enable_talk:false
      ~decks:
        (List.map pod ~f:(fun (s, (d : Deck.t)) ->
           if Seat.equal s Seat_0
           then s, { d with mainboard = List.init 99 ~f:(fun _ -> plains) }
           else s, d))
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.Inspect.set_phase eng_damn2 ~active:Seat_0 Precombat_main;
  (* Play 1 Plains so land drop for the turn is spent, then add 1 Plains + 3 Swamps (= 2
     Plains + 3 Swamps total) and 6 opposing creatures. *)
  (match advance_to_decision eng_damn2 with
   | Seat_0, Priority choices ->
     let land_i =
       List.find_mapi choices ~f:(fun i -> function
         | Action.Legal_choice.Play_land _ -> Some i
         | _ -> None)
       |> Option.value_exn
     in
     Cr_engine.apply_action
       eng_damn2
       Seat_0
       (Choose_legal_index { index = land_i; mana_constraint = None })
     |> Result.ok_or_failwith
   | _, p -> raise_s [%message "Expected Seat_0 land play" (p : Action.Prompt_kind.t)]);
  ignore
    (Cr_engine.Inspect.put_on_battlefield eng_damn2 ~owner:Seat_0 plains
     : Cr_types.Cr_object.t);
  ignore
    (Cr_engine.Inspect.put_on_battlefield eng_damn2 ~owner:Seat_0 swamp
     : Cr_types.Cr_object.t);
  ignore
    (Cr_engine.Inspect.put_on_battlefield eng_damn2 ~owner:Seat_0 swamp
     : Cr_types.Cr_object.t);
  ignore
    (Cr_engine.Inspect.put_on_battlefield eng_damn2 ~owner:Seat_0 swamp
     : Cr_types.Cr_object.t);
  for _ = 1 to 6 do
    ignore
      (Cr_engine.Inspect.put_on_battlefield eng_damn2 ~owner:Seat_1 bears
       : Cr_types.Cr_object.t)
  done;
  ignore
    (Cr_engine.Inspect.put_in_hand eng_damn2 ~owner:Seat_0 damn : Cr_types.Cr_object.t);
  ignore
    (Cr_engine.Inspect.put_in_hand eng_damn2 ~owner:Seat_0 swords : Cr_types.Cr_object.t);
  (match advance_to_decision eng_damn2 with
   | Seat_0, Priority choices ->
     let view = Cr_engine.project_for_seat eng_damn2 Seat_0 in
     let ledger = Table_talk.Social_ledger.empty ~self:Seat_0 in
     let chosen = Bot_planner.choose_priority_action view ~ledger ~choices in
     (match chosen with
      | Choose_legal_index { index; mana_constraint } ->
        let choice = List.nth_exn choices index in
        (match choice with
         | Cast_spell { card_name; _ } ->
           assert (String.is_substring card_name ~substring:"[Overload]");
           [%test_eq: Action.Mana_constraint.t option] None mana_constraint
         | other ->
           raise_s [%message "Expected Damn [Overload]" (other : Action.Legal_choice.t)])
      | other -> raise_s [%message "Expected Choose_legal_index" (other : Action.t)]);
     assert (Result.is_ok (Cr_engine.apply_action eng_damn2 Seat_0 chosen))
   | _, p -> raise_s [%message "Expected Seat_0 Priority" (p : Action.Prompt_kind.t)]);
  (* Review #4 P1 #4: Extus, Oriq Overlord // Awaken the Blood Avatar front face with 1
     Plains, 2 Swamps, 2 Mountains + Swords must NOT set leave_open=[W]! *)
  let extus : Card.Oracle_card.t =
    { name = "Extus, Oriq Overlord // Awaken the Blood Avatar"
    ; mana_cost = Card.Mana_cost.make ~generic:1 [ W; B; B ]
    ; types = [ Creature ]
    ; is_legendary = true
    ; color_identity = [ W; B; R ]
    ; oracle_text = "Double strike"
    ; power = Some 2
    ; toughness = Some 4
    ; keywords = [ Double_strike ]
    ; effect_spec = Vanilla_creature
    }
  in
  let eng_extus =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 804)
      ~seed:1
      ~opening_mulligans:false
      ~enable_talk:false
      ~decks:
        (List.map pod ~f:(fun (s, (d : Deck.t)) ->
           if Seat.equal s Seat_0
           then s, { d with mainboard = List.init 99 ~f:(fun _ -> plains) }
           else s, d))
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.Inspect.set_phase eng_extus ~active:Seat_0 Precombat_main;
  (match advance_to_decision eng_extus with
   | Seat_0, Priority choices ->
     let land_i =
       List.find_mapi choices ~f:(fun i -> function
         | Action.Legal_choice.Play_land _ -> Some i
         | _ -> None)
       |> Option.value_exn
     in
     Cr_engine.apply_action
       eng_extus
       Seat_0
       (Choose_legal_index { index = land_i; mana_constraint = None })
     |> Result.ok_or_failwith
   | _, p -> raise_s [%message "Expected Seat_0 land play" (p : Action.Prompt_kind.t)]);
  ignore
    (Cr_engine.Inspect.put_on_battlefield eng_extus ~owner:Seat_0 swamp
     : Cr_types.Cr_object.t);
  ignore
    (Cr_engine.Inspect.put_on_battlefield eng_extus ~owner:Seat_0 swamp
     : Cr_types.Cr_object.t);
  ignore
    (Cr_engine.Inspect.put_on_battlefield eng_extus ~owner:Seat_0 mountain
     : Cr_types.Cr_object.t);
  ignore
    (Cr_engine.Inspect.put_on_battlefield eng_extus ~owner:Seat_0 mountain
     : Cr_types.Cr_object.t);
  ignore
    (Cr_engine.Inspect.put_in_hand eng_extus ~owner:Seat_0 extus : Cr_types.Cr_object.t);
  ignore
    (Cr_engine.Inspect.put_in_hand eng_extus ~owner:Seat_0 swords : Cr_types.Cr_object.t);
  (match advance_to_decision eng_extus with
   | Seat_0, Priority choices ->
     let view = Cr_engine.project_for_seat eng_extus Seat_0 in
     let ledger = Table_talk.Social_ledger.empty ~self:Seat_0 in
     let chosen = Bot_planner.choose_priority_action view ~ledger ~choices in
     (match chosen with
      | Choose_legal_index { index; mana_constraint } ->
        (match List.nth_exn choices index with
         | Cast_spell { card_name; _ } ->
           assert (String.is_substring card_name ~substring:"Extus");
           [%test_eq: Action.Mana_constraint.t option] None mana_constraint
         | other ->
           raise_s
             [%message "Expected Extus front-face cast" (other : Action.Legal_choice.t)])
      | other -> raise_s [%message "Expected Choose_legal_index" (other : Action.t)]);
     assert (Result.is_ok (Cr_engine.apply_action eng_extus Seat_0 chosen))
   | _, p -> raise_s [%message "Expected Seat_0 Priority" (p : Action.Prompt_kind.t)]);
  (* Review #5 P1 #6: Spent land drop, 1 Island + 2 Plains, disguised Coveted Falcon, and
     Swan Song in hand -> planner MUST NOT attach leave_open=[U] to Turn face up, and the
     chosen action MUST be accepted by Cr_engine! *)
  let swan_song = find_playgroup "Swan Song" in
  let eng_tu =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 805)
      ~seed:1
      ~opening_mulligans:false
      ~enable_talk:false
      ~decks:
        (List.map pod ~f:(fun (s, (d : Deck.t)) ->
           if Seat.equal s Seat_0
           then s, { d with mainboard = List.init 99 ~f:(fun _ -> plains) }
           else s, d))
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.Inspect.set_phase eng_tu ~active:Seat_0 Precombat_main;
  let f_tu = Cr_engine.Inspect.put_in_hand eng_tu ~owner:Seat_0 falcon in
  Cr_engine.Inspect.add_mana eng_tu Seat_0 Colorless 3;
  (match advance_to_decision eng_tu with
   | Seat_0, Priority choices ->
     let dis_i =
       List.find_mapi choices ~f:(fun i -> function
         | Action.Legal_choice.Cast_spell { card_id; card_name; _ }
           when Ids.Card_instance_id.equal card_id f_tu.id
                && String.is_substring card_name ~substring:"Disguise" -> Some i
         | _ -> None)
       |> Option.value_exn
     in
     Cr_engine.apply_action
       eng_tu
       Seat_0
       (Choose_legal_index { index = dis_i; mana_constraint = None })
     |> Result.ok_or_failwith
   | _, p -> raise_s [%message "Expected Disguise choice" (p : Action.Prompt_kind.t)]);
  let rec settle_tu guard =
    if guard <= 0 || Cr_types.Zone.equal f_tu.zone Battlefield
    then ()
    else (
      match Cr_engine.advance eng_tu with
      | Finished _ | Needs_talk _ -> ()
      | Needs_decision { seat; prompt; _ } ->
        Cr_engine.apply_action eng_tu seat (Cr_engine.fallback_action eng_tu prompt)
        |> Result.ok_or_failwith;
        settle_tu (guard - 1))
  in
  settle_tu 20;
  assert (Cr_types.Zone.equal f_tu.zone Battlefield && f_tu.face_down);
  (* Spend land drop (1 Plains), then add 1 Plains + 1 Island and Swan Song in hand. *)
  (match advance_to_decision eng_tu with
   | Seat_0, Priority choices ->
     let land_i =
       List.find_mapi choices ~f:(fun i -> function
         | Action.Legal_choice.Play_land _ -> Some i
         | _ -> None)
       |> Option.value_exn
     in
     Cr_engine.apply_action
       eng_tu
       Seat_0
       (Choose_legal_index { index = land_i; mana_constraint = None })
     |> Result.ok_or_failwith
   | _, p -> raise_s [%message "Expected Seat_0 land play" (p : Action.Prompt_kind.t)]);
  ignore
    (Cr_engine.Inspect.put_on_battlefield eng_tu ~owner:Seat_0 plains
     : Cr_types.Cr_object.t);
  ignore
    (Cr_engine.Inspect.put_on_battlefield eng_tu ~owner:Seat_0 island
     : Cr_types.Cr_object.t);
  ignore
    (Cr_engine.Inspect.put_in_hand eng_tu ~owner:Seat_0 swan_song : Cr_types.Cr_object.t);
  (match advance_to_decision eng_tu with
   | Seat_0, Priority choices ->
     let view = Cr_engine.project_for_seat eng_tu Seat_0 in
     let ledger = Table_talk.Social_ledger.empty ~self:Seat_0 in
     let chosen = Bot_planner.choose_priority_action view ~ledger ~choices in
     (match chosen with
      | Choose_legal_index { index; mana_constraint } ->
        (match List.nth_exn choices index with
         | Cast_spell { card_name; _ } ->
           assert (String.is_substring card_name ~substring:"Turn face up");
           [%test_eq: Action.Mana_constraint.t option] None mana_constraint
         | other ->
           raise_s [%message "Expected Turn face up" (other : Action.Legal_choice.t)])
      | other -> raise_s [%message "Expected Choose_legal_index" (other : Action.t)]);
     assert (Result.is_ok (Cr_engine.apply_action eng_tu Seat_0 chosen))
   | _, p -> raise_s [%message "Expected Seat_0 Priority" (p : Action.Prompt_kind.t)]);
  (* 3. P2 #3: Creature spells on stack classify as Creature_threat (matching hand!). *)
  List.iter
    [ "Bazaar Trader"
    ; "Torrential Gearhulk"
    ; "Coveted Falcon"
    ; "Nelly Borca, Impulsive Accuser"
    ; "Psychosis Crawler"
    ]
    ~f:(fun name ->
      let def = Cr_card_dsl.lookup_by_name name |> Option.value_exn in
      [%test_eq: Bot_state_eval.Card_role.t]
        Creature_threat
        (Bot_belief.For_testing.role_of_stack_spell def));
  (* 4. P2 #4: Scalding Tarn with Mystic Sanctuary as sole target enters tapped on T1! *)
  let tarn = find_playgroup "Scalding Tarn" in
  let sanctuary = find_playgroup "Mystic Sanctuary" in
  assert (
    Bot_mulligan.For_testing.land_enters_tapped
      ~deck_lands:[ sanctuary ]
      ~controlled_lands:0
      ~controlled_basic_types:[]
      ~controlled_basic_land_count:0
      ~num_alive_opponents:3
      ~turn:1
      tarn);
  (* 5. P2 #5: Dawn's Truce with only Bazaar Trader (non-artifact) declines gift against
     overloaded Vandalblast! *)
  let v_vandal : View.Seat_view.t =
    { game_id = Ids.Game_id.of_int 1
    ; for_seat = Seat_0
    ; turn = 4
    ; active_seat = Seat_1
    ; priority_seat = Seat_0
    ; phase = Precombat_main
    ; players =
        List.map Seat.all ~f:(fun s ->
          { View.Public_player_summary.seat = s
          ; deck_name = "Test"
          ; alive = true
          ; life = 40
          ; hand_count = 3
          ; library_count = 60
          ; graveyard_top = []
          ; graveyard_top_cards = []
          ; command_zone = []
          ; commander_color_identity = [ W ]
          ; has_commander_identity = true
          ; commander_casts = []
          ; emblems = []
          ; rules_status = None
          ; commander_damage_taken = []
          ; open_mana_sources = 0
          ; floating_mana = []
          })
    ; battlefield =
        [ { instance_id = Ids.Card_instance_id.of_int 10
          ; oracle = bears
          ; owner = Seat_0
          ; controller = Seat_0
          ; tapped = false
          ; prepared_spell = None
          ; rules_status = None
          ; summoning_sick = false
          ; plus_one_counters = 0
          ; damage_marked = 0
          ; is_commander = false
          ; is_token = false
          ; evaluated_mana = None
          }
        ]
    ; stack =
        [ { stack_id = Ids.Stack_item_id.of_int 2
          ; source_card_id = Ids.Card_instance_id.of_int 20
          ; controller = Seat_0
          ; owner = Some Seat_0
          ; is_copy = false
          ; is_commander = false
          ; card_name = "Dawn's Truce"
          ; oracle_text = ""
          ; target = None
          ; additional_targets = []
          ; announcements = []
          }
        ; { stack_id = Ids.Stack_item_id.of_int 1
          ; source_card_id = Ids.Card_instance_id.of_int 21
          ; controller = Seat_1
          ; owner = Some Seat_1
          ; is_copy = false
          ; is_commander = false
          ; card_name = "Vandalblast"
          ; oracle_text = ""
          ; target = None
          ; additional_targets = []
          ; announcements = [ "Overload" ]
          }
        ]
    ; my_hand = []
    ; privately_revealed_to_me = []
    ; revealed_card_zones = []
    ; recent_talk = []
    ; recent_public_log = []
    }
  in
  [%test_eq: int list]
    [ 0 ]
    (Bot_planner.choose_options
       v_vandal
       ~header:"Promise a gift to an opponent?"
       ~min_choices:1
       ~max_choices:1
       ~options:[ "No gift"; "Seat_1"; "Seat_2"; "Seat_3" ]);
  (* 6. P2 #6: At 3 life, 2 colorless lands + 2 pay-1-life white sources + revealed Steam
     Vents (2 life to enter untapped) + Fumigate needs 4 life -> wipe prob < 1.0! *)
  let steam_vents = find_playgroup "Steam Vents" in
  let fumigate = find_playgroup "Fumigate" in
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
  let pay_w_cap =
    [ Card.Mana_capability.Choice
        { colors = [ W ]
        ; colorless = false
        ; amount = 1
        ; activation_generic = 0
        ; life_cost = 1
        ; sacrifice_self = false
        }
    ]
  in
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
  let mk_perm id oracle caps =
    { Card.Permanent_view.instance_id = Ids.Card_instance_id.of_int id
    ; oracle
    ; owner = Seat_1
    ; controller = Seat_1
    ; tapped = false
    ; prepared_spell = None
    ; rules_status = None
    ; summoning_sick = false
    ; plus_one_counters = 0
    ; damage_marked = 0
    ; is_commander = false
    ; is_token = false
    ; evaluated_mana = Some caps
    }
  in
  let mk_life_view life : View.Seat_view.t =
    { game_id = Ids.Game_id.of_int 1
    ; for_seat = Seat_0
    ; turn = 5
    ; active_seat = Seat_0
    ; priority_seat = Seat_0
    ; phase = Precombat_main
    ; players =
        List.map Seat.all ~f:(fun s ->
          { View.Public_player_summary.seat = s
          ; deck_name = "Test"
          ; alive = true
          ; life = (if Seat.equal s Seat_1 then life else 40)
          ; hand_count = (if Seat.equal s Seat_1 then 2 else 0)
          ; library_count = (if Seat.equal s Seat_1 then 0 else 60)
          ; graveyard_top = []
          ; graveyard_top_cards = []
          ; command_zone = []
          ; commander_color_identity = [ W; U; R ]
          ; has_commander_identity = true
          ; commander_casts = []
          ; emblems = []
          ; rules_status = None
          ; commander_damage_taken = []
          ; open_mana_sources = (if Seat.equal s Seat_1 then 4 else 0)
          ; floating_mana = []
          })
    ; battlefield =
        [ mk_perm 1 wastes colorless_cap
        ; mk_perm 2 wastes colorless_cap
        ; mk_perm 3 wastes pay_w_cap
        ; mk_perm 4 wastes pay_w_cap
        ]
    ; stack = []
    ; my_hand = []
    ; privately_revealed_to_me =
        [ Seat_1, { instance_id = Ids.Card_instance_id.of_int 50; oracle = steam_vents }
        ; Seat_1, { instance_id = Ids.Card_instance_id.of_int 51; oracle = fumigate }
        ]
    ; revealed_card_zones =
        [ Ids.Card_instance_id.of_int 50, View.Revealed_zone.Hand
        ; Ids.Card_instance_id.of_int 51, View.Revealed_zone.Hand
        ]
    ; recent_talk = []
    ; recent_public_log = []
    }
  in
  let opp_at_3 = Map.find_exn (Bot_belief.infer (mk_life_view 3)).opponents Seat_1 in
  let opp_at_4 = Map.find_exn (Bot_belief.infer (mk_life_view 4)).opponents Seat_1 in
  assert (Float.(opp_at_3.p_board_wipe_next_turn = 0.0));
  assert (Float.(opp_at_4.p_board_wipe_next_turn = 1.0));
  (* Review #4 P2 #3: Dawn's Truce with Ancient Den (artifact land) promises gift against
     overloaded Vandalblast! *)
  let ancient_den : Card.Oracle_card.t =
    { name = "Ancient Den"
    ; mana_cost = Card.Mana_cost.zero
    ; types = [ Artifact; Land ]
    ; is_legendary = false
    ; color_identity = [ W ]
    ; oracle_text = "{T}: Add {W}."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Basic_or_dual_land [ W ]
    }
  in
  let v_ancient_den =
    { v_vandal with
      battlefield = [ { (List.hd_exn v_vandal.battlefield) with oracle = ancient_den } ]
    }
  in
  let ad_choice =
    Bot_planner.choose_options
      v_ancient_den
      ~header:"Promise a gift to an opponent?"
      ~min_choices:1
      ~max_choices:1
      ~options:[ "No gift"; "Seat_1"; "Seat_2"; "Seat_3" ]
  in
  assert (not (List.equal Int.equal ad_choice [ 0 ]));
  (* Review #4 P2 #4: Revealed Sink into Stupor (MDFC boltland) + Fumigate at 40 life
     yields wipe probability 1.0, and at 3 life yields 0.0! *)
  let sink_into_stupor = find_playgroup "Sink into Stupor" in
  let mk_sink_view life =
    { (mk_life_view life) with
      privately_revealed_to_me =
        [ ( Seat_1
          , { instance_id = Ids.Card_instance_id.of_int 50; oracle = sink_into_stupor } )
        ; Seat_1, { instance_id = Ids.Card_instance_id.of_int 51; oracle = fumigate }
        ]
    }
  in
  let opp_sink_40 = Map.find_exn (Bot_belief.infer (mk_sink_view 40)).opponents Seat_1 in
  let opp_sink_3 = Map.find_exn (Bot_belief.infer (mk_sink_view 3)).opponents Seat_1 in
  assert (Float.(opp_sink_40.p_board_wipe_next_turn = 1.0));
  assert (Float.(opp_sink_3.p_board_wipe_next_turn = 0.0));
  (* Review #4 P2 #5: Soporific Springs (blue MDFC boltland) with 0 existing mana and only
     Swords to Plowshares ([{W}]) in hand chooses "Enter tapped"! *)
  let v_soporific =
    { v_vandal with
      turn = 1
    ; active_seat = Seat_0
    ; priority_seat = Seat_0
    ; battlefield = []
    ; stack = []
    ; my_hand = [ { instance_id = Ids.Card_instance_id.of_int 99; oracle = swords } ]
    }
  in
  [%test_eq: int list]
    [ 0 ]
    (Bot_planner.choose_options
       v_soporific
       ~header:"Soporific Springs"
       ~min_choices:1
       ~max_choices:1
       ~options:[ "Enter tapped"; "Pay 3 life to enter untapped" ]);
  (* Review #4 P2 #2: Scalding Tarn must NOT fetch an Island that is already held in hand
     (remaining library has zero Islands/Mountains)! *)
  let counterspell =
    { swords with
      name = "UU Spell"
    ; mana_cost = Card.Mana_cost.make [ U; U ]
    ; types = [ Sorcery ]
    ; color_identity = [ U ]
    ; oracle_text = "Draw two cards."
    }
  in
  let make_mull_view hand =
    { v_vandal with
      turn = 1
    ; active_seat = Seat_0
    ; priority_seat = Seat_0
    ; battlefield = []
    ; stack = []
    ; my_hand =
        List.mapi hand ~f:(fun i oracle ->
          { View.Hand_card_view.instance_id = Ids.Card_instance_id.of_int (200 + i)
          ; oracle
          })
    }
  in
  let hand_tarn =
    [ island; tarn; counterspell; counterspell; counterspell; counterspell; counterspell ]
  in
  let hand_two_islands =
    [ island
    ; island
    ; counterspell
    ; counterspell
    ; counterspell
    ; counterspell
    ; counterspell
    ]
  in
  let known_deck_one_island =
    [ island; tarn ] @ List.init 97 ~f:(fun _ -> counterspell)
  in
  let known_deck_two_islands =
    [ island; island ] @ List.init 97 ~f:(fun _ -> counterspell)
  in
  let ids7 = List.init 7 ~f:(fun i -> Ids.Card_instance_id.of_int (200 + i)) in
  let eval_tarn =
    Bot_mulligan.evaluate_opening_hand
      ~known_deck:known_deck_one_island
      (make_mull_view hand_tarn)
      ~mulligans_taken:0
      ~bottom_if_keep:0
      ~can_mulligan:true
      ~hand_card_ids:ids7
  in
  let eval_two_islands =
    Bot_mulligan.evaluate_opening_hand
      ~known_deck:known_deck_two_islands
      (make_mull_view hand_two_islands)
      ~mulligans_taken:0
      ~bottom_if_keep:0
      ~can_mulligan:true
      ~hand_card_ids:ids7
  in
  assert (Float.(eval_tarn.keep_ev < eval_two_islands.keep_ev));
  (* Review #5 P2 #2: Fetch target depletion — Scalding Tarn + Flooded Strand with only
     ONE Island remaining in library (zero rollout draws) MUST score strictly lower than
     two actual Islands (cannot fetch the sole Island twice)! *)
  let strand : Card.Oracle_card.t =
    { tarn with
      name = "Flooded Strand"
    ; oracle_text =
        "{T}, Pay 1 life, Sacrifice Flooded Strand: Search your library for a Plains or \
         Island card, put it onto the battlefield, then shuffle."
    }
  in
  let hand_two_fetches =
    [ tarn; strand; counterspell; counterspell; counterspell; counterspell; counterspell ]
  in
  let deck_two_fetches_one_island =
    [ tarn; strand; island ] @ List.init 96 ~f:(fun _ -> counterspell)
  in
  let no_draw_cfg =
    { Bot_mulligan.Config.keep_rollouts = 0
    ; mull_samples = 0
    ; rollouts_per_mull_sample = 0
    ; max_mulligans = 0
    }
  in
  let eval_two_fetches =
    Bot_mulligan.evaluate_opening_hand
      ~config:no_draw_cfg
      ~known_deck:deck_two_fetches_one_island
      (make_mull_view hand_two_fetches)
      ~mulligans_taken:0
      ~bottom_if_keep:0
      ~can_mulligan:false
      ~hand_card_ids:ids7
  in
  let eval_two_actual_islands =
    Bot_mulligan.evaluate_opening_hand
      ~config:no_draw_cfg
      ~known_deck:known_deck_two_islands
      (make_mull_view hand_two_islands)
      ~mulligans_taken:0
      ~bottom_if_keep:0
      ~can_mulligan:false
      ~hand_card_ids:ids7
  in
  assert (Float.(eval_two_fetches.keep_ev < eval_two_actual_islands.keep_ev));
  (* Review #6 P2 #1: Fetch depletion MUST also remove the fetched land from the
     pre-sampled rollout draw pile so a 1-rollout simulation cannot fetch the sole Island
     AND draw that same Island later! *)
  let one_rollout_cfg =
    { Bot_mulligan.Config.keep_rollouts = 1
    ; mull_samples = 0
    ; rollouts_per_mull_sample = 0
    ; max_mulligans = 0
    }
  in
  let make_mull_view_gid gid hand =
    { (make_mull_view hand) with game_id = Ids.Game_id.of_int gid }
  in
  let hand_one_tarn =
    [ tarn
    ; counterspell
    ; counterspell
    ; counterspell
    ; counterspell
    ; counterspell
    ; counterspell
    ]
  in
  let deck_tarn_one_island = [ tarn; island ] @ List.init 97 ~f:(fun _ -> counterspell) in
  let eval_tarn_r1 =
    Bot_mulligan.evaluate_opening_hand
      ~config:one_rollout_cfg
      ~known_deck:deck_tarn_one_island
      (make_mull_view_gid 154 hand_one_tarn)
      ~mulligans_taken:0
      ~bottom_if_keep:0
      ~can_mulligan:false
      ~hand_card_ids:ids7
  in
  let eval_two_islands_r1 =
    Bot_mulligan.evaluate_opening_hand
      ~config:one_rollout_cfg
      ~known_deck:known_deck_two_islands
      (make_mull_view_gid 154 hand_two_islands)
      ~mulligans_taken:0
      ~bottom_if_keep:0
      ~can_mulligan:false
      ~hand_card_ids:ids7
  in
  assert (Float.(eval_tarn_r1.keep_ev < eval_two_islands_r1.keep_ev));
  (* Review #6 P1 #1: Historical Pongify-vs-disguised-Falcon journal (pre-redacted summary
     "Destroyed Coveted Falcon; Seat_0 creates a 3/3 Ape token") verifies cleanly under
     Physical_legacy, Shared_card_allocator, Disjoint_public_ids_v1, AND
     Disjoint_public_ids! *)
  let pongify : Card.Oracle_card.t =
    { name = "Pongify"
    ; mana_cost = Card.Mana_cost.make [ U ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ U ]
    ; oracle_text =
        "Destroy target creature. It can't be regenerated. Its controller creates a 3/3 \
         green Ape creature token."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = External
    }
  in
  let pongify_decks =
    let d0 : Deck.t =
      { name = "PongifyVictim"
      ; commander = zedruu_cmd
      ; partner = None
      ; mainboard =
          List.init 33 ~f:(fun _ -> island)
          @ List.init 33 ~f:(fun _ -> sol_ring)
          @ List.init 33 ~f:(fun _ -> falcon)
      ; attractions = []
      ; wishboard = []
      ; primer = ""
      }
    in
    let d1 : Deck.t =
      { name = "PongifyCaster"
      ; commander = zedruu_cmd
      ; partner = None
      ; mainboard =
          List.init 33 ~f:(fun _ -> island)
          @ List.init 33 ~f:(fun _ -> sol_ring)
          @ List.init 33 ~f:(fun _ -> pongify)
      ; attractions = []
      ; wishboard = []
      ; primer = ""
      }
    in
    [ Seat.Seat_0, d0; Seat.Seat_1, d1 ]
  in
  let eng_pong =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 806)
      ~seed:11
      ~max_turns:8
      ~enable_talk:false
      ~opening_mulligans:false
      ~decks:pongify_decks
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.Inspect.set_record_legacy_summaries eng_pong (Some `Pre_redacted);
  let rec_pong =
    Replay_journal.Recorder.create
      ~game_id:(Ids.Game_id.of_int 806)
      ~seed:11
      ~max_turns:8
      ~enable_talk:false
      ~opening_mulligans:false
      ~decks:pongify_decks
      ()
  in
  let saw_pong = ref false in
  let rec drive_pong steps =
    if steps >= 180 || !saw_pong
    then ()
    else (
      match Cr_engine.advance eng_pong with
      | Finished _ | Needs_talk _ -> ()
      | Needs_decision { seat; prompt; _ } ->
        let action =
          match prompt with
          | Priority choices ->
            let find_idx f =
              List.find_mapi choices ~f:(fun i c -> Option.some_if (f c) i)
            in
            (match
               find_idx (function
                 | Play_land _ -> true
                 | _ -> false)
             with
             | Some i -> Action.Choose_legal_index { index = i; mana_constraint = None }
             | None ->
               (match
                  find_idx (function
                    | Cast_spell { card_name; target = Some (Permanent tid); _ }
                      when Cr_engine.Inspect.turn eng_pong >= 3 ->
                      String.is_substring card_name ~substring:"Pongify"
                      && Ids.Card_instance_id.to_int tid >= 1_000_000
                    | _ -> false)
                with
                | Some i ->
                  saw_pong := true;
                  Choose_legal_index { index = i; mana_constraint = None }
                | None ->
                  (match
                     find_idx (function
                       | Cast_spell { card_name; _ } ->
                         String.is_substring card_name ~substring:"Sol Ring"
                         || String.is_substring card_name ~substring:"Disguise"
                       | _ -> false)
                   with
                   | Some i -> Choose_legal_index { index = i; mana_constraint = None }
                   | None -> Pass { standing_yield = None })))
          | Choose_options { options; _ } ->
            let idx =
              List.find_mapi options ~f:(fun i o ->
                Option.some_if (String.is_prefix (String.lowercase o) ~prefix:"pay ") i)
              |> Option.value ~default:0
            in
            Action.Choose_option_indices [ idx ]
          | _ -> Cr_engine.fallback_action eng_pong prompt
        in
        let ok = Result.is_ok (Cr_engine.apply_action eng_pong seat action) in
        Replay_journal.Recorder.record_action rec_pong ~seat ~action ~expected_ok:ok;
        assert ok;
        drive_pong (steps + 1))
  in
  drive_pong 0;
  (* Advance a few more steps so Pongify resolves and puts Ape token on board. *)
  let rec finish_pong steps =
    if steps <= 0
    then ()
    else (
      match Cr_engine.advance eng_pong with
      | Finished _ | Needs_talk _ -> ()
      | Needs_decision { seat; prompt; _ } ->
        let action =
          match prompt with
          | Choose_options { options; _ } ->
            let idx =
              List.find_mapi options ~f:(fun i o ->
                Option.some_if (String.is_prefix (String.lowercase o) ~prefix:"pay ") i)
              |> Option.value ~default:0
            in
            Action.Choose_option_indices [ idx ]
          | _ -> Cr_engine.fallback_action eng_pong prompt
        in
        let ok = Result.is_ok (Cr_engine.apply_action eng_pong seat action) in
        Replay_journal.Recorder.record_action rec_pong ~seat ~action ~expected_ok:ok;
        assert ok;
        finish_pong (steps - 1))
  in
  finish_pong 12;
  assert !saw_pong;
  let overrides = Cr_engine.Inspect.legacy_summary_overrides eng_pong in
  assert (not (Map.is_empty overrides));
  let legacy_pong_events =
    List.map (Cr_engine.events eng_pong) ~f:(fun ev ->
      match ev.payload, Map.find overrides ev.seq with
      | Stack_resolved sr, Some s ->
        { ev with payload = Stack_resolved { sr with effect_summary = s } }
      | _ -> ev)
  in
  let j_pong_v1 =
    let base = Replay_journal.Recorder.finalize ~events:legacy_pong_events rec_pong in
    { base with public_face_down_ids = true; face_down_id_encoding = None }
  in
  let j_pong_ba0d59a =
    { j_pong_v1 with
      face_down_id_encoding =
        Some Replay_journal.Face_down_id_encoding.Disjoint_public_ids
    }
  in
  assert (Result.is_ok (Replay_journal.verify ~check_invariants:true j_pong_v1));
  assert (Result.is_ok (Replay_journal.verify ~check_invariants:true j_pong_ba0d59a));
  (* Review #11 P1 #1 & P2 #5: Unversioned pre-Track-B journals using historical Kambal
     ("Drained Seat_X for 2") and historical Sink into Stupor (targeting own spell) verify
     cleanly via legacy_pre_track_b_defs, while versioned Disjoint_public_ids_v2 journals
     strictly enforce current Track B rules. *)
  let legacy_decks =
    let scrubland : Card.Oracle_card.t =
      { name = "Command Tower"
      ; mana_cost = Card.Mana_cost.zero
      ; types = [ Land ]
      ; is_legendary = false
      ; color_identity = []
      ; oracle_text = "{T}: Add one mana of any color in your commander's color identity."
      ; power = None
      ; toughness = None
      ; keywords = []
      ; effect_spec = Basic_or_dual_land [ W; B ]
      }
    in
    let opt_card : Card.Oracle_card.t =
      { name = "Opt"
      ; mana_cost = Card.Mana_cost.make [ U ]
      ; types = [ Instant ]
      ; is_legendary = false
      ; color_identity = [ U ]
      ; oracle_text = "Scry 1. Draw a card."
      ; power = None
      ; toughness = None
      ; keywords = []
      ; effect_spec = External
      }
    in
    let kambal_card : Card.Oracle_card.t =
      { name = "Kambal, Consul of Allocation"
      ; mana_cost = Card.Mana_cost.make ~generic:1 [ W; B ]
      ; types = [ Creature ]
      ; is_legendary = true
      ; color_identity = [ W; B ]
      ; oracle_text =
          "Whenever an opponent casts a noncreature spell, that player loses 2 life and \
           you gain 2 life."
      ; power = Some 2
      ; toughness = Some 3
      ; keywords = []
      ; effect_spec = External
      }
    in
    let d0 : Deck.t =
      { name = "OptCaster"
      ; commander = zedruu_cmd
      ; partner = None
      ; mainboard =
          List.init 50 ~f:(fun _ -> island) @ List.init 49 ~f:(fun _ -> opt_card)
      ; attractions = []
      ; wishboard = []
      ; primer = ""
      }
    in
    let d1 : Deck.t =
      { name = "KambalPlayer"
      ; commander = kambal_card
      ; partner = None
      ; mainboard = List.init 99 ~f:(fun _ -> scrubland)
      ; attractions = []
      ; wishboard = []
      ; primer = ""
      }
    in
    [ Seat.Seat_0, d0; Seat.Seat_1, d1 ]
  in
  let leg_eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 79155)
      ~seed:79155
      ~max_turns:8
      ~enable_talk:false
      ~opening_mulligans:false
      ~decks:legacy_decks
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.Inspect.set_legacy_pre_track_b_rules leg_eng true;
  let leg_rec =
    Replay_journal.Recorder.create
      ~game_id:(Ids.Game_id.of_int 79155)
      ~seed:79155
      ~max_turns:8
      ~enable_talk:false
      ~opening_mulligans:false
      ~decks:legacy_decks
      ()
  in
  (* Play enough turns for Seat_1 to cast Kambal and Seat_0 to cast Opt -> triggers
     historical "Drained Seat_0 for 2" summary. *)
  let saw_legacy_drain = ref false in
  let rec run_leg steps =
    if steps >= 800 || !saw_legacy_drain
    then ()
    else (
      match Cr_engine.advance leg_eng with
      | Finished _ | Needs_talk _ -> ()
      | Needs_decision { seat; prompt; _ } ->
        let action =
          match prompt with
          | Priority legal_choices ->
            let find_idx pred =
              List.find_mapi legal_choices ~f:(fun i c -> Option.some_if (pred c) i)
            in
            let kambal_on_board =
              List.exists (Cr_engine.Inspect.battlefield leg_eng) ~f:(fun o ->
                Seat.equal o.controller Seat_1
                && String.is_substring
                     (Cr_types.Cr_object.physical_name o)
                     ~substring:"Kambal")
            in
            (match
               find_idx (function
                 | Action.Legal_choice.Play_land _ -> true
                 | _ -> false)
             with
             | Some i -> Action.Choose_legal_index { index = i; mana_constraint = None }
             | None ->
               (match
                  find_idx (function
                    | Cast_spell { card_name; _ } ->
                      String.is_substring card_name ~substring:"Kambal"
                      || (kambal_on_board
                          && String.is_substring card_name ~substring:"Opt")
                    | _ -> false)
                with
                | Some i -> Choose_legal_index { index = i; mana_constraint = None }
                | None -> Pass { standing_yield = None }))
          | _ -> Cr_engine.fallback_action leg_eng prompt
        in
        let ok = Result.is_ok (Cr_engine.apply_action leg_eng seat action) in
        Replay_journal.Recorder.record_action leg_rec ~seat ~action ~expected_ok:ok;
        assert ok;
        if List.exists (Cr_engine.events leg_eng) ~f:(fun (ev : Event.t) ->
             match ev.payload with
             | Stack_resolved { effect_summary; _ } ->
               String.is_prefix effect_summary ~prefix:"Drained Seat_"
             | _ -> false)
        then saw_legacy_drain := true;
        run_leg (steps + 1))
  in
  run_leg 0;
  assert !saw_legacy_drain;
  let leg_j_base =
    Replay_journal.Recorder.finalize ~events:(Cr_engine.events leg_eng) leg_rec
  in
  let j_pre_track_b =
    { leg_j_base with public_face_down_ids = false; face_down_id_encoding = None }
  in
  let j_v2_strict =
    { leg_j_base with
      public_face_down_ids = true
    ; face_down_id_encoding =
        Some Replay_journal.Face_down_id_encoding.Disjoint_public_ids_v2
    }
  in
  assert (Result.is_ok (Replay_journal.verify ~check_invariants:true j_pre_track_b));
  assert (Result.is_error (Replay_journal.verify ~check_invariants:true j_v2_strict));
  (* Review #12 P1 #2: Historical pre-Track-B turn-up with impossible [leave_open=[U]]
     replays cleanly on unversioned legacy journals while live play and versioned v2
     journals strictly reject it. *)
  let tu_decks =
    let d0 : Deck.t =
      { name = "FalconTurnUp"
      ; commander = zedruu_cmd
      ; partner = None
      ; mainboard = List.init 50 ~f:(fun _ -> island) @ List.init 49 ~f:(fun _ -> falcon)
      ; attractions = []
      ; wishboard = []
      ; primer = ""
      }
    in
    let d1 : Deck.t =
      { name = "IdleOpp"
      ; commander = zedruu_cmd
      ; partner = None
      ; mainboard = List.init 99 ~f:(fun _ -> island)
      ; attractions = []
      ; wishboard = []
      ; primer = ""
      }
    in
    [ Seat.Seat_0, d0; Seat.Seat_1, d1 ]
  in
  let tu_eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 79156)
      ~seed:79156
      ~max_turns:8
      ~enable_talk:false
      ~opening_mulligans:false
      ~decks:tu_decks
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.Inspect.set_legacy_pre_track_b_rules tu_eng true;
  let tu_rec =
    Replay_journal.Recorder.create
      ~game_id:(Ids.Game_id.of_int 79156)
      ~seed:79156
      ~max_turns:8
      ~enable_talk:false
      ~opening_mulligans:false
      ~decks:tu_decks
      ()
  in
  let did_legacy_turn_up = ref false in
  let rec run_tu steps =
    if steps >= 500 || !did_legacy_turn_up
    then ()
    else (
      match Cr_engine.advance tu_eng with
      | Finished _ | Needs_talk _ -> ()
      | Needs_decision { seat; prompt; _ } ->
        let action =
          match prompt with
          | Priority legal_choices ->
            let find_idx pred =
              List.find_mapi legal_choices ~f:(fun i c -> Option.some_if (pred c) i)
            in
            (match
               find_idx (function
                 | Action.Legal_choice.Cast_spell { card_name; _ } ->
                   String.is_substring card_name ~substring:"Turn face up"
                 | _ -> false)
             with
             | Some i ->
               (* Spend all 2 Islands to turn up
                  {1}
                  [{U}] while requesting impossible leave_open=[U] — accepted under
                  pre-Track-B legacy rules, rejected live. *)
               did_legacy_turn_up := true;
               Action.Choose_legal_index
                 { index = i
                 ; mana_constraint =
                     Some { Action.Mana_constraint.leave_open = [ U; U; U ] }
                 }
             | None ->
               (match
                  find_idx (function
                    | Action.Legal_choice.Play_land _ -> true
                    | _ -> false)
                with
                | Some i ->
                  Action.Choose_legal_index { index = i; mana_constraint = None }
                | None ->
                  (match
                     find_idx (function
                       | Cast_spell { card_name; _ } ->
                         String.is_substring card_name ~substring:"Disguise"
                       | _ -> false)
                   with
                   | Some i -> Choose_legal_index { index = i; mana_constraint = None }
                   | None -> Pass { standing_yield = None })))
          | _ -> Cr_engine.fallback_action tu_eng prompt
        in
        let ok = Result.is_ok (Cr_engine.apply_action tu_eng seat action) in
        Replay_journal.Recorder.record_action tu_rec ~seat ~action ~expected_ok:ok;
        assert ok;
        run_tu (steps + 1))
  in
  run_tu 0;
  assert !did_legacy_turn_up;
  let tu_j_base =
    Replay_journal.Recorder.finalize ~events:(Cr_engine.events tu_eng) tu_rec
  in
  let tu_legacy =
    { tu_j_base with public_face_down_ids = false; face_down_id_encoding = None }
  in
  let tu_v2_strict =
    { tu_j_base with
      public_face_down_ids = true
    ; face_down_id_encoding =
        Some Replay_journal.Face_down_id_encoding.Disjoint_public_ids_v2
    }
  in
  assert (Result.is_ok (Replay_journal.verify ~check_invariants:true tu_legacy));
  assert (Result.is_error (Replay_journal.verify ~check_invariants:true tu_v2_strict))
;;

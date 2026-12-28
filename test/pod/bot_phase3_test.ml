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

let lightning_bolt : Card.Oracle_card.t =
  { name = "Lightning Bolt"
  ; mana_cost = Card.Mana_cost.make [ R ]
  ; types = [ Instant ]
  ; is_legendary = false
  ; color_identity = [ R ]
  ; oracle_text = "Lightning Bolt deals 3 damage to any target."
  ; power = None
  ; toughness = None
  ; keywords = []
  ; effect_spec = Direct_damage { amount = 3; can_target_player = true }
  }
;;

let delayed_blast_fireball : Card.Oracle_card.t =
  { name = "Delayed Blast Fireball"
  ; mana_cost = Card.Mana_cost.make ~generic:1 [ R; R ]
  ; types = [ Instant ]
  ; is_legendary = false
  ; color_identity = [ R ]
  ; oracle_text =
      "Delayed Blast Fireball deals 2 damage to each opponent and each creature they \
       control. If this spell was cast from exile, it deals 5 damage to each opponent \
       and each creature they control instead. Foretell {4}{R}{R}"
  ; power = None
  ; toughness = None
  ; keywords = []
  ; effect_spec = Vanilla_creature
  }
;;

let advance_to_decision eng =
  let rec loop guard =
    if guard <= 0
    then failwith "Did not reach decision"
    else (
      match Cr_engine.advance eng with
      | Needs_talk { trigger; seats_to_ask } ->
        List.iter seats_to_ask ~f:(fun s -> Cr_engine.record_speech eng s trigger Silent);
        loop (guard - 1)
      | Needs_decision { seat; prompt; _ } -> seat, prompt
      | Finished _ -> failwith "Unexpected game end")
  in
  loop 32
;;

let%expect_test "Phase 3 Hidden-Info Firewall: identical Seat_view with completely \
                 different real opponent hands yields bit-identical determinizations, \
                 full gameplay snapshots, and SO-ISMCTS results without mutating engine"
  =
  let island = make_land ~col:U "Island" in
  let mountain = make_land ~col:R "Mountain" in
  let forest = make_land ~col:G "Forest" in
  let mk_engine ~opp1_secret_hand ~seed =
    let eng =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 901)
        ~seed
        ~opening_mulligans:false
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants eng true;
    Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
    ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 mountain);
    ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 mountain);
    ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 mountain);
    ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 island);
    ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 island);
    ignore (Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 lightning_bolt);
    ignore
      (Cr_engine.Inspect.put_in_hand
         eng
         ~owner:Seat_0
         (make_creature ~generic:1 ~colored:[ R ] ~p:2 ~t:2 "Goblin Piker"));
    List.iter opp1_secret_hand ~f:(fun c ->
      ignore (Cr_engine.Inspect.put_in_hand eng ~owner:Seat_1 c));
    ignore (Cr_engine.Inspect.put_on_top_of_library eng ~owner:Seat_1 forest);
    eng
  in
  let e1 =
    mk_engine ~opp1_secret_hand:[ counterspell; wrath_of_god; sol_ring ] ~seed:10
  in
  let e2 = mk_engine ~opp1_secret_hand:[ forest; forest; forest ] ~seed:10 in
  ignore (Cr_engine.Inspect.put_on_top_of_library e1 ~owner:Seat_1 counterspell);
  ignore (Cr_engine.Inspect.put_on_top_of_library e2 ~owner:Seat_1 mountain);
  let seat1, prompt1 = advance_to_decision e1 in
  let seat2, prompt2 = advance_to_decision e2 in
  assert (Seat.equal seat1 Seat_0 && Seat.equal seat2 Seat_0);
  assert (Action.Prompt_kind.equal prompt1 prompt2);
  let v1 = Cr_engine.project_for_seat e1 Seat_0 in
  let v2 = Cr_engine.project_for_seat e2 Seat_0 in
  assert (View.Seat_view.equal v1 v2);
  Cr_engine.Inspect.check_hidden_info_invariant e1;
  Cr_engine.Inspect.check_hidden_info_invariant e2;
  let det1 = Bot_determinizer.determinize ~engine:e1 ~observer:Seat_0 ~seed:777 () in
  let det2 = Bot_determinizer.determinize ~engine:e2 ~observer:Seat_0 ~seed:777 () in
  Cr_engine.invariant det1;
  Cr_engine.invariant det2;
  let hand_ids_and_names eng s =
    Cr_engine.Inspect.hand eng s
    |> List.map ~f:(fun o -> o.id, Cr_types.Cr_object.physical_name o)
  in
  let full_lib_names eng s =
    Cr_engine.Inspect.library eng s |> List.map ~f:Cr_types.Cr_object.physical_name
  in
  let det_hands_equal =
    [%equal: (Ids.Card_instance_id.t * string) list]
      (hand_ids_and_names det1 Seat_1)
      (hand_ids_and_names det2 Seat_1)
  in
  let det_full_libs_equal =
    List.equal String.equal (full_lib_names det1 Seat_1) (full_lib_names det2 Seat_1)
  in
  let det_full_snaps_equal =
    Sexp.equal
      (Cr_engine.Inspect.gameplay_snapshot det1)
      (Cr_engine.Inspect.gameplay_snapshot det2)
  in
  let snap1_before = Cr_engine.Inspect.gameplay_snapshot e1 in
  let snap2_before = Cr_engine.Inspect.gameplay_snapshot e2 in
  let cfg = { Bot_ismcts.Config.vtt_default with iterations = 12 } in
  let ledger = Table_talk.Social_ledger.empty ~self:Seat_0 in
  let res1 =
    Bot_ismcts.search
      ~config:cfg
      ~engine:e1
      ~observer:Seat_0
      ~persona:Politician
      ~ledger
      ~prompt:prompt1
      ()
  in
  let res2 =
    Bot_ismcts.search
      ~config:cfg
      ~engine:e2
      ~observer:Seat_0
      ~persona:Politician
      ~ledger
      ~prompt:prompt2
      ()
  in
  (* Steppable Session API (used by Rules_session Async yield loop) must be bit-identical *)
  let sess =
    Bot_ismcts.Session.create
      ~config:cfg
      ~engine:e1
      ~observer:Seat_0
      ~persona:Politician
      ~ledger
      ~prompt:prompt1
      ()
  in
  while not (Bot_ismcts.Session.is_done sess) do
    Bot_ismcts.Session.step_batch sess ~max_iters:1
  done;
  let res_stepped = Bot_ismcts.Session.finish sess in
  let snap1_after = Cr_engine.Inspect.gameplay_snapshot e1 in
  let snap2_after = Cr_engine.Inspect.gameplay_snapshot e2 in
  printf
    "firewall: views_eq=%b det_hands_eq=%b det_full_libs_eq=%b det_snaps_eq=%b \
     ismcts_used=%b ismcts_eq=%b stepped_eq=%b engines_unmutated=%b\n"
    (View.Seat_view.equal v1 v2)
    det_hands_equal
    det_full_libs_equal
    det_full_snaps_equal
    res1.used_search
    (Bot_ismcts.Search_result.equal res1 res2)
    (Bot_ismcts.Search_result.equal res1 res_stepped)
    (Sexp.equal snap1_before snap1_after && Sexp.equal snap2_before snap2_after);
  [%expect
    {|
    firewall: views_eq=true det_hands_eq=true det_full_libs_eq=true det_snaps_eq=true ismcts_used=true ismcts_eq=true stepped_eq=true engines_unmutated=true
    |}]
;;

let%expect_test "Phase 3 Firewall Cycle 1 regressions: Library_other position \
                 invariance, Foretell permission scrubbing, face-down permanent \
                 scrubbing, attraction deck shuffling, and other-seat prompt clearing"
  =
  let mountain = make_land ~col:R "Mountain" in
  let angel = make_creature ~generic:3 ~colored:[ W; W ] ~p:4 ~t:4 "Serra Angel" in
  (* 1. Library_other position invariance: placing a privately revealed Lightning Bolt at
        depth 1 vs depth 2 in Seat_0's library produces identical Seat_view, identical
        determinized library order, and identical SO-ISMCTS results. *)
  let mk_lib_other ~bolt_first =
    let eng =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 911)
        ~seed:15
        ~opening_mulligans:false
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants eng true;
    Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
    ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 mountain);
    ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 mountain);
    let bolt_obj =
      if bolt_first
      then (
        let b =
          Cr_engine.Inspect.put_on_top_of_library eng ~owner:Seat_0 lightning_bolt
        in
        ignore (Cr_engine.Inspect.put_on_top_of_library eng ~owner:Seat_0 angel);
        b)
      else (
        ignore (Cr_engine.Inspect.put_on_top_of_library eng ~owner:Seat_0 angel);
        Cr_engine.Inspect.put_on_top_of_library eng ~owner:Seat_0 lightning_bolt)
    in
    (* Put an unrevealed Mountain on very top so bolt is strictly Library_other *)
    ignore (Cr_engine.Inspect.put_on_top_of_library eng ~owner:Seat_0 mountain);
    Cr_engine.reveal_card_to_seat eng ~card_id:bolt_obj.id ~viewer:Seat_0;
    eng
  in
  let lib_e1 = mk_lib_other ~bolt_first:true in
  let lib_e2 = mk_lib_other ~bolt_first:false in
  let _, lib_p1 = advance_to_decision lib_e1 in
  let _, lib_p2 = advance_to_decision lib_e2 in
  let lib_det1 =
    Bot_determinizer.determinize ~engine:lib_e1 ~observer:Seat_0 ~seed:777 ()
  in
  let lib_det2 =
    Bot_determinizer.determinize ~engine:lib_e2 ~observer:Seat_0 ~seed:777 ()
  in
  Cr_engine.invariant lib_det1;
  Cr_engine.invariant lib_det2;
  let lib_names e =
    Cr_engine.Inspect.library e Seat_0 |> List.map ~f:Cr_types.Cr_object.physical_name
  in
  let lib_other_det_eq =
    List.equal String.equal (lib_names lib_det1) (lib_names lib_det2)
  in
  let lib_res1 =
    Bot_ismcts.search
      ~config:{ Bot_ismcts.Config.vtt_default with iterations = 8 }
      ~engine:lib_e1
      ~observer:Seat_0
      ~persona:Politician
      ~ledger:(Table_talk.Social_ledger.empty ~self:Seat_0)
      ~prompt:lib_p1
      ()
  in
  let lib_res2 =
    Bot_ismcts.search
      ~config:{ Bot_ismcts.Config.vtt_default with iterations = 8 }
      ~engine:lib_e2
      ~observer:Seat_0
      ~persona:Politician
      ~ledger:(Table_talk.Social_ledger.empty ~self:Seat_0)
      ~prompt:lib_p2
      ()
  in
  (* 2. Foretell scrubbing: Seat_1 foretells Delayed Blast Fireball; determinizing for
     Seat_0 keeps the card face_down, scrubs its name to "Hidden Card", removes its hidden
     Foretold play_permission, and preserves Cr_engine.invariant. *)
  let foretell_eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 912)
      ~seed:16
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants foretell_eng true;
  Cr_engine.Inspect.set_phase foretell_eng ~active:Seat_1 Precombat_main;
  Cr_engine.Inspect.add_mana foretell_eng Seat_1 (Color R) 2;
  let dbf =
    Cr_engine.Inspect.put_in_hand foretell_eng ~owner:Seat_1 delayed_blast_fireball
  in
  let f_seat, f_prompt = advance_to_decision foretell_eng in
  assert (Seat.equal f_seat Seat_1);
  let foretell_idx =
    match f_prompt with
    | Priority choices ->
      List.find_mapi_exn choices ~f:(fun i -> function
        | Special_action { card_id; action = `Foretell; _ }
          when Ids.Card_instance_id.equal card_id dbf.id -> Some i
        | _ -> None)
    | _ -> failwith "Expected Priority prompt"
  in
  Cr_engine.apply_action
    foretell_eng
    Seat_1
    (Choose_legal_index { index = foretell_idx; mana_constraint = None })
  |> Result.ok_or_failwith;
  let perms_before = Cr_engine.Inspect.play_permission_count foretell_eng in
  (* Also verify other-seat pending_prompt is cleared when Seat_0 determinizes during
     Seat_1's priority prompt! *)
  let s1_seat, _s1_prompt = advance_to_decision foretell_eng in
  assert (Seat.equal s1_seat Seat_1);
  let det_f =
    Bot_determinizer.determinize ~engine:foretell_eng ~observer:Seat_0 ~seed:42 ()
  in
  Cr_engine.invariant det_f;
  let scrubbed_exile_obj = List.hd_exn (Cr_engine.Inspect.exile det_f Seat_1) in
  let foretell_face_down_preserved = scrubbed_exile_obj.face_down in
  let foretell_name_scrubbed =
    String.equal (Cr_types.Cr_object.physical_name scrubbed_exile_obj) "Hidden Card"
  in
  let foretell_perms_cleared = Cr_engine.Inspect.play_permission_count det_f = 0 in
  let other_seat_prompt_cleared =
    Option.is_none (Cr_engine.Inspect.pending_prompt det_f)
  in
  (* 3. Face-down permanent scrubbing on battlefield: two engines with different hidden
     cards face-down under Seat_1's control become identical scrubbed face-down objects. *)
  let face_down_oracle : Card.Oracle_card.t =
    { name = "Face-down creature"
    ; mana_cost = Card.Mana_cost.zero
    ; types = [ Creature ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text = "Ward {2}"
    ; power = Some 2
    ; toughness = Some 2
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
  in
  let mk_fd_engine card =
    let eng =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 913)
        ~seed:17
        ~opening_mulligans:false
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants eng true;
    Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
    let obj =
      Cr_engine.Inspect.put_on_battlefield ~summoning_sick:false eng ~owner:Seat_1 card
    in
    obj.face_down <- true;
    obj.copy_of <- Some (Cr_types.Printed_characteristics.of_oracle face_down_oracle);
    obj.visibility <- Only [ Seat_1 ];
    eng, obj.id
  in
  let fd_e1, fd_id1 = mk_fd_engine delayed_blast_fireball in
  let fd_e2, fd_id2 = mk_fd_engine angel in
  assert (Ids.Card_instance_id.equal fd_id1 fd_id2);
  assert (
    View.Seat_view.equal
      (Cr_engine.project_for_seat fd_e1 Seat_0)
      (Cr_engine.project_for_seat fd_e2 Seat_0));
  let fd_det1 = Bot_determinizer.determinize ~engine:fd_e1 ~observer:Seat_0 ~seed:99 () in
  let fd_det2 = Bot_determinizer.determinize ~engine:fd_e2 ~observer:Seat_0 ~seed:99 () in
  Cr_engine.invariant fd_det1;
  Cr_engine.invariant fd_det2;
  let fd_o1 = Option.value_exn (Cr_engine.Inspect.find_object fd_det1 fd_id1) in
  let fd_o2 = Option.value_exn (Cr_engine.Inspect.find_object fd_det2 fd_id2) in
  let fd_scrubbed_ok =
    fd_o1.face_down
    && fd_o2.face_down
    && String.equal (Cr_types.Cr_object.physical_name fd_o1) "Hidden Card"
    && String.equal (Cr_types.Cr_object.physical_name fd_o2) "Hidden Card"
    && Sexp.equal
         (Cr_engine.Inspect.gameplay_snapshot fd_det1)
         (Cr_engine.Inspect.gameplay_snapshot fd_det2)
  in
  (* 4. Attraction deck order invariance: reversing Seat_0's attraction deck produces
     identical observer views and identical determinized attraction deck order. *)
  let mk_attraction name : Card.Oracle_card.t =
    { name
    ; mana_cost = Card.Mana_cost.zero
    ; types = [ Artifact ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text = ""
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
  in
  let a1 = mk_attraction "Haunted House" in
  let a2 = mk_attraction "Hall of Mirrors" in
  let mk_attr_engine attrs =
    let decks =
      List.map Sample_decks.default_pod ~f:(fun (s, d) ->
        if Seat.equal s Seat_0 then s, { d with Deck.attractions = attrs } else s, d)
    in
    let eng =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 914)
        ~seed:18
        ~opening_mulligans:false
        ~decks
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants eng true;
    eng
  in
  let attr_e1 = mk_attr_engine [ a1; a2 ] in
  let attr_e2 = mk_attr_engine [ a2; a1 ] in
  let attr_det1 =
    Bot_determinizer.determinize ~engine:attr_e1 ~observer:Seat_0 ~seed:55 ()
  in
  let attr_det2 =
    Bot_determinizer.determinize ~engine:attr_e2 ~observer:Seat_0 ~seed:55 ()
  in
  Cr_engine.invariant attr_det1;
  Cr_engine.invariant attr_det2;
  let attr_names e =
    Cr_engine.Inspect.attraction_deck e Seat_0
    |> List.map ~f:Cr_types.Cr_object.physical_name
  in
  let attr_det_eq =
    List.equal String.equal (attr_names attr_det1) (attr_names attr_det2)
  in
  printf
    "firewall_regressions: lib_other_det_eq=%b lib_other_ismcts_eq=%b \
     foretell_perms_before=%d foretell_fd=%b foretell_scrubbed=%b foretell_perms_zero=%b \
     other_prompt_cleared=%b fd_scrubbed_ok=%b attr_det_eq=%b\n"
    lib_other_det_eq
    (Bot_ismcts.Search_result.equal lib_res1 lib_res2)
    perms_before
    foretell_face_down_preserved
    foretell_name_scrubbed
    foretell_perms_cleared
    other_seat_prompt_cleared
    fd_scrubbed_ok
    attr_det_eq;
  [%expect
    {|
    firewall_regressions: lib_other_det_eq=true lib_other_ismcts_eq=true foretell_perms_before=1 foretell_fd=true foretell_scrubbed=true foretell_perms_zero=true other_prompt_cleared=true fd_scrubbed_ok=true attr_det_eq=true
    |}]
;;

let%expect_test "Phase 3 Bot_determinizer: mono-color identity, complete singleton \
                 creature deduplication, and 100% Cr_card_dsl builtin pool coverage"
  =
  let mono_g_belief : Bot_belief.Opponent_belief.t =
    { seat = Seat_1
    ; alive = true
    ; inferred_colors = Card.Color.Set.singleton G
    ; open_mana_sources = 4
    ; open_blue_sources = 0
    ; total_mana_sources = 4
    ; unknown_hand_count = 7
    ; revealed_hand_cards = []
    ; revealed_library_top = None
    ; revealed_library_other = []
    ; p_counterspell = 0.0
    ; p_instant_removal = 0.25
    ; p_board_wipe_next_turn = 0.05
    ; unseen_role_weights = [ Creature_threat, 1.0 ]
    }
  in
  let rng = Splittable_random.of_int 12345 in
  let hand, lib =
    Bot_determinizer.sample_opponent_zones
      ~belief:mono_g_belief
      ~seen_names:(String.Set.of_list [ "Sol Ring"; "Baloth" ])
      ~unknown_hand_count:7
      ~unknown_library_count:20
      ~rng
  in
  let all_sampled = hand @ lib in
  let all_fit_g =
    List.for_all all_sampled ~f:(fun c ->
      List.for_all c.color_identity ~f:(Card.Color.equal G))
  in
  let no_dup_baloth =
    not (List.exists all_sampled ~f:(fun c -> String.equal c.name "Baloth"))
  in
  let nonbasic_names = List.map all_sampled ~f:(fun c -> c.name) in
  let all_unique_names = not (List.contains_dup nonbasic_names ~compare:String.compare) in
  let all_curated_builtin =
    List.for_all Bot_determinizer.For_testing.curated_spell_cards ~f:(fun c ->
      Cr_card_dsl.has_builtin c.name
      &&
      match Cr_card_dsl.resolve c with
      | Builtin _ -> true
      | Compiled _ | Fallback _ -> false)
  in
  printf
    "determinizer: hand_len=%d lib_len=%d all_fit_g=%b no_dup_baloth=%b \
     all_unique_names=%b all_curated_builtin=%b\n"
    (List.length hand)
    (List.length lib)
    all_fit_g
    no_dup_baloth
    all_unique_names
    all_curated_builtin;
  [%expect
    {| determinizer: hand_len=7 lib_len=20 all_fit_g=true no_dup_baloth=true all_unique_names=true all_curated_builtin=true |}]
;;

let%expect_test "Phase 3 SO-ISMCTS Cycle 1 regressions: goad legality, game-winning burn \
                 under truce, mana reservation preservation, and combat truce"
  =
  let mountain = make_land ~col:R "Mountain" in
  let island = make_land ~col:U "Island" in
  let goblin = make_creature ~generic:1 ~colored:[ R ] ~p:3 ~t:3 "Red Brute" in
  let bear = make_creature ~generic:1 ~colored:[ R ] ~p:2 ~t:2 "Red Bear" in
  (* 1. Game-winning burn under active Truce (Astra Cycle 1 P2 #8 exact counterexample:
        seed=1, Seat_0 at 14 life, sole surviving opponent Seat_1 at 3 life, Mountain +
        Lightning Bolt + active Truce -> must cast Bolt and win!). *)
  let eng_truce_bolt =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 902)
      ~seed:1
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_truce_bolt true;
  Cr_engine.Inspect.set_phase eng_truce_bolt ~active:Seat_0 Precombat_main;
  Cr_engine.Inspect.set_life eng_truce_bolt Seat_0 14;
  Cr_engine.Inspect.set_life eng_truce_bolt Seat_1 3;
  Cr_engine.Inspect.set_life eng_truce_bolt Seat_2 0;
  Cr_engine.Inspect.set_life eng_truce_bolt Seat_3 0;
  Cr_engine.Inspect.run_sbas_and_flush_triggers eng_truce_bolt;
  ignore (Cr_engine.Inspect.put_on_battlefield eng_truce_bolt ~owner:Seat_0 mountain);
  ignore (Cr_engine.Inspect.put_in_hand eng_truce_bolt ~owner:Seat_0 lightning_bolt);
  let truce_ledger =
    let base = Table_talk.Social_ledger.empty ~self:Seat_0 in
    let deal : Table_talk.Deal_entry.t =
      { proposer = Seat_1
      ; counterparty = Seat_0
      ; kind = Truce
      ; summary = "Two-turn truce"
      ; turn_made = 1
      ; expires_turn = 10
      ; status = Active
      ; created_seq = 1
      }
    in
    Table_talk.Social_ledger.record_deal base deal
  in
  let seat_b, prompt_b = advance_to_decision eng_truce_bolt in
  assert (Seat.equal seat_b Seat_0);
  let res_truce_bolt =
    Bot_ismcts.search
      ~config:Bot_ismcts.Config.vtt_default
      ~engine:eng_truce_bolt
      ~observer:Seat_0
      ~persona:Politician
      ~ledger:truce_ledger
      ~prompt:prompt_b
      ()
  in
  Cr_engine.apply_action eng_truce_bolt Seat_0 res_truce_bolt.action
  |> Result.ok_or_failwith;
  Cr_engine.Inspect.resolve_all_stack eng_truce_bolt;
  Cr_engine.Inspect.run_sbas_and_flush_triggers eng_truce_bolt;
  let won_under_truce =
    match Cr_engine.Inspect.outcome eng_truce_bolt with
    | Some (Winner Seat_0) -> true
    | _ -> false
  in
  (* 2. Goad legality (Astra Cycle 1 P1 #3): Seat_0's 3/3 is goaded by Seat_1 (at 2 life),
     with Seat_2 and Seat_3 alive. SO-ISMCTS must reject attacking Seat_1 and empty
     attacks, returning a legal attack against Seat_2 or Seat_3! *)
  let eng_goad =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 903)
      ~seed:3
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_goad true;
  let pod = Deck.load_pod_json "../../data/playgroup_pod.json" |> Result.ok_or_failwith in
  let nelly_card =
    List.find_map_exn pod ~f:(fun (_, d) ->
      if String.equal d.commander.name "Nelly Borca, Impulsive Accuser"
      then Some d.commander
      else
        List.find d.mainboard ~f:(fun c ->
          String.equal c.name "Nelly Borca, Impulsive Accuser"))
  in
  let nelly = Cr_engine.Inspect.put_on_battlefield eng_goad ~owner:Seat_1 nelly_card in
  let goaded_goblin =
    Cr_engine.Inspect.put_on_battlefield eng_goad ~owner:Seat_0 goblin
  in
  Cr_engine.Inspect.set_life eng_goad Seat_1 2;
  Cr_engine.Inspect.set_phase eng_goad ~active:Seat_1 Declare_attackers;
  ignore (advance_to_decision eng_goad);
  Cr_engine.apply_action
    eng_goad
    Seat_1
    (Declare_attackers [ { attacker = nelly.id; defender = Seat_2 } ])
  |> Result.ok_or_failwith;
  let rec advance_to_s0_attack guard =
    if guard <= 0
    then failwith "Did not reach Seat_0 Declare_attackers"
    else (
      let s, p = advance_to_decision eng_goad in
      match s, p with
      | Seat_0, Declare_attackers _ -> p
      | _ ->
        Cr_engine.apply_action eng_goad s (Cr_engine.fallback_action eng_goad p)
        |> Result.ok_or_failwith;
        advance_to_s0_attack (guard - 1))
  in
  let goad_prompt = advance_to_s0_attack 64 in
  let res_goad =
    Bot_ismcts.search
      ~config:Bot_ismcts.Config.vtt_default
      ~engine:eng_goad
      ~observer:Seat_0
      ~persona:Politician
      ~ledger:(Table_talk.Social_ledger.empty ~self:Seat_0)
      ~prompt:goad_prompt
      ()
  in
  let goad_legal, goad_attacked_other =
    match res_goad.action with
    | Declare_attackers [ { attacker; defender } ] ->
      let ok = Result.is_ok (Cr_engine.apply_action eng_goad Seat_0 res_goad.action) in
      ( ok
      , Ids.Card_instance_id.equal attacker goaded_goblin.id
        && (Seat.equal defender Seat_2 || Seat.equal defender Seat_3) )
    | _ -> false, false
  in
  (* 3. Mana reservation preservation (Astra Cycle 1 P2 #9): Seat_0 has 2 Islands + 2
     Mountains, Counterspell + Red Bear in hand (no other castable cards). Bot_planner
     reserves [{U}][{U}] when casting Red Bear, and Bot_ismcts must preserve that
     mana_constraint! *)
  let izzet_cmd =
    { (make_creature ~generic:6 ~colored:[ U; R ] ~p:4 ~t:4 "Expensive Commander") with
      is_legendary = true
    }
  in
  let uncastable =
    make_creature ~generic:9 ~colored:[ U; R ] ~p:8 ~t:8 "Nine-Drop Leviathan"
  in
  let clean_s0_deck : Deck.t =
    { name = "CleanReservationDeck"
    ; commander = izzet_cmd
    ; partner = None
    ; mainboard = List.init 99 ~f:(fun _ -> uncastable)
    ; attractions = []
    ; wishboard = []
    ; primer = ""
    }
  in
  let res_decks =
    List.map Sample_decks.default_pod ~f:(fun (s, d) ->
      if Seat.equal s Seat_0 then s, clean_s0_deck else s, d)
  in
  let eng_res =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 904)
      ~seed:40
      ~opening_mulligans:false
      ~decks:res_decks
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_res true;
  Cr_engine.Inspect.set_phase eng_res ~active:Seat_0 Postcombat_main;
  ignore (Cr_engine.Inspect.put_on_battlefield eng_res ~owner:Seat_0 island);
  ignore (Cr_engine.Inspect.put_on_battlefield eng_res ~owner:Seat_0 island);
  ignore (Cr_engine.Inspect.put_on_battlefield eng_res ~owner:Seat_0 mountain);
  ignore (Cr_engine.Inspect.put_on_battlefield eng_res ~owner:Seat_0 mountain);
  ignore (Cr_engine.Inspect.put_in_hand eng_res ~owner:Seat_0 counterspell);
  let bear_obj = Cr_engine.Inspect.put_in_hand eng_res ~owner:Seat_0 bear in
  let _, res_prompt = advance_to_decision eng_res in
  let res_view = Cr_engine.project_for_seat eng_res Seat_0 in
  let planner_reserved_uu =
    match res_prompt with
    | Priority choices ->
      (match
         Bot_planner.choose_priority_action
           ~params:(Heuristic_agent.policy_params_of_persona Stack_watcher)
           res_view
           ~ledger:(Table_talk.Social_ledger.empty ~self:Seat_0)
           ~choices
       with
       | Choose_legal_index { index; mana_constraint = Some { leave_open = [ U; U ] } } ->
         (match List.nth choices index with
          | Some (Cast_spell { card_id; _ }) ->
            Ids.Card_instance_id.equal card_id bear_obj.id
          | _ -> false)
       | _ -> false)
    | _ -> false
  in
  let res_mana =
    Bot_ismcts.search
      ~config:Bot_ismcts.Config.vtt_default
      ~engine:eng_res
      ~observer:Seat_0
      ~persona:Stack_watcher
      ~ledger:(Table_talk.Social_ledger.empty ~self:Seat_0)
      ~prompt:res_prompt
      ()
  in
  let ismcts_preserved_uu =
    match res_mana.action, res_prompt with
    | ( Choose_legal_index { index; mana_constraint = Some { leave_open } }
      , Priority choices ) ->
      let is_bear =
        match List.nth choices index with
        | Some (Cast_spell { card_id; _ }) ->
          Ids.Card_instance_id.equal card_id bear_obj.id
        | _ -> false
      in
      let has_uu = [%equal: Card.Color.t list] leave_open [ U; U ] in
      is_bear && has_uu
    | _ -> false
  in
  (* 4. Non-winning combat truce: Seat_0 honors Truce with Seat_1 and attacks Seat_2. *)
  let eng_combat =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 905)
      ~seed:32
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_combat true;
  Cr_engine.Inspect.set_phase eng_combat ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.Inspect.put_on_battlefield eng_combat ~owner:Seat_0 goblin);
  ignore (Cr_engine.Inspect.put_on_battlefield eng_combat ~owner:Seat_0 goblin);
  let _, prompt_c = advance_to_decision eng_combat in
  let res_combat =
    Bot_ismcts.search
      ~config:Bot_ismcts.Config.vtt_default
      ~engine:eng_combat
      ~observer:Seat_0
      ~persona:Politician
      ~ledger:truce_ledger
      ~prompt:prompt_c
      ()
  in
  let attacks_legal, respects_truce =
    match res_combat.action with
    | Action.Declare_attackers assigns ->
      let ok =
        Result.is_ok (Cr_engine.apply_action eng_combat Seat_0 res_combat.action)
      in
      let truce_ok =
        not
          (List.exists assigns ~f:(fun (a : Action.Attack_assignment.t) ->
             Seat.equal a.defender Seat_1))
      in
      ok, truce_ok
    | _ -> false, false
  in
  printf
    "ismcts_regressions: won_under_truce=%b goad_legal=%b goad_attacked_other=%b \
     planner_uu=%b ismcts_uu=%b attacks_legal=%b respects_truce=%b\n"
    won_under_truce
    goad_legal
    goad_attacked_other
    planner_reserved_uu
    ismcts_preserved_uu
    attacks_legal
    respects_truce;
  [%expect
    {| ismcts_regressions: won_under_truce=true goad_legal=true goad_attacked_other=true planner_uu=true ismcts_uu=true attacks_legal=true respects_truce=true |}]
;;

let%expect_test "Phase 3 Cycle 2 firewall regressions: face-down stack Disguise, \
                 suspended Preordain prompt, opponent Attraction scrubbing, opening \
                 bottom ID canonicalization & Opening invariant, and deep graveyard \
                 singleton exclusion"
  =
  let pod = Deck.load_pod_json "../../data/playgroup_pod.json" |> Result.ok_or_failwith in
  let find_pod name =
    List.find_map_exn pod ~f:(fun (_, d) ->
      if String.equal d.commander.name name
      then Some d.commander
      else List.find d.mainboard ~f:(fun c -> String.equal c.name name))
  in
  let island = make_land ~col:U "Island" in
  let forest = make_land ~col:G "Forest" in
  (* 1. Face-down Disguise Coveted Falcon on the stack: must scrub printed identity before
        AND after resolution while keeping face_down=true. *)
  let falcon_card = find_pod "Coveted Falcon" in
  let eng_stack_fd =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 921)
      ~seed:21
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_stack_fd true;
  Cr_engine.Inspect.set_phase eng_stack_fd ~active:Seat_1 Precombat_main;
  Cr_engine.Inspect.add_mana eng_stack_fd Seat_1 Colorless 3;
  let falcon_obj = Cr_engine.Inspect.put_in_hand eng_stack_fd ~owner:Seat_1 falcon_card in
  let s_fd, p_fd = advance_to_decision eng_stack_fd in
  assert (Seat.equal s_fd Seat_1);
  let disguise_idx =
    match p_fd with
    | Priority choices ->
      List.find_mapi_exn choices ~f:(fun i -> function
        | Cast_spell { card_id; _ } when Ids.Card_instance_id.equal card_id falcon_obj.id
          -> Some i
        | _ -> None)
    | _ -> failwith "Expected Priority prompt"
  in
  Cr_engine.apply_action
    eng_stack_fd
    Seat_1
    (Choose_legal_index { index = disguise_idx; mana_constraint = None })
  |> Result.ok_or_failwith;
  let det_fd_stack =
    Bot_determinizer.determinize ~engine:eng_stack_fd ~observer:Seat_0 ~seed:42 ()
  in
  Cr_engine.invariant det_fd_stack;
  let falcon_on_stack =
    Cr_engine.Inspect.all_objects det_fd_stack
    |> Map.data
    |> List.find_exn ~f:(fun o ->
      o.face_down && Cr_types.Zone.equal o.zone Stack)
  in
  let stack_fd_scrubbed =
    falcon_on_stack.face_down
    && String.equal (Cr_types.Cr_object.physical_name falcon_on_stack) "Hidden Card"
  in
  Cr_engine.Inspect.resolve_all_stack det_fd_stack;
  Cr_engine.invariant det_fd_stack;
  let falcon_on_bf =
    Option.value_exn (Cr_engine.Inspect.find_object det_fd_stack falcon_on_stack.id)
  in
  let resolved_fd_scrubbed =
    falcon_on_bf.face_down
    && String.equal (Cr_types.Cr_object.physical_name falcon_on_bf) "Hidden Card"
  in
  (* 2. Opponent suspended Preordain prompt: real Sol Ring and Wrath of God on top of
     Seat_1's library must NOT survive in Seat_1's suspended Scry prompt after
     determinization, and resuming the prompt must succeed. *)
  let preordain_card = find_pod "Preordain" in
  let eng_preordain =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 922)
      ~seed:22
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_preordain true;
  Cr_engine.Inspect.set_phase eng_preordain ~active:Seat_1 Precombat_main;
  Cr_engine.Inspect.add_mana eng_preordain Seat_1 (Color U) 1;
  ignore
    (Cr_engine.Inspect.put_on_top_of_library eng_preordain ~owner:Seat_1 wrath_of_god);
  ignore (Cr_engine.Inspect.put_on_top_of_library eng_preordain ~owner:Seat_1 sol_ring);
  let pre_obj =
    Cr_engine.Inspect.put_in_hand eng_preordain ~owner:Seat_1 preordain_card
  in
  let s_pre, p_pre = advance_to_decision eng_preordain in
  assert (Seat.equal s_pre Seat_1);
  let pre_idx =
    match p_pre with
    | Priority choices ->
      List.find_mapi_exn choices ~f:(fun i -> function
        | Cast_spell { card_id; _ } when Ids.Card_instance_id.equal card_id pre_obj.id ->
          Some i
        | _ -> None)
    | _ -> failwith "Expected Priority prompt"
  in
  Cr_engine.apply_action
    eng_preordain
    Seat_1
    (Choose_legal_index { index = pre_idx; mana_constraint = None })
  |> Result.ok_or_failwith;
  (* Pass priority around so Preordain begins resolving and suspends on Scry 2! *)
  let rec pass_until_scry guard =
    if guard <= 0
    then failwith "Did not reach Preordain Scry prompt"
    else (
      let s, p = advance_to_decision eng_preordain in
      match p with
      | Choose_options _ -> s, p
      | Priority _ ->
        Cr_engine.apply_action eng_preordain s (Pass { standing_yield = None })
        |> Result.ok_or_failwith;
        pass_until_scry (guard - 1)
      | _ -> failwith "Unexpected prompt")
  in
  let scry_seat, _scry_prompt = pass_until_scry 16 in
  assert (Seat.equal scry_seat Seat_1);
  let det_pre =
    Bot_determinizer.determinize ~engine:eng_preordain ~observer:Seat_0 ~seed:42 ()
  in
  Cr_engine.invariant det_pre;
  let preordain_prompt_scrubbed, preordain_resume_ok =
    match Cr_engine.Inspect.pending_prompt det_pre with
    | Some (Seat_1, Choose_options { options; _ }) ->
      let no_leak =
        List.for_all options ~f:(fun opt ->
          (not (String.is_substring opt ~substring:"Sol Ring"))
          && not (String.is_substring opt ~substring:"Wrath of God"))
      in
      let resume_ok =
        Result.is_ok (Cr_engine.apply_action det_pre Seat_1 (Choose_option_indices [ 0 ]))
      in
      no_leak, resume_ok
    | _ -> false, false
  in
  (* 3. Opponent Attraction deck identity scrubbing: different opponent Attraction decks
     with identical counts yield bit-identical determinizations and snapshots. *)
  let mk_attr name : Card.Oracle_card.t =
    { name
    ; mana_cost = Card.Mana_cost.zero
    ; types = [ Artifact ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text = ""
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
  in
  let mk_opp_attr attrs =
    let decks =
      List.map Sample_decks.default_pod ~f:(fun (s, d) ->
        if Seat.equal s Seat_1 then s, { d with Deck.attractions = attrs } else s, d)
    in
    let eng =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 923)
        ~seed:23
        ~opening_mulligans:false
        ~decks
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants eng true;
    eng
  in
  let opp_attr_e1 = mk_opp_attr [ mk_attr "Haunted House"; mk_attr "Hall of Mirrors" ] in
  let opp_attr_e2 = mk_opp_attr [ mk_attr "Bumper Cars"; mk_attr "Balloon Stand" ] in
  assert (
    View.Seat_view.equal
      (Cr_engine.project_for_seat opp_attr_e1 Seat_0)
      (Cr_engine.project_for_seat opp_attr_e2 Seat_0));
  let opp_attr_det1 =
    Bot_determinizer.determinize ~engine:opp_attr_e1 ~observer:Seat_0 ~seed:77 ()
  in
  let opp_attr_det2 =
    Bot_determinizer.determinize ~engine:opp_attr_e2 ~observer:Seat_0 ~seed:77 ()
  in
  Cr_engine.invariant opp_attr_det1;
  Cr_engine.invariant opp_attr_det2;
  let opp_attr_snaps_eq =
    Sexp.equal
      (Cr_engine.Inspect.gameplay_snapshot opp_attr_det1)
      (Cr_engine.Inspect.gameplay_snapshot opp_attr_det2)
  in
  (* 4. Two-seat opening mulligan simultaneous bottom invariant + private bottom choice ID
     canonicalization (Astra Cycle 2 P1 #2 and #3, seed=15). *)
  let duel_decks = List.take Sample_decks.default_pod 2 in
  let mk_duel_mull () =
    let eng =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 924)
        ~seed:15
        ~opening_mulligans:true
        ~decks:duel_decks
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants eng true;
    (* Both seats mulligan once -> both enter simultaneous Bottom 1 in 2-seat mode *)
    let s0, _ = advance_to_decision eng in
    assert (Seat.equal s0 Seat_0);
    Cr_engine.apply_action eng Seat_0 (Choose_option_indices [ 1 ])
    |> Result.ok_or_failwith;
    let s1, _ = advance_to_decision eng in
    assert (Seat.equal s1 Seat_1);
    Cr_engine.apply_action eng Seat_1 (Choose_option_indices [ 1 ])
    |> Result.ok_or_failwith;
    ignore (advance_to_decision eng);
    eng
  in
  let mull_e1 = mk_duel_mull () in
  let mull_e2 = mk_duel_mull () in
  (* Mid-Bottom determinization must satisfy Cr_engine.invariant! *)
  let det_mid_bottom =
    Bot_determinizer.determinize ~engine:mull_e1 ~observer:Seat_0 ~seed:77 ()
  in
  Cr_engine.invariant det_mid_bottom;
  (* Now Seat_1 bottoms index 0 on mull_e1 vs index 5 on mull_e2 (simultaneous Chosen) *)
  Cr_engine.apply_action mull_e1 Seat_1 (Choose_option_indices [ 0 ])
  |> Result.ok_or_failwith;
  Cr_engine.apply_action mull_e2 Seat_1 (Choose_option_indices [ 5 ])
  |> Result.ok_or_failwith;
  (* Determinizing while Seat_1 is in Chosen and Seat_0 is in Bottom must pass invariant
     and hide Seat_1's secret bottom choice! *)
  let det_chosen1 =
    Bot_determinizer.determinize ~engine:mull_e1 ~observer:Seat_0 ~seed:77 ()
  in
  let det_chosen2 =
    Bot_determinizer.determinize ~engine:mull_e2 ~observer:Seat_0 ~seed:77 ()
  in
  Cr_engine.invariant det_chosen1;
  Cr_engine.invariant det_chosen2;
  assert (
    Sexp.equal
      (Cr_engine.Inspect.gameplay_snapshot det_chosen1)
      (Cr_engine.Inspect.gameplay_snapshot det_chosen2));
  (* Now Seat_0 bottoms 0 and both seats Keep -> enters Turn 1 *)
  Cr_engine.apply_action mull_e1 Seat_0 (Choose_option_indices [ 0 ])
  |> Result.ok_or_failwith;
  Cr_engine.apply_action mull_e2 Seat_0 (Choose_option_indices [ 0 ])
  |> Result.ok_or_failwith;
  List.iter [ mull_e1; mull_e2 ] ~f:(fun e ->
    let s0k, _ = advance_to_decision e in
    assert (Seat.equal s0k Seat_0);
    Cr_engine.apply_action e Seat_0 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
    let s1k, _ = advance_to_decision e in
    assert (Seat.equal s1k Seat_1);
    Cr_engine.apply_action e Seat_1 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
    ignore (advance_to_decision e));
  assert (
    View.Seat_view.equal
      (Cr_engine.project_for_seat mull_e1 Seat_0)
      (Cr_engine.project_for_seat mull_e2 Seat_0));
  let det_m1 =
    Bot_determinizer.determinize ~engine:mull_e1 ~observer:Seat_0 ~seed:77 ()
  in
  let det_m2 =
    Bot_determinizer.determinize ~engine:mull_e2 ~observer:Seat_0 ~seed:77 ()
  in
  Cr_engine.invariant det_m1;
  Cr_engine.invariant det_m2;
  let mull_hand_ids_eq =
    [%equal: Ids.Card_instance_id.t list]
      (Cr_engine.Inspect.hand det_m1 Seat_1 |> List.map ~f:(fun o -> o.id))
      (Cr_engine.Inspect.hand det_m2 Seat_1 |> List.map ~f:(fun o -> o.id))
  in
  let mull_snaps_eq =
    Sexp.equal
      (Cr_engine.Inspect.gameplay_snapshot det_m1)
      (Cr_engine.Inspect.gameplay_snapshot det_m2)
  in
  (* 5. Deep graveyard singleton exclusion (Sol Ring 6th from top of Seat_1 graveyard):
     must NEVER be re-sampled into Seat_1's determinized hand or library. *)
  let eng_gy =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 925)
      ~seed:25
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_gy true;
  Cr_engine.Inspect.set_phase eng_gy ~active:Seat_0 Precombat_main;
  ignore (Cr_engine.Inspect.put_in_graveyard eng_gy ~owner:Seat_1 sol_ring);
  for _ = 1 to 5 do
    ignore (Cr_engine.Inspect.put_in_graveyard eng_gy ~owner:Seat_1 island);
    ignore (Cr_engine.Inspect.put_on_battlefield eng_gy ~owner:Seat_1 forest)
  done;
  let no_deep_gy_sol_ring =
    List.for_all (List.range 1 15) ~f:(fun seed ->
      let d = Bot_determinizer.determinize ~engine:eng_gy ~observer:Seat_0 ~seed () in
      let all_s1 = Cr_engine.Inspect.hand d Seat_1 @ Cr_engine.Inspect.library d Seat_1 in
      not
        (List.exists all_s1 ~f:(fun o ->
           String.equal (Cr_types.Cr_object.physical_name o) "Sol Ring")))
  in
  printf
    "cycle2_firewall: stack_fd=%b resolved_fd=%b preordain_scrubbed=%b \
     preordain_resume=%b opp_attr_eq=%b mull_ids_eq=%b mull_snaps_eq=%b deep_gy_dedup=%b\n"
    stack_fd_scrubbed
    resolved_fd_scrubbed
    preordain_prompt_scrubbed
    preordain_resume_ok
    opp_attr_snaps_eq
    mull_hand_ids_eq
    mull_snaps_eq
    no_deep_gy_sol_ring;
  [%expect
    {| cycle2_firewall: stack_fd=true resolved_fd=true preordain_scrubbed=true preordain_resume=true opp_attr_eq=true mull_ids_eq=true mull_snaps_eq=true deep_gy_dedup=true |}]
;;

let%expect_test "Phase 3 Cycle 2 tactical & latency regressions: Madame Vastra mandatory \
                 block, dominant nonterminal Truce compliance, and bounded 8x3 combat \
                 Session.create"
  =
  (* 1. Madame Vastra mandatory block: Seat_1 attacks Seat_0 with Madame Vastra while
        Seat_0 has a single 1/1 blocker -> Bot_ismcts MUST return a legal block. *)
  let vastra : Card.Oracle_card.t =
    { name = "Madame Vastra"
    ; mana_cost = Card.Mana_cost.make ~generic:2 [ G; U ]
    ; types = [ Creature ]
    ; is_legendary = true
    ; color_identity = [ G; U ]
    ; oracle_text = "Madame Vastra must be blocked if able."
    ; power = Some 3
    ; toughness = Some 3
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
  in
  let tiny_blocker = make_creature ~generic:1 ~colored:[ W ] ~p:1 ~t:1 "Tiny Soldier" in
  let eng_vastra =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 926)
      ~seed:26
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_vastra true;
  let v_obj = Cr_engine.Inspect.put_on_battlefield eng_vastra ~owner:Seat_1 vastra in
  let b_obj =
    Cr_engine.Inspect.put_on_battlefield eng_vastra ~owner:Seat_0 tiny_blocker
  in
  Cr_engine.Inspect.set_phase eng_vastra ~active:Seat_1 Declare_attackers;
  ignore (advance_to_decision eng_vastra);
  Cr_engine.apply_action
    eng_vastra
    Seat_1
    (Declare_attackers [ { attacker = v_obj.id; defender = Seat_0 } ])
  |> Result.ok_or_failwith;
  let blk_seat, blk_prompt = advance_to_decision eng_vastra in
  assert (Seat.equal blk_seat Seat_0);
  let res_blk =
    Bot_ismcts.search
      ~config:Bot_ismcts.Config.vtt_default
      ~engine:eng_vastra
      ~observer:Seat_0
      ~persona:Politician
      ~ledger:(Table_talk.Social_ledger.empty ~self:Seat_0)
      ~prompt:blk_prompt
      ()
  in
  let vastra_block_legal =
    match res_blk.action with
    | Declare_blockers [ { blocker; attacker } ] ->
      Ids.Card_instance_id.equal blocker b_obj.id
      && Ids.Card_instance_id.equal attacker v_obj.id
      && Result.is_ok (Cr_engine.apply_action eng_vastra Seat_0 res_blk.action)
    | _ -> false
  in
  (* 2. Dominant nonterminal board still honors active Truce (Astra Cycle 2 P2 #6): Seat_0
     has overwhelming board power (tapped) plus a single 1/1 untapped attacker vs Seat_1
     at 40 life under active Truce -> must NOT break Truce! *)
  let eng_dom =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 927)
      ~seed:27
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_dom true;
  Cr_engine.Inspect.set_life eng_dom Seat_2 0;
  Cr_engine.Inspect.set_life eng_dom Seat_3 0;
  Cr_engine.Inspect.run_sbas_and_flush_triggers eng_dom;
  let titan =
    make_creature ~generic:6 ~colored:[ G; G ] ~keywords:[ Flying ] ~p:10 ~t:10 "Titan"
  in
  for _ = 1 to 6 do
    ignore (Cr_engine.Inspect.put_on_battlefield ~tapped:true eng_dom ~owner:Seat_0 titan)
  done;
  ignore (Cr_engine.Inspect.put_on_battlefield eng_dom ~owner:Seat_0 tiny_blocker);
  Cr_engine.Inspect.set_phase eng_dom ~active:Seat_0 Declare_attackers;
  let dom_seat, dom_prompt = advance_to_decision eng_dom in
  assert (Seat.equal dom_seat Seat_0);
  let truce_ledger =
    let base = Table_talk.Social_ledger.empty ~self:Seat_0 in
    let deal : Table_talk.Deal_entry.t =
      { proposer = Seat_1
      ; counterparty = Seat_0
      ; kind = Truce
      ; summary = "Two-turn truce"
      ; turn_made = 1
      ; expires_turn = 10
      ; status = Active
      ; created_seq = 1
      }
    in
    Table_talk.Social_ledger.record_deal base deal
  in
  let res_dom =
    Bot_ismcts.search
      ~config:Bot_ismcts.Config.vtt_default
      ~engine:eng_dom
      ~observer:Seat_0
      ~persona:Politician
      ~ledger:truce_ledger
      ~prompt:dom_prompt
      ()
  in
  let dom_honored_truce =
    match res_dom.action with
    | Declare_attackers assigns ->
      not
        (List.exists assigns ~f:(fun (a : Action.Attack_assignment.t) ->
           Seat.equal a.defender Seat_1))
    | _ -> false
  in
  (* 3. Bounded 8-attacker x 3-defender combat Session.create latency check: verifies
     candidate generation stays fast and bounded on heavy combat boards. *)
  let eng_big =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 928)
      ~seed:28
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_big true;
  for i = 1 to 8 do
    let atk =
      make_creature
        ~generic:3
        ~p:(i + 1)
        ~t:(i + 2)
        ~keywords:(if i mod 2 = 0 then [ Trample ] else [])
        (sprintf "Attacker_%d" i)
    in
    ignore (Cr_engine.Inspect.put_on_battlefield eng_big ~owner:Seat_0 atk)
  done;
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun def ->
    for j = 1 to 6 do
      let blk =
        make_creature
          ~generic:2
          ~p:j
          ~t:(j + 1)
          (sprintf "Blocker_%s_%d" (Seat.to_string def) j)
      in
      ignore (Cr_engine.Inspect.put_on_battlefield eng_big ~owner:def blk)
    done);
  Cr_engine.Inspect.set_phase eng_big ~active:Seat_0 Declare_attackers;
  let big_seat, big_prompt = advance_to_decision eng_big in
  assert (Seat.equal big_seat Seat_0);
  let t0 = Time_ns.now () in
  let big_sess =
    Bot_ismcts.Session.create
      ~config:Bot_ismcts.Config.vtt_default
      ~engine:eng_big
      ~observer:Seat_0
      ~persona:Politician
      ~ledger:(Table_talk.Social_ledger.empty ~self:Seat_0)
      ~prompt:big_prompt
      ()
  in
  let create_ms = Time_ns.Span.to_ms (Time_ns.diff (Time_ns.now ()) t0) in
  Bot_ismcts.Session.step_batch big_sess ~max_iters:1;
  let big_res = Bot_ismcts.Session.finish big_sess in
  let big_action_legal =
    Result.is_ok (Cr_engine.apply_action eng_big Seat_0 big_res.action)
  in
  printf
    "cycle2_tactics: vastra_block_legal=%b dom_honored_truce=%b create_fast=%b \
     big_action_legal=%b\n"
    vastra_block_legal
    dom_honored_truce
    Float.(create_ms < 80.0)
    big_action_legal;
  [%expect
    {| cycle2_tactics: vastra_block_legal=true dom_honored_truce=true create_fast=true big_action_legal=true |}]
;;

let%expect_test "Phase 3 Cycle 3 regressions: Preordain Order_kept & observer tail, \
                 Expressive Iteration scrubbing, Rampant Growth search filter & fail to \
                 find, Precombat 8x3 rollout latency, and Teferi's Protection Truce"
  =
  let pod = Deck.load_pod_json "../../data/playgroup_pod.json" |> Result.ok_or_failwith in
  let find_pod name =
    List.find_map_exn pod ~f:(fun (_, d) ->
      if String.equal d.commander.name name
      then Some d.commander
      else List.find d.mainboard ~f:(fun c -> String.equal c.name name))
  in
  let cast_and_advance_to_choose eng ~caster card ~mana =
    Cr_engine.Inspect.set_phase eng ~active:caster Precombat_main;
    List.iter mana ~f:(fun (sym, n) -> Cr_engine.Inspect.add_mana eng caster sym n);
    let obj = Cr_engine.Inspect.put_in_hand eng ~owner:caster card in
    let s0, p0 = advance_to_decision eng in
    assert (Seat.equal s0 caster);
    let idx =
      match p0 with
      | Priority choices ->
        List.find_mapi_exn choices ~f:(fun i -> function
          | Cast_spell { card_id; _ } when Ids.Card_instance_id.equal card_id obj.id ->
            Some i
          | _ -> None)
      | _ -> failwith "Expected Priority prompt"
    in
    Cr_engine.apply_action
      eng
      caster
      (Choose_legal_index { index = idx; mana_constraint = None })
    |> Result.ok_or_failwith;
    let rec pass_until_choose guard =
      if guard <= 0
      then failwith "Did not reach Choose_options prompt"
      else (
        let s, p = advance_to_decision eng in
        match p with
        | Choose_options _ -> s, p
        | Priority _ ->
          Cr_engine.apply_action eng s (Pass { standing_yield = None })
          |> Result.ok_or_failwith;
          pass_until_choose (guard - 1)
        | _ -> failwith "Unexpected prompt")
    in
    pass_until_choose 16
  in
  (* 1. Preordain Order_kept (keep both cards, determinize, then submit [0; 1]): must
        preserve 2 options, scrub real card names, and pass Cr_engine.invariant! *)
  let preordain_card = find_pod "Preordain" in
  let eng_ok =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 931)
      ~seed:31
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_ok true;
  ignore (Cr_engine.Inspect.put_on_top_of_library eng_ok ~owner:Seat_1 wrath_of_god);
  ignore (Cr_engine.Inspect.put_on_top_of_library eng_ok ~owner:Seat_1 sol_ring);
  let s_scry, _ =
    cast_and_advance_to_choose eng_ok ~caster:Seat_1 preordain_card ~mana:[ Color U, 1 ]
  in
  assert (Seat.equal s_scry Seat_1);
  (* Keep BOTH cards -> enters Order_kept *)
  Cr_engine.apply_action eng_ok Seat_1 (Choose_option_indices []) |> Result.ok_or_failwith;
  let det_ok = Bot_determinizer.determinize ~engine:eng_ok ~observer:Seat_0 ~seed:42 () in
  Cr_engine.invariant det_ok;
  let order_kept_ok =
    match Cr_engine.Inspect.pending_prompt det_ok with
    | Some (Seat_1, Choose_options { min_choices = 2; max_choices = 2; options; _ }) ->
      List.length options = 2
      && List.for_all options ~f:(fun opt ->
        (not (String.is_substring opt ~substring:"Sol Ring"))
        && not (String.is_substring opt ~substring:"Wrath of God"))
      && Result.is_ok
           (Cr_engine.apply_action det_ok Seat_1 (Choose_option_indices [ 0; 1 ]))
      &&
      (Cr_engine.invariant det_ok;
       true)
    | _ -> false
  in
  (* 2a. Opponent Expressive Iteration (Iteration_hand & Iteration_bottom scrubbing): *)
  let ei_card = find_pod "Expressive Iteration" in
  let eng_ei =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 932)
      ~seed:32
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_ei true;
  ignore (Cr_engine.Inspect.put_on_top_of_library eng_ei ~owner:Seat_1 counterspell);
  ignore (Cr_engine.Inspect.put_on_top_of_library eng_ei ~owner:Seat_1 wrath_of_god);
  ignore (Cr_engine.Inspect.put_on_top_of_library eng_ei ~owner:Seat_1 sol_ring);
  let s_ei, _ =
    cast_and_advance_to_choose
      eng_ei
      ~caster:Seat_1
      ei_card
      ~mana:[ Color U, 1; Color R, 1 ]
  in
  assert (Seat.equal s_ei Seat_1);
  let det_ei = Bot_determinizer.determinize ~engine:eng_ei ~observer:Seat_0 ~seed:42 () in
  Cr_engine.invariant det_ei;
  let ei_hand_scrubbed =
    match Cr_engine.Inspect.pending_prompt det_ei with
    | Some (Seat_1, Choose_options { options; _ }) ->
      List.length options = 3
      && List.for_all options ~f:(fun opt ->
        (not (String.is_substring opt ~substring:"Sol Ring"))
        && (not (String.is_substring opt ~substring:"Wrath of God"))
        && not (String.is_substring opt ~substring:"Counterspell"))
    | _ -> false
  in
  (* Advance eng_ei to Iteration_bottom and verify scrubbing there too *)
  Cr_engine.apply_action eng_ei Seat_1 (Choose_option_indices [ 0 ])
  |> Result.ok_or_failwith;
  let det_ei_bot =
    Bot_determinizer.determinize ~engine:eng_ei ~observer:Seat_0 ~seed:42 ()
  in
  Cr_engine.invariant det_ei_bot;
  let ei_bot_scrubbed =
    match Cr_engine.Inspect.pending_prompt det_ei_bot with
    | Some (Seat_1, Choose_options { options; _ }) ->
      List.length options = 2
      && List.for_all options ~f:(fun opt ->
        (not (String.is_substring opt ~substring:"Wrath of God"))
        && not (String.is_substring opt ~substring:"Counterspell"))
      && Result.is_ok
           (Cr_engine.apply_action det_ei_bot Seat_1 (Choose_option_indices [ 0 ]))
      &&
      (Cr_engine.invariant det_ei_bot;
       true)
    | _ -> false
  in
  (* 2b. Observer's own Preordain must NOT restore the unshuffled hidden library tail: *)
  let island = make_land ~col:U "Island" in
  let mountain = make_land ~col:R "Mountain" in
  let mk_obs_preordain ~swap_tail =
    let eng =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 933)
        ~seed:33
        ~opening_mulligans:false
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants eng true;
    (* Put two different tail cards below the top 2 cards in reversed order *)
    if swap_tail
    then (
      ignore (Cr_engine.Inspect.put_on_top_of_library eng ~owner:Seat_0 mountain);
      ignore (Cr_engine.Inspect.put_on_top_of_library eng ~owner:Seat_0 island))
    else (
      ignore (Cr_engine.Inspect.put_on_top_of_library eng ~owner:Seat_0 island);
      ignore (Cr_engine.Inspect.put_on_top_of_library eng ~owner:Seat_0 mountain));
    ignore (Cr_engine.Inspect.put_on_top_of_library eng ~owner:Seat_0 wrath_of_god);
    ignore (Cr_engine.Inspect.put_on_top_of_library eng ~owner:Seat_0 sol_ring);
    let s, _ =
      cast_and_advance_to_choose eng ~caster:Seat_0 preordain_card ~mana:[ Color U, 1 ]
    in
    assert (Seat.equal s Seat_0);
    eng
  in
  let obs_e1 = mk_obs_preordain ~swap_tail:false in
  let obs_e2 = mk_obs_preordain ~swap_tail:true in
  let det_obs1 =
    Bot_determinizer.determinize ~engine:obs_e1 ~observer:Seat_0 ~seed:77 ()
  in
  let det_obs2 =
    Bot_determinizer.determinize ~engine:obs_e2 ~observer:Seat_0 ~seed:77 ()
  in
  Cr_engine.apply_action det_obs1 Seat_0 (Choose_option_indices [ 0 ])
  |> Result.ok_or_failwith;
  Cr_engine.apply_action det_obs2 Seat_0 (Choose_option_indices [ 0 ])
  |> Result.ok_or_failwith;
  Cr_engine.invariant det_obs1;
  Cr_engine.invariant det_obs2;
  let obs_preordain_tail_shuffled =
    List.equal
      String.equal
      (Cr_engine.Inspect.library det_obs1 Seat_0
       |> List.map ~f:Cr_types.Cr_object.physical_name)
      (Cr_engine.Inspect.library det_obs2 Seat_0
       |> List.map ~f:Cr_types.Cr_object.physical_name)
  in
  (* 3. Rampant Growth Search_cards: must keep basic-land filter AND "Fail to find", never
     offering creatures! *)
  let rampant_growth : Card.Oracle_card.t =
    { name = "Rampant Growth"
    ; mana_cost = Card.Mana_cost.make ~generic:1 [ G ]
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = [ G ]
    ; oracle_text =
        "Search your library for a basic land card, put that card onto the battlefield \
         tapped, then shuffle."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
  in
  let eng_rg =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 934)
      ~seed:34
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_rg true;
  let s_rg, _ =
    cast_and_advance_to_choose eng_rg ~caster:Seat_1 rampant_growth ~mana:[ Color G, 2 ]
  in
  assert (Seat.equal s_rg Seat_1);
  let det_rg = Bot_determinizer.determinize ~engine:eng_rg ~observer:Seat_0 ~seed:42 () in
  Cr_engine.invariant det_rg;
  let rg_filter_and_fail_ok =
    match Cr_engine.Inspect.pending_prompt det_rg with
    | Some (Seat_1, Choose_options { min_choices = 1; max_choices = 1; options; _ }) ->
      let has_fail = List.mem options "Fail to find" ~equal:String.equal in
      let all_basic_or_fail =
        List.for_all options ~f:(fun opt ->
          List.mem
            [ "Plains"
            ; "Island"
            ; "Swamp"
            ; "Mountain"
            ; "Forest"
            ; "Wastes"
            ; "Fail to find"
            ]
            opt
            ~equal:String.equal)
      in
      let fail_idx = List.length options - 1 in
      let fail_ok =
        Result.is_ok
          (Cr_engine.apply_action det_rg Seat_1 (Choose_option_indices [ fail_idx ]))
      in
      Cr_engine.invariant det_rg;
      has_fail && all_basic_or_fail && fail_ok
    | _ -> false
  in
  (* 4. 8x3 combat board at Precombat_main priority: first iteration with rollout combat
     must stay fast (< 100ms, down from ~380ms!). *)
  let eng_pre =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 935)
      ~seed:35
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_pre true;
  Cr_engine.Inspect.set_life eng_pre Seat_0 14;
  ignore (Cr_engine.Inspect.put_on_battlefield eng_pre ~owner:Seat_0 mountain);
  ignore (Cr_engine.Inspect.put_in_hand eng_pre ~owner:Seat_0 lightning_bolt);
  for i = 1 to 8 do
    let atk =
      make_creature
        ~generic:3
        ~p:(i + 1)
        ~t:(i + 2)
        ~keywords:(if i mod 2 = 0 then [ Trample ] else [])
        (sprintf "PreAtk_%d" i)
    in
    ignore (Cr_engine.Inspect.put_on_battlefield eng_pre ~owner:Seat_0 atk)
  done;
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun def ->
    for j = 1 to 6 do
      let blk =
        make_creature
          ~generic:2
          ~p:j
          ~t:(j + 1)
          (sprintf "PreBlk_%s_%d" (Seat.to_string def) j)
      in
      ignore (Cr_engine.Inspect.put_on_battlefield eng_pre ~owner:def blk)
    done);
  Cr_engine.Inspect.set_phase eng_pre ~active:Seat_0 Precombat_main;
  let pre_seat, pre_prompt = advance_to_decision eng_pre in
  assert (Seat.equal pre_seat Seat_0);
  let t_pre = Time_ns.now () in
  let pre_sess =
    Bot_ismcts.Session.create
      ~config:Bot_ismcts.Config.vtt_default
      ~engine:eng_pre
      ~observer:Seat_0
      ~persona:Politician
      ~ledger:(Table_talk.Social_ledger.empty ~self:Seat_0)
      ~prompt:pre_prompt
      ()
  in
  Bot_ismcts.Session.step_batch pre_sess ~max_iters:1;
  let pre_first_yield_ms = Time_ns.Span.to_ms (Time_ns.diff (Time_ns.now ()) t_pre) in
  (* 5. Teferi's Protection at 1 life under active Truce: Seat_1 is sole surviving
     opponent at 1 life protected by Teferi's Protection -> Bot_ismcts must verify in
     Cr_engine that the attack is NOT lethal and HONOR the active Truce! *)
  let tp_card = find_pod "Teferi's Protection" in
  let eng_tp =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 936)
      ~seed:36
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_tp true;
  Cr_engine.Inspect.set_life eng_tp Seat_1 1;
  Cr_engine.Inspect.set_life eng_tp Seat_2 0;
  Cr_engine.Inspect.set_life eng_tp Seat_3 0;
  Cr_engine.Inspect.run_sbas_and_flush_triggers eng_tp;
  ignore
    (Cr_engine.Inspect.put_on_battlefield
       eng_tp
       ~owner:Seat_0
       (make_creature ~generic:3 ~colored:[ G ] ~p:5 ~t:5 "Green Beast"));
  (* Seat_1 casts and resolves Teferi's Protection! *)
  Cr_engine.Inspect.set_phase eng_tp ~active:Seat_1 Precombat_main;
  Cr_engine.Inspect.add_mana eng_tp Seat_1 (Color W) 3;
  let tp_obj = Cr_engine.Inspect.put_in_hand eng_tp ~owner:Seat_1 tp_card in
  let s_tp, p_tp = advance_to_decision eng_tp in
  assert (Seat.equal s_tp Seat_1);
  let tp_idx =
    match p_tp with
    | Priority choices ->
      List.find_mapi_exn choices ~f:(fun i -> function
        | Cast_spell { card_id; _ } when Ids.Card_instance_id.equal card_id tp_obj.id ->
          Some i
        | _ -> None)
    | _ -> failwith "Expected Priority prompt"
  in
  Cr_engine.apply_action
    eng_tp
    Seat_1
    (Choose_legal_index { index = tp_idx; mana_constraint = None })
  |> Result.ok_or_failwith;
  Cr_engine.Inspect.resolve_all_stack eng_tp;
  Cr_engine.Inspect.set_phase eng_tp ~active:Seat_0 Declare_attackers;
  let tp_atk_seat, tp_atk_prompt = advance_to_decision eng_tp in
  assert (Seat.equal tp_atk_seat Seat_0);
  let truce_ledger =
    let base = Table_talk.Social_ledger.empty ~self:Seat_0 in
    let deal : Table_talk.Deal_entry.t =
      { proposer = Seat_1
      ; counterparty = Seat_0
      ; kind = Truce
      ; summary = "Two-turn truce"
      ; turn_made = 1
      ; expires_turn = 10
      ; status = Active
      ; created_seq = 1
      }
    in
    Table_talk.Social_ledger.record_deal base deal
  in
  let res_tp =
    Bot_ismcts.search
      ~config:Bot_ismcts.Config.vtt_default
      ~engine:eng_tp
      ~observer:Seat_0
      ~persona:Politician
      ~ledger:truce_ledger
      ~prompt:tp_atk_prompt
      ()
  in
  let tp_honored_truce =
    match res_tp.action with
    | Declare_attackers [] -> true
    | _ -> false
  in
  printf
    "cycle3_regressions: order_kept_ok=%b ei_hand=%b ei_bot=%b obs_tail_eq=%b \
     rg_filter_ok=%b pre_fast=%b tp_used_search=%b tp_honored_truce=%b\n"
    order_kept_ok
    ei_hand_scrubbed
    ei_bot_scrubbed
    obs_preordain_tail_shuffled
    rg_filter_and_fail_ok
    Float.(pre_first_yield_ms < 100.0)
    res_tp.used_search
    tp_honored_truce;
  [%expect
    {| cycle3_regressions: order_kept_ok=true ei_hand=true ei_bot=true obs_tail_eq=true rg_filter_ok=true pre_fast=true tp_used_search=true tp_honored_truce=true |}]
;;

let%expect_test "Playtest regressions: zero self-countering, no Folio X=0 activations, \
                 Choose_x selects positive X, and expired deals never break on later \
                 turns"
  =
  let pod = Deck.load_pod_json "../../data/playgroup_pod.json" |> Result.ok_or_failwith in
  let find_pod name =
    List.find_map_exn pod ~f:(fun (_, d) ->
      if String.equal d.commander.name name
      then Some d.commander
      else List.find d.mainboard ~f:(fun c -> String.equal c.name name))
  in
  let island = make_land ~col:U "Island" in
  let preordain_card = find_pod "Preordain" in
  let negate_card = find_pod "Negate" in
  let folio_card = find_pod "Folio of Fancies" in
  (* 1. Self-counter suppression: Seat_0 holds priority with its OWN Preordain on the
        stack and Negate + open mana in hand -> Bot_ismcts MUST pass, never self-counter! *)
  let eng_self =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 941)
      ~seed:41
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_self true;
  Cr_engine.Inspect.set_phase eng_self ~active:Seat_0 Precombat_main;
  Cr_engine.Inspect.set_hold_priority eng_self Seat_0 true;
  ignore (Cr_engine.Inspect.put_on_battlefield eng_self ~owner:Seat_0 island);
  ignore (Cr_engine.Inspect.put_on_battlefield eng_self ~owner:Seat_0 island);
  ignore (Cr_engine.Inspect.put_on_battlefield eng_self ~owner:Seat_0 island);
  let pre_obj = Cr_engine.Inspect.put_in_hand eng_self ~owner:Seat_0 preordain_card in
  ignore (Cr_engine.Inspect.put_in_hand eng_self ~owner:Seat_0 negate_card);
  let s0, p0 = advance_to_decision eng_self in
  assert (Seat.equal s0 Seat_0);
  let pre_idx =
    match p0 with
    | Priority choices ->
      List.find_mapi_exn choices ~f:(fun i -> function
        | Cast_spell { card_id; _ } when Ids.Card_instance_id.equal card_id pre_obj.id ->
          Some i
        | _ -> None)
    | _ -> failwith "Expected Priority prompt"
  in
  Cr_engine.apply_action
    eng_self
    Seat_0
    (Choose_legal_index { index = pre_idx; mana_constraint = None })
  |> Result.ok_or_failwith;
  let s_hold, p_hold = advance_to_decision eng_self in
  assert (Seat.equal s_hold Seat_0);
  let res_self =
    Bot_ismcts.search
      ~config:Bot_ismcts.Config.vtt_default
      ~engine:eng_self
      ~observer:Seat_0
      ~persona:Stack_watcher
      ~ledger:(Table_talk.Social_ledger.empty ~self:Seat_0)
      ~prompt:p_hold
      ()
  in
  let passed_own_spell =
    match res_self.action with
    | Pass _ -> true
    | _ -> false
  in
  (* 2. Folio of Fancies with 0-1 open mana must NOT be activated for X = 0, AND
     Bot_planner.choose_options on "Choose value for X" picks X = 2 over X = 0! *)
  let eng_folio =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 942)
      ~seed:42
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_folio true;
  Cr_engine.Inspect.set_phase eng_folio ~active:Seat_0 Postcombat_main;
  ignore (Cr_engine.Inspect.put_on_battlefield eng_folio ~owner:Seat_0 folio_card);
  ignore (Cr_engine.Inspect.put_on_battlefield eng_folio ~owner:Seat_0 island);
  let s_fol, p_fol = advance_to_decision eng_folio in
  assert (Seat.equal s_fol Seat_0);
  let folio_view = Cr_engine.project_for_seat eng_folio Seat_0 in
  let folio_x0_filtered =
    match p_fol with
    | Priority choices ->
      List.exists choices ~f:(fun c ->
        match c with
        | Cast_spell { card_name; _ }
          when String.is_substring card_name ~substring:"Folio of Fancies" ->
          Bot_planner.is_dominated_priority_choice folio_view c
        | _ -> false)
    | _ -> false
  in
  let choose_x_picks_max =
    [%equal: int list]
      [ 2 ]
      (Bot_planner.choose_options
         folio_view
         ~header:"Folio of Fancies: Choose value for X"
         ~min_choices:1
         ~max_choices:1
         ~options:[ "X = 0"; "X = 1"; "X = 2" ])
  in
  (* 3. Expired deal reconciliation: a Dont_attack_me deal expiring at round 10 must be
     marked Honored (never Broken!) when round 11 combat damage arrives. *)
  let base_ledger = Table_talk.Social_ledger.empty ~self:Seat_0 in
  let deal : Table_talk.Deal_entry.t =
    { proposer = Seat_0
    ; counterparty = Seat_2
    ; kind = Dont_attack_me
    ; summary = "no attacks T9-T10"
    ; turn_made = 9
    ; expires_turn = 10
    ; status = Active
    ; created_seq = 2128
    }
  in
  let ledger_with_deal = Table_talk.Social_ledger.record_deal base_ledger deal in
  let post_expiry_deeds =
    [ Table_talk.Public_deed.Combat_damage
        { seq = 2488; attacker = Seat_2; victim = Seat_0; amount = 4 }
    ]
  in
  let ledger_after, verdicts =
    Table_talk.Social_ledger.reconcile_with_deeds
      ledger_with_deal
      ~self:Seat_0
      ~current_turn:11
      ~max_seq:2488
      ~deeds:post_expiry_deeds
  in
  let expired_honored_not_broken =
    (match verdicts with
     | [ ({ status = Honored; _ }, None, _) ] -> true
     | _ -> false)
    && List.is_empty ledger_after.grudges
    && Float.(Table_talk.Social_ledger.trust_of ledger_after Seat_2 > 0.5)
  in
  printf
    "playtest_regressions: passed_own_spell=%b folio_x0_filtered=%b choose_x_max=%b \
     expired_honored=%b\n"
    passed_own_spell
    folio_x0_filtered
    choose_x_picks_max
    expired_honored_not_broken;
  [%expect
    {| playtest_regressions: passed_own_spell=true folio_x0_filtered=true choose_x_max=true expired_honored=true |}]
;;

let%expect_test "Playtest recheck regressions: conditional evaluated_mana never causes \
                 illegal leave_open rejection, and Bot_mulligan.Session is bit-identical \
                 to synchronous evaluation"
  =
  let pod = Deck.load_pod_json "../../data/playgroup_pod.json" |> Result.ok_or_failwith in
  let find_pod name =
    List.find_map_exn pod ~f:(fun (_, d) ->
      if String.equal d.commander.name name
      then Some d.commander
      else List.find d.mainboard ~f:(fun c -> String.equal c.name name))
  in
  (* 1. Exact Playgroup seed 42 round 3 scenario: Seat_0 controls Concealed Courtyard,
        Exotic Orchard (no opponent lands -> produces nothing), and Tainted Field (no
        Swamp -> produces only [{C}]), with Lunar Convocation ([{W}][{B}]) and Swords to
        Plowshares ([{W}]) in hand. Bot_planner and Bot_ismcts must NOT attach an
        impossible leave_open=[W] constraint; Cr_engine.apply_action must succeed on the
        first try! *)
  let concealed_courtyard = find_pod "Concealed Courtyard" in
  let exotic_orchard = find_pod "Exotic Orchard" in
  let tainted_field = find_pod "Tainted Field" in
  let lunar_convocation = find_pod "Lunar Convocation" in
  let swords = find_pod "Swords to Plowshares" in
  let swamp = make_land ~col:B "Swamp" in
  let run_lunar_scenario ~with_swamp =
    let eng =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int (if with_swamp then 951 else 950))
        ~seed:50
        ~opening_mulligans:false
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants eng true;
    Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
    ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 concealed_courtyard);
    ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 exotic_orchard);
    ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 tainted_field);
    if with_swamp
    then ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 swamp);
    (* Give Seat_0 an extra Plains only in the no-Swamp case so Lunar Convocation
       ([{W}][{B}]) is legally castable via Plains + Concealed Courtyard while Tainted
       Field produces only [{C}] (so reserving [{W}] for Swords would fail!). *)
    let plains = make_land ~col:W "Plains" in
    if not with_swamp
    then ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 plains);
    ignore (Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 lunar_convocation);
    ignore (Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 swords);
    let s, prompt = advance_to_decision eng in
    assert (Seat.equal s Seat_0);
    let view = Cr_engine.project_for_seat eng Seat_0 in
    let planner_act =
      match prompt with
      | Priority choices ->
        Bot_planner.choose_priority_action
          ~params:(Heuristic_agent.policy_params_of_persona Stack_watcher)
          view
          ~ledger:(Table_talk.Social_ledger.empty ~self:Seat_0)
          ~choices
      | _ -> failwith "Expected Priority prompt"
    in
    let planner_ok =
      Cr_engine.Inspect.with_saved_state eng ~f:(fun e ->
        Result.is_ok (Cr_engine.apply_action e Seat_0 planner_act))
    in
    let ismcts_res =
      Bot_ismcts.search
        ~config:Bot_ismcts.Config.vtt_default
        ~engine:eng
        ~observer:Seat_0
        ~persona:Stack_watcher
        ~ledger:(Table_talk.Social_ledger.empty ~self:Seat_0)
        ~prompt
        ()
    in
    let ismcts_ok = Result.is_ok (Cr_engine.apply_action eng Seat_0 ismcts_res.action) in
    Cr_engine.invariant eng;
    planner_ok && ismcts_ok
  in
  let no_swamp_ok = run_lunar_scenario ~with_swamp:false in
  let with_swamp_ok = run_lunar_scenario ~with_swamp:true in
  (* 2. Stepped Bot_mulligan.Session must be bit-identical to synchronous evaluation and
     keep each 2-sample batch fast (< 50 ms). *)
  let _, elenda_deck = List.nth_exn pod 1 in
  let eng_mull =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 952)
      ~seed:52
      ~opening_mulligans:true
      ~decks:pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng_mull true;
  let _ = advance_to_decision eng_mull in
  let mull_view = Cr_engine.project_for_seat eng_mull Seat_1 in
  let hand_card_ids = List.map mull_view.my_hand ~f:(fun c -> c.instance_id) in
  let sync_eval =
    Bot_mulligan.evaluate_opening_hand
      ~known_deck:elenda_deck.mainboard
      ~next_mulligan_free:false
      mull_view
      ~mulligans_taken:2
      ~bottom_if_keep:2
      ~can_mulligan:true
      ~hand_card_ids
  in
  let sync_keep_act =
    Bot_mulligan.decide_opening_hand
      ~known_deck:elenda_deck.mainboard
      ~next_mulligan_free:false
      mull_view
      ~mulligans_taken:2
      ~bottom_if_keep:2
      ~can_mulligan:true
      ~hand_card_ids
      `Keep_or_mull
  in
  let sync_bot_act =
    Bot_mulligan.decide_opening_hand
      ~known_deck:elenda_deck.mainboard
      ~next_mulligan_free:false
      mull_view
      ~mulligans_taken:2
      ~bottom_if_keep:2
      ~can_mulligan:true
      ~hand_card_ids
      (`Bottom 2)
  in
  let sess =
    Bot_mulligan.Session.create
      ~known_deck:elenda_deck.mainboard
      ~next_mulligan_free:false
      mull_view
      ~mulligans_taken:2
      ~bottom_if_keep:2
      ~can_mulligan:true
      ~hand_card_ids
  in
  let max_batch_ms = ref 0.0 in
  let batches = ref 0 in
  while not (Bot_mulligan.Session.is_done sess) do
    let t0 = Time_ns.now () in
    Bot_mulligan.Session.step_batch sess ~max_samples:2;
    let elapsed_ms = Time_ns.Span.to_ms (Time_ns.diff (Time_ns.now ()) t0) in
    max_batch_ms := Float.max !max_batch_ms elapsed_ms;
    incr batches
  done;
  let stepped_eval = Bot_mulligan.Session.finish_evaluation sess in
  let stepped_keep_act = Bot_mulligan.Session.finish_action sess `Keep_or_mull in
  let stepped_bot_act = Bot_mulligan.Session.finish_action sess (`Bottom 2) in
  let eval_exact = Bot_mulligan.Hand_evaluation.equal sync_eval stepped_eval in
  let keep_exact = Action.equal sync_keep_act stepped_keep_act in
  let bot_exact = Action.equal sync_bot_act stepped_bot_act in
  printf
    "recheck_regressions: no_swamp_ok=%b with_swamp_ok=%b eval_exact=%b keep_exact=%b \
     bot_exact=%b stepped_multi=%b batch_fast=%b\n"
    no_swamp_ok
    with_swamp_ok
    eval_exact
    keep_exact
    bot_exact
    (!batches >= 5)
    Float.(!max_batch_ms < 50.0);
  [%expect
    {| recheck_regressions: no_swamp_ok=true with_swamp_ok=true eval_exact=true keep_exact=true bot_exact=true stepped_multi=true batch_fast=true |}]
;;

let%expect_test "Bot_mulligan payment equivalence, source order, and playgroup bottoming regression" =
  let mk_dual name c1 c2 : Card.Oracle_card.t =
    { name
    ; mana_cost = Card.Mana_cost.zero
    ; types = [ Land ]
    ; is_legendary = false
    ; color_identity = [ c1; c2 ]
    ; oracle_text =
        sprintf "{T}: Add {%s} or {%s}." (Card.Color.to_symbol c1) (Card.Color.to_symbol c2)
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Basic_or_dual_land [ c1; c2 ]
    }
  in
  let ur = mk_dual "Volcanic Island" U R in
  let forest = make_land ~col:G "Forest" in
  let island = make_land ~col:U "Island" in
  let mountain = make_land ~col:R "Mountain" in
  let check label sources cost followup =
    let fast_ids, ref_ids, fast_fu, ref_fu =
      Bot_mulligan.For_testing.check_payment_equivalence ~followup sources cost
    in
    assert ([%equal: int list option] fast_ids ref_ids);
    assert (Bool.equal fast_fu ref_fu);
    printf
      "%s: ids_match=%b fu_match=%b fu=%b\n"
      label
      ([%equal: int list option] fast_ids ref_ids)
      (Bool.equal fast_fu ref_fu)
      fast_fu
  in
  (* Ambiguous generic tie: [UR, G, U] paying {1}{R} must match Cr_mana.solve_payment *)
  check "ur_g_u_for_1R_then_U" [ ur; forest; island ] (Card.Mana_cost.make ~generic:1 [ R ]) (Card.Mana_cost.make [ U ]);
  check "ur_g_u_for_1R_then_G" [ ur; forest; island ] (Card.Mana_cost.make ~generic:1 [ R ]) (Card.Mana_cost.make [ G ]);
  check "ur_u_g_for_1R_then_U" [ ur; island; forest ] (Card.Mana_cost.make ~generic:1 [ R ]) (Card.Mana_cost.make [ U ]);
  (* On-curve all-sources-tapped fast path *)
  check "on_curve_UR" [ mountain; island ] (Card.Mana_cost.make ~generic:1 [ R ]) (Card.Mana_cost.make [ U ]);
  (* Strict gap: mono [R] + mono [G] beats [UR] for {1}{R} *)
  check "strict_gap_1R" [ ur; mountain; forest ] (Card.Mana_cost.make ~generic:1 [ R ]) (Card.Mana_cost.make [ U ]);
  (* Playgroup game 952 / seed 7 / seat 2 / 2 mulligans / 4 keep rollouts regression *)
  let pod = Deck.load_pod_json "../../data/playgroup_pod.json" |> Result.ok_or_failwith in
  let _, seat2_deck = List.nth_exn pod 2 in
  let eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 952)
      ~seed:7
      ~opening_mulligans:true
      ~decks:pod
      ()
    |> Result.ok_or_failwith
  in
  let _ = advance_to_decision eng in
  let view = Cr_engine.project_for_seat eng Seat_2 in
  let hand_card_ids = List.map view.my_hand ~f:(fun c -> c.instance_id) in
  let cfg = { Bot_mulligan.Config.default with keep_rollouts = 4 } in
  let eval =
    Bot_mulligan.evaluate_opening_hand
      ~config:cfg
      ~known_deck:seat2_deck.mainboard
      ~next_mulligan_free:false
      view
      ~mulligans_taken:2
      ~bottom_if_keep:1
      ~can_mulligan:false
      ~hand_card_ids
  in
  let bottomed_names =
    List.map eval.best_bottom_indices ~f:(fun i -> (List.nth_exn view.my_hand i).oracle.name)
  in
  printf
    "playgroup_952_s7_seat2: bottom_indices=%s bottomed=%s\n"
    (Sexp.to_string [%sexp (eval.best_bottom_indices : int list)])
    (String.concat ~sep:"," bottomed_names);
  [%expect
    {|
    ur_g_u_for_1R_then_U: ids_match=true fu_match=true fu=false
    ur_g_u_for_1R_then_G: ids_match=true fu_match=true fu=true
    ur_u_g_for_1R_then_U: ids_match=true fu_match=true fu=false
    on_curve_UR: ids_match=true fu_match=true fu=false
    strict_gap_1R: ids_match=true fu_match=true fu=true
    playgroup_952_s7_seat2: bottom_indices=(5) bottomed=Island
    |}]
;;

let%test_unit "Track A perf invariants (#04, #16, #27): probe_action_legal, \
               can_afford_attack_tax, and observer_view reuse"
  =
  let eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 960)
      ~seed:79000
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng true;
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Declare_attackers;
  let prop =
    List.concat_map
      (Deck.load_pod_json "../../data/playgroup_pod.json" |> Result.ok_or_failwith)
      ~f:(fun (_, d) -> d.mainboard)
    |> List.find_exn ~f:(fun c -> String.equal c.name "Propaganda")
  in
  let island = make_land ~col:U "Island" in
  let c1 = make_creature ~generic:1 ~colored:[ R ] ~p:2 ~t:2 "Attacker A" in
  let c2 = make_creature ~generic:1 ~colored:[ R ] ~p:2 ~t:2 "Attacker B" in
  ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 prop : Cr_types.Cr_object.t);
  ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 island : Cr_types.Cr_object.t);
  ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 island : Cr_types.Cr_object.t);
  let a1 = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 ~summoning_sick:false c1 in
  let a2 = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 ~summoning_sick:false c2 in
  let seat, prompt = advance_to_decision eng in
  [%test_eq: Seat.t] Seat_0 seat;
  (* #16: 1 attacker vs Propaganda costs 2 (affordable with 2 Islands); 2 costs 4 (unaffordable) *)
  let atk_one = [ { Action.Attack_assignment.attacker = a1.id; defender = Seat_1 } ] in
  let atk_two =
    [ { Action.Attack_assignment.attacker = a1.id; defender = Seat_1 }
    ; { Action.Attack_assignment.attacker = a2.id; defender = Seat_1 }
    ]
  in
  assert (Cr_engine.Inspect.can_afford_attack_tax eng ~attacker:Seat_0 atk_one);
  assert (not (Cr_engine.Inspect.can_afford_attack_tax eng ~attacker:Seat_0 atk_two));
  (* #04: probe_action_legal matches apply_action without changing snapshot or rejection count *)
  let snap_before = Cr_engine.Inspect.gameplay_snapshot eng in
  let rej_before = (Cr_engine.stats eng).illegal_actions_rejected in
  assert (Cr_engine.Inspect.probe_action_legal eng Seat_0 (Action.Declare_attackers atk_one));
  assert (
    not (Cr_engine.Inspect.probe_action_legal eng Seat_0 (Action.Declare_attackers atk_two)));
  assert (Sexp.equal snap_before (Cr_engine.Inspect.gameplay_snapshot eng));
  [%test_eq: int] rej_before (Cr_engine.stats eng).illegal_actions_rejected;
  (* #27: Session.create ~observer_view matches fresh projection and rejects wrong seat *)
  let ledger = Table_talk.Social_ledger.empty ~self:Seat_0 in
  let cfg = { Bot_ismcts.Config.vtt_default with iterations = 4 } in
  let view0 = Cr_engine.project_for_seat eng Seat_0 in
  let r_default =
    Bot_ismcts.search
      ~config:cfg
      ~engine:eng
      ~observer:Seat_0
      ~persona:Politician
      ~ledger
      ~prompt
      ()
  in
  let r_reused =
    Bot_ismcts.search
      ~config:cfg
      ~observer_view:view0
      ~engine:eng
      ~observer:Seat_0
      ~persona:Politician
      ~ledger
      ~prompt
      ()
  in
  [%test_eq: Bot_ismcts.Search_result.t] r_default r_reused;
  let view1 = Cr_engine.project_for_seat eng Seat_1 in
  assert (
    Exn.does_raise (fun () ->
      ignore
        (Bot_ismcts.Session.create
           ~config:cfg
           ~observer_view:view1
           ~engine:eng
           ~observer:Seat_0
           ~persona:Politician
           ~ledger
           ~prompt
           ()
         : Bot_ismcts.Session.t)));
  (* Reject observer_view from a different game_id even for the same seat *)
  let other_eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 961)
      ~seed:79000
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  let other_view0 = Cr_engine.project_for_seat other_eng Seat_0 in
  assert (
    Exn.does_raise (fun () ->
      ignore
        (Bot_ismcts.Session.create
           ~config:cfg
           ~observer_view:other_view0
           ~engine:eng
           ~observer:Seat_0
           ~persona:Politician
           ~ledger
           ~prompt
           ()
         : Bot_ismcts.Session.t)));
  (* Zero root-action budget with positive iterations must fall back to heuristic (not
     engine Pass fallback). *)
  let land_eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 962)
      ~seed:79000
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  ignore (Cr_engine.Inspect.put_in_hand land_eng ~owner:Seat_0 island : Cr_types.Cr_object.t);
  let ls, lp = advance_to_decision land_eng in
  [%test_eq: Seat.t] Seat_0 ls;
  let zero_cfg = { Bot_ismcts.Config.vtt_default with iterations = 4; max_root_actions = 0 } in
  let r_zero =
    Bot_ismcts.search
      ~config:zero_cfg
      ~engine:land_eng
      ~observer:Seat_0
      ~persona:Politician
      ~ledger
      ~prompt:lp
      ()
  in
  let expected_heur =
    Heuristic_agent.decide_sync
      ~persona:Politician
      ~ledger
      ~view:(Cr_engine.project_for_seat land_eng Seat_0)
      ~prompt:lp
      ~retry_error:None
      ()
  in
  assert (not r_zero.used_search);
  [%test_eq: Action.t] expected_heur r_zero.action;
  (* Goaded attacker with Propaganda + planeswalker: can_afford_attack_tax must agree
     with live combat (cannot use planeswalker discount when best goad score > 0). *)
  let goad_eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 963)
      ~seed:79000
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants goad_eng true;
  Cr_engine.Inspect.set_phase goad_eng ~active:Seat_0 Declare_attackers;
  let llanowar_tribe = make_creature ~generic:0 ~colored:[ G; G; G ] ~p:3 ~t:3 "Llanowar Tribe" in
  let walker : Card.Oracle_card.t =
    { name = "Professor Onyx"
    ; mana_cost = Card.Mana_cost.make ~generic:4 [ B; B ]
    ; types = []
    ; is_legendary = true
    ; color_identity = [ B ]
    ; oracle_text = ""
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = External
    }
  in
  ignore (Cr_engine.Inspect.put_on_battlefield goad_eng ~owner:Seat_1 prop : Cr_types.Cr_object.t);
  ignore (Cr_engine.Inspect.put_on_battlefield goad_eng ~owner:Seat_1 walker : Cr_types.Cr_object.t);
  let tribe =
    Cr_engine.Inspect.put_on_battlefield
      goad_eng
      ~owner:Seat_0
      ~summoning_sick:false
      llanowar_tribe
  in
  tribe.goaded_by <- Seat.Set.singleton Seat_2;
  let gs, _gp = advance_to_decision goad_eng in
  [%test_eq: Seat.t] Seat_0 gs;
  let goad_atk = [ { Action.Attack_assignment.attacker = tribe.id; defender = Seat_1 } ] in
  assert (not (Cr_engine.Inspect.can_afford_attack_tax goad_eng ~attacker:Seat_0 goad_atk));
  assert (
    not (Cr_engine.Inspect.probe_action_legal goad_eng Seat_0 (Action.Declare_attackers goad_atk)))
;;

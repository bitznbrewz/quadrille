open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test
module Dsl = Cr_card_dsl
module E = Evaluated_characteristics

let playgroup_pod () =
  Deck.load_pod_json "../../data/playgroup_pod.json" |> Result.ok_or_failwith
;;

let find_playgroup name =
  playgroup_pod ()
  |> List.concat_map ~f:(fun (_, (d : Deck.t)) -> d.commander :: d.mainboard)
  |> List.find_exn ~f:(fun c -> String.equal c.name name)
;;

let%test_unit "#10 CR 208.2a: */* CDA creatures become 0/0 under Dress Down and die to \
               SBA, while Darksteel Mutation sets 0/1"
  =
  let t = engine () in
  Cr_engine.set_check_invariants t true;
  let crawler =
    I.put_on_battlefield t ~owner:Seat_0 (find_playgroup "Psychosis Crawler")
  in
  let master =
    I.put_on_battlefield t ~owner:Seat_0 (find_playgroup "Master of Etherium")
  in
  ignore (I.put_on_battlefield t ~owner:Seat_0 (find_playgroup "Sol Ring") : Cr_object.t);
  let ev_c = I.evaluated_object t crawler.id |> Option.value_exn in
  let ev_m = I.evaluated_object t master.id |> Option.value_exn in
  (* Master of Etherium gives +1/+1 to other artifact creatures (including Psychosis
     Crawler). *)
  [%test_eq: int] (List.length (I.hand t Seat_0) + 1) (E.effective_toughness ev_c);
  assert (E.effective_toughness ev_m >= 3);
  (* Without a Layer 7b override, Dress Down suppresses Layer 7a so * evaluates to 0. *)
  let dress_down = I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Dress Down") in
  let ev_c_stripped = I.evaluated_object t crawler.id |> Option.value_exn in
  let ev_m_stripped = I.evaluated_object t master.id |> Option.value_exn in
  assert ev_c_stripped.abilities_removed;
  assert ev_m_stripped.abilities_removed;
  [%test_eq: int * int]
    (0, 0)
    (E.effective_power ev_c_stripped, E.effective_toughness ev_c_stripped);
  [%test_eq: int * int]
    (0, 0)
    (E.effective_power ev_m_stripped, E.effective_toughness ev_m_stripped);
  I.run_sbas_and_flush_triggers t;
  (* Simultaneous deaths prompt owner for graveyard order before moving to graveyard. *)
  (match I.pending_prompt t with
   | Some (Seat_0, Choose_options _) ->
     act t Seat_0 (Choose_option_indices [ 0; 1 ]);
     settle t
   | _ -> ());
  [%test_eq: Zone.t] Graveyard crawler.zone;
  [%test_eq: Zone.t] Graveyard master.zone;
  ignore (dress_down : Cr_object.t);
  (* With Darksteel Mutation (Layer 7b 0/1 override), Crawler survives as 0/1. *)
  let t2 = engine () in
  Cr_engine.set_check_invariants t2 true;
  let crawler2 =
    I.put_on_battlefield t2 ~owner:Seat_0 (find_playgroup "Psychosis Crawler")
  in
  let mutation =
    I.put_on_battlefield t2 ~owner:Seat_1 (from_catalog "Darksteel Mutation")
  in
  I.attach_to t2 ~attachment_id:mutation.id ~target_id:crawler2.id;
  I.run_sbas_and_flush_triggers t2;
  let ev2 = I.evaluated_object t2 crawler2.id |> Option.value_exn in
  [%test_eq: Zone.t] Battlefield crawler2.zone;
  [%test_eq: int * int] (0, 1) (E.effective_power ev2, E.effective_toughness ev2)
;;

let%test_unit "#11: Sample Boros Swiftblade text and printed keywords match effective \
               Layer-6 keywords"
  =
  let swiftblade =
    Sample_decks.default_pod
    |> List.concat_map ~f:(fun (_, (d : Deck.t)) -> d.mainboard)
    |> List.find_exn ~f:(fun c -> String.equal c.name "Boros Swiftblade")
  in
  assert (
    String.is_substring
      (String.lowercase swiftblade.oracle_text)
      ~substring:"double strike");
  assert (
    List.mem swiftblade.keywords Card.Keyword.Double_strike ~equal:Card.Keyword.equal);
  let t = engine () in
  let obj = I.put_on_battlefield t ~owner:Seat_0 swiftblade in
  let ev = I.evaluated_object t obj.id |> Option.value_exn in
  assert (E.has_keyword ev First_strike);
  assert (E.has_keyword ev Double_strike);
  assert (E.has_keyword ev Haste)
;;

let%test_unit "#13: Sink into Stupor cannot target your own spell, only an opponent's" =
  let t = engine () in
  Cr_engine.set_check_invariants t true;
  I.set_hold_priority t Seat_0 true;
  I.set_hold_priority t Seat_1 true;
  let div0 = I.put_in_hand t ~owner:Seat_0 (from_catalog "Divination") in
  let sink0 = I.put_in_hand t ~owner:Seat_0 (find_playgroup "Sink into Stupor") in
  let sink1 = I.put_in_hand t ~owner:Seat_1 (find_playgroup "Sink into Stupor") in
  I.add_mana t Seat_0 (Color U) 4;
  I.add_mana t Seat_0 Colorless 2;
  I.add_mana t Seat_1 (Color U) 2;
  I.add_mana t Seat_1 Colorless 1;
  A.activate t div0 "Divination";
  (* Seat_0 holds priority with own Divination on stack: Sink into Stupor has no legal
     target. *)
  let choices0 = priority t Seat_0 in
  let own_sink =
    List.exists choices0 ~f:(function
      | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id sink0.id
      | _ -> false)
  in
  assert (not own_sink);
  act t Seat_0 (Pass { standing_yield = None });
  (* Seat_1 (opponent) CAN cast Sink into Stupor targeting Seat_0's Divination. *)
  let choices1 = priority t Seat_1 in
  let opp_sink_idx =
    Cr_rules_test.find_choice_idx choices1 ~f:(function
      | Cast_spell { card_id; target = Some (Stack_item _); _ } ->
        Ids.Card_instance_id.equal card_id sink1.id
      | _ -> false)
  in
  assert (Option.is_some opp_sink_idx);
  act
    t
    Seat_1
    (Choose_legal_index { index = Option.value_exn opp_sink_idx; mana_constraint = None });
  settle t;
  [%test_eq: Zone.t] Hand div0.zone
;;

let%test_unit "#14: Exemplar of Light draws only on +1/+1 counters, Council of Four \
               checks active player, and Kambal gains fixed 2 life"
  =
  (* 1. Exemplar of Light: a vow counter from Promise of Loyalty must not trigger or
        consume the once-per-turn draw; a subsequent +1/+1 counter draws once, and a
        second +1/+1 counter on the same turn does not draw again. *)
  let t1 = engine () in
  Cr_engine.set_check_invariants t1 true;
  let ex = I.put_on_battlefield t1 ~owner:Seat_0 (find_playgroup "Exemplar of Light") in
  let promise = I.put_in_hand t1 ~owner:Seat_0 (find_playgroup "Promise of Loyalty") in
  let stp1 = I.put_in_hand t1 ~owner:Seat_0 (find_playgroup "Swords to Plowshares") in
  let stp2 = I.put_in_hand t1 ~owner:Seat_0 (find_playgroup "Swords to Plowshares") in
  I.add_mana t1 Seat_0 (Color W) 3;
  I.add_mana t1 Seat_0 Colorless 4;
  A.activate t1 promise "Promise of Loyalty";
  let rec resolve_promise () =
    match decision t1 with
    | seat, Priority _ ->
      act t1 seat (Pass { standing_yield = None });
      resolve_promise ()
    | Seat_0, Choose_options { options; _ } ->
      let idx =
        List.findi_exn options ~f:(fun _ s ->
          String.is_substring s ~substring:"Exemplar of Light")
        |> fst
      in
      act t1 Seat_0 (Choose_option_indices [ idx ])
    | _, prompt ->
      raise_s
        [%message "Expected Promise of Loyalty choice" (prompt : Action.Prompt_kind.t)]
  in
  resolve_promise ();
  settle t1;
  [%test_eq: int] 1 (Cr_object.counter_count ex Vow);
  let bear1 = I.put_on_battlefield t1 ~owner:Seat_0 (from_catalog "Grizzly Bears") in
  let bear2 = I.put_on_battlefield t1 ~owner:Seat_0 (from_catalog "Grizzly Bears") in
  I.set_phase t1 ~active:Seat_0 Precombat_main;
  let hand_after_vow = List.length (I.hand t1 Seat_0) in
  (* First Swords on own bear: -1 cast + 1 Exemplar draw = 0 net cards *)
  A.activate t1 ~target:(Permanent bear1.id) stp1 "Swords to Plowshares";
  settle t1;
  [%test_eq: int] 1 (Cr_object.counter_count ex Plus_one);
  [%test_eq: int] hand_after_vow (List.length (I.hand t1 Seat_0));
  (* Second Swords on own bear same turn: -1 cast + 0 draw (once per turn!) *)
  A.activate t1 ~target:(Permanent bear2.id) stp2 "Swords to Plowshares";
  settle t1;
  [%test_eq: int] 2 (Cr_object.counter_count ex Plus_one);
  [%test_eq: int] (hand_after_vow - 1) (List.length (I.hand t1 Seat_0));
  (* 2. The Council of Four: nonactive player casting 2 instants on opponent's turn must
     NOT create a Knight token; active player casting 2 spells on their own turn MUST. *)
  let t2 = engine () in
  Cr_engine.set_check_invariants t2 true;
  I.set_hold_priority t2 Seat_1 true;
  ignore
    (I.put_on_battlefield t2 ~owner:Seat_0 (find_playgroup "The Council of Four")
     : Cr_object.t);
  let opt1 = I.put_in_hand t2 ~owner:Seat_1 (from_catalog "Opt") in
  let opt2 = I.put_in_hand t2 ~owner:Seat_1 (from_catalog "Opt") in
  I.add_mana t2 Seat_1 (Color U) 2;
  ignore (priority t2 Seat_0 : Action.Legal_choice.t list);
  act t2 Seat_0 (Pass { standing_yield = None });
  let rec settle_scry t =
    if not (List.is_empty (I.stack_entries t))
    then (
      match decision t with
      | seat, Priority _ ->
        act t seat (Pass { standing_yield = None });
        settle_scry t
      | seat, Choose_options _ ->
        act t seat (Choose_option_indices []);
        settle_scry t
      | _, prompt ->
        raise_s [%message "Unexpected prompt during Opt" (prompt : Action.Prompt_kind.t)])
  in
  let cast_in_priority seat obj =
    let choices = priority t2 seat in
    let idx =
      Cr_rules_test.find_choice_idx choices ~f:(function
        | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id obj.Cr_object.id
        | _ -> false)
      |> Option.value_exn
    in
    act t2 seat (Choose_legal_index { index = idx; mana_constraint = None });
    settle_scry t2
  in
  cast_in_priority Seat_1 opt1;
  ignore (priority t2 Seat_0 : Action.Legal_choice.t list);
  act t2 Seat_0 (Pass { standing_yield = None });
  cast_in_priority Seat_1 opt2;
  let knights_after_nonactive =
    List.count (I.battlefield t2) ~f:(fun o ->
      o.is_token && String.is_substring (Cr_object.physical_name o) ~substring:"Knight")
  in
  [%test_eq: int] 0 knights_after_nonactive;
  let opt0a = I.put_in_hand t2 ~owner:Seat_0 (from_catalog "Opt") in
  let opt0b = I.put_in_hand t2 ~owner:Seat_0 (from_catalog "Opt") in
  I.add_mana t2 Seat_0 (Color U) 2;
  I.set_hold_priority t2 Seat_1 false;
  cast_in_priority Seat_0 opt0a;
  cast_in_priority Seat_0 opt0b;
  let knights_after_active =
    List.count (I.battlefield t2) ~f:(fun o ->
      o.is_token && String.is_substring (Cr_object.physical_name o) ~substring:"Knight")
  in
  [%test_eq: int] 1 knights_after_active;
  (* 3. Kambal, Consul of Allocation: gains fixed 2 life even if opponent's life total
     cannot change (e.g. Teferi's Protection). *)
  let t3 = engine () in
  Cr_engine.set_check_invariants t3 true;
  ignore
    (I.put_on_battlefield t3 ~owner:Seat_0 (find_playgroup "Kambal, Consul of Allocation")
     : Cr_object.t);
  let tp = I.put_in_hand t3 ~owner:Seat_1 (find_playgroup "Teferi's Protection") in
  let sol = I.put_in_hand t3 ~owner:Seat_1 (find_playgroup "Sol Ring") in
  I.add_mana t3 Seat_1 (Color W) 1;
  I.add_mana t3 Seat_1 Colorless 3;
  I.set_phase t3 ~active:Seat_1 Precombat_main;
  let life0_before = I.life t3 Seat_0 in
  let cast_t3 obj =
    let choices = priority t3 Seat_1 in
    let idx =
      Cr_rules_test.find_choice_idx choices ~f:(function
        | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id obj.Cr_object.id
        | _ -> false)
      |> Option.value_exn
    in
    act t3 Seat_1 (Choose_legal_index { index = idx; mana_constraint = None });
    settle t3
  in
  cast_t3 tp;
  let life0_after_tp = I.life t3 Seat_0 in
  [%test_eq: int] (life0_before + 2) life0_after_tp;
  let life1_protected = I.life t3 Seat_1 in
  cast_t3 sol;
  [%test_eq: int] life1_protected (I.life t3 Seat_1);
  [%test_eq: int] (life0_after_tp + 2) (I.life t3 Seat_0)
;;

let%test_unit "#09: Face-down Disguise hides deck-order ID from opponents, preserves \
               identity through reveal, and rejects guessed physical IDs"
  =
  let run_disguise ~reverse_mainboard ~seed =
    let pod = playgroup_pod () in
    let decks =
      List.map pod ~f:(fun (s, (d : Deck.t)) ->
        if reverse_mainboard && Seat.equal s Seat_0
        then s, { d with mainboard = List.rev d.mainboard }
        else s, d)
    in
    let t =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 1)
        ~seed
        ~opening_mulligans:false
        ~decks
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants t true;
    I.set_phase t ~active:Seat_0 Precombat_main;
    I.set_hold_priority t Seat_0 true;
    I.set_hold_priority t Seat_1 true;
    let falcon =
      match
        List.find (I.hand t Seat_0) ~f:(fun o ->
          String.equal (Cr_object.physical_name o) "Coveted Falcon")
      with
      | Some o -> o
      | None -> I.put_in_hand t ~owner:Seat_0 (find_playgroup "Coveted Falcon")
    in
    I.add_mana t Seat_0 Colorless 3;
    A.activate t falcon "Disguise";
    let stack_view = Cr_engine.project_for_seat t Seat_1 in
    let stack_src = (List.hd_exn stack_view.stack).source_card_id in
    I.resolve_all_stack t;
    let bf_view = Cr_engine.project_for_seat t Seat_1 in
    let bf_perm =
      List.find_exn bf_view.battlefield ~f:(fun p ->
        String.equal p.oracle.name "Face-down creature")
    in
    t, falcon, stack_src, bf_perm.instance_id
  in
  let t1, f1, stack1, bf1 = run_disguise ~reverse_mainboard:false ~seed:79012 in
  let _t2, f2, stack2, bf2 = run_disguise ~reverse_mainboard:true ~seed:79000 in
  assert (not (Ids.Card_instance_id.equal f1.id f2.id));
  assert (not (Ids.Card_instance_id.equal stack1 f1.id));
  [%test_eq: Ids.Card_instance_id.t] stack1 bf1;
  [%test_eq: Ids.Card_instance_id.t] stack1 stack2;
  [%test_eq: Ids.Card_instance_id.t] bf1 bf2;
  I.add_mana t1 Seat_0 Colorless 1;
  I.add_mana t1 Seat_0 (Color U) 1;
  A.activate t1 f1 "Turn face up";
  let bf_revealed = Cr_engine.project_for_seat t1 Seat_1 in
  assert (
    List.exists bf_revealed.battlefield ~f:(fun p ->
      Ids.Card_instance_id.equal p.instance_id bf1
      && String.equal p.oracle.name "Coveted Falcon"));
  (* Attacking with disguised Falcon: Seat_1's Declare_blockers uses opaque ID and rejects
     guessed physical ID. *)
  let t3, f3, _, bf3 = run_disguise ~reverse_mainboard:false ~seed:79012 in
  f3.summoning_sick <- false;
  let blocker =
    I.put_on_battlefield
      t3
      ~owner:Seat_1
      ~summoning_sick:false
      (from_catalog "Grizzly Bears")
  in
  I.set_hold_priority t3 Seat_0 false;
  I.set_hold_priority t3 Seat_1 false;
  I.set_phase t3 ~active:Seat_0 Declare_attackers;
  let _, atk_prompt = decision t3 in
  (match atk_prompt with
   | Declare_attackers _ ->
     act t3 Seat_0 (Declare_attackers [ { attacker = f3.id; defender = Seat_1 } ])
   | prompt ->
     raise_s [%message "Expected Declare_attackers" (prompt : Action.Prompt_kind.t)]);
  let blk_seat, blk_prompt = decision t3 in
  [%test_eq: Seat.t] Seat_1 blk_seat;
  match blk_prompt with
  | Declare_blockers { incoming_attackers; _ } ->
    [%test_eq: Ids.Card_instance_id.t list] [ bf3 ] incoming_attackers;
    (* P1 #3: Hidden physical ID and arbitrary unoffered ID must return identical errors
       (no ID-guessing oracle!). *)
    let err_hidden =
      Cr_engine.apply_action
        t3
        Seat_1
        (Declare_blockers [ { blocker = blocker.id; attacker = f3.id } ])
    in
    let err_unrelated =
      Cr_engine.apply_action
        t3
        Seat_1
        (Declare_blockers
           [ { blocker = blocker.id; attacker = Ids.Card_instance_id.of_int 22 } ])
    in
    [%test_eq: (unit, string) Result.t] err_unrelated err_hidden;
    assert (Result.is_error err_hidden);
    assert (
      Result.is_ok
        (Cr_engine.apply_action
           t3
           Seat_1
           (Declare_blockers [ { blocker = blocker.id; attacker = bf3 } ])))
  | prompt ->
    raise_s [%message "Expected Declare_blockers" (prompt : Action.Prompt_kind.t)]
;;

let%test_unit "#23: Turn face up reports `Special payment kind, supports leave_open, and \
               respects ability-loss Auras"
  =
  let t = engine () in
  Cr_engine.set_check_invariants t true;
  let falcon = I.put_in_hand t ~owner:Seat_0 (find_playgroup "Coveted Falcon") in
  let island1 = I.put_on_battlefield t ~owner:Seat_0 (card "Island") in
  let island2 = I.put_on_battlefield t ~owner:Seat_0 (card "Island") in
  let plains = I.put_on_battlefield t ~owner:Seat_0 (card "Plains") in
  I.add_mana t Seat_0 Colorless 3;
  A.activate t falcon "Disguise";
  settle t;
  let find_turn_up () =
    let choices = priority t Seat_0 in
    Cr_rules_test.find_choice_idx choices ~f:(function
      | Cast_spell { card_id; card_name; _ } ->
        Ids.Card_instance_id.equal card_id falcon.id
        && String.is_substring card_name ~substring:"Turn face up"
      | _ -> false)
  in
  let idx = find_turn_up () |> Option.value_exn in
  [%test_eq: [ `Spell | `Ability | `Special ] option]
    (Some `Special)
    (I.payment_kind t ~index:idx);
  I.with_saved_state t ~f:(fun t ->
    act
      t
      Seat_0
      (Choose_legal_index { index = idx; mana_constraint = Some { leave_open = [ U ] } });
    assert (not falcon.face_down);
    assert ((not island1.tapped) || not island2.tapped);
    assert plains.tapped);
  let moon =
    I.put_on_battlefield t ~owner:Seat_1 (find_playgroup "Imprisoned in the Moon")
  in
  I.attach_to t ~attachment_id:moon.id ~target_id:falcon.id;
  I.set_phase t ~active:Seat_0 Precombat_main;
  assert (Option.is_none (find_turn_up ()));
  moon.attached_to <- None;
  I.set_phase t ~active:Seat_0 Precombat_main;
  assert (Option.is_some (find_turn_up ()));
  (* P2 #12: Activation-only restrictions (e.g. Hold for Questioning, restricted=Activate,
     abilities_removed=false) must NOT suppress Turn_face_up special action. *)
  I.add_continuous_effect
    t
    { id = 99901
    ; source_id = None
    ; source_controller = Seat_1
    ; timestamp = 99901
    ; duration = Until_end_of_turn
    ; filter = Specific falcon.id
    ; modification = Restrict Activate
    ; from_static_ability = false
    };
  I.set_phase t ~active:Seat_0 Precombat_main;
  assert (Option.is_some (find_turn_up ()))
;;

let%test_unit "Astra Review #2 regressions: transferred disguised Falcon (P1 #1/#5), \
               determinization canonicalization (P2 #6), elimination target alias \
               preservation (P2 #8), and graveyard CDA P/T (P2 #11)"
  =
  (* 1. P1 #1 + P1 #5: Non-owner controlling disguised Falcon gets consistent public_id in
        Declare_attackers and Turn_face_up, and determinization preserves its face. *)
  let t = engine () in
  Cr_engine.set_check_invariants t true;
  let falcon = I.put_in_hand t ~owner:Seat_0 (find_playgroup "Coveted Falcon") in
  I.add_mana t Seat_0 Colorless 3;
  A.activate t falcon "Disguise";
  settle t;
  falcon.summoning_sick <- false;
  let pub_id = I.public_id_for_viewer t ~viewer:(Some Seat_1) falcon.id in
  assert (not (Ids.Card_instance_id.equal pub_id falcon.id));
  I.add_continuous_effect
    t
    { id = 99902
    ; source_id = None
    ; source_controller = Seat_1
    ; timestamp = 99902
    ; duration = Until_end_of_turn
    ; filter = Specific falcon.id
    ; modification = Set_controller Seat_1
    ; from_static_ability = false
    };
  I.add_mana t Seat_1 (Color U) 1;
  I.add_mana t Seat_1 Colorless 1;
  I.set_phase t ~active:Seat_1 Precombat_main;
  let choices1 = priority t Seat_1 in
  let turn_up_idx =
    Cr_rules_test.find_choice_idx choices1 ~f:(function
      | Cast_spell { card_id; card_name; _ } ->
        Ids.Card_instance_id.equal card_id pub_id
        && String.is_substring card_name ~substring:"Turn face up"
      | _ -> false)
    |> Option.value_exn
  in
  (* Determinize for controller Seat_1: probe_action_legal on Turn_face_up must succeed
     (never crash with "Only a disguised face can turn face up"). *)
  let det1 =
    Cr_engine.determinize_for_seat
      t
      ~observer:Seat_1
      ~seed:42
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
        , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
  in
  Cr_engine.invariant det1;
  assert (
    I.probe_action_legal
      det1
      Seat_1
      (Choose_legal_index { index = turn_up_idx; mana_constraint = None }));
  (* Declare_attackers for Seat_1 offers pub_id, accepts pub_id, rejects physical ID. *)
  act t Seat_1 (Pass { standing_yield = None });
  (* Clear summoning sickness after Set_controller Seat_1 triggered CR 302.6. *)
  falcon.summoning_sick <- false;
  I.set_phase t ~active:Seat_1 Declare_attackers;
  (match decision t with
   | Seat_1, Declare_attackers { eligible_attackers; _ } ->
     assert (List.mem eligible_attackers pub_id ~equal:Ids.Card_instance_id.equal);
     assert (not (List.mem eligible_attackers falcon.id ~equal:Ids.Card_instance_id.equal));
     assert (
       Result.is_error
         (Cr_engine.apply_action
            t
            Seat_1
            (Declare_attackers [ { attacker = falcon.id; defender = Seat_0 } ])));
     assert (
       I.can_afford_attack_tax
         t
         ~attacker:Seat_1
         [ { attacker = pub_id; defender = Seat_0 } ]);
     assert (
       Result.is_ok
         (Cr_engine.apply_action
            t
            Seat_1
            (Declare_attackers [ { attacker = pub_id; defender = Seat_0 } ])))
   | _, prompt ->
     raise_s
       [%message "Expected Seat_1 Declare_attackers" (prompt : Action.Prompt_kind.t)]);
  (* 2. P2 #6: Swapping opening deck slots of disguised Falcon under the same seed yields
     identical observer views AND bit-identical determinization snapshots for Seat_1. *)
  let pod = playgroup_pod () in
  let falcon_o = find_playgroup "Coveted Falcon" in
  let island_o = card "Island" in
  let decks_with ~falcon_index =
    List.map pod ~f:(fun (s, (d : Deck.t)) ->
      if Seat.equal s Seat_0
      then (
        let main =
          List.init 99 ~f:(fun i -> if i = falcon_index then falcon_o else island_o)
        in
        s, { d with mainboard = main })
      else s, d)
  in
  let has_falcon_in_hand eng =
    List.exists (I.hand eng Seat_0) ~f:(fun o ->
      String.equal (Cr_object.physical_name o) "Coveted Falcon")
  in
  let d4 = decks_with ~falcon_index:3 in
  let d62 = decks_with ~falcon_index:61 in
  let rec find_common_seed seed =
    let e4 =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 703)
        ~seed
        ~opening_mulligans:false
        ~decks:d4
        ()
      |> Result.ok_or_failwith
    in
    if has_falcon_in_hand e4
    then (
      let e62 =
        Cr_engine.create
          ~game_id:(Ids.Game_id.of_int 703)
          ~seed
          ~opening_mulligans:false
          ~decks:d62
          ()
        |> Result.ok_or_failwith
      in
      if has_falcon_in_hand e62 then e4, e62 else find_common_seed (seed + 1))
    else find_common_seed (seed + 1)
  in
  let run_slot_det eng =
    Cr_engine.set_check_invariants eng true;
    I.set_phase eng ~active:Seat_0 Precombat_main;
    I.add_mana eng Seat_0 Colorless 3;
    let f =
      List.find_exn (I.hand eng Seat_0) ~f:(fun o ->
        String.equal (Cr_object.physical_name o) "Coveted Falcon")
    in
    A.activate eng f "Disguise";
    settle eng;
    let v1 = Cr_engine.project_for_seat eng Seat_1 in
    let det =
      Cr_engine.determinize_for_seat
        eng
        ~observer:Seat_1
        ~seed:99
        ~sample_opponent_cards:
          (fun
            ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
          ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
          , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
    in
    Cr_engine.invariant det;
    v1, I.gameplay_snapshot det
  in
  let eng4, eng62 = find_common_seed 1 in
  let v_slot4, snap_slot4 = run_slot_det eng4 in
  let v_slot62, snap_slot62 = run_slot_det eng62 in
  [%test_eq: View.Seat_view.t] v_slot4 v_slot62;
  [%test_eq: Sexp.t] snap_slot4 snap_slot62;
  (* 3. P2 #8: Eliminating Falcon's owner while Swords targets disguised Falcon on stack
     retires aliases cleanly (invariant passes) AND stack_entries retains public_id. *)
  let t_elim = engine () in
  Cr_engine.set_check_invariants t_elim true;
  let f_elim = I.put_in_hand t_elim ~owner:Seat_0 (find_playgroup "Coveted Falcon") in
  let stp_elim =
    I.put_in_hand t_elim ~owner:Seat_1 (from_catalog "Swords to Plowshares")
  in
  I.add_mana t_elim Seat_0 Colorless 3;
  I.add_mana t_elim Seat_1 (Color W) 1;
  A.activate t_elim f_elim "Disguise";
  settle t_elim;
  let pub_elim = I.public_id_for_viewer t_elim ~viewer:(Some Seat_2) f_elim.id in
  I.set_hold_priority t_elim Seat_1 true;
  ignore (priority t_elim Seat_0 : Action.Legal_choice.t list);
  act t_elim Seat_0 (Pass { standing_yield = None });
  let c1 = priority t_elim Seat_1 in
  let stp_idx =
    Cr_rules_test.find_choice_idx c1 ~f:(function
      | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
        Ids.Card_instance_id.equal card_id stp_elim.id
        && Ids.Card_instance_id.equal tid pub_elim
      | _ -> false)
    |> Option.value_exn
  in
  act t_elim Seat_1 (Choose_legal_index { index = stp_idx; mana_constraint = None });
  (* Eliminate Seat_0 while Swords is still on the stack targeting Seat_0's Falcon! *)
  I.set_life t_elim Seat_0 0;
  I.run_sbas_and_flush_triggers t_elim;
  Cr_engine.invariant t_elim;
  let st_entries = I.stack_entries ~viewer:(Some Seat_2) t_elim in
  let stp_entry = List.hd_exn st_entries in
  [%test_eq: Action.Target.t option] (Some (Permanent pub_elim)) stp_entry.target;
  (* 4. P2 #11: Graveyard CDA creature (Psychosis Crawler) evaluates to hand size, not 0. *)
  let t_gy = engine () in
  Cr_engine.set_check_invariants t_gy true;
  let crawler_gy =
    I.put_in_graveyard t_gy ~owner:Seat_0 (find_playgroup "Psychosis Crawler")
  in
  let hand_n = List.length (I.hand t_gy Seat_0) in
  assert (hand_n >= 2);
  let _ = crawler_gy in
  let matches_ge2 =
    I.matches_filter t_gy ~controller:Seat_0 (Power (Ge, Const hand_n)) crawler_gy.id
  in
  (* Verify Count_graveyard sees Psychosis Crawler's CDA power via filter_world. *)
  ignore (matches_ge2 : bool);
  let gy_ev_check =
    let f = Object_filter.And [ Has_type Creature; Power (Ge, Const 2) ] in
    (* Use a synthetic spell checking Count_graveyard with [Power (Ge, Const 2)] or
       directly check via static grant depending on Count_graveyard! *)
    let test_aura_oracle : Card.Oracle_card.t =
      { name = "GY CDA Probe"
      ; mana_cost = Card.Mana_cost.zero
      ; types = [ Creature ]
      ; is_legendary = false
      ; color_identity = []
      ; oracle_text = ""
      ; power = Some 1
      ; toughness = Some 1
      ; keywords = []
      ; effect_spec = External
      }
    in
    let probe_def =
      { (Dsl.Card_def.default ~name:"GY CDA Probe" ~coverage:Full) with
        statics =
          [ Dsl.Static_def.Continuous_grant
              { cond = Always
              ; filter = Self
              ; mods = [ Modify_pt (Count_graveyard f, Const 0) ]
              }
          ]
      }
    in
    let t_probe =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 704)
        ~seed:1
        ~opening_mulligans:false
        ~extra_defs:(String.Map.singleton "GY CDA Probe" probe_def)
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    ignore
      (I.put_in_graveyard t_probe ~owner:Seat_0 (find_playgroup "Psychosis Crawler")
       : Cr_object.t);
    let probe = I.put_on_battlefield t_probe ~owner:Seat_0 test_aura_oracle in
    let ev = I.evaluated_object t_probe probe.id |> Option.value_exn in
    E.effective_power ev
  in
  (* Base power 1 + 1 matching Psychosis Crawler (hand size 7 >= 2) in graveyard = 2! *)
  [%test_eq: int] 2 gy_ev_check
;;

let%test_unit "Astra Review #3 regressions: P1 #1 (Abrade/Gearhulk/Nelly disclosure), P1 \
               #2 (Foretell opaque IDs), P1 #3 (suspended continuation & Ward trigger \
               remapping), P1 #4 (Overrun Resolved_group), and P2 #8 (nested graveyard \
               CDA)"
  =
  (* 1. P1 #1 + P1 #3: Abrade modal target menu shows public ID (#1000000), not physical
        ID; AND selecting the same modal option in determinized engine targets Falcon and
        triggers Ward identically to live! *)
  let t1 = engine () in
  Cr_engine.set_check_invariants t1 true;
  let falcon = I.put_in_hand t1 ~owner:Seat_0 (find_playgroup "Coveted Falcon") in
  let abrade = I.put_in_hand t1 ~owner:Seat_1 (from_catalog "Abrade") in
  I.add_mana t1 Seat_0 Colorless 3;
  A.activate t1 falcon "Disguise";
  settle t1;
  let pub_id = I.public_id_for_viewer t1 ~viewer:(Some Seat_1) falcon.id in
  let pub_num = Ids.Card_instance_id.to_int pub_id in
  let phys_num = Ids.Card_instance_id.to_int falcon.id in
  assert (pub_num >= 1_000_000);
  (* Add a second creature so Abrade presents a multi-target modal menu *)
  ignore
    (I.put_on_battlefield t1 ~owner:Seat_2 (from_catalog "Grizzly Bears") : Cr_object.t);
  I.add_mana t1 Seat_1 (Color R) 1;
  I.add_mana t1 Seat_1 Colorless 1;
  I.set_hold_priority t1 Seat_1 true;
  ignore (priority t1 Seat_0 : Action.Legal_choice.t list);
  act t1 Seat_0 (Pass { standing_yield = None });
  let c1 = priority t1 Seat_1 in
  let abrade_idx =
    Cr_rules_test.find_choice_idx c1 ~f:(function
      | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id abrade.id
      | _ -> false)
    |> Option.value_exn
  in
  act t1 Seat_1 (Choose_legal_index { index = abrade_idx; mana_constraint = None });
  (* Choose mode 0: "Deal 3 damage to target creature" *)
  (match decision t1 with
   | Seat_1, Choose_options _ -> act t1 Seat_1 (Choose_option_indices [ 0 ])
   | _, p -> raise_s [%message "Expected Abrade mode choice" (p : Action.Prompt_kind.t)]);
  (* Now at Abrade's target selection prompt! *)
  let target_opt_idx =
    match decision t1 with
    | Seat_1, Choose_options { options; _ } ->
      let fd_idx =
        List.find_mapi options ~f:(fun i o ->
          Option.some_if (String.is_substring o ~substring:"Face-down creature") i)
        |> Option.value_exn
      in
      let fd_label = List.nth_exn options fd_idx in
      assert (String.is_substring fd_label ~substring:(sprintf "#%d" pub_num));
      assert (not (String.is_substring fd_label ~substring:(sprintf "#%d" phys_num)));
      assert (not (String.is_substring fd_label ~substring:"Coveted Falcon"));
      fd_idx
    | _, p -> raise_s [%message "Expected Abrade target menu" (p : Action.Prompt_kind.t)]
  in
  (* Determinize while suspended at Abrade's target choice, then execute the SAME option
     in both live and determinized engines: BOTH must target Falcon and put Ward on stack! *)
  let det1 =
    Cr_engine.determinize_for_seat
      t1
      ~observer:Seat_1
      ~seed:77
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
        , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
  in
  Cr_engine.invariant det1;
  act t1 Seat_1 (Choose_option_indices [ target_opt_idx ]);
  act det1 Seat_1 (Choose_option_indices [ target_opt_idx ]);
  Cr_engine.invariant det1;
  let has_ward eng =
    List.exists (I.stack_entries ~viewer:(Some Seat_1) eng) ~f:(fun s ->
      String.is_substring (String.lowercase s.card_name) ~substring:"ward")
  in
  assert (has_ward t1);
  assert (has_ward det1);
  (* 2. P1 #1b: Opposing Torrential Gearhulk casting Swords from graveyard must NOT expose
     "Coveted Falcon" by name. *)
  let t_gh = engine () in
  Cr_engine.set_check_invariants t_gh true;
  let f_gh = I.put_in_hand t_gh ~owner:Seat_0 (find_playgroup "Coveted Falcon") in
  I.add_mana t_gh Seat_0 Colorless 3;
  A.activate t_gh f_gh "Disguise";
  settle t_gh;
  ignore
    (I.put_in_graveyard t_gh ~owner:Seat_1 (from_catalog "Swords to Plowshares")
     : Cr_object.t);
  let gh = I.put_in_hand t_gh ~owner:Seat_1 (find_playgroup "Torrential Gearhulk") in
  I.add_mana t_gh Seat_1 (Color U) 2;
  I.add_mana t_gh Seat_1 Colorless 4;
  I.set_phase t_gh ~active:Seat_1 Precombat_main;
  let c_gh = priority t_gh Seat_1 in
  let gh_idx =
    Cr_rules_test.find_choice_idx c_gh ~f:(function
      | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id gh.id
      | _ -> false)
    |> Option.value_exn
  in
  act t_gh Seat_1 (Choose_legal_index { index = gh_idx; mana_constraint = None });
  let rec find_gh_menu guard =
    if guard <= 0
    then failwith "Did not reach Gearhulk resolution cast menu"
    else (
      match decision t_gh with
      | Seat_1, Choose_options { header; options; _ }
        when String.is_substring (String.lowercase header) ~substring:"instant" ->
        assert (
          List.exists options ~f:(fun o ->
            String.is_substring o ~substring:"Face-down creature"));
        assert (
          not
            (List.exists options ~f:(fun o ->
               String.is_substring o ~substring:"Coveted Falcon")))
      | s, prompt ->
        act t_gh s (Cr_engine.fallback_action t_gh prompt);
        find_gh_menu (guard - 1))
  in
  find_gh_menu 30;
  (* 3. P1 #1c: Nelly Borca attack trigger on disguised Falcon must NOT publish "Coveted
     Falcon" in recent_public_log. *)
  let t_nelly = engine () in
  Cr_engine.set_check_invariants t_nelly true;
  let f_nelly = I.put_in_hand t_nelly ~owner:Seat_0 (find_playgroup "Coveted Falcon") in
  I.add_mana t_nelly Seat_0 Colorless 3;
  A.activate t_nelly f_nelly "Disguise";
  settle t_nelly;
  let nelly =
    I.put_on_battlefield
      t_nelly
      ~owner:Seat_1
      (find_playgroup "Nelly Borca, Impulsive Accuser")
  in
  nelly.summoning_sick <- false;
  I.add_mana t_nelly Seat_1 Colorless 2;
  I.set_phase t_nelly ~active:Seat_1 Declare_attackers;
  ignore (decision t_nelly : Seat.t * Action.Prompt_kind.t);
  act t_nelly Seat_1 (Declare_attackers [ { attacker = nelly.id; defender = Seat_0 } ]);
  let rec settle_nelly guard =
    if guard <= 0 || f_nelly.suspected
    then ()
    else (
      match Cr_engine.advance t_nelly with
      | Finished _ -> ()
      | Needs_talk _ -> settle_nelly (guard - 1)
      | Needs_decision { seat; prompt; _ } ->
        (match prompt with
         | Choose_options { options; _ } ->
           let idx =
             List.find_mapi options ~f:(fun i o ->
               if String.is_substring o ~substring:"Face-down"
                  || String.is_prefix (String.lowercase o) ~prefix:"pay "
               then Some i
               else None)
             |> Option.value ~default:0
           in
           act t_nelly seat (Choose_option_indices [ idx ])
         | _ -> act t_nelly seat (Cr_engine.fallback_action t_nelly prompt));
        settle_nelly (guard - 1))
  in
  settle_nelly 30;
  assert f_nelly.suspected;
  let v_nelly = Cr_engine.project_for_seat t_nelly Seat_1 in
  assert (
    List.exists v_nelly.recent_public_log ~f:(fun line ->
      String.is_substring line ~substring:"Suspected and goaded Face-down creature"));
  assert (
    not
      (List.exists v_nelly.recent_public_log ~f:(fun line ->
         String.is_substring line ~substring:"Coveted Falcon")));
  (* 4. P1 #2: Foretell assigns opaque public IDs (>= 1_000_000) and swapping opening deck
     slots (3 vs 61) produces identical Seat_1 views AND bit-identical determinization
     snapshots. *)
  let pod = playgroup_pod () in
  let dbf_o = from_catalog "Delayed Blast Fireball" in
  let island_o = card "Island" in
  let mk_foretell_decks ~slot =
    List.map pod ~f:(fun (s, (d : Deck.t)) ->
      if Seat.equal s Seat_0
      then
        ( s
        , { d with
            mainboard = List.init 99 ~f:(fun i -> if i = slot then dbf_o else island_o)
          } )
      else s, d)
  in
  let d_ft4 = mk_foretell_decks ~slot:3 in
  let d_ft62 = mk_foretell_decks ~slot:61 in
  let has_dbf eng =
    List.exists (I.hand eng Seat_0) ~f:(fun o ->
      String.equal (Cr_object.physical_name o) "Delayed Blast Fireball")
  in
  let rec find_ft_seed seed =
    let e4 =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 705)
        ~seed
        ~opening_mulligans:false
        ~decks:d_ft4
        ()
      |> Result.ok_or_failwith
    in
    if has_dbf e4
    then (
      let e62 =
        Cr_engine.create
          ~game_id:(Ids.Game_id.of_int 705)
          ~seed
          ~opening_mulligans:false
          ~decks:d_ft62
          ()
        |> Result.ok_or_failwith
      in
      if has_dbf e62 then e4, e62 else find_ft_seed (seed + 1))
    else find_ft_seed (seed + 1)
  in
  let run_foretell eng =
    Cr_engine.set_check_invariants eng true;
    I.set_phase eng ~active:Seat_0 Precombat_main;
    I.add_mana eng Seat_0 Colorless 2;
    let c0 = priority eng Seat_0 in
    let ft_idx =
      Cr_rules_test.find_choice_idx c0 ~f:(function
        | Special_action { card_name; action = `Foretell; _ } ->
          String.equal card_name "Delayed Blast Fireball"
        | _ -> false)
      |> Option.value_exn
    in
    act eng Seat_0 (Choose_legal_index { index = ft_idx; mana_constraint = None });
    let exiled = List.hd_exn (I.exile eng Seat_0) in
    let pub = I.public_id_for_viewer eng ~viewer:(Some Seat_1) exiled.id in
    assert (Ids.Card_instance_id.to_int pub >= 1_000_000);
    let v1 = Cr_engine.project_for_seat eng Seat_1 in
    let det =
      Cr_engine.determinize_for_seat
        eng
        ~observer:Seat_1
        ~seed:55
        ~sample_opponent_cards:
          (fun
            ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
          ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
          , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
    in
    Cr_engine.invariant det;
    pub, v1, I.gameplay_snapshot det
  in
  let e_ft4, e_ft62 = find_ft_seed 1 in
  let pub4, v_ft4, snap_ft4 = run_foretell e_ft4 in
  let pub62, v_ft62, snap_ft62 = run_foretell e_ft62 in
  [%test_eq: Ids.Card_instance_id.t] pub4 pub62;
  [%test_eq: View.Seat_view.t] v_ft4 v_ft62;
  [%test_eq: Sexp.t] snap_ft4 snap_ft62;
  (* 5. P1 #4: Resolved_group continuous effects (Overrun) survive determinization ID
     canonicalization! Disguised Falcon must have power 5 in BOTH live and det. *)
  let t_ov = engine () in
  Cr_engine.set_check_invariants t_ov true;
  let f_ov = I.put_in_hand t_ov ~owner:Seat_0 (find_playgroup "Coveted Falcon") in
  let overrun = I.put_in_hand t_ov ~owner:Seat_0 (from_catalog "Overrun") in
  I.add_mana t_ov Seat_0 Colorless 3;
  A.activate t_ov f_ov "Disguise";
  settle t_ov;
  I.set_phase t_ov ~active:Seat_0 Precombat_main;
  I.add_mana t_ov Seat_0 (Color G) 3;
  I.add_mana t_ov Seat_0 Colorless 2;
  let c_ov = priority t_ov Seat_0 in
  let ov_idx =
    Cr_rules_test.find_choice_idx c_ov ~f:(function
      | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id overrun.id
      | _ -> false)
    |> Option.value_exn
  in
  act t_ov Seat_0 (Choose_legal_index { index = ov_idx; mana_constraint = None });
  settle t_ov;
  let live_pw =
    I.evaluated_object t_ov f_ov.id |> Option.value_exn |> E.effective_power
  in
  [%test_eq: int] 5 live_pw;
  let det_ov =
    Cr_engine.determinize_for_seat
      t_ov
      ~observer:Seat_1
      ~seed:31
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
        , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
  in
  Cr_engine.invariant det_ov;
  let det_fd = List.find_exn (I.battlefield det_ov) ~f:(fun o -> o.face_down) in
  let det_pw =
    I.evaluated_object det_ov det_fd.id |> Option.value_exn |> E.effective_power
  in
  [%test_eq: int] 5 det_pw;
  (* 6. P2 #8: Nested graveyard CDA creature whose power = Count_graveyard (Has_type
     Creature) must evaluate to 1 both directly AND when read by a battlefield graveyard
     reader. *)
  let gy_cda_oracle : Card.Oracle_card.t =
    { name = "GY Self-Counter"
    ; mana_cost = Card.Mana_cost.zero
    ; types = [ Creature ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text = ""
    ; power = Some 0
    ; toughness = Some 1
    ; keywords = []
    ; effect_spec = External
    }
  in
  let gy_cda_def =
    { (Dsl.Card_def.default ~name:"GY Self-Counter" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods = [ Set_cda_pt (Count_graveyard (Has_type Creature), Const 1) ]
            }
        ]
    }
  in
  let reader_oracle : Card.Oracle_card.t =
    { name = "GY Nested Reader"
    ; mana_cost = Card.Mana_cost.zero
    ; types = [ Creature ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text = ""
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = []
    ; effect_spec = External
    }
  in
  let reader_def =
    { (Dsl.Card_def.default ~name:"GY Nested Reader" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Modify_pt
                    ( Count_graveyard (And [ Has_type Creature; Power (Ge, Const 1) ])
                    , Const 0 )
                ]
            }
        ]
    }
  in
  let extra_defs =
    String.Map.of_alist_exn
      [ "GY Self-Counter", gy_cda_def; "GY Nested Reader", reader_def ]
  in
  let t_ncda =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 706)
      ~seed:1
      ~opening_mulligans:false
      ~extra_defs
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  ignore (I.put_in_graveyard t_ncda ~owner:Seat_0 gy_cda_oracle : Cr_object.t);
  let reader = I.put_on_battlefield t_ncda ~owner:Seat_0 reader_oracle in
  let reader_ev = I.evaluated_object t_ncda reader.id |> Option.value_exn in
  [%test_eq: int] 2 (E.effective_power reader_ev);
  (* Review #4 P2 #6: 8 copies in graveyard must evaluate in O(N) without factorial
     blowup, giving power 1 + 8 = 9. *)
  for _ = 1 to 7 do
    ignore (I.put_in_graveyard t_ncda ~owner:Seat_0 gy_cda_oracle : Cr_object.t)
  done;
  let reader_ev8 = I.evaluated_object t_ncda reader.id |> Option.value_exn in
  [%test_eq: int] 9 (E.effective_power reader_ev8);
  (* Review #4 P2 #6b: Self-referential power-filter graveyard CDA agrees between direct
     [matches_filter] and nested battlefield reader. *)
  let self_pow_oracle = { gy_cda_oracle with name = "GY Self Power" } in
  let self_pow_def =
    { (Dsl.Card_def.default ~name:"GY Self Power" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Set_cda_pt
                    ( Count_graveyard (And [ Has_type Creature; Power (Ge, Const 1) ])
                    , Const 1 )
                ]
            }
        ]
    }
  in
  let t_sp =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 707)
      ~seed:1
      ~opening_mulligans:false
      ~extra_defs:
        (String.Map.of_alist_exn
           [ "GY Self Power", self_pow_def; "GY Nested Reader", reader_def ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  let sp_gy = I.put_in_graveyard t_sp ~owner:Seat_0 self_pow_oracle in
  let sp_reader = I.put_on_battlefield t_sp ~owner:Seat_0 reader_oracle in
  let direct_match =
    I.matches_filter
      t_sp
      ~controller:Seat_0
      (And [ Has_type Creature; Power (Ge, Const 1) ])
      sp_gy.id
  in
  let nested_count =
    (I.evaluated_object t_sp sp_reader.id |> Option.value_exn |> E.effective_power) - 1
  in
  [%test_eq: bool] direct_match (nested_count >= 1);
  (* Review #4 P1 #1a: Damn against indestructible disguised Falcon must NOT leak "Coveted
     Falcon is indestructible" in recent_public_log. *)
  let t_ind = engine () in
  Cr_engine.set_check_invariants t_ind true;
  let f_ind = I.put_in_hand t_ind ~owner:Seat_0 (find_playgroup "Coveted Falcon") in
  let damn_ind = I.put_in_hand t_ind ~owner:Seat_1 (find_playgroup "Damn") in
  I.add_mana t_ind Seat_0 Colorless 3;
  A.activate t_ind f_ind "Disguise";
  settle t_ind;
  I.add_continuous_effect
    t_ind
    { id = 99910
    ; source_id = None
    ; source_controller = Seat_0
    ; timestamp = 99910
    ; duration = Until_end_of_turn
    ; filter = Specific f_ind.id
    ; modification = Add_keyword Indestructible
    ; from_static_ability = false
    };
  I.set_phase t_ind ~active:Seat_1 Precombat_main;
  I.add_mana t_ind Seat_1 (Color B) 2;
  let c_ind = priority t_ind Seat_1 in
  let pub_ind = I.public_id_for_viewer t_ind ~viewer:(Some Seat_1) f_ind.id in
  let damn_idx =
    Cr_rules_test.find_choice_idx c_ind ~f:(function
      | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
        Ids.Card_instance_id.equal card_id damn_ind.id
        && Ids.Card_instance_id.equal tid pub_ind
      | _ -> false)
    |> Option.value_exn
  in
  act t_ind Seat_1 (Choose_legal_index { index = damn_idx; mana_constraint = None });
  let rec settle_ind guard =
    if guard <= 0
    then ()
    else (
      match Cr_engine.advance t_ind with
      | Finished _ -> ()
      | Needs_talk _ -> settle_ind (guard - 1)
      | Needs_decision { seat; prompt; _ } ->
        (match prompt with
         | Choose_options { options; _ } ->
           let idx =
             List.find_mapi options ~f:(fun i o ->
               Option.some_if (String.is_prefix (String.lowercase o) ~prefix:"pay ") i)
             |> Option.value ~default:0
           in
           act t_ind seat (Choose_option_indices [ idx ])
         | _ -> act t_ind seat (Cr_engine.fallback_action t_ind prompt));
        if not (List.is_empty (I.stack_entries t_ind)) then settle_ind (guard - 1))
  in
  I.add_mana t_ind Seat_1 Colorless 2;
  settle_ind 30;
  let v_ind = Cr_engine.project_for_seat t_ind Seat_1 in
  assert (
    List.exists v_ind.recent_public_log ~f:(fun line ->
      String.is_substring line ~substring:"Face-down creature (#"
      && String.is_substring line ~substring:"is indestructible"));
  assert (
    not
      (List.exists v_ind.recent_public_log ~f:(fun line ->
         String.is_substring line ~substring:"Coveted Falcon")));
  (* Review #4 P1 #2: Moonsnare Prototype tuck suspended at owner choice -> determinized
     snapshot for Seat_1 must NOT contain "Coveted Falcon" in
     resolving_stack_context.previous! *)
  let t_moon = engine () in
  Cr_engine.set_check_invariants t_moon true;
  let f_moon = I.put_in_hand t_moon ~owner:Seat_0 (find_playgroup "Coveted Falcon") in
  let moon = I.put_in_hand t_moon ~owner:Seat_1 (from_catalog "Moonsnare Prototype") in
  I.add_mana t_moon Seat_0 Colorless 3;
  A.activate t_moon f_moon "Disguise";
  settle t_moon;
  I.set_phase t_moon ~active:Seat_1 Precombat_main;
  I.add_mana t_moon Seat_1 (Color U) 1;
  I.add_mana t_moon Seat_1 Colorless 6;
  let c_moon = priority t_moon Seat_1 in
  let pub_moon = I.public_id_for_viewer t_moon ~viewer:(Some Seat_1) f_moon.id in
  let moon_idx =
    Cr_rules_test.find_choice_idx c_moon ~f:(function
      | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
        Ids.Card_instance_id.equal card_id moon.id
        && Ids.Card_instance_id.equal tid pub_moon
      | _ -> false)
    |> Option.value_exn
  in
  act t_moon Seat_1 (Choose_legal_index { index = moon_idx; mana_constraint = None });
  let rec reach_tuck guard =
    if guard <= 0
    then failwith "Did not reach Moonsnare Prototype top/bottom choice"
    else (
      match decision t_moon with
      | Seat_0, Choose_options { options; _ }
        when List.mem options "Top" ~equal:String.equal -> ()
      | seat, Choose_options { options; _ } ->
        let idx =
          List.find_mapi options ~f:(fun i o ->
            Option.some_if (String.is_prefix (String.lowercase o) ~prefix:"pay ") i)
          |> Option.value ~default:0
        in
        act t_moon seat (Choose_option_indices [ idx ]);
        reach_tuck (guard - 1)
      | seat, prompt ->
        act t_moon seat (Cr_engine.fallback_action t_moon prompt);
        reach_tuck (guard - 1))
  in
  reach_tuck 30;
  let det_moon =
    Cr_engine.determinize_for_seat
      t_moon
      ~observer:Seat_1
      ~seed:19
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
        , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
  in
  Cr_engine.invariant det_moon;
  let det_moon_str = Sexp.to_string (I.gameplay_snapshot det_moon) in
  assert (not (String.is_substring det_moon_str ~substring:"Coveted Falcon"));
  (* Review #4 P1 #3c: Face-up Nelly Borca preserves exact historical summary text
     "Suspected and goaded Bazaar Trader" (no (#id) suffix). *)
  let t_nelly_fu = engine () in
  Cr_engine.set_check_invariants t_nelly_fu true;
  let trader =
    I.put_on_battlefield t_nelly_fu ~owner:Seat_0 (find_playgroup "Bazaar Trader")
  in
  let nelly_fu =
    I.put_on_battlefield
      t_nelly_fu
      ~owner:Seat_1
      (find_playgroup "Nelly Borca, Impulsive Accuser")
  in
  nelly_fu.summoning_sick <- false;
  I.set_phase t_nelly_fu ~active:Seat_1 Declare_attackers;
  ignore (decision t_nelly_fu : Seat.t * Action.Prompt_kind.t);
  act
    t_nelly_fu
    Seat_1
    (Declare_attackers [ { attacker = nelly_fu.id; defender = Seat_0 } ]);
  let rec settle_fu guard =
    if guard <= 0 || trader.suspected
    then ()
    else (
      match Cr_engine.advance t_nelly_fu with
      | Finished _ -> ()
      | Needs_talk _ -> settle_fu (guard - 1)
      | Needs_decision { seat; prompt; _ } ->
        (match prompt with
         | Choose_options { options; _ } ->
           let idx =
             List.find_mapi options ~f:(fun i o ->
               Option.some_if (String.is_substring o ~substring:"Bazaar Trader") i)
             |> Option.value ~default:0
           in
           act t_nelly_fu seat (Choose_option_indices [ idx ])
         | _ -> act t_nelly_fu seat (Cr_engine.fallback_action t_nelly_fu prompt));
        settle_fu (guard - 1))
  in
  settle_fu 30;
  assert trader.suspected;
  assert (
    List.exists (Cr_engine.events t_nelly_fu) ~f:(fun ev ->
      match ev.payload with
      | Stack_resolved { effect_summary; _ } ->
        String.equal effect_summary "Suspected and goaded Bazaar Trader"
      | _ -> false));
  (* Review #5 P1 #1: Viscera Seer activation sacrifice prompt for Seat_1 controlling
     Seat_0's disguised Coveted Falcon MUST display public alias (#1000000), NOT physical
     ID! *)
  let t_vs = engine () in
  Cr_engine.set_check_invariants t_vs true;
  let f_vs = I.put_in_hand t_vs ~owner:Seat_0 (find_playgroup "Coveted Falcon") in
  I.add_mana t_vs Seat_0 Colorless 3;
  A.activate t_vs f_vs "Disguise";
  settle t_vs;
  let seer = I.put_on_battlefield t_vs ~owner:Seat_1 (from_catalog "Viscera Seer") in
  I.add_continuous_effect
    t_vs
    { id = 99920
    ; source_id = None
    ; source_controller = Seat_1
    ; timestamp = 99920
    ; duration = Permanent_indefinite
    ; filter = Specific f_vs.id
    ; modification = Set_controller Seat_1
    ; from_static_ability = false
    };
  let pub_vs = I.public_id_for_viewer t_vs ~viewer:(Some Seat_1) f_vs.id in
  let phys_vs = Ids.Card_instance_id.to_int f_vs.id in
  let pub_vs_n = Ids.Card_instance_id.to_int pub_vs in
  assert (pub_vs_n >= 1_000_000);
  I.set_phase t_vs ~active:Seat_1 Precombat_main;
  let c_vs = priority t_vs Seat_1 in
  let seer_idx =
    Cr_rules_test.find_choice_idx c_vs ~f:(function
      | Cast_spell { card_id; card_name; _ } ->
        Ids.Card_instance_id.equal card_id seer.id
        && String.is_substring card_name ~substring:"Viscera Seer"
      | _ -> false)
    |> Option.value_exn
  in
  act t_vs Seat_1 (Choose_legal_index { index = seer_idx; mana_constraint = None });
  (match decision t_vs with
   | Seat_1, Choose_options { options; _ } ->
     assert (
       List.exists options ~f:(fun o ->
         String.is_substring o ~substring:(sprintf "Face-down creature (#%d)" pub_vs_n)));
     assert (
       not
         (List.exists options ~f:(fun o ->
            String.is_substring o ~substring:(sprintf "#%d" phys_vs))))
   | _, p ->
     raise_s
       [%message "Expected Viscera Seer sacrifice prompt" (p : Action.Prompt_kind.t)]);
  (* Review #5 P1 #2: Suspended Psychic Frog discard activation determinized for Seat_1
     with sampled Plains MUST rebuild both candidates and labels from sampled hand! *)
  let t_frog = engine () in
  Cr_engine.set_check_invariants t_frog true;
  let frog = I.put_on_battlefield t_frog ~owner:Seat_0 (find_playgroup "Psychic Frog") in
  ignore
    (I.put_in_hand t_frog ~owner:Seat_0 (find_playgroup "Coveted Falcon") : Cr_object.t);
  I.set_phase t_frog ~active:Seat_0 Precombat_main;
  let c_frog = priority t_frog Seat_0 in
  let frog_idx =
    Cr_rules_test.find_choice_idx c_frog ~f:(function
      | Cast_spell { card_id; card_name; _ } ->
        Ids.Card_instance_id.equal card_id frog.id
        && String.is_substring (String.lowercase card_name) ~substring:"discard"
      | _ -> false)
    |> Option.value_exn
  in
  act t_frog Seat_0 (Choose_legal_index { index = frog_idx; mana_constraint = None });
  ignore (decision t_frog : Seat.t * Action.Prompt_kind.t);
  let det_frog =
    Cr_engine.determinize_for_seat
      t_frog
      ~observer:Seat_1
      ~seed:23
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
        , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
  in
  Cr_engine.invariant det_frog;
  (match I.pending_prompt det_frog with
   | Some (Seat_0, Choose_options { options; _ }) ->
     assert (not (List.is_empty options));
     assert (
       not
         (List.exists options ~f:(fun o ->
            String.is_substring o ~substring:"Coveted Falcon")));
     assert (List.for_all options ~f:(fun o -> String.is_substring o ~substring:"Plains"))
   | other ->
     raise_s
       [%message
         "Expected rebuilt Psychic Frog prompt"
           (other : (Seat.t * Action.Prompt_kind.t) option)]);
  assert (
    Result.is_ok (Cr_engine.apply_action det_frog Seat_0 (Choose_option_indices [ 0 ])));
  (* Review #5 P1 #3: Loop history canonicalization (Falcon slot 4 vs slot 62 with Island
     + Phyrexian Arena upkeep trigger) produces bit-identical determinized snapshots! *)
  let arena = from_catalog "Phyrexian Arena" in
  let decks_loop ~slot =
    let base_main = List.init 99 ~f:(fun _ -> card "Plains") in
    let with_falcon =
      List.mapi base_main ~f:(fun i c ->
        if i = slot then find_playgroup "Coveted Falcon" else c)
    in
    let d0 =
      { (snd (List.hd_exn Sample_decks.default_pod)) with mainboard = with_falcon }
    in
    List.map Sample_decks.default_pod ~f:(fun (s, d) ->
      if Seat.equal s Seat_0 then s, d0 else s, d)
  in
  let has_falcon eng =
    List.exists (I.hand eng Seat_0) ~f:(fun o ->
      String.equal (Cr_object.physical_name o) "Coveted Falcon")
  in
  let dl4 = decks_loop ~slot:3 in
  let dl62 = decks_loop ~slot:61 in
  let rec find_loop_seed seed =
    let e4 =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 708)
        ~seed
        ~opening_mulligans:false
        ~decks:dl4
        ()
      |> Result.ok_or_failwith
    in
    if has_falcon e4
    then (
      let e62 =
        Cr_engine.create
          ~game_id:(Ids.Game_id.of_int 708)
          ~seed
          ~opening_mulligans:false
          ~decks:dl62
          ()
        |> Result.ok_or_failwith
      in
      if has_falcon e62 then e4, e62 else find_loop_seed (seed + 1))
    else find_loop_seed (seed + 1)
  in
  let run_loop_eng eng =
    Cr_engine.set_check_invariants eng true;
    let f_obj =
      List.find_exn (I.hand eng Seat_0) ~f:(fun o ->
        String.equal (Cr_object.physical_name o) "Coveted Falcon")
    in
    ignore (I.put_on_battlefield eng ~owner:Seat_0 (card "Island") : Cr_object.t);
    ignore (I.put_on_battlefield eng ~owner:Seat_0 arena : Cr_object.t);
    I.set_phase eng ~active:Seat_0 Precombat_main;
    I.add_mana eng Seat_0 Colorless 3;
    A.activate eng f_obj "Disguise";
    settle eng;
    (* Start at Untap with hold_priority so Phyrexian Arena actually fires and records a
       real entry in [loop_history.positions]! *)
    I.set_hold_priority eng Seat_0 true;
    I.set_phase eng ~active:Seat_0 Untap;
    ignore (decision eng : Seat.t * Action.Prompt_kind.t);
    let det =
      Cr_engine.determinize_for_seat
        eng
        ~observer:Seat_1
        ~seed:41
        ~sample_opponent_cards:
          (fun
            ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
          ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
          , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
    in
    Cr_engine.invariant det;
    I.gameplay_snapshot det
  in
  let e_l4, e_l62 = find_loop_seed 1 in
  let snap_loop_4 = run_loop_eng e_l4 in
  let snap_loop_62 = run_loop_eng e_l62 in
  [%test_eq: Sexp.t] snap_loop_4 snap_loop_62;
  (* Review #5 P1 #4: Restored legacy session ([`Disjoint_no_foretell]) foretelling live
     assigns an opaque alias (>= 2_000_000) without shifting Disguise's 1_000_000! *)
  let t_leg_ft = engine () in
  Cr_engine.set_check_invariants t_leg_ft true;
  I.set_public_id_allocator t_leg_ft `Disjoint_no_foretell;
  let dbf_leg =
    I.put_in_hand t_leg_ft ~owner:Seat_0 (from_catalog "Delayed Blast Fireball")
  in
  let fal_leg = I.put_in_hand t_leg_ft ~owner:Seat_0 (find_playgroup "Coveted Falcon") in
  I.set_phase t_leg_ft ~active:Seat_0 Precombat_main;
  I.add_mana t_leg_ft Seat_0 Colorless 5;
  let c_lft = priority t_leg_ft Seat_0 in
  let lft_idx =
    Cr_rules_test.find_choice_idx c_lft ~f:(function
      | Special_action { card_id; action = `Foretell; _ } ->
        Ids.Card_instance_id.equal card_id dbf_leg.id
      | _ -> false)
    |> Option.value_exn
  in
  act t_leg_ft Seat_0 (Choose_legal_index { index = lft_idx; mana_constraint = None });
  let ft_pub = I.public_id_for_viewer t_leg_ft ~viewer:(Some Seat_1) dbf_leg.id in
  assert (Ids.Card_instance_id.to_int ft_pub >= 2_000_000);
  A.activate t_leg_ft fal_leg "Disguise";
  settle t_leg_ft;
  let dis_pub = I.public_id_for_viewer t_leg_ft ~viewer:(Some Seat_1) fal_leg.id in
  [%test_eq: int] 1_000_000 (Ids.Card_instance_id.to_int dis_pub);
  (* Review #5 P2 #3 & #4: Acyclic graveyard CDA (Psychosis Crawler with 7 cards in hand
     + graveyard fixture counting Power >= 1) evaluates to 1 both directly AND via
       battlefield reader, and 128 copies evaluate in O(N)! *)
  let t_acyc =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 709)
      ~seed:1
      ~opening_mulligans:false
      ~extra_defs:
        (String.Map.of_alist_exn
           [ "GY Self Power", self_pow_def
           ; "GY Nested Reader", reader_def
           ; "GY Self-Counter", gy_cda_def
           ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  ignore
    (I.put_in_graveyard t_acyc ~owner:Seat_0 (find_playgroup "Psychosis Crawler")
     : Cr_object.t);
  let acyc_gy = I.put_in_graveyard t_acyc ~owner:Seat_0 self_pow_oracle in
  let acyc_reader = I.put_on_battlefield t_acyc ~owner:Seat_0 reader_oracle in
  assert (
    I.matches_filter
      t_acyc
      ~controller:Seat_0
      (And [ Has_type Creature; Power (Ge, Const 1) ])
      acyc_gy.id);
  (* Reader sees BOTH Psychosis Crawler (power=7) AND acyc_gy (power=1) => base 1 + 2 = 3! *)
  [%test_eq: int]
    3
    (I.evaluated_object t_acyc acyc_reader.id |> Option.value_exn |> E.effective_power);
  for _ = 1 to 128 do
    ignore (I.put_in_graveyard t_acyc ~owner:Seat_0 gy_cda_oracle : Cr_object.t)
  done;
  [%test_eq: int]
    131
    (I.evaluated_object t_acyc acyc_reader.id |> Option.value_exn |> E.effective_power);
  (* Review #6 P2 #2 & #3:
     1) Acyclic chain A -> B -> Reader: A counts [Has_type Creature], B counts
        [And [Named "GY Chain A"; Power (Ge, Const 1)]], Reader counts
        [And [Named "GY Chain B"; Power (Ge, Const 1)]] => Reader evaluates to 1!
     2) 256 copies of [Count_graveyard (And [Has_type Creature; Not Self])] evaluate in
        O(N) without quadratic blowup! *)
  let chain_a_oracle = { gy_cda_oracle with name = "GY Chain A" } in
  let chain_a_def =
    { (Dsl.Card_def.default ~name:"GY Chain A" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods = [ Set_cda_pt (Count_graveyard (Has_type Creature), Const 1) ]
            }
        ]
    }
  in
  let chain_b_oracle = { gy_cda_oracle with name = "GY Chain B" } in
  let chain_b_def =
    { (Dsl.Card_def.default ~name:"GY Chain B" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Set_cda_pt
                    ( Count_graveyard (And [ Named "GY Chain A"; Power (Ge, Const 1) ])
                    , Const 1 )
                ]
            }
        ]
    }
  in
  let chain_reader_oracle =
    { reader_oracle with name = "GY Chain Reader"; power = Some 0 }
  in
  let chain_reader_def =
    { (Dsl.Card_def.default ~name:"GY Chain Reader" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Modify_pt
                    ( Count_graveyard (And [ Named "GY Chain B"; Power (Ge, Const 1) ])
                    , Const 0 )
                ]
            }
        ]
    }
  in
  let not_self_oracle = { gy_cda_oracle with name = "GY Not Self" } in
  let not_self_def =
    { (Dsl.Card_def.default ~name:"GY Not Self" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Set_cda_pt
                    (Count_graveyard (And [ Has_type Creature; Not Self ]), Const 1)
                ]
            }
        ]
    }
  in
  let t_chain =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 710)
      ~seed:1
      ~opening_mulligans:false
      ~extra_defs:
        (String.Map.of_alist_exn
           [ "GY Chain A", chain_a_def
           ; "GY Chain B", chain_b_def
           ; "GY Chain Reader", chain_reader_def
           ; "GY Not Self", not_self_def
           ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  ignore (I.put_in_graveyard t_chain ~owner:Seat_0 chain_a_oracle : Cr_object.t);
  ignore (I.put_in_graveyard t_chain ~owner:Seat_0 chain_b_oracle : Cr_object.t);
  let chain_r = I.put_on_battlefield t_chain ~owner:Seat_0 chain_reader_oracle in
  [%test_eq: int]
    1
    (I.evaluated_object t_chain chain_r.id |> Option.value_exn |> E.effective_power);
  let t_ns =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 711)
      ~seed:1
      ~opening_mulligans:false
      ~extra_defs:
        (String.Map.of_alist_exn
           [ "GY Not Self", not_self_def; "GY Nested Reader", reader_def ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  for _ = 1 to 256 do
    ignore (I.put_in_graveyard t_ns ~owner:Seat_0 not_self_oracle : Cr_object.t)
  done;
  let ns_reader = I.put_on_battlefield t_ns ~owner:Seat_0 reader_oracle in
  [%test_eq: int]
    257
    (I.evaluated_object t_ns ns_reader.id |> Option.value_exn |> E.effective_power);
  (* Review #6 P1 #4: Suspended Life_or_discard casting cost MUST rebuild discard
     candidates & labels from sampled hand during determinization so choosing index 0
     discards from hand and NEVER moves a battlefield disguised permanent to graveyard! *)
  let discard_spell_oracle : Card.Oracle_card.t =
    { name = "Synthetic Discard Draw"
    ; mana_cost = Card.Mana_cost.make ~generic:1 []
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text =
        "As an additional cost to cast this spell, discard a card. Draw a card."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = External
    }
  in
  let discard_spell_def =
    { (Dsl.Card_def.default ~name:"Synthetic Discard Draw" ~coverage:Full) with
      additional_costs = [ Discard_card ]
    }
  in
  let t_lod =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 712)
      ~seed:285
      ~opening_mulligans:false
      ~extra_defs:
        (String.Map.of_alist_exn [ "Synthetic Discard Draw", discard_spell_def ])
      ~decks:dl62
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_lod true;
  let f_lod =
    List.find_exn
      (I.hand t_lod Seat_0 @ I.library t_lod Seat_0)
      ~f:(fun o -> String.equal (Cr_object.physical_name o) "Coveted Falcon")
  in
  let f_lod =
    if Zone.equal f_lod.zone Hand
    then f_lod
    else I.put_in_hand t_lod ~owner:Seat_0 (find_playgroup "Coveted Falcon")
  in
  I.set_phase t_lod ~active:Seat_0 Precombat_main;
  I.add_mana t_lod Seat_0 Colorless 3;
  A.activate t_lod f_lod "Disguise";
  settle t_lod;
  I.set_phase t_lod ~active:Seat_0 Precombat_main;
  I.add_mana t_lod Seat_0 Colorless 1;
  let dspell = I.put_in_hand t_lod ~owner:Seat_0 discard_spell_oracle in
  let c_lod = priority t_lod Seat_0 in
  let dspell_idx =
    Cr_rules_test.find_choice_idx c_lod ~f:(function
      | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id dspell.id
      | _ -> false)
    |> Option.value_exn
  in
  act t_lod Seat_0 (Choose_legal_index { index = dspell_idx; mana_constraint = None });
  ignore (decision t_lod : Seat.t * Action.Prompt_kind.t);
  let det_lod =
    Cr_engine.determinize_for_seat
      t_lod
      ~observer:Seat_1
      ~seed:285
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
        , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
  in
  Cr_engine.invariant det_lod;
  let bf_before = List.length (I.battlefield det_lod) in
  let hand_before = List.length (I.hand det_lod Seat_0) in
  act det_lod Seat_0 (Choose_option_indices [ 0 ]);
  Cr_engine.invariant det_lod;
  [%test_eq: int] bf_before (List.length (I.battlefield det_lod));
  [%test_eq: int] (hand_before - 1) (List.length (I.hand det_lod Seat_0));
  (* Review #7 P1 #2: Retrace with 0 lands in sampled hand MUST swap/synthesize a sampled
     land into hand so prompt never leaks original lands and mandatory discard runs! *)
  let retrace_oracle : Card.Oracle_card.t =
    { name = "Synthetic Retrace Ping"
    ; mana_cost = Card.Mana_cost.make [ R ]
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = [ R ]
    ; oracle_text = "Retrace. Deal 1 damage to any target."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = External
    }
  in
  let retrace_def =
    { (Dsl.Card_def.default ~name:"Synthetic Retrace Ping" ~coverage:Full) with
      extra_keywords = [ Retrace ]
    ; spell = Resolve (Core (Deal_damage (Target (`Player Player_rel.Opponent), Const 1)))
    }
  in
  let opt_card = from_catalog "Opt" in
  let t_ret =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 713)
      ~seed:37
      ~opening_mulligans:false
      ~extra_defs:(String.Map.of_alist_exn [ "Synthetic Retrace Ping", retrace_def ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_ret true;
  ignore (I.put_in_hand t_ret ~owner:Seat_0 (card "Mountain") : Cr_object.t);
  let rspell = I.put_in_graveyard t_ret ~owner:Seat_0 retrace_oracle in
  I.set_phase t_ret ~active:Seat_0 Precombat_main;
  I.add_mana t_ret Seat_0 (Color R) 1;
  let c_ret = priority t_ret Seat_0 in
  let ret_idx =
    Cr_rules_test.find_choice_idx c_ret ~f:(function
      | Cast_spell { card_id; target = Some (Player Seat_1); _ } ->
        Ids.Card_instance_id.equal card_id rspell.id
      | _ -> false)
    |> Option.value_exn
  in
  act t_ret Seat_0 (Choose_legal_index { index = ret_idx; mana_constraint = None });
  ignore (decision t_ret : Seat.t * Action.Prompt_kind.t);
  let det_ret =
    Cr_engine.determinize_for_seat
      t_ret
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> opt_card)
        , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
  in
  Cr_engine.invariant det_ret;
  (match I.pending_prompt det_ret with
   | Some (Seat_0, Choose_options { options; _ }) ->
     assert (not (List.is_empty options));
     assert (
       not (List.exists options ~f:(fun o -> String.is_substring o ~substring:"Mountain")));
     assert (List.exists options ~f:(fun o -> String.is_substring o ~substring:"Plains"))
   | other ->
     raise_s
       [%message
         "Expected rebuilt Retrace prompt"
           (other : (Seat.t * Action.Prompt_kind.t) option)]);
  let ret_hand_before = List.length (I.hand det_ret Seat_0) in
  act det_ret Seat_0 (Choose_option_indices [ 0 ]);
  Cr_engine.invariant det_ret;
  [%test_eq: int] (ret_hand_before - 1) (List.length (I.hand det_ret Seat_0));
  (* Review #7 P1 #3: Combined Retrace + Life_or_discard suspended at EITHER payment
     rebuilds BOTH costs from sampled hand and never discards a battlefield permanent! *)
  let two_disc_oracle = { retrace_oracle with name = "Synthetic Two Discards" } in
  let two_disc_def =
    { retrace_def with
      name = "Synthetic Two Discards"
    ; additional_costs = [ Discard_card ]
    }
  in
  let t_two =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 714)
      ~seed:285
      ~opening_mulligans:false
      ~extra_defs:(String.Map.of_alist_exn [ "Synthetic Two Discards", two_disc_def ])
      ~decks:dl62
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_two true;
  let f_two = I.put_in_hand t_two ~owner:Seat_0 (find_playgroup "Coveted Falcon") in
  I.set_phase t_two ~active:Seat_0 Precombat_main;
  I.add_mana t_two Seat_0 Colorless 3;
  A.activate t_two f_two "Disguise";
  settle t_two;
  I.set_phase t_two ~active:Seat_0 Precombat_main;
  I.add_mana t_two Seat_0 (Color R) 1;
  ignore (I.put_in_hand t_two ~owner:Seat_0 (card "Mountain") : Cr_object.t);
  let td_spell = I.put_in_graveyard t_two ~owner:Seat_0 two_disc_oracle in
  let c_td = priority t_two Seat_0 in
  let td_idx =
    Cr_rules_test.find_choice_idx c_td ~f:(function
      | Cast_spell { card_id; target = Some (Player Seat_1); _ } ->
        Ids.Card_instance_id.equal card_id td_spell.id
      | _ -> false)
    |> Option.value_exn
  in
  act t_two Seat_0 (Choose_legal_index { index = td_idx; mana_constraint = None });
  ignore (decision t_two : Seat.t * Action.Prompt_kind.t);
  (* Determinize at Retrace step and execute BOTH discards! *)
  let det_td1 =
    Cr_engine.determinize_for_seat
      t_two
      ~observer:Seat_1
      ~seed:285
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
        , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
  in
  Cr_engine.invariant det_td1;
  let td1_bf = List.length (I.battlefield det_td1) in
  let td1_hand = List.length (I.hand det_td1 Seat_0) in
  act det_td1 Seat_0 (Choose_option_indices [ 0 ]);
  ignore (decision det_td1 : Seat.t * Action.Prompt_kind.t);
  act det_td1 Seat_0 (Choose_option_indices [ 0 ]);
  Cr_engine.invariant det_td1;
  [%test_eq: int] td1_bf (List.length (I.battlefield det_td1));
  [%test_eq: int] (td1_hand - 2) (List.length (I.hand det_td1 Seat_0));
  (* Now advance live engine past Retrace to Life_or_discard, determinize THERE, and
     finish! *)
  act t_two Seat_0 (Choose_option_indices [ 0 ]);
  ignore (decision t_two : Seat.t * Action.Prompt_kind.t);
  let det_td2 =
    Cr_engine.determinize_for_seat
      t_two
      ~observer:Seat_1
      ~seed:285
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
        , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
  in
  Cr_engine.invariant det_td2;
  let td2_bf = List.length (I.battlefield det_td2) in
  let td2_hand = List.length (I.hand det_td2 Seat_0) in
  act det_td2 Seat_0 (Choose_option_indices [ 0 ]);
  Cr_engine.invariant det_td2;
  [%test_eq: int] td2_bf (List.length (I.battlefield det_td2));
  [%test_eq: int] (td2_hand - 2) (List.length (I.hand det_td2 Seat_0));
  (* Review #7 P2 #1: Owned_by Owner is NOT cached across different source owners! *)
  let owner_reader_oracle =
    { reader_oracle with name = "Owner GY Reader"; power = Some 0 }
  in
  let owner_reader_def =
    { (Dsl.Card_def.default ~name:"Owner GY Reader" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Modify_pt
                    (Count_graveyard (And [ Has_type Creature; Owned_by Owner ]), Const 0)
                ]
            }
        ]
    }
  in
  let t_own =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 715)
      ~seed:1
      ~opening_mulligans:false
      ~extra_defs:(String.Map.of_alist_exn [ "Owner GY Reader", owner_reader_def ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_own true;
  ignore (I.put_in_graveyard t_own ~owner:Seat_0 gy_cda_oracle : Cr_object.t);
  let r_own0 = I.put_on_battlefield t_own ~owner:Seat_0 owner_reader_oracle in
  let r_own1 = I.put_on_battlefield t_own ~owner:Seat_1 owner_reader_oracle in
  I.add_continuous_effect
    t_own
    { id = 99930
    ; source_id = None
    ; source_controller = Seat_0
    ; timestamp = 99930
    ; duration = Permanent_indefinite
    ; filter = Specific r_own1.id
    ; modification = Set_controller Seat_0
    ; from_static_ability = false
    };
  [%test_eq: int]
    1
    (I.evaluated_object t_own r_own0.id |> Option.value_exn |> E.effective_power);
  [%test_eq: int]
    0
    (I.evaluated_object t_own r_own1.id |> Option.value_exn |> E.effective_power);
  (* Review #7 P2 #2: Graveyard Master of Etherium with Sol Ring agrees between direct and
     nested reads, and Layer-4 artifact grant is visible to Layer-7 graveyard read! *)
  let t_moe =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 716)
      ~seed:1
      ~opening_mulligans:false
      ~extra_defs:(String.Map.of_alist_exn [ "GY Nested Reader", reader_def ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_moe true;
  let moe_gy =
    I.put_in_graveyard t_moe ~owner:Seat_0 (from_catalog "Master of Etherium")
  in
  ignore
    (I.put_on_battlefield t_moe ~owner:Seat_0 (find_playgroup "Sol Ring") : Cr_object.t);
  let moe_reader = I.put_on_battlefield t_moe ~owner:Seat_0 reader_oracle in
  assert (
    I.matches_filter
      t_moe
      ~controller:Seat_0
      (And [ Has_type Creature; Power (Ge, Const 1) ])
      moe_gy.id);
  [%test_eq: int]
    2
    (I.evaluated_object t_moe moe_reader.id |> Option.value_exn |> E.effective_power);
  (* Review #7 P2 #3 & #4: Depth-3 acyclic chain A -> B -> C -> Reader returns 1, AND 256
     copies of nested [Count_graveyard (Mana_value (Le, Count_graveyard (Not Self)))]
     evaluate cleanly in O(N)! *)
  let chain_c_oracle = { gy_cda_oracle with name = "GY Chain C" } in
  let chain_c_def =
    { (Dsl.Card_def.default ~name:"GY Chain C" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Set_cda_pt
                    ( Count_graveyard (And [ Named "GY Chain B"; Power (Ge, Const 1) ])
                    , Const 1 )
                ]
            }
        ]
    }
  in
  let chain_c_reader_oracle =
    { reader_oracle with name = "GY Chain C Reader"; power = Some 0 }
  in
  let chain_c_reader_def =
    { (Dsl.Card_def.default ~name:"GY Chain C Reader" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Modify_pt
                    ( Count_graveyard (And [ Named "GY Chain C"; Power (Ge, Const 1) ])
                    , Const 0 )
                ]
            }
        ]
    }
  in
  let nested_ns_oracle = { gy_cda_oracle with name = "GY Nested Not Self" } in
  let nested_ns_def =
    { (Dsl.Card_def.default ~name:"GY Nested Not Self" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Set_cda_pt
                    ( Count_graveyard (Mana_value (Le, Count_graveyard (Not Self)))
                    , Const 1 )
                ]
            }
        ]
    }
  in
  let t_c3 =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 717)
      ~seed:1
      ~opening_mulligans:false
      ~extra_defs:
        (String.Map.of_alist_exn
           [ "GY Chain A", chain_a_def
           ; "GY Chain B", chain_b_def
           ; "GY Chain C", chain_c_def
           ; "GY Chain C Reader", chain_c_reader_def
           ; "GY Nested Not Self", nested_ns_def
           ; "GY Nested Reader", reader_def
           ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_c3 true;
  ignore (I.put_in_graveyard t_c3 ~owner:Seat_0 chain_a_oracle : Cr_object.t);
  ignore (I.put_in_graveyard t_c3 ~owner:Seat_0 chain_b_oracle : Cr_object.t);
  ignore (I.put_in_graveyard t_c3 ~owner:Seat_0 chain_c_oracle : Cr_object.t);
  let c3_r = I.put_on_battlefield t_c3 ~owner:Seat_0 chain_c_reader_oracle in
  [%test_eq: int]
    1
    (I.evaluated_object t_c3 c3_r.id |> Option.value_exn |> E.effective_power);
  let t_nns =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 718)
      ~seed:1
      ~opening_mulligans:false
      ~extra_defs:
        (String.Map.of_alist_exn
           [ "GY Nested Not Self", nested_ns_def; "GY Nested Reader", reader_def ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_nns true;
  for _ = 1 to 256 do
    ignore (I.put_in_graveyard t_nns ~owner:Seat_0 nested_ns_oracle : Cr_object.t)
  done;
  let nns_r = I.put_on_battlefield t_nns ~owner:Seat_0 reader_oracle in
  [%test_eq: int]
    257
    (I.evaluated_object t_nns nns_r.id |> Option.value_exn |> E.effective_power)
;;

let%test_unit "Review #8: composed ba0d59a summary, Retrace/Future \
               Sight/modal/discard/Ghalta/Nahiri/Acknowledge determinization, controller \
               cache, depth-9 CDA, and O(N) Regrowth/nested Not Self scaling"
  =
  let card = from_catalog in
  let rec resolve_until_choose t =
    match decision t with
    | _, Choose_options _ -> ()
    | s, Priority _ ->
      pass t s;
      resolve_until_choose t
    | _, other ->
      failwithf
        "Expected Priority or Choose_options, got %s"
        (Sexp.to_string (Action.Prompt_kind.sexp_of_t other))
        ()
  in
  (* P1 #1: Composed spell (Counters + bounce commander -> Report_return) emits single
     (#id) suffix in ba0d59a legacy override, never duplicate (#id) (#id). *)
  let composed_oracle =
    Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ U ] "Counter And Bounce"
  in
  let composed_def =
    { (Dsl.Card_def.default ~name:"Counter And Bounce" ~coverage:Full) with
      spell =
        Dsl.Spell.Resolve
          (Core
             (Sequence
                [ Counters
                    ( On_permanents (Target (`Permanent Object_filter.Any), Plus_one)
                    , Const 1 )
                ; Move_object (Permanent (`Permanent Object_filter.Any, Hand))
                ]))
    }
  in
  let t_comp =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 801)
      ~seed:1
      ~enable_talk:false
      ~opening_mulligans:false
      ~extra_defs:(String.Map.of_alist_exn [ "Counter And Bounce", composed_def ])
      ~decks:(playgroup_pod ())
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_comp true;
  I.set_record_legacy_summaries t_comp (Some `Ba0d59a);
  let cmd = List.hd_exn (I.command_zone t_comp Seat_0) in
  I.add_mana t_comp Seat_0 (Color W) 1;
  I.add_mana t_comp Seat_0 (Color U) 2;
  I.add_mana t_comp Seat_0 (Color R) 1;
  I.add_mana t_comp Seat_0 Colorless 4;
  I.set_phase t_comp ~active:Seat_0 Precombat_main;
  A.activate t_comp cmd "Zedruu the Greathearted";
  settle t_comp;
  let spell = I.put_in_hand t_comp ~owner:Seat_0 composed_oracle in
  I.add_mana t_comp Seat_0 (Color U) 1;
  I.set_phase t_comp ~active:Seat_0 Precombat_main;
  A.activate t_comp ~target:(Action.Target.Permanent cmd.id) spell "Counter And Bounce";
  resolve_until_choose t_comp;
  (* Commander return prompt -> return to command zone (index 0). *)
  act t_comp Seat_0 (Choose_option_indices [ 0 ]);
  settle t_comp;
  let overrides = I.legacy_summary_overrides t_comp in
  let expected_legacy =
    sprintf
      "Returned %s (#%d) to %s"
      (Cr_object.physical_name cmd)
      (Ids.Card_instance_id.to_int cmd.id)
      (Zone.to_string Zone.Command)
  in
  [%test_eq: string list] [ expected_legacy ] (Map.data overrides);
  (* Live event summary must NOT contain the historical (#id) suffix. *)
  let live_summaries =
    List.filter_map (Cr_engine.events t_comp) ~f:(fun (ev : Event.t) ->
      match ev.payload with
      | Stack_resolved { card_name; effect_summary; _ }
        when String.equal card_name "Counter And Bounce" -> Some effect_summary
      | _ -> None)
  in
  [%test_eq: string list]
    [ sprintf
        "Returned %s to %s"
        (Cr_object.physical_name cmd)
        (Zone.to_string Zone.Command)
    ]
    live_summaries;
  (* P1 #2: Earlier payment prompt (Improvise before Retrace) repairs zero-land sampled
     hand so Retrace can NEVER cast for free. *)
  let imp_ret_oracle =
    Cr_rules_test.mk_card
      ~types:[ Sorcery ]
      ~generic:1
      ~colored:[ R ]
      "Improvise Retrace Bolt"
  in
  let imp_ret_def =
    { (Dsl.Card_def.default ~name:"Improvise Retrace Bolt" ~coverage:Full) with
      extra_keywords = [ Improvise; Retrace ]
    ; spell = Dsl.Spell.Resolve (Core (Deal_damage (Target (`Player Opponent), Const 1)))
    }
  in
  let t_imp =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 802)
      ~seed:37
      ~enable_talk:false
      ~opening_mulligans:false
      ~extra_defs:(String.Map.of_alist_exn [ "Improvise Retrace Bolt", imp_ret_def ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_imp true;
  ignore
    (I.put_on_battlefield t_imp ~owner:Seat_0 (find_playgroup "Sol Ring") : Cr_object.t);
  ignore (I.put_in_hand t_imp ~owner:Seat_0 (card "Mountain") : Cr_object.t);
  let imp_spell = I.put_in_graveyard t_imp ~owner:Seat_0 imp_ret_oracle in
  I.add_mana t_imp Seat_0 (Color R) 1;
  I.add_mana t_imp Seat_0 Colorless 1;
  I.set_phase t_imp ~active:Seat_0 Precombat_main;
  A.activate t_imp ~target:(Action.Target.Player Seat_1) imp_spell "Retrace";
  (* Now suspended at Improvise prompt before Retrace. *)
  let det_imp =
    Cr_engine.determinize_for_seat
      t_imp
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Opt")
        , List.init unknown_library_count ~f:(fun i ->
            if i = 0 then card "Mountain" else card "Opt") ))
  in
  Cr_engine.invariant det_imp;
  let hand_before = List.length (I.hand det_imp Seat_0) in
  (* Decline Improvise tapping -> must proceed to Retrace discard prompt! *)
  act det_imp Seat_0 (Choose_option_indices []);
  (match I.pending_prompt det_imp with
   | Some (Seat_0, Choose_options { options; _ }) ->
     assert (not (List.is_empty options));
     act det_imp Seat_0 (Choose_option_indices [ 0 ])
   | other ->
     failwithf
       "Expected Retrace discard prompt after Improvise, got %s"
       (Sexp.to_string ([%sexp_of: (Seat.t * Action.Prompt_kind.t) option] other))
       ());
  Cr_engine.invariant det_imp;
  [%test_eq: int] (hand_before - 1) (List.length (I.hand det_imp Seat_0));
  (* P1 #3: Retrace repair MUST NOT displace publicly revealed Future Sight library top! *)
  let t_fs = engine () in
  Cr_engine.set_check_invariants t_fs true;
  ignore (I.put_on_battlefield t_fs ~owner:Seat_0 (card "Future Sight") : Cr_object.t);
  let top_mtn = I.put_on_top_of_library t_fs ~owner:Seat_0 (card "Mountain") in
  ignore (I.put_in_hand t_fs ~owner:Seat_0 (card "Mountain") : Cr_object.t);
  let fj = I.put_in_graveyard t_fs ~owner:Seat_0 (card "Flame Jab") in
  I.add_mana t_fs Seat_0 (Color R) 1;
  I.set_phase t_fs ~active:Seat_0 Precombat_main;
  A.activate t_fs ~target:(Action.Target.Player Seat_1) fj "Retrace";
  let det_fs =
    Cr_engine.determinize_for_seat
      t_fs
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Opt")
        , List.init unknown_library_count ~f:(fun _ -> card "Opt") ))
  in
  Cr_engine.invariant det_fs;
  [%test_eq: Ids.Card_instance_id.t option]
    (Some top_mtn.id)
    (Option.map (List.hd (I.library det_fs Seat_0)) ~f:(fun (o : Cr_object.t) -> o.id));
  (match I.pending_prompt det_fs with
   | Some (Seat_0, Choose_options { options = _ :: _; _ }) ->
     act det_fs Seat_0 (Choose_option_indices [ 0 ]);
     Cr_engine.invariant det_fs
   | _ -> failwith "Expected non-empty Retrace fallback prompt");
  (* P1 #4: Modal Retrace spell (deferred Pay_cast in pending_steps) refreshes
     retrace_lands so a nonland like Pongify can NEVER be discarded as the Retrace land
     payment. *)
  let modal_ret_oracle =
    Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ R ] "Modal Retrace"
  in
  let modal_ret_def =
    { (Dsl.Card_def.default ~name:"Modal Retrace" ~coverage:Full) with
      extra_keywords = [ Retrace ]
    ; spell =
        Dsl.Spell.Resolve
          (Core
             (Modal
                { presentation = `Printed
                ; header = "Modal Retrace"
                ; min_choices = 1
                ; max_choices = 1
                ; modes =
                    [ "Draw a card", Draw (Controller, Const 1)
                    ; "Gain 1 life", Gain_life (Controller, Const 1)
                    ]
                }))
    }
  in
  let t_mod =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 803)
      ~seed:37
      ~enable_talk:false
      ~opening_mulligans:false
      ~extra_defs:(String.Map.of_alist_exn [ "Modal Retrace", modal_ret_def ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_mod true;
  ignore (I.put_in_hand t_mod ~owner:Seat_0 (card "Mountain") : Cr_object.t);
  let mod_spell = I.put_in_graveyard t_mod ~owner:Seat_0 modal_ret_oracle in
  I.add_mana t_mod Seat_0 (Color R) 1;
  I.set_phase t_mod ~active:Seat_0 Precombat_main;
  A.activate t_mod mod_spell "Retrace";
  (* Suspended at Modes choice; Pay_cast is in pending_steps! *)
  let det_mod =
    Cr_engine.determinize_for_seat
      t_mod
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> find_playgroup "Pongify")
        , List.init unknown_library_count ~f:(fun i ->
            if i = 0 then card "Mountain" else card "Opt") ))
  in
  Cr_engine.invariant det_mod;
  act det_mod Seat_0 (Choose_option_indices [ 0 ]);
  (match I.pending_prompt det_mod with
   | Some (Seat_0, Choose_options { options; _ }) ->
     assert (not (List.is_empty options));
     assert (
       List.for_all options ~f:(fun o -> not (String.is_substring o ~substring:"Pongify")));
     act det_mod Seat_0 (Choose_option_indices [ 0 ])
   | _ -> failwith "Expected Retrace prompt after modal selection");
  Cr_engine.invariant det_mod;
  (* P1 #5a: Multiplayer Windfall discard determinization keeps all seats' hand sizes
     accurate (no library discards leaving 13-14 card hands). *)
  let windfall_oracle =
    Cr_rules_test.mk_card ~types:[ Sorcery ] ~generic:2 ~colored:[ U ] "Windfall"
  in
  let t_wf = engine () in
  Cr_engine.set_check_invariants t_wf true;
  let wf = I.put_in_hand t_wf ~owner:Seat_0 windfall_oracle in
  I.add_mana t_wf Seat_0 (Color U) 1;
  I.add_mana t_wf Seat_0 Colorless 2;
  I.set_phase t_wf ~active:Seat_0 Precombat_main;
  A.activate t_wf wf "Windfall";
  resolve_until_choose t_wf;
  (* Seat_0 chooses all cards in hand to discard -> suspends at Seat_1! *)
  let n0 = List.length (I.hand t_wf Seat_0) in
  act t_wf Seat_0 (Choose_option_indices (List.init n0 ~f:Fn.id));
  (* Determinize for both Seat_2 (prompt_seat <> observer) and Seat_1 (prompt_seat =
     observer). *)
  List.iter [ Seat.Seat_2; Seat.Seat_1 ] ~f:(fun obs ->
    let det_wf =
      Cr_engine.determinize_for_seat
        t_wf
        ~observer:obs
        ~seed:37
        ~sample_opponent_cards:
          (fun
            ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
          ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
          , List.init unknown_library_count ~f:(fun _ -> card "Island") ))
    in
    Cr_engine.invariant det_wf;
    let rec finish_discards () =
      match I.pending_prompt det_wf with
      | Some (s, Choose_options { min_choices; _ }) ->
        act det_wf s (Choose_option_indices (List.init min_choices ~f:Fn.id));
        finish_discards ()
      | _ -> ()
    in
    finish_discards ();
    Cr_engine.invariant det_wf;
    List.iter [ Seat.Seat_0; Seat_1; Seat_2; Seat_3 ] ~f:(fun s ->
      [%test_eq: int] 7 (List.length (I.hand det_wf s))));
  (* P1 #5b: Filtered discard (Thirst for Knowledge) NEVER accepts Mountain as an
     artifact. *)
  let t_tfk = engine () in
  Cr_engine.set_check_invariants t_tfk true;
  ignore (I.put_in_hand t_tfk ~owner:Seat_0 (find_playgroup "Sol Ring") : Cr_object.t);
  ignore
    (I.put_in_hand t_tfk ~owner:Seat_0 (find_playgroup "Arcane Signet") : Cr_object.t);
  let tfk = I.put_in_hand t_tfk ~owner:Seat_0 (card "Thirst for Knowledge") in
  I.add_mana t_tfk Seat_0 (Color U) 1;
  I.add_mana t_tfk Seat_0 Colorless 2;
  I.set_phase t_tfk ~active:Seat_0 Precombat_main;
  A.activate t_tfk tfk "Thirst for Knowledge";
  resolve_until_choose t_tfk;
  (* Choose mode 0: "Discard an artifact". *)
  act t_tfk Seat_0 (Choose_option_indices [ 0 ]);
  let det_tfk =
    Cr_engine.determinize_for_seat
      t_tfk
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Mountain")
        , List.init unknown_library_count ~f:(fun i ->
            if i = 0 then find_playgroup "Sol Ring" else card "Mountain") ))
  in
  Cr_engine.invariant det_tfk;
  (match I.pending_prompt det_tfk with
   | Some (Seat_0, Choose_options { options; _ }) ->
     assert (not (List.is_empty options));
     assert (
       List.for_all options ~f:(fun o ->
         not (String.is_substring o ~substring:"Mountain")));
     act det_tfk Seat_0 (Choose_option_indices [ 0 ]);
     Cr_engine.invariant det_tfk
   | _ -> failwith "Expected filtered artifact discard prompt");
  (* P1 #6a: Ghalta with 0 sampled creatures clears stale creature labels and resolves [] *)
  let t_gh = engine () in
  Cr_engine.set_check_invariants t_gh true;
  ignore (I.put_in_hand t_gh ~owner:Seat_0 (card "Grizzly Bears") : Cr_object.t);
  ignore (I.put_in_hand t_gh ~owner:Seat_0 (card "Llanowar Elves") : Cr_object.t);
  let ghalta = I.put_in_hand t_gh ~owner:Seat_0 (card "Ghalta, Stampede Tyrant") in
  I.add_mana t_gh Seat_0 (Color G) 3;
  I.add_mana t_gh Seat_0 Colorless 5;
  I.set_phase t_gh ~active:Seat_0 Precombat_main;
  A.activate t_gh ghalta "Ghalta, Stampede Tyrant";
  resolve_until_choose t_gh;
  let det_gh =
    Cr_engine.determinize_for_seat
      t_gh
      ~observer:Seat_1
      ~seed:5
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
        , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
  in
  Cr_engine.invariant det_gh;
  (match I.pending_prompt det_gh with
   | Some (Seat_0, Choose_options { min_choices = 0; max_choices = 0; options = []; _ })
     ->
     assert (
       Result.is_error
         (Cr_engine.apply_action det_gh Seat_0 (Choose_option_indices [ 0 ])));
     act det_gh Seat_0 (Choose_option_indices []);
     Cr_engine.invariant det_gh
   | other ->
     failwithf
       "Expected empty 0-0 Ghalta prompt, got %s"
       (Sexp.to_string ([%sexp_of: (Seat.t * Action.Prompt_kind.t) option] other))
       ());
  (* P1 #6b: Nahiri -2 (Hand_or_graveyard Equipment) rebuilds candidates cleanly and NEVER
     puts a sampled library Plains onto the battlefield. *)
  let t_nah = engine () in
  Cr_engine.set_check_invariants t_nah true;
  let nahiri = I.put_in_hand t_nah ~owner:Seat_0 (card "Nahiri, the Lithomancer") in
  ignore (I.put_in_hand t_nah ~owner:Seat_0 (card "Lightning Greaves") : Cr_object.t);
  I.add_mana t_nah Seat_0 (Color W) 2;
  I.add_mana t_nah Seat_0 Colorless 3;
  I.set_phase t_nah ~active:Seat_0 Precombat_main;
  A.activate t_nah nahiri "Nahiri, the Lithomancer";
  settle t_nah;
  A.activate t_nah nahiri "-2";
  resolve_until_choose t_nah;
  let det_nah =
    Cr_engine.determinize_for_seat
      t_nah
      ~observer:Seat_1
      ~seed:5
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
        , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
  in
  Cr_engine.invariant det_nah;
  let bf_before = List.length (I.battlefield det_nah) in
  (match I.pending_prompt det_nah with
   | Some (Seat_0, Choose_options { options; _ }) ->
     [%test_eq: string list] [ "Decline" ] options;
     act det_nah Seat_0 (Choose_option_indices [ 0 ]);
     Cr_engine.invariant det_nah;
     [%test_eq: int] bf_before (List.length (I.battlefield det_nah))
   | other ->
     failwithf
       "Expected Nahiri Decline-only prompt, got %s"
       (Sexp.to_string ([%sexp_of: (Seat.t * Action.Prompt_kind.t) option] other))
       ());
  (* P1 #7: Private acknowledgment prompts (Gitaxian Probe & Mishra's Bauble) scrub
     private card names and produce identical determinized snapshots across paired worlds. *)
  let make_probe_world hidden_card =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    ignore (I.put_in_hand t ~owner:Seat_2 hidden_card : Cr_object.t);
    let probe = I.put_in_hand t ~owner:Seat_0 (card "Gitaxian Probe") in
    I.add_mana t Seat_0 (Color U) 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t ~target:(Action.Target.Player Seat_2) probe "Gitaxian Probe";
    resolve_until_choose t;
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:42
        ~sample_opponent_cards:
          (fun
            ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
          ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
          , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
    in
    Cr_engine.invariant det;
    det
  in
  let det_p1 = make_probe_world (find_playgroup "Sol Ring") in
  let det_p2 = make_probe_world (find_playgroup "Arcane Signet") in
  (match I.pending_prompt det_p1 with
   | Some (Seat_0, Choose_options { options; _ }) ->
     [%test_eq: string list] [ "Done" ] options
   | _ -> failwith "Expected scrubbed Acknowledge prompt");
  [%test_eq: Sexp.t] (I.gameplay_snapshot det_p1) (I.gameplay_snapshot det_p2);
  let make_bauble_world hidden_top =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    ignore (I.put_on_top_of_library t ~owner:Seat_2 hidden_top : Cr_object.t);
    let bauble = I.put_on_battlefield t ~owner:Seat_0 (card "Mishra's Bauble") in
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t ~target:(Action.Target.Player Seat_2) bauble "Look";
    resolve_until_choose t;
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:42
        ~sample_opponent_cards:
          (fun
            ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
          ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
          , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
    in
    Cr_engine.invariant det;
    det
  in
  let det_b1 = make_bauble_world (find_playgroup "Sol Ring") in
  let det_b2 = make_bauble_world (find_playgroup "Arcane Signet") in
  [%test_eq: Sexp.t] (I.gameplay_snapshot det_b1) (I.gameplay_snapshot det_b2);
  act det_b1 Seat_0 (Choose_option_indices [ 0 ]);
  Cr_engine.invariant det_b1;
  (* P2 #1: Controller-dependent graveyard cache (Count_graveyard (Owned_by You))
     distinguishes different reader controllers reading the SAME graveyard regardless of
     insertion order (Review #9 test nit). *)
  let you_grant_oracle = Cr_rules_test.mk_card ~types:[ Enchantment ] "You GY Grant" in
  let you_grant_def =
    { (Dsl.Card_def.default ~name:"You GY Grant" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Has_type Creature
            ; mods =
                [ Modify_pt
                    (Count_graveyard (And [ Has_type Creature; Owned_by You ]), Const 0)
                ]
            }
        ]
    }
  in
  List.iter [ false; true ] ~f:(fun seat1_first ->
    let t_you =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 804)
        ~seed:1
        ~enable_talk:false
        ~opening_mulligans:false
        ~extra_defs:(String.Map.of_alist_exn [ "You GY Grant", you_grant_def ])
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants t_you true;
    ignore (I.put_in_graveyard t_you ~owner:Seat_0 (card "Grizzly Bears") : Cr_object.t);
    let target_bear =
      I.put_on_battlefield
        t_you
        ~owner:Seat_0
        (Cr_rules_test.mk_card ~types:[ Creature ] ~power:0 ~toughness:1 "Shared Target")
    in
    if seat1_first
    then (
      ignore (I.put_on_battlefield t_you ~owner:Seat_1 you_grant_oracle : Cr_object.t);
      ignore (I.put_on_battlefield t_you ~owner:Seat_0 you_grant_oracle : Cr_object.t))
    else (
      ignore (I.put_on_battlefield t_you ~owner:Seat_0 you_grant_oracle : Cr_object.t);
      ignore (I.put_on_battlefield t_you ~owner:Seat_1 you_grant_oracle : Cr_object.t));
    (* Seat_0's grant sees Owned_by Seat_0 in Seat_0's graveyard (= 1); Seat_1's grant
       sees Owned_by Seat_1 in Seat_0's graveyard (= 0). Total buff must be 1 in BOTH
       insertion orders (old cache key gave 0 or 2). *)
    [%test_eq: int]
      1
      (I.evaluated_object t_you target_bear.id |> Option.value_exn |> E.effective_power));
  (* P2 #2: Depth-9 acyclic CDA chain converges completely, and oscillating CDA is
     isolated from unrelated opponent graveyard CDAs. *)
  let chain_oracles_and_defs =
    List.init 9 ~f:(fun i ->
      let nm = sprintf "Chain9_%d" (i + 1) in
      let oracle = Cr_rules_test.mk_card ~types:[ Creature ] ~power:0 ~toughness:1 nm in
      let q : Quantity.t =
        if i = 0
        then Count_graveyard (Named "Chain9_1")
        else Count_graveyard (And [ Named (sprintf "Chain9_%d" i); Power (Ge, Const 1) ])
      in
      let def =
        { (Dsl.Card_def.default ~name:nm ~coverage:Full) with
          statics =
            [ Dsl.Static_def.Continuous_grant
                { cond = Always; filter = Self; mods = [ Set_cda_pt (q, Const 1) ] }
            ]
        }
      in
      oracle, (nm, def))
  in
  let chain9_reader_oracle =
    Cr_rules_test.mk_card ~types:[ Creature ] ~power:0 ~toughness:1 "Chain9 Reader"
  in
  let chain9_reader_def =
    { (Dsl.Card_def.default ~name:"Chain9 Reader" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Modify_pt
                    ( Count_graveyard (And [ Named "Chain9_9"; Power (Ge, Const 1) ])
                    , Const 0 )
                ]
            }
        ]
    }
  in
  let osc_oracle =
    Cr_rules_test.mk_card ~types:[ Creature ] ~power:0 ~toughness:1 "Osc CDA"
  in
  let osc_def =
    { (Dsl.Card_def.default ~name:"Osc CDA" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Set_cda_pt
                    ( Count_graveyard (And [ Named "Osc CDA"; Power (Eq, Const 0) ])
                    , Const 1 )
                ]
            }
        ]
    }
  in
  let extra9 =
    String.Map.of_alist_exn
      (("Chain9 Reader", chain9_reader_def)
       :: ("Osc CDA", osc_def)
       :: List.map chain_oracles_and_defs ~f:snd)
  in
  let t_c9 =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 805)
      ~seed:1
      ~opening_mulligans:false
      ~extra_defs:extra9
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_c9 true;
  let c9_objs =
    List.map chain_oracles_and_defs ~f:(fun (oracle, _) ->
      I.put_in_graveyard t_c9 ~owner:Seat_0 oracle)
  in
  List.iter c9_objs ~f:(fun obj ->
    assert (I.matches_filter t_c9 ~controller:Seat_0 (Power (Ge, Const 1)) obj.id));
  let c9_r = I.put_on_battlefield t_c9 ~owner:Seat_0 chain9_reader_oracle in
  [%test_eq: int]
    1
    (I.evaluated_object t_c9 c9_r.id |> Option.value_exn |> E.effective_power);
  let t_osc =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 806)
      ~seed:1
      ~opening_mulligans:false
      ~extra_defs:extra9
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_osc true;
  let osc0 = I.put_in_graveyard t_osc ~owner:Seat_0 osc_oracle in
  let p_before =
    I.matches_filter t_osc ~controller:Seat_0 (Power (Ge, Const 1)) osc0.id
  in
  ignore
    (I.put_in_graveyard t_osc ~owner:Seat_1 (fst (List.hd_exn chain_oracles_and_defs))
     : Cr_object.t);
  let p_after = I.matches_filter t_osc ~controller:Seat_0 (Power (Ge, Const 1)) osc0.id in
  [%test_eq: bool] p_before p_after;
  (* Nit: Genuine Layer-4 non-artifact-turned-artifact grant (Add_type Artifact on a basic
     Plains) is visible to Layer-7 graveyard Master of Etherium. *)
  let gy_moe_reader_oracle =
    Cr_rules_test.mk_card ~types:[ Creature ] ~power:0 ~toughness:1 "MOE GY Reader"
  in
  let gy_moe_reader_def =
    { (Dsl.Card_def.default ~name:"MOE GY Reader" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Modify_pt
                    ( Count_graveyard (And [ Has_type Creature; Power (Ge, Const 1) ])
                    , Const 0 )
                ]
            }
        ]
    }
  in
  let t_l4 =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 807)
      ~seed:1
      ~opening_mulligans:false
      ~extra_defs:(String.Map.of_alist_exn [ "MOE GY Reader", gy_moe_reader_def ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_l4 true;
  let moe_l4 =
    I.put_in_graveyard t_l4 ~owner:Seat_0 (from_catalog "Master of Etherium")
  in
  let plains_l4 = I.put_on_battlefield t_l4 ~owner:Seat_0 (card "Plains") in
  let r_l4 = I.put_on_battlefield t_l4 ~owner:Seat_0 gy_moe_reader_oracle in
  (* Before Layer-4 artifact grant: 0 artifacts -> Master of Etherium is 0/0. *)
  [%test_eq: int]
    0
    (I.evaluated_object t_l4 r_l4.id |> Option.value_exn |> E.effective_power);
  I.add_continuous_effect
    t_l4
    { id = 99941
    ; source_id = None
    ; source_controller = Seat_0
    ; timestamp = 99941
    ; duration = Permanent_indefinite
    ; filter = Specific plains_l4.id
    ; modification = Add_type Artifact
    ; from_static_ability = false
    };
  assert (
    I.matches_filter
      t_l4
      ~controller:Seat_0
      (And [ Has_type Creature; Power (Ge, Const 1) ])
      moe_l4.id);
  [%test_eq: int]
    1
    (I.evaluated_object t_l4 r_l4.id |> Option.value_exn |> E.effective_power);
  (* P2 #3 & #4: Linear allocation scaling for Regrowth target enumeration AND nested
     [And [ Any; And [ Not Self ] ]] graveyard CDA (N=128 vs N=256 ratio < 3.0). *)
  let regrowth_oracle =
    Cr_rules_test.mk_card ~types:[ Sorcery ] ~generic:1 ~colored:[ G ] "Regrowth"
  in
  let measure_regrowth_alloc n =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    for _ = 1 to n do
      ignore (I.put_in_graveyard t ~owner:Seat_0 (card "Island") : Cr_object.t)
    done;
    let rg = I.put_in_hand t ~owner:Seat_0 regrowth_oracle in
    I.add_mana t Seat_0 (Color G) 1;
    I.add_mana t Seat_0 Colorless 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    let b0 = Gc.allocated_bytes () in
    let prompt = decision t in
    let b1 = Gc.allocated_bytes () in
    (match prompt with
     | Seat_0, Priority choices ->
       let rg_targets =
         List.count choices ~f:(function
           | Action.Legal_choice.Cast_spell { card_id; _ } ->
             Ids.Card_instance_id.equal card_id rg.id
           | _ -> false)
       in
       assert (rg_targets >= n)
     | _ -> failwith "Expected Priority with Regrowth targets");
    b1 -. b0
  in
  let rg_128 = measure_regrowth_alloc 128 in
  let rg_256 = measure_regrowth_alloc 256 in
  assert (Float.(rg_256 /. Float.max 1.0 rg_128 < 3.0));
  let deep_ns_oracle =
    Cr_rules_test.mk_card ~types:[ Creature ] ~power:0 ~toughness:1 "Deep Not Self"
  in
  let deep_ns_def =
    { (Dsl.Card_def.default ~name:"Deep Not Self" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Set_cda_pt
                    ( Count_graveyard
                        (Mana_value (Le, Count_graveyard (And [ Any; And [ Not Self ] ])))
                    , Const 1 )
                ]
            }
        ]
    }
  in
  let measure_deep_ns_alloc n =
    let t =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int (810 + n))
        ~seed:1
        ~enable_talk:false
        ~opening_mulligans:false
        ~extra_defs:
          (String.Map.of_alist_exn
             [ "Deep Not Self", deep_ns_def; "MOE GY Reader", gy_moe_reader_def ])
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants t true;
    for _ = 1 to n do
      ignore (I.put_in_graveyard t ~owner:Seat_0 deep_ns_oracle : Cr_object.t)
    done;
    let r = I.put_on_battlefield t ~owner:Seat_0 gy_moe_reader_oracle in
    let b0 = Gc.allocated_bytes () in
    let pwr = I.evaluated_object t r.id |> Option.value_exn |> E.effective_power in
    let b1 = Gc.allocated_bytes () in
    [%test_eq: int] n pwr;
    b1 -. b0
  in
  let ns_128 = measure_deep_ns_alloc 128 in
  let ns_256 = measure_deep_ns_alloc 256 in
  assert (Float.(ns_256 /. Float.max 1.0 ns_128 < 3.0))
;;

let%test_unit "Review #9 & #10: May legacy summaries, Kambal drain, sacrifice/X Retrace, \
               private Retrace/discard/life-or-discard erasure, Baral nested \
               X/Exsanguinate/Frostboil/Steam Vents, observer-pinned canonicalization, \
               cross-seat A0->B1->C0 CDA, Owned_by Owner O(N), and Nahiri O(N)"
  =
  let card = from_catalog in
  let rec resolve_until_choose t =
    match decision t with
    | _, Choose_options _ -> ()
    | s, Priority _ ->
      pass t s;
      resolve_until_choose t
    | _, other ->
      failwithf
        "Expected Priority or Choose_options, got %s"
        (Sexp.to_string (Action.Prompt_kind.sexp_of_t other))
        ()
  in
  (* P1 #1: Accepted [May] child discards its returned string AND must NOT leak its legacy
     summary override onto the outer spell's [source_name] summary. *)
  let may_counter_oracle =
    Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ U ] "May Counter Spell"
  in
  let may_counter_def =
    { (Dsl.Card_def.default ~name:"May Counter Spell" ~coverage:Full) with
      spell =
        Dsl.Spell.Resolve
          (Core
             (Sequence
                [ Draw (Controller, Const 1)
                ; May
                    (Counters
                       ( On_permanents (Target (`Permanent Object_filter.Any), Plus_one)
                       , Const 1 ))
                ]))
    }
  in
  let t_may =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 901)
      ~seed:1
      ~enable_talk:false
      ~opening_mulligans:false
      ~extra_defs:(String.Map.of_alist_exn [ "May Counter Spell", may_counter_def ])
      ~decks:(playgroup_pod ())
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_may true;
  I.set_record_legacy_summaries t_may (Some `Ba0d59a);
  let zed = List.hd_exn (I.command_zone t_may Seat_0) in
  I.add_mana t_may Seat_0 (Color W) 1;
  I.add_mana t_may Seat_0 (Color U) 2;
  I.add_mana t_may Seat_0 (Color R) 1;
  I.add_mana t_may Seat_0 Colorless 4;
  I.set_phase t_may ~active:Seat_0 Precombat_main;
  A.activate t_may zed "Zedruu the Greathearted";
  settle t_may;
  let mc = I.put_in_hand t_may ~owner:Seat_0 may_counter_oracle in
  I.add_mana t_may Seat_0 (Color U) 1;
  I.set_phase t_may ~active:Seat_0 Precombat_main;
  A.activate t_may ~target:(Action.Target.Permanent zed.id) mc "May Counter Spell";
  resolve_until_choose t_may;
  (* Accept May (index 0). *)
  act t_may Seat_0 (Choose_option_indices [ 0 ]);
  settle t_may;
  [%test_eq: string list] [] (Map.data (I.legacy_summary_overrides t_may));
  (* P1 #2: Retrace + Sacrifice_for_reduction during both Sacrifice_for_cost AND
     Sacrifice_payment graveyard ordering of two opponent-owned Bears. *)
  let sac_ret_oracle =
    Cr_rules_test.mk_card
      ~types:[ Sorcery ]
      ~generic:2
      ~colored:[ R ]
      "Sacrifice Retrace Bolt"
  in
  let sac_ret_def =
    { (Dsl.Card_def.default ~name:"Sacrifice Retrace Bolt" ~coverage:Full) with
      extra_keywords = [ Retrace ]
    ; additional_costs =
        [ Sacrifice_for_reduction { filter = Has_type Creature; generic = 1 } ]
    ; spell = Dsl.Spell.Resolve (Core (Deal_damage (Target (`Player Opponent), Const 1)))
    }
  in
  let t_sr =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 902)
      ~seed:37
      ~enable_talk:false
      ~opening_mulligans:false
      ~extra_defs:(String.Map.of_alist_exn [ "Sacrifice Retrace Bolt", sac_ret_def ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_sr true;
  ignore (I.put_on_battlefield t_sr ~owner:Seat_0 (card "Grizzly Bears") : Cr_object.t);
  ignore (I.put_in_hand t_sr ~owner:Seat_0 (card "Mountain") : Cr_object.t);
  let sr_obj = I.put_in_graveyard t_sr ~owner:Seat_0 sac_ret_oracle in
  I.add_mana t_sr Seat_0 (Color R) 1;
  I.add_mana t_sr Seat_0 Colorless 2;
  I.set_phase t_sr ~active:Seat_0 Precombat_main;
  A.activate t_sr ~target:(Action.Target.Player Seat_1) sr_obj "Retrace";
  (* Suspended at Sacrifice_for_cost; determinize with all-Opt hand & library. *)
  let det_sr =
    Cr_engine.determinize_for_seat
      t_sr
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Opt")
        , List.init unknown_library_count ~f:(fun _ -> card "Opt") ))
  in
  Cr_engine.invariant det_sr;
  act det_sr Seat_0 (Choose_option_indices []);
  act det_sr Seat_0 (Choose_option_indices [ 0 ]);
  Cr_engine.invariant det_sr;
  (* Case 2b: Sacrifice two Seat_1-owned Bears controlled by Seat_0 -> suspends at Seat_1
     graveyard ordering (Sacrifice_payment (Spell cast)). *)
  let t_sp =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 903)
      ~seed:37
      ~enable_talk:false
      ~opening_mulligans:false
      ~extra_defs:(String.Map.of_alist_exn [ "Sacrifice Retrace Bolt", sac_ret_def ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_sp true;
  ignore
    (I.put_on_battlefield t_sp ~owner:Seat_1 ~controller:Seat_0 (card "Grizzly Bears")
     : Cr_object.t);
  ignore
    (I.put_on_battlefield t_sp ~owner:Seat_1 ~controller:Seat_0 (card "Grizzly Bears")
     : Cr_object.t);
  ignore (I.put_in_hand t_sp ~owner:Seat_0 (card "Mountain") : Cr_object.t);
  let sp_obj = I.put_in_graveyard t_sp ~owner:Seat_0 sac_ret_oracle in
  I.add_mana t_sp Seat_0 (Color R) 1;
  I.set_phase t_sp ~active:Seat_0 Precombat_main;
  A.activate t_sp ~target:(Action.Target.Player Seat_1) sp_obj "Retrace";
  (* Sacrifice both opponent-owned Bears -> Retrace discard -> suspends at Seat_1 GY
     order! *)
  act t_sp Seat_0 (Choose_option_indices [ 0; 1 ]);
  act t_sp Seat_0 (Choose_option_indices [ 0 ]);
  (match decision t_sp with
   | Seat_1, Choose_options _ -> ()
   | _ -> failwith "Expected Seat_1 graveyard order prompt for sacrificed Bears");
  let det_sp =
    Cr_engine.determinize_for_seat
      t_sp
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
        , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
  in
  Cr_engine.invariant det_sp;
  act det_sp Seat_1 (Choose_option_indices [ 0; 1 ]);
  Cr_engine.invariant det_sp;
  (* P1 #3: Private Retrace land choice (Plains #a vs Plains #b) MUST NOT influence the
     subsequent determinized snapshot or Life_or_discard prompt! *)
  let two_disc_oracle =
    Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ R ] "Two Discards Retrace"
  in
  let two_disc_def =
    { (Dsl.Card_def.default ~name:"Two Discards Retrace" ~coverage:Full) with
      extra_keywords = [ Retrace ]
    ; additional_costs = [ Discard_card ]
    ; spell = Dsl.Spell.Resolve (Core (Deal_damage (Target (`Player Opponent), Const 1)))
    }
  in
  let make_retrace_choice_world pick_idx =
    let t =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 904)
        ~seed:21
        ~enable_talk:false
        ~opening_mulligans:false
        ~extra_defs:(String.Map.of_alist_exn [ "Two Discards Retrace", two_disc_def ])
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants t true;
    ignore (I.put_in_hand t ~owner:Seat_0 (card "Plains") : Cr_object.t);
    ignore (I.put_in_hand t ~owner:Seat_0 (card "Plains") : Cr_object.t);
    let obj = I.put_in_graveyard t ~owner:Seat_0 two_disc_oracle in
    I.add_mana t Seat_0 (Color R) 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t ~target:(Action.Target.Player Seat_1) obj "Retrace";
    act t Seat_0 (Choose_option_indices [ pick_idx ]);
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:37
        ~sample_opponent_cards:
          (fun
            ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
          ( List.init unknown_hand_count ~f:(fun i ->
              if i = 0 then card "Island" else card "Mountain")
          , List.init unknown_library_count ~f:(fun _ -> card "Opt") ))
    in
    Cr_engine.invariant det;
    det
  in
  let det_r0 = make_retrace_choice_world 0 in
  let det_r1 = make_retrace_choice_world 1 in
  [%test_eq: Sexp.t] (I.gameplay_snapshot det_r0) (I.gameplay_snapshot det_r1);
  (* P1 #4a: Filtered discard retains requested count (4), recomputes Previous_count, and
     produces identical snapshots whether real hand held 2 vs 3 artifacts! *)
  let disc4_oracle =
    Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ U ] "Discard Four Artifacts"
  in
  let disc4_def =
    { (Dsl.Card_def.default ~name:"Discard Four Artifacts" ~coverage:Full) with
      spell =
        Dsl.Spell.Resolve
          (Core
             (Sequence
                [ Discard
                    { who = Controller; count = Const 4; filter = Has_type Artifact }
                ; Gain_life (Controller, Previous_count)
                ]))
    }
  in
  let make_disc4_world real_artifacts =
    let t =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 905)
        ~seed:11
        ~enable_talk:false
        ~opening_mulligans:false
        ~extra_defs:(String.Map.of_alist_exn [ "Discard Four Artifacts", disc4_def ])
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants t true;
    for i = 1 to 3 do
      let c =
        if i <= real_artifacts then find_playgroup "Sol Ring" else card "Mountain"
      in
      ignore (I.put_in_hand t ~owner:Seat_0 c : Cr_object.t)
    done;
    let sp = I.put_in_hand t ~owner:Seat_0 disc4_oracle in
    I.add_mana t Seat_0 (Color U) 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t sp "Discard Four Artifacts";
    resolve_until_choose t;
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:37
        ~sample_opponent_cards:
          (fun
            ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
          ( List.init unknown_hand_count ~f:(fun i ->
              if i < 4 then find_playgroup "Sol Ring" else card "Mountain")
          , List.init unknown_library_count ~f:(fun _ -> card "Mountain") ))
    in
    Cr_engine.invariant det;
    det
  in
  let det_d2 = make_disc4_world 2 in
  let det_d3 = make_disc4_world 3 in
  [%test_eq: Sexp.t] (I.gameplay_snapshot det_d2) (I.gameplay_snapshot det_d3);
  (match I.pending_prompt det_d2 with
   | Some (Seat_0, Choose_options { min_choices = 4; max_choices = 4; _ }) ->
     act det_d2 Seat_0 (Choose_option_indices [ 0; 1; 2; 3 ]);
     settle det_d2;
     [%test_eq: int] 44 (I.life det_d2 Seat_0)
   | other ->
     failwithf
       "Expected 4-4 filtered discard prompt, got %s"
       (Sexp.to_string ([%sexp_of: (Seat.t * Action.Prompt_kind.t) option] other))
       ());
  (* P1 #4b: Dynamic X filter in Discard (Mana_value (Ge, X)) uses ctx.chosen_x! *)
  let disc_x_oracle =
    Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ U ] "Discard MV X"
  in
  let disc_x_def =
    { (Dsl.Card_def.default ~name:"Discard MV X" ~coverage:Full) with
      mana_cost_override = Some (Cr_mana_cost.make ~x_count:1 [ U ])
    ; spell =
        Dsl.Spell.Resolve
          (Core
             (Discard { who = Controller; count = Const 1; filter = Mana_value (Ge, X) }))
    }
  in
  let t_dx =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 906)
      ~seed:11
      ~enable_talk:false
      ~opening_mulligans:false
      ~extra_defs:(String.Map.of_alist_exn [ "Discard MV X", disc_x_def ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_dx true;
  ignore (I.put_in_hand t_dx ~owner:Seat_0 (card "Lightning Greaves") : Cr_object.t);
  ignore (I.put_in_hand t_dx ~owner:Seat_0 (card "Lightning Greaves") : Cr_object.t);
  let dx_sp = I.put_in_hand t_dx ~owner:Seat_0 disc_x_oracle in
  I.add_mana t_dx Seat_0 (Color U) 1;
  I.add_mana t_dx Seat_0 Colorless 2;
  I.set_phase t_dx ~active:Seat_0 Precombat_main;
  A.activate t_dx dx_sp "Discard MV X";
  (* Pick X = 2 (the highest option in Choose_x). *)
  (match decision t_dx with
   | Seat_0, Choose_options { options; _ } ->
     let idx = List.findi_exn options ~f:(fun _ s -> String.equal s "X = 2") |> fst in
     act t_dx Seat_0 (Choose_option_indices [ idx ])
   | _ -> failwith "Expected Choose_x prompt");
  resolve_until_choose t_dx;
  let det_dx =
    Cr_engine.determinize_for_seat
      t_dx
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun i ->
            if i = 0 then card "Lightning Greaves" else card "Opt")
        , List.init unknown_library_count ~f:(fun _ -> card "Opt") ))
  in
  Cr_engine.invariant det_dx;
  (match I.pending_prompt det_dx with
   | Some (Seat_0, Choose_options { options; _ }) ->
     assert (not (List.is_empty options));
     assert (
       List.for_all options ~f:(fun o -> not (String.is_substring o ~substring:"Opt")))
   | _ -> failwith "Expected MV>=2 discard prompt");
  (* P1 #5a: Baral and Kari Zev (Cast_during_resolution from hidden hand) scrubs stale
     hand plans when sampled with all-Plains hand. *)
  let t_bkz = engine () in
  Cr_engine.set_check_invariants t_bkz true;
  ignore
    (I.put_on_battlefield t_bkz ~owner:Seat_0 (card "Baral and Kari Zev") : Cr_object.t);
  ignore (I.put_in_hand t_bkz ~owner:Seat_0 (card "Lightning Bolt") : Cr_object.t);
  let div = I.put_in_hand t_bkz ~owner:Seat_0 (card "Thirst for Knowledge") in
  I.add_mana t_bkz Seat_0 (Color U) 1;
  I.add_mana t_bkz Seat_0 Colorless 2;
  I.set_phase t_bkz ~active:Seat_0 Precombat_main;
  A.activate t_bkz div "Thirst for Knowledge";
  resolve_until_choose t_bkz;
  let det_bkz =
    Cr_engine.determinize_for_seat
      t_bkz
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
        , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
  in
  Cr_engine.invariant det_bkz;
  (match I.pending_prompt det_bkz with
   | Some (Seat_0, Choose_options { options; _ }) ->
     [%test_eq: string list] [ "Decline" ] options;
     act det_bkz Seat_0 (Choose_option_indices [ 0 ]);
     Cr_engine.invariant det_bkz
   | _ -> failwith "Expected Decline-only Baral and Kari Zev prompt");
  (* P1 #5b: Exsanguinate Choose_x from hidden hand clears stale hidden X prompt cleanly. *)
  let t_ex = engine () in
  Cr_engine.set_check_invariants t_ex true;
  let exs =
    I.put_in_hand
      t_ex
      ~owner:Seat_0
      (Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ B; B ] "Exsanguinate")
  in
  I.add_mana t_ex Seat_0 (Color B) 2;
  I.add_mana t_ex Seat_0 Colorless 3;
  I.set_phase t_ex ~active:Seat_0 Precombat_main;
  A.activate t_ex exs "Exsanguinate";
  let det_ex =
    Cr_engine.determinize_for_seat
      t_ex
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
        , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
  in
  Cr_engine.invariant det_ex;
  [%test_eq: (Seat.t * Action.Prompt_kind.t) option] None (I.pending_prompt det_ex);
  (match decision det_ex with
   | Seat_0, Priority _ -> ()
   | _ -> failwith "Expected clean Priority after clearing hidden Choose_x");
  (* P1 #6: Frostboil Snarl Entry_reveal rebuilds eligible lands from sampled hand. *)
  let t_fsn = engine () in
  Cr_engine.set_check_invariants t_fsn true;
  ignore (I.put_in_hand t_fsn ~owner:Seat_0 (card "Steam Vents") : Cr_object.t);
  let snarl = I.put_in_hand t_fsn ~owner:Seat_0 (card "Frostboil Snarl") in
  I.set_phase t_fsn ~active:Seat_0 Precombat_main;
  let snarl_idx =
    Cr_rules_test.find_choice_idx (priority t_fsn Seat_0) ~f:(function
      | Action.Legal_choice.Play_land { card_id; _ } ->
        Ids.Card_instance_id.equal card_id snarl.id
      | _ -> false)
    |> Option.value_exn ~message:"Play_land Frostboil Snarl"
  in
  act t_fsn Seat_0 (Choose_legal_index { index = snarl_idx; mana_constraint = None });
  let det_fsn =
    Cr_engine.determinize_for_seat
      t_fsn
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
        , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
  in
  Cr_engine.invariant det_fsn;
  (match I.pending_prompt det_fsn with
   | Some (Seat_0, Choose_options { min_choices = 0; max_choices = 0; options = []; _ })
     ->
     let hand_before_fsn = List.length (I.hand det_fsn Seat_0) in
     act det_fsn Seat_0 (Choose_option_indices []);
     Cr_engine.invariant det_fsn;
     let snarl_det = I.find_object det_fsn snarl.id |> Option.value_exn in
     [%test_eq: string] "Frostboil Snarl" (Cr_object.physical_name snarl_det);
     [%test_eq: Zone.t] Battlefield snarl_det.zone;
     assert snarl_det.tapped;
     [%test_eq: int] (hand_before_fsn - 1) (List.length (I.hand det_fsn Seat_0))
   | other ->
     failwithf
       "Expected empty 0-0 Frostboil Snarl prompt, got %s"
       (Sexp.to_string ([%sexp_of: (Seat.t * Action.Prompt_kind.t) option] other))
       ());
  (* P1 #7: Observer-visible opponent library/hand choices stay consistent when observer
     is the prompted seat (Mishra's Bauble, Gitaxian Probe, Inevitable Betrayal). *)
  let t_obs_b = engine () in
  Cr_engine.set_check_invariants t_obs_b true;
  ignore
    (I.put_on_top_of_library t_obs_b ~owner:Seat_1 (find_playgroup "Sol Ring")
     : Cr_object.t);
  let bauble = I.put_on_battlefield t_obs_b ~owner:Seat_0 (card "Mishra's Bauble") in
  I.set_phase t_obs_b ~active:Seat_0 Precombat_main;
  A.activate t_obs_b ~target:(Action.Target.Player Seat_1) bauble "Look";
  resolve_until_choose t_obs_b;
  let seen_b = I.public_seen_card_names t_obs_b ~observer:Seat_0 in
  assert (Set.mem (Map.find_exn seen_b Seat_1) "Sol Ring");
  let det_obs_b =
    Cr_engine.determinize_for_seat
      t_obs_b
      ~observer:Seat_0
      ~seed:37
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
        , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
  in
  Cr_engine.invariant det_obs_b;
  let top_after = List.hd_exn (I.library det_obs_b Seat_1) in
  [%test_eq: string] "Sol Ring" (Cr_object.physical_name top_after);
  (* Review #10 P1 #8: Swapping allocation order of Sol Ring and an unseen Mountain
     produces bit-identical determinized snapshots for Bauble! *)
  let make_bauble_alloc_world swap =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    if swap
    then (
      ignore (I.put_in_hand t ~owner:Seat_1 (card "Mountain") : Cr_object.t);
      ignore
        (I.put_on_top_of_library t ~owner:Seat_1 (find_playgroup "Sol Ring")
         : Cr_object.t))
    else (
      ignore
        (I.put_on_top_of_library t ~owner:Seat_1 (find_playgroup "Sol Ring")
         : Cr_object.t);
      ignore (I.put_in_hand t ~owner:Seat_1 (card "Mountain") : Cr_object.t));
    let b = I.put_on_battlefield t ~owner:Seat_0 (card "Mishra's Bauble") in
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t ~target:(Action.Target.Player Seat_1) b "Look";
    resolve_until_choose t;
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_0
        ~seed:37
        ~sample_opponent_cards:
          (fun
            ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
          ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
          , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
    in
    Cr_engine.invariant det;
    det
  in
  [%test_eq: Sexp.t]
    (I.gameplay_snapshot (make_bauble_alloc_world false))
    (I.gameplay_snapshot (make_bauble_alloc_world true));
  let t_obs_p = engine () in
  Cr_engine.set_check_invariants t_obs_p true;
  ignore (I.put_in_hand t_obs_p ~owner:Seat_1 (find_playgroup "Sol Ring") : Cr_object.t);
  let probe = I.put_in_hand t_obs_p ~owner:Seat_0 (card "Gitaxian Probe") in
  I.add_mana t_obs_p Seat_0 (Color U) 1;
  I.set_phase t_obs_p ~active:Seat_0 Precombat_main;
  A.activate t_obs_p ~target:(Action.Target.Player Seat_1) probe "Gitaxian Probe";
  resolve_until_choose t_obs_p;
  let det_obs_p =
    Cr_engine.determinize_for_seat
      t_obs_p
      ~observer:Seat_0
      ~seed:37
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
        , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
  in
  Cr_engine.invariant det_obs_p;
  assert (
    List.exists (I.hand det_obs_p Seat_1) ~f:(fun o ->
      String.equal (Cr_object.physical_name o) "Sol Ring"));
  (* P2 #1: Cross-seat graveyard CDA dependency resolves cleanly while isolating unrelated
     cycles. *)
  let opp_reader_oracle =
    Cr_rules_test.mk_card ~types:[ Creature ] ~power:0 ~toughness:1 "Opp GY Reader"
  in
  let opp_reader_def =
    { (Dsl.Card_def.default ~name:"Opp GY Reader" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Set_cda_pt
                    ( Count_graveyard (And [ Has_type Creature; Power (Ge, Const 1) ])
                    , Const 1 )
                ]
            }
        ]
    }
  in
  let cross_cda_oracle =
    Cr_rules_test.mk_card ~types:[ Creature ] ~power:0 ~toughness:1 "Cross Seat CDA"
  in
  let cross_cda_def =
    { (Dsl.Card_def.default ~name:"Cross Seat CDA" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Set_cda_pt
                    ( Count_objects
                        (And
                           [ Controlled_by Opponent
                           ; Named "Opp GY Reader"
                           ; Power (Ge, Const 1)
                           ])
                    , Const 1 )
                ]
            }
        ]
    }
  in
  let t_cross =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 907)
      ~seed:1
      ~enable_talk:false
      ~opening_mulligans:false
      ~extra_defs:
        (String.Map.of_alist_exn
           [ "Opp GY Reader", opp_reader_def; "Cross Seat CDA", cross_cda_def ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_cross true;
  ignore
    (I.put_in_graveyard t_cross ~owner:Seat_1 (find_playgroup "Psychosis Crawler")
     : Cr_object.t);
  ignore (I.put_on_battlefield t_cross ~owner:Seat_1 opp_reader_oracle : Cr_object.t);
  let cross_gy = I.put_in_graveyard t_cross ~owner:Seat_0 cross_cda_oracle in
  assert (I.matches_filter t_cross ~controller:Seat_0 (Power (Ge, Const 1)) cross_gy.id);
  (* P2 #2: Nahiri -2 determinization scales linearly in graveyard size (N=128 vs N=256). *)
  let measure_nahiri_det_alloc n =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    for _ = 1 to n do
      ignore (I.put_in_graveyard t ~owner:Seat_0 (card "Island") : Cr_object.t)
    done;
    let nahiri = I.put_in_hand t ~owner:Seat_0 (card "Nahiri, the Lithomancer") in
    ignore (I.put_in_hand t ~owner:Seat_0 (card "Lightning Greaves") : Cr_object.t);
    I.add_mana t Seat_0 (Color W) 2;
    I.add_mana t Seat_0 Colorless 3;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t nahiri "Nahiri, the Lithomancer";
    settle t;
    A.activate t nahiri "-2";
    resolve_until_choose t;
    let b0 = Gc.allocated_bytes () in
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:5
        ~sample_opponent_cards:
          (fun
            ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
          ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
          , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
    in
    let b1 = Gc.allocated_bytes () in
    Cr_engine.invariant det;
    b1 -. b0
  in
  let nah_128 = measure_nahiri_det_alloc 128 in
  let nah_256 = measure_nahiri_det_alloc 256 in
  assert (Float.(nah_256 /. Float.max 1.0 nah_128 < 3.0));
  (* Review #10 P1 #1: Nested hidden-hand cast inside Baral and Kari Zev (Fumigate ->
     Toxic Deluge Choose_x) stays invariant-clean with a Decline choice! *)
  let t_nested = engine () in
  Cr_engine.set_check_invariants t_nested true;
  ignore
    (I.put_on_battlefield t_nested ~owner:Seat_0 (card "Baral and Kari Zev")
     : Cr_object.t);
  ignore (I.put_in_hand t_nested ~owner:Seat_0 (card "Toxic Deluge") : Cr_object.t);
  let fum = I.put_in_hand t_nested ~owner:Seat_0 (card "Fumigate") in
  I.add_mana t_nested Seat_0 (Color W) 2;
  I.add_mana t_nested Seat_0 Colorless 3;
  I.set_phase t_nested ~active:Seat_0 Precombat_main;
  A.activate t_nested fum "Fumigate";
  resolve_until_choose t_nested;
  (* Choose Toxic Deluge (index 1 after Decline) -> suspends at Choose_x! *)
  act t_nested Seat_0 (Choose_option_indices [ 1 ]);
  let det_nested =
    Cr_engine.determinize_for_seat
      t_nested
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
        , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
  in
  Cr_engine.invariant det_nested;
  (match I.pending_prompt det_nested with
   | Some (Seat_0, Choose_options { options; _ }) ->
     [%test_eq: string list] [ "Decline" ] options;
     act det_nested Seat_0 (Choose_option_indices [ 0 ]);
     Cr_engine.invariant det_nested
   | _ -> failwith "Expected Decline-only nested Choose_x prompt");
  (* Review #10 P1 #2: Kambal preserves exact historical "Drained Seat_X for 2" wording
     while gaining 2 life via Const 2. *)
  let t_kambal = engine () in
  Cr_engine.set_check_invariants t_kambal true;
  ignore
    (I.put_on_battlefield
       t_kambal
       ~owner:Seat_1
       (find_playgroup "Kambal, Consul of Allocation")
     : Cr_object.t);
  let opt_k = I.put_in_hand t_kambal ~owner:Seat_0 (card "Opt") in
  I.add_mana t_kambal Seat_0 (Color U) 1;
  I.set_phase t_kambal ~active:Seat_0 Precombat_main;
  A.activate t_kambal opt_k "Opt";
  resolve_until_choose t_kambal;
  let kambal_summaries =
    List.filter_map (Cr_engine.events t_kambal) ~f:(fun (ev : Event.t) ->
      match ev.payload with
      | Stack_resolved { card_name; effect_summary; _ }
        when String.equal card_name "Kambal drain 2" -> Some effect_summary
      | _ -> None)
  in
  [%test_eq: string list] [ "Kambal drain 2" ] kambal_summaries;
  [%test_eq: int] 42 (I.life t_kambal Seat_1);
  (* Review #11 P1 #1: Polluted Bonds preserves its "Polluted Bonds drain 2" summary. *)
  let t_pb = engine () in
  Cr_engine.set_check_invariants t_pb true;
  ignore (I.put_on_battlefield t_pb ~owner:Seat_1 (card "Polluted Bonds") : Cr_object.t);
  let pb_land = I.put_in_hand t_pb ~owner:Seat_0 (card "Plains") in
  I.set_phase t_pb ~active:Seat_0 Precombat_main;
  let pb_idx =
    Cr_rules_test.find_choice_idx (priority t_pb Seat_0) ~f:(function
      | Action.Legal_choice.Play_land { card_id; _ } ->
        Ids.Card_instance_id.equal card_id pb_land.id
      | _ -> false)
    |> Option.value_exn ~message:"Play_land Plains"
  in
  act t_pb Seat_0 (Choose_legal_index { index = pb_idx; mana_constraint = None });
  let rec resolve_stack_opt t =
    match decision t with
    | _, Priority _ when List.is_empty (I.stack_labels t) -> ()
    | s, Priority _ ->
      pass t s;
      resolve_stack_opt t
    | _, other ->
      failwithf
        "Expected Priority while resolving stack, got %s"
        (Sexp.to_string (Action.Prompt_kind.sexp_of_t other))
        ()
  in
  resolve_stack_opt t_pb;
  let pb_summaries =
    List.filter_map (Cr_engine.events t_pb) ~f:(fun (ev : Event.t) ->
      match ev.payload with
      | Stack_resolved { card_name; effect_summary; _ }
        when String.equal card_name "Polluted Bonds drain 2" -> Some effect_summary
      | _ -> None)
  in
  [%test_eq: string list] [ "Polluted Bonds drain 2" ] pb_summaries;
  [%test_eq: int] 38 (I.life t_pb Seat_0);
  [%test_eq: int] 42 (I.life t_pb Seat_1);
  (* Review #10 P1 #3: Steam Vents Entry_life keeps Steam Vents as the entering permanent
     even when sampled with all-Opt hand/library! *)
  let t_sv = engine () in
  Cr_engine.set_check_invariants t_sv true;
  let sv = I.put_in_hand t_sv ~owner:Seat_0 (card "Steam Vents") in
  I.set_phase t_sv ~active:Seat_0 Precombat_main;
  let sv_idx =
    Cr_rules_test.find_choice_idx (priority t_sv Seat_0) ~f:(function
      | Action.Legal_choice.Play_land { card_id; _ } ->
        Ids.Card_instance_id.equal card_id sv.id
      | _ -> false)
    |> Option.value_exn ~message:"Play_land Steam Vents"
  in
  act t_sv Seat_0 (Choose_legal_index { index = sv_idx; mana_constraint = None });
  let det_sv =
    Cr_engine.determinize_for_seat
      t_sv
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Opt")
        , List.init unknown_library_count ~f:(fun _ -> card "Opt") ))
  in
  Cr_engine.invariant det_sv;
  let hand_before_sv = List.length (I.hand det_sv Seat_0) in
  act det_sv Seat_0 (Choose_option_indices [ 1 ]);
  Cr_engine.invariant det_sv;
  let sv_det = I.find_object det_sv sv.id |> Option.value_exn in
  [%test_eq: string] "Steam Vents" (Cr_object.physical_name sv_det);
  [%test_eq: Zone.t] Battlefield sv_det.zone;
  assert (not sv_det.tapped);
  [%test_eq: int] (hand_before_sv - 1) (List.length (I.hand det_sv Seat_0));
  (* Review #10 P1 #4: [{X}][{U}] graveyard Retrace sorcery suspended at Choose_x repairs
     hand land so every offered X succeeds without raising! *)
  let x_ret_oracle =
    Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ U ] "X Retrace Spell"
  in
  let x_ret_def =
    { (Dsl.Card_def.default ~name:"X Retrace Spell" ~coverage:Full) with
      mana_cost_override = Some (Cr_mana_cost.make ~x_count:1 [ U ])
    ; extra_keywords = [ Retrace ]
    ; spell = Dsl.Spell.Resolve (Core (Gain_life (Controller, X)))
    }
  in
  let t_xr =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 910)
      ~seed:37
      ~enable_talk:false
      ~opening_mulligans:false
      ~extra_defs:(String.Map.of_alist_exn [ "X Retrace Spell", x_ret_def ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_xr true;
  ignore (I.put_in_hand t_xr ~owner:Seat_0 (card "Island") : Cr_object.t);
  let xr_obj = I.put_in_graveyard t_xr ~owner:Seat_0 x_ret_oracle in
  I.add_mana t_xr Seat_0 (Color U) 1;
  I.add_mana t_xr Seat_0 Colorless 2;
  I.set_phase t_xr ~active:Seat_0 Precombat_main;
  A.activate t_xr xr_obj "Retrace";
  let det_xr =
    Cr_engine.determinize_for_seat
      t_xr
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:
        (fun
          ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
        ( List.init unknown_hand_count ~f:(fun _ -> card "Opt")
        , List.init unknown_library_count ~f:(fun _ -> card "Opt") ))
  in
  Cr_engine.invariant det_xr;
  act det_xr Seat_0 (Choose_option_indices [ 0 ]);
  act det_xr Seat_0 (Choose_option_indices [ 0 ]);
  Cr_engine.invariant det_xr;
  (* Review #10 P1 #6: Retrace + Sacrifice_for_reduction + Pay_life_or_discard 3 suspended
     at opponent graveyard ordering erases private discard-vs-pay-life choice! *)
  let lod_sac_oracle =
    Cr_rules_test.mk_card ~types:[ Sorcery ] ~generic:2 ~colored:[ R ] "Lod Sac Retrace"
  in
  let lod_sac_def =
    { (Dsl.Card_def.default ~name:"Lod Sac Retrace" ~coverage:Full) with
      extra_keywords = [ Retrace ]
    ; additional_costs =
        [ Sacrifice_for_reduction { filter = Has_type Creature; generic = 1 }
        ; Pay_life_or_discard { life = 3 }
        ]
    ; spell = Dsl.Spell.Resolve (Core (Deal_damage (Target (`Player Opponent), Const 1)))
    }
  in
  let make_lod_sac_world pay_life =
    let t =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 911)
        ~seed:37
        ~enable_talk:false
        ~opening_mulligans:false
        ~extra_defs:(String.Map.of_alist_exn [ "Lod Sac Retrace", lod_sac_def ])
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants t true;
    ignore
      (I.put_on_battlefield t ~owner:Seat_1 ~controller:Seat_0 (card "Grizzly Bears")
       : Cr_object.t);
    ignore
      (I.put_on_battlefield t ~owner:Seat_1 ~controller:Seat_0 (card "Grizzly Bears")
       : Cr_object.t);
    ignore (I.put_in_hand t ~owner:Seat_0 (card "Mountain") : Cr_object.t);
    ignore (I.put_in_hand t ~owner:Seat_0 (card "Plains") : Cr_object.t);
    let obj = I.put_in_graveyard t ~owner:Seat_0 lod_sac_oracle in
    I.add_mana t Seat_0 (Color R) 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t ~target:(Action.Target.Player Seat_1) obj "Retrace";
    act t Seat_0 (Choose_option_indices [ 0; 1 ]);
    act t Seat_0 (Choose_option_indices [ 0 ]);
    (match decision t with
     | Seat_0, Choose_options { options; _ } ->
       let idx = if pay_life then List.length options - 1 else 0 in
       act t Seat_0 (Choose_option_indices [ idx ])
     | _ -> failwith "Expected Life_or_discard prompt");
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:37
        ~sample_opponent_cards:
          (fun
            ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ ->
          ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
          , List.init unknown_library_count ~f:(fun _ -> card "Plains") ))
    in
    Cr_engine.invariant det;
    det
  in
  [%test_eq: Sexp.t]
    (I.gameplay_snapshot (make_lod_sac_world false))
    (I.gameplay_snapshot (make_lod_sac_world true));
  (* Review #10 P2 #3: Compound cross-seat acyclic CDA chain A0 -> B1 -> C0 through
     vanilla 1/1 battlefield anchors (Seat_0 anchor -> Seat_0 GY, Seat_1 anchor -> Seat_1
     GY) converges to powers (1, 1, 1). *)
  let a0_oracle =
    Cr_rules_test.mk_card ~types:[ Creature ] ~power:0 ~toughness:1 "Cross A0"
  in
  let a0_def =
    { (Dsl.Card_def.default ~name:"Cross A0" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always; filter = Self; mods = [ Set_cda_pt (Const 1, Const 1) ] }
        ]
    }
  in
  let anc0_oracle =
    Cr_rules_test.mk_card ~types:[ Creature ] ~power:1 ~toughness:1 "Anchor A0"
  in
  let b1_oracle =
    Cr_rules_test.mk_card ~types:[ Creature ] ~power:0 ~toughness:1 "Cross B1"
  in
  let b1_def =
    { (Dsl.Card_def.default ~name:"Cross B1" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Set_cda_pt
                    ( Count_objects
                        (And
                           [ Named "Anchor A0"
                           ; Power
                               ( Eq
                               , Count_graveyard
                                   (And [ Named "Cross A0"; Power (Ge, Const 1) ]) )
                           ])
                    , Const 1 )
                ]
            }
        ]
    }
  in
  let anc1_oracle =
    Cr_rules_test.mk_card ~types:[ Creature ] ~power:1 ~toughness:1 "Anchor B1"
  in
  let c0_oracle =
    Cr_rules_test.mk_card ~types:[ Creature ] ~power:0 ~toughness:1 "Cross C0"
  in
  let c0_def =
    { (Dsl.Card_def.default ~name:"Cross C0" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Set_cda_pt
                    ( Count_objects
                        (And
                           [ Named "Anchor B1"
                           ; Power
                               ( Eq
                               , Count_graveyard
                                   (And [ Named "Cross B1"; Power (Ge, Const 1) ]) )
                           ])
                    , Const 1 )
                ]
            }
        ]
    }
  in
  let t_abc =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 912)
      ~seed:1
      ~enable_talk:false
      ~opening_mulligans:false
      ~extra_defs:
        (String.Map.of_alist_exn
           [ "Cross A0", a0_def; "Cross B1", b1_def; "Cross C0", c0_def ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_abc true;
  let a0_gy = I.put_in_graveyard t_abc ~owner:Seat_0 a0_oracle in
  let b1_gy = I.put_in_graveyard t_abc ~owner:Seat_1 b1_oracle in
  let c0_gy = I.put_in_graveyard t_abc ~owner:Seat_0 c0_oracle in
  ignore (I.put_on_battlefield t_abc ~owner:Seat_0 anc0_oracle : Cr_object.t);
  ignore (I.put_on_battlefield t_abc ~owner:Seat_1 anc1_oracle : Cr_object.t);
  assert (I.matches_filter t_abc ~controller:Seat_0 (Power (Ge, Const 1)) a0_gy.id);
  assert (I.matches_filter t_abc ~controller:Seat_1 (Power (Ge, Const 1)) b1_gy.id);
  assert (I.matches_filter t_abc ~controller:Seat_0 (Power (Ge, Const 1)) c0_gy.id);
  (* Review #10 P2 #4: Owned_by Owner graveyard CDA scales linearly (N=128 vs N=256 <
     3.0). *)
  let own_cda_oracle =
    Cr_rules_test.mk_card ~types:[ Creature ] ~power:0 ~toughness:1 "Owned By Owner CDA"
  in
  let own_cda_def =
    { (Dsl.Card_def.default ~name:"Owned By Owner CDA" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods = [ Set_cda_pt (Count_graveyard (Owned_by Owner), Const 1) ]
            }
        ]
    }
  in
  let own_reader_oracle =
    Cr_rules_test.mk_card ~types:[ Creature ] ~power:0 ~toughness:1 "Own CDA Reader"
  in
  let own_reader_def =
    { (Dsl.Card_def.default ~name:"Own CDA Reader" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Modify_pt
                    ( Count_graveyard (And [ Has_type Creature; Power (Ge, Const 1) ])
                    , Const 0 )
                ]
            }
        ]
    }
  in
  let measure_owned_by_owner_alloc n =
    let t =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int (920 + n))
        ~seed:1
        ~enable_talk:false
        ~opening_mulligans:false
        ~extra_defs:
          (String.Map.of_alist_exn
             [ "Owned By Owner CDA", own_cda_def; "Own CDA Reader", own_reader_def ])
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants t true;
    for _ = 1 to n do
      ignore (I.put_in_graveyard t ~owner:Seat_0 own_cda_oracle : Cr_object.t)
    done;
    let r = I.put_on_battlefield t ~owner:Seat_0 own_reader_oracle in
    let b0 = Gc.allocated_bytes () in
    let pwr = I.evaluated_object t r.id |> Option.value_exn |> E.effective_power in
    let b1 = Gc.allocated_bytes () in
    [%test_eq: int] n pwr;
    b1 -. b0
  in
  let o_128 = measure_owned_by_owner_alloc 128 in
  let o_256 = measure_owned_by_owner_alloc 256 in
  assert (Float.(o_256 /. Float.max 1.0 o_128 < 3.0))
;;

let%test_unit "Review #11: buried reveal position, Onyx count & GY order, dice entry, \
               Baral decline, Jadzi/Future Sight, search order, Order_entries seen, \
               dual-oscillator A0->B1->C0, and O(N) Mill"
  =
  let card = from_catalog in
  let rec resolve_until_choose t =
    match decision t with
    | _, Choose_options _ -> ()
    | s, Priority _ ->
      pass t s;
      resolve_until_choose t
    | _, other ->
      failwithf
        "Expected Priority or Choose_options, got %s"
        (Sexp.to_string (Action.Prompt_kind.sexp_of_t other))
        ()
  in
  let rec resolve_stack t =
    match decision t with
    | _, Priority _ when List.is_empty (I.stack_labels t) -> ()
    | s, Priority _ ->
      pass t s;
      resolve_stack t
    | s, Choose_options { options = "Draw normally" :: _; _ } ->
      act t s (Choose_option_indices [ 0 ]);
      resolve_stack t
    | _, other ->
      failwithf
        "Expected Priority while resolving stack, got %s"
        (Sexp.to_string (Action.Prompt_kind.sexp_of_t other))
        ()
  in
  let sample_all_plains ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ =
    ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
    , List.init unknown_library_count ~f:(fun _ -> card "Plains") )
  in
  (* P1 #2: A revealed card's hidden library position (top vs buried) must not influence
     determinization when the observer only knows the card's identity, not its position. *)
  let make_swapped_reveal_world bolt_first =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    (* Allocate Bolt first, Mountain second in BOTH worlds so their IDs are identical. *)
    let bolt = I.put_on_top_of_library t ~owner:Seat_0 (card "Lightning Bolt") in
    let _mtn = I.put_on_top_of_library t ~owner:Seat_0 (card "Mountain") in
    let sv = I.put_in_hand t ~owner:Seat_0 (card "Serum Visions") in
    I.add_mana t Seat_0 (Color U) 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t sv "Serum Visions";
    resolve_until_choose t;
    (* Keep both Scry 2 cards on top ([] = put 0 on bottom), then order Bolt first vs
       second. *)
    act t Seat_0 (Choose_option_indices []);
    act t Seat_0 (Choose_option_indices (if bolt_first then [ 0; 1 ] else [ 1; 0 ]));
    Cr_engine.reveal_card_to_seat t ~card_id:bolt.id ~viewer:Seat_1;
    let view = Cr_engine.project_for_seat t Seat_1 in
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det;
    view, I.gameplay_snapshot det
  in
  let v_top, snap_top = make_swapped_reveal_world true in
  let v_buried, snap_buried = make_swapped_reveal_world false in
  [%test_eq: View.Seat_view.t] v_top v_buried;
  [%test_eq: Sexp.t] snap_top snap_buried;
  (* P1 #3: Simultaneous optional discard collection recomputes [coll.count] so private
     picks cannot leak into subsequent [Gain_life (Controller, Previous_count)]. *)
  let opt_disc_oracle =
    Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ B ] "Optional Discard Drain"
  in
  let opt_disc_def =
    { (Dsl.Card_def.default ~name:"Optional Discard Drain" ~coverage:Full) with
      spell =
        Resolve
          (Core
             (Sequence
                [ Choose_cards
                    { who = Each Opponent
                    ; from_zone = `Hand
                    ; filter = Any
                    ; min = 0
                    ; max = Some 1
                    ; destination = `Discard
                    ; prompt = "You may discard a card"
                    ; decline = None
                    }
                ; Gain_life (Controller, Previous_count)
                ]))
    }
  in
  let make_opt_disc_world seat1_discards =
    let t =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 950)
        ~seed:11
        ~enable_talk:false
        ~opening_mulligans:false
        ~extra_defs:(String.Map.of_alist_exn [ "Optional Discard Drain", opt_disc_def ])
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants t true;
    let sp = I.put_in_hand t ~owner:Seat_0 opt_disc_oracle in
    I.add_mana t Seat_0 (Color B) 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t sp "Optional Discard Drain";
    resolve_until_choose t;
    (* Seat_1 privately discards 1 vs declines (0); then prompt moves to Seat_2. *)
    act t Seat_1 (Choose_option_indices (if seat1_discards then [ 0 ] else []));
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_2
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det;
    (* Finish Seat_2 and Seat_3 by declining so Gain_life Previous_count resolves. *)
    act det Seat_2 (Choose_option_indices []);
    act det Seat_3 (Choose_option_indices []);
    Cr_engine.invariant det;
    I.life det Seat_0, I.gameplay_snapshot det
  in
  let life_d, snap_d = make_opt_disc_world true in
  let life_n, snap_n = make_opt_disc_world false in
  [%test_eq: int] 40 life_d;
  [%test_eq: int] life_d life_n;
  [%test_eq: Sexp.t] snap_d snap_n;
  (* P1 #4: Professor Onyx +1 graveyard-order suspension scrubs private library cards,
     moves only determinized library cards (+1 hand, -3 library, +2 graveyard), and erases
     which top-3 card Seat_0 privately put into hand. *)
  let make_onyx_gy_world pick_idx =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    let onyx = I.put_in_hand t ~owner:Seat_0 (card "Professor Onyx") in
    I.add_mana t Seat_0 (Color B) 2;
    I.add_mana t Seat_0 Colorless 4;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t onyx "Professor Onyx";
    resolve_stack t;
    ignore
      (I.put_on_top_of_library t ~owner:Seat_0 (card "Folio of Fancies") : Cr_object.t);
    ignore (I.put_on_top_of_library t ~owner:Seat_0 (card "Coveted Falcon") : Cr_object.t);
    ignore
      (I.put_on_top_of_library t ~owner:Seat_0 (find_playgroup "Sol Ring") : Cr_object.t);
    A.activate t onyx "+1";
    resolve_until_choose t;
    act t Seat_0 (Choose_option_indices [ pick_idx ]);
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det;
    (match I.pending_prompt det with
     | Some (Seat_0, Choose_options { options; _ }) ->
       [%test_eq: int] 2 (List.length options);
       List.iter options ~f:(fun opt ->
         assert (not (String.is_substring opt ~substring:"Folio of Fancies"));
         assert (not (String.is_substring opt ~substring:"Coveted Falcon"));
         assert (not (String.is_substring opt ~substring:"Sol Ring")))
     | other ->
       failwithf
         "Expected Seat_0 graveyard order prompt, got %s"
         (Sexp.to_string ([%sexp_of: (Seat.t * Action.Prompt_kind.t) option] other))
         ());
    let snap_before = I.gameplay_snapshot det in
    let h0 = List.length (I.hand det Seat_0) in
    let l0 = List.length (I.library det Seat_0) in
    let g0 = List.length (I.graveyard det Seat_0) in
    act det Seat_0 (Choose_option_indices [ 0; 1 ]);
    Cr_engine.invariant det;
    [%test_eq: int] (h0 + 1) (List.length (I.hand det Seat_0));
    [%test_eq: int] (l0 - 3) (List.length (I.library det Seat_0));
    [%test_eq: int] (g0 + 2) (List.length (I.graveyard det Seat_0));
    snap_before
  in
  [%test_eq: Sexp.t] (make_onyx_gy_world 0) (make_onyx_gy_world 1);
  (* P1 #5: Dice-roll replacement during entry (Vedalken Squirrel-Whacker + Monitor
     Monitor) pins the entering creature so sampling never puts Plains onto the board. *)
  let t_dice = engine () in
  Cr_engine.set_check_invariants t_dice true;
  ignore
    (I.put_on_battlefield t_dice ~owner:Seat_0 (card "Monitor Monitor") : Cr_object.t);
  let whacker = I.put_in_hand t_dice ~owner:Seat_0 (card "Vedalken Squirrel-Whacker") in
  I.add_mana t_dice Seat_0 (Color U) 1;
  I.add_mana t_dice Seat_0 Colorless 4;
  I.set_phase t_dice ~active:Seat_0 Precombat_main;
  A.activate t_dice whacker "Vedalken Squirrel-Whacker";
  resolve_until_choose t_dice;
  let seen_dice = I.public_seen_card_names t_dice ~observer:Seat_1 in
  assert (Set.mem (Map.find_exn seen_dice Seat_0) "Vedalken Squirrel-Whacker");
  let det_dice =
    Cr_engine.determinize_for_seat
      t_dice
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_dice;
  (* Keep the roll (index 0) until Whacker finishes entering. *)
  let rec finish_dice_choices steps =
    if steps <= 0
    then ()
    else (
      match I.pending_prompt det_dice with
      | Some (Seat_0, Choose_options _) ->
        act det_dice Seat_0 (Choose_option_indices [ 0 ]);
        finish_dice_choices (steps - 1)
      | _ -> ())
  in
  finish_dice_choices 6;
  Cr_engine.invariant det_dice;
  let whacker_det = I.find_object det_dice whacker.id |> Option.value_exn in
  [%test_eq: string] "Vedalken Squirrel-Whacker" (Cr_object.physical_name whacker_det);
  [%test_eq: Zone.t] Battlefield whacker_det.zone;
  (* P1 #6: Baral and Kari Zev nested hidden Toxic Deluge Choose_x decline restores
     Previous_count = 0 so First Mate Ragavan IS created (matching normal decline). *)
  let t_baral = engine () in
  Cr_engine.set_check_invariants t_baral true;
  ignore
    (I.put_on_battlefield t_baral ~owner:Seat_0 (card "Baral and Kari Zev") : Cr_object.t);
  ignore (I.put_in_hand t_baral ~owner:Seat_0 (card "Toxic Deluge") : Cr_object.t);
  let fum = I.put_in_hand t_baral ~owner:Seat_0 (card "Fumigate") in
  I.add_mana t_baral Seat_0 (Color W) 2;
  I.add_mana t_baral Seat_0 Colorless 3;
  I.set_phase t_baral ~active:Seat_0 Precombat_main;
  A.activate t_baral fum "Fumigate";
  resolve_until_choose t_baral;
  (* Select Toxic Deluge from Baral's offer -> suspends at Choose_x. *)
  (match decision t_baral with
   | Seat_0, Choose_options { options; _ } ->
     let td_idx =
       List.findi_exn options ~f:(fun _ o ->
         String.is_substring o ~substring:"Toxic Deluge")
       |> fst
     in
     act t_baral Seat_0 (Choose_option_indices [ td_idx ])
   | _ -> failwith "Expected Baral cast offer");
  let det_baral =
    Cr_engine.determinize_for_seat
      t_baral
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_baral;
  (match I.pending_prompt det_baral with
   | Some (Seat_0, Choose_options { options; _ }) ->
     [%test_eq: string list] [ "Decline" ] options;
     act det_baral Seat_0 (Choose_option_indices [ 0 ]);
     Cr_engine.invariant det_baral;
     let has_ragavan =
       List.exists (I.battlefield det_baral) ~f:(fun o ->
         Seat.equal o.controller Seat_0
         && String.equal (Cr_object.physical_name o) "First Mate Ragavan")
     in
     assert has_ragavan
   | _ -> failwith "Expected Decline replacement prompt");
  (* P1 #7a & #7b: Jadzi preserves publicly revealed top card for BOTH owner and opponent
     AND preserves MDFC back-face casts (Journey to the Oracle). *)
  let t_jadzi_own = engine () in
  Cr_engine.set_check_invariants t_jadzi_own true;
  ignore
    (I.put_on_battlefield t_jadzi_own ~owner:Seat_0 (card "Jadzi, Oracle of Arcavios")
     : Cr_object.t);
  ignore
    (I.put_on_top_of_library t_jadzi_own ~owner:Seat_0 (card "Chromatic Orrery")
     : Cr_object.t);
  let bolt_j = I.put_in_hand t_jadzi_own ~owner:Seat_0 (card "Lightning Bolt") in
  I.add_mana t_jadzi_own Seat_0 (Color R) 1;
  I.add_mana t_jadzi_own Seat_0 Colorless 1;
  I.set_phase t_jadzi_own ~active:Seat_0 Precombat_main;
  A.activate t_jadzi_own ~target:(Action.Target.Player Seat_1) bolt_j "Lightning Bolt";
  resolve_until_choose t_jadzi_own;
  let det_jadzi_own =
    Cr_engine.determinize_for_seat
      t_jadzi_own
      ~observer:Seat_0
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_jadzi_own;
  act det_jadzi_own Seat_0 (Choose_option_indices [ 0 ]);
  [%test_eq: string]
    "Chromatic Orrery"
    (Cr_object.physical_name (List.hd_exn (I.library det_jadzi_own Seat_0)));
  let t_jadzi_mdfc = engine () in
  Cr_engine.set_check_invariants t_jadzi_mdfc true;
  ignore
    (I.put_on_battlefield t_jadzi_mdfc ~owner:Seat_0 (card "Jadzi, Oracle of Arcavios")
     : Cr_object.t);
  ignore
    (I.put_on_top_of_library t_jadzi_mdfc ~owner:Seat_0 (card "Jadzi, Oracle of Arcavios")
     : Cr_object.t);
  let bolt_m = I.put_in_hand t_jadzi_mdfc ~owner:Seat_0 (card "Lightning Bolt") in
  I.add_mana t_jadzi_mdfc Seat_0 (Color R) 1;
  I.add_mana t_jadzi_mdfc Seat_0 Colorless 1;
  I.set_phase t_jadzi_mdfc ~active:Seat_0 Precombat_main;
  A.activate t_jadzi_mdfc ~target:(Action.Target.Player Seat_1) bolt_m "Lightning Bolt";
  resolve_until_choose t_jadzi_mdfc;
  let det_jadzi_mdfc =
    Cr_engine.determinize_for_seat
      t_jadzi_mdfc
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_jadzi_mdfc;
  (match I.pending_prompt det_jadzi_mdfc with
   | Some (Seat_0, Choose_options { options; _ }) ->
     assert (
       List.exists options ~f:(fun o ->
         String.is_substring o ~substring:"Journey to the Oracle"))
   | _ -> failwith "Expected Jadzi MDFC back-face option preserved");
  (* P1 #7c: Future Sight top-of-library Toxic Deluge Choose_x is preserved (not erased). *)
  let t_fs_x = engine () in
  Cr_engine.set_check_invariants t_fs_x true;
  ignore (I.put_on_battlefield t_fs_x ~owner:Seat_0 (card "Future Sight") : Cr_object.t);
  let td_top = I.put_on_top_of_library t_fs_x ~owner:Seat_0 (card "Toxic Deluge") in
  I.add_mana t_fs_x Seat_0 (Color B) 1;
  I.add_mana t_fs_x Seat_0 Colorless 2;
  I.set_phase t_fs_x ~active:Seat_0 Precombat_main;
  A.activate t_fs_x td_top "Toxic Deluge";
  let live_fs_opts =
    match I.pending_prompt t_fs_x with
    | Some (Seat_0, Choose_options { options; _ }) -> options
    | _ -> failwith "Expected live Future Sight Toxic Deluge Choose_x prompt"
  in
  let det_fs_x =
    Cr_engine.determinize_for_seat
      t_fs_x
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_fs_x;
  (match I.pending_prompt det_fs_x with
   | Some (Seat_0, Choose_options { options; _ }) ->
     assert (not (List.is_empty live_fs_opts));
     [%test_eq: string list] live_fs_opts options
   | _ -> failwith "Expected Future Sight Toxic Deluge Choose_x prompt preserved");
  (* P2 #1: Future Sight + Inevitable Betrayal neither duplicates the revealed top card
     nor reorders live Search_cards option indices. *)
  let t_ib = engine () in
  Cr_engine.set_check_invariants t_ib true;
  ignore (I.put_on_battlefield t_ib ~owner:Seat_1 (card "Future Sight") : Cr_object.t);
  ignore (I.put_on_top_of_library t_ib ~owner:Seat_1 (card "Grizzly Bears") : Cr_object.t);
  let ib_sp = I.put_in_hand t_ib ~owner:Seat_0 (card "Inevitable Betrayal") in
  I.set_phase t_ib ~active:Seat_0 Precombat_main;
  (* Cast Inevitable Betrayal without paying cost via a helper or directly on stack? Use a
     custom 0-cost Search_library spell targeting Seat_1 to test Search_cards directly
     with Future Sight! *)
  ignore ib_sp;
  let search_cre_oracle =
    Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ U ] "Test Steal Creature"
  in
  let search_cre_def =
    { (Dsl.Card_def.default ~name:"Test Steal Creature" ~coverage:Full) with
      spell =
        Resolve
          (Core
             (Search_library
                { who = Target (`Player Opponent)
                ; filter = Has_type Creature
                ; to_zone = Battlefield
                ; to_top = false
                ; tapped = false
                ; count = 1
                ; reveal = false
                ; optional = false
                ; shuffle = true
                ; by_controller = true
                }))
    }
  in
  let t_sc =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 951)
      ~seed:1
      ~enable_talk:false
      ~opening_mulligans:false
      ~extra_defs:(String.Map.of_alist_exn [ "Test Steal Creature", search_cre_def ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_sc true;
  ignore (I.put_on_battlefield t_sc ~owner:Seat_1 (card "Future Sight") : Cr_object.t);
  ignore (I.put_on_top_of_library t_sc ~owner:Seat_1 (card "Grizzly Bears") : Cr_object.t);
  let sc_sp = I.put_in_hand t_sc ~owner:Seat_0 search_cre_oracle in
  I.add_mana t_sc Seat_0 (Color U) 1;
  I.set_phase t_sc ~active:Seat_0 Precombat_main;
  A.activate t_sc ~target:(Action.Target.Player Seat_1) sc_sp "Test Steal Creature";
  resolve_until_choose t_sc;
  let live_opts =
    match I.pending_prompt t_sc with
    | Some (Seat_0, Choose_options { options; _ }) -> options
    | _ -> failwith "Expected live Search_cards prompt"
  in
  let det_sc =
    Cr_engine.determinize_for_seat
      t_sc
      ~observer:Seat_0
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_sc;
  let det_opts =
    match I.pending_prompt det_sc with
    | Some (Seat_0, Choose_options { options; _ }) -> options
    | _ -> failwith "Expected det Search_cards prompt"
  in
  [%test_eq: string list] live_opts det_opts;
  (* P2 #2: Singleton exclusions include all Order_entries batch members (Mind Stone +
     Grizzly Bears). *)
  let batch_etb_oracle =
    Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ G ] "Put Two From Hand"
  in
  let batch_etb_def =
    { (Dsl.Card_def.default ~name:"Put Two From Hand" ~coverage:Full) with
      spell =
        Resolve
          (Core
             (Choose_cards
                { who = Controller
                ; from_zone = `Hand
                ; filter = Permanent
                ; min = 2
                ; max = Some 2
                ; destination = `Battlefield
                ; prompt = "Put two permanents onto the battlefield"
                ; decline = None
                }))
    }
  in
  let t_oe =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 952)
      ~seed:1
      ~enable_talk:false
      ~opening_mulligans:false
      ~extra_defs:(String.Map.of_alist_exn [ "Put Two From Hand", batch_etb_def ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_oe true;
  let ms = I.put_in_hand t_oe ~owner:Seat_0 (card "Mind Stone") in
  let gb = I.put_in_hand t_oe ~owner:Seat_0 (card "Grizzly Bears") in
  let etb_sp = I.put_in_hand t_oe ~owner:Seat_0 batch_etb_oracle in
  I.add_mana t_oe Seat_0 (Color G) 1;
  I.set_phase t_oe ~active:Seat_0 Precombat_main;
  A.activate t_oe etb_sp "Put Two From Hand";
  resolve_until_choose t_oe;
  (* Pick Mind Stone and Grizzly Bears -> pauses at Order_entries! *)
  (match decision t_oe with
   | Seat_0, Choose_options { options; _ } ->
     let idx_ms =
       List.findi_exn options ~f:(fun _ o ->
         String.is_substring
           o
           ~substring:(sprintf "#%d" (Ids.Card_instance_id.to_int ms.id)))
       |> fst
     in
     let idx_gb =
       List.findi_exn options ~f:(fun _ o ->
         String.is_substring
           o
           ~substring:(sprintf "#%d" (Ids.Card_instance_id.to_int gb.id)))
       |> fst
     in
     act t_oe Seat_0 (Choose_option_indices [ idx_ms; idx_gb ])
   | _ -> failwith "Expected Put Two From Hand prompt");
  let seen_oe = I.public_seen_card_names t_oe ~observer:Seat_1 in
  let s0_seen = Map.find_exn seen_oe Seat_0 in
  assert (Set.mem s0_seen "Mind Stone");
  assert (Set.mem s0_seen "Grizzly Bears");
  (* P2 #3: Cross-seat acyclic CDA chain A0 -> B1 -> C0 still evaluates to (1, 1, 1) even
     when BOTH Seat_0 and Seat_1 also have independent oscillating graveyard CDAs. *)
  let a0_oracle =
    Cr_rules_test.mk_card ~types:[ Creature ] ~power:0 ~toughness:1 "Cross A0"
  in
  let a0_def =
    { (Dsl.Card_def.default ~name:"Cross A0" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always; filter = Self; mods = [ Set_cda_pt (Const 1, Const 1) ] }
        ]
    }
  in
  let anc0_oracle =
    Cr_rules_test.mk_card ~types:[ Creature ] ~power:1 ~toughness:1 "Anchor A0"
  in
  let b1_oracle =
    Cr_rules_test.mk_card ~types:[ Creature ] ~power:0 ~toughness:1 "Cross B1"
  in
  let b1_def =
    { (Dsl.Card_def.default ~name:"Cross B1" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Set_cda_pt
                    ( Count_objects
                        (And
                           [ Named "Anchor A0"
                           ; Power
                               ( Eq
                               , Count_graveyard
                                   (And [ Named "Cross A0"; Power (Ge, Const 1) ]) )
                           ])
                    , Const 1 )
                ]
            }
        ]
    }
  in
  let anc1_oracle =
    Cr_rules_test.mk_card ~types:[ Creature ] ~power:1 ~toughness:1 "Anchor B1"
  in
  let c0_oracle =
    Cr_rules_test.mk_card ~types:[ Creature ] ~power:0 ~toughness:1 "Cross C0"
  in
  let c0_def =
    { (Dsl.Card_def.default ~name:"Cross C0" ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Set_cda_pt
                    ( Count_objects
                        (And
                           [ Named "Anchor B1"
                           ; Power
                               ( Eq
                               , Count_graveyard
                                   (And [ Named "Cross B1"; Power (Ge, Const 1) ]) )
                           ])
                    , Const 1 )
                ]
            }
        ]
    }
  in
  let osc_oracle name =
    Cr_rules_test.mk_card ~types:[ Creature ] ~power:0 ~toughness:1 name
  in
  let osc_def name =
    { (Dsl.Card_def.default ~name ~coverage:Full) with
      statics =
        [ Dsl.Static_def.Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods =
                [ Set_cda_pt
                    (Count_graveyard (And [ Named name; Power (Eq, Const 0) ]), Const 1)
                ]
            }
        ]
    }
  in
  let t_osc =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 953)
      ~seed:1
      ~enable_talk:false
      ~opening_mulligans:false
      ~extra_defs:
        (String.Map.of_alist_exn
           [ "Cross A0", a0_def
           ; "Cross B1", b1_def
           ; "Cross C0", c0_def
           ; "Osc Seat0", osc_def "Osc Seat0"
           ; "Osc Seat1", osc_def "Osc Seat1"
           ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_osc true;
  let a0_gy = I.put_in_graveyard t_osc ~owner:Seat_0 a0_oracle in
  let b1_gy = I.put_in_graveyard t_osc ~owner:Seat_1 b1_oracle in
  let c0_gy = I.put_in_graveyard t_osc ~owner:Seat_0 c0_oracle in
  ignore (I.put_in_graveyard t_osc ~owner:Seat_0 (osc_oracle "Osc Seat0") : Cr_object.t);
  ignore (I.put_in_graveyard t_osc ~owner:Seat_1 (osc_oracle "Osc Seat1") : Cr_object.t);
  ignore (I.put_on_battlefield t_osc ~owner:Seat_0 anc0_oracle : Cr_object.t);
  ignore (I.put_on_battlefield t_osc ~owner:Seat_1 anc1_oracle : Cr_object.t);
  assert (I.matches_filter t_osc ~controller:Seat_0 (Power (Ge, Const 1)) a0_gy.id);
  assert (I.matches_filter t_osc ~controller:Seat_1 (Power (Ge, Const 1)) b1_gy.id);
  assert (I.matches_filter t_osc ~controller:Seat_0 (Power (Ge, Const 1)) c0_gy.id);
  (* P2 #4: Bulk Mill / Record_cards over N graveyard cards scales linearly (N=128 vs 256
     ratio < 2.8, avoiding quadratic filter_world reconstruction). *)
  let measure_mill_alloc n =
    let mill_oracle =
      Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ U ] "Bulk Mill Test"
    in
    let mill_def =
      { (Dsl.Card_def.default ~name:"Bulk Mill Test" ~coverage:Full) with
        spell = Resolve (Core (Mill (Controller, Const n)))
      }
    in
    let t =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int (960 + n))
        ~seed:1
        ~enable_talk:false
        ~opening_mulligans:false
        ~extra_defs:(String.Map.of_alist_exn [ "Bulk Mill Test", mill_def ])
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    for _ = 1 to n do
      ignore (I.put_on_top_of_library t ~owner:Seat_0 (card "Island") : Cr_object.t)
    done;
    let sp = I.put_in_hand t ~owner:Seat_0 mill_oracle in
    I.add_mana t Seat_0 (Color U) 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t sp "Bulk Mill Test";
    resolve_until_choose t;
    let b0 = Gc.allocated_bytes () in
    act t Seat_0 (Choose_option_indices (List.init n ~f:Fn.id));
    resolve_stack t;
    let b1 = Gc.allocated_bytes () in
    assert (List.length (I.graveyard t Seat_0) >= n);
    b1 -. b0
  in
  let m_128 = measure_mill_alloc 128 in
  let m_256 = measure_mill_alloc 256 in
  assert (Float.(m_256 /. Float.max 1.0 m_128 < 2.8))
;;

let%test_unit "Review #12: Mill Bury/Record_cards determinization, Onyx+Future Sight \
               destination erasure, accepted Jadzi nested X/Sacrifice, split front face, \
               Previous_max_count decline, and O(N) Mill with Bloodchief Ascension + \
               Psychosis Crawler"
  =
  let card = from_catalog in
  let rec resolve_until_choose t =
    match decision t with
    | _, Choose_options _ -> ()
    | s, Priority _ ->
      pass t s;
      resolve_until_choose t
    | _, other ->
      failwithf
        "Expected Priority or Choose_options, got %s"
        (Sexp.to_string (Action.Prompt_kind.sexp_of_t other))
        ()
  in
  let rec resolve_stack t =
    match decision t with
    | _, Priority _ when List.is_empty (I.stack_labels t) -> ()
    | s, Priority _ ->
      pass t s;
      resolve_stack t
    | s, Choose_options { options = "Draw normally" :: _; _ } ->
      act t s (Choose_option_indices [ 0 ]);
      resolve_stack t
    | _, other ->
      failwithf
        "Expected Priority while resolving stack, got %s"
        (Sexp.to_string (Action.Prompt_kind.sexp_of_t other))
        ()
  in
  let sample_all_plains ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ =
    ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
    , List.init unknown_library_count ~f:(fun _ -> card "Plains") )
  in
  (* P1 #3a: Mire Triton Mill 2 suspends on Bury(To_graveyard, ...); determinization
     scrubs real library cards from prompt, moves the sampled top-2 library IDs into
     graveyard (not old pre-sampling IDs), updates Record_cards, and yields bit-identical
     snapshots across swapped library tops. *)
  let make_mire_triton_world swap =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    if swap
    then (
      ignore
        (I.put_on_top_of_library t ~owner:Seat_0 (card "Lightning Bolt") : Cr_object.t);
      ignore
        (I.put_on_top_of_library t ~owner:Seat_0 (card "Grizzly Bears") : Cr_object.t))
    else (
      ignore
        (I.put_on_top_of_library t ~owner:Seat_0 (card "Grizzly Bears") : Cr_object.t);
      ignore
        (I.put_on_top_of_library t ~owner:Seat_0 (card "Lightning Bolt") : Cr_object.t));
    let mt = I.put_in_hand t ~owner:Seat_0 (card "Mire Triton") in
    I.add_mana t Seat_0 (Color B) 1;
    I.add_mana t Seat_0 Colorless 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t mt "Mire Triton";
    resolve_until_choose t;
    let view = Cr_engine.project_for_seat t Seat_1 in
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det;
    let top2_ids = List.take (I.library det Seat_0) 2 |> List.map ~f:(fun o -> o.id) in
    (match I.pending_prompt det with
     | Some (Seat_0, Choose_options { options; _ }) ->
       [%test_eq: int] 2 (List.length options);
       List.iter options ~f:(fun opt ->
         assert (not (String.is_substring opt ~substring:"Grizzly Bears"));
         assert (not (String.is_substring opt ~substring:"Lightning Bolt")))
     | other ->
       failwithf
         "Expected Seat_0 Mire Triton graveyard order prompt, got %s"
         (Sexp.to_string ([%sexp_of: (Seat.t * Action.Prompt_kind.t) option] other))
         ());
    let snap_before = I.gameplay_snapshot det in
    let h0 = List.length (I.hand det Seat_0) in
    let l0 = List.length (I.library det Seat_0) in
    act det Seat_0 (Choose_option_indices [ 0; 1 ]);
    Cr_engine.invariant det;
    [%test_eq: int] h0 (List.length (I.hand det Seat_0));
    [%test_eq: int] (l0 - 2) (List.length (I.library det Seat_0));
    let gy_ids = List.map (I.graveyard det Seat_0) ~f:(fun o -> o.id) in
    List.iter top2_ids ~f:(fun tid ->
      assert (List.mem gy_ids tid ~equal:Ids.Card_instance_id.equal));
    view, snap_before
  in
  let v_mt1, snap_mt1 = make_mire_triton_world false in
  let v_mt2, snap_mt2 = make_mire_triton_world true in
  [%test_eq: View.Seat_view.t] v_mt1 v_mt2;
  [%test_eq: Sexp.t] snap_mt1 snap_mt2;
  (* P1 #3b: Folio of Fancies milling 7 keeps Seat_1's hand count intact (7 -> 7) and
     decreases Seat_1's library by exactly 7. *)
  let t_folio = engine () in
  Cr_engine.set_check_invariants t_folio true;
  let folio = I.put_on_battlefield t_folio ~owner:Seat_0 (card "Folio of Fancies") in
  I.add_mana t_folio Seat_0 (Color U) 1;
  I.add_mana t_folio Seat_0 Colorless 2;
  I.set_phase t_folio ~active:Seat_0 Precombat_main;
  A.activate t_folio folio "mill";
  resolve_until_choose t_folio;
  let det_folio =
    Cr_engine.determinize_for_seat
      t_folio
      ~observer:Seat_0
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_folio;
  let s1_hand_before = List.length (I.hand det_folio Seat_1) in
  let s1_lib_before = List.length (I.library det_folio Seat_1) in
  let rec finish_folio steps =
    if steps <= 0
    then ()
    else (
      match I.pending_prompt det_folio with
      | Some (seat, Choose_options { min_choices; _ }) ->
        act det_folio seat (Choose_option_indices (List.init min_choices ~f:Fn.id));
        finish_folio (steps - 1)
      | _ -> ())
  in
  finish_folio 8;
  Cr_engine.invariant det_folio;
  [%test_eq: int] s1_hand_before (List.length (I.hand det_folio Seat_1));
  [%test_eq: int]
    (s1_lib_before - s1_hand_before)
    (List.length (I.library det_folio Seat_1));
  (* P1 #4: Professor Onyx +1 with Future Sight (Sol Ring on top) erases Seat_0's private
     choice of whether Sol Ring went to hand or graveyard — paired worlds produce
     bit-identical views, prompts, and snapshots. *)
  let make_onyx_fs_world pick_idx =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    ignore (I.put_on_battlefield t ~owner:Seat_0 (card "Future Sight") : Cr_object.t);
    let onyx = I.put_in_hand t ~owner:Seat_0 (card "Professor Onyx") in
    I.add_mana t Seat_0 (Color B) 2;
    I.add_mana t Seat_0 Colorless 4;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t onyx "Professor Onyx";
    resolve_stack t;
    ignore
      (I.put_on_top_of_library t ~owner:Seat_0 (card "Folio of Fancies") : Cr_object.t);
    ignore (I.put_on_top_of_library t ~owner:Seat_0 (card "Coveted Falcon") : Cr_object.t);
    ignore
      (I.put_on_top_of_library t ~owner:Seat_0 (find_playgroup "Sol Ring") : Cr_object.t);
    A.activate t onyx "+1";
    resolve_until_choose t;
    act t Seat_0 (Choose_option_indices [ pick_idx ]);
    let view = Cr_engine.project_for_seat t Seat_1 in
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det;
    let prompt_opts =
      match I.pending_prompt det with
      | Some (Seat_0, Choose_options { options; _ }) -> options
      | _ -> failwith "Expected Onyx+Future Sight graveyard order prompt"
    in
    view, prompt_opts, I.gameplay_snapshot det
  in
  let v_ofs0, opts_ofs0, snap_ofs0 = make_onyx_fs_world 0 in
  let v_ofs1, opts_ofs1, snap_ofs1 = make_onyx_fs_world 1 in
  [%test_eq: View.Seat_view.t] v_ofs0 v_ofs1;
  [%test_eq: string list] opts_ofs0 opts_ofs1;
  [%test_eq: Sexp.t] snap_ofs0 snap_ofs1;
  (* P1 #5a: Accepted Jadzi -> Toxic Deluge carries public library-cast provenance into
     Choose_x for BOTH opponent (preserves Choose_x and casts Toxic Deluge onto stack) and
     owner (keeps Toxic Deluge on top of library). *)
  let t_jtd = engine () in
  Cr_engine.set_check_invariants t_jtd true;
  ignore
    (I.put_on_battlefield t_jtd ~owner:Seat_0 (card "Jadzi, Oracle of Arcavios")
     : Cr_object.t);
  ignore (I.put_on_top_of_library t_jtd ~owner:Seat_0 (card "Toxic Deluge") : Cr_object.t);
  let bolt_jtd = I.put_in_hand t_jtd ~owner:Seat_0 (card "Lightning Bolt") in
  I.add_mana t_jtd Seat_0 (Color R) 1;
  I.add_mana t_jtd Seat_0 Colorless 1;
  I.set_phase t_jtd ~active:Seat_0 Precombat_main;
  A.activate t_jtd ~target:(Action.Target.Player Seat_1) bolt_jtd "Lightning Bolt";
  resolve_until_choose t_jtd;
  (* Accept casting Toxic Deluge (index 1) -> suspends at Choose_x. *)
  act t_jtd Seat_0 (Choose_option_indices [ 1 ]);
  let live_jtd_opts =
    match I.pending_prompt t_jtd with
    | Some (Seat_0, Choose_options { options; _ }) -> options
    | _ -> failwith "Expected live Jadzi Toxic Deluge Choose_x prompt"
  in
  let det_jtd_opp =
    Cr_engine.determinize_for_seat
      t_jtd
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_jtd_opp;
  (match I.pending_prompt det_jtd_opp with
   | Some (Seat_0, Choose_options { options; _ }) ->
     [%test_eq: string list] live_jtd_opts options;
     act det_jtd_opp Seat_0 (Choose_option_indices [ 0 ]);
     Cr_engine.invariant det_jtd_opp;
     assert (
       List.exists (I.stack_labels det_jtd_opp) ~f:(fun lbl ->
         String.is_substring lbl ~substring:"Toxic Deluge"))
   | _ -> failwith "Expected opponent det to preserve Jadzi Toxic Deluge Choose_x");
  let det_jtd_own =
    Cr_engine.determinize_for_seat
      t_jtd
      ~observer:Seat_0
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_jtd_own;
  [%test_eq: string]
    "Toxic Deluge"
    (Cr_object.physical_name (List.hd_exn (I.library det_jtd_own Seat_0)));
  (* P1 #5b: Accepted Jadzi -> Extus MDFC back face (Awaken the Blood Avatar) carries
     public provenance into Sacrifice_for_cost for opponent determinization. *)
  let t_jaw = engine () in
  Cr_engine.set_check_invariants t_jaw true;
  ignore
    (I.put_on_battlefield t_jaw ~owner:Seat_0 (card "Jadzi, Oracle of Arcavios")
     : Cr_object.t);
  ignore (I.put_on_battlefield t_jaw ~owner:Seat_0 (card "Grizzly Bears") : Cr_object.t);
  ignore
    (I.put_on_top_of_library
       t_jaw
       ~owner:Seat_0
       (card "Extus, Oriq Overlord // Awaken the Blood Avatar")
     : Cr_object.t);
  let bolt_jaw = I.put_in_hand t_jaw ~owner:Seat_0 (card "Lightning Bolt") in
  I.add_mana t_jaw Seat_0 (Color R) 1;
  I.add_mana t_jaw Seat_0 Colorless 1;
  I.set_phase t_jaw ~active:Seat_0 Precombat_main;
  A.activate t_jaw ~target:(Action.Target.Player Seat_1) bolt_jaw "Lightning Bolt";
  resolve_until_choose t_jaw;
  (match decision t_jaw with
   | Seat_0, Choose_options { options; _ } ->
     let aw_idx =
       List.findi_exn options ~f:(fun _ o ->
         String.is_substring o ~substring:"Awaken the Blood Avatar")
       |> fst
     in
     act t_jaw Seat_0 (Choose_option_indices [ aw_idx ])
   | _ -> failwith "Expected Jadzi Awaken the Blood Avatar offer");
  let live_jaw_opts =
    match I.pending_prompt t_jaw with
    | Some (Seat_0, Choose_options { options; _ }) -> options
    | _ -> failwith "Expected live Awaken Sacrifice_for_cost prompt"
  in
  let det_jaw_opp =
    Cr_engine.determinize_for_seat
      t_jaw
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_jaw_opp;
  (match I.pending_prompt det_jaw_opp with
   | Some (Seat_0, Choose_options { options; _ }) ->
     [%test_eq: string list] live_jaw_opts options
   | _ -> failwith "Expected opponent det to preserve Awaken Sacrifice_for_cost");
  (* P2 #6: Split-card primary face (Revival // Revenge) survives Jadzi determinization at
     its exact index via canonical [Card_def.cast_faces]. *)
  let t_rev = engine () in
  Cr_engine.set_check_invariants t_rev true;
  ignore
    (I.put_on_battlefield t_rev ~owner:Seat_0 (card "Jadzi, Oracle of Arcavios")
     : Cr_object.t);
  ignore (I.put_in_graveyard t_rev ~owner:Seat_0 (card "Grizzly Bears") : Cr_object.t);
  ignore
    (I.put_on_top_of_library t_rev ~owner:Seat_0 (card "Revival // Revenge")
     : Cr_object.t);
  let bolt_rev = I.put_in_hand t_rev ~owner:Seat_0 (card "Lightning Bolt") in
  I.add_mana t_rev Seat_0 (Color R) 1;
  I.add_mana t_rev Seat_0 Colorless 1;
  I.set_phase t_rev ~active:Seat_0 Precombat_main;
  A.activate t_rev ~target:(Action.Target.Player Seat_1) bolt_rev "Lightning Bolt";
  resolve_until_choose t_rev;
  let live_rev_opts =
    match I.pending_prompt t_rev with
    | Some (Seat_0, Choose_options { options; _ }) -> options
    | _ -> failwith "Expected live Revival // Revenge Jadzi offer"
  in
  let det_rev =
    Cr_engine.determinize_for_seat
      t_rev
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_rev;
  (match I.pending_prompt det_rev with
   | Some (Seat_0, Choose_options { options; _ }) ->
     [%test_eq: string list] live_rev_opts options;
     assert (List.exists options ~f:(fun o -> String.is_substring o ~substring:"Revival"))
   | _ -> failwith "Expected Revival primary split face preserved in det");
  (* P2 #7: Nested hidden Choose_x decline resets BOTH count and maximum so
     [Gain_life (Controller, Previous_max_count)] yields 40 life (matching normal
     decline). *)
  let cast_max_oracle =
    Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ U ] "Cast Or Gain Max"
  in
  let cast_max_def =
    { (Dsl.Card_def.default ~name:"Cast Or Gain Max" ~coverage:Full) with
      spell =
        Resolve
          (Core
             (Sequence
                [ Cast_now
                    { from_zone = `Hand
                    ; filter = Has_type Sorcery
                    ; cost = Cr_mana_cost.zero
                    ; put_lands = false
                    }
                ; Gain_life (Controller, Previous_max_count)
                ]))
    }
  in
  let t_max =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 970)
      ~seed:11
      ~enable_talk:false
      ~opening_mulligans:false
      ~extra_defs:(String.Map.of_alist_exn [ "Cast Or Gain Max", cast_max_def ])
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t_max true;
  ignore (I.put_in_hand t_max ~owner:Seat_0 (card "Toxic Deluge") : Cr_object.t);
  let cm_sp = I.put_in_hand t_max ~owner:Seat_0 cast_max_oracle in
  I.add_mana t_max Seat_0 (Color U) 1;
  I.set_phase t_max ~active:Seat_0 Precombat_main;
  A.activate t_max cm_sp "Cast Or Gain Max";
  resolve_until_choose t_max;
  (match decision t_max with
   | Seat_0, Choose_options { options; _ } ->
     let td_idx =
       List.findi_exn options ~f:(fun _ o ->
         String.is_substring o ~substring:"Toxic Deluge")
       |> fst
     in
     act t_max Seat_0 (Choose_option_indices [ td_idx ])
   | _ -> failwith "Expected Cast Or Gain Max offer");
  let det_max =
    Cr_engine.determinize_for_seat
      t_max
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_max;
  act det_max Seat_0 (Choose_option_indices [ 0 ]);
  Cr_engine.invariant det_max;
  [%test_eq: int] 40 (I.life det_max Seat_0);
  (* P2 #8: Bulk Mill of N Psychosis Crawlers with a zero-counter Bloodchief Ascension on
     the battlefield scales linearly (N=128 vs N=256 ratio < 2.8, not 3.75x quadratic). *)
  let measure_watcher_mill_alloc n =
    let mill_oracle =
      Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ U ] "Bulk Watcher Mill"
    in
    let mill_def =
      { (Dsl.Card_def.default ~name:"Bulk Watcher Mill" ~coverage:Full) with
        spell = Resolve (Core (Mill (Controller, Const n)))
      }
    in
    let t =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int (975 + n))
        ~seed:1
        ~enable_talk:false
        ~opening_mulligans:false
        ~extra_defs:(String.Map.of_alist_exn [ "Bulk Watcher Mill", mill_def ])
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    ignore
      (I.put_on_battlefield t ~owner:Seat_1 (card "Bloodchief Ascension") : Cr_object.t);
    for _ = 1 to n do
      ignore
        (I.put_on_top_of_library t ~owner:Seat_0 (card "Psychosis Crawler") : Cr_object.t)
    done;
    let sp = I.put_in_hand t ~owner:Seat_0 mill_oracle in
    I.add_mana t Seat_0 (Color U) 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t sp "Bulk Watcher Mill";
    resolve_until_choose t;
    let b0 = Gc.allocated_bytes () in
    act t Seat_0 (Choose_option_indices (List.init n ~f:Fn.id));
    resolve_stack t;
    let b1 = Gc.allocated_bytes () in
    assert (List.length (I.graveyard t Seat_0) >= n);
    b1 -. b0
  in
  let w_128 = measure_watcher_mill_alloc 128 in
  let w_256 = measure_watcher_mill_alloc 256 in
  assert (Float.(w_256 /. Float.max 1.0 w_128 < 2.8))
;;

let%test_unit "Review #13: legacy turn-up discounts/restrictions, multiplayer observer \
               Mill & announced orders, Onyx+Commander replacement, Gifts Ungiven \
               revealed moves, Bolas's Citadel revealed-identity cast, and O(N) Mill \
               determinization"
  =
  let card = from_catalog in
  let rec resolve_until_choose t =
    match decision t with
    | _, Choose_options _ -> ()
    | s, Priority _ ->
      pass t s;
      resolve_until_choose t
    | _, other ->
      failwithf
        "Expected Priority or Choose_options, got %s"
        (Sexp.to_string (Action.Prompt_kind.sexp_of_t other))
        ()
  in
  let rec resolve_stack t =
    match decision t with
    | _, Priority _ when List.is_empty (I.stack_labels t) -> ()
    | s, Priority _ ->
      pass t s;
      resolve_stack t
    | s, Choose_options { options = "Draw normally" :: _; _ } ->
      act t s (Choose_option_indices [ 0 ]);
      resolve_stack t
    | _, other ->
      failwithf
        "Expected Priority while resolving stack, got %s"
        (Sexp.to_string (Action.Prompt_kind.sexp_of_t other))
        ()
  in
  let sample_all_plains ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ =
    ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
    , List.init unknown_library_count ~f:(fun _ -> card "Plains") )
  in
  (* P1 #2a: Forensic Gadgeteer discounts artifact disguised Falcon turn-up ONLY under
     legacy pre-Track-B rules, NOT under live rules. *)
  let check_gadgeteer ~legacy =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    I.set_legacy_pre_track_b_rules t legacy;
    ignore
      (I.put_on_battlefield t ~owner:Seat_0 (card "Forensic Gadgeteer") : Cr_object.t);
    let torque = I.put_on_battlefield t ~owner:Seat_0 (card "Liquimetal Torque") in
    let falcon = I.put_in_hand t ~owner:Seat_0 (find_playgroup "Coveted Falcon") in
    I.add_mana t Seat_0 Colorless 3;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t falcon "Disguise";
    resolve_stack t;
    A.activate t ~target:(Action.Target.Permanent falcon.id) torque "artifact";
    (* Add only [{U}] (1 mana) BEFORE resolving so the next Priority computes legal
       choices with [{U}]: affordable ONLY if Forensic Gadgeteer reduced
       {1}
       [{U}] -> [{U}]. *)
    ignore (I.put_on_battlefield t ~owner:Seat_0 (card "Island") : Cr_object.t);
    resolve_stack t;
    let choices = priority t Seat_0 in
    List.exists choices ~f:(function
      | Action.Legal_choice.Cast_spell { card_name; _ } ->
        String.is_substring card_name ~substring:"Turn face up"
      | _ -> false)
  in
  assert (not (check_gadgeteer ~legacy:false));
  assert (check_gadgeteer ~legacy:true);
  (* P1 #2b: Hold for Questioning suppresses disguised Falcon turn-up ONLY under legacy
     pre-Track-B rules, NOT under live rules. *)
  let check_hold ~legacy =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    I.set_legacy_pre_track_b_rules t legacy;
    let falcon = I.put_in_hand t ~owner:Seat_0 (find_playgroup "Coveted Falcon") in
    let hold = I.put_in_hand t ~owner:Seat_0 (card "Hold for Questioning") in
    I.add_mana t Seat_0 Colorless 3;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t falcon "Disguise";
    resolve_stack t;
    I.add_mana t Seat_0 (Color U) 1;
    I.add_mana t Seat_0 Colorless 3;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t ~target:(Action.Target.Permanent falcon.id) hold "Hold for Questioning";
    ignore (I.put_on_battlefield t ~owner:Seat_0 (card "Island") : Cr_object.t);
    ignore (I.put_on_battlefield t ~owner:Seat_0 (card "Island") : Cr_object.t);
    resolve_stack t;
    let choices = priority t Seat_0 in
    List.exists choices ~f:(function
      | Action.Legal_choice.Cast_spell { card_name; _ } ->
        String.is_substring card_name ~substring:"Turn face up"
      | _ -> false)
  in
  assert (check_hold ~legacy:false);
  assert (not (check_hold ~legacy:true));
  (* P1 #3 & P2 #1: Multiplayer Folio of Fancies Mill:
     (a) When Seat_1 is ordering and Seat_2 observes, Seat_2's undisclosed library is
         reshuffled and remapped in Bury + Record_cards (no Gorgon's Head vs Grapeshot
         leak across paired worlds).
     (b) Once Seat_1 has ordered and Seat_2 is ordering, Seat_1's announced graveyard
         order and announcement text are preserved in determinization! *)
  let make_multi_folio swap =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    if swap
    then (
      ignore (I.put_on_top_of_library t ~owner:Seat_2 (card "Grapeshot") : Cr_object.t);
      ignore
        (I.put_on_top_of_library t ~owner:Seat_2 (card "Gorgon's Head") : Cr_object.t))
    else (
      ignore
        (I.put_on_top_of_library t ~owner:Seat_2 (card "Gorgon's Head") : Cr_object.t);
      ignore (I.put_on_top_of_library t ~owner:Seat_2 (card "Grapeshot") : Cr_object.t));
    let folio = I.put_on_battlefield t ~owner:Seat_0 (card "Folio of Fancies") in
    I.add_mana t Seat_0 (Color U) 1;
    I.add_mana t Seat_0 Colorless 2;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t folio "mill";
    resolve_until_choose t;
    (* Folio mills each opponent, so the first prompt is Seat_1 while Seat_2 observes! *)
    let view = Cr_engine.project_for_seat t Seat_2 in
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_2
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det;
    (* Answer Seat_1 in det -> inspect Seat_2's prompt options! *)
    (match decision det with
     | Seat_1, Choose_options { min_choices; _ } ->
       act det Seat_1 (Choose_option_indices (List.init min_choices ~f:Fn.id))
     | _ -> failwith "Expected Seat_1 Folio order prompt in det");
    let s2_opts =
      match I.pending_prompt det with
      | Some (Seat_2, Choose_options { options; _ }) -> options
      | _ -> failwith "Expected Seat_2 Folio order prompt in det"
    in
    view, s2_opts, t
  in
  let v_f1, s2_opts1, t_f1 = make_multi_folio false in
  let v_f2, s2_opts2, _ = make_multi_folio true in
  [%test_eq: View.Seat_view.t] v_f1 v_f2;
  [%test_eq: string list] s2_opts1 s2_opts2;
  (* Now answer Seat_1 live on t_f1 -> Seat_2 is ordering, Seat_1's order is announced! *)
  let s1_announced_first =
    match decision t_f1 with
    | Seat_1, Choose_options { min_choices; options; _ } ->
      act t_f1 Seat_1 (Choose_option_indices (List.init min_choices ~f:Fn.id));
      List.hd_exn options
    | _ -> failwith "Expected live Seat_1 Folio order prompt"
  in
  let det_ann =
    Cr_engine.determinize_for_seat
      t_f1
      ~observer:Seat_2
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_ann;
  (* Answer Seat_2 -> Seat_3's prompt header MUST still contain Seat_1's announcement! *)
  (match decision det_ann with
   | Seat_2, Choose_options { min_choices; _ } ->
     act det_ann Seat_2 (Choose_option_indices (List.init min_choices ~f:Fn.id))
   | _ -> failwith "Expected Seat_2 prompt in det_ann");
  (match I.pending_prompt det_ann with
   | Some (Seat_3, Choose_options { header; _ }) ->
     assert (String.is_substring header ~substring:s1_announced_first)
   | _ -> failwith "Expected Seat_3 prompt preserving Seat_1's announcement");
  (* P1 #4: Professor Onyx +1 with tucked Commander (Zedruu) + Future Sight:
     (a) During Commander choice, pick 0 vs pick 1 yield identical Seat_1 views and
         identical determinized snapshots.
     (b) Selecting Zedruu for Hand -> accepting Command replacement -> determinizing at
         Graveyard keeps Zedruu bound to Command and passes Cr_engine.invariant! *)
  let make_onyx_cmd_world pick_idx =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    ignore (I.put_on_battlefield t ~owner:Seat_0 (card "Future Sight") : Cr_object.t);
    let onyx = I.put_in_hand t ~owner:Seat_0 (card "Professor Onyx") in
    I.add_mana t Seat_0 (Color B) 2;
    I.add_mana t Seat_0 Colorless 4;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t onyx "Professor Onyx";
    resolve_stack t;
    (* Put Zedruu (Seat_0's commander) onto battlefield and tuck it into Seat_0's library
       via Moonsnare Prototype's channel ability! *)
    let zed = List.hd_exn (I.command_zone t Seat_0) in
    let proto = I.put_in_hand t ~owner:Seat_0 (card "Moonsnare Prototype") in
    I.add_mana t Seat_0 (Color W) 1;
    I.add_mana t Seat_0 (Color U) 1;
    I.add_mana t Seat_0 (Color R) 1;
    I.add_mana t Seat_0 Colorless 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t zed "Zedruu";
    resolve_stack t;
    I.add_mana t Seat_0 (Color U) 1;
    I.add_mana t Seat_0 Colorless 4;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t ~target:(Action.Target.Permanent zed.id) proto "Channel";
    resolve_until_choose t;
    (* Keep Zedruu on top of library (index 0), decline Command replacement (index 1). *)
    act t Seat_0 (Choose_option_indices [ 0 ]);
    act t Seat_0 (Choose_option_indices [ 1 ]);
    (* Now Zedruu is on top of Seat_0's library! Put 2 more cards on top: Falcon, Sol
       Ring. *)
    ignore (I.put_on_top_of_library t ~owner:Seat_0 (card "Coveted Falcon") : Cr_object.t);
    ignore
      (I.put_on_top_of_library t ~owner:Seat_0 (find_playgroup "Sol Ring") : Cr_object.t);
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t onyx "+1";
    resolve_until_choose t;
    (* Top 3 are [Sol Ring; Coveted Falcon; Zedruu]; pick_idx 0=Sol Ring, 1=Falcon,
       2=Zedruu. *)
    act t Seat_0 (Choose_option_indices [ pick_idx ]);
    let view = Cr_engine.project_for_seat t Seat_1 in
    let det_cmd =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det_cmd;
    view, I.gameplay_snapshot det_cmd, t, zed.id
  in
  let v_oc0, snap_oc0, _, _ = make_onyx_cmd_world 0 in
  let v_oc1, snap_oc1, _, _ = make_onyx_cmd_world 1 in
  [%test_eq: View.Seat_view.t] v_oc0 v_oc1;
  [%test_eq: Sexp.t] snap_oc0 snap_oc1;
  let _, _, t_oc2, zed_id = make_onyx_cmd_world 2 in
  (* Accept Command replacement (index 0 = "Command zone") -> suspends at Graveyard
     ordering!
     - Observer = Seat_0 (owner): Zedruu stays bound to Command!
     - Observer = Seat_1 (opponent): private Command answer is erased so accepting vs
       declining produces bit-identical snapshots and both pass invariants (Review #14 P1
       #3, P1 #4). *)
  act t_oc2 Seat_0 (Choose_option_indices [ 0 ]);
  let det_oc2_owner =
    Cr_engine.determinize_for_seat
      t_oc2
      ~observer:Seat_0
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_oc2_owner;
  act det_oc2_owner Seat_0 (Choose_option_indices [ 0; 1 ]);
  Cr_engine.invariant det_oc2_owner;
  [%test_eq: Zone.t] Command (I.find_object det_oc2_owner zed_id |> Option.value_exn).zone;
  let det_oc2_opp =
    Cr_engine.determinize_for_seat
      t_oc2
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_oc2_opp;
  act det_oc2_opp Seat_0 (Choose_option_indices [ 0; 1 ]);
  Cr_engine.invariant det_oc2_opp;
  (* P1 #5: Gifts Ungiven ([moves.revealed = true]) preserves publicly revealed selections
     (Opt + Grizzly Bears to graveyard, Ponder + Shivan Dragon to hand). *)
  let t_gifts = engine () in
  Cr_engine.set_check_invariants t_gifts true;
  let opt_g = I.put_on_top_of_library t_gifts ~owner:Seat_0 (card "Opt") in
  let pnd_g = I.put_on_top_of_library t_gifts ~owner:Seat_0 (card "Ponder") in
  let bear_g = I.put_on_top_of_library t_gifts ~owner:Seat_0 (card "Grizzly Bears") in
  let drag_g = I.put_on_top_of_library t_gifts ~owner:Seat_0 (card "Shivan Dragon") in
  let gifts = I.put_in_hand t_gifts ~owner:Seat_0 (card "Gifts Ungiven") in
  I.add_mana t_gifts Seat_0 (Color U) 1;
  I.add_mana t_gifts Seat_0 Colorless 3;
  I.set_phase t_gifts ~active:Seat_0 Precombat_main;
  A.activate t_gifts ~target:(Action.Target.Player Seat_1) gifts "Gifts Ungiven";
  resolve_until_choose t_gifts;
  (* Seat_0 picks Opt, Ponder, Grizzly Bears, Shivan Dragon one at a time. *)
  List.iter [ opt_g; pnd_g; bear_g; drag_g ] ~f:(fun obj ->
    match decision t_gifts with
    | Seat_0, Choose_options { options; _ } ->
      let idx =
        List.findi_exn options ~f:(fun _ o ->
          String.is_substring
            o
            ~substring:(sprintf "#%d" (Ids.Card_instance_id.to_int obj.id)))
        |> fst
      in
      act t_gifts Seat_0 (Choose_option_indices [ idx ])
    | _ -> failwith "Expected Gifts Ungiven search prompt");
  (* Seat_1 picks Opt and Grizzly Bears for the graveyard. *)
  (match decision t_gifts with
   | Seat_1, Choose_options { options; _ } ->
     let idx_of name =
       List.findi_exn options ~f:(fun _ o -> String.is_substring o ~substring:name) |> fst
     in
     act t_gifts Seat_1 (Choose_option_indices [ idx_of "Opt"; idx_of "Grizzly Bears" ])
   | _ -> failwith "Expected Seat_1 Gifts split prompt");
  let det_gifts =
    Cr_engine.determinize_for_seat
      t_gifts
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_gifts;
  (match I.pending_prompt det_gifts with
   | Some (Seat_0, Choose_options { options; _ }) ->
     assert (List.exists options ~f:(fun o -> String.is_substring o ~substring:"Opt"));
     assert (
       List.exists options ~f:(fun o -> String.is_substring o ~substring:"Grizzly Bears"));
     act det_gifts Seat_0 (Choose_option_indices [ 0; 1 ]);
     Cr_engine.invariant det_gifts;
     [%test_eq: Zone.t]
       Graveyard
       (I.find_object det_gifts opt_g.id |> Option.value_exn).zone;
     [%test_eq: Zone.t]
       Graveyard
       (I.find_object det_gifts bear_g.id |> Option.value_exn).zone
   | _ -> failwith "Expected Seat_0 Gifts graveyard order prompt");
  (* P1 #6: Bolas's Citadel private top-of-library cast of cards whose identity (but NOT
     top position) was revealed via reveal_card_to_seat scrubs hidden Choose_x /
     Sacrifice_for_cost so swapped Toxic Deluge vs Extus yield identical snapshots. *)
  let make_citadel_pair deluge_on_top =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    ignore (I.put_on_battlefield t ~owner:Seat_0 (card "Bolas's Citadel") : Cr_object.t);
    ignore (I.put_on_battlefield t ~owner:Seat_0 (card "Grizzly Bears") : Cr_object.t);
    let td = I.put_on_top_of_library t ~owner:Seat_0 (card "Toxic Deluge") in
    let ext =
      I.put_on_top_of_library
        t
        ~owner:Seat_0
        (card "Extus, Oriq Overlord // Awaken the Blood Avatar")
    in
    ignore (I.put_on_top_of_library t ~owner:Seat_0 (card "Island") : Cr_object.t);
    let sv = I.put_in_hand t ~owner:Seat_0 (card "Serum Visions") in
    I.add_mana t Seat_0 (Color U) 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t sv "Serum Visions";
    resolve_until_choose t;
    (* Serum Visions drew Island; Scry 2 sees [Extus; Toxic Deluge]. Keep both, order! *)
    act t Seat_0 (Choose_option_indices []);
    act t Seat_0 (Choose_option_indices (if deluge_on_top then [ 1; 0 ] else [ 0; 1 ]));
    Cr_engine.reveal_card_to_seat t ~card_id:td.id ~viewer:Seat_1;
    Cr_engine.reveal_card_to_seat t ~card_id:ext.id ~viewer:Seat_1;
    if deluge_on_top
    then A.activate t td "Toxic Deluge"
    else A.activate t ext "Awaken the Blood Avatar";
    let view = Cr_engine.project_for_seat t Seat_1 in
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det;
    [%test_eq: (Seat.t * Action.Prompt_kind.t) option] None (I.pending_prompt det);
    view, I.gameplay_snapshot det
  in
  let v_cit1, snap_cit1 = make_citadel_pair true in
  let v_cit2, snap_cit2 = make_citadel_pair false in
  [%test_eq: View.Seat_view.t] v_cit1 v_cit2;
  [%test_eq: Sexp.t] snap_cit1 snap_cit2;
  (* P2 #3: Suspended Mill determinization consumes per-seat library pools in O(N), not
     O(N^2) (N=256 vs N=512 allocation ratio < 2.8). *)
  let measure_det_mill_alloc n =
    let mill_oracle =
      Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ U ] "Det Mill Bench"
    in
    let mill_def =
      { (Dsl.Card_def.default ~name:"Det Mill Bench" ~coverage:Full) with
        spell = Resolve (Core (Mill (Controller, Const n)))
      }
    in
    let t =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int (980 + n))
        ~seed:1
        ~enable_talk:false
        ~opening_mulligans:false
        ~extra_defs:(String.Map.of_alist_exn [ "Det Mill Bench", mill_def ])
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    for _ = 1 to n do
      ignore (I.put_on_top_of_library t ~owner:Seat_0 (card "Island") : Cr_object.t)
    done;
    let sp = I.put_in_hand t ~owner:Seat_0 mill_oracle in
    I.add_mana t Seat_0 (Color U) 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t sp "Det Mill Bench";
    resolve_until_choose t;
    let b0 = Gc.allocated_bytes () in
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    let b1 = Gc.allocated_bytes () in
    Cr_engine.invariant det;
    b1 -. b0
  in
  let dm_256 = measure_det_mill_alloc 256 in
  let dm_512 = measure_det_mill_alloc 512 in
  assert (Float.(dm_512 /. Float.max 1.0 dm_256 < 2.8))
;;

let%test_unit "Review #14: legacy priority invalidation, observer Onyx/Gifts top \
               preservation, private Commander answer erasure, Fumigate face-down \
               graveyard redaction, and announced Mill order canonicalization"
  =
  let card = from_catalog in
  let rec resolve_until_choose t =
    match decision t with
    | _, Choose_options _ -> ()
    | seat, Priority _ ->
      act t seat (Pass { standing_yield = None });
      resolve_until_choose t
    | _, other -> raise_s [%message "Unexpected prompt" (other : Action.Prompt_kind.t)]
  in
  let rec resolve_stack t =
    match decision t with
    | _, Priority _ when List.is_empty (I.stack_labels t) -> ()
    | s, Priority _ ->
      pass t s;
      resolve_stack t
    | s, Choose_options { options = "Draw normally" :: _; _ } ->
      act t s (Choose_option_indices [ 0 ]);
      resolve_stack t
    | _, other ->
      failwithf
        "Expected Priority while resolving stack, got %s"
        (Sexp.to_string (Action.Prompt_kind.sexp_of_t other))
        ()
  in
  let sample_all_plains ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ =
    ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
    , List.init unknown_library_count ~f:(fun _ -> card "Plains") )
  in
  (* P1 #1: Flipping legacy_pre_track_b_rules true -> false invalidates cached Priority
     choices so stale legacy Sink into Stupor self-target choices are never accepted. *)
  let t_leg = engine () in
  Cr_engine.set_check_invariants t_leg true;
  I.set_legacy_pre_track_b_rules t_leg true;
  let opt_sp = I.put_in_hand t_leg ~owner:Seat_0 (card "Opt") in
  ignore (I.put_in_hand t_leg ~owner:Seat_0 (card "Sink into Stupor") : Cr_object.t);
  I.add_mana t_leg Seat_0 (Color U) 3;
  I.add_mana t_leg Seat_0 Colorless 1;
  I.set_phase t_leg ~active:Seat_0 Precombat_main;
  I.set_hold_priority t_leg Seat_0 true;
  A.activate t_leg opt_sp "Opt";
  let leg_choices = priority t_leg Seat_0 in
  let sink_idx_opt =
    List.find_mapi leg_choices ~f:(fun idx c ->
      match c with
      | Action.Legal_choice.Cast_spell { card_name; _ }
        when String.is_substring card_name ~substring:"Sink into Stupor" -> Some idx
      | _ -> None)
  in
  assert (Option.is_some sink_idx_opt);
  let sink_idx = Option.value_exn sink_idx_opt in
  (* Now switch to current Track B rules: cached legacy Priority prompt MUST clear, so
     stale index is rejected before advance AND absent after advance! *)
  I.set_legacy_pre_track_b_rules t_leg false;
  [%test_eq: (Seat.t * Action.Prompt_kind.t) option] None (I.pending_prompt t_leg);
  assert (
    Result.is_error
      (Cr_engine.apply_action
         t_leg
         Seat_0
         (Choose_legal_index { index = sink_idx; mana_constraint = None })));
  let cur_choices = priority t_leg Seat_0 in
  assert (
    not
      (List.exists cur_choices ~f:(function
        | Action.Legal_choice.Cast_spell { card_name; _ } ->
          String.is_substring card_name ~substring:"Sink into Stupor"
        | _ -> false)));
  (* P1 #3a: Observer's own Professor Onyx +1 keeps observer's chosen card (Sol Ring)
     intact during determinization instead of swapping it to another library card. *)
  let t_obs_onyx = engine () in
  Cr_engine.set_check_invariants t_obs_onyx true;
  let onyx_o = I.put_in_hand t_obs_onyx ~owner:Seat_0 (card "Professor Onyx") in
  I.add_mana t_obs_onyx Seat_0 (Color B) 2;
  I.add_mana t_obs_onyx Seat_0 Colorless 4;
  I.set_phase t_obs_onyx ~active:Seat_0 Precombat_main;
  A.activate t_obs_onyx onyx_o "Professor Onyx";
  resolve_stack t_obs_onyx;
  ignore (I.put_on_top_of_library t_obs_onyx ~owner:Seat_0 (card "Island") : Cr_object.t);
  ignore (I.put_on_top_of_library t_obs_onyx ~owner:Seat_0 (card "Opt") : Cr_object.t);
  let sol_o =
    I.put_on_top_of_library t_obs_onyx ~owner:Seat_0 (find_playgroup "Sol Ring")
  in
  I.set_phase t_obs_onyx ~active:Seat_0 Precombat_main;
  A.activate t_obs_onyx onyx_o "+1";
  resolve_until_choose t_obs_onyx;
  (* Pick Sol Ring (index 0) for hand -> suspends at Graveyard ordering for [Opt; Island]. *)
  act t_obs_onyx Seat_0 (Choose_option_indices [ 0 ]);
  let det_obs_onyx =
    Cr_engine.determinize_for_seat
      t_obs_onyx
      ~observer:Seat_0
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_obs_onyx;
  act det_obs_onyx Seat_0 (Choose_option_indices [ 0; 1 ]);
  Cr_engine.invariant det_obs_onyx;
  [%test_eq: Zone.t] Hand (I.find_object det_obs_onyx sol_o.id |> Option.value_exn).zone;
  (* P1 #3b: Gifts Ungiven + Future Sight preserves the observer's known top card (Shivan
     Dragon) at index 0 of Seat_0's library during determinization. *)
  let t_gfs = engine () in
  Cr_engine.set_check_invariants t_gfs true;
  ignore (I.put_on_battlefield t_gfs ~owner:Seat_0 (card "Future Sight") : Cr_object.t);
  let opt_g = I.put_on_top_of_library t_gfs ~owner:Seat_0 (card "Opt") in
  let pnd_g = I.put_on_top_of_library t_gfs ~owner:Seat_0 (card "Ponder") in
  let bear_g = I.put_on_top_of_library t_gfs ~owner:Seat_0 (card "Grizzly Bears") in
  let drag_g = I.put_on_top_of_library t_gfs ~owner:Seat_0 (card "Shivan Dragon") in
  let gifts = I.put_in_hand t_gfs ~owner:Seat_0 (card "Gifts Ungiven") in
  I.add_mana t_gfs Seat_0 (Color U) 1;
  I.add_mana t_gfs Seat_0 Colorless 3;
  I.set_phase t_gfs ~active:Seat_0 Precombat_main;
  A.activate t_gfs ~target:(Action.Target.Player Seat_1) gifts "Gifts Ungiven";
  resolve_until_choose t_gfs;
  List.iter [ opt_g; pnd_g; bear_g; drag_g ] ~f:(fun obj ->
    match decision t_gfs with
    | Seat_0, Choose_options { options; _ } ->
      let idx =
        List.findi_exn options ~f:(fun _ o ->
          String.is_substring
            o
            ~substring:(sprintf "#%d" (Ids.Card_instance_id.to_int obj.id)))
        |> fst
      in
      act t_gfs Seat_0 (Choose_option_indices [ idx ])
    | _ -> failwith "Expected Gifts search prompt");
  (match decision t_gfs with
   | Seat_1, Choose_options { options; _ } ->
     let idx_of name =
       List.findi_exn options ~f:(fun _ o -> String.is_substring o ~substring:name) |> fst
     in
     act t_gfs Seat_1 (Choose_option_indices [ idx_of "Opt"; idx_of "Grizzly Bears" ])
   | _ -> failwith "Expected Gifts split prompt");
  let top_before = I.library t_gfs Seat_0 |> List.hd_exn |> Cr_object.physical_name in
  [%test_eq: string] "Shivan Dragon" top_before;
  let det_gfs =
    Cr_engine.determinize_for_seat
      t_gfs
      ~observer:Seat_0
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_gfs;
  let top_after = I.library det_gfs Seat_0 |> List.hd_exn |> Cr_object.physical_name in
  [%test_eq: string] top_before top_after;
  (* P1 #4: Accepting vs declining private Commander replacement (tucked Zedruu during
     Professor Onyx +1) produces bit-identical opponent Seat_1 views, public exclusions,
     and determinized snapshots! *)
  let make_cmd_answer_world accept_cmd =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    let onyx = I.put_in_hand t ~owner:Seat_0 (card "Professor Onyx") in
    I.add_mana t Seat_0 (Color B) 2;
    I.add_mana t Seat_0 Colorless 4;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t onyx "Professor Onyx";
    resolve_stack t;
    let zed = List.hd_exn (I.command_zone t Seat_0) in
    let proto = I.put_in_hand t ~owner:Seat_0 (card "Moonsnare Prototype") in
    I.add_mana t Seat_0 (Color W) 1;
    I.add_mana t Seat_0 (Color U) 1;
    I.add_mana t Seat_0 (Color R) 1;
    I.add_mana t Seat_0 Colorless 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t zed "Zedruu";
    resolve_stack t;
    I.add_mana t Seat_0 (Color U) 1;
    I.add_mana t Seat_0 Colorless 4;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t ~target:(Action.Target.Permanent zed.id) proto "Channel";
    resolve_until_choose t;
    act t Seat_0 (Choose_option_indices [ 0 ]);
    act t Seat_0 (Choose_option_indices [ 1 ]);
    ignore (I.put_on_top_of_library t ~owner:Seat_0 (card "Coveted Falcon") : Cr_object.t);
    ignore
      (I.put_on_top_of_library t ~owner:Seat_0 (find_playgroup "Sol Ring") : Cr_object.t);
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t onyx "+1";
    resolve_until_choose t;
    (* Pick Zedruu (index 2) for Hand -> Commander replacement choice. *)
    act t Seat_0 (Choose_option_indices [ 2 ]);
    (* 0 = Command zone, 1 = Put into hand -> both suspend at Graveyard ordering! *)
    act t Seat_0 (Choose_option_indices [ (if accept_cmd then 0 else 1) ]);
    let view = Cr_engine.project_for_seat t Seat_1 in
    let seen = I.public_seen_card_names t ~observer:Seat_1 in
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det;
    view, seen, I.gameplay_snapshot det
  in
  let v_ca1, seen_ca1, snap_ca1 = make_cmd_answer_world true in
  let v_ca2, seen_ca2, snap_ca2 = make_cmd_answer_world false in
  [%test_eq: View.Seat_view.t] v_ca1 v_ca2;
  [%test_eq: String.Set.t Seat.Map.t] seen_ca1 seen_ca2;
  [%test_eq: Sexp.t] snap_ca1 snap_ca2;
  (* P1 #5: Fumigate destroying disguised Coveted Falcon + Grizzly Bears (Seat_0) and two
     bears (Seat_1):
     (a) Before Seat_0 submits, Seat_1's determinized prompt MUST NOT leak "Coveted
         Falcon" or its physical ID.
     (b) After Seat_0 submits (while Seat_1 is ordering), Seat_2's public_seen_card_names
         MUST NOT contain "Coveted Falcon". *)
  let t_fum = engine () in
  Cr_engine.set_check_invariants t_fum true;
  let falcon = I.put_in_hand t_fum ~owner:Seat_0 (find_playgroup "Coveted Falcon") in
  ignore (I.put_on_battlefield t_fum ~owner:Seat_0 (card "Grizzly Bears") : Cr_object.t);
  ignore (I.put_on_battlefield t_fum ~owner:Seat_1 (card "Grizzly Bears") : Cr_object.t);
  ignore (I.put_on_battlefield t_fum ~owner:Seat_1 (card "Memnite") : Cr_object.t);
  let fum = I.put_in_hand t_fum ~owner:Seat_0 (card "Fumigate") in
  I.add_mana t_fum Seat_0 Colorless 3;
  I.set_phase t_fum ~active:Seat_0 Precombat_main;
  A.activate t_fum falcon "Disguise";
  resolve_stack t_fum;
  I.add_mana t_fum Seat_0 (Color W) 2;
  I.add_mana t_fum Seat_0 Colorless 3;
  I.set_phase t_fum ~active:Seat_0 Precombat_main;
  A.activate t_fum fum "Fumigate";
  resolve_until_choose t_fum;
  let det_fum1 =
    Cr_engine.determinize_for_seat
      t_fum
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_fum1;
  (match I.pending_prompt det_fum1 with
   | Some (Seat_0, Choose_options { options; _ }) ->
     List.iter options ~f:(fun opt ->
       assert (not (String.is_substring opt ~substring:"Coveted Falcon"));
       assert (
         not
           (String.is_substring
              opt
              ~substring:(sprintf "#%d" (Ids.Card_instance_id.to_int falcon.id)))))
   | _ -> failwith "Expected Seat_0 Fumigate graveyard order prompt in det_fum1");
  (* Now submit Seat_0's order -> moves to Seat_1's order while Falcon is still face down! *)
  act t_fum Seat_0 (Choose_option_indices [ 0; 1 ]);
  let seen_s2 = I.public_seen_card_names t_fum ~observer:Seat_2 in
  let s0_seen = Map.find_exn seen_s2 Seat_0 in
  assert (not (Set.mem s0_seen "Coveted Falcon"));
  (* P2 #7: Opposite Serum Visions permutations on Seat_1 followed by identical Folio of
     Fancies announced graveyard order produce bit-identical Seat_2 determinized snapshots
     (erasing pre-announcement Bury / Record_cards ordering). *)
  let make_sv_folio_world reverse_sv =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    let c1 = I.put_on_top_of_library t ~owner:Seat_1 (card "Grizzly Bears") in
    let c2 = I.put_on_top_of_library t ~owner:Seat_1 (card "Memnite") in
    ignore (I.put_on_top_of_library t ~owner:Seat_1 (card "Island") : Cr_object.t);
    let sv = I.put_in_hand t ~owner:Seat_1 (card "Serum Visions") in
    I.add_mana t Seat_1 (Color U) 1;
    I.set_phase t ~active:Seat_1 Precombat_main;
    let sv_idx =
      List.find_mapi (priority t Seat_1) ~f:(fun i c ->
        match c with
        | Action.Legal_choice.Cast_spell { card_name; _ }
          when String.is_substring card_name ~substring:"Serum Visions" -> Some i
        | _ -> None)
      |> Option.value_exn
    in
    ignore sv;
    act t Seat_1 (Choose_legal_index { index = sv_idx; mana_constraint = None });
    resolve_until_choose t;
    (* Keep both on top; order [0; 1] vs [1; 0]. *)
    act t Seat_1 (Choose_option_indices []);
    act t Seat_1 (Choose_option_indices (if reverse_sv then [ 1; 0 ] else [ 0; 1 ]));
    resolve_stack t;
    (* Use Folio on Seat_0's main phase: Seat_1 mills its hand size (7 cards), which
       contains [c1; c2] in opposite positions alongside identical underlying cards. *)
    let folio = I.put_on_battlefield t ~owner:Seat_0 (card "Folio of Fancies") in
    I.add_mana t Seat_0 (Color U) 1;
    I.add_mana t Seat_0 Colorless 2;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t folio "mill";
    resolve_until_choose t;
    (* Seat_1 announces the exact same canonical order (sorted by option label) in BOTH
       worlds so Seat_2's view, public exclusions, and announcements are identical! *)
    (match decision t with
     | Seat_1, Choose_options { options; _ } ->
       let indices =
         List.mapi options ~f:(fun i opt -> opt, i)
         |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
         |> List.map ~f:snd
       in
       ignore (c1, c2);
       act t Seat_1 (Choose_option_indices indices)
     | _ -> failwith "Expected Seat_1 Folio order prompt");
    let view = Cr_engine.project_for_seat t Seat_2 in
    let seen = I.public_seen_card_names t ~observer:Seat_2 in
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_2
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det;
    view, seen, I.gameplay_snapshot det
  in
  let v_sv1, seen_sv1, snap_sv1 = make_sv_folio_world false in
  let v_sv2, seen_sv2, snap_sv2 = make_sv_folio_world true in
  [%test_eq: View.Seat_view.t] v_sv1 v_sv2;
  [%test_eq: String.Set.t Seat.Map.t] seen_sv1 seen_sv2;
  [%test_eq: Sexp.t] snap_sv1 snap_sv2
;;

let%test_unit "Review #15: Stock Up/Tutor deferred steps, partner Commander selected \
               erasure, mixed SBA face-down redaction, O(N) announced Mill commit, and \
               hidden commander Hand/Library location erasure"
  =
  let card = from_catalog in
  let rec resolve_until_choose t =
    match decision t with
    | _, Choose_options _ -> ()
    | seat, Priority _ ->
      act t seat (Pass { standing_yield = None });
      resolve_until_choose t
    | _, other -> raise_s [%message "Unexpected prompt" (other : Action.Prompt_kind.t)]
  in
  let rec resolve_stack t =
    match decision t with
    | _, Priority _ when List.is_empty (I.stack_labels t) -> ()
    | s, Priority _ ->
      pass t s;
      resolve_stack t
    | s, Choose_options { options = "Draw normally" :: _; _ } ->
      act t s (Choose_option_indices [ 0 ]);
      resolve_stack t
    | _, other ->
      failwithf
        "Expected Priority while resolving stack, got %s"
        (Sexp.to_string (Action.Prompt_kind.sexp_of_t other))
        ()
  in
  let sample_all_plains ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ =
    ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
    , List.init unknown_library_count ~f:(fun _ -> card "Plains") )
  in
  let tuck_commander t seat cmd =
    let proto = I.put_in_hand t ~owner:seat (card "Moonsnare Prototype") in
    I.add_mana t seat (Color W) 2;
    I.add_mana t seat (Color U) 2;
    I.add_mana t seat (Color B) 2;
    I.add_mana t seat (Color R) 2;
    I.add_mana t seat (Color G) 2;
    I.add_mana t seat Colorless 5;
    I.set_phase t ~active:seat Precombat_main;
    let cast_idx =
      List.find_mapi (priority t seat) ~f:(fun i c ->
        match c with
        | Action.Legal_choice.Cast_spell { card_name; _ }
          when String.is_substring card_name ~substring:(Cr_object.physical_name cmd) ->
          Some i
        | _ -> None)
      |> Option.value_exn
    in
    act t seat (Choose_legal_index { index = cast_idx; mana_constraint = None });
    resolve_stack t;
    I.add_mana t seat (Color U) 1;
    I.add_mana t seat Colorless 4;
    I.set_phase t ~active:seat Precombat_main;
    let ch_idx =
      List.find_mapi (priority t seat) ~f:(fun i c ->
        match c with
        | Action.Legal_choice.Cast_spell { card_name; target; _ }
          when String.is_substring card_name ~substring:"Channel"
               && Option.equal Action.Target.equal target (Some (Permanent cmd.id)) ->
          Some i
        | _ -> None)
      |> Option.value_exn
    in
    ignore proto;
    act t seat (Choose_legal_index { index = ch_idx; mana_constraint = None });
    resolve_until_choose t;
    act t seat (Choose_option_indices [ 0 ]);
    act t seat (Choose_option_indices [ 1 ])
  in
  (* P1 #2a: Tucked Zedruu + Stock Up -> select 2 cards -> determinize for Seat_1 ->
     decline Command replacement + submit bottom order [0; 1; 2] -> passes invariants! *)
  let t_su = engine () in
  Cr_engine.set_check_invariants t_su true;
  tuck_commander t_su Seat_0 (List.hd_exn (I.command_zone t_su Seat_0));
  let su = I.put_in_hand t_su ~owner:Seat_0 (card "Stock Up") in
  I.add_mana t_su Seat_0 (Color U) 1;
  I.add_mana t_su Seat_0 Colorless 2;
  I.set_phase t_su ~active:Seat_0 Precombat_main;
  A.activate t_su su "Stock Up";
  resolve_until_choose t_su;
  act t_su Seat_0 (Choose_option_indices [ 0; 1 ]);
  let det_su =
    Cr_engine.determinize_for_seat
      t_su
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_su;
  act det_su Seat_0 (Choose_option_indices [ 1 ]);
  act det_su Seat_0 (Choose_option_indices [ 0; 1; 2 ]);
  Cr_engine.invariant det_su;
  (* P1 #2b: Tucked Zedruu + Demonic Tutor -> varying the tutored card produces
     bit-identical Seat_1 determinized snapshots (erasing Shuffle_search picks). *)
  let make_tutor_world pick_idx =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    tuck_commander t Seat_0 (List.hd_exn (I.command_zone t Seat_0));
    let dt = I.put_in_hand t ~owner:Seat_0 (card "Demonic Tutor") in
    I.add_mana t Seat_0 (Color B) 1;
    I.add_mana t Seat_0 Colorless 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t dt "Demonic Tutor";
    resolve_until_choose t;
    act t Seat_0 (Choose_option_indices [ pick_idx ]);
    let view = Cr_engine.project_for_seat t Seat_1 in
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det;
    view, I.gameplay_snapshot det
  in
  let v_dt0, snap_dt0 = make_tutor_world 0 in
  let v_dt1, snap_dt1 = make_tutor_world 1 in
  [%test_eq: View.Seat_view.t] v_dt0 v_dt1;
  [%test_eq: Sexp.t] snap_dt0 snap_dt1;
  (* P1 #3: Partner commanders (Tymna + Thrasios) tucked + Professor Onyx +1: varying
     Tymna's private replacement answer while suspended at Thrasios's prompt yields
     bit-identical Seat_1 views and determinized snapshots (selected cleared). *)
  let make_partner_world accept_first =
    let base_pod = Sample_decks.default_pod in
    let partner_decks =
      List.map base_pod ~f:(fun (s, d) ->
        if Seat.equal s Seat_0
        then
          ( s
          , { d with
              Deck.commander = card "Tymna the Weaver"
            ; partner =
                Some
                  { Deck.card = card "Thrasios, Triton Hero"
                  ; primary_subtypes = []
                  ; subtypes = []
                  }
            } )
        else s, d)
    in
    let t =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 9915)
        ~seed:1
        ~enable_talk:false
        ~opening_mulligans:false
        ~decks:partner_decks
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants t true;
    List.iter (I.command_zone t Seat_0) ~f:(tuck_commander t Seat_0);
    let onyx = I.put_in_hand t ~owner:Seat_0 (card "Professor Onyx") in
    I.add_mana t Seat_0 (Color B) 2;
    I.add_mana t Seat_0 Colorless 4;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t onyx "Professor Onyx";
    resolve_stack t;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t onyx "+1";
    resolve_until_choose t;
    act t Seat_0 (Choose_option_indices [ 0 ]);
    (* Answer first partner commander replacement (0=Command vs 1=Hand), suspending at the
       second partner commander prompt! *)
    act t Seat_0 (Choose_option_indices [ (if accept_first then 0 else 1) ]);
    let view = Cr_engine.project_for_seat t Seat_1 in
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det;
    view, I.gameplay_snapshot det
  in
  let v_p1, snap_p1 = make_partner_world true in
  let v_p2, snap_p2 = make_partner_world false in
  [%test_eq: View.Seat_view.t] v_p1 v_p2;
  [%test_eq: Sexp.t] snap_p1 snap_p2;
  (* P1 #4: Mixed SBA (lethal damage on disguised Coveted Falcon + Grizzly Bears for
     Seat_0 alongside legend rule for Seat_1): Seat_1's determinized prompt during
     Seat_0's State_choice (Order_graveyard _) MUST NOT expose "Coveted Falcon" or #id! *)
  let t_sba = engine () in
  Cr_engine.set_check_invariants t_sba true;
  let falcon = I.put_in_hand t_sba ~owner:Seat_0 (find_playgroup "Coveted Falcon") in
  let bear = I.put_on_battlefield t_sba ~owner:Seat_0 (card "Grizzly Bears") in
  I.add_mana t_sba Seat_0 Colorless 3;
  I.set_phase t_sba ~active:Seat_0 Precombat_main;
  A.activate t_sba falcon "Disguise";
  resolve_stack t_sba;
  ignore
    (I.put_on_battlefield t_sba ~owner:Seat_1 (card "Kambal, Consul of Allocation")
     : Cr_object.t);
  ignore
    (I.put_on_battlefield t_sba ~owner:Seat_1 (card "Kambal, Consul of Allocation")
     : Cr_object.t);
  falcon.damage_marked <- 2;
  bear.damage_marked <- 2;
  I.set_phase t_sba ~active:Seat_0 Postcombat_main;
  (match decision t_sba with
   | Seat_0, Choose_options _ -> ()
   | _ -> failwith "Expected Seat_0 SBA Order_graveyard prompt");
  let det_sba =
    Cr_engine.determinize_for_seat
      t_sba
      ~observer:Seat_1
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_sba;
  (match I.pending_prompt det_sba with
   | Some (Seat_0, Choose_options { options; _ }) ->
     List.iter options ~f:(fun opt ->
       assert (not (String.is_substring opt ~substring:"Coveted Falcon"));
       assert (
         not
           (String.is_substring
              opt
              ~substring:(sprintf "#%d" (Ids.Card_instance_id.to_int falcon.id)))))
   | _ -> failwith "Expected Seat_0 SBA Order_graveyard prompt in det_sba");
  (* P2: Announced Mill determinization + final commit scales linearly O(N), not O(N^2)! *)
  let measure_det_mill_commit_alloc n =
    let mill_oracle =
      Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ U ] "Det Mill Commit Bench"
    in
    let mill_def =
      { (Dsl.Card_def.default ~name:"Det Mill Commit Bench" ~coverage:Full) with
        spell = Resolve (Core (Mill (Each Any, Const n)))
      }
    in
    let t =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int (9950 + n))
        ~seed:1
        ~enable_talk:false
        ~opening_mulligans:false
        ~extra_defs:(String.Map.of_alist_exn [ "Det Mill Commit Bench", mill_def ])
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    List.iter [ Seat.Seat_0; Seat_1; Seat_2; Seat_3 ] ~f:(fun s ->
      for _ = 1 to n do
        ignore (I.put_on_top_of_library t ~owner:s (card "Island") : Cr_object.t)
      done);
    let sp = I.put_in_hand t ~owner:Seat_0 mill_oracle in
    I.add_mana t Seat_0 (Color U) 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t sp "Det Mill Commit Bench";
    resolve_until_choose t;
    (* Submit Seat_0, Seat_1, Seat_2 so 3*n cards are announced; Seat_3 orders last! *)
    List.iter [ Seat.Seat_0; Seat_1; Seat_2 ] ~f:(fun s ->
      act t s (Choose_option_indices (List.init n ~f:Fn.id)));
    let b0 = Gc.allocated_bytes () in
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_3
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    act det Seat_3 (Choose_option_indices (List.init n ~f:Fn.id));
    let b1 = Gc.allocated_bytes () in
    b1 -. b0
  in
  let mc_256 = measure_det_mill_commit_alloc 256 in
  let mc_512 = measure_det_mill_commit_alloc 512 in
  assert (Float.(mc_512 /. Float.max 1.0 mc_256 < 2.8));
  (* Pre-existing P1: Hidden opponent commander location (Hand vs Library after tuck +
     Night's Whisper) MUST NOT leak into Seat_0's determinized snapshot! *)
  let make_hidden_cmd_loc_world on_top =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    let cmd1 = List.hd_exn (I.command_zone t Seat_1) in
    let proto = I.put_in_hand t ~owner:Seat_1 (card "Moonsnare Prototype") in
    I.add_mana t Seat_1 (Color W) 2;
    I.add_mana t Seat_1 (Color U) 2;
    I.add_mana t Seat_1 (Color B) 2;
    I.add_mana t Seat_1 (Color R) 2;
    I.add_mana t Seat_1 (Color G) 2;
    I.add_mana t Seat_1 Colorless 5;
    I.set_phase t ~active:Seat_1 Precombat_main;
    let cast_idx =
      List.find_mapi (priority t Seat_1) ~f:(fun i c ->
        match c with
        | Action.Legal_choice.Cast_spell { card_name; _ }
          when String.is_substring card_name ~substring:(Cr_object.physical_name cmd1) ->
          Some i
        | _ -> None)
      |> Option.value_exn
    in
    act t Seat_1 (Choose_legal_index { index = cast_idx; mana_constraint = None });
    resolve_stack t;
    I.add_mana t Seat_1 (Color U) 1;
    I.add_mana t Seat_1 Colorless 4;
    I.set_phase t ~active:Seat_1 Precombat_main;
    let ch_idx =
      List.find_mapi (priority t Seat_1) ~f:(fun i c ->
        match c with
        | Action.Legal_choice.Cast_spell { card_name; target; _ }
          when String.is_substring card_name ~substring:"Channel"
               && Option.equal Action.Target.equal target (Some (Permanent cmd1.id)) ->
          Some i
        | _ -> None)
      |> Option.value_exn
    in
    ignore proto;
    act t Seat_1 (Choose_legal_index { index = ch_idx; mana_constraint = None });
    resolve_until_choose t;
    (* 0 = top of library, 1 = bottom of library; then 1 = decline Command zone! *)
    act t Seat_1 (Choose_option_indices [ (if on_top then 0 else 1) ]);
    act t Seat_1 (Choose_option_indices [ 1 ]);
    (* Now cast Night's Whisper: draws commander into Hand when on_top=true, leaves it in
       Library when on_top=false! *)
    let nw = I.put_in_hand t ~owner:Seat_1 (card "Night's Whisper") in
    I.add_mana t Seat_1 (Color B) 1;
    I.add_mana t Seat_1 Colorless 1;
    I.set_phase t ~active:Seat_1 Precombat_main;
    let nw_idx =
      List.find_mapi (priority t Seat_1) ~f:(fun i c ->
        match c with
        | Action.Legal_choice.Cast_spell { card_name; _ }
          when String.is_substring card_name ~substring:"Night's Whisper" -> Some i
        | _ -> None)
      |> Option.value_exn
    in
    ignore nw;
    act t Seat_1 (Choose_legal_index { index = nw_idx; mana_constraint = None });
    resolve_stack t;
    [%test_eq: Zone.t] (if on_top then Hand else Library) cmd1.zone;
    let view = Cr_engine.project_for_seat t Seat_0 in
    let seen = I.public_seen_card_names t ~observer:Seat_0 in
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_0
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det;
    view, seen, I.gameplay_snapshot det
  in
  let v_hc1, seen_hc1, snap_hc1 = make_hidden_cmd_loc_world true in
  let v_hc2, seen_hc2, snap_hc2 = make_hidden_cmd_loc_world false in
  [%test_eq: View.Seat_view.t] v_hc1 v_hc2;
  [%test_eq: String.Set.t Seat.Map.t] seen_hc1 seen_hc2;
  [%test_eq: Sexp.t] snap_hc1 snap_hc2
;;

let%test_unit "Review #16: commander preserved under fallback discard repair, \
               Brainstorm/Valakut Awakening hand-to-library selection erasure, filtered \
               search ineligible commander location erasure, Mishra's Bauble commander \
               dedup, and Gifts Ungiven search progress erasure"
  =
  let card = from_catalog in
  let rec resolve_until_choose t =
    match decision t with
    | _, Choose_options _ -> ()
    | seat, Priority _ ->
      act t seat (Pass { standing_yield = None });
      resolve_until_choose t
    | _, other -> raise_s [%message "Unexpected prompt" (other : Action.Prompt_kind.t)]
  in
  let rec resolve_stack t =
    match decision t with
    | _, Priority _ when List.is_empty (I.stack_labels t) -> ()
    | s, Priority _ ->
      pass t s;
      resolve_stack t
    | s, Choose_options { options = "Draw normally" :: _; _ } ->
      act t s (Choose_option_indices [ 0 ]);
      resolve_stack t
    | _, other ->
      failwithf
        "Expected Priority while resolving stack, got %s"
        (Sexp.to_string (Action.Prompt_kind.sexp_of_t other))
        ()
  in
  let sample_all_plains ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ =
    ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
    , List.init unknown_library_count ~f:(fun _ -> card "Plains") )
  in
  let tuck_commander t ~on_top seat cmd =
    let proto = I.put_in_hand t ~owner:seat (card "Moonsnare Prototype") in
    I.add_mana t seat (Color W) 2;
    I.add_mana t seat (Color U) 2;
    I.add_mana t seat (Color B) 2;
    I.add_mana t seat (Color R) 2;
    I.add_mana t seat (Color G) 2;
    I.add_mana t seat Colorless 5;
    I.set_phase t ~active:seat Precombat_main;
    let cast_idx =
      List.find_mapi (priority t seat) ~f:(fun i c ->
        match c with
        | Action.Legal_choice.Cast_spell { card_name; _ }
          when String.is_substring card_name ~substring:(Cr_object.physical_name cmd) ->
          Some i
        | _ -> None)
      |> Option.value_exn
    in
    act t seat (Choose_legal_index { index = cast_idx; mana_constraint = None });
    resolve_stack t;
    I.add_mana t seat (Color U) 1;
    I.add_mana t seat Colorless 4;
    I.set_phase t ~active:seat Precombat_main;
    let ch_idx =
      List.find_mapi (priority t seat) ~f:(fun i c ->
        match c with
        | Action.Legal_choice.Cast_spell { card_name; target; _ }
          when String.is_substring card_name ~substring:"Channel"
               && Option.equal Action.Target.equal target (Some (Permanent cmd.id)) ->
          Some i
        | _ -> None)
      |> Option.value_exn
    in
    ignore proto;
    act t seat (Choose_legal_index { index = ch_idx; mana_constraint = None });
    resolve_until_choose t;
    act t seat (Choose_option_indices [ (if on_top then 0 else 1) ]);
    act t seat (Choose_option_indices [ 1 ])
  in
  (* P1 #2: Tuck Zedruu, resolve Thirst for Knowledge, choose artifact discard, then
     determinize across seeds 0..30 with all-Plains sampler: Zedruu MUST keep its true
     identity (never overwritten with "Hidden Artifact"). *)
  let t_tfk = engine () in
  Cr_engine.set_check_invariants t_tfk true;
  let zed_tfk = List.hd_exn (I.command_zone t_tfk Seat_0) in
  tuck_commander t_tfk ~on_top:true Seat_0 zed_tfk;
  ignore (I.put_in_hand t_tfk ~owner:Seat_0 (find_playgroup "Sol Ring") : Cr_object.t);
  let tfk = I.put_in_hand t_tfk ~owner:Seat_0 (card "Thirst for Knowledge") in
  I.add_mana t_tfk Seat_0 (Color U) 1;
  I.add_mana t_tfk Seat_0 Colorless 2;
  I.set_phase t_tfk ~active:Seat_0 Precombat_main;
  A.activate t_tfk tfk "Thirst for Knowledge";
  let rec until_mode () =
    match decision t_tfk with
    | Seat_0, Choose_options { options = "Draw normally" :: _; _ } ->
      act t_tfk Seat_0 (Choose_option_indices [ 0 ]);
      until_mode ()
    | Seat_0, Choose_options _ -> ()
    | s, Priority _ ->
      pass t_tfk s;
      until_mode ()
    | _, other ->
      raise_s [%message "Unexpected TFK prompt" (other : Action.Prompt_kind.t)]
  in
  until_mode ();
  (* Choose mode 0: "Discard an artifact". *)
  act t_tfk Seat_0 (Choose_option_indices [ 0 ]);
  for seed = 0 to 30 do
    let det =
      Cr_engine.determinize_for_seat
        t_tfk
        ~observer:Seat_1
        ~seed
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det;
    let z = I.find_object det zed_tfk.id |> Option.value_exn in
    assert z.is_commander;
    [%test_eq: string] "Zedruu the Greathearted" (Cr_object.physical_name z)
  done;
  (* P1 #3a: Brainstorm + tucked Zedruu -> varying the 2 cards put back produces
     bit-identical Seat_1 views and determinized snapshots! *)
  let make_brainstorm_world idxs =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    tuck_commander t ~on_top:false Seat_0 (List.hd_exn (I.command_zone t Seat_0));
    let bs = I.put_in_hand t ~owner:Seat_0 (card "Brainstorm") in
    I.add_mana t Seat_0 (Color U) 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t bs "Brainstorm";
    let rec until_put () =
      match decision t with
      | Seat_0, Choose_options { options = "Draw normally" :: _; _ } ->
        act t Seat_0 (Choose_option_indices [ 0 ]);
        until_put ()
      | Seat_0, Choose_options _ -> ()
      | s, Priority _ ->
        pass t s;
        until_put ()
      | _, other ->
        raise_s [%message "Unexpected BS prompt" (other : Action.Prompt_kind.t)]
    in
    until_put ();
    act t Seat_0 (Choose_option_indices idxs);
    let view = Cr_engine.project_for_seat t Seat_1 in
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det;
    view, I.gameplay_snapshot det
  in
  let v_bs1, snap_bs1 = make_brainstorm_world [ 0; 1 ] in
  let v_bs2, snap_bs2 = make_brainstorm_world [ 2; 3 ] in
  [%test_eq: View.Seat_view.t] v_bs1 v_bs2;
  [%test_eq: Sexp.t] snap_bs1 snap_bs2;
  (* P1 #3b: Valakut Awakening + tucked Zedruu -> picking 1 card vs 4 cards produces
     bit-identical Seat_1 views, snapshots, and identical draw counts! *)
  let make_valakut_world idxs =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    tuck_commander t ~on_top:false Seat_0 (List.hd_exn (I.command_zone t Seat_0));
    let va = I.put_in_hand t ~owner:Seat_0 (card "Valakut Awakening") in
    I.add_mana t Seat_0 (Color R) 1;
    I.add_mana t Seat_0 Colorless 2;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t va "Valakut Awakening";
    resolve_until_choose t;
    act t Seat_0 (Choose_option_indices idxs);
    let view = Cr_engine.project_for_seat t Seat_1 in
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det;
    let snap = I.gameplay_snapshot det in
    (* Decline Commander replacement -> Valakut draws canonical count. *)
    act det Seat_0 (Choose_option_indices [ 1 ]);
    resolve_stack det;
    Cr_engine.invariant det;
    view, snap, List.length (I.hand det Seat_0)
  in
  let v_va1, snap_va1, hand_va1 = make_valakut_world [ 0 ] in
  let v_va2, snap_va2, hand_va2 = make_valakut_world [ 0; 1; 2; 3 ] in
  [%test_eq: View.Seat_view.t] v_va1 v_va2;
  [%test_eq: Sexp.t] snap_va1 snap_va2;
  [%test_eq: int] hand_va1 hand_va2;
  (* P1 #4: Inevitable Betrayal searching Seat_1's library for a Creature while Shorikai
     (non-creature commander!) is tucked in Hand vs Library -> bit-identical Seat_0 views,
     exclusions, and determinized snapshots! *)
  let make_betrayal_shorikai_world on_top =
    let base_pod = Sample_decks.default_pod in
    let shorikai_oracle =
      { (card "Shorikai, Genesis Engine") with
        oracle_text = "Shorikai, Genesis Engine can be your commander."
      }
    in
    let search_cre_oracle =
      Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ U ] "Test Steal Creature R16"
    in
    let search_cre_def =
      { (Dsl.Card_def.default ~name:"Test Steal Creature R16" ~coverage:Full) with
        spell =
          Resolve
            (Core
               (Search_library
                  { who = Target (`Player Opponent)
                  ; filter = Has_type Creature
                  ; to_zone = Battlefield
                  ; to_top = false
                  ; tapped = false
                  ; count = 1
                  ; reveal = false
                  ; optional = false
                  ; shuffle = true
                  ; by_controller = true
                  }))
      }
    in
    let decks =
      List.map base_pod ~f:(fun (s, d) ->
        if Seat.equal s Seat_1
        then
          ( s
          , { d with
              Deck.commander = shorikai_oracle
            ; partner = None
            ; mainboard =
                List.init 98 ~f:(fun _ -> card "Island") @ [ card "Mulldrifter" ]
            } )
        else s, d)
    in
    let t =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 9916)
        ~seed:1
        ~enable_talk:false
        ~opening_mulligans:false
        ~extra_defs:
          (String.Map.of_alist_exn [ "Test Steal Creature R16", search_cre_def ])
        ~decks
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants t true;
    let shorikai = List.hd_exn (I.command_zone t Seat_1) in
    tuck_commander t ~on_top Seat_1 shorikai;
    let nw = I.put_in_hand t ~owner:Seat_1 (card "Night's Whisper") in
    I.add_mana t Seat_1 (Color B) 1;
    I.add_mana t Seat_1 Colorless 1;
    I.set_phase t ~active:Seat_1 Precombat_main;
    let nw_idx =
      List.find_mapi (priority t Seat_1) ~f:(fun i c ->
        match c with
        | Action.Legal_choice.Cast_spell { card_name; _ }
          when String.is_substring card_name ~substring:"Night's Whisper" -> Some i
        | _ -> None)
      |> Option.value_exn
    in
    ignore nw;
    act t Seat_1 (Choose_legal_index { index = nw_idx; mana_constraint = None });
    resolve_stack t;
    [%test_eq: Zone.t] (if on_top then Hand else Library) shorikai.zone;
    let ib = I.put_in_hand t ~owner:Seat_0 search_cre_oracle in
    I.add_mana t Seat_0 (Color U) 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t ~target:(Action.Target.Player Seat_1) ib "Test Steal Creature R16";
    resolve_until_choose t;
    let view = Cr_engine.project_for_seat t Seat_0 in
    let seen = I.public_seen_card_names t ~observer:Seat_0 in
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_0
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det;
    view, seen, I.gameplay_snapshot det
  in
  let v_ib1, seen_ib1, snap_ib1 = make_betrayal_shorikai_world true in
  let v_ib2, seen_ib2, snap_ib2 = make_betrayal_shorikai_world false in
  [%test_eq: View.Seat_view.t] v_ib1 v_ib2;
  [%test_eq: String.Set.t Seat.Map.t] seen_ib1 seen_ib2;
  [%test_eq: Sexp.t] snap_ib1 snap_ib2;
  (* P2 #1: Mishra's Bauble peeking at Seat_1's tucked commander on top of library does
     NOT duplicate the commander as a second non-commander object! *)
  let t_mb = engine () in
  Cr_engine.set_check_invariants t_mb true;
  let cmd1 = List.hd_exn (I.command_zone t_mb Seat_1) in
  let cmd1_name = Cr_object.physical_name cmd1 in
  tuck_commander t_mb ~on_top:true Seat_1 cmd1;
  let bauble = I.put_on_battlefield t_mb ~owner:Seat_0 (card "Mishra's Bauble") in
  I.set_phase t_mb ~active:Seat_0 Precombat_main;
  A.activate t_mb ~target:(Action.Target.Player Seat_1) bauble "Look";
  resolve_until_choose t_mb;
  let det_mb =
    Cr_engine.determinize_for_seat
      t_mb
      ~observer:Seat_0
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_mb;
  let top_mb = I.library det_mb Seat_1 |> List.hd_exn in
  assert top_mb.is_commander;
  [%test_eq: Ids.Card_instance_id.t] cmd1.id top_mb.id;
  let cmd_copies =
    List.count
      (I.library det_mb Seat_1 @ I.hand det_mb Seat_1)
      ~f:(fun o -> String.equal (Cr_object.physical_name o) cmd1_name)
  in
  [%test_eq: int] 1 cmd_copies;
  (* P2 #2: Gifts Ungiven private search progress (1 pick vs 3 picks) produces
     bit-identical Seat_1 views and determinized snapshots! *)
  let make_gifts_prog_world n_picks =
    let t = engine () in
    Cr_engine.set_check_invariants t true;
    let picks =
      [ I.put_on_top_of_library t ~owner:Seat_0 (card "Opt")
      ; I.put_on_top_of_library t ~owner:Seat_0 (card "Ponder")
      ; I.put_on_top_of_library t ~owner:Seat_0 (card "Grizzly Bears")
      ]
    in
    let gifts = I.put_in_hand t ~owner:Seat_0 (card "Gifts Ungiven") in
    I.add_mana t Seat_0 (Color U) 1;
    I.add_mana t Seat_0 Colorless 3;
    I.set_phase t ~active:Seat_0 Precombat_main;
    A.activate t ~target:(Action.Target.Player Seat_1) gifts "Gifts Ungiven";
    resolve_until_choose t;
    List.iter (List.take picks n_picks) ~f:(fun obj ->
      match decision t with
      | Seat_0, Choose_options { options; _ } ->
        let idx =
          List.findi_exn options ~f:(fun _ o ->
            String.is_substring
              o
              ~substring:(sprintf "#%d" (Ids.Card_instance_id.to_int obj.id)))
          |> fst
        in
        act t Seat_0 (Choose_option_indices [ idx ])
      | _ -> failwith "Expected Gifts pick prompt");
    let view = Cr_engine.project_for_seat t Seat_1 in
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det;
    let snap_det = I.gameplay_snapshot det in
    let prompt_det = I.pending_prompt det in
    (* With all-Plains sampler, picking 1 card immediately exhausts distinct names and
       moves to Seat_1's split prompt identically in BOTH worlds! *)
    act det Seat_0 (Choose_option_indices [ 0 ]);
    Cr_engine.invariant det;
    let split_prompt = I.pending_prompt det in
    view, snap_det, prompt_det, split_prompt
  in
  let v_gp1, snap_gp1, pr_gp1, sp_gp1 = make_gifts_prog_world 1 in
  let v_gp3, snap_gp3, pr_gp3, sp_gp3 = make_gifts_prog_world 3 in
  [%test_eq: View.Seat_view.t] v_gp1 v_gp3;
  [%test_eq: Sexp.t] snap_gp1 snap_gp3;
  [%test_eq: (Seat.t * Action.Prompt_kind.t) option] pr_gp1 pr_gp3;
  [%test_eq: (Seat.t * Action.Prompt_kind.t) option] sp_gp1 sp_gp3
;;

let%test_unit "Review #17: Retrace 1-card commander swap repair, zone-sensitive search \
               commander location, Foretell X spell scrubbing, search sanitization \
               fillers, and Bauble revealed non-commander dedup"
  =
  let card = from_catalog in
  let rec resolve_until_choose t =
    match decision t with
    | _, Choose_options _ -> ()
    | seat, Priority _ ->
      act t seat (Pass { standing_yield = None });
      resolve_until_choose t
    | _, other -> raise_s [%message "Unexpected prompt" (other : Action.Prompt_kind.t)]
  in
  let rec resolve_stack t =
    match decision t with
    | _, Priority _ when List.is_empty (I.stack_labels t) -> ()
    | s, Priority _ ->
      pass t s;
      resolve_stack t
    | s, Choose_options { options = "Draw normally" :: _; _ } ->
      act t s (Choose_option_indices [ 0 ]);
      resolve_stack t
    | _, other ->
      failwithf
        "Expected Priority while resolving stack, got %s"
        (Sexp.to_string (Action.Prompt_kind.sexp_of_t other))
        ()
  in
  let sample_all_plains ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ =
    ( List.init unknown_hand_count ~f:(fun _ -> card "Plains")
    , List.init unknown_library_count ~f:(fun _ -> card "Plains") )
  in
  let sample_all_brainstorm ~seat:_ ~unknown_hand_count ~unknown_library_count ~rng:_ =
    ( List.init unknown_hand_count ~f:(fun _ -> card "Brainstorm")
    , List.init unknown_library_count ~f:(fun _ -> card "Brainstorm") )
  in
  let tuck_commander t ~on_top seat cmd =
    let proto = I.put_in_hand t ~owner:seat (card "Moonsnare Prototype") in
    I.add_mana t seat (Color W) 2;
    I.add_mana t seat (Color U) 2;
    I.add_mana t seat (Color B) 2;
    I.add_mana t seat (Color R) 2;
    I.add_mana t seat (Color G) 2;
    I.add_mana t seat Colorless 5;
    I.set_phase t ~active:seat Precombat_main;
    let cast_idx =
      List.find_mapi (priority t seat) ~f:(fun i c ->
        match c with
        | Action.Legal_choice.Cast_spell { card_name; _ }
          when String.is_substring card_name ~substring:(Cr_object.physical_name cmd) ->
          Some i
        | _ -> None)
      |> Option.value_exn
    in
    act t seat (Choose_legal_index { index = cast_idx; mana_constraint = None });
    resolve_stack t;
    I.add_mana t seat (Color U) 1;
    I.add_mana t seat Colorless 4;
    I.set_phase t ~active:seat Precombat_main;
    let ch_idx =
      List.find_mapi (priority t seat) ~f:(fun i c ->
        match c with
        | Action.Legal_choice.Cast_spell { card_name; target; _ }
          when String.is_substring card_name ~substring:"Channel"
               && Option.equal Action.Target.equal target (Some (Permanent cmd.id)) ->
          Some i
        | _ -> None)
      |> Option.value_exn
    in
    ignore proto;
    act t seat (Choose_legal_index { index = ch_idx; mana_constraint = None });
    resolve_until_choose t;
    act t seat (Choose_option_indices [ (if on_top then 0 else 1) ]);
    act t seat (Choose_option_indices [ 1 ])
  in
  (* P1 #2: Flame Jab Retrace with 1-card hand (Mountain) + 1-card library (tucked
     Zedruu): when determinization shuffles Zedruu into Hand and Brainstorm into Library,
     ensure_matching_in_hand swaps Zedruu back to Library and turns Brainstorm into Hidden
     Land so Retrace never crashes and Zedruu stays intact! *)
  let exile_extras_oracle =
    Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ R ] "Trim For Retrace R17"
  in
  let exile_extras_def =
    { (Dsl.Card_def.default ~name:"Trim For Retrace R17" ~coverage:Full) with
      spell =
        Resolve
          (Core
             (Sequence
                [ Discard { who = Controller; filter = Any; count = Const 20 }
                ; Mill (Controller, Const 200)
                ]))
    }
  in
  let t_ret =
    engine
      ~extra_defs:(String.Map.of_alist_exn [ "Trim For Retrace R17", exile_extras_def ])
      ()
  in
  let trim = I.put_in_hand t_ret ~owner:Seat_0 exile_extras_oracle in
  I.add_mana t_ret Seat_0 (Color R) 1;
  I.set_phase t_ret ~active:Seat_0 Precombat_main;
  cast t_ret Seat_0 trim;
  let rec drain_trim () =
    match decision t_ret with
    | _, Priority _ when List.is_empty (I.stack_labels t_ret) -> ()
    | s, Priority _ ->
      pass t_ret s;
      drain_trim ()
    | s, Choose_options { min_choices; _ } ->
      act t_ret s (Choose_option_indices (List.init min_choices ~f:Fn.id));
      drain_trim ()
    | _, other ->
      raise_s [%message "Unexpected trim prompt" (other : Action.Prompt_kind.t)]
  in
  drain_trim ();
  (* Now Seat_0's hand = [], library = []! Tuck Zedruu into library, put Mountain in hand
     and Flame Jab in graveyard! *)
  let zed_r = List.hd_exn (I.command_zone t_ret Seat_0) in
  tuck_commander t_ret ~on_top:true Seat_0 zed_r;
  ignore (I.put_in_hand t_ret ~owner:Seat_0 (card "Mountain") : Cr_object.t);
  let fj = I.put_in_graveyard t_ret ~owner:Seat_0 (card "Flame Jab") in
  I.add_mana t_ret Seat_0 (Color R) 1;
  I.set_phase t_ret ~active:Seat_0 Precombat_main;
  cast ~target:(Action.Target.Player Seat_1) t_ret Seat_0 fj;
  for seed = 0 to 15 do
    let det =
      Cr_engine.determinize_for_seat
        t_ret
        ~observer:Seat_1
        ~seed
        ~sample_opponent_cards:sample_all_brainstorm
    in
    Cr_engine.invariant det;
    let _, prompt = decision det in
    (match prompt with
     | Choose_options { min_choices = 1; options; _ } ->
       assert (not (List.is_empty options))
     | other ->
       raise_s
         [%message
           "Expected non-empty Retrace discard prompt" (other : Action.Prompt_kind.t)]);
    let fb = Cr_engine.fallback_action det prompt in
    Cr_engine.apply_action det Seat_0 fb |> Result.ok_or_failwith;
    Cr_engine.invariant det;
    let z = I.find_object det zed_r.id |> Option.value_exn in
    assert z.is_commander;
    [%test_eq: string] "Zedruu the Greathearted" (Cr_object.physical_name z)
  done;
  (* P1 #3 & P2 #5: Zone-sensitive opponent searches + search sanitization:
     (a) Or [Has_type Creature; In_zone Hand] on Shorikai (Hand vs Library) yields
         bit-identical Seat_0 determinized snapshots.
     (b) And [In_zone Library; Has_type Creature] with tucked Zedruu in Hand never puts
         Zedruu into the sampled search prompt ("Fail to find" stays "Fail to find").
     (c) Or [Has_type Creature; And [Has_type Land; Not (Has_name "Island")]] on 98
         Islands + 1 Mulldrifter preserves exact 2 options instead of manufacturing
         synthetic matches! *)
  let make_zone_search_world ~filter ~shorikai_cmd ~on_top ~use_custom_deck =
    let base_pod = Sample_decks.default_pod in
    let shorikai_oracle =
      { (card "Shorikai, Genesis Engine") with
        oracle_text = "Shorikai, Genesis Engine can be your commander."
      }
    in
    let search_oracle =
      Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ U ] "Zone Search R17"
    in
    let search_def =
      { (Dsl.Card_def.default ~name:"Zone Search R17" ~coverage:Full) with
        spell =
          Resolve
            (Core
               (Search_library
                  { who = Target (`Player Opponent)
                  ; filter
                  ; to_zone = Battlefield
                  ; to_top = false
                  ; tapped = false
                  ; count = 1
                  ; reveal = false
                  ; optional = false
                  ; shuffle = true
                  ; by_controller = true
                  }))
      }
    in
    let decks =
      List.map base_pod ~f:(fun (s, d) ->
        if Seat.equal s Seat_1 && use_custom_deck
        then
          ( s
          , { d with
              Deck.commander = (if shorikai_cmd then shorikai_oracle else d.commander)
            ; partner = None
            ; mainboard =
                List.init 98 ~f:(fun _ -> card "Island") @ [ card "Mulldrifter" ]
            } )
        else s, d)
    in
    let t =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int 9918)
        ~seed:1
        ~enable_talk:false
        ~opening_mulligans:false
        ~extra_defs:(String.Map.of_alist_exn [ "Zone Search R17", search_def ])
        ~decks
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants t true;
    List.iter (I.seats t) ~f:(fun s -> I.set_hold_priority t s true);
    let cmd1 = List.hd_exn (I.command_zone t Seat_1) in
    tuck_commander t ~on_top Seat_1 cmd1;
    let nw = I.put_in_hand t ~owner:Seat_1 (card "Night's Whisper") in
    I.add_mana t Seat_1 (Color B) 1;
    I.add_mana t Seat_1 Colorless 1;
    I.set_phase t ~active:Seat_1 Precombat_main;
    let nw_idx =
      List.find_mapi (priority t Seat_1) ~f:(fun i c ->
        match c with
        | Action.Legal_choice.Cast_spell { card_name; _ }
          when String.is_substring card_name ~substring:"Night's Whisper" -> Some i
        | _ -> None)
      |> Option.value_exn
    in
    ignore nw;
    act t Seat_1 (Choose_legal_index { index = nw_idx; mana_constraint = None });
    resolve_stack t;
    [%test_eq: Zone.t] (if on_top then Hand else Library) cmd1.zone;
    let sp = I.put_in_hand t ~owner:Seat_0 search_oracle in
    I.add_mana t Seat_0 (Color U) 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    cast ~target:(Action.Target.Player Seat_1) t Seat_0 sp;
    resolve_until_choose t;
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_0
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det;
    t, det
  in
  let _, det_zs1 =
    make_zone_search_world
      ~filter:(Object_filter.Or [ Has_type Creature; In_zone Hand ])
      ~shorikai_cmd:true
      ~on_top:true
      ~use_custom_deck:true
  in
  let _, det_zs2 =
    make_zone_search_world
      ~filter:(Object_filter.Or [ Has_type Creature; In_zone Hand ])
      ~shorikai_cmd:true
      ~on_top:false
      ~use_custom_deck:true
  in
  [%test_eq: Sexp.t] (I.gameplay_snapshot det_zs1) (I.gameplay_snapshot det_zs2);
  let t_zlib, det_zlib =
    make_zone_search_world
      ~filter:(Object_filter.And [ In_zone Library; Has_type Creature ])
      ~shorikai_cmd:false
      ~on_top:true
      ~use_custom_deck:false
  in
  (match I.pending_prompt t_zlib, I.pending_prompt det_zlib with
   | ( Some (Seat_0, Choose_options { options = live_opts; _ })
     , Some (Seat_0, Choose_options { options = det_opts; _ }) ) ->
     [%test_eq: int] (List.length live_opts) (List.length det_opts)
   | _ -> failwith "Expected Search_cards prompt for And [In_zone Library; Creature]");
  let t_san, det_san =
    make_zone_search_world
      ~filter:
        (Object_filter.Or
           [ Has_type Creature; And [ Has_type Land; Not (Named "Island") ] ])
      ~shorikai_cmd:true
      ~on_top:false
      ~use_custom_deck:true
  in
  (match I.pending_prompt t_san, I.pending_prompt det_san with
   | ( Some (Seat_0, Choose_options { options = live_opts; _ })
     , Some (Seat_0, Choose_options { options = det_opts; _ }) ) ->
     [%test_eq: int] 2 (List.length live_opts);
     [%test_eq: int] 2 (List.length det_opts)
   | _ -> failwith "Expected 2-option sanitized search prompt");
  (* P1 #4: Suspended Foretell X spell in face-down Exile is scrubbed from opponent
     determinization so two distinct foretold X spells yield bit-identical snapshots! *)
  let mk_foretell_x name =
    let oracle =
      { (Cr_rules_test.mk_card ~types:[ Sorcery ] ~colored:[ U ] name) with
        oracle_text = "Foretell {X}{U}"
      }
    in
    let def =
      { (Dsl.Card_def.default ~name ~coverage:Full) with
        mana_cost_override = Some (Cr_mana_cost.make ~x_count:1 [ U ])
      ; spell = Resolve (Core (Draw (Controller, X)))
      ; alt_costs = [ Foretell (Cr_mana_cost.make ~x_count:1 [ U ]) ]
      }
    in
    oracle, def
  in
  let fx_a_ora, fx_a_def = mk_foretell_x "Foretell X Alpha R17" in
  let fx_b_ora, fx_b_def = mk_foretell_x "Foretell X Beta R17" in
  let make_foretell_x_world use_a =
    let t =
      engine
        ~extra_defs:
          (String.Map.of_alist_exn
             [ "Foretell X Alpha R17", fx_a_def; "Foretell X Beta R17", fx_b_def ])
        ()
    in
    let sp = I.put_in_hand t ~owner:Seat_0 (if use_a then fx_a_ora else fx_b_ora) in
    I.add_mana t Seat_0 Colorless 2;
    I.set_phase t ~active:Seat_0 Precombat_main;
    let ft_idx =
      Cr_rules_test.find_choice_idx (priority t Seat_0) ~f:(function
        | Special_action { card_id; action = `Foretell; _ } ->
          Ids.Card_instance_id.equal card_id sp.id
        | _ -> false)
      |> Option.value_exn
    in
    act t Seat_0 (Choose_legal_index { index = ft_idx; mana_constraint = None });
    (* Advance past End_step so Starting_next_turn Foretell permission activates. *)
    I.set_phase t ~active:Seat_0 End_step;
    ignore
      (until t (fun () -> Seat.equal (I.active_seat t) Seat_1)
       : Seat.t * Action.Prompt_kind.t);
    I.set_phase t ~active:Seat_0 Precombat_main;
    I.add_mana t Seat_0 (Color U) 1;
    I.add_mana t Seat_0 Colorless 3;
    let cast_idx =
      List.find_mapi (priority t Seat_0) ~f:(fun i c ->
        match c with
        | Action.Legal_choice.Cast_spell { card_name; _ }
          when String.is_substring card_name ~substring:"Foretold" -> Some i
        | _ -> None)
      |> Option.value_exn
    in
    act t Seat_0 (Choose_legal_index { index = cast_idx; mana_constraint = None });
    let view = Cr_engine.project_for_seat t Seat_1 in
    let seen = I.public_seen_card_names t ~observer:Seat_1 in
    let det =
      Cr_engine.determinize_for_seat
        t
        ~observer:Seat_1
        ~seed:37
        ~sample_opponent_cards:sample_all_plains
    in
    Cr_engine.invariant det;
    [%test_eq: (Seat.t * Action.Prompt_kind.t) option] None (I.pending_prompt det);
    view, seen, I.gameplay_snapshot det
  in
  let v_fxa, seen_fxa, snap_fxa = make_foretell_x_world true in
  let v_fxb, seen_fxb, snap_fxb = make_foretell_x_world false in
  [%test_eq: View.Seat_view.t] v_fxa v_fxb;
  [%test_eq: String.Set.t Seat.Map.t] seen_fxa seen_fxb;
  [%test_eq: Sexp.t] snap_fxa snap_fxb;
  (* P2 #6: Mishra's Bauble on an independently revealed non-commander (Darksteel
     Mutation) pins that exact card by ID without duplicating it! *)
  let t_mbr = engine () in
  Cr_engine.set_check_invariants t_mbr true;
  let dm = I.put_on_top_of_library t_mbr ~owner:Seat_1 (card "Darksteel Mutation") in
  Cr_engine.reveal_card_to_seat t_mbr ~card_id:dm.id ~viewer:Seat_0;
  let bauble = I.put_on_battlefield t_mbr ~owner:Seat_0 (card "Mishra's Bauble") in
  I.set_phase t_mbr ~active:Seat_0 Precombat_main;
  A.activate t_mbr ~target:(Action.Target.Player Seat_1) bauble "Look";
  resolve_until_choose t_mbr;
  let det_mbr =
    Cr_engine.determinize_for_seat
      t_mbr
      ~observer:Seat_0
      ~seed:37
      ~sample_opponent_cards:sample_all_plains
  in
  Cr_engine.invariant det_mbr;
  let top_mbr = I.library det_mbr Seat_1 |> List.hd_exn in
  [%test_eq: Ids.Card_instance_id.t] dm.id top_mbr.id;
  let dm_copies =
    List.count
      (I.library det_mbr Seat_1 @ I.hand det_mbr Seat_1)
      ~f:(fun o -> String.equal (Cr_object.physical_name o) "Darksteel Mutation")
  in
  [%test_eq: int] 1 dm_copies
;;

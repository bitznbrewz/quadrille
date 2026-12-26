open! Core
open Quadrille_pod
open Quadrille_protocol

let%expect_test "Tactical_eval: self-validate all 20+ scenarios with Cr_engine invariants"
  =
  let scenarios = Tactical_eval.default_scenarios () in
  let total = List.length scenarios in
  assert (total >= 20);
  let ids = List.map scenarios ~f:Tactical_eval.Scenario.id in
  assert (List.length (List.dedup_and_sort ids ~compare:String.compare) = total);
  List.iter Tactical_eval.Category.all ~f:(fun cat ->
    let n =
      List.count scenarios ~f:(fun s ->
        Tactical_eval.Category.equal (Tactical_eval.Scenario.category s) cat)
    in
    assert (n >= 4);
    printf "%-20s %d scenarios\n" (Tactical_eval.Category.display_name cat) n);
  let failures =
    List.filter_map scenarios ~f:(fun s ->
      match Tactical_eval.Scenario.validate s with
      | Ok opt_count ->
        assert (opt_count >= 1);
        None
      | Error err -> Some err)
  in
  printf "Total scenarios: %d | Validation failures: %d\n" total (List.length failures);
  List.iter failures ~f:(printf "  FAIL: %s\n");
  [%expect
    {|
    Combo Interruption   4 scenarios
    Combat & Lethal      4 scenarios
    Stack & Removal      4 scenarios
    Political Pacts      4 scenarios
    Resource & Tempo     4 scenarios
    Total scenarios: 20 | Validation failures: 0
    |}]
;;

let%expect_test "Tactical_eval: deterministic Heuristic_agent scoreboard & repeatability" =
  let report_a = Tactical_eval.evaluate_heuristic ~persona:Politician () in
  let report_b = Tactical_eval.evaluate_heuristic ~persona:Politician () in
  assert (Tactical_eval.Report.equal report_a report_b);
  assert (report_a.legal_count = report_a.total_scenarios);
  assert (Float.equal report_a.legal_rate 1.0);
  (* Verify Sexp & Yojson round-trips *)
  let sexp_rt =
    Tactical_eval.Report.sexp_of_t report_a |> Tactical_eval.Report.t_of_sexp
  in
  assert (Tactical_eval.Report.equal report_a sexp_rt);
  let json_rt =
    Tactical_eval.Report.yojson_of_t report_a |> Tactical_eval.Report.t_of_yojson
  in
  assert (Tactical_eval.Report.equal report_a json_rt);
  (* Verify 100% legal, 100% optimal, and 0 pact violations across every persona *)
  List.iter Heuristic_agent.Persona.all ~f:(fun persona ->
    let r = Tactical_eval.evaluate_heuristic ~persona () in
    assert (r.legal_count = r.total_scenarios);
    assert (Float.equal r.legal_rate 1.0);
    assert (r.optimal_count = r.total_scenarios);
    assert (r.pact_violation_count = 0));
  (* Verify category filtering *)
  let filtered =
    Tactical_eval.evaluate_heuristic
      ~persona:Politician
      ~categories:[ Combo_interruption; Political_pacts ]
      ()
  in
  assert (filtered.total_scenarios = 8);
  assert (List.length filtered.by_category = 2);
  printf "%s\n" (Tactical_eval.Report.to_summary_string report_a);
  [%expect
    {|
    Tactical & Political Eval [heuristic:politician] (20 scenarios)
      Overall: legal 20/20 (100.0%) | optimal 20/20 (100.0%) | acceptable+ 20/20 (100.0%)
      Pacts:   honoring 100.0% (0 violations across 4 pact scenarios)
      By Category:
        Combo Interruption   legal  4/4  (100.0%) | opt  4/4  (100.0%) | acc+  4/4  (100.0%)
        Combat & Lethal      legal  4/4  (100.0%) | opt  4/4  (100.0%) | acc+  4/4  (100.0%)
        Stack & Removal      legal  4/4  (100.0%) | opt  4/4  (100.0%) | acc+  4/4  (100.0%)
        Political Pacts      legal  4/4  (100.0%) | opt  4/4  (100.0%) | acc+  4/4  (100.0%)
        Resource & Tempo     legal  4/4  (100.0%) | opt  4/4  (100.0%) | acc+  4/4  (100.0%)
    |}]
;;

let%expect_test "Tactical_eval: initial_ledger hydration & pact turn consistency" =
  let make_deal
    ~proposer
    ~counterparty
    ~kind
    ~summary
    ~turn_made
    ~expires_turn
    ~status
    ~seq
    : Table_talk.Deal_entry.t
    =
    { proposer
    ; counterparty
    ; kind
    ; summary
    ; turn_made
    ; expires_turn
    ; status
    ; created_seq = seq
    }
  in
  let deal_first =
    make_deal
      ~proposer:Seat.Seat_1
      ~counterparty:Seat.Seat_0
      ~kind:(Help_stop { target = Seat.Seat_2 })
      ~summary:"First active deal"
      ~turn_made:1
      ~expires_turn:4
      ~status:Active
      ~seq:2
  in
  let deal_second =
    make_deal
      ~proposer:Seat.Seat_3
      ~counterparty:Seat.Seat_0
      ~kind:Dont_attack_me
      ~summary:"Second active deal"
      ~turn_made:1
      ~expires_turn:3
      ~status:Active
      ~seq:3
  in
  let broken_deal =
    make_deal
      ~proposer:Seat.Seat_2
      ~counterparty:Seat.Seat_0
      ~kind:Truce
      ~summary:"Prior broken truce"
      ~turn_made:1
      ~expires_turn:3
      ~status:Broken
      ~seq:1
  in
  let expected_ledger =
    let base =
      Table_talk.Social_ledger.empty ~self:Seat.Seat_0
      |> fun l ->
      Table_talk.Social_ledger.adjust_trust l Seat.Seat_1 ~delta:0.35
      |> fun l ->
      Table_talk.Social_ledger.adjust_trust l Seat.Seat_2 ~delta:(-0.40)
      |> fun l ->
      Table_talk.Social_ledger.add_grudge l Seat.Seat_2 ~reason:"Broke Truce on T1"
    in
    { base with active_deals = [ deal_first; deal_second ]; past_deals = [ broken_deal ] }
  in
  let hydrated_agent, inspect_hydrated =
    Heuristic_agent.For_testing.create_with_ledger_inspector
      ~persona:Politician
      ~initial_ledger:expected_ledger
      ()
  in
  assert (
    Option.equal
      Table_talk.Social_ledger.equal
      (inspect_hydrated ())
      (Some expected_ledger));
  ignore
    (hydrated_agent.on_seat_assigned
       ~game_id:(Ids.Game_id.of_int 1)
       ~seat:Seat.Seat_0
       ~deck_name:"Eval"
       ~deck_primer:"Eval"
     |> Async.Deferred.peek
     |> Option.value_exn);
  let after_assign = Option.value_exn (inspect_hydrated ()) in
  assert (Table_talk.Social_ledger.equal after_assign expected_ledger);
  assert (
    List.equal
      Table_talk.Deal_entry.equal
      after_assign.active_deals
      [ deal_first; deal_second ]);
  assert (List.equal Table_talk.Deal_entry.equal after_assign.past_deals [ broken_deal ]);
  assert (
    List.equal
      [%equal: Seat.t * string]
      after_assign.grudges
      [ Seat.Seat_2, "Broke Truce on T1" ]);
  assert (
    List.equal
      [%equal: Seat.t * float]
      after_assign.trust_scores
      expected_ledger.trust_scores);
  (* Default path without ~initial_ledger remains unchanged *)
  let default_agent, inspect_default =
    Heuristic_agent.For_testing.create_with_ledger_inspector ~persona:Politician ()
  in
  assert (Option.is_none (inspect_default ()));
  ignore
    (default_agent.on_seat_assigned
       ~game_id:(Ids.Game_id.of_int 1)
       ~seat:Seat.Seat_0
       ~deck_name:"Eval"
       ~deck_primer:"Eval"
     |> Async.Deferred.peek
     |> Option.value_exn);
  assert (
    Option.equal
      Table_talk.Social_ledger.equal
      (inspect_default ())
      (Some (Table_talk.Social_ledger.empty ~self:Seat.Seat_0)));
  (* Verify all default scenarios satisfy turn consistency and inspect pact-breaker *)
  let pact_breaker_capture = ref None in
  let scenarios = Tactical_eval.default_scenarios () in
  let _report =
    Tactical_eval.evaluate
      ~evaluator_name:"turn-check"
      ~scenarios
      ~decide:(fun view prompt ledger ->
        List.iter ledger.active_deals ~f:(fun d ->
          assert (d.turn_made <= view.turn);
          assert (d.expires_turn >= view.turn));
        List.iter ledger.past_deals ~f:(fun d -> assert (d.turn_made <= view.turn));
        if not (List.is_empty ledger.past_deals)
        then pact_breaker_capture := Some (view, ledger);
        match prompt with
        | Priority _ -> Action.Pass { standing_yield = None }
        | Declare_attackers _ -> Action.Declare_attackers []
        | Declare_blockers _ -> Action.Declare_blockers []
        | Choose_options { min_choices; _ } ->
          Action.Choose_option_indices (List.init min_choices ~f:Fn.id))
      ()
  in
  let view, scenario_ledger =
    Option.value_exn
      !pact_breaker_capture
      ~message:"Expected politics_retaliate_against_pact_breaker to populate past_deals"
  in
  let active_deal = List.hd_exn scenario_ledger.active_deals in
  let past_deal = List.hd_exn scenario_ledger.past_deals in
  let grudge_seat, grudge_reason = List.hd_exn scenario_ledger.grudges in
  let speak_intent_of agent =
    ignore
      (agent.Seat_agent.on_seat_assigned
         ~game_id:view.game_id
         ~seat:view.for_seat
         ~deck_name:"Eval"
         ~deck_primer:"Eval"
       |> Async.Deferred.peek
       |> Option.value_exn);
    let reply =
      agent.speak
        ~window_id:(Ids.Talk_window_id.of_int 1)
        ~trigger:
          (Table_talk.Trigger.Deal_reply
             { proposer = Seat.Seat_2; offer_text = "Truce?"; allow_counter = false })
        ~view
        ~max_chars:240
      |> Async.Deferred.peek
      |> Option.value_exn
    in
    reply.intent
  in
  let hydrated_reply =
    speak_intent_of
      (Heuristic_agent.create ~persona:Politician ~initial_ledger:scenario_ledger ())
  in
  let unhydrated_reply =
    speak_intent_of (Heuristic_agent.create ~persona:Politician ())
  in
  printf
    "view.turn=%d active=(made=%d,exp=%d) past=(made=%d) grudge=%s:%s\n"
    view.turn
    active_deal.turn_made
    active_deal.expires_turn
    past_deal.turn_made
    (Seat.to_string grudge_seat)
    grudge_reason;
  printf
    "hydrated=%s unhydrated=%s\n"
    (Sexp.to_string ([%sexp_of: Table_talk.Deal_intent.t option] hydrated_reply))
    (Sexp.to_string ([%sexp_of: Table_talk.Deal_intent.t option] unhydrated_reply));
  [%expect
    {|
    view.turn=1 active=(made=1,exp=4) past=(made=1) grudge=Seat_2:Broke Truce on T1
    hydrated=((Decline(proposer Seat_2))) unhydrated=((Accept(proposer Seat_2)))
    |}]
;;

let%expect_test "Tactical_eval: initial_ledger normalization on mismatched or sparse seat"
  =
  (* Matching-seat ledger with custom opponent ordering is an exact identity. *)
  let matching_ledger : Table_talk.Social_ledger.t =
    { trust_scores = [ Seat.Seat_0, 0.75; Seat.Seat_3, 0.40; Seat.Seat_1, 0.20 ]
    ; threat_scores = [ Seat.Seat_1, 0.60; Seat.Seat_0, 0.10; Seat.Seat_3, 0.30 ]
    ; active_deals = []
    ; past_deals = []
    ; grudges = [ Seat.Seat_1, "custom order grudge" ]
    ; last_reconciled_seq = 5
    }
  in
  let matching_agent, inspect_matching =
    Heuristic_agent.For_testing.create_with_ledger_inspector
      ~persona:Politician
      ~initial_ledger:matching_ledger
      ()
  in
  ignore
    (matching_agent.on_seat_assigned
       ~game_id:(Ids.Game_id.of_int 1)
       ~seat:Seat.Seat_2
       ~deck_name:"Eval"
       ~deck_primer:"Eval"
     |> Async.Deferred.peek
     |> Option.value_exn);
  let matching_after = Option.value_exn (inspect_matching ()) in
  assert (Table_talk.Social_ledger.equal matching_after matching_ledger);
  (* Mismatched + sparse ledger assigned to Seat_1 strips Seat_1 and fills missing
     opponents. *)
  let deal_with_seat_0 : Table_talk.Deal_entry.t =
    { proposer = Seat.Seat_0
    ; counterparty = Seat.Seat_1
    ; kind = Truce
    ; summary = "Two-turn truce"
    ; turn_made = 1
    ; expires_turn = 3
    ; status = Active
    ; created_seq = 1
    }
  in
  let mismatched_sparse_ledger : Table_talk.Social_ledger.t =
    { trust_scores = [ Seat.Seat_1, 0.85; Seat.Seat_2, 0.30 ]
    ; threat_scores = [ Seat.Seat_3, 0.70; Seat.Seat_1, 0.90 ]
    ; active_deals = [ deal_with_seat_0 ]
    ; past_deals = []
    ; grudges = [ Seat.Seat_1, "self grudge"; Seat.Seat_2, "kept grudge" ]
    ; last_reconciled_seq = 0
    }
  in
  let agent, inspect =
    Heuristic_agent.For_testing.create_with_ledger_inspector
      ~persona:Politician
      ~initial_ledger:mismatched_sparse_ledger
      ()
  in
  ignore
    (agent.on_seat_assigned
       ~game_id:(Ids.Game_id.of_int 2)
       ~seat:Seat.Seat_1
       ~deck_name:"Eval"
       ~deck_primer:"Eval"
     |> Async.Deferred.peek
     |> Option.value_exn);
  let normalized = Option.value_exn (inspect ()) in
  (* Seat_1 stripped from trust_scores, threat_scores, and grudges *)
  assert (not (List.Assoc.mem normalized.trust_scores Seat.Seat_1 ~equal:Seat.equal));
  assert (not (List.Assoc.mem normalized.threat_scores Seat.Seat_1 ~equal:Seat.equal));
  assert (not (List.Assoc.mem normalized.grudges Seat.Seat_1 ~equal:Seat.equal));
  (* All opponents of Seat_1 present in trust_scores and threat_scores *)
  List.iter (Seat.opponents Seat.Seat_1) ~f:(fun opp ->
    assert (List.Assoc.mem normalized.trust_scores opp ~equal:Seat.equal);
    assert (List.Assoc.mem normalized.threat_scores opp ~equal:Seat.equal));
  (* Exact order & default fill verification *)
  assert (
    List.equal
      [%equal: Seat.t * float]
      normalized.trust_scores
      [ Seat.Seat_2, 0.30; Seat.Seat_3, 0.5; Seat.Seat_0, 0.5 ]);
  assert (
    List.equal
      [%equal: Seat.t * float]
      normalized.threat_scores
      [ Seat.Seat_3, 0.70; Seat.Seat_2, 0.25; Seat.Seat_0, 0.25 ]);
  assert (
    List.equal [%equal: Seat.t * string] normalized.grudges [ Seat.Seat_2, "kept grudge" ]);
  (* Broken verdict on previously missing opponent Seat_0 decrements trust instead of
     no-oping *)
  agent.on_deal_status_changed
    ~deal:{ deal_with_seat_0 with status = Broken }
    ~culprit:(Some Seat.Seat_0)
    ~reason:"Attacked through truce";
  let after_broken = Option.value_exn (inspect ()) in
  let seat_0_trust =
    List.Assoc.find_exn after_broken.trust_scores Seat.Seat_0 ~equal:Seat.equal
  in
  assert (Float.(abs (seat_0_trust -. 0.15) < 1e-9));
  assert (
    Float.(
      abs (Table_talk.Social_ledger.trust_of after_broken Seat.Seat_0 -. 0.15) < 1e-9));
  assert (not (List.Assoc.mem after_broken.trust_scores Seat.Seat_1 ~equal:Seat.equal));
  printf
    "normalized_trust=%s\nafter_broken_seat_0=%.2f grudges=%d\n"
    (Sexp.to_string ([%sexp_of: (Seat.t * float) list] normalized.trust_scores))
    seat_0_trust
    (List.length after_broken.grudges);
  [%expect
    {|
    normalized_trust=((Seat_2 0.3)(Seat_3 0.5)(Seat_0 0.5))
    after_broken_seat_0=0.15 grudges=2
    |}]
;;

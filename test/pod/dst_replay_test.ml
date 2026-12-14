open! Core
open Quadrille_protocol
open Quadrille_rules
open Quadrille_pod

let make_scripted_bargain_and_plan_agents () : (Seat.t * Seat_agent.t) list =
  let open Async in
  let make_seat_agent ~seat ~persona =
    let base = Heuristic_agent.create ~persona () in
    let proposed_once = ref false in
    let accepted_once = ref false in
    let decide ~decision_id ~tier ~view ~prompt ~retry_error =
      let%map action, meta = base.decide ~decision_id ~tier ~view ~prompt ~retry_error in
      let queued_plan =
        match prompt, action with
        | Action.Prompt_kind.Priority choices, Action.Choose_legal_index { index; _ }
          when Seat.equal seat view.active_seat
               && Phase.is_main view.phase
               && List.is_empty view.stack ->
          (match List.nth choices index with
           | Some (Action.Legal_choice.Play_land _ | Action.Legal_choice.Cast_spell _) ->
             [ Action.Turn_plan_step.Pass { standing_yield = None } ]
           | _ -> meta.queued_plan)
        | _ -> meta.queued_plan
      in
      action, { meta with queued_plan }
    in
    let speak ~window_id ~trigger ~(view : View.Seat_view.t) ~max_chars =
      match trigger with
      | Table_talk.Trigger.Attack_bargaining { attacker }
        when Seat.equal seat attacker && not !proposed_once ->
        let target =
          List.find_map view.players ~f:(fun p ->
            if p.alive && not (Seat.equal p.seat seat) then Some p.seat else None)
        in
        (match target with
         | Some tgt ->
           proposed_once := true;
           return
             { Seat_agent.Speak_result.submission =
                 Table_talk.Submission.Speak
                   { text =
                       sprintf
                         "%s, truce for two turns if you leave my board alone?"
                         (Seat.to_string tgt)
                   ; private_plan = Some "Hold removal for the archenemy."
                   }
             ; intent =
                 Some
                   (Table_talk.Deal_intent.Propose
                      { to_seat = Some tgt
                      ; kind = Table_talk.Deal_kind.Truce
                      ; summary = "Two-turn non-aggression truce"
                      ; duration_turns = 2
                      })
             }
         | None -> base.speak ~window_id ~trigger ~view ~max_chars)
      | Table_talk.Trigger.Deal_reply { proposer; _ } when not !accepted_once ->
        accepted_once := true;
        return
          { Seat_agent.Speak_result.submission =
              Table_talk.Submission.Speak
                { text =
                    sprintf "Deal, %s. I will honor our truce." (Seat.to_string proposer)
                ; private_plan = Some "Build mana while protected."
                }
          ; intent = Some (Table_talk.Deal_intent.Accept { proposer })
          }
      | _ -> base.speak ~window_id ~trigger ~view ~max_chars
    in
    seat, { base with decide; speak }
  in
  [ make_seat_agent ~seat:Seat_0 ~persona:Politician
  ; make_seat_agent ~seat:Seat_1 ~persona:Aggro_police
  ; make_seat_agent ~seat:Seat_2 ~persona:Ramp_value
  ; make_seat_agent ~seat:Seat_3 ~persona:Stack_watcher
  ]
;;

let%expect_test "Replay_journal: Match_runner + table-talk bargain + turn-plan batching \
                 + serialization + tamper detection"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let%map res =
      Match_runner.run_game
        ~game_id:(Ids.Game_id.of_int 77)
        ~seed:4242
        ~max_turns:18
        ~enable_talk:true
        ~decks:Sample_decks.default_pod
        ~agents:(make_scripted_bargain_and_plan_agents ())
        ()
    in
    let m = Result.ok_or_failwith res in
    let j = m.replay_journal in
    let has_deal_agreed =
      List.exists m.events ~f:(fun ev ->
        match ev.payload with
        | Deal_agreed _ -> true
        | _ -> false)
    in
    let has_planned_batch =
      List.exists m.events ~f:(fun ev ->
        match ev.payload with
        | Decision_recorded { source = Planned_batch; _ } -> true
        | _ -> false)
    in
    let has_talk_spoken =
      List.exists m.events ~f:(fun ev ->
        match ev.payload with
        | Talk_spoken _ -> true
        | _ -> false)
    in
    let has_audit_events =
      List.exists m.events ~f:(fun ev ->
        not (Replay_journal.is_engine_gameplay_payload ev.payload))
    in
    (* Verify original journal *)
    let r_orig =
      Replay_journal.verify ~check_invariants:true j |> Result.ok_or_failwith
    in
    (* Sexp round-trip *)
    let j_sexp = Replay_journal.t_of_sexp (Replay_journal.sexp_of_t j) in
    let r_sexp =
      Replay_journal.verify ~check_invariants:true j_sexp |> Result.ok_or_failwith
    in
    (* Yojson round-trip *)
    let j_json = Replay_journal.t_of_yojson (Replay_journal.yojson_of_t j) in
    let r_json =
      Replay_journal.verify ~check_invariants:true j_json |> Result.ok_or_failwith
    in
    (* File save + load round-trip *)
    let tmp_path = Stdlib.Filename.temp_file "quadrille_replay_" ".sexp" in
    Exn.protect
      ~f:(fun () ->
        Replay_journal.save_file tmp_path j;
        match Replay_journal.load_file tmp_path |> Result.ok_or_failwith with
        | Replay_journal.Loaded_file.Legacy_events _ ->
          failwith "Expected Journal, got Legacy_events"
        | Replay_journal.Loaded_file.Journal j_file ->
          let r_file =
            Replay_journal.verify ~check_invariants:true j_file |> Result.ok_or_failwith
          in
          assert (Replay_journal.Verify_report.equal r_orig r_file))
      ~finally:(fun () -> Stdlib.Sys.remove tmp_path);
    (* Tamper 1: mutate one Action_step *)
    let tampered_steps =
      let flipped = ref false in
      List.map j.steps ~f:(fun step ->
        match step with
        | Replay_journal.Recorded_step.Action_step
            { seat; action = Action.Choose_legal_index _; expected_ok = true }
          when not !flipped ->
          flipped := true;
          Replay_journal.Recorded_step.Action_step
            { seat; action = Action.Pass { standing_yield = None }; expected_ok = true }
        | other -> other)
    in
    let tamper_step_err =
      Replay_journal.verify ~check_invariants:true { j with steps = tampered_steps }
      |> Result.is_error
    in
    (* Tamper 2: corrupt final_event_digest *)
    let tamper_digest_err =
      Replay_journal.verify
        ~check_invariants:true
        { j with final_event_digest = "00000000000000000000000000000000" }
      |> Result.is_error
    in
    printf
      "deal_agreed=%b planned_batch=%b talk_spoken=%b has_audit=%b\n"
      has_deal_agreed
      has_planned_batch
      has_talk_spoken
      has_audit_events;
    printf
      "orig_matches_sexp=%b orig_matches_json=%b outcome_matches=%b steps_gt_0=%b \
       digest_matches=%b\n"
      (Replay_journal.Verify_report.equal r_orig r_sexp)
      (Replay_journal.Verify_report.equal r_orig r_json)
      ([%equal: Event.Game_outcome.t option] r_orig.outcome (Some m.outcome))
      (r_orig.steps_replayed > 0)
      (String.equal r_orig.digest j.final_event_digest);
    printf
      "tamper_step_rejected=%b tamper_digest_rejected=%b\n"
      tamper_step_err
      tamper_digest_err);
  [%expect
    {|
    deal_agreed=true planned_batch=true talk_spoken=true has_audit=true
    orig_matches_sexp=true orig_matches_json=true outcome_matches=true steps_gt_0=true digest_matches=true
    tamper_step_rejected=true tamper_digest_rejected=true
    |}]
;;

type fault_counters =
  { mutable timeouts : int
  ; mutable out_of_range : int
  ; mutable wrong_prompt : int
  ; mutable bad_speech : int
  ; mutable mid_stack_yield : int
  }

let make_fault_injecting_agent ~rng ~counters ~seat ~persona ~allow_timeouts ()
  : Seat_agent.t
  =
  let open Async in
  let base = Heuristic_agent.create ~persona () in
  let decide ~decision_id ~tier ~view ~prompt ~retry_error =
    let roll = Splittable_random.int rng ~lo:0 ~hi:99 in
    match retry_error with
    | Some _ ->
      (* On retry, occasionally inject a second invalid action to hit max_retries fallback *)
      if roll < 25
      then (
        counters.out_of_range <- counters.out_of_range + 1;
        return
          ( Action.Choose_legal_index { index = 999; mana_constraint = None }
          , Seat_agent.Decision_meta.heuristic () ))
      else base.decide ~decision_id ~tier ~view ~prompt ~retry_error
    | None ->
      if allow_timeouts && roll < 4
      then (
        counters.timeouts <- counters.timeouts + 1;
        Deferred.never ())
      else if roll < 12
      then (
        counters.out_of_range <- counters.out_of_range + 1;
        return
          ( Action.Choose_legal_index { index = 999; mana_constraint = None }
          , Seat_agent.Decision_meta.heuristic () ))
      else if roll < 20
      then (
        match prompt with
        | Action.Prompt_kind.Priority _ ->
          counters.wrong_prompt <- counters.wrong_prompt + 1;
          return (Action.Declare_blockers [], Seat_agent.Decision_meta.heuristic ())
        | _ -> base.decide ~decision_id ~tier ~view ~prompt ~retry_error)
      else if (not (List.is_empty view.stack)) && roll < 55
      then (
        match prompt with
        | Action.Prompt_kind.Priority _ ->
          counters.mid_stack_yield <- counters.mid_stack_yield + 1;
          let standing_yield =
            match roll mod 3 with
            | 0 -> Some Action.Standing_yield.Wake_on_high_leverage
            | 1 -> Some Action.Standing_yield.Until_combat
            | _ -> Some Action.Standing_yield.Until_my_turn
          in
          return (Action.Pass { standing_yield }, Seat_agent.Decision_meta.heuristic ())
        | _ -> base.decide ~decision_id ~tier ~view ~prompt ~retry_error)
      else base.decide ~decision_id ~tier ~view ~prompt ~retry_error
  in
  let repeated_utf8_spam =
    String.concat (List.init 18 ~f:(fun _ -> "🔥⚔️🛡️ Watch the stack carefully everyone! "))
  in
  let speak ~window_id ~trigger ~view ~max_chars =
    let roll = Splittable_random.int rng ~lo:0 ~hi:99 in
    if roll < 45
    then (
      counters.bad_speech <- counters.bad_speech + 1;
      (* Oversized multi-byte UTF-8 repeated text (triggers truncation + echo filter) plus
         an invalid self-targeted Propose intent. *)
      return
        { Seat_agent.Speak_result.submission =
            Table_talk.Submission.Speak
              { text = repeated_utf8_spam
              ; private_plan = Some "🔥secret multi-byte bluff plan"
              }
        ; intent =
            Some
              (Table_talk.Deal_intent.Propose
                 { to_seat = Some seat
                 ; kind = Table_talk.Deal_kind.Truce
                 ; summary = "Invalid self-target deal"
                 ; duration_turns = 2
                 })
        })
    else base.speak ~window_id ~trigger ~view ~max_chars
  in
  { base with decide; speak }
;;

let%expect_test "Fault-injecting DST over Match_runner (multi-seed) and TCP Rpc_server: \
                 clean termination + 100% bit-identical Replay_journal verification"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let counters =
      { timeouts = 0
      ; out_of_range = 0
      ; wrong_prompt = 0
      ; bad_speech = 0
      ; mid_stack_yield = 0
      }
    in
    let personas =
      [ Seat.Seat_0, Heuristic_agent.Persona.Politician
      ; Seat.Seat_1, Heuristic_agent.Persona.Aggro_police
      ; Seat.Seat_2, Heuristic_agent.Persona.Ramp_value
      ; Seat.Seat_3, Heuristic_agent.Persona.Stack_watcher
      ]
    in
    (* Part 1: In-process Match_runner across 4 deterministic seeds *)
    let seeds = [ 101; 202; 303; 404 ] in
    let%bind in_proc_verified =
      Deferred.List.map ~how:`Sequential seeds ~f:(fun seed ->
        let rng = Splittable_random.of_int (seed * 31) in
        let agents =
          List.map personas ~f:(fun (seat, persona) ->
            ( seat
            , make_fault_injecting_agent
                ~rng
                ~counters
                ~seat
                ~persona
                ~allow_timeouts:true
                () ))
        in
        let%map res =
          Match_runner.run_game
            ~game_id:(Ids.Game_id.of_int seed)
            ~seed
            ~max_turns:10
            ~enable_talk:true
            ~decision_timeout:(Time_ns.Span.of_ms 12.0)
            ~max_retries:2
            ~decks:Sample_decks.default_pod
            ~agents
            ()
        in
        let m = Result.ok_or_failwith res in
        let report =
          Replay_journal.verify ~check_invariants:true m.replay_journal
          |> Result.ok_or_failwith
        in
        assert (String.equal report.digest m.replay_journal.final_event_digest);
        assert ([%equal: Event.Game_outcome.t option] report.outcome (Some m.outcome));
        true)
    in
    (* Part 2: Over TCP Rpc_server with 2 remote fault-injecting Async_rpc clients
       + 2 fallback fault-injecting agents *)
    let rpc_rng = Splittable_random.of_int 9001 in
    let remote_agent_0 =
      make_fault_injecting_agent
        ~rng:rpc_rng
        ~counters
        ~seat:Seat_0
        ~persona:Politician
        ~allow_timeouts:true
        ()
    in
    let remote_agent_1 =
      make_fault_injecting_agent
        ~rng:rpc_rng
        ~counters
        ~seat:Seat_1
        ~persona:Aggro_police
        ~allow_timeouts:false
        ()
    in
    let fallback_agents =
      [ ( Seat.Seat_2
        , make_fault_injecting_agent
            ~rng:rpc_rng
            ~counters
            ~seat:Seat_2
            ~persona:Ramp_value
            ~allow_timeouts:true
            () )
      ; ( Seat.Seat_3
        , make_fault_injecting_agent
            ~rng:rpc_rng
            ~counters
            ~seat:Seat_3
            ~persona:Stack_watcher
            ~allow_timeouts:false
            () )
      ]
    in
    let%bind server =
      Rpc_server.start_single_match_server
        ~game_id:(Ids.Game_id.of_int 505)
        ~seed:505
        ~rpc_port:0
        ~json_port:0
        ~expected_remote_seats:2
        ~max_turns:8
        ~enable_talk:true
        ~decision_timeout:(Time_ns.Span.of_ms 25.0)
        ~decks:Sample_decks.default_pod
        ~fallback_agents
        ()
    in
    let port = Rpc_server.Running_server.rpc_port server in
    let client0_d =
      Rpc_server.run_async_rpc_seat_client
        ~host:"127.0.0.1"
        ~port
        ~preferred_seat:Seat_0
        ~agent:remote_agent_0
        ()
    in
    let client1_d =
      Rpc_server.run_async_rpc_seat_client
        ~host:"127.0.0.1"
        ~port
        ~preferred_seat:Seat_1
        ~agent:remote_agent_1
        ()
    in
    let%bind server_res = Rpc_server.Running_server.wait_for_match_result server in
    let%bind c0_res = client0_d in
    let%bind c1_res = client1_d in
    let%bind () = Rpc_server.Running_server.close server in
    let m_rpc = Result.ok_or_failwith server_res in
    let c0_out = Result.ok_or_failwith c0_res in
    let c1_out = Result.ok_or_failwith c1_res in
    let rpc_report =
      Replay_journal.verify ~check_invariants:true m_rpc.replay_journal
      |> Result.ok_or_failwith
    in
    let rpc_verified =
      String.equal rpc_report.digest m_rpc.replay_journal.final_event_digest
      && Event.Game_outcome.equal c0_out m_rpc.outcome
      && Event.Game_outcome.equal c1_out m_rpc.outcome
    in
    printf
      "in_proc_all_verified=%b (%d/%d) rpc_verified=%b\n"
      (List.for_all in_proc_verified ~f:Fn.id)
      (List.length in_proc_verified)
      (List.length seeds)
      rpc_verified;
    printf
      "faults_exercised: timeouts=%b out_of_range=%b wrong_prompt=%b bad_speech=%b \
       mid_stack_yield=%b\n"
      (counters.timeouts > 0)
      (counters.out_of_range > 0)
      (counters.wrong_prompt > 0)
      (counters.bad_speech > 0)
      (counters.mid_stack_yield > 0);
    return ());
  [%expect
    {|
    in_proc_all_verified=true (4/4) rpc_verified=true
    faults_exercised: timeouts=true out_of_range=true wrong_prompt=true bad_speech=true mid_stack_yield=true
    |}]
;;

let%expect_test "Replay_journal: load_file diagnostics, legacy event-only loading, and \
                 Reveal_card at_prompt preservation"
  =
  (* 1. Invalid-schema JSON reports JSON schema error (not Sexp parse error) *)
  let tmp_json = Stdlib.Filename.temp_file "quadrille_bad_schema_" ".json" in
  let json_schema_err_ok =
    Exn.protect
      ~f:(fun () ->
        Out_channel.write_all
          tmp_json
          ~data:"{\"game_id\": \"not_an_int\", \"seed\": 1}\n";
        match Replay_journal.load_file tmp_json with
        | Ok _ -> false
        | Error msg ->
          String.is_substring msg ~substring:"Failed to decode JSON replay file"
          && not (String.is_substring msg ~substring:"Sexp"))
      ~finally:(fun () -> Stdlib.Sys.remove tmp_json)
  in
  (* 2. Valid Sexp matching neither Replay_journal.t nor Event.t list preserves both
     errors *)
  let tmp_bad_sexp = Stdlib.Filename.temp_file "quadrille_bad_sexp_" ".sexp" in
  let sexp_both_errs_ok =
    Exn.protect
      ~f:(fun () ->
        Out_channel.write_all tmp_bad_sexp ~data:"((bogus_field 123))\n";
        match Replay_journal.load_file tmp_bad_sexp with
        | Ok _ -> false
        | Error msg ->
          String.is_substring msg ~substring:"Replay_journal.t ("
          && String.is_substring msg ~substring:"legacy Event.t list (")
      ~finally:(fun () -> Stdlib.Sys.remove tmp_bad_sexp)
  in
  (* 3. Legacy event-only Sexp file loads as Loaded_file.Legacy_events *)
  let game_id = Ids.Game_id.of_int 808 in
  let seed = 8080 in
  let engine =
    Cr_engine.create
      ~game_id
      ~seed
      ~max_turns:10
      ~enable_talk:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  let first_seat =
    match Cr_engine.advance engine with
    | Needs_decision { seat; _ } -> seat
    | Needs_talk _ | Finished _ -> failwith "Expected initial decision prompt"
  in
  let events_before = Cr_engine.events engine in
  let tmp_legacy = Stdlib.Filename.temp_file "quadrille_legacy_events_" ".sexp" in
  let legacy_loaded_ok =
    Exn.protect
      ~f:(fun () ->
        Out_channel.write_all
          tmp_legacy
          ~data:(Sexp.to_string_hum ([%sexp_of: Event.t list] events_before) ^ "\n");
        match Replay_journal.load_file tmp_legacy with
        | Ok (Replay_journal.Loaded_file.Legacy_events loaded) ->
          List.length loaded = List.length events_before
        | Ok (Replay_journal.Loaded_file.Journal _) | Error _ -> false)
      ~finally:(fun () -> Stdlib.Sys.remove tmp_legacy)
  in
  (* 4. Reveal_card ~at_prompt:true advances past opening draw before revealing, verifies
     cleanly, and defaults omitted at_prompt to false for older journals *)
  let hand_card = List.hd_exn (Cr_engine.Inspect.hand engine Seat_0) in
  Cr_engine.reveal_card_to_seat engine ~card_id:hand_card.id ~viewer:Seat_1;
  let revealed_to_seat1 =
    match hand_card.visibility with
    | Only seats -> List.mem seats Seat_1 ~equal:Seat.equal
    | Public -> true
    | Hidden_from_all -> false
  in
  let recorder =
    Replay_journal.Recorder.create
      ~game_id
      ~seed
      ~max_turns:10
      ~enable_talk:false
      ~decks:Sample_decks.default_pod
  in
  Replay_journal.Recorder.record_reveal
    recorder
    ~at_prompt:true
    ~card_id:hand_card.id
    ~viewer:Seat_1
    ();
  let pass_action = Action.Pass { standing_yield = None } in
  Cr_engine.apply_action engine first_seat pass_action |> Result.ok_or_failwith;
  Replay_journal.Recorder.record_action
    recorder
    ~seat:first_seat
    ~action:pass_action
    ~expected_ok:true;
  let journal =
    Replay_journal.Recorder.finalize ~events:(Cr_engine.events engine) recorder
  in
  let reveal_verify_ok =
    Replay_journal.verify ~check_invariants:true journal |> Result.is_ok
  in
  let reveal_roundtrip_ok =
    let sexp_rt = Replay_journal.t_of_sexp (Replay_journal.sexp_of_t journal) in
    let json_rt = Replay_journal.t_of_yojson (Replay_journal.yojson_of_t journal) in
    Replay_journal.verify ~check_invariants:true sexp_rt |> Result.is_ok
    && Replay_journal.verify ~check_invariants:true json_rt |> Result.is_ok
  in
  let legacy_reveal_default_false =
    let cid = Ids.Card_instance_id.to_int hand_card.id in
    let sexp_step =
      Replay_journal.Recorded_step.t_of_sexp
        (Sexp.of_string (sprintf "(Reveal_card (card_id %d) (viewer Seat_1))" cid))
    in
    let json_step =
      Replay_journal.Recorded_step.t_of_yojson
        (Yojson.Safe.from_string
           (sprintf "[\"Reveal_card\", {\"card_id\": %d, \"viewer\": [\"Seat_1\"]}]" cid))
    in
    match sexp_step, json_step with
    | Reveal_card { at_prompt = false; _ }, Reveal_card { at_prompt = false; _ } -> true
    | _ -> false
  in
  printf
    "json_schema_err=%b sexp_both_errs=%b legacy_loaded=%b revealed=%b reveal_verify=%b \
     reveal_rt=%b legacy_default_false=%b\n"
    json_schema_err_ok
    sexp_both_errs_ok
    legacy_loaded_ok
    revealed_to_seat1
    reveal_verify_ok
    reveal_roundtrip_ok
    legacy_reveal_default_false;
  [%expect
    {|
    json_schema_err=true sexp_both_errs=true legacy_loaded=true revealed=true reveal_verify=true reveal_rt=true legacy_default_false=true
    |}]
;;

open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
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
      ()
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

let%expect_test "Replay_journal: multi-turn DST record-and-replay with runtime-compiled \
                 extra_defs + omitted extra_defs backward compatibility"
  =
  let module Dsl = Cr_card_dsl in
  let mk_oracle
    ~name
    ?(mana_cost = Card.Mana_cost.zero)
    ~types
    ?(is_legendary = false)
    ?(color_identity = [])
    ?power
    ?toughness
    ?(effect_spec = Card.Effect_spec.Vanilla_creature)
    ()
    : Card.Oracle_card.t
    =
    { name
    ; mana_cost
    ; types
    ; is_legendary
    ; color_identity
    ; oracle_text = ""
    ; power
    ; toughness
    ; keywords = []
    ; effect_spec
    }
  in
  let basic_land name col =
    mk_oracle ~name ~types:[ Land ] ~effect_spec:(Basic_or_dual_land [ col ]) ()
  in
  let landfall_oracle =
    mk_oracle
      ~name:"DST Landfall Druid"
      ~mana_cost:(Card.Mana_cost.make ~generic:1 [ G ])
      ~types:[ Creature ]
      ~power:2
      ~toughness:2
      ()
  in
  let landfall_def =
    { (Dsl.Card_def.default ~name:"DST Landfall Druid" ~coverage:Full) with
      triggers =
        [ { event = Dsl.Trigger_event.enters ~controller:You (Has_type Land)
          ; label = "DST Landfall gain 2 life"
          ; body = (Core (Gain_life (Controller, Const 2)))
          ; once_per_turn = false
          ; requires_untapped = false
          ; condition = Always
          ; optional_payment = None
          }
        ]
    }
  in
  let extra_lands_oracle =
    mk_oracle
      ~name:"DST Exploration Aura"
      ~mana_cost:(Card.Mana_cost.make [ G ])
      ~types:[ Enchantment ]
      ()
  in
  let extra_lands_def =
    { (Dsl.Card_def.default ~name:"DST Exploration Aura" ~coverage:Full) with
      statics = [ Additional_land_drops 1 ]
    }
  in
  let mana_dork_oracle =
    mk_oracle
      ~name:"DST Bloom Mystic"
      ~mana_cost:(Card.Mana_cost.make [ G ])
      ~types:[ Creature ]
      ~power:1
      ~toughness:1
      ()
  in
  let mana_dork_def =
    { (Dsl.Card_def.default ~name:"DST Bloom Mystic" ~coverage:Full) with
      mana_abilities =
        [ Colored_amount
            { colors = [ G; B ]
            ; amount = 1
            ; any_color = false
            ; life_cost = 0
            ; sacrifice_self = false
            }
        ]
    }
  in
  let reanimate_oracle =
    mk_oracle
      ~name:"DST Necro Stitch"
      ~mana_cost:(Card.Mana_cost.make ~generic:1 [ B ])
      ~types:[ Sorcery ]
      ()
  in
  let reanimate_def =
    { (Dsl.Card_def.default ~name:"DST Necro Stitch" ~coverage:(Partial "auto-picks gy"))
      with
      spell =
        Resolve (Core (Sequence [ Move_object (Reanimate { target = `Gy_permanent (Object_filter.Has_type Creature); tapped = false }); Lose_life (Controller, Previous_mana_value) ]))
    }
  in
  let extra_defs_list =
    [ landfall_oracle, landfall_def
    ; extra_lands_oracle, extra_lands_def
    ; mana_dork_oracle, mana_dork_def
    ; reanimate_oracle, reanimate_def
    ]
    |> List.map ~f:(fun (oracle, def) ->
      let validated, _ =
        Cr_engine.validate_card_def ~oracle def
        |> Result.map_error ~f:(String.concat ~sep:"; ")
        |> Result.ok_or_failwith
      in
      oracle.name, validated)
  in
  let extra_defs_map =
    String.Map.of_alist_exn extra_defs_list |> Dsl.normalize_extra_defs
  in
  let cmd =
    mk_oracle
      ~name:"DST Golgari Commander"
      ~mana_cost:(Card.Mana_cost.make ~generic:2 [ B; G ])
      ~types:[ Creature ]
      ~is_legendary:true
      ~color_identity:[ B; G ]
      ~power:4
      ~toughness:4
      ()
  in
  let custom_oracles =
    [ landfall_oracle; extra_lands_oracle; mana_dork_oracle; reanimate_oracle ]
  in
  let mainboard =
    List.init 8 ~f:(fun _ -> basic_land "Forest" G)
    @ List.init 6 ~f:(fun _ -> basic_land "Swamp" B)
    @ custom_oracles
    @ custom_oracles
    @ custom_oracles
  in
  let deck : Deck.t =
    { name = "DST Extra Defs Deck"; commander = cmd; partner = None; attractions = []; wishboard = []; mainboard; primer = "DST" }
  in
  let decks = [ Seat.Seat_0, deck; Seat.Seat_1, deck ] in
  let run_recorded_game ~game_id ~seed ~max_turns ~extra_defs_list ~extra_defs_map ~decks
    =
    let eng =
      Cr_engine.create
        ~game_id
        ~seed
        ~max_turns
        ~enable_talk:false
        ~extra_defs:extra_defs_map
        ~decks
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants eng true;
    let rec_ =
      Replay_journal.Recorder.create
        ~game_id
        ~seed
        ~max_turns
        ~enable_talk:false
        ~decks
        ()
    in
    if not (List.is_empty extra_defs_list)
    then Replay_journal.Recorder.set_extra_defs rec_ extra_defs_list;
    let rng = Splittable_random.of_int (seed * 19 + 7) in
    let rec loop () =
      match Cr_engine.advance eng with
      | Finished outcome -> outcome
      | Needs_talk _ -> failwith "Unexpected Needs_talk when enable_talk=false"
      | Needs_decision { seat; prompt; _ } ->
        let action =
          match prompt with
          | Priority choices ->
            let non_pass =
              List.filter_mapi choices ~f:(fun i ch ->
                match ch with
                | Action.Legal_choice.Pass -> None
                | Play_land _ | Cast_spell _ | Special_action _ -> Some i)
            in
            (match non_pass with
             | [] -> Action.Pass { standing_yield = None }
             | xs ->
               let idx =
                 List.nth_exn
                   xs
                   (Splittable_random.int rng ~lo:0 ~hi:(List.length xs - 1))
               in
               Action.Choose_legal_index { index = idx; mana_constraint = None })
          | Declare_attackers { eligible_attackers; legal_defenders } ->
            (match legal_defenders with
             | [] -> Action.Declare_attackers []
             | def :: _ ->
               let atts =
                 List.map eligible_attackers ~f:(fun attacker ->
                   { Action.Attack_assignment.attacker; defender = def })
               in
               Action.Declare_attackers atts)
          | Declare_blockers { incoming_attackers; eligible_blockers } ->
            let blks =
              match incoming_attackers, eligible_blockers with
              | att :: _, blk :: _ ->
                [ { Action.Block_assignment.blocker = blk; attacker = att } ]
              | _ -> []
            in
            Action.Declare_blockers blks
          | Choose_options { min_choices; options; _ } ->
            let n = Int.min min_choices (List.length options) in
            Action.Choose_option_indices (List.init n ~f:Fn.id)
        in
        Cr_engine.apply_action eng seat action |> Result.ok_or_failwith;
        Replay_journal.Recorder.record_action rec_ ~seat ~action ~expected_ok:true;
        loop ()
    in
    let outcome = loop () in
    Cr_engine.invariant eng;
    Replay_journal.Recorder.finalize
      ~expected_outcome:outcome
      ~events:(Cr_engine.events eng)
      rec_
  in
  (* 1. Multi-turn game with runtime-compiled extra_defs *)
  let journal =
    run_recorded_game
      ~game_id:(Ids.Game_id.of_int 9101)
      ~seed:2026
      ~max_turns:6
      ~extra_defs_list
      ~extra_defs_map
      ~decks
  in
  let sexp_rt = Replay_journal.t_of_sexp (Replay_journal.sexp_of_t journal) in
  let rep_orig =
    Replay_journal.verify ~check_invariants:true journal |> Result.ok_or_failwith
  in
  let rep_sexp =
    Replay_journal.verify ~check_invariants:true sexp_rt |> Result.ok_or_failwith
  in
  let custom_names =
    List.map custom_oracles ~f:(fun o -> o.name) |> String.Set.of_list
  in
  let custom_spells_cast =
    List.count journal.events ~f:(fun ev ->
      match ev.payload with
      | Spell_cast { card_name; _ } -> Set.mem custom_names card_name
      | _ -> false)
  in
  (* Confirm removing extra_defs from a journal that used them causes verification mismatch *)
  let stripped_extra_rejected =
    Replay_journal.verify ~check_invariants:true { journal with extra_defs = [] }
    |> Result.is_error
  in
  (* 2. Backward compatibility: legacy journal sexp with extra_defs field omitted *)
  let plain_journal =
    run_recorded_game
      ~game_id:(Ids.Game_id.of_int 9102)
      ~seed:2027
      ~max_turns:3
      ~extra_defs_list:[]
      ~extra_defs_map:String.Map.empty
      ~decks:Sample_decks.default_pod
  in
  let legacy_sexp_without_extra_defs =
    match Replay_journal.sexp_of_t plain_journal with
    | Sexp.List fields ->
      Sexp.List
        (List.filter fields ~f:(function
          | Sexp.List (Sexp.Atom "extra_defs" :: _) -> false
          | _ -> true))
    | atom -> atom
  in
  let legacy_decoded = Replay_journal.t_of_sexp legacy_sexp_without_extra_defs in
  let legacy_verify =
    Replay_journal.verify ~check_invariants:true legacy_decoded |> Result.ok_or_failwith
  in
  let tmp_legacy = Stdlib.Filename.temp_file "quadrille_no_extra_defs_" ".sexp" in
  let legacy_file_ok =
    Exn.protect
      ~f:(fun () ->
        Out_channel.write_all
          tmp_legacy
          ~data:(Sexp.to_string_hum legacy_sexp_without_extra_defs ^ "\n");
        match Replay_journal.load_file tmp_legacy with
        | Ok (Replay_journal.Loaded_file.Journal j) ->
          List.is_empty j.extra_defs
          && Replay_journal.verify ~check_invariants:true j |> Result.is_ok
        | Ok (Replay_journal.Loaded_file.Legacy_events _) | Error _ -> false)
      ~finally:(fun () -> Stdlib.Sys.remove tmp_legacy)
  in
  printf
    "extra_defs_count=%d steps_gt_0=%b custom_casts_gt_0=%b sexp_rt_matches=%b \
     digest_matches=%b stripped_rejected=%b legacy_omitted_empty=%b legacy_verify_ok=%b \
     legacy_file_ok=%b\n"
    (List.length sexp_rt.extra_defs)
    (rep_sexp.steps_replayed > 0)
    (custom_spells_cast > 0)
    (Replay_journal.Verify_report.equal rep_orig rep_sexp)
    (String.equal rep_sexp.digest journal.final_event_digest)
    stripped_extra_rejected
    (List.is_empty legacy_decoded.extra_defs)
    (String.equal legacy_verify.digest plain_journal.final_event_digest)
    legacy_file_ok;
  [%expect
    {|
    extra_defs_count=4 steps_gt_0=true custom_casts_gt_0=true sexp_rt_matches=true digest_matches=true stripped_rejected=true legacy_omitted_empty=true legacy_verify_ok=true legacy_file_ok=true
    |}]
;;

let%expect_test "Replay_journal: interleaved opening mulligans round-trip and legacy omitted opening_mulligans default" =
  let game_id = Ids.Game_id.of_int 9301 in
  let seed = 424242 in
  let max_turns = 4 in
  let decks = Sample_decks.default_pod in
  let eng =
    Cr_engine.create
      ~game_id
      ~seed
      ~max_turns
      ~enable_talk:false
      ~opening_mulligans:true
      ~decks
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng true;
  let rec_ =
    Replay_journal.Recorder.create
      ~game_id
      ~seed
      ~max_turns
      ~enable_talk:false
      ~opening_mulligans:true
      ~decks
      ()
  in
  (* Public declarations are in turn order. Once both players have
     redrawn, Seat 2 can answer its private bottom choice before Seat 0. *)
  let record seat action =
    Cr_engine.apply_action eng seat action |> Result.ok_or_failwith;
    Replay_journal.Recorder.record_action rec_ ~seat ~action ~expected_ok:true
  in
  List.iter
    [ Seat.Seat_0, [ 1 ]; Seat_1, [ 0 ]; Seat_2, [ 1 ]; Seat_3, [ 0 ]
    ; Seat_0, [ 1 ]; Seat_2, [ 1 ]; Seat_2, [ 4 ]
    ]
    ~f:(fun (seat, indices) -> record seat (Choose_option_indices indices));
  let rec loop () =
    match Cr_engine.advance eng with
    | Finished outcome -> outcome
    | Needs_talk _ -> failwith "Unexpected Needs_talk"
    | Needs_decision { seat; prompt; _ } ->
      let action =
        match Cr_engine.Inspect.opening_prompt eng seat with
        | Some
            (Keep_or_mull
               { mulligans_taken
               ; next_mulligan_free = _
               ; bottom_if_keep
               ; can_mulligan
               ; hand_card_ids
               }) ->
          let view = Cr_engine.project_for_seat eng seat in
          Heuristic_agent.decide_opening_hand
            view
            ~mulligans_taken
            ~bottom_if_keep
            ~can_mulligan
            ~hand_card_ids
            `Keep_or_mull
        | Some (Bottom { mulligans_taken; bottom_count; hand_card_ids }) ->
          let view = Cr_engine.project_for_seat eng seat in
          Heuristic_agent.decide_opening_hand
            view
            ~mulligans_taken
            ~bottom_if_keep:bottom_count
            ~can_mulligan:false
            ~hand_card_ids
            (`Bottom bottom_count)
        | None ->
          (match prompt with
           | Priority choices ->
             (match
                List.find_mapi choices ~f:(fun i ch ->
                  match ch with
                  | Action.Legal_choice.Play_land _ -> Some i
                  | _ -> None)
              with
              | Some idx -> Action.Choose_legal_index { index = idx; mana_constraint = None }
              | None -> Action.Pass { standing_yield = None })
           | Declare_attackers _ -> Action.Declare_attackers []
           | Declare_blockers _ -> Action.Declare_blockers []
           | Choose_options { min_choices; options; _ } ->
             Action.Choose_option_indices (List.init (Int.min min_choices (List.length options)) ~f:Fn.id))
      in
      record seat action;
      loop ()
  in
  let outcome = loop () in
  let journal =
    Replay_journal.Recorder.finalize
      ~expected_outcome:outcome
      ~events:(Cr_engine.events eng)
      rec_
  in
  let has_mull =
    List.exists journal.events ~f:(fun ev ->
      match ev.payload with
      | Mulligan_taken _ -> true
      | _ -> false)
  in
  let has_kept_bottomed =
    List.exists journal.events ~f:(fun ev ->
      match ev.payload with
      | Opening_hand_kept { bottomed; _ } -> bottomed >= 1
      | _ -> false)
  in
  let rep_orig = Replay_journal.verify ~check_invariants:true journal |> Result.ok_or_failwith in
  let sexp_rt = Replay_journal.t_of_sexp (Replay_journal.sexp_of_t journal) in
  let json_rt = Replay_journal.t_of_yojson (Replay_journal.yojson_of_t journal) in
  let rep_sexp = Replay_journal.verify ~check_invariants:true sexp_rt |> Result.ok_or_failwith in
  let rep_json = Replay_journal.verify ~check_invariants:true json_rt |> Result.ok_or_failwith in
  (* Verify stripping opening_mulligans from a legacy sexp defaults to false *)
  let stripped_sexp =
    match Replay_journal.sexp_of_t journal with
    | Sexp.List fields ->
      Sexp.List
        (List.filter fields ~f:(function
          | Sexp.List (Sexp.Atom "opening_mulligans" :: _) -> false
          | _ -> true))
    | atom -> atom
  in
  let stripped_decoded = Replay_journal.t_of_sexp stripped_sexp in
  printf
    "opening_flag=%b has_mull=%b has_bottomed=%b sexp_eq=%b json_eq=%b digest_ok=%b \
     legacy_default_false=%b\n"
    journal.opening_mulligans
    has_mull
    has_kept_bottomed
    (Replay_journal.Verify_report.equal rep_orig rep_sexp)
    (Replay_journal.Verify_report.equal rep_orig rep_json)
    (String.equal rep_orig.digest journal.final_event_digest)
    (not stripped_decoded.opening_mulligans);
  [%expect
    {|
    opening_flag=true has_mull=true has_bottomed=true sexp_eq=true json_eq=true digest_ok=true legacy_default_false=true
    |}]
;;

let playgroup_agents () =
  List.map
    [ Seat.Seat_0, Heuristic_agent.Persona.Politician
    ; Seat.Seat_1, Heuristic_agent.Persona.Aggro_police
    ; Seat.Seat_2, Heuristic_agent.Persona.Ramp_value
    ; Seat.Seat_3, Heuristic_agent.Persona.Stack_watcher
    ]
    ~f:(fun (seat, persona) -> seat, Heuristic_agent.create ~persona ())
;;

let%test_unit "Counter sources survive replay and legacy journals keep their exact digest"
  =
  let module R = Replay_journal in
  let decks =
    Deck.load_pod_json "../../data/playgroup_pod.json" |> Result.ok_or_failwith
  in
  let game =
    Async.Thread_safe.block_on_async_exn (fun () ->
      Match_runner.run_game
        ~game_id:(Ids.Game_id.of_int 1)
        ~seed:42
        ~max_turns:12
        ~enable_talk:false
        ~decks
        ~agents:(playgroup_agents ())
        ())
    |> Result.ok_or_failwith
  in
  let j = game.replay_journal in
  let rewrite f =
    let events =
      List.map j.events ~f:(fun (ev : Event.t) -> { ev with payload = f ev.payload })
    in
    { j with events; final_event_digest = R.compute_event_digest events }
  in
  let legacy =
    rewrite (function
      | Stack_countered_with_source { stack_id; card_name; countered_by; _ } ->
        Stack_countered { stack_id; card_name; countered_by }
      | payload -> payload)
  in
  let spoofed =
    rewrite (function
      | Stack_countered_with_source info ->
        Stack_countered_with_source { info with counter_spell_id = None }
      | payload -> payload)
  in
  assert (not (String.equal j.final_event_digest spoofed.final_event_digest));
  assert (not (String.equal j.final_event_digest legacy.final_event_digest));
  List.iter [ j; legacy ] ~f:(fun journal ->
    let report = R.verify ~check_invariants:true journal |> Result.ok_or_failwith in
    [%test_eq: string] journal.final_event_digest report.digest);
  assert (Result.is_error (R.verify ~check_invariants:true spoofed));
  let trace = R.engine_event_trace j.events in
  [%test_eq: string]
    legacy.final_event_digest
    (R.snapshot_digest ~legacy_counters:true trace);
  [%test_eq: string]
    ("v2:" ^ j.final_event_digest)
    (R.snapshot_digest ~legacy_counters:false trace)
;;

let%test_unit "playgroup replays cover Khârn after elimination and Treasure-funded Deluge" =
  let decks = Deck.load_pod_json "../../data/playgroup_pod.json" |> Result.ok_or_failwith in
  List.iter [ 79000; 79036 ] ~f:(fun base_seed ->
    let summary, _ =
      Async.Thread_safe.block_on_async_exn (fun () ->
        Match_runner.run_batch_with_engine
          ~engine:Cr_engine
          ~verify_replays:true
          ~num_games:1
          ~base_seed
          ~max_turns:24
          ~enable_talk:false
          ~decks
          ~make_agents:playgroup_agents
          ())
      |> Result.ok_or_failwith
    in
    assert (summary.games_played = 1 && summary.failed_games = 0))
;;

let%test_unit "loop warnings identify the game and seed and exclude turn-limit draws" =
  let draw =
    Async.Thread_safe.block_on_async_exn (fun () ->
      Match_runner.run_game
        ~game_id:(Ids.Game_id.of_int 1)
        ~seed:42
        ~max_turns:1
        ~enable_talk:false
        ~decks:Sample_decks.default_pod
        ~agents:(playgroup_agents ())
        ())
    |> Result.ok_or_failwith
  in
  (match draw.outcome with
   | Draw_turn_limit _ -> ()
   | _ -> failwith "Expected a turn-limit draw");
  (* The turn counter advances to test the cap before another turn can start. *)
  assert (draw.stats.turns_elapsed = 1);
  let verified =
    Replay_journal.verify ~check_invariants:true draw.replay_journal
    |> Result.ok_or_failwith
  in
  assert (verified.stats.turns_elapsed = 1);
  let loop =
    { draw with
      game_id = Ids.Game_id.of_int 2
    ; seed = 43
    ; outcome = Draw_loop_detected { state_hash = 123 }
    }
  in
  let eliminated =
    { draw with
      game_id = Ids.Game_id.of_int 3
    ; seed = 44
    ; outcome = Draw_turn_limit { max_turns = 1; surviving_seats = [] }
    }
  in
  let report =
    Replay_journal.Verify_report.to_summary_string
      { verified with outcome = Some eliminated.outcome }
  in
  assert (String.is_substring report ~substring:"all remaining players were eliminated");
  assert (not (String.is_substring report ~substring:"Draw_turn_limit"));
  let no_survivors = Match_runner.Match_result.no_survivors_diagnostic in
  assert (Option.is_none (no_survivors [ draw; loop ]));
  assert (
    Option.equal String.equal (no_survivors [ draw; loop; eliminated ])
      (Some "No players survived in game 3 (seed 44)"));
  let warning = Match_runner.Match_result.loop_diagnostic in
  assert (Option.is_none (warning [ draw ]));
  assert (
    Option.equal String.equal (warning [ draw; loop ])
      (Some "Loop detector stopped game 2 (seed 43)"))
;;

let%test_unit "batch verification rejects a divergent second game with its seed" =
  let module Diverging = struct
    include Cr_engine

    let create ~game_id ~seed =
      Cr_engine.create ~game_id ~seed:(if seed = 108 then 109 else seed)
    ;;
  end
  in
  let module Runner = Match_runner.Make (Diverging) in
  let result =
    Async.Thread_safe.block_on_async_exn (fun () ->
      Runner.run_batch
        ~verify_replays:true
        ~num_games:2
        ~base_seed:107
        ~max_turns:2
        ~enable_talk:false
        ~decks:Sample_decks.default_pod
        ~make_agents:playgroup_agents
        ())
  in
  match result with
  | Ok _ -> failwith "divergent second game passed verification"
  | Error message ->
    assert (String.is_substring message ~substring:"Replay verification failed at seed 108");
    assert (not (String.is_substring message ~substring:"seed 107"))
;;

let%test_unit "a rejected fallback names the game seed exactly once, with or without replay checks" =
  let module Rejecting = struct
    include Cr_engine

    let apply_action _ _ _ = Error "fixture rejection"
  end
  in
  let module Runner = Match_runner.Make (Rejecting) in
  List.iter [ false; true ] ~f:(fun verify_replays ->
    let result =
      Async.Thread_safe.block_on_async_exn (fun () ->
        Runner.run_batch
          ~verify_replays
          ~num_games:1
          ~base_seed:127
          ~max_turns:2
          ~enable_talk:false
          ~decks:Sample_decks.default_pod
          ~make_agents:playgroup_agents
          ())
    in
    match result with
    | Ok _ -> failwith "Rejected fallback was reported as a successful match"
    | Error message ->
      assert (String.is_prefix message ~prefix:"Game seed 127 failed: fallback for ");
      assert (String.is_suffix message ~suffix:"rejected: fixture rejection"))
;;

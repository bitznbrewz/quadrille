open! Core
open Quadrille_protocol
open Quadrille_rules
open Quadrille_pod

let%expect_test "hidden-information firewall strictly isolates hands and supports private reveals" =
  let engine =
    Core_engine.create
      ~game_id:(Ids.Game_id.of_int 1)
      ~seed:123
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  let view0 = Core_engine.project_for_seat engine Seat_0 in
  let view1 = Core_engine.project_for_seat engine Seat_1 in
  (* Each seat sees exactly 7 cards in its own hand and 0 revealed opponent cards initially *)
  printf
    "Seat_0 hand=%d revealed=%d | Seat_1 hand=%d revealed=%d\n"
    (List.length view0.my_hand)
    (List.length view0.privately_revealed_to_me)
    (List.length view1.my_hand)
    (List.length view1.privately_revealed_to_me);
  (* Card IDs in Seat_0's hand must be disjoint from Seat_1's hand *)
  let ids0 =
    List.map view0.my_hand ~f:(fun c -> c.instance_id) |> Ids.Card_instance_id.Set.of_list
  in
  let ids1 =
    List.map view1.my_hand ~f:(fun c -> c.instance_id) |> Ids.Card_instance_id.Set.of_list
  in
  printf "Hands disjoint: %b\n" (Set.is_empty (Set.inter ids0 ids1));
  (* Now simulate Gitaxian Probe: reveal one card from Seat_1's hand to Seat_0 ONLY *)
  let peeked_card = List.hd_exn view1.my_hand in
  Core_engine.reveal_card_to_seat engine ~card_id:peeked_card.instance_id ~viewer:Seat_0;
  let view0_after = Core_engine.project_for_seat engine Seat_0 in
  let view2_after = Core_engine.project_for_seat engine Seat_2 in
  printf
    "After reveal -> Seat_0 sees %d revealed card(s) (matches=%b) | Seat_2 sees %d\n"
    (List.length view0_after.privately_revealed_to_me)
    (match view0_after.privately_revealed_to_me with
     | [ (Seat_1, c) ] -> Ids.Card_instance_id.equal c.instance_id peeked_card.instance_id
     | _ -> false)
    (List.length view2_after.privately_revealed_to_me);
  [%expect
    {|
    Seat_0 hand=7 revealed=0 | Seat_1 hand=7 revealed=0
    Hands disjoint: true
    After reveal -> Seat_0 sees 1 revealed card(s) (matches=true) | Seat_2 sees 0
    |}]
;;

let%expect_test "commander color-identity validation catches illegal cards" =
  let bad_deck =
    { Sample_decks.boros_aggro with
      mainboard =
        List.hd_exn Sample_decks.azorius_control.mainboard
        :: { (List.hd_exn Sample_decks.azorius_control.mainboard) with
             name = "Illegal Counterspell"
           ; color_identity = [ Card.Color.U ]
           }
        :: Sample_decks.boros_aggro.mainboard
    }
  in
  let res = Deck.validate_commander_legality bad_deck in
  printf "Legality check: %b\n" (Result.is_error res);
  [%expect {| Legality check: true |}]
;;

let%expect_test "local Comprehensive Rules lookup retrieves layers and commander damage rules" =
  let cr = Rules_lookup.default () in
  let layer_hits = Rules_lookup.search cr ~limit:1 "layer blood moon humility" in
  let cmd_hits = Rules_lookup.search cr ~limit:1 "21 combat commander damage" in
  List.iter (layer_hits @ cmd_hits) ~f:(fun h ->
    printf "%s: %s\n" h.rule_id h.title);
  [%expect
    {|
    CR 613.1: Interaction of Continuous Effects (Layer System)
    CR 903.10a: Commander Combat Damage (21 Lethal)
    |}]
;;

let%expect_test "deterministic seeded replay and private bluff redaction" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let make_agents () =
      [ Seat.Seat_0, Heuristic_agent.create ~persona:Stack_watcher ()
      ; Seat.Seat_1, Heuristic_agent.create ~persona:Aggro_police ()
      ; Seat.Seat_2, Heuristic_agent.create ~persona:Politician ()
      ; Seat.Seat_3, Heuristic_agent.create ~persona:Ramp_value ()
      ]
    in
    let%bind r1 =
      Match_runner.run_game
        ~game_id:(Ids.Game_id.of_int 7)
        ~seed:2026
        ~decks:Sample_decks.default_pod
        ~agents:(make_agents ())
        ()
    in
    let%bind r2 =
      Match_runner.run_game
        ~game_id:(Ids.Game_id.of_int 7)
        ~seed:2026
        ~decks:Sample_decks.default_pod
        ~agents:(make_agents ())
        ()
    in
    let m1 = Result.ok_or_failwith r1 in
    let m2 = Result.ok_or_failwith r2 in
    printf "Deterministic events match: %b\n" ([%equal: Event.t list] m1.events m2.events);
    printf
      "Tier-0 compression > 50%%: %b\n"
      Float.(Engine_intf.Engine_stats.compression_ratio m1.stats > 0.5);
    (* Ensure public transcript never leaks [PRIVATE PLAN:] *)
    let public_lines =
      List.filter_map m1.events ~f:(Event.to_transcript_line ~reveal_private:false)
    in
    let leaked_private =
      List.exists public_lines ~f:(fun l ->
        String.is_substring l ~substring:"PRIVATE PLAN:")
    in
    printf "Public transcript leaks private plans: %b\n" leaked_private;
    return ());
  [%expect
    {|
    Deterministic events match: true
    Tier-0 compression > 50%: true
    Public transcript leaks private plans: false
    |}]
;;

let%expect_test "live Jane Street Async_rpc server plays full 4-player Commander game over TCP" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let%bind server =
      Rpc_server.start_single_match_server
        ~game_id:(Ids.Game_id.of_int 99)
        ~seed:777
        ~rpc_port:0
        ~json_port:0
        ~expected_remote_seats:4
        ~decks:Sample_decks.default_pod
        ()
    in
    let port = Rpc_server.Running_server.rpc_port server in
    let personas =
      [ Seat.Seat_0, Heuristic_agent.Persona.Stack_watcher
      ; Seat.Seat_1, Heuristic_agent.Persona.Aggro_police
      ; Seat.Seat_2, Heuristic_agent.Persona.Politician
      ; Seat.Seat_3, Heuristic_agent.Persona.Ramp_value
      ]
    in
    let client_results_d =
      Deferred.List.map ~how:`Parallel personas ~f:(fun (seat, persona) ->
        let agent = Heuristic_agent.create ~persona () in
        Rpc_server.run_async_rpc_seat_client
          ~host:"127.0.0.1"
          ~port
          ~preferred_seat:seat
          ~agent
          ())
    in
    let%bind server_res = Rpc_server.Running_server.wait_for_match_result server in
    let%bind client_results = client_results_d in
    let%bind () = Rpc_server.Running_server.close server in
    let m = Result.ok_or_failwith server_res in
    let all_clients_agree =
      List.for_all client_results ~f:(function
        | Ok o -> Event.Game_outcome.equal o m.outcome
        | Error _ -> false)
    in
    printf "All 4 remote Async_rpc seats finished and agreed on outcome: %b\n" all_clients_agree;
    printf "Events recorded > 20: %b\n" (List.length m.events > 20);
    return ());
  [%expect
    {|
    All 4 remote Async_rpc seats finished and agreed on outcome: true
    Events recorded > 20: true
    |}]
;;

let%expect_test "NDJSON JSON-RPC server serves rules lookup over raw TCP" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let%bind server =
      Rpc_server.start_single_match_server
        ~game_id:(Ids.Game_id.of_int 101)
        ~seed:11
        ~rpc_port:0
        ~json_port:0
        ~expected_remote_seats:0
        ~decks:Sample_decks.default_pod
        ()
    in
    let jport = Rpc_server.Running_server.json_port server in
    let%bind line =
      Tcp.with_connection
        (Tcp.Where_to_connect.of_host_and_port
           (Host_and_port.create ~host:"127.0.0.1" ~port:jport))
        (fun _sock reader writer ->
          let req =
            Rpc_protocol.Client_message.Lookup_rules { query = "commander tax" }
            |> Rpc_protocol.Client_message.yojson_of_t
            |> Yojson.Safe.to_string
          in
          Writer.write_line writer req;
          let%bind () = Writer.flushed writer in
          Reader.read_line reader)
    in
    let%bind _ = Rpc_server.Running_server.wait_for_match_result server in
    let%bind () = Rpc_server.Running_server.close server in
    let has_cr_903 =
      match line with
      | `Ok s -> String.is_substring s ~substring:"CR 903.8"
      | `Eof -> false
    in
    printf "NDJSON lookup returned CR 903.8: %b\n" has_cr_903;
    return ());
  [%expect {| NDJSON lookup returned CR 903.8: true |}]
;;

let%expect_test "Openai_agent sends llama.cpp full json_schema wrapper and parses action" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let captured_body = Ivar.create () in
    (* Tiny mock llama-server HTTP/1.1 endpoint on loopback *)
    let%bind mock_server =
      Tcp.Server.create
        ~on_handler_error:`Ignore
        (Tcp.Where_to_listen.of_port 0)
        (fun _addr reader writer ->
          let rec read_headers content_len =
            match%bind Reader.read_line reader with
            | `Eof -> return content_len
            | `Ok line ->
              let stripped = String.strip line in
              if String.is_empty stripped
              then return content_len
              else (
                let next_len =
                  match String.lsplit2 stripped ~on:':' with
                  | Some (k, v) when String.Caseless.equal (String.strip k) "content-length" ->
                    Int.of_string (String.strip v)
                  | _ -> content_len
                in
                read_headers next_len)
          in
          let%bind len = read_headers 0 in
          let buf = Bytes.create len in
          let%bind _ = Reader.really_read reader buf in
          let body_str = Bytes.to_string buf in
          Ivar.fill_if_empty captured_body body_str;
          let resp_body =
            {|{"choices":[{"message":{"content":"{\"choice_index\":1,\"standing_yield\":\"none\",\"reason\":\"play land\"}"}}]}|}
          in
          let http_resp =
            sprintf
              "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
              (String.length resp_body)
              resp_body
          in
          Writer.write writer http_resp;
          Writer.flushed writer)
    in
    let port = Tcp.Server.listening_on mock_server in
    let cfg = Openai_agent.Endpoint_config.rtx_spark_default ~host:"127.0.0.1" ~port () in
    let agent = Openai_agent.create ~persona:Politician ~tier_1:cfg () in
    let engine =
      Core_engine.create
        ~game_id:(Ids.Game_id.of_int 55)
        ~seed:42
        ~enable_talk:false
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    let%bind () =
      agent.on_seat_assigned
        ~game_id:(Ids.Game_id.of_int 55)
        ~seat:Seat_0
        ~deck_name:"Test"
        ~deck_primer:"Test primer"
    in
    let view = Core_engine.project_for_seat engine Seat_0 in
    let prompt =
      Action.Prompt_kind.Priority
        [ Pass
        ; Play_land { card_id = Ids.Card_instance_id.of_int 1; card_name = "Plains" }
        ]
    in
    let%bind chosen, _meta =
      agent.decide
        ~decision_id:(Ids.Decision_id.of_int 1)
        ~tier:Tier_1_routine
        ~view
        ~prompt
        ~retry_error:None
    in
    let%bind req_body = Ivar.read captured_body in
    let%bind () = Tcp.Server.close mock_server in
    let req_json = Yojson.Safe.from_string req_body in
    let open Yojson.Safe.Util in
    let rf_type = req_json |> member "response_format" |> member "type" |> to_string in
    let schema_name =
      req_json |> member "response_format" |> member "json_schema" |> member "name" |> to_string
    in
    let effort = req_json |> member "reasoning_effort" |> to_string in
    printf "response_format.type=%s schema_name=%s reasoning_effort=%s\n" rf_type schema_name effort;
    printf "parsed_action=%s\n" (Sexp.to_string (Action.sexp_of_t chosen));
    return ());
  [%expect
    {|
    response_format.type=json_schema schema_name=commander_priority_action reasoning_effort=off
    parsed_action=(Choose_legal_index(index 1)(mana_constraint()))
    |}]
;;

let%expect_test "UTF-8 safe truncation, echo filter, and partial JSON talk salvage" =
  (* 1. Multi-byte UTF-8 em-dash / accent must never be sliced mid-codepoint *)
  let raw_utf8 = "Khârn — don't swing at me!" in
  let sanitized = Table_talk.Submission.sanitize ~max_chars:8 (Speak { text = raw_utf8; private_plan = None }) in
  let is_valid_utf8 s =
    (* Check no trailing orphaned lead byte *)
    String.length s > 0 && not (Char.to_int s.[String.length s - 1] land 0xC0 = 0xC0)
  in
  (match sanitized with
   | Speak { text; _ } -> printf "UTF-8 safe: %b (%s)\n" (is_valid_utf8 text) text
   | Silent -> printf "Unexpected silent\n");
  (* 2. Echo detection rejects copied phrases while allowing fresh replies *)
  let recent : Table_talk.Public_utterance.t list =
    [ { seq = Ids.Event_seq.of_int 1
      ; turn = 3
      ; speaker = Seat_1
      ; trigger = Start_of_turn { active = Seat_1 }
      ; text = "Seat_0's Propaganda and Folio are the real midrange threat at this table."
      }
    ]
  in
  let copied =
    Table_talk.Submission.is_echo
      ~recent
      ~candidate:"Seat_0's Propaganda and Folio are the real midrange threat right now."
  in
  let fresh =
    Table_talk.Submission.is_echo
      ~recent
      ~candidate:"I can remove Liesa if nobody swings at my artifacts this cycle."
  in
  printf "Echo filter -> copied=%b fresh=%b\n" copied fresh;
  (* 3. Partial JSON salvage extracts speak + text even when private_plan truncates *)
  let truncated =
    {|{"speak": true, "text": "Hold fire on me and I'll wipe Golbez next turn.", "private_plan": "Actually keeping my wipe for Liesa if|}
  in
  (match Openai_agent.salvage_talk_json truncated with
   | Some (true, text, None) -> printf "Salvaged talk: %s\n" text
   | _ -> printf "Salvage failed\n");
  [%expect
    {|
    UTF-8 safe: true (Khârn ...)
    Echo filter -> copied=true fresh=false
    Salvaged talk: Hold fire on me and I'll wipe Golbez next turn.
    |}]
;;

let%expect_test "Decision_recorded audit events and public deed log in prompt view" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let make_agents () =
      [ Seat.Seat_0, Heuristic_agent.create ~persona:Politician ()
      ; Seat.Seat_1, Heuristic_agent.create ~persona:Aggro_police ()
      ; Seat.Seat_2, Heuristic_agent.create ~persona:Ramp_value ()
      ; Seat.Seat_3, Heuristic_agent.create ~persona:Stack_watcher ()
      ]
    in
    let%bind res =
      Match_runner.run_game
        ~game_id:(Ids.Game_id.of_int 88)
        ~seed:99
        ~max_turns:4
        ~decks:Sample_decks.default_pod
        ~agents:(make_agents ())
        ()
    in
    let m = Result.ok_or_failwith res in
    let decision_events =
      List.count m.events ~f:(fun ev ->
        match ev.payload with
        | Decision_recorded _ -> true
        | _ -> false)
    in
    printf "Decision_recorded events logged > 0: %b\n" (decision_events > 0);
    let engine =
      Core_engine.create
        ~game_id:(Ids.Game_id.of_int 89)
        ~seed:99
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    let prompt_txt = View.Seat_view.to_prompt_text (Core_engine.project_for_seat engine Seat_0) in
    printf
      "Prompt includes RECENT PUBLIC ACTIONS: %b\n"
      (String.is_substring prompt_txt ~substring:"RECENT PUBLIC ACTIONS:");
    return ());
  [%expect
    {|
    Decision_recorded events logged > 0: true
    Prompt includes RECENT PUBLIC ACTIONS: true
    |}]
;;

let%expect_test "main-phase turn-plan batching reduces live agent calls with zero illegal actions" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let run_with_batching ~enable_batching =
      let live_calls = ref 0 in
      let wrap_agent (base : Seat_agent.t) : Seat_agent.t =
        let decide ~decision_id ~tier ~(view : View.Seat_view.t) ~prompt ~retry_error =
          incr live_calls;
          let%map action, meta =
            base.decide ~decision_id ~tier ~view ~prompt ~retry_error
          in
          let queued_plan =
            if not enable_batching
            then []
            else (
              match prompt, action with
              | ( Action.Prompt_kind.Priority choices
                , Action.Choose_legal_index { index; _ } )
                when Seat.equal view.for_seat view.active_seat
                     && Phase.is_main view.phase
                     && List.is_empty view.stack ->
                (match List.nth choices index with
                 | Some (Play_land _) ->
                   (* Queue affordable low-MV non-land permanents/spells from hand, then pass *)
                   let follow_ups =
                     List.filter_map view.my_hand ~f:(fun c ->
                       if (not (Card.Oracle_card.is_land c.oracle))
                          && Card.Oracle_card.mana_value c.oracle <= 3
                       then
                         Some
                           (Action.Turn_plan_step.Play_or_cast
                              { card_id = c.instance_id
                              ; target = None
                              ; mana_constraint = None
                              })
                       else None)
                     |> fun xs -> List.take xs 2
                   in
                   follow_ups @ [ Action.Turn_plan_step.Pass { standing_yield = None } ]
                 | _ -> [])
              | _ -> [])
          in
          action, { meta with queued_plan }
        in
        { base with decide }
      in
      let agents =
        [ Seat.Seat_0, wrap_agent (Heuristic_agent.create ~persona:Politician ())
        ; Seat.Seat_1, wrap_agent (Heuristic_agent.create ~persona:Aggro_police ())
        ; Seat.Seat_2, wrap_agent (Heuristic_agent.create ~persona:Ramp_value ())
        ; Seat.Seat_3, wrap_agent (Heuristic_agent.create ~persona:Stack_watcher ())
        ]
      in
      let%map res =
        Match_runner.run_game
          ~game_id:(Ids.Game_id.of_int 201)
          ~seed:2026
          ~max_turns:8
          ~enable_talk:false
          ~decks:Sample_decks.default_pod
          ~agents
          ()
      in
      let m = Result.ok_or_failwith res in
      let batched =
        List.count m.events ~f:(fun ev ->
          match ev.payload with
          | Decision_recorded { source = Planned_batch; _ } -> true
          | _ -> false)
      in
      !live_calls, batched, m.stats.decisions_requested, m.stats.illegal_actions_rejected
    in
    let%bind base_calls, base_batched, base_dec, base_illegal =
      run_with_batching ~enable_batching:false
    in
    let%bind plan_calls, plan_batched, plan_dec, plan_illegal =
      run_with_batching ~enable_batching:true
    in
    printf
      "Baseline: batched=%d live_eq_decisions=%b illegal=%d\n"
      base_batched
      (base_calls = base_dec)
      base_illegal;
    printf
      "Turn-plan: batched>0=%b live_plus_batched_eq_decisions=%b live_lt_decisions=%b illegal=%d\n"
      (plan_batched > 0)
      (plan_calls + plan_batched = plan_dec)
      (plan_calls < plan_dec)
      plan_illegal;
    return ());
  [%expect
    {|
    Baseline: batched=0 live_eq_decisions=true illegal=0
    Turn-plan: batched>0=true live_plus_batched_eq_decisions=true live_lt_decisions=true illegal=0
    |}]
;;

let%expect_test "turn-plan aborts on illegal step, targeted spells, opponent actions, and own draws" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    (* 1. Illegal queued step (non-existent card_999999) falls back to live agent with 0 engine rejections *)
    let live_after_illegal = ref false in
    let queued_bad_once = ref false in
    let wrap_bad (base : Seat_agent.t) : Seat_agent.t =
      let decide ~decision_id ~tier ~(view : View.Seat_view.t) ~prompt ~retry_error =
        if !queued_bad_once && Seat.equal view.for_seat Seat_0
        then live_after_illegal := true;
        let%map action, meta = base.decide ~decision_id ~tier ~view ~prompt ~retry_error in
        if (not !queued_bad_once)
           && Seat.equal view.for_seat Seat_0
           && Seat.equal view.active_seat Seat_0
           && Phase.is_main view.phase
           && List.is_empty view.stack
        then (
          match prompt, action with
          | Priority choices, Choose_legal_index { index; _ } ->
            (match List.nth choices index with
             | Some (Play_land _) ->
               queued_bad_once := true;
               let bad_step =
                 Action.Turn_plan_step.Play_or_cast
                   { card_id = Ids.Card_instance_id.of_int 999999
                   ; target = None
                   ; mana_constraint = None
                   }
               in
               action, { meta with queued_plan = [ bad_step ] }
             | _ -> action, meta)
          | _ -> action, meta)
        else action, meta
      in
      { base with decide }
    in
    let agents =
      [ Seat.Seat_0, wrap_bad (Heuristic_agent.create ~persona:Politician ())
      ; Seat.Seat_1, Heuristic_agent.create ~persona:Aggro_police ()
      ; Seat.Seat_2, Heuristic_agent.create ~persona:Ramp_value ()
      ; Seat.Seat_3, Heuristic_agent.create ~persona:Stack_watcher ()
      ]
    in
    let%bind res =
      Match_runner.run_game
        ~game_id:(Ids.Game_id.of_int 202)
        ~seed:42
        ~max_turns:5
        ~enable_talk:false
        ~decks:Sample_decks.default_pod
        ~agents
        ()
    in
    let m = Result.ok_or_failwith res in
    printf
      "Illegal-step fallback: queued=%b resumed_live=%b illegal_rejected=%d\n"
      !queued_bad_once
      !live_after_illegal
      m.stats.illegal_actions_rejected;
    (* 2. Verify Turn_plan_step.resolve_in_choices rejects untargeted plan for single- AND multi-target spells *)
    let single_target_choices =
      [ Action.Legal_choice.Pass
      ; Action.Legal_choice.Cast_spell
          { card_id = Ids.Card_instance_id.of_int 10
          ; card_name = "Lightning Bolt"
          ; from_command_zone = false
          ; effective_mana_value = 1
          ; target = Some (Player Seat_1)
          }
      ]
    in
    let multi_target_choices =
      single_target_choices
      @ [ Action.Legal_choice.Cast_spell
            { card_id = Ids.Card_instance_id.of_int 10
            ; card_name = "Lightning Bolt"
            ; from_command_zone = false
            ; effective_mana_value = 1
            ; target = Some (Player Seat_2)
            }
        ]
    in
    let sole_untargeted =
      Action.Turn_plan_step.resolve_in_choices
        (Play_or_cast
           { card_id = Ids.Card_instance_id.of_int 10
           ; target = None
           ; mana_constraint = None
           })
        single_target_choices
    in
    let ambig =
      Action.Turn_plan_step.resolve_in_choices
        (Play_or_cast
           { card_id = Ids.Card_instance_id.of_int 10
           ; target = None
           ; mana_constraint = None
           })
        multi_target_choices
    in
    let exact =
      Action.Turn_plan_step.resolve_in_choices
        (Play_or_cast
           { card_id = Ids.Card_instance_id.of_int 10
           ; target = Some (Player Seat_2)
           ; mana_constraint = None
           })
        multi_target_choices
    in
    printf
      "Sole-target without target rejected=%b | Ambiguous rejected=%b | Exact resolved=%s\n"
      (Option.is_none sole_untargeted)
      (Option.is_none ambig)
      (Option.value_map exact ~default:"none" ~f:(fun a -> Sexp.to_string (Action.sexp_of_t a)));
    (* 3. Deterministic scripted engine verifying ALL 5 interruption triggers cancel queued plan:
       opponent cast, counterspell, permanent destruction of plan seat, opponent talk, and own draw. *)
    let test_interrupt ~label ~interrupt_payload ~expect_interrupted =
      let module Scripted_engine : Engine_intf.S = struct
        type t =
          { mutable step : int
          ; mutable interrupt_emitted : bool
          ; mutable next_seq : int
          ; mutable events_rev : Event.t list
          ; mutable outcome : Event.Game_outcome.t option
          }

        let emit t payload =
          t.next_seq <- t.next_seq + 1;
          t.events_rev
          <- { Event.seq = Ids.Event_seq.of_int t.next_seq; turn = 1; payload }
             :: t.events_rev
        ;;

        let create ~game_id:_ ~seed:_ ?max_turns:_ ?enable_talk:_ ~decks:_ () =
          Ok { step = 0; interrupt_emitted = false; next_seq = 0; events_rev = []; outcome = None }
        ;;

        let game_id _ = Ids.Game_id.of_int 1
        let deck_name _ _ = "Scripted"
        let deck_primer _ _ = "Scripted"

        let land_choice =
          Action.Legal_choice.Play_land
            { card_id = Ids.Card_instance_id.of_int 1; card_name = "Island" }
        ;;

        let advance t =
          match t.outcome with
          | Some o -> Engine_intf.Step_result.Finished o
          | None ->
            if t.step = 1 && not t.interrupt_emitted
            then (
              t.interrupt_emitted <- true;
              Option.iter interrupt_payload ~f:(emit t));
            if t.step >= 2
            then (
              let o = Event.Game_outcome.Winner Seat_0 in
              t.outcome <- Some o;
              Engine_intf.Step_result.Finished o)
            else
              Engine_intf.Step_result.Needs_decision
                { seat = Seat_0
                ; tier = Tier_1_routine
                ; prompt = Priority [ Pass; land_choice ]
                }
        ;;

        let apply_action t seat _action =
          t.step <- t.step + 1;
          if t.step = 1
          then
            emit t (Land_played { seat; card_id = Ids.Card_instance_id.of_int 1; card_name = "Island" });
          Ok ()
        ;;

        let record_speech _ _ _ _ = ()
        let record_audit_event t payload = emit t payload
        let reveal_card_to_seat _ ~card_id:_ ~viewer:_ = ()
        let events t = List.rev t.events_rev

        let project_for_seat _ for_seat : View.Seat_view.t =
          { game_id = Ids.Game_id.of_int 1
          ; for_seat
          ; turn = 1
          ; active_seat = Seat_0
          ; priority_seat = Seat_0
          ; phase = Precombat_main
          ; players = []
          ; battlefield = []
          ; stack = []
          ; my_hand = []
          ; privately_revealed_to_me = []
          ; recent_talk = []
          ; recent_public_log = []
          }
        ;;

        let stats _ : Engine_intf.Engine_stats.t =
          { raw_priority_checks = 2
          ; auto_passes_compressed = 0
          ; decisions_requested = 2
          ; tier_1_decisions = 2
          ; tier_2_decisions = 0
          ; talk_windows_opened = 0
          ; utterances_spoken = 0
          ; illegal_actions_rejected = 0
          ; turns_elapsed = 1
          }
        ;;
      end
      in
      let module Runner = Match_runner.Make (Scripted_engine) in
      let live_calls = ref 0 in
      let make_agent () : Seat_agent.t =
        { name = "scripted"
        ; on_seat_assigned = (fun ~game_id:_ ~seat:_ ~deck_name:_ ~deck_primer:_ -> return ())
        ; decide =
            (fun ~decision_id:_ ~tier:_ ~view:_ ~prompt:_ ~retry_error:_ ->
              incr live_calls;
              if !live_calls = 1
              then
                return
                  ( Action.Choose_legal_index { index = 1; mana_constraint = None }
                  , { (Seat_agent.Decision_meta.heuristic ()) with
                      queued_plan = [ Action.Turn_plan_step.Pass { standing_yield = None } ]
                    } )
              else return (Action.Pass { standing_yield = None }, Seat_agent.Decision_meta.heuristic ()))
        ; speak = (fun ~window_id:_ ~trigger:_ ~view:_ ~max_chars:_ -> return Seat_agent.Speak_result.silent)
        ; on_deal_agreed = (fun ~deal:_ -> ())
        ; on_game_over = (fun ~game_id:_ ~outcome:_ -> return ())
        }
      in
      let agents = List.map Seat.all ~f:(fun s -> s, make_agent ()) in
      let%map res =
        Runner.run_game
          ~game_id:(Ids.Game_id.of_int 1)
          ~seed:1
          ~decks:Sample_decks.default_pod
          ~agents
          ()
      in
      let m = Result.ok_or_failwith res in
      let batched =
        List.count m.events ~f:(fun ev ->
          match ev.payload with
          | Decision_recorded { source = Planned_batch; _ } -> true
          | _ -> false)
      in
      let interrupted = !live_calls = 2 && batched = 0 in
      printf "%s: interrupted=%b (expected=%b)\n" label interrupted expect_interrupted
    in
    let%bind () =
      test_interrupt
        ~label:"no_interrupt"
        ~interrupt_payload:None
        ~expect_interrupted:false
    in
    let%bind () =
      test_interrupt
        ~label:"opponent_cast"
        ~interrupt_payload:
          (Some
             (Event.Payload.Spell_cast
                { seat = Seat_1
                ; stack_id = Ids.Stack_item_id.of_int 1
                ; card_name = "Swords to Plowshares"
                ; from_command_zone = false
                ; target = None
                }))
        ~expect_interrupted:true
    in
    let%bind () =
      test_interrupt
        ~label:"counterspell"
        ~interrupt_payload:
          (Some
             (Event.Payload.Stack_countered
                { stack_id = Ids.Stack_item_id.of_int 1
                ; card_name = "Sol Ring"
                ; countered_by = Seat_2
                }))
        ~expect_interrupted:true
    in
    let%bind () =
      test_interrupt
        ~label:"own_permanent_destroyed"
        ~interrupt_payload:
          (Some
             (Event.Payload.Permanent_destroyed
                { card_id = Ids.Card_instance_id.of_int 5
                ; card_name = "Sol Ring"
                ; owner = Seat_0
                ; returned_to_command_zone = false
                }))
        ~expect_interrupted:true
    in
    let%bind () =
      test_interrupt
        ~label:"opponent_talk"
        ~interrupt_payload:
          (Some
             (Event.Payload.Talk_spoken
                { utterance =
                    { seq = Ids.Event_seq.of_int 99
                    ; turn = 1
                    ; speaker = Seat_3
                    ; trigger = High_leverage_stack { caster = Seat_0; spell_name = "Sol Ring" }
                    ; text = "Wait before you pass."
                    }
                ; private_plan_audit = None
                }))
        ~expect_interrupted:true
    in
    let%bind () =
      test_interrupt
        ~label:"own_card_drawn"
        ~interrupt_payload:
          (Some (Event.Payload.Card_drawn { seat = Seat_0; card_name_private = "Sol Ring" }))
        ~expect_interrupted:true
    in
    return ());
  [%expect
    {|
    Illegal-step fallback: queued=true resumed_live=true illegal_rejected=0
    Sole-target without target rejected=true | Ambiguous rejected=true | Exact resolved=(Choose_legal_index(index 2)(mana_constraint()))
    no_interrupt: interrupted=false (expected=false)
    opponent_cast: interrupted=true (expected=true)
    counterspell: interrupted=true (expected=true)
    own_permanent_destroyed: interrupted=true (expected=true)
    opponent_talk: interrupted=true (expected=true)
    own_card_drawn: interrupted=true (expected=true)
    |}]
;;

let%expect_test "sequential bargaining, anti-echo structured Accept, and retroactive/deed reconciliation" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    (* 1. Live Match_runner sequential Offer -> Counteroffer -> Accept lifecycle *)
    let deals_seen_by_seat0 = ref [] in
    let scripted_speaker ~seat (base : Seat_agent.t) : Seat_agent.t =
      let on_deal_agreed ~deal =
        if Seat.equal seat Seat_0 then deals_seen_by_seat0 := deal :: !deals_seen_by_seat0;
        base.on_deal_agreed ~deal
      in
      let speak ~window_id:_ ~(trigger : Table_talk.Trigger.t) ~(view : View.Seat_view.t) ~max_chars =
        let res =
          match seat, trigger with
          | Seat.Seat_0, Start_of_turn { active = Seat_0 } when view.turn = 3 ->
            { Seat_agent.Speak_result.submission =
                Table_talk.Submission.sanitize
                  ~max_chars
                  (Speak
                     { text = "Seat_1, truce for one turn while we deal with Seat_2?"
                     ; private_plan = Some "Buy time to cast my commander."
                     })
            ; intent =
                Some
                  (Table_talk.Deal_intent.Propose
                     { to_seat = Some Seat_1
                     ; kind = Truce
                     ; summary = "1-turn truce"
                     ; duration_turns = 1
                     })
            }
          | Seat.Seat_1, Deal_reply { proposer = Seat_0; allow_counter = true; _ } ->
            { Seat_agent.Speak_result.submission =
                Table_talk.Submission.sanitize
                  ~max_chars
                  (Speak
                     { text = "Counteroffer Seat_0: don't attack me and I'll spare your board."
                     ; private_plan = Some "Protect my creatures from wipes."
                     })
            ; intent =
                Some
                  (Table_talk.Deal_intent.Counteroffer
                     { to_seat = Seat_0
                     ; kind = Spare_board
                     ; summary = "Seat_0 spares Seat_1's board"
                     ; duration_turns = 1
                     })
            }
          | Seat.Seat_0, Deal_reply { proposer = Seat_1; allow_counter = false; _ } ->
            { Seat_agent.Speak_result.submission =
                Table_talk.Submission.sanitize
                  ~max_chars
                  (Speak
                     { text = "Deal, Seat_1—your board is safe until next cycle."
                     ; private_plan = Some "Honor unless Seat_1 threatens lethal."
                     })
            ; intent = Some (Table_talk.Deal_intent.Accept { proposer = Seat_1 })
            }
          | _ -> Seat_agent.Speak_result.silent
        in
        return res
      in
      { base with speak; on_deal_agreed }
    in
    let agents =
      [ Seat.Seat_0, scripted_speaker ~seat:Seat_0 (Heuristic_agent.create ~persona:Politician ())
      ; Seat.Seat_1, scripted_speaker ~seat:Seat_1 (Heuristic_agent.create ~persona:Aggro_police ())
      ; Seat.Seat_2, scripted_speaker ~seat:Seat_2 (Heuristic_agent.create ~persona:Ramp_value ())
      ; Seat.Seat_3, scripted_speaker ~seat:Seat_3 (Heuristic_agent.create ~persona:Stack_watcher ())
      ]
    in
    let%bind res =
      Match_runner.run_game
        ~game_id:(Ids.Game_id.of_int 203)
        ~seed:77
        ~max_turns:5
        ~enable_talk:true
        ~decks:Sample_decks.default_pod
        ~agents
        ()
    in
    let m = Result.ok_or_failwith res in
    let agreed_count =
      List.count m.events ~f:(fun ev ->
        match ev.payload with
        | Deal_agreed _ -> true
        | _ -> false)
    in
    let honored_count =
      List.count m.events ~f:(fun ev ->
        match ev.payload with
        | Deal_status_changed { deal = { status = Honored; _ }; _ } -> true
        | _ -> false)
    in
    let broken_count =
      List.count m.events ~f:(fun ev ->
        match ev.payload with
        | Deal_status_changed { deal = { status = Broken; _ }; _ } -> true
        | _ -> false)
    in
    printf
      "Match sequential counteroffer: agreed=%d seat0_notified=%d honored=%d broken=%d\n"
      agreed_count
      (List.length !deals_seen_by_seat0)
      honored_count
      broken_count;
    (* 2. Item 1 e2e regression: truce proposed to the seat that ALREADY hit us must NEVER
       break retroactively with zero damaging events between Deal_agreed and Deal_status_changed. *)
    let last_attacker_of_me (view : View.Seat_view.t) =
      let me = Seat.to_string view.for_seat in
      let cur = ref None in
      let found = ref None in
      List.iter view.recent_public_log ~f:(fun line ->
        if String.is_substring line ~substring:" attacked with "
        then
          cur
          := List.find Seat.all ~f:(fun s ->
               String.is_substring line ~substring:(Seat.to_string s ^ " attacked with "))
        else if String.is_substring line ~substring:"] Combat: "
                && String.is_substring line ~substring:(" to " ^ me)
        then found := !cur);
      Option.filter !found ~f:(fun s -> not (Seat.equal s view.for_seat))
    in
    let retro_breaks = ref 0 in
    let e2e_agreed = ref 0 in
    let e2e_honored = ref 0 in
    let e2e_real_broken = ref 0 in
    let%bind () =
      Deferred.List.iter ~how:`Sequential [ 500; 501; 502; 503; 504; 505 ] ~f:(fun seed ->
        let wrap seat (base : Seat_agent.t) : Seat_agent.t =
          let speak ~window_id:_ ~(trigger : Table_talk.Trigger.t) ~(view : View.Seat_view.t) ~max_chars:_ =
            let res =
              match trigger with
              | Start_of_turn { active } when Seat.equal active seat ->
                (match last_attacker_of_me view with
                 | Some target ->
                   { Seat_agent.Speak_result.submission =
                       Speak
                         { text =
                             sprintf
                               "Peace offering %d to %s."
                               ((view.turn * 10) + Seat.to_int seat)
                               (Seat.to_string target)
                         ; private_plan = None
                         }
                   ; intent =
                       Some
                         (Propose
                            { to_seat = Some target
                            ; kind = Truce
                            ; summary = "truce"
                            ; duration_turns = 1
                            })
                   }
                 | None -> Seat_agent.Speak_result.silent)
              | Deal_reply { proposer; _ } ->
                (* Deliberately repeat the exact same prose to ALSO verify Item 5:
                   anti-echo never swallows structured Accept intents! *)
                { Seat_agent.Speak_result.submission =
                    Speak
                      { text = "Deal, I'll hold up my end this cycle."
                      ; private_plan = None
                      }
                ; intent = Some (Accept { proposer })
                }
              | _ -> Seat_agent.Speak_result.silent
            in
            return res
          in
          { base with speak }
        in
        let agents =
          [ Seat.Seat_0, wrap Seat_0 (Heuristic_agent.create ~persona:Politician ())
          ; Seat.Seat_1, wrap Seat_1 (Heuristic_agent.create ~persona:Aggro_police ())
          ; Seat.Seat_2, wrap Seat_2 (Heuristic_agent.create ~persona:Ramp_value ())
          ; Seat.Seat_3, wrap Seat_3 (Heuristic_agent.create ~persona:Stack_watcher ())
          ]
        in
        let%map r =
          Match_runner.run_game
            ~game_id:(Ids.Game_id.of_int seed)
            ~seed
            ~max_turns:9
            ~enable_talk:true
            ~decks:Sample_decks.default_pod
            ~agents
            ()
        in
        let m = Result.ok_or_failwith r in
        let evs = Array.of_list m.events in
        Array.iteri evs ~f:(fun i ev ->
          match ev.payload with
          | Deal_agreed { deal } ->
            incr e2e_agreed;
            let status_ev =
              Array.findi evs ~f:(fun j e ->
                j > i
                &&
                match e.payload with
                | Deal_status_changed { deal = d; _ } ->
                  Seat.equal d.proposer deal.proposer
                  && Seat.equal d.counterparty deal.counterparty
                  && d.created_seq = deal.created_seq
                | _ -> false)
            in
            (match status_ev with
             | Some (_, { payload = Deal_status_changed { deal = { status = Honored; _ }; _ }; _ }) ->
               incr e2e_honored
             | Some (j, { payload = Deal_status_changed { deal = { status = Broken; _ }; _ }; _ }) ->
               let harmful_between =
                 Array.existsi evs ~f:(fun k e ->
                   k > i
                   && k < j
                   &&
                   match e.payload with
                   | Combat_damage_dealt _ | Stack_resolved _ | Life_changed _
                   | Permanent_destroyed _ | Stack_countered _ -> true
                   | _ -> false)
               in
               if harmful_between then incr e2e_real_broken else incr retro_breaks
             | _ -> ())
          | _ -> ()))
    in
    printf
      "E2E post-hit truce (6 seeds): agreed>0=%b retro_breaks=%d resolved_honored_or_broken=%b\n"
      (!e2e_agreed > 0)
      !retro_breaks
      (!e2e_honored + !e2e_real_broken > 0);
    (* 3. Item 1 unit check + Item 10 symmetric Dont_attack_me + evicted active deals *)
    let l0 = Table_talk.Social_ledger.empty ~self:Seat_0 in
    let deal_after_combat : Table_talk.Deal_entry.t =
      { proposer = Seat_0
      ; counterparty = Seat_1
      ; kind = Truce
      ; summary = "truce after combat"
      ; turn_made = 3
      ; expires_turn = 4
      ; status = Active
      ; created_seq = 60
      }
    in
    let l_after = Table_talk.Social_ledger.record_deal l0 deal_after_combat in
    let pre_deal_log =
      [ "[T03 #0050] Seat_1 attacked with 1 creature(s)"
      ; "[T03 #0052] Combat: Goblin Guide dealt 2 to Seat_0"
      ; "[T03 #0060] DEAL AGREED (Seat_0 <-> Seat_1, truce until T4): \"truce\""
      ]
    in
    let _, retro_changes =
      Table_talk.Social_ledger.reconcile_with_public_log
        l_after
        ~self:Seat_0
        ~current_turn:3
        ~recent_public_log:pre_deal_log
    in
    printf "Unit pre-deal combat ignored: changes=%d\n" (List.length retro_changes);
    (* Symmetric Dont_attack_me: proposer attacking counterparty also breaks it *)
    let sym_deal : Table_talk.Deal_entry.t =
      { proposer = Seat_0
      ; counterparty = Seat_2
      ; kind = Dont_attack_me
      ; summary = "no attacks"
      ; turn_made = 4
      ; expires_turn = 5
      ; status = Active
      ; created_seq = 40
      }
    in
    let l_sym = Table_talk.Social_ledger.record_deal l0 sym_deal in
    let proposer_attacks_log =
      [ "[T04 #0050] Seat_0 attacked with 1 creature(s)"
      ; "[T04 #0052] Combat: Serra Angel dealt 4 to Seat_2"
      ]
    in
    let _, sym_changes =
      Table_talk.Social_ledger.reconcile_with_public_log
        l_sym
        ~self:Seat_0
        ~current_turn:4
        ~recent_public_log:proposer_attacks_log
    in
    printf
      "Symmetric Dont_attack_me broken by proposer: %b\n"
      (match sym_changes with
       | [ ({ status = Broken; _ }, Some Seat_0, _) ] -> true
       | _ -> false);
    (* Eviction of active deals past cap emits Expired deal *)
    let mk_deal i kind : Table_talk.Deal_entry.t =
      { proposer = Seat_0
      ; counterparty = Seat_1
      ; kind
      ; summary = sprintf "d%d" i
      ; turn_made = 1
      ; expires_turn = 10
      ; status = Active
      ; created_seq = i
      }
    in
    let kinds =
      [ Table_talk.Deal_kind.Truce
      ; Dont_attack_me
      ; Spare_board
      ; Attack_seat { target = Seat_2 }
      ; Attack_seat { target = Seat_3 }
      ; Help_stop { target = Seat_2 }
      ; Help_stop { target = Seat_3 }
      ]
    in
    let _, total_evicted =
      List.foldi kinds ~init:(l0, 0) ~f:(fun i (acc, ev_n) k ->
        let acc', evicted =
          Table_talk.Social_ledger.record_deal_with_evicted acc (mk_deal (i + 1) k)
        in
        acc', ev_n + List.length evicted)
    in
    printf "Evicted deals on 7th active deal: %d\n" total_evicted;
    return ());
  [%expect
    {|
    Match sequential counteroffer: agreed=1 seat0_notified=1 honored=1 broken=0
    E2E post-hit truce (6 seeds): agreed>0=true retro_breaks=0 resolved_honored_or_broken=true
    Unit pre-deal combat ignored: changes=0
    Symmetric Dont_attack_me broken by proposer: true
    Evicted deals on 7th active deal: 1
    |}]
;;

let%expect_test "item 4 & item 6: conservative text intent, structured deeds, burn-kill & wide-combat hardening" =
  (* 1. Item 4: refusals and damage remarks must NEVER classify as Accept or Propose *)
  let reply_trigger =
    Table_talk.Trigger.Deal_reply { proposer = Seat_0; offer_text = "truce?"; allow_counter = true }
  in
  let bad_replies =
    [ "That's a terrible deal, I'd rather swing at you."
    ; "I don't agree."
    ; "I can't accept that."
    ; "Not a deal I would ever take."
    ; "I disagree, you are the threat."
    ; "Fine words from the player who wiped my board."
    ; "Never. You are dealing 6 a turn to me."
    ]
  in
  let any_false_accept =
    List.exists bad_replies ~f:(fun text ->
      match Table_talk.Deal_intent.infer_from_text ~speaker:Seat_1 ~trigger:reply_trigger ~text with
      | Accept _ | Propose _ | Counteroffer _ -> true
      | Decline _ | Banter -> false)
  in
  let start_trigger = Table_talk.Trigger.Start_of_turn { active = Seat_1 } in
  let any_false_propose =
    List.exists
      [ "Seat_2 has dealt 12 damage to me already."; "If you ask me, Seat_3 is the ideal target." ]
      ~f:(fun text ->
        match Table_talk.Deal_intent.infer_from_text ~speaker:Seat_1 ~trigger:start_trigger ~text with
        | Banter -> false
        | _ -> true)
  in
  let good_accept =
    match
      Table_talk.Deal_intent.infer_from_text
        ~speaker:Seat_1
        ~trigger:reply_trigger
        ~text:"Deal, Seat_0—I'll spare you this cycle."
    with
    | Accept { proposer = Seat_0 } -> true
    | _ -> false
  in
  printf
    "Text intent: false_accept=%b false_propose=%b good_accept=%b\n"
    any_false_accept
    any_false_propose
    good_accept;
  (* 2. Item 6A: Burn kill logged AFTER Resolved must NOT blame next destroy-spell caster *)
  let mk proposer counterparty kind : Table_talk.Deal_entry.t =
    { proposer
    ; counterparty
    ; kind
    ; summary = "s"
    ; turn_made = 4
    ; expires_turn = 5
    ; status = Active
    ; created_seq = 99
    }
  in
  let l_burn =
    Table_talk.Social_ledger.record_deal
      (Table_talk.Social_ledger.empty ~self:Seat_0)
      (mk Seat_2 Seat_3 Spare_board)
  in
  let burn_log =
    [ "[T04 #0100] Seat_1 cast Lightning Bolt"
    ; "[T04 #0101] Resolved Lightning Bolt (Seat_1): Dealt 3 damage to Grizzly Bears"
    ; "[T04 #0102] Seat_2's Grizzly Bears destroyed -> Graveyard"
    ; "[T04 #0105] Seat_3 cast Murder"
    ; "[T04 #0106] Seat_0's Serra Angel destroyed -> Graveyard"
    ; "[T04 #0107] Resolved Murder (Seat_3): Destroyed Serra Angel"
    ]
  in
  let _, burn_ch =
    Table_talk.Social_ledger.reconcile_with_public_log
      l_burn
      ~self:Seat_0
      ~current_turn:4
      ~recent_public_log:burn_log
  in
  printf "Burn-kill does not blame Seat_3: changes=%d\n" (List.length burn_ch);
  (* 3. Item 6B: Wide combat pushing 'attacked with' out of 20-line window STILL caught
     via structured Event.extract_public_deeds_since AND via ~active_seat on text path *)
  let l_wide =
    Table_talk.Social_ledger.record_deal
      (Table_talk.Social_ledger.empty ~self:Seat_0)
      (mk Seat_0 Seat_1 Truce)
  in
  let wide_full =
    [ "[T04 #0100] Seat_1 attacked with 10 creature(s)" ]
    @ List.init 10 ~f:(fun i ->
        sprintf
          "[T04 #%04d] Seat_0 life %d -> %d (combat (Soldier))"
          (101 + (2 * i))
          (40 - i)
          (39 - i))
    @ List.init 10 ~f:(fun i ->
        sprintf
          "[T04 #%04d] Seat_1 life %d -> %d (Soldier lifelink)"
          (102 + (2 * i))
          (40 + i)
          (41 + i))
    @ [ "[T04 #0125] Combat: Soldier dealt 1 to Seat_0; Soldier dealt 1 to Seat_0" ]
  in
  let window_20 = List.rev (List.take (List.rev wide_full) 20) in
  let _, wide_text_ch =
    Table_talk.Social_ledger.reconcile_with_public_log
      ~active_seat:Seat_1
      l_wide
      ~self:Seat_0
      ~current_turn:4
      ~recent_public_log:window_20
  in
  let wide_events : Event.t list =
    [ { seq = Ids.Event_seq.of_int 100
      ; turn = 4
      ; payload = Combat_declared { attacker_seat = Seat_1; attacks = [] }
      }
    ; { seq = Ids.Event_seq.of_int 101
      ; turn = 4
      ; payload =
          Life_changed
            { seat = Seat_0; old_life = 40; new_life = 39; reason = "combat (Soldier)" }
      }
    ]
  in
  let max_seq, struct_deeds = Event.extract_public_deeds_since ~after_seq:99 wide_events in
  let _, wide_struct_ch =
    Table_talk.Social_ledger.reconcile_with_deeds
      l_wide
      ~self:Seat_0
      ~current_turn:4
      ~max_seq
      ~deeds:struct_deeds
  in
  printf
    "Wide combat caught -> text_with_active_seat=%d structured_events=%d\n"
    (List.length wide_text_ch)
    (List.length wide_struct_ch);
  (* 4. Item 6C: TALK line containing ' attacked with ' does NOT reset attacker *)
  let talk_spoof_log =
    [ "[T04 #0100] Seat_1 attacked with 1 creature(s)"
    ; "[T04 #0101] TALK Seat_1: \"Sorry, I attacked with the wrong creature.\""
    ; "[T04 #0103] Combat: Soldier dealt 1 to Seat_0"
    ]
  in
  let _, spoof_ch =
    Table_talk.Social_ledger.reconcile_with_public_log
      l_wide
      ~self:Seat_0
      ~current_turn:4
      ~recent_public_log:talk_spoof_log
  in
  printf
    "TALK spoof does not hide combat break: %b\n"
    (match spoof_ch with
     | [ ({ status = Broken; _ }, Some Seat_1, _) ] -> true
     | _ -> false);
  [%expect
    {|
    Text intent: false_accept=false false_propose=false good_accept=true
    Burn-kill does not blame Seat_3: changes=0
    Wide combat caught -> text_with_active_seat=1 structured_events=1
    TALK spoof does not hide combat break: true
    |}]
;;

let%expect_test "production to_delta_prompt_text transactional commit, failure rollback, and 12-turn reset" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let call_num = ref 0 in
    let captured_requests = Queue.create () in
    (* Call 1: null content (fails!) -> Call 2..14: OK responses (13 OK calls to trigger 12-turn cap reset!) *)
    let ok_choice =
      {|{"choices":[{"finish_reason":"stop","message":{"content":"{\"choice_index\":1,\"standing_yield\":\"none\",\"plan\":[]}"}}],"usage":{"prompt_tokens":500,"prompt_tokens_details":{"cached_tokens":400},"completion_tokens":16}}|}
    in
    let null_resp =
      {|{"choices":[{"finish_reason":"length","message":{"content":null}}],"usage":{"prompt_tokens":500,"completion_tokens":64}}|}
    in
    let%bind mock_server =
      Tcp.Server.create
        ~on_handler_error:`Ignore
        (Tcp.Where_to_listen.of_port 0)
        (fun _addr reader writer ->
          let rec read_headers content_len =
            match%bind Reader.read_line reader with
            | `Eof -> return content_len
            | `Ok line ->
              let stripped = String.strip line in
              if String.is_empty stripped
              then return content_len
              else (
                let next_len =
                  match String.lsplit2 stripped ~on:':' with
                  | Some (k, v)
                    when String.Caseless.equal (String.strip k) "content-length" ->
                    Int.of_string (String.strip v)
                  | _ -> content_len
                in
                read_headers next_len)
          in
          let%bind len = read_headers 0 in
          let buf = Bytes.create len in
          let%bind _ = Reader.really_read reader buf in
          Queue.enqueue captured_requests (Bytes.to_string buf);
          let resp_body = if !call_num = 0 then null_resp else ok_choice in
          incr call_num;
          let http_resp =
            sprintf
              "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
              (String.length resp_body)
              resp_body
          in
          Writer.write writer http_resp;
          Writer.flushed writer)
    in
    let port = Tcp.Server.listening_on mock_server in
    let telemetry = Openai_agent.Telemetry.create () in
    let cfg = Openai_agent.Endpoint_config.sparky_flare_default ~host:"127.0.0.1" ~port () in
    let agent = Openai_agent.create ~persona:Politician ~tier_1:cfg ~telemetry () in
    let engine =
      Core_engine.create
        ~game_id:(Ids.Game_id.of_int 204)
        ~seed:123
        ~enable_talk:false
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    let%bind () =
      agent.on_seat_assigned
        ~game_id:(Ids.Game_id.of_int 204)
        ~seat:Seat_0
        ~deck_name:"Test"
        ~deck_primer:"Test primer"
    in
    let base_view =
      { (Core_engine.project_for_seat engine Seat_0) with
        active_seat = Seat_0
      ; phase = Phase.Precombat_main
      ; stack = []
      }
    in
    let prompt =
      Action.Prompt_kind.Priority
        [ Pass
        ; Play_land { card_id = Ids.Card_instance_id.of_int 1; card_name = "Plains" }
        ]
    in
    (* 14 calls total: call #1 fails, calls #2..#13 fill 12-turn thread, call #14 resets thread *)
    let%bind () =
      Deferred.List.iter ~how:`Sequential (List.init 14 ~f:Fn.id) ~f:(fun i ->
        let%map _ =
          agent.decide
            ~decision_id:(Ids.Decision_id.of_int (i + 1))
            ~tier:Tier_1_routine
            ~view:base_view
            ~prompt
            ~retry_error:None
        in
        ())
    in
    let%bind () = Tcp.Server.close mock_server in
    let reqs = Queue.to_array captured_requests in
    let inspect req_str =
      let open Yojson.Safe.Util in
      let msgs = Yojson.Safe.from_string req_str |> member "messages" |> to_list in
      let last_user = List.last_exn msgs |> member "content" |> to_string in
      ( List.length msgs
      , String.is_substring last_user ~substring:"NEW CARD ORACLE GLOSSARY:"
      , String.is_substring last_user ~substring:"NEW PUBLIC ACTIONS:" )
    in
    let m2, g2, l2 = inspect reqs.(1) in
    let m3, g3, l3 = inspect reqs.(2) in
    let m13, _, _ = inspect reqs.(12) in
    let m14, g14, l14 = inspect reqs.(13) in
    printf "After failed call #1 -> call #2: msgs=%d has_glossary=%b has_log=%b\n" m2 g2 l2;
    printf "After OK call #2 -> call #3: msgs=%d has_glossary=%b has_log=%b\n" m3 g3 l3;
    printf "At 12-turn cap -> call #13 msgs=%d | call #14 reset: msgs=%d has_glossary=%b has_log=%b\n"
      m13 m14 g14 l14;
    return ());
  [%expect
    {|
    After failed call #1 -> call #2: msgs=2 has_glossary=true has_log=true
    After OK call #2 -> call #3: msgs=4 has_glossary=false has_log=false
    At 12-turn cap -> call #13 msgs=24 | call #14 reset: msgs=2 has_glossary=true has_log=true
    |}]
;;

let%expect_test "Openai_agent mock server: out-of-range index, invalid JSON telemetry, talk null no double-count" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let call_num = ref 0 in
    let responses =
      [| {|{"choices":[{"finish_reason":"stop","message":{"content":"{\"choice_index\":1,\"standing_yield\":\"none\",\"plan\":[\"card_42\",\"pass\"]}"}}],"usage":{"prompt_tokens":800,"prompt_tokens_details":{"cached_tokens":600},"completion_tokens":24,"completion_tokens_details":{"reasoning_tokens":8}}}|}
       ; {|{"choices":[{"finish_reason":"length","message":{"content":"{\"speak\":true,\"text\":\"Hold fire on me and I won't wipe.\",\"private_plan\":\"actually keeping"}}],"usage":{"prompt_tokens":900,"completion_tokens":64}}|}
       ; {|{"choices":[{"finish_reason":"stop","message":{"content":"{\"choice_index\":7,\"standing_yield\":\"until_my_turn\",\"plan\":[]}"}}],"usage":{"prompt_tokens":800,"completion_tokens":18}}|}
       ; {|{"choices":[{"finish_reason":"stop","message":{"content":"not valid json at all"}}],"usage":{"prompt_tokens":800,"completion_tokens":12}}|}
       ; {|{"choices":[{"finish_reason":"length","message":{"content":null}}],"usage":{"prompt_tokens":800,"completion_tokens":64}}|}
      |]
    in
    let%bind mock_server =
      Tcp.Server.create
        ~on_handler_error:`Ignore
        (Tcp.Where_to_listen.of_port 0)
        (fun _addr reader writer ->
          let rec read_headers content_len =
            match%bind Reader.read_line reader with
            | `Eof -> return content_len
            | `Ok line ->
              let stripped = String.strip line in
              if String.is_empty stripped
              then return content_len
              else (
                let next_len =
                  match String.lsplit2 stripped ~on:':' with
                  | Some (k, v)
                    when String.Caseless.equal (String.strip k) "content-length" ->
                    Int.of_string (String.strip v)
                  | _ -> content_len
                in
                read_headers next_len)
          in
          let%bind len = read_headers 0 in
          let buf = Bytes.create len in
          let%bind _ = Reader.really_read reader buf in
          let idx = Int.min !call_num (Array.length responses - 1) in
          incr call_num;
          let resp_body = responses.(idx) in
          let http_resp =
            sprintf
              "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
              (String.length resp_body)
              resp_body
          in
          Writer.write writer http_resp;
          Writer.flushed writer)
    in
    let port = Tcp.Server.listening_on mock_server in
    let telemetry = Openai_agent.Telemetry.create () in
    let cfg =
      Openai_agent.Endpoint_config.sparky_flare_default ~host:"127.0.0.1" ~port ()
    in
    let agent = Openai_agent.create ~persona:Politician ~tier_1:cfg ~telemetry () in
    let engine =
      Core_engine.create
        ~game_id:(Ids.Game_id.of_int 205)
        ~seed:42
        ~enable_talk:false
        ~decks:Sample_decks.default_pod
        ()
      |> Result.ok_or_failwith
    in
    let%bind () =
      agent.on_seat_assigned
        ~game_id:(Ids.Game_id.of_int 205)
        ~seat:Seat_0
        ~deck_name:"Test"
        ~deck_primer:"Test primer"
    in
    let view =
      { (Core_engine.project_for_seat engine Seat_0) with
        active_seat = Seat_0
      ; phase = Phase.Precombat_main
      ; stack = []
      }
    in
    let prompt =
      Action.Prompt_kind.Priority
        [ Pass
        ; Play_land { card_id = Ids.Card_instance_id.of_int 1; card_name = "Plains" }
        ]
    in
    (* Call 1: OK priority + turn plan *)
    let%bind act1, meta1 =
      agent.decide
        ~decision_id:(Ids.Decision_id.of_int 1)
        ~tier:Tier_1_routine
        ~view
        ~prompt
        ~retry_error:None
    in
    (* Call 2: Salvaged truncated talk JSON *)
    let%bind talk2 =
      agent.speak
        ~window_id:(Ids.Talk_window_id.of_int 1)
        ~trigger:(Attack_bargaining { attacker = Seat_1 })
        ~view
        ~max_chars:180
    in
    (* Call 3 (Item 3): Out-of-range choice_index=7 -> fallback, must NOT honor Until_my_turn *)
    let%bind act3, meta3 =
      agent.decide
        ~decision_id:(Ids.Decision_id.of_int 2)
        ~tier:Tier_1_routine
        ~view
        ~prompt
        ~retry_error:None
    in
    (* Call 4 (Item 8): Invalid JSON in decide -> counted in telemetry, finish_reason is "stop" not raw text *)
    let%bind _act4, meta4 =
      agent.decide
        ~decision_id:(Ids.Decision_id.of_int 3)
        ~tier:Tier_1_routine
        ~view
        ~prompt
        ~retry_error:None
    in
    (* Call 5 (Item 8): Null content in speak -> counted ONCE (not twice!) *)
    let%bind _talk5 =
      agent.speak
        ~window_id:(Ids.Talk_window_id.of_int 2)
        ~trigger:(Attack_bargaining { attacker = Seat_1 })
        ~view
        ~max_chars:180
    in
    let%bind () = Tcp.Server.close mock_server in
    let honored_bad_yield =
      match act3 with
      | Action.Pass { standing_yield = Some Until_my_turn } -> true
      | _ -> false
    in
    printf
      "Call1=%s plan_len=%d cached=%d\n"
      (Sexp.to_string (Action.sexp_of_t act1))
      (List.length meta1.queued_plan)
      meta1.cached_tokens;
    printf
      "Call2_talk=%s\n"
      (match talk2.submission with
       | Speak { text; _ } -> text
       | Silent -> "SILENT");
    printf
      "Call3_oor_fallback=%b honored_bad_yield=%b\n"
      (match meta3.source with Fallback_after_error _ -> true | _ -> false)
      honored_bad_yield;
    printf
      "Call4_invalid_json_fallback=%b finish_reason=%s\n"
      (match meta4.source with Fallback_after_error _ -> true | _ -> false)
      (Option.value meta4.finish_reason ~default:"none");
    let summary = Openai_agent.Telemetry.summary_string telemetry in
    printf
      "Telemetry: calls=%d ok=%d salvaged=%d fallbacks=%d invariant_ok=%b\n"
      (Openai_agent.Telemetry.calls telemetry)
      (Openai_agent.Telemetry.ok_calls telemetry)
      (Openai_agent.Telemetry.salvaged telemetry)
      (Openai_agent.Telemetry.fallbacks telemetry)
      (Openai_agent.Telemetry.calls telemetry
       = Openai_agent.Telemetry.ok_calls telemetry
         + Openai_agent.Telemetry.fallbacks telemetry);
    printf
      "Histogram has oor=%b invalid_json=%b empty_content=%b\n"
      (String.is_substring summary ~substring:"out_of_range_choice_index=1")
      (String.is_substring summary ~substring:"truncated_or_invalid_json=1")
      (String.is_substring summary ~substring:"empty_content_max_tokens=1");
    return ());
  [%expect
    {|
    Call1=(Choose_legal_index(index 1)(mana_constraint())) plan_len=2 cached=600
    Call2_talk=Hold fire on me and I won't wipe.
    Call3_oor_fallback=true honored_bad_yield=false
    Call4_invalid_json_fallback=true finish_reason=stop
    Telemetry: calls=5 ok=2 salvaged=1 fallbacks=3 invariant_ok=true
    Histogram has oor=true invalid_json=true empty_content=true
    |}]
;;

let%expect_test "item 4 & item 9: RPC v2 propagates structured Deal_intent, Deal_agreed, and preserves bin_io tags" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    (* 1. Verify RPC versions bumped to v2 for join_seat and submit_speech *)
    printf
      "RPC versions: join_seat=%d submit_speech=%d\n"
      (Rpc.Pipe_rpc.version Rpc_protocol.join_seat_rpc)
      (Rpc.Rpc.version Rpc_protocol.submit_speech_rpc);
    (* 2. Verify live Async_rpc v2 round-trip carries structured Propose/Accept AND delivers Deal_agreed *)
    let%bind server =
      Rpc_server.start_single_match_server
        ~game_id:(Ids.Game_id.of_int 209)
        ~seed:77
        ~max_turns:4
        ~rpc_port:0
        ~json_port:0
        ~expected_remote_seats:4
        ~decks:Sample_decks.default_pod
        ()
    in
    let port = Rpc_server.Running_server.rpc_port server in
    let remote_deals_received = ref 0 in
    let make_rpc_agent seat persona =
      let base = Heuristic_agent.create ~persona () in
      let on_deal_agreed ~deal =
        incr remote_deals_received;
        base.on_deal_agreed ~deal
      in
      let speak ~window_id:_ ~(trigger : Table_talk.Trigger.t) ~(view : View.Seat_view.t) ~max_chars:_ =
        match seat, trigger with
        | Seat.Seat_0, Start_of_turn { active = Seat_0 } when view.turn = 3 ->
          return
            { Seat_agent.Speak_result.submission =
                Speak { text = "RPC truce pitch for Seat_1?"; private_plan = None }
            ; intent =
                Some
                  (Table_talk.Deal_intent.Propose
                     { to_seat = Some Seat_1
                     ; kind = Truce
                     ; summary = "rpc truce"
                     ; duration_turns = 1
                     })
            }
        | Seat.Seat_1, Deal_reply { proposer = Seat_0; _ } ->
          return
            { Seat_agent.Speak_result.submission =
                Speak { text = "Acknowledged, Seat_0."; private_plan = None }
            ; intent = Some (Table_talk.Deal_intent.Accept { proposer = Seat_0 })
            }
        | _ -> return Seat_agent.Speak_result.silent
      in
      { base with speak; on_deal_agreed }
    in
    let seats =
      [ Seat.Seat_0, Heuristic_agent.Persona.Politician
      ; Seat.Seat_1, Heuristic_agent.Persona.Aggro_police
      ; Seat.Seat_2, Heuristic_agent.Persona.Ramp_value
      ; Seat.Seat_3, Heuristic_agent.Persona.Stack_watcher
      ]
    in
    let clients_d =
      Deferred.List.map ~how:`Parallel seats ~f:(fun (seat, persona) ->
        let agent = make_rpc_agent seat persona in
        Rpc_server.run_async_rpc_seat_client
          ~host:"127.0.0.1"
          ~port
          ~preferred_seat:seat
          ~agent
          ())
    in
    let%bind server_res = Rpc_server.Running_server.wait_for_match_result server in
    let%bind _ = clients_d in
    let%bind () = Rpc_server.Running_server.close server in
    let m = Result.ok_or_failwith server_res in
    let agreed =
      List.count m.events ~f:(fun ev ->
        match ev.payload with
        | Deal_agreed _ -> true
        | _ -> false)
    in
    (* Notice Seat_1's text "Acknowledged, Seat_0." would NOT infer Accept from text alone,
       proving the structured intent travelled over Async_rpc v2! *)
    printf "RPC v2 deal agreed=%d remote_seats_notified=%d\n" agreed !remote_deals_received;
    return ());
  [%expect
    {|
    RPC versions: join_seat=2 submit_speech=2
    RPC v2 deal agreed=1 remote_seats_notified=4
    |}]
;;

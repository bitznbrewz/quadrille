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

let%expect_test "turn-plan aborts cleanly on illegal step and on opponent stack response" =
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
    (* 2. Verify Turn_plan_step.resolve_in_choices rejects ambiguous targets and missing cards *)
    let choices =
      [ Action.Legal_choice.Pass
      ; Action.Legal_choice.Cast_spell
          { card_id = Ids.Card_instance_id.of_int 10
          ; card_name = "Lightning Bolt"
          ; from_command_zone = false
          ; effective_mana_value = 1
          ; target = Some (Player Seat_1)
          }
      ; Action.Legal_choice.Cast_spell
          { card_id = Ids.Card_instance_id.of_int 10
          ; card_name = "Lightning Bolt"
          ; from_command_zone = false
          ; effective_mana_value = 1
          ; target = Some (Player Seat_2)
          }
      ]
    in
    let ambig =
      Action.Turn_plan_step.resolve_in_choices
        (Play_or_cast
           { card_id = Ids.Card_instance_id.of_int 10
           ; target = None
           ; mana_constraint = None
           })
        choices
    in
    let exact =
      Action.Turn_plan_step.resolve_in_choices
        (Play_or_cast
           { card_id = Ids.Card_instance_id.of_int 10
           ; target = Some (Player Seat_2)
           ; mana_constraint = None
           })
        choices
    in
    printf
      "Ambiguous target rejected=%b | Exact target resolved=%s\n"
      (Option.is_none ambig)
      (Option.value_map exact ~default:"none" ~f:(fun a -> Sexp.to_string (Action.sexp_of_t a)));
    return ());
  [%expect
    {|
    Illegal-step fallback: queued=true resumed_live=true illegal_rejected=0
    Ambiguous target rejected=true | Exact target resolved=(Choose_legal_index(index 2)(mana_constraint()))
    |}]
;;

let%expect_test "sequential offer -> counteroffer -> accept bargaining and Social_ledger deed reconciliation" =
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
    let status_changed_count =
      List.count m.events ~f:(fun ev ->
        match ev.payload with
        | Deal_status_changed _ -> true
        | _ -> false)
    in
    printf
      "Match sequential counteroffer: agreed=%d seat0_notified=%d status_resolved=%d\n"
      agreed_count
      (List.length !deals_seen_by_seat0)
      status_changed_count;
    (* 2. Deterministic Social_ledger reconciliation for Broken vs Honored deeds *)
    let l0 = Table_talk.Social_ledger.empty ~self:Seat_0 in
    let deal_no_atk : Table_talk.Deal_entry.t =
      { proposer = Seat_0
      ; counterparty = Seat_2
      ; kind = Dont_attack_me
      ; summary = "Don't attack Seat_0 on T4"
      ; turn_made = 4
      ; expires_turn = 5
      ; status = Active
      }
    in
    let deal_truce : Table_talk.Deal_entry.t =
      { proposer = Seat_0
      ; counterparty = Seat_3
      ; kind = Truce
      ; summary = "Truce with Seat_3 through T5"
      ; turn_made = 4
      ; expires_turn = 5
      ; status = Active
      }
    in
    let l1 =
      l0
      |> Fn.flip Table_talk.Social_ledger.record_deal deal_no_atk
      |> Fn.flip Table_talk.Social_ledger.record_deal deal_truce
    in
    let betrayal_log =
      [ "[T04 #0050] Seat_2 attacked with 1 creature(s)"
      ; "[T04 #0052] Combat: Liesa, Shroud of Dusk dealt 5 to Seat_0"
      ]
    in
    let l2, changes1 =
      Table_talk.Social_ledger.reconcile_with_public_log
        l1
        ~self:Seat_0
        ~current_turn:4
        ~recent_public_log:betrayal_log
    in
    let l3, changes2 =
      Table_talk.Social_ledger.reconcile_with_public_log
        l2
        ~self:Seat_0
        ~current_turn:6
        ~recent_public_log:betrayal_log
    in
    printf
      "After betrayal: changes=%d Seat_2_trust=%.2f grudges=%d\n"
      (List.length changes1)
      (Table_talk.Social_ledger.trust_of l2 Seat_2)
      (List.length l2.grudges);
    printf
      "After T6 expiry: changes=%d Seat_3_trust=%.2f active_deals=%d\n"
      (List.length changes2)
      (Table_talk.Social_ledger.trust_of l3 Seat_3)
      (List.length l3.active_deals);
    return ());
  [%expect
    {|
    Match sequential counteroffer: agreed=1 seat0_notified=1 status_resolved=1
    After betrayal: changes=1 Seat_2_trust=0.15 grudges=1
    After T6 expiry: changes=1 Seat_3_trust=0.65 active_deals=0
    |}]
;;

let%expect_test "append-only Prompt_history preserves prefix stability across turns" =
  let engine =
    Core_engine.create
      ~game_id:(Ids.Game_id.of_int 204)
      ~seed:123
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  let hist = View.Seat_view.Prompt_history.create () in
  let v1 = Core_engine.project_for_seat engine Seat_0 in
  let stable1, _vol1 = View.Seat_view.to_prompt_parts ~history:hist v1 in
  (* Synthesize a later view with an extra public log line appended *)
  let v2 =
    { v1 with
      turn = 2
    ; recent_public_log = v1.recent_public_log @ [ "[T02 #0999] Seat_1 played land Mountain" ]
    }
  in
  let stable2, _vol2 = View.Seat_view.to_prompt_parts ~history:hist v2 in
  printf "Stable prefix strictly preserved: %b\n" (String.is_prefix stable2 ~prefix:stable1);
  printf "New log line appended: %b\n" (String.is_substring stable2 ~substring:"Seat_1 played land Mountain");
  [%expect
    {|
    Stable prefix strictly preserved: true
    New log line appended: true
    |}]
;;

let%expect_test "Openai_agent mock server: turn-plan parsing, talk salvage, and telemetry accounting" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let call_num = ref 0 in
    let responses =
      [| {|{"choices":[{"finish_reason":"stop","message":{"content":"{\"choice_index\":1,\"standing_yield\":\"none\",\"plan\":[\"card_42\",\"pass\"]}"}}],"usage":{"prompt_tokens":800,"prompt_tokens_details":{"cached_tokens":600},"completion_tokens":24,"completion_tokens_details":{"reasoning_tokens":8}}}|}
       ; {|{"choices":[{"finish_reason":"length","message":{"content":"{\"speak\":true,\"text\":\"Hold fire on me and I won't wipe.\",\"private_plan\":\"actually keeping"}}],"usage":{"prompt_tokens":900,"completion_tokens":64}}|}
       ; {|{"choices":[{"finish_reason":"stop","message":{"content":"{\"wrong_key\":\"oops\"}"}}],"usage":{"prompt_tokens":800,"completion_tokens":12}}|}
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
    (* Call 3: Semantic parse error -> downgraded from ok to fallback *)
    let%bind _act3, meta3 =
      agent.decide
        ~decision_id:(Ids.Decision_id.of_int 2)
        ~tier:Tier_1_routine
        ~view
        ~prompt
        ~retry_error:None
    in
    (* Call 4: Null content (finish_reason=length) -> empty_content_max_tokens fallback *)
    let%bind _act4, meta4 =
      agent.decide
        ~decision_id:(Ids.Decision_id.of_int 3)
        ~tier:Tier_1_routine
        ~view
        ~prompt
        ~retry_error:None
    in
    let%bind () = Tcp.Server.close mock_server in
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
      "Call3_fallback=%b Call4_fallback=%b\n"
      (match meta3.source with Fallback_after_error _ -> true | _ -> false)
      (match meta4.source with Fallback_after_error _ -> true | _ -> false);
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
      "Summary mentions empty_content_max_tokens: %b\n"
      (String.is_substring
         (Openai_agent.Telemetry.summary_string telemetry)
         ~substring:"empty_content_max_tokens");
    return ());
  [%expect
    {|
    Call1=(Choose_legal_index(index 1)(mana_constraint())) plan_len=2 cached=600
    Call2_talk=Hold fire on me and I won't wipe.
    Call3_fallback=true Call4_fallback=true
    Telemetry: calls=4 ok=2 salvaged=1 fallbacks=2 invariant_ok=true
    Summary mentions empty_content_max_tokens: true
    |}]
;;

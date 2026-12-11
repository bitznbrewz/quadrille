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

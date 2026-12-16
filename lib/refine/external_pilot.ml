open! Core
open Async
module Bracket = Quadrille_core.Bracket
module Catalog = Quadrille_core.Catalog
module Decklist = Quadrille_core.Decklist
module Heuristic_agent = Quadrille_pod.Heuristic_agent
module Match_runner = Quadrille_pod.Match_runner
module Openai_agent = Quadrille_pod.Openai_agent
module Rpc_server = Quadrille_pod.Rpc_server
module Seat_agent = Quadrille_pod.Seat_agent
module P_action = Quadrille_protocol.Action
module P_event = Quadrille_protocol.Event
module P_ids = Quadrille_protocol.Ids
module P_seat = Quadrille_protocol.Seat
module P_talk = Quadrille_protocol.Table_talk
module P_view = Quadrille_protocol.View
module R_deck = Quadrille_rules.Deck

let safe_fallback_action (prompt : P_action.Prompt_kind.t) : P_action.t =
  match prompt with
  | Priority _ -> Pass { standing_yield = None }
  | Declare_attackers _ -> Declare_attackers []
  | Declare_blockers _ -> Declare_blockers []
  | Choose_options { min_choices; options; _ } ->
    Choose_option_indices (List.init (Int.min min_choices (List.length options)) ~f:Fn.id)
;;

let parse_seat_json (j : Yojson.Safe.t) : P_seat.t option =
  match j with
  | `Int n -> P_seat.of_int n
  | `String s ->
    (match String.strip s with
     | "Seat_0" | "seat_0" | "0" -> Some P_seat.Seat_0
     | "Seat_1" | "seat_1" | "1" -> Some P_seat.Seat_1
     | "Seat_2" | "seat_2" | "2" -> Some P_seat.Seat_2
     | "Seat_3" | "seat_3" | "3" -> Some P_seat.Seat_3
     | _ -> None)
  | `List [ `String s ] ->
    (match String.strip s with
     | "Seat_0" -> Some P_seat.Seat_0
     | "Seat_1" -> Some P_seat.Seat_1
     | "Seat_2" -> Some P_seat.Seat_2
     | "Seat_3" -> Some P_seat.Seat_3
     | _ -> None)
  | _ -> None
;;

let assoc_member_opt fields key =
  List.Assoc.find fields key ~equal:String.equal
;;

let validate_action_for_prompt ~(prompt : P_action.Prompt_kind.t) (action : P_action.t)
  : (P_action.t, string) Result.t
  =
  match prompt, action with
  | Priority _, Pass _ -> Ok action
  | Priority choices, Choose_legal_index { index; _ } ->
    if index >= 0 && index < List.length choices
    then Ok action
    else
      Error
        (sprintf "choice_index %d out of bounds (0..%d)" index (List.length choices - 1))
  | Declare_attackers { eligible_attackers; legal_defenders }, Declare_attackers attacks ->
    let seen = Int.Hash_set.create () in
    let res =
      List.fold_result attacks ~init:() ~f:(fun () { attacker; defender } ->
        let aid = P_ids.Card_instance_id.to_int attacker in
        if Hash_set.mem seen aid
        then Error (sprintf "Duplicate attacker %d" aid)
        else if not
                  (List.mem
                     eligible_attackers
                     attacker
                     ~equal:P_ids.Card_instance_id.equal)
        then Error (sprintf "Attacker %d is not eligible" aid)
        else if not (List.mem legal_defenders defender ~equal:P_seat.equal)
        then Error (sprintf "Defender %s is not a legal target" (P_seat.to_string defender))
        else (
          Hash_set.add seen aid;
          Ok ()))
    in
    Result.map res ~f:(fun () -> action)
  | Declare_blockers { incoming_attackers; eligible_blockers }, Declare_blockers blocks ->
    let seen = Int.Hash_set.create () in
    let res =
      List.fold_result blocks ~init:() ~f:(fun () { blocker; attacker } ->
        let bid = P_ids.Card_instance_id.to_int blocker in
        let aid = P_ids.Card_instance_id.to_int attacker in
        if Hash_set.mem seen bid
        then Error (sprintf "Duplicate blocker %d" bid)
        else if not
                  (List.mem
                     eligible_blockers
                     blocker
                     ~equal:P_ids.Card_instance_id.equal)
        then Error (sprintf "Blocker %d is not eligible" bid)
        else if not
                  (List.mem
                     incoming_attackers
                     attacker
                     ~equal:P_ids.Card_instance_id.equal)
        then Error (sprintf "Attacker %d is not incoming" aid)
        else (
          Hash_set.add seen bid;
          Ok ()))
    in
    Result.map res ~f:(fun () -> action)
  | Choose_options { min_choices; max_choices; options; _ }, Choose_option_indices indices ->
    let n_opts = List.length options in
    let seen = Int.Hash_set.create () in
    let res =
      List.fold_result indices ~init:() ~f:(fun () i ->
        if i < 0 || i >= n_opts
        then Error (sprintf "Option index %d out of bounds (0..%d)" i (n_opts - 1))
        else if Hash_set.mem seen i
        then Error (sprintf "Duplicate option index %d" i)
        else (
          Hash_set.add seen i;
          Ok ()))
    in
    Result.bind res ~f:(fun () ->
      let len = List.length indices in
      if len < min_choices || len > max_choices
      then
        Error
          (sprintf
             "Expected between %d and %d option indices (got %d)"
             min_choices
             max_choices
             len)
      else Ok action)
  | _ -> Error "Action variant does not match prompt kind"
;;

let parse_decision_json ~(prompt : P_action.Prompt_kind.t) (json : Yojson.Safe.t)
  : (P_action.t, string) Result.t
  =
  match json with
  | `Assoc fields ->
    (match assoc_member_opt fields "action" with
     | Some raw_action when not (Poly.equal raw_action `Null) ->
       (try
          let action = P_action.t_of_yojson raw_action in
          validate_action_for_prompt ~prompt action
        with
        | exn -> Error (sprintf "Invalid raw action JSON: %s" (Exn.to_string exn)))
     | _ ->
       (match prompt with
        | Priority _ ->
          (match assoc_member_opt fields "pass" with
           | Some (`Bool true) -> Ok (P_action.Pass { standing_yield = None })
           | _ ->
             (match assoc_member_opt fields "choice_index" with
              | Some (`Int idx) ->
                validate_action_for_prompt
                  ~prompt
                  (P_action.Choose_legal_index { index = idx; mana_constraint = None })
              | _ ->
                Error
                  "Expected choice_index (int), pass:true, or action for Priority prompt"))
        | Declare_attackers _ ->
          (match assoc_member_opt fields "attackers" with
           | Some (`List items) ->
             let parsed =
               List.fold_result items ~init:[] ~f:(fun acc item ->
                 match item with
                 | `Assoc item_fields ->
                   (match
                      ( assoc_member_opt item_fields "attacker"
                      , Option.bind (assoc_member_opt item_fields "defender") ~f:parse_seat_json )
                    with
                    | Some (`Int aid), Some defender ->
                      Ok
                        ({ P_action.Attack_assignment.attacker =
                             P_ids.Card_instance_id.of_int aid
                         ; defender
                         }
                         :: acc)
                    | _ ->
                      Error
                        "Invalid attacker entry (expected {attacker: int, defender: seat})")
                 | _ -> Error "Attacker entry must be a JSON object")
             in
             Result.bind parsed ~f:(fun xs ->
               validate_action_for_prompt ~prompt (P_action.Declare_attackers (List.rev xs)))
           | _ -> Error "Expected attackers array or action for Declare_attackers prompt")
        | Declare_blockers _ ->
          (match assoc_member_opt fields "blockers" with
           | Some (`List items) ->
             let parsed =
               List.fold_result items ~init:[] ~f:(fun acc item ->
                 match item with
                 | `Assoc item_fields ->
                   (match
                      ( assoc_member_opt item_fields "blocker"
                      , assoc_member_opt item_fields "attacker" )
                    with
                    | Some (`Int bid), Some (`Int aid) ->
                      Ok
                        ({ P_action.Block_assignment.blocker =
                             P_ids.Card_instance_id.of_int bid
                         ; attacker = P_ids.Card_instance_id.of_int aid
                         }
                         :: acc)
                    | _ ->
                      Error
                        "Invalid blocker entry (expected {blocker: int, attacker: int})")
                 | _ -> Error "Blocker entry must be a JSON object")
             in
             Result.bind parsed ~f:(fun xs ->
               validate_action_for_prompt ~prompt (P_action.Declare_blockers (List.rev xs)))
           | _ -> Error "Expected blockers array or action for Declare_blockers prompt")
        | Choose_options _ ->
          (match assoc_member_opt fields "option_indices" with
           | Some (`List items) ->
             let parsed =
               List.fold_result items ~init:[] ~f:(fun acc item ->
                 match item with
                 | `Int i -> Ok (i :: acc)
                 | _ -> Error "Option indices must be integers")
             in
             Result.bind parsed ~f:(fun rev_xs ->
               validate_action_for_prompt
                 ~prompt
                 (P_action.Choose_option_indices (List.rev rev_xs)))
           | _ -> Error "Expected option_indices array or action for Choose_options prompt")))
  | _ -> Error "Decision reply must be a JSON object"
;;

let parse_talk_json (json : Yojson.Safe.t) : Seat_agent.Speak_result.t =
  match json with
  | `Assoc fields ->
    (match assoc_member_opt fields "speak" with
     | Some (`Bool true) ->
       (match assoc_member_opt fields "text" with
        | Some (`String text) when not (String.is_empty (String.strip text)) ->
          let private_plan =
            match assoc_member_opt fields "private_plan" with
            | Some (`String s) when not (String.is_empty (String.strip s)) ->
              Some (String.strip s)
            | _ -> None
          in
          Seat_agent.Speak_result.of_submission
            (P_talk.Submission.Speak { text = String.strip text; private_plan })
        | _ -> Seat_agent.Speak_result.silent)
     | _ -> Seat_agent.Speak_result.silent)
  | _ -> Seat_agent.Speak_result.silent
;;

let describe_prompt_json (prompt : P_action.Prompt_kind.t) : Yojson.Safe.t =
  match prompt with
  | Priority choices ->
    `Assoc
      [ "kind", `String "priority"
      ; ( "choices"
        , `List
            (List.mapi choices ~f:(fun i ch ->
               `Assoc
                 [ "index", `Int i
                 ; "description", `String (P_action.Legal_choice.describe ch)
                 ; "raw", P_action.Legal_choice.yojson_of_t ch
                 ])) )
      ]
  | Declare_attackers { eligible_attackers; legal_defenders } ->
    `Assoc
      [ "kind", `String "declare_attackers"
      ; ( "eligible_attackers"
        , `List
            (List.map eligible_attackers ~f:(fun id -> `Int (P_ids.Card_instance_id.to_int id))) )
      ; ( "legal_defenders"
        , `List (List.map legal_defenders ~f:(fun s -> `String (P_seat.to_string s))) )
      ]
  | Declare_blockers { incoming_attackers; eligible_blockers } ->
    `Assoc
      [ "kind", `String "declare_blockers"
      ; ( "incoming_attackers"
        , `List
            (List.map incoming_attackers ~f:(fun id -> `Int (P_ids.Card_instance_id.to_int id))) )
      ; ( "eligible_blockers"
        , `List
            (List.map eligible_blockers ~f:(fun id -> `Int (P_ids.Card_instance_id.to_int id))) )
      ]
  | Choose_options { header; min_choices; max_choices; options } ->
    `Assoc
      [ "kind", `String "choose_options"
      ; "header", `String header
      ; "min_choices", `Int min_choices
      ; "max_choices", `Int max_choices
      ; ( "options"
        , `List (List.mapi options ~f:(fun i opt -> `Assoc [ "index", `Int i; "label", `String opt ])) )
      ]
;;

let send_signal_safe pid sig_ =
  try ignore (Signal_unix.send sig_ (`Pid pid) : [ `No_such_process | `Ok ]) with
  | _ -> ()
;;

let create_subprocess_agent
      ~prog
      ~args
      ?(name = "external-pilot")
      ?(timeout = Time_ns.Span.of_sec 40.0)
      ()
  : Seat_agent.t
  =
  let proc_ref : Process.t option ref = ref None in
  let closed = ref false in
  let last_seat_assigned : Yojson.Safe.t option ref = ref None in
  let seq = Throttle.Sequencer.create ~continue_on_error:true () in
  let close_proc () =
    match !proc_ref with
    | None -> return ()
    | Some p ->
      proc_ref := None;
      let pid = Process.pid p in
      let wait_d = Process.wait p in
      let%bind () =
        Monitor.try_with (fun () ->
          Writer.close
            ~force_close:(Clock_ns.after (Time_ns.Span.of_sec 0.2))
            (Process.stdin p))
        >>| ignore
      in
      let%bind () =
        match%bind Clock_ns.with_timeout (Time_ns.Span.of_sec 0.5) wait_d with
        | `Result _ -> return ()
        | `Timeout ->
          send_signal_safe pid Signal.term;
          (match%bind Clock_ns.with_timeout (Time_ns.Span.of_sec 0.5) wait_d with
           | `Result _ -> return ()
           | `Timeout ->
             send_signal_safe pid Signal.kill;
             let%map _ = Clock_ns.with_timeout (Time_ns.Span.of_sec 1.0) wait_d in
             ())
      in
      let%bind () =
        Monitor.try_with (fun () -> Reader.close (Process.stdout p)) >>| ignore
      in
      Monitor.try_with (fun () -> Reader.close (Process.stderr p)) >>| ignore
  in
  let write_line_safe p json =
    Monitor.try_with (fun () ->
      let w = Process.stdin p in
      if not (Writer.is_closed w)
      then (
        Writer.write_line w (Yojson.Safe.to_string json);
        Writer.flushed w)
      else return ())
    >>| ignore
  in
  let ensure_proc () =
    if !closed
    then return (Error "External pilot is closed")
    else (
      match !proc_ref with
      | Some p -> return (Ok p)
      | None ->
        (match%bind Process.create ~prog ~args () with
         | Error err -> return (Error (Error.to_string_hum err))
         | Ok p ->
           (* Drain stderr in background so child never blocks on a full stderr pipe *)
           don't_wait_for
             (Monitor.try_with (fun () -> Reader.drain (Process.stderr p)) >>| ignore);
           proc_ref := Some p;
           let%map () =
             match !last_seat_assigned with
             | None -> return ()
             | Some init_msg -> write_line_safe p init_msg
           in
           Ok p))
  in
  let send_notification_if_running json =
    Throttle.enqueue seq (fun () ->
      if !closed
      then return ()
      else (
        match !proc_ref with
        | None -> return ()
        | Some p -> write_line_safe p json))
  in
  let request_reply json : (Yojson.Safe.t, string) Result.t Deferred.t =
    Throttle.enqueue seq (fun () ->
      match%bind ensure_proc () with
      | Error e -> return (Error e)
      | Ok p ->
        let w = Process.stdin p in
        let r = Process.stdout p in
        if Writer.is_closed w
        then (
          let%map () = close_proc () in
          Error "External pilot stdin closed")
        else (
          match%bind
            Clock_ns.with_timeout timeout (
              Monitor.try_with (fun () ->
                Writer.write_line w (Yojson.Safe.to_string json);
                let%bind () = Writer.flushed w in
                Reader.read_line r))
          with
          | `Timeout ->
            let%map () = close_proc () in
            Error "External pilot timed out"
          | `Result (Error exn) ->
            let%map () = close_proc () in
            Error (Exn.to_string exn)
          | `Result (Ok `Eof) ->
            let%map () = close_proc () in
            Error "External pilot closed stdout (EOF)"
          | `Result (Ok (`Ok line)) ->
            (match
               try Ok (Yojson.Safe.from_string (String.strip line)) with
               | exn ->
                 Error
                   (sprintf
                      "External pilot returned invalid JSON: %s"
                      (Exn.to_string exn))
             with
             | Ok parsed -> return (Ok parsed)
             | Error err ->
               (* Close & reset child so a stray log line never causes permanent off-by-one desync *)
               let%map () = close_proc () in
               Error err)))
  in
  let on_seat_assigned ~game_id ~seat ~deck_name ~deck_primer =
    let msg =
      `Assoc
        [ "kind", `String "seat_assigned"
        ; "game_id", `Int (P_ids.Game_id.to_int game_id)
        ; "seat", `String (P_seat.to_string seat)
        ; "deck_name", `String deck_name
        ; "deck_primer", `String deck_primer
        ]
    in
    Throttle.enqueue seq (fun () ->
      if !closed
      then return ()
      else (
        last_seat_assigned := Some msg;
        match !proc_ref with
        | Some p -> write_line_safe p msg
        | None ->
          (* Spawn eagerly on seat assignment so child sees initial context *)
          (match%map ensure_proc () with
           | Ok _ | Error _ -> ())))
  in
  let decide ~decision_id ~tier ~view ~prompt ~retry_error =
    let t0 = Time_ns.now () in
    let tier_str =
      match (tier : Quadrille_protocol.Rpc_protocol.Decision_tier.t) with
      | Tier_1_routine -> "tier1"
      | Tier_2_strategic -> "tier2"
    in
    let req =
      `Assoc
        [ "kind", `String "decision_request"
        ; "decision_id", `Int (P_ids.Decision_id.to_int decision_id)
        ; "tier", `String tier_str
        ; "seat", `String (P_seat.to_string view.P_view.Seat_view.for_seat)
        ; "turn", `Int view.turn
        ; "phase", Quadrille_protocol.Phase.yojson_of_t view.phase
        ; "prompt", describe_prompt_json prompt
        ; "view", P_view.Seat_view.yojson_of_t view
        ; "retry_error", Option.value_map retry_error ~default:`Null ~f:(fun s -> `String s)
        ]
    in
    let%map resp = request_reply req in
    let latency_ms = Time_ns.diff (Time_ns.now ()) t0 |> Time_ns.Span.to_ms in
    let fallback_meta ~error ~latency_ms : Seat_agent.Decision_meta.t =
      { source = P_event.Decision_source.Fallback_after_error error
      ; finish_reason = None
      ; latency_ms
      ; prompt_tokens = 0
      ; cached_tokens = 0
      ; completion_tokens = 0
      ; reasoning_tokens = 0
      ; queued_plan = []
      }
    in
    match resp with
    | Error err ->
      let meta =
        if String.is_substring err ~substring:"timed out"
        then Seat_agent.Decision_meta.timeout ~latency_ms
        else fallback_meta ~error:err ~latency_ms
      in
      safe_fallback_action prompt, meta
    | Ok json ->
      (match parse_decision_json ~prompt json with
       | Ok action ->
         let meta : Seat_agent.Decision_meta.t =
           { source = Llm
           ; finish_reason = Some "external_pilot"
           ; latency_ms
           ; prompt_tokens = 0
           ; cached_tokens = 0
           ; completion_tokens = 0
           ; reasoning_tokens = 0
           ; queued_plan = []
           }
         in
         action, meta
       | Error err -> safe_fallback_action prompt, fallback_meta ~error:err ~latency_ms)
  in
  let speak ~window_id ~trigger ~view ~max_chars =
    let req =
      `Assoc
        [ "kind", `String "talk_request"
        ; "window_id", `Int (P_ids.Talk_window_id.to_int window_id)
        ; "trigger", P_talk.Trigger.yojson_of_t trigger
        ; "max_chars", `Int max_chars
        ; "seat", `String (P_seat.to_string view.P_view.Seat_view.for_seat)
        ; "turn", `Int view.turn
        ; "view", P_view.Seat_view.yojson_of_t view
        ]
    in
    match%map request_reply req with
    | Error _ -> Seat_agent.Speak_result.silent
    | Ok json -> parse_talk_json json
  in
  let on_deal_agreed ~deal =
    don't_wait_for
      (send_notification_if_running
         (`Assoc
           [ "kind", `String "deal_agreed"
           ; "deal", P_talk.Deal_entry.yojson_of_t deal
           ]))
  in
  let on_deal_status_changed ~deal ~culprit ~reason =
    don't_wait_for
      (send_notification_if_running
         (`Assoc
           [ "kind", `String "deal_status_changed"
           ; "deal", P_talk.Deal_entry.yojson_of_t deal
           ; ( "culprit"
             , Option.value_map culprit ~default:`Null ~f:(fun s ->
                 `String (P_seat.to_string s)) )
           ; "reason", `String reason
           ]))
  in
  let on_game_over ~game_id ~outcome =
    Throttle.enqueue seq (fun () ->
      let msg =
        `Assoc
          [ "kind", `String "game_over"
          ; "game_id", `Int (P_ids.Game_id.to_int game_id)
          ; "outcome", P_event.Game_outcome.yojson_of_t outcome
          ]
      in
      let%bind () =
        match !proc_ref with
        | None -> return ()
        | Some p -> write_line_safe p msg
      in
      closed := true;
      close_proc ())
  in
  { Seat_agent.name
  ; on_seat_assigned
  ; decide
  ; speak
  ; on_deal_agreed
  ; on_deal_status_changed
  ; on_game_over
  }
;;

let run_hybrid_remote_stage_3
      ~catalog
      ~(target_bracket : Bracket.Tier.t)
      ~engine
      ?(rpc_port = 0)
      ?(json_port = 0)
      ?(seed = 2026)
      ?(max_turns = 16)
      ?(decision_timeout = Time_ns.Span.of_sec 120.0)
      ?spark_host
      ?(spark_port = 8000)
      ?(model = "inkling-2-mini")
      ?(thinking_t1 = 48)
      ?(thinking_t2 = 128)
      ?(use_json_object = false)
      ?benchmark_pod_path
      ?on_listening
      (dl : Decklist.t)
  : Types.Stage_3_report.t Deferred.Or_error.t
  =
  match Evaluator.load_benchmark_pod ?benchmark_pod_path (), R_deck.of_decklist ~catalog dl with
  | Error e, _ | _, Error e -> return (Or_error.error_string e)
  | Ok (pod_label, base_pod), Ok raw_candidate ->
    let other_names =
      List.filter_map base_pod ~f:(fun (s, d) ->
        if P_seat.equal s P_seat.Seat_0 then None else Some d.name)
    in
    let cand_name =
      if List.mem other_names raw_candidate.name ~equal:String.equal
      then raw_candidate.name ^ " [Candidate]"
      else raw_candidate.name
    in
    let candidate = { raw_candidate with name = cand_name } in
    let decks = R_deck.replace_seat base_pod ~seat:P_seat.Seat_0 ~deck:candidate in
    let opponent_personas =
      [ P_seat.Seat_1, Heuristic_agent.Persona.Aggro_police
      ; P_seat.Seat_2, Heuristic_agent.Persona.Ramp_value
      ; P_seat.Seat_3, Heuristic_agent.Persona.Stack_watcher
      ]
    in
    let fallback_agents =
      List.map opponent_personas ~f:(fun (seat, persona) ->
        let agent =
          match spark_host with
          | None -> Heuristic_agent.create ~persona ()
          | Some host ->
            let tier_1 =
              Openai_agent.Endpoint_config.sparky_flare_default
                ~host
                ~port:spark_port
                ~model
                ~thinking_token_budget:thinking_t1
                ~max_tokens:(thinking_t1 + 320)
                ~use_json_object
                ()
            in
            let tier_2 =
              Openai_agent.Endpoint_config.sparky_flare_default
                ~host
                ~port:spark_port
                ~model
                ~thinking_token_budget:thinking_t2
                ~max_tokens:(thinking_t2 + 384)
                ~use_json_object
                ()
            in
            Openai_agent.create ~persona ~tier_1 ~tier_2 ()
        in
        seat, agent)
    in
    let%bind server =
      Rpc_server.start_single_match_server
        ~game_id:(P_ids.Game_id.of_int 1)
        ~seed
        ~bind_host:"127.0.0.1"
        ~rpc_port
        ~json_port
        ~expected_remote_seats:1
        ~allowed_remote_seats:[ P_seat.Seat_0 ]
        ~max_turns
        ~enable_talk:true
        ~engine
        ~decision_timeout
        ~decks
        ~fallback_agents
        ()
    in
    let%map match_res =
      Monitor.protect
        ~finally:(fun () -> Rpc_server.Running_server.close server)
        (fun () ->
          Option.iter on_listening ~f:(fun f ->
            f
              ~rpc_port:(Rpc_server.Running_server.rpc_port server)
              ~json_port:(Rpc_server.Running_server.json_port server));
          Rpc_server.Running_server.wait_for_match_result server)
    in
    (match match_res with
     | Error e -> Or_error.error_string e
     | Ok m ->
       let winner_deck =
         match m.outcome with
         | Winner w -> List.Assoc.find m.decks w ~equal:P_seat.equal
         | Draw_loop_detected _ | Draw_turn_limit _ -> None
       in
       let draws = if Option.is_none winner_deck then 1 else 0 in
       let candidate_wins =
         if Option.equal String.equal winner_deck (Some cand_name) then 1 else 0
       in
       let wins_by_deck =
         List.map m.decks ~f:(fun (_, dname) ->
           let w = if Option.equal String.equal winner_deck (Some dname) then 1 else 0 in
           dname, w)
       in
       let deals_agreed = ref 0 in
       let deals_honored = ref 0 in
       let deals_broken = ref 0 in
       List.iter m.events ~f:(fun ev ->
         match ev.payload with
         | Deal_agreed _ -> incr deals_agreed
         | Deal_status_changed { deal = { status = Honored; _ }; _ } -> incr deals_honored
         | Deal_status_changed { deal = { status = Broken; _ }; _ } -> incr deals_broken
         | _ -> ());
       let dead_cards, key_cards =
         Evaluator.extract_card_telemetry ~candidate_deck_name:cand_name [ m ]
       in
       let sample_transcript_lines =
         m.events
         |> List.filter_map ~f:(P_event.to_transcript_line ~reveal_private:false)
         |> Fn.flip List.take 40
       in
       let pilot_mode =
         if Option.is_some spark_host
         then "hybrid-remote-seat0+sparky"
         else "hybrid-remote-seat0+heuristic"
       in
       let diagnostics = Queue.create () in
       (match Option.first_some
                (Match_runner.Match_result.loop_diagnostic [ m ])
                (Match_runner.Match_result.no_survivors_diagnostic [ m ]) with
        | Some warning -> Queue.enqueue diagnostics warning
        | None when draws > 0 ->
          Queue.enqueue diagnostics
            (sprintf "Hybrid pilot game ended without a winner (turn limit %d)" max_turns)
        | None -> ());
       if not (List.is_empty dead_cards)
       then (
         let names =
           List.take dead_cards 5
           |> List.map ~f:(fun c -> sprintf "%s (stranded %dx)" c.card_name c.times_stranded)
           |> String.concat ~sep:", "
         in
         Queue.enqueue diagnostics (sprintf "Stranded/dead cards observed: %s" names));
       Ok
         { Types.Stage_3_report.engine
         ; model = if Option.is_some spark_host then model else "external+heuristic"
         ; pilot_mode
         ; benchmark_pod_label = pod_label
         ; target_bracket
         ; games_played = 1
         ; failed_games = 0
         ; draws
         ; candidate_wins
         ; candidate_win_rate = Float.of_int candidate_wins
         ; avg_turns = Float.of_int m.stats.turns_elapsed
         ; avg_utterances_per_game = Float.of_int m.stats.utterances_spoken
         ; deals_agreed = !deals_agreed
         ; deals_honored = !deals_honored
         ; deals_broken = !deals_broken
         ; wins_by_deck
         ; dead_cards
         ; key_cards
         ; llm_critique = None
         ; sample_transcript_lines
         ; status = if Queue.length diagnostics > 0 then Warning else Passed
         ; diagnostics = Queue.to_list diagnostics
         })
;;

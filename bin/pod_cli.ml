open! Core
open Async
open Quadrille_protocol
open Quadrille_rules
open Quadrille_pod

let default_personas =
  [ Seat.Seat_0, Heuristic_agent.Persona.Politician
  ; Seat.Seat_1, Heuristic_agent.Persona.Aggro_police
  ; Seat.Seat_2, Heuristic_agent.Persona.Ramp_value
  ; Seat.Seat_3, Heuristic_agent.Persona.Stack_watcher
  ]
;;

let default_catalog_path = "catalogs/edh_staples.sexp"

let engine_arg =
  Command.Arg_type.create (fun s ->
    match Match_runner.Engine_kind.of_string_opt s with
    | Some e -> e
    | None -> failwithf "Unknown engine %S (expected: cr)" s ())
;;

let load_optional_catalog catalog_path =
  match catalog_path with
  | Some path ->
    (match Quadrille_core.Catalog.load_sexp_file path with
     | Ok c -> Ok (Some c)
     | Error err -> Error (Error.to_string_hum err))
  | None ->
    if Stdlib.Sys.file_exists default_catalog_path
    then (
      match Quadrille_core.Catalog.load_sexp_file default_catalog_path with
      | Ok c -> Ok (Some c)
      | Error _ -> Ok None)
    else Ok None
;;

let load_decks ~pod_file ~deck_file ~seat_override ~catalog_path ~allow_wishboard =
  let base_pod =
    match pod_file with
    | None -> Ok Sample_decks.default_pod
    | Some path -> Deck.load_pod_json ~allow_wishboard path
  in
  match base_pod, deck_file with
  | Error e, _ -> Error e
  | Ok pod, None -> Ok pod
  | Ok pod, Some deck_path ->
    (match Seat.of_int seat_override with
     | None -> Error (sprintf "Invalid -seat-override %d (expected 0..3)" seat_override)
     | Some seat ->
       (match load_optional_catalog catalog_path with
        | Error e -> Error e
        | Ok catalog ->
          (match Quadrille_core.Decklist.of_file deck_path with
           | Error err -> Error (Error.to_string_hum err)
           | Ok dl ->
             (match Deck.of_decklist ?catalog ~allow_wishboard dl with
              | Error e -> Error e
              | Ok deck -> Ok (Deck.replace_seat pod ~seat ~deck)))))
;;

let check_cr_coverage ~allow_fallback decks =
  let cov = Cr_card_dsl.Coverage_report.compute decks in
  printf
    "Cr_engine DSL coverage: %d/%d unique cards full (%d partial, %d fallback)\n%!"
    cov.unique_full
    cov.unique_cards
    cov.unique_partial
    cov.unique_fallback;
  match cov.fallback_names with
  | [] -> return ()
  | names when allow_fallback ->
    eprintf "Warning: approximate rules fallback for %s\n%!" (String.concat ~sep:", " names);
    return ()
  | names ->
    eprintf "Cannot serve. %s\n%!" (Deck_support.error_message names);
    exit 1
;;

let make_pod_agents
      ~spark_host
      ~spark_port
      ~model
      ~thinking_t1
      ~thinking_t2
      ~use_json_object
      ~telemetry
      ()
  =
  List.map default_personas ~f:(fun (seat, persona) ->
    let agent =
      match spark_host with
      | None -> Heuristic_agent.create ~persona ()
      | Some host ->
        let tier_1, tier_2 =
          Openai_agent.Endpoint_config.sparky_flare_tier_pair
            ~host
            ~port:spark_port
            ~model
            ?thinking_t1
            ?thinking_t2
            ~use_json_object
            ()
        in
        Openai_agent.create ~persona ~tier_1 ~tier_2 ?telemetry ()
    in
    seat, agent)
;;

let sim_command =
  Command.async
    ~summary:"Run 1 or more 4-player Commander simulations (heuristic or Sparky Flare LLM)"
    (let%map_open.Command num_games =
       flag
         "-n"
         (optional_with_default 20 int)
         ~doc:"INT number of games to simulate (default: 20)"
     and seed =
       flag "-seed" (optional_with_default 42 int) ~doc:"INT base RNG seed (default: 42)"
     and concurrency =
       flag
         "-concurrency"
         (optional_with_default 4 int)
         ~doc:"INT parallel pods (default: 4)"
     and max_turns =
       flag
         "-max-turns"
         (optional_with_default 25 int)
         ~doc:"INT max table turn cycles before draw (default: 25)"
     and no_talk =
       flag "-no-talk" no_arg ~doc:" disable turn-structured table talk windows"
     and verify_replays =
       flag "-verify-replays" no_arg
         ~doc:" verify every game offline with invariants and fail on a missing or divergent replay"
     and no_rotate =
       flag "-no-rotate" no_arg ~doc:" disable seat-order rotation across batch games"
     and pod_file =
       flag
         "-pod-file"
         (optional string)
         ~doc:"FILE path to 4-deck pod JSON (e.g., data/playgroup_pod.json)"
     and deck_file =
       flag
         "-deck-file"
         (optional string)
         ~doc:"FILE optional plain-text decklist to inject into a pod seat"
     and allow_wishboard =
       flag
         "-allow-wishboard"
         no_arg
         ~doc:" opt into Rule 0 wishes from Sideboard or Wishboard sections"
     and seat_override =
       flag
         "-seat-override"
         (optional_with_default 0 int)
         ~doc:"INT seat index (0..3) replaced by -deck-file (default: 0)"
     and catalog_path =
       flag
         "-catalog"
         (optional string)
         ~doc:"FILE optional Sexp card catalog for resolving -deck-file"
     and engine =
       flag
         "-engine"
         (optional_with_default Match_runner.Engine_kind.Cr_engine engine_arg)
         ~doc:"ENGINE cr (default: cr)"
     and spark_host =
       flag
         "-spark-host"
         (optional string)
         ~doc:"HOST TensorFold / OpenAI model host (HTTPS for remote hosts)"
     and spark_port =
       flag
         "-spark-port"
         (optional_with_default Openai_agent.Endpoint_config.default_port int)
         ~doc:
           (sprintf
              "PORT TensorFold / OpenAI port (default: %d)"
              Openai_agent.Endpoint_config.default_port)
     and model =
       flag
         "-model"
         (optional_with_default Openai_agent.Endpoint_config.default_model string)
         ~doc:
           (sprintf
              "NAME OpenAI model ID (default: %s)"
              Openai_agent.Endpoint_config.default_model)
     and thinking_t1 =
       flag
         "-thinking-t1"
         (optional int)
         ~doc:"INT optional legacy Flare thinking_token_budget for Tier-1 routine plays (overrides reasoning_effort)"
     and thinking_t2 =
       flag
         "-thinking-t2"
         (optional int)
         ~doc:"INT optional legacy Flare thinking_token_budget for Tier-2 strategic/talk plays (overrides reasoning_effort)"
     and use_json_object =
       flag
         "-use-json-object"
         no_arg
         ~doc:" fall back to unconstrained json_object mode instead of strict json_schema"
     and print_transcript =
       flag "-transcript" no_arg ~doc:" print human-readable transcript of game #1"
     and reveal_private =
       flag
         "-reveal-private"
         no_arg
         ~doc:" include hidden draws & secret private bluff plans in transcript"
     and live_log =
       flag "-live" no_arg ~doc:" stream game #1 events and table talk live to stdout"
     and save_replay =
       flag
         "-save-replay"
         (optional string)
         ~doc:"FILE save deterministic executable Sexp replay journal of game #1"
     in
     fun () ->
       if num_games < 1
       then (
         eprintf "Error: -n must be >= 1 (got %d)\n%!" num_games;
         exit 1)
       else if concurrency < 1
       then (
         eprintf "Error: -concurrency must be >= 1 (got %d)\n%!" concurrency;
         exit 1)
       else if max_turns < 1
       then (
         eprintf "Error: -max-turns must be >= 1 (got %d)\n%!" max_turns;
         exit 1)
       else if spark_port < 1 || spark_port > 65535
       then (
         eprintf "Error: -spark-port must be in 1..65535 (got %d)\n%!" spark_port;
         exit 1)
       else (
       match load_decks ~pod_file ~deck_file ~seat_override ~catalog_path ~allow_wishboard with
       | Error e ->
         eprintf "Failed to load pod: %s\n%!" e;
         exit 1
       | Ok decks ->
         let%bind () = check_cr_coverage ~allow_fallback:true decks in
         let enable_talk = not no_talk in
         let rotate_seats = not no_rotate in
         let telemetry =
           if Option.is_some spark_host
           then Some (Openai_agent.Telemetry.create ())
           else None
         in
         let make_agents =
           make_pod_agents
             ~spark_host
             ~spark_port
             ~model
             ~thinking_t1
             ~thinking_t2
             ~use_json_object
             ~telemetry
         in
         let decision_timeout =
           if Option.is_some spark_host
           then Time_ns.Span.of_sec 45.0
           else Time_ns.Span.of_sec 15.0
         in
         match%bind
           Match_runner.run_batch_with_engine
             ~engine
             ~verify_replays
             ~num_games
             ~base_seed:seed
             ~max_concurrency:concurrency
             ~max_turns
             ~enable_talk
             ~rotate_seats
             ~decision_timeout
             ~live_log
             ~decks
             ~make_agents
             ()
         with
         | Error e ->
           eprintf "Simulation failed: %s\n%!" e;
           exit 1
         | Ok (summary, matches) ->
           printf "%s\n%!" (Match_runner.Batch_summary.to_pretty_string summary);
           Option.iter (Match_runner.Match_result.loop_diagnostic matches) ~f:(printf "%s\n%!");
           Option.iter (Match_runner.Match_result.no_survivors_diagnostic matches)
             ~f:(printf "%s\n%!");
           if verify_replays
           then printf "Verified %d deterministic replays with invariants.\n%!" summary.games_played;
           Option.iter telemetry ~f:(fun tel ->
             printf "%s\n\n%!" (Openai_agent.Telemetry.summary_string tel));
           (match matches with
            | first :: _ ->
              (match save_replay with
               | None -> ()
               | Some path ->
                 Replay_journal.save_file path first.replay_journal;
                 printf "Saved deterministic replay journal to %s\n%!" path);
              if print_transcript
              then (
                printf "\n--- TRANSCRIPT (Game #1, seed=%d) ---\n" first.seed;
                List.iter first.events ~f:(fun ev ->
                  Option.iter
                    (Event.to_transcript_line ~reveal_private ev)
                    ~f:(printf "%s\n")))
            | [] -> ());
           return ()))
;;

let serve_command =
  Command.async
    ~summary:"Start authoritative OCaml Async_rpc + NDJSON Fourtop pod match server"
    (let%map_open.Command rpc_port =
       flag
         "-rpc-port"
         (optional_with_default 9000 int)
         ~doc:"PORT Jane Street Async_rpc TCP port (default: 9000)"
     and json_port =
       flag
         "-json-port"
         (optional_with_default 9001 int)
         ~doc:"PORT NDJSON JSON-RPC TCP port (default: 9001)"
     and remote_seats =
       flag
         "-remote-seats"
         (optional_with_default 4 int)
         ~doc:"INT number of remote seat clients to wait for (0..4, default: 4)"
     and pod_file =
       flag
         "-pod-file"
         (optional string)
         ~doc:"FILE path to 4-deck pod JSON (e.g., data/playgroup_pod.json)"
     and deck_file =
       flag
         "-deck-file"
         (optional string)
         ~doc:"FILE optional plain-text decklist to inject into a pod seat"
     and allow_wishboard =
       flag
         "-allow-wishboard"
         no_arg
         ~doc:" opt into Rule 0 wishes from Sideboard or Wishboard sections"
     and seat_override =
       flag
         "-seat-override"
         (optional_with_default 0 int)
         ~doc:"INT seat index (0..3) replaced by -deck-file (default: 0)"
     and catalog_path =
       flag
         "-catalog"
         (optional string)
         ~doc:"FILE optional Sexp card catalog for resolving -deck-file"
     and engine =
       flag
         "-engine"
         (optional_with_default Match_runner.Engine_kind.Cr_engine engine_arg)
         ~doc:"ENGINE cr (default: cr)"
     and decision_timeout_sec =
       flag
         "-decision-timeout"
         (optional_with_default 45.0 float)
         ~doc:"SECONDS per-decision timeout for remote seats (default: 45.0)"
     and spark_host =
       flag
         "-spark-host"
         (optional string)
         ~doc:"HOST optional Sparky Flare host for non-remote fallback seats"
     and spark_port =
       flag
         "-spark-port"
         (optional_with_default Openai_agent.Endpoint_config.default_port int)
         ~doc:
           (sprintf
              "PORT TensorFold / OpenAI port for fallback seats (default: %d)"
              Openai_agent.Endpoint_config.default_port)
     and model =
       flag
         "-model"
         (optional_with_default Openai_agent.Endpoint_config.default_model string)
         ~doc:
           (sprintf
              "NAME OpenAI model ID for fallback seats (default: %s)"
              Openai_agent.Endpoint_config.default_model)
     and thinking_t1 =
       flag
         "-thinking-t1"
         (optional int)
         ~doc:"INT optional legacy Flare thinking_token_budget for Tier-1 fallback plays (overrides reasoning_effort)"
     and thinking_t2 =
       flag
         "-thinking-t2"
         (optional int)
         ~doc:"INT optional legacy Flare thinking_token_budget for Tier-2 fallback plays (overrides reasoning_effort)"
     and use_json_object =
       flag
         "-use-json-object"
         no_arg
         ~doc:" fall back to unconstrained json_object mode for fallback Sparky seats"
     and seed = flag "-seed" (optional_with_default 42 int) ~doc:"INT RNG seed"
     and max_turns =
       flag "-max-turns" (optional_with_default 25 int) ~doc:"INT max turns"
     and save_replay =
       flag
         "-save-replay"
         (optional string)
         ~doc:"FILE save deterministic executable Sexp replay journal"
     in
     fun () ->
       if remote_seats < 0 || remote_seats > 4
       then (
         eprintf "Error: -remote-seats must be in 0..4 (got %d)\n%!" remote_seats;
         exit 1)
       else if max_turns < 1
       then (
         eprintf "Error: -max-turns must be >= 1 (got %d)\n%!" max_turns;
         exit 1)
       else if rpc_port < 0 || rpc_port > 65535 || json_port < 0 || json_port > 65535
       then (
         eprintf "Error: ports must be in 0..65535\n%!";
         exit 1)
       else if spark_port < 1 || spark_port > 65535
       then (
         eprintf "Error: -spark-port must be in 1..65535 (got %d)\n%!" spark_port;
         exit 1)
       else if Float.(decision_timeout_sec <= 0.0)
       then (
         eprintf "Error: -decision-timeout must be > 0 (got %.2f)\n%!" decision_timeout_sec;
         exit 1)
       else (
       match load_decks ~pod_file ~deck_file ~seat_override ~catalog_path ~allow_wishboard with
       | Error e ->
         eprintf "Failed to load pod: %s\n%!" e;
         exit 1
       | Ok decks ->
         let%bind () = check_cr_coverage ~allow_fallback:false decks in
         let telemetry =
           if Option.is_some spark_host
           then Some (Openai_agent.Telemetry.create ())
           else None
         in
         let fallback_agents =
           match spark_host with
           | None -> []
           | Some _ ->
             make_pod_agents
               ~spark_host
               ~spark_port
               ~model
               ~thinking_t1
               ~thinking_t2
               ~use_json_object
               ~telemetry
               ()
         in
         let%bind server =
           Rpc_server.start_single_match_server
             ~game_id:(Ids.Game_id.of_int 1)
             ~seed
             ~rpc_port
             ~json_port
             ~expected_remote_seats:remote_seats
             ~max_turns
             ~engine
             ~decision_timeout:(Time_ns.Span.of_sec decision_timeout_sec)
             ~decks
             ~fallback_agents
             ()
         in
         printf
           "Quadrille authoritative pod server listening:\n  Async_rpc (Bin_prot): \
            127.0.0.1:%d\n  NDJSON JSON-RPC:      127.0.0.1:%d\nWaiting for %d remote \
            seat(s)...\n%!"
           (Rpc_server.Running_server.rpc_port server)
           (Rpc_server.Running_server.json_port server)
           remote_seats;
         let%bind result = Rpc_server.Running_server.wait_for_match_result server in
         let%bind () = Rpc_server.Running_server.close server in
         match result with
         | Error e ->
           eprintf "Match failed: %s\n%!" e;
           exit 1
         | Ok m ->
           printf
             "Match complete in %.1f ms | Outcome: %s | Turns: %d | Tier-0 compression: \
              %.1f%%\n%!"
             m.wall_clock_ms
             (Sexp.to_string (Event.Game_outcome.sexp_of_t m.outcome))
             m.stats.turns_elapsed
             (Engine_intf.Engine_stats.compression_ratio m.stats *. 100.0);
           Option.iter telemetry ~f:(fun tel ->
             printf "%s\n%!" (Openai_agent.Telemetry.summary_string tel));
           Option.iter save_replay ~f:(fun path ->
             Replay_journal.save_file path m.replay_journal;
             printf "Saved replay journal to %s\n%!" path);
           return ()))
;;

let agent_command =
  Command.async
    ~summary:"Connect one isolated seat agent to [quadrille pod serve] via Async_rpc"
    (let%map_open.Command host =
       flag
         "-host"
         (optional_with_default "127.0.0.1" string)
         ~doc:"HOST server host (default: 127.0.0.1)"
     and port =
       flag "-port" (optional_with_default 9000 int) ~doc:"PORT server Async_rpc port"
     and seat_int =
       flag "-seat" (optional int) ~doc:"INT preferred seat 0..3 (optional)"
     and persona_str =
       flag
         "-persona"
         (optional_with_default "politician" string)
         ~doc:"NAME politician | aggro | control | ramp"
     and spark_host =
       flag
         "-spark-host"
         (optional string)
         ~doc:"HOST optional Sparky Flare host (HTTPS for remote hosts)"
     and spark_port =
       flag
         "-spark-port"
         (optional_with_default Openai_agent.Endpoint_config.default_port int)
         ~doc:
           (sprintf
              "PORT TensorFold / OpenAI port (default: %d)"
              Openai_agent.Endpoint_config.default_port)
     and model =
       flag
         "-model"
         (optional_with_default Openai_agent.Endpoint_config.default_model string)
         ~doc:
           (sprintf "NAME model ID (default: %s)" Openai_agent.Endpoint_config.default_model)
     and use_json_object =
       flag
         "-use-json-object"
         no_arg
         ~doc:" fall back to unconstrained json_object mode instead of strict json_schema"
     in
     fun () ->
       let persona =
         Heuristic_agent.Persona.of_string persona_str
         |> Option.value ~default:Heuristic_agent.Persona.Politician
       in
       let preferred_seat = Option.bind seat_int ~f:Seat.of_int in
       let agent =
         match spark_host with
         | None -> Heuristic_agent.create ~persona ()
         | Some sh ->
           let tier_1, tier_2 =
             Openai_agent.Endpoint_config.sparky_flare_tier_pair
               ~host:sh
               ~port:spark_port
               ~model
               ~use_json_object
               ()
           in
           Openai_agent.create ~persona ~tier_1 ~tier_2 ()
       in
       match%bind
         Rpc_server.run_async_rpc_seat_client ~host ~port ?preferred_seat ~agent ()
       with
       | Error e ->
         eprintf "Agent disconnected with error: %s\n%!" e;
         exit 1
       | Ok outcome ->
         printf
           "Agent %s finished cleanly. Outcome: %s\n%!"
           agent.name
           (Sexp.to_string (Event.Game_outcome.sexp_of_t outcome));
         return ())
;;

let replay_command =
  Command.basic
    ~summary:"Render or deterministically verify a saved Sexp replay journal / event log"
    (let%map_open.Command file = anon ("REPLAY_FILE" %: string)
     and reveal_private =
       flag
         "-reveal-private"
         no_arg
         ~doc:" reveal hidden card draws and secret bluff/private plans"
     and verify =
       flag
         "-verify"
         no_arg
         ~doc:
           " Deterministically re-execute recorded steps through Cr_engine with runtime \
            invariants enabled and verify bit-identical event digest"
     in
     fun () ->
       match Replay_journal.load_file file with
       | Error err ->
         Core.eprintf "Failed to load replay file %s: %s\n%!" file err;
         Stdlib.exit 1
       | Ok (Legacy_events events) ->
         if verify
         then (
           Core.eprintf
             "Error: %s is a legacy event-only replay log (no recorded steps); cannot \
              run -verify.\n\
              %!"
             file;
           Stdlib.exit 1)
         else
           List.iter events ~f:(fun ev ->
             Option.iter (Event.to_transcript_line ~reveal_private ev) ~f:(Core.printf "%s\n"))
       | Ok (Journal journal) ->
         if verify
         then (
           match Replay_journal.verify ~check_invariants:true journal with
           | Error err ->
             Core.eprintf "REPLAY VERIFICATION FAILED (%s): %s\n%!" file err;
             Stdlib.exit 1
           | Ok report ->
             Core.printf "%s\n%!" (Replay_journal.Verify_report.to_summary_string report))
         else
           List.iter journal.events ~f:(fun ev ->
             Option.iter (Event.to_transcript_line ~reveal_private ev) ~f:(Core.printf "%s\n")))
;;

let eval_command =
  Command.basic
    ~summary:"Run offline deterministic tactical & political evaluation suite (zero LLM/network calls)"
    (let%map_open.Command category_strs =
       flag
         "-category"
         (listed string)
         ~doc:
           "NAME optional category filter (repeatable): combo_interruption | \
            combat_and_lethal | stack_and_removal | political_pacts | resource_and_tempo"
     and persona_str =
       flag
         "-persona"
         (optional_with_default "politician" string)
         ~doc:"NAME heuristic persona: politician | aggro | control | ramp (default: politician)"
     and verbose =
       flag "-verbose" no_arg ~doc:" print per-scenario action and grading rationale"
     and json =
       flag "-json" no_arg ~doc:" emit machine-readable JSON report instead of text summary"
     in
     fun () ->
       let persona =
         match Heuristic_agent.Persona.of_string persona_str with
         | Some p -> p
         | None ->
           Core.eprintf
             "Error: unknown -persona %S (expected: politician | aggro | control | ramp)\n%!"
             persona_str;
           Stdlib.exit 1
       in
       let categories =
         List.map category_strs ~f:(fun s ->
           match Tactical_eval.Category.of_string s with
           | Some c -> c
           | None ->
             let valid =
               List.map Tactical_eval.Category.all ~f:Tactical_eval.Category.to_string
               |> String.concat ~sep:", "
             in
             Core.eprintf "Error: unknown -category %S (expected one of: %s)\n%!" s valid;
             Stdlib.exit 1)
       in
       let categories_opt = if List.is_empty categories then None else Some categories in
       let report =
         Tactical_eval.evaluate_heuristic ~persona ?categories:categories_opt ()
       in
       if json
       then Core.printf "%s\n%!" (Tactical_eval.Report.to_json_string ~pretty:true report)
       else Core.printf "%s\n%!" (Tactical_eval.Report.to_summary_string ~verbose report))
;;

let command =
  Command.group
    ~summary:"Fourtop 4-player multi-agent Commander pod simulator (OCaml / Async_rpc)"
    [ "sim", sim_command
    ; "serve", serve_command
    ; "agent", agent_command
    ; "replay", replay_command
    ; "eval", eval_command
    ]
;;

(** CLI subcommands for [quadrille refine] — iterative multi-stage Commander
    deck refinement, bracket targeting, grounded swap proposals, and revision
    management (human-friendly and [--json] agent-friendly). *)

open! Core
open Async
module Bracket = Quadrille_core.Bracket
module Catalog = Quadrille_core.Catalog
module Decklist = Quadrille_core.Decklist
module Match_runner = Quadrille_pod.Match_runner
module Refine = Quadrille_refine

let default_catalog_path = "catalogs/edh_staples.sexp"

let fail_cli msg =
  eprintf "Error: %s\n%!" msg;
  Stdlib.exit 1
;;

let fail_async msg =
  eprintf "Error: %s\n%!" msg;
  Async.exit 1
;;

let bracket_arg =
  Command.Arg_type.create (fun s ->
    match Int.of_string_opt (String.strip s) |> Option.bind ~f:Bracket.Tier.of_int_opt with
    | Some tier -> tier
    | None -> failwithf "Invalid bracket %S (expected 1..5)" s ())
;;

let engine_arg =
  Command.Arg_type.create (fun s ->
    match Match_runner.Engine_kind.of_string_opt s with
    | Some e -> e
    | None -> failwithf "Invalid engine %S (expected cr)" s ())
;;

let resolve_store_dir store_dir_opt =
  Option.value store_dir_opt ~default:(Refine.Session_store.default_store_dir ())
;;

let resolve_catalog catalog_path : (Catalog.t, string) Result.t =
  match catalog_path with
  | Some path ->
    (match Catalog.load_sexp_file path with
     | Ok cat -> Ok cat
     | Error err -> Error (Error.to_string_hum err))
  | None ->
    if Stdlib.Sys.file_exists default_catalog_path
    then (
      match Catalog.load_sexp_file default_catalog_path with
      | Ok cat -> Ok cat
      | Error err ->
        eprintf
          "Warning: failed to load %s: %s\n%!"
          default_catalog_path
          (Error.to_string_hum err);
        Ok (Catalog.empty ()))
    else Ok (Catalog.empty ())
;;

let print_session ~json_out (session : Refine.Types.Session.t) =
  let out =
    if json_out
    then
      Yojson.Safe.pretty_to_string (Refine.Types.Session.yojson_of_t session) ^ "\n"
    else Refine.Types.Session.format_summary session
  in
  Out_channel.output_string Out_channel.stdout out;
  Out_channel.flush Out_channel.stdout
;;

let parse_current_decklist ~fail (session : Refine.Types.Session.t) =
  match Refine.Session_store.current_decklist session with
  | Ok dl -> dl
  | Error e -> fail e
;;

let next_manual_proposal_id (proposals : Refine.Types.Swap_proposal.t list) =
  let existing = List.map proposals ~f:(fun p -> p.id) |> String.Set.of_list in
  let rec loop n =
    let candidate = sprintf "m%d" n in
    if Set.mem existing candidate then loop (n + 1) else candidate
  in
  loop 1
;;

let merge_proposals_dedup
      ~(keep_existing : Refine.Types.Swap_proposal.t list)
      ~(incoming : Refine.Types.Swap_proposal.t list)
  =
  let norm = Refine.Deck_patch.normalize_name in
  let used_cuts = ref String.Set.empty in
  let used_adds = ref String.Set.empty in
  let used_ids = ref String.Set.empty in
  let acc = Queue.create () in
  let add_prop (p : Refine.Types.Swap_proposal.t) =
    let ck = norm p.cut in
    let ak = norm p.add in
    if (not (Set.mem !used_cuts ck)) && not (Set.mem !used_adds ak)
    then (
      let unique_id =
        if not (Set.mem !used_ids p.id)
        then p.id
        else (
          let rec find_id n =
            let cand = sprintf "%s_%d" p.id n in
            if Set.mem !used_ids cand then find_id (n + 1) else cand
          in
          find_id 2)
      in
      used_cuts := Set.add !used_cuts ck;
      used_adds := Set.add !used_adds ak;
      used_ids := Set.add !used_ids unique_id;
      Queue.enqueue acc { p with id = unique_id })
  in
  List.iter keep_existing ~f:add_prop;
  List.iter incoming ~f:add_prop;
  Queue.to_list acc
;;

let init_command =
  Command.basic
    ~summary:"Create a new iterative refinement session from a deck file or pod seat"
    (let%map_open.Command deck_path =
       anon (maybe ("DECK_FILE" %: Filename_unix.arg_type))
     and pod_file =
       flag
         "--pod-file"
         (optional Filename_unix.arg_type)
         ~doc:"FILE load candidate deck from a multi-seat pod JSON"
     and seat = flag "--seat" (optional int) ~doc:"INT seat index (0..3) in --pod-file"
     and commander =
       flag "--commander" (optional string) ~doc:"NAME commander query in --pod-file"
     and target_bracket =
       flag
         "--target-bracket"
         (optional_with_default Bracket.Tier.Bracket_3 bracket_arg)
         ~aliases:[ "-b" ]
         ~doc:"1..5 target Commander Bracket (default: 3)"
     and locked_cards =
       flag
         "--lock"
         (listed string)
         ~doc:"CARD lock a card name so proposals will never cut it (repeatable)"
     and benchmark_pod =
       flag
         "--benchmark-pod"
         (optional Filename_unix.arg_type)
         ~doc:"FILE benchmark 4-deck pod JSON for Stages 2 and 3"
     and engine =
       flag
         "--engine"
         (optional_with_default Match_runner.Engine_kind.Cr_engine engine_arg)
         ~doc:"ENGINE cr (default: cr)"
     and session_id = flag "--id" (optional string) ~doc:"ID custom session ID"
     and store_dir =
       flag "--store-dir" (optional string) ~doc:"DIR session storage directory"
     and catalog_path =
       flag "--catalog" (optional Filename_unix.arg_type) ~doc:"FILE Sexp card catalog"
     and json_out = flag "--json" no_arg ~doc:" emit machine-readable JSON" in
     fun () ->
       let decklist =
         match deck_path, pod_file with
         | Some _, Some _ -> fail_cli "Specify either DECK_FILE or --pod-file, not both"
         | None, None -> fail_cli "Must specify DECK_FILE or --pod-file"
         | Some path, None ->
           if Option.is_some seat || Option.is_some commander
           then fail_cli "--seat and --commander can only be used with --pod-file";
           (match Decklist.of_file path with
            | Ok dl -> dl
            | Error err -> fail_cli (Error.to_string_hum err))
         | None, Some pf ->
           (match Decklist.Pod.of_file pf with
            | Error err -> fail_cli (Error.to_string_hum err)
            | Ok pod ->
              (match Decklist.Pod.select pod ?seat ?commander () with
               | Ok sel -> sel.deck
               | Error err -> fail_cli (Error.to_string_hum err)))
       in
       let store_dir = resolve_store_dir store_dir in
       let catalog =
         match resolve_catalog catalog_path with
         | Ok c -> c
         | Error e -> fail_cli e
       in
       match
         Refine.Session_store.create_session
           ~store_dir
           ?id:session_id
           ~decklist
           ~target_bracket
           ~locked_cards
           ?benchmark_pod_path:benchmark_pod
           ~engine
           ()
       with
       | Error e -> fail_cli e
       | Ok session ->
         let s0 = Refine.Evaluator.run_stage_0 ~catalog ~target_bracket decklist in
         (match
            Refine.Session_store.update_current_revision ~store_dir session ~f:(fun r ->
              { r with stage_0 = Some s0 })
          with
          | Error e -> fail_cli e
          | Ok updated -> print_session ~json_out updated))
;;

let run_command =
  Command.async
    ~summary:"Run evaluation stage 0, 1, 2, 3, or 'all' (0..2) on a refinement session"
    (let%map_open.Command id = anon ("SESSION_ID" %: string)
     and stage_str =
       flag
         "--stage"
         (optional_with_default "1" string)
         ~aliases:[ "-s" ]
         ~doc:"STAGE 0 | 1 | 2 | 3 | all (default: 1)"
     and num_games =
       flag
         "-n"
         (optional int)
         ~aliases:[ "--games" ]
         ~doc:"INT override simulation game count for single-stage runs"
     and goldfish_games =
       flag
         "--goldfish-games"
         (optional int)
         ~doc:"INT Stage 1 goldfish games when running --stage all (default: 1000)"
     and verify_replays =
       flag "--verify-replays" no_arg
         ~doc:" verify every Stage 2/3 replay with invariants before saving the report"
     and pod_games =
       flag
         "--pod-games"
         (optional int)
         ~doc:"INT Stage 2 pod games when running --stage all (default: 40)"
     and turn_limit =
       flag
         "-t"
         (optional_with_default 8 int)
         ~aliases:[ "--turns" ]
         ~doc:"INT turn limit for Stage 1 goldfish (default: 8)"
     and max_turns =
       flag
         "--max-turns"
         (optional_with_default 20 int)
         ~doc:"INT max turn cycles for Stage 2/3 pod sim (default: 20)"
     and base_seed =
       flag "--seed" (optional_with_default 42 int) ~doc:"INT base RNG seed (default: 42)"
     and domains =
       flag
         "--domains"
         (optional_with_default 1 int)
         ~doc:"INT Stage 1 domains (must be 1 inside Async; default: 1)"
     and concurrency =
       flag
         "--concurrency"
         (optional_with_default 4 int)
         ~doc:"INT concurrent pods for Stage 2/3 (default: 4)"
     and spark_host =
       flag
         "--spark-host"
         (optional string)
         ~doc:"HOST TensorFold / OpenAI model host for Stage 3 LLM pilots (HTTPS for remote hosts)"
     and spark_port =
       flag
         "--spark-port"
         (optional_with_default Quadrille_pod.Openai_agent.Endpoint_config.default_port int)
         ~doc:
           (sprintf
              "PORT TensorFold / OpenAI port (default: %d)"
              Quadrille_pod.Openai_agent.Endpoint_config.default_port)
     and model =
       flag
         "--model"
         (optional_with_default Quadrille_pod.Openai_agent.Endpoint_config.default_model string)
         ~doc:
           (sprintf
              "MODEL model ID for Stage 3 (default: %s)"
              Quadrille_pod.Openai_agent.Endpoint_config.default_model)
     and pilot_prog =
       flag
         "--pilot-prog"
         (optional string)
         ~doc:"PROG optional external NDJSON subprocess executable to pilot Seat 0 in Stage 3"
     and pilot_args =
       flag
         "--pilot-arg"
         (listed string)
         ~doc:"ARG argument passed to --pilot-prog (repeatable)"
     and decision_timeout_sec =
       flag
         "--decision-timeout"
         (optional_with_default 45.0 float)
         ~doc:"SEC per-decision timeout for Stage 3 pilots (default: 45.0)"
     and catalog_path =
       flag "--catalog" (optional Filename_unix.arg_type) ~doc:"FILE Sexp card catalog"
     and store_dir =
       flag "--store-dir" (optional string) ~doc:"DIR session storage directory"
     and json_out = flag "--json" no_arg ~doc:" emit machine-readable JSON" in
     fun () ->
       let check_pos name v =
         if v < 1
         then fail_async (sprintf "%s must be >= 1 (got %d)" name v)
         else return ()
       in
       let%bind () =
         Option.value_map num_games ~default:(return ()) ~f:(check_pos "-n/--games")
       in
       let%bind () =
         Option.value_map
           goldfish_games
           ~default:(return ())
           ~f:(check_pos "--goldfish-games")
       in
       let%bind () =
         Option.value_map pod_games ~default:(return ()) ~f:(check_pos "--pod-games")
       in
       let%bind () = check_pos "-t/--turns" turn_limit in
       let%bind () = check_pos "--max-turns" max_turns in
       let%bind () = check_pos "--concurrency" concurrency in
       let%bind () =
         if domains <> 1
         then
           fail_async
             (sprintf
                "--domains must be 1 inside Async command (got %d); OCaml 5 domains are unsafe inside Async"
                domains)
         else return ()
       in
       let%bind () =
         if spark_port < 1 || spark_port > 65535
         then fail_async (sprintf "--spark-port must be in 1..65535 (got %d)" spark_port)
         else if Float.(decision_timeout_sec <= 0.0)
         then fail_async "--decision-timeout must be > 0"
         else return ()
       in
       let store_dir = resolve_store_dir store_dir in
       let%bind catalog =
         match resolve_catalog catalog_path with
         | Ok c -> return c
         | Error e -> fail_async e
       in
       let%bind session =
         match Refine.Session_store.load ~store_dir ~id with
         | Ok s -> return s
         | Error e -> fail_async e
       in
       let%bind dl =
         match Refine.Session_store.current_decklist session with
         | Ok dl -> return dl
         | Error e -> fail_async e
       in
       let run_s0 (sess : Refine.Types.Session.t) =
         let s0 =
           Refine.Evaluator.run_stage_0
             ~catalog
             ~target_bracket:sess.target_bracket
             dl
         in
         match
           Refine.Session_store.update_current_revision ~store_dir sess ~f:(fun r ->
             { r with stage_0 = Some s0 })
         with
         | Ok u -> return u
         | Error e -> fail_async e
       in
       let run_s1 ~games (sess : Refine.Types.Session.t) =
         match%bind
           In_thread.run (fun () ->
             Refine.Evaluator.run_stage_1
               ~catalog
               ~target_bracket:sess.target_bracket
               ~num_games:games
               ~turn_limit
               ~base_seed
               ~domains:1
               dl)
         with
         | Error err -> fail_async (Error.to_string_hum err)
         | Ok s1 ->
           (match
              Refine.Session_store.update_current_revision ~store_dir sess ~f:(fun r ->
                { r with stage_1 = Some s1 })
            with
            | Ok u -> return u
            | Error e -> fail_async e)
       in
       let run_s2 ~games (sess : Refine.Types.Session.t) =
         match%bind
           Refine.Evaluator.run_stage_2
             ~catalog
             ~target_bracket:sess.target_bracket
             ~engine:sess.engine
             ?benchmark_pod_path:sess.benchmark_pod_path
             ~num_games:games
             ~max_turns
             ~base_seed
             ~concurrency
             ~verify_replays
             dl
         with
         | Error err -> fail_async (Error.to_string_hum err)
         | Ok s2 ->
           (match
              Refine.Session_store.update_current_revision ~store_dir sess ~f:(fun r ->
                { r with stage_2 = Some s2 })
            with
            | Ok u -> return u
            | Error e -> fail_async e)
       in
       let run_s3 ~games (sess : Refine.Types.Session.t) =
         let decision_timeout = Time_ns.Span.of_sec decision_timeout_sec in
         let subprocess_timeout =
           Time_ns.Span.of_sec (Float.max 1.0 (decision_timeout_sec -. 5.0))
         in
         let make_seat_0_agent =
           Option.map pilot_prog ~f:(fun prog () ->
             Refine.External_pilot.create_subprocess_agent
               ~prog
               ~args:pilot_args
               ~name:(Filename.basename prog)
               ~timeout:subprocess_timeout
               ())
         in
         match%bind
           Refine.Evaluator.run_stage_3
             ~catalog
             ~target_bracket:sess.target_bracket
             ~engine:sess.engine
             ?spark_host
             ~spark_port
             ~model
             ?make_seat_0_agent
             ?benchmark_pod_path:sess.benchmark_pod_path
             ~num_games:games
             ~max_turns
             ~decision_timeout
             ~base_seed
             ~concurrency
             ~verify_replays
             dl
         with
         | Error err -> fail_async (Error.to_string_hum err)
         | Ok s3 ->
           (match
              Refine.Session_store.update_current_revision ~store_dir sess ~f:(fun r ->
                { r with stage_3 = Some s3 })
            with
            | Ok u -> return u
            | Error e -> fail_async e)
       in
       let%map updated =
         match String.lowercase (String.strip stage_str) with
         | "0" | "stage0" | "stage_0" | "static" -> run_s0 session
         | "1" | "stage1" | "stage_1" | "goldfish" ->
           let games =
             Option.first_some num_games goldfish_games |> Option.value ~default:1000
           in
           run_s1 ~games session
         | "2" | "stage2" | "stage_2" | "pod" | "heuristic" ->
           let games =
             Option.first_some num_games pod_games |> Option.value ~default:40
           in
           run_s2 ~games session
         | "3" | "stage3" | "stage_3" | "llm" ->
           let games =
             Option.first_some num_games pod_games |> Option.value ~default:4
           in
           run_s3 ~games session
         | "all" ->
           let g1 = Option.value goldfish_games ~default:1000 in
           let g2 = Option.value pod_games ~default:40 in
           let%bind s = run_s0 session in
           let%bind s = run_s1 ~games:g1 s in
           run_s2 ~games:g2 s
         | other -> fail_async (sprintf "Unknown --stage %S (expected 0|1|2|3|all)" other)
       in
       print_session ~json_out updated)
;;

let propose_command =
  Command.async
    ~summary:"Generate grounded 1-for-1 card swap proposals (programmatic + optional Sparky LLM)"
    (let%map_open.Command id = anon ("SESSION_ID" %: string)
     and max_swaps =
       flag
         "--max-swaps"
         (optional_with_default 5 int)
         ~doc:"INT max programmatic swaps to propose (default: 5)"
     and no_deltas =
       flag "--no-deltas" no_arg ~doc:" skip Common-Random-Numbers goldfish A/B deltas"
     and delta_games =
       flag
         "--delta-games"
         (optional_with_default 250 int)
         ~doc:"INT goldfish games per proposal A/B check (default: 250)"
     and replace_existing =
       flag
         "--replace"
         no_arg
         ~doc:" replace existing manual/agent proposals instead of preserving them"
     and with_llm =
       flag "--with-llm" no_arg ~doc:" also query TensorFold LLM for critique and swaps"
     and spark_host =
       flag
         "--spark-host"
         (optional_with_default "127.0.0.1" string)
         ~doc:"HOST TensorFold / OpenAI model host for --with-llm (default 127.0.0.1, HTTPS for remote hosts)"
     and spark_port =
       flag
         "--spark-port"
         (optional_with_default Quadrille_pod.Openai_agent.Endpoint_config.default_port int)
         ~doc:
           (sprintf
              "PORT TensorFold / OpenAI port (default: %d)"
              Quadrille_pod.Openai_agent.Endpoint_config.default_port)
     and model =
       flag
         "--model"
         (optional_with_default Quadrille_pod.Openai_agent.Endpoint_config.default_model string)
         ~doc:
           (sprintf
              "MODEL model ID for --with-llm (default: %s)"
              Quadrille_pod.Openai_agent.Endpoint_config.default_model)
     and catalog_path =
       flag "--catalog" (optional Filename_unix.arg_type) ~doc:"FILE Sexp card catalog"
     and store_dir =
       flag "--store-dir" (optional string) ~doc:"DIR session storage directory"
     and json_out = flag "--json" no_arg ~doc:" emit machine-readable JSON" in
     fun () ->
       let%bind () =
         if max_swaps < 1
         then fail_async (sprintf "--max-swaps must be >= 1 (got %d)" max_swaps)
         else return ()
       in
       let%bind () =
         if (not no_deltas) && delta_games < 1
         then fail_async (sprintf "--delta-games must be >= 1 (got %d)" delta_games)
         else return ()
       in
       let%bind () =
         if spark_port < 1 || spark_port > 65535
         then fail_async (sprintf "--spark-port must be in 1..65535 (got %d)" spark_port)
         else return ()
       in
       let store_dir = resolve_store_dir store_dir in
       let%bind catalog =
         match resolve_catalog catalog_path with
         | Ok c -> return c
         | Error e -> fail_async e
       in
       let%bind session =
         match Refine.Session_store.load ~store_dir ~id with
         | Ok s -> return s
         | Error e -> fail_async e
       in
       let rev = Refine.Types.Session.current_revision session in
       let%bind dl =
         match Refine.Session_store.current_decklist session with
         | Ok dl -> return dl
         | Error e -> fail_async e
       in
       let%bind prog_props =
         In_thread.run (fun () ->
           Refine.Proposer.propose_programmatic
             ~catalog
             ~target_bracket:session.target_bracket
             ~locked_cards:session.locked_cards
             ?stage_0:rev.stage_0
             ?stage_1:rev.stage_1
             ?stage_2:rev.stage_2
             ?stage_3:rev.stage_3
             ~max_swaps
             ~evaluate_deltas:(not no_deltas)
             ~delta_games
             dl)
       in
       let%bind llm_critique, llm_props =
         if not with_llm
         then return (None, [])
         else (
           match%map
             Refine.Proposer.critique_with_llm
               ~catalog
               ~target_bracket:session.target_bracket
               ~locked_cards:session.locked_cards
               ~host:spark_host
               ~port:spark_port
               ~model
               ?stage_0:rev.stage_0
               ?stage_1:rev.stage_1
               ?stage_2:rev.stage_2
               ?stage_3:rev.stage_3
               ~max_swaps
               ~evaluate_deltas:(not no_deltas)
               ~delta_games
               dl
           with
           | Ok (crit, props) -> Some crit, props
           | Error e ->
             eprintf
               "Warning: Sparky LLM critique failed (%s); keeping programmatic proposals\n%!"
               e;
             None, [])
       in
       let preserved =
         if replace_existing
         then []
         else
           List.filter rev.proposals ~f:(fun p ->
             not
               (String.equal p.source "programmatic"
                || String.equal p.source "sparky_llm"))
       in
       let combined =
         merge_proposals_dedup ~keep_existing:preserved ~incoming:(prog_props @ llm_props)
       in
       match
         Refine.Session_store.update_current_revision ~store_dir session ~f:(fun r ->
           let stage_3 =
             match r.stage_3, llm_critique with
             | Some s3, Some crit -> Some { s3 with llm_critique = Some crit }
             | cur, _ -> cur
           in
           { r with
             proposals = combined
           ; llm_critique = Option.first_some llm_critique r.llm_critique
           ; stage_3
           })
       with
       | Error e -> fail_async e
       | Ok updated ->
         if (not json_out) && Option.is_some llm_critique
         then (
           Out_channel.output_string
             Out_channel.stdout
             (sprintf "LLM Critique:\n%s\n\n" (Option.value_exn llm_critique));
           Out_channel.flush Out_channel.stdout);
         print_session ~json_out updated;
         return ())
;;

let add_proposal_command =
  Command.basic
    ~summary:"Validate, CRN-score, and attach an agent or human swap proposal to a session"
    (let%map_open.Command id = anon ("SESSION_ID" %: string)
     and cut = flag "--cut" (required string) ~doc:"CARD card to remove from mainboard"
     and add = flag "--add" (required string) ~doc:"CARD replacement card to add"
     and reason = flag "--reason" (required string) ~doc:"TEXT rationale for this swap"
     and category =
       flag "--category" (optional_with_default "agent" string) ~doc:"CAT proposal category"
     and source =
       flag "--source" (optional_with_default "agent" string) ~doc:"SRC agent | human"
     and no_delta = flag "--no-delta" no_arg ~doc:" skip goldfish A/B delta check"
     and catalog_path =
       flag "--catalog" (optional Filename_unix.arg_type) ~doc:"FILE Sexp card catalog"
     and store_dir =
       flag "--store-dir" (optional string) ~doc:"DIR session storage directory"
     and json_out = flag "--json" no_arg ~doc:" emit machine-readable JSON" in
     fun () ->
       let store_dir = resolve_store_dir store_dir in
       let catalog =
         match resolve_catalog catalog_path with
         | Ok c -> c
         | Error e -> fail_cli e
       in
       let session =
         match Refine.Session_store.load ~store_dir ~id with
         | Ok s -> s
         | Error e -> fail_cli e
       in
       let rev = Refine.Types.Session.current_revision session in
       let dl = parse_current_decklist ~fail:fail_cli session in
       let prop_id = next_manual_proposal_id rev.proposals in
       match
         Refine.Proposer.build_validated_proposal
           ~catalog
           ~target_bracket:session.target_bracket
           ~locked_cards:session.locked_cards
           ~decklist:dl
           ~id:prop_id
           ~cut
           ~add
           ~category
           ~reason
           ~source
           ~evaluate_delta:(not no_delta)
           ()
       with
       | Error e -> fail_cli e
       | Ok prop ->
         (match
            Refine.Session_store.update_current_revision ~store_dir session ~f:(fun r ->
              { r with proposals = r.proposals @ [ prop ] })
          with
          | Error e -> fail_cli e
          | Ok updated -> print_session ~json_out updated))
;;

let apply_command =
  Command.basic
    ~summary:"Apply approved proposal(s) to create the next deck revision (v+1)"
    (let%map_open.Command id = anon ("SESSION_ID" %: string)
     and proposal_ids =
       flag "--proposal" (listed string) ~doc:"ID proposal ID to apply (repeatable)"
     and apply_all = flag "--all" no_arg ~doc:" apply all pending proposals on current revision"
     and note = flag "--note" (optional string) ~doc:"TEXT revision note"
     and catalog_path =
       flag "--catalog" (optional Filename_unix.arg_type) ~doc:"FILE Sexp card catalog"
     and store_dir =
       flag "--store-dir" (optional string) ~doc:"DIR session storage directory"
     and json_out = flag "--json" no_arg ~doc:" emit machine-readable JSON" in
     fun () ->
       let store_dir = resolve_store_dir store_dir in
       let catalog =
         match resolve_catalog catalog_path with
         | Ok c -> c
         | Error e -> fail_cli e
       in
       let session =
         match Refine.Session_store.load ~store_dir ~id with
         | Ok s -> s
         | Error e -> fail_cli e
       in
       match
         Refine.Session_store.apply_proposals
           ~store_dir
           ~catalog
           ~proposal_ids
           ~apply_all
           ?note
           session
       with
       | Error e -> fail_cli e
       | Ok updated -> print_session ~json_out updated)
;;

let status_command =
  Command.basic
    ~summary:"Inspect a refinement session's current revision, stage reports, and proposals"
    (let%map_open.Command id = anon ("SESSION_ID" %: string)
     and store_dir =
       flag "--store-dir" (optional string) ~doc:"DIR session storage directory"
     and json_out = flag "--json" no_arg ~doc:" emit machine-readable JSON" in
     fun () ->
       let store_dir = resolve_store_dir store_dir in
       match Refine.Session_store.load ~store_dir ~id with
       | Error e -> fail_cli e
       | Ok session -> print_session ~json_out session)
;;

let list_command =
  Command.basic
    ~summary:"List all saved deck refinement sessions"
    (let%map_open.Command store_dir =
       flag "--store-dir" (optional string) ~doc:"DIR session storage directory"
     and json_out = flag "--json" no_arg ~doc:" emit machine-readable JSON" in
     fun () ->
       let store_dir = resolve_store_dir store_dir in
       let sessions = Refine.Session_store.list ~store_dir in
       if json_out
       then (
         let json = `List (List.map sessions ~f:Refine.Types.Session.yojson_of_t) in
         Out_channel.output_string
           Out_channel.stdout
           (Yojson.Safe.pretty_to_string json ^ "\n");
         Out_channel.flush Out_channel.stdout)
       else if List.is_empty sessions
       then (
         Out_channel.output_string
           Out_channel.stdout
           (sprintf "No refinement sessions found in %s\n" store_dir);
         Out_channel.flush Out_channel.stdout)
       else (
         List.iter sessions ~f:(fun s ->
           Out_channel.output_string
             Out_channel.stdout
             (sprintf
                "%-34s | %-28s | v%-2d | target=%s\n"
                s.id
                (String.prefix s.deck_name 28)
                s.current_version
                (Bracket.Tier.short_label s.target_bracket)));
         Out_channel.flush Out_channel.stdout))
;;

let export_command =
  Command.basic
    ~summary:"Export the current (or specific) revision's decklist as plain text"
    (let%map_open.Command id = anon ("SESSION_ID" %: string)
     and version = flag "--version" (optional int) ~doc:"INT revision version (default: current)"
     and out_file = flag "--out" (optional string) ~doc:"FILE write decklist to file instead of stdout"
     and store_dir =
       flag "--store-dir" (optional string) ~doc:"DIR session storage directory" in
     fun () ->
       let store_dir = resolve_store_dir store_dir in
       let session =
         match Refine.Session_store.load ~store_dir ~id with
         | Ok s -> s
         | Error e -> fail_cli e
       in
       let rev =
         match version with
         | None -> Refine.Types.Session.current_revision session
         | Some v ->
           (match List.find session.revisions ~f:(fun r -> r.version = v) with
            | Some r -> r
            | None -> fail_cli (sprintf "Revision v%d not found in session %s" v id))
       in
       match out_file with
       | None ->
         Out_channel.output_string Out_channel.stdout rev.deck_text;
         Out_channel.flush Out_channel.stdout
       | Some path ->
         (try
            Out_channel.write_all path ~data:rev.deck_text;
            Out_channel.output_string
              Out_channel.stdout
              (sprintf "Exported %s (v%d) to %s\n" session.deck_name rev.version path);
            Out_channel.flush Out_channel.stdout
          with
          | exn ->
            fail_cli (sprintf "Failed to write %s: %s" path (Exn.to_string exn))))
;;

let pilot_command =
  Command.async
    ~summary:
      "Start a hybrid Stage 3 server: external T3 Code / agy agent pilots Seat 0 over NDJSON/RPC against 3 Sparky Flare (or heuristic) opponents"
    (let%map_open.Command id = anon ("SESSION_ID" %: string)
     and rpc_port =
       flag "--rpc-port" (optional_with_default 9000 int) ~doc:"PORT Async_rpc port (0=auto, default: 9000)"
     and json_port =
       flag "--json-port" (optional_with_default 9001 int) ~doc:"PORT NDJSON TCP port (0=auto, default: 9001)"
     and seed = flag "--seed" (optional_with_default 2026 int) ~doc:"INT RNG seed (default: 2026)"
     and max_turns =
       flag "--max-turns" (optional_with_default 16 int) ~doc:"INT max turn cycles (default: 16)"
     and decision_timeout_sec =
       flag
         "--decision-timeout"
         (optional_with_default 120.0 float)
         ~doc:"SEC per-decision timeout for external Seat 0 pilot (default: 120.0)"
     and spark_host =
       flag
         "--spark-host"
         (optional string)
         ~doc:"HOST Sparky Flare host for opponent Seats 1-3 (optional; heuristic fallback if unset)"
     and spark_port =
       flag
         "--spark-port"
         (optional_with_default Quadrille_pod.Openai_agent.Endpoint_config.default_port int)
         ~doc:
           (sprintf
              "PORT TensorFold / OpenAI port (default: %d)"
              Quadrille_pod.Openai_agent.Endpoint_config.default_port)
     and model =
       flag
         "--model"
         (optional_with_default Quadrille_pod.Openai_agent.Endpoint_config.default_model string)
         ~doc:
           (sprintf
              "MODEL model ID for Seats 1-3 (default: %s)"
              Quadrille_pod.Openai_agent.Endpoint_config.default_model)
     and catalog_path =
       flag "--catalog" (optional Filename_unix.arg_type) ~doc:"FILE Sexp card catalog"
     and store_dir =
       flag "--store-dir" (optional string) ~doc:"DIR session storage directory"
     and json_out = flag "--json" no_arg ~doc:" emit updated session JSON when game completes" in
     fun () ->
       let%bind () =
         if rpc_port < 0 || rpc_port > 65535 || json_port < 0 || json_port > 65535
         then fail_async "Ports must be in 0..65535"
         else if max_turns < 1
         then fail_async (sprintf "--max-turns must be >= 1 (got %d)" max_turns)
         else if Float.(decision_timeout_sec <= 0.0)
         then fail_async "--decision-timeout must be > 0"
         else if spark_port < 1 || spark_port > 65535
         then fail_async (sprintf "--spark-port must be in 1..65535 (got %d)" spark_port)
         else return ()
       in
       let store_dir = resolve_store_dir store_dir in
       let%bind catalog =
         match resolve_catalog catalog_path with
         | Ok c -> return c
         | Error e -> fail_async e
       in
       let%bind session =
         match Refine.Session_store.load ~store_dir ~id with
         | Ok s -> return s
         | Error e -> fail_async e
       in
       let%bind dl =
         match Refine.Session_store.current_decklist session with
         | Ok dl -> return dl
         | Error e -> fail_async e
       in
       let on_listening ~rpc_port ~json_port =
         let ch = if json_out then Out_channel.stderr else Out_channel.stdout in
         Out_channel.output_string
           ch
           (sprintf
              "Hybrid Stage 3 pilot server ready for %s (v%d):\n  NDJSON TCP (Seat 0): 127.0.0.1:%d\n  Async_rpc  (Seat 0): 127.0.0.1:%d\n  Opponents (Seats 1-3): %s\nWaiting for Seat 0 agent to connect...\n"
              session.deck_name
              session.current_version
              json_port
              rpc_port
              (Option.value_map
                 spark_host
                 ~default:"Fast Heuristic bots"
                 ~f:(fun _ -> sprintf "TensorFold LLM (%s)" model)));
         Out_channel.flush ch
       in
       match%bind
         Refine.External_pilot.run_hybrid_remote_stage_3
           ~catalog
           ~target_bracket:session.target_bracket
           ~engine:session.engine
           ~rpc_port
           ~json_port
           ~seed
           ~max_turns
           ~decision_timeout:(Time_ns.Span.of_sec decision_timeout_sec)
           ?spark_host
           ~spark_port
           ~model
           ?benchmark_pod_path:session.benchmark_pod_path
           ~on_listening
           dl
       with
       | Error err -> fail_async (Error.to_string_hum err)
       | Ok s3 ->
         (match
            Refine.Session_store.update_current_revision ~store_dir session ~f:(fun r ->
              { r with stage_3 = Some s3 })
          with
          | Error e -> fail_async e
          | Ok updated ->
            print_session ~json_out updated;
            return ()))
;;

let command =
  Command.group
    ~summary:"Iterative multi-stage Commander deck refinement & bracket targeting"
    [ "init", init_command
    ; "run", run_command
    ; "pilot", pilot_command
    ; "propose", propose_command
    ; "add-proposal", add_proposal_command
    ; "apply", apply_command
    ; "status", status_command
    ; "list", list_command
    ; "export", export_command
    ]
;;

(** CLI subcommands for [quadrille goldfish] built with Jane Street's [Core.Command]. *)

open! Core
open Quadrille_goldfish

let strategy_arg =
  Command.Arg_type.create (fun name ->
    match Strategy.find_by_name name with
    | Some s -> s
    | None ->
      failwithf
        "Unknown strategy %S. Available: %s"
        name
        (String.concat (Strategy.available_names ()) ~sep:", ")
        ())
;;

let goal_arg =
  Command.Arg_type.create (fun spec -> Simulator.parse_goal_spec spec |> Or_error.ok_exn)
;;

let default_pod_catalog_path = "catalogs/edh_staples.sexp"

let fail_cli msg =
  eprintf "Error: %s\n" msg;
  Stdlib.exit 1
;;

let load_catalog_or_die path =
  match Card_db.load_sexp_catalog path with
  | Ok cat -> cat
  | Error err -> fail_cli (Error.to_string_hum err)
;;

let load_raw_catalog_or_die path =
  match Quadrille_core.Catalog.load_sexp_file path with
  | Ok cat -> cat
  | Error err -> fail_cli (Error.to_string_hum err)
;;

(* Resolve explicit catalog (for .txt decks) and pod catalog (for --pod-file).
   When --pod-file is used without --catalog or --no-catalog and
   [catalogs/edh_staples.sexp] exists relative to CWD, load it for pod decks
   only (never for positional .txt decks) and announce on stderr. *)
let resolve_catalogs ~catalog_path ~no_catalog ~has_pod_file =
  if no_catalog && Option.is_some catalog_path
  then fail_cli "cannot specify both --catalog and --no-catalog";
  match catalog_path with
  | Some path ->
    let cat = load_catalog_or_die path in
    Some cat, Some cat
  | None ->
    if (not no_catalog) && has_pod_file && Stdlib.Sys.file_exists default_pod_catalog_path
    then (
      let cat = load_catalog_or_die default_pod_catalog_path in
      eprintf
        "Note: loaded default pod catalog %s (pass --no-catalog to disable)\n"
        default_pod_catalog_path;
      None, Some cat)
    else None, None
;;

let print_deck_warnings ~source (deck : Deck.t) =
  List.iter deck.warnings ~f:(fun w -> eprintf "Warning (%s): %s\n" source w)
;;

let load_deck ?catalog path =
  match Deck.of_file ?catalog path with
  | Ok deck ->
    print_deck_warnings ~source:path deck;
    deck
  | Error err -> fail_cli (Error.to_string_hum err)
;;

let load_pod_deck ?catalog ?seat ?commander pod_path =
  match Deck.of_pod_file ?catalog ?seat ?commander pod_path with
  | Ok deck ->
    print_deck_warnings ~source:pod_path deck;
    deck
  | Error err -> fail_cli (Error.to_string_hum err)
;;

let validate_single_deck_args ~deck_path ~pod_file ~seat ~commander =
  match deck_path, pod_file with
  | Some _, Some _ ->
    fail_cli "Specify either a positional DECK_FILE or --pod-file, not both"
  | None, None -> fail_cli "Must specify either a positional DECK_FILE or --pod-file FILE"
  | Some _, None ->
    if Option.is_some seat || Option.is_some commander
    then fail_cli "--seat and --commander flags can only be used with --pod-file"
  | None, Some _ -> ()
;;

let load_deck_source ~explicit_catalog ~pod_catalog ~deck_path ~pod_file ~seat ~commander () =
  match deck_path, pod_file with
  | Some path, None -> load_deck ?catalog:explicit_catalog path
  | None, Some pod_path -> load_pod_deck ?catalog:pod_catalog ?seat ?commander pod_path
  | Some _, Some _ | None, None ->
    validate_single_deck_args ~deck_path ~pod_file ~seat ~commander;
    assert false
;;

let min_simulation_library_size = 40

let ensure_simulatable_library (deck : Deck.t) =
  let lib_size = List.length deck.mainboard in
  if lib_size < min_simulation_library_size
  then
    fail_cli
      (sprintf
         "Deck %S has only %d cards in library (minimum %d required for simulation; check \
          decklist section headers)"
         deck.name
         lib_size
         min_simulation_library_size)
;;

let pod_selector_flags =
  let%map_open.Command pod_file =
    flag
      "--pod-file"
      (optional Filename_unix.arg_type)
      ~aliases:[ "-pod-file" ]
      ~doc:"FILE Load deck directly from a multi-seat pod JSON (e.g. data/playgroup_pod.json)"
  and seat =
    flag
      "--seat"
      (optional int)
      ~aliases:[ "-seat" ]
      ~doc:"INT Seat index (0..3) to select from --pod-file"
  and commander =
    flag
      "--commander"
      (optional string)
      ~aliases:[ "-commander" ]
      ~doc:"NAME Commander name (or substring) to select from --pod-file"
  in
  pod_file, seat, commander
;;

let common_sim_flags =
  let%map_open.Command num_games =
    flag
      "-n"
      (optional_with_default Simulator.default_config.num_games int)
      ~aliases:[ "--games" ]
      ~doc:"INT Number of games to simulate (default: 1000)"
  and turn_limit =
    flag
      "-t"
      (optional_with_default Simulator.default_config.turn_limit int)
      ~aliases:[ "--turns" ]
      ~doc:"INT Turns per game (default: 8)"
  and base_seed =
    flag
      "--seed"
      (optional_with_default Simulator.default_config.base_seed int)
      ~doc:"INT Base RNG seed for reproducibility (default: 42)"
  and domains =
    flag
      "--domains"
      (optional_with_default Simulator.default_config.domains int)
      ~doc:"INT OCaml 5 domains for parallel simulation (default: 1)"
  and goals =
    flag
      "--goal"
      (listed goal_arg)
      ~doc:
        "SPEC Goal predicate to track (repeatable: commander, mana:N, lands:N, hand:N, \
         permanents:N, combo:A+B|C, combo-in-play:A+B, or combo[label]:A+B)"
  and no_free_mull =
    flag "--no-free-mull" no_arg ~doc:" Disable Commander's free first London mulligan"
  and no_turn1_draw =
    flag
      "--no-turn1-draw"
      no_arg
      ~doc:" Disable turn-1 draw (1v1 play-first instead of multiplayer EDH)"
  and catalog_path =
    flag
      "--catalog"
      (optional Filename_unix.arg_type)
      ~doc:
        "FILE Optional sexp card catalog file to overlay onto built-in staples (in \
         --pod-file mode, catalogs/edh_staples.sexp is loaded automatically if present \
         unless --no-catalog is passed)"
  and no_catalog =
    flag
      "--no-catalog"
      no_arg
      ~doc:
        " Disable automatic loading of catalogs/edh_staples.sexp in --pod-file mode"
  in
  let config =
    { Simulator.default_config with
      num_games
    ; turn_limit
    ; base_seed
    ; domains
    ; goals
    ; free_first_mulligan = not no_free_mull
    ; draw_on_turn_one = not no_turn1_draw
    }
  in
  config, catalog_path, no_catalog
;;

let simulate_command =
  Command.basic
    ~summary:"Run N seeded Monte Carlo games for a Commander deck (.txt or --pod-file)"
    (let%map_open.Command deck_path =
       anon (maybe ("DECK_FILE" %: Filename_unix.arg_type))
     and pod_file, seat, commander = pod_selector_flags
     and strategy =
       flag
         "-s"
         (optional_with_default
            (module Strategy.Greedy_curve : Strategy.STRATEGY)
            strategy_arg)
         ~aliases:[ "--strategy" ]
         ~doc:"NAME Strategy (greedy-curve, ramp-first, hold-interaction)"
     and sexp_out =
       flag "--sexp" no_arg ~doc:" Print raw S-expression summary instead of ASCII table"
     and config, catalog_path, no_catalog = common_sim_flags in
     fun () ->
       validate_single_deck_args ~deck_path ~pod_file ~seat ~commander;
       let explicit_catalog, pod_catalog =
         resolve_catalogs
           ~catalog_path
           ~no_catalog
           ~has_pod_file:(Option.is_some pod_file)
       in
       let deck =
         load_deck_source
           ~explicit_catalog
           ~pod_catalog
           ~deck_path
           ~pod_file
           ~seat
           ~commander
           ()
       in
       ensure_simulatable_library deck;
       let summary = Simulator.simulate ~strategy ~config deck in
       if sexp_out
       then print_s [%sexp (summary : Stats.Simulation_summary.t)]
       else print_string (Stats.format_summary summary))
;;

let compare_command =
  Command.basic
    ~summary:"Compare two decks and/or two strategies head-to-head on identical seeds"
    (let%map_open.Command pos_decks = anon (sequence ("DECK" %: Filename_unix.arg_type))
     and flag_deck_a =
       flag "--deck-a" (optional Filename_unix.arg_type) ~doc:"FILE Decklist path for Run A"
     and flag_deck_b =
       flag
         "--deck-b"
         (optional Filename_unix.arg_type)
         ~doc:"FILE Decklist path for Run B (defaults to Deck A)"
     and pod_file =
       flag
         "--pod-file"
         (optional Filename_unix.arg_type)
         ~aliases:[ "-pod-file" ]
         ~doc:"FILE Load deck(s) from a multi-seat pod JSON"
     and seat_shared =
       flag "--seat" (optional int) ~doc:"INT Shared pod seat for both runs"
     and commander_shared =
       flag "--commander" (optional string) ~doc:"NAME Shared pod commander for both runs"
     and seat_a = flag "--seat-a" (optional int) ~doc:"INT Pod seat index for Run A"
     and seat_b = flag "--seat-b" (optional int) ~doc:"INT Pod seat index for Run B"
     and commander_a =
       flag "--commander-a" (optional string) ~doc:"NAME Pod commander query for Run A"
     and commander_b =
       flag "--commander-b" (optional string) ~doc:"NAME Pod commander query for Run B"
     and strategy_both =
       flag
         "-s"
         (optional strategy_arg)
         ~aliases:[ "--strategy" ]
         ~doc:"NAME Shared strategy for both runs (if --strategy-a/b omitted)"
     and strategy_a =
       flag
         "--strategy-a"
         (optional strategy_arg)
         ~doc:"NAME Strategy for Run A (default: greedy-curve)"
     and strategy_b =
       flag
         "--strategy-b"
         (optional strategy_arg)
         ~doc:"NAME Strategy for Run B (default: strategy-a)"
     and config, catalog_path, no_catalog = common_sim_flags in
     fun () ->
       let default_strat : (module Strategy.STRATEGY) = (module Strategy.Greedy_curve) in
       let strat_a =
         Option.first_some strategy_a strategy_both |> Option.value ~default:default_strat
       in
       let strat_b =
         Option.first_some strategy_b strategy_both |> Option.value ~default:strat_a
       in
       let pos_a, pos_b =
         match pos_decks with
         | [] -> None, None
         | [ a ] -> Some a, None
         | [ a; b ] -> Some a, Some b
         | _ -> fail_cli "compare accepts at most 2 positional deck files"
       in
       if Option.is_some flag_deck_a && Option.is_some pos_a
       then fail_cli "Specify Run A with either a positional DECK or --deck-a, not both";
       if Option.is_some flag_deck_b && Option.is_some pos_b
       then fail_cli "Specify Run B with either a positional DECK or --deck-b, not both";
       let file_a = Option.first_some flag_deck_a pos_a in
       let file_b = Option.first_some flag_deck_b pos_b in
       let has_pod_a = Option.is_some seat_a || Option.is_some commander_a in
       let has_pod_b = Option.is_some seat_b || Option.is_some commander_b in
       let has_pod_shared = Option.is_some seat_shared || Option.is_some commander_shared in
       (match pod_file with
        | None ->
          if has_pod_a || has_pod_b || has_pod_shared
          then
            fail_cli
              "--seat/--commander (and -a/-b variants) can only be used with --pod-file";
          if Option.is_none file_a
          then fail_cli "compare requires DECK_A (positional, --deck-a, or --pod-file)"
        | Some _ ->
          if Option.is_some file_a && has_pod_a
          then
            fail_cli
              "Cannot specify both a deck file and --seat-a/--commander-a for Run A";
          if Option.is_some file_b && has_pod_b
          then
            fail_cli
              "Cannot specify both a deck file and --seat-b/--commander-b for Run B";
          if Option.is_some file_a && Option.is_some file_b
          then
            fail_cli "Cannot pass --pod-file when both Run A and Run B are deck files");
       let explicit_catalog, pod_catalog =
         resolve_catalogs
           ~catalog_path
           ~no_catalog
           ~has_pod_file:(Option.is_some pod_file)
       in
       let deck_a, deck_b =
         match pod_file with
         | None ->
           let path_a = Option.value_exn file_a in
           let path_b = Option.value file_b ~default:path_a in
           let da = load_deck ?catalog:explicit_catalog path_a in
           let db =
             if String.equal path_a path_b
             then da
             else load_deck ?catalog:explicit_catalog path_b
           in
           da, db
         | Some pod_path ->
           (match file_a, file_b with
            | Some path_a, None ->
              (* Run A is a .txt deck (uses explicit catalog only); Run B is from --pod-file *)
              let sb, cb =
                if has_pod_b then seat_b, commander_b else seat_shared, commander_shared
              in
              let da = load_deck ?catalog:explicit_catalog path_a in
              let db = load_pod_deck ?catalog:pod_catalog ?seat:sb ?commander:cb pod_path in
              da, db
            | None, Some path_b ->
              (* Run A is from --pod-file; Run B is a .txt deck (uses explicit catalog only) *)
              let sa, ca =
                if has_pod_a then seat_a, commander_a else seat_shared, commander_shared
              in
              let da = load_pod_deck ?catalog:pod_catalog ?seat:sa ?commander:ca pod_path in
              let db = load_deck ?catalog:explicit_catalog path_b in
              da, db
            | None, None ->
              (* Both runs come from --pod-file; resolve A and B selector pairs independently,
                 falling back to shared (--seat/--commander) for whichever side omitted its own. *)
              let sa, ca =
                if has_pod_a then seat_a, commander_a else seat_shared, commander_shared
              in
              let sb, cb =
                if has_pod_b
                then seat_b, commander_b
                else if has_pod_shared
                then seat_shared, commander_shared
                else sa, ca
              in
              let da = load_pod_deck ?catalog:pod_catalog ?seat:sa ?commander:ca pod_path in
              let db =
                if
                  Option.equal Int.equal sa sb
                  && Option.equal String.equal ca cb
                then da
                else load_pod_deck ?catalog:pod_catalog ?seat:sb ?commander:cb pod_path
              in
              da, db
            | Some _, Some _ -> assert false)
       in
       ensure_simulatable_library deck_a;
       ensure_simulatable_library deck_b;
       let sum_a = Simulator.simulate ~strategy:strat_a ~config deck_a in
       let sum_b = Simulator.simulate ~strategy:strat_b ~config deck_b in
       print_string (Stats.format_comparison sum_a sum_b))
;;

let inspect_command =
  Command.basic
    ~summary:"Parse, validate, and summarize a Commander decklist (.txt or --pod-file)"
    (let%map_open.Command deck_path =
       anon (maybe ("DECK_FILE" %: Filename_unix.arg_type))
     and pod_file, seat, commander = pod_selector_flags
     and catalog_path =
       flag
         "--catalog"
         (optional Filename_unix.arg_type)
         ~doc:
           "FILE Optional sexp card catalog file (in --pod-file mode, \
            catalogs/edh_staples.sexp is loaded automatically if present unless \
            --no-catalog is passed)"
     and no_catalog =
       flag
         "--no-catalog"
         no_arg
         ~doc:
           " Disable automatic loading of catalogs/edh_staples.sexp in --pod-file mode"
     in
     fun () ->
       validate_single_deck_args ~deck_path ~pod_file ~seat ~commander;
       let explicit_catalog, pod_catalog =
         resolve_catalogs
           ~catalog_path
           ~no_catalog
           ~has_pod_file:(Option.is_some pod_file)
       in
       let active_catalog =
         if Option.is_some pod_file then pod_catalog else explicit_catalog
       in
       let deck =
         load_deck_source
           ~explicit_catalog
           ~pod_catalog
           ~deck_path
           ~pod_file
           ~seat
           ~commander
           ()
       in
       let issues = Deck.validate deck in
       let sum = Deck.summarize deck in
       let bracket_report = Bracket_eval.evaluate_deck ?catalog:active_catalog deck in
       printf "Deck: %s (%d cards)\n" deck.name sum.total;
       printf "Commander: %s\n" (Card.to_string deck.commander);
       printf
         "Commander Bracket: %s\n"
         (Quadrille_core.Bracket.Report.one_line_summary bracket_report);
       let id_str =
         match Card.color_identity deck.commander with
         | [] -> "Colorless"
         | cs ->
           List.map cs ~f:(fun c -> Char.to_string (Mana.Color.to_char c)) |> String.concat
       in
       printf "Color Identity: %s\n" id_str;
       (match active_catalog with
        | None -> ()
        | Some cat ->
          let names = deck.commander.name :: List.map deck.mainboard ~f:(fun c -> c.name) in
          let report = Quadrille_core.Catalog.audit_names ~deck_name:deck.name cat names in
          printf
            "Catalog Coverage: %d/%d (%.1f%%, missing=%d, unclassified=%d)\n"
            report.catalog_hits
            report.total_cards
            (report.coverage_rate *. 100.0)
            (List.length report.missing_cards)
            (List.length report.unclassified_cards));
       printf "\nBreakdown:\n";
       printf "  Lands:              %2d\n" sum.lands;
       printf "  Ramp / Mana Accel:  %2d\n" sum.ramp;
       printf "  Card Draw:          %2d\n" sum.card_draw;
       printf "  Tutors:             %2d\n" sum.tutors;
       printf "  Interaction:        %2d\n" sum.interaction;
       printf "  Creatures:          %2d\n" sum.creatures;
       printf "  Artifacts:          %2d\n" sum.artifacts;
       printf "  Instants/Sorceries: %2d\n" sum.instants_sorceries;
       printf "  Avg Nonland CMC:    %.2f\n\n" sum.avg_cmc_nonland;
       printf "Nonland Mana Curve:\n";
       List.iter sum.cmc_histogram ~f:(fun (bucket, cnt) ->
         let label = if bucket = 7 then "7+" else Int.to_string bucket in
         let bar = String.make cnt '#' in
         printf "  CMC %-2s | %2d %s\n" label cnt bar);
       if List.is_empty issues
       then print_endline "\nValidation: OK (legal 100-card Commander deck)"
       else (
         print_endline "\nValidation issues:";
         List.iter issues ~f:(fun issue ->
           printf "  - %s\n" (Deck.Validation_issue.to_string issue))))
;;

let audit_pod_command =
  Command.basic
    ~summary:
      "Audit catalog coverage, deck legality, and optional Monte Carlo goldfish curve stats \
       across all seats in a pod JSON"
    (let%map_open.Command pod_path =
       anon
         (maybe_with_default
            "data/playgroup_pod.json"
            ("POD_JSON" %: Filename_unix.arg_type))
     and catalog_path =
       flag
         "--catalog"
         (optional_with_default "catalogs/edh_staples.sexp" Filename_unix.arg_type)
         ~doc:"FILE Sexp card catalog to audit against (default: catalogs/edh_staples.sexp)"
     and run_sim =
       flag
         "--simulate"
         no_arg
         ~doc:" Also run a Monte Carlo goldfish pass across every seat in the pod"
     and num_games =
       flag
         "-n"
         (optional_with_default 500 int)
         ~aliases:[ "--games" ]
         ~doc:"INT Games per seat when --simulate is set (default: 500)"
     and turn_limit =
       flag
         "-t"
         (optional_with_default 8 int)
         ~aliases:[ "--turns" ]
         ~doc:"INT Turns per game when --simulate is set (default: 8)"
     and base_seed =
       flag
         "--seed"
         (optional_with_default 42 int)
         ~doc:"INT Base RNG seed when --simulate is set (default: 42)"
     and domains =
       flag
         "--domains"
         (optional_with_default 1 int)
         ~doc:"INT OCaml 5 domains when --simulate is set (default: 1)"
     and strategy =
       flag
         "-s"
         (optional_with_default
            (module Strategy.Greedy_curve : Strategy.STRATEGY)
            strategy_arg)
         ~aliases:[ "--strategy" ]
         ~doc:"NAME Strategy when --simulate is set (default: greedy-curve)"
     in
     fun () ->
       let sim_catalog = load_catalog_or_die catalog_path in
       let pod = Quadrille_core.Decklist.Pod.of_file pod_path |> Or_error.ok_exn in
       let audit = Quadrille_core.Catalog.audit_pod sim_catalog pod in
       print_string (Quadrille_core.Catalog.Pod_audit_report.to_string audit);
       let decks = Deck.all_of_pod_file ~catalog:sim_catalog pod_path |> Or_error.ok_exn in
       print_endline "Deck Curve & Commander Legality Summary";
       print_endline
         "  Seat   | Deck                             | Bracket   | Lands | Ramp | Draw | Inter | AvgCMC | Legality";
       print_endline
         "  -------+----------------------------------+-----------+-------+------+------+-------+--------+---------";
       List.iter decks ~f:(fun (seat_name, deck) ->
         let sum = Deck.summarize deck in
         let bracket_report = Bracket_eval.evaluate_deck ~catalog:sim_catalog deck in
         let bracket_str =
           sprintf
             "%s (%dGC)"
             (Quadrille_core.Bracket.Tier.short_label bracket_report.estimated_bracket)
             (List.length bracket_report.game_changers)
         in
         let issues = Deck.validate deck in
         let status =
           if List.is_empty issues
           then "OK"
           else sprintf "%d issue(s)" (List.length issues)
         in
         printf
           "  %-6s | %-32s | %-9s | %5d | %4d | %4d | %5d | %6.2f | %s\n"
           seat_name
           (String.prefix deck.name 32)
           bracket_str
           sum.lands
           sum.ramp
           sum.card_draw
           sum.interaction
           sum.avg_cmc_nonland
           status;
         List.iter issues ~f:(fun issue ->
           printf "           ! %s\n" (Deck.Validation_issue.to_string issue)));
       if run_sim
       then (
         let config =
           { Simulator.default_config with num_games; turn_limit; base_seed; domains }
         in
         let (module S : Strategy.STRATEGY) = strategy in
         printf
           "\nMonte Carlo Goldfish Audit (%d games/seat | %d turns | strategy: %s | seed %d)\n"
           num_games
           turn_limit
           S.name
           base_seed;
         print_endline
           "  Seat   | Commander                   | Keep7 | Mlls | CmdrRate | CmdrTurn | T3 Mana | T5 Mana | T5 Hand";
         print_endline
           "  -------+-----------------------------+-------+------+----------+----------+---------+---------+--------";
         List.iter decks ~f:(fun (seat_name, deck) ->
           let s = Simulator.simulate ~strategy ~config deck in
           let t3_mana =
             if Array.length s.by_turn >= 3 then s.by_turn.(2).mana_available.mean else 0.0
           in
           let t5_mana =
             if Array.length s.by_turn >= 5 then s.by_turn.(4).mana_available.mean else 0.0
           in
           let t5_hand =
             if Array.length s.by_turn >= 5 then s.by_turn.(4).cards_in_hand.mean else 0.0
           in
           let cmdr_turn =
             if s.commander_cast_count = 0
             then "n/a"
             else sprintf "%.2f" s.commander_cast_turn.mean
           in
           printf
             "  %-6s | %-27s | %4.1f%% | %4.2f | %7.1f%% | %8s | %7.2f | %7.2f | %7.2f\n"
             seat_name
             (String.prefix s.commander_name 27)
             (s.keep_opening_seven_rate *. 100.0)
             s.mulligans.mean
             (s.commander_cast_rate *. 100.0)
             cmdr_turn
             t3_mana
             t5_mana
             t5_hand)))
;;

let strategies_command =
  Command.basic
    ~summary:"List available pluggable goldfishing strategies"
    (Command.Param.return (fun () ->
       print_endline "Available goldfishing strategies:\n";
       List.iter Strategy.all ~f:(fun (module S : Strategy.STRATEGY) ->
         printf "  %-18s  %s\n" S.name S.description)))
;;

let validate_catalog_command =
  Command.basic
    ~summary:
      "Validate an external sexp card catalog file and optionally audit coverage against a \
       decklist or pod JSON"
    (let%map_open.Command catalog_path = anon ("CATALOG_SEXP" %: Filename_unix.arg_type)
     and pod_file =
       flag
         "--pod-file"
         (optional Filename_unix.arg_type)
         ~doc:"FILE Optional pod JSON to audit for catalog coverage"
     and deck_file =
       flag
         "--deck"
         (optional Filename_unix.arg_type)
         ~doc:"FILE Optional plain-text decklist to audit for catalog coverage"
     in
     fun () ->
       let raw_catalog = load_raw_catalog_or_die catalog_path in
       printf
         "OK: loaded and validated %d cards from %s\n"
         (Quadrille_core.Catalog.size raw_catalog)
         catalog_path;
       if Option.is_some deck_file || Option.is_some pod_file
       then (
         (* Audit using the same basics-aware catalog overlay the simulator uses. *)
         let audit_catalog =
           Quadrille_core.Catalog.merge ~base:Card_db.default_catalog ~overlay:raw_catalog
         in
         Option.iter deck_file ~f:(fun path ->
           let dl = Quadrille_core.Decklist.of_file path |> Or_error.ok_exn in
           let report = Quadrille_core.Catalog.audit_decklist audit_catalog dl in
           print_string ("\n" ^ Quadrille_core.Catalog.Audit_report.to_string report));
         Option.iter pod_file ~f:(fun path ->
           let pod = Quadrille_core.Decklist.Pod.of_file path |> Or_error.ok_exn in
           let report = Quadrille_core.Catalog.audit_pod audit_catalog pod in
           print_string ("\n" ^ Quadrille_core.Catalog.Pod_audit_report.to_string report))))
;;

let command =
  Command.group
    ~summary:"Monte Carlo goldfish simulator for Commander (EDH) decks"
    [ "simulate", simulate_command
    ; "compare", compare_command
    ; "inspect", inspect_command
    ; "audit-pod", audit_pod_command
    ; "strategies", strategies_command
    ; "validate-catalog", validate_catalog_command
    ]
;;

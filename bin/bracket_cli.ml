(** CLI subcommands for [quadrille bracket] — Commander Brackets (1-5) deck & pod
    classifier with optional Monte Carlo goldfish velocity tie-in. *)

open! Core
module Bracket = Quadrille_core.Bracket
open Quadrille_goldfish

let default_catalog_path = "catalogs/edh_staples.sexp"

let fail_cli msg =
  eprintf "Error: %s\n" msg;
  Stdlib.exit 1
;;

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

let resolve_catalog ~catalog_path ~no_catalog =
  if no_catalog && Option.is_some catalog_path
  then fail_cli "cannot specify both --catalog and --no-catalog";
  match catalog_path with
  | Some path ->
    (match Card_db.load_sexp_catalog path with
     | Ok cat -> Some cat
     | Error err -> fail_cli (Error.to_string_hum err))
  | None ->
    if (not no_catalog) && Stdlib.Sys.file_exists default_catalog_path
    then (
      match Card_db.load_sexp_catalog default_catalog_path with
      | Ok cat -> Some cat
      | Error err ->
        eprintf
          "Warning: failed to load default catalog %s: %s\n"
          default_catalog_path
          (Error.to_string_hum err);
        Some Card_db.default_catalog)
    else Some Card_db.default_catalog
;;

let validate_sim_flags ~simulate ~num_games ~turn_limit ~domains =
  if simulate
  then (
    if num_games < 1 then fail_cli "-n/--games must be >= 1";
    if turn_limit < 1 then fail_cli "-t/--turns must be >= 1";
    if domains < 1 then fail_cli "--domains must be >= 1")
;;

let print_report ~json_out ~sexp_out (report : Bracket.Report.t) =
  if json_out && sexp_out then fail_cli "cannot specify both --json and --sexp";
  if json_out
  then
    print_endline (Yojson.Safe.pretty_to_string (Bracket.Report.yojson_of_t report))
  else if sexp_out
  then print_s [%sexp (report : Bracket.Report.t)]
  else print_string (Bracket.Report.to_string report)
;;

let check_command =
  Command.basic
    ~summary:
      "Classify a Commander deck (.txt or --pod-file) into Commander Brackets 1-5"
    (let%map_open.Command deck_path =
       anon (maybe ("DECK_FILE" %: Filename_unix.arg_type))
     and pod_file =
       flag
         "--pod-file"
         (optional Filename_unix.arg_type)
         ~aliases:[ "-pod-file" ]
         ~doc:
           "FILE Load deck directly from a multi-seat pod JSON (e.g. \
            data/playgroup_pod.json)"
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
     and catalog_path =
       flag
         "--catalog"
         (optional Filename_unix.arg_type)
         ~doc:
           "FILE Sexp card catalog (defaults to catalogs/edh_staples.sexp when present)"
     and no_catalog =
       flag
         "--no-catalog"
         no_arg
         ~doc:" Disable automatic loading of catalogs/edh_staples.sexp"
     and simulate =
       flag
         "--simulate"
         no_arg
         ~doc:
           " Run a Monte Carlo goldfish pass to include mana velocity and detected \
            combo-assembly clock"
     and num_games =
       flag
         "-n"
         (optional_with_default Bracket_eval.default_sim_config.num_games int)
         ~aliases:[ "--games" ]
         ~doc:"INT Games to simulate when --simulate is set (default: 500)"
     and turn_limit =
       flag
         "-t"
         (optional_with_default Bracket_eval.default_sim_config.turn_limit int)
         ~aliases:[ "--turns" ]
         ~doc:"INT Turns per game when --simulate is set (default: 8)"
     and base_seed =
       flag
         "--seed"
         (optional_with_default Bracket_eval.default_sim_config.base_seed int)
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
     and json_out = flag "--json" no_arg ~doc:" Print machine-readable JSON report"
     and sexp_out = flag "--sexp" no_arg ~doc:" Print raw S-expression report" in
     fun () ->
       if json_out && sexp_out then fail_cli "cannot specify both --json and --sexp";
       validate_sim_flags ~simulate ~num_games ~turn_limit ~domains;
       let decklist =
         match deck_path, pod_file with
         | Some _, Some _ ->
           fail_cli "Specify either a positional DECK_FILE or --pod-file, not both"
         | None, None ->
           fail_cli "Must specify either a positional DECK_FILE or --pod-file FILE"
         | Some path, None ->
           if Option.is_some seat || Option.is_some commander
           then fail_cli "--seat and --commander flags can only be used with --pod-file";
           (match Quadrille_core.Decklist.of_file path with
            | Ok dl -> dl
            | Error err -> fail_cli (Error.to_string_hum err))
         | None, Some pod_path ->
           (match Quadrille_core.Decklist.Pod.of_file pod_path with
            | Error err -> fail_cli (Error.to_string_hum err)
            | Ok pod ->
              (match Quadrille_core.Decklist.Pod.select pod ?seat ?commander () with
               | Ok selected -> selected.deck
               | Error err -> fail_cli (Error.to_string_hum err)))
       in
       let catalog = resolve_catalog ~catalog_path ~no_catalog in
       let sim_config =
         { Bracket_eval.default_sim_config with num_games; turn_limit; base_seed; domains }
       in
       let report =
         if simulate
         then (
           match
             Bracket_eval.evaluate_decklist
               ?catalog
               ~simulate:true
               ~sim_config
               ~strategy
               decklist
           with
           | Ok r -> r
           | Error err -> fail_cli (Error.to_string_hum err))
         else Bracket.evaluate_decklist ?catalog decklist
       in
       print_report ~json_out ~sexp_out report)
;;

let pod_command =
  Command.basic
    ~summary:"Rank every seat in a multi-seat pod JSON and report pod bracket balance"
    (let%map_open.Command pod_path =
       anon
         (maybe_with_default
            "data/playgroup_pod.json"
            ("POD_JSON" %: Filename_unix.arg_type))
     and catalog_path =
       flag
         "--catalog"
         (optional Filename_unix.arg_type)
         ~doc:
           "FILE Sexp card catalog (defaults to catalogs/edh_staples.sexp when present)"
     and no_catalog =
       flag
         "--no-catalog"
         no_arg
         ~doc:" Disable automatic loading of catalogs/edh_staples.sexp"
     and simulate =
       flag
         "--simulate"
         no_arg
         ~doc:" Include Monte Carlo goldfish velocity metrics for every seat"
     and num_games =
       flag
         "-n"
         (optional_with_default Bracket_eval.default_sim_config.num_games int)
         ~aliases:[ "--games" ]
         ~doc:"INT Games per seat when --simulate is set (default: 500)"
     and turn_limit =
       flag
         "-t"
         (optional_with_default Bracket_eval.default_sim_config.turn_limit int)
         ~aliases:[ "--turns" ]
         ~doc:"INT Turns per game when --simulate is set (default: 8)"
     and base_seed =
       flag
         "--seed"
         (optional_with_default Bracket_eval.default_sim_config.base_seed int)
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
     and verbose =
       flag "-v" no_arg ~aliases:[ "--verbose" ] ~doc:" Print full per-seat bracket reports"
     and json_out = flag "--json" no_arg ~doc:" Print machine-readable JSON array"
     and sexp_out = flag "--sexp" no_arg ~doc:" Print raw S-expression list" in
     fun () ->
       if json_out && sexp_out then fail_cli "cannot specify both --json and --sexp";
       validate_sim_flags ~simulate ~num_games ~turn_limit ~domains;
       let catalog = resolve_catalog ~catalog_path ~no_catalog in
       let pod =
         match Quadrille_core.Decklist.Pod.of_file pod_path with
         | Ok p -> p
         | Error err -> fail_cli (Error.to_string_hum err)
       in
       let sim_config =
         { Bracket_eval.default_sim_config with num_games; turn_limit; base_seed; domains }
       in
       let reports =
         List.map pod ~f:(fun (seat : Quadrille_core.Decklist.Pod_seat.t) ->
           let report =
             if simulate
             then (
               match
                 Bracket_eval.evaluate_decklist
                   ?catalog
                   ~simulate:true
                   ~sim_config
                   ~strategy
                   seat.deck
               with
               | Ok r -> r
               | Error err -> fail_cli (Error.to_string_hum err))
             else Bracket.evaluate_decklist ?catalog seat.deck
           in
           seat.seat_name, report)
       in
       if json_out
       then (
         let json =
           `List
             (List.map reports ~f:(fun (seat_name, r) ->
                `Assoc
                  [ "seat", `String seat_name
                  ; "report", Bracket.Report.yojson_of_t r
                  ]))
         in
         print_endline (Yojson.Safe.pretty_to_string json))
       else if sexp_out
       then print_s [%sexp (reports : (string * Bracket.Report.t) list)]
       else (
         printf "Commander Brackets Pod Audit (%s)\n" pod_path;
         printf "Ruleset: %s\n\n" Bracket.rules_version;
         print_endline
           "  Seat   | Deck                             | Est  | Floor | Score | GC | PFM | MLD | ET | Combos | AvgCMC";
         print_endline
           "  -------+----------------------------------+------+-------+-------+----+-----+-----+----+--------+-------";
         List.iter reports ~f:(fun (seat_name, r) ->
           printf
             "  %-6s | %-32s | %-4s | %-5s | %5.1f | %2d | %3d | %3d | %2d | %6d | %6.2f\n"
             seat_name
             (String.prefix r.deck_name 32)
             (Bracket.Tier.short_label r.estimated_bracket)
             (Bracket.Tier.short_label r.minimum_bracket)
             r.power_score
             (List.length r.game_changers)
             (List.length r.permanent_fast_mana_game_changers)
             (List.length r.mass_land_denial)
             (List.length r.extra_turns)
             (List.length r.two_card_combos)
             r.metrics.avg_nonland_cmc);
         let tiers = List.map reports ~f:(fun (_, r) -> Bracket.Tier.to_int r.estimated_bracket) in
         (match List.min_elt tiers ~compare:Int.compare, List.max_elt tiers ~compare:Int.compare with
          | Some lo, Some hi ->
            if lo = hi
            then printf "\nPod Balance: Evenly matched (all seats estimated Bracket %d).\n" lo
            else
              printf
                "\nPod Balance: Spread from Bracket %d to Bracket %d (%d-tier gap).\n"
                lo
                hi
                (hi - lo)
          | _ -> ());
         if verbose
         then
           List.iter reports ~f:(fun (seat_name, r) ->
             printf "\n--- %s ---\n%s" seat_name (Bracket.Report.to_string r))))
;;

let rules_command =
  Command.basic
    ~summary:"Print codified Commander Brackets rules and the official Game Changers list"
    (Command.Param.return (fun () -> print_string (Bracket.format_rules_reference ())))
;;

let command =
  Command.group
    ~summary:"Commander Brackets (1-5) deck classifier and rules reference"
    [ "check", check_command
    ; "pod", pod_command
    ; "rules", rules_command
    ]
;;

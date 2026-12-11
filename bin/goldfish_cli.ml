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

let load_catalog = function
  | None -> None
  | Some path -> Some (Card_db.load_sexp_catalog path |> Or_error.ok_exn)
;;

let load_deck ?catalog path =
  let deck = Deck.of_file ?catalog path |> Or_error.ok_exn in
  List.iter deck.warnings ~f:(fun w -> eprintf "Warning (%s): %s\n" path w);
  deck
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
      ~doc:"FILE Optional sexp card catalog file to overlay onto built-in staples"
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
  config, catalog_path
;;

let simulate_command =
  Command.basic
    ~summary:"Run N seeded Monte Carlo games for a Commander deck"
    (let%map_open.Command deck_path = anon ("DECK_FILE" %: Filename_unix.arg_type)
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
     and config, catalog_path = common_sim_flags in
     fun () ->
       let catalog = load_catalog catalog_path in
       let deck = load_deck ?catalog deck_path in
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
     and config, catalog_path = common_sim_flags in
     fun () ->
       let pos_a, pos_b =
         match pos_decks with
         | [] -> None, None
         | [ a ] -> Some a, None
         | [ a; b ] -> Some a, Some b
         | _ -> failwith "compare accepts at most 2 positional deck files"
       in
       let path_a =
         match Option.first_some flag_deck_a pos_a with
         | Some p -> p
         | None -> failwith "compare requires DECK_A (positional or --deck-a)"
       in
       let path_b = Option.first_some flag_deck_b pos_b |> Option.value ~default:path_a in
       let default_strat : (module Strategy.STRATEGY) = (module Strategy.Greedy_curve) in
       let strat_a =
         Option.first_some strategy_a strategy_both |> Option.value ~default:default_strat
       in
       let strat_b =
         Option.first_some strategy_b strategy_both |> Option.value ~default:strat_a
       in
       let catalog = load_catalog catalog_path in
       let deck_a = load_deck ?catalog path_a in
       let deck_b =
         if String.equal path_a path_b then deck_a else load_deck ?catalog path_b
       in
       let sum_a = Simulator.simulate ~strategy:strat_a ~config deck_a in
       let sum_b = Simulator.simulate ~strategy:strat_b ~config deck_b in
       print_string (Stats.format_comparison sum_a sum_b))
;;

let inspect_command =
  Command.basic
    ~summary:"Parse, validate, and summarize a Commander decklist"
    (let%map_open.Command deck_path = anon ("DECK_FILE" %: Filename_unix.arg_type)
     and catalog_path =
       flag
         "--catalog"
         (optional Filename_unix.arg_type)
         ~doc:"FILE Optional sexp card catalog file"
     in
     fun () ->
       let catalog = load_catalog catalog_path in
       let deck = load_deck ?catalog deck_path in
       let issues = Deck.validate deck in
       let sum = Deck.summarize deck in
       printf "Deck: %s (%d cards)\n" deck.name sum.total;
       printf "Commander: %s\n" (Card.to_string deck.commander);
       let id_str =
         match Card.color_identity deck.commander with
         | [] -> "Colorless"
         | cs ->
           List.map cs ~f:(fun c -> Char.to_string (Mana.Color.to_char c)) |> String.concat
       in
       printf "Color Identity: %s\n\n" id_str;
       printf "Breakdown:\n";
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
    ~summary:"Validate an external sexp card catalog file against Card.t_of_sexp"
    (let%map_open.Command catalog_path = anon ("CATALOG_SEXP" %: Filename_unix.arg_type) in
     fun () ->
       let cards = Sexp.load_sexps_conv_exn catalog_path Card.t_of_sexp in
       printf "OK: loaded and validated %d cards from %s\n" (List.length cards) catalog_path)
;;

let command =
  Command.group
    ~summary:"Monte Carlo goldfish simulator for Commander (EDH) decks"
    [ "simulate", simulate_command
    ; "compare", compare_command
    ; "inspect", inspect_command
    ; "strategies", strategies_command
    ; "validate-catalog", validate_catalog_command
    ]
;;

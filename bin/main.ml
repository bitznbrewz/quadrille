(** Quadrille unified CLI: Fourtop 4-player pod simulator + Monte Carlo goldfish simulator. *)

open! Core

let () =
  Command_unix.run
    (Command.group
       ~summary:
         "Quadrille — deterministic OCaml Commander rules engine, goldfish simulator, and \
          4-player multi-agent pod simulator"
       [ "pod", Pod_cli.command
       ; "goldfish", Goldfish_cli.command
       ; "bracket", Bracket_cli.command
       ; "refine", Refine_cli.command
       ; "table", Table_cli.command
       ])
;;

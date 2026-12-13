(** Commander Bracket evaluation integrated with [Quadrille_goldfish]'s
    Monte Carlo simulator.

    Combines [Quadrille_core.Bracket]'s codified rules and static heuristics
    with optional seeded goldfishing (measuring Turn-3 / Turn-5 mana velocity,
    mulligan consistency, commander cast timing, and assembly speed of any
    detected 2-card infinite combos). *)

open! Core

val default_sim_config : Simulator.config

(** Extract [Quadrille_core.Bracket.Velocity_metrics.t] from a finished
    Monte Carlo simulation summary. [combo_goal_names] identifies goal names
    corresponding to detected 2-card combos. *)
val velocity_of_simulation
  :  ?combo_goal_names:string list
  -> Stats.Simulation_summary.t
  -> Quadrille_core.Bracket.Velocity_metrics.t

(** Evaluate a resolved [Deck.t]. When [~simulate:true], runs a Monte Carlo
    goldfish pass (automatically injecting any detected 2-card combos as combo
    goals so tutors prioritize them) and feeds the resulting velocity metrics
    into [Quadrille_core.Bracket.evaluate_cards]. *)
val evaluate_deck
  :  ?catalog:Quadrille_core.Catalog.t
  -> ?simulate:bool
  -> ?sim_config:Simulator.config
  -> ?strategy:(module Strategy.STRATEGY)
  -> ?oracle_by_name:string String.Map.t
  -> Deck.t
  -> Quadrille_core.Bracket.Report.t

(** Convenience wrapper starting from a parsed [Quadrille_core.Decklist.t]
    (preserving any embedded [Card_metadata.t] oracle text from pod JSONs). *)
val evaluate_decklist
  :  ?catalog:Quadrille_core.Catalog.t
  -> ?simulate:bool
  -> ?sim_config:Simulator.config
  -> ?strategy:(module Strategy.STRATEGY)
  -> Quadrille_core.Decklist.t
  -> Quadrille_core.Bracket.Report.t Or_error.t

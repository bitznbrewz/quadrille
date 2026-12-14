(** Monte Carlo simulation engine with reproducible per-game seeding, custom goal
    predicates, and optional OCaml 5 Domain parallelism. *)

open! Core

module Combo_zone : sig
  type t =
    | In_hand_or_play
    | On_battlefield
  [@@deriving sexp, compare, equal]
end

type goal_predicate =
  { name : string
  ; check : Game_state.t -> bool @@ portable
  }

(** Return the registered combo card-name slots associated with a combo goal predicate
    (empty for non-combo predicates). *)
val combo_slots_of_goal : goal_predicate -> string list list

type config =
  { num_games : int
  ; turn_limit : int
  ; base_seed : int
  ; starting_life : int
  ; free_first_mulligan : bool
  ; max_mulligans : int
  ; draw_on_turn_one : bool
  ; domains : int
  ; goals : goal_predicate list
  }

val default_config : config

(** {2 Built-in goal predicates} *)

val goal_commander_cast : goal_predicate
val goal_mana_threshold : int -> goal_predicate @@ portable
val goal_lands_threshold : int -> goal_predicate @@ portable
val goal_hand_size : int -> goal_predicate @@ portable
val goal_permanents : int -> goal_predicate @@ portable

(** Construct a combo-assembly predicate where each inner list represents an OR-group of
    interchangeable card names and the outer list is an AND over distinct card slots.
    Automatically registers the slots for combo-aware tutoring. *)
val goal_combo
  :  ?name:string
  -> zone:[ `In_hand_or_play | `On_battlefield ]
  -> string list list
  -> goal_predicate

(** Parse a CLI goal specification such as ["commander"], ["mana:6"], ["lands:5"],
    ["hand:7"], ["permanents:8"], ["combo:A+B|C"], ["combo-in-play:A+B"], or
    ["combo[label]:A+B"]. *)
val parse_goal_spec : string -> goal_predicate Or_error.t

(** {2 Simulation runners} *)

(** Run a single seeded solitaire goldfish game and return its per-turn record. *)
val run_single_game
  :  (module Strategy.STRATEGY)
  -> config
  -> Deck.t
  -> seed:int
  -> Stats.Game_record.t

(** Run [config.num_games] deterministically seeded games (optionally sharded across
    [config.domains] OCaml 5 domains). *)
val run_games
  :  strategy:(module Strategy.STRATEGY)
  -> config:config
  -> Deck.t
  -> Stats.Game_record.t array

(** Run a Monte Carlo batch and aggregate all records into a [Stats.Simulation_summary.t]. *)
val simulate
  :  strategy:(module Strategy.STRATEGY)
  -> ?config:config
  -> Deck.t
  -> Stats.Simulation_summary.t

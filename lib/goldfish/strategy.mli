(** Pluggable goldfishing strategies via the [STRATEGY] module signature. *)

open! Core

type cast_target =
  | From_hand of int
  | From_command_zone of int
[@@deriving sexp, compare, equal]

type action =
  | Cast of cast_target
  | Hold_mana of int
  | Pass
[@@deriving sexp, compare, equal]

module type STRATEGY = sig @@ portable
  val name : string
  val description : string

  val decide_mulligan
    :  mulligans_taken:int
    -> hand:Card.t list
    -> commander:Card.t
    -> bool

  val choose_bottom_cards : count:int -> hand:Card.t list -> commander:Card.t -> int list
  val choose_land_drop : Game_state.t -> int option

  val choose_cast
    :  Game_state.t
    -> available_mana:Mana.Pool.t
    -> playable_hand:(int * Card.t) list
    -> playable_command_zone:(int * Card.t) list
    -> action
end

(** Plays on curve: keeps balanced 2-5 land hands and casts the highest-CMC playable spell
    each turn. *)
module Greedy_curve : STRATEGY

(** Prioritizes mana acceleration: uses the free mulligan to hunt for ramp, then deploys
    rocks/dorks/land-ramp before threats. *)
module Ramp_first : STRATEGY

(** Tempo/control style: reserves mana for instant-speed interaction
    (counterspells/removal/protection) from turn 2 onward. *)
module Hold_interaction : STRATEGY

(** All registered built-in strategies. *)
val all : (module STRATEGY) list

(** Case-insensitive strategy lookup by [STRATEGY.name]. *)
val find_by_name : string -> (module STRATEGY) option

(** Names of all registered built-in strategies. *)
val available_names : unit -> string list

open! Core
open Quadrille_protocol

module Persona : sig
  type t =
    | Politician
    | Aggro_police
    | Stack_watcher
    | Ramp_value
  [@@deriving sexp, compare, equal, enumerate]

  val of_string : string -> t option
  val to_string : t -> string
  val system_prompt_blurb : t -> string
end

(** Map a persona to its typed heuristic policy parameters. *)
val policy_params_of_persona : Persona.t -> Bot_planner.Policy_params.t

(** Pure, synchronous, deterministic tactical decision function.
    Exposed directly so Phase 3 SO-ISMCTS rollouts can step [Cr_engine] at
    full speed without [Async.Deferred] overhead. Pass
    [~use_analytical_risk:false] inside MCTS rollouts to prevent double-counting
    opponent interaction risk already modeled by determinized hands. *)
val decide_sync
  :  ?use_analytical_risk:bool
  -> ?fast_combat:bool
  -> persona:Persona.t
  -> ledger:Table_talk.Social_ledger.t
  -> view:View.Seat_view.t
  -> prompt:Action.Prompt_kind.t
  -> retry_error:string option
  -> unit
  -> Action.t

(** Fast deterministic Commander baseline pilot with table-talk persona and
    private social/threat tracking. *)
val create
  :  ?name:string
  -> ?initial_ledger:Table_talk.Social_ledger.t
  -> persona:Persona.t
  -> unit
  -> Seat_agent.t

(** Deterministic Commander London Mulligan decision (CR 103.4–103.5c) backed by
    [Bot_mulligan] Monte Carlo 4-turn goldfish rollouts (evaluating color fixing,
    fast mana, curve development, and optimal bottom subsets via Common Random Numbers). *)
val decide_opening_hand
  :  ?known_deck:Card.Oracle_card.t list
  -> ?bottomed_cards:Card.Oracle_card.t list
  -> ?next_mulligan_free:bool
  -> View.Seat_view.t
  -> mulligans_taken:int
  -> bottom_if_keep:int
  -> can_mulligan:bool
  -> hand_card_ids:Ids.Card_instance_id.t list
  -> [ `Keep_or_mull | `Bottom of int ]
  -> Action.t

module For_testing : sig
  (** Same as [create], also returning a read-only accessor for the agent's
      internal [Social_ledger.t] reference. *)
  val create_with_ledger_inspector
    :  ?name:string
    -> ?initial_ledger:Table_talk.Social_ledger.t
    -> persona:Persona.t
    -> unit
    -> Seat_agent.t * (unit -> Table_talk.Social_ledger.t option)
end

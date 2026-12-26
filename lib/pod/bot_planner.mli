open! Core
open Quadrille_protocol

(** Main-phase turn sequencing (0/1 mana knapsack + DAG ordering), generic instant-speed
    mana reservation, stack/removal priority scoring, and structured [Choose_options]
    evaluation. Pure and synchronous. *)

module Policy_params : sig
  type t =
    { counterspell_threshold : float
    ; hold_interaction_weight : float
    ; commander_priority_bonus : float
    ; ramp_priority_bonus : float
    ; aggression : float
    ; crackback_caution : float
    ; use_analytical_risk : bool
    }
  [@@deriving sexp, compare, equal]

  val default : t
end

(** Compute the mana reservation (colored pips + total mana) for the best reactive
    instant-speed spell currently in [view.my_hand]. *)
val reactive_mana_reservation : View.Seat_view.t -> int * Card.Color.t list

(** Returns [true] for strictly self-sabotaging or no-op priority choices (countering your
    own non-copy stack spell, targeting your own permanent/face with removal or burn,
    voluntary mana activations, or activated X-abilities with insufficient mana for
    [X >= 1]). Shared by both [Bot_planner] and [Bot_ismcts]. *)
val is_dominated_priority_choice : View.Seat_view.t -> Action.Legal_choice.t -> bool

(** Score every legal priority choice and return the best [Action.t], consulting
    [Bot_state_eval], [Bot_politics], multi-spell main-phase knapsack/sequencing, and
    generic instant-speed mana reservation. *)
val choose_priority_action
  :  ?params:Policy_params.t
  -> View.Seat_view.t
  -> ledger:Table_talk.Social_ledger.t
  -> choices:Action.Legal_choice.t list
  -> Action.t

(** Score and select indices for [Action.Prompt_kind.Choose_options] prompts (tax payments
    such as Smothering Tithe / Rhystic Study, discards, scry / surveil, library
    search/tutors, sacrifices, and modal spells). *)
val choose_options
  :  View.Seat_view.t
  -> header:string
  -> min_choices:int
  -> max_choices:int
  -> options:string list
  -> int list

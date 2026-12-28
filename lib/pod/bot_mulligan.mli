open! Core
open Quadrille_protocol

(** Deterministic Monte Carlo London Mulligan evaluator (CR 103.4–103.5c). Uses Common
    Random Numbers ([Splittable_random]) across 4-turn solitaire goldfish rollouts backed
    by the authoritative [Quadrille_rules.Cr_mana.solve_payment] solver and [Cr_card_dsl]
    mana definitions (supporting chained Signet activations, leftover floating mana,
    Filter lands, enters-tapped lands, and colorless-commander Command Tower / Arcane
    Signet restrictions). Used directly in Rules-mode VTT opening rounds. *)

module Config : sig
  type t =
    { keep_rollouts : int
    ; mull_samples : int
    ; rollouts_per_mull_sample : int
    ; max_mulligans : int
    }
  [@@deriving sexp, compare, equal]

  val default : t
end

module Hand_evaluation : sig
  type t =
    { keep_ev : float
    ; best_bottom_indices : int list
    ; expected_mull_ev : float
    ; should_keep : bool
    }
  [@@deriving sexp, compare, equal]
end

(** Steppable deterministic mulligan evaluation session so Async servers (e.g.
    [Rules_session]) can yield to the scheduler between small sample batches without
    blocking unrelated rooms. Produces bit-identical results to [evaluate_opening_hand]
    and [decide_opening_hand]. *)
module Session : sig
  type t

  val create
    :  ?config:Config.t
    -> ?known_deck:Card.Oracle_card.t list
    -> ?bottomed_cards:Card.Oracle_card.t list
    -> ?next_mulligan_free:bool
    -> View.Seat_view.t
    -> mulligans_taken:int
    -> bottom_if_keep:int
    -> can_mulligan:bool
    -> hand_card_ids:Ids.Card_instance_id.t list
    -> t

  val is_done : t -> bool
  val step_batch : t -> max_samples:int -> unit
  val finish_evaluation : t -> Hand_evaluation.t
  val finish_action : t -> [ `Keep_or_mull | `Bottom of int ] -> Action.t
end

(** Evaluate an opening hand via paired Monte Carlo 4-turn goldfish rollouts. When
    [known_deck] (the bot's own mainboard) is supplied, samples keep draws from the exact
    remaining library (subtracting cards in hand and any previously [bottomed_cards],
    while mulligan samples draw from the full shuffled deck); otherwise constructs a
    color-identity-matched (including colorless) 99-card Commander deck prior. Strictly
    deterministic and hidden-information safe. *)
val evaluate_opening_hand
  :  ?config:Config.t
  -> ?known_deck:Card.Oracle_card.t list
  -> ?bottomed_cards:Card.Oracle_card.t list
  -> ?next_mulligan_free:bool
  -> View.Seat_view.t
  -> mulligans_taken:int
  -> bottom_if_keep:int
  -> can_mulligan:bool
  -> hand_card_ids:Ids.Card_instance_id.t list
  -> Hand_evaluation.t

(** Return the exact [Action.t] ([Choose_option_indices [0]] to keep, [[1]] to mulligan,
    or sorted bottom indices for [`Bottom n]). *)
val decide_opening_hand
  :  ?config:Config.t
  -> ?known_deck:Card.Oracle_card.t list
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
  (** Direct mana-payment solver check on a set of untapped, non-sick oracle mana sources
      (with optional commander color identity for Command Tower / Arcane Signet), backed
      by [Cr_mana.solve_payment] and [Cr_card_dsl]. *)
  val can_pay_from_oracles
    :  ?commander_identity:Card.Color.Set.t
    -> Card.Oracle_card.t list
    -> Card.Mana_cost.t
    -> bool

  (** Compare [Bot_mulligan]'s internal payment solver against direct
      [Cr_mana.solve_payment]: returns [(fast_ids, ref_ids, fast_followup, ref_followup)]
      for paying [cost] and optionally checking whether [followup] remains payable from
      the untapped sources and leftover pool. *)
  val check_payment_equivalence
    :  ?commander_identity:Card.Color.Set.t
    -> ?followup:Card.Mana_cost.t
    -> Card.Oracle_card.t list
    -> Card.Mana_cost.t
    -> int list option * int list option * bool * bool

  (** Return [(prio_hand, mana_colors, has_mana_source)] for [o] with optional
      [deck_lands] for fetch-land target resolution. *)
  val card_info_summary
    :  ?commander_identity:Card.Color.Set.t
    -> ?deck_lands:Card.Oracle_card.t list
    -> Card.Oracle_card.t
    -> int * Card.Color.t list * bool

  (** Evaluate whether [o] enters tapped in the opening mulligan simulator. *)
  val land_enters_tapped
    :  controlled_lands:int
    -> controlled_basic_types:Quadrille_rules.Cr_types.Basic_land_type.t list
    -> controlled_basic_land_count:int
    -> num_alive_opponents:int
    -> turn:int
    -> ?deck_lands:Card.Oracle_card.t list
    -> Card.Oracle_card.t
    -> bool
end

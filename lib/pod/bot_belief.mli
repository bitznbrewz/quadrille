open! Core
open Quadrille_protocol

(** Hidden-information-safe Bayesian opponent interaction belief model. Reads strictly
    from [View.Seat_view.t] (public zones, authoritative [open_mana_sources],
    [floating_mana], hand/library counts, [graveyard_top_cards],
    [privately_revealed_to_me], and [revealed_card_zones]) — never inspects hidden
    opponent zones.

    Unprojected exile and deep graveyard entries beyond [graveyard_top_cards] are
    marginalized by evaluating hypergeometric draws against the full residual prior
    population ([max unseen_population residual_prior_count]), avoiding rounding
    discontinuities and artificial late-game certainty.

    Dual role across phases:
    - Phase 2 (Heuristic & Sandbox VTT): provides analytical [play_around_adjustment] for
      wipe overextension and counterspell baiting (gated by [use_analytical_risk]).
    - Phase 3 (Rules-mode SO-ISMCTS): provides per-opponent [inferred_colors], zone-tagged
      reveals ([revealed_hand_cards], [revealed_library_top], [revealed_library_other]),
      and conditioned Bayesian [unseen_role_weights] to guide determinized hand/library
      sampling while disabling analytical risk to prevent double-counting. *)

module Opponent_belief : sig
  type t =
    { seat : Seat.t
    ; alive : bool
    ; inferred_colors : Card.Color.Set.t
    ; open_mana_sources : int
    ; open_blue_sources : int
    ; total_mana_sources : int
    ; unknown_hand_count : int
    ; revealed_hand_cards : View.Hand_card_view.t list
    ; revealed_library_top : View.Hand_card_view.t option
    ; revealed_library_other : View.Hand_card_view.t list
    ; p_counterspell : float
    ; p_instant_removal : float
    ; p_board_wipe_next_turn : float
    ; unseen_role_weights : (Bot_state_eval.Card_role.t * float) list
    }
  [@@deriving sexp, compare, equal]
end

module Table_belief : sig
  type t =
    { for_seat : Seat.t
    ; opponents : Opponent_belief.t Seat.Map.t
    ; max_counterspell_prob : float
    ; max_instant_removal_prob : float
    ; max_board_wipe_prob : float
    }
  [@@deriving sexp, compare, equal]
end

(** Convert an oracle card into an authoritative [Quadrille_rules.Cr_mana.Mana_source.t]
    using structured [Cr_card_dsl] definitions whenever registered (so catalog-loaded
    cards with empty oracle text, Signets, Filter lands, and colorless-commander Command
    Tower / Arcane Signet restrictions match [Cr_engine] exactly). *)
val mana_source_of_oracle
  :  source_id:Ids.Card_instance_id.t
  -> commander_identity:Card.Color.Set.t
  -> has_commander:bool
  -> Card.Oracle_card.t
  -> Quadrille_rules.Cr_mana.Mana_source.t option

(** Whether a land enters tapped according to its full [Cr_card_dsl.Land_etb_condition.t]
    evaluated in the given board context (fastlands, crowdlands, checklands, shocklands,
    etc.) or fallback oracle text. *)
val enters_tapped_in_context
  :  controlled_lands:int
  -> controlled_basic_types:Quadrille_rules.Cr_types.Basic_land_type.t list
  -> controlled_basic_land_count:int
  -> num_alive_opponents:int
  -> turn:int
  -> life:int
  -> Card.Oracle_card.t
  -> bool

(** Exact hypergeometric probability [P(X >= 1)] when drawing [draws] cards without
    replacement from [population] containing [successes] hits. *)
val hypergeometric_at_least_one : population:int -> successes:int -> draws:int -> float

(** Infer per-opponent interaction probabilities and unseen role distributions from
    [view]. Pure, synchronous, and strictly deterministic. *)
val infer : View.Seat_view.t -> Table_belief.t

(** Analytical play-around score adjustment for Phase 1/2 heuristic mode (discounts
    overextending extra vanilla creatures into likely board wipes and nudges leading with
    cheaper bait spells before jamming high-MV threats into likely open counterspells).
    Bypass in Phase 3 SO-ISMCTS to avoid double-counting. *)
val play_around_adjustment
  :  Table_belief.t
  -> View.Seat_view.t
  -> choices:Action.Legal_choice.t list
  -> Action.Legal_choice.t
  -> float

module For_testing : sig
  val role_of_stack_spell
    :  ?overloaded:bool
    -> Quadrille_rules.Cr_card_dsl.Card_def.t
    -> Bot_state_eval.Card_role.t
end

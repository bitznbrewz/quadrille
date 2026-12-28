open! Core
open Quadrille_protocol

(** Semantic permanent, stack, and 4-player [Max^n] board-state evaluation. Pure,
    synchronous, deterministic, and independent of [Social_ledger] or hidden-information
    risk discounts so Phase 2 belief priors and Phase 3 SO-ISMCTS leaf evaluations compose
    cleanly without double-counting. *)

module Card_role : sig
  type t =
    | Land
    | Mana_ramp
    | Card_draw
    | Board_wipe
    | Spot_removal
    | Counterspell
    | Direct_burn
    | Combat_pump
    | Creature_threat
    | Noncreature_engine
    | Utility
  [@@deriving sexp, compare, equal]

  (** Typed role classification from a registered [Cr_card_dsl.Card_def.t]. When
      [~overloaded:true], classifies the card's [Overload] alternate effect instead of its
      base spell effect. *)
  val classify_card_def
    :  ?overloaded:bool
    -> is_creature:bool
    -> is_land:bool
    -> is_permanent:bool
    -> Quadrille_rules.Cr_card_dsl.Card_def.t
    -> t

  val classify_oracle : Card.Oracle_card.t -> t

  (** Classify a concrete [Cast_spell] priority choice, distinguishing base casts from
      overloaded casts (e.g., [Cyclonic Rift] vs [Cyclonic Rift \[Overload\]]). *)
  val classify_cast_choice
    :  oracle:Card.Oracle_card.t option
    -> card_name:string
    -> t

  (** If [oracle] is registered with an [Overload] alternate cost whose overloaded effect
      is a [Board_wipe] (e.g., Cyclonic Rift, Damn), returns that overload mana cost. *)
  val overload_wipe_cost : Card.Oracle_card.t -> Quadrille_rules.Cr_types.Cr_mana_cost.t option
end

(** Evaluated combat capabilities and blocking restrictions extracted from
    [Card.Permanent_view.t], including keywords not carried by protocol [Card.Keyword.t]
    (double strike, menace, horsemanship, unblockable). *)
module Combat_abilities : sig
  type t =
    { flying : bool
    ; reach : bool
    ; first_strike : bool
    ; double_strike : bool
    ; deathtouch : bool
    ; trample : bool
    ; lifelink : bool
    ; vigilance : bool
    ; indestructible : bool
    ; menace : bool
    ; horsemanship : bool
    ; cant_be_blocked : bool
    }
  [@@deriving sexp, compare, equal]

  val of_permanent : Card.Permanent_view.t -> t
end

(** Structural threat score of a single battlefield permanent from the perspective of
    [view] (higher = more threatening to opponents). Uses [Oracle_card.t],
    [Effect_spec.t], keywords, commander-damage proximity, and semantic oracle-text
    signals (combo engines, life-threshold payoffs, tax/draw engines) with zero card-name
    string matching. *)
val permanent_threat_value : View.Seat_view.t -> Card.Permanent_view.t -> float

(** Structural threat score of a stack item (higher = more urgent to counter or respond
    to). Accounts for alternate win conditions, library exile/tutor combo enablers, board
    wipes weighted by relative creature advantage, spot removal targeting our permanents,
    burn targeting us, and low-impact cantrips/lifegain. *)
val stack_item_threat_value : View.Seat_view.t -> View.Stack_entry_view.t -> float

(** Total generic mana tax per attacking creature imposed by [defender]'s battlefield
    permanents (including fixed taxes like Propaganda/Ghostly Prison and dynamic
    enchantment-count taxes like Sphere of Safety). *)
val attack_tax_per_attacker : View.Seat_view.t -> defender:Seat.t -> int

(** 4-player [Max^n] win-probability vector across all seats (sums to [1.0] over alive
    seats; dead seats receive [0.0]). Serves as both the anti- kingmaking leader detector
    in Phase 1 and the raw leaf evaluator for Phase 3 truncated SO-ISMCTS. *)
val win_probabilities : ?temperature:float -> View.Seat_view.t -> float Seat.Map.t

(** Highest-strength alive opponent according to [seat_strength]. *)
val leader_opponent : View.Seat_view.t -> Seat.t option

(** Maximum commander combat damage already dealt to [defender] by a specific commander
    owned by [commander_owner]. *)
val commander_damage_taken
  :  View.Seat_view.t
  -> defender:Seat.t
  -> commander_owner:Seat.t
  -> commander_name:string
  -> int

open! Core
open Quadrille_protocol
open Quadrille_rules

(** Hidden-information-safe determinizer for Phase 3 SO-ISMCTS on [Cr_engine].

    Uses strictly public/private information in [View.Seat_view.t] and the Phase 2
    Bayesian [Bot_belief.Table_belief.t] to sample plausible, [Cr_card_dsl]-compiled
    [Cr_engine] cards for each opponent's unrevealed hand and library, respecting inferred
    color identities (CR 903.4), conditioned [unseen_role_weights], and singleton
    non-basic card deduplication against all already-seen zones (battlefield, stack,
    graveyard, command zone, and reveals).

    Delegates actual engine state cloning and hidden-zone scrubbing to
    [Cr_engine.determinize_for_seat], guaranteeing that two engine states with identical
    authorized observations — both [Cr_engine.project_for_seat engine observer] and the
    full public graveyard/exile exclusions
    [Cr_engine.Inspect.public_seen_card_names engine ~observer] — produce bit-identical
    determinized worlds and preserve [Cr_engine.invariant]. *)

(** Sample [(hand_cards, library_cards)] for a single opponent strictly from their
    [Bot_belief.Opponent_belief.t] and a set of already-seen card names (to avoid
    duplicating singleton non-basic cards). Pure and strictly deterministic given [rng]. *)
val sample_opponent_zones
  :  belief:Bot_belief.Opponent_belief.t
  -> seen_names:String.Set.t
  -> unknown_hand_count:int
  -> unknown_library_count:int
  -> rng:Splittable_random.t
  -> Card.Oracle_card.t list * Card.Oracle_card.t list

(** Produce a fresh, detached, firewall-safe determinized [Cr_engine.t] for [observer]
    seeded strictly by [seed]. Does not mutate [engine]. Passing precomputed [?view],
    [?belief], and [?public_seen_names] avoids redundant projections across repeated search
    iterations. *)
val determinize
  :  engine:Cr_engine.t
  -> observer:Seat.t
  -> seed:int
  -> ?view:View.Seat_view.t
  -> ?belief:Bot_belief.Table_belief.t
  -> ?public_seen_names:String.Set.t Seat.Map.t
  -> unit
  -> Cr_engine.t

module For_testing : sig
  (** All curated non-land/non-generic spell, removal, wipe, ramp, and draw cards used by
      the determinizer, exposed so tests can assert 100% [Cr_card_dsl] builtin coverage. *)
  val curated_spell_cards : Card.Oracle_card.t list
end

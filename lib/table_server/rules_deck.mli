(** Deck conversion and Scryfall art lookup for Rules-Enforced VTT mode. *)

open! Core
open Async
open Quadrille_table

type prepared_deck =
  { deck : Quadrille_rules.Deck.t
  ; card_art : Card_ref.t String.Map.t
  ; commander_name : string
  ; deck_name : string
  }

(** Validate 100 cards including one commander or a compatible pair, checking
    original front-face types and the color identity of every face. *)
val of_card_refs
  :  name:string
  -> ?primer:string
  -> commanders:Card_ref.t list
  -> ?attractions:Card_ref.t list
  -> ?wishboard:Card_ref.t list
  -> mainboard:Card_ref.t list
  -> unit
  -> (prepared_deck, string) Result.t

(** Load a tabletop preset into a [prepared_deck].
    [`Pod_deck] presets preserve the exact [Quadrille_rules.Deck.t] without any lossy
    round-trip while enriching [card_art] via Scryfall (with offline fallback).
    [`Text_deck] presets resolve via Scryfall and convert with [of_card_refs]. *)
val of_preset
  :  scryfall:Scryfall.t
  -> Bot_decks.Preset.t
  -> (prepared_deck, string) Deferred.Result.t

(** Look up a Scryfall-enriched [Card_ref.t] for a rules-engine [Oracle_card.t],
    falling back cleanly to [Bot_decks.oracle_card_to_card_ref] (including tokens). *)
val lookup_card_ref
  :  art_by_name:Card_ref.t String.Map.t
  -> Quadrille_protocol.Card.Oracle_card.t
  -> Card_ref.t

(** Reject unsupported printed symbols. Store a precise override whenever the
    public mana projection would change the payable cost, including X. *)
val parse_cr_mana_cost_str : string -> (Quadrille_rules.Cr_types.Cr_mana_cost.t, string) Result.t
val printed_cost_override
  : Card_ref.t -> (Quadrille_rules.Cr_types.Cr_mana_cost.t option, string) Result.t

(** Convert a tabletop [Card_ref.t] to an enriched [Oracle_card.t] with full color
    identity parsed from all faces, oracle symbols, and basic land subtypes. *)
val card_ref_to_enriched_oracle
  :  Card_ref.t
  -> Quadrille_protocol.Card.Oracle_card.t

(** Put the selected face first for clients that preview face zero. *)
val show_face : Card_ref.t -> Card_face.t -> Card_ref.t

val lookup_face_ref
  :  art_by_name:Card_ref.t String.Map.t
  -> physical:Quadrille_protocol.Card.Oracle_card.t
  -> Quadrille_protocol.Card.Oracle_card.t
  -> Card_ref.t

val preview_cards : prepared_deck -> Card_ref.t list * Card_ref.t list

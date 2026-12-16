(** Preset deck catalog for tabletop bots: loads [data/playgroup_pod.json],
    [decks/*.txt], and built-in [Quadrille_rules.Sample_decks], and supports
    arbitrary pasted Moxfield/plain-text decklists. *)

open! Core
open Async
open Quadrille_table

module Preset : sig
  type t =
    { id : string
    ; name : string
    ; commander : string
    ; source_label : string
    ; primer : string
    ; kind :
        [ `Pod_deck of Quadrille_rules.Deck.t
        | `Text_deck of string
        ]
    }
end

(** Convert a [Quadrille_protocol.Card.Oracle_card.t] into a rich offline-ready
    [Quadrille_table.Card_ref.t] (mana cost, type line, oracle text, power/toughness). *)
val oracle_card_to_card_ref : Quadrille_protocol.Card.Oracle_card.t -> Card_ref.t

(** Discover available preset decks from [data/playgroup_pod.json], [decks/*.txt],
    and built-in sample decks. *)
val load_presets : ?repo_root:string -> unit -> Preset.t list

(** Alternate Scryfall artwork for fictional sample cards. The artwork source's
    ID must not be used to look up rules for the sample card. *)
val sample_art_alias : string -> string option

(** Resolve a preset deck into [(commanders, mainboard, warnings)], enriching cards
    with Scryfall images when available. Exact matches take priority. Art aliases
    preserve the full [Oracle_card] metadata, as does the offline fallback. *)
val resolve_preset
  :  scryfall:Scryfall.t
  -> Preset.t
  -> (Card_ref.t list * Card_ref.t list * string list) Deferred.Or_error.t

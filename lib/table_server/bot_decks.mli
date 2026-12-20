(** Multiplayer presets come from [data/playgroup_pod.json] and top-level
    [decks/*.txt] files. Lists under [decks/examples/] require manual import. *)

open! Core
open Async
open Quadrille_table

(** Keep the physical command-zone order for deck names and lobby previews. *)
val commander_label : ?default:string -> Card_ref.t list -> string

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

(** Load only the presets under [repo_root], returning [[]] if none are available.
    If omitted, search the working directory and its ancestors, then the executable
    directory and its ancestors, for the first root with either deck source. *)
val load_presets : ?repo_root:string -> unit -> Preset.t list

(** Resolve a preset into [(commanders, mainboard, warnings)], enriching cards with
    Scryfall images when available. Pod decks retain Oracle metadata offline. *)
val resolve_preset
  :  scryfall:Scryfall.t
  -> Preset.t
  -> (Card_ref.t list * Card_ref.t list * string list) Deferred.Or_error.t

(** Pure, legality-checked Commander decklist patching and canonical rendering. *)

open! Core
module Bracket = Quadrille_core.Bracket
module Catalog = Quadrille_core.Catalog
module Color = Quadrille_core.Color
module Decklist = Quadrille_core.Decklist

(** Render a [Decklist.t] back into clean, Moxfield-compatible plain text
    preserving commanders, mainboard, Attractions, sideboard and inline specs. *)
val render_decklist : Decklist.t -> string

(** Case-insensitive canonical key normalized to front-face name (matching
    [Catalog], [Bracket], and [Goldfish] MDFC/DFC/split normalization). *)
val normalize_name : string -> string

(** Returns [true] if [card_name] is a basic land allowed in multiple copies
    (including Snow-Covered basics, Wastes, and Snow-Covered Wastes). *)
val is_basic_land_name : string -> bool

(** Returns [Some colors] for any basic land name, or [None] for non-basics. *)
val basic_land_color_identity : string -> Color.t list option

(** Resolve the combined color identity across all commanders in [decklist].
    Returns [Some Color.Set.empty] for known colorless commanders, and [None]
    only when at least one commander cannot be resolved from metadata or [catalog]. *)
val commander_color_identity : catalog:Catalog.t -> Decklist.t -> Color.Set.t option

(** Re-attach preserved session [primer] and [card_metadata] entries onto a
    reparsed [Decklist.t]. *)
val attach_metadata
  :  ?primer:string
  -> card_metadata:(string * Quadrille_core.Card_metadata.t) list
  -> Decklist.t
  -> Decklist.t

(** Extract preserved [(normalized_name, Card_metadata.t)] pairs from a [Decklist.t]. *)
val extract_metadata : Decklist.t -> (string * Quadrille_core.Card_metadata.t) list

(** Validate that a single 1-for-1 swap [(cut, add)] is legal for [decklist]:
    - [cut] must exist in the mainboard and must not be a commander or locked card
    - [add] must not violate Commander singleton rules (unless basic land)
    - [add] must match the commander's color identity (including colorless commanders
      and basic lands)
    - [add] must not introduce Game Changers over cap, MLD, illegal extra turns,
      or illegal 2-card infinite combos for [target_bracket]. *)
val validate_swap
  :  catalog:Catalog.t
  -> target_bracket:Bracket.Tier.t
  -> locked_cards:string list
  -> decklist:Decklist.t
  -> cut:string
  -> add:string
  -> (unit, string) Result.t

(** Validate a combined multi-swap result [after] relative to [before] against
    color identity and [target_bracket] rules (Game Changer cap, MLD, extra turns,
    and newly introduced 2-card infinite combos). *)
val validate_combined_deck
  :  catalog:Catalog.t
  -> target_bracket:Bracket.Tier.t
  -> before:Decklist.t
  -> after:Decklist.t
  -> (unit, string) Result.t

(** Apply a sequence of 1-for-1 swaps [(cut, add)] to [decklist], replacing
    1-for-1 non-basic cuts in place (preserving CRN shuffle alignment) and
    rejecting cuts of commanders or locked cards. *)
val apply_swaps
  :  locked_cards:string list
  -> Decklist.t
  -> (string * string) list
  -> (Decklist.t, string) Result.t

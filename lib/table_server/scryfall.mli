(** Server-side Scryfall bulk lookup client with disk caching and polite rate limiting.

    Uses [POST https://api.scryfall.com/cards/collection] (up to 75 identifiers per batch),
    sends [User-Agent: quadrille-table/0.1] and [Accept: application/json], spaces requests
    by at least 550ms (under Scryfall's 2 req/s limit), and caches resolved cards on disk. *)

open! Core
open Async
open Quadrille_table

type resolver = string list -> (Card_ref.t String.Map.t * string list) Deferred.t

type t

val create : cache_dir:string -> ?custom_resolver:resolver -> unit -> t

(** Parse a single Scryfall card JSON object into a [Card_ref.t] (handling single-face,
    transform, modal DFC, split, adventure, and flip layouts). *)
val card_ref_of_scryfall_json : Yojson.Safe.t -> Card_ref.t Or_error.t

(** Resolve distinct card names in batches. Return hits under lowercase keys
    along with any lookup warnings. *)
val resolve_names : t -> string list -> (Card_ref.t String.Map.t * string list) Deferred.t

(** Keep auxiliary cards separate for rules imports. Rule-0 wishboards
    require a Wish in the starting deck. *)
val resolve_sections
  :  auxiliary:[ `Rules | `Ignore | `Reject ]
  -> t
  -> string
  -> (Card_ref.t list * Card_ref.t list * Card_ref.t list * Card_ref.t list * string list) Deferred.Or_error.t

(** Resolve all commanders and mainboard cards. Pass [~allow_sideboard:false]
    to reject outside cards before the conversion drops that section. *)
val resolve_decklist
  :  ?allow_sideboard:bool
  -> t
  -> string
  -> (Card_ref.t list * Card_ref.t list * string list) Deferred.Or_error.t

(** Optionally fetch and cache up to 5 recent Scryfall rulings for a card by its
    Scryfall UUID (separate sequencer from deck imports, 2.5s timeout, completely
    non-fatal: returns [[]] on missing ID, offline custom resolver, or any error). *)
val fetch_rulings : t -> scryfall_id:string option -> string list Deferred.t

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

(** Batch requested names and any [fallback_name] alternatives together. The map
    contains hits under their own lowercase keys, so callers can distinguish an
    exact match from a fallback. Report missing requested names only if neither
    name was found. *)
val resolve_names
  :  ?fallback_name:(string -> string option)
  -> t
  -> string list
  -> (Card_ref.t String.Map.t * string list) Deferred.t

(** Parse a decklist text with [Quadrille_core.Decklist.of_string] and resolve all commanders
    and mainboard cards. *)
val resolve_decklist
  :  t
  -> string
  -> (Card_ref.t list * Card_ref.t list * string list) Deferred.Or_error.t

(** Optionally fetch and cache up to 5 recent Scryfall rulings for a card by its
    Scryfall UUID (separate sequencer from deck imports, 2.5s timeout, completely
    non-fatal: returns [[]] on missing ID, offline custom resolver, or any error). *)
val fetch_rulings : t -> scryfall_id:string option -> string list Deferred.t

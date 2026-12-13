open! Core
open Quadrille_protocol

type t =
  { name : string
  ; commander : Card.Oracle_card.t
  ; mainboard : Card.Oracle_card.t list
  ; primer : string
  }
[@@deriving sexp, bin_io, compare, equal, yojson]

(** Checks Commander color identity (CR 903.4) and legendary creature commander rule. *)
val validate_commander_legality : t -> (unit, string) Result.t

(** Load a 4-deck pod JSON exported by [tools/export_playgroup_pod.py]. *)
val load_pod_json : string -> ((Seat.t * t) list, string) Result.t

(** Convert a [Quadrille_core.Catalog.Entry.t] (plus optional rich [Card_metadata.t])
    into a [Card.Oracle_card.t] playable by [Cr_engine] and [Core_engine]. *)
val oracle_card_of_catalog_entry
  :  ?metadata:Quadrille_core.Card_metadata.t
  -> Quadrille_core.Catalog.Entry.t
  -> Card.Oracle_card.t

(** Convert a parsed [Quadrille_core.Decklist.t] into a [Deck.t] using an optional
    compiled [Quadrille_core.Catalog.t] (with deterministic fallback for unknown cards). *)
val of_decklist
  :  ?catalog:Quadrille_core.Catalog.t
  -> Quadrille_core.Decklist.t
  -> (t, string) Result.t

(** Replace a single seat's deck in a 4-seat pod alist while preserving seat ordering. *)
val replace_seat
  :  (Seat.t * t) list
  -> seat:Seat.t
  -> deck:t
  -> (Seat.t * t) list

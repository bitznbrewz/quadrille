open! Core
open Quadrille_protocol

type t =
  { name : string
  ; commander : Card.Oracle_card.t
  ; mainboard : Card.Oracle_card.t list
  ; primer : string
  }
[@@deriving sexp, bin_io, compare, equal, yojson]

(** Check eligibility and color identity on an already lowered engine deck.
    Deliberately permits short and repeated-card scenario decks. *)
val validate_commander_legality : t -> (unit, string) Result.t

(** Validate an imported deck with the commander's actual front-face subtypes
    before they are lost from the serialized deck. Enforces size and copy limits. *)
val validate_imported_deck
  :  commander:Quadrille_core.Card_metadata.t
  -> t
  -> (unit, string) Result.t

(** Load pod JSON exported by [tools/export_playgroup_pod.py]. Like other
    external imports, each expanded deck must pass eligibility, color identity,
    size and copy checks. The format supports one commander and no sideboard. *)
val load_pod_json : string -> ((Seat.t * t) list, string) Result.t

(** Convert a [Quadrille_core.Catalog.Entry.t] (plus optional rich [Card_metadata.t])
    into a [Card.Oracle_card.t] playable by [Cr_engine]. *)
val oracle_card_of_catalog_entry
  :  ?metadata:Quadrille_core.Card_metadata.t
  -> Quadrille_core.Catalog.Entry.t
  -> Card.Oracle_card.t

(** Import a single-commander list, validating eligibility, color identity, size
    and copy limits. Unknown mainboard cards retain the simulation fallback.
    Unknown commanders, multiple commanders and sideboards are rejected. *)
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

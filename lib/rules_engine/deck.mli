open! Core
open Quadrille_protocol

(** The protocol projection omits subtypes. Keep the front-face evidence
    for Background and Doctor's companion through save and replay. *)
type partner =
  { card : Card.Oracle_card.t
  ; primary_subtypes : string list
  ; subtypes : string list
  }
[@@deriving sexp, bin_io, compare, equal, yojson]

type t =
  { name : string
  ; commander : Card.Oracle_card.t
  ; partner : partner option [@sexp.default None] [@yojson.default None]
  ; mainboard : Card.Oracle_card.t list
  ; attractions : Card.Oracle_card.t list [@sexp.default []] [@yojson.default []]
  ; wishboard : Card.Oracle_card.t list [@sexp.default []] [@yojson.default []]
  ; primer : string
  }
[@@deriving sexp, bin_io, compare, equal, yojson]

val commanders : t -> Card.Oracle_card.t list

(** All physical cards, including auxiliary decks, for coverage and validation. *)
val cards : t -> Card.Oracle_card.t list

(** The lights of the pinned printing, or [] for a non-Attraction. *)
val attraction_lights : string -> int list

(** Deterministic canonical Attraction name from the pinned Oracle table, used when
    scrubbing unrevealed opponent Attraction decks during determinization. *)
val canonical_attraction_name : unit -> string
val commander_name : t -> string
val color_identity : t -> Card.Color.t list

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
    size and copy checks. A second commander can be supplied in [partner].
    Pass [~allow_wishboard:true] to opt into a Rule 0 wishboard. *)
val load_pod_json : ?allow_wishboard:bool -> string -> ((Seat.t * t) list, string) Result.t

(** Convert a [Quadrille_core.Catalog.Entry.t] (plus optional rich [Card_metadata.t])
    into a [Card.Oracle_card.t] playable by [Cr_engine]. *)
val oracle_card_of_catalog_entry
  :  ?metadata:Quadrille_core.Card_metadata.t
  -> Quadrille_core.Catalog.Entry.t
  -> Card.Oracle_card.t

(** Import a Commander list, validating eligibility, color identity, size
    and copy limits. Unknown mainboard cards retain the simulation fallback.
    Unknown commanders and incompatible pairs are rejected. Sideboards require
    explicit Rule-0 opt-in and never count toward the starting hundred. *)
val of_decklist
  :  ?catalog:Quadrille_core.Catalog.t
  -> ?allow_wishboard:bool
  -> Quadrille_core.Decklist.t
  -> (t, string) Result.t

(** Replace a single seat's deck in a 4-seat pod alist while preserving seat ordering. *)
val replace_seat
  :  (Seat.t * t) list
  -> seat:Seat.t
  -> deck:t
  -> (Seat.t * t) list

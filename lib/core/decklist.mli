(** Unified Commander decklist loader supporting plain [.txt] exports
    (Moxfield, Archidekt, MTGO, and Quadrille inline card specs) as well as
    multi-seat pod JSON files (such as [data/playgroup_pod.json]). *)

open! Core

module Entry : sig
  type t =
    { name : string
    ; quantity : int
    ; is_commander : bool
    ; inline_spec : string option
    ; metadata : Card_metadata.t option
    ; line_number : int option
    ; excluded_from_wishboard : bool [@sexp.default false] [@yojson.default false]
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]

  val make
    :  name:string
    -> ?quantity:int
    -> ?is_commander:bool
    -> ?inline_spec:string
    -> ?metadata:Card_metadata.t
    -> ?line_number:int
    -> ?excluded_from_wishboard:bool
    -> unit
    -> t
end

type t =
  { name : string
  ; commanders : Entry.t list
  ; mainboard : Entry.t list
  ; attractions : Entry.t list [@sexp.default []] [@yojson.default []]
  ; sideboard : Entry.t list
  ; primer : string option
  ; warnings : string list
  }
[@@deriving sexp, bin_io, compare, equal, yojson]

(** [sideboard] also holds maybeboard entries, companions and other excluded cards from
    text exports. Only explicit sideboard and wishboard entries may be included in a Rule
    0 wishboard. *)
val supports_wishboard : t -> bool

(** Primary commander entry (head of [commanders]). *)
val commander : t -> Entry.t option

(** Total card count in commanders + mainboard (summing quantities). *)
val total_cards : t -> int

(** Total mainboard card count (summing quantities). *)
val mainboard_count : t -> int

(** All card names expanded by quantity (commanders first, then mainboard). *)
val expanded_names : t -> string list

(** Distinct card names (commanders + mainboard) preserving first-seen order. *)
val unique_names : t -> string list

(** Parse a plain-text Commander decklist supporting:
    - [Commander:], [[Commander]], [// Commander], [# Commander], [Commander: Name]
    - [Deck:], [Mainboard:], [99:], [Attractions:], [Sideboard:], [Wishboard:],
      [Maybeboard:] section headers
    - [*CMDR*] and [[Commander]] trailing markers
    - [1 Card], [1x Card], or bare [Card]
    - Moxfield/Archidekt set codes, collector numbers, foil flags ([*F*]), and category tags
    - Quadrille inline card specs ([# {cost} | Type | tags]) *)
val of_string : ?name:string -> string -> t Or_error.t

val of_file : string -> t Or_error.t

module Pod_seat : sig
  type decklist := t

  type t =
    { seat_index : int
    ; seat_name : string
    ; deck : decklist
    ; primer : string
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]
end

module Pod : sig
  type t = Pod_seat.t list [@@deriving sexp, bin_io, compare, equal, yojson]

  val of_json : Yojson.Safe.t -> t Or_error.t
  val of_file : string -> t Or_error.t
  val find_by_seat : t -> int -> Pod_seat.t option
  val find_by_seat_name : t -> string -> Pod_seat.t option

  (** Case-insensitive match against commander name (exact, front-face, or substring)
      or deck name. Returns [None] if no seat matches or if the query is ambiguous. *)
  val find_by_commander : t -> string -> Pod_seat.t option

  (** All seats matching a commander or deck-name query (exact matches preferred
      over substring matches). *)
  val find_all_by_commander : t -> string -> Pod_seat.t list

  (** Select a single seat by [~seat] index (0..3) and/or [~commander] name query.
      Returns an error on unknown seat, ambiguous commander query, or mismatched
      [~seat]/[~commander]. *)
  val select : t -> ?seat:int -> ?commander:string -> unit -> Pod_seat.t Or_error.t
end

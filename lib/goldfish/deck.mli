(** Commander (EDH) deck representation, unified decklist/pod loader via
    [Quadrille_core.Decklist], summary, and validator. *)

open! Core

type t =
  { name : string
  ; commander : Card.t
  ; mainboard : Card.t list
  ; warnings : string list
  }
[@@deriving sexp, compare, equal]

module Validation_issue : sig
  type t =
    | Wrong_mainboard_size of
        { expected : int
        ; actual : int
        }
    | Duplicate_nonbasic of
        { card_name : string
        ; count : int
        }
    | Off_color_identity of
        { card_name : string
        ; offending : Mana.Color.t list
        }
  [@@deriving sexp, compare, equal]

  val to_string : t -> string
end

(** Validate Commander deck legality (mainboard size, singleton non-basics, and color
    identity against [deck.commander]). [expected_mainboard] defaults to [99]. *)
val validate : ?expected_mainboard:int -> t -> Validation_issue.t list

(** Total card count including the commander and all mainboard cards. *)
val total_cards : t -> int

(** Resolve a parsed [Quadrille_core.Decklist.t] against [catalog] (defaulting to
    [Card_db.default_catalog]). Surplus/partner commanders beyond the first are moved into
    the mainboard with a warning. *)
val of_decklist : ?catalog:Card_db.t -> Quadrille_core.Decklist.t -> t Or_error.t

(** Parse and resolve a plain-text decklist string. *)
val of_string : ?catalog:Card_db.t -> ?name:string -> string -> t Or_error.t

(** Load and resolve a plain-text decklist file from disk. *)
val of_file : ?catalog:Card_db.t -> string -> t Or_error.t

(** Load a single seat from a multi-seat pod JSON file, selecting by [seat] index or
    [commander] substring query. *)
val of_pod_file
  :  ?catalog:Card_db.t
  -> ?seat:int
  -> ?commander:string
  -> string
  -> t Or_error.t

(** Load and resolve every seat from a multi-seat pod JSON file as [(seat_name, deck)]
    pairs. *)
val all_of_pod_file : ?catalog:Card_db.t -> string -> (string * t) list Or_error.t

module Summary : sig
  type t =
    { total : int
    ; lands : int
    ; ramp : int
    ; card_draw : int
    ; tutors : int
    ; interaction : int
    ; creatures : int
    ; artifacts : int
    ; instants_sorceries : int
    ; avg_cmc_nonland : float
    ; cmc_histogram : (int * int) list
    }
  [@@deriving sexp, compare, equal]
end

(** Compute card role counts, average nonland CMC, and CMC histogram for [t]. *)
val summarize : t -> Summary.t

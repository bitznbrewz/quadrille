(** Built-in catalog of Commander (EDH) staples, sexp catalog loader, and inline card-spec
    parser. *)

open! Core

type t = Quadrille_core.Catalog.t

(** Default catalog seeded with built-in Commander staples and basic lands. *)
val default_catalog : t

(** Look up a card by full or front-face name in [catalog] (defaulting to
    [default_catalog]). *)
val find : ?catalog:t -> string -> Card.t option

(** Load a compiled S-expression card catalog file, overlaying it on top of
    [default_catalog]. *)
val load_sexp_catalog : string -> t Or_error.t

(** Resolve [Card_metadata.t] against [catalog] (defaulting to [default_catalog]), falling
    back to deterministic oracle-text ability inference when absent. *)
val resolve_metadata : ?catalog:t -> Quadrille_core.Card_metadata.t -> Card.t

(** Parse an inline decklist spec of the form
    ["{cost} | Type - Subtype | ability1, ability2"]. *)
val parse_inline_spec : name:string -> string -> Card.t Or_error.t

(** Construct the synthetic generic 3-CMC 3/3 creature fallback used when a card is
    missing from the catalog and has no embedded metadata or inline spec. *)
val fallback_card : string -> Card.t

(** Canonical Commander color identity (normalized WUBRG-ordered set of colors). *)

open! Core

type t [@@deriving sexp, bin_io, compare, equal, hash, yojson]

(** Empty / colorless identity. *)
val empty : t

(** Construct a canonical WUBRG-ordered, deduplicated color identity. *)
val of_list : Color.t list -> t

(** Return colors in canonical WUBRG order. *)
val to_list : t -> Color.t list

val of_set : Color.Set.t -> t
val to_set : t -> Color.Set.t
val is_colorless : t -> bool
val mem : t -> Color.t -> bool
val add : t -> Color.t -> t
val union : t -> t -> t

(** [diff a b] returns colors present in [a] that are not in [b]. *)
val diff : t -> t -> Color.t list

(** [is_subset t ~of_] is [true] iff every color in [t] is contained in [of_]. *)
val is_subset : t -> of_:t -> bool

(** Parse a compact color string such as ["WUB"], ["UR"], ["C"], or ["Colorless"]. *)
val of_string : string -> t Or_error.t

(** Format as compact WUBRG symbols (e.g. ["WUR"]), or ["Colorless"] when empty. *)
val to_string : t -> string

(** Format as compact symbols (e.g. ["WUR"]), or [""] when empty. *)
val to_symbols : t -> string

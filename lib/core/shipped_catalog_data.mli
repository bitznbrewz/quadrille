(** Generated from the same bytes used to compute the BLAKE2b-256 digest. *)
val source_length : int64

val source_digest : string

(** [Catalog.Entry.t array] in file order, encoded with [bin_io]. *)
val entries : string

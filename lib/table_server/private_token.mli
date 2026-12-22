(** A digest of a private random 32-byte credential encoded as 64 hex digits. *)
open! Core

type t

val load : string -> t Or_error.t
val of_string : string -> t Or_error.t
val authorizes : t -> Cohttp.Header.t -> bool

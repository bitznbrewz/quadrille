open! Core

(** Nominal ID types so distinct entity identifiers can never be confused. *)

module type Id = sig
  type t [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  include Comparable.S_binable with type t := t
  include Hashable.S_binable with type t := t

  val of_int : int -> t
  val to_int : t -> int
  val to_string : t -> string
  val succ : t -> t
  val zero : t
end

module Game_id : Id
module Card_instance_id : Id
module Stack_item_id : Id
module Decision_id : Id
module Talk_window_id : Id
module Event_seq : Id

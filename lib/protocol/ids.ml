open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives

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

module Make (M : sig
    val prefix : string
  end) : Id = struct
  module T = struct
    type t = int [@@deriving sexp, bin_io, compare, equal, hash, yojson]
  end

  include T
  include Comparable.Make_binable (T)
  include Hashable.Make_binable (T)

  let of_int x = x
  let to_int x = x
  let to_string x = sprintf "%s_%d" M.prefix x
  let succ x = x + 1
  let zero = 0
end

module Game_id = Make (struct
    let prefix = "game"
  end)

module Card_instance_id = Make (struct
    let prefix = "card"
  end)

module Stack_item_id = Make (struct
    let prefix = "stack"
  end)

module Decision_id = Make (struct
    let prefix = "dec"
  end)

module Talk_window_id = Make (struct
    let prefix = "talk"
  end)

module Event_seq = Make (struct
    let prefix = "ev"
  end)

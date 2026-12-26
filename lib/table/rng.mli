(** Pure, deterministic, serializable PRNG (SplitMix64) embedded in [State.t]. *)

open! Core

type t =
  { seed : int
  ; counter : int
  }
[@@deriving sexp_of, compare, equal, yojson]

val create : seed:int -> t

(** Return a deterministic non-negative integer in [[0, bound - 1]] and the next PRNG state.
    Raises if [bound <= 0]. *)
val next_int : t -> bound:int -> int * t

(** Deterministic Fisher-Yates shuffle. *)
val shuffle : t -> 'a list -> 'a list * t

(** Roll an [N]-sided die returning a result in [[1, sides]]. *)
val roll_die : t -> sides:int -> int * t

(** Flip a fair coin returning [true] for Heads, [false] for Tails. *)
val flip_coin : t -> bool * t

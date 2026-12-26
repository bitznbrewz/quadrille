open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives

type t =
  { seed : int
  ; counter : int
  }
[@@deriving sexp_of, compare, equal, yojson]

let create ~seed = { seed; counter = 0 }

let splitmix64 (x : Int64.t) : Int64.t =
  let open Int64 in
  let z = x + 0x9e3779b97f4a7c15L in
  let z = bit_xor z (shift_right_logical z 30) * 0xbf58476d1ce4e5b9L in
  let z = bit_xor z (shift_right_logical z 27) * 0x94d049bb133111ebL in
  bit_xor z (shift_right_logical z 31)
;;

let next_u63 t =
  let open Int64 in
  let input = of_int t.seed + (of_int t.counter * 0x9e3779b97f4a7c15L) in
  let mixed = splitmix64 input in
  (* Mask to positive 62-bit OCaml int *)
  let nonneg = bit_and mixed 0x3fffffffffffffffL in
  to_int_trunc nonneg, { t with counter = Int.(t.counter + 1) }
;;

let next_int t ~bound =
  if bound <= 0
  then invalid_argf "Rng.next_int: bound must be positive, got %d" bound ()
  else if bound = 1
  then 0, { t with counter = t.counter + 1 }
  else (
    let v, t' = next_u63 t in
    v mod bound, t')
;;

let shuffle t items =
  let arr = Array.of_list items in
  let n = Array.length arr in
  let rng = ref t in
  for i = n - 1 downto 1 do
    let j, next_rng = next_int !rng ~bound:(i + 1) in
    rng := next_rng;
    let tmp = arr.(i) in
    arr.(i) <- arr.(j);
    arr.(j) <- tmp
  done;
  Array.to_list arr, !rng
;;

let roll_die t ~sides =
  if sides < 2
  then invalid_argf "Rng.roll_die: sides must be >= 2, got %d" sides ()
  else (
    let v, t' = next_int t ~bound:sides in
    v + 1, t')
;;

let flip_coin t =
  let v, t' = next_int t ~bound:2 in
  v = 0, t'
;;

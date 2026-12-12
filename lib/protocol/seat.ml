open! Core

module T = struct
  type t =
    | Seat_0
    | Seat_1
    | Seat_2
    | Seat_3
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]
end

include T
include Comparable.Make_binable (T)
include Hashable.Make_binable (T)

let to_int = function
  | Seat_0 -> 0
  | Seat_1 -> 1
  | Seat_2 -> 2
  | Seat_3 -> 3
;;

let of_int = function
  | 0 -> Some Seat_0
  | 1 -> Some Seat_1
  | 2 -> Some Seat_2
  | 3 -> Some Seat_3
  | _ -> None
;;

let to_string = function
  | Seat_0 -> "Seat_0"
  | Seat_1 -> "Seat_1"
  | Seat_2 -> "Seat_2"
  | Seat_3 -> "Seat_3"
;;

let of_prefix s =
  if String.is_prefix s ~prefix:"Seat_0"
  then Some Seat_0
  else if String.is_prefix s ~prefix:"Seat_1"
  then Some Seat_1
  else if String.is_prefix s ~prefix:"Seat_2"
  then Some Seat_2
  else if String.is_prefix s ~prefix:"Seat_3"
  then Some Seat_3
  else None
;;

let next = function
  | Seat_0 -> Seat_1
  | Seat_1 -> Seat_2
  | Seat_2 -> Seat_3
  | Seat_3 -> Seat_0
;;

let apnap_order ~active =
  let s1 = next active in
  let s2 = next s1 in
  let s3 = next s2 in
  [ active; s1; s2; s3 ]
;;

let opponents seat =
  match apnap_order ~active:seat with
  | _ :: rest -> rest
  | [] -> assert false
;;

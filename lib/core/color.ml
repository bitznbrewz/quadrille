open! Core

module T = struct
  type t =
    | White
    | Blue
    | Black
    | Red
    | Green
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]
end

include T
include Comparable.Make_binable (T)
include Hashable.Make_binable (T)

let to_char = function
  | White -> 'W'
  | Blue -> 'U'
  | Black -> 'B'
  | Red -> 'R'
  | Green -> 'G'
;;

let to_symbol = function
  | White -> "W"
  | Blue -> "U"
  | Black -> "B"
  | Red -> "R"
  | Green -> "G"
;;

let to_string = function
  | White -> "White"
  | Blue -> "Blue"
  | Black -> "Black"
  | Red -> "Red"
  | Green -> "Green"
;;

let of_char = function
  | 'W' | 'w' -> Some White
  | 'U' | 'u' -> Some Blue
  | 'B' | 'b' -> Some Black
  | 'R' | 'r' -> Some Red
  | 'G' | 'g' -> Some Green
  | _ -> None
;;

let of_string_opt s =
  match String.lowercase (String.strip s) with
  | "w" | "white" -> Some White
  | "u" | "blue" -> Some Blue
  | "b" | "black" -> Some Black
  | "r" | "red" -> Some Red
  | "g" | "green" -> Some Green
  | _ -> None
;;

let of_string s =
  match of_string_opt s with
  | Some c -> Ok c
  | None -> Or_error.error_s [%message "Invalid MTG color" (s : string)]
;;

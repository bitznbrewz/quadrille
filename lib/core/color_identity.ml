open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives

type t = Color.t list [@@deriving sexp, bin_io, compare, equal, hash, yojson]

let normalize colors = List.dedup_and_sort colors ~compare:Color.compare
let empty = []
let of_list = normalize
let to_list t = t
let of_set set = Set.to_list set |> normalize
let to_set t = Color.Set.of_list t
let is_colorless t = List.is_empty t
let mem t c = List.mem t c ~equal:Color.equal
let add t c = normalize (c :: t)
let union a b = normalize (a @ b)
let diff a b = List.filter a ~f:(fun c -> not (mem b c))
let is_subset t ~of_ = List.for_all t ~f:(fun c -> mem of_ c)

let of_string s =
  let raw = String.strip s in
  match String.lowercase raw with
  | "" | "c" | "colorless" -> Ok empty
  | _ ->
    let rec loop i acc =
      if i >= String.length raw
      then Ok (normalize acc)
      else (
        let ch = raw.[i] in
        if Char.is_whitespace ch || Char.equal ch ',' || Char.equal ch '/'
        then loop (i + 1) acc
        else (
          match Color.of_char ch with
          | Some c -> loop (i + 1) (c :: acc)
          | None ->
            Or_error.error_s
              [%message "Invalid color identity character" ~char:(ch : char) (s : string)]))
    in
    loop 0 []
;;

let to_symbols t = List.map t ~f:Color.to_symbol |> String.concat

let to_string t =
  if is_colorless t then "Colorless" else to_symbols t
;;

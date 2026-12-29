open! Core

(* RFC 9110 weights have at most three decimal places. Parse thousandths directly so NaN,
   exponents and out-of-range values cannot become weights. *)
let weight parameter =
  match String.chop_prefix (String.strip parameter) ~prefix:"q=" with
  | Some ("1" | "1." | "1.0" | "1.00" | "1.000") -> Some 1000
  | Some "0" -> Some 0
  | Some value ->
    let%bind.Option digits = String.chop_prefix value ~prefix:"0." in
    if String.length digits <= 3 && String.for_all digits ~f:Char.is_digit
    then Some (Int.of_string (String.prefix (digits ^ "000") 3))
    else None
  | None -> None
;;

let parse item =
  let item = String.lowercase (String.strip item) in
  let normalize name = if String.equal name "x-gzip" then "gzip" else name in
  match String.lsplit2 item ~on:';' with
  | None -> Some (normalize item, 1000)
  | Some (name, parameter) ->
    let name = normalize (String.strip name) in
    (match weight parameter with
     | Some q -> Some (name, q)
     (* A malformed coding cannot be enabled by a wildcard. *)
     | None when String.equal name "br" || String.equal name "gzip" -> Some (name, 0)
     | None -> None)
;;

let preferences headers =
  let entries =
    Cohttp.Header.get_multi headers "accept-encoding"
    |> List.concat_map ~f:(String.split ~on:',')
    |> List.filter_map ~f:parse
  in
  let explicit name =
    (* Respect a refusal even if a coding occurs in multiple field lines. *)
    List.filter_map entries ~f:(fun (token, q) ->
      Option.some_if (String.equal name token) q)
    |> List.min_elt ~compare:Int.compare
  in
  let wildcard = explicit "*" in
  let coding name =
    Option.first_some (explicit name) wildcard |> Option.value ~default:0
  in
  (* Unmentioned identity is a last resort unless excluded by *;q=0. *)
  let identity =
    match explicit "identity", wildcard with
    | Some q, _ -> q
    | None, Some 0 -> 0
    | None, _ -> 1
  in
  [ coding "br", `Br; coding "gzip", `Gzip; identity, `Identity ]
  |> List.stable_sort ~compare:(fun (a, _) (b, _) -> Int.compare b a)
  |> List.filter_map ~f:(fun (q, encoding) -> Option.some_if (q > 0) encoding)
;;

open! Core

(* A browser cross-origin guard only. Non-browser clients can omit or forge these headers.
   Never infer an identity from them or a proxy's peer address. *)
let normalize raw =
  String.strip raw |> String.lowercase |> String.chop_suffix_if_exists ~suffix:"/"
;;

let loopback authority =
  List.exists [ "localhost"; "127.0.0.1"; "[::1]" ] ~f:(fun host ->
    String.equal authority host
    ||
    match String.chop_prefix authority ~prefix:(host ^ ":") with
    | None -> false
    | Some port ->
      String.for_all port ~f:Char.is_digit
      && Option.exists (Int.of_string_opt port) ~f:(fun p -> p >= 1 && p <= 65535))
;;

let check ~allowed_origins headers =
  let forbidden () = Or_error.error_string "Forbidden browser origin" in
  match Cohttp.Header.get_multi headers "origin" with
  | [] -> Ok ()
  | [ raw_origin ] ->
    let origin = normalize raw_origin in
    (match String.substr_index origin ~pattern:"://" with
     | None -> forbidden ()
     | Some i ->
       let scheme = String.prefix origin i in
       let authority = String.drop_prefix origin (i + 3) in
       let local = loopback authority in
       let same_local_host =
         local
         &&
         match Cohttp.Header.get_multi headers "host" with
         | [ host ] -> String.Caseless.equal authority (String.strip host)
         | _ -> false
       in
       if (String.equal scheme "https" || (local && String.equal scheme "http"))
          && (not (String.is_empty authority))
          && String.for_all authority ~f:(fun c ->
            Char.is_alphanum c || String.mem ".-:[]" c)
          && (same_local_host
              || List.exists allowed_origins ~f:(fun allowed ->
                String.equal origin (normalize allowed)))
       then Ok ()
       else forbidden ())
  | _ -> forbidden ()
;;

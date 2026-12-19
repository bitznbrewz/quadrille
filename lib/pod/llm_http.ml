open! Core
open Async

let is_ascii_alnum = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true
  | _ -> false
;;

let is_valid_ip s =
  let is_ip_char = function
    | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' | '.' | ':' -> true
    | _ -> false
  in
  if not (String.for_all s ~f:is_ip_char)
  then false
  else (
    try
      let addr = Unix.Inet_addr.of_string s in
      let canonical = Unix.Inet_addr.to_string addr in
      Bool.equal (String.mem s ':') (String.mem canonical ':')
    with
    | _ -> false)
;;

let is_valid_hostname s =
  let len = String.length s in
  if len = 0 || len > 253
  then false
  else if Char.equal s.[0] '.'
          || Char.equal s.[0] '-'
          || Char.equal s.[len - 1] '.'
          || Char.equal s.[len - 1] '-'
  then false
  else if not
            (String.for_all s ~f:(fun c ->
               is_ascii_alnum c || Char.equal c '.' || Char.equal c '-'))
  then false
  else (
    let labels = String.split s ~on:'.' in
    List.for_all labels ~f:(fun lbl ->
      let l = String.length lbl in
      l >= 1
      && l <= 63
      && (not (Char.equal lbl.[0] '-'))
      && not (Char.equal lbl.[l - 1] '-')))
;;

let validate_host raw =
  let len = String.length raw in
  if len = 0
  then Or_error.error_string "Invalid spark_host: host must not be empty"
  else if len > 253
  then
    Or_error.error_string "Invalid spark_host: exceeds maximum length of 253 characters"
  else if String.exists raw ~f:(fun c ->
            let code = Char.to_int c in
            code < 33 || code >= 127 || Char.equal c '/' || Char.equal c '@')
  then
    Or_error.error_string
      "Invalid spark_host: contains disallowed whitespace, control, or URL characters"
  else if is_valid_ip raw || is_valid_hostname raw
  then Ok raw
  else
    Or_error.error_string
      "Invalid spark_host: expected a hostname or IP without port or path"
;;

let endpoint ~host ~port ~path ~api_key =
  let open Result.Let_syntax in
  let%bind host = validate_host host |> Result.map_error ~f:Error.to_string_hum in
  if port < 1 || port > 65535
  then Error "Invalid model port"
  else if (not (String.is_prefix path ~prefix:"/"))
          || String.is_prefix path ~prefix:"//"
          || not
               (String.for_all path ~f:(fun c -> is_ascii_alnum c || String.mem "/-._~" c))
  then Error "Invalid model endpoint path"
  else if Option.exists api_key ~f:(fun key ->
            String.is_empty key
            || not
                 (String.for_all key ~f:(fun c ->
                    is_ascii_alnum c || String.mem "-._~+/=" c)))
  then Error "Invalid model bearer token"
  else (
    (* Pin keyless localhost to a literal address. No DNS lookup, private network
       classification or proxy setting can opt a remote host into HTTP. *)
    let scheme, host =
      match String.lowercase host, api_key with
      | ("127.0.0.1" | "localhost"), None -> "http", "127.0.0.1"
      | "::1", None -> "http", "::1"
      | _ -> "https", host
    in
    Ok (Uri.make ~scheme ~host ~port ~path ()))
;;

let verified_tls host =
  let module Ssl = Async_ssl.Ssl in
  (* Conduit's hostname parameter sets SNI. Also check the certificate identity explicitly
     before Cohttp writes any HTTP headers or payload. *)
  Conduit_async.V2.Ssl.Config.create
    ~hostname:host
    ~verify_modes:[ Ssl.Verify_mode.Verify_peer ]
    ~verify:(fun connection ->
      return
        (match Ssl.Connection.peer_certificate connection with
         | Some (Ok _) ->
           Result.is_ok (Ssl.Connection.check_peer_certificate_host connection host)
         | None | Some (Error _) -> false))
    ()
;;

let post_json ~host ~port ~path ?api_key ~timeout ~body_json () =
  match endpoint ~host ~port ~path ~api_key with
  | Error reason -> return (Error reason)
  | Ok uri ->
    let ssl_config =
      match Uri.scheme uri with
      | Some "http" when Option.is_none api_key -> None
      | Some "https" -> Some (verified_tls host)
      | _ -> failwith "Unsupported model transport"
    in
    let headers =
      Cohttp.Header.of_list
        [ "Content-Type", "application/json"
        ; "Accept", "application/json"
        ; "Connection", "close"
        ]
    in
    let headers =
      match api_key with
      | None -> headers
      | Some key -> Cohttp.Header.add headers "Authorization" ("Bearer " ^ key)
    in
    let interrupt = Ivar.create () in
    let request () =
      let body = Cohttp_async.Body.of_string (Yojson.Safe.to_string body_json) in
      let%bind response, response_body =
        Cohttp_async.Client.post
          ?ssl_config
          ~interrupt:(Ivar.read interrupt)
          ~headers
          ~body
          uri
      in
      let status = Cohttp.Response.status response |> Cohttp.Code.code_of_status in
      let%map text = Cohttp_async.Body.to_string response_body in
      (* Never follow a redirect or include untrusted error bodies, parser exceptions or
         request headers in telemetry and game transcripts. *)
      if status < 200 || status >= 300
      then Error (sprintf "HTTP %d from model endpoint" status)
      else if Option.exists api_key ~f:(fun key ->
                String.is_substring text ~substring:key)
      then Error "Model endpoint echoed a credential"
      else (
        try Ok (Yojson.Safe.from_string text) with
        | _ -> Error "Invalid JSON from model endpoint")
    in
    (match%map Clock_ns.with_timeout timeout (Monitor.try_with request) with
     | `Timeout ->
       Ivar.fill_exn interrupt ();
       Error "Model request timed out"
     | `Result (Error _) ->
       Error
         (if Option.is_some ssl_config
          then "Model HTTPS connection or certificate verification failed"
          else "Local model connection failed")
     | `Result (Ok result) -> result)
;;

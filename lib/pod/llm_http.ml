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

let is_private_lan_ip s =
  if not (is_valid_ip s)
  then false
  else if String.equal s "::1"
  then true
  else (
    match String.split s ~on:'.' with
    | [ a; b; c; d ] ->
      (match
         Int.of_string_opt a, Int.of_string_opt b, Int.of_string_opt c, Int.of_string_opt d
       with
       | Some a, Some b, Some c, Some d
         when a >= 0 && a <= 255 && b >= 0 && b <= 255 && c >= 0 && c <= 255 && d >= 0 && d <= 255 ->
         a = 127
         || a = 10
         || (a = 172 && b >= 16 && b <= 31)
         || (a = 192 && b = 168)
         || (a = 100 && b >= 64 && b <= 127)
       | _ -> false)
    | _ -> false)
;;

let endpoint_for_transport ~allow_lan_http ~host ~port ~path ~api_key =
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
       classification or proxy setting can opt a remote host into HTTP unless the
       operator explicitly passed [allow_lan_http] for a literal private LAN IP.
       Keyed requests NEVER accept DNS hostnames (including "localhost") over HTTP. *)
    let scheme, host =
      match String.lowercase host, api_key with
      | ("127.0.0.1" | "localhost"), None -> "http", "127.0.0.1"
      | "::1", None -> "http", "::1"
      | _, _ when allow_lan_http && is_private_lan_ip host -> "http", host
      | _ -> "https", host
    in
    Ok (Uri.make ~scheme ~host ~port ~path ()))
;;

let endpoint ~host ~port ~path ~api_key =
  endpoint_for_transport ~allow_lan_http:false ~host ~port ~path ~api_key
;;

module Req_io = Cohttp.Request.Make (Cohttp_async.Io)

let max_header_bytes = 32768
let max_header_count = 128

let resolve_ip ~host : (Ipaddr.t, string) Result.t Deferred.t =
  match Ipaddr.of_string host with
  | Ok ip -> return (Ok ip)
  | Error _ ->
    let lookup family =
      match%map
        Monitor.try_with (fun () ->
          Unix.Addr_info.get
            ~host
            [ Unix.Addr_info.AI_FAMILY family
            ; Unix.Addr_info.AI_SOCKTYPE Unix.SOCK_STREAM
            ])
      with
      | Error _ -> None
      | Ok infos ->
        List.find_map infos ~f:(function
          | { Unix.Addr_info.ai_addr = Unix.ADDR_INET (inet, _); _ } ->
            Result.ok (Ipaddr.of_string (Unix.Inet_addr.to_string inet))
          | _ -> None)
    in
    (match%bind lookup Unix.PF_INET with
     | Some ip -> return (Ok ip)
     | None ->
       (match%map lookup Unix.PF_INET6 with
        | Some ip -> Ok ip
        | None -> Error "Could not resolve host address"))
;;

let connect_tcp ~(interrupt : unit Deferred.t) (ip : Ipaddr.t) (port : int)
  : (Reader.t * Writer.t) Deferred.t
  =
  match ip with
  | Ipaddr.V4 v4 ->
    let where =
      Tcp.Where_to_connect.of_host_and_port
        (Host_and_port.create ~host:(Ipaddr.V4.to_string v4) ~port)
    in
    let%map _sock, rd, wr = Tcp.connect ~interrupt where in
    rd, wr
  | Ipaddr.V6 v6 ->
    let raw_fd = Core_unix.socket ~domain:PF_INET6 ~kind:SOCK_STREAM ~protocol:0 () in
    Core_unix.set_nonblock raw_fd;
    let fd =
      Fd.create (Fd.Kind.Socket `Unconnected) raw_fd (Info.of_string "llm_http_ipv6")
    in
    let close_fd () = if not (Fd.is_closed fd) then Fd.close fd else return () in
    let addr =
      Core_unix.ADDR_INET (Core_unix.Inet_addr.of_string (Ipaddr.V6.to_string v6), port)
    in
    let connect_result =
      try
        Core_unix.connect raw_fd ~addr;
        Ok `Connected
      with
      | Core_unix.Unix_error ((EINPROGRESS | EWOULDBLOCK | EAGAIN), _, _) ->
        Ok `In_progress
      | exn -> Error exn
    in
    (match connect_result with
     | Error exn ->
       let%bind () = close_fd () in
       raise exn
     | Ok `Connected ->
       return (Reader.create fd, Writer.create fd)
     | Ok `In_progress ->
       let%bind outcome =
         Deferred.any
           [ (Fd.ready_to fd `Write >>| fun r -> `Ready r)
           ; (interrupt >>| fun () -> `Interrupted)
           ]
       in
       (match outcome with
        | `Interrupted | `Ready (`Bad_fd | `Closed) ->
          let%bind () = close_fd () in
          failwith "IPv6 connect interrupted"
        | `Ready `Ready ->
          (match
             try
               ignore (Core_unix.getpeername raw_fd);
               Ok ()
             with
             | exn -> Error exn
           with
           | Error exn ->
             let%bind () = close_fd () in
             raise exn
           | Ok () -> return (Reader.create fd, Writer.create fd))))
;;

let find_header_end (s : string) : (int * int) option =
  match String.substr_index s ~pattern:"\r\n\r\n" with
  | Some idx -> Some (idx, 4)
  | None ->
    (match String.substr_index s ~pattern:"\n\n" with
     | Some idx -> Some (idx, 2)
     | None -> None)
;;

let parse_status_line (line : string) : int option =
  let trimmed = String.strip line in
  match String.lsplit2 trimmed ~on:' ' with
  | None -> None
  | Some (proto, rest) ->
    if not
         (String.equal proto "HTTP/1.1" || String.equal proto "HTTP/1.0")
    then None
    else (
      let code_str =
        match String.lsplit2 (String.lstrip rest) ~on:' ' with
        | Some (c, _) -> c
        | None -> String.lstrip rest
      in
      if String.length code_str <> 3 || not (String.for_all code_str ~f:Char.is_digit)
      then None
      else Int.of_string_opt code_str)
;;

let max_chunk_line_bytes = 256
let max_trailer_bytes = 8192

let read_fixed_body ~limit ~expected_len ~leftover ~interrupt ~timeout_msg ic =
  let buf = Buffer.create (Int.min expected_len 4096) in
  let initial_take = Int.min (String.length leftover) expected_len in
  if initial_take > 0 then Buffer.add_substring buf leftover ~pos:0 ~len:initial_take;
  let scratch = Bytes.create 4096 in
  let rec loop () =
    if Buffer.length buf >= expected_len
    then return (Ok (Buffer.contents buf))
    else if Ivar.is_full interrupt
    then return (Error timeout_msg)
    else (
      let need = expected_len - Buffer.length buf in
      let to_read = Int.min need (Bytes.length scratch) in
      match%bind Reader.read ic ~len:to_read scratch with
      | `Eof ->
        if Ivar.is_full interrupt
        then return (Error timeout_msg)
        else return (Error "Malformed HTTP response")
      | `Ok n ->
        if Buffer.length buf + n > limit
        then return (Error (sprintf "Response body exceeded limit of %d bytes" limit))
        else (
          Buffer.add_subbytes buf ~pos:0 ~len:n scratch;
          loop ()))
  in
  loop ()
;;

let read_eof_body ~limit ~leftover ~interrupt ~timeout_msg ic =
  if String.length leftover > limit
  then return (Error (sprintf "Response body exceeded limit of %d bytes" limit))
  else (
    let buf = Buffer.create (Int.min limit 4096) in
    Buffer.add_string buf leftover;
    let scratch = Bytes.create 4096 in
    let rec loop () =
      if Ivar.is_full interrupt
      then return (Error timeout_msg)
      else (
        let remaining = limit - Buffer.length buf in
        let to_read = Int.min (remaining + 1) (Bytes.length scratch) in
        match%bind Reader.read ic ~len:to_read scratch with
        | `Eof ->
          if Ivar.is_full interrupt
          then return (Error timeout_msg)
          else return (Ok (Buffer.contents buf))
        | `Ok n ->
          if n > remaining
          then return (Error (sprintf "Response body exceeded limit of %d bytes" limit))
          else (
            Buffer.add_subbytes buf ~pos:0 ~len:n scratch;
            loop ()))
    in
    loop ())
;;

let parse_hex_chunk_size (line : string) : int option =
  let size_part =
    match String.lsplit2 line ~on:';' with
    | Some (s, _) -> String.strip s
    | None -> String.strip line
  in
  let len = String.length size_part in
  if len = 0 || len > 16
  then None
  else if not
            (String.for_all size_part ~f:(function
               | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true
               | _ -> false))
  then None
  else Int.of_string_opt ("0x" ^ size_part)
;;

let max_chunks = 65536

let read_chunked_body ~limit ~leftover ~interrupt ~timeout_msg ic =
  let wire_limit = limit + max_trailer_bytes + 65536 in
  let wire_read = ref (String.length leftover) in
  let in_buf = Buffer.create (Int.max 4096 (String.length leftover)) in
  Buffer.add_string in_buf leftover;
  let in_pos = ref 0 in
  let out = Buffer.create (Int.min limit 4096) in
  let scratch = Bytes.create 4096 in
  let avail () = Buffer.length in_buf - !in_pos in
  let maybe_compact () =
    if !in_pos > 0 && (!in_pos >= 4096 || !in_pos * 2 >= Buffer.length in_buf)
    then (
      let rem = avail () in
      let tail = if rem > 0 then Some (Buffer.sub in_buf ~pos:!in_pos ~len:rem) else None in
      Buffer.clear in_buf;
      Option.iter tail ~f:(Buffer.add_bytes in_buf);
      in_pos := 0)
  in
  let refill () =
    if Ivar.is_full interrupt
    then return (Error timeout_msg)
    else if !wire_read >= wire_limit
    then return (Error (sprintf "Response body exceeded limit of %d bytes" limit))
    else (
      maybe_compact ();
      let to_read = Int.min (wire_limit - !wire_read) (Bytes.length scratch) in
      match%bind Reader.read ic ~len:to_read scratch with
      | `Eof ->
        if Ivar.is_full interrupt
        then return (Error timeout_msg)
        else return (Error "Malformed HTTP response")
      | `Ok n ->
        wire_read := !wire_read + n;
        Buffer.add_subbytes in_buf ~pos:0 ~len:n scratch;
        return (Ok ()))
  in
  let find_crlf_in_buf ~start ~max_len =
    let len = Buffer.length in_buf in
    let stop = Int.min len (start + max_len + 2) in
    let rec scan i =
      if i + 1 >= stop
      then None
      else if Char.equal (Buffer.nth in_buf i) '\r'
              && Char.equal (Buffer.nth in_buf (i + 1)) '\n'
      then Some (i - start)
      else scan (i + 1)
    in
    scan start
  in
  let rec read_crlf_line ~max_len =
    match find_crlf_in_buf ~start:!in_pos ~max_len with
    | Some line_len ->
      let line = Bytes.to_string (Buffer.sub in_buf ~pos:!in_pos ~len:line_len) in
      in_pos := !in_pos + line_len + 2;
      maybe_compact ();
      return (Ok line)
    | None ->
      if avail () > max_len + 2
      then return (Error "Malformed HTTP response")
      else (
        match%bind refill () with
        | Error _ as err -> return err
        | Ok () -> read_crlf_line ~max_len)
  in
  let rec copy_exact_to_out n =
    if n = 0
    then return (Ok ())
    else (
      let a = avail () in
      if a > 0
      then (
        let take = Int.min a n in
        Buffer.add_bytes out (Buffer.sub in_buf ~pos:!in_pos ~len:take);
        in_pos := !in_pos + take;
        maybe_compact ();
        copy_exact_to_out (n - take))
      else (
        match%bind refill () with
        | Error _ as err -> return err
        | Ok () -> copy_exact_to_out n))
  in
  let rec consume_crlf () =
    if avail () >= 2
    then (
      let ok =
        Char.equal (Buffer.nth in_buf !in_pos) '\r'
        && Char.equal (Buffer.nth in_buf (!in_pos + 1)) '\n'
      in
      in_pos := !in_pos + 2;
      maybe_compact ();
      if ok then return (Ok ()) else return (Error "Malformed HTTP response"))
    else (
      match%bind refill () with
      | Error _ as err -> return err
      | Ok () -> consume_crlf ())
  in
  let rec consume_trailers ~remaining_bytes =
    match%bind read_crlf_line ~max_len:(Int.min remaining_bytes max_trailer_bytes) with
    | Error _ as err -> return err
    | Ok "" -> return (Ok (Buffer.contents out))
    | Ok line ->
      let next_rem = remaining_bytes - String.length line - 2 in
      if next_rem < 0
      then return (Error "HTTP response headers exceeded limit")
      else consume_trailers ~remaining_bytes:next_rem
  in
  let rec chunk_loop ~chunk_count =
    if chunk_count >= max_chunks
    then return (Error "Malformed HTTP response")
    else (
      match%bind read_crlf_line ~max_len:max_chunk_line_bytes with
      | Error _ as err -> return err
      | Ok size_line ->
        (match parse_hex_chunk_size size_line with
         | None -> return (Error "Malformed HTTP response")
         | Some 0 -> consume_trailers ~remaining_bytes:max_trailer_bytes
         | Some sz ->
           if sz < 0 || sz > limit - Buffer.length out
           then return (Error (sprintf "Response body exceeded limit of %d bytes" limit))
           else (
             match%bind copy_exact_to_out sz with
             | Error _ as err -> return err
             | Ok () ->
               (match%bind consume_crlf () with
                | Error _ as err -> return err
                | Ok () -> chunk_loop ~chunk_count:(chunk_count + 1)))))
  in
  chunk_loop ~chunk_count:0
;;

let read_bounded_headers_and_body
      ~(max_response_bytes : int)
      ~(interrupt : unit Ivar.t)
      ~(timeout_msg : string)
      (ic : Reader.t)
  : (int * string, string) Result.t Deferred.t
  =
  let hdr_buf = Buffer.create 1024 in
  let scratch = Bytes.create 4096 in
  let rec read_hdrs () =
    if Ivar.is_full interrupt
    then return (Error timeout_msg)
    else (
      let remaining = max_header_bytes - Buffer.length hdr_buf in
      if remaining <= 0
      then return (Error "HTTP response headers exceeded limit")
      else (
        let to_read = Int.min remaining (Bytes.length scratch) in
        match%bind Reader.read ic ~len:to_read scratch with
        | `Eof ->
          if Ivar.is_full interrupt
          then return (Error timeout_msg)
          else return (Error "Connection closed before HTTP response headers")
        | `Ok n ->
          Buffer.add_subbytes hdr_buf ~pos:0 ~len:n scratch;
          let so_far = Buffer.contents hdr_buf in
          (match find_header_end so_far with
           | None ->
             if Buffer.length hdr_buf >= max_header_bytes
             then return (Error "HTTP response headers exceeded limit")
             else read_hdrs ()
           | Some (end_idx, sep_len) ->
             let header_block = String.sub so_far ~pos:0 ~len:end_idx in
             let body_start = end_idx + sep_len in
             let leftover =
               String.sub so_far ~pos:body_start ~len:(String.length so_far - body_start)
             in
             return (Ok (header_block, leftover)))))
  in
  match%bind read_hdrs () with
  | Error _ as err -> return err
  | Ok (header_block, leftover) ->
    let lines =
      String.split_lines header_block
      |> List.map ~f:(fun l ->
        if String.is_suffix l ~suffix:"\r" then String.drop_suffix l 1 else l)
    in
    (match lines with
     | [] -> return (Error "Malformed HTTP response")
     | status_line :: header_lines ->
       if List.length header_lines > max_header_count
       then return (Error "HTTP response contained too many headers")
       else (
         match parse_status_line status_line with
         | None -> return (Error "Malformed HTTP response")
         | Some status_code ->
           let parsed_headers =
             List.fold_result
               header_lines
               ~init:(Cohttp.Header.init ())
               ~f:(fun acc line ->
                 match String.lsplit2 line ~on:':' with
                 | None -> Error "Malformed HTTP response"
                 | Some (k, v) ->
                   let k = String.strip k in
                   if String.is_empty k
                   then Error "Malformed HTTP response"
                   else Ok (Cohttp.Header.add acc k (String.strip v)))
           in
           (match parsed_headers with
            | Error _ as err -> return err
            | Ok headers ->
              if (status_code >= 100 && status_code < 200)
                 || status_code = 204
                 || status_code = 304
              then return (Ok (status_code, ""))
              else (
                let limit = Int.max 1024 max_response_bytes in
                let is_chunked =
                  match Cohttp.Header.get headers "transfer-encoding" with
                  | Some te ->
                    String.is_substring (String.lowercase te) ~substring:"chunked"
                  | None -> false
                in
                if is_chunked
                then
                  read_chunked_body ~limit ~leftover ~interrupt ~timeout_msg ic
                  >>| Result.map ~f:(fun body -> status_code, body)
                else (
                  match Cohttp.Header.get headers "content-length" with
                  | Some cl ->
                    (match Int64.of_string_opt (String.strip cl) with
                     | None -> return (Error "Malformed HTTP response")
                     | Some len when Int64.(len < 0L) ->
                       return (Error "Malformed HTTP response")
                     | Some len when Int64.(len > Int64.of_int limit) ->
                       return
                         (Error
                            (sprintf "Response body exceeded limit of %d bytes" limit))
                     | Some len ->
                       read_fixed_body
                         ~limit
                         ~expected_len:(Int64.to_int_exn len)
                         ~leftover
                         ~interrupt
                         ~timeout_msg
                         ic
                       >>| Result.map ~f:(fun body -> status_code, body))
                  | None ->
                    read_eof_body ~limit ~leftover ~interrupt ~timeout_msg ic
                    >>| Result.map ~f:(fun body -> status_code, body))))))
;;

let request_bounded
      ~(meth : [ `GET | `POST ])
      ~(uri : Uri.t)
      ~(headers : Cohttp.Header.t)
      ?(body_string : string option)
      ~(tls_host : string option)
      ~(max_response_bytes : int)
      ~(timeout : Time_ns.Span.t)
      ~(timeout_msg : string)
      ~(conn_err_msg : string)
      ()
  : (int * string, string) Result.t Deferred.t
  =
  let host = Uri.host_with_default ~default:"" uri in
  let port =
    match Uri.port uri, Uri.scheme uri with
    | Some p, _ -> Some p
    | None, Some "https" -> Some 443
    | None, Some "http" -> Some 80
    | _ -> None
  in
  match port with
  | None -> return (Error "Unsupported URI scheme or missing port")
  | Some port ->
    let interrupt = Ivar.create () in
    let run_http ~ic ~oc =
      let body_len = Option.value_map body_string ~default:0 ~f:String.length in
      (* RFC 3986 / RFC 9110: literal IPv6 hosts MUST be bracketed in the Host header. *)
      let headers =
        match Ipaddr.of_string host with
        | Ok (Ipaddr.V6 _) ->
          let host_hdr =
            match Uri.scheme uri, port with
            | Some "http", 80 | Some "https", 443 -> sprintf "[%s]" host
            | _ -> sprintf "[%s]:%d" host port
          in
          Cohttp.Header.replace headers "Host" host_hdr
        | _ -> headers
      in
      let req =
        Cohttp.Request.make_for_client
          ~headers
          ~chunked:false
          ~body_length:(Int64.of_int body_len)
          (meth :> Cohttp.Code.meth)
          uri
      in
      let%bind () =
        Req_io.write
          (fun w ->
            match body_string with
            | None -> return ()
            | Some s -> Req_io.write_body w s)
          req
          oc
      in
      let%bind () = Writer.flushed oc in
      read_bounded_headers_and_body ~max_response_bytes ~interrupt ~timeout_msg ic
    in
    let request () =
      match%bind resolve_ip ~host with
      | Error err -> return (Error err)
      | Ok ip ->
        let%bind tcp_rd, tcp_wr = connect_tcp ~interrupt:(Ivar.read interrupt) ip port in
        (* Close raw TCP reader/writer immediately when deadline fires so a stalled TLS
           handshake, header read, or body read can NEVER outlive [timeout]. *)
        don't_wait_for
          (let%bind () = Ivar.read interrupt in
           Deferred.all_unit [ Reader.close tcp_rd; Writer.close tcp_wr ]);
        Monitor.protect
          ~finally:(fun () ->
            Deferred.all_unit [ Reader.close tcp_rd; Writer.close tcp_wr ])
          (fun () ->
            match tls_host with
            | None -> run_http ~ic:tcp_rd ~oc:tcp_wr
            | Some tls_hostname ->
              let module Ssl = Async_ssl.Ssl in
              let net_to_ssl = Reader.pipe tcp_rd in
              let ssl_to_net = Writer.pipe tcp_wr in
              let app_to_ssl, app_wr_pipe = Pipe.create () in
              let app_rd_pipe, ssl_to_app = Pipe.create () in
              (match%bind
                 Ssl.client
                   ~hostname:tls_hostname
                   ~verify_modes:[ Ssl.Verify_mode.Verify_peer ]
                   ~app_to_ssl
                   ~ssl_to_app
                   ~net_to_ssl
                   ~ssl_to_net
                   ()
               with
               | Error _ ->
                 Pipe.close app_wr_pipe;
                 Pipe.close_read app_rd_pipe;
                 return (Error conn_err_msg)
               | Ok conn ->
                 let host_verified =
                   match Ssl.Connection.peer_certificate conn with
                   | Some (Ok _) ->
                     Result.is_ok
                       (Ssl.Connection.check_peer_certificate_host conn tls_hostname)
                   | None | Some (Error _) -> false
                 in
                 if not host_verified
                 then (
                   Ssl.Connection.close conn;
                   Pipe.close app_wr_pipe;
                   Pipe.close_read app_rd_pipe;
                   return (Error conn_err_msg))
                 else (
                   let%bind app_rd =
                     Reader.of_pipe (Info.of_string "llm_http_ssl_rd") app_rd_pipe
                   in
                   let%bind app_wr, _ =
                     Writer.of_pipe (Info.of_string "llm_http_ssl_wr") app_wr_pipe
                   in
                   don't_wait_for
                     (let%bind () = Ivar.read interrupt in
                      Ssl.Connection.close conn;
                      Pipe.close app_wr_pipe;
                      Pipe.close_read app_rd_pipe;
                      Deferred.all_unit [ Reader.close app_rd; Writer.close app_wr ]);
                   Monitor.protect
                     ~finally:(fun () ->
                       Ssl.Connection.close conn;
                       Pipe.close app_wr_pipe;
                       Pipe.close_read app_rd_pipe;
                       Deferred.all_unit [ Reader.close app_rd; Writer.close app_wr ])
                     (fun () -> run_http ~ic:app_rd ~oc:app_wr))))
    in
    (match%map Clock_ns.with_timeout timeout (Monitor.try_with request) with
     | `Timeout ->
       Ivar.fill_if_empty interrupt ();
       Error timeout_msg
     | `Result (Error _) ->
       if Ivar.is_full interrupt
       then Error timeout_msg
       else Error conn_err_msg
     | `Result (Ok result) -> result)
;;

let post_json ~host ~port ~path ?api_key ?(allow_lan_http = false) ~timeout ~body_json () =
  match endpoint_for_transport ~allow_lan_http ~host ~port ~path ~api_key with
  | Error reason -> return (Error reason)
  | Ok uri ->
    let tls_host =
      match Uri.scheme uri with
      | Some "http"
        when Option.is_none api_key || (allow_lan_http && is_private_lan_ip host) -> None
      | Some "https" -> Some host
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
    let conn_err_msg =
      if Option.is_some tls_host
      then "Model HTTPS connection or certificate verification failed"
      else "Local model connection failed"
    in
    (match%map
       request_bounded
         ~meth:`POST
         ~uri
         ~headers
         ~body_string:(Yojson.Safe.to_string body_json)
         ~tls_host
         ~max_response_bytes:(4 * 1024 * 1024)
         ~timeout
         ~timeout_msg:"Model request timed out"
         ~conn_err_msg
         ()
     with
     | Error _ as err -> err
     | Ok (status, text) ->
       (* Never follow a redirect or include untrusted error bodies, parser exceptions or
          request headers in telemetry and game transcripts. *)
       if status < 200 || status >= 300
       then Error (sprintf "HTTP %d from model endpoint" status)
       else if Option.exists api_key ~f:(fun key ->
                 String.is_substring text ~substring:key)
       then Error "Model endpoint echoed a credential"
       else (
         try Ok (Yojson.Safe.from_string text) with
         | _ -> Error "Invalid JSON from model endpoint"))
;;

let post_webhook_json
      ?(allow_loopback_http = false)
      ?(max_response_bytes = 65536)
      ~uri
      ?(extra_headers = [])
      ~timeout
      ~body_string
      ()
  =
  let uri_and_tls =
    match Uri.scheme uri, Uri.host uri with
    | Some "https", Some host ->
      (match validate_host host with
       | Ok valid_host -> Ok (uri, Some valid_host)
       | Error err -> Error (Error.to_string_hum err))
    | Some "http", Some host when allow_loopback_http ->
      (match String.lowercase host with
       | "127.0.0.1" | "localhost" -> Ok (Uri.with_host uri (Some "127.0.0.1"), None)
       | "::1" -> Ok (Uri.with_host uri (Some "::1"), None)
       | _ ->
         Error
           "Loopback HTTP webhook is permitted only for 127.0.0.1, ::1, or localhost")
    | _ -> Error "Webhook URL must use HTTPS"
  in
  match uri_and_tls with
  | Error _ as err -> return err
  | Ok (pinned_uri, tls_host) ->
    let headers =
      Cohttp.Header.of_list
        ([ "Content-Type", "application/json"
         ; "Accept", "application/json"
         ; "Connection", "close"
         ]
         @ extra_headers)
    in
    let conn_err_msg =
      if Option.is_some tls_host
      then "Webhook HTTPS connection or certificate verification failed"
      else "Local webhook connection failed"
    in
    request_bounded
      ~meth:`POST
      ~uri:pinned_uri
      ~headers
      ~body_string
      ~tls_host
      ~max_response_bytes
      ~timeout
      ~timeout_msg:"Webhook request timed out"
      ~conn_err_msg
      ()
;;

let request_https
      ~meth
      ~uri
      ?(headers = [])
      ?body_string
      ?(max_response_bytes = 2 * 1024 * 1024)
      ~timeout
      ()
  =
  match Uri.scheme uri, Uri.host uri with
  | Some "https", Some host ->
    (match validate_host host with
     | Error err -> return (Error (Error.to_string_hum err))
     | Ok valid_host ->
       let hdrs = Cohttp.Header.of_list (("Connection", "close") :: headers) in
       request_bounded
         ~meth
         ~uri
         ~headers:hdrs
         ?body_string
         ~tls_host:(Some valid_host)
         ~max_response_bytes
         ~timeout
         ~timeout_msg:"HTTPS request timed out"
         ~conn_err_msg:"HTTPS connection or certificate verification failed"
         ())
  | _ -> return (Error "request_https requires an HTTPS URI with a valid host")
;;

open! Core
open Async
open Quadrille_table_server

let js = "assets/react-vendor-CAH2-Xdv.js"
let css = "assets/index-CPKlt_Wa.css"

let with_server files f =
  Thread_safe.block_on_async_exn (fun () ->
    let data_dir = Filename_unix.temp_dir "quadrille_encoding_" "" in
    let static_dir = Filename.concat data_dir "dist" in
    let path = Filename.concat static_dir in
    Core_unix.mkdir_p (path "assets");
    let%bind () =
      Deferred.List.iter
        (("index.html", "shell") :: files)
        ~how:`Sequential
        ~f:(fun (file, contents) -> Writer.save (path file) ~contents)
    in
    let%bind server = start ~port:0 ~static_dir ~data_dir ~presets:[] () in
    Monitor.protect ~finally:(fun () -> close server) (fun () -> f server path))
;;

let uri server file =
  Uri.of_string (sprintf "http://127.0.0.1:%d/%s" (listening_port server) file)
;;

let get server file accept =
  let headers =
    Cohttp.Header.of_list (List.map accept ~f:(fun value -> "accept-encoding", value))
  in
  let%bind response, body = Cohttp_async.Client.get ~headers (uri server file) in
  let%map body = Cohttp_async.Body.to_string body in
  let status = Cohttp.Code.code_of_status (Cohttp.Response.status response) in
  status, Cohttp.Header.get (Cohttp.Response.headers response), body
;;

let%test_unit "hashed JS negotiates fields, weights, wildcards and identity" =
  with_server
    [ js, "original"; js ^ ".br", "brotli"; js ^ ".gz", "gzip" ]
    (fun server _ ->
      Deferred.List.iter
        ~how:`Sequential
        [ [], `Identity
        ; [ "" ], `Identity
        ; [ "zstd, deflate" ], `Identity
        ; [ "br;q=0.000, gzip;q=0" ], `Identity
        ; [ "br;q=NaN, gzip;q=1.001" ], `Identity
        ; [ "br;q=0.0001, gzip;q=1e0" ], `Identity
        ; [ "br;q=0.8, identity;q=1" ], `Identity
        ; [ "gzip, br" ], `Br
        ; [ "X-GZip, identity;q=0" ], `Gzip
        ; [ "x-gzip;q=0, br;q=0, *;q=1" ], `Identity
        ; [ "x-gzip;q=0, gzip, identity;q=0" ], `Reject
        ; [ "GZIP ; Q=0.8, BR;q=0.801" ], `Br
        ; [ "br;q=0.3"; "gzip;q=0.9" ], `Gzip
        ; [ "br;q=0, gzip, br" ], `Gzip
        ; [ "br;q=bad, *" ], `Gzip
        ; [ "*;q=0.7, br;q=0" ], `Gzip
        ; [ "*;q=0, gzip;q=0.001" ], `Gzip
        ; [ "*;q=0, identity" ], `Identity
        ; [ "*;q=0" ], `Reject
        ; [ "identity;q=0, zstd" ], `Reject
        ]
        ~f:(fun (accept, expected) ->
          let%map status, header, body = get server js accept in
          let expected_status, encoding, contents =
            match expected with
            | `Identity -> 200, None, "original"
            | `Br -> 200, Some "br", "brotli"
            | `Gzip -> 200, Some "gzip", "gzip"
            | `Reject -> 406, None, ""
          in
          [%test_eq: int * string option * string]
            (expected_status, encoding, contents)
            (status, header "content-encoding", body);
          [%test_eq: string option] (Some "Accept-Encoding") (header "vary");
          [%test_eq: string option]
            (Some "application/javascript; charset=utf-8")
            (header "content-type");
          [%test_eq: string option] (Some "nosniff") (header "x-content-type-options");
          let cache =
            if status = 406
            then "private, no-store"
            else "public, max-age=31536000, immutable"
          in
          [%test_eq: string option] (Some cache) (header "cache-control")))
;;

let%test_unit "HEAD and GET cannot serve an unreadable original or its sidecars" =
  with_server
    [ js, "original"; js ^ ".br", "brotli" ]
    (fun server path ->
      Core_unix.chmod (path js) ~perm:0;
      (* A privileged test runner may still be able to read mode 000 files. *)
      if Result.is_ok (Core_unix.access (path js) [ `Read ])
      then return ()
      else
        Deferred.List.iter [ "br"; "identity" ] ~how:`Sequential ~f:(fun accept ->
          let headers = Cohttp.Header.init_with "accept-encoding" accept in
          let%bind head = Cohttp_async.Client.head ~headers (uri server js) in
          let%map status, header, _ = get server js [ accept ] in
          [%test_eq: int] 404 (Cohttp.Code.code_of_status (Cohttp.Response.status head));
          [%test_eq: int] 404 status;
          [%test_eq: string option] (Some "private, no-store") (header "cache-control");
          [%test_eq: string option]
            (Some "private, no-store")
            (Cohttp.Header.get (Cohttp.Response.headers head) "cache-control")))
;;

let%test_unit "only fresh regular sidecars of allowed originals are eligible" =
  with_server
    [ js, "original"
    ; js ^ ".br", "old"
    ; js ^ ".gz", "gzip"
    ; css, "style"
    ; "assets/plain.js", "plain"
    ; "assets/plain.js.br", "ignored"
    ; "assets/missing-12345678.js.br", "orphan"
    ; "index.html.br", "ignored"
    ]
    (fun server path ->
      Core_unix.utimes (path (js ^ ".br")) ~access:1. ~modif:1.;
      Core_unix.symlink ~target:(path "index.html") ~link_name:(path (css ^ ".br"));
      let%bind () =
        Deferred.List.iter
          ~how:`Sequential
          [ js, Some "gzip", "gzip"
          ; css, None, "style"
          ; "assets/plain.js", None, "plain"
          ; "assets/missing-12345678.js", None, "shell"
          ; js ^ ".br", None, "shell"
          ; js ^ ".gz", None, "shell"
          ; "", None, "shell"
          ; "api/health", None, {|{"status":"ok"}|}
          ]
          ~f:(fun (file, encoding, contents) ->
            let%map status, header, body = get server file [ "br, gzip" ] in
            [%test_eq: int * string option * string]
              (200, encoding, contents)
              (status, header "content-encoding", body);
            let varies = String.equal file js || String.equal file css in
            [%test_eq: string option]
              (Option.some_if varies "Accept-Encoding")
              (header "vary"))
      in
      let%map status, _, _ = get server css [ "br, identity;q=0" ] in
      [%test_eq: int] 406 status)
;;

let%test_unit "a dropped CSS transfer can be retried with the same representation" =
  let bytes = String.make (256 * 1024) 'z' in
  with_server
    [ css, "styles"; css ^ ".gz", bytes ]
    (fun server _ ->
      let headers = Cohttp.Header.init_with "accept-encoding" "gzip" in
      let%bind head = Cohttp_async.Client.head ~headers (uri server css) in
      let header = Cohttp.Header.get (Cohttp.Response.headers head) in
      [%test_eq: string option] (Some "gzip") (header "content-encoding");
      [%test_eq: string option]
        (Some (Int.to_string (String.length bytes)))
        (header "content-length");
      let%bind () =
        Tcp.with_connection
          (Tcp.Where_to_connect.of_inet_address (listening_address server))
          (fun _ reader writer ->
            Writer.writef
              writer
              "GET /%s HTTP/1.1\r\nHost: localhost\r\nAccept-Encoding: gzip\r\n\r\n"
              css;
            let%bind () = Writer.flushed writer in
            let prefix = Bytes.create 4096 in
            let%map read = Reader.really_read reader prefix in
            assert (Poly.equal read `Ok);
            assert (String.is_substring (Bytes.to_string prefix) ~substring:"zzzz"))
      in
      let%map status, header, body = get server css [ "br, gzip" ] in
      [%test_eq: int] 200 status;
      [%test_eq: string option] (Some "gzip") (header "content-encoding");
      [%test_eq: string option] (Some "text/css; charset=utf-8") (header "content-type");
      assert (String.equal body bytes))
;;

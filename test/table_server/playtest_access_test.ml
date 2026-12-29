open! Core

let%test_unit "playtest access covers the whole host and requires the invited browser \
               for WS"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let dir = Filename_unix.temp_dir "quadrille_playtest_" "" in
    let invite = String.make 64 'b' in
    let file = Filename.concat dir "invite" in
    let host = "playtest.example" in
    let origin = "https://" ^ host in
    let right_origin = "origin", origin in
    let bearer = "authorization", "Bearer " ^ invite in
    let write_token () =
      Out_channel.write_all file ~data:invite;
      Core_unix.chmod file ~perm:0o600
    in
    write_token ();
    let start
      ?(allowed_origins = [ "https://PlayTest.Example" ])
      ?refine_token
      ?(allow_spark_host_override = false)
      ?engine_upgrade_config
      ?(allow_playtest_engine_upgrade = false)
      ()
      =
      Quadrille_table_server.start
        ~port:0
        ~static_dir:dir
        ~data_dir:dir
        ~presets:[]
        ~allowed_origins
        ?refine_token
        ~allow_spark_host_override
        ?engine_upgrade_config
        ~allow_playtest_engine_upgrade
        ~playtest_invite_file:file
        ()
    in
    let req server ?(meth = `GET) ?(headers = []) ?(host = host) path =
      let port = Quadrille_table_server.listening_port server in
      let uri = Uri.of_string (sprintf "http://127.0.0.1:%d%s" port path) in
      let headers = Cohttp.Header.of_list (("host", host) :: headers) in
      let%bind response, body =
        match meth with
        | `GET -> Cohttp_async.Client.get ~headers uri
        | `POST -> Cohttp_async.Client.post ~headers uri
      in
      let%map body = Cohttp_async.Body.to_string body in
      let status = Cohttp.Code.code_of_status (Cohttp.Response.status response) in
      let headers = Cohttp.Response.headers response in
      assert (not (String.is_substring body ~substring:invite));
      assert (
        Option.equal
          String.equal
          (Cohttp.Header.get headers "cache-control")
          (Some "private, no-store"));
      status, headers, body
    in
    let check server ?(meth = `GET) headers path expected =
      let%map status, _, _ = req server ~meth ~headers path in
      [%test_eq: int] expected status
    in
    let check_game_socket server cookie =
      let open Quadrille_table_server in
      let uri =
        Uri.of_string (sprintf "http://127.0.0.1:%d/ws" (listening_port server))
      in
      let headers = Cohttp.Header.of_list [ "host", host; right_origin; cookie ] in
      let%bind _, socket =
        Cohttp_async_websocket.Client.create ~opcode:`Text ~headers uri
        >>| Or_error.ok_exn
      in
      let reader, writer = Websocket.pipes socket in
      Monitor.protect
        ~finally:(fun () ->
          Pipe.close writer;
          Pipe.close_read reader;
          return ())
        (fun () ->
          Pipe.write_without_pushback
            writer
            (Protocol.encode_client_msg (Ping { ts = 42 }));
          match%map Clock_ns.with_timeout (Time_ns.Span.of_sec 5.) (Pipe.read reader) with
          | `Timeout | `Result `Eof -> failwith "Invited game socket did not answer"
          | `Result (`Ok raw) ->
            [%test_eq: Protocol.Server_msg.t]
              (Pong { ts = 42 })
              (Protocol.decode_server_msg raw |> Or_error.ok_exn))
    in
    let rejected ~reason launch =
      match%bind Monitor.try_with launch with
      | Error err ->
        assert (String.is_substring (Exn.to_string err) ~substring:reason);
        return ()
      | Ok server ->
        let%map () = Quadrille_table_server.close server in
        failwith "Started a playtest with incompatible flags"
    in
    let reason = "require refinement and bot host overrides to be disabled" in
    let refine_token =
      Quadrille_table_server.Refine_api.Owner_token.of_string (String.make 64 'c')
      |> Or_error.ok_exn
    in
    let%bind () = rejected ~reason (fun () -> start ~refine_token ()) in
    let%bind () = rejected ~reason (fun () -> start ~allow_spark_host_override:true ()) in
    let upgrade_cfg =
      Quadrille_table_server.Engine_upgrade.Config.create
        ~webhook_url:"https://hooks.example.com/t3"
        ~hmac_secret:"0123456789abcdef0123456789abcdef"
        ()
      |> Or_error.ok_exn
    in
    let%bind () =
      rejected ~reason:"disable engine upgrade webhooks by default" (fun () ->
        start ~engine_upgrade_config:upgrade_cfg ())
    in
    let%bind () =
      rejected ~reason:"requires explicit client authorization" (fun () ->
        Quadrille_table_server.start
          ~port:0
          ~static_dir:dir
          ~data_dir:dir
          ~presets:[]
          ~engine_upgrade_config:upgrade_cfg
          ())
    in
    let%bind () =
      Deferred.List.iter
        ~how:`Sequential
        [ []
        ; [ "http://playtest.example" ]
        ; [ origin; "https://other.example" ]
        ; [ origin ^ "/" ]
        ]
        ~f:(fun allowed_origins ->
          rejected ~reason:"exactly one HTTPS" (fun () -> start ~allowed_origins ()))
    in
    let%bind server = start () in
    let asset = "assets/ui-12345678.js" in
    Core_unix.mkdir_p (Filename.concat dir "assets");
    let%bind () = Writer.save (Filename.concat dir asset) ~contents:"script" in
    let%bind () = Writer.save (Filename.concat dir (asset ^ ".br")) ~contents:"brotli" in
    let accept = "accept-encoding", "br" in
    let%bind cookie =
      Monitor.protect
        ~finally:(fun () -> Quadrille_table_server.close server)
        (fun () ->
          let%bind status, _, page = req server "/?room=pod" in
          [%test_eq: int] 200 status;
          assert (String.is_substring page ~substring:"Private playtest");
          let%bind () =
            Deferred.List.iter
              ~how:`Sequential
              [ "/api/health"
              ; "/api/bot-presets"
              ; "/api/refine/sessions"
              ; "/assets/ui.js"
              ; "/ws"
              ]
              ~f:(fun path -> check server [] path 403)
          in
          let ws = [ "sec-websocket-key", "test"; "upgrade", "websocket" ] in
          let%bind () = check server [ accept ] ("/" ^ asset) 403 in
          let%bind () = check server (right_origin :: ws) "/ws" 403 in
          let%bind () = check server ~meth:`POST [ bearer ] "/join" 403 in
          let%bind () =
            check
              server
              ~meth:`POST
              [ right_origin; "authorization", "Bearer bad" ]
              "/join"
              403
          in
          let%bind () =
            check
              server
              ~meth:`POST
              [ bearer; "origin", "https://other.example" ]
              "/join"
              403
          in
          let%bind status, headers, _ =
            req server ~meth:`POST ~headers:[ right_origin; bearer ] "/join"
          in
          [%test_eq: int] 200 status;
          let set_cookie = Option.value_exn (Cohttp.Header.get headers "set-cookie") in
          List.iter
            [ "Secure"; "HttpOnly"; "SameSite=Lax"; "Path=/" ]
            ~f:(fun substring -> assert (String.is_substring set_cookie ~substring));
          assert (not (String.is_substring set_cookie ~substring:invite));
          let cookie = "cookie", fst (String.lsplit2_exn set_cookie ~on:';') in
          let%bind rejected_host, _, _ =
            req
              server
              ~headers:[ cookie; right_origin ]
              ~host:"different.example"
              "/api/health"
          in
          [%test_eq: int] 403 rejected_host;
          let%bind status, headers, body = req server ~headers:[ cookie; accept ] ("/" ^ asset) in
          [%test_eq: int * string] (200, "brotli") (status, body);
          [%test_eq: string option] (Some "br") (Cohttp.Header.get headers "content-encoding");
          [%test_eq: string option] (Some "Accept-Encoding") (Cohttp.Header.get headers "vary");
          let%bind () = check server [ cookie ] "/api/health" 200 in
          let%bind () = check server [ cookie ] "/api/bot-presets" 200 in
          let%bind () = check server (cookie :: ws) "/ws" 403 in
          let%bind () = check_game_socket server cookie in
          let%map () =
            check server (cookie :: ("origin", "https://other.example") :: ws) "/ws" 403
          in
          cookie)
    in
    let%bind restarted = start () in
    Monitor.protect
      ~finally:(fun () ->
        Core_unix.unlink file;
        Quadrille_table_server.close restarted)
      (fun () -> check restarted [ cookie ] "/api/health" 403))
;;

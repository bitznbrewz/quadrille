open! Core

let%expect_test "M0 spike: static HTTP page and two-client WebSocket broadcast echo" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let%bind server =
      Quadrille_table_server.start
        ~port:0
        ~static_dir:"/nonexistent_m0_static"
        ~data_dir:"/tmp/quadrille_m0_test"
    in
    let port = Quadrille_table_server.listening_port server in
    Monitor.protect
      ~finally:(fun () -> Quadrille_table_server.close server)
      (fun () ->
        (* 1. Verify HTTP GET returns the static page *)
        let http_uri = Uri.of_string (sprintf "http://127.0.0.1:%d/" port) in
        let%bind resp, body = Cohttp_async.Client.get http_uri in
        let%bind body_str = Cohttp_async.Body.to_string body in
        printf
          "http_status=%d has_title=%b\n"
          (Cohttp.Code.code_of_status (Cohttp.Response.status resp))
          (String.is_substring body_str ~substring:"Quadrille Table");
        (* 2. Connect two WebSocket clients and verify both receive each other's messages *)
        let ws_uri = Uri.of_string (sprintf "http://127.0.0.1:%d/ws" port) in
        let%bind _, ws1 = Cohttp_async_websocket.Client.create ~opcode:`Text ws_uri >>| Or_error.ok_exn in
        let%bind _, ws2 = Cohttp_async_websocket.Client.create ~opcode:`Text ws_uri >>| Or_error.ok_exn in
        let r1, w1 = Websocket.pipes ws1 in
        let r2, w2 = Websocket.pipes ws2 in
        Pipe.write_without_pushback w1 "hello from tab 1";
        let%bind m1 = Pipe.read r1 in
        let%bind m2 = Pipe.read r2 in
        Pipe.write_without_pushback w2 "reply from tab 2";
        let%bind m3 = Pipe.read r1 in
        let%bind m4 = Pipe.read r2 in
        let show = function
          | `Ok s -> s
          | `Eof -> "<eof>"
        in
        printf "tab1_got_1=%s\n" (show m1);
        printf "tab2_got_1=%s\n" (show m2);
        printf "tab1_got_2=%s\n" (show m3);
        printf "tab2_got_2=%s\n" (show m4);
        Pipe.close w1;
        Pipe.close w2;
        return ()));
  [%expect
    {|
    http_status=200 has_title=true
    tab1_got_1=hello from tab 1
    tab2_got_1=hello from tab 1
    tab1_got_2=reply from tab 2
    tab2_got_2=reply from tab 2
    |}]
;;

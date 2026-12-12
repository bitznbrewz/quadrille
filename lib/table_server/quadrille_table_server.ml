open! Core
open Async

type t =
  { server : (Socket.Address.Inet.t, int) Cohttp_async.Server.t
  ; port : int
  }

let fallback_html =
  {|<!doctype html>
<html lang="en">
<head>
  <meta charset="utf-8" />
  <title>Quadrille Table (M0 Spike)</title>
  <style>
    body { font-family: system-ui, sans-serif; background: #12151a; color: #e6e8ec; margin: 2rem; }
    #log { background: #1a1f28; padding: 1rem; border-radius: 6px; min-height: 160px; white-space: pre-wrap; }
    input { padding: 0.5rem; width: 320px; background: #0e1116; color: #fff; border: 1px solid #334; }
    button { padding: 0.5rem 1rem; margin-left: 0.5rem; }
  </style>
</head>
<body>
  <h1>Quadrille Table — WebSocket Echo Spike</h1>
  <div>
    <input id="msg" placeholder="Type a message..." />
    <button id="send">Send</button>
  </div>
  <pre id="log"></pre>
  <script>
    const proto = location.protocol === 'https:' ? 'wss:' : 'ws:';
    const ws = new WebSocket(`${proto}//${location.host}/ws`);
    const log = document.getElementById('log');
    const append = (line) => { log.textContent += line + '\n'; };
    ws.onopen = () => append('[connected]');
    ws.onmessage = (e) => append('< ' + e.data);
    ws.onclose = () => append('[disconnected]');
    document.getElementById('send').onclick = () => {
      const input = document.getElementById('msg');
      if (input.value) { ws.send(input.value); input.value = ''; }
    };
  </script>
</body>
</html>|}
;;

let content_type_for_path path =
  match Filename.split_extension path |> snd with
  | Some "html" -> "text/html; charset=utf-8"
  | Some "js" | Some "mjs" -> "application/javascript; charset=utf-8"
  | Some "css" -> "text/css; charset=utf-8"
  | Some "json" -> "application/json; charset=utf-8"
  | Some "svg" -> "image/svg+xml"
  | Some "png" -> "image/png"
  | Some "ico" -> "image/x-icon"
  | _ -> "application/octet-stream"
;;

let safe_resolve_static ~static_dir ~url_path =
  let clean =
    String.lstrip url_path ~drop:(Char.equal '/')
    |> String.split ~on:'/'
    |> List.filter ~f:(fun seg ->
      (not (String.is_empty seg))
      && (not (String.equal seg "."))
      && (not (String.equal seg "..")))
  in
  let rel =
    match clean with
    | [] -> "index.html"
    | parts -> String.concat ~sep:"/" parts
  in
  Filename.concat static_dir rel
;;

let serve_static ~static_dir req =
  let url_path = Cohttp.Request.uri req |> Uri.path in
  let candidate = safe_resolve_static ~static_dir ~url_path in
  let%bind exists =
    match%map Sys.file_exists candidate with
    | `Yes -> true
    | `No | `Unknown -> false
  in
  let%bind is_dir =
    if not exists
    then return false
    else (
      match%map Sys.is_directory candidate with
      | `Yes -> true
      | `No | `Unknown -> false)
  in
  if exists && not is_dir
  then (
    let headers = Cohttp.Header.init_with "content-type" (content_type_for_path candidate) in
    Cohttp_async.Server.respond_with_file ~headers candidate)
  else (
    let index_path = Filename.concat static_dir "index.html" in
    match%bind Sys.file_exists index_path with
    | `Yes ->
      let headers = Cohttp.Header.init_with "content-type" "text/html; charset=utf-8" in
      Cohttp_async.Server.respond_with_file ~headers index_path
    | `No | `Unknown ->
      let headers = Cohttp.Header.init_with "content-type" "text/html; charset=utf-8" in
      Cohttp_async.Server.respond_string ~headers ~status:`OK fallback_html)
;;

let start ~port ~static_dir ~data_dir =
  ignore data_dir;
  let clients : string Pipe.Writer.t Int.Table.t = Int.Table.create () in
  let next_id = ref 0 in
  let broadcast msg =
    Hashtbl.iter clients ~f:(fun writer ->
      if not (Pipe.is_closed writer) then Pipe.write_without_pushback writer msg)
  in
  let ws_handler =
    Cohttp_async_websocket.Server.create
      ~opcode:`Text
      ~should_process_request:(fun _ _ ~is_websocket_request:_ ->
        Deferred.Or_error.return ())
      ~non_ws_request:(fun ~body:_ _inet req -> serve_static ~static_dir req)
      (fun ~inet:_ ~subprotocol:_ _req ->
        return
          (Cohttp_async_websocket.Server.On_connection.create (fun ws ->
             let id = !next_id in
             incr next_id;
             let reader, writer = Websocket.pipes ws in
             Hashtbl.set clients ~key:id ~data:writer;
             Monitor.protect
               (fun () -> Pipe.iter_without_pushback reader ~f:(fun msg -> broadcast msg))
               ~finally:(fun () ->
                 Hashtbl.remove clients id;
                 return ()))))
  in
  let where_to_listen =
    if port = 0
    then Tcp.Where_to_listen.of_port_chosen_by_os
    else Tcp.Where_to_listen.of_port port
  in
  let%map server =
    Cohttp_async.Server.create_expert
      ~on_handler_error:`Ignore
      where_to_listen
      ws_handler
  in
  let actual_port = Cohttp_async.Server.listening_on server in
  { server; port = actual_port }
;;

let listening_port t = t.port
let close t = Cohttp_async.Server.close t.server
let close_finished t = Cohttp_async.Server.close_finished t.server

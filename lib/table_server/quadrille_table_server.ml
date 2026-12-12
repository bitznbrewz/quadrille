open! Core
open Async

module Protocol = Protocol
module Scryfall = Scryfall
module Room = Room

type t =
  { server : (Socket.Address.Inet.t, int) Cohttp_async.Server.t
  ; port : int
  }

let fallback_html =
  {|<!doctype html>
<html lang="en">
<head>
  <meta charset="utf-8" />
  <title>Quadrille Table</title>
  <style>
    body { font-family: system-ui, sans-serif; background: #10141c; color: #e6e8ec; margin: 2rem; }
    code { background: #1e2533; padding: 2px 6px; border-radius: 4px; }
  </style>
</head>
<body>
  <h1>Quadrille Table</h1>
  <p>Frontend assets were not found in <code>static-dir</code>. Build the web UI with:</p>
  <pre>cd web && npm install && npm run build</pre>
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
  | Some "jpg" | Some "jpeg" -> "image/jpeg"
  | Some "webp" -> "image/webp"
  | Some "woff2" -> "font/woff2"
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
  if String.equal url_path "/api/health"
  then (
    let headers = Cohttp.Header.init_with "content-type" "application/json; charset=utf-8" in
    Cohttp_async.Server.respond_string ~headers ~status:`OK {|{"status":"ok"}|})
  else (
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
      let headers =
        Cohttp.Header.init_with "content-type" (content_type_for_path candidate)
      in
      Cohttp_async.Server.respond_with_file ~headers candidate)
    else (
      let index_path = Filename.concat static_dir "index.html" in
      match%bind Sys.file_exists index_path with
      | `Yes ->
        let headers = Cohttp.Header.init_with "content-type" "text/html; charset=utf-8" in
        Cohttp_async.Server.respond_with_file ~headers index_path
      | `No | `Unknown ->
        let headers = Cohttp.Header.init_with "content-type" "text/html; charset=utf-8" in
        Cohttp_async.Server.respond_string ~headers ~status:`OK fallback_html))
;;

let start ~port ~static_dir ~data_dir ?scryfall_resolver () =
  let cache_dir = Filename.concat data_dir "scryfall_cache" in
  let scryfall = Scryfall.create ~cache_dir ?custom_resolver:scryfall_resolver () in
  let room_manager = Room.Manager.create ~data_dir ~scryfall in
  let ws_handler =
    Cohttp_async_websocket.Server.create
      ~opcode:`Text
      ~should_process_request:(fun _ _ ~is_websocket_request:_ ->
        Deferred.Or_error.return ())
      ~non_ws_request:(fun ~body:_ _inet req -> serve_static ~static_dir req)
      (fun ~inet:_ ~subprotocol:_ _req ->
        return
          (Cohttp_async_websocket.Server.On_connection.create (fun ws ->
             let reader, writer = Websocket.pipes ws in
             Room.Manager.handle_connection room_manager ~reader ~writer)))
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

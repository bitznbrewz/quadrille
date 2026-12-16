open! Core
open Async
open Ppx_yojson_conv_lib.Yojson_conv.Primitives

module Protocol = Protocol
module Scryfall = Scryfall
module Bot_macros = Bot_macros
module Bot_decks = Bot_decks
module Bot_bridge = Bot_bridge
module Bot_seat = Bot_seat
module Rules_deck = Rules_deck
module Rules_log = Rules_log
module Rules_session = Rules_session
module Card_compiler = Card_compiler
module Refine_api = Refine_api
module Room = Room

type t =
  { server : (Socket.Address.Inet.t, int) Cohttp_async.Server.t
  ; port : int
  ; address : Socket.Address.Inet.t
  ; room_manager : Room.Manager.t
  }

type bot_presets_response =
  { sparky_default_host : string
  ; presets : Protocol.Bot_preset_deck.t list
  }
[@@deriving yojson_of]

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
  | Some "webmanifest" -> "application/manifest+json; charset=utf-8"
  | Some "svg" -> "image/svg+xml"
  | Some "png" -> "image/png"
  | Some "jpg" | Some "jpeg" -> "image/jpeg"
  | Some "webp" -> "image/webp"
  | Some "woff2" -> "font/woff2"
  | Some "ico" -> "image/x-icon"
  | _ -> "application/octet-stream"
;;

let static_relative_path url_path =
  let clean =
    String.lstrip url_path ~drop:(Char.equal '/')
    |> String.split ~on:'/'
    |> List.filter ~f:(fun seg ->
      (not (String.is_empty seg))
      && (not (String.equal seg "."))
      && (not (String.equal seg "..")))
  in
  match clean with
  | [] -> "index.html"
  | parts -> String.concat ~sep:"/" parts
;;

let is_hashed_asset relative_path =
  (* Vite emits <name>-<8 URL-safe characters>.<ext>. A hash can itself contain '-'. *)
  let stem, ext = Filename.split_extension (Filename.basename relative_path) in
  String.is_prefix relative_path ~prefix:"assets/"
  && Option.is_some ext
  && String.length stem > 9
  && Char.equal stem.[String.length stem - 9] '-'
  && String.for_all (String.suffix stem 8) ~f:(fun c ->
    Char.is_alphanum c || Char.equal c '-' || Char.equal c '_')
;;

let static_headers relative_path =
  let cache_control =
    if is_hashed_asset relative_path
    then "public, max-age=31536000, immutable"
    else "no-cache"
  in
  Cohttp.Header.of_list
    [ "content-type", content_type_for_path relative_path; "cache-control", cache_control ]
;;

let serve_static ~static_dir ~room_manager req =
  let url_path = Cohttp.Request.uri req |> Uri.path in
  if String.equal url_path "/api/health"
  then (
    let headers = Cohttp.Header.init_with "content-type" "application/json; charset=utf-8" in
    Cohttp_async.Server.respond_string ~headers ~status:`OK {|{"status":"ok"}|})
  else if String.equal url_path "/api/bot-presets"
  then (
    let payload =
      { sparky_default_host = Room.Manager.sparky_default_host room_manager
      ; presets = Room.Manager.preset_summaries room_manager
      }
      |> yojson_of_bot_presets_response
      |> Yojson.Safe.to_string
    in
    let headers = Cohttp.Header.init_with "content-type" "application/json; charset=utf-8" in
    Cohttp_async.Server.respond_string ~headers ~status:`OK payload)
  else (
    let relative_path = static_relative_path url_path in
    let candidate = Filename.concat static_dir relative_path in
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
    then Cohttp_async.Server.respond_with_file ~headers:(static_headers relative_path) candidate
    else (
      let index_path = Filename.concat static_dir "index.html" in
      let headers = static_headers "index.html" in
      match%bind Sys.file_exists index_path with
      | `Yes -> Cohttp_async.Server.respond_with_file ~headers index_path
      | `No | `Unknown ->
        Cohttp_async.Server.respond_string ~headers ~status:`OK fallback_html))
;;

let normalize_origin raw =
  String.strip raw
  |> String.rstrip ~drop:(Char.equal '/')
  |> String.lowercase
;;

let extract_host_name host_header =
  let s = String.strip host_header |> String.lowercase in
  if String.is_prefix s ~prefix:"["
  then (
    match String.index s ']' with
    | Some idx -> String.sub s ~pos:1 ~len:(idx - 1)
    | None -> s)
  else (
    match String.lsplit2 s ~on:':' with
    | Some (h, _port) -> h
    | None -> s)
;;

let is_loopback_host host =
  match String.lowercase host with
  | "localhost" | "127.0.0.1" | "::1" -> true
  | _ -> false
;;

let check_origin ~allowed_origins headers =
  match Cohttp.Header.get headers "origin" with
  | None -> Ok ()
  | Some raw_origin ->
    let trimmed = String.strip raw_origin in
    let normalized = normalize_origin trimmed in
    let normalized_allowed = List.map allowed_origins ~f:normalize_origin in
    if List.mem normalized_allowed normalized ~equal:String.equal
    then Ok ()
    else (
      let uri = Uri.of_string trimmed in
      match Uri.scheme uri, Uri.host uri with
      | Some ("http" | "https"), Some origin_host ->
        let origin_host_l = String.lowercase origin_host in
        if is_loopback_host origin_host_l
        then Ok ()
        else (
          match Cohttp.Header.get headers "host" with
          | Some host_hdr
            when String.equal origin_host_l (extract_host_name host_hdr) -> Ok ()
          | _ -> Or_error.errorf "Forbidden WebSocket Origin: %s" raw_origin)
      | _ -> Or_error.errorf "Invalid WebSocket Origin: %s" raw_origin)
;;

let bind_address_of_host host =
  match String.strip host |> String.lowercase with
  | "" | "127.0.0.1" | "localhost" -> Tcp.Bind_to_address.Localhost
  | "0.0.0.0" | "*" | "::" -> Tcp.Bind_to_address.All_addresses
  | addr -> Tcp.Bind_to_address.Address (Unix.Inet_addr.of_string addr)
;;

let start
      ?(host = "127.0.0.1")
      ~port
      ~static_dir
      ~data_dir
      ?(allowed_origins = [])
      ?max_rooms
      ?snapshot_interval
      ?scryfall_resolver
      ?sparky_config
      ?(allow_spark_host_override = false)
      ?bot_think_delay
      ?presets
      ?catalog_path
      ?custom_card_compiler
      ()
  =
  let cache_dir = Filename.concat data_dir "scryfall_cache" in
  let scryfall = Scryfall.create ~cache_dir ?custom_resolver:scryfall_resolver () in
  let resolved_presets =
    match presets with
    | Some p -> p
    | None -> Bot_decks.load_presets ()
  in
  let room_manager =
    Room.Manager.create
      ?max_rooms
      ?snapshot_interval
      ~data_dir
      ~scryfall
      ?sparky_config
      ~allow_spark_host_override
      ?bot_think_delay
      ~presets:resolved_presets
      ?catalog_path
      ?custom_card_compiler
      ()
  in
  let refine_api =
    Refine_api.create
      ~data_dir
      ?catalog_path
      ~catalog_snapshot:(fun () -> Room.Manager.catalog_snapshot room_manager)
      ~extra_defs_snapshot:(fun () -> Room.Manager.cr_dsl_overlay_snapshot room_manager)
      ~presets:resolved_presets
      ?sparky_config
      ~allow_spark_host_override
      ~allowed_origins
      ()
  in
  let ws_handler =
    Cohttp_async_websocket.Server.create
      ~opcode:`Text
      ~should_process_request:(fun _inet headers ~is_websocket_request ->
        if is_websocket_request
        then return (check_origin ~allowed_origins headers)
        else Deferred.Or_error.return ())
      ~non_ws_request:(fun ~body _inet req ->
        let url_path = Cohttp.Request.uri req |> Uri.path in
        if Refine_api.handles_path url_path
        then Refine_api.handle_request refine_api ~body req
        else serve_static ~static_dir ~room_manager req)
      (fun ~inet:_ ~subprotocol:_ _req ->
        return
          (Cohttp_async_websocket.Server.On_connection.create (fun ws ->
             let reader, writer = Websocket.pipes ws in
             Room.Manager.handle_connection room_manager ~reader ~writer)))
  in
  let bind_addr = bind_address_of_host host in
  let bind_port =
    if port = 0
    then Tcp.Bind_to_port.On_port_chosen_by_os
    else Tcp.Bind_to_port.On_port port
  in
  let where_to_listen = Tcp.Where_to_listen.bind_to bind_addr bind_port in
  let%map server =
    Cohttp_async.Server.create_expert
      ~on_handler_error:`Ignore
      where_to_listen
      ws_handler
  in
  let actual_port = Cohttp_async.Server.listening_on server in
  let inet_addr =
    match bind_addr with
    | Tcp.Bind_to_address.Localhost -> Unix.Inet_addr.localhost
    | Tcp.Bind_to_address.All_addresses -> Unix.Inet_addr.bind_any
    | Tcp.Bind_to_address.Address addr -> addr
  in
  let address = Socket.Address.Inet.create inet_addr ~port:actual_port in
  { server; port = actual_port; address; room_manager }
;;

let listening_port t = t.port
let listening_address t = t.address
let room_manager t = t.room_manager

let close t =
  Room.Manager.close_all_bots t.room_manager;
  let%bind () = Cohttp_async.Server.close t.server in
  Room.Manager.flush_all t.room_manager
;;

let close_finished t = Cohttp_async.Server.close_finished t.server

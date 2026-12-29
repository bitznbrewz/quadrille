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
module Engine_upgrade = Engine_upgrade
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

(* Only serve the Vite output. Even an accidentally shared static/data
   directory must not make room journals, refinement files or dotfiles public. *)
let static_relative_path url_path =
  match String.split url_path ~on:'/' with
  | [ ""; "manifest.webmanifest" ] -> "manifest.webmanifest"
  | [ ""; (("assets" | "icons") as dir); file ]
    when not (String.is_prefix file ~prefix:".")
         && List.mem
              [ "js"; "mjs"; "css"; "svg"; "png"; "jpg"; "jpeg"; "webp"; "woff2"; "ico" ]
              (Filename.split_extension file |> snd |> Option.value ~default:"")
              ~equal:String.equal ->
    Filename.concat dir file
  | _ -> "index.html"
;;

let static_file ~static_dir ~encodings relative_path =
  In_thread.run (fun () ->
    let checked_stat path =
      try
        if not (String.equal (Filename_unix.realpath path) path)
        then None
        else (
          let stat = Core_unix.stat path in
          Option.some_if (Poly.equal stat.st_kind Core_unix.S_REG) stat)
      with
      | _ -> None
    in
    let original =
      let%bind.Option root = Option.try_with (fun () -> Filename_unix.realpath static_dir) in
      let path = Filename.concat root relative_path in
      let%map.Option stat = checked_stat path in
      path, stat
    in
    match original with
    | None -> `Missing
    | Some (path, _) when Result.is_error (Core_unix.access path [ `Read ]) -> `Unreadable
    | Some (path, original) ->
      (* Never serve an orphan, symlink or older copy, even during a rebuild. *)
      let sidecar suffix encoding =
        let path = path ^ suffix in
        match checked_stat path with
        | Some stat
          when Float.(stat.st_mtime >= original.st_mtime)
               && Int64.(stat.st_size > 0L)
               && Result.is_ok (Core_unix.access path [ `Read ]) ->
          Some (`File (path, stat.st_size, Some encoding))
        | _ -> None
      in
      List.find_map encodings ~f:(function
        | `Br -> sidecar ".br" "br"
        | `Gzip -> sidecar ".gz" "gzip"
        | `Identity -> Some (`File (path, original.st_size, None)))
      |> Option.value ~default:`Not_acceptable)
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

let static_headers ~playtest relative_path =
  let cache_control =
    if playtest then "private, no-store"
    else if is_hashed_asset relative_path
    then "public, max-age=31536000, immutable"
    else "no-cache"
  in
  Cohttp.Header.of_list
    [ "content-type", content_type_for_path relative_path
    ; "cache-control", cache_control
    ; "x-content-type-options", "nosniff"
    ; "referrer-policy", "no-referrer"
    ; ( "content-security-policy"
      , "script-src 'self'; object-src 'none'; frame-ancestors 'none'; base-uri 'none'; form-action 'self'" )
    ]
;;

let serve_static ~static_dir ~room_manager ~playtest req =
  let static_headers = static_headers ~playtest in
  let json_headers =
    Cohttp.Header.of_list
      [ "content-type", "application/json; charset=utf-8"
      ; "cache-control", "private, no-store"
      ]
  in
  let url_path = Cohttp.Request.uri req |> Uri.path in
  if String.equal url_path "/api/health"
  then (
    Cohttp_async.Server.respond_string ~headers:json_headers ~status:`OK {|{"status":"ok"}|})
  else if String.equal url_path "/api/bot-presets"
  then (
    let payload =
      { sparky_default_host = Room.Manager.sparky_default_host room_manager
      ; presets = Room.Manager.preset_summaries room_manager
      }
      |> yojson_of_bot_presets_response
      |> Yojson.Safe.to_string
    in
    Cohttp_async.Server.respond_string ~headers:json_headers ~status:`OK payload)
  else (
    let rec serve_file relative_path =
      let headers = static_headers relative_path in
      let headers, encodings =
        match Filename.split_extension relative_path |> snd with
        | Some ("js" | "css") when is_hashed_asset relative_path ->
          ( Cohttp.Header.add headers "vary" "Accept-Encoding"
          , Static_encoding.preferences (Cohttp.Request.headers req) )
        | _ -> headers, [ `Identity ]
      in
      match%bind static_file ~static_dir ~encodings relative_path with
      | `Missing when not (String.equal relative_path "index.html") -> serve_file "index.html"
      | `Missing -> Cohttp_async.Server.respond_string ~headers ~status:`OK fallback_html
      | `Unreadable ->
        let headers = Cohttp.Header.replace headers "cache-control" "private, no-store" in
        Cohttp_async.Server.respond ~headers `Not_found
      | `Not_acceptable ->
        let headers = Cohttp.Header.replace headers "cache-control" "private, no-store" in
        Cohttp_async.Server.respond ~headers `Not_acceptable
      | `File (path, size, encoding) ->
        let headers =
          Option.value_map
            encoding
            ~default:headers
            ~f:(Cohttp.Header.add headers "content-encoding")
        in
        (match Cohttp.Request.meth req with
         | `HEAD ->
           let headers = Cohttp.Header.add headers "content-length" (Int64.to_string size) in
           Cohttp_async.Server.respond ~headers `OK
         | _ -> Cohttp_async.Server.respond_with_file ~headers path)
    in
    serve_file (static_relative_path url_path))
;;

let check_origin = Browser_origin.check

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
      ?refine_token
      ?playtest_invite_file
      ?max_rooms
      ?snapshot_interval
      ?scryfall_resolver
      ?sparky_config
      ?(allow_spark_host_override = false)
      ?bot_think_delay
      ?presets
      ?catalog_path
      ?custom_card_compiler
      ?engine_upgrade_config
      ?(allow_seated_engine_upgrade = false)
      ?(allow_playtest_engine_upgrade = false)
      ()
  =
  let access =
    Option.map playtest_invite_file ~f:(fun file ->
      if Option.is_some refine_token || allow_spark_host_override
      then failwith "Playtests require refinement and bot host overrides to be disabled";
      if Option.is_some engine_upgrade_config && not allow_playtest_engine_upgrade
      then
        failwith
          "Playtests disable engine upgrade webhooks by default (pass \
           -allow-playtest-engine-upgrade to opt in)";
      Playtest_access.load ~allowed_origins file |> Or_error.ok_exn)
  in
  if Option.is_none playtest_invite_file
     && Option.is_some engine_upgrade_config
     && not allow_seated_engine_upgrade
  then
    failwith
      "Engine upgrade webhook requires explicit client authorization (pass \
       -allow-seated-engine-upgrade to allow seated room players to submit requests)";
  let effective_allow_seated_upgrade =
    if Option.is_some playtest_invite_file
    then allow_playtest_engine_upgrade
    else allow_seated_engine_upgrade
  in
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
      ?engine_upgrade_config
      ~allow_seated_engine_upgrade:effective_allow_seated_upgrade
      ()
  in
  let refine_api =
    Refine_api.create
      ~data_dir
      ?owner_token:refine_token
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
      (* Origin rejection is handled below before entering the upgrade library,
         whose default denial path logs the entire request including cookies. *)
      ~should_process_request:(fun _ _ ~is_websocket_request:_ -> Deferred.Or_error.return ())
      ~non_ws_request:(fun ~body:_ _ _ ->
        Cohttp_async.Server.respond_string ~status:`Bad_request "WebSocket upgrade required")
      (fun ~inet:_ ~subprotocol:_ _req ->
        return
          (Cohttp_async_websocket.Server.On_connection.create (fun ws ->
             let reader, writer = Websocket.pipes ws in
             Room.Manager.handle_connection room_manager ~reader ~writer)))
  in
  let handler ~body inet req =
    let path = Cohttp.Request.uri req |> Uri.path in
    let headers = Cohttp.Request.headers req in
    let respond deferred = Deferred.map deferred ~f:(fun response -> `Response response) in
    let reject status =
      respond (Cohttp_async.Server.respond_string ~status "Request rejected")
    in
    (* Authenticate the entire origin before routing an upgrade, API or asset.
       Never pass rejected credentials to the WebSocket library. *)
    let admission =
      Option.value_map access ~default:`Allow ~f:(fun gate -> Playtest_access.check gate req)
    in
    match admission with
    | `Respond response -> respond response
    | `Allow when Refine_api.handles_path path ->
      respond (Refine_api.handle_request refine_api ~body req)
    | `Allow when Cohttp.Header.mem headers "sec-websocket-key" -> (
      match Cohttp.Request.meth req, path, Cohttp.Header.get_multi headers "upgrade" with
      | `GET, "/ws", [ upgrade ] when String.Caseless.equal upgrade "websocket" ->
        (match check_origin ~allowed_origins headers with
         | Error _ -> reject `Forbidden
         | Ok () -> ws_handler ~body inet req)
      | _ -> reject `Bad_request)
    | `Allow -> (
      match Cohttp.Request.meth req with
      | `GET | `HEAD ->
        respond (serve_static ~static_dir ~room_manager ~playtest:(Option.is_some access) req)
      | _ -> reject `Method_not_allowed)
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
      handler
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

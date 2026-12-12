open! Core
open Async

let default_data_dir () =
  match Sys.getenv "XDG_DATA_HOME" with
  | Some dir when not (String.is_empty dir) -> Filename.concat dir "quadrille-table"
  | _ ->
    (match Sys.getenv "HOME" with
     | Some home -> Filename.concat home ".local/share/quadrille-table"
     | None -> "/tmp/quadrille-table")
;;

let serve_command =
  Command.async
    ~summary:"Start the Quadrille Table HTTP + WebSocket server"
    (let%map_open.Command host =
       flag
         "-host"
         (optional_with_default "127.0.0.1" string)
         ~doc:
           "HOST interface to bind to (default: 127.0.0.1; pass 0.0.0.0 to listen on all \
            interfaces)"
     and port =
       flag
         "-port"
         (optional_with_default 8080 int)
         ~doc:"PORT HTTP/WebSocket port (default: 8080)"
     and static_dir =
       flag
         "-static-dir"
         (optional_with_default "web/dist" string)
         ~doc:"DIR directory containing built frontend assets (default: web/dist)"
     and data_dir =
       flag
         "-data-dir"
         (optional string)
         ~doc:
           "DIR directory for room persistence and Scryfall cache (default: \
            ~/.local/share/quadrille-table)"
     and allowed_origins =
       flag
         "-allowed-origin"
         (listed string)
         ~doc:
           "ORIGIN additional allowed WebSocket Origin (repeatable, e.g. \
            https://table.example.com)"
     in
     fun () ->
       let data_dir = Option.value data_dir ~default:(default_data_dir ()) in
       let%bind server =
         Quadrille_table_server.start
           ~host
           ~port
           ~static_dir
           ~data_dir
           ~allowed_origins
           ()
       in
       let actual_port = Quadrille_table_server.listening_port server in
       printf "Quadrille Table listening at http://%s:%d/\n%!" host actual_port;
       printf
         "Note: To let remote friends join, expose this port through a tunnel (e.g. \
          Tailscale Funnel or Cloudflare Tunnel) and pass -allowed-origin if needed.\n\
          %!";
       Quadrille_table_server.close_finished server)
;;

let command =
  Command.group
    ~summary:"Quadrille Table — browser-based rules-assisted virtual tabletop"
    [ "serve", serve_command ]
;;

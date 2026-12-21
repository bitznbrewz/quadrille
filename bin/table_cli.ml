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

let default_spark_host () =
  match Sys.getenv "SPARK_HOST" with
  | Some h when not (String.is_empty (String.strip h)) -> String.strip h
  | _ -> "127.0.0.1"
;;

let default_spark_port () =
  match Sys.getenv "SPARK_PORT" |> Option.bind ~f:Int.of_string_opt with
  | Some p -> p
  | None -> 8000
;;

let default_spark_model () =
  match Sys.getenv "SPARK_MODEL" with
  | Some m when not (String.is_empty (String.strip m)) -> String.strip m
  | _ -> "inkling-2-mini"
;;

let serve_command =
  Command.async
    ~summary:"Start the Quadrille Table HTTP + WebSocket server (with Fourtop AI bots)"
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
           "ORIGIN allowed HTTPS browser origin for WebSocket and refinement (repeatable, e.g. \
            https://table.example.com)"
     and playtest_invite_file =
       flag
         "-playtest-invite-file"
         (optional string)
         ~doc:"FILE private 64-hex invite for the whole site (one HTTPS -allowed-origin required)"
     and refine_token_file =
       flag
         "-refine-token-file"
         (optional string)
         ~doc:"FILE private file with a 64-hex owner token (default: refinement disabled)"
     and spark_host =
       flag
         "-spark-host"
         (optional string)
         ~doc:
           "HOST default Sparky Flare / OpenAI-compatible host for LLM bots (default: \
            $SPARK_HOST or 127.0.0.1)"
     and spark_port =
       flag
         "-spark-port"
         (optional int)
         ~doc:"PORT default Sparky Flare port (default: $SPARK_PORT or 8000)"
     and spark_model =
       flag
         "-model"
         (optional string)
         ~doc:"NAME default Sparky Flare model (default: $SPARK_MODEL or inkling-2-mini)"
     and allow_spark_host_override =
       flag
         "-allow-spark-host-override"
         no_arg
         ~doc:
           " Allow clients to override the Sparky Flare host when adding bots (default: \
            false; disabled to prevent SSRF)"
     in
     fun () ->
       let data_dir = Option.value data_dir ~default:(default_data_dir ()) in
       let refine_token =
         Option.map refine_token_file ~f:(fun path ->
           Quadrille_table_server.Refine_api.Owner_token.load path |> Or_error.ok_exn)
       in
       let valid_spark_host =
         Option.value spark_host ~default:(default_spark_host ())
         |> Quadrille_table_server.Bot_seat.Sparky_config.validate_host
         |> Or_error.ok_exn
       in
       let sparky_config =
         Quadrille_table_server.Bot_seat.Sparky_config.default
           ~host:valid_spark_host
           ~port:(Option.value spark_port ~default:(default_spark_port ()))
           ~model:(Option.value spark_model ~default:(default_spark_model ()))
           ()
       in
       let%bind server =
         Quadrille_table_server.start
           ~host
           ~port
           ~static_dir
           ~data_dir
           ~allowed_origins
           ?refine_token
           ?playtest_invite_file
           ~sparky_config
           ~allow_spark_host_override
           ()
       in
       let actual_port = Quadrille_table_server.listening_port server in
       printf "Quadrille Table listening at http://%s:%d/\n%!" host actual_port;
       if Option.is_some playtest_invite_file
       then printf "Private playtest. Invitation required for Table and /ws. Refinement disabled.\n%!"
       else printf
         "Deck refinement: %s. Protect the entire tunnel hostname with access control, \
          including /ws. An allowed origin does not authenticate players.\n%!"
         (if Option.is_some refine_token then "owner token required" else "disabled");
       Quadrille_table_server.close_finished server)
;;

let command =
  Command.group
    ~summary:"Quadrille Table — browser-based rules-assisted virtual tabletop"
    [ "serve", serve_command ]
;;

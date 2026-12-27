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
  | None -> Quadrille_pod.Openai_agent.Endpoint_config.default_port
;;

let default_spark_model () =
  match Sys.getenv "SPARK_MODEL" with
  | Some m when not (String.is_empty (String.strip m)) -> String.strip m
  | _ -> Quadrille_pod.Openai_agent.Endpoint_config.default_model
;;

let default_spark_api_key_file () =
  match Sys.getenv "SPARK_API_KEY_FILE" with
  | Some p when not (String.is_empty (String.strip p)) -> Some (String.strip p)
  | _ -> None
;;

let default_env_path name =
  match Sys.getenv name with
  | Some p when not (String.is_empty (String.strip p)) -> Some (String.strip p)
  | _ -> None
;;

let read_private_file ~label ~max_bytes path =
  In_channel.with_file path ~f:(fun input ->
    let stat = Core_unix.fstat (Core_unix.descr_of_in_channel input) in
    if (not (Poly.equal stat.st_kind Core_unix.S_REG))
       || stat.st_uid <> Core_unix.geteuid ()
       || stat.st_perm land 0o077 <> 0
    then
      failwithf
        "%s file %s must be a private regular file owned by the server user (chmod 600)"
        label
        path
        ()
    else if Int64.(stat.st_size > Int64.of_int max_bytes)
    then failwithf "%s file %s exceeds maximum size (%d bytes)" label path max_bytes ()
    else (
      let raw = In_channel.input_all input |> String.strip in
      if String.is_empty raw then failwithf "%s file %s is empty" label path () else raw))
;;

let read_api_key_file path = read_private_file ~label:"Model API key" ~max_bytes:4096 path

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
           "HOST default TensorFold / OpenAI-compatible host for card compilation and LLM \
            bots (default: $SPARK_HOST or 127.0.0.1)"
     and spark_port =
       flag
         "-spark-port"
         (optional int)
         ~doc:
           (sprintf
              "PORT default TensorFold / OpenAI port (default: $SPARK_PORT or %d)"
              Quadrille_pod.Openai_agent.Endpoint_config.default_port)
     and spark_model =
       flag
         "-model"
         (optional string)
         ~doc:
           (sprintf
              "NAME default model ID (default: $SPARK_MODEL or %s)"
              Quadrille_pod.Openai_agent.Endpoint_config.default_model)
     and spark_api_key_file =
       flag
         "-spark-api-key-file"
         (optional string)
         ~doc:
           "FILE private chmod-600 file containing the model server Bearer API key \
            (default: $SPARK_API_KEY_FILE)"
     and allow_lan_http =
       flag
         "-allow-lan-http"
         no_arg
         ~doc:
           " CLI-only opt-in to allow HTTP (instead of HTTPS) when connecting to literal \
            private LAN IPs (RFC 1918 / Tailscale CGNAT / loopback) for the model server"
     and allow_spark_host_override =
       flag
         "-allow-spark-host-override"
         no_arg
         ~doc:
           " Allow clients to override the model host when adding bots (default: false; \
            disabled to prevent SSRF)"
     and t3_webhook_url_file =
       flag
         "-t3-webhook-url-file"
         (optional string)
         ~doc:
           "FILE private chmod-600 file containing the HTTPS T3 Code webhook URL for \
            'Request Engine Upgrade' (requires -t3-webhook-secret-file)"
     and t3_webhook_secret_file =
       flag
         "-t3-webhook-secret-file"
         (optional string)
         ~doc:
           "FILE private chmod-600 file containing the HMAC-SHA256 signing secret for the \
            T3 Code webhook (required whenever -t3-webhook-url-file is set)"
     and allow_seated_engine_upgrade =
       flag
         "-allow-seated-engine-upgrade"
         no_arg
         ~doc:
           " Explicitly allow seated room players (non-playtest mode) to trigger \
            'Request Engine Upgrade' (required when configuring a T3 webhook outside \
            playtest mode)"
     and allow_playtest_engine_upgrade =
       flag
         "-allow-playtest-engine-upgrade"
         no_arg
         ~doc:
           " Explicitly allow invited playtest guests to trigger 'Request Engine Upgrade' \
            (disabled by default in playtest mode)"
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
       let api_key =
         Option.first_some spark_api_key_file (default_spark_api_key_file ())
         |> Option.map ~f:read_api_key_file
       in
       let sparky_config =
         Quadrille_table_server.Bot_seat.Sparky_config.default
           ~host:valid_spark_host
           ~port:(Option.value spark_port ~default:(default_spark_port ()))
           ~model:(Option.value spark_model ~default:(default_spark_model ()))
           ?api_key
           ~allow_lan_http
           ()
       in
       let engine_upgrade_config =
         let url_file =
           Option.first_some t3_webhook_url_file (default_env_path "T3_WEBHOOK_URL_FILE")
         in
         let secret_file =
           Option.first_some
             t3_webhook_secret_file
             (default_env_path "T3_WEBHOOK_SECRET_FILE")
         in
         match url_file, secret_file with
         | None, None -> None
         | None, Some _ ->
           failwith
             "-t3-webhook-secret-file was supplied without -t3-webhook-url-file"
         | Some _, None ->
           failwith
             "-t3-webhook-url-file requires -t3-webhook-secret-file (unsigned webhooks \
              are disabled)"
         | Some ufile, Some sfile ->
           let webhook_url =
             Quadrille_table_server.Engine_upgrade.Config.load_url_file ufile
             |> Or_error.ok_exn
           in
           let hmac_secret =
             Quadrille_table_server.Engine_upgrade.Config.load_secret_file sfile
             |> Or_error.ok_exn
           in
           Some
             (Quadrille_table_server.Engine_upgrade.Config.create
                ~webhook_url
                ~hmac_secret
                ()
              |> Or_error.ok_exn)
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
           ?engine_upgrade_config
           ~allow_seated_engine_upgrade
           ~allow_playtest_engine_upgrade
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

open! Core
open Async
module Bracket = Quadrille_core.Bracket
module Card_metadata = Quadrille_core.Card_metadata
module Catalog = Quadrille_core.Catalog
module Color = Quadrille_core.Color
module Color_identity = Quadrille_core.Color_identity
module Decklist = Quadrille_core.Decklist
module Match_runner = Quadrille_pod.Match_runner
module Refine = Quadrille_refine

let default_catalog_candidates =
  [ "catalogs/edh_staples.sexp"
  ; "../catalogs/edh_staples.sexp"
  ; "../../catalogs/edh_staples.sexp"
  ]
;;

let max_request_body_bytes = 512 * 1024

(* Store only a digest of the random owner credential. It is independent of
   seat tokens and never part of a room, snapshot, or API response. *)
module Owner_token = Private_token

type t =
  { store_dir : string
  ; owner_token : Owner_token.t option
  ; catalog : Catalog.t Lazy_deferred.t
  ; catalog_snapshot : (unit -> Catalog.t) option
  ; extra_defs_snapshot :
      (unit -> Quadrille_rules.Cr_card_dsl.Card_def.t String.Map.t) option
  ; presets : Bot_decks.Preset.t list
  ; sparky_config : Bot_seat.Sparky_config.t
  ; allow_spark_host_override : bool
  ; allowed_origins : string list
  ; in_flight : string Hash_set.t
  }

let load_catalog catalog_path =
  match catalog_path with
  | Some path ->
    (match Catalog.load_sexp_file path with
     | Ok c -> c
     | Error _ -> Catalog.empty ())
  | None ->
    (match List.find default_catalog_candidates ~f:Stdlib.Sys.file_exists with
     | Some path ->
       (match Catalog.load_sexp_file path with
        | Ok c -> c
        | Error _ -> Catalog.empty ())
     | None -> Catalog.empty ())
;;

let create
      ~data_dir
      ?owner_token
      ?catalog_path
      ?catalog_snapshot
      ?extra_defs_snapshot
      ?(presets = [])
      ?(sparky_config = Bot_seat.Sparky_config.default ())
      ?(allow_spark_host_override = false)
      ?(allowed_origins = [])
      ()
  =
  { store_dir = Filename.concat data_dir "refine"
  ; owner_token
  ; catalog = Lazy_deferred.create (fun () -> In_thread.run (fun () -> load_catalog catalog_path))
  ; catalog_snapshot
  ; extra_defs_snapshot
  ; presets
  ; sparky_config
  ; allow_spark_host_override
  ; allowed_origins
  ; in_flight = String.Hash_set.create ()
  }
;;

(* Always return a fresh [Catalog.copy] taken on the Async thread before handing
   off to [In_thread.run], so worker threads can never race with [Catalog.add]. *)
let get_catalog_snapshot t : Catalog.t Deferred.t =
  match t.catalog_snapshot with
  | Some f -> return (Catalog.copy (f ()))
  | None ->
    let%map c = Lazy_deferred.force_exn t.catalog in
    Catalog.copy c
;;

(* Capture the immutable [String.Map.t] snapshot on the Async thread before handing
   off to [In_thread.run] or [Evaluator]. *)
let get_extra_defs_snapshot t : Quadrille_rules.Cr_card_dsl.Card_def.t String.Map.t =
  match t.extra_defs_snapshot with
  | Some f -> f ()
  | None -> String.Map.empty
;;

let store_dir t = t.store_dir

let handles_path path =
  String.equal path "/api/refine" || String.is_prefix path ~prefix:"/api/refine/"
;;

let json_headers =
  Cohttp.Header.of_list
    [ "content-type", "application/json; charset=utf-8"
    ; "cache-control", "private, no-store"
    ; "x-content-type-options", "nosniff"
    ]
;;

let respond_json ~status (json : Yojson.Safe.t) =
  let headers =
    match status with
    | `Unauthorized ->
      Cohttp.Header.add json_headers "www-authenticate" {|Bearer realm="Quadrille refinement"|}
    | _ -> json_headers
  in
  Cohttp_async.Server.respond_string
    ~headers
    ~status
    (Yojson.Safe.to_string json)
;;

let respond_error ~status msg =
  respond_json ~status (`Assoc [ "error", `String msg ])
;;

type body_result =
  | Body_ok of (string * Yojson.Safe.t) list
  | Body_too_large of string
  | Body_bad_request of string

let read_json_object_body (body : Cohttp_async.Body.t) : body_result Deferred.t =
  let pipe = Cohttp_async.Body.to_pipe body in
  let buf = Buffer.create 4096 in
  let too_large = ref false in
  let%map () =
    Pipe.iter_without_pushback pipe ~f:(fun chunk ->
      if !too_large
      then ()
      else if Buffer.length buf + String.length chunk > max_request_body_bytes
      then (
        too_large := true;
        Pipe.close_read pipe)
      else Buffer.add_string buf chunk)
  in
  if !too_large
  then Body_too_large (sprintf "Request body exceeds %d bytes" max_request_body_bytes)
  else (
    let raw = String.strip (Buffer.contents buf) in
    if String.is_empty raw
    then Body_ok []
    else (
      try
        match Yojson.Safe.from_string raw with
        | `Assoc fields -> Body_ok fields
        | _ -> Body_bad_request "Request body must be a JSON object"
      with
      | exn -> Body_bad_request (sprintf "Invalid JSON body: %s" (Exn.to_string exn))))
;;

let with_json_object body f =
  match%bind read_json_object_body body with
  | Body_too_large msg -> respond_error ~status:`Request_entity_too_large msg
  | Body_bad_request msg -> respond_error ~status:`Bad_request msg
  | Body_ok fields -> f fields
;;

let field_opt fields key = List.Assoc.find fields key ~equal:String.equal

let opt_string_field fields key =
  match field_opt fields key with
  | None | Some `Null -> Ok None
  | Some (`String s) ->
    let trimmed = String.strip s in
    Ok (if String.is_empty trimmed then None else Some trimmed)
  | Some _ -> Error (sprintf "Field %S must be a string" key)
;;

let opt_int_field fields key =
  match field_opt fields key with
  | None | Some `Null -> Ok None
  | Some (`Int n) -> Ok (Some n)
  | Some _ -> Error (sprintf "Field %S must be an integer" key)
;;

let opt_bool_field fields key =
  match field_opt fields key with
  | None | Some `Null -> Ok None
  | Some (`Bool b) -> Ok (Some b)
  | Some _ -> Error (sprintf "Field %S must be a boolean" key)
;;

let opt_string_list_field fields key =
  match field_opt fields key with
  | None | Some `Null -> Ok None
  | Some (`List xs) ->
    List.fold_result xs ~init:[] ~f:(fun acc item ->
      match item with
      | `String s ->
        let trimmed = String.strip s in
        Ok (if String.is_empty trimmed then acc else trimmed :: acc)
      | _ -> Error (sprintf "Field %S must be an array of strings" key))
    |> Result.map ~f:(fun rev -> Some (List.rev rev))
  | Some _ -> Error (sprintf "Field %S must be an array of strings" key)
;;

let core_color_of_proto : Quadrille_protocol.Card.Color.t -> Color.t = function
  | W -> White
  | U -> Blue
  | B -> Black
  | R -> Red
  | G -> Green
;;

let metadata_of_oracle (c : Quadrille_protocol.Card.Oracle_card.t) : Card_metadata.t =
  let ci =
    List.map c.color_identity ~f:core_color_of_proto |> Color_identity.of_list
  in
  let card_types =
    List.map c.types ~f:(function
      | Land -> Card_metadata.Card_type.Land
      | Creature -> Creature
      | Artifact -> Artifact
      | Enchantment -> Enchantment
      | Instant -> Instant
      | Sorcery -> Sorcery)
  in
  let supertypes =
    if c.is_legendary then [ Card_metadata.Supertype.Legendary ] else []
  in
  let mana_cost =
    Quadrille_core.Mana.Cost.of_generic_and_colors
      ~generic:c.mana_cost.generic
      ~colored:(List.map c.mana_cost.colored ~f:core_color_of_proto)
  in
  Card_metadata.make
    ~name:c.name
    ~mana_cost
    ~supertypes
    ~card_types
    ~color_identity:ci
    ~oracle_text:c.oracle_text
    ?power:c.power
    ?toughness:c.toughness
    ()
;;

let decklist_of_preset (preset : Bot_decks.Preset.t) : (Decklist.t, string) Result.t =
  match preset.kind with
  | `Text_deck text ->
    Decklist.of_string ~name:preset.name text |> Result.map_error ~f:Error.to_string_hum
  | `Pod_deck (deck : Quadrille_rules.Deck.t) ->
    let cmd_entry (card : Quadrille_protocol.Card.Oracle_card.t) =
      Decklist.Entry.make
        ~name:card.name
        ~quantity:1
        ~is_commander:true
        ~metadata:(metadata_of_oracle card)
        ()
    in
    let counts = String.Table.create () in
    let order = Queue.create () in
    List.iter deck.mainboard ~f:(fun c ->
      let key = Refine.Deck_patch.normalize_name c.name in
      match Hashtbl.find counts key with
      | None ->
        Queue.enqueue order key;
        Hashtbl.set counts ~key ~data:(c, 1)
      | Some (orig, n) -> Hashtbl.set counts ~key ~data:(orig, n + 1));
    let mainboard =
      Queue.to_list order
      |> List.map ~f:(fun key ->
        let c, qty = Hashtbl.find_exn counts key in
        Decklist.Entry.make
          ~name:c.name
          ~quantity:qty
          ~is_commander:false
          ~metadata:(metadata_of_oracle c)
          ())
    in
    let auxiliary cards =
      List.map cards ~f:(fun (card : Quadrille_protocol.Card.Oracle_card.t) ->
        Decklist.Entry.make ~name:card.name ~metadata:(metadata_of_oracle card) ())
    in
    Ok
      { Decklist.name = deck.name
      ; commanders = List.map (Quadrille_rules.Deck.commanders deck) ~f:cmd_entry
      ; mainboard
      ; attractions = auxiliary deck.attractions
      ; sideboard = auxiliary deck.wishboard
      ; primer = (if String.is_empty (String.strip deck.primer) then None else Some deck.primer)
      ; warnings = []
      }
;;

let with_session_lock t ~id f =
  if Hash_set.mem t.in_flight id
  then
    respond_error
      ~status:`Conflict
      (sprintf "Refinement operation already running for session %S" id)
  else (
    Hash_set.add t.in_flight id;
    Monitor.protect
      ~finally:(fun () ->
        Hash_set.remove t.in_flight id;
        return ())
      f)
;;

let with_validated_id raw_id f =
  let decoded = Uri.pct_decode raw_id in
  match Refine.Session_store.validate_session_id decoded with
  | Error msg -> respond_error ~status:`Bad_request msg
  | Ok clean_id -> f clean_id
;;

let server_creds_for_endpoint t ~host ~port =
  if String.equal host t.sparky_config.host && Int.equal port t.sparky_config.port
  then t.sparky_config.api_key, t.sparky_config.allow_lan_http
  else None, false
;;

let resolve_sparky_endpoint t fields
  : [ `Ok of string * int * string | `Bad_request of string | `Forbidden of string ]
  =
  match
    ( opt_string_field fields "spark_host"
    , opt_int_field fields "spark_port"
    , opt_string_field fields "model" )
  with
  | Error e, _, _ | _, Error e, _ | _, _, Error e -> `Bad_request e
  | Ok req_host, Ok req_port, Ok req_model ->
    let model = Option.value req_model ~default:t.sparky_config.model in
    if (Option.is_some req_host || Option.is_some req_port)
       && not t.allow_spark_host_override
    then `Forbidden "Server does not allow custom spark_host/spark_port override"
    else (
      let host_res =
        match req_host with
        | None -> Ok t.sparky_config.host
        | Some h ->
          Bot_seat.Sparky_config.validate_host h
          |> Result.map_error ~f:Error.to_string_hum
      in
      let port_res =
        match req_port with
        | None -> Ok t.sparky_config.port
        | Some p when p >= 1 && p <= 65535 -> Ok p
        | Some p -> Error (sprintf "spark_port must be in 1..65535 (got %d)" p)
      in
      match host_res, port_res with
      | Error e, _ | _, Error e -> `Bad_request e
      | Ok host, Ok port -> `Ok (host, port, model))
;;

let merge_proposals_dedup
      ~(keep_existing : Refine.Types.Swap_proposal.t list)
      ~(incoming : Refine.Types.Swap_proposal.t list)
  =
  let norm = Refine.Deck_patch.normalize_name in
  let used_cuts = ref String.Set.empty in
  let used_adds = ref String.Set.empty in
  let used_ids = ref String.Set.empty in
  let acc = Queue.create () in
  let add_prop (p : Refine.Types.Swap_proposal.t) =
    let ck = norm p.cut in
    let ak = norm p.add in
    if (not (Set.mem !used_cuts ck)) && not (Set.mem !used_adds ak)
    then (
      let unique_id =
        if not (Set.mem !used_ids p.id)
        then p.id
        else (
          let rec find_id n =
            let cand = sprintf "%s_%d" p.id n in
            if Set.mem !used_ids cand then find_id (n + 1) else cand
          in
          find_id 2)
      in
      used_cuts := Set.add !used_cuts ck;
      used_adds := Set.add !used_adds ak;
      used_ids := Set.add !used_ids unique_id;
      Queue.enqueue acc { p with id = unique_id })
  in
  List.iter keep_existing ~f:add_prop;
  List.iter incoming ~f:add_prop;
  Queue.to_list acc
;;

let handle_create_session t body =
  with_json_object body (fun fields ->
    let parsed =
      let open Result.Let_syntax in
      let%bind target_int_opt = opt_int_field fields "target_bracket" in
      let%bind target_bracket =
        match target_int_opt with
        | None -> Ok Bracket.Tier.Bracket_3
        | Some n ->
          (match Bracket.Tier.of_int_opt n with
           | Some b -> Ok b
           | None -> Error "target_bracket must be an integer 1..5")
      in
      let%bind engine_str = opt_string_field fields "engine" in
      let%bind engine =
        match engine_str with
        | None -> Ok Match_runner.Engine_kind.Cr_engine
        | Some s ->
          (match Match_runner.Engine_kind.of_string_opt s with
           | Some e -> Ok e
           | None -> Error (sprintf "Invalid engine %S (expected cr)" s))
      in
      let%bind preset_id = opt_string_field fields "preset_id" in
      let%bind deck_text = opt_string_field fields "deck_text" in
      let%bind deck_name = opt_string_field fields "deck_name" in
      let%bind decklist =
        match preset_id, deck_text with
        | Some pid, _ ->
          (match List.find t.presets ~f:(fun p -> String.equal p.id pid) with
           | None -> Error (sprintf "Unknown preset_id %S" pid)
           | Some preset -> decklist_of_preset preset)
        | None, Some txt ->
          let name = Option.value deck_name ~default:"Uploaded Deck" in
          Decklist.of_string ~name txt |> Result.map_error ~f:Error.to_string_hum
        | None, None -> Error "Must provide either deck_text or preset_id"
      in
      let%bind locked_cards =
        opt_string_list_field fields "locked_cards" |> Result.map ~f:(Option.value ~default:[])
      in
      let%bind raw_id = opt_string_field fields "id" in
      let%map explicit_id =
        match raw_id with
        | None -> Ok None
        | Some id ->
          Refine.Session_store.validate_session_id id |> Result.map ~f:Option.some
      in
      target_bracket, engine, decklist, locked_cards, explicit_id
    in
    match parsed with
    | Error e -> respond_error ~status:`Bad_request e
    | Ok (target_bracket, engine, decklist, locked_cards, explicit_id) ->
      let run_create () =
        let%bind catalog = get_catalog_snapshot t in
        let extra_defs = get_extra_defs_snapshot t in
        let%bind res =
          In_thread.run (fun () ->
            match
              Refine.Session_store.create_session
                ~store_dir:t.store_dir
                ?id:explicit_id
                ~decklist
                ~target_bracket
                ~locked_cards
                ~engine
                ()
            with
            | Error e -> Error e
            | Ok sess ->
              let s0 =
                Refine.Evaluator.run_stage_0 ~catalog ~target_bracket ~extra_defs decklist
              in
              Refine.Session_store.update_current_revision
                ~store_dir:t.store_dir
                sess
                ~f:(fun r -> { r with stage_0 = Some s0 }))
        in
        match res with
        | Error e ->
          let status =
            if String.is_substring e ~substring:"already exists"
            then `Conflict
            else `Bad_request
          in
          respond_error ~status e
        | Ok session ->
          respond_json ~status:`Created (Refine.Types.Session.yojson_of_t session)
      in
      (match explicit_id with
       | Some id -> with_session_lock t ~id run_create
       | None -> run_create ()))
;;

let handle_update_config t ~id body =
  with_json_object body (fun fields ->
    let parsed =
      let open Result.Let_syntax in
      let%bind target_int_opt = opt_int_field fields "target_bracket" in
      let%bind target_bracket =
        match target_int_opt with
        | None -> Ok None
        | Some n ->
          (match Bracket.Tier.of_int_opt n with
           | Some b -> Ok (Some b)
           | None -> Error "target_bracket must be an integer 1..5")
      in
      let%bind engine_str = opt_string_field fields "engine" in
      let%bind engine =
        match engine_str with
        | None -> Ok None
        | Some s ->
          (match Match_runner.Engine_kind.of_string_opt s with
           | Some e -> Ok (Some e)
           | None -> Error "engine must be cr")
      in
      let%map locked_cards = opt_string_list_field fields "locked_cards" in
      target_bracket, engine, locked_cards
    in
    match parsed with
    | Error e -> respond_error ~status:`Bad_request e
    | Ok (target_bracket, engine, locked_cards) ->
      with_session_lock t ~id (fun () ->
        match%bind In_thread.run (fun () -> Refine.Session_store.load ~store_dir:t.store_dir ~id) with
        | Error e -> respond_error ~status:`Not_found e
        | Ok session ->
          (match%bind
             In_thread.run (fun () ->
               Refine.Session_store.update_config
                 ~store_dir:t.store_dir
                 ?target_bracket
                 ?locked_cards
                 ?engine
                 session)
           with
           | Error e -> respond_error ~status:`Internal_server_error e
           | Ok updated ->
             respond_json ~status:`OK (Refine.Types.Session.yojson_of_t updated))))
;;

let handle_run_stage t ~id body =
  with_json_object body (fun fields ->
    let parsed =
      let open Result.Let_syntax in
      let%bind stage_raw =
        match field_opt fields "stage" with
        | None | Some `Null -> Ok "1"
        | Some (`Int n) -> Ok (Int.to_string n)
        | Some (`String s) -> Ok (String.lowercase (String.strip s))
        | Some _ -> Error "Field \"stage\" must be an integer (0..3) or string"
      in
      let%bind base_seed =
        opt_int_field fields "base_seed" |> Result.map ~f:(Option.value ~default:42)
      in
      let%bind turn_limit =
        opt_int_field fields "turn_limit"
        |> Result.map ~f:(fun o -> Option.value o ~default:8 |> Int.clamp_exn ~min:3 ~max:15)
      in
      let%bind max_turns =
        opt_int_field fields "max_turns"
        |> Result.map ~f:(fun o -> Option.value o ~default:18 |> Int.clamp_exn ~min:4 ~max:35)
      in
      let%bind concurrency =
        opt_int_field fields "concurrency"
        |> Result.map ~f:(fun o -> Option.value o ~default:4 |> Int.clamp_exn ~min:1 ~max:4)
      in
      let%bind num_games_opt = opt_int_field fields "num_games" in
      let%map use_sparky =
        opt_bool_field fields "use_sparky" |> Result.map ~f:(Option.value ~default:true)
      in
      stage_raw, base_seed, turn_limit, max_turns, concurrency, num_games_opt, use_sparky
    in
    match parsed with
    | Error e -> respond_error ~status:`Bad_request e
    | Ok (stage_raw, base_seed, turn_limit, max_turns, concurrency, num_games_opt, use_sparky) ->
      let sparky_check =
        if String.equal stage_raw "3"
           || String.equal stage_raw "stage_3"
           || String.equal stage_raw "llm"
        then
          if use_sparky
          then (
            match resolve_sparky_endpoint t fields with
            | `Ok (h, p, m) -> `Ok (Some h, p, m)
            | `Bad_request e -> `Bad_request e
            | `Forbidden e -> `Forbidden e)
          else `Ok (None, t.sparky_config.port, t.sparky_config.model)
        else `Ok (None, t.sparky_config.port, t.sparky_config.model)
      in
      (match sparky_check with
       | `Forbidden e -> respond_error ~status:`Forbidden e
       | `Bad_request e -> respond_error ~status:`Bad_request e
       | `Ok (spark_host, spark_port, model) ->
         with_session_lock t ~id (fun () ->
           match%bind
             In_thread.run (fun () -> Refine.Session_store.load ~store_dir:t.store_dir ~id)
           with
           | Error e -> respond_error ~status:`Not_found e
           | Ok session ->
             (match Refine.Session_store.current_decklist session with
              | Error e -> respond_error ~status:`Bad_request e
              | Ok dl ->
                let%bind catalog = get_catalog_snapshot t in
                let extra_defs = get_extra_defs_snapshot t in
                let%bind updated_res =
                  match stage_raw with
                  | "0" | "stage_0" | "static" ->
                    In_thread.run (fun () ->
                      let s0 =
                        Refine.Evaluator.run_stage_0
                          ~catalog
                          ~target_bracket:session.target_bracket
                          ~extra_defs
                          dl
                      in
                      Refine.Session_store.update_current_revision
                        ~store_dir:t.store_dir
                        session
                        ~f:(fun r -> { r with stage_0 = Some s0 }))
                  | "1" | "stage_1" | "goldfish" ->
                    let num_games =
                      Option.value num_games_opt ~default:1000
                      |> Int.clamp_exn ~min:10 ~max:5000
                    in
                    In_thread.run (fun () ->
                      match
                        Refine.Evaluator.run_stage_1
                          ~catalog
                          ~target_bracket:session.target_bracket
                          ~num_games
                          ~turn_limit
                          ~base_seed
                          ~domains:1
                          dl
                      with
                      | Error err -> Error (Error.to_string_hum err)
                      | Ok s1 ->
                        Refine.Session_store.update_current_revision
                          ~store_dir:t.store_dir
                          session
                          ~f:(fun r -> { r with stage_1 = Some s1 }))
                  | "2" | "stage_2" | "pod" | "heuristic" ->
                    let num_games =
                      Option.value num_games_opt ~default:24
                      |> Int.clamp_exn ~min:4 ~max:200
                    in
                    (match%bind
                       Refine.Evaluator.run_stage_2
                         ~catalog
                         ~target_bracket:session.target_bracket
                         ~engine:session.engine
                         ~extra_defs
                         ?benchmark_pod_path:session.benchmark_pod_path
                         ~num_games
                         ~max_turns
                         ~base_seed
                         ~concurrency
                         dl
                     with
                     | Error err -> return (Error (Error.to_string_hum err))
                     | Ok s2 ->
                       In_thread.run (fun () ->
                         Refine.Session_store.update_current_revision
                           ~store_dir:t.store_dir
                           session
                           ~f:(fun r -> { r with stage_2 = Some s2 })))
                  | "3" | "stage_3" | "llm" ->
                    let num_games =
                      Option.value num_games_opt ~default:4 |> Int.clamp_exn ~min:1 ~max:8
                    in
                    let api_key, allow_lan_http =
                      match spark_host with
                      | None -> None, false
                      | Some host -> server_creds_for_endpoint t ~host ~port:spark_port
                    in
                    (match%bind
                       Refine.Evaluator.run_stage_3
                         ~catalog
                         ~target_bracket:session.target_bracket
                         ~engine:session.engine
                         ~extra_defs
                         ?spark_host
                         ~spark_port
                         ~model
                         ?api_key
                         ~allow_lan_http
                         ?benchmark_pod_path:session.benchmark_pod_path
                         ~num_games
                         ~max_turns
                         ~base_seed
                         ~concurrency
                         dl
                     with
                     | Error err -> return (Error (Error.to_string_hum err))
                     | Ok s3 ->
                       In_thread.run (fun () ->
                         Refine.Session_store.update_current_revision
                           ~store_dir:t.store_dir
                           session
                           ~f:(fun r -> { r with stage_3 = Some s3 })))
                  | other ->
                    return (Error (sprintf "Unknown stage %S (expected 0 | 1 | 2 | 3)" other))
                in
                (match updated_res with
                 | Error e -> respond_error ~status:`Bad_request e
                 | Ok updated ->
                   respond_json ~status:`OK (Refine.Types.Session.yojson_of_t updated))))))
;;

let handle_propose t ~id body =
  with_json_object body (fun fields ->
    let parsed =
      let open Result.Let_syntax in
      let%bind max_swaps =
        opt_int_field fields "max_swaps"
        |> Result.map ~f:(fun o -> Option.value o ~default:5 |> Int.clamp_exn ~min:1 ~max:15)
      in
      let%bind evaluate_deltas =
        opt_bool_field fields "evaluate_deltas" |> Result.map ~f:(Option.value ~default:true)
      in
      let%bind delta_games =
        opt_int_field fields "delta_games"
        |> Result.map ~f:(fun o -> Option.value o ~default:200 |> Int.clamp_exn ~min:25 ~max:500)
      in
      let%bind with_llm =
        opt_bool_field fields "with_llm" |> Result.map ~f:(Option.value ~default:false)
      in
      let%map replace_existing =
        opt_bool_field fields "replace" |> Result.map ~f:(Option.value ~default:false)
      in
      max_swaps, evaluate_deltas, delta_games, with_llm, replace_existing
    in
    match parsed with
    | Error e -> respond_error ~status:`Bad_request e
    | Ok (max_swaps, evaluate_deltas, delta_games, with_llm, replace_existing) ->
      let sparky_check =
        if with_llm
        then resolve_sparky_endpoint t fields
        else `Ok (t.sparky_config.host, t.sparky_config.port, t.sparky_config.model)
      in
      (match sparky_check with
       | `Forbidden e -> respond_error ~status:`Forbidden e
       | `Bad_request e -> respond_error ~status:`Bad_request e
       | `Ok (host, port, model) ->
         with_session_lock t ~id (fun () ->
           match%bind
             In_thread.run (fun () -> Refine.Session_store.load ~store_dir:t.store_dir ~id)
           with
           | Error e -> respond_error ~status:`Not_found e
           | Ok session ->
             (match Refine.Session_store.current_decklist session with
              | Error e -> respond_error ~status:`Bad_request e
              | Ok dl ->
                let rev = Refine.Types.Session.current_revision session in
                let%bind catalog = get_catalog_snapshot t in
                let%bind prog_props =
                  In_thread.run (fun () ->
                    Refine.Proposer.propose_programmatic
                      ~catalog
                      ~target_bracket:session.target_bracket
                      ~locked_cards:session.locked_cards
                      ?stage_0:rev.stage_0
                      ?stage_1:rev.stage_1
                      ?stage_2:rev.stage_2
                      ?stage_3:rev.stage_3
                      ~max_swaps
                      ~evaluate_deltas
                      ~delta_games
                      dl)
                in
                let%bind llm_critique, llm_props, llm_warning =
                  if not with_llm
                  then return (None, [], None)
                  else (
                    let api_key, allow_lan_http =
                      server_creds_for_endpoint t ~host ~port
                    in
                    match%map
                      Refine.Proposer.critique_with_llm
                        ~catalog
                        ~target_bracket:session.target_bracket
                        ~locked_cards:session.locked_cards
                        ~host
                        ~port
                        ~model
                        ?api_key
                        ~allow_lan_http
                        ?stage_0:rev.stage_0
                        ?stage_1:rev.stage_1
                        ?stage_2:rev.stage_2
                        ?stage_3:rev.stage_3
                        ~max_swaps
                        ~evaluate_deltas
                        ~delta_games
                        dl
                    with
                    | Ok (crit, props) -> Some crit, props, None
                    | Error e -> None, [], Some e)
                in
                let preserved =
                  if replace_existing
                  then []
                  else
                    List.filter rev.proposals ~f:(fun p ->
                      not
                        (String.equal p.source "programmatic"
                         || String.equal p.source "sparky_llm"))
                in
                let combined =
                  merge_proposals_dedup
                    ~keep_existing:preserved
                    ~incoming:(prog_props @ llm_props)
                in
                (match%bind
                   In_thread.run (fun () ->
                     Refine.Session_store.update_current_revision
                       ~store_dir:t.store_dir
                       session
                       ~f:(fun r ->
                         let stage_3 =
                           match r.stage_3, llm_critique with
                           | Some s3, Some crit -> Some { s3 with llm_critique = Some crit }
                           | cur, _ -> cur
                         in
                         { r with
                           proposals = combined
                         ; llm_critique = Option.first_some llm_critique r.llm_critique
                         ; stage_3
                         }))
                 with
                 | Error e -> respond_error ~status:`Internal_server_error e
                 | Ok updated ->
                   let payload =
                     `Assoc
                       [ "session", Refine.Types.Session.yojson_of_t updated
                       ; ( "llm_warning"
                         , Option.value_map llm_warning ~default:`Null ~f:(fun s -> `String s) )
                       ]
                   in
                   respond_json ~status:`OK payload)))))
;;

let handle_add_proposal t ~id body =
  with_json_object body (fun fields ->
    let parsed =
      let open Result.Let_syntax in
      let%bind cut = opt_string_field fields "cut" in
      let%bind add = opt_string_field fields "add" in
      let%bind reason = opt_string_field fields "reason" in
      let%bind category =
        opt_string_field fields "category" |> Result.map ~f:(Option.value ~default:"human")
      in
      let%bind source =
        opt_string_field fields "source" |> Result.map ~f:(Option.value ~default:"human")
      in
      let%bind evaluate_delta =
        opt_bool_field fields "evaluate_delta" |> Result.map ~f:(Option.value ~default:true)
      in
      match cut, add, reason with
      | Some cut, Some add, Some reason ->
        Ok (cut, add, reason, category, source, evaluate_delta)
      | _ -> Error "cut, add, and reason are required non-empty strings"
    in
    match parsed with
    | Error e -> respond_error ~status:`Bad_request e
    | Ok (cut, add, reason, category, source, evaluate_delta) ->
      with_session_lock t ~id (fun () ->
        match%bind
          In_thread.run (fun () -> Refine.Session_store.load ~store_dir:t.store_dir ~id)
        with
        | Error e -> respond_error ~status:`Not_found e
        | Ok session ->
          let%bind catalog = get_catalog_snapshot t in
          let rev = Refine.Types.Session.current_revision session in
          let existing_ids =
            List.map rev.proposals ~f:(fun p -> p.id) |> String.Set.of_list
          in
          let rec next_id n =
            let cand = sprintf "m%d" n in
            if Set.mem existing_ids cand then next_id (n + 1) else cand
          in
          let prop_id = next_id 1 in
          let%bind res =
            In_thread.run (fun () ->
              match Refine.Session_store.current_decklist session with
              | Error e -> Error e
              | Ok dl ->
                (match
                   Refine.Proposer.build_validated_proposal
                     ~catalog
                     ~target_bracket:session.target_bracket
                     ~locked_cards:session.locked_cards
                     ~decklist:dl
                     ~id:prop_id
                     ~cut
                     ~add
                     ~category
                     ~reason
                     ~source
                     ~evaluate_delta
                     ~delta_games:200
                     ()
                 with
                 | Error e -> Error e
                 | Ok prop ->
                   Refine.Session_store.update_current_revision
                     ~store_dir:t.store_dir
                     session
                     ~f:(fun r -> { r with proposals = r.proposals @ [ prop ] })))
          in
          (match res with
           | Error e -> respond_error ~status:`Bad_request e
           | Ok updated ->
             respond_json ~status:`OK (Refine.Types.Session.yojson_of_t updated))))
;;

let handle_apply t ~id body =
  with_json_object body (fun fields ->
    let parsed =
      let open Result.Let_syntax in
      let%bind proposal_ids =
        opt_string_list_field fields "proposal_ids"
        |> Result.map ~f:(Option.value ~default:[])
      in
      let%bind apply_all =
        opt_bool_field fields "apply_all" |> Result.map ~f:(Option.value ~default:false)
      in
      let%map note = opt_string_field fields "note" in
      proposal_ids, apply_all, note
    in
    match parsed with
    | Error e -> respond_error ~status:`Bad_request e
    | Ok (proposal_ids, apply_all, note) ->
      with_session_lock t ~id (fun () ->
        match%bind
          In_thread.run (fun () -> Refine.Session_store.load ~store_dir:t.store_dir ~id)
        with
        | Error e -> respond_error ~status:`Not_found e
        | Ok session ->
          let%bind catalog = get_catalog_snapshot t in
          let extra_defs = get_extra_defs_snapshot t in
          let%bind res =
            In_thread.run (fun () ->
              match
                Refine.Session_store.apply_proposals
                  ~store_dir:t.store_dir
                  ~catalog
                  ~proposal_ids
                  ~apply_all
                  ?note
                  session
              with
              | Error e -> Error e
              | Ok next_session ->
                (match Refine.Session_store.current_decklist next_session with
                 | Error _ -> Ok next_session
                 | Ok dl ->
                   let s0 =
                     Refine.Evaluator.run_stage_0
                       ~catalog
                       ~target_bracket:next_session.target_bracket
                       ~extra_defs
                       dl
                   in
                   Refine.Session_store.update_current_revision
                     ~store_dir:t.store_dir
                     next_session
                     ~f:(fun r -> { r with stage_0 = Some s0 })))
          in
          (match res with
           | Error e -> respond_error ~status:`Bad_request e
           | Ok updated ->
             respond_json ~status:`OK (Refine.Types.Session.yojson_of_t updated))))
;;

let session_summary (session : Refine.Types.Session.t) =
  `Assoc
    [ "id", `String session.id
    ; "deck_name", `String session.deck_name
    ; "target_bracket", Bracket.Tier.yojson_of_t session.target_bracket
    ; "current_version", `Int session.current_version
    ]
;;

let handle_list_sessions t uri =
  let defaults =
    let host = if t.allow_spark_host_override then t.sparky_config.host else "" in
    [ "sparky_default_host", `String host
    ; "sparky_default_port", `Int t.sparky_config.port
    ; "sparky_default_model", `String t.sparky_config.model
    ]
  in
  let summary = Uri.get_query_param uri "summary" in
  (* Keep encoding even a long first history or a legacy full listing off the
     Async thread. *)
  let%bind body =
    In_thread.run (fun () ->
      let store_dir = t.store_dir in
      let fields =
        match summary with
        | Some "1" ->
          let sessions, first =
            Refine.Session_store.list_summaries ~store_dir ~summarize:session_summary
          in
          let active =
            Option.value_map first ~default:`Null ~f:Refine.Types.Session.yojson_of_t
          in
          [ "sessions", `List sessions; "active_session", active ]
        | Some _ | None ->
          let sessions = Refine.Session_store.list ~store_dir in
          [ "sessions", `List (List.map sessions ~f:Refine.Types.Session.yojson_of_t) ]
      in
      Yojson.Safe.to_string (`Assoc (fields @ defaults)))
  in
  Cohttp_async.Server.respond_string ~headers:json_headers ~status:`OK body
;;

let handle_request t ~body req =
  let meth = Cohttp.Request.meth req in
  let headers = Cohttp.Request.headers req in
  (* Authenticate before origin checks, body parsing, route/ID validation,
     catalog snapshots, disk access or any computation, on every method. *)
  match t.owner_token with
  | None -> respond_error ~status:`Forbidden "Refinement is disabled on this server"
  | Some token when not (Owner_token.authorizes token headers) ->
    respond_error ~status:`Unauthorized "Refinement owner token required"
  | Some _ when Result.is_error (Browser_origin.check ~allowed_origins:t.allowed_origins headers) ->
    respond_error ~status:`Forbidden "Forbidden browser origin"
  | Some _ ->
    let uri = Cohttp.Request.uri req in
    let url_path = Uri.path uri in
    let segments =
      String.lstrip url_path ~drop:(Char.equal '/')
      |> String.split ~on:'/'
      |> List.filter ~f:(fun s -> not (String.is_empty s))
    in
    (match meth, segments with
     | `GET, [ "api"; "refine"; "sessions" ] -> handle_list_sessions t uri
     | `POST, [ "api"; "refine"; "sessions" ] -> handle_create_session t body
     | `GET, [ "api"; "refine"; "sessions"; raw_id ] ->
       with_validated_id raw_id (fun id ->
         match%bind
           In_thread.run (fun () -> Refine.Session_store.load ~store_dir:t.store_dir ~id)
         with
         | Ok sess -> respond_json ~status:`OK (Refine.Types.Session.yojson_of_t sess)
         | Error e -> respond_error ~status:`Not_found e)
     | `DELETE, [ "api"; "refine"; "sessions"; raw_id ] ->
       with_validated_id raw_id (fun id ->
         with_session_lock t ~id (fun () ->
           match%bind
             In_thread.run (fun () -> Refine.Session_store.delete ~store_dir:t.store_dir ~id)
           with
           | Ok () -> respond_json ~status:`OK (`Assoc [ "deleted", `String id ])
           | Error e -> respond_error ~status:`Not_found e))
     | `POST, [ "api"; "refine"; "sessions"; raw_id; "config" ] ->
       with_validated_id raw_id (fun id -> handle_update_config t ~id body)
     | `POST, [ "api"; "refine"; "sessions"; raw_id; "run" ] ->
       with_validated_id raw_id (fun id -> handle_run_stage t ~id body)
     | `POST, [ "api"; "refine"; "sessions"; raw_id; "propose" ] ->
       with_validated_id raw_id (fun id -> handle_propose t ~id body)
     | `POST, [ "api"; "refine"; "sessions"; raw_id; "proposals" ] ->
       with_validated_id raw_id (fun id -> handle_add_proposal t ~id body)
     | `POST, [ "api"; "refine"; "sessions"; raw_id; "apply" ] ->
       with_validated_id raw_id (fun id -> handle_apply t ~id body)
     | _ -> respond_error ~status:`Not_found (sprintf "Unknown refine endpoint: %s" url_path))
;;

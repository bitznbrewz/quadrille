open! Core
open Async
open Quadrille_table
module Dsl = Quadrille_rules.Cr_card_dsl

let max_batch_size = 25
let max_concurrent_jobs = 2
let max_submitted_retention = 2048
let min_secret_length = 16
let max_private_file_bytes = 4096

let sha256_hex (s : string) : string =
  let hash = Cryptokit.hash_string (Cryptokit.Hash.sha256 ()) s in
  Cryptokit.transform_string (Cryptokit.Hexa.encode ()) hash
;;

let sign_payload ~secret ~prefix ~body : string =
  let mac = Cryptokit.hash_string (Cryptokit.MAC.hmac_sha256 secret) body in
  prefix ^ Cryptokit.transform_string (Cryptokit.Hexa.encode ()) mac
;;

module Config = struct
  type t =
    { webhook_url : Uri.t
    ; hmac_secret : string
    ; hmac_header : string
    ; hmac_prefix : string
    ; allow_loopback_http_for_tests : bool
    }

  let is_valid_header_name s =
    (not (String.is_empty s))
    && String.length s <= 64
    && String.for_all s ~f:(fun c ->
      Char.is_alphanum c || Char.equal c '-' || Char.equal c '_')
  ;;

  let create
    ~webhook_url
    ~hmac_secret
    ?(hmac_header = "X-Quadrille-Signature")
    ?(hmac_prefix = "sha256=")
    ?(allow_loopback_http_for_tests = false)
    ()
    : t Or_error.t
    =
    let trimmed = String.strip webhook_url in
    let secret = String.strip hmac_secret in
    if String.is_empty trimmed
    then Or_error.error_string "Webhook URL must not be empty"
    else if String.exists trimmed ~f:(fun c -> Char.to_int c < 33 || Char.to_int c >= 127)
    then Or_error.error_string "Webhook URL contains whitespace or control characters"
    else if String.length secret < min_secret_length
    then
      Or_error.errorf
        "Webhook HMAC secret must be at least %d non-whitespace characters"
        min_secret_length
    else if not (is_valid_header_name hmac_header)
    then Or_error.error_string "Invalid webhook signature header name"
    else (
      let uri = Uri.of_string trimmed in
      let scheme_ok =
        match Uri.scheme uri, Uri.host uri with
        | Some "https", Some host ->
          Result.is_ok (Quadrille_pod.Llm_http.validate_host host)
        | Some "http", Some host when allow_loopback_http_for_tests ->
          (match String.lowercase host with
           | "127.0.0.1" | "::1" | "localhost" -> true
           | _ -> false)
        | _ -> false
      in
      if not scheme_ok
      then Or_error.error_string "Webhook URL must use HTTPS with a valid host"
      else
        Ok
          { webhook_url = uri
          ; hmac_secret = secret
          ; hmac_header
          ; hmac_prefix
          ; allow_loopback_http_for_tests
          })
  ;;

  let load_private_file ~label path =
    Or_error.try_with_join (fun () ->
      In_channel.with_file path ~f:(fun input ->
        let stat = Core_unix.fstat (Core_unix.descr_of_in_channel input) in
        if (not (Poly.equal stat.st_kind Core_unix.S_REG))
           || stat.st_uid <> Core_unix.geteuid ()
           || stat.st_perm land 0o077 <> 0
        then
          Or_error.errorf
            "%s file %s must be a private regular file owned by the server user (chmod \
             600)"
            label
            path
        else if Int64.(stat.st_size > Int64.of_int max_private_file_bytes)
        then
          Or_error.errorf
            "%s file %s exceeds maximum size (%d bytes)"
            label
            path
            max_private_file_bytes
        else (
          let value = In_channel.input_all input |> String.strip in
          if String.is_empty value
          then Or_error.errorf "%s file %s is empty" label path
          else Ok value)))
  ;;

  let load_url_file path = load_private_file ~label:"Webhook URL" path
  let load_secret_file path = load_private_file ~label:"Webhook secret" path
end

module Verified_card = struct
  type t =
    { card : Card_ref.t
    ; scryfall_id : string
    }

  let name t = t.card.name
  let scryfall_id t = t.scryfall_id
  let card_ref t = t.card

  let normalize_opt_id = function
    | None -> None
    | Some s ->
      let t = String.lowercase (String.strip s) in
      if String.is_empty t then None else Some t
  ;;

  let verify_batch ~scryfall (cards : Card_ref.t list) : (t list * string list) Deferred.t
    =
    let seen = String.Hash_set.create () in
    let unique_cards =
      List.filter cards ~f:(fun (c : Card_ref.t) ->
        let key = Dsl.normalize_name c.name in
        if String.is_empty key || Hash_set.mem seen key
        then false
        else (
          Hash_set.add seen key;
          true))
    in
    let query_names = List.map unique_cards ~f:(fun c -> c.name) in
    let%map resolved_map, _warnings = Scryfall.resolve_names scryfall query_names in
    List.partition_map unique_cards ~f:(fun candidate ->
      let key = String.lowercase (String.strip candidate.name) in
      match Map.find resolved_map key with
      | None -> Second candidate.name
      | Some canonical ->
        (match normalize_opt_id canonical.scryfall_id with
         | None -> Second candidate.name
         | Some canonical_id ->
           let id_matches =
             match normalize_opt_id candidate.scryfall_id with
             | None -> true
             | Some client_id -> String.equal client_id canonical_id
           in
           if not id_matches
           then Second candidate.name
           else First { card = canonical; scryfall_id = canonical_id }))
  ;;
end

module Diagnostic = struct
  type t =
    | Uncompiled_fallback
    | Validation_failed
    | Model_unavailable
    | Invalid_model_output
    | Partial_rules_omission
  [@@deriving sexp_of, compare, equal]

  let to_code = function
    | Uncompiled_fallback -> "uncompiled_fallback"
    | Validation_failed -> "validation_failed"
    | Model_unavailable -> "model_unavailable"
    | Invalid_model_output -> "invalid_model_output"
    | Partial_rules_omission -> "partial_rules_omission"
  ;;

  let to_description = function
    | Uncompiled_fallback ->
      "Card has no built-in or runtime-compiled CR rules definition."
    | Validation_failed ->
      "Runtime compiler output failed CR DSL schema or rules validation."
    | Model_unavailable -> "Runtime model endpoint was unavailable during compilation."
    | Invalid_model_output -> "Runtime model returned malformed or unparseable JSON."
    | Partial_rules_omission ->
      "Card currently has partial CR rules coverage and requires full engine support."
  ;;
end

module Card_gap = struct
  type t =
    { card : Verified_card.t
    ; diagnostic : Diagnostic.t
    ; rulings : string list
    }
end

module Submit_result = struct
  type t =
    { submitted_cards : string list
    ; already_requested_cards : string list
    ; message : string
    }
end

type t =
  { config : Config.t option
  ; submitted : String.Hash_set.t
  ; submitted_order : string Queue.t
  ; in_flight : (unit, string) Result.t Deferred.t String.Table.t
  ; active_jobs : int ref
  ; throttle : unit Throttle.t
  }

let create ?config () =
  { config
  ; submitted = String.Hash_set.create ()
  ; submitted_order = Queue.create ()
  ; in_flight = String.Table.create ()
  ; active_jobs = ref 0
  ; throttle = Throttle.create ~continue_on_error:true ~max_concurrent_jobs
  }
;;

let is_configured t = Option.is_some t.config

let try_acquire_job t f =
  if !(t.active_jobs) >= max_concurrent_jobs
  then
    return
      (Error "Engine upgrade service is busy with another request; please retry shortly")
  else (
    incr t.active_jobs;
    Monitor.protect
      ~finally:(fun () ->
        decr t.active_jobs;
        return ())
      (fun () ->
        let%map res = f () in
        Ok res))
;;

let name_keys name =
  let full = Dsl.normalize_name name in
  let front = Dsl.normalize_name (Quadrille_core.Card_metadata.front_face_name name) in
  List.filter [ full; front ] ~f:(fun k -> not (String.is_empty k))
  |> List.dedup_and_sort ~compare:String.compare
;;

let mark_submitted t name =
  List.iter (name_keys name) ~f:(fun key ->
    if not (Hash_set.mem t.submitted key)
    then (
      Hash_set.add t.submitted key;
      Queue.enqueue t.submitted_order key;
      while Queue.length t.submitted_order > max_submitted_retention do
        match Queue.dequeue t.submitted_order with
        | Some oldest -> Hash_set.remove t.submitted oldest
        | None -> ()
      done))
;;

let requested_cards_in t card_names =
  List.filter card_names ~f:(fun name ->
    List.exists (name_keys name) ~f:(fun key -> Hash_set.mem t.submitted key))
  |> List.dedup_and_sort ~compare:String.compare
;;

let json_opt_string = function
  | None -> `Null
  | Some s -> `String s
;;

let face_to_json (f : Card_face.t) : Yojson.Safe.t =
  `Assoc
    [ "name", `String f.name
    ; "type_line", `String f.type_line
    ; "mana_cost", `String f.mana_cost
    ; "oracle_text", `String f.oracle_text
    ; "power", json_opt_string f.power
    ; "toughness", json_opt_string f.toughness
    ; "loyalty", json_opt_string f.loyalty
    ]
;;

let gap_to_json (gap : Card_gap.t) : Yojson.Safe.t =
  let c = Verified_card.card_ref gap.card in
  `Assoc
    [ "name", `String c.name
    ; "scryfall_id", `String (Verified_card.scryfall_id gap.card)
    ; "layout", `String c.layout
    ; "mana_cost", `String c.mana_cost
    ; "cmc", `Int c.cmc
    ; "type_line", `String c.type_line
    ; "oracle_text", `String c.oracle_text
    ; "power", json_opt_string c.power
    ; "toughness", json_opt_string c.toughness
    ; "loyalty", json_opt_string c.loyalty
    ; "faces", `List (List.map c.faces ~f:face_to_json)
    ; "rulings", `List (List.map gap.rulings ~f:(fun r -> `String r))
    ; "diagnostic_code", `String (Diagnostic.to_code gap.diagnostic)
    ; "diagnostic", `String (Diagnostic.to_description gap.diagnostic)
    ]
;;

let build_payload (gaps : Card_gap.t list) : string * Yojson.Safe.t =
  let deduped =
    List.fold gaps ~init:String.Map.empty ~f:(fun acc gap ->
      let key = Dsl.normalize_name (Verified_card.name gap.card) in
      if String.is_empty key then acc else Map.set acc ~key ~data:gap)
    |> Map.to_alist ~key_order:`Increasing
    |> List.map ~f:snd
  in
  let id_fingerprints =
    List.map deduped ~f:(fun gap -> "scryfall:" ^ Verified_card.scryfall_id gap.card)
    |> List.sort ~compare:String.compare
    |> String.concat ~sep:"|"
  in
  let replay_key = sha256_hex ("quadrille-engine-upgrade:v2:" ^ id_fingerprints) in
  let payload : Yojson.Safe.t =
    `Assoc
      [ "event", `String "quadrille.engine_upgrade_requested"
      ; "schema_version", `Int 2
      ; "replay_key", `String replay_key
      ; "coalesce_key", `String "quadrille-engine-upgrade"
      ; "card_count", `Int (List.length deduped)
      ; "cards", `List (List.map deduped ~f:gap_to_json)
      ]
  in
  replay_key, payload
;;

let submit t (gaps : Card_gap.t list) : (Submit_result.t, string) Result.t Deferred.t =
  match t.config with
  | None -> return (Error "Engine upgrade webhook is not configured on this server")
  | Some cfg ->
    let deduped =
      List.fold gaps ~init:String.Map.empty ~f:(fun acc gap ->
        let key = Dsl.normalize_name (Verified_card.name gap.card) in
        if String.is_empty key then acc else Map.set acc ~key ~data:gap)
      |> Map.to_alist ~key_order:`Increasing
    in
    let capped = List.take deduped max_batch_size in
    let already_submitted = Queue.create () in
    let waiting_in_flight = Queue.create () in
    let fresh = Queue.create () in
    List.iter capped ~f:(fun (key, gap) ->
      let name = Verified_card.name gap.card in
      if Hash_set.mem t.submitted key
      then Queue.enqueue already_submitted name
      else (
        match Hashtbl.find t.in_flight key with
        | Some pending -> Queue.enqueue waiting_in_flight (key, name, pending)
        | None -> Queue.enqueue fresh (key, gap)));
    let fresh_list = Queue.to_list fresh in
    let fresh_res_d =
      if List.is_empty fresh_list
      then return (Ok [])
      else (
        let ivar = Ivar.create () in
        let shared = Ivar.read ivar in
        List.iter fresh_list ~f:(fun (key, _) ->
          Hashtbl.set t.in_flight ~key ~data:shared);
        let pending_gaps = List.map fresh_list ~f:snd in
        Monitor.protect
          ~finally:(fun () ->
            Ivar.fill_if_empty ivar (Error "Engine upgrade request aborted unexpectedly");
            List.iter fresh_list ~f:(fun (key, _) -> Hashtbl.remove t.in_flight key);
            return ())
          (fun () ->
            let%map post_res =
              Throttle.enqueue t.throttle (fun () ->
                let _replay_key, payload = build_payload pending_gaps in
                let body_string = Yojson.Safe.to_string payload in
                let extra_headers =
                  [ ( cfg.hmac_header
                    , sign_payload
                        ~secret:cfg.hmac_secret
                        ~prefix:cfg.hmac_prefix
                        ~body:body_string )
                  ]
                in
                match%map
                  Quadrille_pod.Llm_http.post_webhook_json
                    ~allow_loopback_http:cfg.allow_loopback_http_for_tests
                    ~uri:cfg.webhook_url
                    ~extra_headers
                    ~timeout:(Time_ns.Span.of_sec 15.0)
                    ~body_string
                    ()
                with
                | Error reason -> Error reason
                | Ok (status, _body) when status < 200 || status >= 300 ->
                  Error (sprintf "Engine upgrade webhook returned HTTP %d" status)
                | Ok _ -> Ok ())
            in
            Ivar.fill_if_empty ivar post_res;
            match post_res with
            | Error _ as err -> err
            | Ok () ->
              List.iter pending_gaps ~f:(fun g ->
                mark_submitted t (Verified_card.name g.card));
              Ok (List.map pending_gaps ~f:(fun g -> Verified_card.name g.card))))
    in
    let%bind fresh_res = fresh_res_d in
    let%map awaited =
      Deferred.List.map
        ~how:`Parallel
        (Queue.to_list waiting_in_flight)
        ~f:(fun (_key, name, pending) ->
          let%map res = pending in
          name, res)
    in
    let awaited_ok, awaited_errs =
      List.partition_map awaited ~f:(fun (name, res) ->
        match res with
        | Ok () -> First name
        | Error err -> Second (name, err))
    in
    let all_already = Queue.to_list already_submitted @ awaited_ok in
    (match fresh_res, awaited_errs with
     | Error err, [] -> Error err
     | Error err, _ :: _ ->
       let failed_names = List.map awaited_errs ~f:fst |> String.concat ~sep:", " in
       Error (sprintf "%s (also failed for %s)" err failed_names)
     | Ok [], (_, err) :: _ -> Error err
     | Ok submitted_cards, (_, first_err) :: _ ->
       let failed_names = List.map awaited_errs ~f:fst |> String.concat ~sep:", " in
       Error
         (sprintf
            "Engine upgrade partially failed: submitted %d card(s), but failed for %s \
             (%s)"
            (List.length submitted_cards)
            failed_names
            first_err)
     | Ok submitted_cards, [] ->
       let message =
         match submitted_cards, all_already with
         | [], [] -> "No unsupported cards need an engine upgrade"
         | [], _ ->
           let n = List.length all_already in
           sprintf
             "Already requested engine upgrade for %d %s"
             n
             (if n = 1 then "card" else "cards")
         | _, _ ->
           let n = List.length submitted_cards in
           sprintf
             "Requested engine upgrade in T3 Code for %d %s"
             n
             (if n = 1 then "card" else "cards")
       in
       Ok
         { Submit_result.submitted_cards; already_requested_cards = all_already; message })
;;

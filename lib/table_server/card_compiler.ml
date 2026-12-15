open! Core
open Async
open Quadrille_table
module Catalog = Quadrille_core.Catalog
module Dsl = Quadrille_rules.Cr_card_dsl

type compile_request =
  { card : Card_ref.t
  ; need_catalog : bool
  ; need_rules : bool
  ; rulings : string list
  }

type compile_outcome =
  { card_name : string
  ; catalog_entry : Catalog.Entry.t option
  ; rules_def : Dsl.Card_def.t option
  ; rules_status :
      [ `Already_builtin
      | `Compiled_full
      | `Compiled_partial of string
      | `Failed of string
      | `Skipped
      ]
  ; summary : string
  ; sexp_preview : string option
  ; warnings : string list
  }

type custom_compiler = compile_request -> compile_outcome Deferred.t

type t =
  { sparky_config : Bot_seat.Sparky_config.t
  ; throttle : unit Throttle.t
  ; in_flight : compile_outcome Deferred.t String.Table.t
  ; mutable sparky_backoff_until : Time_ns.t option
  ; custom_compiler : custom_compiler option
  }

let create ~sparky_config ?(max_concurrent_jobs = 8) ?custom_compiler () =
  { sparky_config
  ; throttle =
      Throttle.create
        ~continue_on_error:true
        ~max_concurrent_jobs:(Int.max 1 max_concurrent_jobs)
  ; in_flight = String.Table.create ()
  ; sparky_backoff_until = None
  ; custom_compiler
  }
;;

let sparky_config t = t.sparky_config

let sparky_configured t =
  Option.is_some t.custom_compiler
  || ((not (String.is_empty (String.strip t.sparky_config.host)))
      && t.sparky_config.port > 0)
;;

(* -------------------------------------------------------------------------- *)
(* Re-exported pure deterministic fast-path & IR helpers *)
(* -------------------------------------------------------------------------- *)

let sanitize_catalog_abilities = Card_compiler_fast_path.sanitize_catalog_abilities
let build_catalog_entry = Card_compiler_fast_path.build_catalog_entry
let try_fast_path_catalog = Card_compiler_fast_path.try_fast_path_catalog
let try_fast_path_rules = Card_compiler_fast_path.try_fast_path_rules
let extract_json_object = Card_compiler_ir.extract_json_object
let lower_catalog_abilities_json = Card_compiler_ir.lower_catalog_abilities_json
let lower_cr_dsl_json = Card_compiler_ir.lower_cr_dsl_json
let summarize_card_def = Card_compiler_ir.summarize_card_def
let format_user_prompt = Card_compiler_ir.format_user_prompt

(* -------------------------------------------------------------------------- *)
(* Sparky HTTP invocation with 45s timeout and 15s circuit breaker *)
(* -------------------------------------------------------------------------- *)

let call_sparky_json t ~system_prompt ~user_prompt
  : (Yojson.Safe.t, string) Deferred.Result.t
  =
  match t.sparky_backoff_until with
  | Some until_ts when Time_ns.(now () < until_ts) -> return (Error "Sparky unreachable")
  | _ ->
    Throttle.enqueue t.throttle (fun () ->
      match t.sparky_backoff_until with
      | Some until_ts when Time_ns.(now () < until_ts) ->
        return (Error "Sparky unreachable")
      | _ ->
        let endpoint =
          sprintf
            "http://%s:%d/v1/chat/completions"
            t.sparky_config.host
            t.sparky_config.port
        in
        let headers =
          Cohttp.Header.of_list
            [ "Content-Type", "application/json"; "Accept", "application/json" ]
        in
        let uri = Uri.of_string endpoint in
        let post_once ~thinking_budget ~max_tokens =
          let payload : Yojson.Safe.t =
            `Assoc
              [ "model", `String t.sparky_config.model
              ; "temperature", `Float 0.0
              ; "thinking_token_budget", `Int thinking_budget
              ; "max_tokens", `Int max_tokens
              ; "response_format", `Assoc [ "type", `String "json_object" ]
              ; ( "messages"
                , `List
                    [ `Assoc
                        [ "role", `String "system"; "content", `String system_prompt ]
                    ; `Assoc [ "role", `String "user"; "content", `String user_prompt ]
                    ] )
              ]
          in
          let body_str = Yojson.Safe.to_string payload in
          let%map res =
            Clock_ns.with_timeout
              (Time_ns.Span.of_sec 45.0)
              (Monitor.try_with (fun () ->
                 let%bind resp, resp_body =
                   Cohttp_async.Client.post
                     ~headers
                     ~body:(Cohttp_async.Body.of_string body_str)
                     uri
                 in
                 let status = Cohttp.Response.status resp |> Cohttp.Code.code_of_status in
                 let%map text = Cohttp_async.Body.to_string resp_body in
                 status, text))
          in
          match res with
          | `Timeout ->
            t.sparky_backoff_until
            <- Some (Time_ns.add (Time_ns.now ()) (Time_ns.Span.of_sec 15.0));
            `Fatal "Sparky request timed out after 45s"
          | `Result (Error _exn) ->
            t.sparky_backoff_until
            <- Some (Time_ns.add (Time_ns.now ()) (Time_ns.Span.of_sec 15.0));
            `Fatal "Sparky unreachable"
          | `Result (Ok (status, _)) when status < 200 || status >= 300 ->
            `Fatal (sprintf "Sparky returned HTTP %d" status)
          | `Result (Ok (_, text)) ->
            t.sparky_backoff_until <- None;
            (match Or_error.try_with (fun () -> Yojson.Safe.from_string text) with
             | Error err ->
               `Fatal (sprintf "Invalid Sparky HTTP JSON: %s" (Error.to_string_hum err))
             | Ok outer ->
               let content_opt =
                 match Card_compiler_ir.json_field outer "choices" with
                 | Some (`List (first :: _)) ->
                   Option.bind
                     (Card_compiler_ir.json_field first "message")
                     ~f:(fun msg -> Card_compiler_ir.json_string_opt msg "content")
                 | _ -> None
               in
               (match content_opt with
                | None -> `Empty_content
                | Some content ->
                  if String.is_empty (String.strip content)
                  then `Empty_content
                  else (
                    match extract_json_object content with
                    | Ok json -> `Ok json
                    | Error err -> `Fatal (Error.to_string_hum err))))
        in
        (match%bind post_once ~thinking_budget:192 ~max_tokens:1536 with
         | `Ok json -> return (Ok json)
         | `Fatal msg -> return (Error msg)
         | `Empty_content ->
           (match%map post_once ~thinking_budget:64 ~max_tokens:1536 with
            | `Ok json -> Ok json
            | `Fatal msg -> Error msg
            | `Empty_content -> Error "Sparky response missing choices[0].message.content")))
;;

(* -------------------------------------------------------------------------- *)
(* Single-card & batch compilation with deduplication *)
(* -------------------------------------------------------------------------- *)

let rules_status_of_def (def : Dsl.Card_def.t) =
  match def.coverage with
  | Full -> `Compiled_full
  | Partial note -> `Compiled_partial note
  | Fallback -> `Compiled_partial "fallback"
;;

let compile_one_uncached t (req : compile_request) : compile_outcome Deferred.t =
  match t.custom_compiler with
  | Some custom ->
    Throttle.enqueue t.throttle (fun () ->
      match%map Monitor.try_with (fun () -> custom req) with
      | Ok outcome -> outcome
      | Error exn ->
        { card_name = req.card.name
        ; catalog_entry = None
        ; rules_def = None
        ; rules_status =
            (if req.need_rules
             then `Failed (sprintf "Custom compiler raised: %s" (Exn.to_string exn))
             else `Skipped)
        ; summary = "Compilation error"
        ; sexp_preview = None
        ; warnings = [ Exn.to_string exn ]
        })
  | None ->
    let card = req.card in
    let fast_catalog = if req.need_catalog then try_fast_path_catalog card else None in
    let rules_builtin = req.need_rules && Dsl.has_builtin card.name in
    let fast_rules =
      if req.need_rules && not rules_builtin then try_fast_path_rules card else None
    in
    let catalog_needs_llm = req.need_catalog && Option.is_none fast_catalog in
    let rules_needs_llm =
      req.need_rules && (not rules_builtin) && Option.is_none fast_rules
    in
    if (not catalog_needs_llm) && not rules_needs_llm
    then (
      let rules_def, rules_status, warnings, summary, sexp_preview =
        if not req.need_rules
        then None, `Skipped, [], "Catalog compiled (fast-path)", None
        else if rules_builtin
        then None, `Already_builtin, [], "Built-in CR rules", None
        else (
          match fast_rules with
          | Some (def, warns) ->
            ( Some def
            , rules_status_of_def def
            , warns
            , summarize_card_def def
            , Some (Sexp.to_string_hum (Dsl.Card_def.sexp_of_t def)) )
          | None -> None, `Skipped, [], "", None)
      in
      return
        { card_name = card.name
        ; catalog_entry = fast_catalog
        ; rules_def
        ; rules_status
        ; summary
        ; sexp_preview
        ; warnings
        })
    else (
      let system_prompt =
        if rules_needs_llm
        then Card_compiler_ir.combined_cr_dsl_system_prompt
        else Card_compiler_ir.catalog_only_system_prompt
      in
      let user_prompt = Card_compiler_ir.format_user_prompt ~card ~rulings:req.rulings in
      match%map call_sparky_json t ~system_prompt ~user_prompt with
      | Error err_msg ->
        let rules_def, rules_status, warns, summary, sexp_preview =
          if not req.need_rules
          then None, `Skipped, [ err_msg ], err_msg, None
          else if rules_builtin
          then None, `Already_builtin, [ err_msg ], "Built-in CR rules", None
          else (
            match fast_rules with
            | Some (def, w) ->
              ( Some def
              , rules_status_of_def def
              , err_msg :: w
              , summarize_card_def def
              , Some (Sexp.to_string_hum (Dsl.Card_def.sexp_of_t def)) )
            | None -> None, `Failed err_msg, [ err_msg ], err_msg, None)
        in
        { card_name = card.name
        ; catalog_entry = fast_catalog
        ; rules_def
        ; rules_status
        ; summary
        ; sexp_preview
        ; warnings = warns
        }
      | Ok json ->
        let catalog_entry =
          if not req.need_catalog
          then None
          else (
            match fast_catalog with
            | Some _ as hit -> hit
            | None ->
              let abilities = lower_catalog_abilities_json ~card json in
              Some (build_catalog_entry card abilities))
        in
        if not rules_needs_llm
        then (
          let rules_def, rules_status, warns, summary, sexp_preview =
            if not req.need_rules
            then None, `Skipped, [], "Catalog compiled", None
            else if rules_builtin
            then None, `Already_builtin, [], "Built-in CR rules", None
            else (
              match fast_rules with
              | Some (def, w) ->
                ( Some def
                , rules_status_of_def def
                , w
                , summarize_card_def def
                , Some (Sexp.to_string_hum (Dsl.Card_def.sexp_of_t def)) )
              | None -> None, `Skipped, [], "Catalog compiled", None)
          in
          { card_name = card.name
          ; catalog_entry
          ; rules_def
          ; rules_status
          ; summary
          ; sexp_preview
          ; warnings = warns
          })
        else (
          match lower_cr_dsl_json ~card json with
          | Ok (validated_def, warns) ->
            { card_name = card.name
            ; catalog_entry
            ; rules_def = Some validated_def
            ; rules_status = rules_status_of_def validated_def
            ; summary = summarize_card_def validated_def
            ; sexp_preview =
                Some (Sexp.to_string_hum (Dsl.Card_def.sexp_of_t validated_def))
            ; warnings = warns
            }
          | Error err_msg ->
            { card_name = card.name
            ; catalog_entry
            ; rules_def = None
            ; rules_status = `Failed err_msg
            ; summary = sprintf "CR validation failed: %s" err_msg
            ; sexp_preview = None
            ; warnings = [ err_msg ]
            }))
;;

let dedup_key (req : compile_request) =
  sprintf
    "%s|%b|%b"
    (String.lowercase (String.strip req.card.name))
    req.need_catalog
    req.need_rules
;;

let compile_one t (req : compile_request) : compile_outcome Deferred.t =
  let key = dedup_key req in
  match Hashtbl.find t.in_flight key with
  | Some pending -> pending
  | None ->
    let d =
      Monitor.protect
        ~finally:(fun () ->
          Hashtbl.remove t.in_flight key;
          return ())
        (fun () -> compile_one_uncached t req)
    in
    Hashtbl.set t.in_flight ~key ~data:d;
    d
;;

let compile_batch t ?on_progress (requests : compile_request list)
  : compile_outcome list Deferred.t
  =
  let total = List.length requests in
  let notify ~completed ~current_card ~stage =
    Option.iter on_progress ~f:(fun f -> f ~completed ~total ~current_card ~stage)
  in
  if total = 0
  then (
    notify ~completed:0 ~current_card:None ~stage:Protocol.Compile_stage.Complete;
    return [])
  else (
    let completed = ref 0 in
    notify ~completed:0 ~current_card:None ~stage:Protocol.Compile_stage.Compiling;
    let%map outcomes =
      Deferred.List.map ~how:`Parallel requests ~f:(fun req ->
        let%map outcome = compile_one t req in
        incr completed;
        notify
          ~completed:!completed
          ~current_card:(Some req.card.name)
          ~stage:
            (if !completed >= total
             then Protocol.Compile_stage.Persisting
             else Protocol.Compile_stage.Compiling);
        outcome)
    in
    outcomes)
;;

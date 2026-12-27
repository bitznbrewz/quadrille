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

type ir_source =
  | Fast_path
  | Llm_ir of Yojson.Safe.t

type compile_outcome =
  { card_name : string
  ; source_card : Card_ref.t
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
  ; ir_source : ir_source option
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
(* TensorFold / OpenAI-compatible HTTP invocation with 90s timeout & backoff  *)
(* -------------------------------------------------------------------------- *)

let chat_message role content : Yojson.Safe.t =
  `Assoc [ "role", `String role; "content", `String content ]
;;

(* Strict RFC 8259 JSON syntax validator: rejects Yojson's permissive extensions such
   as C/C++ comments (/* ... */, // ...), unquoted object keys, trailing commas, and
   trailing garbage after the root object. *)
let validate_rfc8259_json_object (s : string) : unit Or_error.t =
  let len = String.length s in
  let pos = ref 0 in
  let skip_ws () =
    while
      !pos < len
      &&
      match s.[!pos] with
      | ' ' | '\t' | '\n' | '\r' -> true
      | _ -> false
    do
      incr pos
    done
  in
  let fail msg = failwith msg in
  let parse_string () =
    if !pos >= len || not (Char.equal s.[!pos] '"') then fail "expected '\"'";
    incr pos;
    let rec loop () =
      if !pos >= len then fail "unterminated string";
      let c = s.[!pos] in
      incr pos;
      match c with
      | '"' -> ()
      | '\\' ->
        if !pos >= len then fail "unterminated escape";
        let esc = s.[!pos] in
        incr pos;
        (match esc with
         | '"' | '\\' | '/' | 'b' | 'f' | 'n' | 'r' | 't' -> loop ()
         | 'u' ->
           if !pos + 4 > len then fail "incomplete \\u escape";
           for i = 0 to 3 do
             match s.[!pos + i] with
             | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> ()
             | _ -> fail "invalid hex in \\u escape"
           done;
           pos := !pos + 4;
           loop ()
         | _ -> fail "invalid escape character")
      | c when Char.to_int c < 0x20 -> fail "unescaped control character in string"
      | _ -> loop ()
    in
    loop ()
  in
  let parse_number () =
    if !pos < len && Char.equal s.[!pos] '-' then incr pos;
    if !pos >= len then fail "invalid number";
    (match s.[!pos] with
     | '0' -> incr pos
     | '1' .. '9' ->
       incr pos;
       while !pos < len && Char.is_digit s.[!pos] do
         incr pos
       done
     | _ -> fail "invalid number");
    if !pos < len && Char.equal s.[!pos] '.'
    then (
      incr pos;
      if !pos >= len || not (Char.is_digit s.[!pos]) then fail "invalid fraction";
      while !pos < len && Char.is_digit s.[!pos] do
        incr pos
      done);
    if !pos < len && (Char.equal s.[!pos] 'e' || Char.equal s.[!pos] 'E')
    then (
      incr pos;
      if !pos < len && (Char.equal s.[!pos] '+' || Char.equal s.[!pos] '-')
      then incr pos;
      if !pos >= len || not (Char.is_digit s.[!pos]) then fail "invalid exponent";
      while !pos < len && Char.is_digit s.[!pos] do
        incr pos
      done)
  in
  let parse_literal lit =
    let n = String.length lit in
    if !pos + n <= len && String.equal (String.sub s ~pos:!pos ~len:n) lit
    then pos := !pos + n
    else fail "invalid literal"
  in
  let rec parse_value () =
    skip_ws ();
    if !pos >= len then fail "unexpected end of JSON";
    match s.[!pos] with
    | '"' -> parse_string ()
    | '{' -> parse_object ()
    | '[' -> parse_array ()
    | 't' -> parse_literal "true"
    | 'f' -> parse_literal "false"
    | 'n' -> parse_literal "null"
    | '-' | '0' .. '9' -> parse_number ()
    | _ -> fail "unexpected token in JSON"
  and parse_array () =
    incr pos;
    skip_ws ();
    if !pos < len && Char.equal s.[!pos] ']'
    then incr pos
    else (
      let rec elem () =
        parse_value ();
        skip_ws ();
        if !pos >= len
        then fail "unterminated array"
        else if Char.equal s.[!pos] ','
        then (
          incr pos;
          elem ())
        else if Char.equal s.[!pos] ']'
        then incr pos
        else fail "expected ',' or ']' in array"
      in
      elem ())
  and parse_object () =
    incr pos;
    skip_ws ();
    if !pos < len && Char.equal s.[!pos] '}'
    then incr pos
    else (
      let rec field () =
        skip_ws ();
        parse_string ();
        skip_ws ();
        if !pos >= len || not (Char.equal s.[!pos] ':') then fail "expected ':'";
        incr pos;
        parse_value ();
        skip_ws ();
        if !pos >= len
        then fail "unterminated object"
        else if Char.equal s.[!pos] ','
        then (
          incr pos;
          field ())
        else if Char.equal s.[!pos] '}'
        then incr pos
        else fail "expected ',' or '}' in object"
      in
      field ())
  in
  Or_error.try_with (fun () ->
    skip_ws ();
    if !pos >= len || not (Char.equal s.[!pos] '{')
    then fail "expected top-level JSON object";
    parse_object ();
    skip_ws ();
    if !pos <> len then fail "unexpected trailing tokens after JSON object")
;;

let strict_parse_json_object (raw : string) : Yojson.Safe.t Or_error.t =
  let strip_leading_think s =
    let t = String.strip s in
    if String.is_prefix t ~prefix:"<think>"
    then (
      match String.substr_index t ~pattern:"</think>" with
      | Some idx -> String.strip (String.drop_prefix t (idx + String.length "</think>"))
      | None -> t)
    else t
  in
  let strip_single_fence s =
    let t = String.strip s in
    if String.is_prefix t ~prefix:"```" && String.is_suffix t ~suffix:"```"
    then (
      let inner = String.drop_suffix t 3 in
      match String.lsplit2 inner ~on:'\n' with
      | Some (header_line, rest) ->
        let tag = String.lowercase (String.strip header_line) in
        if String.equal tag "```" || String.equal tag "```json"
        then String.strip rest
        else t
      | None -> t)
    else t
  in
  let cleaned = raw |> strip_leading_think |> strip_single_fence in
  match validate_rfc8259_json_object cleaned with
  | Error _ as err -> err
  | Ok () ->
    (match Or_error.try_with (fun () -> Yojson.Safe.from_string cleaned) with
     | Error err ->
       Or_error.errorf "Strict JSON parse failed: %s" (Error.to_string_hum err)
     | Ok (`Assoc _ as obj) -> Ok obj
     | Ok _ -> Or_error.error_string "Strict JSON parse expected a top-level JSON object")
;;

let call_model_messages
  t
  ~(messages : Yojson.Safe.t list)
  ~reasoning_effort
  ~max_tokens
  ?(strict_json = false)
  ()
  : (Yojson.Safe.t, string) Deferred.Result.t
  =
  match t.sparky_backoff_until with
  | Some until_ts when Time_ns.(now () < until_ts) -> return (Error "Model server unreachable")
  | _ ->
    Throttle.enqueue t.throttle (fun () ->
      match t.sparky_backoff_until with
      | Some until_ts when Time_ns.(now () < until_ts) ->
        return (Error "Model server unreachable")
      | _ ->
        let post_once ~effort ~tokens =
          let payload : Yojson.Safe.t =
            `Assoc
              [ "model", `String t.sparky_config.model
              ; "temperature", `Float 0.0
              ; "reasoning_effort", `String effort
              ; "max_tokens", `Int tokens
              ; "response_format", `Assoc [ "type", `String "json_object" ]
              ; "messages", `List messages
              ]
          in
          let%map res =
            Quadrille_pod.Llm_http.post_json
              ~host:t.sparky_config.host
              ~port:t.sparky_config.port
              ~path:"/v1/chat/completions"
              ?api_key:t.sparky_config.api_key
              ~allow_lan_http:t.sparky_config.allow_lan_http
              ~timeout:(Time_ns.Span.of_sec 90.0)
              ~body_json:payload
              ()
          in
          match res with
          | Error reason ->
            t.sparky_backoff_until
            <- Some (Time_ns.add (Time_ns.now ()) (Time_ns.Span.of_sec 15.0));
            `Fatal reason
          | Ok outer ->
            t.sparky_backoff_until <- None;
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
                 let parsed =
                   if strict_json
                   then strict_parse_json_object content
                   else extract_json_object content
                 in
                 match parsed with
                 | Ok json -> `Ok json
                 | Error err -> `Fatal (Error.to_string_hum err)))
        in
        (match%bind post_once ~effort:reasoning_effort ~tokens:max_tokens with
         | `Ok json -> return (Ok json)
         | `Fatal msg -> return (Error msg)
         | `Empty_content ->
           (match%map post_once ~effort:"none" ~tokens:2048 with
            | `Ok json -> Ok json
            | `Fatal msg -> Error msg
            | `Empty_content -> Error "Model response missing choices[0].message.content")))
;;

let max_validator_repair_turns = 2

let repair_prompt ~error_msg =
  sprintf
    "Your previous JSON failed Quadrille's CR validator with:\n\
     %s\n\n\
     Fix the JSON so it strictly follows the schema and passes validation. Never include \
     top-level printed metadata keys (name, mana_cost, type, subtypes, power, toughness). \
     If a mechanic cannot be expressed honestly in this IR, set \"coverage\": \"partial\" \
     and explain what is omitted in \"omissions\". Return ONLY one valid JSON object."
    error_msg
;;

let semantic_audit_prompt ~summary =
  sprintf
    "Audit your compiled JSON (summary: %s) against the exact Oracle text above for subtle \
     rules bugs:\n\
     1) Controller vs opponent / previous_controller mix-ups (e.g., 'You lose life' must \
     target controller, NOT previous_controller).\n\
     2) Opponent-pays vs controller-pays optional payments (use \
     affected_player_may_pay_to_prevent when an opponent may pay to prevent a trigger).\n\
     3) Equip timing (standard Equip activations MUST use timing 'sorcery_speed').\n\
     4) Top-level extra_keywords leaking keywords granted to equipped/enchanted permanents \
     or created tokens.\n\
     5) Any omitted or simplified clause (MUST be coverage 'partial' with omissions).\n\
     If your JSON is completely accurate, return {\"verdict\":\"ok\"}. Otherwise return the \
     corrected full card JSON object (including \"coverage\" and all rules fields)."
    summary
;;

type audit_response =
  | Confirmed_ok
  | Replacement of Yojson.Safe.t
  | Malformed of string

let parse_audit_response (json : Yojson.Safe.t) : audit_response =
  match json with
  | `Assoc [ (k, `String v) ]
    when String.equal k "verdict"
         && String.equal (String.lowercase (String.strip v)) "ok" -> Confirmed_ok
  | `Assoc fields ->
    (match List.Assoc.find fields ~equal:String.equal "verdict" with
     | Some _ ->
       Malformed
         "Audit verdict=ok must be an exact {\"verdict\":\"ok\"} object with no extra \
          fields"
     | None ->
       if List.is_empty fields
       then Malformed "Audit returned an empty JSON object"
       else (
         match List.Assoc.find fields ~equal:String.equal "coverage" with
         | Some (`String cov) ->
           (match String.lowercase (String.strip cov) with
            | "full" | "partial" -> Replacement json
            | other ->
              Malformed
                (sprintf
                   "Audit replacement has invalid \"coverage\" value %S (expected \
                    \"full\" or \"partial\")"
                   other))
         | Some _ ->
           Malformed "Audit replacement \"coverage\" must be \"full\" or \"partial\""
         | None ->
           Malformed "Audit replacement JSON is missing required \"coverage\" field"))
  | _ -> Malformed "Audit response was not a JSON object"
;;

(* Count only executable rules clauses — excluding [extra_keywords] because printed
   keywords are automatically re-extracted during lowering and must not mask a
   replacement that erased triggers, activated abilities, statics, or spell effects. *)
let has_executable_rules (def : Dsl.Card_def.t) =
  let has_spell =
    match def.spell with
    | Resolve (Core Nop) -> false
    | _ -> true
  in
  let has_other_face =
    match def.faces with
    (* Modal_land is auto-restored from printed back-face metadata during lowering,
       so it must not mask a replacement that erased front-face executable rules. *)
    | Single | Modal_land _ -> false
    | Split _ | Modal_spell _ | Adventure _ | Prepare _ | Transforming _ | Disguisable _
      -> true
  in
  has_spell
  || has_other_face
  || (not (List.is_empty def.mana_abilities))
  || (not (List.is_empty def.alt_costs))
  || (not (List.is_empty def.additional_costs))
  || Option.is_some def.cycling
  || Option.is_some def.channel
  || (not (List.is_empty def.triggers))
  || (not (List.is_empty def.activated))
  || not (List.is_empty def.statics)
;;

let rewrite_json_for_partial (json : Yojson.Safe.t) ~note : Yojson.Safe.t =
  match json with
  | `Assoc fields ->
    let filtered =
      List.filter fields ~f:(fun (k, _) ->
        (not (String.equal k "coverage")) && not (String.equal k "omissions"))
    in
    `Assoc (("coverage", `String "partial") :: ("omissions", `String note) :: filtered)
  | other -> other
;;

let downgrade_audit_inconclusive
      (def : Dsl.Card_def.t)
      ~(json : Yojson.Safe.t)
      ~reason
      warns
  =
  let note = sprintf "Semantic self-audit inconclusive (%s)" reason in
  let downgraded : Dsl.Card_def.t = { def with coverage = Partial note } in
  let downgraded_json = rewrite_json_for_partial json ~note in
  let warnings = warns @ [ note ] in
  downgraded, warnings, downgraded_json
;;

let latest_catalog_source ~prev ~current =
  if Card_compiler_ir.has_valid_catalog_abilities_field current then current else prev
;;

let compile_rules_with_repair_and_audit
  t
  ~(card : Card_ref.t)
  ~(base_messages : Yojson.Safe.t list)
  ~(initial_json : Yojson.Safe.t)
  : (Dsl.Card_def.t * string list * Yojson.Safe.t * Yojson.Safe.t, string) Deferred.Result.t
  =
  let rec loop ~repairs_left ~messages ~cur_json ~catalog_json =
    let catalog_json = latest_catalog_source ~prev:catalog_json ~current:cur_json in
    match lower_cr_dsl_json ~card cur_json with
    | Ok (def, warns) ->
      (match def.coverage with
       | Partial _ | Fallback -> return (Ok (def, warns, cur_json, catalog_json))
       | Full ->
         let audit_messages =
           messages
           @ [ chat_message "assistant" (Yojson.Safe.to_string cur_json)
             ; chat_message "user" (semantic_audit_prompt ~summary:(summarize_card_def def))
             ]
         in
         (match%bind
            call_model_messages
              t
              ~messages:audit_messages
              ~reasoning_effort:"low"
              ~max_tokens:4096
              ~strict_json:true
              ()
          with
          | Error err ->
            let downgraded, warns, downgraded_json =
              downgrade_audit_inconclusive def ~json:cur_json ~reason:err warns
            in
            return (Ok (downgraded, warns, downgraded_json, catalog_json))
          | Ok audit_json ->
            (match parse_audit_response audit_json with
             | Confirmed_ok -> return (Ok (def, warns, cur_json, catalog_json))
             | Malformed reason ->
               let downgraded, warns, downgraded_json =
                 downgrade_audit_inconclusive def ~json:cur_json ~reason warns
               in
               return (Ok (downgraded, warns, downgraded_json, catalog_json))
             | Replacement revised_json ->
               (match lower_cr_dsl_json ~card revised_json with
                | Error err ->
                  let downgraded, warns, downgraded_json =
                    downgrade_audit_inconclusive
                      def
                      ~json:cur_json
                      ~reason:(sprintf "audit replacement failed validation: %s" err)
                      warns
                  in
                  return (Ok (downgraded, warns, downgraded_json, catalog_json))
                | Ok (revised_def, revised_warns) ->
                  let revised_catalog_json =
                    latest_catalog_source ~prev:catalog_json ~current:revised_json
                  in
                  if has_executable_rules def && not (has_executable_rules revised_def)
                  then (
                    let downgraded, warns, downgraded_json =
                      downgrade_audit_inconclusive
                        def
                        ~json:cur_json
                        ~reason:"audit replacement dropped all executable rules clauses"
                        warns
                    in
                    return (Ok (downgraded, warns, downgraded_json, catalog_json)))
                  else (
                    match revised_def.coverage with
                    | Partial _ | Fallback ->
                      return
                        (Ok (revised_def, revised_warns, revised_json, revised_catalog_json))
                    | Full ->
                      let confirm_messages =
                        audit_messages
                        @ [ chat_message "assistant" (Yojson.Safe.to_string revised_json)
                          ; chat_message
                              "user"
                              (semantic_audit_prompt
                                 ~summary:(summarize_card_def revised_def))
                          ]
                      in
                      (match%map
                         call_model_messages
                           t
                           ~messages:confirm_messages
                           ~reasoning_effort:"low"
                           ~max_tokens:2048
                           ~strict_json:true
                           ()
                       with
                       | Ok confirm_json ->
                         (match parse_audit_response confirm_json with
                          | Confirmed_ok ->
                            Ok
                              ( revised_def
                              , revised_warns
                              , revised_json
                              , revised_catalog_json )
                          | Malformed reason ->
                            let downgraded, warns, downgraded_json =
                              downgrade_audit_inconclusive
                                revised_def
                                ~json:revised_json
                                ~reason
                                revised_warns
                            in
                            Ok (downgraded, warns, downgraded_json, revised_catalog_json)
                          | Replacement _ ->
                            let downgraded, warns, downgraded_json =
                              downgrade_audit_inconclusive
                                revised_def
                                ~json:revised_json
                                ~reason:"audit did not converge after revision"
                                revised_warns
                            in
                            Ok (downgraded, warns, downgraded_json, revised_catalog_json))
                       | Error err ->
                         let downgraded, warns, downgraded_json =
                           downgrade_audit_inconclusive
                             revised_def
                             ~json:revised_json
                             ~reason:err
                             revised_warns
                         in
                         Ok (downgraded, warns, downgraded_json, revised_catalog_json)))))))
    | Error err_msg when repairs_left <= 0 -> return (Error err_msg)
    | Error err_msg ->
      let next_messages =
        messages
        @ [ chat_message "assistant" (Yojson.Safe.to_string cur_json)
          ; chat_message "user" (repair_prompt ~error_msg:err_msg)
          ]
      in
      (match%bind
         call_model_messages
           t
           ~messages:next_messages
           ~reasoning_effort:"low"
           ~max_tokens:4096
           ()
       with
       | Error _ -> return (Error err_msg)
       | Ok next_json ->
         loop
           ~repairs_left:(repairs_left - 1)
           ~messages:next_messages
           ~cur_json:next_json
           ~catalog_json)
  in
  loop
    ~repairs_left:max_validator_repair_turns
    ~messages:base_messages
    ~cur_json:initial_json
    ~catalog_json:initial_json
;;

let lower_catalog_from_final ~card ~fast_catalog ~catalog_json =
  match fast_catalog with
  | Some _ as hit -> hit
  | None ->
    let abilities = lower_catalog_abilities_json ~card catalog_json in
    Some (build_catalog_entry card abilities)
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
        ; source_card = req.card
        ; catalog_entry = None
        ; rules_def = None
        ; rules_status =
            (if req.need_rules
             then `Failed (sprintf "Custom compiler raised: %s" (Exn.to_string exn))
             else `Skipped)
        ; summary = "Compilation error"
        ; sexp_preview = None
        ; ir_source = None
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
      let rules_def, rules_status, warnings, summary, sexp_preview, ir_source =
        if not req.need_rules
        then None, `Skipped, [], "Catalog compiled (fast-path)", None, None
        else if rules_builtin
        then None, `Already_builtin, [], "Built-in CR rules", None, None
        else (
          match fast_rules with
          | Some (def, warns) ->
            ( Some def
            , rules_status_of_def def
            , warns
            , summarize_card_def def
            , Some (Sexp.to_string_hum (Dsl.Card_def.sexp_of_t def))
            , Some Fast_path )
          | None -> None, `Skipped, [], "", None, None)
      in
      return
        { card_name = card.name
        ; source_card = card
        ; catalog_entry = fast_catalog
        ; rules_def
        ; rules_status
        ; summary
        ; sexp_preview
        ; ir_source
        ; warnings
        })
    else (
      let system_prompt =
        if rules_needs_llm
        then Card_compiler_ir.combined_cr_dsl_system_prompt
        else Card_compiler_ir.catalog_only_system_prompt
      in
      let user_prompt = Card_compiler_ir.format_user_prompt ~card ~rulings:req.rulings in
      let base_messages =
        [ chat_message "system" system_prompt; chat_message "user" user_prompt ]
      in
      match%bind
        call_model_messages
          t
          ~messages:base_messages
          ~reasoning_effort:"low"
          ~max_tokens:4096
          ()
      with
      | Error err_msg ->
        let rules_def, rules_status, warns, summary, sexp_preview, ir_source =
          if not req.need_rules
          then None, `Skipped, [ err_msg ], err_msg, None, None
          else if rules_builtin
          then None, `Already_builtin, [ err_msg ], "Built-in CR rules", None, None
          else (
            match fast_rules with
            | Some (def, w) ->
              ( Some def
              , rules_status_of_def def
              , err_msg :: w
              , summarize_card_def def
              , Some (Sexp.to_string_hum (Dsl.Card_def.sexp_of_t def))
              , Some Fast_path )
            | None -> None, `Failed err_msg, [ err_msg ], err_msg, None, None)
        in
        return
          { card_name = card.name
          ; source_card = card
          ; catalog_entry = fast_catalog
          ; rules_def
          ; rules_status
          ; summary
          ; sexp_preview
          ; ir_source
          ; warnings = warns
          }
      | Ok json ->
        if not rules_needs_llm
        then (
          let catalog_entry =
            if not req.need_catalog
            then None
            else lower_catalog_from_final ~card ~fast_catalog ~catalog_json:json
          in
          let rules_def, rules_status, warns, summary, sexp_preview, ir_source =
            if not req.need_rules
            then None, `Skipped, [], "Catalog compiled", None, None
            else if rules_builtin
            then None, `Already_builtin, [], "Built-in CR rules", None, None
            else (
              match fast_rules with
              | Some (def, w) ->
                ( Some def
                , rules_status_of_def def
                , w
                , summarize_card_def def
                , Some (Sexp.to_string_hum (Dsl.Card_def.sexp_of_t def))
                , Some Fast_path )
              | None -> None, `Skipped, [], "Catalog compiled", None, None)
          in
          return
            { card_name = card.name
            ; source_card = card
            ; catalog_entry
            ; rules_def
            ; rules_status
            ; summary
            ; sexp_preview
            ; ir_source
            ; warnings = warns
            })
        else (
          match%map
            compile_rules_with_repair_and_audit t ~card ~base_messages ~initial_json:json
          with
          | Ok (validated_def, warns, validated_json, catalog_json) ->
            let catalog_entry =
              if not req.need_catalog
              then None
              else lower_catalog_from_final ~card ~fast_catalog ~catalog_json
            in
            { card_name = card.name
            ; source_card = card
            ; catalog_entry
            ; rules_def = Some validated_def
            ; rules_status = rules_status_of_def validated_def
            ; summary = summarize_card_def validated_def
            ; sexp_preview =
                Some (Sexp.to_string_hum (Dsl.Card_def.sexp_of_t validated_def))
            ; ir_source = Some (Llm_ir validated_json)
            ; warnings = warns
            }
          | Error err_msg ->
            let catalog_entry =
              if not req.need_catalog
              then None
              else lower_catalog_from_final ~card ~fast_catalog ~catalog_json:json
            in
            { card_name = card.name
            ; source_card = card
            ; catalog_entry
            ; rules_def = None
            ; rules_status = `Failed err_msg
            ; summary = sprintf "CR validation failed: %s" err_msg
            ; sexp_preview = None
            ; ir_source = None
            ; warnings = [ err_msg ]
            }))
;;

let dedup_key (req : compile_request) =
  let payload =
    `Assoc
      [ "card", Card_ref.yojson_of_t req.card
      ; "need_catalog", `Bool req.need_catalog
      ; "need_rules", `Bool req.need_rules
      ; "rulings", `List (List.map req.rulings ~f:(fun r -> `String r))
      ]
    |> Yojson.Safe.to_string
  in
  Md5.digest_string payload |> Md5.to_hex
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

open! Core
open Async
open Quadrille_protocol

module Endpoint_config = struct
  type t =
    { host : string
    ; port : int
    ; path : string
    ; model : string
    ; api_key : string option
    ; reasoning_effort : string option
    ; thinking_token_budget : int option
    ; use_json_object : bool
    ; temperature : float
    ; talk_temperature : float
    ; max_tokens : int
    }
  [@@deriving sexp]

  let rtx_spark_default ~host ?(port = 8080) ?(model = "local") () =
    { host
    ; port
    ; path = "/v1/chat/completions"
    ; model
    ; api_key = None
    ; reasoning_effort = Some "off"
    ; thinking_token_budget = None
    ; use_json_object = false
    ; temperature = 0.15
    ; talk_temperature = 0.65
    ; max_tokens = 192
    }
  ;;

  let sparky_flare_default
        ?(host = "192.168.1.179")
        ?(port = 8000)
        ?(model = "inkling-2-mini")
        ?(thinking_token_budget = 64)
        ?(max_tokens = 384)
        ()
    =
    { host
    ; port
    ; path = "/v1/chat/completions"
    ; model
    ; api_key = None
    ; reasoning_effort = None
    ; thinking_token_budget = Some thinking_token_budget
    ; use_json_object = true
    ; temperature = 0.15
    ; talk_temperature = 0.65
    ; max_tokens
    }
  ;;
end

module Telemetry = struct
  type t =
    { mutable calls : int
    ; mutable ok_calls : int
    ; mutable fallbacks : int
    ; mutable salvaged : int
    ; mutable prompt_tokens : int
    ; mutable cached_prompt_tokens : int
    ; mutable completion_tokens : int
    ; mutable reasoning_tokens : int
    ; mutable ok_latency_ms : float
    ; mutable total_latency_ms : float
    ; error_histogram : int String.Table.t
    }

  let create () =
    { calls = 0
    ; ok_calls = 0
    ; fallbacks = 0
    ; salvaged = 0
    ; prompt_tokens = 0
    ; cached_prompt_tokens = 0
    ; completion_tokens = 0
    ; reasoning_tokens = 0
    ; ok_latency_ms = 0.0
    ; total_latency_ms = 0.0
    ; error_histogram = String.Table.create ()
    }
  ;;

  let calls t = t.calls
  let fallbacks t = t.fallbacks

  let classify_err s =
    if String.is_substring s ~substring:"timed out"
    then "timeout"
    else if String.is_substring s ~substring:"Null/empty message.content"
    then "empty_content_max_tokens"
    else if String.is_substring s ~substring:"not valid JSON"
            || String.is_substring s ~substring:"Unexpected end of input"
    then "truncated_or_invalid_json"
    else String.prefix s 48
  ;;

  let record_ok
        t
        ?(was_salvaged = false)
        ~latency_ms
        ~prompt_tokens
        ~cached_tokens
        ~completion_tokens
        ~reasoning_tokens
        ()
    =
    t.calls <- t.calls + 1;
    t.ok_calls <- t.ok_calls + 1;
    if was_salvaged then t.salvaged <- t.salvaged + 1;
    t.ok_latency_ms <- t.ok_latency_ms +. latency_ms;
    t.total_latency_ms <- t.total_latency_ms +. latency_ms;
    t.prompt_tokens <- t.prompt_tokens + prompt_tokens;
    t.cached_prompt_tokens <- t.cached_prompt_tokens + cached_tokens;
    t.completion_tokens <- t.completion_tokens + completion_tokens;
    t.reasoning_tokens <- t.reasoning_tokens + reasoning_tokens
  ;;

  let record_fallback t ~latency_ms err =
    t.calls <- t.calls + 1;
    t.fallbacks <- t.fallbacks + 1;
    t.total_latency_ms <- t.total_latency_ms +. latency_ms;
    Hashtbl.incr t.error_histogram (classify_err err)
  ;;

  let summary_string t =
    let avg_ms =
      if t.calls = 0 then 0.0 else t.total_latency_ms /. Float.of_int t.calls
    in
    let ok_tok_s =
      if Float.(t.ok_latency_ms <= 0.0)
      then 0.0
      else Float.of_int t.completion_tokens /. (t.ok_latency_ms /. 1000.0)
    in
    let cache_pct =
      if t.prompt_tokens = 0
      then 0.0
      else 100.0 *. Float.of_int t.cached_prompt_tokens /. Float.of_int t.prompt_tokens
    in
    let hist =
      if Hashtbl.is_empty t.error_histogram
      then ""
      else (
        let pairs =
          Hashtbl.to_alist t.error_histogram
          |> List.sort ~compare:(fun (_, a) (_, b) -> Int.descending a b)
          |> List.map ~f:(fun (k, v) -> sprintf "%s=%d" k v)
          |> String.concat ~sep:", "
        in
        sprintf "\n  Error histogram: %s" pairs)
    in
    sprintf
      "=== SPARKY LLM TELEMETRY ===\n\
       Calls: %d (OK: %d, Salvaged: %d, Fallbacks: %d | Avg latency: %.0f ms)\n\
       Tokens (OK calls): prompt=%d (cached=%d, %.1f%% hit) | completion=%d (reasoning=%d) | \
       ok throughput %.1f tok/s%s"
      t.calls
      t.ok_calls
      t.salvaged
      t.fallbacks
      avg_ms
      t.prompt_tokens
      t.cached_prompt_tokens
      cache_pct
      t.completion_tokens
      t.reasoning_tokens
      ok_tok_s
      hist
  ;;
end

type usage_info =
  { finish_reason : string option
  ; prompt_tokens : int
  ; cached_tokens : int
  ; completion_tokens : int
  ; reasoning_tokens : int
  }

let parse_usage (resp : Yojson.Safe.t) : usage_info =
  let open Yojson.Safe.Util in
  let int_or_0 f = try f () with _ -> 0 in
  let finish_reason =
    try
      match resp |> member "choices" |> to_list with
      | first :: _ -> Some (first |> member "finish_reason" |> to_string)
      | [] -> None
    with
    | _ -> None
  in
  let usage = try resp |> member "usage" with _ -> `Null in
  { finish_reason
  ; prompt_tokens = int_or_0 (fun () -> usage |> member "prompt_tokens" |> to_int)
  ; cached_tokens =
      int_or_0 (fun () ->
        usage |> member "prompt_tokens_details" |> member "cached_tokens" |> to_int)
  ; completion_tokens = int_or_0 (fun () -> usage |> member "completion_tokens" |> to_int)
  ; reasoning_tokens =
      int_or_0 (fun () ->
        usage |> member "completion_tokens_details" |> member "reasoning_tokens" |> to_int)
  }
;;

let http_post_json ~(cfg : Endpoint_config.t) ~timeout ~body_json
  : (Yojson.Safe.t, string) Result.t Deferred.t
  =
  let payload = Yojson.Safe.to_string body_json in
  let auth_header =
    match cfg.api_key with
    | None -> ""
    | Some k -> sprintf "Authorization: Bearer %s\r\n" k
  in
  let request =
    sprintf
      "POST %s HTTP/1.1\r\nHost: %s:%d\r\nContent-Type: application/json\r\n%sContent-Length: %d\r\nConnection: close\r\n\r\n%s"
      cfg.path
      cfg.host
      cfg.port
      auth_header
      (String.length payload)
      payload
  in
  let do_req () =
    Monitor.try_with (fun () ->
      Tcp.with_connection
        ~timeout:(Time_ns.Span.to_span_float_round_nearest timeout)
        (Tcp.Where_to_connect.of_host_and_port
           (Host_and_port.create ~host:cfg.host ~port:cfg.port))
        (fun _sock reader writer ->
          Writer.write writer request;
          let%bind () = Writer.flushed writer in
          Reader.contents reader))
  in
  match%map Clock_ns.with_timeout timeout (do_req ()) with
  | `Timeout -> Error "HTTP request timed out"
  | `Result (Error exn) -> Error (Exn.to_string exn)
  | `Result (Ok raw_response) ->
    (match String.substr_index raw_response ~pattern:"\r\n\r\n" with
     | None -> Error "Malformed HTTP response (missing header separator)"
     | Some idx ->
       let headers = String.prefix raw_response idx in
       let body = String.drop_prefix raw_response (idx + 4) in
       let is_chunked =
         String.is_substring
           (String.lowercase headers)
           ~substring:"transfer-encoding: chunked"
       in
       let decoded_body =
         if not is_chunked
         then body
         else (
           let buf = Buffer.create (String.length body) in
           let rec read_chunks pos =
             match String.substr_index body ~pos ~pattern:"\r\n" with
             | None -> ()
             | Some crlf ->
               let hex_len = String.sub body ~pos ~len:(crlf - pos) |> String.strip in
               (match Int.of_string_opt ("0x" ^ hex_len) with
                | Some chunk_len when chunk_len > 0 ->
                  let data_start = crlf + 2 in
                  if data_start + chunk_len <= String.length body
                  then (
                    Buffer.add_substring buf body ~pos:data_start ~len:chunk_len;
                    read_chunks (data_start + chunk_len + 2))
                | _ -> ())
           in
           read_chunks 0;
           Buffer.contents buf)
       in
       (try Ok (Yojson.Safe.from_string decoded_body) with
        | exn ->
          Error
            (sprintf
               "JSON parse error: %s (body=%s)"
               (Exn.to_string exn)
               (String.prefix decoded_body 200))))
;;

let extract_assistant_content (json : Yojson.Safe.t) : (string, string) Result.t =
  try
    let open Yojson.Safe.Util in
    let choices = json |> member "choices" |> to_list in
    match choices with
    | [] -> Error "Empty choices in chat completion"
    | first :: _ ->
      let msg = first |> member "message" in
      (match msg |> member "content" with
       | `String s when not (String.is_empty (String.strip s)) -> Ok s
       | _ ->
         let finish =
           try first |> member "finish_reason" |> to_string with _ -> "unknown"
         in
         Error (sprintf "Null/empty message.content (finish_reason=%s)" finish))
  with
  | exn -> Error (sprintf "Unexpected OpenAI response shape: %s" (Exn.to_string exn))
;;

(** Salvage ["speak"] and ["text"] from a truncated JSON string if the model
    ran out of tokens while writing ["private_plan"]. *)
let salvage_talk_json raw =
  let find_bool key =
    let pat = sprintf "\"%s\"" key in
    match String.substr_index raw ~pattern:pat with
    | None -> None
    | Some idx ->
      let rest = String.drop_prefix raw (idx + String.length pat) in
      (match String.substr_index rest ~pattern:":" with
       | None -> None
       | Some c ->
         let after = String.strip (String.drop_prefix rest (c + 1)) in
         if String.is_prefix after ~prefix:"true"
         then Some true
         else if String.is_prefix after ~prefix:"false"
         then Some false
         else None)
  in
  let find_string key =
    let pat = sprintf "\"%s\"" key in
    match String.substr_index raw ~pattern:pat with
    | None -> None
    | Some idx ->
      let rest = String.drop_prefix raw (idx + String.length pat) in
      (match String.substr_index rest ~pattern:":" with
       | None -> None
       | Some c ->
         let after = String.strip (String.drop_prefix rest (c + 1)) in
         if not (String.is_prefix after ~prefix:"\"")
         then None
         else (
           let buf = Buffer.create 128 in
           let len = String.length after in
           let rec scan i escaped =
             if i >= len
             then None
             else if escaped
             then (
               let ch =
                 match after.[i] with
                 | 'n' -> ' '
                 | 't' -> ' '
                 | c -> c
               in
               Buffer.add_char buf ch;
               scan (i + 1) false)
             else if Char.equal after.[i] '\\'
             then scan (i + 1) true
             else if Char.equal after.[i] '"'
             then Some (Buffer.contents buf)
             else (
               Buffer.add_char buf after.[i];
               scan (i + 1) false)
           in
           scan 1 false))
  in
  match find_bool "speak" with
  | None -> None
  | Some false -> Some (false, "", None)
  | Some true ->
    (match find_string "text" with
     | None -> None
     | Some text -> Some (true, text, find_string "private_plan"))
;;

let json_schema_wrapper ~name ~schema : Yojson.Safe.t =
  `Assoc
    [ "type", `String "json_schema"
    ; ( "json_schema"
      , `Assoc [ "name", `String name; "strict", `Bool true; "schema", schema ] )
    ]
;;

(** Action schemas intentionally omit [reason] to save ~40-60 decode tokens/call. *)
let priority_schema ~max_index : Yojson.Safe.t =
  `Assoc
    [ "type", `String "object"
    ; ( "properties"
      , `Assoc
          [ ( "choice_index"
            , `Assoc
                [ "type", `String "integer"
                ; "minimum", `Int 0
                ; "maximum", `Int max_index
                ] )
          ; ( "standing_yield"
            , `Assoc
                [ "type", `String "string"
                ; ( "enum"
                  , `List
                      [ `String "none"
                      ; `String "until_my_turn"
                      ; `String "until_combat"
                      ; `String "wake_on_high_leverage"
                      ] )
                ] )
          ] )
    ; "required", `List [ `String "choice_index"; `String "standing_yield" ]
    ; "additionalProperties", `Bool false
    ]
;;

let attacks_schema ~(eligible_ids : string list) ~(defender_names : string list) : Yojson.Safe.t =
  `Assoc
    [ "type", `String "object"
    ; ( "properties"
      , `Assoc
          [ ( "attacks"
            , `Assoc
                [ "type", `String "array"
                ; ( "items"
                  , `Assoc
                      [ "type", `String "object"
                      ; ( "properties"
                        , `Assoc
                            [ ( "attacker"
                              , `Assoc
                                  [ "type", `String "string"
                                  ; "enum", `List (List.map eligible_ids ~f:(fun s -> `String s))
                                  ] )
                            ; ( "defender"
                              , `Assoc
                                  [ "type", `String "string"
                                  ; ( "enum"
                                    , `List (List.map defender_names ~f:(fun s -> `String s)) )
                                  ] )
                            ] )
                      ; "required", `List [ `String "attacker"; `String "defender" ]
                      ; "additionalProperties", `Bool false
                      ] )
                ] )
          ] )
    ; "required", `List [ `String "attacks" ]
    ; "additionalProperties", `Bool false
    ]
;;

let blocks_schema ~(blocker_ids : string list) ~(attacker_ids : string list) : Yojson.Safe.t =
  `Assoc
    [ "type", `String "object"
    ; ( "properties"
      , `Assoc
          [ ( "blocks"
            , `Assoc
                [ "type", `String "array"
                ; ( "items"
                  , `Assoc
                      [ "type", `String "object"
                      ; ( "properties"
                        , `Assoc
                            [ ( "blocker"
                              , `Assoc
                                  [ "type", `String "string"
                                  ; "enum", `List (List.map blocker_ids ~f:(fun s -> `String s))
                                  ] )
                            ; ( "attacker"
                              , `Assoc
                                  [ "type", `String "string"
                                  ; "enum", `List (List.map attacker_ids ~f:(fun s -> `String s))
                                  ] )
                            ] )
                      ; "required", `List [ `String "blocker"; `String "attacker" ]
                      ; "additionalProperties", `Bool false
                      ] )
                ] )
          ] )
    ; "required", `List [ `String "blocks" ]
    ; "additionalProperties", `Bool false
    ]
;;

let choose_options_schema ~max_idx : Yojson.Safe.t =
  `Assoc
    [ "type", `String "object"
    ; ( "properties"
      , `Assoc
          [ ( "indices"
            , `Assoc
                [ "type", `String "array"
                ; ( "items"
                  , `Assoc
                      [ "type", `String "integer"; "minimum", `Int 0; "maximum", `Int max_idx ] )
                ] )
          ] )
    ; "required", `List [ `String "indices" ]
    ; "additionalProperties", `Bool false
    ]
;;

let talk_schema : Yojson.Safe.t =
  `Assoc
    [ "type", `String "object"
    ; ( "properties"
      , `Assoc
          [ "speak", `Assoc [ "type", `String "boolean" ]
          ; "text", `Assoc [ "type", `String "string"; "maxLength", `Int 180 ]
          ; "private_plan", `Assoc [ "type", `String "string"; "maxLength", `Int 120 ]
          ] )
    ; "required", `List [ `String "speak"; `String "text"; `String "private_plan" ]
    ; "additionalProperties", `Bool false
    ]
;;

let extract_json_from_content raw =
  let s = String.strip raw in
  match String.substr_index s ~pattern:"{", String.substr_index_all s ~may_overlap:false ~pattern:"}" |> List.last with
  | Some a, Some b when b >= a ->
    (try Ok (Yojson.Safe.from_string (String.sub s ~pos:a ~len:(b - a + 1))) with
     | exn -> Error (sprintf "Model output not valid JSON: %s" (Exn.to_string exn)))
  | _ -> Error "Model output not valid JSON: missing braces"
;;

let call_structured_chat
      ~(cfg : Endpoint_config.t)
      ~temperature
      ~max_tokens
      ~timeout
      ~telemetry
      ~system_prompt
      ~user_prompt
      ~schema_name
      ~schema
  =
  let response_format =
    if cfg.use_json_object
    then `Assoc [ "type", `String "json_object" ]
    else json_schema_wrapper ~name:schema_name ~schema
  in
  let base_fields =
    [ "model", `String cfg.model
    ; ( "messages"
      , `List
          [ `Assoc [ "role", `String "system"; "content", `String system_prompt ]
          ; `Assoc [ "role", `String "user"; "content", `String user_prompt ]
          ] )
    ; "temperature", `Float temperature
    ; "max_tokens", `Int max_tokens
    ; "response_format", response_format
    ]
  in
  let with_effort =
    match cfg.reasoning_effort with
    | None -> base_fields
    | Some e -> ("reasoning_effort", `String e) :: base_fields
  in
  let full_fields =
    match cfg.thinking_token_budget with
    | None -> with_effort
    | Some b -> ("thinking_token_budget", `Int b) :: with_effort
  in
  let body_json = `Assoc full_fields in
  let t0 = Time_ns.now () in
  let%map res = http_post_json ~cfg ~timeout ~body_json in
  let latency_ms = Time_ns.diff (Time_ns.now ()) t0 |> Time_ns.Span.to_ms in
  match res with
  | Error e ->
    Option.iter telemetry ~f:(fun tel -> Telemetry.record_fallback tel ~latency_ms e);
    Error (e, latency_ms, None)
  | Ok resp ->
    let usage = parse_usage resp in
    (match extract_assistant_content resp with
     | Error e ->
       Option.iter telemetry ~f:(fun tel -> Telemetry.record_fallback tel ~latency_ms e);
       Error (e, latency_ms, usage.finish_reason)
     | Ok raw_content ->
       (match extract_json_from_content raw_content with
        | Ok json ->
          Option.iter telemetry ~f:(fun tel ->
            Telemetry.record_ok
              tel
              ~latency_ms
              ~prompt_tokens:usage.prompt_tokens
              ~cached_tokens:usage.cached_tokens
              ~completion_tokens:usage.completion_tokens
              ~reasoning_tokens:usage.reasoning_tokens
              ());
          Ok (json, raw_content, usage, latency_ms)
        | Error e -> Error (e, latency_ms, Some raw_content)))
;;

let find_int_field json field_names =
  let open Yojson.Safe.Util in
  List.find_map field_names ~f:(fun k ->
    match json |> member k with
    | `Int i -> Some i
    | `String s -> Int.of_string_opt (String.strip s)
    | _ -> None)
;;

let find_list_field json field_names =
  let open Yojson.Safe.Util in
  List.find_map field_names ~f:(fun k ->
    match json |> member k with
    | `List xs -> Some xs
    | `Null -> Some []
    | _ -> None)
;;

let seat_of_string_opt = function
  | "Seat_0" -> Some Seat.Seat_0
  | "Seat_1" -> Some Seat.Seat_1
  | "Seat_2" -> Some Seat.Seat_2
  | "Seat_3" -> Some Seat.Seat_3
  | _ -> None
;;

let card_id_of_string_opt s =
  match String.chop_prefix s ~prefix:"card_" with
  | Some num -> Option.map (Int.of_string_opt num) ~f:Ids.Card_instance_id.of_int
  | None -> Option.map (Int.of_string_opt s) ~f:Ids.Card_instance_id.of_int
;;

(** Shared prefix identical across all 4 seats to maximize prefix-cache sharing. *)
let shared_rules_prefix =
  "You are playing 4-player Magic: The Gathering Commander (40 life, 21 combat commander \
   damage, APNAP stack) enforced by an authoritative OCaml rules engine.\n\
   Table deals are strictly non-binding. Base threat evaluation on actual public deeds \
   and board state. Respond ONLY with a compact JSON object matching the prompt format."
;;

let create
      ?name
      ~persona
      ~tier_1
      ?tier_2
      ?(http_timeout = Time_ns.Span.of_sec 30.0)
      ?telemetry
      ()
  : Seat_agent.t
  =
  let agent_name =
    Option.value
      name
      ~default:
        (sprintf
           "llm:%s@%s:%d/%s"
           (Heuristic_agent.Persona.to_string persona)
           tier_1.Endpoint_config.host
           tier_1.port
           tier_1.model)
  in
  let fallback = Heuristic_agent.create ~name:(agent_name ^ ":fallback") ~persona () in
  let system_prefix_ref = ref shared_rules_prefix in
  let ledger_ref = ref None in
  let on_seat_assigned ~game_id ~seat ~deck_name ~deck_primer =
    ledger_ref := Some (Table_talk.Social_ledger.empty ~self:seat);
    system_prefix_ref
    := sprintf
         "%s\n\nSEAT: %s | DECK: %s\n%s\nDECK PRIMER: %s"
         shared_rules_prefix
         (Seat.to_string seat)
         deck_name
         (Heuristic_agent.Persona.system_prompt_blurb persona)
         deck_primer;
    fallback.on_seat_assigned ~game_id ~seat ~deck_name ~deck_primer
  in
  let endpoint_for_tier = function
    | Rpc_protocol.Decision_tier.Tier_1_routine -> tier_1
    | Tier_2_strategic -> Option.value tier_2 ~default:tier_1
  in
  let social_ledger_str () =
    Option.map !ledger_ref ~f:Table_talk.Social_ledger.to_prompt_text
  in
  let make_fallback_decision ~err ~latency_ms ~finish_reason ~decision_id ~tier ~view ~prompt ~retry_error =
    let%map action, _ = fallback.decide ~decision_id ~tier ~view ~prompt ~retry_error in
    let meta : Seat_agent.Decision_meta.t =
      { source = Fallback_after_error err
      ; finish_reason
      ; latency_ms
      ; prompt_tokens = 0
      ; cached_tokens = 0
      ; completion_tokens = 0
      ; reasoning_tokens = 0
      }
    in
    action, meta
  in
  let llm_meta (usage : usage_info) latency_ms : Seat_agent.Decision_meta.t =
    { source = Llm
    ; finish_reason = usage.finish_reason
    ; latency_ms
    ; prompt_tokens = usage.prompt_tokens
    ; cached_tokens = usage.cached_tokens
    ; completion_tokens = usage.completion_tokens
    ; reasoning_tokens = usage.reasoning_tokens
    }
  in
  let decide ~decision_id ~tier ~view ~prompt ~retry_error =
    let cfg = endpoint_for_tier tier in
    let retry_note =
      match retry_error with
      | None -> ""
      | Some e -> sprintf "\nPREVIOUS ACTION REJECTED BY ENGINE: %s\n" e
    in
    let board_text =
      View.Seat_view.to_prompt_text
        ~include_verbatim_talk:false
        ?social_ledger:(social_ledger_str ())
        view
    in
    match prompt with
    | Action.Prompt_kind.Priority choices ->
      let max_index = Int.max 0 (List.length choices - 1) in
      let choice_lines =
        List.mapi choices ~f:(fun i c ->
          sprintf "  [%d] %s" i (Action.Legal_choice.describe c))
        |> String.concat ~sep:"\n"
      in
      let user_prompt =
        sprintf
          "%s%s\nLEGAL ACTIONS:\n%s\nReturn JSON: {\"choice_index\": 0..%d, \
           \"standing_yield\": \"none\"|\"until_my_turn\"|\"until_combat\"|\"wake_on_high_leverage\"}."
          board_text
          retry_note
          choice_lines
          max_index
      in
      (match%bind
         call_structured_chat
           ~cfg
           ~temperature:cfg.temperature
           ~max_tokens:cfg.max_tokens
           ~timeout:http_timeout
           ~telemetry
           ~system_prompt:!system_prefix_ref
           ~user_prompt
           ~schema_name:"commander_priority_action"
           ~schema:(priority_schema ~max_index)
       with
       | Error (err, latency_ms, finish_reason) ->
         make_fallback_decision ~err ~latency_ms ~finish_reason ~decision_id ~tier ~view ~prompt ~retry_error
       | Ok (json, _raw, usage, latency_ms) ->
         (try
            let open Yojson.Safe.Util in
            let idx =
              match
                find_int_field
                  json
                  [ "choice_index"; "index"; "action_index"; "choice"; "action" ]
              with
              | Some i -> i
              | None -> failwith "Missing integer choice_index field"
            in
            let yield_str =
              try json |> member "standing_yield" |> to_string with _ -> "none"
            in
            let act =
              if idx = 0
              then (
                let standing_yield =
                  match yield_str with
                  | "until_my_turn" -> Some Action.Standing_yield.Until_my_turn
                  | "until_combat" -> Some Action.Standing_yield.Until_combat
                  | "wake_on_high_leverage" ->
                    Some Action.Standing_yield.Wake_on_high_leverage
                  | _ -> None
                in
                Action.Pass { standing_yield })
              else Action.Choose_legal_index { index = idx; mana_constraint = None }
            in
            return (act, llm_meta usage latency_ms)
          with
          | exn ->
            let err = Exn.to_string exn in
            Option.iter telemetry ~f:(fun tel -> Telemetry.record_fallback tel ~latency_ms err);
            make_fallback_decision
              ~err
              ~latency_ms
              ~finish_reason:usage.finish_reason
              ~decision_id
              ~tier
              ~view
              ~prompt
              ~retry_error))
    | Declare_attackers { eligible_attackers; legal_defenders } ->
      let eligible_ids = List.map eligible_attackers ~f:Ids.Card_instance_id.to_string in
      let defender_names = List.map legal_defenders ~f:Seat.to_string in
      let user_prompt =
        sprintf
          "%s%s\nDECLARE ATTACKERS:\nEligible attackers: %s\nLegal defenders: %s\n\
           Return JSON: {\"attacks\": [{\"attacker\": \"card_N\", \"defender\": \"Seat_K\"}]}"
          board_text
          retry_note
          (String.concat ~sep:", " eligible_ids)
          (String.concat ~sep:", " defender_names)
      in
      (match%bind
         call_structured_chat
           ~cfg
           ~temperature:cfg.temperature
           ~max_tokens:cfg.max_tokens
           ~timeout:http_timeout
           ~telemetry
           ~system_prompt:!system_prefix_ref
           ~user_prompt
           ~schema_name:"commander_declare_attackers"
           ~schema:(attacks_schema ~eligible_ids ~defender_names)
       with
       | Error (err, latency_ms, finish_reason) ->
         make_fallback_decision ~err ~latency_ms ~finish_reason ~decision_id ~tier ~view ~prompt ~retry_error
       | Ok (json, _raw, usage, latency_ms) ->
         (try
            let open Yojson.Safe.Util in
            let seen = Ids.Card_instance_id.Hash_set.create () in
            let attacks =
              find_list_field json [ "attacks"; "attackers" ]
              |> Option.value ~default:[]
              |> List.filter_map ~f:(fun item ->
                   let aid = item |> member "attacker" |> to_string |> card_id_of_string_opt in
                   let def = item |> member "defender" |> to_string |> seat_of_string_opt in
                   match aid, def with
                   | Some attacker, Some defender when not (Hash_set.mem seen attacker) ->
                     Hash_set.add seen attacker;
                     Some ({ attacker; defender } : Action.Attack_assignment.t)
                   | _ -> None)
            in
            return (Action.Declare_attackers attacks, llm_meta usage latency_ms)
          with
          | exn ->
            let err = Exn.to_string exn in
            Option.iter telemetry ~f:(fun tel -> Telemetry.record_fallback tel ~latency_ms err);
            make_fallback_decision
              ~err
              ~latency_ms
              ~finish_reason:usage.finish_reason
              ~decision_id
              ~tier
              ~view
              ~prompt
              ~retry_error))
    | Declare_blockers { incoming_attackers; eligible_blockers } ->
      let attacker_ids = List.map incoming_attackers ~f:Ids.Card_instance_id.to_string in
      let blocker_ids = List.map eligible_blockers ~f:Ids.Card_instance_id.to_string in
      let user_prompt =
        sprintf
          "%s%s\nDECLARE BLOCKERS:\nIncoming attackers: %s\nYour eligible blockers: %s\n\
           Remember Flying needs Flying/Reach. Return JSON: {\"blocks\": [{\"blocker\": \"card_N\", \"attacker\": \"card_M\"}]}"
          board_text
          retry_note
          (String.concat ~sep:", " attacker_ids)
          (String.concat ~sep:", " blocker_ids)
      in
      (match%bind
         call_structured_chat
           ~cfg
           ~temperature:cfg.temperature
           ~max_tokens:cfg.max_tokens
           ~timeout:http_timeout
           ~telemetry
           ~system_prompt:!system_prefix_ref
           ~user_prompt
           ~schema_name:"commander_declare_blockers"
           ~schema:(blocks_schema ~blocker_ids ~attacker_ids)
       with
       | Error (err, latency_ms, finish_reason) ->
         make_fallback_decision ~err ~latency_ms ~finish_reason ~decision_id ~tier ~view ~prompt ~retry_error
       | Ok (json, _raw, usage, latency_ms) ->
         (try
            let open Yojson.Safe.Util in
            let seen = Ids.Card_instance_id.Hash_set.create () in
            let blocks =
              find_list_field json [ "blocks"; "blockers" ]
              |> Option.value ~default:[]
              |> List.filter_map ~f:(fun item ->
                   let bid = item |> member "blocker" |> to_string |> card_id_of_string_opt in
                   let aid = item |> member "attacker" |> to_string |> card_id_of_string_opt in
                   match bid, aid with
                   | Some blocker, Some attacker when not (Hash_set.mem seen blocker) ->
                     Hash_set.add seen blocker;
                     Some ({ blocker; attacker } : Action.Block_assignment.t)
                   | _ -> None)
            in
            return (Action.Declare_blockers blocks, llm_meta usage latency_ms)
          with
          | exn ->
            let err = Exn.to_string exn in
            Option.iter telemetry ~f:(fun tel -> Telemetry.record_fallback tel ~latency_ms err);
            make_fallback_decision
              ~err
              ~latency_ms
              ~finish_reason:usage.finish_reason
              ~decision_id
              ~tier
              ~view
              ~prompt
              ~retry_error))
    | Choose_options { header; min_choices; max_choices; options } ->
      let max_idx = Int.max 0 (List.length options - 1) in
      let opt_lines =
        List.mapi options ~f:(fun i o -> sprintf "  [%d] %s" i o)
        |> String.concat ~sep:"\n"
      in
      let user_prompt =
        sprintf
          "%s%s\n%s (pick between %d and %d indices):\n%s\nReturn JSON: {\"indices\": [int, ...]}"
          board_text
          retry_note
          header
          min_choices
          max_choices
          opt_lines
      in
      (match%bind
         call_structured_chat
           ~cfg
           ~temperature:cfg.temperature
           ~max_tokens:cfg.max_tokens
           ~timeout:http_timeout
           ~telemetry
           ~system_prompt:!system_prefix_ref
           ~user_prompt
           ~schema_name:"commander_choose_options"
           ~schema:(choose_options_schema ~max_idx)
       with
       | Error (err, latency_ms, finish_reason) ->
         make_fallback_decision ~err ~latency_ms ~finish_reason ~decision_id ~tier ~view ~prompt ~retry_error
       | Ok (json, _raw, usage, latency_ms) ->
         (try
            let open Yojson.Safe.Util in
            let indices = json |> member "indices" |> to_list |> List.map ~f:to_int in
            return (Action.Choose_option_indices indices, llm_meta usage latency_ms)
          with
          | exn ->
            let err = Exn.to_string exn in
            Option.iter telemetry ~f:(fun tel -> Telemetry.record_fallback tel ~latency_ms err);
            make_fallback_decision
              ~err
              ~latency_ms
              ~finish_reason:usage.finish_reason
              ~decision_id
              ~tier
              ~view
              ~prompt
              ~retry_error))
  in
  let speak ~window_id ~trigger ~view ~max_chars =
    let cfg = endpoint_for_tier Tier_2_strategic in
    let talk_max_tokens = Int.max cfg.max_tokens 512 in
    let board_text =
      View.Seat_view.to_prompt_text
        ~include_verbatim_talk:true
        ?social_ledger:(social_ledger_str ())
        view
    in
    let user_prompt =
      sprintf
        "%s\nTALK WINDOW: %s\n\
         Default to speak=false unless a concrete deal, reply to an opponent's offer, or \
         threat callout helps you right now. Use YOUR OWN fresh phrasing—never copy \
         phrases from RECENT TABLE CLAIMS. Keep text <= %d chars (1 short sentence) and \
         private_plan <= 15 words.\n\
         Return JSON: {\"speak\": bool, \"text\": string, \"private_plan\": string}."
        board_text
        (Sexp.to_string (Table_talk.Trigger.sexp_of_t trigger))
        max_chars
    in
    match%bind
      call_structured_chat
        ~cfg
        ~temperature:cfg.talk_temperature
        ~max_tokens:talk_max_tokens
        ~timeout:http_timeout
        ~telemetry
        ~system_prompt:!system_prefix_ref
        ~user_prompt
        ~schema_name:"commander_table_talk"
        ~schema:talk_schema
    with
    | Error (_err, latency_ms, Some raw_partial) ->
      (* Salvage partial talk JSON if [speak] and [text] completed before max_tokens *)
      (match salvage_talk_json raw_partial with
       | Some (false, _, _) ->
         Option.iter telemetry ~f:(fun tel ->
           Telemetry.record_ok
             tel
             ~was_salvaged:true
             ~latency_ms
             ~prompt_tokens:0
             ~cached_tokens:0
             ~completion_tokens:0
             ~reasoning_tokens:0
             ());
         return Table_talk.Submission.Silent
       | Some (true, text, private_plan) ->
         Option.iter telemetry ~f:(fun tel ->
           Telemetry.record_ok
             tel
             ~was_salvaged:true
             ~latency_ms
             ~prompt_tokens:0
             ~cached_tokens:0
             ~completion_tokens:0
             ~reasoning_tokens:0
             ());
         return (Table_talk.Submission.sanitize ~max_chars (Speak { text; private_plan }))
       | None ->
         Option.iter telemetry ~f:(fun tel ->
           Telemetry.record_fallback tel ~latency_ms "truncated_or_invalid_json");
         fallback.speak ~window_id ~trigger ~view ~max_chars)
    | Error _ -> fallback.speak ~window_id ~trigger ~view ~max_chars
    | Ok (json, _raw, _usage, _latency_ms) ->
      (try
         let open Yojson.Safe.Util in
         let should_speak = json |> member "speak" |> to_bool in
         let text = json |> member "text" |> to_string in
         let private_plan =
           try json |> member "private_plan" |> to_string with _ -> ""
         in
         if not should_speak
         then return Table_talk.Submission.Silent
         else
           return
             (Table_talk.Submission.sanitize
                ~max_chars
                (Speak
                   { text
                   ; private_plan =
                       if String.is_empty (String.strip private_plan)
                       then None
                       else Some private_plan
                   }))
       with
       | _ -> fallback.speak ~window_id ~trigger ~view ~max_chars)
  in
  let on_game_over ~game_id ~outcome = fallback.on_game_over ~game_id ~outcome in
  { name = agent_name; on_seat_assigned; decide; speak; on_game_over }
;;

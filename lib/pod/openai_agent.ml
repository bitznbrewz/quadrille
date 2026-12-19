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
        ?(thinking_token_budget = 48)
        ?(max_tokens = 384)
        ?(use_json_object = false)
        ()
    =
    { host
    ; port
    ; path = "/v1/chat/completions"
    ; model
    ; api_key = None
    ; reasoning_effort = None
    ; thinking_token_budget = Some thinking_token_budget
    ; use_json_object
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
  let ok_calls t = t.ok_calls
  let fallbacks t = t.fallbacks
  let salvaged t = t.salvaged
  let prompt_tokens t = t.prompt_tokens
  let cached_prompt_tokens t = t.cached_prompt_tokens

  let classify_err s =
    if String.is_substring s ~substring:"timed out"
    then "timeout"
    else if String.is_substring s ~substring:"Null/empty message.content"
    then "empty_content_max_tokens"
    else if String.is_substring s ~substring:"Out-of-range choice_index"
    then "out_of_range_choice_index"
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

  (** Reclassify a call that returned valid JSON from HTTP (so [record_ok] already ran)
      but failed semantic field extraction, preserving [calls = ok_calls + fallbacks]. *)
  let downgrade_ok_to_fallback t ~latency_ms err =
    t.ok_calls <- Int.max 0 (t.ok_calls - 1);
    t.ok_latency_ms <- Float.max 0.0 (t.ok_latency_ms -. latency_ms);
    t.fallbacks <- t.fallbacks + 1;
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
  let host_header =
    if String.mem cfg.host ':'
    then sprintf "[%s]:%d" cfg.host cfg.port
    else sprintf "%s:%d" cfg.host cfg.port
  in
  let request =
    sprintf
      "POST %s HTTP/1.1\r\nHost: %s\r\nContent-Type: application/json\r\n%sContent-Length: %d\r\nConnection: close\r\n\r\n%s"
      cfg.path
      host_header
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

let salvage_json_bool raw key =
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
;;

let salvage_json_string raw key =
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
;;

let salvage_json_int raw key =
  let pat = sprintf "\"%s\"" key in
  match String.substr_index raw ~pattern:pat with
  | None -> None
  | Some idx ->
    let rest = String.drop_prefix raw (idx + String.length pat) in
    (match String.substr_index rest ~pattern:":" with
     | None -> None
     | Some c ->
       let after = String.strip (String.drop_prefix rest (c + 1)) in
       let digits = String.take_while after ~f:(fun ch -> Char.is_digit ch || Char.equal ch '-') in
       Int.of_string_opt digits)
;;

(** Salvage ["speak"] and ["text"] from a truncated JSON string if the model
    ran out of tokens while writing ["private_plan"]. *)
let salvage_talk_json raw =
  match salvage_json_bool raw "speak" with
  | None -> None
  | Some false -> Some (false, "", None)
  | Some true ->
    (match salvage_json_string raw "text" with
     | None -> None
     | Some text -> Some (true, text, salvage_json_string raw "private_plan"))
;;

let json_schema_wrapper ~name ~schema : Yojson.Safe.t =
  `Assoc
    [ "type", `String "json_schema"
    ; ( "json_schema"
      , `Assoc [ "name", `String name; "strict", `Bool true; "schema", schema ] )
    ]
;;

(** Constant priority schema across all priority turns so Flare's multi-turn
    KV prefix cache stays 100% intact across turns while grammar-constraining
    [choice_index], [standing_yield], and compact ["card_N"/"pass"] follow-up plans. *)
let fixed_priority_schema : Yojson.Safe.t =
  `Assoc
    [ "type", `String "object"
    ; ( "properties"
      , `Assoc
          [ ( "choice_index"
            , `Assoc [ "type", `String "integer"; "minimum", `Int 0; "maximum", `Int 64 ] )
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
          ; ( "plan"
            , `Assoc
                [ "type", `String "array"
                ; ( "items"
                  , `Assoc
                      [ "type", `String "string"
                      ; "pattern", `String "^(pass|card_[0-9]+)$"
                      ] )
                ; "maxItems", `Int 4
                ] )
          ] )
    ; "required", `List [ `String "choice_index"; `String "standing_yield"; `String "plan" ]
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

let talk_schema_for_seats (seats : Seat.t list) : Yojson.Safe.t =
  let seat_strings =
    let active = if List.is_empty seats then Seat.all else seats in
    `String "none" :: List.map active ~f:(fun s -> `String (Seat.to_string s))
  in
  let seat_enum = `Assoc [ "type", `String "string"; "enum", `List seat_strings ] in
  `Assoc
    [ "type", `String "object"
    ; ( "properties"
      , `Assoc
          [ "speak", `Assoc [ "type", `String "boolean" ]
          ; ( "intent"
            , `Assoc
                [ "type", `String "string"
                ; ( "enum"
                  , `List
                      [ `String "banter"
                      ; `String "propose"
                      ; `String "accept"
                      ; `String "decline"
                      ; `String "counter"
                      ] )
                ] )
          ; "target", seat_enum
          ; ( "deal_kind"
            , `Assoc
                [ "type", `String "string"
                ; ( "enum"
                  , `List
                      [ `String "truce"
                      ; `String "dont_attack"
                      ; `String "attack_seat"
                      ; `String "spare_board"
                      ; `String "help_stop"
                      ; `String "custom"
                      ] )
                ] )
          ; "focus_seat", seat_enum
          ; "duration", `Assoc [ "type", `String "integer"; "minimum", `Int 1; "maximum", `Int 3 ]
          ; "text", `Assoc [ "type", `String "string"; "maxLength", `Int 180 ]
          ; "private_plan", `Assoc [ "type", `String "string"; "maxLength", `Int 120 ]
          ] )
    ; ( "required"
      , `List
          [ `String "speak"
          ; `String "intent"
          ; `String "target"
          ; `String "deal_kind"
          ; `String "focus_seat"
          ; `String "duration"
          ; `String "text"
          ; `String "private_plan"
          ] )
    ; "additionalProperties", `Bool false
    ]
;;

let extract_json_from_content raw =
  let s = String.strip raw in
  match
    ( String.substr_index s ~pattern:"{"
    , String.substr_index_all s ~may_overlap:false ~pattern:"}" |> List.last )
  with
  | Some a, Some b when b >= a ->
    (try Ok (Yojson.Safe.from_string (String.sub s ~pos:a ~len:(b - a + 1))) with
     | exn -> Error (sprintf "Model output not valid JSON: %s" (Exn.to_string exn)))
  | _ -> Error "Model output not valid JSON: missing braces"
;;

type chat_error =
  | Transport_or_http_error of
      { err : string
      ; latency_ms : float
      }
  | Empty_content of
      { err : string
      ; latency_ms : float
      ; finish_reason : string option
      }
  | Invalid_json_content of
      { err : string
      ; latency_ms : float
      ; finish_reason : string option
      ; raw_content : string
      }

let call_structured_chat
      ~(cfg : Endpoint_config.t)
      ~temperature
      ~max_tokens
      ~timeout
      ~telemetry
      ~system_prompt
      ~history_turns
      ~user_prompt
      ~schema_name
      ~schema
  =
  let response_format =
    if cfg.use_json_object
    then `Assoc [ "type", `String "json_object" ]
    else json_schema_wrapper ~name:schema_name ~schema
  in
  let history_msgs =
    List.concat_map history_turns ~f:(fun (u, a) ->
      [ `Assoc [ "role", `String "user"; "content", `String u ]
      ; `Assoc [ "role", `String "assistant"; "content", `String a ]
      ])
  in
  let messages =
    [ `Assoc [ "role", `String "system"; "content", `String system_prompt ] ]
    @ history_msgs
    @ [ `Assoc [ "role", `String "user"; "content", `String user_prompt ] ]
  in
  let base_fields =
    [ "model", `String cfg.model
    ; "messages", `List messages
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
    Error (Transport_or_http_error { err = e; latency_ms })
  | Ok resp ->
    let usage = parse_usage resp in
    (match extract_assistant_content resp with
     | Error e ->
       Option.iter telemetry ~f:(fun tel -> Telemetry.record_fallback tel ~latency_ms e);
       Error (Empty_content { err = e; latency_ms; finish_reason = usage.finish_reason })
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
        | Error e ->
          Error
            (Invalid_json_content
               { err = e
               ; latency_ms
               ; finish_reason = usage.finish_reason
               ; raw_content
               })))
;;

let find_int_field json field_names =
  let open Yojson.Safe.Util in
  List.find_map field_names ~f:(fun k ->
    match json |> member k with
    | `Int i -> Some i
    | `String s -> Int.of_string_opt (String.strip s)
    | _ -> None)
;;

let find_string_field json field_names =
  let open Yojson.Safe.Util in
  List.find_map field_names ~f:(fun k ->
    match json |> member k with
    | `String s ->
      let trimmed = String.strip s in
      if String.is_empty trimmed then None else Some trimmed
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

let seat_of_string_opt s =
  match String.strip s with
  | "Seat_0" | "seat_0" | "0" -> Some Seat.Seat_0
  | "Seat_1" | "seat_1" | "1" -> Some Seat.Seat_1
  | "Seat_2" | "seat_2" | "2" -> Some Seat.Seat_2
  | "Seat_3" | "seat_3" | "3" -> Some Seat.Seat_3
  | _ -> None
;;

let card_id_of_string_opt s =
  let s = String.strip s in
  match String.chop_prefix s ~prefix:"card_" with
  | Some num -> Option.map (Int.of_string_opt num) ~f:Ids.Card_instance_id.of_int
  | None -> Option.map (Int.of_string_opt s) ~f:Ids.Card_instance_id.of_int
;;

let target_of_string_opt s =
  let s = String.strip s in
  match seat_of_string_opt s with
  | Some seat -> Some (Action.Target.Player seat)
  | None ->
    (match card_id_of_string_opt s with
     | Some cid -> Some (Action.Target.Permanent cid)
     | None -> None)
;;

let parse_plan_step (item : Yojson.Safe.t) : Action.Turn_plan_step.t option =
  match item with
  | `String s ->
    let low = String.lowercase (String.strip s) in
    if String.equal low "pass" || String.equal low "pass_priority"
    then Some (Action.Turn_plan_step.Pass { standing_yield = None })
    else
      Option.map (card_id_of_string_opt s) ~f:(fun card_id ->
        Action.Turn_plan_step.Play_or_cast
          { card_id; target = None; mana_constraint = None })
  | `Int n ->
    Some
      (Action.Turn_plan_step.Play_or_cast
         { card_id = Ids.Card_instance_id.of_int n; target = None; mana_constraint = None })
  | `Assoc _ ->
    (match find_string_field item [ "action"; "kind"; "type" ] with
     | Some s
       when String.equal (String.lowercase s) "pass"
            || String.equal (String.lowercase s) "pass_priority" ->
       Some (Action.Turn_plan_step.Pass { standing_yield = None })
     | _ ->
       let card_opt =
         match find_string_field item [ "card"; "card_id"; "id" ] with
         | Some s -> card_id_of_string_opt s
         | None ->
           Option.map (find_int_field item [ "card"; "card_id"; "id" ]) ~f:Ids.Card_instance_id.of_int
       in
       let target =
         Option.bind
           (find_string_field item [ "target"; "target_id"; "target_seat" ])
           ~f:target_of_string_opt
       in
       Option.map card_opt ~f:(fun card_id ->
         Action.Turn_plan_step.Play_or_cast { card_id; target; mana_constraint = None }))
  | _ -> None
;;

let parse_turn_plan_json (json : Yojson.Safe.t) : Action.Turn_plan_step.t list =
  match find_list_field json [ "plan"; "turn_plan"; "follow_up"; "steps"; "next_steps" ] with
  | None -> []
  | Some items -> List.filter_map items ~f:parse_plan_step |> fun xs -> List.take xs 4
;;

let parse_deal_intent
      ~(speaker : Seat.t)
      ~(trigger : Table_talk.Trigger.t)
      ~text
      (json : Yojson.Safe.t)
  : Table_talk.Deal_intent.t
  =
  let intent_str =
    find_string_field json [ "intent"; "deal_action"; "move"; "action" ]
    |> Option.map ~f:String.lowercase
  in
  let target_seat =
    Option.bind
      (find_string_field json [ "target"; "target_seat"; "to_seat"; "to"; "counterparty" ])
      ~f:seat_of_string_opt
    |> Option.filter ~f:(fun s -> not (Seat.equal s speaker))
  in
  let focus_seat =
    Option.bind
      (find_string_field json [ "focus_seat"; "focus"; "about_seat"; "threat_seat" ])
      ~f:seat_of_string_opt
  in
  let kind_str =
    find_string_field json [ "deal_kind"; "kind"; "terms" ]
    |> Option.value ~default:"truce"
  in
  let duration_turns =
    find_int_field json [ "duration"; "duration_turns"; "turns" ]
    |> Option.value ~default:1
    |> Int.clamp_exn ~min:1 ~max:3
  in
  let summary =
    find_string_field json [ "deal_summary"; "summary" ]
    |> Option.value ~default:(
         let s = String.strip text in
         if String.length s <= 90
         then s
         else Table_talk.Submission.utf8_safe_prefix s ~max_bytes:90 ^ "...")
  in
  let default_proposer =
    match trigger with
    | Deal_reply { proposer; _ } -> Some proposer
    | Attack_bargaining { attacker } when not (Seat.equal attacker speaker) -> Some attacker
    | _ -> target_seat
  in
  match intent_str with
  | Some ("accept" | "accepted" | "agree" | "deal") ->
    (match default_proposer with
     | Some proposer -> Table_talk.Deal_intent.Accept { proposer }
     | None -> Table_talk.Deal_intent.Banter)
  | Some ("decline" | "declined" | "reject" | "refuse") ->
    (match default_proposer with
     | Some proposer -> Table_talk.Deal_intent.Decline { proposer }
     | None -> Table_talk.Deal_intent.Banter)
  | Some ("counter" | "counteroffer" | "counter_offer") ->
    let to_seat =
      match trigger with
      | Deal_reply { proposer; _ } -> Some proposer
      | _ -> target_seat
    in
    (match to_seat with
     | Some ts when not (Seat.equal ts speaker) ->
       let kind = Table_talk.Deal_kind.of_string_and_target ~kind_str ~focus_seat in
       Table_talk.Deal_intent.Counteroffer { to_seat = ts; kind; summary; duration_turns }
     | _ -> Table_talk.Deal_intent.Banter)
  | Some ("propose" | "offer" | "pitch" | "deal_offer") ->
    let kind = Table_talk.Deal_kind.of_string_and_target ~kind_str ~focus_seat in
    Table_talk.Deal_intent.Propose
      { to_seat = target_seat; kind; summary; duration_turns }
  | Some ("banter" | "callout" | "comment" | "none") -> Table_talk.Deal_intent.Banter
  | _ -> Table_talk.Deal_intent.infer_from_text ~trigger ~text
;;

(** Recover structured intent from a truncated JSON talk prefix when present;
    never invents [Accept]/[Propose] from free text if ["intent"] was not present. *)
let salvage_deal_intent ~speaker ~trigger ~text raw =
  let fields =
    List.filter_opt
      [ Option.map (salvage_json_string raw "intent") ~f:(fun s -> "intent", `String s)
      ; Option.map (salvage_json_string raw "target") ~f:(fun s -> "target", `String s)
      ; Option.map (salvage_json_string raw "deal_kind") ~f:(fun s -> "deal_kind", `String s)
      ; Option.map (salvage_json_string raw "focus_seat") ~f:(fun s -> "focus_seat", `String s)
      ; Option.map (salvage_json_int raw "duration") ~f:(fun n -> "duration", `Int n)
      ]
  in
  if List.exists fields ~f:(fun (k, _) -> String.equal k "intent")
  then parse_deal_intent ~speaker ~trigger ~text (`Assoc fields)
  else Table_talk.Deal_intent.Banter
;;

(** Shared static prefix identical across all 4 seats and all concurrent pods
    to maximize Flare / llama.cpp prefix KV-cache reuse. *)
let shared_rules_prefix =
  "You are playing multiplayer Magic: The Gathering Commander (2-4 players, 40 life, 21 combat commander \
   damage, APNAP stack) enforced by an authoritative OCaml rules engine.\n\
   Table deals are strictly non-binding. Base threat evaluation on actual public deeds, \
   trust scores, grudges, and board state. Respond ONLY with a compact JSON object \
   matching the requested schema.\n\
   During your own main phase on an empty stack, you may include an optional \"plan\" \
   array of up to 4 follow-up card_N IDs (and/or \"pass\") to execute sequentially \
   without extra prompts while no opponent intervenes."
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
  let my_seat_ref = ref Seat.Seat_0 in
  let ledger_ref = ref None in
  let priority_history_ref = ref (View.Seat_view.Prompt_history.create ()) in
  let priority_thread : (string * string) Queue.t = Queue.create () in
  let on_seat_assigned ~game_id ~seat ~deck_name ~deck_primer =
    my_seat_ref := seat;
    ledger_ref := Some (Table_talk.Social_ledger.empty ~self:seat);
    priority_history_ref := View.Seat_view.Prompt_history.create ();
    Queue.clear priority_thread;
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
  let on_deal_agreed ~deal =
    ledger_ref
    := Option.map !ledger_ref ~f:(fun l -> Table_talk.Social_ledger.record_deal l deal);
    fallback.on_deal_agreed ~deal
  in
  let on_deal_status_changed ~deal ~culprit ~reason =
    ledger_ref
    := Option.map !ledger_ref ~f:(fun l ->
         Table_talk.Social_ledger.apply_deal_verdict
           l
           ~self:!my_seat_ref
           ~deal
           ~culprit
           ~reason);
    fallback.on_deal_status_changed ~deal ~culprit ~reason
  in
  let endpoint_for_tier = function
    | Rpc_protocol.Decision_tier.Tier_1_routine -> tier_1
    | Tier_2_strategic -> Option.value tier_2 ~default:tier_1
  in
  let social_ledger_str ~(view : View.Seat_view.t) () =
    let active_seats = List.map view.players ~f:(fun p -> p.seat) in
    ledger_ref
    := Option.map !ledger_ref ~f:(fun l ->
         Table_talk.Social_ledger.filter_seats l ~seats:active_seats);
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
      ; queued_plan = []
      }
    in
    action, meta
  in
  let llm_meta ?(queued_plan = []) (usage : usage_info) latency_ms : Seat_agent.Decision_meta.t =
    { source = Llm
    ; finish_reason = usage.finish_reason
    ; latency_ms
    ; prompt_tokens = usage.prompt_tokens
    ; cached_tokens = usage.cached_tokens
    ; completion_tokens = usage.completion_tokens
    ; reasoning_tokens = usage.reasoning_tokens
    ; queued_plan
    }
  in
  let handle_decision_chat_error ~decision_id ~tier ~view ~prompt ~retry_error = function
    | Transport_or_http_error { err; latency_ms } ->
      make_fallback_decision
        ~err
        ~latency_ms
        ~finish_reason:None
        ~decision_id
        ~tier
        ~view
        ~prompt
        ~retry_error
    | Empty_content { err; latency_ms; finish_reason } ->
      make_fallback_decision
        ~err
        ~latency_ms
        ~finish_reason
        ~decision_id
        ~tier
        ~view
        ~prompt
        ~retry_error
    | Invalid_json_content { err; latency_ms; finish_reason; raw_content = _ } ->
      Option.iter telemetry ~f:(fun tel -> Telemetry.record_fallback tel ~latency_ms err);
      make_fallback_decision
        ~err
        ~latency_ms
        ~finish_reason
        ~decision_id
        ~tier
        ~view
        ~prompt
        ~retry_error
  in
  let decide ~decision_id ~tier ~view ~prompt ~retry_error =
    let cfg = endpoint_for_tier tier in
    let retry_note =
      match retry_error with
      | None -> ""
      | Some e -> sprintf "\nPREVIOUS ACTION REJECTED BY ENGINE: %s\n" e
    in
    let stateless_board_text () =
      View.Seat_view.to_prompt_text
        ~include_verbatim_talk:false
        ?social_ledger:(social_ledger_str ~view ())
        view
    in
    match prompt with
    | Action.Prompt_kind.Priority choices ->
      let max_index = Int.max 0 (List.length choices - 1) in
      let allow_plan =
        Seat.equal view.for_seat view.active_seat
        && Phase.is_main view.phase
        && List.is_empty view.stack
        && List.length choices > 1
        && Option.is_none retry_error
      in
      (* Keep the multi-turn priority thread bounded (~12 turns = ~6-9k max tokens)
         so decode throughput stays fast while preserving ~70-85% Flare KV cache hits. *)
      if Queue.length priority_thread >= 12
      then (
        Queue.clear priority_thread;
        priority_history_ref := View.Seat_view.Prompt_history.create ());
      let board_text, pending_delta =
        View.Seat_view.to_delta_prompt_text
          ~include_verbatim_talk:false
          ?social_ledger:(social_ledger_str ~view ())
          ~history:!priority_history_ref
          view
      in
      let choice_lines =
        List.mapi choices ~f:(fun i c ->
          sprintf "  [%d] %s" i (Action.Legal_choice.describe c))
        |> String.concat ~sep:"\n"
      in
      let format_hint =
        if allow_plan
        then
          sprintf
            "Return JSON: {\"choice_index\": 0..%d, \"standing_yield\": \
             \"none\"|\"until_my_turn\"|\"until_combat\"|\"wake_on_high_leverage\", \
             \"plan\": [\"card_N\", ..., \"pass\"]}.\n\
             Put follow-up main-phase card_N IDs from your hand/CZ (and \"pass\" when done) in \"plan\", or [] if single-step."
            max_index
        else
          sprintf
            "Return JSON: {\"choice_index\": 0..%d, \
             \"standing_yield\": \"none\"|\"until_my_turn\"|\"until_combat\"|\"wake_on_high_leverage\", \
             \"plan\": []}."
            max_index
      in
      let user_prompt =
        sprintf "%s%s\nLEGAL ACTIONS:\n%s\n%s" board_text retry_note choice_lines format_hint
      in
      (match%bind
         call_structured_chat
           ~cfg
           ~temperature:cfg.temperature
           ~max_tokens:cfg.max_tokens
           ~timeout:http_timeout
           ~telemetry
           ~system_prompt:!system_prefix_ref
           ~history_turns:(Queue.to_list priority_thread)
           ~user_prompt
           ~schema_name:"commander_priority_action"
           ~schema:fixed_priority_schema
       with
       | Error chat_err ->
         handle_decision_chat_error
           ~decision_id
           ~tier
           ~view
           ~prompt
           ~retry_error
           chat_err
       | Ok (json, raw_content, usage, latency_ms) ->
         (try
            let open Yojson.Safe.Util in
            let parsed_plan = if allow_plan then parse_turn_plan_json json else [] in
            let yield_str =
              try json |> member "standing_yield" |> to_string with _ -> "none"
            in
            let standing_yield =
              match yield_str with
              | "until_my_turn" -> Some Action.Standing_yield.Until_my_turn
              | "until_combat" -> Some Action.Standing_yield.Until_combat
              | "wake_on_high_leverage" ->
                Some Action.Standing_yield.Wake_on_high_leverage
              | _ -> None
            in
            let act, queued_plan =
              match
                find_int_field
                  json
                  [ "choice_index"; "index"; "action_index"; "choice"; "action" ]
              with
              | Some idx ->
                if idx < 0 || idx > max_index
                then
                  failwith
                    (sprintf "Out-of-range choice_index %d (valid 0..%d)" idx max_index);
                let act =
                  if idx = 0
                  then Action.Pass { standing_yield }
                  else Action.Choose_legal_index { index = idx; mana_constraint = None }
                in
                (* Avoid duplicating the immediate choice if the model repeated its card_id at head of plan *)
                let immediate_card_id =
                  match List.nth choices idx with
                  | Some (Special_action { card_id; _ } | Play_land { card_id; _ } | Cast_spell { card_id; _ }) -> Some card_id
                  | _ -> None
                in
                let deduped_plan =
                  match parsed_plan, immediate_card_id with
                  | Play_or_cast { card_id; _ } :: rest, Some cid
                    when Ids.Card_instance_id.equal card_id cid -> rest
                  | _ -> parsed_plan
                in
                act, (if idx = 0 then [] else deduped_plan)
              | None ->
                (* Salvage if model omitted choice_index and put the full sequence in "plan" *)
                (match parsed_plan with
                 | first :: rest ->
                   (match Action.Turn_plan_step.resolve_in_choices first choices with
                    | Some act -> act, rest
                    | None -> failwith "Missing integer choice_index field")
                 | [] -> failwith "Missing integer choice_index field")
            in
            (* Commit delta history and enqueue turn ONLY after full parse & validation succeed *)
            View.Seat_view.Prompt_history.commit !priority_history_ref pending_delta;
            Queue.enqueue priority_thread (user_prompt, raw_content);
            return (act, llm_meta ~queued_plan usage latency_ms)
          with
          | exn ->
            let err = Exn.to_string exn in
            Option.iter telemetry ~f:(fun tel ->
              Telemetry.downgrade_ok_to_fallback tel ~latency_ms err);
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
      let board_text = stateless_board_text () in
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
           ~history_turns:[]
           ~user_prompt
           ~schema_name:"commander_declare_attackers"
           ~schema:(attacks_schema ~eligible_ids ~defender_names)
       with
       | Error chat_err ->
         handle_decision_chat_error ~decision_id ~tier ~view ~prompt ~retry_error chat_err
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
            Option.iter telemetry ~f:(fun tel ->
              Telemetry.downgrade_ok_to_fallback tel ~latency_ms err);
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
      let board_text = stateless_board_text () in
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
           ~history_turns:[]
           ~user_prompt
           ~schema_name:"commander_declare_blockers"
           ~schema:(blocks_schema ~blocker_ids ~attacker_ids)
       with
       | Error chat_err ->
         handle_decision_chat_error ~decision_id ~tier ~view ~prompt ~retry_error chat_err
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
            Option.iter telemetry ~f:(fun tel ->
              Telemetry.downgrade_ok_to_fallback tel ~latency_ms err);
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
      let board_text = stateless_board_text () in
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
           ~history_turns:[]
           ~user_prompt
           ~schema_name:"commander_choose_options"
           ~schema:(choose_options_schema ~max_idx)
       with
       | Error chat_err ->
         handle_decision_chat_error ~decision_id ~tier ~view ~prompt ~retry_error chat_err
       | Ok (json, _raw, usage, latency_ms) ->
         (try
            let open Yojson.Safe.Util in
            let indices =
              find_list_field json [ "indices"; "choices"; "selected" ]
              |> Option.value_exn ~message:"Missing indices list"
              |> List.map ~f:to_int
            in
            return (Action.Choose_option_indices indices, llm_meta usage latency_ms)
          with
          | exn ->
            let err = Exn.to_string exn in
            Option.iter telemetry ~f:(fun tel ->
              Telemetry.downgrade_ok_to_fallback tel ~latency_ms err);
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
    let base_cfg = endpoint_for_tier Tier_2_strategic in
    (* Keep table-talk snappy: cap thinking budget at 48 tokens and use compact stateless board *)
    let cfg =
      { base_cfg with
        thinking_token_budget =
          Option.map base_cfg.thinking_token_budget ~f:(Int.min 48)
      }
    in
    let talk_max_tokens = Int.max cfg.max_tokens 384 in
    let board_text =
      View.Seat_view.to_prompt_text
        ~include_verbatim_talk:true
        ?social_ledger:(social_ledger_str ~view ())
        view
    in
    let talk_instructions =
      match trigger with
      | Table_talk.Trigger.Deal_reply { proposer; offer_text; allow_counter } ->
        let intent_opts =
          if allow_counter then "\"accept\"|\"decline\"|\"counter\"" else "\"accept\"|\"decline\""
        in
        let counter_note =
          if allow_counter
          then
            " If countering, set deal_kind (truce|dont_attack|attack_seat|spare_board|help_stop|custom), \
             focus_seat (Seat_K|none), duration (1..3)."
          else ""
        in
        sprintf
          "DEAL REPLY WINDOW: %s just offered: \"%s\"\n\
           Evaluate this non-binding deal against YOUR SOCIAL LEDGER (trust/grudges) and board state. \
           Use fresh phrasing—never repeat words from RECENT TABLE CLAIMS. Keep text <= %d chars \
           (1 short sentence) and private_plan <= 12 words.%s\n\
           Return JSON with keys: speak (true), intent (%s), target (\"%s\"), deal_kind, focus_seat, duration (1..3), text, private_plan."
          (Seat.to_string proposer)
          offer_text
          max_chars
          counter_note
          intent_opts
          (Seat.to_string proposer)
      | _ ->
        sprintf
          "TALK WINDOW: %s\n\
           DEFAULT TO speak=false (with text=\"\" and private_plan=\"\") unless a brand-new concrete \
           deal or urgent threat callout genuinely shifts the table right now. Do NOT repeat an \
           active deal already in YOUR SOCIAL LEDGER and never copy phrases from RECENT TABLE CLAIMS. \
           If speaking, keep text <= %d chars (1 punchy sentence) and private_plan <= 12 words.\n\
           Return JSON with keys: speak (bool), intent (\"banter\"|\"propose\"), target (\"Seat_K\"|\"none\"), \
           deal_kind (\"truce\"|\"dont_attack\"|\"attack_seat\"|\"spare_board\"|\"help_stop\"|\"custom\"), \
           focus_seat (\"Seat_M\"|\"none\"), duration (1..3), text, private_plan."
          (Sexp.to_string (Table_talk.Trigger.sexp_of_t trigger))
          max_chars
    in
    let user_prompt = sprintf "%s\n%s" board_text talk_instructions in
    match%bind
      call_structured_chat
        ~cfg
        ~temperature:cfg.talk_temperature
        ~max_tokens:talk_max_tokens
        ~timeout:http_timeout
        ~telemetry
        ~system_prompt:!system_prefix_ref
        ~history_turns:[]
        ~user_prompt
        ~schema_name:"commander_table_talk"
        ~schema:(talk_schema_for_seats (List.map view.players ~f:(fun p -> p.seat)))
    with
    | Error (Invalid_json_content { err; latency_ms; finish_reason = _; raw_content }) ->
      (* Salvage partial talk JSON if [speak] and [text] completed before max_tokens *)
      (match salvage_talk_json raw_content with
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
         return Seat_agent.Speak_result.silent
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
         let submission =
           Table_talk.Submission.sanitize ~max_chars (Speak { text; private_plan })
         in
         let intent =
           Some
             (salvage_deal_intent ~speaker:view.for_seat ~trigger ~text raw_content)
         in
         return ({ Seat_agent.Speak_result.submission; intent } : Seat_agent.Speak_result.t)
       | None ->
         Option.iter telemetry ~f:(fun tel -> Telemetry.record_fallback tel ~latency_ms err);
         fallback.speak ~window_id ~trigger ~view ~max_chars)
    | Error (Transport_or_http_error _ | Empty_content _) ->
      (* Telemetry already recorded once by [call_structured_chat] *)
      fallback.speak ~window_id ~trigger ~view ~max_chars
    | Ok (json, _raw, _usage, latency_ms) ->
      (try
         let open Yojson.Safe.Util in
         let should_speak =
           match json |> member "speak" with
           | `Bool b -> b
           | _ ->
             (match find_string_field json [ "text"; "message"; "speech" ] with
              | Some _ -> true
              | None -> false)
         in
         let text =
           find_string_field json [ "text"; "message"; "speech"; "utterance" ]
           |> Option.value ~default:""
         in
         let private_plan =
           find_string_field json [ "private_plan"; "plan"; "thought" ]
           |> Option.value ~default:""
         in
         if (not should_speak) || String.is_empty (String.strip text)
         then return Seat_agent.Speak_result.silent
         else (
           let submission =
             Table_talk.Submission.sanitize
               ~max_chars
               (Speak
                  { text
                  ; private_plan =
                      if String.is_empty (String.strip private_plan)
                      then None
                      else Some private_plan
                  })
           in
           let intent =
             Some (parse_deal_intent ~speaker:view.for_seat ~trigger ~text json)
           in
           return ({ Seat_agent.Speak_result.submission; intent } : Seat_agent.Speak_result.t))
       with
       | exn ->
         Option.iter telemetry ~f:(fun tel ->
           Telemetry.downgrade_ok_to_fallback tel ~latency_ms (Exn.to_string exn));
         fallback.speak ~window_id ~trigger ~view ~max_chars)
  in
  let on_game_over ~game_id ~outcome = fallback.on_game_over ~game_id ~outcome in
  { name = agent_name
  ; on_seat_assigned
  ; decide
  ; speak
  ; on_deal_agreed
  ; on_deal_status_changed
  ; on_game_over
  }
;;

open! Core
open Async
open Quadrille_table

type resolver = string list -> (Card_ref.t String.Map.t * string list) Deferred.t

type t =
  { cache_dir : string
  ; mem_cache : Card_ref.t String.Table.t
  ; sequencer : unit Throttle.Sequencer.t
  ; last_request_at : Time_ns.t ref
  ; rulings_sequencer : unit Throttle.Sequencer.t
  ; last_rulings_request_at : Time_ns.t ref
  ; rulings_mem_cache : string list String.Table.t
  ; custom_resolver : resolver option
  }

let normalize_key name =
  String.strip name
  |> String.lowercase
  |> String.map ~f:(fun c ->
    if Char.is_alphanum c then c else '_')
;;

let cache_key name = String.strip name |> String.lowercase

let ensure_dir dir =
  let rec loop d =
    match Sys_unix.file_exists d with
    | `Yes -> ()
    | `No | `Unknown ->
      let parent = Filename.dirname d in
      if not (String.equal parent d) then loop parent;
      (try Core_unix.mkdir d ~perm:0o755 with
       | Core_unix.Unix_error (Core_unix.EEXIST, _, _) -> ())
  in
  loop dir
;;

let create ~cache_dir ?custom_resolver () =
  ensure_dir cache_dir;
  { cache_dir
  ; mem_cache = String.Table.create ()
  ; sequencer = Throttle.Sequencer.create ~continue_on_error:true ()
  ; last_request_at = ref Time_ns.epoch
  ; rulings_sequencer = Throttle.Sequencer.create ~continue_on_error:true ()
  ; last_rulings_request_at = ref Time_ns.epoch
  ; rulings_mem_cache = String.Table.create ()
  ; custom_resolver
  }
;;

let json_field json key =
  match json with
  | `Assoc fields -> List.Assoc.find fields ~equal:String.equal key
  | _ -> None
;;

let json_string_opt json key =
  match json_field json key with
  | Some (`String s) -> Some s
  | _ -> None
;;

let json_int_opt json key =
  match json_field json key with
  | Some (`Int n) -> Some n
  | Some (`Float f) -> Some (Float.to_int f)
  | _ -> None
;;

let extract_image_uris json =
  match json_field json "image_uris" with
  | Some uris ->
    let small = json_string_opt uris "small" in
    let large = json_string_opt uris "large" in
    let normal =
      Option.first_some
        (json_string_opt uris "normal")
        (Option.first_some large small)
    in
    let art_crop = json_string_opt uris "art_crop" in
    normal, small, large, art_crop
  | None -> None, None, None, None
;;

let face_of_json
  ?fallback_image
  ?fallback_small
  ?fallback_large
  ?fallback_art
  face_json
  : Card_face.t
  =
  let img, small, large, art = extract_image_uris face_json in
  let image_uri = Option.first_some img fallback_image in
  let image_uri_small = Option.first_some small fallback_small in
  let image_uri_large = Option.first_some large fallback_large in
  let art_crop_uri = Option.first_some art fallback_art in
  { Card_face.name = json_string_opt face_json "name" |> Option.value ~default:"Unknown"
  ; image_uri
  ; image_uri_small
  ; image_uri_large
  ; art_crop_uri
  ; type_line = json_string_opt face_json "type_line" |> Option.value ~default:""
  ; mana_cost = json_string_opt face_json "mana_cost" |> Option.value ~default:""
  ; oracle_text = json_string_opt face_json "oracle_text" |> Option.value ~default:""
  ; power = json_string_opt face_json "power"
  ; toughness = json_string_opt face_json "toughness"
  ; loyalty = json_string_opt face_json "loyalty"
  }
;;

let card_ref_of_scryfall_json json =
  match json_string_opt json "name" with
  | None -> Or_error.error_string "Scryfall card JSON missing 'name'"
  | Some name ->
    let scryfall_id = json_string_opt json "id" in
    let layout = json_string_opt json "layout" |> Option.value ~default:"normal" in
    let top_img, top_small, top_large, top_art = extract_image_uris json in
    let faces =
      match json_field json "card_faces" with
      | Some (`List ((_ :: _) as face_jsons)) ->
        List.map
          face_jsons
          ~f:
            (face_of_json
               ?fallback_image:top_img
               ?fallback_small:top_small
               ?fallback_large:top_large
               ?fallback_art:top_art)
      | _ -> [ face_of_json json ]
    in
    let front = List.hd_exn faces in
    let type_line =
      json_string_opt json "type_line" |> Option.value ~default:front.type_line
    in
    let mana_cost =
      json_string_opt json "mana_cost" |> Option.value ~default:front.mana_cost
    in
    let oracle_text =
      match json_string_opt json "oracle_text" with
      | Some s -> s
      | None ->
        List.map faces ~f:(fun f -> f.oracle_text)
        |> List.filter ~f:(fun s -> not (String.is_empty s))
        |> String.concat ~sep:"\n//\n"
    in
    let power = Option.first_some (json_string_opt json "power") front.power in
    let toughness = Option.first_some (json_string_opt json "toughness") front.toughness in
    let loyalty = Option.first_some (json_string_opt json "loyalty") front.loyalty in
    let cmc = json_int_opt json "cmc" |> Option.value ~default:0 in
    let lower_tl = String.lowercase front.type_line in
    let is_land = String.is_substring lower_tl ~substring:"land" in
    let is_permanent =
      if String.is_empty (String.strip lower_tl)
      then true
      else
        not
          (String.is_substring lower_tl ~substring:"instant"
           || String.is_substring lower_tl ~substring:"sorcery")
    in
    Ok
      { Card_ref.name
      ; scryfall_id
      ; faces
      ; type_line
      ; mana_cost
      ; oracle_text
      ; power
      ; toughness
      ; loyalty
      ; cmc
      ; is_land
      ; is_permanent
      ; is_token = false
      ; layout
      }
;;

let preset_oracle =
  lazy (
    Yojson.Safe.from_string Quadrille_rules.Preset_oracle.json
    |> Yojson.Safe.Util.to_list
    |> List.fold ~init:String.Map.empty ~f:(fun acc json ->
      let card = card_ref_of_scryfall_json json |> Or_error.ok_exn in
      let front = Quadrille_core.Card_metadata.front_face_name card.name in
      Map.set (Map.set acc ~key:(cache_key front) ~data:card)
        ~key:(cache_key card.name) ~data:card))
;;

let cache_path t name =
  Filename.concat t.cache_dir (normalize_key name ^ ".json")
;;

let try_read_cache t name =
  let key = cache_key name in
  match Hashtbl.find t.mem_cache key with
  | Some _ as hit -> return hit
  | None ->
    let path = cache_path t name in
    (match%bind Sys.file_exists path with
     | `Yes ->
       (match%map
          Monitor.try_with (fun () ->
            let%map content = Reader.file_contents path in
            Yojson.Safe.from_string content |> Card_ref.t_of_yojson)
        with
        | Ok card ->
          Hashtbl.set t.mem_cache ~key ~data:card;
          Some card
        | Error _ -> None)
     | `No | `Unknown -> return None)
;;

let write_cache t ~lookup_name (card : Card_ref.t) =
  let keys =
    List.dedup_and_sort
      ~compare:String.compare
      [ cache_key lookup_name
      ; cache_key card.name
      ; cache_key (Quadrille_core.Card_metadata.front_face_name card.name)
      ]
  in
  List.iter keys ~f:(fun k -> Hashtbl.set t.mem_cache ~key:k ~data:card);
  let json_str = Card_ref.yojson_of_t card |> Yojson.Safe.to_string in
  let path = cache_path t lookup_name in
  let tmp_path = path ^ ".tmp" in
  Monitor.try_with (fun () ->
    let%bind () = Writer.save tmp_path ~contents:json_str in
    Unix.rename ~src:tmp_path ~dst:path)
  >>| ignore
;;

let fetch_batch_from_scryfall t batch =
  Throttle.enqueue t.sequencer (fun () ->
    (* Enforce Scryfall's /cards/collection 2 req/s rate limit with 550ms spacing *)
    let now = Time_ns.now () in
    let elapsed = Time_ns.diff now !(t.last_request_at) in
    let min_gap = Time_ns.Span.of_ms 550.0 in
    let%bind () =
      if Time_ns.Span.(elapsed < min_gap)
      then Clock_ns.after (Time_ns.Span.( - ) min_gap elapsed)
      else return ()
    in
    t.last_request_at := Time_ns.now ();
    let identifiers =
      List.map batch ~f:(fun name ->
        `Assoc [ "name", `String (Quadrille_core.Card_metadata.front_face_name name) ])
    in
    let body_str =
      `Assoc [ "identifiers", `List identifiers ] |> Yojson.Safe.to_string
    in
    let headers =
      Cohttp.Header.of_list
        [ "User-Agent", "quadrille-table/0.1"
        ; "Accept", "application/json"
        ; "Content-Type", "application/json"
        ]
    in
    let uri = Uri.of_string "https://api.scryfall.com/cards/collection" in
    match%bind
      Monitor.try_with (fun () ->
        let%bind resp, resp_body =
          Cohttp_async.Client.post
            ~headers
            ~body:(Cohttp_async.Body.of_string body_str)
            uri
        in
        let status = Cohttp.Response.status resp |> Cohttp.Code.code_of_status in
        let%map text = Cohttp_async.Body.to_string resp_body in
        status, text)
    with
    | Error exn ->
      return
        ( String.Map.empty
        , [ sprintf "Scryfall lookup failed (%s); using plain-text cards." (Exn.to_string exn) ]
        )
    | Ok (429, _) ->
      return
        ( String.Map.empty
        , [ "Scryfall rate-limited (HTTP 429); falling back to plain-text cards." ] )
    | Ok (status, _text) when status < 200 || status >= 300 ->
      return
        ( String.Map.empty
        , [ sprintf "Scryfall returned HTTP %d; falling back to plain-text cards." status ] )
    | Ok (_, text) ->
      (match Or_error.try_with (fun () -> Yojson.Safe.from_string text) with
       | Error err ->
         return
           ( String.Map.empty
           , [ sprintf "Failed to parse Scryfall JSON: %s" (Error.to_string_hum err) ] )
       | Ok json ->
         let cards_json =
           match json_field json "data" with
           | Some (`List items) -> items
           | _ -> []
         in
         let resolved_list =
           List.filter_map cards_json ~f:(fun item ->
             match card_ref_of_scryfall_json item with
             | Ok card -> Some card
             | Error _ -> None)
         in
         let by_key =
           List.fold resolved_list ~init:String.Map.empty ~f:(fun acc card ->
             let acc = Map.set acc ~key:(cache_key card.name) ~data:card in
             let front = Quadrille_core.Card_metadata.front_face_name card.name in
             Map.set acc ~key:(cache_key front) ~data:card)
         in
         let%map () =
           Deferred.List.iter ~how:`Sequential batch ~f:(fun req_name ->
             let k = cache_key req_name in
             let front_k =
               cache_key (Quadrille_core.Card_metadata.front_face_name req_name)
             in
             match Option.first_some (Map.find by_key k) (Map.find by_key front_k) with
             | Some card -> write_cache t ~lookup_name:req_name card
             | None -> return ())
         in
         by_key, []))
;;

let chunk_list lst ~size =
  let rec loop acc rest =
    if List.is_empty rest
    then List.rev acc
    else (
      let #(hd, tl) = List.split_n rest size in
      loop (hd :: acc) tl)
  in
  loop [] lst
;;

let resolve_remote_names t names =
  let unique =
    List.map names ~f:String.strip
    |> List.filter ~f:(fun s -> not (String.is_empty s))
    |> List.dedup_and_sort ~compare:String.Caseless.compare
  in
  match t.custom_resolver with
  | Some custom ->
    let%map map, warnings = custom unique in
    (* Ensure keys are lowercased *)
    let normalized =
      Map.fold map ~init:String.Map.empty ~f:(fun ~key ~data acc ->
        let acc = Map.set acc ~key:(cache_key key) ~data in
        let front = Quadrille_core.Card_metadata.front_face_name data.name in
        Map.set acc ~key:(cache_key front) ~data)
    in
    normalized, warnings
  | None ->
    let%bind cached_pairs =
      Deferred.List.map ~how:`Sequential unique ~f:(fun name ->
        let%map hit = try_read_cache t name in
        name, hit)
    in
    let cached_map, missing =
      List.fold
        cached_pairs
        ~init:(String.Map.empty, [])
        ~f:(fun (acc_map, acc_miss) (name, hit) ->
          match hit with
          | Some card ->
            let acc_map = Map.set acc_map ~key:(cache_key name) ~data:card in
            acc_map, acc_miss
          | None -> acc_map, acc_miss @ [ name ])
    in
    let batches = chunk_list missing ~size:75 in
    let%map resolved, warnings =
      Deferred.List.fold
        batches
        ~init:(cached_map, [])
        ~f:(fun (acc_map, acc_warn) batch ->
          let%map batch_map, batch_warn = fetch_batch_from_scryfall t batch in
          let merged =
            Map.merge_skewed acc_map batch_map ~combine:(fun ~key:_ _v1 v2 -> v2)
          in
          merged, acc_warn @ batch_warn)
    in
    let missing_warnings =
      List.filter_map unique ~f:(fun name ->
        let k = cache_key name in
        let front_k = cache_key (Quadrille_core.Card_metadata.front_face_name name) in
        if Map.mem resolved k || Map.mem resolved front_k || Map.mem (force preset_oracle) front_k
        then None
        else Some (sprintf "Card not found on Scryfall (using plain text): %s" name))
    in
    resolved, warnings @ missing_warnings
;;

(* Keep the cached/online printing (including art) when available. A
   bundled preset can still be loaded into a fully typed rules game
   without network access, on both decklist and individual lookup paths. *)
let resolve_names t names =
  let%map resolved, warnings = resolve_remote_names t names in
  let cards =
    List.fold names ~init:resolved ~f:(fun cards name ->
      let key = cache_key name in
      let front = cache_key (Quadrille_core.Card_metadata.front_face_name name) in
      (* A different Unfinity printing can have different lights. Never show a randomly
         resolved variant while playing the pinned one. *)
      let pinned = not (List.is_empty (Quadrille_rules.Deck.attraction_lights front)) in
      if not pinned && (Map.mem cards key || Map.mem cards front) then cards
      else
        match Map.find (force preset_oracle) front with
        | None -> cards
        | Some card -> Map.set (Map.set cards ~key ~data:card) ~key:front ~data:card)
  in
  cards, warnings
;;

let max_decklist_cards = 250
let max_decklist_unique_cards = 150

let check_decklist_bounds (deck : Quadrille_core.Decklist.t) : unit Or_error.t =
  let all_entries =
    deck.commanders @ deck.mainboard @ deck.attractions @ deck.sideboard
  in
  let unique_count =
    List.map all_entries ~f:(fun entry -> entry.name)
    |> List.dedup_and_sort ~compare:String.Caseless.compare
    |> List.length
  in
  if unique_count > max_decklist_unique_cards
  then
    Or_error.errorf
      "Decklist exceeds maximum of %d unique cards (%d)"
      max_decklist_unique_cards
      unique_count
  else (
    List.fold_result all_entries ~init:0 ~f:(fun acc (e : Quadrille_core.Decklist.Entry.t) ->
      let q = Int.max 1 e.quantity in
      if q > max_decklist_cards || acc > max_decklist_cards - q
      then
        Or_error.errorf
          "Decklist exceeds maximum of %d total cards"
          max_decklist_cards
      else Ok (acc + q))
    |> Or_error.ignore_m)
;;

let resolve_sections ~auxiliary t decklist_text =
  let accepts_sideboard deck =
    match auxiliary with
    | `Ignore -> true
    | `Reject -> false
    | `Rules -> Quadrille_rules.Deck_support.wishboard_enabled deck
  in
  match Quadrille_core.Decklist.of_string decklist_text with
  | Error err -> Deferred.Or_error.fail err
  | Ok deck when not (List.is_empty deck.sideboard || accepts_sideboard deck) ->
    return
      (Or_error.error_string
         "Rules imports do not support a sideboard, maybeboard or outside-game companion")
  | Ok deck ->
    let deck =
      match auxiliary with
      | `Rules -> deck
      | `Ignore | `Reject -> { deck with attractions = []; sideboard = [] }
    in
    (match check_decklist_bounds deck with
     | Error err -> Deferred.Or_error.fail err
     | Ok () ->
       let all_names =
         Quadrille_core.Decklist.unique_names deck
         @ List.map (deck.attractions @ deck.sideboard) ~f:(fun entry -> entry.name)
       in
       let%map resolved_map, resolve_warnings = resolve_names t all_names in
       let lookup name =
         let k = cache_key name in
         let front_k = cache_key (Quadrille_core.Card_metadata.front_face_name name) in
         match Option.first_some (Map.find resolved_map k) (Map.find resolved_map front_k) with
         | Some card -> card
         | None -> Card_ref.simple name
       in
       let expand entries =
         List.concat_map entries ~f:(fun (e : Quadrille_core.Decklist.Entry.t) ->
           let card = lookup e.name in
           List.init (Int.max 1 e.quantity) ~f:(fun _ -> card))
       in
       let commanders = expand deck.commanders in
       let mainboard = expand deck.mainboard in
       Ok
         ( commanders
         , mainboard
         , expand deck.attractions
         , expand deck.sideboard
         , deck.warnings @ resolve_warnings ))
;;

let resolve_decklist ?(allow_sideboard = true) t text =
  let auxiliary = if allow_sideboard then `Ignore else `Reject in
  let%map result = resolve_sections ~auxiliary t text in
  Or_error.map result ~f:(fun (commanders, mainboard, _, _, warnings) ->
    commanders, mainboard, warnings)
;;

let sanitize_scryfall_id raw =
  let s = String.strip raw |> String.lowercase in
  if String.is_empty s
     || String.length s > 64
     || not
          (String.for_all s ~f:(fun c ->
             Char.is_alphanum c || Char.equal c '-' || Char.equal c '_'))
  then None
  else Some s
;;

let rulings_cache_path t sanitized_id =
  let dir = Filename.concat t.cache_dir "rulings" in
  ensure_dir dir;
  Filename.concat dir (sanitized_id ^ ".json")
;;

let cap_rulings (items : (string * string) list) : string list =
  (* Sort descending by published_at (ISO YYYY-MM-DD), preserving relative order on ties *)
  let sorted =
    List.stable_sort items ~compare:(fun (d1, _) (d2, _) -> String.compare d2 d1)
  in
  let rec take acc chars count = function
    | [] -> List.rev acc
    | _ when count >= 5 -> List.rev acc
    | (_, comment) :: tl ->
      let clean = String.strip comment in
      if String.is_empty clean
      then take acc chars count tl
      else (
        let len = String.length clean in
        if count > 0 && chars + len > 600
        then List.rev acc
        else (
          let trimmed =
            if chars + len > 600
            then String.prefix clean (Int.max 60 (600 - chars))
            else clean
          in
          take (trimmed :: acc) (chars + String.length trimmed) (count + 1) tl))
  in
  take [] 0 0 sorted
;;

let parse_rulings_json text : string list option =
  match Or_error.try_with (fun () -> Yojson.Safe.from_string text) with
  | Error _ -> None
  | Ok json ->
    (match json_field json "data" with
     | Some (`List items) ->
       let pairs =
         List.filter_map items ~f:(fun item ->
           match json_string_opt item "comment" with
           | None -> None
           | Some comment ->
             let published_at =
               json_string_opt item "published_at" |> Option.value ~default:""
             in
             Some (published_at, comment))
       in
       Some (cap_rulings pairs)
     | _ -> None)
;;

let try_read_rulings_cache t sanitized_id =
  match Hashtbl.find t.rulings_mem_cache sanitized_id with
  | Some _ as hit -> return hit
  | None ->
    let path = rulings_cache_path t sanitized_id in
    (match%bind Sys.file_exists path with
     | `Yes ->
       (match%map
          Monitor.try_with (fun () ->
            let%map content = Reader.file_contents path in
            match Yojson.Safe.from_string content with
            | `List items ->
              List.filter_map items ~f:(function
                | `String s -> Some s
                | _ -> None)
            | _ -> failwith "invalid rulings cache JSON")
        with
        | Ok rulings ->
          Hashtbl.set t.rulings_mem_cache ~key:sanitized_id ~data:rulings;
          Some rulings
        | Error _ -> None)
     | `No | `Unknown -> return None)
;;

let write_rulings_cache t sanitized_id (rulings : string list) =
  Hashtbl.set t.rulings_mem_cache ~key:sanitized_id ~data:rulings;
  let json_str =
    `List (List.map rulings ~f:(fun s -> `String s)) |> Yojson.Safe.to_string
  in
  let path = rulings_cache_path t sanitized_id in
  let tmp_path = path ^ ".tmp" in
  Monitor.try_with (fun () ->
    let%bind () = Writer.save tmp_path ~contents:json_str in
    Unix.rename ~src:tmp_path ~dst:path)
  >>| ignore
;;

let fetch_rulings t ~scryfall_id =
  match scryfall_id, t.custom_resolver with
  | None, _ | _, Some _ -> return []
  | Some raw_id, None ->
    (match sanitize_scryfall_id raw_id with
     | None -> return []
     | Some sid ->
       (match%bind try_read_rulings_cache t sid with
        | Some rulings -> return rulings
        | None ->
          Throttle.enqueue t.rulings_sequencer (fun () ->
            match Hashtbl.find t.rulings_mem_cache sid with
            | Some rulings -> return rulings
            | None ->
              let now = Time_ns.now () in
              let elapsed = Time_ns.diff now !(t.last_rulings_request_at) in
              let min_gap = Time_ns.Span.of_ms 150.0 in
              let%bind () =
                if Time_ns.Span.(elapsed < min_gap)
                then Clock_ns.after (Time_ns.Span.( - ) min_gap elapsed)
                else return ()
              in
              t.last_rulings_request_at := Time_ns.now ();
              let headers =
                Cohttp.Header.of_list
                  [ "User-Agent", "quadrille-table/0.1"
                  ; "Accept", "application/json"
                  ]
              in
              let uri =
                Uri.of_string (sprintf "https://api.scryfall.com/cards/%s/rulings" sid)
              in
              let%bind result =
                Clock_ns.with_timeout
                  (Time_ns.Span.of_sec 2.5)
                  (Monitor.try_with (fun () ->
                     let%bind resp, resp_body = Cohttp_async.Client.get ~headers uri in
                     let status =
                       Cohttp.Response.status resp |> Cohttp.Code.code_of_status
                     in
                     let%map text = Cohttp_async.Body.to_string resp_body in
                     status, text))
              in
              (match result with
               | `Timeout | `Result (Error _) -> return []
               | `Result (Ok (status, text)) when status >= 200 && status < 300 ->
                 (match parse_rulings_json text with
                  | None -> return []
                  | Some rulings ->
                    let%map () = write_rulings_cache t sid rulings in
                    rulings)
               | `Result (Ok _) -> return []))))
;;

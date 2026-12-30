open! Core
module Bracket = Quadrille_core.Bracket
module Catalog = Quadrille_core.Catalog
module Decklist = Quadrille_core.Decklist
module Match_runner = Quadrille_pod.Match_runner

let rng_mutex = Stdlib.Mutex.create ()
let rng_state = Stdlib.Random.State.make_self_init ()

let next_random_int bound =
  Stdlib.Mutex.protect rng_mutex (fun () -> Stdlib.Random.State.int rng_state bound)
;;

let default_store_dir () =
  let home = Sys.getenv "HOME" |> Option.value ~default:"." in
  Filename.concat home ".local/share/quadrille-table/refine"
;;

let validate_session_id id =
  let s = String.strip id in
  if String.is_empty s
  then Error "Session ID cannot be empty"
  else if String.length s > 80
  then Error "Session ID exceeds 80 characters"
  else if String.for_all s ~f:(fun ch ->
            Char.is_alphanum ch || Char.equal ch '-' || Char.equal ch '_')
  then Ok s
  else Error (sprintf "Invalid session ID %S (allowed: A-Z, a-z, 0-9, -, _)" id)
;;

(* User input can be trimmed on creation. An existing record must already
   identify its canonical file before it can be persisted or listed. *)
let validate_stored_id id =
  let open Result.Let_syntax in
  let%bind clean = validate_session_id id in
  if String.equal id clean then Ok id else Error "Session ID has surrounding whitespace"
;;

let ensure_dir dir =
  try
    Core_unix.mkdir_p dir;
    Ok ()
  with
  | exn -> Error (sprintf "Failed to create store directory %s: %s" dir (Exn.to_string exn))
;;

let session_path ~store_dir ~id = Filename.concat store_dir (id ^ ".json")

let now_iso () =
  Time_ns.now () |> Time_ns.to_string_iso8601_basic ~zone:Time_float.Zone.utc
;;

let slugify name =
  let buf = Buffer.create (String.length name) in
  let last_dash = ref true in
  String.iter name ~f:(fun ch ->
    if Char.is_alphanum ch
    then (
      Buffer.add_char buf (Char.lowercase ch);
      last_dash := false)
    else if not !last_dash
    then (
      Buffer.add_char buf '-';
      last_dash := true));
  let s = Buffer.contents buf |> String.rstrip ~drop:(Char.equal '-') in
  if String.is_empty s then "deck" else String.prefix s 28
;;

let generate_unique_session_id ~store_dir ~deck_name =
  let slug = slugify deck_name in
  let rec try_gen attempts =
    let hi = next_random_int 0x10000 in
    let lo = next_random_int 0x10000 in
    let candidate = sprintf "%s-%04x%04x" slug hi lo in
    if (not (Stdlib.Sys.file_exists (session_path ~store_dir ~id:candidate)))
       || attempts <= 0
    then candidate
    else try_gen (attempts - 1)
  in
  try_gen 16
;;

let current_decklist (session : Types.Session.t) : (Decklist.t, string) Result.t =
  let rev = Types.Session.current_revision session in
  match Decklist.of_string ~name:rev.deck_name rev.deck_text with
  | Error err -> Error (Error.to_string_hum err)
  | Ok dl ->
    Ok
      (Deck_patch.attach_metadata
         ?primer:session.primer
         ~card_metadata:session.card_metadata
         dl)
;;

let save ~store_dir (session : Types.Session.t) =
  let open Result.Let_syntax in
  let%bind id = validate_stored_id session.id in
  let%bind () = ensure_dir store_dir in
  let path = session_path ~store_dir ~id in
  let tmp =
    sprintf
      "%s.tmp.%d.%08x"
      path
      (Core_unix.getpid () |> Pid.to_int)
      (next_random_int 0x3fffffff)
  in
  try
    let json = Types.Session.yojson_of_t session in
    Out_channel.with_file tmp ~f:(fun oc -> Yojson.Safe.to_channel ~suf:"\n" oc json);
    Core_unix.rename ~src:tmp ~dst:path;
    Ok ()
  with
  | exn ->
    (try Core_unix.unlink tmp with _ -> ());
    Error (sprintf "Failed to save session %s: %s" id (Exn.to_string exn))
;;

let load ~store_dir ~id =
  let open Result.Let_syntax in
  let%bind clean_id = validate_session_id id in
  let path = session_path ~store_dir ~id:clean_id in
  if not (Stdlib.Sys.file_exists path)
  then Error (sprintf "Session %S not found in %s" clean_id store_dir)
  else (
    try
      let json = Yojson.Safe.from_file path in
      let session = Types.Session.t_of_yojson json in
      if not (String.equal session.id clean_id)
      then Error (sprintf "Corrupted session %S: ID does not match filename" clean_id)
      else if List.is_empty session.revisions
      then Error (sprintf "Corrupted session %S: revisions list is empty" clean_id)
      else Ok session
    with
    | exn -> Error (sprintf "Failed to load session %S: %s" clean_id (Exn.to_string exn)))
;;

let delete ~store_dir ~id =
  let open Result.Let_syntax in
  (* A file may have been replaced since the list was read. Apply the same
     identity check as edits before removing it. *)
  let%bind session = load ~store_dir ~id in
  try
    Core_unix.unlink (session_path ~store_dir ~id:session.id);
    Ok ()
  with
  | exn -> Error (sprintf "Failed to delete session %S: %s" id (Exn.to_string exn))
;;

(* Yojson accepts NaN and infinities. A single such value in the first
   history would make the whole index unreadable by Response.json(). *)
let rec finite_numbers (json : Yojson.Safe.t) =
  match json with
  | `Float x -> Float.is_finite x
  (* A numeric field such as a bracket score decodes integer literals as
     floats, which can overflow even when the source contains only digits. *)
  | `Intlit s -> Option.exists (Stdlib.float_of_string_opt s) ~f:Float.is_finite
  | `Assoc fields -> List.for_all fields ~f:(fun (_, v) -> finite_numbers v)
  | `List items | `Tuple items -> List.for_all items ~f:finite_numbers
  | `Variant (_, Some v) -> finite_numbers v
  | `Null | `Bool _ | `Int _ | `String _ | `Variant (_, None) -> true
;;

let addressable ~file ~id =
  Result.is_ok (validate_stored_id id) && String.equal file (id ^ ".json")
;;

let map_sessions ~store_dir ~which ~f =
  let files = try Sys_unix.ls_dir store_dir with _ -> [] in
  List.filter_map files ~f:(fun file ->
    if not (String.is_suffix file ~suffix:".json")
    then None
    else (
      let session =
        try
          let path = Filename.concat store_dir file in
          let json = Yojson.Safe.from_file path in
          let s = Types.Session.t_of_yojson json in
          if List.is_empty s.revisions
          then None
          else (
            match which with
            | `All -> Some s
            | `Workbench -> Option.some_if (addressable ~file ~id:s.id && finite_numbers json) s)
        with
        | _ -> None
      in
      Option.map session ~f))
;;

let list ~store_dir =
  map_sessions ~store_dir ~which:`All ~f:Fn.id
  |> List.sort ~compare:(fun a b -> String.compare a.id b.id)
;;

let list_summaries ~store_dir ~summarize =
  (* Only the canonical file can supply a row for an ID. Retain the first
     detail in ID order without racing a second read. *)
  let first : Types.Session.t option ref = ref None in
  let rows =
    map_sessions ~store_dir ~which:`Workbench ~f:(fun s ->
      (match !first with
       | Some current when String.compare current.id s.id <= 0 -> ()
       | Some _ | None -> first := Some s);
      s.id, summarize s)
    |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
    |> List.map ~f:snd
  in
  rows, !first
;;

let create_session
      ~store_dir
      ?id
      ~(decklist : Decklist.t)
      ~target_bracket
      ?(locked_cards = [])
      ?benchmark_pod_path
      ?(engine = Match_runner.Engine_kind.Cr_engine)
      ()
  =
  let open Result.Let_syntax in
  let%bind clean_id =
    match id with
    | Some explicit ->
      let%bind valid = validate_session_id explicit in
      if Stdlib.Sys.file_exists (session_path ~store_dir ~id:valid)
      then Error (sprintf "Session %S already exists in %s" valid store_dir)
      else Ok valid
    | None -> Ok (generate_unique_session_id ~store_dir ~deck_name:decklist.name)
  in
  let initial_rev : Types.Revision.t =
    { version = 0
    ; created_at_iso = now_iso ()
    ; deck_name = decklist.name
    ; deck_text = Deck_patch.render_decklist decklist
    ; applied_swaps = []
    ; note = "Initial deck import"
    ; stage_0 = None
    ; stage_1 = None
    ; stage_2 = None
    ; stage_3 = None
    ; llm_critique = None
    ; proposals = []
    }
  in
  let session : Types.Session.t =
    { id = clean_id
    ; deck_name = decklist.name
    ; target_bracket
    ; locked_cards =
        List.map locked_cards ~f:String.strip
        |> List.filter ~f:(fun s -> not (String.is_empty s))
        |> List.dedup_and_sort ~compare:String.Caseless.compare
    ; benchmark_pod_path
    ; engine
    ; primer = decklist.primer
    ; card_metadata = Deck_patch.extract_metadata decklist
    ; current_version = 0
    ; revisions = [ initial_rev ]
    }
  in
  let%map () = save ~store_dir session in
  session
;;

let update_current_revision ~store_dir (session : Types.Session.t) ~f =
  let revisions =
    List.map session.revisions ~f:(fun rev ->
      if rev.version = session.current_version then f rev else rev)
  in
  let updated = { session with revisions } in
  match save ~store_dir updated with
  | Ok () -> Ok updated
  | Error e -> Error e
;;

let update_config
      ~store_dir
      ?target_bracket
      ?locked_cards
      ?benchmark_pod_path
      ?engine
      (session : Types.Session.t)
  =
  let updated =
    { session with
      target_bracket = Option.value target_bracket ~default:session.target_bracket
    ; locked_cards =
        Option.value_map
          locked_cards
          ~default:session.locked_cards
          ~f:(fun xs ->
            List.map xs ~f:String.strip
            |> List.filter ~f:(fun s -> not (String.is_empty s))
            |> List.dedup_and_sort ~compare:String.Caseless.compare)
    ; benchmark_pod_path =
        Option.value benchmark_pod_path ~default:session.benchmark_pod_path
    ; engine = Option.value engine ~default:session.engine
    }
  in
  match save ~store_dir updated with
  | Ok () -> Ok updated
  | Error e -> Error e
;;

let apply_proposals
      ~store_dir
      ?catalog
      ?(proposal_ids = [])
      ?(apply_all = false)
      ?(note = "")
      (session : Types.Session.t)
  =
  let open Result.Let_syntax in
  let rev = Types.Session.current_revision session in
  let%bind selected =
    if apply_all && not (List.is_empty proposal_ids)
    then Error "Specify either --all or explicit --proposal IDs, not both"
    else if apply_all
    then
      if List.is_empty rev.proposals
      then Error "No pending proposals to apply"
      else Ok rev.proposals
    else if List.is_empty proposal_ids
    then Error "No proposal IDs specified (pass --proposal ID or --all)"
    else (
      let by_id =
        List.fold rev.proposals ~init:String.Map.empty ~f:(fun acc p ->
          Map.set acc ~key:p.id ~data:p)
      in
      let unknown = List.filter proposal_ids ~f:(fun id -> not (Map.mem by_id id)) in
      if not (List.is_empty unknown)
      then
        Error
          (sprintf
             "Unknown proposal ID(s): %s"
             (String.concat unknown ~sep:", "))
      else (
        let id_set = String.Set.of_list proposal_ids in
        Ok (List.filter rev.proposals ~f:(fun p -> Set.mem id_set p.id))))
  in
  let%bind dl = current_decklist session in
  let swaps = List.map selected ~f:(fun p -> p.cut, p.add) in
  let%bind patched =
    Deck_patch.apply_swaps ~locked_cards:session.locked_cards dl swaps
  in
  let patched =
    Deck_patch.attach_metadata
      ?primer:session.primer
      ~card_metadata:session.card_metadata
      patched
  in
  let%bind () =
    let cat = Option.value catalog ~default:(Catalog.empty ()) in
    Deck_patch.validate_combined_deck
      ~catalog:cat
      ~target_bracket:session.target_bracket
      ~before:dl
      ~after:patched
  in
  let approved_swaps = List.map selected ~f:(fun p -> { p with approved = true }) in
  let selected_ids = List.map selected ~f:(fun p -> p.id) |> String.Set.of_list in
  let updated_prev_rev =
    { rev with
      proposals =
        List.map rev.proposals ~f:(fun p ->
          if Set.mem selected_ids p.id then { p with approved = true } else p)
    }
  in
  let max_version =
    List.fold session.revisions ~init:rev.version ~f:(fun acc r -> Int.max acc r.version)
  in
  let next_version = max_version + 1 in
  let summary_note =
    if String.is_empty (String.strip note)
    then
      sprintf
        "Applied %d swap(s): %s"
        (List.length approved_swaps)
        (List.map approved_swaps ~f:(fun p -> sprintf "-%s/+%s" p.cut p.add)
         |> String.concat ~sep:", ")
    else String.strip note
  in
  let next_rev : Types.Revision.t =
    { version = next_version
    ; created_at_iso = now_iso ()
    ; deck_name = patched.name
    ; deck_text = Deck_patch.render_decklist patched
    ; applied_swaps = approved_swaps
    ; note = summary_note
    ; stage_0 = None
    ; stage_1 = None
    ; stage_2 = None
    ; stage_3 = None
    ; llm_critique = None
    ; proposals = []
    }
  in
  let revisions =
    List.map session.revisions ~f:(fun r ->
      if r.version = rev.version then updated_prev_rev else r)
    @ [ next_rev ]
  in
  let updated = { session with current_version = next_version; revisions } in
  let%map () = save ~store_dir updated in
  updated
;;

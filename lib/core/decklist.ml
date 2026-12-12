open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives

module Entry = struct
  type t =
    { name : string
    ; quantity : int
    ; is_commander : bool
    ; inline_spec : string option
    ; metadata : Card_metadata.t option
    ; line_number : int option
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]

  let make
        ~name
        ?(quantity = 1)
        ?(is_commander = false)
        ?inline_spec
        ?metadata
        ?line_number
        ()
    =
    { name; quantity; is_commander; inline_spec; metadata; line_number }
  ;;
end

type t =
  { name : string
  ; commanders : Entry.t list
  ; mainboard : Entry.t list
  ; sideboard : Entry.t list
  ; primer : string option
  ; warnings : string list
  }
[@@deriving sexp, bin_io, compare, equal, yojson]

let commander t = List.hd t.commanders

let mainboard_count t =
  List.sum (module Int) t.mainboard ~f:(fun (e : Entry.t) -> e.quantity)
;;

let total_cards t =
  List.sum (module Int) t.commanders ~f:(fun (e : Entry.t) -> e.quantity)
  + mainboard_count t
;;

let expanded_names t =
  let expand entries =
    List.concat_map entries ~f:(fun (e : Entry.t) ->
      List.init e.quantity ~f:(fun _ -> e.name))
  in
  expand t.commanders @ expand t.mainboard
;;

let unique_names t =
  let seen = String.Caseless.Hash_set.create () in
  let out = Queue.create () in
  List.iter (t.commanders @ t.mainboard) ~f:(fun (e : Entry.t) ->
    let key = String.strip e.name in
    if not (Hash_set.mem seen key)
    then (
      Hash_set.add seen key;
      Queue.enqueue out key));
  Queue.to_list out
;;

(* === Plain-text parser helpers (Moxfield / Archidekt / MTGO / inline spec) === *)

let normalize_apostrophes s =
  String.substr_replace_all s ~pattern:"\xe2\x80\x99" ~with_:"'"
  |> String.substr_replace_all ~pattern:"\xe2\x80\x98" ~with_:"'"
;;

(* Split on the first '#' that appears outside caret-delimited tag blocks (^...^). *)
let strip_inline_spec line =
  let len = String.length line in
  let in_caret = ref false in
  let split_pos = ref None in
  let i = ref 0 in
  while !i < len && Option.is_none !split_pos do
    let ch = line.[!i] in
    if Char.equal ch '^'
    then in_caret := not !in_caret
    else if Char.equal ch '#' && not !in_caret
    then split_pos := Some !i;
    Int.incr i
  done;
  match !split_pos with
  | None -> String.strip line, None
  | Some idx ->
    let left = String.strip (String.prefix line idx) in
    let right = String.strip (String.drop_prefix line (idx + 1)) in
    left, Option.some_if (not (String.is_empty right)) right
;;

let strip_substr_caseless s ~pattern =
  let upper = String.uppercase s in
  let pat_upper = String.uppercase pattern in
  let rec loop cur cur_upper =
    match String.substr_index cur_upper ~pattern:pat_upper with
    | None -> String.strip cur
    | Some idx ->
      let before = String.prefix cur idx in
      let after = String.drop_prefix cur (idx + String.length pattern) in
      let next = String.strip (before ^ " " ^ after) in
      loop next (String.uppercase next)
  in
  loop s upper
;;

type bracket_tag_info =
  { is_commander_tag : bool
  ; is_sideboard_tag : bool
  ; cleaned : string
  }

(* Extract and strip all [...] bracket tag groups (handling comma-separated lists
   and {modifier} suffixes like [Commander{top}] or [Maybeboard{noDeck}{noPrice},Interaction]). *)
let parse_and_strip_bracket_tags s =
  let len = String.length s in
  let buf = Buffer.create len in
  let is_commander_tag = ref false in
  let is_sideboard_tag = ref false in
  let parse_tag_group group =
    String.split group ~on:','
    |> List.iter ~f:(fun raw_item ->
      let item = String.strip raw_item |> String.lowercase in
      let base, mods_str =
        match String.lsplit2 item ~on:'{' with
        | None -> item, ""
        | Some (b, rest) -> String.strip b, "{" ^ rest
      in
      if String.equal base "commander" then is_commander_tag := true;
      if
        List.mem
          [ "sideboard"; "maybeboard"; "considering" ]
          base
          ~equal:String.equal
        || String.is_substring mods_str ~substring:"{nodeck}"
      then is_sideboard_tag := true)
  in
  let rec loop i =
    if i >= len
    then ()
    else if Char.equal s.[i] '['
    then (
      match String.index_from s (i + 1) ']' with
      | Some j ->
        parse_tag_group (String.sub s ~pos:(i + 1) ~len:(j - i - 1));
        loop (j + 1)
      | None ->
        Buffer.add_char buf s.[i];
        loop (i + 1))
    else (
      Buffer.add_char buf s.[i];
      loop (i + 1))
  in
  loop 0;
  { is_commander_tag = !is_commander_tag
  ; is_sideboard_tag = !is_sideboard_tag
  ; cleaned = String.strip (Buffer.contents buf)
  }
;;

let has_cmdr_star_marker s =
  String.is_substring (String.uppercase s) ~substring:"*CMDR*"
;;

let strip_caret_tags s =
  let buf = Buffer.create (String.length s) in
  let in_caret = ref false in
  String.iter s ~f:(fun ch ->
    if Char.equal ch '^'
    then in_caret := not !in_caret
    else if not !in_caret
    then Buffer.add_char buf ch);
  String.strip (Buffer.contents buf)
;;

(* Strip foil markers, ^tags^, and trailing "(SET) COLLECTOR" or "(SET)" suffixes. *)
let strip_set_and_collector_suffix s =
  let s =
    s
    |> strip_substr_caseless ~pattern:"*F*"
    |> strip_substr_caseless ~pattern:"*E*"
    |> strip_substr_caseless ~pattern:"*A*"
    |> strip_caret_tags
  in
  let tokens =
    String.split s ~on:' '
    |> List.map ~f:String.strip
    |> List.filter ~f:(Fn.non String.is_empty)
    |> Array.of_list
  in
  let n = Array.length tokens in
  let is_set_code tok =
    let len = String.length tok in
    len >= 4
    && len <= 8
    && Char.equal tok.[0] '('
    && Char.equal tok.[len - 1] ')'
    && String.for_all
         (String.sub tok ~pos:1 ~len:(len - 2))
         ~f:(fun c -> Char.is_alphanum c || Char.equal c '-')
  in
  let is_collector_num tok =
    not (String.is_empty tok)
    && String.exists tok ~f:Char.is_digit
    && String.for_all tok ~f:(fun c ->
      Char.is_alphanum c
      || Char.equal c '-'
      || Char.equal c '/'
      || Char.equal c '*'
      || Char.to_int c >= 128)
  in
  let drop_count =
    if n >= 3 && is_set_code tokens.(n - 2) && is_collector_num tokens.(n - 1)
    then 2
    else if n >= 2 && is_set_code tokens.(n - 1)
    then 1
    else 0
  in
  let stripped =
    if drop_count = 0
    then s
    else
      Array.sub tokens ~pos:0 ~len:(n - drop_count)
      |> Array.to_list
      |> String.concat ~sep:" "
  in
  normalize_apostrophes stripped
;;

let parse_qty_and_name line =
  let s = String.strip line in
  let len = String.length s in
  if len = 0
  then Or_error.error_string "Empty line"
  else (
    let i = ref 0 in
    while !i < len && Char.is_digit s.[!i] do
      Int.incr i
    done;
    if !i = 0
    then Ok (1, strip_set_and_collector_suffix s)
    else (
      let qty_str = String.prefix s !i in
      let j =
        if !i < len && Char.equal (Char.lowercase s.[!i]) 'x' then !i + 1 else !i
      in
      if j >= len || not (Char.is_whitespace s.[j])
      then Ok (1, strip_set_and_collector_suffix s)
      else (
        let rest = String.strip (String.drop_prefix s j) |> strip_set_and_collector_suffix in
        match Int.of_string_opt qty_str with
        | Some qty when qty > 0 && not (String.is_empty rest) -> Ok (qty, rest)
        | _ -> Or_error.error_s [%message "Invalid card quantity line" (line : string)])))
;;

type section =
  | Mainboard
  | Commander
  | Sideboard_plain
  | Sideboard_comment

let is_plain_mainboard_header lower =
  List.mem
    [ "deck:"; "[deck]"; "mainboard:"; "[mainboard]"; "99:"; "maindeck:" ]
    lower
    ~equal:String.equal
;;

let is_counted_category_comment s =
  let s = String.strip s in
  match String.rindex s '(' with
  | None -> false
  | Some idx when idx > 0 ->
    let prefix = String.strip (String.prefix s idx) in
    (not (String.is_empty prefix))
    && String.is_suffix s ~suffix:")"
    &&
    let inside = String.sub s ~pos:(idx + 1) ~len:(String.length s - idx - 2) in
    not (String.is_empty inside) && String.for_all inside ~f:Char.is_digit
  | Some _ -> false
;;

(* A comment line matches a section keyword ONLY as:
   - bare word ("sideboard")
   - keyword followed by empty colon ("sideboard:")
   - counted form ("sideboard (2)")
   Free text after a colon ("sideboard: none yet", "maybeboard: Negate") is
   treated as an ordinary comment, never as a section header. *)
let matches_comment_section_keyword ~keyword s =
  String.equal s keyword
  || String.equal s (keyword ^ ":")
  || (String.is_prefix s ~prefix:(keyword ^ " (")
      && String.is_suffix s ~suffix:")"
      &&
      let prefix_len = String.length keyword + 2 in
      let inside_len = String.length s - prefix_len - 1 in
      inside_len > 0
      && String.for_all (String.sub s ~pos:prefix_len ~len:inside_len) ~f:Char.is_digit)
;;

let classify_comment_section line =
  let stripped =
    if String.is_prefix line ~prefix:"//"
    then Some (String.strip (String.drop_prefix line 2) |> String.lowercase)
    else if String.is_prefix line ~prefix:"#"
    then Some (String.strip (String.drop_prefix line 1) |> String.lowercase)
    else None
  in
  match stripped with
  | None -> None
  | Some s ->
    if
      matches_comment_section_keyword ~keyword:"commander" s
      || matches_comment_section_keyword ~keyword:"commanders" s
    then Some Commander
    else if
      matches_comment_section_keyword ~keyword:"sideboard" s
      || matches_comment_section_keyword ~keyword:"maybeboard" s
      || matches_comment_section_keyword ~keyword:"considering" s
    then Some Sideboard_comment
    else if
      matches_comment_section_keyword ~keyword:"deck" s
      || matches_comment_section_keyword ~keyword:"mainboard" s
      || matches_comment_section_keyword ~keyword:"maindeck" s
    then Some Mainboard
    else None
;;

let is_explicit_mainboard_header raw_line =
  let line = String.strip raw_line in
  is_plain_mainboard_header (String.lowercase line)
  ||
  match classify_comment_section line with
  | Some Mainboard -> true
  | _ -> false
;;

(* Classify a standalone bracket-only line such as "[Lands]", "[Sideboard]",
   "[Commander]", "[Deck]", "[Mainboard]", or "[Maybeboard{noDeck}]". *)
let classify_bracket_only_header line : [ `Not_bracket_only | `Switch of section | `Ignore ] =
  if not (String.is_prefix line ~prefix:"[" && String.is_suffix line ~suffix:"]")
  then `Not_bracket_only
  else (
    let tag_info = parse_and_strip_bracket_tags line in
    if not (String.is_empty tag_info.cleaned)
    then `Not_bracket_only
    else if tag_info.is_commander_tag
    then `Switch Commander
    else if tag_info.is_sideboard_tag
    then `Switch Sideboard_plain
    else (
      let inner =
        String.sub line ~pos:1 ~len:(String.length line - 2)
        |> String.strip
        |> String.lowercase
      in
      let base =
        match String.lsplit2 inner ~on:'{' with
        | None -> inner
        | Some (b, _) -> String.strip b
      in
      if List.mem [ "deck"; "mainboard"; "maindeck" ] base ~equal:String.equal
      then `Switch Mainboard
      else `Ignore))
;;

let of_string ?(name = "Unnamed Deck") content =
  let open Or_error.Let_syntax in
  let lines = String.split_lines content in
  let section = ref Mainboard in
  let commanders = Queue.create () in
  let mainboard = Queue.create () in
  let sideboard = Queue.create () in
  let warnings = Queue.create () in
  let rec process line_no = function
    | [] -> Ok ()
    | raw_line :: rest ->
      let line = String.strip raw_line in
      if String.is_empty line
      then process (line_no + 1) rest
      else (
        match classify_comment_section line with
        | Some next_sec ->
          section := next_sec;
          process (line_no + 1) rest
        | None ->
          if String.is_prefix line ~prefix:"//" || String.is_prefix line ~prefix:"#"
          then (
            let comment_body =
              if String.is_prefix line ~prefix:"//"
              then String.strip (String.drop_prefix line 2)
              else String.strip (String.drop_prefix line 1)
            in
            (match !section with
             | Commander when not (Queue.is_empty commanders) -> section := Mainboard
             | Sideboard_comment when is_counted_category_comment comment_body ->
               (* Comment-style sideboard/considering headers end on a counted
                  category comment like "// Lands (98)", not on free-text notes. *)
               section := Mainboard
             | Sideboard_plain ->
               (* Plain Sideboard:/Maybeboard: headers are only ended by another
                  plain section header (e.g. Deck:, Commander:). *)
               ()
             | _ -> ());
            process (line_no + 1) rest)
          else (
            let lower = String.lowercase line in
            if
              List.mem
                [ "commander:"; "[commander]"; "commander"; "commanders:" ]
                lower
                ~equal:String.equal
            then (
              section := Commander;
              process (line_no + 1) rest)
            else if is_plain_mainboard_header lower
            then (
              section := Mainboard;
              process (line_no + 1) rest)
            else if
              List.mem
                [ "sideboard:"
                ; "[sideboard]"
                ; "sideboard"
                ; "maybeboard:"
                ; "[maybeboard]"
                ; "maybeboard"
                ; "considering:"
                ; "[considering]"
                ]
                lower
                ~equal:String.equal
            then (
              section := Sideboard_plain;
              process (line_no + 1) rest)
            else (
              match classify_bracket_only_header line with
              | `Switch next_sec ->
                section := next_sec;
                process (line_no + 1) rest
              | `Ignore -> process (line_no + 1) rest
              | `Not_bracket_only ->
                if String.is_prefix lower ~prefix:"commander:"
                then (
                  let rest_of_line = String.strip (String.drop_prefix line 10) in
                  let card_part, inline_spec = strip_inline_spec rest_of_line in
                  let tag_info = parse_and_strip_bracket_tags card_part in
                  let card_name =
                    strip_substr_caseless tag_info.cleaned ~pattern:"*CMDR*"
                  in
                  let%bind _qty, cname =
                    parse_qty_and_name card_name
                    |> Or_error.tag_s ~tag:[%message "at line" (line_no : int)]
                  in
                  Queue.enqueue
                    commanders
                    (Entry.make
                       ~name:cname
                       ~quantity:1
                       ~is_commander:true
                       ?inline_spec
                       ~line_number:line_no
                       ());
                  process (line_no + 1) rest)
                else (
                  let card_part, inline_spec = strip_inline_spec line in
                  let tag_info = parse_and_strip_bracket_tags card_part in
                  let is_cmdr =
                    Poly.equal !section Commander
                    || has_cmdr_star_marker card_part
                    || tag_info.is_commander_tag
                  in
                  let is_sb =
                    (not is_cmdr)
                    && (tag_info.is_sideboard_tag
                        || Poly.equal !section Sideboard_plain
                        || Poly.equal !section Sideboard_comment)
                  in
                  let cleaned =
                    strip_substr_caseless tag_info.cleaned ~pattern:"*CMDR*"
                  in
                  let%bind qty, cname =
                    parse_qty_and_name cleaned
                    |> Or_error.tag_s ~tag:[%message "at line" (line_no : int)]
                  in
                  let entry =
                    Entry.make
                      ~name:cname
                      ~quantity:(if is_cmdr then 1 else qty)
                      ~is_commander:is_cmdr
                      ?inline_spec
                      ~line_number:line_no
                      ()
                  in
                  if is_cmdr
                  then (
                    Queue.enqueue commanders entry;
                    (* Only remain in the Commander section for multi-commander / partner
                       headers when an explicit mainboard header appears later in the file. *)
                    if
                      Poly.equal !section Commander
                      && not (List.exists rest ~f:is_explicit_mainboard_header)
                    then section := Mainboard)
                  else if is_sb
                  then Queue.enqueue sideboard entry
                  else Queue.enqueue mainboard entry;
                  process (line_no + 1) rest))))
  in
  let%bind () = process 1 lines in
  let commanders_list = Queue.to_list commanders in
  if List.is_empty commanders_list
  then
    Or_error.error_string
      "No commander found in decklist (use a 'Commander:' header, 'Commander: Name', or '*CMDR*' marker)"
  else
    Ok
      { name
      ; commanders = commanders_list
      ; mainboard = Queue.to_list mainboard
      ; sideboard = Queue.to_list sideboard
      ; primer = None
      ; warnings = Queue.to_list warnings
      }
;;

let of_file path =
  Or_error.try_with_join (fun () ->
    let content = In_channel.read_all path in
    let base_no_ext, _ext = Filename.basename path |> Filename.split_extension in
    let deck_name =
      if String.Caseless.equal base_no_ext "decklist"
      then (
        let parent = Filename.dirname path |> Filename.basename in
        if String.is_empty parent || String.equal parent "." then base_no_ext else parent)
      else base_no_ext
    in
    of_string ~name:deck_name content)
  |> Or_error.tag_s ~tag:[%message "reading decklist file" (path : string)]
;;

module Pod_seat = struct
  type decklist = t [@@deriving sexp, bin_io, compare, equal, yojson]

  type t =
    { seat_index : int
    ; seat_name : string
    ; deck : decklist
    ; primer : string
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]
end

module Pod = struct
  type t = Pod_seat.t list [@@deriving sexp, bin_io, compare, equal, yojson]

  let parse_seat_index seat_name fallback_idx =
    let s = String.strip seat_name in
    match String.lsplit2 s ~on:'_' with
    | Some (_, n_s) -> Option.value (Int.of_string_opt n_s) ~default:fallback_idx
    | None -> Option.value (Int.of_string_opt s) ~default:fallback_idx
  ;;

  let compress_entries (metas : Card_metadata.t list) : Entry.t list =
    (* Preserve exact deck order while grouping identical consecutive or repeated cards?
       Keep individual entries (quantity = 1) or group? Wait: keeping exact card order
       with quantity = 1 preserves exact mainboard order for deterministic RNG parity
       and keeps each card's metadata directly attached! *)
    List.map metas ~f:(fun meta ->
      Entry.make ~name:meta.name ~quantity:1 ~is_commander:false ~metadata:meta ())
  ;;

  let parse_pod_entry idx (entry_json : Yojson.Safe.t) : Pod_seat.t Or_error.t =
    let open Or_error.Let_syntax in
    let open Yojson.Safe.Util in
    match entry_json with
    | `List [ `String seat_name; deck_json ] ->
      let seat_index = parse_seat_index seat_name idx in
      let deck_name =
        match member "name" deck_json with
        | `String s -> s
        | _ -> sprintf "Seat %d" seat_index
      in
      let primer =
        match member "primer" deck_json with
        | `String s -> s
        | _ -> ""
      in
      let%bind cmd_meta =
        Card_metadata.of_pod_card_json (member "commander" deck_json)
        |> Or_error.tag_s ~tag:[%message "parsing commander" (seat_name : string)]
      in
      let%bind main_metas =
        match member "mainboard" deck_json with
        | `List items ->
          List.map items ~f:Card_metadata.of_pod_card_json
          |> Or_error.combine_errors
          |> Or_error.tag_s ~tag:[%message "parsing mainboard" (seat_name : string)]
        | _ ->
          Or_error.error_s
            [%message "Pod deck missing 'mainboard' array" (seat_name : string)]
      in
      let cmd_entry =
        Entry.make
          ~name:cmd_meta.name
          ~quantity:1
          ~is_commander:true
          ~metadata:cmd_meta
          ()
      in
      let deck : Pod_seat.decklist =
        { name = deck_name
        ; commanders = [ cmd_entry ]
        ; mainboard = compress_entries main_metas
        ; sideboard = []
        ; primer = Option.some_if (not (String.is_empty primer)) primer
        ; warnings = []
        }
      in
      Ok { Pod_seat.seat_index; seat_name; deck; primer }
    | other ->
      Or_error.error_s
        [%message
          "Invalid pod JSON entry (expected [seat_name, deck_object])"
            ~json:(Yojson.Safe.to_string other : string)]
  ;;

  let of_json (json : Yojson.Safe.t) : t Or_error.t =
    match json with
    | `List items ->
      List.mapi items ~f:parse_pod_entry |> Or_error.combine_errors
    | _ -> Or_error.error_string "Pod JSON root must be a JSON array of [seat, deck] pairs"
  ;;

  let of_file path =
    Or_error.try_with_join (fun () ->
      let json = Yojson.Safe.from_file path in
      of_json json)
    |> Or_error.tag_s ~tag:[%message "reading pod JSON file" (path : string)]
  ;;

  let find_by_seat pod seat_idx =
    List.find pod ~f:(fun (s : Pod_seat.t) -> Int.equal s.seat_index seat_idx)
  ;;

  let find_by_seat_name pod query =
    let q = String.strip query in
    match Int.of_string_opt q with
    | Some idx -> find_by_seat pod idx
    | None ->
      List.find pod ~f:(fun (s : Pod_seat.t) -> String.Caseless.equal s.seat_name q)
  ;;

  let seat_query_match (s : Pod_seat.t) query =
    let q = String.strip query in
    if String.is_empty q
    then `No_match
    else (
      let q_low = String.lowercase q in
      let is_exact =
        List.exists s.deck.commanders ~f:(fun (c : Entry.t) ->
          Card_metadata.names_match q c.name)
        || String.Caseless.equal q s.deck.name
      in
      if is_exact
      then `Exact
      else (
        let is_sub =
          List.exists s.deck.commanders ~f:(fun (c : Entry.t) ->
            String.is_substring (String.lowercase c.name) ~substring:q_low)
          || String.is_substring (String.lowercase s.deck.name) ~substring:q_low
        in
        if is_sub then `Substring else `No_match))
  ;;

  let format_seat_label (s : Pod_seat.t) =
    let cmdr =
      Option.value_map (List.hd s.deck.commanders) ~default:"?" ~f:(fun c -> c.name)
    in
    sprintf "%s (%s — %s)" s.seat_name cmdr s.deck.name
  ;;

  let find_all_by_commander pod query =
    let q = String.strip query in
    if String.is_empty q
    then []
    else (
      let exact =
        List.filter pod ~f:(fun s -> Poly.equal (seat_query_match s q) `Exact)
      in
      if not (List.is_empty exact)
      then exact
      else List.filter pod ~f:(fun s -> Poly.equal (seat_query_match s q) `Substring))
  ;;

  let find_by_commander pod query =
    match find_all_by_commander pod query with
    | [ single ] -> Some single
    | _ -> None
  ;;

  let select pod ?seat ?commander () =
    match seat, commander with
    | Some idx, None ->
      (match find_by_seat pod idx with
       | Some s -> Ok s
       | None ->
         let available =
           List.map pod ~f:(fun s -> sprintf "%d (%s)" s.seat_index s.deck.name)
           |> String.concat ~sep:", "
         in
         Or_error.error_s
           [%message "Seat index not found in pod" (idx : int) (available : string)])
    | None, Some query ->
      (match find_all_by_commander pod query with
       | [ single ] -> Ok single
       | [] ->
         let available = List.map pod ~f:format_seat_label |> String.concat ~sep:"; " in
         Or_error.error_s
           [%message
             "Commander not found in pod" (query : string) (available : string)]
       | many ->
         let candidates = List.map many ~f:format_seat_label |> String.concat ~sep:"; " in
         Or_error.error_s
           [%message
             "Ambiguous commander query matched multiple seats"
               (query : string)
               (candidates : string)])
    | Some idx, Some query ->
      (match find_by_seat pod idx with
       | None ->
         Or_error.error_s [%message "Seat index not found in pod" (idx : int)]
       | Some s ->
         (match seat_query_match s query with
          | `Exact | `Substring -> Ok s
          | `No_match ->
            Or_error.error_s
              [%message
                "Seat does not match requested commander"
                  (idx : int)
                  (query : string)
                  ~actual:(format_seat_label s : string)]))
    | None, None ->
      (match pod with
       | first :: _ -> Ok first
       | [] -> Or_error.error_string "Pod JSON contains no decks")
  ;;
end

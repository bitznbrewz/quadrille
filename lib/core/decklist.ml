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
    ; excluded_from_wishboard : bool [@sexp.default false] [@yojson.default false]
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]

  let make
        ~name
        ?(quantity = 1)
        ?(is_commander = false)
        ?inline_spec
        ?metadata
        ?line_number
        ?(excluded_from_wishboard = false)
        ()
    =
    { name
    ; quantity
    ; is_commander
    ; inline_spec
    ; metadata
    ; line_number
    ; excluded_from_wishboard
    }
  ;;
end

type t =
  { name : string
  ; commanders : Entry.t list
  ; mainboard : Entry.t list
  ; attractions : Entry.t list [@sexp.default []] [@yojson.default []]
  ; sideboard : Entry.t list
  ; primer : string option
  ; warnings : string list
  }
[@@deriving sexp, bin_io, compare, equal, yojson]

let supports_wishboard t =
  not (List.exists t.sideboard ~f:(fun entry -> entry.excluded_from_wishboard))
;;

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

(* === Plain-text parser: unified keyword table, line classifier, and transition table === *)

let utf8_bom = "\xef\xbb\xbf"

let strip_utf8_bom s =
  if String.is_prefix s ~prefix:utf8_bom
  then String.drop_prefix s (String.length utf8_bom)
  else s
;;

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

type section_kind =
  | Sk_commander
  | Sk_mainboard
  | Sk_attractions
  | Sk_sideboard
  | Sk_excluded

(* One shared keyword table used across plain headers, comment headers, and bracket tags. *)
let section_kind_of_keyword raw : section_kind option =
  match String.lowercase (String.strip raw) with
  | "commander" | "commanders" -> Some Sk_commander
  | "deck" | "mainboard" | "maindeck" -> Some Sk_mainboard
  | "attractions" | "attraction deck" -> Some Sk_attractions
  | "sideboard" | "wishboard" -> Some Sk_sideboard
  | "maybeboard" | "considering" | "companion" -> Some Sk_excluded
  | _ -> None
;;

type bracket_tag =
  { base : string
  ; has_nodeck_modifier : bool
  }

type bracket_parse_result =
  { tags : bracket_tag list
  ; cleaned : string
  }

(* Extract and strip all [...] bracket tag groups (handling comma-separated lists
   and {modifier} suffixes like [Commander{top}], [Mainboard,Ramp], [Mainboard] [Ramp],
   or [Maybeboard{noDeck}{noPrice},Interaction]). *)
let parse_and_strip_bracket_tags s : bracket_parse_result =
  let len = String.length s in
  let buf = Buffer.create len in
  let tags = Queue.create () in
  let parse_tag_group group =
    String.split group ~on:','
    |> List.iter ~f:(fun raw_item ->
      let item = String.strip raw_item |> String.lowercase in
      if not (String.is_empty item)
      then (
        let base, mods_str =
          match String.lsplit2 item ~on:'{' with
          | None -> item, ""
          | Some (b, rest) -> String.strip b, "{" ^ rest
        in
        Queue.enqueue
          tags
          { base
          ; has_nodeck_modifier = String.is_substring mods_str ~substring:"{nodeck}"
          }))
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
  { tags = Queue.to_list tags; cleaned = String.strip (Buffer.contents buf) }
;;

let section_kind_of_bracket_tags (tags : bracket_tag list) : section_kind option =
  let kinds =
    List.filter_map tags ~f:(fun tag ->
      match section_kind_of_keyword tag.base with
      | Some _ as sk -> sk
      | None -> if tag.has_nodeck_modifier then Some Sk_excluded else None)
  in
  if List.exists kinds ~f:(Poly.equal Sk_commander)
  then Some Sk_commander
  else if List.exists kinds ~f:(Poly.equal Sk_excluded)
  then Some Sk_excluded
  else if List.exists kinds ~f:(Poly.equal Sk_sideboard)
  then Some Sk_sideboard
  else if List.exists kinds ~f:(Poly.equal Sk_attractions)
  then Some Sk_attractions
  else if List.exists kinds ~f:(Poly.equal Sk_mainboard)
  then Some Sk_mainboard
  else None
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

(* Parse a trailing "(N)" card count (0 <= N <= 250, rejecting 4-digit years
   such as "(2025)" or prose notes with punctuation). Returns [Some (label, n)]. *)
let parse_counted_label raw : (string * int) option =
  let s = String.strip raw in
  match String.rindex s '(' with
  | None -> None
  | Some idx when idx > 0 && String.is_suffix s ~suffix:")" ->
    let label = String.strip (String.prefix s idx) in
    let inside = String.sub s ~pos:(idx + 1) ~len:(String.length s - idx - 2) in
    if
      (not (String.is_empty label))
      && (not (String.is_empty inside))
      && String.for_all inside ~f:Char.is_digit
      && not
           (String.exists label ~f:(function
             | ':' | '.' | ';' | '!' | '?' | '(' | ')' -> true
             | _ -> false))
    then (
      match Int.of_string_opt inside with
      | Some n when n >= 0 && n <= 250 -> Some (label, n)
      | _ -> None)
    else None
  | Some _ -> None
;;

let is_short_category_label label =
  let words =
    String.split label ~on:' ' |> List.filter ~f:(Fn.non String.is_empty)
  in
  let count = List.length words in
  count >= 1 && count <= 6
;;

(* Classify the trimmed body of a '//' or '#' comment line.
   A comment is a section header ONLY as:
   - bare keyword ("sideboard")
   - keyword + empty colon ("sideboard:")
   - keyword + whitespace + "(N)" ("sideboard  (2)")
   Free text after a colon ("sideboard: none yet") is always [Free_comment]. *)
type line_kind =
  | Blank
  | Plain_header of section_kind
  | Comment_header of section_kind * int option
  | Bracket_header of section_kind option
  | Counted_category_comment
  | Free_comment
  | Inline_commander of
      { card_part : string
      ; inline_spec : string option
      }
  | Card_line of
      { card_part : string
      ; inline_spec : string option
      }

let classify_comment_body body : line_kind =
  let s = String.strip body in
  if String.is_empty s
  then Free_comment
  else (
    let without_trailing_colon =
      if String.is_suffix s ~suffix:":" then String.drop_suffix s 1 else s
    in
    match section_kind_of_keyword without_trailing_colon with
    | Some sk -> Comment_header (sk, None)
    | None ->
      (match parse_counted_label s with
       | Some (label, n) ->
         (match section_kind_of_keyword label with
          | Some sk -> Comment_header (sk, Some n)
          | None ->
            if is_short_category_label label
            then Counted_category_comment
            else Free_comment)
       | None -> Free_comment))
;;

let classify_plain_header body : section_kind option =
  let s = String.strip body in
  if String.equal s "99:"
  then Some Sk_mainboard
  else (
    let without_trailing_colon =
      if String.is_suffix s ~suffix:":" then String.drop_suffix s 1 else s
    in
    section_kind_of_keyword without_trailing_colon)
;;

let classify_line raw_line : line_kind =
  let line = String.strip raw_line in
  if String.is_empty line
  then Blank
  else if String.is_prefix line ~prefix:"//"
  then classify_comment_body (String.drop_prefix line 2)
  else if String.is_prefix line ~prefix:"#"
  then classify_comment_body (String.drop_prefix line 1)
  else (
    (* Strip trailing '# ...' inline spec or comment outside '^...^' before
       classifying plain headers, bracket-only headers, or card entries. *)
    let body, inline_spec = strip_inline_spec line in
    if String.is_empty body
    then Free_comment
    else (
      match classify_plain_header body with
      | Some sk -> Plain_header sk
      | None ->
        let bracket_info = parse_and_strip_bracket_tags body in
        if
          (not (List.is_empty bracket_info.tags))
          && String.is_empty bracket_info.cleaned
        then Bracket_header (section_kind_of_bracket_tags bracket_info.tags)
        else (
          let lower = String.lowercase body in
          if String.is_prefix lower ~prefix:"commander:"
          then (
            let card_part = String.strip (String.drop_prefix body 10) in
            Inline_commander { card_part; inline_spec })
          else Card_line { card_part = body; inline_spec })))
;;

type section =
  | Attractions
  | Mainboard
  | Commander of
      { has_entries : bool
      ; saw_blank_after_entry : bool
      ; expected_count : int option
      }
  | Sideboard of
      { from_comment : bool
      ; excluded_from_wishboard : bool
      }

let section_of_kind ~from_comment ?expected_count = function
  | Sk_commander ->
    Commander { has_entries = false; saw_blank_after_entry = false; expected_count }
  | Sk_mainboard -> Mainboard
  | Sk_attractions -> Attractions
  | Sk_sideboard -> Sideboard { from_comment; excluded_from_wishboard = false }
  | Sk_excluded -> Sideboard { from_comment; excluded_from_wishboard = true }
;;

(* Single exhaustive transition function for all section state changes on
   headers, comments, and blanks. *)
let transition (sec : section) (kind : line_kind) : section =
  match sec, kind with
  (* Plain headers switch section from any state *)
  | _, Plain_header sk -> section_of_kind ~from_comment:false sk
  (* Inline "Commander: Name" records a commander and leaves section as Mainboard *)
  | _, Inline_commander _ -> Mainboard
  (* Bracket-only headers: explicit section tags switch section from any state;
     category tags like [Lands] end an already-populated Commander section and
     otherwise stay in the current section. *)
  | _, Bracket_header (Some sk) -> section_of_kind ~from_comment:false sk
  | Commander { has_entries = true; _ }, Bracket_header None -> Mainboard
  | ( (Attractions | Mainboard | Commander { has_entries = false; _ } | Sideboard _)
    , Bracket_header None ) -> sec
  (* Inside a plain Sideboard:/Maybeboard:/Considering: section, EVERY comment
     (including // Deck:, // Sideboard (2), // Counterspells (2)) is just a comment. *)
  | Sideboard { from_comment = false; _ }, (Comment_header _ | Counted_category_comment | Free_comment) ->
    sec
  (* Comment headers outside a plain sideboard switch section *)
  | _, Comment_header (sk, expected_count) ->
    section_of_kind ~from_comment:true ?expected_count sk
  (* Counted category comments ("// Lands (98)") end a comment-style sideboard or
     a populated commander section, returning to Mainboard. *)
  | Sideboard { from_comment = true; _ }, Counted_category_comment -> Mainboard
  | Commander { has_entries = true; _ }, Counted_category_comment -> Mainboard
  | ( (Attractions | Mainboard | Commander { has_entries = false; _ })
    , Counted_category_comment ) -> sec
  (* Free-text comments end a populated Commander section, never a sideboard *)
  | Commander { has_entries = true; _ }, Free_comment -> Mainboard
  | (Attractions | Mainboard | Commander { has_entries = false; _ } | Sideboard { from_comment = true; _ }), Free_comment ->
    sec
  (* Blank lines mark a boundary after entries in a Commander section *)
  | Commander ({ has_entries = true; _ } as c), Blank ->
    Commander { c with saw_blank_after_entry = true }
  | ( (Attractions | Mainboard | Commander { has_entries = false; _ } | Sideboard _)
    , Blank ) -> sec
  (* Card lines are handled separately with entry routing *)
  | _, Card_line _ -> sec
;;

let is_explicit_mainboard_header = function
  | Plain_header Sk_mainboard
  | Comment_header (Sk_mainboard, _)
  | Bracket_header (Some Sk_mainboard) -> true
  | _ -> false
;;

(* Look ahead from a Commander section after recording a card: return true iff a
   second partner commander line is clearly delimited before the mainboard begins
   (either by an explicit mainboard header later in the file, an explicit count
   like "// Commander (2)", or at most 1 more card line before a blank line,
   counted category comment, bracket/section header, or the end of the file). *)
let commander_section_continues ~expected_count ~current_cmdrs_in_section rest_kinds =
  let explicit_main_ahead = List.exists rest_kinds ~f:is_explicit_mainboard_header in
  if explicit_main_ahead
  then true
  else (
    match expected_count with
    | Some n when current_cmdrs_in_section < n -> true
    | Some _ -> false
    | None ->
      let rec scan_partner_window cards_seen = function
        | [] -> cards_seen > 0
        | ( Blank
          | Counted_category_comment
          | Plain_header _
          | Comment_header _
          | Bracket_header _ )
          :: _ -> cards_seen > 0
        | Free_comment :: _ -> false
        | Inline_commander _ :: _ -> false
        | Card_line _ :: tl ->
          if cards_seen >= 1 then false else scan_partner_window (cards_seen + 1) tl
      in
      scan_partner_window 0 rest_kinds)
;;

let of_string ?(name = "Unnamed Deck") content =
  let open Or_error.Let_syntax in
  let cleaned_content = strip_utf8_bom content in
  let classified =
    String.split_lines cleaned_content
    |> List.mapi ~f:(fun idx raw_line -> idx + 1, classify_line raw_line)
  in
  let commanders = Queue.create () in
  let mainboard = Queue.create () in
  let attractions = Queue.create () in
  let sideboard = Queue.create () in
  let warnings = Queue.create () in
  let parse_card_entry ~line_no ~card_part ~inline_spec ~force_commander ~default_section =
    let card_part, default_section =
      if String.is_prefix (String.lowercase card_part) ~prefix:"companion:"
      then
        ( String.strip (String.drop_prefix card_part 10)
        , Sideboard { from_comment = false; excluded_from_wishboard = true } )
      else card_part, default_section
    in
    let tag_info = parse_and_strip_bracket_tags card_part in
    let tag_section = section_kind_of_bracket_tags tag_info.tags in
    let is_cmdr =
      force_commander
      || has_cmdr_star_marker card_part
      || Poly.equal tag_section (Some Sk_commander)
      ||
      match default_section with
      | Commander _ -> true
      | Attractions | Mainboard | Sideboard _ -> false
    in
    let excluded_from_wishboard =
      Poly.equal tag_section (Some Sk_excluded)
      ||
      match default_section with
      | Sideboard { excluded_from_wishboard; _ } -> excluded_from_wishboard
      | Attractions | Mainboard | Commander _ -> false
    in
    let is_sb =
      (not is_cmdr)
      && (excluded_from_wishboard
          || Poly.equal tag_section (Some Sk_sideboard)
          ||
          match default_section with
          | Sideboard _ -> true
          | Attractions | Mainboard | Commander _ -> false)
    in
    let cleaned = strip_substr_caseless tag_info.cleaned ~pattern:"*CMDR*" in
    let%map qty, cname =
      parse_qty_and_name cleaned
      |> Or_error.tag_s ~tag:[%message "at line" (line_no : int)]
    in
    let entry =
      Entry.make
        ~name:cname
        ~quantity:qty
        ~is_commander:is_cmdr
        ?inline_spec
        ~line_number:line_no
        ~excluded_from_wishboard
        ()
    in
    let is_attraction =
      Poly.equal tag_section (Some Sk_attractions)
      || Poly.equal default_section Attractions
    in
    entry, is_cmdr, is_sb, is_attraction
  in
  let rec process sec cmdrs_in_sec = function
    | [] -> Ok ()
    | (line_no, kind) :: rest ->
      (match kind with
       | Inline_commander { card_part; inline_spec } ->
         let%bind entry, _, _, _ =
           parse_card_entry
             ~line_no
             ~card_part
             ~inline_spec
             ~force_commander:true
             ~default_section:Mainboard
         in
         Queue.enqueue commanders entry;
         process (transition sec kind) 0 rest
       | Card_line { card_part; inline_spec } ->
         let rest_kinds = List.map rest ~f:snd in
         let effective_sec =
           match sec with
           | Commander { has_entries = true; saw_blank_after_entry = true; _ }
             when not (List.exists rest_kinds ~f:is_explicit_mainboard_header) ->
             Mainboard
           | other -> other
         in
         let%bind entry, is_cmdr, is_sb, is_attraction =
           parse_card_entry
             ~line_no
             ~card_part
             ~inline_spec
             ~force_commander:false
             ~default_section:effective_sec
         in
         if is_cmdr
         then (
           Queue.enqueue commanders entry;
           let next_sec, next_cmdrs_in_sec =
             match effective_sec with
             | Commander c ->
               let new_cnt = cmdrs_in_sec + 1 in
               if
                 commander_section_continues
                   ~expected_count:c.expected_count
                   ~current_cmdrs_in_section:new_cnt
                   rest_kinds
               then Commander { c with has_entries = true }, new_cnt
               else Mainboard, 0
             | other -> other, 0
           in
           process next_sec next_cmdrs_in_sec rest)
         else (
           if is_sb
           then Queue.enqueue sideboard entry
           else if is_attraction
           then Queue.enqueue attractions entry
           else Queue.enqueue mainboard entry;
           process effective_sec 0 rest)
       | Blank
       | Plain_header _
       | Comment_header _
       | Bracket_header _
       | Counted_category_comment
       | Free_comment ->
         let next_sec = transition sec kind in
         let next_cmdrs_in_sec =
           match sec, next_sec with
           | Commander _, Commander _ -> cmdrs_in_sec
           | _ -> 0
         in
         process next_sec next_cmdrs_in_sec rest)
  in
  let%bind () = process Mainboard 0 classified in
  let commanders_list = Queue.to_list commanders in
  let mainboard_list = Queue.to_list mainboard in
  let sideboard_list = Queue.to_list sideboard in
  if List.is_empty commanders_list
  then
    Or_error.error_string
      "No commander found in decklist (use a 'Commander:' header, 'Commander: Name', or '*CMDR*' marker)"
  else (
    let mb_count =
      List.sum (module Int) mainboard_list ~f:(fun (e : Entry.t) -> e.quantity)
    in
    let sb_count =
      List.sum (module Int) sideboard_list ~f:(fun (e : Entry.t) -> e.quantity)
    in
    let cmdr_count = List.length commanders_list in
    if mb_count = 0
    then
      Queue.enqueue
        warnings
        "Mainboard is empty (0 cards) — check section headers in decklist";
    if sb_count > mb_count
    then
      Queue.enqueue
        warnings
        (sprintf
           "Sideboard has more cards (%d) than mainboard (%d) — check section headers in decklist"
           sb_count
           mb_count);
    if cmdr_count > 2
    then
      Queue.enqueue
        warnings
        (sprintf
           "Found %d commanders (Commander allows at most 2 with Partner/Background) — check Commander section header"
           cmdr_count);
    Ok
      { name
      ; commanders = commanders_list
      ; mainboard = mainboard_list
      ; attractions = Queue.to_list attractions
      ; sideboard = sideboard_list
      ; primer = None
      ; warnings = Queue.to_list warnings
      })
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

  let compress_entries ?(excluded_from_wishboard = false) (metas : Card_metadata.t list)
    : Entry.t list
    =
    (* Preserve exact deck order while grouping identical consecutive or repeated cards?
       Keep individual entries (quantity = 1) or group? Wait: keeping exact card order
       with quantity = 1 preserves exact mainboard order for deterministic RNG parity
       and keeps each card's metadata directly attached! *)
    List.map metas ~f:(fun meta ->
      Entry.make
        ~excluded_from_wishboard
        ~name:meta.name
        ~quantity:1
        ~is_commander:false
        ~metadata:meta
        ())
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
      let%bind partner_metas =
        match member "partner" deck_json with
        | `Null | `List [] -> Ok []
        | json ->
          let%map meta = Card_metadata.of_pod_card_json json in
          [ meta ]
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
      let collection name =
        match member name deck_json with
        | `Null -> Ok []
        | `Assoc _ as json when String.equal name "companion" ->
          let%map meta = Card_metadata.of_pod_card_json json in
          [ meta ]
        | `List cards ->
          List.map cards ~f:Card_metadata.of_pod_card_json
          |> Or_error.combine_errors
          |> Or_error.tag_s
               ~tag:
                 [%message "parsing auxiliary deck" (name : string) (seat_name : string)]
        | _ -> Or_error.errorf "Expected an array for %s in %s" name seat_name
      in
      let%bind attractions = collection "attractions" in
      let%bind sideboard = collection "sideboard" in
      let%bind wishboard = collection "wishboard" in
      let%bind excluded =
        List.map [ "maybeboard"; "considering"; "companion" ] ~f:collection
        |> Or_error.combine_errors
      in
      let cmd_entry (cmd_meta : Card_metadata.t) =
        Entry.make
          ~name:cmd_meta.name
          ~quantity:1
          ~is_commander:true
          ~metadata:cmd_meta
          ()
      in
      let deck : Pod_seat.decklist =
        { name = deck_name
        ; commanders = List.map (cmd_meta :: partner_metas) ~f:cmd_entry
        ; mainboard = compress_entries main_metas
        ; attractions = compress_entries attractions
        ; sideboard =
            compress_entries (sideboard @ wishboard)
            @ compress_entries ~excluded_from_wishboard:true (List.concat excluded)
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
      match s.deck.commanders with
      | [] -> "?"
      | commanders -> List.map commanders ~f:(fun c -> c.name) |> String.concat ~sep:" & "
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

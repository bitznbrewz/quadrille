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

let strip_inline_spec line =
  match String.lsplit2 line ~on:'#' with
  | None -> String.strip line, None
  | Some (left, right) ->
    let right = String.strip right in
    let left = String.strip left in
    (* Archidekt color tags look like ^Have,#37d67a^; ignore # inside ^...^ *)
    if String.is_substring left ~substring:"^" && not (String.is_substring right ~substring:"|")
    then String.strip line, None
    else left, Option.some_if (not (String.is_empty right)) right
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

let has_commander_marker s =
  let upper = String.uppercase s in
  String.is_substring upper ~substring:"*CMDR*"
  || String.is_substring upper ~substring:"[COMMANDER]"
;;

let strip_commander_markers s =
  s
  |> strip_substr_caseless ~pattern:"*CMDR*"
  |> strip_substr_caseless ~pattern:"[COMMANDER]"
;;

(* Strip Archidekt ^Tag^ blocks and trailing [Category] tags *)
let strip_archidekt_tags s =
  let buf = Buffer.create (String.length s) in
  let in_caret = ref false in
  String.iter s ~f:(fun ch ->
    if Char.equal ch '^'
    then in_caret := not !in_caret
    else if not !in_caret
    then Buffer.add_char buf ch);
  let rec strip_trailing_brackets cur =
    let cur = String.strip cur in
    if String.is_suffix cur ~suffix:"]"
    then (
      match String.rindex cur '[' with
      | Some idx when idx > 0 -> strip_trailing_brackets (String.prefix cur idx)
      | _ -> cur)
    else cur
  in
  strip_trailing_brackets (Buffer.contents buf)
;;

(* Strip Moxfield / Archidekt foil markers and trailing "(SET) 123" or "(SET)" suffixes *)
let strip_set_and_collector_suffix s =
  let s =
    s
    |> strip_substr_caseless ~pattern:"*F*"
    |> strip_substr_caseless ~pattern:"*E*"
    |> strip_substr_caseless ~pattern:"*A*"
    |> strip_archidekt_tags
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
    && len <= 7
    && Char.equal tok.[0] '('
    && Char.equal tok.[len - 1] ')'
    && String.for_all
         (String.sub tok ~pos:1 ~len:(len - 2))
         ~f:(fun c -> Char.is_alphanum c || Char.equal c '-')
  in
  let is_collector_num tok =
    not (String.is_empty tok)
    && Char.is_digit tok.[0]
    && String.for_all tok ~f:(fun c ->
      Char.is_alphanum c || Char.equal c '-' || Char.equal c '*' || Char.equal c '\xe2')
  in
  let drop_count =
    if n >= 3 && is_set_code tokens.(n - 2) && is_collector_num tokens.(n - 1)
    then 2
    else if n >= 2 && is_set_code tokens.(n - 1)
    then 1
    else 0
  in
  if drop_count = 0
  then s
  else
    Array.sub tokens ~pos:0 ~len:(n - drop_count)
    |> Array.to_list
    |> String.concat ~sep:" "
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
  | Sideboard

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
      String.equal s "commander"
      || String.is_prefix s ~prefix:"commander ("
      || String.is_prefix s ~prefix:"commander:"
    then Some Commander
    else if
      String.equal s "sideboard"
      || String.is_prefix s ~prefix:"sideboard ("
      || String.is_prefix s ~prefix:"sideboard:"
      || String.equal s "maybeboard"
      || String.is_prefix s ~prefix:"maybeboard ("
      || String.equal s "considering"
      || String.is_prefix s ~prefix:"considering ("
    then Some Sideboard
    else if
      String.equal s "deck"
      || String.equal s "mainboard"
      || String.is_prefix s ~prefix:"deck ("
      || String.is_prefix s ~prefix:"mainboard ("
    then Some Mainboard
    else None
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
            if Poly.equal !section Commander && not (Queue.is_empty commanders)
            then section := Mainboard;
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
            else if
              List.mem
                [ "deck:"; "[deck]"; "mainboard:"; "[mainboard]"; "99:"; "maindeck:" ]
                lower
                ~equal:String.equal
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
                ]
                lower
                ~equal:String.equal
            then (
              section := Sideboard;
              process (line_no + 1) rest)
            else if String.is_prefix lower ~prefix:"commander:"
            then (
              let rest_of_line = String.strip (String.drop_prefix line 10) in
              let card_part, inline_spec = strip_inline_spec rest_of_line in
              let card_name = strip_commander_markers card_part in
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
              let is_cmdr =
                Poly.equal !section Commander || has_commander_marker card_part
              in
              let cleaned = strip_commander_markers card_part in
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
                (* Stay in Commander section only if more lines follow before a Deck header
                   Wait: in standard MTGO/goldfish files like:
                     Commander:
                     1 Aesi
                     1 Sol Ring
                   Wait: check existing goldfish behavior! In goldfish/deck.ml line 209,
                   after a commander line in Commander section without explicit Deck:, it switched
                   to Mainboard! Wait: what if there's an explicit Deck: header vs partner?
                   If the next non-empty line is another card before Deck:, partners have 2
                   commanders only when in an explicit Commander section with a Deck: header OR
                   both marked *CMDR*. To preserve 100% compatibility with files like:
                     Commander:
                     1 Aesi
                     1 Sol Ring
                   where there is NO "Deck:" header, we only stay in Commander section if the
                   remaining lines contain an explicit mainboard header ("Deck:", "Mainboard:", etc.)
                   OR a blank line separates Commander from Mainboard! Let's check! *)
                let has_explicit_mainboard_later =
                  List.exists rest ~f:(fun l ->
                    let lo = String.lowercase (String.strip l) in
                    List.mem
                      [ "deck:"; "[deck]"; "mainboard:"; "[mainboard]"; "99:"; "maindeck:" ]
                      lo
                      ~equal:String.equal
                    || String.is_prefix lo ~prefix:"// deck"
                    || String.is_prefix lo ~prefix:"// mainboard")
                in
                if not has_explicit_mainboard_later then section := Mainboard)
              else (
                match !section with
                | Sideboard -> Queue.enqueue sideboard entry
                | Mainboard | Commander -> Queue.enqueue mainboard entry);
              process (line_no + 1) rest)))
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

  let find_by_commander pod query =
    let q = String.strip query in
    if String.is_empty q
    then None
    else (
      let q_low = String.lowercase q in
      (* Prefer exact/front-face match on commander name first, then substring *)
      let exact =
        List.find pod ~f:(fun (s : Pod_seat.t) ->
          List.exists s.deck.commanders ~f:(fun (c : Entry.t) ->
            Card_metadata.names_match q c.name))
      in
      match exact with
      | Some _ as hit -> hit
      | None ->
        List.find pod ~f:(fun (s : Pod_seat.t) ->
          List.exists s.deck.commanders ~f:(fun (c : Entry.t) ->
            String.is_substring (String.lowercase c.name) ~substring:q_low)
          || String.is_substring (String.lowercase s.deck.name) ~substring:q_low))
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
      (match find_by_commander pod query with
       | Some s -> Ok s
       | None ->
         let available =
           List.map pod ~f:(fun s ->
             let cmdr =
               Option.value_map (List.hd s.deck.commanders) ~default:"?" ~f:(fun c -> c.name)
             in
             sprintf "%s [%s]" cmdr s.seat_name)
           |> String.concat ~sep:", "
         in
         Or_error.error_s
           [%message
             "Commander not found in pod" (query : string) (available : string)])
    | Some idx, Some query ->
      (match find_by_seat pod idx with
       | None ->
         Or_error.error_s [%message "Seat index not found in pod" (idx : int)]
       | Some s ->
         let matches =
           List.exists s.deck.commanders ~f:(fun c ->
             String.is_substring
               (String.lowercase c.name)
               ~substring:(String.lowercase (String.strip query)))
         in
         if matches
         then Ok s
         else
           Or_error.error_s
             [%message
               "Seat does not match requested commander"
                 (idx : int)
                 (query : string)
                 ~actual:(s.deck.name : string)])
    | None, None ->
      (match pod with
       | first :: _ -> Ok first
       | [] -> Or_error.error_string "Pod JSON contains no decks")
  ;;
end

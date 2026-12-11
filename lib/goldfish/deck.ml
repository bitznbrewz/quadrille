(** Commander (EDH) deck representation, plain-text parser, summary, and validator. *)

open! Core

type t = {
  name : string;
  commander : Card.t;
  mainboard : Card.t list;
  warnings : string list;
}
[@@deriving sexp, compare, equal]

module Validation_issue = struct
  type t =
    | Wrong_mainboard_size of {
        expected : int;
        actual : int;
      }
    | Duplicate_nonbasic of {
        card_name : string;
        count : int;
      }
    | Off_color_identity of {
        card_name : string;
        offending : Mana.Color.t list;
      }
  [@@deriving sexp, compare, equal]

  let to_string = function
    | Wrong_mainboard_size { expected; actual } ->
        sprintf "Mainboard has %d cards (expected %d for Commander)" actual expected
    | Duplicate_nonbasic { card_name; count } ->
        sprintf "Non-basic card %S appears %d times (Commander is singleton)" card_name count
    | Off_color_identity { card_name; offending } ->
        let cols =
          List.map offending ~f:(fun c -> Char.to_string (Mana.Color.to_char c))
          |> String.concat
        in
        sprintf "Card %S has colors (%s) outside commander's color identity" card_name cols
end

let validate ?(expected_mainboard = 99) deck =
  let issues = Queue.create () in
  let actual = List.length deck.mainboard in
  if actual <> expected_mainboard then
    Queue.enqueue issues
      (Validation_issue.Wrong_mainboard_size { expected = expected_mainboard; actual });
  let counts = String.Caseless.Table.create ~size:128 () in
  let add_card (c : Card.t) =
    Hashtbl.update counts (String.strip c.name) ~f:(function
      | None -> (c, 1)
      | Some (card, n) -> (card, n + 1))
  in
  add_card deck.commander;
  List.iter deck.mainboard ~f:add_card;
  (* Sort keys for deterministic validation ordering *)
  Hashtbl.to_alist counts
  |> List.sort ~compare:(fun (a, _) (b, _) -> String.Caseless.compare a b)
  |> List.iter ~f:(fun (_, (card, count)) ->
         if count > 1 && not (Card.is_basic_land card) then
           Queue.enqueue issues
             (Validation_issue.Duplicate_nonbasic { card_name = card.name; count }));
  let cmdr_id = Card.color_identity deck.commander in
  List.iter deck.mainboard ~f:(fun card ->
      let offending =
        List.filter (Card.color_identity card) ~f:(fun col ->
            not (List.mem cmdr_id col ~equal:Mana.Color.equal))
      in
      if not (List.is_empty offending) then
        Queue.enqueue issues
          (Validation_issue.Off_color_identity { card_name = card.name; offending }));
  Queue.to_list issues

let total_cards deck = 1 + List.length deck.mainboard

let strip_inline_spec line =
  match String.lsplit2 line ~on:'#' with
  | None -> (String.strip line, None)
  | Some (left, right) ->
      let right = String.strip right in
      (String.strip left, Option.some_if (not (String.is_empty right)) right)

let has_commander_marker s =
  String.is_substring (String.uppercase s) ~substring:"*CMDR*"

let strip_commander_marker s =
  let upper = String.uppercase s in
  match String.substr_index upper ~pattern:"*CMDR*" with
  | None -> String.strip s
  | Some idx ->
      let before = String.prefix s idx in
      let after = String.drop_prefix s (idx + 6) in
      String.strip (before ^ " " ^ after)

let parse_qty_and_name line =
  let s = String.strip line in
  let len = String.length s in
  if len = 0 then Or_error.error_string "Empty line"
  else
    let i = ref 0 in
    while !i < len && Char.is_digit s.[!i] do
      Int.incr i
    done;
    if !i = 0 then Ok (1, s)
    else
      let qty_str = String.prefix s !i in
      let j =
        if !i < len && Char.equal (Char.lowercase s.[!i]) 'x' then !i + 1 else !i
      in
      if j >= len || not (Char.is_whitespace s.[j]) then Ok (1, s)
      else
        let rest = String.strip (String.drop_prefix s j) in
        match Int.of_string_opt qty_str with
        | Some qty when qty > 0 && not (String.is_empty rest) -> Ok (qty, rest)
        | _ -> Or_error.error_s [%message "Invalid card quantity line" (line : string)]

let resolve_card ~catalog ~warnings ~line_no ~name ~inline_spec =
  match inline_spec with
  | Some spec ->
      Card_db.parse_inline_spec ~name spec
      |> Or_error.tag_s ~tag:[%message "at line" (line_no : int)]
  | None -> (
      match Card_db.find ?catalog name with
      | Some card -> Ok card
      | None ->
          Queue.enqueue warnings
            (sprintf
               "Line %d: unknown card %S (using generic 3-CMC creature fallback; add '# {cost} | Type | tags' to specify)"
               line_no name);
          Ok (Card_db.fallback_card name))

let of_string ?catalog ?(name = "Unnamed Deck") content =
  let open Or_error.Let_syntax in
  let lines = String.split_lines content in
  let section = ref `Mainboard in
  let commander = ref None in
  let mainboard = Queue.create () in
  let warnings = Queue.create () in
  let is_commander_comment line =
    let stripped =
      if String.is_prefix line ~prefix:"//" then
        String.strip (String.drop_prefix line 2) |> String.lowercase
      else if String.is_prefix line ~prefix:"#" then
        String.strip (String.drop_prefix line 1) |> String.lowercase
      else ""
    in
    String.equal stripped "commander"
    || String.is_prefix stripped ~prefix:"commander ("
    || String.is_prefix stripped ~prefix:"commander:"
  in
  let rec process line_no = function
    | [] -> Ok ()
    | raw_line :: rest ->
        let line = String.strip raw_line in
        if String.is_empty line then process (line_no + 1) rest
        else if is_commander_comment line then (
          section := `Commander;
          process (line_no + 1) rest)
        else if
          String.is_prefix line ~prefix:"//" || String.is_prefix line ~prefix:"#"
        then process (line_no + 1) rest
        else
          let lower = String.lowercase line in
          if
            List.mem [ "commander:"; "[commander]"; "commander" ] lower
              ~equal:String.equal
          then (
            section := `Commander;
            process (line_no + 1) rest)
          else if
            List.mem [ "deck:"; "[deck]"; "mainboard:"; "[mainboard]"; "99:" ] lower
              ~equal:String.equal
          then (
            section := `Mainboard;
            process (line_no + 1) rest)
          else if String.is_prefix lower ~prefix:"commander:" then (
            let rest_of_line = String.strip (String.drop_prefix line 10) in
            let card_part, inline_spec = strip_inline_spec rest_of_line in
            let card_name = strip_commander_marker card_part in
            let%bind _qty, cname =
              parse_qty_and_name card_name
              |> Or_error.tag_s ~tag:[%message "at line" (line_no : int)]
            in
            let%bind card =
              resolve_card ~catalog ~warnings ~line_no ~name:cname ~inline_spec
            in
            commander := Some card;
            process (line_no + 1) rest)
          else
            let card_part, inline_spec = strip_inline_spec line in
            let is_cmdr =
              Poly.equal !section `Commander || has_commander_marker card_part
            in
            let cleaned = strip_commander_marker card_part in
            let%bind qty, cname =
              parse_qty_and_name cleaned
              |> Or_error.tag_s ~tag:[%message "at line" (line_no : int)]
            in
            let%bind card =
              resolve_card ~catalog ~warnings ~line_no ~name:cname ~inline_spec
            in
            if is_cmdr then (
              if Option.is_some !commander then
                Queue.enqueue warnings
                  (sprintf
                     "Line %d: multiple commanders listed; replacing previous commander with %S"
                     line_no card.name);
              commander := Some card;
              section := `Mainboard)
            else
              for _ = 1 to qty do
                Queue.enqueue mainboard card
              done;
            process (line_no + 1) rest
  in
  let%bind () = process 1 lines in
  match !commander with
  | None ->
      Or_error.error_string
        "No commander found in decklist (use a 'Commander:' header, 'Commander: Name', or '*CMDR*' marker)"
  | Some cmdr ->
      Ok
        {
          name;
          commander = cmdr;
          mainboard = Queue.to_list mainboard;
          warnings = Queue.to_list warnings;
        }

let of_file ?catalog path =
  Or_error.try_with_join (fun () ->
      let content = In_channel.read_all path in
      let base_no_ext, _ext = Filename.basename path |> Filename.split_extension in
      let deck_name =
        if String.Caseless.equal base_no_ext "decklist" then
          let parent = Filename.dirname path |> Filename.basename in
          if String.is_empty parent || String.equal parent "." then base_no_ext
          else parent
        else base_no_ext
      in
      of_string ?catalog ~name:deck_name content)
  |> Or_error.tag_s ~tag:[%message "reading deck file" (path : string)]

module Summary = struct
  type t = {
    total : int;
    lands : int;
    ramp : int;
    card_draw : int;
    tutors : int;
    interaction : int;
    creatures : int;
    artifacts : int;
    instants_sorceries : int;
    avg_cmc_nonland : float;
    cmc_histogram : (int * int) list;
  }
  [@@deriving sexp, compare, equal]
end

let summarize deck : Summary.t =
  let all = deck.commander :: deck.mainboard in
  let count f = List.count all ~f in
  let nonlands = List.filter all ~f:(Fn.non Card.is_land) in
  let total_cmc = List.sum (module Int) nonlands ~f:(fun c -> c.cmc) in
  let avg_cmc_nonland =
    if List.is_empty nonlands then 0.0
    else Float.of_int total_cmc /. Float.of_int (List.length nonlands)
  in
  let hist = Array.create ~len:8 0 in
  List.iter nonlands ~f:(fun c ->
      let bucket = Int.min 7 c.cmc in
      hist.(bucket) <- hist.(bucket) + 1);
  let cmc_histogram =
    Array.mapi hist ~f:(fun bucket cnt -> (bucket, cnt)) |> Array.to_list
  in
  {
    total = List.length all;
    lands = count Card.is_land;
    ramp = count Card.is_ramp;
    card_draw = count Card.is_card_draw;
    tutors = count Card.is_tutor;
    interaction = count Card.is_interaction;
    creatures = count Card.is_creature;
    artifacts = count Card.is_artifact;
    instants_sorceries = count (fun c -> Card.is_instant c || Card.is_sorcery c);
    avg_cmc_nonland;
    cmc_histogram;
  }

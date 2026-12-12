(** Commander (EDH) deck representation, unified decklist/pod loader via
    [Quadrille_core.Decklist], summary, and validator. *)

open! Core

type t =
  { name : string
  ; commander : Card.t
  ; mainboard : Card.t list
  ; warnings : string list
  }
[@@deriving sexp, compare, equal]

module Validation_issue = struct
  type t =
    | Wrong_mainboard_size of
        { expected : int
        ; actual : int
        }
    | Duplicate_nonbasic of
        { card_name : string
        ; count : int
        }
    | Off_color_identity of
        { card_name : string
        ; offending : Mana.Color.t list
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
  ;;
end

let validate ?(expected_mainboard = 99) deck =
  let issues = Queue.create () in
  let actual = List.length deck.mainboard in
  if actual <> expected_mainboard
  then
    Queue.enqueue
      issues
      (Validation_issue.Wrong_mainboard_size { expected = expected_mainboard; actual });
  let counts = String.Caseless.Table.create ~size:128 () in
  let add_card (c : Card.t) =
    Hashtbl.update counts (String.strip c.name) ~f:(function
      | None -> c, 1
      | Some (card, n) -> card, n + 1)
  in
  add_card deck.commander;
  List.iter deck.mainboard ~f:add_card;
  (* Sort keys for deterministic validation ordering *)
  Hashtbl.to_alist counts
  |> List.sort ~compare:(fun (a, _) (b, _) -> String.Caseless.compare a b)
  |> List.iter ~f:(fun (_, (card, count)) ->
    if count > 1 && not (Card.is_basic_land card)
    then
      Queue.enqueue
        issues
        (Validation_issue.Duplicate_nonbasic { card_name = card.name; count }));
  let cmdr_id = Card.color_identity deck.commander in
  List.iter deck.mainboard ~f:(fun card ->
    let offending =
      List.filter (Card.color_identity card) ~f:(fun col ->
        not (List.mem cmdr_id col ~equal:Mana.Color.equal))
    in
    if not (List.is_empty offending)
    then
      Queue.enqueue
        issues
        (Validation_issue.Off_color_identity { card_name = card.name; offending }));
  Queue.to_list issues
;;

let total_cards deck = 1 + List.length deck.mainboard

let resolve_entry ~catalog ~warnings ~inferred_count (entry : Quadrille_core.Decklist.Entry.t)
  : Card.t Or_error.t
  =
  let line_no = Option.value entry.line_number ~default:0 in
  match entry.inline_spec with
  | Some spec ->
    Card_db.parse_inline_spec ~name:entry.name spec
    |> Or_error.tag_s ~tag:[%message "at line" (line_no : int)]
  | None ->
    (match Card_db.find ?catalog entry.name with
     | Some card -> Ok card
     | None ->
       (match entry.metadata with
        | Some meta ->
          inferred_count := !inferred_count + entry.quantity;
          Ok (Card_db.resolve_metadata ?catalog meta)
        | None ->
          Queue.enqueue
            warnings
            (sprintf
               "Line %d: unknown card %S (using generic 3-CMC creature fallback; add '# {cost} | Type | tags' to specify)"
               line_no
               entry.name);
          Ok (Card_db.fallback_card entry.name)))
;;

let of_decklist ?catalog (dl : Quadrille_core.Decklist.t) : t Or_error.t =
  let open Or_error.Let_syntax in
  let warnings = Queue.of_list dl.warnings in
  let inferred_count = ref 0 in
  let mainboard = Queue.create () in
  let%bind commander =
    match dl.commanders with
    | [] ->
      Or_error.error_string
        "No commander found in decklist (use a 'Commander:' header, 'Commander: Name', or '*CMDR*' marker)"
    | [ single ] -> resolve_entry ~catalog ~warnings ~inferred_count single
    | first :: rest ->
      (* Agree with [Decklist.commander]: keep the first commander and move any
         surplus/partner commanders into the mainboard so no cards are dropped. *)
      let%bind resolved_first = resolve_entry ~catalog ~warnings ~inferred_count first in
      let%map () =
        List.fold_result rest ~init:() ~f:(fun () extra ->
          let%map card = resolve_entry ~catalog ~warnings ~inferred_count extra in
          let line_no = Option.value extra.line_number ~default:0 in
          Queue.enqueue
            warnings
            (sprintf
               "Line %d: additional commander %S moved to mainboard (single-commander goldfish keeps %S)"
               line_no
               card.name
               resolved_first.name);
          for _ = 1 to extra.quantity do
            Queue.enqueue mainboard card
          done)
      in
      resolved_first
  in
  let%map () =
    List.fold_result dl.mainboard ~init:() ~f:(fun () entry ->
      let%map card = resolve_entry ~catalog ~warnings ~inferred_count entry in
      for _ = 1 to entry.quantity do
        Queue.enqueue mainboard card
      done)
  in
  let mainboard_list = Queue.to_list mainboard in
  if !inferred_count > 0
  then
    Queue.enqueue
      warnings
      (sprintf
         "%d/%d cards not found in catalog (using heuristic oracle-text ability inference; pass --catalog catalogs/edh_staples.sexp for curated tags)"
         !inferred_count
         (1 + List.length mainboard_list));
  { name = dl.name
  ; commander
  ; mainboard = mainboard_list
  ; warnings = Queue.to_list warnings
  }
;;

let of_string ?catalog ?(name = "Unnamed Deck") content =
  let open Or_error.Let_syntax in
  let%bind dl = Quadrille_core.Decklist.of_string ~name content in
  of_decklist ?catalog dl
;;

let of_file ?catalog path =
  let open Or_error.Let_syntax in
  let%bind dl = Quadrille_core.Decklist.of_file path in
  of_decklist ?catalog dl
  |> Or_error.tag_s ~tag:[%message "reading deck file" (path : string)]
;;

let of_pod_file ?catalog ?seat ?commander path =
  let open Or_error.Let_syntax in
  let%bind pod = Quadrille_core.Decklist.Pod.of_file path in
  let%bind selected = Quadrille_core.Decklist.Pod.select pod ?seat ?commander () in
  of_decklist ?catalog selected.deck
  |> Or_error.tag_s
       ~tag:[%message "loading pod seat" ~seat:(selected.seat_name : string) (path : string)]
;;

let all_of_pod_file ?catalog path =
  let open Or_error.Let_syntax in
  let%bind pod = Quadrille_core.Decklist.Pod.of_file path in
  List.map pod ~f:(fun (s : Quadrille_core.Decklist.Pod_seat.t) ->
    let%map deck = of_decklist ?catalog s.deck in
    s.seat_name, deck)
  |> Or_error.combine_errors
;;

module Summary = struct
  type t =
    { total : int
    ; lands : int
    ; ramp : int
    ; card_draw : int
    ; tutors : int
    ; interaction : int
    ; creatures : int
    ; artifacts : int
    ; instants_sorceries : int
    ; avg_cmc_nonland : float
    ; cmc_histogram : (int * int) list
    }
  [@@deriving sexp, compare, equal]
end

let summarize deck : Summary.t =
  let all = deck.commander :: deck.mainboard in
  let count f = List.count all ~f in
  let nonlands = List.filter all ~f:(Fn.non Card.is_land) in
  let total_cmc = List.sum (module Int) nonlands ~f:(fun c -> c.cmc) in
  let avg_cmc_nonland =
    if List.is_empty nonlands
    then 0.0
    else Float.of_int total_cmc /. Float.of_int (List.length nonlands)
  in
  let hist = Array.create ~len:8 0 in
  List.iter nonlands ~f:(fun c ->
    let bucket = Int.min 7 c.cmc in
    hist.(bucket) <- hist.(bucket) + 1);
  let cmc_histogram =
    Array.mapi hist ~f:(fun bucket cnt -> bucket, cnt) |> Array.to_list
  in
  { total = List.length all
  ; lands = count Card.is_land
  ; ramp = count Card.is_ramp
  ; card_draw = count Card.is_card_draw
  ; tutors = count Card.is_tutor
  ; interaction = count Card.is_interaction
  ; creatures = count Card.is_creature
  ; artifacts = count Card.is_artifact
  ; instants_sorceries = count (fun c -> Card.is_instant c || Card.is_sorcery c)
  ; avg_cmc_nonland
  ; cmc_histogram
  }
;;

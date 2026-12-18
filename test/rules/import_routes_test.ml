open! Core
open Quadrille_rules
open Cr_types
open Audit_scenario
module Dsl = Cr_card_dsl

let import () =
  Quadrille_core.Decklist.of_string
    "Commander: Prosper, Tome-Bound\n\
     Deck:\n\
     94 Swamp\n\
     1 Abrade\n\
     1 Sol Ring\n\
     1 Scrap Mastery\n\
     1 Phyrexian Obliterator\n\
     1 Vampire Hexmage\n"
  |> Or_error.ok_exn
  |> Deck.of_decklist ~catalog:(force catalog)
  |> Result.ok_or_failwith
;;

let imported name =
  let deck = import () in
  List.find_exn deck.mainboard ~f:(fun c -> String.equal c.name name)
;;

let%test_unit "Deck import separates catalog resolution from CR definition coverage" =
  let deck = import () in
  Deck.validate_commander_legality deck |> Result.ok_or_failwith;
  let report = Dsl.Coverage_report.compute [ Seat_0, deck ] in
  [%test_eq: int] 100 report.total_cards;
  List.iter
    [ "Scrap Mastery"; "Phyrexian Obliterator"; "Vampire Hexmage"; "Abrade" ]
    ~f:(fun name ->
      assert (Quadrille_core.Catalog.mem (force catalog) name);
      assert (List.mem report.fallback_names name ~equal:String.equal);
      assert (not (Dsl.has_compiled name)));
  [%test_eq: string list]
    (Deck_support.unsupported_names deck)
    [ "Abrade"; "Phyrexian Obliterator"; "Prosper, Tome-Bound"; "Scrap Mastery"; "Vampire Hexmage" ];
  List.iter [ "Sol Ring"; "Lightning Bolt" ] ~f:(fun name ->
    let oracle = from_catalog name in
    let extra_defs = String.Map.singleton name (Dsl.Card_def.default ~name ~coverage:Fallback) in
    match Dsl.resolve ~extra_defs oracle with
    | Builtin def -> assert (Dsl.Coverage_tier.is_full def.coverage)
    | _ -> failwith name);
  assert (Dsl.has_builtin "Sol Ring");
  assert (not (List.mem report.fallback_names "Sol Ring" ~equal:String.equal))
;;

let%test_unit "A validated partial definition supersedes the inferred effect and exposes \
               its omission"
  =
  let oracle = imported "Phyrexian Obliterator" in
  let reason = "Missing damage trigger and sacrifice choice" in
  let def =
    { (Dsl.Card_def.default ~name:oracle.name ~coverage:(Partial reason)) with
      extra_keywords = [ Trample ]
    }
  in
  let invalid = { def with spell = Resolve (Core (Draw (Controller, Const (-1)))) } in
  assert (Result.is_error (Cr_engine.validate_card_def ~oracle invalid));
  let validated, _ =
    Cr_engine.validate_card_def ~oracle def |> Result.ok |> Option.value_exn
  in
  let extra_defs = String.Map.singleton oracle.name validated in
  let unsupported def =
    Deck_support.unsupported_names ~extra_defs:(String.Map.singleton oracle.name def) (import ())
    |> List.exists ~f:(String.equal oracle.name)
  in
  assert (unsupported invalid);
  assert (unsupported (Dsl.lookup oracle));
  assert (not (unsupported validated));
  (match Dsl.resolve ~extra_defs oracle, Dsl.resolve oracle with
   | Compiled d, Fallback _ -> assert (Dsl.Card_def.equal d validated)
   | _ -> failwith "Expected an overlay to supersede inference");
  let report = Dsl.Coverage_report.compute ~extra_defs [ Seat_0, import () ] in
  [%test_eq: (string * string) list] [ oracle.name, reason ] report.partial_entries;
  let t = engine ~extra_defs () in
  let victim = I.put_on_battlefield t ~owner:Seat_1 (card "Baleful Strix") in
  let creature = I.put_in_hand t ~owner:Seat_0 oracle in
  I.add_mana t Seat_0 (Color B) 4;
  cast t Seat_0 creature;
  settle t;
  [%test_eq: Zone.t] Battlefield victim.zone;
  let ev = I.evaluated_object t creature.id |> Option.value_exn in
  assert (Evaluated_characteristics.has_keyword ev Trample)
;;

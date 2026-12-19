open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module E = Evaluated_characteristics

let eval t (o : Cr_object.t) = I.evaluated_object t o.id |> Option.value_exn
let activate = Cr_rules_test.Activation_test.activate

(* Oracle_card has no subtype field. Compare each import path against the independent
   catalog type line before lowering drops it. *)
let creature_front oracle =
  Card.Oracle_card.is_creature oracle && not (Card.Oracle_card.is_land oracle)
;;

let check_front (oracle : Card.Oracle_card.t) actual =
  let entry =
    Quadrille_core.Catalog.find (force catalog) oracle.name
    |> Option.value_exn ~message:oracle.name
  in
  let expected =
    List.map entry.subtypes ~f:(function
      | "Equipment" -> Subtype.Equipment
      | "Book" -> Subtype.Book
      | name -> Creature_type name)
  in
  if not (List.equal Subtype.equal expected actual)
  then
    raise_s
      [%message
        "Printed subtypes"
          oracle.name
          (expected : Subtype.t list)
          (actual : Subtype.t list)]
;;

(* Commander Oracle IDs Ghyrson Starn, Kelermorph b110b8e6-859b-4370-aceb-b21c6cf61532
   Golbez, Crystal Collector 533d5bf9-0912-451f-a3f4-3842b0a75b1d Liesa, Shroud of Dusk
   2270daaf-252d-40c4-bed5-bd46ae15f041 Zedruu the Greathearted
   514179c0-a50b-4565-8e71-9dad256edd85 *)
let%test_unit "CR 205.3m, 302.3 — registered creature fronts, pod cards and commanders" =
  let checked = ref 0 in
  List.iter (Cr_card_dsl.registered_card_names ()) ~f:(fun name ->
    Option.iter
      (Quadrille_core.Catalog.find (force catalog) name)
      ~f:(fun entry ->
        let oracle = Deck.oracle_card_of_catalog_entry entry in
        if creature_front oracle
        then (
          incr checked;
          let t = engine () in
          let o = I.put_on_battlefield t ~owner:Seat_0 oracle in
          check_front oracle (eval t o).subtypes)));
  [%test_eq: int] 271 !checked;
  (* Also check the actual objects created at game setup, before battlefield entry can
     repair a missing subtype in the command zone, hand or library. *)
  let t = engine () in
  Map.iter (I.all_objects t) ~f:(fun o ->
    let oracle = Cr_object.For_view.oracle o in
    if creature_front oracle then
      check_front oracle (Option.value_exn (Printed_characteristics.For_layers_and_view.subtypes o.printed)))
;;

(* Haliya, Guided by Light — 9b0af3ad-1b4d-4480-af91-fe9baee5d1c5. *)
let%test_unit "Captain of the Watch grants vigilance and +1/+1 only to other Soldiers" =
  let t = engine () in
  let put = I.put_on_battlefield t ~owner:Seat_0 in
  let soldier = put (card "Haliya, Guided by Light") in
  let commander = put (card "Ghyrson Starn, Kelermorph") in
  let check obj power vigilance =
    let ev = eval t obj in
    [%test_eq: int] power (E.effective_power ev);
    [%test_eq: bool] vigilance (E.has_keyword ev Vigilance)
  in
  check soldier 3 false;
  ignore (put (from_catalog "Captain of the Watch") : Cr_object.t);
  check soldier 4 true;
  check commander 3 false;
  ignore (put (from_catalog "Dress Down") : Cr_object.t);
  check soldier 3 false;
  assert (E.has_creature_type (eval t soldier) "Soldier")
;;

(* Heliod, the Radiant Dawn — c27c6ba9-8d72-4101-b3a5-1e8d81755568. *)
let%test_unit "Heliod excludes Gods in the graveyard and has Phyrexian only on its back" =
  let t = engine () in
  let heliod = card "Heliod, the Radiant Dawn" in
  let god = I.put_in_graveyard t ~owner:Seat_0 heliod in
  let legal = I.put_in_graveyard t ~owner:Seat_0 (card "Bloodchief Ascension") in
  let source = I.put_in_hand t ~owner:Seat_0 heliod in
  let removal = I.put_in_hand t ~owner:Seat_0 (from_catalog "Go for the Throat") in
  I.add_mana t Seat_0 Colorless 6;
  I.add_mana t Seat_0 (Color W) 2;
  I.add_mana t Seat_0 (Color U) 1;
  I.add_mana t Seat_0 (Color B) 1;
  cast t Seat_0 source;
  settle t;
  [%test_eq: Zone.t] Graveyard god.zone;
  [%test_eq: Zone.t] Hand legal.zone;
  [%test_eq: Subtype.t list] [ Creature_type "God" ] (eval t source).subtypes;
  activate t source "Transform";
  settle t;
  [%test_eq: Subtype.t list]
    [ Creature_type "Phyrexian"; Creature_type "God" ]
    (eval t source).subtypes;
  cast t Seat_0 removal ~target:(Permanent source.id);
  settle t;
  [%test_eq: Zone.t] Graveyard source.zone;
  [%test_eq: Subtype.t list]
    [ Creature_type "God" ]
    (Cr_layers.outside_battlefield ~extra_defs:String.Map.empty source).subtypes
;;

(* Coveted Falcon — 4c495e94-3194-47c7-8129-dd0a0f915daa. *)
let%test_unit "CR 708.2, 708.8 — Coveted Falcon regains Bird only as it turns face up" =
  let t = engine () in
  let falcon = I.put_in_hand t ~owner:Seat_0 (card "Coveted Falcon") in
  I.add_mana t Seat_0 Colorless 4;
  I.add_mana t Seat_0 (Color U) 1;
  activate t falcon "Disguise";
  [%test_eq: Subtype.t list] [] (Cr_layers.outside_battlefield ~extra_defs:String.Map.empty falcon).subtypes;
  settle t;
  [%test_eq: Subtype.t list] [] (eval t falcon).subtypes;
  activate t falcon "Turn face up";
  [%test_eq: Subtype.t list] [ Creature_type "Bird" ] (eval t falcon).subtypes
;;

(* The Reality Chip — 751f22bc-bcea-4213-a37b-b5f72448a4c4. *)
let%test_unit "CR 702.151b — The Reality Chip loses Jellyfish but keeps Equipment while \
               attached"
  =
  let t = engine () in
  let chip = I.put_on_battlefield t ~owner:Seat_0 (card "The Reality Chip") in
  let wearer = I.put_on_battlefield t ~owner:Seat_0 (card "Golbez, Crystal Collector") in
  I.add_mana t Seat_0 (Color U) 6;
  activate t chip "Reconfigure" ~target:(Permanent wearer.id);
  settle t;
  [%test_eq: Subtype.t list] [ Equipment ] (eval t chip).subtypes;
  activate t chip "Unattach";
  settle t;
  [%test_eq: Subtype.t list]
    [ Equipment; Creature_type "Jellyfish" ]
    (eval t chip).subtypes
;;

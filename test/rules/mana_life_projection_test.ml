open! Core
open Quadrille_rules
open Cr_types
open Audit_scenario

let projected = Mana_projection_test.projected
let put t name = I.put_on_battlefield t ~owner:Seat_0 (from_catalog name)
let hand t name = I.put_in_hand t ~owner:Seat_0 (from_catalog name)
let can_cast t spell = Option.is_some (cast_index (priority t Seat_0) spell)

let setup locked =
  let t = engine () in
  if locked
  then (
    let protect = hand t "Teferi's Protection" in
    I.add_mana t Seat_0 (Color W) 3;
    cast t Seat_0 protect;
    settle t);
  t
;;

let check t available =
  let spell generic =
    I.put_in_hand
      t
      ~owner:Seat_0
      (Cr_rules_test.mk_card ~types:[ Instant ] ~generic (sprintf "Pay %d" generic))
  in
  let exact = spell available in
  let over = spell (available + 1) in
  assert (can_cast t exact && not (can_cast t over));
  projected t available;
  cast t Seat_0 exact
;;

let%test_unit "CR 119.8. A newly played Fiery Islet cannot pay life under Teferi's \
               Protection"
  =
  List.iter [ false; true ] ~f:(fun locked ->
    let t = setup locked in
    let islet = hand t "Fiery Islet" in
    let spell = hand t "Ponder" in
    I.set_phase t ~active:Seat_0 Precombat_main;
    Deck_card_test.play_land t islet;
    assert (Zone.equal islet.zone Battlefield && not islet.tapped);
    [%test_eq: bool] (not locked) (can_cast t spell);
    projected t (if locked then 0 else 1);
    if not locked then cast t Seat_0 spell;
    [%test_eq: int] (if locked then 40 else 39) (I.life t Seat_0);
    [%test_eq: bool] (not locked) islet.tapped)
;;

let%test_unit "A life lock leaves damaging mana abilities and an alternative Swamp tap \
               available"
  =
  let t = setup true in
  ignore
    (I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Urborg, Tomb of Yawgmoth")
     : Cr_object.t);
  let islet = put t "Fiery Islet" in
  let pain = put t "Adarkar Wastes" in
  let tomb = put t "Ancient Tomb" in
  let spell =
    I.put_in_hand
      t
      ~owner:Seat_0
      (Cr_rules_test.mk_card
         ~types:[ Instant ]
         ~generic:2
         ~colored:[ U; B ]
         "Pain and Swamp")
  in
  I.set_phase t ~active:Seat_0 Precombat_main;
  projected t 4;
  cast t Seat_0 spell;
  assert (islet.tapped && pain.tapped && tomb.tapped);
  [%test_eq: int] 40 (I.life t Seat_0)
;;

let%test_unit "A locked Islet cannot start a Signet, but floating mana can" =
  List.iter [ 0; 1 ] ~f:(fun seed ->
    let t = setup true in
    let islet = put t "Fiery Islet" in
    let signet = put t "Azorius Signet" in
    I.add_mana t Seat_0 Colorless seed;
    I.set_phase t ~active:Seat_0 Precombat_main;
    check t (2 * seed);
    assert (not islet.tapped);
    [%test_eq: bool] (seed > 0) signet.tapped)
;;

let%test_unit "CR 119.4. Life costs share one budget and may spend exactly the last life" =
  List.iter [ 1; 2; 3; 4 ] ~f:(fun life ->
    let t = engine () in
    List.iter [ "Fiery Islet"; "Sunbaked Canyon"; "Silent Clearing" ] ~f:(fun name ->
      ignore (put t name : Cr_object.t));
    I.set_life t Seat_0 life;
    let available = Int.min life 3 in
    check t available;
    [%test_eq: int] (life - available) (I.life t Seat_0))
;;

let%test_unit "Life gained while making mana can fund a second Islet payment" =
  List.iter [ false; true ] ~f:(fun doubled ->
    let t = engine () in
    if doubled then ignore (put t "The Wind Crystal" : Cr_object.t);
    let source = put t "Ancient Tomb" in
    Mana_event_test.grant_lifelink t source;
    ignore (put t "Fiery Islet" : Cr_object.t);
    ignore (put t "Sunbaked Canyon" : Cr_object.t);
    I.set_life t Seat_0 1;
    check t (if doubled then 4 else 3);
    [%test_eq: int] (if doubled then 1 else 0) (I.life t Seat_0))
;;

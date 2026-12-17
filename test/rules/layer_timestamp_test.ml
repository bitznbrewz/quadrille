open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test
module E = Evaluated_characteristics

let eval t (o : Cr_object.t) = I.evaluated_object t o.id |> Option.value_exn
let hand t name = I.put_in_hand t ~owner:Seat_0 (from_catalog name)

let%test_unit "CR 613.7e, 701.3b–c. Only a new attachment puts Collar after Dress Down" =
  let t = engine () in
  let bear () = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Grizzly Bears") in
  let a = bear () in
  let b = bear () in
  let collar = hand t "Basilisk Collar" in
  let dress = hand t "Dress Down" in
  I.add_mana t Seat_0 (Color U) 10;
  let equip (o : Cr_object.t) =
    A.activate t collar "Equip {2}" ~target:(Permanent o.id);
    settle t;
    [%test_eq: Ids.Card_instance_id.t option] (Some o.id) collar.attached_to
  in
  let check o granted =
    let ev = eval t o in
    List.iter [ Cr_keyword.Lifelink; Deathtouch ] ~f:(fun kw ->
      [%test_eq: bool] granted (E.has_keyword ev kw))
  in
  cast t Seat_0 collar;
  settle t;
  equip a;
  check a true;
  cast t Seat_0 dress;
  settle t;
  check a false;
  equip a;
  check a false;
  equip b;
  check a false;
  check b true
;;

let%test_unit "CR 613.7f, 708.8. Turning Falcon face up preserves a pending target" =
  let t = engine () in
  let falcon = hand t "Coveted Falcon" in
  let gift = hand t "Generous Gift" in
  I.add_mana t Seat_0 (Color U) 8;
  I.add_mana t Seat_0 (Color W) 8;
  A.activate t falcon "Disguise";
  settle t;
  let before = Cr_object.layer_timestamp falcon in
  cast t Seat_0 gift ~target:(Permanent falcon.id);
  A.activate t falcon "Turn face up";
  assert (not falcon.face_down);
  let after = Cr_object.layer_timestamp falcon in
  A.choose t [];
  A.choose t [ Seat.to_string Seat_1 ];
  settle t;
  [%test_eq: Zone.t] Graveyard falcon.zone;
  assert (after > before);
  assert (Cr_object.layer_timestamp falcon > after)
;;

let%test_unit "CR 613.7g, 611.2c. Transforming Heliod preserves the control grant" =
  let t = engine () in
  let heliod = I.put_on_battlefield t ~owner:Seat_1 (card "Heliod, the Radiant Dawn") in
  Control_elim_test.grant t heliod Seat_0;
  let before = Cr_object.layer_timestamp heliod in
  I.add_mana t Seat_0 (Color U) 4;
  A.activate t heliod "Transform";
  settle t;
  let ev = eval t heliod in
  [%test_eq: string] "Heliod, the Warped Eclipse" ev.name;
  [%test_eq: Seat.t] Seat_0 ev.controller;
  assert (Cr_object.layer_timestamp heliod > before)
;;

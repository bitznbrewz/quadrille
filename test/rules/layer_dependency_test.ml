open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module E = Evaluated_characteristics

let eval t (o : Cr_object.t) = I.evaluated_object t o.id |> Option.value_exn
let hand t name = I.put_in_hand t ~owner:Seat.Seat_0 (from_catalog name)

let enchant t spell (creature : Cr_object.t) =
  cast t Seat_0 spell ~target:(Permanent creature.id);
  settle t
;;

(* Captain of the Watch, Oracle 9f2af06d-8fb7-4276-bb92-3559a6d1fa18. *)
let%test_unit "CR 613.8a. Removing the Captain's ability also removes vigilance from \
               Soldiers"
  =
  List.iter [ "Darksteel Mutation"; "Imprisoned in the Moon" ] ~f:(fun name ->
    let t = engine () in
    let captain = hand t "Captain of the Watch" in
    let aura = hand t name in
    let gift = hand t "Generous Gift" in
    I.add_mana t Seat_0 (Color W) 11;
    I.add_mana t Seat_0 (Color U) 1;
    cast t Seat_0 captain;
    settle t;
    let soldiers = List.filter (I.battlefield t) ~f:(fun o -> o.is_token) in
    [%test_eq: int] 3 (List.length soldiers);
    let check power vigilance =
      List.iter soldiers ~f:(fun o ->
        let ev = eval t o in
        [%test_eq: int] power (E.effective_power ev);
        [%test_eq: bool] vigilance (E.has_keyword ev Vigilance))
    in
    check 2 true;
    enchant t aura captain;
    check 1 false;
    cast t Seat_0 gift ~target:(Permanent aura.id);
    settle t;
    check 2 true)
;;

let%test_unit "CR 613.7. Removing abilities from only the recipient still uses timestamps"
  =
  List.iter [ false; true ] ~f:(fun grant_last ->
    let t = engine () in
    let bear = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Grizzly Bears") in
    let lord = hand t "Khenra Charioteer" in
    let mutation = hand t "Darksteel Mutation" in
    I.add_mana t Seat_0 (Color W) 3;
    I.add_mana t Seat_0 (Color G) 1;
    I.add_mana t Seat_0 (Color R) 1;
    let grant () =
      cast t Seat_0 lord;
      settle t
    in
    if not grant_last then grant ();
    enchant t mutation bear;
    if grant_last then grant ();
    assert (E.has_keyword (eval t lord) Trample);
    assert (E.has_keyword (eval t bear) Indestructible);
    [%test_eq: bool] grant_last (E.has_keyword (eval t bear) Trample))
;;

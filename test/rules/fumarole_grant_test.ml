open! Core
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test

(* Wandering Fumarole 741c51f1-cfbe-4c29-ac8f-ca6bcd2652f9 *)
let put t name = I.put_on_battlefield t ~owner:Seat_0 (from_catalog name)

let prepare () =
  let t = engine () in
  let obj = put t "Wandering Fumarole" in
  I.add_mana t Seat_0 (Color U) 2;
  I.add_mana t Seat_0 (Color R) 2;
  t, obj
;;

let can_switch t obj = Option.is_some (A.find t obj "Switch power")

let%test_unit "CR 305.7. Blood Moon removes Fumarole's printed ability but leaves its \
               granted switch intact"
  =
  let t, obj = prepare () in
  let moon = I.put_in_hand t ~owner:Seat_0 (from_catalog "Blood Moon") in
  I.add_mana t Seat_0 (Color R) 3;
  A.activate t obj "Become a 1/4";
  settle t;
  assert (can_switch t obj);
  cast t Seat_0 moon;
  settle t;
  let ev = A.eval t obj in
  assert (Evaluated_characteristics.has_basic_land_type ev Mountain);
  assert (Evaluated_characteristics.is_creature ev);
  I.add_mana t Seat_0 (Color U) 2;
  I.add_mana t Seat_0 (Color R) 2;
  I.set_phase t ~active:Seat_0 Precombat_main;
  assert (Option.is_none (A.find t obj "Become a 1/4"));
  assert (can_switch t obj);
  A.activate t obj "Switch power";
  settle t;
  [%test_eq: int] 4 (A.power t obj)
;;

let%test_unit "CR 613.1f and 613.7. An older Dress Down precedes the grant, a later one \
               removes it."
  =
  List.iter [ false; true ] ~f:(fun older ->
    let t, obj = prepare () in
    let dress () = ignore (put t "Dress Down" : Cr_object.t) in
    if older then dress ();
    A.activate t obj "Become a 1/4";
    settle t;
    if not older then dress ();
    I.set_phase t ~active:Seat_0 Precombat_main;
    [%test_eq: bool] older (can_switch t obj))
;;

let%test_unit "An unrelated power and toughness change cannot grant Wandering Fumarole's \
               switch"
  =
  let t, obj = prepare () in
  Ability_target_test.give t obj (Set_base_pt (1, 4));
  assert (not (can_switch t obj))
;;

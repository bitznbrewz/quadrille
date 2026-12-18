open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test

let put ?(fresh = false) t name =
  I.put_on_battlefield t ~owner:Seat_0 ~summoning_sick:fresh (from_catalog name)
;;

let hand t name = I.put_in_hand t ~owner:Seat_0 (from_catalog name)
let druid_name = "Zhur-Taa Druid"

let artifact t (obj : Cr_object.t) =
  let torque = put t "Liquimetal Torque" in
  A.activate t torque "Make permanent an artifact" ~target:(Permanent obj.id);
  settle t;
  assert torque.tapped
;;

let manual t urza name =
  A.activate t urza "Tap an artifact";
  A.choose t [ name ];
  [%test_eq: int] 1 (Mana_pool.get (I.mana_pool t Seat_0) (Color U));
  assert (List.is_empty (I.stack_entries t))
;;

let ping t count =
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun s ->
    [%test_eq: int] (40 - count) (I.life t s))
;;

let opponent t = I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Grizzly Bears")

let%test_unit "CR 106.12. Urza's blue mana does not activate the Druid's own ability" =
  List.iter [ true; false ] ~f:(fun explicit ->
    List.iter [ true; false ] ~f:(fun fresh ->
      let t = engine () in
      let urza = put t "Urza, Lord High Artificer" in
      let druid = put ~fresh t druid_name in
      let bear = opponent t in
      let blue = hand t "Pongify" in
      let green = hand t "Llanowar Elves" in
      artifact t druid;
      [%test_eq: bool] (not fresh) (Option.is_some (cast_index (priority t Seat_0) green));
      if explicit then manual t urza druid_name;
      cast ~target:(Permanent bear.id) t Seat_0 blue;
      assert (druid.tapped && not urza.tapped);
      settle t;
      ping t 0))
;;

let%test_unit "CR 106.12. Only the Druid's own tap-for-mana ability triggers damage" =
  List.iter [ true; false ] ~f:(fun generic ->
    let t = engine () in
    let druid = put t druid_name in
    if not generic then ignore (put t "Urza, Lord High Artificer" : Cr_object.t);
    let spell = hand t (if generic then "Sol Ring" else "Llanowar Elves") in
    artifact t druid;
    cast t Seat_0 spell;
    assert druid.tapped;
    settle t;
    ping t 1)
;;

let%test_unit "CR 302.6. A fresh Druid can pay a generic cost through Urza" =
  let t = engine () in
  ignore (put t "Urza, Lord High Artificer" : Cr_object.t);
  let druid = put ~fresh:true t druid_name in
  let spell = hand t "Sol Ring" in
  artifact t druid;
  cast t Seat_0 spell;
  assert druid.tapped;
  settle t;
  ping t 0
;;

let%test_unit "CR 106.12a. Two Druids pay green and blue, but only one triggers" =
  List.iter [ true; false ] ~f:(fun first ->
    let t = engine () in
    ignore (put t "Urza, Lord High Artificer" : Cr_object.t);
    let a = put t druid_name in
    let b = put t druid_name in
    let spell =
      I.put_in_hand
        t
        ~owner:Seat_0
        (Cr_rules_test.mk_card ~types:[ Instant ] ~colored:[ U; G ] "Two colors")
    in
    artifact t (if first then a else b);
    cast t Seat_0 spell;
    assert (a.tapped && b.tapped);
    settle t;
    ping t 1)
;;

let%test_unit "Urza tapping Vivi leaves Vivi's own activation available" =
  List.iter [ true; false ] ~f:(fun explicit ->
    let t = engine () in
    let urza = put t "Urza, Lord High Artificer" in
    let vivi = put ~fresh:true t "Vivi Ornitier" in
    (* Both abilities can produce exactly one blue. Urza's tap preserves Vivi's {0}. *)
    Cr_object.add_counters vivi Plus_one 1;
    let bear = opponent t in
    let spell = hand t "Pongify" in
    artifact t vivi;
    if explicit then manual t urza (Cr_object.physical_name vivi);
    cast t Seat_0 spell ~target:(Permanent bear.id);
    settle t;
    assert vivi.tapped;
    [%test_eq: int] 0 vivi.activated_this_turn;
    A.activate t vivi "Add 2 mana";
    A.choose t [ "2 {R}" ];
    [%test_eq: int] 2 (Mana_pool.get (I.mana_pool t Seat_0) (Color R));
    [%test_eq: int] 1 vivi.activated_this_turn;
    assert (Option.is_none (A.find t vivi "Add 2 mana")))
;;

let%test_unit "A Treasure paying through Urza stays in play and cannot tap twice" =
  List.iter [ true; false ] ~f:(fun blue ->
    let t = engine () in
    ignore (put t "Urza, Lord High Artificer" : Cr_object.t);
    let bank = put t "Reckoner Bankbuster" in
    let bear = opponent t in
    let spell = hand t (if blue then "Pongify" else "Llanowar Elves") in
    let second = hand t "Ponder" in
    Cr_object.add_counters bank Charge 1;
    I.add_mana t Seat_0 Colorless 2;
    A.activate t bank "Remove charge";
    settle t;
    let treasure =
      List.find_exn (I.battlefield t) ~f:(fun o ->
        o.is_token && String.equal (Cr_object.physical_name o) "Treasure Token")
    in
    let target = Option.some_if blue (Action.Target.Permanent bear.id) in
    cast ?target t Seat_0 spell;
    settle t;
    [%test_eq: Zone.t] (if blue then Battlefield else Outside_game) treasure.zone;
    if blue then assert treasure.tapped;
    assert (Option.is_none (cast_index (priority t Seat_0) second)))
;;

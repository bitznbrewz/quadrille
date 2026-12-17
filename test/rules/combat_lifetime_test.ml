open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let put t name = I.put_on_battlefield t ~owner:Seat_0 (from_catalog name)
let hand t name = I.put_in_hand t ~owner:Seat_0 (from_catalog name)
let at_priority = Combat_assignment_test.at_priority

let start t attacks =
  I.set_phase t ~active:Seat_0 Declare_attackers;
  (match decision t with
   | Seat_0, Declare_attackers _ -> ()
   | _ -> failwith "Expected attacker declaration");
  act t Seat_0 (Declare_attackers attacks)
;;

let%test_unit "CR 508.2, 508.8. Empty declarations retain priority and skip only \
               blocking and damage"
  =
  List.iter [ true; false ] ~f:(fun decline ->
    let t = engine () in
    let draw = hand t "Dress Down" in
    I.add_mana t Seat_0 (Color U) 2;
    if decline
    then (
      ignore (put t "Shivan Dragon" : Cr_object.t);
      start t [])
    else I.set_phase t ~active:Seat_0 Declare_attackers;
    ignore (priority t Seat_0 : Action.Legal_choice.t list);
    [%test_eq: Phase.t] Declare_attackers (I.phase t);
    cast t Seat_0 draw;
    settle t;
    assert (Zone.equal draw.zone Battlefield);
    at_priority t End_combat;
    assert (
      List.for_all (Cr_engine.events t) ~f:(fun e ->
        match e.payload with
        | Phase_changed { phase = Declare_blockers | Combat_damage; _ } -> false
        | _ -> true)))
;;

let%test_unit "CR 508.8. Removing the only declared attacker still leaves a blockers step"
  =
  let t = engine () in
  let dragon = put t "Shivan Dragon"
  and bounce = hand t "Boomerang" in
  I.add_mana t Seat_0 (Color U) 2;
  start t [ { attacker = dragon.id; defender = Seat_1 } ];
  cast t Seat_0 bounce ~target:(Permanent dragon.id);
  settle t;
  assert (List.is_empty (I.combat_attackers t));
  at_priority t Declare_blockers;
  at_priority t Combat_damage;
  [%test_eq: int] 40 (I.life t Seat_1)
;;

let%test_unit "CR 511.3. Attacker counts expire after end-of-combat priority" =
  List.iter [ false; true ] ~f:(fun post ->
    let t = engine () in
    let dragon = put t "Shivan Dragon" in
    let idol = hand t "Ancient Stone Idol"
    and brume = hand t "Batwing Brume" in
    for _ = 1 to 9 do
      ignore (put t "Swamp" : Cr_object.t)
    done;
    start t [ { attacker = dragon.id; defender = Seat_1 } ];
    at_priority t (if post then Postcombat_main else End_combat);
    [%test_eq: int] (if post then 0 else 1) (List.length (I.combat_attackers t));
    [%test_eq: bool] (not post) (Option.is_some (cast_index (priority t Seat_0) idol));
    cast t Seat_0 brume;
    settle t;
    [%test_eq: int] (if post then 40 else 39) (I.life t Seat_0);
    I.check_hidden_info_invariant t)
;;

open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let eval t (obj : Cr_object.t) = I.evaluated_object t obj.id |> Option.value_exn

let%test_unit "CR 205.3m. Creature subtypes printed on the original commanders" =
  let t = engine () in
  let types =
    [ Seat.Seat_0, [ "Minotaur"; "Monk" ]
    ; Seat_1, [ "Angel" ]
    ; Seat_2, [ "Tyranid"; "Human" ]
    ; Seat_3, [ "Human"; "Wizard" ]
    ]
  in
  let actual =
    List.map types ~f:(fun (seat, kinds) ->
      let commander = List.hd_exn (I.command_zone t seat) in
      let permanent = I.put_on_battlefield t ~owner:seat commander.oracle in
      let ev = eval t permanent in
      seat, List.filter kinds ~f:(Evaluated_characteristics.has_creature_type ev))
  in
  [%test_eq: (Seat.t * string list) list] types actual
;;

let%test_unit "CR 120.7. Ghyrson cannot trigger on his own unblocked point of combat \
               damage"
  =
  let t = engine ~active:Seat_2 ~phase:Declare_attackers () in
  let g = I.put_on_battlefield t ~owner:Seat_2 (card "Ghyrson Starn, Kelermorph") in
  List.iter [ Seat.Seat_0; Seat_3 ] ~f:(fun owner ->
    ignore (I.put_on_battlefield t ~owner (card "Waker of Waves") : Cr_object.t));
  [%test_eq: int] 1 (Evaluated_characteristics.effective_power (eval t g));
  (match decision t with
   | Seat_2, Declare_attackers _ -> ()
   | _ -> failwith "Expected attack declaration");
  act t Seat_2 (Declare_attackers [ { attacker = g.id; defender = Seat_1 } ]);
  (match until t (fun () -> Phase.equal (I.phase t) Combat_damage) with
   | Seat_2, Priority _ -> ()
   | _ -> failwith "Expected priority after unblocked damage");
  [%test_eq: int] 39 (I.life t Seat_1);
  [%test_eq: string list] [] (I.stack_labels t)
;;

let%test_unit "CR 608.2h. Zedruu counts gifts on resolution" =
  let t = engine ~active:Seat_3 ~phase:End_step () in
  let z = I.put_on_battlefield t ~owner:Seat_0 (card "Zedruu the Greathearted") in
  let gift = I.put_on_battlefield t ~owner:Seat_0 (card "Sol Ring") in
  (match until t (fun () -> Phase.equal (I.phase t) Upkeep) with
   | Seat_0, Priority _ -> ()
   | _ -> failwith "Expected Zedruu's upkeep");
  let ability = List.hd_exn (I.stack_entries t) in
  [%test_eq: Ids.Card_instance_id.t] z.id ability.source_card_id;
  let before = List.length (I.hand t Seat_0) in
  Control_elim_test.grant t gift Seat_1;
  settle t;
  [%test_eq: int] 41 (I.life t Seat_0);
  [%test_eq: int] (before + 1) (List.length (I.hand t Seat_0))
;;

let%test_unit "CR 120.7. Three Autostubs sees a different attacking source, including \
               a                hit on a blocker"
  =
  List.iter [ false; true ] ~f:(fun blocked ->
    let t = engine () in
    let g = I.put_on_battlefield t ~owner:Seat_0 (card "Ghyrson Starn, Kelermorph") in
    let attacker = Combat_assignment_test.put t Seat_0 1 4 "Attacker" in
    let guard = Combat_assignment_test.put t Seat_1 0 5 "Guard" in
    Combat_assignment_test.declare t [ (attacker, if blocked then [ guard ] else []) ];
    Combat_assignment_test.at_priority t Combat_damage;
    let trigger = List.hd_exn (I.stack_entries t) in
    [%test_eq: Ids.Card_instance_id.t] g.id trigger.source_card_id;
    [%test_eq: Action.Target.t option] None trigger.target;
    settle t;
    [%test_eq: int * int]
      (if blocked then 40, 3 else 37, 0)
      (I.life t Seat_1, guard.damage_marked))
;;

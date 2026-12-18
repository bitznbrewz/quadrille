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
      let permanent = I.put_on_battlefield t ~owner:seat (Cr_object.For_view.oracle commander) in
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

let%test_unit "CR 208.2a and 608.2h. Golbez uses the creature's power in the graveyard" =
  List.iter
    [ "Death's Shadow"; "Master of Etherium"; "Psychosis Crawler" ]
    ~f:(fun name ->
      let t = engine ~active:Seat_3 ~phase:Postcombat_main () in
      ignore
        (I.put_on_battlefield t ~owner:Seat_3 (card "Golbez, Crystal Collector")
         : Cr_object.t);
      for _ = 1 to 8 do
        ignore (I.put_on_battlefield t ~owner:Seat_3 (card "Sol Ring") : Cr_object.t)
      done;
      let creature = I.put_in_graveyard t ~owner:Seat_3 (card name) in
      let power =
        match name with
        | "Death's Shadow" -> 13
        | "Master of Etherium" -> 8
        | _ -> List.length (I.hand t Seat_3)
      in
      (match until t (fun () -> Phase.equal (I.phase t) End_step) with
       | Seat_3, Priority _ -> ()
       | _ -> failwith "Expected end step");
      let ability = List.hd_exn (I.stack_entries t) in
      [%test_eq: Action.Target.t option] (Some (Permanent creature.id)) ability.target;
      settle t;
      [%test_eq: Zone.t] Hand creature.zone;
      List.iter [ Seat.Seat_0; Seat_1; Seat_2 ] ~f:(fun seat ->
        [%test_eq: int] (40 - power) (I.life t seat)))
;;

let%test_unit "CR 208.2a and 601.2f. Goreclaw sees the power of the proposed spell" =
  List.iter [ 3; 4 ] ~f:(fun count ->
    List.iter [ "Master of Etherium"; "Psychosis Crawler" ] ~f:(fun name ->
      (* Exactly [count] other cards remain in hand as Crawler moves to the stack. *)
      let deck = List.Assoc.find_exn (force pod) Seat_0 ~equal:Seat.equal in
      let decks =
        Deck.replace_seat
          (force pod)
          ~seat:Seat_0
          ~deck:{ deck with mainboard = List.take deck.mainboard count }
      in
      let t = Cr_rules_test.make_test_engine ~decks () in
      Cr_engine.set_check_invariants t true;
      I.set_phase t ~active:Seat_0 Precombat_main;
      I.set_hold_priority t Seat_0 true;
      [%test_eq: int] count (List.length (I.hand t Seat_0));
      ignore
        (I.put_on_battlefield
           t
           ~owner:Seat_0
           (from_catalog "Goreclaw, Terror of Qal Sisma")
         : Cr_object.t);
      let mana =
        if String.equal name "Master of Etherium"
        then (
          for _ = 1 to count do
            ignore
              (I.put_on_battlefield t ~tapped:true ~owner:Seat_0 (card "Sol Ring")
               : Cr_object.t)
          done;
          1)
        else 3
      in
      let spell = I.put_in_hand t ~owner:Seat_0 (card name) in
      I.add_mana t Seat_0 (Color U) mana;
      let offered = cast_index (priority t Seat_0) spell in
      let can_pay = count = 4 in
      [%test_eq: bool] can_pay (Option.is_some offered);
      if can_pay
      then (
        cast t Seat_0 spell;
        settle t;
        [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0));
        [%test_eq: Zone.t] Battlefield spell.zone)))
;;

let%test_unit "CR 208.2a and 608.2h. Spellbreaker checks current power on the stack" =
  List.iter [ 4; 5 ] ~f:(fun count ->
    let t = engine () in
    ignore
      (I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Spellbreaker Behemoth")
       : Cr_object.t);
    let spell = I.put_in_hand t ~owner:Seat_0 (card "Master of Etherium") in
    let counter = I.put_in_hand t ~owner:Seat_1 (card "Counterspell") in
    for _ = 1 to count do
      ignore (I.put_on_battlefield t ~owner:Seat_0 (card "Sol Ring") : Cr_object.t)
    done;
    I.add_mana t Seat_0 (Color U) 3;
    I.add_mana t Seat_1 (Color U) 2;
    cast t Seat_0 spell;
    Stack_exit_test.answer_with t (List.hd_exn (I.stack_entries t)) counter;
    [%test_eq: Zone.t] (if count = 4 then Graveyard else Battlefield) spell.zone)
;;

let%test_unit "CR 119.4, 603.2c and 903.8. Liesa's third cast has two life payments" =
  let module Cz = Commander_zones_test in
  let t, liesa = Cz.setup () in
  let return_to_command () =
    I.set_phase t ~active:Seat_0 Precombat_main;
    ignore (Cz.remove t liesa "Cyclonic Rift" U 2 : Cr_object.t);
    Cz.owner_choice t liesa ~before:Battlefield ~alternative:"Put into hand";
    Cz.answer t ~return:true;
    settle t;
    [%test_eq: Zone.t] Command liesa.zone;
    I.set_phase t ~active:Seat_1 Precombat_main
  in
  return_to_command ();
  Cz.cast_liesa t liesa;
  [%test_eq: int] 38 (I.life t Seat_1);
  return_to_command ();
  let vilis = I.put_on_battlefield t ~owner:Seat_1 (card "Vilis, Broker of Blood") in
  I.add_mana t Seat_1 (Color W) 3;
  I.add_mana t Seat_1 (Color B) 2;
  I.set_life t Seat_1 3;
  assert (Option.is_none (cast_index (priority t Seat_1) liesa));
  [%test_eq: int] 2 (I.commander_casts t Seat_1);
  I.set_life t Seat_1 38;
  I.set_phase t ~active:Seat_1 Precombat_main;
  cast t Seat_1 liesa;
  [%test_eq: int] 3 (I.commander_casts t Seat_1);
  [%test_eq: int] 34 (I.life t Seat_1);
  let payments =
    Cr_engine.events t
    |> List.filter_map ~f:(fun (event : Event.t) ->
      match event.payload with
      | Life_changed { seat = Seat_1; old_life; new_life; cause = Life_payment; _ } ->
        Some (old_life - new_life)
      | _ -> None)
  in
  [%test_eq: int list] [ 2; 2; 2 ] payments;
  Cr_rules_test.order_triggers t Seat_1 2;
  [%test_eq: int]
    2
    (List.count (I.stack_entries t) ~f:(fun item ->
       Ids.Card_instance_id.equal item.source_card_id vilis.id));
  let before = List.length (I.hand t Seat_1) in
  settle t;
  [%test_eq: int] (before + 4) (List.length (I.hand t Seat_1))
;;

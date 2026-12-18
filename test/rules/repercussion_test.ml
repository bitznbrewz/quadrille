open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test
module C = Combat_assignment_test

let label = "Repercussion redirect"
let put t owner name = I.put_on_battlefield t ~owner (from_catalog name)
let enchant t = put t Seat_2 "Repercussion"
let hand t name = I.put_in_hand t ~owner:Seat_0 (from_catalog name)
let target (o : Cr_object.t) = Action.Target.Permanent o.id
let life t = List.map Seat.all ~f:(I.life t)

let pending t =
  match until t (fun () -> List.equal String.equal [ label ] (I.stack_labels t)) with
  | Seat_0, Priority _ ->
    let trigger = List.hd_exn (I.stack_entries t) in
    [%test_eq: Action.Target.t option] None trigger.target
  | _ -> failwith "Expected one untargeted Repercussion trigger"
;;

let hit t victim =
  I.add_mana t Seat_0 (Color R) 1;
  cast t Seat_0 (hand t "Lightning Bolt") ~target:(target victim);
  pending t
;;

let%test_unit "CR 510.2 and 700.1. Two blockers damage one creature in one event" =
  List.iter [ false; true ] ~f:(fun reverse ->
    let t = engine () in
    ignore (enchant t : Cr_object.t);
    let a = C.put t Seat_0 0 5 "Attacker" in
    let blockers = List.map [ 1; 2 ] ~f:(fun power -> C.put t Seat_1 power 4 "Guard") in
    C.declare t [ (a, if reverse then List.rev blockers else blockers) ];
    C.at_priority t Combat_damage;
    [%test_eq: int] 3 a.damage_marked;
    [%test_eq: string list] [ label ] (I.stack_labels t);
    settle t;
    [%test_eq: int list] [ 37; 40; 40; 40 ] (life t))
;;

let%test_unit "CR 603.2c. Two damaged creatures still cause two triggers" =
  let t = engine () in
  ignore (enchant t : Cr_object.t);
  let a = C.put t Seat_0 2 5 "Attacker" in
  let b = C.put t Seat_1 0 5 "Guard"
  and c = C.put t Seat_1 0 5 "Guard" in
  C.declare t [ a, [ b; c ] ];
  ignore (C.assignment t : Action.Prompt_kind.t * int);
  A.choose t [ "1" ];
  [%test_eq: int * int] (1, 1) (b.damage_marked, c.damage_marked);
  Cr_rules_test.order_triggers t Seat_2 2;
  C.at_priority t Combat_damage;
  [%test_eq: string list] [ label; label ] (I.stack_labels t);
  settle t;
  [%test_eq: int] 38 (I.life t Seat_1)
;;

let%test_unit "CR 510.4. First strike and regular damage are separate events" =
  let t = engine () in
  ignore (enchant t : Cr_object.t);
  let a = C.put t Seat_0 0 5 "Attacker" in
  let b = C.put t Seat_1 ~keywords:[ First_strike ] 1 3 "Early"
  and c = C.put t Seat_1 2 4 "Late" in
  C.declare t [ a, [ b; c ] ];
  List.iter [ 1; 3 ] ~f:(fun damage ->
    pending t;
    [%test_eq: int] damage a.damage_marked;
    settle t;
    [%test_eq: int] (40 - damage) (I.life t Seat_0))
;;

let%test_unit "CR 120.7. Ghyrson still sees each source dealing one simultaneously" =
  let t = engine () in
  ignore (enchant t : Cr_object.t);
  ignore (put t Seat_1 "Ghyrson Starn, Kelermorph" : Cr_object.t);
  let a = C.put t Seat_0 0 8 "Attacker" in
  let guards = List.init 2 ~f:(fun _ -> C.put t Seat_1 1 3 "Guard") in
  C.declare t [ a, guards ];
  ignore (C.damage t : Seat.t * Action.Prompt_kind.t);
  Cr_rules_test.order_triggers t Seat_1 2;
  C.at_priority t Combat_damage;
  [%test_eq: string list]
    [ label; "Three Autostubs (+2 dmg)"; "Three Autostubs (+2 dmg)" ]
    (I.stack_labels t);
  settle t;
  [%test_eq: int * int] (6, 34) (a.damage_marked, I.life t Seat_0)
;;

let%test_unit "CR 700.1. Separate damage instructions do not merge during resolution" =
  let name = "Two hits" in
  let def =
    { (Cr_card_dsl.Card_def.default ~name ~coverage:Full) with
      spell =
        Resolve
          (Core (Sequence [ Deal_damage (Target (`Creature Object_filter.Any), Const 1)
             ; Deal_damage (Target (`Creature Object_filter.Any), Const 2)
             ]))
    }
  in
  let t = engine ~extra_defs:(String.Map.singleton name def) () in
  ignore (enchant t : Cr_object.t);
  let victim = C.put t Seat_1 1 5 "Victim" in
  let spell =
    I.put_in_hand t ~owner:Seat_0 (Cr_rules_test.mk_card ~types:[ Instant ] name)
  in
  cast t Seat_0 ~target:(target victim) spell;
  ignore (until t (fun () -> false) : Seat.t * Action.Prompt_kind.t);
  Cr_rules_test.order_triggers t Seat_2 2;
  ignore (priority t Seat_0 : Action.Legal_choice.t list);
  [%test_eq: string list] [ label; label ] (I.stack_labels t);
  settle t;
  [%test_eq: int] 37 (I.life t Seat_1)
;;

let donate t zedruu =
  A.activate t ~target:(target zedruu) zedruu "Donate";
  A.choose t [ Seat.to_string Seat_1 ];
  pending t;
  [%test_eq: Seat.t] Seat_1 zedruu.controller
;;

let redirect_after_donation exit =
  let name = "Blink" in
  let def =
    { (Cr_card_dsl.Card_def.default ~name ~coverage:Full) with
      spell = Resolve (Core (Move_object (Flicker (`Permanent Object_filter.Any))))
    }
  in
  let t = engine ~extra_defs:(String.Map.singleton name def) () in
  ignore (enchant t : Cr_object.t);
  let z = put t Seat_0 "Zedruu the Greathearted" in
  let blink =
    I.put_in_hand t ~owner:Seat_0 (Cr_rules_test.mk_card ~types:[ Instant ] name)
  in
  let rift = hand t "Cyclonic Rift" in
  List.iter [ Card.Color.U; U; U; R; W ] ~f:(fun c -> I.add_mana t Seat_0 (Color c) 1);
  hit t z;
  donate t z;
  let stamp = z.timestamp in
  (match exit with
   | `Stay -> ()
   | `Blink ->
     cast t Seat_0 ~target:(target z) blink;
     pending t;
     assert (not (Timestamp.equal stamp z.timestamp));
     [%test_eq: Seat.t] Seat_0 z.controller
   | `Bounce ->
     cast t Seat_0 ~target:(target z) rift;
     pending t;
     [%test_eq: Zone.t] Hand z.zone);
  settle t;
  [%test_eq: int list] [ 40; 37; 40; 40 ] (life t)
;;

let%test_unit "CR 608.2h. The controller at resolution takes the damage" =
  redirect_after_donation `Stay
;;

let%test_unit "CR 400.7. The returned creature's controller cannot inherit the damage" =
  redirect_after_donation `Blink
;;

let%test_unit "CR 608.2h. Use the last controller when the creature returns to hand" =
  redirect_after_donation `Bounce
;;

let%test_unit "CR 704.5g. A creature dying before trigger placement still sends damage \
               to its last controller"
  =
  let t = engine () in
  ignore (enchant t : Cr_object.t);
  let bear =
    I.put_on_battlefield t ~owner:Seat_0 ~controller:Seat_1 (from_catalog "Grizzly Bears")
  in
  hit t bear;
  [%test_eq: Zone.t] Graveyard bear.zone;
  settle t;
  [%test_eq: int list] [ 40; 37; 40; 40 ] (life t)
;;

let%test_unit "CR 113.7a. Repercussion can leave before resolving" =
  let t = engine () in
  let e = enchant t in
  let victim = put t Seat_1 "Wall of Omens" in
  let rift = hand t "Cyclonic Rift" in
  I.add_mana t Seat_0 (Color U) 2;
  hit t victim;
  cast t Seat_0 ~target:(target e) rift;
  pending t;
  [%test_eq: Zone.t] Hand e.zone;
  settle t;
  [%test_eq: int list] [ 40; 37; 40; 40 ] (life t)
;;

let%test_unit "CR 615.6. Prevented combat damage causes no redirect" =
  let t = engine () in
  ignore (enchant t : Cr_object.t);
  let a = C.put t Seat_0 0 5 "Khârn the Betrayer" in
  C.declare t [ a, [ C.put t Seat_1 2 4 "Guard"; C.put t Seat_1 1 4 "Guard" ] ];
  Combat_prevention_test.donate t ~chooser:Seat_0 ~recipient:Seat_1;
  C.at_priority t Combat_damage;
  [%test_eq: int] 0 a.damage_marked;
  [%test_eq: string list] [ "Khârn Sigil of Corruption" ] (I.stack_labels t)
;;

let%test_unit "An unrelated creature-damage trigger cannot acquire an unannounced target" =
  let name = "Untargeted trigger" in
  let original = List.hd_exn (Cr_card_dsl.lookup (from_catalog "Repercussion")).triggers in
  let tr =
    { original with
      label = name
    ; body = Core (Deal_damage (Affected_player, Const 1))
    ; once_per_turn = true
    }
  in
  let def = { (Cr_card_dsl.Card_def.default ~name ~coverage:Full) with triggers = [ tr ] } in
  let t = engine ~extra_defs:(String.Map.singleton name def) () in
  ignore (A.put t (Cr_rules_test.mk_card ~types:[ Enchantment ] name) : Cr_object.t);
  let z = put t Seat_0 "Zedruu the Greathearted" in
  I.add_mana t Seat_0 (Color R) 1;
  cast t Seat_0 (hand t "Lightning Bolt") ~target:(target z);
  settle t;
  [%test_eq: Zone.t] Battlefield z.zone;
  [%test_eq: int] 3 z.damage_marked;
  [%test_eq: int] 39 (I.life t Seat_0)
;;

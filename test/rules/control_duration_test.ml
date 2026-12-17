open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let play t ?target o =
  cast ?target t Seat_0 o;
  settle t
;;

let projected_sick t (o : Cr_object.t) =
  let v = Cr_engine.project_for_seat t Seat_1 in
  let p =
    List.find_exn v.battlefield ~f:(fun p ->
      Ids.Card_instance_id.equal p.instance_id o.id)
  in
  p.summoning_sick
;;

let attack t (o : Cr_object.t) ~allowed =
  (* An older creature keeps the declaration open even if this attack is illegal. *)
  let other = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Grizzly Bears") in
  I.set_phase t ~active:Seat_0 Declare_attackers;
  let eligible =
    match decision t with
    | Seat_0, Declare_attackers { eligible_attackers; _ } -> eligible_attackers
    | _ -> failwith "Missing attack declaration"
  in
  let declare id = Action.Declare_attackers [ { attacker = id; defender = Seat_1 } ] in
  assert (List.mem eligible other.id ~equal:Ids.Card_instance_id.equal);
  [%test_eq: bool] allowed (List.mem eligible o.id ~equal:Ids.Card_instance_id.equal);
  if allowed
  then act t Seat_0 (declare o.id)
  else (
    assert (Result.is_error (Cr_engine.apply_action t Seat_0 (declare o.id)));
    assert (not o.tapped);
    act t Seat_0 (declare other.id));
  assert (Bool.equal allowed o.tapped);
  I.check_hidden_info_invariant t
;;

let%test_unit "CR 302.6, 702.10b. Losing haste before or after entry prevents an attack" =
  List.iter [ "Giant Solifuge"; "Boros Swiftblade" ] ~f:(fun name ->
    List.iter [ `None; `Before; `After; `Removed ] ~f:(fun when_dress ->
      let t = engine () in
      let hand label = I.put_in_hand t ~owner:Seat_0 (from_catalog label) in
      let creature = hand name
      and dress = hand "Dress Down"
      and bounce = hand "Boomerang" in
      List.iter [ Card.Color.R; W; U ] ~f:(fun color ->
        I.add_mana t Seat_0 (Color color) 6);
      if Poly.equal when_dress `Before then play t dress;
      play t creature;
      if Poly.equal when_dress `After || Poly.equal when_dress `Removed then play t dress;
      if Poly.equal when_dress `Removed then play t bounce ~target:(Permanent dress.id);
      let allowed =
        String.equal name "Giant Solifuge" && not (Zone.equal dress.zone Battlefield)
      in
      attack t creature ~allowed;
      [%test_eq: bool] (not allowed) (projected_sick t creature)))
;;

let%test_unit "CR 302.6. An Insect token needs its haste throughout declaration" =
  List.iter [ true; false ] ~f:(fun remove ->
    let t = engine ~phase:Upkeep () in
    ignore
      (I.put_on_battlefield t ~owner:Seat_0 (from_catalog "The Locust God") : Cr_object.t);
    let dress = I.put_in_hand t ~owner:Seat_0 (from_catalog "Dress Down") in
    Combat_assignment_test.at_priority t Precombat_main;
    let insect = List.find_exn (I.battlefield t) ~f:(fun o -> o.is_token) in
    if remove
    then (
      I.add_mana t Seat_0 (Color U) 2;
      I.set_phase t ~active:Seat_0 Precombat_main;
      play t dress);
    attack t insect ~allowed:(not remove))
;;

let%test_unit "CR 302.6, 702.10c. An animated new mana rock needs haste to pay a tap cost"
  =
  List.iter [ `Rock; `Animated; `Haste; `Next_turn ] ~f:(fun kind ->
    let t = engine () in
    let ring = I.put_in_hand t ~owner:Seat_0 (from_catalog "Sol Ring") in
    let spell =
      I.put_in_hand
        t
        ~owner:Seat_0
        (Cr_rules_test.mk_card ~generic:2 ~types:[ Instant ] "Two")
    in
    I.add_mana t Seat_0 Colorless 1;
    play t ring;
    assert (not (projected_sick t ring));
    if Poly.equal kind `Next_turn
    then (
      I.set_phase t ~active:Seat_0 Untap;
      Combat_assignment_test.at_priority t Precombat_main);
    let modify i modification =
      I.add_continuous_effect
        t
        { id = 3026 + i
        ; source_id = None
        ; source_controller = Seat_0
        ; timestamp = 3026 + i
        ; duration = Until_end_of_turn
        ; filter = Specific ring.id
        ; modification
        ; from_static_ability = false
        }
    in
    if not (Poly.equal kind `Rock)
    then (
      modify 0 (Add_type Creature);
      modify 1 (Set_base_pt (2, 2)));
    if Poly.equal kind `Haste then modify 2 (Add_keyword Haste);
    I.set_phase t ~active:Seat_0 Precombat_main;
    let allowed = not (Poly.equal kind `Animated) in
    [%test_eq: bool] allowed (Option.is_some (cast_index (priority t Seat_0) spell));
    [%test_eq: bool] (not allowed) (projected_sick t ring);
    if allowed then play t spell;
    assert (Bool.equal ring.tapped allowed))
;;

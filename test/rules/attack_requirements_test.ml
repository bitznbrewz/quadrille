open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let put ?(owner = Seat.Seat_0) t name = I.put_on_battlefield t ~owner (from_catalog name)

let prompt t seat =
  I.set_phase t ~active:seat Declare_attackers;
  match decision t with
  | actual, (Declare_attackers _ as p) when Seat.equal seat actual -> p
  | _ -> failwith "Missing attacker declaration"
;;

let attack (o : Cr_object.t) defender =
  Action.Declare_attackers [ { attacker = o.id; defender } ]
;;

let reject t p action =
  assert (Result.is_error (Cr_engine.apply_action t Seat_0 action));
  [%test_eq: Seat.t * Action.Prompt_kind.t] (Seat_0, p) (decision t);
  assert (List.is_empty (I.combat_attackers t));
  assert (
    not
      (List.exists (Cr_engine.events t) ~f:(fun e ->
         match e.payload with
         | Combat_declared { attacker_seat = Seat_0; _ } -> true
         | _ -> false)))
;;

let%test_unit "CR 508.1d, 734.1. Repeated illegal declarations never select a defender" =
  List.iter [ false; true ] ~f:(fun use_fallback ->
    let t = engine () in
    let ruric = put t "Ruric Thar, the Unbowed" in
    let p = prompt t Seat_0 in
    let fallback = Cr_engine.fallback_action t p in
    [%test_eq: Action.t] (attack ruric Seat_1) fallback;
    for _ = 1 to 6 do
      reject t p (Declare_attackers []);
      assert (not ruric.tapped)
    done;
    let defender = if use_fallback then Seat.Seat_1 else Seat_3 in
    act t Seat_0 (if use_fallback then fallback else attack ruric defender);
    [%test_eq: (Ids.Card_instance_id.t * Seat.t) list]
      [ ruric.id, defender ]
      (I.combat_attackers t);
    I.check_hidden_info_invariant t)
;;

let goad t owner =
  let name = "Nelly Borca, Impulsive Accuser" in
  let nelly =
    match
      List.find (I.battlefield t) ~f:(fun o ->
        Seat.equal o.controller owner && String.equal (Cr_object.physical_name o) name)
    with
    | Some o -> o
    | None -> put ~owner t name
  in
  ignore (prompt t owner : Action.Prompt_kind.t);
  act t owner (attack nelly Seat_0);
  (match until t (fun () -> false) with
   | seat, Choose_options { options; _ } ->
     [%test_eq: Seat.t] owner seat;
     let index =
       List.find_mapi_exn options ~f:(fun i label ->
         Option.some_if (String.is_substring label ~substring:"Shivan Dragon") i)
     in
     act t seat (Choose_option_indices [ index ])
   | _ -> failwith "Expected Nelly Borca's trigger target");
  settle t
;;

let%test_unit "CR 701.15b–d. Two distinct goaders must both be avoided if possible" =
  List.iter
    [ [ Seat.Seat_1; Seat_2 ]; [ Seat_2; Seat_1 ]; [ Seat_1; Seat_2; Seat_1 ] ]
    ~f:(fun goaders ->
      let t = engine () in
      let dragon = put t "Shivan Dragon" in
      List.iter goaders ~f:(goad t);
      let p = prompt t Seat_0 in
      reject t p (Declare_attackers []);
      reject t p (attack dragon Seat_1);
      reject t p (attack dragon Seat_2);
      [%test_eq: Action.t] (attack dragon Seat_3) (Cr_engine.fallback_action t p);
      act t Seat_0 (attack dragon Seat_3);
      assert dragon.tapped)
;;

let%test_unit "CR 508.1d, 701.15c. If every opponent goaded it, any player ties, but a \
               walker does not"
  =
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun defender ->
    let t = engine () in
    let dragon = put t "Shivan Dragon" in
    List.iter [ Seat.Seat_1; Seat_2; Seat_3; Seat_1 ] ~f:(goad t);
    ignore (Attack_tax_test.walker t defender : Cr_object.t);
    let p = prompt t Seat_0 in
    reject t p (Declare_attackers []);
    act t Seat_0 (attack dragon defender);
    ignore (priority t Seat_0 : Action.Legal_choice.t list);
    assert dragon.tapped)
;;

let%test_unit "CR 508.1d. A free walker can force the attack but never the player's tax" =
  List.iter [ false; true ] ~f:(fun paid ->
    let t = engine () in
    let dragon = put t "Shivan Dragon" in
    goad t Seat_1;
    List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun owner ->
      Attack_tax_test.tax t ~owner "Ghostly Prison");
    let tez = Attack_tax_test.walker t Seat_1 in
    if paid then Attack_tax_test.mana t 2;
    let p = prompt t Seat_0 in
    reject t p (Declare_attackers []);
    let fallback = Cr_engine.fallback_action t p in
    [%test_eq: Action.t] (attack dragon Seat_1) fallback;
    act t Seat_0 fallback;
    Attack_tax_test.expect_targets
      t
      (Attack_tax_test.walker_name :: (if paid then [ Seat.to_string Seat_1 ] else []));
    act t Seat_0 (Choose_option_indices [ (if paid then 1 else 0) ]);
    assert dragon.tapped;
    [%test_eq: int] 0 (Attack_tax_test.pool t);
    (match until t (fun () -> Phase.equal (I.phase t) Combat_damage) with
     | Seat_0, Priority _ -> ()
     | _ -> failwith "Unexpected combat choice");
    [%test_eq: int] (if paid then 8 else 3) (Cr_object.counter_count tez Loyalty);
    [%test_eq: int] (if paid then 35 else 40) (I.life t Seat_1))
;;

let%test_unit "CR 701.15a. The first goader's next turn leaves only the second \
               requirement"
  =
  let t = engine () in
  let dragon = put t "Shivan Dragon" in
  goad t Seat_1;
  goad t Seat_2;
  I.set_phase t ~active:Seat_1 Untap;
  ignore
    (until t (fun () -> Phase.equal (I.phase t) Upkeep) : Seat.t * Action.Prompt_kind.t);
  let p = prompt t Seat_0 in
  reject t p (attack dragon Seat_2);
  act t Seat_0 (attack dragon Seat_1);
  assert dragon.tapped
;;

let%test_unit "CR 701.15, 701.60. Nelly only goads suspected permanents that are \
               currently creatures"
  =
  let t = engine () in
  let dragon = put t "Shivan Dragon" in
  goad t Seat_1;
  I.set_phase t ~active:Seat_0 Precombat_main;
  let moon = I.put_in_hand t ~owner:Seat_0 (from_catalog "Imprisoned in the Moon") in
  I.add_mana t Seat_0 (Color U) 3;
  cast t Seat_0 moon ~target:(Permanent dragon.id);
  settle t;
  let next = put t "Shivan Dragon" in
  goad t Seat_2;
  assert (dragon.suspected && next.suspected);
  [%test_eq: Seat.Set.t] (Seat.Set.singleton Seat_1) dragon.goaded_by;
  [%test_eq: Seat.Set.t] (Seat.Set.singleton Seat_2) next.goaded_by
;;

let%test_unit "CR 701.15b. Removing abilities does not end an existing goad" =
  let t = engine () in
  let dragon = put t "Shivan Dragon" in
  goad t Seat_1;
  I.set_phase t ~active:Seat_0 Precombat_main;
  let dress = I.put_in_hand t ~owner:Seat_0 (from_catalog "Dress Down") in
  I.add_mana t Seat_0 (Color U) 2;
  cast t Seat_0 dress;
  settle t;
  let p = prompt t Seat_0 in
  reject t p (attack dragon Seat_1);
  act t Seat_0 (attack dragon Seat_3);
  assert dragon.tapped
;;

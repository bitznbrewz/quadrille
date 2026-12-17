open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module E = Evaluated_characteristics

let activate = Cr_rules_test.Activation_test.activate
let eval t (o : Cr_object.t) = I.evaluated_object t o.id |> Option.value_exn
let target (o : Cr_object.t) = Action.Target.Permanent o.id
let hand t name = I.put_in_hand t ~owner:Seat_0 (from_catalog name)
let loyalty obj = Cr_object.counter_count obj Loyalty

let game ?extra_defs () =
  let t = engine ?extra_defs () in
  I.add_mana t Seat_0 Colorless 20;
  List.iter [ Card.Color.W; U; B; R ] ~f:(fun c -> I.add_mana t Seat_0 (Color c) 4);
  t
;;

let play t ?target spell =
  cast t Seat_0 ?target spell;
  settle t
;;

let cast_tezzeret t =
  let w = I.put_in_hand t ~owner:Seat_0 (card "Tezzeret, Master of the Bridge") in
  play t w;
  [%test_eq: int] 5 (loyalty w);
  w
;;

let nahiri t =
  let w = I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Nahiri, the Lithomancer") in
  Cr_object.add_counters w Loyalty 3;
  w
;;

(* Imprisoned in the Moon — 339a7418-9a29-4eae-a3c2-ea590d175936. *)
let%test_unit "CR 115.4, 205.1a. Replacing the type removes both Bolt and walker targets \
               until the Aura leaves"
  =
  let t = game () in
  let moon = hand t "Imprisoned in the Moon" in
  let gift = hand t "Generous Gift" in
  let bolt = hand t "Lightning Bolt" in
  let fell = hand t "Fell the Profane" in
  let w = cast_tezzeret t in
  let check offered =
    let choices = priority t Seat_0 in
    List.iter [ bolt; fell ] ~f:(fun spell ->
      [%test_eq: bool]
        offered
        (Option.is_some (cast_index ~target:(target w) choices spell)))
  in
  check true;
  play t moon ~target:(target w);
  [%test_eq: Card.Card_type.t list] [ Land ] (eval t w).types;
  check false;
  play t gift ~target:(target moon);
  check true;
  play t bolt ~target:(target w);
  [%test_eq: int] 2 (loyalty w);
  [%test_eq: int] 0 w.damage_marked
;;

let%test_unit "CR 704.5i. Zero loyalty matters only when the planeswalker type returns" =
  let t = game () in
  let moon = hand t "Imprisoned in the Moon" in
  let gift = hand t "Generous Gift" in
  let w = cast_tezzeret t in
  play t moon ~target:(target w);
  ignore (Cr_object.remove_counters w Loyalty 5 : int);
  I.set_phase t ~active:Seat_0 Precombat_main;
  I.run_sbas_and_flush_triggers t;
  [%test_eq: Zone.t] Battlefield w.zone;
  play t gift ~target:(target moon);
  [%test_eq: Zone.t] Graveyard w.zone
;;

let%test_unit "End the Festivities ignores a walker that is only a land" =
  let t = game () in
  let w = nahiri t in
  let moon = hand t "Imprisoned in the Moon" in
  let gift = hand t "Generous Gift" in
  let burn = hand t "End the Festivities" in
  let again = hand t "End the Festivities" in
  play t moon ~target:(target w);
  play t burn;
  [%test_eq: int] 3 (loyalty w);
  play t gift ~target:(target moon);
  play t again;
  [%test_eq: int] 2 (loyalty w)
;;

let%test_unit "Sheoldred's Edict ignores the former planeswalker" =
  let t = game () in
  let w = nahiri t in
  let moon = hand t "Imprisoned in the Moon" in
  let edict = hand t "Sheoldred's Edict" in
  play t moon ~target:(target w);
  cast t Seat_0 edict;
  Cr_rules_test.Activation_test.choose t [ "sacrifices a planeswalker" ];
  settle t;
  [%test_eq: Zone.t] Battlefield w.zone
;;

let grant_flash t =
  let heliod = I.put_on_battlefield t ~owner:Seat_0 (card "Heliod, the Radiant Dawn") in
  activate t heliod "Transform";
  settle t
;;

let%test_unit "CR 608.2b. Imprisoned in the Moon in response makes Bolt's only target \
               illegal"
  =
  let t = game () in
  let w = nahiri t in
  let moon = hand t "Imprisoned in the Moon" in
  let bolt = hand t "Lightning Bolt" in
  grant_flash t;
  cast t Seat_0 bolt ~target:(target w);
  play t moon ~target:(target w);
  assert (Spell_target_test.fizzled t "Lightning Bolt");
  [%test_eq: Zone.t] Graveyard bolt.zone;
  [%test_eq: Zone.t] Battlefield w.zone;
  [%test_eq: int] 3 (loyalty w)
;;

let%test_unit "CR 508.1b, 506.4c. A land cannot be attacked as a walker or regain an \
               attacker"
  =
  List.iter [ false; true ] ~f:(fun during ->
    let t = game () in
    let w = nahiri t in
    let bear = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Grizzly Bears") in
    let moon = hand t "Imprisoned in the Moon" in
    let gift = hand t "Generous Gift" in
    if during then grant_flash t else play t moon ~target:(target w);
    I.set_phase t ~active:Seat_0 Declare_attackers;
    (match decision t with
     | Seat_0, Declare_attackers _ -> ()
     | _ -> failwith "Expected attackers");
    act t Seat_0 (Declare_attackers [ { attacker = bear.id; defender = Seat_1 } ]);
    if during
    then (
      Cr_rules_test.Activation_test.choose t [ "Nahiri" ];
      play t moon ~target:(target w);
      play t gift ~target:(target moon));
    (match until t (fun () -> Phase.equal (I.phase t) Combat_damage) with
     | Seat_0, Priority _ -> ()
     | _ -> failwith "Unexpected combat decision");
    [%test_eq: int] 3 (loyalty w);
    [%test_eq: int] (if during then 40 else 38) (I.life t Seat_1))
;;

(* Tezzeret — d097991c-41df-47de-a439-57a0693b9581. Liquimetal Torque —
   b7d4b7dd-fbb1-4ca3-875f-ef13a95e66ad. *)
let%test_unit "CR 205.1b, 608.2h. Torque adds Artifact to Tezzeret in response to his +2" =
  List.iter [ false; true ] ~f:(fun add_artifact ->
    let t = game () in
    let torque = hand t "Liquimetal Torque" in
    let bolt = hand t "Lightning Bolt" in
    let w = cast_tezzeret t in
    play t torque;
    assert (not (E.is_artifact (eval t w)));
    activate t w "+2";
    if add_artifact then activate t torque "Make permanent" ~target:(target w);
    settle t;
    let n = if add_artifact then 2 else 1 in
    [%test_eq: bool] add_artifact (E.is_artifact (eval t w));
    [%test_eq: int] (40 + n) (I.life t Seat_0);
    [%test_eq: int] (40 - n) (I.life t Seat_1);
    [%test_eq: int] 7 (loyalty w);
    play t bolt ~target:(target w);
    [%test_eq: int] 4 (loyalty w);
    [%test_eq: int] 0 w.damage_marked;
    I.set_phase t ~active:Seat_0 End_step;
    ignore
      (until t (fun () -> Seat.equal (I.active_seat t) Seat_1)
       : Seat.t * Action.Prompt_kind.t);
    assert (not (E.is_artifact (eval t w))))
;;

let%test_unit "CR 120.3c,e. A creature planeswalker has both damage results" =
  let name = "Animated walker" in
  let def =
    { (Cr_card_dsl.Card_def.default ~name ~coverage:Full) with is_planeswalker = true }
  in
  let t = game ~extra_defs:(String.Map.singleton name def) () in
  let w =
    I.put_on_battlefield t ~owner:Seat_0 (Cr_rules_test.mk_card ~types:[ Artifact ] name)
  in
  Cr_object.add_counters w Loyalty 5;
  List.iteri
    [ Cr_layers.Modification.Set_base_pt (4, 4); Add_type Creature ]
    ~f:(fun i modification ->
      I.add_continuous_effect
        t
        { id = 1203 + i
        ; source_id = None
        ; source_controller = Seat_0
        ; timestamp = 1203 + i
        ; duration = Until_end_of_turn
        ; filter = Specific w.id
        ; modification
        ; from_static_ability = false
        });
  play t (hand t "Lightning Bolt") ~target:(target w);
  [%test_eq: int] 3 w.damage_marked;
  [%test_eq: int] 2 (loyalty w);
  assert (not (E.is_artifact (eval t w)))
;;

let tezzeret t catalog =
  let name = "Tezzeret, Master of the Bridge" in
  I.put_in_hand t ~owner:Seat_0 (if catalog then from_catalog name else card name)
;;

let%test_unit "CR 205, 702.8. Liberator cannot flash in a colored planeswalker" =
  List.iter [ false; true ] ~f:(fun catalog ->
    let t = game () in
    ignore
      (I.put_on_battlefield
         t
         ~owner:Seat_0
         (from_catalog "Liberator, Urza's Battlethopter")
       : Cr_object.t);
    let tez = tezzeret t catalog in
    let torque = hand t "Liquimetal Torque" in
    let cre = hand t "Baleful Strix" in
    I.set_phase t ~active:Seat_0 End_step;
    let offers = priority t Seat_0 in
    assert (Option.is_some (cast_index offers torque));
    assert (Option.is_some (cast_index offers cre));
    assert (Option.is_none (cast_index offers tez));
    I.set_phase t ~active:Seat_0 Precombat_main;
    play t tez;
    [%test_eq: int] 5 (loyalty tez))
;;

let%test_unit "CR 702.126. Inspiring Statuary lets artifacts improvise for Tezzeret" =
  List.iter [ false; true ] ~f:(fun catalog ->
    let t = engine () in
    let cards =
      List.map
        [ "Inspiring Statuary"
        ; "Basilisk Collar"
        ; "Swiftfoot Boots"
        ; "Lightning Greaves"
        ]
        ~f:(fun name -> I.put_on_battlefield t ~owner:Seat_0 (from_catalog name))
    in
    let tez = tezzeret t catalog in
    let torque = hand t "Liquimetal Torque" in
    I.add_mana t Seat_0 (Color U) 1;
    I.add_mana t Seat_0 (Color B) 1;
    play t tez;
    assert (List.for_all cards ~f:(fun card -> card.tapped));
    assert (Option.is_none (cast_index (priority t Seat_0) torque)))
;;

let%test_unit "CR 608.2c. Tectonic Hazard omits planeswalkers, End the Festivities \
               includes them"
  =
  List.iter
    [ "Tectonic Hazard", 39, 3; "End the Festivities", 39, 2; "Blazing Volley", 40, 3 ]
    ~f:(fun (spell, life, counters) ->
      let t = game () in
      let walker = nahiri t in
      let bear owner controller =
        I.put_on_battlefield t ~owner ~controller (from_catalog "Grizzly Bears")
      in
      let stolen = bear Seat_0 Seat_2
      and borrowed = bear Seat_3 Seat_0 in
      play t (hand t spell);
      [%test_eq: int] 40 (I.life t Seat_0);
      List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun s ->
        [%test_eq: int] life (I.life t s));
      [%test_eq: int] 1 stolen.damage_marked;
      [%test_eq: int] 0 borrowed.damage_marked;
      [%test_eq: int] counters (loyalty walker))
;;

let%test_unit "End the Festivities names planeswalkers in the report only when present \
               among recipients"
  =
  List.iter [ false; true ] ~f:(fun present ->
    let t = game () in
    if present then ignore (nahiri t : Cr_object.t);
    play t (hand t "End the Festivities");
    let summary =
      List.find_map_exn (Cr_engine.events t) ~f:(fun ev ->
        match ev.payload with
        | Stack_resolved { card_name = "End the Festivities"; effect_summary; _ } ->
          Some effect_summary
        | _ -> None)
    in
    [%test_eq: string]
      ("Dealt 1 damage to each opponent and their creatures"
       ^ if present then " and planeswalkers" else "")
      summary)
;;

open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test
module E = Evaluated_characteristics

let hand t name = I.put_in_hand t ~owner:Seat_0 (from_catalog name)
let eval t (o : Cr_object.t) = I.evaluated_object t o.id |> Option.value_exn

let play ?target t spell =
  cast ?target t Seat_0 spell;
  settle t
;;

(* Nelly Borca — 7ef5b2b6-86da-4e4a-9456-dcbb878936c4. *)
let%test_unit "CR 701.60c, 613.1f. Suspect grants two abilities, goad is independent" =
  List.iter [ `Normal; `Dress; `Bounce; `Spell ] ~f:(fun mode ->
    let t = engine () in
    let dragon = Attack_requirements_test.put t "Shivan Dragon" in
    let dress = hand t "Dress Down" in
    let bounce = hand t "Boomerang" in
    let trick = hand t "Untimely Malfunction" in
    I.add_mana t Seat_0 (Color U) 4;
    I.add_mana t Seat_0 (Color R) 2;
    Attack_requirements_test.goad t Seat_1;
    let respond () =
      List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun seat ->
        ignore (priority t seat : Action.Legal_choice.t list);
        pass t seat)
    in
    if Poly.equal mode `Spell
    then (
      respond ();
      cast t Seat_0 trick;
      A.choose t [ "can't block" ];
      A.choose t [ "Shivan Dragon" ];
      settle t);
    if not (Poly.equal mode `Normal)
    then (
      respond ();
      play t dress);
    if Poly.equal mode `Bounce
    then (
      respond ();
      play t bounce ~target:(Permanent dress.id));
    assert dragon.suspected;
    [%test_eq: Seat.Set.t] (Seat.Set.singleton Seat_1) dragon.goaded_by;
    let ev = eval t dragon in
    [%test_eq: bool] (not ev.abilities_removed) (E.has_keyword ev Menace);
    let can_block = Poly.equal mode `Dress in
    [%test_eq: bool] can_block (not ev.cant_block);
    match until t (fun () -> Phase.equal (I.phase t) Declare_blockers) with
    | Seat_0, Declare_blockers { incoming_attackers = [ attacker ]; eligible_blockers } ->
      assert can_block;
      assert (List.mem eligible_blockers dragon.id ~equal:Ids.Card_instance_id.equal);
      act t Seat_0 (Declare_blockers [ { blocker = dragon.id; attacker } ])
    | _, Priority _ -> assert (not can_block)
    | _ -> failwith "Unexpected blocker prompt")
;;

(* Instill Energy — 8695c3c1-fb4b-4429-ae33-ec186f68796b. *)
let%test_unit "CR 302.6, 609.4. Instill Energy permits attacking but not tapping" =
  List.iter [ `Normal; `Before; `After; `Bounce; `Suppress ] ~f:(fun mode ->
    let t = engine () in
    let kwain = hand t "Kwain, Itinerant Meddler" in
    let aura = hand t "Instill Energy" in
    let dress = hand t "Dress Down" in
    let bounce = hand t "Boomerang" in
    I.add_mana t Seat_0 (Color U) 6;
    I.add_mana t Seat_0 (Color W) 1;
    I.add_mana t Seat_0 (Color G) 1;
    play t kwain;
    if Poly.equal mode `Before then play t dress;
    play t aura ~target:(Permanent kwain.id);
    (match mode with
     | `After -> play t dress
     | `Bounce -> play t bounce ~target:(Permanent aura.id)
     | `Suppress ->
       Ability_target_test.give t aura Remove_all_abilities;
       I.set_phase t ~active:Seat_0 Precombat_main
     | `Normal | `Before -> ());
    assert (kwain.summoning_sick && not (E.has_keyword (eval t kwain) Haste));
    assert (Option.is_none (A.find t kwain "Each player"));
    let expected =
      match mode with
      | `Bounce | `Suppress -> false
      | _ -> true
    in
    ignore (Attack_requirements_test.put t "Grizzly Bears" : Cr_object.t);
    I.set_phase t ~active:Seat_0 Declare_attackers;
    match decision t with
    | Seat_0, Declare_attackers { eligible_attackers; _ } ->
      [%test_eq: bool]
        expected
        (List.mem eligible_attackers kwain.id ~equal:Ids.Card_instance_id.equal);
      [%test_eq: bool]
        expected
        (Result.is_ok
           (Cr_engine.apply_action
              t
              Seat_0
              (Attack_requirements_test.attack kwain Seat_1)))
    | _ -> failwith "Expected attacker declaration")
;;

(* Reckoner Bankbuster — b6be94dc-7162-4887-b959-3bda709724eb. *)
let%test_unit "CR 111.3–4, 702.122a. Crew bonus comes from the token's printed ability" =
  let module T = Cr_card_dsl.Token_spec in
  let pilot = T.pilot_1_1 in
  List.iter
    [ { pilot with keywords = [] }, false
    ; { pilot with subtypes = [ Creature_type "Bird" ]; keywords = [] }, false
    ; { pilot with name = "Bird Token"; subtypes = [ Creature_type "Bird" ] }, true
    ; pilot, true
    ]
    ~f:(fun (token, bonus) ->
      let token = T.t_of_sexp (T.sexp_of_t token) in
      let spell = Cr_rules_test.mk_card ~types:[ Sorcery ] "Create pilot" in
      let def =
        { (Cr_card_dsl.lookup spell) with
          spell = Resolve (Core (Create_token { who = Controller; tokens = `Batch [ token ]; count = Const 1 }))
        }
      in
      let t = engine ~extra_defs:(String.Map.singleton spell.name def) () in
      let bank = I.put_on_battlefield t ~owner:Seat_0 (card "Reckoner Bankbuster") in
      play t (I.put_in_hand t ~owner:Seat_0 spell);
      let crew = List.find_exn (I.battlefield t) ~f:(fun o -> o.is_token) in
      [%test_eq: int] 1 (E.effective_power (eval t crew));
      [%test_eq: bool] bonus (Option.is_some (A.find t bank "Crew 3"));
      if bonus
      then (
        A.activate t bank "Crew 3";
        A.choose t [ token.name ];
        settle t;
        assert (crew.tapped && E.is_creature (eval t bank))))
;;

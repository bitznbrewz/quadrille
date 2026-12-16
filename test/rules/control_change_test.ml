open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Cr_rules_test
open Activation_test
open Card_mechanic_test

let declare t (attacker : Cr_object.t) =
  attacker.summoning_sick <- false;
  I.set_phase t ~active:Seat_1 Declare_attackers;
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  Cr_engine.apply_action
    t
    Seat_1
    (Declare_attackers [ { attacker = attacker.id; defender = Seat_0 } ])
  |> Result.ok_or_failwith
;;

let block t (attacker : Cr_object.t) (blocker : Cr_object.t) =
  ignore
    (pass_until_phase_or_prompt t ~stop_on:(fun seat prompt ->
       match prompt with
       | Declare_blockers _ -> Seat.equal seat Seat_0
       | _ -> false)
     : Engine_intf.Step_result.t);
  action t (Declare_blockers [ { blocker = blocker.id; attacker = attacker.id } ])
;;

let priority t =
  let phase = I.phase t in
  ignore
    (pass_until_phase_or_prompt t ~stop_on:(fun seat prompt ->
       match prompt with
       | Priority _ -> Seat.equal seat Seat_0 && Phase.equal (I.phase t) phase
       | _ -> false)
     : Engine_intf.Step_result.t)
;;

let offer t (o : Cr_object.t) =
  let spell = Card_choice_test.card t "Harmless Offering" in
  activate t ~target:(Permanent o.id) spell "Harmless";
  choose t [ Seat.to_string Seat_1 ];
  I.resolve_all_stack t;
  assert (Seat.equal (eval t o).controller Seat_1)
;;

let reins t =
  let spell =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card ~types:[ Instant ] ~generic:2 ~colored:[ U; U ] "Reins of Power")
  in
  I.add_mana t Seat_0 (Color U) 2;
  I.add_mana t Seat_0 Colorless 2;
  priority t;
  activate t ~target:(Player Seat_1) spell "Reins";
  I.resolve_all_stack t
;;

let donate t zedruu (o : Cr_object.t) =
  List.iter [ Card.Color.U; R; W ] ~f:(fun c -> I.add_mana t Seat_0 (Color c) 1);
  priority t;
  activate t ~target:(Permanent o.id) zedruu "Donate target";
  choose t [ Seat.to_string Seat_2 ];
  I.resolve_all_stack t;
  assert (Seat.equal (eval t o).controller Seat_2)
;;

let%test_unit "Reins after blocks takes both creatures out of combat until control \
               reverts"
  =
  let t = setup () in
  let attacker =
    I.put_on_battlefield t ~owner:Seat_1 (mk_card ~power:4 ~toughness:4 "Attacker")
  in
  let blocker = creature t "Blocker" 2 in
  declare t attacker;
  block t attacker blocker;
  assert (List.length (I.combat_blockers t) = 1);
  reins t;
  assert (List.is_empty (I.combat_attackers t) && List.is_empty (I.combat_blockers t));
  assert (Seat.equal (eval t attacker).controller Seat_0);
  assert (Seat.equal (eval t blocker).controller Seat_1);
  assert (
    (not attacker.tapped) && Evaluated_characteristics.has_keyword (eval t attacker) Haste);
  advance_to t Combat_damage;
  assert (attacker.damage_marked = 0 && blocker.damage_marked = 0 && I.life t Seat_0 = 40);
  advance_to t Upkeep;
  assert (
    Seat.equal (eval t attacker).controller Seat_1
    && Seat.equal attacker.controller Seat_1);
  assert (
    Seat.equal (eval t blocker).controller Seat_0 && Seat.equal blocker.controller Seat_0);
  assert (not (Evaluated_characteristics.has_keyword (eval t attacker) Haste))
;;

let%test_unit "Ending overlapping grants restores the previous grant, then the entry \
               controller"
  =
  let t = setup () in
  let o =
    I.put_on_battlefield
      t
      ~owner:Seat_3
      ~controller:Seat_0
      (mk_card ~power:3 ~toughness:3 "Borrowed")
  in
  offer t o;
  reins t;
  assert (Seat.equal (eval t o).controller Seat_0);
  advance_to t Upkeep;
  assert (Seat.equal (eval t o).controller Seat_1);
  I.set_life t Seat_1 0;
  I.run_sbas_and_flush_triggers t;
  assert (Seat.equal (eval t o).controller Seat_0 && Seat.equal o.controller Seat_0)
;;

let%test_unit "A temporary grant expiring after the default controller has left exiles \
               the card"
  =
  let t = setup () in
  let o =
    I.put_on_battlefield
      t
      ~owner:Seat_3
      ~controller:Seat_1
      (mk_card ~power:3 ~toughness:3 "Borrowed")
  in
  reins t;
  I.set_life t Seat_1 0;
  I.run_sbas_and_flush_triggers t;
  assert (Seat.equal (eval t o).controller Seat_0);
  advance_to t Upkeep;
  assert (Zone.equal o.zone Exile)
;;

let%test_unit "Reins expires while its recipient has phased out the borrowed creature" =
  let t = setup () in
  let o =
    I.put_on_battlefield t ~owner:Seat_1 (mk_card ~power:3 ~toughness:3 "Borrowed")
  in
  reins t;
  let protection =
    I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Instant ] "Teferi's Protection")
  in
  activate t protection "Teferi";
  I.resolve_all_stack t;
  assert o.phased_out;
  advance_to t Upkeep;
  assert o.phased_out;
  I.set_phase t ~active:Seat_0 Untap;
  advance_to t Upkeep;
  assert ((not o.phased_out) && Seat.equal o.controller Seat_1);
  assert (Seat.equal (eval t o).controller Seat_1)
;;

let%test_unit "An eliminated player loses both an owned attacker and a returned gift \
               from combat"
  =
  let t = setup () in
  let gift = creature t "Gift" 4 in
  offer t gift;
  let owned =
    I.put_on_battlefield t ~owner:Seat_1 (mk_card ~power:3 ~toughness:3 "Owned")
  in
  gift.summoning_sick <- false;
  owned.summoning_sick <- false;
  I.set_phase t ~active:Seat_1 Declare_attackers;
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  Cr_engine.apply_action
    t
    Seat_1
    (Declare_attackers
       [ { attacker = gift.id; defender = Seat_0 }
       ; { attacker = owned.id; defender = Seat_0 }
       ])
  |> Result.ok_or_failwith;
  I.set_life t Seat_1 0;
  I.run_sbas_and_flush_triggers t;
  assert (List.is_empty (I.combat_attackers t));
  assert (Seat.equal (eval t gift).controller Seat_0 && Zone.equal owned.zone Outside_game);
  advance_to t Combat_damage;
  assert (I.life t Seat_0 = 40)
;;

let%test_unit "Zedruu donating an attacker stops it damaging the defending player" =
  let t = setup () in
  let zedruu = creature t "Zedruu the Greathearted" 2 in
  let attacker = creature t "Attacker" 3 in
  attacker.summoning_sick <- false;
  I.set_phase t ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  action t (Declare_attackers [ { attacker = attacker.id; defender = Seat_1 } ]);
  donate t zedruu attacker;
  assert (List.is_empty (I.combat_attackers t));
  advance_to t Combat_damage;
  assert (I.life t Seat_1 = 40)
;;

let%test_unit "Seed 79023 pattern — donation between damage steps keeps both combatants \
               alive"
  =
  let t = setup () in
  let zedruu = creature t "Zedruu the Greathearted" 2 in
  let attacker = creature t "Donated attacker" 3 in
  let early = put t (mk_card ~power:1 ~toughness:1 ~keywords:[ First_strike ] "Scout") in
  let blocker =
    I.put_on_battlefield t ~owner:Seat_1 (mk_card ~power:3 ~toughness:3 "Blocker")
  in
  List.iter [ "Island"; "Plains"; "Mountain" ] ~f:(fun name ->
    ignore (put t (mk_card ~types:[ Land ] name) : Cr_object.t));
  I.set_phase t ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  action
    t
    (Declare_attackers
       [ { attacker = attacker.id; defender = Seat_1 }
       ; { attacker = early.id; defender = Seat_1 }
       ]);
  ignore
    (pass_until_phase_or_prompt t ~stop_on:(fun _ -> function
       | Declare_blockers _ -> true
       | _ -> false)
     : Engine_intf.Step_result.t);
  Cr_engine.apply_action
    t
    Seat_1
    (Declare_blockers [ { blocker = blocker.id; attacker = attacker.id } ])
  |> Result.ok_or_failwith;
  advance_to t Combat_damage;
  assert (I.life t Seat_1 = 39 && List.length (I.combat_blockers t) = 1);
  activate t ~target:(Permanent attacker.id) zedruu "Donate target";
  choose t [ Seat.to_string Seat_2 ];
  I.resolve_all_stack t;
  assert (Seat.equal (eval t attacker).controller Seat_2);
  assert (List.is_empty (I.combat_blockers t));
  advance_to t End_combat;
  List.iter [ attacker; blocker ] ~f:(fun o ->
    assert (Zone.equal o.zone Battlefield && o.damage_marked = 0));
  assert (I.life t Seat_1 = 39)
;;

let%test_unit "A second grant to the same controller leaves the attacker in combat" =
  let t = setup () in
  let o = creature t "Already donated" 4 in
  offer t o;
  declare t o;
  I.add_continuous_effect
    t
    { id = 9001
    ; source_id = Some o.id
    ; source_controller = Seat_1
    ; timestamp = 9001
    ; duration = Until_end_of_turn
    ; filter = Specific o.id
    ; modification = Set_controller Seat_1
    ; from_static_ability = false
    };
  assert (List.length (I.combat_attackers t) = 1 && not o.summoning_sick);
  advance_to t Combat_damage;
  assert (I.life t Seat_0 = 36)
;;

module Combat = struct
  type t =
    { power : int
    ; trample : bool
    }
  [@@deriving sexp_of]

  let gen =
    let open Quickcheck.Generator.Let_syntax in
    let%map power = Int.gen_incl 1 30
    and trample = Bool.quickcheck_generator in
    { power; trample }
  ;;

  let shrinker =
    Quickcheck.Shrinker.create (fun ({ power; trample } as scenario) ->
      Sequence.of_list
        (List.filter_map
           [ 1; power / 2; power - 1 ]
           ~f:(fun smaller ->
             Option.some_if
               (smaller > 0 && smaller < power)
               { scenario with power = smaller })
         @ if trample then [ { scenario with trample = false } ] else []))
  ;;
end

let%test_unit "Losing the last blocker leaves an attacker blocked, except for trample \
               damage"
  =
  Quickcheck.test
    Combat.gen
    ~shrinker:Combat.shrinker
    ~sexp_of:Combat.sexp_of_t
    ~seed:(`Deterministic "donated blocker")
    ~trials:60
    ~f:(fun { power; trample } ->
      let t = setup () in
      let zedruu = creature t "Zedruu the Greathearted" 2 in
      let attacker =
        I.put_on_battlefield
          t
          ~owner:Seat_1
          (mk_card
             ~power
             ~toughness:4
             ~keywords:(if trample then [ Trample ] else [])
             "Attacker")
      in
      let blocker = creature t "Gift" 2 in
      declare t attacker;
      block t attacker blocker;
      donate t zedruu blocker;
      assert (
        List.is_empty (I.combat_blockers t) && List.length (I.combat_attackers t) = 1);
      advance_to t Combat_damage;
      assert (attacker.damage_marked = 0 && blocker.damage_marked = 0);
      [%test_eq: int] (I.life t Seat_0) (if trample then 40 - power else 40))
;;

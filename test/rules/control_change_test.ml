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

let conceal t names =
  let spell =
    I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Instant ] "Clever Concealment")
  in
  activate t spell "Clever";
  choose t names;
  I.resolve_all_stack t
;;

let protect t =
  let spell =
    I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Instant ] "Teferi's Protection")
  in
  activate t spell "Teferi";
  I.resolve_all_stack t
;;

let eliminate t seat =
  I.set_life t seat 0;
  I.run_sbas_and_flush_triggers t;
  assert (not (I.is_alive t seat))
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
  eliminate t Seat_1;
  assert (Seat.equal (eval t o).controller Seat_0 && Seat.equal o.controller Seat_0)
;;

let%test_unit "A temporary grant expiring after the default controller has left exiles \
               the card"
  =
  List.iter [ false; true ] ~f:(fun phase_out ->
    let t = setup () in
    let o =
      I.put_on_battlefield
        t
        ~owner:Seat_3
        ~controller:Seat_1
        (mk_card ~power:3 ~toughness:3 "Borrowed")
    in
    reins t;
    if phase_out then conceal t [ "Borrowed" ];
    eliminate t Seat_1;
    assert (Zone.equal o.zone Battlefield && Seat.equal o.controller Seat_0);
    [%test_eq: bool] (Option.is_none (I.evaluated_object t o.id)) phase_out;
    advance_to t Upkeep;
    assert (Zone.equal o.zone Exile && not o.phased_out))
;;

let%test_unit "Reins expires while its recipient has phased out the borrowed creature" =
  let t = setup () in
  let o =
    I.put_on_battlefield t ~owner:Seat_1 (mk_card ~power:3 ~toughness:3 "Borrowed")
  in
  reins t;
  protect t;
  assert o.phased_out;
  advance_to t Upkeep;
  assert (o.phased_out && Seat.equal o.controller Seat_1);
  I.set_phase t ~active:Seat_0 Untap;
  advance_to t Upkeep;
  assert ((not o.phased_out) && Seat.equal o.controller Seat_1);
  assert (Seat.equal (eval t o).controller Seat_1)
;;

let%test_unit "Seed 79046 — Swiftfoot Boots return with Ghyrson on his controller's untap"
  =
  let t = setup () in
  let ghyrson =
    I.put_on_battlefield
      t
      ~owner:Seat_1
      ~controller:Seat_0
      ~tapped:true
      (mk_card ~power:3 ~toughness:2 "Ghyrson Starn, Kelermorph")
  in
  let boots =
    I.put_on_battlefield
      t
      ~owner:Seat_1
      ~tapped:true
      (mk_card ~types:[ Artifact ] "Swiftfoot Boots")
  in
  I.attach_to t ~attachment_id:boots.id ~target_id:ghyrson.id;
  protect t;
  assert (ghyrson.phased_out && boots.phased_out);
  I.set_hold_priority t Seat_1 true;
  advance_to t Upkeep;
  assert (Seat.equal (I.active_seat t) Seat_1);
  assert (ghyrson.phased_out && boots.phased_out && boots.tapped);
  assert (Option.is_none (I.evaluated_object t boots.id));
  I.set_phase t ~active:Seat_0 Untap;
  advance_to t Upkeep;
  assert (not (ghyrson.phased_out || boots.phased_out));
  assert ((not ghyrson.tapped) && boots.tapped);
  assert (Seat.equal (eval t boots).controller Seat_1);
  assert (Option.equal Ids.Card_instance_id.equal boots.attached_to (Some ghyrson.id))
;;

let%test_unit "A phased-out loan survives its borrower's departure and skips early untaps"
  =
  let t = setup () in
  let o =
    I.put_on_battlefield t ~owner:Seat_1 (mk_card ~power:3 ~toughness:3 "Borrowed")
  in
  let aura =
    I.put_on_battlefield t ~owner:Seat_2 (mk_card ~types:[ Enchantment ] "Curiosity")
  in
  I.attach_to t ~attachment_id:aura.id ~target_id:o.id;
  reins t;
  assert (Seat.equal (eval t o).controller Seat_0);
  conceal t [ "Borrowed" ];
  assert (o.phased_out && aura.phased_out);
  eliminate t Seat_0;
  let still_phased () =
    assert (Zone.equal o.zone Battlefield && Seat.equal o.controller Seat_1);
    assert (o.phased_out && aura.phased_out);
    assert (Option.is_none (I.evaluated_object t o.id));
    assert (Option.is_none (I.evaluated_object t aura.id))
  in
  still_phased ();
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun s -> I.set_hold_priority t s true);
  let upkeep seat =
    advance_to t Upkeep;
    assert (Seat.equal (I.active_seat t) seat && Phase.equal (I.phase t) Upkeep)
  in
  upkeep Seat_1;
  still_phased ();
  I.set_phase t ~active:Seat_2 Untap;
  upkeep Seat_2;
  still_phased ();
  I.set_phase t ~active:Seat_3 End_step;
  I.grant_extra_turn t Seat_1;
  upkeep Seat_1;
  still_phased ();
  I.set_phase t ~active:Seat_1 End_step;
  upkeep Seat_1;
  assert (not (o.phased_out || aura.phased_out));
  assert (Seat.equal (eval t o).controller Seat_1);
  assert (Option.equal Ids.Card_instance_id.equal aura.attached_to (Some o.id))
;;

let%test_unit "Phasing preserves an earlier donation when the default controller leaves" =
  let t = setup () in
  let gift =
    I.put_on_battlefield
      t
      ~owner:Seat_3
      ~controller:Seat_0
      (mk_card ~power:3 ~toughness:3 "Gift")
  in
  offer t gift;
  reins t;
  let direct =
    I.put_on_battlefield
      t
      ~owner:Seat_2
      ~controller:Seat_0
      (mk_card ~types:[ Artifact ] "Direct")
  in
  let owned = artifact t "Owned" in
  conceal t [ "Gift"; "Direct"; "Owned" ];
  assert (gift.phased_out && direct.phased_out && owned.phased_out);
  eliminate t Seat_0;
  assert (Zone.equal owned.zone Outside_game && Zone.equal direct.zone Exile);
  assert (Zone.equal gift.zone Battlefield && gift.phased_out);
  assert (Seat.equal gift.controller Seat_1);
  I.set_hold_priority t Seat_1 true;
  I.set_phase t ~active:Seat_3 End_step;
  advance_to t Upkeep;
  assert (Seat.equal (eval t gift).controller Seat_1);
  assert (Zone.equal owned.zone Outside_game && Zone.equal direct.zone Exile)
;;

let%test_unit "A phased permanent and a visible one agree on surviving control grants" =
  let grants =
    let open Quickcheck.Generator.Let_syntax in
    let grant =
      let%map controller = Quickcheck.Generator.of_list Seat.all
      and duration =
        Quickcheck.Generator.of_list [ Duration.Permanent_indefinite; Until_end_of_turn ]
      and timestamp = Int.gen_incl 1 3 in
      controller, duration, timestamp
    in
    let%bind n = Int.gen_incl 0 6 in
    Quickcheck.Generator.list_with_length n grant
  in
  Quickcheck.test
    grants
    ~seed:(`Deterministic "phased control grants")
    ~trials:60
    ~shrinker:(List.quickcheck_shrinker (Quickcheck.Shrinker.empty ()))
    ~sexp_of:[%sexp_of: (Seat.t * Duration.t * int) list]
    ~f:(fun history ->
      let t = setup () in
      let make name =
        I.put_on_battlefield
          t
          ~owner:Seat_3
          ~controller:Seat_2
          (mk_card ~power:3 ~toughness:3 name)
      in
      let hidden = make "Concealed"
      and visible = make "Visible" in
      (* Timestamp ties make the effect ID significant. Keep the final loan outside the
         generated history so shrinking preserves a legal target. *)
      List.iteri
        (history @ [ Seat.Seat_0, Duration.Permanent_indefinite, 4 ])
        ~f:(fun i (controller, duration, timestamp) ->
          List.iteri [ hidden; visible ] ~f:(fun j (obj : Cr_object.t) ->
            I.add_continuous_effect
              t
              { id = 10000 + (2 * i) + j
              ; source_id = None
              ; source_controller = Seat_2
              ; timestamp
              ; duration
              ; filter = Specific obj.id
              ; modification = Set_controller controller
              ; from_static_ability = false
              }));
      conceal t [ "Concealed" ];
      eliminate t Seat_0;
      let compare_controllers () =
        assert (hidden.phased_out && Zone.equal hidden.zone Battlefield);
        [%test_eq: Seat.t] hidden.controller (eval t visible).controller
      in
      compare_controllers ();
      I.set_hold_priority t Seat_1 true;
      advance_to t Upkeep;
      compare_controllers ();
      I.set_phase t ~active:Seat_3 End_step;
      advance_to t Upkeep;
      [%test_eq: Seat.t] (eval t hidden).controller (eval t visible).controller)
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
  eliminate t Seat_1;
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

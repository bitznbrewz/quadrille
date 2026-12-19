open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test
module D = Cr_card_dsl

let put t name = I.put_on_battlefield t ~owner:Seat_0 (from_catalog name)
let top t name = I.put_on_top_of_library t ~owner:Seat_0 (from_catalog name)
let card_id (obj : Cr_object.t) = obj.id

(* Audit_scenario.engine enables invariants and holds priority for all four seats. Inspect
   the actual seat projections as well as the helpers used by the VTT. *)
let check ?(owner = Seat.Seat_0) ?(public = false) t expected =
  let id = Option.map expected ~f:card_id in
  [%test_eq: Ids.Card_instance_id.t option]
    id
    (Option.map (I.visible_library_top t owner) ~f:card_id);
  [%test_eq: Ids.Card_instance_id.t option]
    (if public then id else None)
    (Option.map (I.revealed_library_top t owner) ~f:card_id);
  List.iter (I.seats t) ~f:(fun viewer ->
    let shown =
      (Cr_engine.project_for_seat t viewer).privately_revealed_to_me
      |> List.filter_map ~f:(fun (seat, c) ->
        Option.some_if (Seat.equal seat owner) c.instance_id)
    in
    [%test_eq: Ids.Card_instance_id.t list]
      (if public || Seat.equal owner viewer then Option.to_list id else [])
      shown);
  I.check_hidden_info_invariant t
;;

let playable t obj =
  List.exists (priority t Seat_0) ~f:(function
    | Play_land { card_id = id; _ } | Cast_spell { card_id = id; _ } ->
      Ids.Card_instance_id.equal id (card_id obj)
    | Pass | Special_action _ -> false)
;;

let%test_unit "Citadel follows spells and lands, with timing, life and land limits" =
  let t = engine () in
  let another = top t "Mountain" in
  let field = top t "Island" in
  let ring = top t "Sol Ring" in
  check t None;
  ignore (put t "Bolas's Citadel" : Cr_object.t);
  check t (Some ring);
  assert (not (playable t field));
  A.activate t ring "[Citadel]";
  [%test_eq: int] 39 (I.life t Seat_0);
  check t (Some field);
  assert (not (playable t field));
  settle t;
  Deck_card_test.play_land t field;
  check t (Some another);
  assert (not (playable t another))
;;

let%test_unit "Reconfigure changes play access without interrupting the Chip's look" =
  let t = engine () in
  let chip = put t "The Reality Chip" in
  let wearer = put t "Grizzly Bears" in
  let field = top t "Island" in
  let ring = top t "Sol Ring" in
  I.add_mana t Seat_0 (Color U) 7;
  check t (Some ring);
  assert (not (playable t ring));
  A.activate t chip "Reconfigure" ~target:(Permanent wearer.id);
  check t (Some ring);
  settle t;
  check t (Some ring);
  A.activate t ring "[Top]";
  [%test_eq: int] 1 ring.mana_spent_total;
  check t (Some field);
  settle t;
  assert (playable t field);
  A.activate t chip "Unattach";
  settle t;
  check t (Some field);
  assert (not (playable t field))
;;

let%test_unit "Mystic Forge looks past restrictions, exiles the current card and pays \
               mana"
  =
  let t = engine () in
  let forge = put t "Mystic Forge" in
  let field = top t "Darksteel Citadel" in
  let ring = top t "Sol Ring" in
  let colored = top t "Grizzly Bears" in
  I.add_mana t Seat_0 (Color G) 2;
  check t (Some colored);
  assert (not (playable t colored));
  A.activate t forge "Exile top card";
  check t (Some colored);
  settle t;
  [%test_eq: Zone.t] Exile colored.zone;
  [%test_eq: int] 39 (I.life t Seat_0);
  check t (Some ring);
  A.activate t ring "[Top]";
  [%test_eq: int] 1 ring.mana_spent_total;
  settle t;
  check t (Some field);
  assert (not (playable t field))
;;

let%test_unit "Each proposed face of the same library card needs its own permission" =
  List.iter
    [ "Courser of Kruphix", true, false, true
    ; "Future Sight", true, true, true
    ; "Bolas's Citadel", false, true, true
    ; "Mystic Forge", false, false, false
    ]
    ~f:(fun (name, public, can_cast, can_play_land) ->
      let t = engine () in
      ignore (put t name : Cr_object.t);
      let next = top t "Forest" in
      let card = top t "Valakut Awakening" in
      I.add_mana t Seat_0 (Color R) 3;
      check ~public t (Some card);
      let choices = priority t Seat_0 in
      [%test_eq: bool] can_cast (Option.is_some (cast_index choices card));
      [%test_eq: bool]
        can_play_land
        (List.exists choices ~f:(function
          | Play_land { card_id; _ } -> Ids.Card_instance_id.equal card.id card_id
          | _ -> false));
      if can_play_land
      then (
        Deck_card_test.play_land t card;
        [%test_eq: string] "Valakut Stoneforge" (Cr_object.name card);
        assert (Zone.equal card.zone Battlefield && card.tapped);
        check ~public t (Some next)))
;;

let look t ~public =
  let name = if public then "Public lens" else "Private lens" in
  I.put_on_battlefield t ~owner:Seat_0 (Cr_rules_test.mk_card ~types:[ Artifact ] name)
;;

let lenses () =
  let defs =
    List.map
      [ "Private lens", false; "Public lens", true ]
      ~f:(fun (name, public) ->
        ( name
        , { (D.Card_def.default ~name ~coverage:Full) with
            statics = [ Look_at_library_top { public } ]
          } ))
  in
  engine ~extra_defs:(String.Map.of_alist_exn defs) ()
;;

let%test_unit "Look-only grants compose and follow control, ability loss and the top \
               position"
  =
  let t = lenses () in
  let field = top t "Island" in
  let private_lens = look t ~public:false in
  check t (Some field);
  assert (not (playable t field));
  let public_lens = look t ~public:true in
  check t ~public:true (Some field);
  let free = top t "Ornithopter" in
  I.set_phase t ~active:Seat_0 Precombat_main;
  check t ~public:true (Some free);
  assert (not (playable t free));
  [%test_eq: Card.Visibility.t] Hidden_from_all field.visibility;
  [%test_eq: Card.Visibility.t] Hidden_from_all free.visibility;
  public_lens.phased_out <- true;
  check t (Some free);
  public_lens.phased_out <- false;
  check t ~public:true (Some free);
  Ability_target_test.give t public_lens Remove_all_abilities;
  check t (Some free);
  let other = I.put_on_top_of_library t ~owner:Seat_1 (from_catalog "Forest") in
  Ability_target_test.give ~slot:1 t private_lens (Set_controller Seat_1);
  check t None;
  check t ~owner:Seat_1 (Some other)
;;

let%test_unit "A conditional play grant does not leak cards while its condition is false" =
  let name = "Untapped lens" in
  let def =
    { (D.Card_def.default ~name ~coverage:Full) with
      statics =
        [ Play_from_top { cond = Untapped; filter = Any; lands = true; pay_life = false }
        ]
    }
  in
  let t = engine ~extra_defs:(String.Map.singleton name def) () in
  let lens =
    I.put_on_battlefield t ~owner:Seat_0 (Cr_rules_test.mk_card ~types:[ Artifact ] name)
  in
  let field = top t "Island" in
  check t (Some field);
  assert (playable t field);
  lens.tapped <- true;
  I.set_phase t ~active:Seat_0 Precombat_main;
  check t None;
  assert (not (playable t field))
;;

let%test_unit "Dress Down and Humility blank only sources that are creatures" =
  List.iter [ "Dress Down"; "Humility" ] ~f:(fun blanker ->
    List.iter
      [ "The Reality Chip", true
      ; "Courser of Kruphix", true
      ; "Bolas's Citadel", false
      ; "Mystic Forge", false
      ]
      ~f:(fun (name, creature) ->
        let t = engine () in
        let source = put t name in
        let ring = top t "Ornithopter" in
        let public = String.equal name "Courser of Kruphix" in
        check ~public t (Some ring);
        ignore (put t blanker : Cr_object.t);
        [%test_eq: bool]
          creature
          (Evaluated_characteristics.is_creature (A.eval t source));
        if not creature
        then (
          check t (Some ring);
          assert (playable t ring);
          Ability_target_test.give t source (Add_type Creature);
          Ability_target_test.give ~slot:1 t source (Set_base_pt (2, 2));
          I.set_phase t ~active:Seat_0 Precombat_main);
        check t None;
        assert (not (playable t ring)));
    let t = engine () in
    let chip = put t "The Reality Chip" in
    let wearer = put t "Grizzly Bears" in
    I.attach_to t ~attachment_id:chip.id ~target_id:wearer.id;
    let field = top t "Forest" in
    ignore (put t blanker : Cr_object.t);
    assert (not (Evaluated_characteristics.is_creature (A.eval t chip)));
    check t (Some field);
    assert (playable t field))
;;

let%test_unit "Imprisoned in the Moon removes the look and the permission to play" =
  List.iter
    [ "The Reality Chip"; "Courser of Kruphix"; "Bolas's Citadel"; "Mystic Forge" ]
    ~f:(fun name ->
      let t = engine () in
      let subject = put t name in
      (* Moon can enchant a land or creature, but not a plain artifact. *)
      if not (Evaluated_characteristics.is_creature (A.eval t subject))
      then Ability_target_test.give t subject (Add_type Land);
      let field =
        top t (if String.equal name "Mystic Forge" then "Ornithopter" else "Island")
      in
      check ~public:(String.equal name "Courser of Kruphix") t (Some field);
      let moon = I.put_in_hand t ~owner:Seat_0 (from_catalog "Imprisoned in the Moon") in
      I.add_mana t Seat_0 (Color U) 3;
      cast t Seat_0 moon ~target:(Permanent subject.id);
      settle t;
      check t None;
      assert (not (playable t field));
      let bounce = I.put_in_hand t ~owner:Seat_0 (from_catalog "Boomerang") in
      I.add_mana t Seat_0 (Color U) 2;
      I.set_phase t ~active:Seat_0 Precombat_main;
      cast t Seat_0 bounce ~target:(Permanent moon.id);
      settle t;
      check ~public:(String.equal name "Courser of Kruphix") t (Some field);
      [%test_eq: bool] (not (String.equal name "The Reality Chip")) (playable t field))
;;

let%test_unit "Courser reveals the current top, allows only lands, and triggers on \
               landfall"
  =
  let t = engine () in
  ignore (put t "Courser of Kruphix" : Cr_object.t);
  let spell = top t "Ornithopter" in
  let field = top t "Forest" in
  check t ~public:true (Some field);
  Deck_card_test.play_land t field;
  check t ~public:true (Some spell);
  settle t;
  [%test_eq: int] 41 (I.life t Seat_0);
  assert (not (playable t spell))
;;

let%test_unit "CR 401.5–6. Additional payments and damage division conceal the successor" =
  List.iter
    [ "Future Sight", true; "Bolas's Citadel", false ]
    ~f:(fun (name, public) ->
      List.iter
        [ "Bitter Triumph", "Pay 3 life"; "Forked Bolt", "Deal 2" ]
        ~f:(fun (spell, choice) ->
          let t = engine () in
          ignore (put t name : Cr_object.t);
          let victim = put t "Grizzly Bears" in
          I.add_mana t Seat_0 (Color B) 2;
          I.add_mana t Seat_0 (Color R) 1;
          let next = top t "Island" in
          let current = top t spell in
          check t ~public (Some current);
          cast t Seat_0 current ~target:(Permanent victim.id);
          [%test_eq: Zone.t] Stack current.zone;
          check t None;
          I.round_trip_suspension t;
          check t None;
          A.choose t [ choice ];
          check t ~public (Some next)))
;;

let%test_unit "Sensei's Divining Top gives a temporary private look only while ordering" =
  let t = engine () in
  let sensei = put t "Sensei's Divining Top" in
  let first = top t "Island" in
  check t None;
  I.add_mana t Seat_0 Colorless 1;
  A.activate t sensei "Look at top 3";
  check t None;
  I.resolve_all_stack t;
  check t (Some first);
  act t Seat_0 (Choose_option_indices [ 2 ]);
  check t None
;;

let%test_unit "A Bauble look is scoped to the actual card and the player's decision" =
  List.iter [ Seat.Seat_0; Seat_1 ] ~f:(fun owner ->
    let t = engine () in
    let bauble = put t "Mishra's Bauble" in
    let field = I.put_on_top_of_library t ~owner (from_catalog "Island") in
    A.activate t ~target:(Player owner) bauble "Sacrifice";
    I.resolve_all_stack t;
    I.round_trip_suspension t;
    check t (Option.some_if (Seat.equal owner Seat_0) field);
    check t ~owner:Seat_1 None;
    A.choose t [ "Island" ];
    check t None)
;;

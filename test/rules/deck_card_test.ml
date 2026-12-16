open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Cr_rules_test
open Activation_test
open Card_choice_test
open Card_mechanic_test

(* setup enables Cr_engine.set_check_invariants for each scenario. *)
let ending t active =
  I.set_hold_priority t active true;
  I.set_phase t ~active Postcombat_main;
  advance_to t End_step;
  I.set_phase t ~active End_step;
  I.resolve_all_stack t
;;

let%test_unit "Darkslick Shores is untapped through land drop three" =
  List.iter [ 0; 2; 3; 5 ] ~f:(fun n ->
    let t = setup () in
    for _ = 1 to n do
      ignore (put t (mk_card ~types:[ Land ] "Island") : Cr_object.t)
    done;
    let dual =
      I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Land ] "Darkslick Shores")
    in
    let index =
      match Cr_engine.advance t with
      | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
        find_choice_idx choices ~f:(function
          | Play_land { card_id; _ } -> Ids.Card_instance_id.equal dual.id card_id
          | _ -> false)
        |> Option.value_exn
      | _ -> assert false
    in
    action t (Choose_legal_index { index; mana_constraint = None });
    assert (Zone.equal dual.zone Battlefield && Bool.equal dual.tapped (n > 2)))
;;

let%test_unit "Blazing Volley and Ghyrson spare our own creatures and all players" =
  let t = setup () in
  let ghyrson = creature t "Ghyrson Starn, Kelermorph" 3 in
  let enemy =
    I.put_on_battlefield t ~owner:Seat_2 (mk_card ~power:1 ~toughness:3 "Enemy")
  in
  let second =
    I.put_on_battlefield t ~owner:Seat_1 (mk_card ~power:1 ~toughness:3 "Second")
  in
  let ally = put t (mk_card ~power:1 ~toughness:1 "Ally") in
  cast t "Blazing Volley";
  assert (Zone.equal enemy.zone Graveyard && Zone.equal second.zone Graveyard);
  assert (Zone.equal ghyrson.zone Battlefield && Zone.equal ally.zone Battlefield);
  assert (I.life t Seat_1 = 40 && I.life t Seat_2 = 40)
;;

let%test_unit "Gelectrode targets and offers an optional untap on a sorcery" =
  List.iter [ "Accept"; "Decline" ] ~f:(fun answer ->
    let t = setup () in
    let pinger = creature t "Gelectrode" 0 in
    play t ~target:(Player Seat_1) pinger "Deal 1 damage";
    assert (pinger.tapped && I.life t Seat_1 = 39);
    cast t "Another sorcery";
    choose t [ answer ];
    I.resolve_all_stack t;
    assert (Bool.equal pinger.tapped (String.equal answer "Decline")))
;;

let%test_unit "Exsanguinate counts actual lost life, Gaffer on every end step, Patrician \
               on ours"
  =
  List.iter [ Seat.Seat_0; Seat_1 ] ~f:(fun active ->
    let t = setup () in
    let _ = creature t "The Gaffer" 2 in
    let patrician = creature t "Indulging Patrician" 1 in
    let ev = eval t patrician in
    assert (Evaluated_characteristics.has_keyword ev Flying);
    assert (Evaluated_characteristics.has_keyword ev Lifelink);
    let spell = card t "Exsanguinate" in
    let next = top t "Draw me" in
    I.add_mana t Seat_0 (Color B) 4;
    activate t spell "Exsanguinate";
    choose t [ "X = 2" ];
    I.resolve_all_stack t;
    assert (I.life t Seat_0 = 46 && I.life t Seat_1 = 38 && I.life t Seat_3 = 38);
    ending t active;
    assert (Zone.equal next.zone Hand);
    assert (I.life t Seat_2 = if Seat.equal active Seat_0 then 35 else 38))
;;

let%test_unit "no Patrician or Gaffer triggers below the threshold" =
  let t = setup () in
  let _ = creature t "The Gaffer" 2 in
  let _ = creature t "Indulging Patrician" 1 in
  let gain =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card ~types:[ Sorcery ] ~effect_spec:(Gain_life 2) "Gain two")
  in
  play t gain "Gain two";
  assert (I.life t Seat_0 = 42);
  let next = top t "No draw" in
  ending t Seat_0;
  assert (Zone.equal next.zone Library && I.life t Seat_2 = 40)
;;

let%test_unit "Fevered Visions checks hand size after drawing and only damages opponents" =
  List.iter
    [ Seat.Seat_0, 4, 40; Seat_1, 3, 38; Seat_2, 2, 40 ]
    ~f:(fun (owner, n, life) ->
      let t = setup () in
      let _ =
        I.put_on_battlefield t ~owner (mk_card ~types:[ Enchantment ] "Fevered Visions")
      in
      let frog = creature t "Psychic Frog" 1 in
      for _ = 1 to List.length (I.hand t Seat_0) - n do
        let first = List.hd_exn (I.hand t Seat_0) in
        activate t frog "Discard";
        choose t [ first.oracle.name ];
        I.resolve_all_stack t
      done;
      assert (List.length (I.hand t Seat_0) = n);
      let next = top t "Draw me" in
      ending t Seat_0;
      assert (Zone.equal next.zone Hand && I.life t Seat_0 = life))
;;

let%test_unit "Thought Monitor costs one blue with six artifacts and draws twice" =
  let t = setup () in
  for _ = 1 to 6 do
    ignore (artifact t "Existing" : Cr_object.t)
  done;
  let next = top t "Top" in
  let second = top t "Second" in
  let monitor =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card
         ~types:[ Artifact; Creature ]
         ~power:2
         ~toughness:2
         ~colored:[ U ]
         ~generic:6
         "Thought Monitor")
  in
  I.add_mana t Seat_0 (Color U) 1;
  play t monitor "Thought Monitor";
  assert (
    Zone.equal monitor.zone Battlefield
    && Zone.equal next.zone Hand
    && Zone.equal second.zone Hand)
;;

let%test_unit "Exsanguinate gains only actual life lost and does nothing at X = 0" =
  List.iter [ 0; 2 ] ~f:(fun x ->
    let t = setup () in
    let protection =
      I.put_in_hand t ~owner:Seat_1 (mk_card ~types:[ Instant ] "Teferi's Protection")
    in
    I.set_phase t ~active:Seat_1 Precombat_main;
    let index =
      match Cr_engine.advance t with
      | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
        find_choice_idx choices ~f:(function
          | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id protection.id
          | _ -> false)
        |> Option.value_exn
      | _ -> assert false
    in
    Cr_engine.apply_action t Seat_1 (Choose_legal_index { index; mana_constraint = None })
    |> Result.ok_or_failwith;
    I.resolve_all_stack t;
    I.set_phase t ~active:Seat_0 Precombat_main;
    let spell = card t "Exsanguinate" in
    I.add_mana t Seat_0 (Color B) 4;
    activate t spell "Exsanguinate";
    choose t [ sprintf "X = %d" x ];
    I.resolve_all_stack t;
    assert (I.life t Seat_1 = 40 && I.life t Seat_2 = 40 - x);
    assert (I.life t Seat_0 = 40 + (2 * x)))
;;

open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
open Attack_tax_test

let steam_board () =
  let t = engine () in
  let kin = put t "Runaway Steam-Kin" in
  (* The limit of three affects the red-spell trigger. Other effects, including Cathars'
     Crusade, can put further counters on Steam-Kin. *)
  Cr_object.add_counters kin Plus_one 6;
  tax t "Propaganda";
  tax t "Ghostly Prison";
  t, kin
;;

let%test_unit "CR 508.1i, 605.3a–c. Steam-Kin can pay two taxes by activating twice" =
  let t, kin = steam_board () in
  start t;
  act t Seat_0 (declare [ kin, Seat_1 ]);
  [%test_eq: int] 0 (Cr_object.counter_count kin Plus_one);
  [%test_eq: int] 2 (pool t);
  finish t;
  [%test_eq: int] 39 (I.life t Seat_1)
;;

let%test_unit "CR 508.1b. A payable player remains available beside a free walker" =
  let t, kin = steam_board () in
  ignore (walker t Seat_1 : Cr_object.t);
  start t;
  act t Seat_0 (declare [ kin, Seat_1 ]);
  expect_targets t [ walker_name; Seat.to_string Seat_1 ];
  act t Seat_0 (Choose_option_indices [ 0 ]);
  [%test_eq: int] 6 (Cr_object.counter_count kin Plus_one);
  [%test_eq: int] 0 (pool t)
;;

module A = Cr_rules_test.Activation_test

let cost ?(colored = []) t generic =
  I.put_in_hand
    t
    ~owner:Seat_0
    (Cr_rules_test.mk_card ~types:[ Instant ] ~generic ~colored "Mana payment")
;;

let can_cast t spell = Option.is_some (cast_index (priority t Seat_0) spell)

let reserve t spell leave_open =
  let index = cast_index (priority t Seat_0) spell |> Option.value_exn in
  Cr_engine.apply_action
    t
    Seat_0
    (Choose_legal_index { index; mana_constraint = Some { leave_open } })
  |> Result.is_ok
;;

let kin_with t n =
  let kin = put t "Runaway Steam-Kin" in
  Cr_object.add_counters kin Plus_one n;
  kin
;;

let%test_unit "Steam-Kin spends exactly three counters per activation, even when tapped \
               and sick"
  =
  List.iter [ 2; 3; 5; 6; 7; 300_000 ] ~f:(fun n ->
    let t = engine () in
    let kin =
      I.put_on_battlefield
        t
        ~owner:Seat_0
        ~tapped:true
        ~summoning_sick:true
        (from_catalog "Runaway Steam-Kin")
    in
    Cr_object.add_counters kin Plus_one n;
    let spell = cost t 4 in
    [%test_eq: int] (3 * (n / 3)) (I.open_mana_sources t Seat_0);
    [%test_eq: bool] (n >= 6) (can_cast t spell);
    if n >= 6 then cast t Seat_0 spell;
    [%test_eq: int] (if n >= 6 then n - 6 else n) (Cr_object.counter_count kin Plus_one);
    [%test_eq: int] (if n >= 6 then 2 else 0) (I.mana_pool t Seat_0).r;
    assert (kin.tapped && kin.summoning_sick))
;;

let%test_unit "A red spell sees both counter payments before Steam-Kin checks its trigger"
  =
  let t = engine () in
  let kin = kin_with t 7 in
  cast t Seat_0 (cost t ~colored:[ R; R; R; R ] 0);
  [%test_eq: int] 1 (Cr_object.counter_count kin Plus_one);
  [%test_eq: int] 2 (I.mana_pool t Seat_0).r;
  settle t;
  [%test_eq: int] 2 (Cr_object.counter_count kin Plus_one)
;;

let%test_unit "Reserving R leaves one whole counter activation available" =
  let t = engine () in
  let kin = kin_with t 6 in
  let small = cost t 3 in
  let big = cost t 4 in
  assert (not (reserve t big [ R ]));
  assert (not (reserve t small [ R; R ]));
  [%test_eq: int] 6 (Cr_object.counter_count kin Plus_one);
  assert (reserve t small [ R ]);
  [%test_eq: int] 3 (Cr_object.counter_count kin Plus_one);
  [%test_eq: int] 0 (pool t);
  assert (Option.is_some (A.find t kin "Remove three"))
;;

let artifact = Mana_source_test.artifact

let%test_unit "CR 118.10. Urza can tap Vivi once in addition to Vivi's own once-per-turn \
               mana"
  =
  let t = engine () in
  ignore (put t "Urza, Lord High Artificer" : Cr_object.t);
  let vivi = put t "Vivi Ornitier" in
  Cr_object.add_counters vivi Plus_one 1;
  let spell = cost ~colored:[ R; U ] t 0 in
  let double_red = cost ~colored:[ R; R ] t 0 in
  artifact t vivi;
  assert (not (can_cast t double_red));
  assert (not (reserve t spell [ U ]));
  assert ((not vivi.tapped) && vivi.activated_this_turn = 0);
  cast t Seat_0 spell;
  assert (vivi.tapped && vivi.activated_this_turn = 1);
  [%test_eq: int] 0 (pool t);
  settle t;
  assert (not (can_cast t double_red))
;;

let%test_unit "Reserving Urza's U permits spending Vivi's R without tapping it" =
  let t = engine () in
  ignore (put t "Urza, Lord High Artificer" : Cr_object.t);
  let vivi = put t "Vivi Ornitier" in
  Cr_object.add_counters vivi Plus_one 1;
  let spell = cost ~colored:[ R ] t 0 in
  artifact t vivi;
  assert (not (reserve t spell [ U; U ]));
  assert (reserve t spell [ U ]);
  assert ((not vivi.tapped) && vivi.activated_this_turn = 1)
;;

let%test_unit "CR 702.51. Paying with counters still permits one convoke tap" =
  let t = engine () in
  let kin = kin_with t 6 in
  I.add_mana t Seat_0 (Color W) 3;
  let spell = I.put_in_hand t ~owner:Seat_0 (from_catalog "Hour of Reckoning") in
  cast t Seat_0 spell;
  assert kin.tapped;
  [%test_eq: int] 3 (Cr_object.counter_count kin Plus_one);
  [%test_eq: int] 0 (pool t)
;;

let%test_unit "CR 702.126. An artifact can spend counters, but Urza and improvise share \
               its tap"
  =
  List.iter [ false; true ] ~f:(fun urza ->
    let t = engine () in
    let kin = kin_with t 6 in
    if urza then ignore (put t "Urza, Lord High Artificer" : Cr_object.t);
    let statuary = put t "Inspiring Statuary" in
    let colored = if urza then [ Card.Color.U ] else [] in
    let generic = 8 - List.length colored in
    let enough = cost ~colored t generic in
    let too_much = cost ~colored t (generic + 1) in
    artifact t kin;
    assert (not (can_cast t too_much));
    cast t Seat_0 enough;
    if urza then Mana_mode_test.select_improviser t "Inspiring Statuary";
    assert (kin.tapped && statuary.tapped);
    [%test_eq: int] 0 (Cr_object.counter_count kin Plus_one);
    [%test_eq: int] 0 (pool t))
;;

let%test_unit "A tap cost or once-per-turn restriction excludes counter mana from \
               repeatable auto-pay"
  =
  List.iter [ true; false ] ~f:(fun tap ->
    let name = "Restricted counter ability" in
    let steam = Cr_card_dsl.lookup (from_catalog "Runaway Steam-Kin") in
    let ab = List.hd_exn steam.activated in
    let limited =
      { ab with cost = { ab.cost with tap_self = tap }; once_per_turn = not tap }
    in
    let def = { steam with name; activated = [ limited ] } in
    let t = engine ~extra_defs:(String.Map.singleton name def) () in
    let o =
      I.put_on_battlefield
        t
        ~owner:Seat_0
        (Cr_rules_test.mk_card ~power:1 ~toughness:1 name)
    in
    Cr_object.add_counters o Plus_one 6;
    let spell = cost t 4 in
    assert (not (can_cast t spell));
    [%test_eq: int] (if tap then 3 else 0) (I.open_mana_sources t Seat_0);
    A.activate t o "Remove three";
    [%test_eq: bool] tap o.tapped;
    [%test_eq: int] 3 (Cr_object.counter_count o Plus_one);
    [%test_eq: int] 3 (pool t);
    assert (not (can_cast t spell));
    assert (Option.is_none (A.find t o "Remove three")))
;;

let%test_unit "A creature may convoke once in addition to two counter activations" =
  let name = "Mana payment" in
  let spell_def =
    { (Cr_card_dsl.Card_def.default ~name ~coverage:Full) with
      extra_keywords = [ Convoke ]
    }
  in
  let t = engine ~extra_defs:(String.Map.singleton name spell_def) () in
  let kin = kin_with t 6 in
  let exactly = cost t 7 in
  let over = cost t 8 in
  assert (not (can_cast t over));
  cast t Seat_0 exactly;
  assert kin.tapped;
  [%test_eq: int] 0 (Cr_object.counter_count kin Plus_one);
  [%test_eq: int] 0 (pool t)
;;

let%test_unit "Repeated activations can fuel a filter and meet the remaining red pips" =
  let t = engine () in
  let kin = kin_with t 6 in
  let filter = put t "Cascade Bluffs" in
  cast t Seat_0 (cost ~colored:[ U; U; R; R; R; R; R ] t 0);
  assert (filter.tapped && not kin.tapped);
  [%test_eq: int] 0 (Cr_object.counter_count kin Plus_one);
  [%test_eq: int] 0 (pool t)
;;

let%test_unit "X uses all complete activations and excludes the partial one" =
  let t = engine () in
  let kin = kin_with t 8 in
  I.add_mana t Seat_0 (Color B) 2;
  let spell = I.put_in_hand t ~owner:Seat_0 (from_catalog "Exsanguinate") in
  cast t Seat_0 spell;
  (match decision t with
   | Seat_0, Choose_options { options; _ } ->
     assert (not (List.mem options "X = 7" ~equal:String.equal))
   | _ -> failwith "Expected X choice");
  A.choose t [ "X = 6" ];
  [%test_eq: int] 2 (Cr_object.counter_count kin Plus_one);
  [%test_eq: int] 0 (pool t);
  settle t;
  [%test_eq: int] 34 (I.life t Seat_1)
;;

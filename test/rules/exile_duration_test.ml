open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let setup name =
  let t = engine () in
  List.iter Seat.all ~f:(fun owner ->
    ignore (I.put_on_battlefield t ~owner (from_catalog "Reliquary Tower") : Cr_object.t));
  let island = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Island") in
  let opt = I.put_on_top_of_library t ~owner:Seat_0 (from_catalog "Opt") in
  let forest = I.put_on_top_of_library t ~owner:Seat_0 (from_catalog "Forest") in
  let source = I.put_in_hand t ~owner:Seat_0 (from_catalog name) in
  I.add_mana t Seat_0 (Color R) 3;
  cast t Seat_0 source;
  if String.equal name "Jeska's Will"
  then Cr_rules_test.Activation_test.choose t [ "Exile top 3" ];
  settle t;
  assert (Zone.equal opt.zone Exile && Zone.equal forest.zone Exile && not island.tapped);
  t, opt, forest
;;

let playable t opt (forest : Cr_object.t) ~expected =
  let actions = priority t Seat_0 in
  [%test_eq: bool] expected (Option.is_some (cast_index actions opt));
  let land_available =
    List.exists actions ~f:(function
      | Play_land { card_id; _ } -> Ids.Card_instance_id.equal card_id forest.id
      | _ -> false)
  in
  [%test_eq: bool] (expected && Phase.equal (I.phase t) Precombat_main) land_available
;;

let reach t phase active =
  (* Advance through actual cleanup and untap, including consecutive extra turns. *)
  pass t Seat_0;
  let rec loop n =
    assert (n > 0);
    match decision t with
    | Seat_0, Priority _ when Phase.equal (I.phase t) phase ->
      [%test_eq: Seat.t] active (I.active_seat t)
    | seat, Priority _ ->
      pass t seat;
      loop (n - 1)
    | seat, Declare_attackers _ ->
      act t seat (Declare_attackers []);
      loop (n - 1)
    | _, prompt -> raise_s [%message "Unexpected choice" (prompt : Action.Prompt_kind.t)]
  in
  loop 100
;;

let%test_unit "CR 514.2. This turn ends before the next player or an extra turn" =
  List.iter [ false; true ] ~f:(fun extra ->
    let t, opt, forest = setup "Jeska's Will" in
    playable t opt forest ~expected:true;
    if extra then I.grant_extra_turn t Seat_0;
    reach t Upkeep (if extra then Seat_0 else Seat_1);
    playable t opt forest ~expected:false;
    if extra
    then (
      reach t Precombat_main Seat_0;
      playable t opt forest ~expected:false))
;;

let%test_unit "CR 611.2a. Reckless Impulse expires after its controller's next turn" =
  let t, opt, forest = setup "Reckless Impulse" in
  playable t opt forest ~expected:true;
  List.iter [ Seat.Seat_1; Seat_2; Seat_3; Seat_0 ] ~f:(fun seat ->
    reach t Upkeep seat;
    playable t opt forest ~expected:true);
  reach t Precombat_main Seat_0;
  playable t opt forest ~expected:true;
  reach t Upkeep Seat_1;
  playable t opt forest ~expected:false
;;

let%test_unit "CR 500.7. Only the first of two extra turns is the next turn" =
  let t, opt, forest = setup "Wrenn's Resolve" in
  playable t opt forest ~expected:true;
  for _ = 1 to 2 do
    I.grant_extra_turn t Seat_0
  done;
  List.iter [ true; false ] ~f:(fun expected ->
    reach t Upkeep Seat_0;
    reach t Precombat_main Seat_0;
    playable t opt forest ~expected)
;;

let%test_unit "CR 611.2a. A land and spell remain playable on the first extra turn" =
  let t, opt, forest = setup "Reckless Impulse" in
  I.grant_extra_turn t Seat_0;
  reach t Upkeep Seat_0;
  reach t Precombat_main Seat_0;
  let actions = priority t Seat_0 in
  let index =
    Cr_rules_test.find_choice_idx actions ~f:(function
      | Play_land { card_id; _ } -> Ids.Card_instance_id.equal card_id forest.id
      | _ -> false)
    |> Option.value_exn
  in
  act t Seat_0 (Choose_legal_index { index; mana_constraint = None });
  assert (Zone.equal forest.zone Battlefield);
  cast t Seat_0 opt;
  assert (Zone.equal opt.zone Stack);
  I.check_hidden_info_invariant t
;;

let%test_unit "CR 514.2–3. Cleanup priority comes after this-turn access expires" =
  let t, opt, forest = setup "Jeska's Will" in
  ignore
    (I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Khârn the Betrayer")
     : Cr_object.t);
  I.set_phase t ~active:Seat_0 Postcombat_main;
  Control_change_test.reins t;
  I.set_phase t ~active:Seat_0 End_step;
  playable t opt forest ~expected:true;
  reach t Cleanup Seat_0;
  [%test_eq: string list] [ "Khârn Sigil of Corruption" ] (I.stack_labels t);
  playable t opt forest ~expected:false
;;

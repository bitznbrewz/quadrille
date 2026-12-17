open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test

(* Frostboil Snarl 7137aae6-260d-41de-8b4e-42a8cf752697 *)
let shown t (card : Cr_object.t) viewer =
  List.exists
    (Cr_engine.project_for_seat t viewer).privately_revealed_to_me
    ~f:(fun (_, seen) -> Ids.Card_instance_id.equal card.id seen.instance_id)
;;

let%test_unit "CR 701.20a. A Snarl shows only the chosen card and does not keep showing \
               it on later actions"
  =
  List.iter [ true; false ] ~f:(fun cast_bolt ->
    let t = Deck_card_test.setup_snarl () in
    let put name = I.put_in_hand t ~owner:Seat_0 (from_catalog name) in
    let snarl = put "Frostboil Snarl" in
    let pick = put "Steam Vents" in
    let other = put "Island" in
    let bolt = put "Lightning Bolt" in
    let reveal viewer = Cr_engine.reveal_card_to_seat t ~card_id:pick.id ~viewer in
    if cast_bolt then reveal Seat_2;
    Deck_card_test.play_land t snarl;
    A.choose t [ "Steam Vents" ];
    ignore (priority t Seat_0 : Action.Legal_choice.t list);
    assert (not snarl.tapped);
    let check () =
      List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun seat ->
        assert (shown t pick seat && not (shown t other seat)));
      I.check_hidden_info_invariant t
    in
    check ();
    assert (
      Result.is_error (Cr_engine.apply_action t Seat_1 (Pass { standing_yield = None })));
    check ();
    if cast_bolt
    then (
      reveal Seat_3;
      cast t Seat_0 bolt ~target:(Player Seat_1))
    else pass t Seat_0;
    [%test_eq: Zone.t] Hand pick.zone;
    assert (not (Card.Visibility.equal pick.visibility Public));
    assert (not (shown t pick Seat_1));
    [%test_eq: bool] cast_bolt (shown t pick Seat_2);
    [%test_eq: bool] cast_bolt (shown t pick Seat_3);
    Cr_engine.invariant t;
    I.check_hidden_info_invariant t)
;;

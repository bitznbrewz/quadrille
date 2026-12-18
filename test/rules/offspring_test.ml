open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
open Face_timing_test

(* Coruscation Mage 88bb91b5-2ccd-4ce9-8cd4-e54d63c12abf and Urza, Lord High Artificer
   e87906d2-db1a-4e19-b910-adb4eb339945. *)
let mage = "Coruscation Mage"

(* Use Urza's actual activation with a one-card library after the opening draw. *)
let spin name =
  let decks =
    List.map (force pod) ~f:(fun (seat, (deck : Deck.t)) ->
      ( seat
      , if Seat.equal seat Seat_0
        then { deck with mainboard = List.take deck.mainboard 7 }
        else deck ))
  in
  let t = Cr_rules_test.make_test_engine ~decks () in
  Cr_engine.set_check_invariants t true;
  I.set_phase t ~active:Seat_0 Precombat_main;
  List.iter (I.seats t) ~f:(fun seat -> I.set_hold_priority t seat true);
  let card = top t name in
  let urza = put t "Urza, Lord High Artificer" in
  I.add_mana t Seat_0 Colorless 5;
  A.activate t urza "Exile and play";
  settle t;
  [%test_eq: Zone.t] Exile card.zone;
  t, card
;;

let%test_unit "CR 118.9a. Urza permits a choice of faces but excludes a second \
               alternative cost"
  =
  List.iter
    [ falcon, "Disguise"; "Cyclonic Rift", "Overload"; birgi, "Harnfel" ]
    ~f:(fun (name, mode) ->
      let t, card = spin name in
      ignore (put ~owner:Seat_1 t "Grizzly Bears" : Cr_object.t);
      I.add_mana t Seat_0 (Color U) 7;
      I.set_phase t ~active:Seat_0 Precombat_main;
      let choices = labels t card in
      assert (not (List.is_empty choices));
      [%test_eq: bool]
        (String.equal name birgi)
        (List.exists choices ~f:(String.is_substring ~substring:mode));
      if String.equal name birgi
      then (
        A.activate t card mode;
        [%test_eq: int] 0 card.mana_spent_total;
        settle t;
        [%test_eq: string] harnfel (Cr_object.name card)))
;;

let cast_for_extra ~citadel_cast ~extra ~pay =
  let t, card =
    if citadel_cast
    then (
      let t = engine () in
      board t citadel;
      t, top t mage)
    else spin mage
  in
  I.add_mana t Seat_0 Colorless extra;
  I.set_phase t ~active:Seat_0 Precombat_main;
  let options = labels t card in
  [%test_eq: int] (if extra = 2 then 2 else 1) (List.length options);
  [%test_eq: bool] (extra = 2) (has t card "Offspring");
  A.activate t card (if pay then "Offspring" else mage);
  [%test_eq: int] (if citadel_cast then 38 else 40) (I.life t Seat_0);
  [%test_eq: int] (if pay then 2 else 0) card.mana_spent_total;
  [%test_eq: bool]
    pay
    (List.mem
       (List.hd_exn (I.stack_entries t)).announcements
       "Offspring"
       ~equal:String.equal);
  settle t;
  [%test_eq: int] (Bool.to_int pay) (List.length (Generated_token_test.tokens t))
;;

let exercise ~citadel_cast =
  List.iter [ 0; 1; 2 ] ~f:(fun extra -> cast_for_extra ~citadel_cast ~extra ~pay:false);
  cast_for_extra ~citadel_cast ~extra:2 ~pay:true
;;

let%test_unit "CR 118.8a, 702.175a. Citadel permits a separate offspring payment" =
  exercise ~citadel_cast:true
;;

let%test_unit "CR 118.8a, 702.175a. Urza never waives the offspring payment" =
  exercise ~citadel_cast:false
;;

let%test_unit "CR 603.6a. Dress Down suppresses the offspring trigger on entry" =
  let t = engine () in
  board t "Dress Down";
  let obj = hand t mage in
  I.add_mana t Seat_0 (Color R) 4;
  A.activate t obj "Offspring";
  ignore
    (until t (fun () -> Zone.equal obj.zone Battlefield) : Seat.t * Action.Prompt_kind.t);
  [%test_eq: string list] [] (I.stack_labels t);
  [%test_eq: int] 4 obj.mana_spent_total;
  assert (List.is_empty (Generated_token_test.tokens t))
;;

let%test_unit "CR 707.2, 707.9b. The token copies the mana cost even after the Mage \
               leaves"
  =
  List.iter [ false; true ] ~f:(fun bounce ->
    let t = engine () in
    let obj = hand t mage in
    let answer = I.put_in_hand t ~owner:Seat_1 (from_catalog "Boomerang") in
    I.add_mana t Seat_1 (Color U) 2;
    I.add_mana t Seat_0 (Color R) 4;
    A.activate t obj "Offspring";
    ignore
      (until t (fun () -> Zone.equal obj.zone Battlefield)
       : Seat.t * Action.Prompt_kind.t);
    [%test_eq: string list] [ "Offspring" ] (I.stack_labels t);
    if bounce
    then (
      pass t Seat_0;
      cast t Seat_1 answer ~target:(Permanent obj.id));
    settle t;
    [%test_eq: Zone.t] (if bounce then Hand else Battlefield) obj.zone;
    let token = Generated_token_test.single t in
    let ev = Generated_token_test.eval t token in
    [%test_eq: int] 2 ev.mana_value;
    [%test_eq: Card.Mana_cost.t]
      (Cr_object.For_view.oracle obj).mana_cost
      (Cr_object.For_view.oracle token).mana_cost;
    [%test_eq: int option * int option] (Some 1, Some 1) (ev.power, ev.toughness);
    [%test_eq: Card.Color.t list] [ R ] ev.colors;
    assert (
      Evaluated_characteristics.has_creature_type ev "Otter"
      && Evaluated_characteristics.has_creature_type ev "Wizard"))
;;

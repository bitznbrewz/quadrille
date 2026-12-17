open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
open Graveyard_arrival_test
open Graveyard_order_test

let attach t owner (host : Cr_object.t) =
  let aura = put t owner "Curiosity" in
  I.attach_to t ~attachment_id:aura.id ~target_id:host.id;
  aura
;;

let prompt t =
  match decision t with
  | seat, Choose_options { header; options; _ } -> seat, header, options
  | seat, Priority _ -> failwith ("Priority from " ^ Seat.to_string seat)
  | _ -> failwith "Expected an options prompt"
;;

let%test_unit "Mixed simultaneous public legend and graveyard decisions retain prior \
               notices"
  =
  let t = engine () in
  let keep, lose = Legend_choice_test.pair t Seat_0 Seat_0 Legend_choice_test.liesa in
  let a = put t Seat_1 "Grizzly Bears" in
  let b = put t Seat_1 "Llanowar Elves" in
  a.damage_marked <- 4;
  b.damage_marked <- 4;
  let _, i = Legend_choice_test.expect_keep t Seat_0 keep lose in
  Legend_choice_test.choose t Seat_0 i;
  let seat, header, _ = prompt t in
  [%test_eq: Seat.t] Seat_1 seat;
  [%test_eq: Zone.t] Battlefield lose.zone;
  order t Seat_1 [ a; b ];
  settle t;
  [%test_eq: Zone.t] Graveyard lose.zone;
  assert (String.is_substring header ~substring:(Legend_choice_test.tag keep))
;;

let%test_unit "Active owner chooses graveyard order when another player has a \
               simultaneous commander decision"
  =
  let t, liesa = Commander_zones_test.setup () in
  let a = attach t Seat_0 liesa
  and b = attach t Seat_0 liesa in
  ignore (cast_wipe t Seat_0 : Cr_object.t);
  let seat, _, _ = prompt t in
  [%test_eq: Zone.t list]
    [ Graveyard; Battlefield; Battlefield ]
    [ liesa.zone; a.zone; b.zone ];
  [%test_eq: Seat.t] Seat_0 seat;
  order t Seat_0 [ a; b ];
  [%test_eq: Zone.t] Battlefield a.zone;
  Commander_zones_test.owner_choice
    ~prior:(label a)
    t
    liesa
    ~before:Graveyard
    ~alternative:"Leave in graveyard";
  Commander_zones_test.answer t ~return:false;
  settle t;
  [%test_eq: Zone.t list]
    [ Graveyard; Graveyard; Graveyard ]
    [ a.zone; b.zone; liesa.zone ]
;;

let%test_unit "Command-zone decision made before another owner orders is announced" =
  let t, liesa = Commander_zones_test.setup () in
  let a = attach t Seat_2 liesa
  and b = attach t Seat_2 liesa in
  ignore (cast_wipe t Seat_0 : Cr_object.t);
  Commander_zones_test.owner_choice
    t
    liesa
    ~before:Graveyard
    ~alternative:"Leave in graveyard";
  Commander_zones_test.answer t ~return:true;
  let seat, header, _ = prompt t in
  [%test_eq: Seat.t] Seat_2 seat;
  [%test_eq: Zone.t] Graveyard liesa.zone;
  order t Seat_2 [ b; a ];
  settle t;
  [%test_eq: Zone.t] Command liesa.zone;
  assert (String.is_substring header ~substring:"chose command zone")
;;

let%test_unit "CR 101.4c. A single owner chooses whether to answer for the commander or \
               the Auras first"
  =
  List.iter [ true; false ] ~f:(fun command_first ->
    let t, liesa = Commander_zones_test.setup () in
    let a = attach t Seat_1 liesa
    and b = attach t Seat_1 liesa in
    ignore (cast_wipe t Seat_0 : Cr_object.t);
    let seat, header, options = prompt t in
    [%test_eq: Seat.t] Seat_1 seat;
    assert (String.is_substring header ~substring:"order of your state-based decisions");
    [%test_eq: int] 2 (List.length options);
    let command =
      List.findi_exn options ~f:(fun _ s ->
        String.is_substring s ~substring:"Command zone")
      |> fst
    in
    let i = if command_first then command else 1 - command in
    assert (
      Result.is_error (Cr_engine.apply_action t Seat_1 (Choose_option_indices [ i; i ])));
    act t Seat_1 (Choose_option_indices [ i; 1 - i ]);
    let answer () =
      Commander_zones_test.owner_choice
        t
        liesa
        ~before:Graveyard
        ~alternative:"Leave in graveyard";
      Commander_zones_test.answer t ~return:true
    in
    if command_first then answer ();
    order t Seat_1 [ a; b ];
    if not command_first then answer ();
    settle t;
    [%test_eq: Zone.t] Command liesa.zone;
    [%test_eq: Ids.Card_instance_id.t list] (ids [ a; b ]) (grave t Seat_1))
;;

let%test_unit "CR 101.4d. A borrowed legend can restart APNAP before a later seat chooses"
  =
  let t = engine () in
  let me, borrowed = Legend_choice_test.pair t Seat_1 Seat_0 Legend_choice_test.liesa in
  let last, other = Legend_choice_test.pair t Seat_2 Seat_3 "Zedruu the Greathearted" in
  let dead = put t Seat_0 "Grizzly Bears" in
  dead.damage_marked <- 5;
  let _, i = Legend_choice_test.expect_keep t Seat_1 me borrowed in
  Legend_choice_test.choose t Seat_1 i;
  order t Seat_0 [ borrowed; dead ];
  let _, i = Legend_choice_test.expect_keep ~previous:borrowed t Seat_2 last other in
  [%test_eq: Zone.t] Battlefield borrowed.zone;
  Legend_choice_test.choose t Seat_2 i;
  settle t;
  [%test_eq: Ids.Card_instance_id.t list] (ids [ borrowed; dead ]) (grave t Seat_0)
;;

let%test_unit "CR 101.4d. Keeping a borrowed legend creates no new choice for its owner" =
  let t = engine () in
  let me, borrowed = Legend_choice_test.pair t Seat_1 Seat_0 Legend_choice_test.liesa in
  let last, other = Legend_choice_test.pair t Seat_2 Seat_3 "Zedruu the Greathearted" in
  let dead = put t Seat_0 "Grizzly Bears" in
  dead.damage_marked <- 5;
  let _, i = Legend_choice_test.expect_keep t Seat_1 borrowed me in
  Legend_choice_test.choose t Seat_1 i;
  let _, i = Legend_choice_test.expect_keep ~previous:borrowed t Seat_2 last other in
  [%test_eq: Zone.t] Battlefield dead.zone;
  Legend_choice_test.choose t Seat_2 i;
  settle t;
  [%test_eq: Zone.t] Battlefield borrowed.zone;
  [%test_eq: Ids.Card_instance_id.t list] [ dead.id ] (grave t Seat_0)
;;

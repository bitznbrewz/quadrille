open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
open Graveyard_arrival_test
open Graveyard_order_test
module C = Commander_zones_test

let options t seat =
  match decision t with
  | actual, Choose_options { header; options; _ } ->
    [%test_eq: Seat.t] seat actual;
    header, options
  | _ -> failwith "Missing card choice"
;;

let choose t seat cards =
  let _, labels = options t seat in
  let indices =
    List.map cards ~f:(fun card ->
      List.findi_exn labels ~f:(fun _ s -> String.equal s (label card)) |> fst)
  in
  act t seat (Choose_option_indices indices)
;;

let reject t seat indices =
  let before = decision t in
  assert (Result.is_error (Cr_engine.apply_action t seat (Choose_option_indices indices)));
  [%test_eq: Seat.t * Action.Prompt_kind.t] before (decision t)
;;

(* Gifts Ungiven — 58aec411-167d-4709-8560-793eaaed62c5 *)
let gifts t owner =
  let spell = I.put_in_hand t ~owner (from_catalog "Gifts Ungiven") in
  I.add_mana t owner (Color U) 4;
  cast t owner spell ~target:(Player Seat_3);
  await t;
  spell
;;

let revealed t viewer =
  let shown = (Cr_engine.project_for_seat t viewer).privately_revealed_to_me in
  List.filter_map shown ~f:(fun (owner, c) ->
    Option.some_if (Seat.equal owner Seat_0) c.instance_id)
  |> List.sort ~compare:Ids.Card_instance_id.compare
;;

let%test_unit "CR 701.20, 701.23. The search stays private until all four different \
               names are revealed"
  =
  let t = engine () in
  let a = top t Seat_0 "Opt"
  and duplicate = top t Seat_0 "Opt" in
  let b = top t Seat_0 "Ponder"
  and c = top t Seat_0 "Grizzly Bears"
  and d = top t Seat_0 "Shivan Dragon" in
  let selected = [ a; b; c; d ] in
  let check cards =
    List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun s ->
      [%test_eq: Ids.Card_instance_id.t list]
        (List.sort (ids cards) ~compare:Ids.Card_instance_id.compare)
        (revealed t s))
  in
  let spell = gifts t Seat_0 in
  choose t Seat_0 [ a ];
  assert (not (List.mem (snd (options t Seat_0)) (label duplicate) ~equal:String.equal));
  List.iter [ b; c ] ~f:(fun obj -> choose t Seat_0 [ obj ]);
  check [];
  choose t Seat_0 [ d ];
  check selected;
  [%test_eq: string list] (List.map selected ~f:label) (snd (options t Seat_3));
  reject t Seat_0 [ 0; 1 ];
  reject t Seat_3 [ 2; 2 ];
  reject t Seat_3 [ 3; 4 ];
  choose t Seat_3 [ a; c ];
  check selected;
  List.iter selected ~f:(fun o -> [%test_eq: Zone.t] Library o.zone);
  order t Seat_0 [ c; a ];
  settle t;
  check [];
  [%test_eq: Zone.t list] [ Hand; Hand; Library ] [ b.zone; d.zone; duplicate.zone ];
  [%test_eq: Ids.Card_instance_id.t list] (ids [ spell; c; a ]) (grave t Seat_0);
  let summary =
    List.find_map_exn (Cr_engine.events t) ~f:(fun e ->
      match e.payload with
      | Stack_resolved { card_name = "Gifts Ungiven"; effect_summary; _ } ->
        Some effect_summary
      | _ -> None)
  in
  List.iter selected ~f:(fun o ->
    assert (String.is_substring summary ~substring:o.oracle.name))
;;

let%test_unit "CR 404.3. The Gifts owner can stop early and order both graveyard cards \
               independently"
  =
  List.iter [ 0; 1; 2 ] ~f:(fun count ->
    let t = engine () in
    let selected =
      List.take [ top t Seat_0 "Grizzly Bears"; top t Seat_0 "Ponder" ] count
    in
    let before = ids (I.library t Seat_0) in
    let spell = gifts t Seat_0 in
    List.iter selected ~f:(fun card -> choose t Seat_0 [ card ]);
    choose t Seat_0 [];
    if count > 0 then choose t Seat_3 selected;
    if count = 2
    then (
      [%test_eq: Ids.Card_instance_id.t list] before (ids (I.library t Seat_0));
      order t Seat_0 (List.rev selected));
    settle t;
    [%test_eq: Ids.Card_instance_id.t list]
      (ids (spell :: List.rev selected))
      (grave t Seat_0);
    let after = ids (I.library t Seat_0) in
    [%test_eq: int] (List.length before - count) (List.length after);
    assert (not (List.equal Ids.Card_instance_id.equal (List.drop before count) after)))
;;

let%test_unit "CR 903.9b. A revealed commander headed to hand gets a real replacement \
               before any move"
  =
  List.iter [ false; true ] ~f:(fun return ->
    let t, liesa = C.setup () in
    C.tuck t liesa ~top:true ~return:false;
    let a = top t Seat_1 "Opt"
    and b = top t Seat_1 "Ponder" in
    I.set_phase t ~active:Seat_1 Precombat_main;
    let spell = gifts t Seat_1 in
    List.iter [ liesa; a; b ] ~f:(fun o -> choose t Seat_1 [ o ]);
    choose t Seat_1 [];
    choose t Seat_3 [ b; a ];
    C.owner_choice t liesa ~before:Library ~alternative:"Put into hand";
    C.answer t ~return;
    [%test_eq: Zone.t list] [ Library; Library; Library ] [ a.zone; b.zone; liesa.zone ];
    order t Seat_1 [ a; b ];
    settle t;
    [%test_eq: Zone.t] (if return then Command else Hand) liesa.zone;
    [%test_eq: Ids.Card_instance_id.t list] (ids [ spell; a; b ]) (grave t Seat_1))
;;

let%test_unit "CR 903.9a, 614.6. A Gifts commander heading to the graveyard or exile \
               gets only the later choice"
  =
  List.iter [ false; true ] ~f:(fun replaced ->
    let t, liesa = C.setup () in
    C.tuck t liesa ~top:true ~return:false;
    if replaced then ignore (put t Seat_2 "Rest in Peace" : Cr_object.t);
    let a = top t Seat_1 "Opt"
    and b = top t Seat_1 "Ponder" in
    I.set_phase t ~active:Seat_1 Precombat_main;
    let spell = gifts t Seat_1 in
    List.iter [ a; liesa; b ] ~f:(fun o -> choose t Seat_1 [ o ]);
    choose t Seat_1 [];
    choose t Seat_3 [ liesa; b ];
    if not replaced then order t Seat_1 [ b; liesa ];
    let dest = if replaced then Zone.Exile else Graveyard in
    C.owner_choice
      t
      liesa
      ~before:dest
      ~alternative:(if replaced then "Leave in exile" else "Leave in graveyard");
    [%test_eq: Zone.t list] [ Hand; dest; dest ] [ a.zone; b.zone; spell.zone ];
    [%test_eq: int] 1 (C.resolved t "Gifts Ungiven");
    C.answer t ~return:true;
    settle t;
    [%test_eq: Zone.t] Command liesa.zone)
;;

let%test_unit "A commander outside the revealed Gifts set stays hidden without a \
               replacement prompt"
  =
  let t, liesa = C.setup () in
  C.tuck t liesa ~top:true ~return:false;
  let a = top t Seat_1 "Opt"
  and b = top t Seat_1 "Ponder"
  and c = top t Seat_1 "Island" in
  I.set_phase t ~active:Seat_1 Precombat_main;
  ignore (gifts t Seat_1 : Cr_object.t);
  List.iter [ a; b; c ] ~f:(fun o -> choose t Seat_1 [ o ]);
  choose t Seat_1 [];
  assert (not (Card.Visibility.is_visible_to liesa.visibility Seat_3));
  choose t Seat_3 [ a; b ];
  order t Seat_1 [ a; b ];
  settle t;
  [%test_eq: Zone.t list] [ Library; Hand ] [ liesa.zone; c.zone ]
;;

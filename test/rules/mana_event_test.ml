open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let put t name = I.put_on_battlefield t ~owner:Seat_0 (from_catalog name)

let pay t ?(generic = 0) colored =
  let spell = Cr_rules_test.mk_card ~types:[ Instant ] ~generic ~colored "Payment" in
  cast t Seat_0 (I.put_in_hand t ~owner:Seat_0 spell)
;;

let changes t =
  Cr_engine.events t
  |> List.filter_map ~f:(fun (event : Event.t) ->
    match event.payload with
    | Life_changed
        { seat = Seat_0
        ; old_life
        ; new_life
        ; cause = Noncombat_damage { source_name; _ }
        ; _
        } -> Some (source_name, old_life - new_life)
    | Life_changed { seat = Seat_0; old_life; new_life; cause = Life_payment; _ } ->
      Some ("Paid", old_life - new_life)
    | _ -> None)
  |> List.sort ~compare:[%compare: string * int]
;;

let%test_unit "CR 120.7, 605.3b. Each land or Talisman is the source of its own damage" =
  let cases : (string * Card.Color.t) list =
    [ "Adarkar Wastes", W
    ; "Battlefield Forge", W
    ; "Caves of Koilos", B
    ; "Karplusan Forest", G
    ; "Llanowar Wastes", G
    ; "Shivan Reef", R
    ; "Underground River", B
    ; "Talisman of Conviction", W
    ; "Talisman of Creativity", R
    ; "Talisman of Dominance", B
    ; "Talisman of Hierarchy", W
    ; "Talisman of Progress", U
    ]
  in
  List.iter cases ~f:(fun (name, c) ->
    let t = engine () in
    let ghyrson = put t "Ghyrson Starn, Kelermorph" in
    let other, color =
      if String.equal name "Adarkar Wastes"
      then "Underground River", Card.Color.B
      else "Adarkar Wastes", W
    in
    let a = put t name in
    let b = put t other in
    pay t [ c; color ];
    assert (a.tapped && b.tapped);
    [%test_eq: int] 38 (I.life t Seat_0);
    [%test_eq: (string * int) list]
      (List.sort [ name, 1; other, 1 ] ~compare:[%compare: string * int])
      (changes t);
    Cr_rules_test.order_triggers t Seat_0 2;
    [%test_eq: int]
      2
      (List.count (I.stack_entries t) ~f:(fun i ->
         Ids.Card_instance_id.equal i.source_card_id ghyrson.id));
    settle t;
    [%test_eq: int] 34 (I.life t Seat_0))
;;

let%test_unit "Ancient Tomb deals two at once and a colorless Talisman activation deals \
               none"
  =
  List.iter [ false; true ] ~f:(fun colored ->
    let t = engine () in
    List.iter
      [ "Ghyrson Starn, Kelermorph"; "Ancient Tomb"; "Talisman of Progress" ]
      ~f:(fun name -> ignore (put t name : Cr_object.t));
    pay t ~generic:(if colored then 2 else 3) (if colored then [ W ] else []);
    [%test_eq: (string * int) list]
      ([ "Ancient Tomb", 2 ] @ if colored then [ "Talisman of Progress", 1 ] else [])
      (changes t);
    [%test_eq: int] (if colored then 2 else 1) (List.length (I.stack_entries t));
    settle t;
    [%test_eq: int] (if colored then 35 else 38) (I.life t Seat_0))
;;

let%test_unit "CR 119.4. Each one-life activation separately triggers Font of Agonies" =
  let cases : (string * Card.Color.t) list =
    [ "Fiery Islet", U
    ; "Silent Clearing", B
    ; "Nurturing Peatland", G
    ; "Sunbaked Canyon", R
    ; "Spire of Industry", W
    ]
  in
  List.iter cases ~f:(fun (name, c) ->
    let t = engine () in
    let font = put t "Font of Agonies" in
    ignore (put t "Darksteel Relic" : Cr_object.t);
    let a = put t name in
    let other, color =
      if String.equal name "Fiery Islet"
      then "Silent Clearing", Card.Color.B
      else "Fiery Islet", U
    in
    let b = put t other in
    pay t [ c; color ];
    assert (a.tapped && b.tapped);
    [%test_eq: (string * int) list] [ "Paid", 1; "Paid", 1 ] (changes t);
    Cr_rules_test.order_triggers t Seat_0 2;
    settle t;
    [%test_eq: int] 2 (Cr_object.counter_count font Blood);
    [%test_eq: int] 38 (I.life t Seat_0))
;;

let%test_unit "K'rrik pays for the black symbol independently of a Horizon land \
               activation"
  =
  let t = engine () in
  let font = put t "Font of Agonies" in
  let islet = put t "Fiery Islet" in
  ignore (put t "K'rrik, Son of Yawgmoth" : Cr_object.t);
  pay t [ B; U ];
  assert islet.tapped;
  [%test_eq: (string * int) list] [ "Paid", 1; "Paid", 2 ] (changes t);
  Cr_rules_test.order_triggers t Seat_0 3;
  settle t;
  [%test_eq: int] 3 (Cr_object.counter_count font Blood);
  [%test_eq: int] 37 (I.life t Seat_0)
;;

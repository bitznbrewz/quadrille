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
    List.iter [ Seat.Seat_0; Seat_1; Seat_2; Seat_3 ] ~f:(fun s ->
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
    assert (String.is_substring summary ~substring:(Cr_object.physical_name o)))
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

(* Promise of Loyalty — e1d294e8-67b1-4a4a-86b8-f98f28a327d9 *)
let promise t owner =
  let spell = I.put_in_hand t ~owner (from_catalog "Promise of Loyalty") in
  I.add_mana t owner (Color W) 5;
  cast t owner spell;
  await t;
  spell
;;

let%test_unit "CR 101.4b, 701.21. Keep choices use current control, while the owner \
               orders sacrifices"
  =
  let t = engine ~active:Seat_2 () in
  let borrowed = put t Seat_0 "Llanowar Elves" in
  Control_elim_test.grant t borrowed Seat_2;
  let first = put t Seat_2 "Grizzly Bears"
  and second = put t Seat_0 "Grizzly Bears" in
  let dragon = put t Seat_0 "Shivan Dragon" in
  let spell = promise t Seat_2 in
  let choices seat = snd (options t seat) in
  assert (List.mem (choices Seat_2) (label borrowed) ~equal:String.equal);
  reject t Seat_0 [ 0 ];
  reject t Seat_2 [ 0; 1 ];
  choose t Seat_2 [ first ];
  let header, choices = options t Seat_0 in
  assert (String.is_substring header ~substring:(label first));
  assert (not (List.mem choices (label borrowed) ~equal:String.equal));
  [%test_eq: int] 0 (Cr_object.counter_count first Vow);
  choose t Seat_0 [ second ];
  [%test_eq: Zone.t list]
    [ Battlefield; Battlefield; Stack ]
    [ borrowed.zone; dragon.zone; spell.zone ];
  order t Seat_0 [ borrowed; dragon ];
  settle t;
  [%test_eq: Ids.Card_instance_id.t list] (ids [ borrowed; dragon ]) (grave t Seat_0);
  List.iter [ first; second ] ~f:(fun obj ->
    [%test_eq: int] 1 (Cr_object.counter_count obj Vow));
  Control_elim_test.grant t ~id:10001 second Seat_3;
  let evaluated () = Option.value_exn (I.evaluated_object t second.id) in
  [%test_eq: Seat.t] Seat_3 (evaluated ()).controller;
  assert (List.mem (evaluated ()).cant_attack_seats Seat_2 ~equal:Seat.equal);
  [%test_eq: int] 1 (Cr_object.remove_counters second Vow 1);
  assert (List.is_empty (evaluated ()).cant_attack_seats)
;;

let%test_unit "CR 603.10a. A sacrificed Meren sees every other sacrifice, in either order"
  =
  List.iter [ false; true ] ~f:(fun first ->
    List.iter [ false; true ] ~f:(fun replaced ->
      let t = engine () in
      if replaced then ignore (put t Seat_2 "Rest in Peace" : Cr_object.t);
      let put name = put t Seat_0 name in
      let meren, bear =
        if first
        then (
          let m = put "Meren of Clan Nel Toth" in
          m, put "Grizzly Bears")
        else (
          let b = put "Grizzly Bears" in
          put "Meren of Clan Nel Toth", b)
      in
      let keep = put "Llanowar Elves" in
      let spell = promise t Seat_0 in
      choose t Seat_0 [ keep ];
      let ordered = if first then [ meren; bear ] else [ bear; meren ] in
      if not replaced then order t Seat_0 ordered;
      settle t;
      [%test_eq: int] (if replaced then 0 else 1) (I.experience_counters t Seat_0);
      [%test_eq: Ids.Card_instance_id.t list]
        (if replaced then [] else ids (spell :: ordered))
        (grave t Seat_0);
      if replaced
      then List.iter (spell :: ordered) ~f:(fun o -> [%test_eq: Zone.t] Exile o.zone)))
;;

let%test_unit "A public Promise choice reveals only the displayed face of a disguised \
               creature"
  =
  let t = engine () in
  let falcon = I.put_in_hand t ~owner:Seat_0 (from_catalog "Coveted Falcon") in
  I.add_mana t Seat_0 Colorless 3;
  Cr_rules_test.Activation_test.activate t falcon "Disguise";
  settle t;
  let bear = put t Seat_1 "Grizzly Bears" in
  I.set_phase t ~active:Seat_0 Precombat_main;
  ignore (promise t Seat_0 : Cr_object.t);
  act t Seat_0 (Choose_option_indices [ 0 ]);
  let header, _ = options t Seat_1 in
  assert (String.is_substring header ~substring:"Face-down creature");
  assert (not (String.is_substring header ~substring:(Cr_object.physical_name falcon)));
  choose t Seat_1 [ bear ];
  settle t;
  assert (falcon.face_down && Cr_object.counter_count falcon Vow = 1)
;;

let bear_with_vow () =
  let t = engine () in
  let bear = put t Seat_1 "Grizzly Bears" in
  ignore (promise t Seat_0 : Cr_object.t);
  choose t Seat_1 [ bear ];
  settle t;
  [%test_eq: int] 1 (Cr_object.counter_count bear Vow);
  t, bear
;;

let restricted t (obj : Cr_object.t) =
  (Option.value_exn (I.evaluated_object t obj.id)).cant_attack_seats
;;

let%test_unit "CR 702.26f. A vow duration ends on phasing, although its counter stays" =
  List.iter [ false; true ] ~f:(fun phase ->
    let t, bear = bear_with_vow () in
    if phase
    then (
      let spell = I.put_in_hand t ~owner:Seat_1 (from_catalog "Teferi's Protection") in
      I.add_mana t Seat_1 (Color W) 3;
      I.set_phase t ~active:Seat_1 Precombat_main;
      cast t Seat_1 spell;
      settle t;
      assert bear.phased_out);
    I.set_phase t ~active:Seat_1 Untap;
    ignore (priority t Seat_1 : Action.Legal_choice.t list);
    assert (not bear.phased_out);
    [%test_eq: int] 1 (Cr_object.counter_count bear Vow);
    [%test_eq: Seat.t list] (if phase then [] else [ Seat_0 ]) (restricted t bear);
    I.set_phase t ~active:Seat_1 Declare_attackers;
    (match decision t with
     | Seat_1, Declare_attackers { eligible_attackers; _ } ->
       assert (List.mem eligible_attackers bear.id ~equal:Ids.Card_instance_id.equal)
     | _ -> failwith "attackers");
    let result =
      Cr_engine.apply_action
        t
        Seat_1
        (Declare_attackers [ { attacker = bear.id; defender = Seat_0 } ])
    in
    [%test_eq: bool] phase (Result.is_ok result))
;;

let%test_unit "After the last vow leaves, a new Promise does not restore old prohibition" =
  let t, bear = bear_with_vow () in
  [%test_eq: int] 1 (Cr_object.remove_counters bear Vow 1);
  [%test_eq: Seat.t list] [] (restricted t bear);
  I.set_phase t ~active:Seat_2 Precombat_main;
  ignore (promise t Seat_2 : Cr_object.t);
  choose t Seat_1 [ bear ];
  settle t;
  [%test_eq: int] 1 (Cr_object.counter_count bear Vow);
  [%test_eq: Seat.t list] [ Seat_2 ] (restricted t bear)
;;

let%test_unit "A remaining vow sustains the restrictions from both Promises" =
  let t, bear = bear_with_vow () in
  I.set_phase t ~active:Seat_2 Precombat_main;
  ignore (promise t Seat_2 : Cr_object.t);
  choose t Seat_1 [ bear ];
  settle t;
  [%test_eq: int] 2 (Cr_object.counter_count bear Vow);
  [%test_eq: int] 1 (Cr_object.remove_counters bear Vow 1);
  [%test_eq: Seat.t list]
    [ Seat_0; Seat_2 ]
    (List.sort (restricted t bear) ~compare:Seat.compare)
;;

let seen_in_order t seat =
  (Cr_engine.project_for_seat t seat).privately_revealed_to_me
  |> List.filter_map ~f:(fun (s, c) ->
    Option.some_if (Seat.equal s Seat_0) (c.instance_id, c.oracle.name))
;;

let brain ~reverse =
  let t = engine () in
  let give name = I.put_in_hand t ~owner:Seat_0 (from_catalog name) in
  let a = give "Opt" in
  let b = give "Ponder" in
  let brain = give "Brainstorm" in
  let split = give "Gifts Ungiven" in
  I.add_mana t Seat_0 (Color U) 5;
  cast t Seat_0 brain;
  await t;
  let ranked = if reverse then [ b; a ] else [ a; b ] in
  choose t Seat_0 ranked;
  settle t;
  [%test_eq: Ids.Card_instance_id.t list]
    (ids ranked)
    (ids (List.take (I.library t Seat_0) 2));
  cast t Seat_0 split ~target:(Player Seat_3);
  await t;
  List.iter [ a; b ] ~f:(fun o -> choose t Seat_0 [ o ]);
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun s ->
    assert (List.is_empty (seen_in_order t s)));
  choose t Seat_0 [];
  [%test_eq: string list] (List.map [ a; b ] ~f:label) (snd (options t Seat_3));
  let lists = List.map [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(seen_in_order t) in
  choose t Seat_3 [ a; b ];
  order t Seat_0 [ a; b ];
  settle t;
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun s ->
    assert (List.is_empty (seen_in_order t s)));
  lists
;;

let%test_unit "Revealing the same Gifts picks must not distinguish private Brainstorm \
               order"
  =
  let left = brain ~reverse:false in
  let right = brain ~reverse:true in
  [%test_eq: (Ids.Card_instance_id.t * string) list list] left right
;;

let%test_unit "At shuffle a previously shown card left outside the Gifts set stops being \
               visible"
  =
  let t = engine () in
  let hidden = top t Seat_0 "Opt" in
  let original = hidden.timestamp in
  Cr_engine.reveal_card_to_seat t ~card_id:hidden.id ~viewer:Seat_1;
  assert (not (List.is_empty (seen_in_order t Seat_1)));
  ignore (gifts t Seat_0 : Cr_object.t);
  choose t Seat_0 [];
  settle t;
  [%test_eq: Zone.t] Library hidden.zone;
  assert (not (Timestamp.equal original hidden.timestamp));
  [%test_eq: (Ids.Card_instance_id.t * string) list] [] (seen_in_order t Seat_1)
;;

let%test_unit "CR 708.9. A prior graveyard order names only the visible face until the \
               move"
  =
  let t = engine () in
  let falcon = I.put_in_hand t ~owner:Seat_0 (from_catalog "Coveted Falcon") in
  I.add_mana t Seat_0 Colorless 3;
  Cr_rules_test.Activation_test.activate t falcon "Disguise";
  settle t;
  let a = put t Seat_0 "Grizzly Bears"
  and b = put t Seat_0 "Shivan Dragon" in
  let c = put t Seat_1 "Llanowar Elves"
  and d = put t Seat_1 "Grizzly Bears"
  and e = put t Seat_1 "Shivan Dragon" in
  I.set_phase t ~active:Seat_0 Precombat_main;
  ignore (promise t Seat_0 : Cr_object.t);
  choose t Seat_0 [ a ];
  let header, _ = options t Seat_1 in
  assert (not (String.is_substring header ~substring:(Cr_object.physical_name falcon)));
  choose t Seat_1 [ c ];
  order t Seat_0 [ falcon; b ];
  let header, _ = options t Seat_1 in
  [%test_eq: Zone.t] Battlefield falcon.zone;
  assert falcon.face_down;
  let view = Cr_engine.project_for_seat t Seat_1 in
  let shown_falcon_id = I.public_id_for_viewer t ~viewer:(Some Seat_1) falcon.id in
  let face =
    List.find_exn view.battlefield ~f:(fun o ->
      Ids.Card_instance_id.equal o.instance_id shown_falcon_id)
  in
  [%test_eq: string] "Face-down creature" face.oracle.name;
  assert (String.is_substring header ~substring:face.oracle.name);
  order t Seat_1 [ d; e ];
  settle t;
  [%test_eq: Zone.t] Graveyard falcon.zone;
  assert (not (String.is_substring header ~substring:(Cr_object.physical_name falcon)))
;;

let%test_unit "CR 701.20d. Ponder conceals only the reordered cards unless it shuffles" =
  List.iter [ false; true ] ~f:(fun shuffle ->
    let t = engine () in
    let outside = top t Seat_0 "Shivan Dragon" in
    let a = top t Seat_0 "Grizzly Bears" in
    let b = top t Seat_0 "Opt" in
    let c = top t Seat_0 "Island" in
    let ponder = I.put_in_hand t ~owner:Seat_0 (from_catalog "Ponder") in
    List.iter [ a; outside ] ~f:(fun o ->
      Cr_engine.reveal_card_to_seat t ~card_id:o.id ~viewer:Seat_1);
    I.add_mana t Seat_0 (Color U) 1;
    cast t Seat_0 ponder;
    await t;
    choose t Seat_0 [ b; a; c ];
    let remaining = [ outside.id, (Cr_object.physical_name outside) ] in
    [%test_eq: (Ids.Card_instance_id.t * string) list] remaining (seen_in_order t Seat_1);
    Cr_rules_test.Activation_test.choose
      t
      [ (if shuffle then "Shuffle" else "Keep order") ];
    settle t;
    [%test_eq: (Ids.Card_instance_id.t * string) list]
      (if shuffle then [] else remaining)
      (seen_in_order t Seat_1))
;;

open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
open Graveyard_arrival_test

let ids cards = List.map cards ~f:(fun (o : Cr_object.t) -> o.id)
let grave t seat = ids (I.graveyard t seat)

let label (o : Cr_object.t) =
  sprintf "%s (#%d)" (Cr_object.physical_name o) (Ids.Card_instance_id.to_int o.id)
;;

let order ?prior t seat cards =
  let prompt = decision t in
  let n = List.length cards in
  match prompt with
  | actual, Choose_options { header; min_choices; max_choices; options } ->
    [%test_eq: Seat.t] seat actual;
    assert (String.is_substring header ~substring:"graveyard, top first");
    Option.iter prior ~f:(fun names ->
      assert (
        String.is_substring
          header
          ~substring:(String.concat ~sep:", " (List.map names ~f:label))));
    [%test_eq: int * int * int] (n, n, n) (min_choices, max_choices, List.length options);
    let before = List.map Seat.all ~f:(grave t) in
    let indices =
      List.map cards ~f:(fun obj ->
        List.findi_exn options ~f:(fun _ option -> String.equal (label obj) option) |> fst)
    in
    List.iter
      [ Seat.next seat, indices
      ; seat, []
      ; seat, List.init n ~f:(fun _ -> 0)
      ; seat, [ 0; n ]
      ]
      ~f:(fun (s, picks) ->
        assert (Result.is_error (Cr_engine.apply_action t s (Choose_option_indices picks)));
        [%test_eq: Seat.t * Action.Prompt_kind.t] prompt (decision t);
        [%test_eq: Ids.Card_instance_id.t list list]
          before
          (List.map Seat.all ~f:(grave t)));
    act t seat (Choose_option_indices indices)
  | _ ->
    raise_s [%message "Missing graveyard order" (prompt : Seat.t * Action.Prompt_kind.t)]
;;

let cast_wipe t seat =
  let spell = I.put_in_hand t ~owner:seat (from_catalog "Fumigate") in
  I.add_mana t seat (Color W) 5;
  cast t seat spell;
  ignore
    (until t (fun () -> List.is_empty (I.stack_entries t))
     : Seat.t * Action.Prompt_kind.t);
  spell
;;

let%test_unit "CR 101.4b and 404.3. Owners order simultaneous deaths before anything \
               moves"
  =
  List.iter [ true; false ] ~f:(fun reverse ->
    let t = engine () in
    let a = put t Seat_0 "Grizzly Bears" in
    let b = put t Seat_0 "Grizzly Bears" in
    let c = put t Seat_1 "Llanowar Elves" in
    let d = put t Seat_1 "Shivan Dragon" in
    Control_elim_test.grant t b Seat_2;
    let older = I.put_in_graveyard t ~owner:Seat_1 (from_catalog "Opt") in
    ignore (sweep t : Seat.t * Action.Prompt_kind.t);
    let act_spell = List.hd_exn (I.graveyard t Seat_0) in
    [%test_eq: string] "Blasphemous Act" (Cr_object.physical_name act_spell);
    let first = if reverse then [ a; b ] else [ b; a ] in
    order t Seat_0 first;
    List.iter [ a; b; c; d ] ~f:(fun obj -> [%test_eq: Zone.t] Battlefield obj.zone);
    [%test_eq: Ids.Card_instance_id.t list] [ older.id ] (grave t Seat_1);
    order ~prior:first t Seat_1 [ c; d ];
    settle t;
    [%test_eq: Ids.Card_instance_id.t list] (ids (first @ [ act_spell ])) (grave t Seat_0);
    [%test_eq: Ids.Card_instance_id.t list] (ids [ c; d; older ]) (grave t Seat_1))
;;

let%test_unit "Fumigate waits for owner choices, gains life once and finishes on top" =
  let t = engine ~active:Seat_2 () in
  let a = put t Seat_0 "Grizzly Bears" in
  let b = put t Seat_0 "Shivan Dragon" in
  let c = put t Seat_2 "Llanowar Elves" in
  let d = put t Seat_2 "Shivan Dragon" in
  let spell = cast_wipe t Seat_2 in
  order t Seat_2 [ d; c ];
  [%test_eq: int] 40 (I.life t Seat_2);
  [%test_eq: int] 0 (Commander_zones_test.resolved t "Fumigate");
  [%test_eq: Zone.t] Stack spell.zone;
  order ~prior:[ d; c ] t Seat_0 [ a; b ];
  settle t;
  [%test_eq: int] 44 (I.life t Seat_2);
  [%test_eq: int] 1 (Commander_zones_test.resolved t "Fumigate");
  [%test_eq: Ids.Card_instance_id.t list] (ids [ spell; d; c ]) (grave t Seat_2);
  [%test_eq: Ids.Card_instance_id.t list] (ids [ a; b ]) (grave t Seat_0)
;;

let%test_unit "Starfall chooses the gift return after destruction and graveyard ordering" =
  let t = engine () in
  let a = put t Seat_0 "Grizzly Bears" in
  let b = put t Seat_0 "Llanowar Elves" in
  let other = put t Seat_3 "Grizzly Bears" in
  let old = I.put_in_graveyard t ~owner:Seat_0 (from_catalog "Shivan Dragon") in
  let hand = List.length (I.hand t Seat_1) in
  let spell = starfall t ~gift:true in
  ignore
    (until t (fun () -> List.is_empty (I.stack_entries t))
     : Seat.t * Action.Prompt_kind.t);
  [%test_eq: int] (hand + 1) (List.length (I.hand t Seat_1));
  order t Seat_0 [ b; a ];
  [%test_eq: Zone.t] Graveyard other.zone;
  [%test_eq: Ids.Card_instance_id.t list] (ids [ b; a; old ]) (grave t Seat_0);
  (match decision t with
   | Seat_0, Choose_options { options; min_choices = 1; max_choices = 1; _ } ->
     [%test_eq: int] 2 (List.length options)
   | _ -> failwith "Expected a choice of destroyed creatures");
  Cr_rules_test.Activation_test.choose t [ "Grizzly Bears" ];
  settle t;
  [%test_eq: Zone.t] Battlefield a.zone;
  [%test_eq: Ids.Card_instance_id.t list] (ids [ spell; b; old ]) (grave t Seat_0);
  [%test_eq: int] (hand + 1) (List.length (I.hand t Seat_1))
;;

let%test_unit "CR 903.9a. The later commander decision sees the ordered graveyard" =
  let t, liesa = Commander_zones_test.setup ~stolen:true () in
  let bear = put t Seat_1 "Grizzly Bears" in
  ignore (cast_wipe t Seat_0 : Cr_object.t);
  order t Seat_1 [ bear; liesa ];
  Commander_zones_test.owner_choice
    t
    liesa
    ~before:Graveyard
    ~alternative:"Leave in graveyard";
  [%test_eq: Ids.Card_instance_id.t list] (ids [ bear; liesa ]) (grave t Seat_1);
  Commander_zones_test.answer t ~return:true;
  settle t;
  [%test_eq: Zone.t] Command liesa.zone;
  [%test_eq: Ids.Card_instance_id.t list] [ bear.id ] (grave t Seat_1)
;;

let%test_unit "CR 614.6. Replaced cards need no graveyard order" =
  let t = engine () in
  let a = put t Seat_2 "Grizzly Bears" in
  let b = put t Seat_2 "Llanowar Elves" in
  ignore (put t Seat_3 "Rest in Peace" : Cr_object.t);
  let spell = cast_wipe t Seat_0 in
  settle t;
  List.iter [ a; b; spell ] ~f:(fun obj -> [%test_eq: Zone.t] Exile obj.zone);
  [%test_eq: int] 42 (I.life t Seat_0)
;;

let top t owner name = I.put_on_top_of_library t ~owner (from_catalog name)

let await t =
  ignore
    (until t (fun () -> List.is_empty (I.stack_entries t))
     : Seat.t * Action.Prompt_kind.t)
;;

let%test_unit "CR 701.17 and 404.3. Mire Triton mills before gaining life" =
  List.iter [ false; true ] ~f:(fun replaced ->
    let t = engine () in
    if replaced then ignore (put t Seat_2 "Rest in Peace" : Cr_object.t);
    let a = top t Seat_0 "Grizzly Bears" in
    let b = top t Seat_0 "Opt" in
    let triton = I.put_in_hand t ~owner:Seat_0 (from_catalog "Mire Triton") in
    I.add_mana t Seat_0 (Color B) 2;
    cast t Seat_0 triton;
    if not replaced
    then (
      await t;
      [%test_eq: int] 40 (I.life t Seat_0);
      [%test_eq: Zone.t list] [ Library; Library ] [ a.zone; b.zone ];
      order t Seat_0 [ b; a ]);
    settle t;
    [%test_eq: int] 42 (I.life t Seat_0);
    [%test_eq: Ids.Card_instance_id.t list]
      (if replaced then [] else ids [ b; a ])
      (grave t Seat_0);
    if replaced then [%test_eq: Zone.t list] [ Exile; Exile ] [ a.zone; b.zone ])
;;

let%test_unit "Folio of Fancies waits for all three owners in turn order" =
  let t = engine ~active:Seat_2 () in
  let folio = put t Seat_2 "Folio of Fancies" in
  I.add_mana t Seat_2 (Color U) 3;
  let seats = [ Seat.Seat_3; Seat_0; Seat_1 ] in
  let expected seat = List.take (I.library t seat) (List.length (I.hand t seat)) in
  let groups = List.map seats ~f:(fun s -> s, expected s) in
  let index =
    Cr_rules_test.find_choice_idx (priority t Seat_2) ~f:(function
      | Action.Legal_choice.Cast_spell { card_id; card_name = label; _ } ->
        Ids.Card_instance_id.equal card_id folio.id
        && String.is_substring label ~substring:"mills"
      | _ -> false)
    |> Option.value_exn
  in
  act t Seat_2 (Choose_legal_index { index; mana_constraint = None });
  await t;
  List.iter groups ~f:(fun (seat, cards) ->
    List.iter seats ~f:(fun owner -> assert (List.is_empty (grave t owner)));
    order t seat cards);
  settle t;
  List.iter groups ~f:(fun (s, cards) ->
    [%test_eq: Ids.Card_instance_id.t list] (ids cards) (grave t s));
  assert (List.is_empty (grave t Seat_2))
;;

let%test_unit "CR 701.25. Surveil selects graveyard order and keeps the remaining \
               library private"
  =
  let name = "Surveil four" in
  let def =
    { (Cr_card_dsl.Card_def.default ~name ~coverage:Full) with
      spell = Resolve (Core (Sequence [ Look_at (Surveil 4); Draw (Controller, Const 1) ]))
    }
  in
  let t = engine ~extra_defs:(String.Map.singleton name def) () in
  let a = top t Seat_0 "Opt" in
  let b = top t Seat_0 "Shivan Dragon" in
  let c = top t Seat_0 "Llanowar Elves" in
  let d = top t Seat_0 "Grizzly Bears" in
  let spell =
    I.put_in_hand t ~owner:Seat_0 (Cr_rules_test.mk_card ~types:[ Instant ] name)
  in
  cast t Seat_0 spell;
  await t;
  Cr_rules_test.Activation_test.choose t [ "Opt"; "Llanowar Elves" ];
  Cr_rules_test.Activation_test.choose t [ "Shivan Dragon"; "Grizzly Bears" ];
  settle t;
  [%test_eq: Ids.Card_instance_id.t list] (ids [ spell; a; c ]) (grave t Seat_0);
  [%test_eq: Zone.t] Hand b.zone;
  [%test_eq: Ids.Card_instance_id.t] d.id (List.hd_exn (I.library t Seat_0)).id
;;

open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
open Attack_tax_test

let krrik t = ignore (put t "K'rrik, Son of Yawgmoth" : Cr_object.t)
let hand t name = I.put_in_hand t ~owner:Seat_0 (from_catalog name)

let paid t =
  Cr_engine.events t
  |> List.sum (module Int) ~f:(fun (e : Event.t) ->
    match e.payload with
    | Life_changed { seat = Seat_0; old_life; new_life; cause = Life_payment; _ } ->
      old_life - new_life
    | _ -> 0)
;;

let extort ?(locked = false) ?(white = false) ?(active = true) ?(pay = true) life =
  let t = engine () in
  if locked
  then (
    let protection = hand t "Teferi's Protection" in
    I.add_mana t Seat_0 (Color W) 3;
    cast t Seat_0 protection;
    settle t);
  ignore (put t "Blind Obedience" : Cr_object.t);
  if active then krrik t;
  let spell = hand t "Mishra's Bauble" in
  I.set_life t Seat_0 life;
  if white then I.add_mana t Seat_0 (Color W) 1;
  I.set_phase t ~active:Seat_0 Precombat_main;
  cast t Seat_0 spell;
  let offered =
    match until t (fun () -> List.is_empty (I.stack_entries t)) with
    | Seat_0, Choose_options { header; _ }
      when String.is_substring header ~substring:"Extort" -> true
    | _, Priority _ -> false
    | _ -> failwith "Unexpected extort decision"
  in
  [%test_eq: bool] (white || (active && (not locked) && life >= 2)) offered;
  if offered
  then Cr_rules_test.Activation_test.choose t [ (if pay then "Pay" else "Decline") ];
  settle t;
  let resolved = offered && pay in
  let payment = if resolved && not white then 2 else 0 in
  [%test_eq: int] payment (paid t);
  [%test_eq: int]
    (life - payment + if resolved && not locked then 3 else 0)
    (I.life t Seat_0);
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun seat ->
    [%test_eq: int] (if resolved then 39 else 40) (I.life t seat))
;;

let%test_unit "CR 118.13b and 702.101a. Extort may spend the last two life before \
               gaining three"
  =
  List.iter [ 1; 2; 3 ] ~f:(fun life -> extort life);
  extort ~pay:false 3
;;

let%test_unit "No extort using life when locked or without K'rrik. White remains an \
               option"
  =
  extort ~active:false 3;
  extort ~active:false ~white:true 3;
  extort ~locked:true 40;
  extort ~locked:true ~white:true 40
;;

let%test_unit "Revival can combine a white payment and two life, or use four life" =
  List.iter
    [ false, 5, 0
    ; false, 1, 2
    ; true, 1, 2
    ; true, 2, 0
    ; true, 3, 0
    ; true, 3, 1
    ; true, 5, 0
    ]
    ~f:(fun (active, life, white) ->
      let t = engine () in
      if active then krrik t;
      let bear = I.put_in_graveyard t ~owner:Seat_0 (from_catalog "Grizzly Bears") in
      let spell = I.put_in_hand t ~owner:Seat_0 (card "Revival") in
      I.set_life t Seat_0 life;
      I.add_mana t Seat_0 (Color W) white;
      let target = Action.Target.Permanent bear.id in
      let legal = white = 2 || (active && life >= 2 * (2 - white)) in
      [%test_eq: bool]
        legal
        (Option.is_some (cast_index ~target (priority t Seat_0) spell));
      if legal
      then (
        cast t Seat_0 ~target spell;
        [%test_eq: int] (2 * (2 - white)) (paid t);
        [%test_eq: int] white spell.mana_spent_total;
        [%test_eq: Card.Color.t list]
          (if white = 0 then [] else [ W ])
          spell.mana_spent_colors;
        settle t;
        [%test_eq: Zone.t] Battlefield bear.zone))
;;

let%test_unit "Batwing Brume sees only spent mana, including the generic payment" =
  List.iter
    [ [ Mana_symbol.Colorless ], []
    ; [ Color U ], [ Card.Color.U ]
    ; [ Color W ], [ W ]
    ; [ Color B ], [ B ]
    ; [ Color W; Color B ], [ W; B ]
    ]
    ~f:(fun (mana, colors) ->
      let t = engine () in
      krrik t;
      let bear = put t "Grizzly Bears" in
      let spell = hand t "Batwing Brume" in
      start t;
      act t Seat_0 (declare [ bear, Seat_1 ]);
      List.iter mana ~f:(fun symbol -> I.add_mana t Seat_0 symbol 1);
      cast t Seat_0 spell;
      [%test_eq: Card.Color.t list] colors spell.mana_spent_colors;
      [%test_eq: int] (List.length mana) spell.mana_spent_total;
      let life_cost = if List.length mana = 1 then 2 else 0 in
      [%test_eq: int] life_cost (paid t);
      finish t;
      let spent color = List.mem colors color ~equal:Card.Color.equal in
      [%test_eq: int] (40 - life_cost - Bool.to_int (spent B)) (I.life t Seat_0);
      [%test_eq: int] (if spent W then 40 else 38) (I.life t Seat_1))
;;

let%test_unit "Paying the generic mana before a hybrid life payment must leave two life" =
  List.iter
    [ "Island", 0; "Fiery Islet", 1; "Ancient Tomb", 2 ]
    ~f:(fun (name, loss) ->
      List.iter [ 1; 2; 3; 4; 5 ] ~f:(fun life ->
        let t = engine () in
        krrik t;
        let source = put t name in
        let spell = hand t "Batwing Brume" in
        I.set_life t Seat_0 life;
        let legal = life >= 2 + loss in
        [%test_eq: bool] legal (Option.is_some (cast_index (priority t Seat_0) spell));
        if legal
        then (
          cast t Seat_0 spell;
          [%test_eq: int] (life - 2 - loss) (I.life t Seat_0);
          [%test_eq: bool] (life > 2 + loss) (I.is_alive t Seat_0))
        else assert ((not source.tapped) && I.life t Seat_0 = life)))
;;

let%test_unit "K'rrik cannot pay for either side of a red-green hybrid" =
  let t = engine () in
  krrik t;
  let emissary = hand t "Burning-Tree Emissary" in
  I.add_mana t Seat_0 (Color G) 1;
  assert (Option.is_none (cast_index (priority t Seat_0) emissary));
  I.add_mana t Seat_0 (Color R) 1;
  I.set_phase t ~active:Seat_0 Precombat_main;
  cast t Seat_0 emissary;
  [%test_eq: int] 0 (paid t)
;;

let%test_unit "Black, reversed hybrid and Phyrexian symbols share a single life budget" =
  let cost = Cr_mana_cost.make ~hybrid:[ B, U ] ~phyrexian:[ R ] [ B ] in
  let pool = Mana_pool.empty () in
  List.iter [ false; true ] ~f:(fun krrik_active ->
    for life_available = 1 to 8 do
      let solve () =
        Cr_mana.solve_payment
          ~cost
          ~pool
          ~sources:[]
          ~krrik_active
          ~life_available
          ~life_due:1
          ()
      in
      [%test_eq: bool] (krrik_active && life_available >= 7) (Option.is_some (solve ()))
    done)
;;

let%test_unit "Hybrid substitution leaves mana for X without paying generic mana in life" =
  let cost = Cr_mana_cost.make ~x_count:1 ~hybrid:[ W, B ] [] in
  let pool = Mana_pool.empty () in
  Mana_pool.add pool (Color W) 1;
  Mana_pool.add pool Colorless 2;
  List.iter [ 1; 2; 3 ] ~f:(fun life_available ->
    [%test_eq: int]
      (if life_available < 2 then 2 else 3)
      (Cr_mana.max_affordable_x
         ~cost
         ~pool
         ~sources:[]
         ~krrik_active:true
         ~life_available
         ()))
;;

let%test_unit "Reserving a Plains for later permits only a payable black substitution" =
  List.iter [ 1; 3 ] ~f:(fun life ->
    let t = engine () in
    krrik t;
    let plains = put t "Plains" in
    let spell = hand t "Batwing Brume" in
    I.set_life t Seat_0 life;
    I.add_mana t Seat_0 Colorless 1;
    let index = cast_index (priority t Seat_0) spell |> Option.value_exn in
    let action =
      Action.Choose_legal_index { index; mana_constraint = Some { leave_open = [ W ] } }
    in
    let result = Cr_engine.apply_action t Seat_0 action in
    [%test_eq: bool] (life >= 2) (Result.is_ok result);
    [%test_eq: int] (if life >= 2 then 2 else 0) (paid t);
    [%test_eq: int] (if life >= 2 then 0 else 1) (pool t);
    assert ((not plains.tapped) && List.is_empty spell.mana_spent_colors))
;;

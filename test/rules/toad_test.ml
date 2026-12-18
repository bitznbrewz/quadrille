open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let attack ?extra_defs ?(owner = Seat.Seat_0) counters =
  let t = engine ~phase:Declare_attackers ?extra_defs () in
  let toad =
    I.put_on_battlefield
      t
      ~owner
      ~controller:Seat_0
      ~summoning_sick:false
      (from_catalog "Twenty-Toed Toad")
  in
  Cr_object.add_counters toad Plus_one counters;
  (match decision t with
   | Seat_0, Declare_attackers _ -> ()
   | _ -> failwith "Expected attack declaration");
  act t Seat_0 (Declare_attackers [ { attacker = toad.id; defender = Seat_1 } ]);
  [%test_eq: int] 1 (List.length (I.stack_entries t));
  t, toad
;;

let respond t (toad : Cr_object.t) spell =
  ignore (priority t Seat_0 : Action.Legal_choice.t list);
  pass t Seat_0;
  let response = I.put_in_hand t ~owner:Seat_1 spell in
  I.add_mana t Seat_1 (Color W) 1;
  cast t Seat_1 response ~target:(Permanent toad.id);
  (* Resolve only the response so the old trigger remains on the stack. *)
  List.iter (I.seats t) ~f:(fun _ ->
    match decision t with
    | seat, Priority _ -> pass t seat
    | _ -> failwith "Expected response priority");
  [%test_eq: int] 1 (List.length (I.stack_entries t))
;;

let resolve t ~wins =
  I.resolve_all_stack t;
  [%test_eq: Event.Game_outcome.t option]
    (Option.some_if wins (Event.Game_outcome.Winner Seat_0))
    (I.outcome t);
  Cr_engine.invariant t;
  I.check_hidden_info_invariant t
;;

let%test_unit "CR 113.7a, 608.2h: Swords exiles Twenty-Toed Toad before its win check" =
  List.iter [ 19; 20 ] ~f:(fun counters ->
    let t, toad = attack counters in
    respond t toad (from_catalog "Swords to Plowshares");
    [%test_eq: Zone.t] Exile toad.zone;
    [%test_eq: int] (40 + 3 + counters) (I.life t Seat_0);
    [%test_eq: int] 0 (Cr_object.counter_count toad Plus_one);
    resolve t ~wins:(counters = 20))
;;

let%test_unit "Toad counts every kind of counter at resolution or immediately before \
               leaving"
  =
  List.iter [ false; true ] ~f:(fun exile ->
    let t, toad = attack 19 in
    Cr_object.add_counters toad Charge 1;
    if exile then respond t toad (from_catalog "Swords to Plowshares");
    resolve t ~wins:true;
    let t, toad = attack 20 in
    [%test_eq: int] 1 (Cr_object.remove_counters toad Plus_one 1);
    if exile then respond t toad (from_catalog "Swords to Plowshares");
    resolve t ~wins:false)
;;

let%test_unit "CR 400.7: a returning Toad cannot change the old trigger's counter total" =
  let blink =
    { (Cr_card_dsl.Card_def.default ~name:"Blink" ~coverage:Full) with
      spell = Resolve (Core (Move_object (Flicker (`Permanent Object_filter.Any))))
    }
  in
  let extra_defs = String.Map.singleton blink.name blink in
  List.iter
    [ 19, 20; 20, 0 ]
    ~f:(fun (before, after) ->
      let t, toad = attack ~extra_defs before in
      let timestamp = toad.timestamp in
      respond t toad (Cr_rules_test.mk_card ~types:[ Instant ] blink.name);
      [%test_eq: Zone.t] Battlefield toad.zone;
      assert (not (Timestamp.equal timestamp toad.timestamp));
      Cr_object.add_counters toad Plus_one after;
      resolve t ~wins:(before = 20))
;;

let%test_unit "A departed Toad checks its controller's current hand size" =
  List.iter [ 19; 20 ] ~f:(fun count ->
    let t, toad = attack ~owner:Seat_2 0 in
    respond t toad (from_catalog "Swords to Plowshares");
    let card = from_catalog "Island" in
    for _ = List.length (I.hand t Seat_0) + 1 to count do
      ignore (I.put_in_hand t ~owner:Seat_0 card : Cr_object.t)
    done;
    resolve t ~wins:(count = 20))
;;

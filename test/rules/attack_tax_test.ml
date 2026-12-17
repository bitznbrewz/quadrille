open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let put ?(owner = Seat.Seat_0) t name = I.put_on_battlefield t ~owner (from_catalog name)
let tax ?(owner = Seat.Seat_1) t name = ignore (put ~owner t name : Cr_object.t)
let pool t = Mana_pool.total (I.mana_pool t Seat_0)
let mana t amount = I.add_mana t Seat_0 Colorless amount
let walker_name = "Tezzeret, Master of the Bridge"

let walker t owner =
  let o = put ~owner t walker_name in
  Cr_object.add_counters o Loyalty 8;
  o
;;

let start t =
  I.set_phase t ~active:Seat_0 Declare_attackers;
  match decision t with
  | Seat_0, Declare_attackers _ -> ()
  | _ -> failwith "Expected attacker declaration"
;;

let declare assignments =
  Action.Declare_attackers
    (List.map
       assignments
       ~f:(fun ((o : Cr_object.t), defender) : Action.Attack_assignment.t ->
         { attacker = o.id; defender }))
;;

let reject t assignments =
  let before = I.pending_prompt t in
  assert (Result.is_error (Cr_engine.apply_action t Seat_0 (declare assignments)));
  [%test_eq: (Seat.t * Action.Prompt_kind.t) option] before (I.pending_prompt t);
  assert (List.is_empty (I.combat_attackers t));
  List.iter assignments ~f:(fun (o, _) -> assert (not o.tapped))
;;

let expect_targets t names =
  match decision t with
  | Seat_0, Choose_options { options; min_choices = 1; max_choices = 1; _ } ->
    [%test_eq: string list] names options
  | _, prompt ->
    raise_s [%message "Expected attack targets" (prompt : Action.Prompt_kind.t)]
;;

let finish t =
  match until t (fun () -> Phase.equal (I.phase t) End_combat) with
  | _, Priority _ -> ()
  | _, prompt -> raise_s [%message "Unexpected prompt" (prompt : Action.Prompt_kind.t)]
;;

let%test_unit "CR 508.1f-i: an attacking Tribe cannot also tap for the attack tax" =
  let t = engine () in
  let tribe = put t "Llanowar Tribe" in
  tax t "Propaganda";
  start t;
  reject t [ tribe, Seat_1 ];
  [%test_eq: int] 0 (pool t);
  act t Seat_0 (declare []);
  assert (not tribe.tapped);
  [%test_eq: int] 40 (I.life t Seat_1)
;;

let%test_unit "CR 508.1f-i: vigilance leaves the tap available and Vivi needs no tap" =
  let t = engine () in
  let tribe = put t "Llanowar Tribe" in
  I.add_continuous_effect
    t
    { id = 40000
    ; source_id = None
    ; source_controller = Seat_0
    ; timestamp = 40000
    ; duration = Until_end_of_turn
    ; filter = Specific tribe.id
    ; modification = Add_keyword Vigilance
    ; from_static_ability = false
    };
  let vivi = put t "Vivi Ornitier" in
  Cr_object.add_counters vivi Plus_one 2;
  tax t "Ghostly Prison";
  start t;
  act t Seat_0 (declare [ tribe, Seat_1; vivi, Seat_1 ]);
  assert (tribe.tapped && vivi.tapped);
  [%test_eq: int] 1 vivi.activated_this_turn;
  [%test_eq: int] 1 (pool t);
  finish t;
  [%test_eq: int] 35 (I.life t Seat_1)
;;

let%test_unit "CR 508.1i: Urza cannot tap an attacking artifact already tapped to attack" =
  let t = engine () in
  let sentinel = put t "Esper Sentinel" in
  ignore (put t "Urza, Lord High Artificer" : Cr_object.t);
  tax t "Windborn Muse";
  mana t 1;
  start t;
  reject t [ sentinel, Seat_1 ];
  [%test_eq: int] 1 (pool t);
  act t Seat_0 (declare [ sentinel, Seat_2 ]);
  [%test_eq: int] 1 (pool t);
  assert sentinel.tapped
;;

let%test_unit "CR 508.1j: two defenders charge one total and only a nonattacking Tribe \
               may pay"
  =
  let t = engine () in
  let tribe = put t "Llanowar Tribe" in
  let dragon = put t "Shivan Dragon" in
  tax t "Propaganda";
  tax ~owner:Seat_2 t "Ghostly Prison";
  mana t 1;
  start t;
  reject t [ tribe, Seat_1; dragon, Seat_2 ];
  [%test_eq: int] 1 (pool t);
  act t Seat_0 (declare [ dragon, Seat_2 ]);
  assert (tribe.tapped && dragon.tapped);
  [%test_eq: int] 2 (pool t);
  finish t;
  [%test_eq: int] 40 (I.life t Seat_1);
  [%test_eq: int] 35 (I.life t Seat_2)
;;

let%test_unit "CR 508.1b: a free planeswalker remains explicit when the player is \
               unaffordable"
  =
  let t = engine () in
  let tribe = put t "Llanowar Tribe" in
  tax t "Propaganda";
  let tez = walker t Seat_1 in
  start t;
  act t Seat_0 (declare [ tribe, Seat_1 ]);
  expect_targets t [ walker_name ];
  assert (Result.is_error (Cr_engine.apply_action t Seat_1 (Choose_option_indices [ 0 ])));
  assert (Result.is_error (Cr_engine.apply_action t Seat_0 (Choose_option_indices [ 1 ])));
  expect_targets t [ walker_name ];
  assert ((not tribe.tapped) && List.is_empty (I.combat_attackers t));
  act t Seat_0 (Choose_option_indices [ 0 ]);
  assert tribe.tapped;
  [%test_eq: int] 0 (pool t);
  finish t;
  [%test_eq: int] 5 (Cr_object.counter_count tez Loyalty);
  [%test_eq: int] 40 (I.life t Seat_1)
;;

let%test_unit "CR 508.1b,h: a commander can pay for the player while a second attacker \
               hits a walker"
  =
  let t = engine () in
  let commander = List.hd_exn (I.command_zone t Seat_0) in
  List.iter [ Card.Color.U; R; W; W ] ~f:(fun c -> I.add_mana t Seat_0 (Color c) 1);
  cast t Seat_0 commander;
  settle t;
  commander.summoning_sick <- false;
  let dragon = put t "Shivan Dragon" in
  tax t "Propaganda";
  let tez = walker t Seat_1 in
  mana t 2;
  start t;
  act t Seat_0 (declare [ commander, Seat_1; dragon, Seat_1 ]);
  expect_targets t [ walker_name; Seat.to_string Seat_1 ];
  act t Seat_0 (Choose_option_indices [ 1 ]);
  expect_targets t [ walker_name ];
  assert (
    (not commander.tapped) && (not dragon.tapped) && List.is_empty (I.combat_attackers t));
  [%test_eq: int] 2 (pool t);
  act t Seat_0 (Choose_option_indices [ 0 ]);
  [%test_eq: int] 0 (pool t);
  finish t;
  [%test_eq: int] 38 (I.life t Seat_1);
  [%test_eq: int] 2 (I.commander_damage t ~defender:Seat_1 ~from_commander_owner:Seat_0);
  [%test_eq: int] 3 (Cr_object.counter_count tez Loyalty)
;;

let%test_unit "CR 508.1h: reserve Sphere costs across defenders before offering the \
               player"
  =
  let t = engine () in
  let dragon = put t "Shivan Dragon" in
  let elf = put t "Llanowar Tribe" in
  tax t "Propaganda";
  tax ~owner:Seat_2 t "Ghostly Prison";
  tax ~owner:Seat_2 t "Sphere of Safety";
  let first = walker t Seat_1 in
  let second = walker t Seat_2 in
  let attacks = [ dragon, Seat.Seat_1; elf, Seat_2 ] in
  mana t 1;
  start t;
  reject t attacks;
  [%test_eq: int] 1 (pool t);
  mana t 1;
  act t Seat_0 (declare attacks);
  expect_targets t [ walker_name ];
  act t Seat_0 (Choose_option_indices [ 0 ]);
  expect_targets t [ walker_name ];
  act t Seat_0 (Choose_option_indices [ 0 ]);
  [%test_eq: int] 0 (pool t);
  finish t;
  [%test_eq: int] 3 (Cr_object.counter_count first Loyalty);
  [%test_eq: int] 5 (Cr_object.counter_count second Loyalty)
;;

let%test_unit "CR 508.1i: only paying the tax taps the Druid and queues its trigger" =
  List.iter [ None; Some 0; Some 1 ] ~f:(fun selection ->
    let t = engine () in
    let druid = put t "Zhur-Taa Druid" in
    let dragon = put t "Shivan Dragon" in
    tax t "Ghostly Prison";
    let tez = walker t Seat_1 in
    mana t 1;
    start t;
    (match selection with
     | None -> act t Seat_0 (declare [])
     | Some i ->
       act t Seat_0 (declare [ dragon, Seat_1 ]);
       expect_targets t [ walker_name; Seat.to_string Seat_1 ];
       assert ((not druid.tapped) && List.is_empty (I.stack_entries t));
       act t Seat_0 (Choose_option_indices [ i ]));
    let paid = Option.equal Int.equal selection (Some 1) in
    [%test_eq: bool] paid druid.tapped;
    [%test_eq: int] (if paid then 0 else 1) (pool t);
    [%test_eq: int] (if paid then 1 else 0) (List.length (I.stack_entries t));
    finish t;
    [%test_eq: int] (if paid then 34 else 40) (I.life t Seat_1);
    [%test_eq: int] (if paid then 39 else 40) (I.life t Seat_2);
    [%test_eq: int]
      (if Option.equal Int.equal selection (Some 0) then 3 else 8)
      (Cr_object.counter_count tez Loyalty))
;;

let%test_unit "CR 508.1i–k. A creature sacrificed for the attack tax never becomes an \
               attacker"
  =
  List.iter [ false; true ] ~f:(fun spare ->
    let name = "Goldhound" in
    let def =
      { (Cr_card_dsl.Card_def.default
           ~name
           ~coverage:(Partial "First strike and menace omitted from the test definition"))
        with
        subtypes = [ Treasure; Creature_type "Dog" ]
      ; mana_abilities = [ Treasure_sac ]
      }
    in
    let t = engine ~extra_defs:(String.Map.singleton name def) () in
    let gold = put t name
    and dragon = put t "Shivan Dragon" in
    I.add_continuous_effect
      t
      { id = 5081
      ; source_id = None
      ; source_controller = Seat_0
      ; timestamp = 5081
      ; duration = Until_end_of_turn
      ; filter = Specific gold.id
      ; modification = Add_keyword Vigilance
      ; from_static_ability = false
      };
    tax t "Propaganda";
    mana t (if spare then 4 else 3);
    start t;
    act t Seat_0 (declare [ gold, Seat_1; dragon, Seat_1 ]);
    [%test_eq: Zone.t] (if spare then Battlefield else Graveyard) gold.zone;
    assert (Bool.equal spare (List.mem gold.used_abilities "Attacked" ~equal:String.equal));
    let actual =
      List.find_map_exn (Cr_engine.events t) ~f:(fun ev ->
        match ev.payload with
        | Combat_declared { attacks; _ } ->
          Some (List.map attacks ~f:(fun a -> a.attacker))
        | _ -> None)
    in
    [%test_eq: Ids.Card_instance_id.t list]
      (if spare then [ gold.id; dragon.id ] else [ dragon.id ])
      actual;
    [%test_eq: int] (if spare then 2 else 1) (List.length (I.combat_attackers t));
    finish t;
    [%test_eq: int] (if spare then 34 else 35) (I.life t Seat_1))
;;

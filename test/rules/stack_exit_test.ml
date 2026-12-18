open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let answer_with t (item : I.Stack_item_info.t) instant =
  ignore (priority t Seat_0 : Action.Legal_choice.t list);
  pass t Seat_0;
  cast t Seat_1 ~target:(Stack_item item.stack_id) instant;
  settle t
;;

let%test_unit "CR 702.34a: Sink into Stupor returns a normal spell but exiles a \
               flashback spell"
  =
  List.iter [ false; true ] ~f:(fun flashback ->
    let t = engine () in
    let put = if flashback then I.put_in_graveyard else I.put_in_hand in
    let spell = put t ~owner:Seat_0 (from_catalog "Faithless Looting") in
    let sink = I.put_in_hand t ~owner:Seat_1 (from_catalog "Sink into Stupor") in
    I.add_mana t Seat_0 (Color R) 3;
    I.add_mana t Seat_1 (Color U) 3;
    cast t Seat_0 spell;
    answer_with t (List.hd_exn (I.stack_entries t)) sink;
    [%test_eq: Zone.t] (if flashback then Exile else Hand) spell.zone;
    [%test_eq: Zone.t] Graveyard sink.zone)
;;

let%test_unit "The Great Work and flashback allow the same graveyard card with different \
               destinations"
  =
  List.iter
    [ "[GY]", Zone.Hand; "[Flashback]", Exile ]
    ~f:(fun (mode, expected) ->
      let t = engine () in
      let saga = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Urabrask") in
      saga.copy_of
      <- Some
           { saga.oracle with
             name = "The Great Work"
           ; types = [ Enchantment ]
           ; power = None
           ; toughness = None
           ; keywords = []
           };
      saga.last_lore <- 2;
      Cr_object.add_counters saga (Generic "Lore") 3;
      I.run_sbas_and_flush_triggers t;
      I.resolve_all_stack t;
      let spell = I.put_in_graveyard t ~owner:Seat_0 (from_catalog "Faithless Looting") in
      let sink = I.put_in_hand t ~owner:Seat_1 (from_catalog "Sink into Stupor") in
      I.add_mana t Seat_0 (Color R) 3;
      I.add_mana t Seat_1 (Color U) 3;
      Cr_rules_test.Activation_test.activate t spell mode;
      Cr_rules_test.Activation_test.choose t [ Seat.to_string Seat_3 ];
      ignore
        (until t (fun () -> List.length (I.stack_entries t) = 1)
         : Seat.t * Action.Prompt_kind.t);
      answer_with t (List.hd_exn (I.stack_entries t)) sink;
      [%test_eq: Zone.t] expected spell.zone)
;;

let%test_unit "CR 702.34a: flashback replaces the library move, and later instructions \
               still occur"
  =
  let probe = Cr_rules_test.mk_card ~types:[ Sorcery ] "Approach with flashback" in
  let def =
    { (Cr_card_dsl.lookup (card "Approach of the Second Sun")) with
      name = probe.name
    ; alt_costs = [ Flashback (Cr_mana_cost.make [ W ]) ]
    }
  in
  let t = engine ~extra_defs:(String.Map.singleton probe.name def) () in
  let spell = I.put_in_graveyard t ~owner:Seat_0 probe in
  let library () = List.map (I.library t Seat_0) ~f:(fun o -> o.id) in
  let before = library () in
  I.add_mana t Seat_0 (Color W) 1;
  cast t Seat_0 spell;
  settle t;
  [%test_eq: Zone.t] Exile spell.zone;
  [%test_eq: Ids.Card_instance_id.t list] before (library ());
  [%test_eq: int] 47 (I.life t Seat_0)
;;

let exercise ~gearhulk ~response =
  let t = engine () in
  let spell = I.put_in_graveyard t ~owner:Seat_0 (from_catalog "Rally the Peasants") in
  let instant =
    Option.map response ~f:(fun name -> I.put_in_hand t ~owner:Seat_1 (from_catalog name))
  in
  I.add_mana t Seat_1 (Color U) 3;
  if gearhulk
  then (
    let gear = I.put_in_hand t ~owner:Seat_0 (from_catalog "Torrential Gearhulk") in
    I.add_mana t Seat_0 (Color U) 6;
    cast t Seat_0 gear;
    ignore (until t (fun () -> false) : Seat.t * Action.Prompt_kind.t);
    Cr_rules_test.Activation_test.choose t [ "Cast Rally the Peasants" ])
  else (
    I.add_mana t Seat_0 (Color R) 3;
    cast t Seat_0 spell);
  [%test_eq: Zone.t] Stack spell.zone;
  (match instant with
   | Some instant -> answer_with t (List.hd_exn (I.stack_entries t)) instant
   | None -> settle t);
  let expected =
    match response with
    | Some "Sink into Stupor" when gearhulk -> Zone.Hand
    | _ -> Exile
  in
  [%test_eq: Zone.t] expected spell.zone;
  Cr_engine.invariant t
;;

let%test_unit "Rally the Peasants on resolution and Negate via flashback" =
  List.iter [ None; Some "Negate"; Some "Sink into Stupor" ] ~f:(fun response ->
    exercise ~gearhulk:false ~response)
;;

let%test_unit "Rally the Peasants on resolution, Negate and Sink via Torrential Gearhulk" =
  List.iter [ None; Some "Negate"; Some "Sink into Stupor" ] ~f:(fun response ->
    exercise ~gearhulk:true ~response)
;;

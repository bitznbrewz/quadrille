open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario

let approach () = card "Approach of the Second Sun"
let library t seat = List.map (I.library t seat) ~f:(fun o -> o.id)

let insert_seventh before (spell : Cr_object.t) =
  let #(top, rest) = List.split_n before 6 in
  top @ (spell.id :: rest)
;;

let cast_approach t spell =
  I.add_mana t Seat_0 (Color W) 7;
  cast t Seat_0 spell
;;

let%test_unit "CR 400.3, 401.7: The Great Work puts Approach into its owner's library \
               and the caster gains life"
  =
  List.iter [ 0; 4; 6; 7; 15 ] ~f:(fun count ->
    let deck = List.Assoc.find_exn (force pod) Seat_1 ~equal:Seat.equal in
    let decks =
      Deck.replace_seat
        (force pod)
        ~seat:Seat_1
        ~deck:{ deck with mainboard = List.take deck.mainboard (7 + count) }
    in
    let t = Cr_rules_test.make_test_engine ~decks () in
    Cr_engine.set_check_invariants t true;
    I.set_phase t ~active:Seat_0 Precombat_main;
    I.set_hold_priority t Seat_0 true;
    (* A second cast only wins from hand. *)
    let own = I.put_in_hand t ~owner:Seat_0 (approach ()) in
    let initial = library t Seat_0 in
    cast_approach t own;
    I.resolve_all_stack t;
    [%test_eq: Ids.Card_instance_id.t list]
      (insert_seventh initial own)
      (library t Seat_0);
    [%test_eq: int] 47 (I.life t Seat_0);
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
    let before = library t Seat_1
    and caster = library t Seat_0 in
    [%test_eq: int] count (List.length before);
    let spell = I.put_in_graveyard t ~owner:Seat_1 (approach ()) in
    cast_approach t spell;
    Cr_rules_test.Activation_test.choose t [ Seat.to_string Seat_3 ];
    settle t;
    [%test_eq: Ids.Card_instance_id.t list]
      (insert_seventh before spell)
      (library t Seat_1);
    [%test_eq: Ids.Card_instance_id.t list] caster (library t Seat_0);
    [%test_eq: Zone.t] Library spell.zone;
    [%test_eq: Seat.t] Seat_1 spell.controller;
    [%test_eq: int] 54 (I.life t Seat_0);
    [%test_eq: int] 40 (I.life t Seat_1);
    [%test_eq: int] 39 (I.life t Seat_3);
    Cr_engine.invariant t)
;;

let%test_unit "CR 601.2i, 701.6a: a countered Approach counts toward a later win from \
               hand"
  =
  let t = engine () in
  let first = I.put_in_hand t ~owner:Seat_0 (approach ()) in
  let negate = I.put_in_hand t ~owner:Seat_1 (from_catalog "Negate") in
  I.add_mana t Seat_1 (Color U) 2;
  cast_approach t first;
  let item = List.hd_exn (I.stack_entries t) in
  ignore (priority t Seat_0 : Action.Legal_choice.t list);
  pass t Seat_0;
  cast t Seat_1 ~target:(Stack_item item.stack_id) negate;
  settle t;
  [%test_eq: Zone.t] Graveyard first.zone;
  [%test_eq: int] 40 (I.life t Seat_0);
  I.set_phase t ~active:Seat_0 Precombat_main;
  let second = I.put_in_hand t ~owner:Seat_0 (approach ()) in
  cast_approach t second;
  I.resolve_all_stack t;
  [%test_eq: Event.Game_outcome.t option] (Some (Winner Seat_0)) (I.outcome t);
  [%test_eq: int] 40 (I.life t Seat_0);
  Cr_engine.invariant t
;;

(* Give the printed effect to synthetic spells to make the time of the life gain and the
   distinction between a spell and its copy observable. *)
let probe = Cr_rules_test.mk_card ~types:[ Sorcery ] "Approach probe"
let probe_def () = { (Cr_card_dsl.lookup (approach ())) with name = probe.name }

let%test_unit "CR 608.2c, 903.9b: life gain waits for the destination, including a \
               replaced move"
  =
  List.iter [ true; false ] ~f:(fun return ->
    let deck = List.Assoc.find_exn (force pod) Seat_1 ~equal:Seat.equal in
    let commander =
      { probe with
        oracle_text = "This card can be your commander."
      ; color_identity = deck.commander.color_identity
      }
    in
    let decks =
      Deck.replace_seat (force pod) ~seat:Seat_1 ~deck:{ deck with commander }
    in
    let t =
      Cr_rules_test.make_test_engine
        ~decks
        ~extra_defs:(String.Map.singleton probe.name (probe_def ()))
        ()
    in
    Cr_engine.set_check_invariants t true;
    I.set_phase t ~active:Seat_1 Precombat_main;
    I.set_hold_priority t Seat_1 true;
    let spell = List.hd_exn (I.command_zone t Seat_1) in
    let before = library t Seat_1 in
    cast t Seat_1 spell;
    Commander_zones_test.owner_choice
      t
      spell
      ~before:Stack
      ~alternative:"Put into library";
    [%test_eq: int] 40 (I.life t Seat_1);
    Commander_zones_test.answer t ~return;
    settle t;
    [%test_eq: int] 47 (I.life t Seat_1);
    [%test_eq: Zone.t] (if return then Command else Library) spell.zone;
    [%test_eq: Ids.Card_instance_id.t list]
      (if return then before else insert_seventh before spell)
      (library t Seat_1))
;;

let%test_unit "CR 707.10: a copy gains life without moving the original off the stack" =
  let def = { (probe_def ()) with extra_keywords = [ Storm ] } in
  let t = engine ~extra_defs:(String.Map.singleton probe.name def) () in
  let spell = I.put_in_hand t ~owner:Seat_0 probe in
  I.add_mana t Seat_0 (Color W) 2;
  cast t Seat_0 (I.put_in_hand t ~owner:Seat_0 (from_catalog "Raise the Alarm"));
  settle t;
  let before = library t Seat_0 in
  cast t Seat_0 spell;
  [%test_eq: int] 2 (List.length (I.stack_entries t));
  ignore
    (until t (fun () -> List.length (I.stack_entries t) = 1)
     : Seat.t * Action.Prompt_kind.t);
  [%test_eq: Zone.t] Stack spell.zone;
  [%test_eq: int] 47 (I.life t Seat_0);
  [%test_eq: Ids.Card_instance_id.t list] before (library t Seat_0);
  settle t;
  [%test_eq: Ids.Card_instance_id.t list] (insert_seventh before spell) (library t Seat_0);
  [%test_eq: int] 54 (I.life t Seat_0)
;;

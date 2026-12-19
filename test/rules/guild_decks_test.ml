open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Cr_rules_test
open Activation_test
open Card_choice_test
open Card_mechanic_test

let arbiter =
  mk_card
    ~is_legendary:true
    ~generic:2
    ~colored:[ W; U ]
    ~power:2
    ~toughness:3
    "Grand Arbiter Augustin IV"
;;

let aurelia =
  mk_card
    ~is_legendary:true
    ~generic:2
    ~colored:[ R; R; W; W ]
    ~power:3
    ~toughness:4
    "Aurelia, the Warleader"
;;

let meren =
  mk_card
    ~is_legendary:true
    ~generic:2
    ~colored:[ B; G ]
    ~power:3
    ~toughness:4
    "Meren of Clan Nel Toth"
;;

let ruric =
  mk_card
    ~is_legendary:true
    ~generic:4
    ~colored:[ R; G ]
    ~power:6
    ~toughness:6
    "Ruric Thar, the Unbowed"
;;

let guilds =
  [ Seat.Seat_0, "grand_arbiter_azorius_control", arbiter
  ; Seat.Seat_1, "aurelia_boros_aggro", aurelia
  ; Seat.Seat_2, "meren_golgari_attrition", meren
  ; Seat.Seat_3, "ruric_thar_gruul_stompy", ruric
  ]
;;

let%test_unit "all four guild decks have built-in Full coverage, including their \
               commanders"
  =
  let module Catalog = Quadrille_core.Catalog in
  let catalog =
    Catalog.load_sexp_file "../../catalogs/edh_staples.sexp" |> Or_error.ok_exn
  in
  let pod =
    List.map guilds ~f:(fun (seat, file, commander) ->
      let deck =
        Quadrille_core.Decklist.of_file ("../../decks/" ^ file ^ ".txt")
        |> Or_error.ok_exn
        |> Deck.of_decklist ~catalog
        |> Result.ok_or_failwith
      in
      [%test_eq: string] commander.name deck.commander.name;
      [%test_eq: int option] commander.power deck.commander.power;
      [%test_eq: int option] commander.toughness deck.commander.toughness;
      [%test_eq: int]
        (Card.Oracle_card.mana_value commander)
        (Card.Oracle_card.mana_value deck.commander);
      List.iter (deck.commander :: deck.mainboard) ~f:(fun card ->
        if not (Catalog.mem catalog card.name)
        then failwith ("Missing catalog entry for " ^ card.name));
      Deck.validate_commander_legality deck |> Result.ok_or_failwith;
      seat, deck)
  in
  let coverage = Cr_card_dsl.Coverage_report.compute pod in
  [%test_eq: int] 400 coverage.total_cards;
  [%test_eq: (string * string) list] [] coverage.partial_entries;
  [%test_eq: string list] [] coverage.fallback_names;
  [%test_eq: int] coverage.total_cards coverage.full_cards;
  [%test_eq: int] coverage.unique_cards coverage.unique_full
;;

(* Give the active player a real command zone, known draws and no incidental interactions
   from the opening hand. Tests cast the commander normally. *)
let game commander =
  let decks =
    List.map guilds ~f:(fun (seat, name, default) ->
      let commander = if Seat.equal seat Seat_0 then commander else default in
      let basic = List.hd_exn commander.color_identity in
      let basic_land =
        match basic with
        | W -> "Plains"
        | U -> "Island"
        | B -> "Swamp"
        | R -> "Mountain"
        | G -> "Forest"
      in
      let mainboard = List.init 99 ~f:(fun _ -> mk_card ~types:[ Land ] basic_land) in
      seat, { Deck.name; commander; partner = None; attractions = []; wishboard = []; mainboard; primer = "" })
  in
  let t = make_test_engine ~seed:2434 ~decks () in
  Cr_engine.set_check_invariants t true;
  I.set_phase t ~active:Seat_0 Precombat_main;
  I.set_hold_priority t Seat_0 true;
  t
;;

let mana t colored generic =
  List.iter colored ~f:(fun c -> I.add_mana t Seat_0 (Color c) 1);
  I.add_mana t Seat_0 Colorless generic
;;

let cast_commander t =
  let obj = List.hd_exn (I.command_zone t Seat_0) in
  let cost = (Cr_object.For_view.oracle obj).mana_cost in
  mana t cost.colored (cost.generic + (2 * I.commander_casts t Seat_0));
  play t obj (Cr_object.physical_name obj);
  assert (Zone.equal obj.zone Battlefield);
  obj
;;

let attack t attackers =
  action
    t
    (Declare_attackers
       (List.map attackers ~f:(fun (o : Cr_object.t) ->
          { Action.Attack_assignment.attacker = o.id; defender = Seat_1 })))
;;

let attackers_step t =
  I.set_phase t ~active:Seat_0 Declare_attackers;
  match Cr_engine.advance t with
  | Needs_decision { seat = Seat_0; prompt = Declare_attackers _; _ } -> ()
  | _ -> failwith "Expected to declare attackers"
;;

let has t obj keyword = Evaluated_characteristics.has_keyword (eval t obj) keyword
let own_enchantment t name = put t (mk_card ~types:[ Enchantment ] name)
let opponent t owner oracle = I.put_on_battlefield t ~owner oracle
let count_hand t = List.length (I.hand t Seat_0)
let tokens t = List.filter (I.battlefield t) ~f:(fun o -> o.is_token)

let%test_unit "Grand Arbiter discounts each matching color, including X, without \
               replacing colored mana"
  =
  let t = game arbiter in
  ignore (cast_commander t : Cr_object.t);
  let cloud =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card ~colored:[ W; U ] ~generic:3 ~power:2 ~toughness:2 "Cloudblazer")
  in
  mana t [ U ] 2;
  assert (Option.is_none (find t cloud "Cloudblazer"));
  I.set_phase t ~active:Seat_0 Precombat_main;
  mana t [ W ] 0;
  play t cloud "Cloudblazer";
  assert ((I.mana_pool t Seat_0).c = 1);
  assert (I.life t Seat_0 = 42);
  let revelation = hand t ~types:[ Instant ] "Sphinx's Revelation" in
  let before = count_hand t in
  mana t [ W; U; U ] 0;
  activate t revelation "Sphinx's Revelation";
  choose t [ "X = 3" ];
  I.resolve_all_stack t;
  assert (I.life t Seat_0 = 45 && count_hand t = before + 2);
  assert ((I.mana_pool t Seat_0).c = 0)
;;

let%test_unit "Grand Arbiter taxes even a free opposing spell and stacks with an allied \
               discount"
  =
  let t = game arbiter in
  ignore (opponent t Seat_1 arbiter : Cr_object.t);
  let zero = hand t ~types:[ Artifact; Creature ] "Ornithopter" in
  assert (Option.is_none (find t zero "Ornithopter"));
  I.set_phase t ~active:Seat_0 Precombat_main;
  mana t [] 1;
  play t zero "Ornithopter";
  assert ((I.mana_pool t Seat_0).c = 0);
  mana t [] 1;
  ignore (cast_commander t : Cr_object.t);
  let wall =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card ~generic:1 ~colored:[ W ] ~power:0 ~toughness:4 "Wall of Omens")
  in
  mana t [ W ] 0;
  assert (Option.is_none (find t wall "Wall of Omens"));
  I.set_phase t ~active:Seat_0 Precombat_main;
  mana t [] 1;
  play t wall "Wall of Omens";
  assert (Zone.equal wall.zone Battlefield && (I.mana_pool t Seat_0).c = 0)
;;

let%test_unit "Aurelia untaps even idle creatures and inserts exactly one complete \
               additional combat"
  =
  let t = game aurelia in
  let angel = cast_commander t in
  let ally = creature t "Ally" 2 in
  let idle =
    I.put_on_battlefield
      t
      ~owner:Seat_0
      ~tapped:true
      (mk_card ~power:1 ~toughness:1 "Idle")
  in
  let basic_land =
    I.put_on_battlefield t ~owner:Seat_0 ~tapped:true (mk_card ~types:[ Land ] "Mountain")
  in
  assert (has t angel Haste && has t angel Flying);
  attackers_step t;
  attack t [ angel; ally ];
  assert ((not angel.tapped) && ally.tapped && idle.tapped);
  I.resolve_all_stack t;
  assert ((not ally.tapped) && (not idle.tapped) && basic_land.tapped);
  advance_to t Begin_combat;
  assert (I.life t Seat_1 = 35 && List.is_empty (I.combat_attackers t));
  advance_to t Declare_attackers;
  attack t [ angel; ally; idle ];
  assert (
    List.is_empty (I.stack_entries t) && ally.tapped && idle.tapped && not angel.tapped);
  advance_to t Postcombat_main;
  [%test_eq: int] 29 (I.life t Seat_1);
  [%test_eq: int] 6 (I.commander_damage t ~defender:Seat_1 ~from_commander_owner:Seat_0)
;;

let%test_unit "Meren counts another creature dying, targets one card and checks \
               experience on resolution"
  =
  let t = game meren in
  ignore (cast_commander t : Cr_object.t);
  let frog = put t (mk_card ~colored:[ G ] ~power:1 ~toughness:1 "Spore Frog") in
  let small =
    I.put_in_graveyard
      t
      ~owner:Seat_0
      (mk_card ~colored:[ G ] ~power:1 ~toughness:1 "Elvish Mystic")
  in
  let large =
    I.put_in_graveyard
      t
      ~owner:Seat_0
      (mk_card ~generic:4 ~colored:[ B; B ] ~power:6 ~toughness:6 "Grave Titan")
  in
  I.set_phase t ~active:Seat_0 Postcombat_main;
  advance_to t End_step;
  choose t [ "Elvish Mystic" ];
  [%test_eq: Action.Target.t option]
    (Some (Permanent small.id))
    (List.hd_exn (I.stack_entries t)).target;
  [%test_eq: int] 0 (I.experience_counters t Seat_0);
  play t frog "Prevent combat damage";
  [%test_eq: int] 1 (I.experience_counters t Seat_0);
  assert (Zone.equal small.zone Battlefield && Zone.equal large.zone Graveyard);
  I.set_phase t ~active:Seat_0 Postcombat_main;
  advance_to t End_step;
  choose t [ "Grave Titan" ];
  I.resolve_all_stack t;
  assert (Zone.equal large.zone Hand && Zone.equal frog.zone Graveyard)
;;

let%test_unit "Meren sees simultaneous friendly deaths including tokens regardless of \
               entry order"
  =
  List.iter [ true; false ] ~f:(fun first ->
    let t = game meren in
    let add_meren () = ignore (put t meren : Cr_object.t) in
    if first then add_meren ();
    ignore (creature t "Ally" 2 : Cr_object.t);
    cast t "Raise the Alarm";
    ignore (opponent t Seat_1 (mk_card ~power:2 ~toughness:2 "Opponent") : Cr_object.t);
    if not first then add_meren ();
    cast t "Supreme Verdict";
    order_graveyard t Seat_0 2;
    order_triggers t Seat_0 3;
    I.resolve_all_stack t;
    assert (List.is_empty (I.battlefield t));
    [%test_eq: int] 3 (I.experience_counters t Seat_0);
    [%test_eq: int] 0 (I.experience_counters t Seat_1);
    ignore (cast_commander t : Cr_object.t);
    [%test_eq: int] 3 (I.experience_counters t Seat_0))
;;

let%test_unit "Ruric Thar hits each noncreature caster, including its controller, and \
               ignores creatures"
  =
  let t = game ruric in
  let ogre = cast_commander t in
  assert (has t ogre Reach && has t ogre Vigilance);
  let ally = hand t "Bear" in
  play t ally "Bear";
  [%test_eq: int] 40 (I.life t Seat_0);
  cast t "Harmonize";
  [%test_eq: int] 34 (I.life t Seat_0);
  let collar = artifact t "Basilisk Collar" in
  I.attach_to t ~attachment_id:collar.id ~target_id:ogre.id;
  let spell = I.put_in_hand t ~owner:Seat_2 (mk_card ~types:[ Artifact ] "Mind Stone") in
  I.set_phase t ~active:Seat_2 Precombat_main;
  Deck_card_test.cast_for t Seat_2 spell;
  assert (List.length (I.stack_entries t) = 2);
  I.resolve_all_stack t;
  [%test_eq: int] 34 (I.life t Seat_2);
  [%test_eq: int] 40 (I.life t Seat_0);
  [%test_eq: int] 40 (I.life t Seat_1)
;;

let%test_unit "Ruric Thar must attack if able, but an attack tax is optional" =
  let t = game ruric in
  let ogre = put t ruric in
  attackers_step t;
  assert (Result.is_error (Cr_engine.apply_action t Seat_0 (Declare_attackers [])));
  attack t [ ogre ];
  assert (not ogre.tapped);
  let t = game ruric in
  ignore (put t ruric : Cr_object.t);
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun owner ->
    ignore (opponent t owner (mk_card ~types:[ Enchantment ] "Propaganda") : Cr_object.t));
  mana t [] 2;
  attackers_step t;
  attack t [];
  assert ((I.mana_pool t Seat_0).c = 2)
;;

let%test_unit "Soul Warden ignores its own entry and sees another player's creatures and \
               tokens"
  =
  let t = game arbiter in
  let warden = hand t "Soul Warden" in
  play t warden "Soul Warden";
  [%test_eq: int] 40 (I.life t Seat_0);
  let goblin =
    I.put_in_hand t ~owner:Seat_1 (mk_card ~power:1 ~toughness:1 "Goblin Instigator")
  in
  I.set_phase t ~active:Seat_1 Precombat_main;
  Deck_card_test.cast_for t Seat_1 goblin;
  I.resolve_all_stack t;
  [%test_eq: int] 42 (I.life t Seat_0)
;;

let taxed_combat enchantment =
  let t = game ruric in
  let ogre = put t ruric in
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun owner ->
    ignore (opponent t owner (mk_card ~types:[ Enchantment ] enchantment) : Cr_object.t));
  let walker =
    opponent t Seat_1 (mk_card ~types:[ Artifact ] "Tezzeret, Master of the Bridge")
  in
  Cr_object.add_counters walker Loyalty 8;
  attackers_step t;
  t, ogre, walker
;;

let fallback t =
  match Cr_engine.advance t with
  | Needs_decision { seat = Seat_0; prompt; _ } ->
    action t (Cr_engine.fallback_action t prompt)
  | _ -> failwith "Expected an attacker decision"
;;

let%test_unit "Sphere of Safety also taxes planeswalkers, so Ruric Thar can stay home" =
  let t, _, walker = taxed_combat "Sphere of Safety" in
  attack t [];
  advance_to t End_combat;
  [%test_eq: int] 8 (Cr_object.counter_count walker Loyalty)
;;

let%test_unit "fallback attacks the free planeswalker behind Ghostly Prison" =
  let t, _, walker = taxed_combat "Ghostly Prison" in
  fallback t;
  fallback t;
  assert (Option.is_none (I.pending_prompt t));
  advance_to t End_combat;
  [%test_eq: int] 40 (I.life t Seat_1);
  [%test_eq: int] 2 (Cr_object.counter_count walker Loyalty)
;;

let%test_unit "a player may still pay Ghostly Prison to attack the controller" =
  let t, ogre, walker = taxed_combat "Ghostly Prison" in
  mana t [] 2;
  attack t [ ogre ];
  choose t [ Seat.to_string Seat_1 ];
  [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0));
  advance_to t End_combat;
  [%test_eq: int] 34 (I.life t Seat_1);
  [%test_eq: int] 8 (Cr_object.counter_count walker Loyalty)
;;

let%test_unit "an untaxed planeswalker still requires an attack from Ruric Thar" =
  let t, ogre, walker = taxed_combat "Ghostly Prison" in
  assert (Result.is_error (Cr_engine.apply_action t Seat_0 (Declare_attackers [])));
  attack t [ ogre ];
  choose t [ "Tezzeret" ];
  advance_to t End_combat;
  [%test_eq: int] 40 (I.life t Seat_1);
  [%test_eq: int] 2 (Cr_object.counter_count walker Loyalty)
;;

let%test_unit "Grand Arbiter still charges mana when Bolas's Citadel pays life for a \
               spell"
  =
  let t = game meren in
  ignore (opponent t Seat_1 arbiter : Cr_object.t);
  ignore (artifact t "Bolas's Citadel" : Cr_object.t);
  let bear =
    I.put_on_top_of_library
      t
      ~owner:Seat_0
      (mk_card ~generic:1 ~colored:[ G ] ~power:2 ~toughness:2 "Runeclaw Bear")
  in
  assert (Option.is_none (find t bear "Runeclaw Bear"));
  I.set_phase t ~active:Seat_0 Precombat_main;
  mana t [] 1;
  play t bear "Runeclaw Bear";
  assert (Zone.equal bear.zone Battlefield && (I.mana_pool t Seat_0).c = 0);
  [%test_eq: int] 38 (I.life t Seat_0)
;;

let%test_unit "Meren sees all creatures sacrificed with her for Bolas's Citadel" =
  let t = game meren in
  let citadel = artifact t "Bolas's Citadel" in
  let names =
    List.init 9 ~f:(fun i ->
      let name = sprintf "Ally %d" i in
      ignore (creature t name 1 : Cr_object.t);
      name)
  in
  ignore (put t meren : Cr_object.t);
  activate t citadel "Sacrifice 10";
  choose t (meren.name :: names);
  order_triggers t Seat_0 9;
  I.resolve_all_stack t;
  [%test_eq: int] 9 (I.experience_counters t Seat_0);
  [%test_eq: int] 30 (I.life t Seat_2);
  assert (citadel.tapped && List.length (I.battlefield t) = 1)
;;

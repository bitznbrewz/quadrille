open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module A = Cr_rules_test.Activation_test
module Dsl = Cr_card_dsl
module E = Evaluated_characteristics

let only = function
  | [ x ] -> x
  | _ -> failwith "Expected exactly one token"
;;

let tokens t = List.filter (I.battlefield t) ~f:(fun o -> o.is_token)
let single t = only (tokens t)
let eval t (o : Cr_object.t) = I.evaluated_object t o.id |> Option.value_exn
let put t name = I.put_on_battlefield t ~owner:Seat_0 (card name)

let check t (obj : Cr_object.t) subtypes =
  let ev = eval t obj in
  let name = String.concat ~sep:" " (subtypes @ [ "Token" ]) in
  [%test_eq: string * string] (name, name) ((Cr_object.physical_name obj), ev.name);
  if E.is_creature ev
  then List.iter subtypes ~f:(fun subtype -> assert (E.has_creature_type ev subtype))
;;

(* Exercise the same token specs used by built-ins, independently of each source's trigger
   or casting requirements. Keep separate Construct objects with different
   characteristics. *)
let%test_unit "CR 111.3–4. Each preset uses its printed subtypes in order" =
  let open Dsl.Token_spec in
  let specs =
    [ treasure, [ "Treasure" ]
    ; bird_2_2, [ "Bird" ]
    ; elephant_3_3, [ "Elephant" ]
    ; ape_3_3, [ "Ape" ]
    ; elemental_4_4, [ "Elemental" ]
    ; spirit_1_1, [ "Spirit" ]
    ; insect_1_1_haste, [ "Insect" ]
    ; knight_2_2, [ "Knight" ]
    ; soldier_1_1_tapped, [ "Soldier" ]
    ; bat_1_1_flying, [ "Bat" ]
    ; shapeshifter_3_2, [ "Shapeshifter" ]
    ; thopter_1_1, [ "Thopter" ]
    ; servo_1_1, [ "Servo" ]
    ; construct_4_4, [ "Construct" ]
    ; construct_6_12_trample, [ "Construct" ]
    ; necron_2_2, [ "Necron"; "Warrior" ]
    ; pilot_1_1, [ "Pilot" ]
    ; urza_construct, [ "Construct" ]
    ]
  in
  let spell = Cr_rules_test.mk_card ~types:[ Sorcery ] "Token probe" in
  let effects =
    List.map specs ~f:(fun (token, _) ->
      Dsl.Core_effect.Create_token { who = Controller; tokens = `Batch [ token ]; count = Const 1 })
  in
  let def = { (Dsl.lookup spell) with spell = Resolve (Core (Sequence effects)) } in
  let t = engine ~extra_defs:(String.Map.singleton spell.name def) () in
  cast t Seat_0 (I.put_in_hand t ~owner:Seat_0 spell);
  settle t;
  let objects =
    List.sort (tokens t) ~compare:(fun a b -> Ids.Card_instance_id.compare a.id b.id)
  in
  List.iter2_exn objects specs ~f:(fun o (_, subtypes) -> check t o subtypes);
  let constructs =
    List.filter objects ~f:(fun o ->
      E.has_creature_type (eval t o) "Construct"
      && not (E.has_keyword (eval t o) Changeling))
  in
  let artifacts = List.count objects ~f:(fun o -> E.is_artifact (eval t o)) in
  [%test_eq: int list]
    [ 4; 6; artifacts ]
    (List.map constructs ~f:(fun o -> E.effective_power (eval t o)))
;;

let pay t (sacrifice : Cr_object.t) =
  match decision t with
  | Seat_0, (Choose_options { options; min_choices = 1; max_choices = 1; _ } as prompt) ->
    [%test_eq: string list]
      [ sprintf
          "%s (#%d)"
          (Cr_object.physical_name sacrifice)
          (Ids.Card_instance_id.to_int sacrifice.id)
      ]
      options;
    let action = Action.Choose_option_indices [ 0 ] in
    assert (Result.is_error (Cr_engine.apply_action t Seat_1 action));
    [%test_eq: Seat.t * Action.Prompt_kind.t] (Seat_0, prompt) (decision t);
    act t Seat_0 action;
    settle t
  | _, prompt ->
    raise_s [%message "Expected one sacrifice" (prompt : Action.Prompt_kind.t)]
;;

let%test_unit "CR 205.3m. Retrofitter Foundry sacrifices the generated Servo and Thopter" =
  let t = engine () in
  let foundry = put t "Retrofitter Foundry" in
  I.add_mana t Seat_0 Colorless 9;
  A.activate t foundry "Create 1/1 Servo";
  settle t;
  let convert creature_type =
    let obj = single t in
    check t obj [ creature_type ];
    A.activate t foundry "Untap Foundry";
    settle t;
    A.activate t foundry ("Sac " ^ creature_type);
    pay t obj;
    [%test_eq: Zone.t] Outside_game obj.zone
  in
  convert "Servo";
  assert (E.has_keyword (eval t (single t)) Flying);
  convert "Thopter";
  let construct = single t in
  check t construct [ "Construct" ];
  [%test_eq: int] 4 (E.effective_power (eval t construct))
;;

let%test_unit "CR 205.3m. A printed Thopter qualifies, a namesake and an opponent's do \
               not"
  =
  let t = engine () in
  let foundry = put t "Retrofitter Foundry" in
  let thopter = card "Liberator, Urza's Battlethopter" in
  let ours = I.put_on_battlefield t ~owner:Seat_0 thopter in
  ignore (I.put_on_battlefield t ~owner:Seat_1 thopter : Cr_object.t);
  ignore
    (I.put_on_battlefield
       t
       ~owner:Seat_0
       (Cr_rules_test.mk_card ~power:1 ~toughness:1 "Thopter")
     : Cr_object.t);
  A.activate t foundry "Sac Thopter";
  pay t ours;
  [%test_eq: Zone.t] Graveyard ours.zone;
  check t (single t) [ "Construct" ]
;;

let%test_unit "CR 702.73a, 613.1d. Foundry checks changeling's current types" =
  List.iter [ false; true ] ~f:(fun replace ->
    let t = engine ~phase:Draw () in
    let foundry = put t "Retrofitter Foundry" in
    ignore (put t "Black Market Connections" : Cr_object.t);
    (match until t (fun () -> false) with
     | Seat_0, Choose_options { options; _ } ->
       act t Seat_0 (Token_identity_test.hire options)
     | _ -> failwith "Expected market modes");
    settle t;
    let token = single t in
    ignore
      (I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Dress Down") : Cr_object.t);
    if replace
    then (
      let aura =
        I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Darksteel Mutation")
      in
      I.attach_to t ~attachment_id:aura.id ~target_id:token.id);
    I.add_mana t Seat_0 Colorless 1;
    I.set_phase t ~active:Seat_0 Precombat_main;
    [%test_eq: string] "Shapeshifter Token" (eval t token).name;
    List.iter [ "Sac Servo"; "Sac Thopter" ] ~f:(fun label ->
      [%test_eq: bool] (not replace) (Option.is_some (A.find t foundry label)));
    if not replace
    then (
      A.activate t foundry "Sac Servo";
      pay t token;
      check t (single t) [ "Thopter" ]))
;;

let%test_unit "CR 613.1f, 702.122a. A Pilot loses its crew bonus under Dress Down" =
  let t = engine () in
  let bank = put t "Reckoner Bankbuster" in
  let dress = I.put_in_hand t ~owner:Seat_0 (from_catalog "Dress Down") in
  let bounce = I.put_in_hand t ~owner:Seat_0 (from_catalog "Boomerang") in
  Cr_object.add_counters bank Charge 1;
  I.add_mana t Seat_0 (Color U) 6;
  A.activate t bank "Remove charge";
  settle t;
  let pilot = List.find_exn (tokens t) ~f:(fun o -> E.is_creature (eval t o)) in
  let can_crew () = Option.is_some (A.find t bank "Crew 3") in
  assert (can_crew ());
  cast t Seat_0 dress;
  settle t;
  [%test_eq: int] 1 (E.effective_power (eval t pilot));
  assert ((eval t pilot).abilities_removed && not (can_crew ()));
  cast t Seat_0 bounce ~target:(Permanent dress.id);
  settle t;
  A.activate t bank "Crew 3";
  A.choose t [ "Pilot Token" ];
  assert (pilot.tapped && not (E.is_creature (eval t bank)));
  settle t;
  assert (E.is_creature (eval t bank))
;;

let%test_unit "CR 111.4, 111.10a. Bankbuster's Pilot crews and Treasure pays once" =
  let t = engine () in
  let bank = put t "Reckoner Bankbuster" in
  Cr_object.add_counters bank Charge 1;
  I.add_mana t Seat_0 Colorless 2;
  A.activate t bank "Remove charge";
  settle t;
  let pilot, treasure =
    List.partition_tf (tokens t) ~f:(fun obj -> E.is_creature (eval t obj))
  in
  let pilot = only pilot
  and treasure = only treasure in
  check t pilot [ "Pilot" ];
  check t treasure [ "Treasure" ];
  [%test_eq: Subtype.t list] [ Treasure ] (eval t treasure).subtypes;
  assert (Option.is_some (A.find t bank "Crew 3"));
  let green = Cr_rules_test.mk_card ~types:[ Instant ] ~colored:[ G ] "One green" in
  let first = I.put_in_hand t ~owner:Seat_0 green in
  let second = I.put_in_hand t ~owner:Seat_0 green in
  I.set_phase t ~active:Seat_0 Precombat_main;
  cast t Seat_0 first;
  settle t;
  [%test_eq: Zone.t] Outside_game treasure.zone;
  assert (Option.is_none (cast_index (priority t Seat_0) second))
;;

let%test_unit "CR 111.10a, 613.1f. An animated Treasure keeps its subtype but loses its \
               mana ability"
  =
  let t = engine () in
  let bank = put t "Reckoner Bankbuster" in
  Cr_object.add_counters bank Charge 1;
  I.add_mana t Seat_0 Colorless 2;
  A.activate t bank "Remove charge";
  settle t;
  let treasure = List.find_exn (tokens t) ~f:(fun o -> E.is_artifact (eval t o)) in
  (* Start a new turn so the animated Treasure can pay a tap cost. *)
  I.set_phase t ~active:Seat_0 Untap;
  Combat_assignment_test.at_priority t Precombat_main;
  List.iteri
    [ Cr_layers.Modification.Add_type Creature; Set_base_pt (1, 1) ]
    ~f:(fun i modification ->
      I.add_continuous_effect
        t
        { id = 1110 + i
        ; source_id = None
        ; source_controller = Seat_0
        ; timestamp = 1110 + i
        ; duration = Until_end_of_turn
        ; filter = Specific treasure.id
        ; modification
        ; from_static_ability = false
        });
  let hand c = I.put_in_hand t ~owner:Seat_0 c in
  let green =
    hand (Cr_rules_test.mk_card ~types:[ Instant ] ~colored:[ G ] "One green")
  in
  let dress = hand (from_catalog "Dress Down") in
  let bounce = hand (from_catalog "Boomerang") in
  I.add_mana t Seat_0 (Color U) 4;
  I.set_phase t ~active:Seat_0 Precombat_main;
  let can_pay () = Option.is_some (cast_index (priority t Seat_0) green) in
  assert (can_pay ());
  cast t Seat_0 dress;
  settle t;
  let ev = eval t treasure in
  [%test_eq: Subtype.t list] [ Treasure ] ev.subtypes;
  assert (E.is_creature ev && ev.abilities_removed && not (can_pay ()));
  cast t Seat_0 bounce ~target:(Permanent dress.id);
  settle t;
  cast t Seat_0 green;
  settle t;
  [%test_eq: Zone.t] Outside_game treasure.zone
;;

let%test_unit "CR 111.10a, 301.3. A Treasure subtype alone grants no mana ability" =
  let name = "Glittering Stockpile" in
  let def =
    { (Dsl.Card_def.default ~name ~coverage:(Partial "No stash counters or cash-out")) with
      subtypes = [ Treasure ]
    ; mana_abilities = [ Simple_colors [ R ] ]
    }
  in
  let t = engine ~extra_defs:(String.Map.singleton name def) () in
  let stock = I.put_on_battlefield t ~owner:Seat_0 (from_catalog name) in
  let spell color label =
    I.put_in_hand
      t
      ~owner:Seat_0
      (Cr_rules_test.mk_card ~types:[ Instant ] ~colored:[ color ] label)
  in
  let green = spell G "One green"
  and red = spell R "One red" in
  let offers = priority t Seat_0 in
  assert (Option.is_none (cast_index offers green));
  assert (Option.is_some (cast_index offers red));
  cast t Seat_0 red;
  settle t;
  assert (stock.tapped && Zone.equal stock.zone Battlefield)
;;

let%test_unit "CR 111.10b. Sorin makes Food with its own cost and ability" =
  let t = engine () in
  let sorin = A.artifact t "Sorin, Ravenous Neonate" in
  Cr_object.add_counters sorin Loyalty 3;
  A.activate t sorin "Create a Food";
  settle t;
  let food = single t in
  check t food [ "Food" ];
  let ev = eval t food in
  assert (E.is_artifact ev && List.is_empty ev.colors);
  [%test_eq: Subtype.t list] [ Food ] ev.subtypes;
  I.add_mana t Seat_0 Colorless 1;
  assert (Option.is_none (A.find t food "Sacrifice Food"));
  I.add_mana t Seat_0 Colorless 1;
  I.set_phase t ~active:Seat_0 Precombat_main;
  A.activate t food "Sacrifice Food";
  settle t;
  [%test_eq: int * Zone.t] (43, Outside_game) (I.life t Seat_0, food.zone)
;;

let%test_unit "CR 111.4. Nahiri's Kor Soldier takes both types and her Blade keeps its \
               name"
  =
  List.iter [ false; true ] ~f:(fun blade ->
    let t = engine () in
    let walker = A.artifact t "Nahiri, the Lithomancer" in
    Cr_object.add_counters walker Loyalty 10;
    A.activate t walker (if blade then "-10" else "+2");
    settle t;
    let token = single t in
    if blade
    then (
      [%test_eq: string] "Stoneforged Blade" (Cr_object.physical_name token);
      [%test_eq: Subtype.t list] [ Equipment ] (eval t token).subtypes)
    else check t token [ "Kor"; "Soldier" ])
;;

let%test_unit "CR 702.4. Stoneforged Blade grants double strike only while equipped" =
  List.iter [ false; true ] ~f:(fun remove ->
    let t = engine () in
    let walker =
      I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Nahiri, the Lithomancer")
    in
    let bears = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Grizzly Bears") in
    let bounce = I.put_in_hand t ~owner:Seat_0 (from_catalog "Boomerang") in
    for _ = 1 to 2 do
      ignore (I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Island") : Cr_object.t)
    done;
    Cr_object.add_counters walker Loyalty 10;
    A.activate t walker "-10";
    settle t;
    let blade = single t in
    assert (E.has_keyword (eval t blade) Indestructible);
    assert (not (E.has_keyword (eval t bears) Double_strike));
    A.activate t blade "Equip {0}" ~target:(Permanent bears.id);
    settle t;
    [%test_eq: int] 7 (E.effective_power (eval t bears));
    assert (E.has_keyword (eval t bears) Double_strike);
    ignore
      (I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Grizzly Bears") : Cr_object.t);
    Combat_assignment_test.declare t [ bears, [] ];
    Combat_assignment_test.at_priority t Combat_damage;
    [%test_eq: int] 33 (I.life t Seat_1);
    if remove
    then (
      cast t Seat_0 bounce ~target:(Permanent blade.id);
      settle t;
      assert (not (E.has_keyword (eval t bears) Double_strike)));
    Combat_assignment_test.at_priority t End_combat;
    [%test_eq: int] (if remove then 33 else 26) (I.life t Seat_1))
;;

let%test_unit "CR 111.4. Guild and artifact Soldiers have distinct type lines" =
  let t = engine () in
  ignore
    (I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Third Path Iconoclast")
     : Cr_object.t);
  let bastion = Cr_rules_test.mk_card ~types:[ Enchantment ] "Bastion of Remembrance" in
  cast t Seat_0 (I.put_in_hand t ~owner:Seat_0 bastion);
  settle t;
  let artifacts, others =
    List.partition_tf (tokens t) ~f:(fun o -> E.is_artifact (eval t o))
  in
  check t (only artifacts) [ "Soldier" ];
  check t (only others) [ "Human"; "Soldier" ];
  let summaries =
    List.filter_map (Cr_engine.events t) ~f:(fun event ->
      match event.payload with
      | Stack_resolved { effect_summary; _ } -> Some effect_summary
      | _ -> None)
  in
  [%test_eq: string list]
    [ "Created 1 Soldier token(s)"; "Created 1 Human Soldier token(s)" ]
    (List.filter summaries ~f:(String.is_prefix ~prefix:"Created"))
;;

let%test_unit "CR 111.4. Copies keep the source name" =
  let t = engine () in
  let ring = I.put_in_hand t ~owner:Seat_0 (card "Wedding Ring") in
  I.add_mana t Seat_0 (Color W) 4;
  cast t Seat_0 ring;
  ignore (until t (fun () -> false) : Seat.t * Action.Prompt_kind.t);
  A.choose t [ Seat.to_string Seat_1 ];
  settle t;
  [%test_eq: string * Seat.t]
    ("Wedding Ring", Seat_1)
    (Cr_object.physical_name (single t), (single t).owner);
  [%test_eq: int] 4 (eval t (single t)).mana_value;
  [%test_eq: Card.Oracle_card.t] (Cr_object.For_view.oracle ring) (Cr_object.For_view.oracle (single t));
  let t = engine () in
  let mage = I.put_in_hand t ~owner:Seat_0 (card "Coruscation Mage") in
  I.add_mana t Seat_0 (Color R) 4;
  A.activate t mage "Offspring";
  settle t;
  let copy = eval t (single t) in
  [%test_eq: string] "Coruscation Mage" copy.name;
  assert (E.has_creature_type copy "Otter" && E.has_creature_type copy "Wizard")
;;

let%test_unit "A custom named-token cost still requires its literal name" =
  let probe = Cr_rules_test.mk_card ~types:[ Artifact ] "Named token probe" in
  let foundry = Dsl.lookup (card "Retrofitter Foundry") in
  let ability =
    List.find_exn foundry.activated ~f:(fun a ->
      Option.equal Dsl.Activation_cost.equal_sacrifice a.cost.sacrifice_matching
        (Dsl.Activation_cost.sacrifice (Has_subtype (Creature_type "Thopter"))))
  in
  let ability =
    { ability with cost =
        { ability.cost with sacrifice_matching = None; sacrifice_token_named = Some "Thopter" } }
  in
  let named = { Dsl.Token_spec.soldier_1_1_tapped with name = "Thopter" } in
  let spell = Cr_rules_test.mk_card ~types:[ Sorcery ] "Make namesake" in
  let defs =
    String.Map.of_alist_exn
      [ probe.name, { (Dsl.lookup probe) with activated = [ ability ] }
      ; ( spell.name
        , { (Dsl.lookup spell) with
            spell =
              Resolve (Core (Create_token { who = Controller; tokens = `Batch [ named ]; count = Const 1 }))
          } )
      ]
  in
  let t = engine ~extra_defs:defs () in
  let device = I.put_on_battlefield t ~owner:Seat_0 probe in
  let foundry = put t "Retrofitter Foundry" in
  cast t Seat_0 (I.put_in_hand t ~owner:Seat_0 spell);
  settle t;
  let namesake = single t in
  assert (Option.is_none (A.find t foundry "Sac Thopter"));
  A.activate t device "Sac Thopter";
  pay t namesake;
  [%test_eq: Zone.t] Outside_game namesake.zone
;;

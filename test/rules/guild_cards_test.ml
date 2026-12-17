open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Cr_rules_test
open Activation_test
open Card_mechanic_test
open Guild_decks_test

(* [game] sets a fixed seed and enables runtime invariants before each scenario. *)
let choose_for t player substring =
  match Cr_engine.advance t with
  | Needs_decision { seat; prompt = Choose_options { options; _ }; _ }
    when Seat.equal seat player ->
    let index =
      List.findi options ~f:(fun _ label -> String.is_substring label ~substring)
      |> Option.value_exn ~message:substring
      |> fst
    in
    Cr_engine.apply_action t seat (Choose_option_indices [ index ])
    |> Result.ok_or_failwith
  | _ -> failwith ("No choice for " ^ substring)
;;

let upkeep t =
  I.set_phase t ~active:Seat_0 Untap;
  advance_to t Upkeep;
  I.set_phase t ~active:Seat_0 Upkeep;
  I.resolve_all_stack t
;;

let%test_unit "Rhystic Study gives the payer and then the controller independent choices" =
  List.iter
    [ true, false; false, false; false, true ]
    ~f:(fun (pay, draw) ->
      let t = game arbiter in
      ignore (own_enchantment t "Rhystic Study" : Cr_object.t);
      let before = count_hand t in
      let stone =
        I.put_in_hand t ~owner:Seat_1 (mk_card ~types:[ Artifact ] "Mind Stone")
      in
      I.set_phase t ~active:Seat_1 Precombat_main;
      I.add_mana t Seat_1 Colorless 1;
      Deck_card_test.cast_for t Seat_1 stone;
      I.resolve_all_stack t;
      choose_for t Seat_1 (if pay then "Pay {1}" else "Decline");
      if not pay then choose t [ (if draw then "Accept" else "Decline") ];
      I.resolve_all_stack t;
      assert (Zone.equal stone.zone Battlefield);
      [%test_eq: int] (before + Bool.to_int draw) (count_hand t);
      [%test_eq: int] (Bool.to_int (not pay)) (I.mana_pool t Seat_1).c)
;;

let%test_unit "Absorb still grants life if a creature spell cannot be countered" =
  List.iter
    [ None, 4, false
    ; Some "Spellbreaker Behemoth", 4, false
    ; Some "Spellbreaker Behemoth", 5, true
    ; Some "Prowling Serpopard", 2, true
    ]
    ~f:(fun (source, power, protected) ->
      let t = game arbiter in
      Option.iter source ~f:(fun name ->
        ignore (opponent t Seat_1 (mk_card ~power:5 ~toughness:5 name) : Cr_object.t));
      let beast = I.put_in_hand t ~owner:Seat_1 (mk_card ~power ~toughness:4 "Beast") in
      let absorb = hand t ~types:[ Instant ] "Absorb" in
      I.set_phase t ~active:Seat_1 Precombat_main;
      Deck_card_test.cast_for t Seat_1 beast;
      let sid = (List.hd_exn (I.stack_entries t)).stack_id in
      I.set_phase t ~active:Seat_0 Precombat_main;
      play t ~target:(Stack_item sid) absorb "Absorb";
      [%test_eq: Zone.t] (if protected then Battlefield else Graveyard) beast.zone;
      [%test_eq: int] 43 (I.life t Seat_0))
;;

let%test_unit "Supreme Verdict can be targeted by Counterspell and still destroys \
               creatures"
  =
  let t = game arbiter in
  let creature = creature t "Colossal Dreadmaw" 6 in
  let counter = hand t ~types:[ Instant ] "Counterspell" in
  let verdict =
    I.put_in_hand t ~owner:Seat_1 (mk_card ~types:[ Sorcery ] "Supreme Verdict")
  in
  I.set_phase t ~active:Seat_1 Precombat_main;
  Deck_card_test.cast_for t Seat_1 verdict;
  let sid = (List.hd_exn (I.stack_entries t)).stack_id in
  I.set_phase t ~active:Seat_0 Precombat_main;
  play t ~target:(Stack_item sid) counter "Counterspell";
  [%test_eq: Zone.t] Graveyard creature.zone
;;

let%test_unit "battle cry buffs only other attackers, battalion and both Law Above \
               thresholds see the attack"
  =
  let t = game aurelia in
  let paladin = creature t "Accorder Paladin" 3 in
  let tajic = creature t "Tajic, Blade of the Legion" 2 in
  let angel = creature t "Aurelia, the Law Above" 4 in
  let allies = List.init 3 ~f:(fun i -> creature t (sprintf "Ally %d" i) 1) in
  let before = count_hand t in
  attackers_step t;
  attack t (paladin :: tajic :: allies);
  order_triggers t Seat_0 4;
  I.resolve_all_stack t;
  assert (power t paladin = 3 && power t tajic = 8 && power t angel = 4);
  List.iter allies ~f:(fun obj -> assert (power t obj = 2));
  [%test_eq: int] (before + 1) (count_hand t);
  [%test_eq: int] 43 (I.life t Seat_0);
  [%test_eq: int] 37 (I.life t Seat_2)
;;

let%test_unit "Assemble the Legion accumulates muster counters and Hour of Reckoning \
               spares tokens"
  =
  let t = game aurelia in
  let army = own_enchantment t "Assemble the Legion" in
  let vampire = creature t "Welcoming Vampire" 2 in
  let before = count_hand t in
  upkeep t;
  upkeep t;
  [%test_eq: int] 2 (Cr_object.counter_count army (Generic "Muster"));
  assert (
    List.length (tokens t) = 3 && List.for_all (tokens t) ~f:(fun o -> has t o Haste));
  (* Both simulated upkeeps occur in the same turn. *)
  [%test_eq: int] (before + 1) (count_hand t);
  I.set_phase t ~active:Seat_0 Precombat_main;
  let hour =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card ~types:[ Sorcery ] ~generic:4 ~colored:[ W; W; W ] "Hour of Reckoning")
  in
  mana t [] 4;
  play t hour "Hour of Reckoning";
  assert (Zone.equal vampire.zone Graveyard && List.length (tokens t) = 3);
  assert (List.for_all (tokens t) ~f:(fun o -> o.tapped))
;;

let%test_unit "Spore Frog prevents damage in both of Aurelia's combats" =
  let t = game aurelia in
  let angel = cast_commander t in
  let fog = creature t "Spore Frog" 1 in
  attackers_step t;
  attack t [ angel ];
  play t fog "Prevent combat damage";
  advance_to t Declare_blockers;
  advance_to t Declare_attackers;
  attack t [ angel ];
  advance_to t Postcombat_main;
  [%test_eq: int] 40 (I.life t Seat_1);
  [%test_eq: int] 0 (I.commander_damage t ~defender:Seat_1 ~from_commander_owner:Seat_0)
;;

let%test_unit "Skullclamp sees the equipped creature dying before detachment and Meren \
               sees a real death"
  =
  List.iter [ false; true ] ~f:(fun replaced ->
    let t = game meren in
    ignore (put t meren : Cr_object.t);
    if replaced then ignore (own_enchantment t "Rest in Peace" : Cr_object.t);
    let clamp = artifact t "Skullclamp" in
    let elf = put t (mk_card ~power:1 ~toughness:1 "Elf") in
    let before = count_hand t in
    mana t [] 1;
    play t ~target:(Permanent elf.id) clamp "Equip";
    if not replaced then (
      order_triggers t Seat_0 2;
      I.resolve_all_stack t);
    [%test_eq: Zone.t] (if replaced then Exile else Graveyard) elf.zone;
    assert (Option.is_none clamp.attached_to);
    [%test_eq: int] (if replaced then 0 else 1) (I.experience_counters t Seat_0);
    [%test_eq: int] (before + if replaced then 0 else 2) (count_hand t))
;;

let%test_unit "Fleshbag Marauder lets players choose in turn order, then sacrifices \
               simultaneously"
  =
  let t = game meren in
  let cutthroat = creature t "Zulaport Cutthroat" 1 in
  let foe = opponent t Seat_1 (mk_card ~power:2 ~toughness:2 "Victim") in
  let spared = opponent t Seat_1 (mk_card ~power:3 ~toughness:3 "Survivor") in
  let marauder = hand t "Fleshbag Marauder" in
  play t marauder "Fleshbag Marauder";
  choose t [ "Fleshbag Marauder" ];
  assert (Zone.equal marauder.zone Battlefield);
  choose_for t Seat_1 "Victim";
  I.resolve_all_stack t;
  assert (Zone.equal foe.zone Graveyard && Zone.equal marauder.zone Graveyard);
  assert (Zone.equal cutthroat.zone Battlefield && Zone.equal spared.zone Battlefield);
  [%test_eq: int] 41 (I.life t Seat_0);
  List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun seat ->
    [%test_eq: int] 39 (I.life t seat))
;;

let%test_unit "Meren loses her announced target when Phyrexian Reclamation returns it \
               first"
  =
  let t = game meren in
  ignore (cast_commander t : Cr_object.t);
  let enchantment = own_enchantment t "Phyrexian Reclamation" in
  let grave name =
    I.put_in_graveyard t ~owner:Seat_0 (mk_card ~generic:2 ~power:2 ~toughness:2 name)
  in
  let first = grave "First" in
  let second = grave "Second" in
  I.set_phase t ~active:Seat_0 Postcombat_main;
  advance_to t End_step;
  choose t [ "First" ];
  mana t [ B ] 1;
  play t ~target:(Permanent first.id) enchantment "Return creature";
  assert (Zone.equal first.zone Hand && Zone.equal second.zone Graveyard);
  [%test_eq: int] 38 (I.life t Seat_0)
;;

let%test_unit "Carrion Feeder pays with the chosen nontoken or token and Golgari \
               Germination distinguishes them"
  =
  let t = game meren in
  ignore (cast_commander t : Cr_object.t);
  let feeder = creature t "Carrion Feeder" 1 in
  let prey = creature t "Feral Prowler" 1 in
  ignore (own_enchantment t "Golgari Germination" : Cr_object.t);
  let before = count_hand t in
  let eat name =
    activate t feeder "Add a +1/+1 counter";
    choose t [ name ];
    if String.equal name "Feral Prowler" then order_triggers t Seat_0 3;
    I.resolve_all_stack t
  in
  eat "Feral Prowler";
  assert (Zone.equal prey.zone Graveyard && List.length (tokens t) = 1);
  assert ((eval t feeder).cant_block && power t feeder = 2);
  [%test_eq: int] (before + 1) (count_hand t);
  eat "Saproling";
  assert (List.is_empty (tokens t) && power t feeder = 3);
  [%test_eq: int] 2 (I.experience_counters t Seat_0)
;;

let%test_unit "Reanimate respects the chosen graveyard, mana value and controller, and \
               Regrowth can take a land"
  =
  let t = game meren in
  let mine = I.put_in_graveyard t ~owner:Seat_0 (mk_card ~power:1 ~toughness:1 "Elf") in
  let swamp = I.put_in_graveyard t ~owner:Seat_0 (mk_card ~types:[ Land ] "Swamp") in
  let stolen =
    I.put_in_graveyard
      t
      ~owner:Seat_2
      (mk_card ~generic:4 ~colored:[ B; B ] ~power:6 ~toughness:6 "Grave Titan")
  in
  let spell = Card_choice_test.card t "Reanimate" in
  assert (Option.is_none (find t ~target:(Permanent swamp.id) spell "Reanimate"));
  play t ~target:(Permanent stolen.id) spell "Reanimate";
  assert (Zone.equal stolen.zone Battlefield && Seat.equal stolen.controller Seat_0);
  assert (Seat.equal stolen.owner Seat_2 && Zone.equal mine.zone Graveyard);
  [%test_eq: int] 34 (I.life t Seat_0);
  [%test_eq: int] 2 (List.length (tokens t));
  let regrowth = Card_choice_test.card t "Regrowth" in
  play t ~target:(Permanent swamp.id) regrowth "Regrowth";
  [%test_eq: Zone.t] Hand swamp.zone
;;

let%test_unit "Eternal Witness explicitly chooses a graveyard card and can decline at \
               resolution"
  =
  List.iter [ true; false ] ~f:(fun accept ->
    let t = game meren in
    let wanted =
      I.put_in_graveyard t ~owner:Seat_0 (mk_card ~types:[ Sorcery ] "Harmonize")
    in
    let other = I.put_in_graveyard t ~owner:Seat_0 (mk_card ~types:[ Land ] "Forest") in
    let witness = hand t "Eternal Witness" in
    play t witness "Eternal Witness";
    choose t [ "Harmonize" ];
    I.resolve_all_stack t;
    choose t [ (if accept then "Accept" else "Decline") ];
    [%test_eq: Zone.t] (if accept then Hand else Graveyard) wanted.zone;
    [%test_eq: Zone.t] Graveyard other.zone)
;;

let%test_unit "Power thresholds see an anthem and the Uprising's intervening condition \
               is rechecked"
  =
  let t = game ruric in
  let beast = creature t "Garruk's Companion" 3 in
  let anthem = own_enchantment t "Glorious Anthem" in
  let uprising = hand t ~types:[ Enchantment ] "Garruk's Uprising" in
  let bolt = hand t ~types:[ Instant ] "Generous Gift" in
  let before = count_hand t in
  activate t uprising "Garruk's Uprising";
  (* Stop for priority with the Uprising trigger on the stack. *)
  ignore
    (pass_until_phase_or_prompt t ~stop_on:(fun seat _ ->
       Seat.equal seat Seat_0 && Zone.equal uprising.zone Battlefield)
     : Engine_intf.Step_result.t);
  play t ~target:(Permanent anthem.id) bolt "Generous Gift";
  [%test_eq: int] (before - 2) (count_hand t);
  assert (has t beast Trample);
  ignore (own_enchantment t "Elemental Bond" : Cr_object.t);
  ignore (own_enchantment t "Glorious Anthem" : Cr_object.t);
  let medium = hand t ~power:2 "Medium" in
  play t medium "Medium";
  [%test_eq: int] (before - 1) (count_hand t);
  let big = hand t ~power:3 "Big" in
  play t big "Big";
  order_triggers t Seat_0 2;
  I.resolve_all_stack t;
  [%test_eq: int] (before + 1) (count_hand t)
;;

let%test_unit "Ghalta uses total power, Goreclaw discounts large creatures and pumps \
               only qualified ones"
  =
  let t = game ruric in
  let bear = creature t "Goreclaw, Terror of Qal Sisma" 4 in
  let small = creature t "Small" 3 in
  let ghalta =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card
         ~generic:10
         ~colored:[ G; G ]
         ~power:12
         ~toughness:12
         "Ghalta, Primal Hunger")
  in
  mana t [ G; G ] 0;
  assert (Option.is_none (find t ghalta "Ghalta"));
  I.set_phase t ~active:Seat_0 Precombat_main;
  mana t [] 1;
  play t ghalta "Ghalta";
  assert ((I.mana_pool t Seat_0).c = 0);
  attackers_step t;
  attack t [ bear ];
  I.resolve_all_stack t;
  assert (has t bear Trample && power t bear = 5 && power t ghalta = 13);
  assert ((not (has t small Trample)) && power t small = 3)
;;

let%test_unit "Ghalta, Stampede Tyrant puts a selected group on the battlefield together" =
  let t = game ruric in
  let tyrant = hand t ~power:12 "Ghalta, Stampede Tyrant" in
  let keep = hand t "Elvish Mystic" in
  let boar = hand t ~power:7 "End-Raze Forerunners" in
  let elf = hand t ~power:1 "Llanowar Elves" in
  play t tyrant "Ghalta";
  choose t [ "End-Raze"; "Llanowar Elves" ];
  order_entries t Seat_0 2;
  I.resolve_all_stack t;
  assert (Zone.equal keep.zone Hand && power t boar = 7 && power t tyrant = 14);
  assert (power t elf = 3 && has t elf Trample && has t elf Vigilance)
;;

let%test_unit "Craterhoof and Stampede calculate once and do not buff later entrants" =
  let t = game ruric in
  let elf = creature t "Elvish Mystic" 1 in
  let hoof = hand t ~power:5 "Craterhoof Behemoth" in
  play t hoof "Craterhoof";
  assert (power t hoof = 7 && power t elf = 3);
  Card_choice_test.cast t "Overwhelming Stampede";
  assert (power t hoof = 14 && power t elf = 10 && has t elf Trample);
  let late = creature t "Late" 2 in
  assert (power t late = 2 && not (has t late Trample))
;;

let%test_unit "Blasphemous Act counts every creature and Heroic Intervention protects \
               existing permanents"
  =
  let t = game ruric in
  let own = creature t "Elvish Mystic" 1 in
  let item = artifact t "Basilisk Collar" in
  let other = opponent t Seat_2 (mk_card ~power:6 ~toughness:6 "Colossal Dreadmaw") in
  Card_choice_test.cast t "Heroic Intervention";
  let late = creature t "Late" 1 in
  assert (
    has t item Hexproof && has t own Indestructible && not (has t late Indestructible));
  let wipe =
    I.put_in_hand
      t
      ~owner:Seat_0
      (mk_card ~types:[ Sorcery ] ~generic:8 ~colored:[ R ] "Blasphemous Act")
  in
  mana t [ R ] 4;
  play t wipe "Blasphemous Act";
  assert (own.tapped && Zone.equal own.zone Battlefield);
  assert (Zone.equal late.zone Graveyard && Zone.equal other.zone Graveyard)
;;

let%test_unit "Zhur-Taa Druid triggers on mana payment and Burning-Tree Emissary accepts \
               two green mana"
  =
  let t = game ruric in
  let druid = creature t "Zhur-Taa Druid" 1 in
  let shaman = hand t "Burning-Tree Emissary" in
  mana t [ G ] 0;
  play t shaman "Burning-Tree";
  assert (druid.tapped && Zone.equal shaman.zone Battlefield);
  [%test_eq: int] 1 (Mana_pool.get (I.mana_pool t Seat_0) (Color R));
  [%test_eq: int] 1 (Mana_pool.get (I.mana_pool t Seat_0) (Color G));
  [%test_eq: int] 40 (I.life t Seat_0);
  [%test_eq: int] 39 (I.life t Seat_3)
;;

let%test_unit "Wooded Foothills finds a dual and leaves the life payment to its \
               controller"
  =
  List.iter [ true; false ] ~f:(fun pay ->
    let t = game ruric in
    let fetch = put t (mk_card ~types:[ Land ] "Wooded Foothills") in
    let shock =
      I.put_on_top_of_library t ~owner:Seat_0 (mk_card ~types:[ Land ] "Stomping Ground")
    in
    play t fetch "Fetch";
    choose t [ "Stomping Ground" ];
    choose t [ (if pay then "Pay" else "tapped") ];
    I.resolve_all_stack t;
    assert (Zone.equal fetch.zone Graveyard && Zone.equal shock.zone Battlefield);
    [%test_eq: bool] (not pay) shock.tapped;
    [%test_eq: int] (if pay then 37 else 39) (I.life t Seat_0))
;;

let%test_unit "Llanowar Tribe pays for Skyshroud Claim, which permits one or two chosen \
               Forests"
  =
  List.iter [ false; true ] ~f:(fun both ->
    let t = game ruric in
    let elves = creature t "Llanowar Tribe" 3 in
    let one =
      I.put_on_top_of_library t ~owner:Seat_0 (mk_card ~types:[ Land ] "Forest")
    in
    let two =
      I.put_on_top_of_library
        t
        ~owner:Seat_0
        (mk_card ~types:[ Land ] "Commercial District")
    in
    let claim =
      I.put_in_hand
        t
        ~owner:Seat_0
        (mk_card ~types:[ Sorcery ] ~generic:3 ~colored:[ G ] "Skyshroud Claim")
    in
    mana t [] 1;
    play t claim "Skyshroud";
    let first = sprintf "Forest (#%d)" (Ids.Card_instance_id.to_int one.id) in
    choose t (if both then [ first; "Commercial District" ] else [ first ]);
    if both then order_entries t Seat_0 2;
    assert (elves.tapped && Zone.equal one.zone Battlefield && not one.tapped);
    [%test_eq: Zone.t] (if both then Battlefield else Library) two.zone;
    if both
    then (
      assert two.tapped;
      I.resolve_all_stack t;
      choose t []))
;;

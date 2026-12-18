open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module D = Cr_card_dsl
module E = Evaluated_characteristics
module A = Cr_rules_test.Activation_test
module F = Object_filter

let make = Cr_rules_test.mk_card
let give = Ability_target_test.give
let eval = A.eval
let put t oracle = I.put_on_battlefield t ~owner:Seat_0 oracle
let named t name = put t (from_catalog name)

let matches t ?source f (obj : Cr_object.t) =
  I.matches_filter t ~controller:Seat_0 ?source f obj.id
;;

let rules t (obj : Cr_object.t) = Option.value_exn (I.evaluated_rules t obj.id)
let spell = Ability_target_test.spell

let game ?(defs = []) () =
  let t = Ramp_test.game ~defs () in
  Cr_engine.set_check_invariants t true;
  t
;;

let attach t (attachment : Cr_object.t) (target : Cr_object.t) =
  I.attach_to t ~attachment_id:attachment.id ~target_id:target.id
;;

(* Use real definitions with a controlled type line so that every card, including
   noncreatures and spells, is subject to each removal effect. Only the probe changes
   type. Blood Moon leaves basics alone. *)
let%test_unit "CR 305.7 and 613. All registered rules text obeys ability loss" =
  let names = D.registered_card_names () in
  [%test_eq: int] 669 (List.length names);
  List.iter names ~f:(fun name ->
    List.iter
      [ "Dress Down"; "Humility"; "Imprisoned in the Moon"; "Blood Moon" ]
      ~f:(fun suppressor ->
        let t = game () in
        let moon = String.equal suppressor "Blood Moon" in
        let types = if moon then [ Card.Card_type.Land ] else [ Creature ] in
        let subject =
          put t (make ~types ~power:3 ~toughness:3 ~keywords:[ Flying ] name)
        in
        if (eval t subject).is_planeswalker
           && not (String.equal suppressor "Imprisoned in the Moon")
        then give t subject (Set_types_and_subtypes { types; subtypes = [] });
        let blanker = named t suppressor in
        if String.equal suppressor "Imprisoned in the Moon" then attach t blanker subject;
        let ev = eval t subject in
        let exempt = moon && ev.is_basic in
        let def = rules t subject in
        if Bool.equal exempt ev.abilities_removed
           || Bool.(matches t (Has_keyword Flying) subject <> exempt)
        then failwithf "%s against %s did not apply ability loss" suppressor name ();
        if (not exempt)
           && not
                (List.is_empty def.activated
                 && List.is_empty def.mana_abilities
                 && List.is_empty def.triggers
                 && List.is_empty def.statics)
        then failwithf "%s left intrinsic rules on %s" suppressor name ();
        if moon && not exempt
        then (
          assert (matches t (Has_basic_land_type Mountain) subject);
          if I.open_mana_sources t Seat_0 <> 1
          then failwithf "%s failed to grant red from %s" suppressor name ());
        if String.equal suppressor "Imprisoned in the Moon"
        then (
          if not
               (matches
                  t
                  (And [ Has_type Land; Not (Has_type Creature); Colorless ])
                  subject)
          then failwithf "Wrong types or color after Imprisoned on %s" name ();
          assert (E.has_grant ev (Tap_for_mana Colorless)))))
;;

let forest_search ~basic_only =
  D.Effect.Core
    (Search_library
       { who = Controller
       ; filter =
           And [ Has_type Land; (if basic_only then Basic else Any); Has_basic_land_type Forest ]
       ; to_zone = Hand
       ; to_top = false
       ; tapped = false
       ; count = 1
       ; reveal = true
       ; optional = false; shuffle = true
       })
;;

let%test_unit "CR 205.4 and 305.6. A basic land type is independent of the basic \
               supertype"
  =
  let forest = "Snow-Covered Forest" in
  let duals = [ "Breeding Pool"; "Tropical Island"; "Temple Garden"; "Ketria Triome" ] in
  let lands = (forest :: duals) @ [ "Forest"; "Karplusan Forest"; "Island" ] in
  List.iter [ false; true ] ~f:(fun basic_only ->
    let name = "Find a Forest" in
    let t = game ~defs:[ spell name (forest_search ~basic_only) ] () in
    let objects =
      List.map lands ~f:(fun name ->
        I.put_on_top_of_library t ~owner:Seat_0 (from_catalog name))
    in
    let pool = List.nth_exn objects 1 in
    assert (
      matches
        t
        (And [ Has_basic_land_type Island; Has_basic_land_type Forest; Not Basic ])
        pool);
    let expected = [ forest; "Forest" ] @ if basic_only then [] else duals in
    Ramp_test.cast t name;
    match I.pending_prompt t with
    | Some (Seat_0, Choose_options { options; min_choices = 1; max_choices = 1; _ }) ->
      [%test_eq: string list]
        (List.sort ("Fail to find" :: expected) ~compare:String.compare)
        (List.sort options ~compare:String.compare);
      let index =
        if basic_only
        then 0
        else List.findi_exn options ~f:(fun _ s -> String.equal s "Breeding Pool") |> fst
      in
      act t Seat_0 (Choose_option_indices [ index ]);
      if not basic_only then [%test_eq: Zone.t] Hand pool.zone
    | _ -> failwith "Expected an optional Forest search")
;;

let%test_unit "Basic Plains searches exclude typed nonbasics but include snowy basics" =
  let name = "Find basic Plains" in
  let t =
    game
      ~defs:
        [ spell
            name
            (Core
               (Search_library
                  { who = Controller
                  ; filter = And [ Basic; Has_basic_land_type Plains ]
                  ; to_zone = Hand
                  ; to_top = false
                  ; tapped = false
                  ; count = 2
                  ; reveal = true
                  ; optional = false; shuffle = true
                  }))
        ]
      ()
  in
  List.iter [ "Hallowed Fountain"; "Plains"; "Snow-Covered Plains" ] ~f:(fun n ->
    ignore (I.put_on_top_of_library t ~owner:Seat_0 (from_catalog n) : Cr_object.t));
  Ramp_test.cast t name;
  match I.pending_prompt t with
  | Some (Seat_0, Choose_options { options; _ }) ->
    [%test_eq: int] 2 (List.length options);
    act t Seat_0 (Choose_option_indices [ 0; 1 ])
  | _ -> failwith "Expected a basic Plains search"
;;

let%test_unit "CR 305.7. Blood Moon changes filter membership but leaves a snowy basic \
               alone"
  =
  let t = game () in
  let pool = named t "Breeding Pool" in
  let snow = named t "Snow-Covered Forest" in
  let forest = F.Has_basic_land_type Forest in
  give t pool (Override_name "Forest");
  give t snow (Override_name "Breeding Pool");
  assert (matches t forest pool && matches t forest snow);
  ignore (named t "Blood Moon" : Cr_object.t);
  assert (matches t (And [ Not Basic; Not forest; Has_basic_land_type Mountain ]) pool);
  assert (matches t (And [ Basic; forest; Not (Has_basic_land_type Mountain) ]) snow);
  let green =
    I.put_in_hand t ~owner:Seat_0 (make ~types:[ Instant ] ~colored:[ G ] "Green probe")
  in
  snow.tapped <- true;
  assert (Option.is_none (cast_index (priority t Seat_0) green));
  I.set_phase t ~active:Seat_0 Precombat_main;
  snow.tapped <- false;
  assert (Option.is_some (cast_index (priority t Seat_0) green))
;;

let cast_probe ?target t name =
  let probe = I.put_in_hand t ~owner:Seat_0 (make ~types:[ Instant ] name) in
  cast ?target t Seat_0 probe;
  I.resolve_all_stack t
;;

let%test_unit "Khârn's prevention follows the ability across name changes and disappears \
               under Dress Down"
  =
  let name = "Damage probe" in
  let damage = spell name (Core (Deal_damage (Target (`Creature Any), Const 1))) in
  List.iter [ `Real; `Blanked; `Namesake ] ~f:(fun case ->
    let t = game ~defs:[ damage ] () in
    let real = "Khârn the Betrayer" in
    let other = "Unrelated creature" in
    let source, label =
      match case with
      | `Namesake -> other, real
      | `Real | `Blanked -> real, other
    in
    let victim = put t (make ~power:5 ~toughness:4 source) in
    give t victim (Override_name label);
    if Poly.equal case `Blanked then ignore (named t "Dress Down" : Cr_object.t);
    [%test_eq: string] label (eval t victim).name;
    cast_probe t ~target:(Permanent victim.id) name;
    match case with
    | `Real ->
      [%test_eq: int] 0 victim.damage_marked;
      (match I.pending_prompt t with
       | Some (Seat_0, Choose_options { options = [ _ ]; _ }) ->
         act t Seat_0 (Choose_option_indices [ 0 ])
       | _ -> failwith "Missing donation choice");
      [%test_eq: Seat.t] Seat_1 (eval t victim).controller;
      [%test_eq: string list] [ "Khârn Sigil of Corruption" ] (I.stack_labels t)
    | `Blanked | `Namesake ->
      [%test_eq: int] 1 victim.damage_marked;
      [%test_eq: Seat.t] Seat_0 (eval t victim).controller;
      assert (Option.is_none (I.pending_prompt t)))
;;

let%test_unit "Puresteel's metalcraft and Mantle's granted ability are layer-6 effects" =
  let t = game () in
  let paladin = named t "Puresteel Paladin" in
  let wearer = named t "Grizzly Bears" in
  let mantle = named t "Umbral Mantle" in
  let equipment = named t "Skullclamp" in
  give t paladin (Override_name "A renamed Knight");
  give t mantle (Override_name "A renamed Equipment");
  assert (not (E.has_grant (eval t equipment) Equip_zero));
  ignore (put t (make ~types:[ Artifact ] "Third artifact") : Cr_object.t);
  attach t mantle wearer;
  wearer.tapped <- true;
  I.add_mana t Seat_0 Colorless 3;
  let check allowed =
    I.set_phase t ~active:Seat_0 Precombat_main;
    [%test_eq: bool] allowed (E.has_grant (eval t equipment) Equip_zero);
    [%test_eq: bool]
      allowed
      (E.has_grant
         (eval t wearer)
         (Untap_and_modify_pt { mana = Cr_mana_cost.make ~generic:3 []; power = 2; toughness = 2 }));
    [%test_eq: bool]
      allowed
      (Option.is_some (A.find t equipment ~target:(Permanent wearer.id) "Equip {0}"));
    [%test_eq: bool] allowed (Option.is_some (A.find t wearer "Untap: +2/+2"))
  in
  check true;
  ignore (named t "Dress Down" : Cr_object.t);
  check false
;;

let%test_unit "Flash from transformed Heliod uses the current rules despite a new name" =
  let t = game () in
  let heliod = put t (make ~power:4 ~toughness:4 "Heliod, the Radiant Dawn") in
  Audit_scenario.set_reverse_face heliod;
  give t heliod (Override_name "Renamed God");
  let sorcery = I.put_in_hand t ~owner:Seat_0 (make ~types:[ Sorcery ] "Timing probe") in
  let can_cast () =
    I.set_phase t ~active:Seat_0 Upkeep;
    Option.is_some (cast_index (priority t Seat_0) sorcery)
  in
  assert (can_cast ());
  attach t (named t "Imprisoned in the Moon") heliod;
  assert (not (can_cast ()));
  assert (matches t (And [ Has_type Land; Not (Has_type Creature) ]) heliod)
;;

let%test_unit "An animated Folio loses its table-wide hand-size effect when blanked" =
  let t = engine ~phase:End_step () in
  let folio = I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Folio of Fancies") in
  give t folio (Add_type Creature);
  give ~slot:1 t folio (Set_base_pt (2, 2));
  ignore (named t "Humility" : Cr_object.t);
  let extra = Cleanup_discard_test.add_opt t in
  let options = Cleanup_discard_test.cleanup_options t ~count:1 in
  act
    t
    Seat_0
    (Choose_option_indices [ Cleanup_discard_test.discard_index options extra ]);
  Cleanup_discard_test.next_upkeep t;
  [%test_eq: Zone.t] Graveyard extra.zone
;;

let%test_unit "CR 610.3. Grasp's existing exile ends even after name and ability loss" =
  let bounce = spell "Return probe" (Core (Move_object (Bounce (`Permanent Any)))) in
  let t = game ~defs:[ bounce ] () in
  let victim =
    I.put_on_battlefield t ~owner:Seat_1 (make ~power:2 ~toughness:2 "Captive")
  in
  let grasp =
    I.put_in_hand t ~owner:Seat_0 (make ~types:[ Enchantment ] "Grasp of Fate")
  in
  cast t Seat_0 grasp;
  I.resolve_all_stack t;
  A.choose t [ "Captive" ];
  I.resolve_all_stack t;
  [%test_eq: Zone.t] Exile victim.zone;
  give t grasp (Override_name "Other enchantment");
  give ~slot:1 t grasp (Add_type Land);
  ignore (named t "Blood Moon" : Cr_object.t);
  assert (eval t grasp).abilities_removed;
  cast_probe t "Return probe" ~target:(Permanent grasp.id);
  [%test_eq: Zone.t] Hand grasp.zone;
  [%test_eq: Zone.t] Battlefield victim.zone;
  assert (Option.is_none victim.exiled_by)
;;

let%test_unit "CR 111.3. Treasure and Urza's Construct have copiable abilities \
               independent of their names"
  =
  List.iter [ "Dress Down"; "Humility" ] ~f:(fun blanker ->
    let name = "Token maker" in
    let specs =
      D.Token_spec.
        [ { treasure with name = "Construct Token" }
        ; { urza_construct with name = "Treasure Token" }
        ; { treasure with abilities = [] }
        ]
    in
    let body =
      D.Effect.Core (Sequence (List.map specs ~f:(fun token ->
           D.Core_effect.Create_token { who = Controller; tokens = `Batch [ token ]; count = Const 1 })))
    in
    let t = game ~defs:[ spell name body ] () in
    cast_probe t name;
    let tokens =
      Generated_token_test.tokens t
      |> List.sort ~compare:(fun a b -> Ids.Card_instance_id.compare a.id b.id)
    in
    let mana, construct, vanilla =
      match tokens with
      | [ a; b; c ] -> a, b, c
      | _ -> failwith "Missing generated tokens"
    in
    give t mana (Add_type Creature);
    give ~slot:1 t mana (Set_base_pt (2, 2));
    mana.summoning_sick <- false;
    assert (matches t (And [ Token; Has_type Creature; Has_subtype Treasure ]) mana);
    assert (List.is_empty (rules t vanilla).mana_abilities);
    [%test_eq: int] 1 (I.open_mana_sources t Seat_0);
    Cr_object.add_counters construct Plus_one 1;
    [%test_eq: int] 4 (A.power t construct);
    ignore (named t blanker : Cr_object.t);
    [%test_eq: int] 0 (I.open_mana_sources t Seat_0);
    [%test_eq: int]
      (if String.equal blanker "Humility" then 2 else 1)
      (A.power t construct);
    assert (matches t (And [ Token; Has_type Artifact; Has_subtype Treasure ]) mana))
;;

let%test_unit "CR 604.3. Power filters apply CDAs to hand, graveyard and stack candidates" =
  let predicate = F.And [ Has_type Creature; Power (Eq, Controller_hand_size) ] in
  let recover =
    spell "Recover" (Core (Move_object (From_graveyard (`Own_gy_permanent predicate, `Hand))))
  in
  let spell_filter = F.And [ In_zone Stack; predicate ] in
  let counter =
    spell
      "Counterprobe"
      (Core (Counter_spell { target = `Spell spell_filter; unless_pay = None }))
  in
  let t = game ~defs:[ recover; counter ] () in
  let crawler () = make ~types:[ Artifact; Creature ] ~power:0 ~toughness:0 "Psychosis Crawler" in
  let hand oracle = I.put_in_hand t ~owner:Seat_0 oracle in
  let in_hand = hand (crawler ()) in
  let in_gy = I.put_in_graveyard t ~owner:Seat_0 (crawler ()) in
  let recover = hand (make ~types:[ Sorcery ] "Recover") in
  let counter = hand (make ~types:[ Instant ] "Counterprobe") in
  assert (matches t predicate in_hand && matches t predicate in_gy);
  assert (Option.is_some (cast_index (priority t Seat_0) recover ~target:(Permanent in_gy.id)));
  cast t Seat_0 in_hand;
  let stack_id = (List.hd_exn (I.stack_entries t)).stack_id in
  let target = Action.Target.Stack_item stack_id in
  assert (Option.is_some (cast_index (priority t Seat_0) counter ~target));
  cast t Seat_0 counter ~target;
  I.resolve_all_stack t;
  [%test_eq: Zone.t] Graveyard in_hand.zone
;;

let%test_unit "One nested filter drives a layer, an ETB trigger and a target announcement" =
  let count = Quantity.Count_objects (And [ Has_type Artifact; Controlled_by You ]) in
  let filter =
    F.And
      [ Has_type Creature
      ; Not Token
      ; Controlled_by You
      ; Or [ Has_keyword Flying; Has_keyword Reach ]
      ; Mana_value (Le, count)
      ]
  in
  let watch =
    Ability_target_test.trigger
      "Watcher"
      (D.Trigger_event.enters filter)
      (Core (Gain_life (Controller, Const 2)))
  in
  let remove = spell "Removal" (Core (Move_object (Permanent (`Permanent filter, Exile)))) in
  let t = game ~defs:[ watch; remove ] () in
  let source = put t (make ~types:[ Artifact ] "Watcher") in
  I.add_continuous_effect
    t
    { id = 991
    ; source_id = Some source.id
    ; source_controller = Seat_0
    ; timestamp = 991
    ; duration = While_source_on_battlefield
    ; from_static_ability = true
    ; filter
    ; modification = Modify_pt (2, 2)
    };
  let hand ~generic name =
    I.put_in_hand t ~owner:Seat_0 (make ~generic ~keywords:[ Flying ] ~power:2 ~toughness:2 name)
  in
  let eligible = hand ~generic:1 "Small flyer" in
  let other = hand ~generic:2 "Large flyer" in
  let removal = I.put_in_hand t ~owner:Seat_0 (make ~types:[ Instant ] "Removal") in
  I.add_mana t Seat_0 Colorless 3;
  List.iter [ eligible; other ] ~f:(fun o ->
    cast t Seat_0 o;
    I.resolve_all_stack t);
  [%test_eq: int] 42 (I.life t Seat_0);
  let check obj expected =
    let can_target =
      Option.is_some (cast_index (priority t Seat_0) removal ~target:(Permanent obj.Cr_object.id))
    in
    [%test_eq: bool] expected can_target;
    [%test_eq: int] (if expected then 4 else 2) (A.power t obj)
  in
  check eligible true;
  check other false;
  ignore (named t "Dress Down" : Cr_object.t);
  I.set_phase t ~active:Seat_0 Precombat_main;
  check eligible false;
  check other false
;;

let%test_unit "CR 601.2b–c and 602.2b. Target filters constrain payable X values for \
               casts and activations"
  =
  let name = "Variable exile" in
  let x_cost = Cr_mana_cost.make ~x_count:1 [] in
  let filter = F.Or [ Power (Eq, X); Mana_value (Eq, X) ] in
  let body = D.Effect.Core (Move_object (Permanent ((`Creature filter), Exile))) in
  List.iter [ `Spell; `Activation ] ~f:(fun kind ->
    let def =
      match kind with
      | `Spell -> { (spell name body) with mana_cost_override = Some x_cost }
      | `Activation ->
        { (D.Card_def.default ~name ~coverage:Full) with
          activated =
            [ { label = "Variable removal"
              ; body
              ; once_per_turn = false
              ; timing = Instant_speed
              ; resolution_text = None
              ; from_zone = Battlefield
              ; cost = { D.Activation_cost.empty with mana = x_cost }
              }
            ]
        }
    in
    let t = game ~defs:[ def ] () in
    let source =
      match kind with
      | `Spell -> I.put_in_hand t ~owner:Seat_0 (make ~types:[ Instant ] name)
      | `Activation -> put t (make ~types:[ Artifact ] name)
    in
    let target = put t (make ~generic:4 ~power:2 ~toughness:1 "Legal") in
    let other = put t (make ~generic:6 ~power:5 ~toughness:1 "Too expensive") in
    I.add_mana t Seat_0 Colorless 4;
    assert (
      Option.is_none (cast_index ~target:(Permanent other.id) (priority t Seat_0) source));
    cast t Seat_0 source ~target:(Permanent target.id);
    (match decision t with
     | Seat_0, Choose_options { options; _ } ->
       [%test_eq: string list] [ "X = 4"; "X = 2" ] options
     | _ -> failwith "Missing X selection");
    act t Seat_0 (Choose_option_indices [ 1 ]);
    [%test_eq: int] 2 (Mana_pool.total (I.mana_pool t Seat_0));
    I.resolve_all_stack t;
    [%test_eq: Zone.t] Exile target.zone)
;;

let%test_unit "CR 613.8. A predicate can depend on a grant or on the count of other \
               objects in the same layer"
  =
  let t = game () in
  let source = put t (make ~types:[ Enchantment ] "Source") in
  let subject = put t (make ~generic:1 ~power:2 ~toughness:2 "Scout") in
  let add id filter modification =
    I.add_continuous_effect
      t
      { id
      ; source_id = Some source.id
      ; source_controller = Seat_0
      ; timestamp = id
      ; duration = While_source_on_battlefield
      ; from_static_ability = true
      ; filter
      ; modification
      }
  in
  add
    701
    (And [ Has_type Creature; Mana_value (Le, Count_objects (Has_type Artifact)) ])
    (Add_subtype (Creature_type "Scout"));
  add 702 (Specific source.id) (Add_type Artifact);
  add 703 (Has_keyword Flying) (Add_keyword Haste);
  add 704 (Has_subtype (Creature_type "Scout")) (Add_keyword Flying);
  assert (matches t (Has_subtype (Creature_type "Scout")) subject);
  assert (matches t (Has_keyword Flying) subject);
  assert (matches t (Has_keyword Haste) subject)
;;

let%test_unit "CR 603.10a. A departing observer sees other creatures leave in either \
               order"
  =
  List.iter [ true; false ] ~f:(fun first ->
    let name = "Watch the exits" in
    let def =
      Ability_target_test.trigger
        name
        (Leaves_battlefield (And [ Has_type Creature; Not Self ]))
        (Core (Gain_life (Controller, Const 2)))
    in
    let t = game ~defs:[ def ] () in
    let watcher () = put t (make ~power:2 ~toughness:2 name) in
    let other () = I.put_on_battlefield t ~owner:Seat_1 (from_catalog "Grizzly Bears") in
    let observer, bear =
      if first
      then (
        let obj = watcher () in
        obj, other ())
      else (
        let obj = other () in
        watcher (), obj)
    in
    ignore (Graveyard_arrival_test.sweep t : Seat.t * Action.Prompt_kind.t);
    [%test_eq: Zone.t] Graveyard observer.zone;
    [%test_eq: Zone.t] Graveyard bear.zone;
    [%test_eq: string list] [ name ] (I.stack_labels t);
    settle t;
    [%test_eq: int] 42 (I.life t Seat_0))
;;

let%test_unit "CR 700.1. Equal source predicates observe the same damage packets" =
  let module C = Combat_assignment_test in
  List.iter [ F.Any; F.And [ Any ] ] ~f:(fun source ->
    let name = "Watch each hit" in
    let def =
      Ability_target_test.trigger
        name
        (D.Trigger_event.damage ~exact_amount:1 source (Creature Any))
        (Core (Gain_life (Controller, Const 1)))
    in
    let t = engine ~extra_defs:(String.Map.singleton name def) () in
    ignore (put t (make ~types:[ Enchantment ] name) : Cr_object.t);
    let attacker = C.put t Seat_0 0 6 "Attacker" in
    let blockers = List.init 2 ~f:(fun _ -> C.put t Seat_1 1 3 "Guard") in
    C.declare t [ attacker, blockers ];
    ignore (C.damage t : Seat.t * Action.Prompt_kind.t);
    Cr_rules_test.order_triggers t Seat_0 2;
    C.at_priority t Combat_damage;
    [%test_eq: string list] [ name; name ] (I.stack_labels t);
    settle t;
    [%test_eq: int] 42 (I.life t Seat_0))
;;

let%test_unit "CR 122.6. Counter filters see the entering creature and the result of mass \
               placement"
  =
  let name = "Count counters" in
  let watcher =
    Ability_target_test.trigger
      name
      (Counter_added (And [ Has_type Creature; Controlled_by You; Power (Ge, Const 3) ], None))
      (Core (Gain_life (Controller, Const 2)))
  in
  let entrant =
    { (D.Card_def.default ~name:"Growing" ~coverage:Full) with
      statics = [ Entry (Counters (Plus_one, Const 2)) ]
    }
  in
  let pump =
    spell
      "Group pump"
      (Core
         (Add_counters
            { target = Matching (And [ Has_type Creature; Controlled_by You ])
            ; kind = Plus_one
            ; count = Const 1
            }))
  in
  List.iter [ false; true ] ~f:(fun blank ->
    let t = game ~defs:[ watcher; entrant; pump ] () in
    ignore (put t (make ~types:[ Enchantment ] name) : Cr_object.t);
    if blank then ignore (named t "Dress Down" : Cr_object.t);
    let obj = I.put_in_hand t ~owner:Seat_0 (make ~power:1 ~toughness:1 "Growing") in
    cast t Seat_0 obj;
    I.resolve_all_stack t;
    [%test_eq: int] (if blank then 1 else 3) (A.power t obj);
    [%test_eq: int] (if blank then 40 else 42) (I.life t Seat_0);
    Ramp_test.cast t "Group pump";
    [%test_eq: int] (if blank then 2 else 4) (A.power t obj);
    [%test_eq: int] (if blank then 40 else 44) (I.life t Seat_0))
;;

let%test_unit "Two once-per-turn abilities on one object have independent occurrences" =
  let name = "Twin triggers" in
  let once event body =
    let trigger = List.hd_exn (Ability_target_test.trigger name event body).triggers in
    { trigger with once_per_turn = true }
  in
  let watcher =
    { (D.Card_def.default ~name ~coverage:Full) with
      triggers =
        [ once (D.Trigger_event.enters (Has_type Creature)) (Core (Gain_life (Controller, Const 2)))
        ; once (Life_change (You, `Gain)) (Core (Draw (Controller, Const 1)))
        ]
    }
  in
  let t = game ~defs:[ watcher ] () in
  ignore (put t (make ~types:[ Enchantment ] name) : Cr_object.t);
  let count () = List.length (I.library t Seat_0) in
  let before = count () in
  for i = 1 to 2 do
    let creature =
      I.put_in_hand t ~owner:Seat_0 (make ~power:1 ~toughness:1 (sprintf "Body %d" i))
    in
    cast t Seat_0 creature;
    I.resolve_all_stack t;
    [%test_eq: int] 42 (I.life t Seat_0);
    [%test_eq: int] (before - 1) (count ())
  done
;;

let%test_unit "CR 608.2h. A death trigger uses its source's last counters and owner when \
               choosing and rechecking a target"
  =
  let name = "Passing the torch" in
  let spec = F.And [ Controlled_by Owner; Power (Le, Source_counters Quest) ] in
  let def =
    Ability_target_test.trigger
      name
      (Dies Self)
      (Core (Move_object (Permanent (`Creature spec, Exile))))
  in
  let t = game ~defs:[ def ] () in
  let source = put t (make ~power:1 ~toughness:1 name) in
  let small = put t (make ~power:2 ~toughness:3 "Small") in
  let large = put t (make ~power:3 ~toughness:3 "Large") in
  let other = I.put_on_battlefield t ~owner:Seat_1 (make ~power:1 ~toughness:1 "Other") in
  Cr_object.add_counters source Quest 2;
  Cr_object.add_counters source Minus_one 1;
  I.run_sbas_and_flush_triggers t;
  [%test_eq: Zone.t] Graveyard source.zone;
  [%test_eq: int] 0 (Cr_object.counter_count source Quest);
  [%test_eq: string list] [ name ] (I.stack_labels t);
  I.resolve_all_stack t;
  [%test_eq: Zone.t] Exile small.zone;
  [%test_eq: Zone.t] Battlefield large.zone;
  [%test_eq: Zone.t] Battlefield other.zone
;;

let%test_unit "CR 608.2b. Additional damage targets use X at announcement and resolution" =
  let name = "Divided shot" in
  let body = D.Effect.Core (Deal_damage (Divide_between_two (`Creature (Power (Le, X))), Const 2)) in
  let def =
    { (spell name body) with mana_cost_override = Some (Cr_mana_cost.make ~x_count:1 []) }
  in
  let t = game ~defs:[ def ] () in
  let source = I.put_in_hand t ~owner:Seat_0 (make ~types:[ Instant ] name) in
  let first = put t (make ~power:2 ~toughness:3 "First") in
  let second = put t (make ~power:2 ~toughness:3 "Second") in
  ignore (put t (make ~power:3 ~toughness:3 "Large") : Cr_object.t);
  I.add_mana t Seat_0 Colorless 3;
  cast t Seat_0 source ~target:(Permanent first.id);
  A.choose t [ "X = 2" ];
  (match decision t with
   | Seat_0, Choose_options { options = [ _; option ]; _ } ->
     assert (String.is_substring option ~substring:"Second")
   | _ -> failwith "Expected just one legal second target");
  act t Seat_0 (Choose_option_indices [ 1 ]);
  I.resolve_all_stack t;
  [%test_eq: int * int] (1, 1) (first.damage_marked, second.damage_marked)
;;

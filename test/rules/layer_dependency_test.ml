open! Core
open Quadrille_protocol
open Quadrille_rules
open Cr_types
open Audit_scenario
module E = Evaluated_characteristics

let eval t (o : Cr_object.t) = I.evaluated_object t o.id |> Option.value_exn
let hand t name = I.put_in_hand t ~owner:Seat.Seat_0 (from_catalog name)

let enchant t spell (creature : Cr_object.t) =
  cast t Seat_0 spell ~target:(Permanent creature.id);
  settle t
;;

let add_static t (source : Cr_object.t) ~id ~timestamp filter modification =
  I.add_continuous_effect
    t
    { id
    ; timestamp
    ; source_id = Some source.id
    ; source_controller = source.controller
    ; duration = While_source_on_battlefield
    ; from_static_ability = true
    ; filter
    ; modification
    }
;;

let%test_unit "CR 613.7–8. Layer 7 orders enabled effects by timestamp and ID, once per ID" =
  let t = engine () in
  let body = Cr_rules_test.mk_card ~power:2 ~toughness:2 "Body" in
  let source = I.put_on_battlefield t ~owner:Seat_0 body in
  let muted = I.put_on_battlefield t ~owner:Seat_1 body in
  let filter = Object_filter.And [ Has_type Creature; Controlled_by You ] in
  add_static t source ~id:1 ~timestamp:1 (Specific muted.id) Remove_all_abilities;
  add_static t muted ~id:20 ~timestamp:2 (Has_type Creature) (Set_base_pt (99, 99));
  add_static t source ~id:20 ~timestamp:3 filter (Set_base_pt (3, 4));
  add_static t source ~id:30 ~timestamp:3 filter (Set_base_stat (`Power, 8));
  add_static t source ~id:20 ~timestamp:4 filter (Set_base_pt (40, 40));
  let check obj p q =
    let ev = eval t obj in
    [%test_eq: int * int] (p, q) (E.effective_power ev, E.effective_toughness ev)
  in
  check source 8 4;
  check muted 2 2;
  Cr_engine.invariant t
;;

let%test_unit "CR 613.8b. A P/T dependency loop falls back to the older grant" =
  let t = engine () in
  let body = Cr_rules_test.mk_card ~power:2 ~toughness:2 "Body" in
  let source = I.put_on_battlefield t ~owner:Seat_0 body in
  let filter = Object_filter.Power (Eq, Const 2) in
  (* Each pump would stop the other from applying. The independent toughness
     grant leaves that loop intact, so timestamp wins over the smaller ID. *)
  add_static t source ~id:2 ~timestamp:1 filter (Modify_pt (1, 0));
  add_static t source ~id:1 ~timestamp:2 filter (Modify_pt (5, 0));
  add_static t source ~id:3 ~timestamp:3 (Has_type Creature) (Modify_pt (0, 1));
  let ev = eval t source in
  [%test_eq: int * int] (3, 3) (E.effective_power ev, E.effective_toughness ev);
  Cr_engine.invariant t
;;

let%test_unit "CR 613.8. Recheck nested P/T predicates and cross-object counts after each grant" =
  List.iter [ Object_filter.Power (Lt, Const 3); Toughness (Lt, Const 3) ] ~f:(fun small ->
    let t = engine () in
    let body = Cr_rules_test.mk_card ~power:2 ~toughness:2 "Body" in
    let source = I.put_on_battlefield t ~owner:Seat_0 body in
    let other = I.put_on_battlefield t ~owner:Seat_1 body in
    let add id = add_static t source ~id ~timestamp:id in
    add 1 (And [ Controlled_by You; Not (Or [ small; Token ]) ]) (Modify_pt (5, 0));
    add 3 (Has_type Creature) (Modify_pt (1, 1));
    [%test_eq: int] 8 (E.effective_power (eval t source));
    (* The third grant enables both earlier grants. Now the second must
       precede the first because it takes the source below the threshold. *)
    let large_opponents =
      Quantity.Count_objects (And [ Controlled_by Opponent; Power (Ge, Const 3) ])
    in
    add 2 (And [ Controlled_by You; Mana_value (Lt, large_opponents) ]) (Modify_pt (-1, -1));
    [%test_eq: int] 2 (E.effective_power (eval t source));
    [%test_eq: int] 3 (E.effective_power (eval t other));
    Cr_engine.invariant t)
;;

(* Captain of the Watch, Oracle 9f2af06d-8fb7-4276-bb92-3559a6d1fa18. *)
let%test_unit "CR 613.8a. Removing the Captain's ability also removes vigilance from \
               Soldiers"
  =
  List.iter [ "Darksteel Mutation"; "Imprisoned in the Moon" ] ~f:(fun name ->
    let t = engine () in
    let captain = hand t "Captain of the Watch" in
    let aura = hand t name in
    let gift = hand t "Generous Gift" in
    I.add_mana t Seat_0 (Color W) 11;
    I.add_mana t Seat_0 (Color U) 1;
    cast t Seat_0 captain;
    settle t;
    let soldiers = List.filter (I.battlefield t) ~f:(fun o -> o.is_token) in
    [%test_eq: int] 3 (List.length soldiers);
    let check power vigilance =
      List.iter soldiers ~f:(fun o ->
        let ev = eval t o in
        [%test_eq: int] power (E.effective_power ev);
        [%test_eq: bool] vigilance (E.has_keyword ev Vigilance))
    in
    check 2 true;
    enchant t aura captain;
    check 1 false;
    cast t Seat_0 gift ~target:(Permanent aura.id);
    settle t;
    check 2 true)
;;

let%test_unit "CR 613.7. Removing abilities from only the recipient still uses timestamps"
  =
  List.iter [ false; true ] ~f:(fun grant_last ->
    let t = engine () in
    let bear = I.put_on_battlefield t ~owner:Seat_0 (from_catalog "Grizzly Bears") in
    let lord = hand t "Khenra Charioteer" in
    let mutation = hand t "Darksteel Mutation" in
    I.add_mana t Seat_0 (Color W) 3;
    I.add_mana t Seat_0 (Color G) 1;
    I.add_mana t Seat_0 (Color R) 1;
    let grant () =
      cast t Seat_0 lord;
      settle t
    in
    if not grant_last then grant ();
    enchant t mutation bear;
    if grant_last then grant ();
    assert (E.has_keyword (eval t lord) Trample);
    assert (E.has_keyword (eval t bear) Indestructible);
    [%test_eq: bool] grant_last (E.has_keyword (eval t bear) Trample))
;;

let%test_unit "eval_cache invalidates on isolated graveyard exchange, graveyard counters, commander casts, and creatures died reset" =
  let make_probe_oracle ?(power = 1) ?(toughness = 1) name : Card.Oracle_card.t =
    { name
    ; mana_cost = Card.Mana_cost.make ~generic:1 []
    ; types = [ Creature ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text = ""
    ; power = Some power
    ; toughness = Some toughness
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
  in
  let make_probe_defs name (qty : Quantity.t) =
    let def : Cr_card_dsl.Card_def.t =
      { (Cr_card_dsl.Card_def.default ~name ~coverage:Full) with
        statics =
          [ Continuous_grant
              { cond = Always
              ; filter = Self
              ; mods = [ Modify_pt (qty, Const 0) ]
              }
          ]
      }
    in
    String.Map.singleton (Cr_card_dsl.normalize_name name) def
  in
  (* 1. Isolated atomic same-size graveyard exchange (Count_graveyard Instant):
     Warm eval_cache with 1 Instant in graveyard (length 1 -> power 2), then atomically
     replace it with a Creature (length remains 1 with zero intermediate cache refresh ->
     power drops to 1). *)
  let gy_probe_name = "Graveyard Cache Probe" in
  let t1 =
    engine ~extra_defs:(make_probe_defs gy_probe_name (Count_graveyard (Has_type Instant))) ()
  in
  let probe1 = I.put_on_battlefield t1 ~owner:Seat_0 (make_probe_oracle gy_probe_name) in
  let bolt = I.put_in_graveyard t1 ~owner:Seat_0 (from_catalog "Lightning Bolt") in
  [%test_eq: int] 2 (E.effective_power (eval t1 probe1));
  let _ =
    I.replace_in_graveyard t1 ~owner:Seat_0 ~remove:bolt.id (from_catalog "Grizzly Bears")
  in
  [%test_eq: int] 1 (List.length (I.graveyard t1 Seat_0));
  [%test_eq: int] 1 (E.effective_power (eval t1 probe1));

  (* 2. Isolated graveyard counter mutation via delayed trigger (Count_graveyard Has_counter):
     Sacrifice a creature whose Dies trigger schedules a delayed trigger at End_step that
     puts a counter on itself in the graveyard. Warm cache while that delayed trigger is on
     the stack: resolving it changes ONLY obj.counters on the graveyard card (same graveyard list!). *)
  let gy_ctr_probe_name = "Graveyard Counter Probe" in
  let fuel_name = "Delayed Fuel Creature" in
  let fuel_kind = Counter_kind.Generic "fuel" in
  let fuel_oracle : Card.Oracle_card.t =
    { name = fuel_name
    ; mana_cost = Card.Mana_cost.zero
    ; types = [ Creature ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text =
        "Sacrifice Delayed Fuel Creature: Do nothing. When Delayed Fuel Creature dies, at \
         the beginning of the next end step, put a fuel counter on this card in your \
         graveyard."
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = []
    ; effect_spec = External
    }
  in
  let fuel_def : Cr_card_dsl.Card_def.t =
    { (Cr_card_dsl.Card_def.default ~name:fuel_name ~coverage:Full) with
      activated =
        [ { label = "Sacrifice Delayed Fuel Creature"
          ; resolution_text = None
          ; cost = { Cr_card_dsl.Activation_cost.empty with sacrifice_self = true }
          ; timing = Instant_speed
          ; once_per_turn = false
          ; from_zone = Battlefield
          ; body = Core Nop
          }
        ]
    ; triggers =
        [ { event = Dies Self
          ; label = "Schedule graveyard fuel counter"
          ; body =
              Core
                (Schedule_delayed_trigger
                   { event = Step End_step
                   ; whose = Any
                   ; controller = Controller
                   ; source_zone = Some Graveyard
                   ; label = "Add fuel counter in graveyard"
                   ; body = Counters (On_source (Graveyard, fuel_kind), Const 1)
                   })
          ; once_per_turn = false
          ; requires_untapped = false
          ; condition = Always
          ; optional_payment = None
          }
        ]
    }
  in
  let gy_ctr_defs =
    Map.set
      (make_probe_defs gy_ctr_probe_name (Count_graveyard (Has_counter fuel_kind)))
      ~key:(Cr_card_dsl.normalize_name fuel_name)
      ~data:fuel_def
  in
  let t1b = engine ~extra_defs:gy_ctr_defs () in
  let probe1b =
    I.put_on_battlefield t1b ~owner:Seat_0 (make_probe_oracle gy_ctr_probe_name)
  in
  let fuel = I.put_on_battlefield t1b ~owner:Seat_0 fuel_oracle in
  let fuel_idx =
    Cr_rules_test.find_choice_idx (priority t1b Seat_0) ~f:(function
      | Action.Legal_choice.Cast_spell { card_id; _ } ->
        Ids.Card_instance_id.equal card_id fuel.id
      | _ -> false)
    |> Option.value_exn
  in
  act t1b Seat_0 (Choose_legal_index { index = fuel_idx; mana_constraint = None });
  settle t1b;
  I.set_phase t1b ~active:Seat_0 Postcombat_main;
  ignore
    (until t1b (fun () ->
       Phase.equal End_step (I.phase t1b) && not (List.is_empty (I.stack_entries t1b)))
     : Seat.t * Action.Prompt_kind.t);
  [%test_eq: Phase.t] End_step (I.phase t1b);
  assert (not (List.is_empty (I.stack_entries t1b)));
  (* Warm eval_cache while delayed trigger is on the stack: resolving mutates only fuel.counters *)
  [%test_eq: int] 0 (Cr_object.counter_count fuel fuel_kind);
  [%test_eq: int] 1 (E.effective_power (eval t1b probe1b));
  settle t1b;
  [%test_eq: int] 1 (Cr_object.counter_count fuel fuel_kind);
  [%test_eq: int] 2 (E.effective_power (eval t1b probe1b));

  (* 3. Isolated Commander_casts invalidation:
     Warm eval_cache at 0 commander casts (power 1), then mutate ONLY p.commander_casts
     with zero spell cast or battlefield change -> power must become 2. *)
  let cmd_probe_name = "Commander Cache Probe" in
  let t2 = engine ~extra_defs:(make_probe_defs cmd_probe_name Commander_casts) () in
  let probe2 = I.put_on_battlefield t2 ~owner:Seat_0 (make_probe_oracle cmd_probe_name) in
  [%test_eq: int] 1 (E.effective_power (eval t2 probe2));
  let cmdr = List.hd_exn (I.commanders t2 Seat_0) in
  I.set_commander_casts t2 Seat_0 cmdr.id 1;
  [%test_eq: int] 1 (I.commander_casts t2 Seat_0);
  [%test_eq: int] 2 (E.effective_power (eval t2 probe2));

  (* 4. Isolated Creatures_died_this_turn invalidation across cleanup into an extra turn:
     Kill a 0/0 creature via SBA (no spells cast, no damage dealt, no life/hand change),
     warm eval_cache at End_step (power=2), then cross cleanup into Seat_0's extra turn
     Upkeep where every other tracked cache field is identical and only creatures_died drops 1->0. *)
  let died_probe_name = "Died Cache Probe" in
  let t3 =
    engine ~extra_defs:(make_probe_defs died_probe_name Creatures_died_this_turn) ()
  in
  let probe3 = I.put_on_battlefield t3 ~owner:Seat_0 (make_probe_oracle died_probe_name) in
  let zero_toughness =
    I.put_on_battlefield t3 ~owner:Seat_0 (make_probe_oracle ~power:0 ~toughness:0 "Zero Toughness")
  in
  let _ = zero_toughness in
  I.run_sbas_and_flush_triggers t3;
  I.grant_extra_turn t3 Seat_0;
  I.set_phase t3 ~active:Seat_0 End_step;
  (* Warm cache at End_step with creatures_died = 1 and casts = 0 *)
  [%test_eq: int] 2 (E.effective_power (eval t3 probe3));
  ignore (until t3 (fun () -> Phase.equal Upkeep (I.phase t3)) : Seat.t * Action.Prompt_kind.t);
  [%test_eq: Phase.t] Upkeep (I.phase t3);
  [%test_eq: Seat.t] Seat_0 (I.active_seat t3);
  [%test_eq: int] 1 (E.effective_power (eval t3 probe3))
;;

let%test_unit "Cr_card_dsl.lookup_by_name prefers normalized extra_defs key over raw key" =
  let raw_def = Cr_card_dsl.Card_def.default ~name:"Example" ~coverage:(Partial "raw") in
  let norm_def = Cr_card_dsl.Card_def.default ~name:"example" ~coverage:Full in
  let extra_defs =
    String.Map.of_alist_exn [ "Example", raw_def; "example", norm_def ]
  in
  let found = Cr_card_dsl.lookup_by_name ~extra_defs "Example" |> Option.value_exn in
  [%test_eq: Cr_card_dsl.Coverage_tier.t] Full found.coverage
;;

let%test_unit "perform_untap_step preserves independent filter worlds across tapped mutations" =
  let untap_filter =
    Object_filter.And
      [ Self; Mana_value (Gt, Count_graveyard (Power (Eq, Const 2))) ]
  in
  let make_untapper_def name =
    let base = Cr_card_dsl.Card_def.default ~name ~coverage:Full in
    { base with statics = [ Untap_on_others_steps untap_filter ] }
  in
  let cda_name = "Tapped Count CDA" in
  let cda_def =
    let base = Cr_card_dsl.Card_def.default ~name:cda_name ~coverage:Full in
    { base with
      statics =
        [ Continuous_grant
            { cond = Always
            ; filter = Self
            ; mods = [ Set_cda_pt (Count_objects Tapped, Const 1) ]
            }
        ]
    }
  in
  let mv2_name = "Untapper MV Two" in
  let mv1_name = "Untapper MV One" in
  let extra_defs =
    String.Map.of_alist_exn
      [ Cr_card_dsl.normalize_name mv2_name, make_untapper_def mv2_name
      ; Cr_card_dsl.normalize_name mv1_name, make_untapper_def mv1_name
      ; Cr_card_dsl.normalize_name cda_name, cda_def
      ]
  in
  let make_creature ~generic name : Card.Oracle_card.t =
    { name
    ; mana_cost = Card.Mana_cost.make ~generic []
    ; types = [ Creature ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text = ""
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
  in
  let t = engine ~extra_defs () in
  Cr_engine.set_check_invariants t true;
  (* Put onto battlefield in reverse order so t.battlefield iteration order is:
     active Seat_0's tapped land -> Seat_1's MV-2 untapper -> Seat_1's MV-1 untapper. *)
  let mv1 =
    I.put_on_battlefield t ~owner:Seat_1 ~tapped:true (make_creature ~generic:1 mv1_name)
  in
  let mv2 =
    I.put_on_battlefield t ~owner:Seat_1 ~tapped:true (make_creature ~generic:2 mv2_name)
  in
  let land0 =
    I.put_on_battlefield t ~owner:Seat_0 ~tapped:true (from_catalog "Forest")
  in
  let _cda = I.put_in_graveyard t ~owner:Seat_1 (make_creature ~generic:1 cda_name) in
  I.set_phase t ~active:Seat_3 End_step;
  ignore
    (until t (fun () -> Seat.equal Seat_0 (I.active_seat t) && Phase.equal Upkeep (I.phase t))
     : Seat.t * Action.Prompt_kind.t);
  [%test_eq: bool] false land0.tapped;
  [%test_eq: bool] false mv2.tapped;
  [%test_eq: bool] false mv1.tapped
;;

let%test_unit "revealed_library_top with retained eval matches across cache hit and cache miss \
               after phasing"
  =
  let reveal_name = "Public Top Oracle" in
  let reveal_def =
    let base = Cr_card_dsl.Card_def.default ~name:reveal_name ~coverage:Full in
    { base with statics = [ Look_at_library_top { public = true } ] }
  in
  let extra_defs = String.Map.singleton (Cr_card_dsl.normalize_name reveal_name) reveal_def in
  let reveal_oracle : Card.Oracle_card.t =
    { name = reveal_name
    ; mana_cost = Card.Mana_cost.make ~generic:2 []
    ; types = [ Enchantment ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text = ""
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
  in
  let t = engine ~extra_defs () in
  Cr_engine.set_check_invariants t true;
  let reveal_src = I.put_on_battlefield t ~owner:Seat_0 reveal_oracle in
  let top_card = I.put_on_top_of_library t ~owner:Seat_0 (from_catalog "Forest") in
  let eval_snapshot = I.evaluated_battlefield t in
  (* Phase out the reveal source while [eval_snapshot] is still the active cache entry. *)
  reveal_src.phased_out <- true;
  let cached = I.revealed_library_top ~eval:eval_snapshot t Seat_0 in
  (* Replace [t.eval_cache] with a fresh post-phasing evaluation so [eval_snapshot] misses. *)
  let _fresh_eval = I.evaluated_battlefield t in
  let uncached = I.revealed_library_top ~eval:eval_snapshot t Seat_0 in
  let live = I.revealed_library_top t Seat_0 in
  [%test_eq: Ids.Card_instance_id.t option]
    (Some top_card.id)
    (Option.map cached ~f:(fun o -> o.id));
  [%test_eq: Ids.Card_instance_id.t option]
    (Some top_card.id)
    (Option.map uncached ~f:(fun o -> o.id));
  [%test_eq: Ids.Card_instance_id.t option] None (Option.map live ~f:(fun o -> o.id))
;;

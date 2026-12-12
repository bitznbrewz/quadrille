open! Core
open Quadrille_protocol
open Quadrille_rules
open Quadrille_pod
open Cr_types

(* ========================================================================= *)
(*  Test Helpers                                                             *)
(* ========================================================================= *)

let load_playgroup_pod () =
  Deck.load_pod_json "../../data/playgroup_pod.json" |> Result.ok_or_failwith
;;

let find_pod_card pod name =
  List.find_map_exn pod ~f:(fun (_, (deck : Deck.t)) ->
    List.find (deck.commander :: deck.mainboard) ~f:(fun c -> String.equal c.name name))
;;

let mk_card
  ?(generic = 0)
  ?(colored = [])
  ?(types = [ Card.Card_type.Creature ])
  ?(is_legendary = false)
  ?power
  ?toughness
  ?(keywords = [])
  ?(effect_spec = Card.Effect_spec.Vanilla_creature)
  name
  : Card.Oracle_card.t
  =
  { name
  ; mana_cost = Card.Mana_cost.make ~generic colored
  ; types
  ; is_legendary
  ; color_identity = List.dedup_and_sort colored ~compare:Card.Color.compare
  ; oracle_text = name
  ; power
  ; toughness
  ; keywords
  ; effect_spec
  }
;;

let make_test_engine ?(seed = 42) ?(decks = Sample_decks.default_pod) () =
  Cr_engine.create
    ~game_id:(Ids.Game_id.of_int 1)
    ~seed
    ~enable_talk:false
    ~decks
    ()
  |> Result.ok_or_failwith
;;

let find_choice_idx choices ~f =
  List.findi choices ~f:(fun _ c -> f c) |> Option.map ~f:fst
;;

(* ========================================================================= *)
(*  1. Playgroup Pod Coverage Audit                                          *)
(* ========================================================================= *)

let%expect_test "playgroup_pod.json 400-card / 301-unique-card DSL coverage audit" =
  let pod = load_playgroup_pod () in
  let report = Cr_card_dsl.Coverage_report.compute pod in
  printf "%s\n" (Cr_card_dsl.Coverage_report.to_string report);
  printf "Fallback cards: %d\n" (List.length report.fallback_names);
  [%expect
    {|
    Total cards: 400 (Full: 400 [100.0%], Partial: 0 [0.0%], Fallback: 0) | Unique: 301 (Full: 301 [100.0%], Partial: 0 [0.0%], Fallback: 0)
    Fallback cards: 0
    |}]
;;

(* ========================================================================= *)
(*  2. CR 613 Continuous Effects Layers 1-7 & Dependency Ordering            *)
(* ========================================================================= *)

let%expect_test "CR 613 Layers 1-7: Magus of the Moon + Dress Down (Layer 4 before Layer 6) and Urborg + Blood Moon dependency" =
  let pod = load_playgroup_pod () in
  let eng = make_test_engine () in
  let steam_vents = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Steam Vents") in
  let magus =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_1
      (mk_card ~generic:2 ~colored:[ R ] ~power:2 ~toughness:2 "Magus of the Moon")
  in
  let _dress_down =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_2
      (mk_card ~generic:1 ~colored:[ U ] ~types:[ Enchantment ] "Dress Down")
  in
  let sv_eval = Cr_engine.Inspect.evaluated_object eng steam_vents.id |> Option.value_exn in
  let magus_eval = Cr_engine.Inspect.evaluated_object eng magus.id |> Option.value_exn in
  printf
    "Magus abilities_removed=%b | Steam Vents is Mountain=%b Island=%b\n"
    magus_eval.abilities_removed
    (Evaluated_characteristics.has_basic_land_type sv_eval Mountain)
    (Evaluated_characteristics.has_basic_land_type sv_eval Island);
  (* CR 613.8 Dependency: Urborg depends on Blood Moon regardless of timestamp! *)
  let eng2 = make_test_engine () in
  let _blood_moon =
    Cr_engine.Inspect.put_on_battlefield
      eng2
      ~owner:Seat_0
      (mk_card ~generic:2 ~colored:[ R ] ~types:[ Enchantment ] "Blood Moon")
  in
  (* Urborg enters AFTER Blood Moon (newer timestamp), yet Blood Moon STILL wins via CR 613.8 dependency! *)
  let urborg =
    Cr_engine.Inspect.put_on_battlefield
      eng2
      ~owner:Seat_1
      (mk_card ~types:[ Land ] ~is_legendary:true "Urborg, Tomb of Yawgmoth")
  in
  let plains = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_2 (find_pod_card pod "Plains") in
  let urborg_ev = Cr_engine.Inspect.evaluated_object eng2 urborg.id |> Option.value_exn in
  let plains_ev = Cr_engine.Inspect.evaluated_object eng2 plains.id |> Option.value_exn in
  printf
    "Urborg is Mountain=%b abilities_removed=%b | Plains is Swamp=%b\n"
    (Evaluated_characteristics.has_basic_land_type urborg_ev Mountain)
    urborg_ev.abilities_removed
    (Evaluated_characteristics.has_basic_land_type plains_ev Swamp);
  [%expect
    {|
    Magus abilities_removed=true | Steam Vents is Mountain=true Island=false
    Urborg is Mountain=true abilities_removed=true | Plains is Swamp=false
    |}]
;;

let%expect_test "CR 613 Layers 4-7: Darksteel Mutation, Imprisoned in the Moon, Master of Etherium, and Humility + counters" =
  let pod = load_playgroup_pod () in
  let eng = make_test_engine () in
  let liesa = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Liesa, Shroud of Dusk") in
  let mutation = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Darksteel Mutation") in
  Cr_engine.Inspect.attach_to eng ~attachment_id:mutation.id ~target_id:liesa.id;
  let liesa_ev = Cr_engine.Inspect.evaluated_object eng liesa.id |> Option.value_exn in
  printf
    "Mutated Liesa: %d/%d artifact=%b indestructible=%b flying=%b abilities_removed=%b colors=%d\n"
    (Evaluated_characteristics.effective_power liesa_ev)
    (Evaluated_characteristics.effective_toughness liesa_ev)
    (Evaluated_characteristics.is_artifact liesa_ev)
    (Evaluated_characteristics.has_keyword liesa_ev Indestructible)
    (Evaluated_characteristics.has_keyword liesa_ev Flying)
    liesa_ev.abilities_removed
    (List.length liesa_ev.colors);
  (* Imprisoned in the Moon turns a creature into a colorless land with {T}: Add {C} *)
  let ghyrson = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_2 (find_pod_card pod "Ghyrson Starn, Kelermorph") in
  let moon = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Imprisoned in the Moon") in
  Cr_engine.Inspect.attach_to eng ~attachment_id:moon.id ~target_id:ghyrson.id;
  let g_ev = Cr_engine.Inspect.evaluated_object eng ghyrson.id |> Option.value_exn in
  printf
    "Imprisoned Ghyrson: is_land=%b is_creature=%b tap_C=%b abilities_removed=%b\n"
    (Evaluated_characteristics.is_land g_ev)
    (Evaluated_characteristics.is_creature g_ev)
    g_ev.extra_mana_ability_colorless
    g_ev.abilities_removed;
  (* Master of Etherium CDA (7a) + Lord (7c) + +1/+1 counter + Humility (6 + 7b) *)
  let eng2 = make_test_engine () in
  let master = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_3 (find_pod_card pod "Master of Etherium") in
  let strix = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_3 (find_pod_card pod "Baleful Strix") in
  let _ring = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_3 (find_pod_card pod "Sol Ring") in
  let m_ev = Cr_engine.Inspect.evaluated_object eng2 master.id |> Option.value_exn in
  let s_ev = Cr_engine.Inspect.evaluated_object eng2 strix.id |> Option.value_exn in
  printf
    "Master of Etherium (3 artifacts): %d/%d | Strix with lord: %d/%d\n"
    (Evaluated_characteristics.effective_power m_ev)
    (Evaluated_characteristics.effective_toughness m_ev)
    (Evaluated_characteristics.effective_power s_ev)
    (Evaluated_characteristics.effective_toughness s_ev);
  Cr_object.add_counters strix Plus_one 1;
  let _humility =
    Cr_engine.Inspect.put_on_battlefield
      eng2
      ~owner:Seat_0
      (mk_card ~generic:2 ~colored:[ W; W ] ~types:[ Enchantment ] "Humility")
  in
  let s_hum = Cr_engine.Inspect.evaluated_object eng2 strix.id |> Option.value_exn in
  printf
    "Strix with Humility + one +1/+1 counter: %d/%d flying=%b\n"
    (Evaluated_characteristics.effective_power s_hum)
    (Evaluated_characteristics.effective_toughness s_hum)
    (Evaluated_characteristics.has_keyword s_hum Flying);
  [%expect
    {|
    Mutated Liesa: 0/1 artifact=true indestructible=true flying=false abilities_removed=true colors=2
    Imprisoned Ghyrson: is_land=true is_creature=false tap_C=true abilities_removed=true
    Master of Etherium (3 artifacts): 3/3 | Strix with lord: 2/2
    Strix with Humility + one +1/+1 counter: 2/2 flying=false
    |}]
;;

(* ========================================================================= *)
(*  3. Death's Shadow Dynamic P/T (Layer 7c) & SBA                           *)
(* ========================================================================= *)

let%expect_test "Death's Shadow dynamic -X/-X in Layer 7c and SBA death when life >= 13" =
  let pod = load_playgroup_pod () in
  let eng = make_test_engine () in
  Cr_engine.Inspect.set_life eng Seat_3 8;
  let shadow = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_3 (find_pod_card pod "Death's Shadow") in
  Cr_engine.Inspect.run_sbas_and_flush_triggers eng;
  let ev8 = Cr_engine.Inspect.evaluated_object eng shadow.id |> Option.value_exn in
  printf
    "At 8 life -> Death's Shadow is %d/%d (zone=%s)\n"
    (Evaluated_characteristics.effective_power ev8)
    (Evaluated_characteristics.effective_toughness ev8)
    (Zone.to_string shadow.zone);
  Cr_engine.Inspect.set_life eng Seat_3 13;
  Cr_engine.Inspect.run_sbas_and_flush_triggers eng;
  printf "At 13 life after SBA -> Death's Shadow zone=%s\n" (Zone.to_string shadow.zone);
  (* Under Humility at 40 life, Death's Shadow loses its -X/-X ability and stays 1/1! *)
  let eng2 = make_test_engine () in
  let _hum =
    Cr_engine.Inspect.put_on_battlefield
      eng2
      ~owner:Seat_0
      (mk_card ~generic:2 ~colored:[ W; W ] ~types:[ Enchantment ] "Humility")
  in
  let shadow2 = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_3 (find_pod_card pod "Death's Shadow") in
  Cr_engine.Inspect.run_sbas_and_flush_triggers eng2;
  let ev_hum = Cr_engine.Inspect.evaluated_object eng2 shadow2.id |> Option.value_exn in
  printf
    "At 40 life under Humility -> Death's Shadow is %d/%d (zone=%s)\n"
    (Evaluated_characteristics.effective_power ev_hum)
    (Evaluated_characteristics.effective_toughness ev_hum)
    (Zone.to_string shadow2.zone);
  [%expect
    {|
    At 8 life -> Death's Shadow is 5/5 (zone=battlefield)
    At 13 life after SBA -> Death's Shadow zone=graveyard
    At 40 life under Humility -> Death's Shadow is 1/1 (zone=battlefield)
    |}]
;;

(* ========================================================================= *)
(*  4. CR 614-616 Replacement Effects                                        *)
(* ========================================================================= *)

let%expect_test "CR 614-616 Replacement effects: Wind Crystal, ordering, Authority, Stun counter, Teferi's Protection" =
  (* 4a. Direct CR 616.1 ordering test: +2 life vs x2 life *)
  let rules : Cr_replacement.Rule.t list =
    [ { id = 1; label = "Bonus +2"; kind = Bonus_life_gain { seat = Seat_1; bonus = 2 } }
    ; { id = 2; label = "Wind Crystal x2"; kind = Double_life_gain { seat = Seat_1 } }
    ]
  in
  let ev = Cr_replacement.Event_kind.Gain_life { seat = Seat_1; amount = 5 } in
  let additive_first =
    Cr_replacement.apply
      ~choose_next:(fun ~affected:_ rs -> List.hd_exn rs)
      ~rules
      ev
  in
  let double_first =
    Cr_replacement.apply
      ~choose_next:(fun ~affected:_ rs -> List.last_exn rs)
      ~rules
      ev
  in
  let life_of_out = function
    | Cr_replacement.Outcome.Proceed { event = Gain_life { amount; _ }; _ } -> amount
    | _ -> -1
  in
  printf
    "CR 616.1 order: (+2 then x2)=%d vs (x2 then +2)=%d\n"
    (life_of_out additive_first)
    (life_of_out double_first);
  (* 4b. Stun counter replaces untap step *)
  let pod = load_playgroup_pod () in
  let eng = make_test_engine () in
  let c =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_0
      ~tapped:true
      (find_pod_card pod "Baleful Strix")
  in
  Cr_object.add_counters c Stun 1;
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Untap;
  ignore (Cr_engine.advance eng : Engine_intf.Step_result.t);
  printf
    "After 1st untap with stun counter: tapped=%b stun=%d\n"
    c.tapped
    (Cr_object.counter_count c Stun);
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Untap;
  ignore (Cr_engine.advance eng : Engine_intf.Step_result.t);
  printf
    "After 2nd untap without stun counter: tapped=%b stun=%d\n"
    c.tapped
    (Cr_object.counter_count c Stun);
  (* 4c. Teferi's Protection phases out permanents and prevents life change *)
  let eng2 = make_test_engine () in
  let zedruu = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_0 (find_pod_card pod "Zedruu the Greathearted") in
  let tp = Cr_engine.Inspect.put_in_hand eng2 ~owner:Seat_0 (find_pod_card pod "Teferi's Protection") in
  Cr_engine.Inspect.add_mana eng2 Seat_0 (Color W) 3;
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng2 with
   | Needs_decision { prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id tp.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng2 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith;
     Cr_engine.Inspect.resolve_all_stack eng2
   | _ -> assert false);
  printf
    "After Teferi's Protection: zedruu.phased_out=%b visible_on_bf=%b\n"
    zedruu.phased_out
    (Option.is_some (Cr_engine.Inspect.evaluated_object eng2 zedruu.id));
  (* Now try damaging Seat_0 with Flame Jab -> life must NOT change! *)
  let jab = Cr_engine.Inspect.put_in_hand eng2 ~owner:Seat_2 (find_pod_card pod "End the Festivities") in
  Cr_engine.Inspect.add_mana eng2 Seat_2 (Color R) 1;
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_2 Precombat_main;
  (match Cr_engine.advance eng2 with
   | Needs_decision { prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id jab.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng2 Seat_2 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith;
     Cr_engine.Inspect.resolve_all_stack eng2
   | _ -> assert false);
  printf
    "After End the Festivities: Seat_0 life=%d (protected!) Seat_1 life=%d\n"
    (Cr_engine.Inspect.life eng2 Seat_0)
    (Cr_engine.Inspect.life eng2 Seat_1);
  (* On Seat_0's next untap, Zedruu phases back in! *)
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_0 Untap;
  ignore (Cr_engine.advance eng2 : Engine_intf.Step_result.t);
  printf "Next Seat_0 untap: zedruu.phased_out=%b\n" zedruu.phased_out;
  [%expect
    {|
    CR 616.1 order: (+2 then x2)=14 vs (x2 then +2)=12
    After 1st untap with stun counter: tapped=true stun=0
    After 2nd untap without stun counter: tapped=false stun=0
    After Teferi's Protection: zedruu.phased_out=true visible_on_bf=false
    After End the Festivities: Seat_0 life=40 (protected!) Seat_1 life=39
    Next Seat_0 untap: zedruu.phased_out=false
    |}]
;;

(* ========================================================================= *)
(*  5. APNAP Trigger Ordering (CR 603.3b)                                    *)
(* ========================================================================= *)

let%expect_test "CR 603.3b APNAP trigger ordering: active player on bottom, last non-active resolves first" =
  let pod = load_playgroup_pod () in
  let eng = make_test_engine () in
  let _w0 = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Soul Warden") in
  let _a1 = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Authority of the Consuls") in
  let _s3 = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_3 (find_pod_card pod "Soul Warden") in
  let bear = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Baleful Strix") in
  (* Give Seat_0 an instant (Opt) + {U} so priority pauses right after Baleful Strix resolves! *)
  let _opt = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Opt") in
  Cr_engine.Inspect.add_mana eng Seat_0 (Color U) 2;
  Cr_engine.Inspect.add_mana eng Seat_0 (Color B) 1;
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng with
   | Needs_decision { prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id bear.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  (* Resolve Baleful Strix spell -> puts simultaneous triggers from Seat_0, Seat_1, Seat_3 on stack! *)
  let view_before = Cr_engine.project_for_seat eng Seat_0 in
  printf "Stack before creature resolves: %d item\n" (List.length view_before.stack);
  (* Pass priority on Baleful Strix so it resolves; Seat_0 still holds Opt + {U} so priority pauses on the triggers! *)
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_0; prompt = Priority _; _ } ->
     Cr_engine.apply_action eng Seat_0 (Pass { standing_yield = None }) |> Result.ok_or_failwith
   | _ -> assert false);
  ignore (Cr_engine.advance eng : Engine_intf.Step_result.t);
  let stack_after_etb = (Cr_engine.project_for_seat eng Seat_0).stack in
  List.iter stack_after_etb ~f:(fun s ->
    printf "Stack (top->bottom): %s [%s]\n" s.card_name (Seat.to_string s.controller));
  [%expect
    {|
    Stack before creature resolves: 1 item
    Stack (top->bottom): Soul Warden gain 1 [Seat_3]
    Stack (top->bottom): Authority of the Consuls gain 1 [Seat_1]
    Stack (top->bottom): Soul Warden gain 1 [Seat_0]
    Stack (top->bottom): Baleful Strix ETB [Seat_0]
    |}]
;;

(* ========================================================================= *)
(*  6. Exact Bipartite Mana Solver                                           *)
(* ========================================================================= *)

let%expect_test "Exact bipartite mana solver handles dual traps, leave_open, Signets, Treasures, K'rrik, and Delve" =
  let id n = Ids.Card_instance_id.of_int n in
  (* Classic greedy failure case: cost {W}{U}, sources = (W/U) + (W/B).
     A naive greedy solver spends (W/U) on {W} and then fails to pay {U}! *)
  let sources =
    [ Cr_mana.Mana_source.simple_land (id 1) ~name:"Hallowed Fountain" [ W; U ]
    ; Cr_mana.Mana_source.simple_land (id 2) ~name:"Godless Shrine" [ W; B ]
    ]
  in
  let cost = Cr_mana_cost.make [ W; U ] in
  let plan = Cr_mana.solve_payment ~pool:(Mana_pool.empty ()) ~sources ~cost () in
  printf "Greedy-trap {W}{U} solved=%b\n" (Option.is_some plan);
  (* leave_open reservation: pay {1}{W} while leaving {U} open with (W/U), (W/B), (U/R) *)
  let sources2 =
    [ Cr_mana.Mana_source.simple_land (id 1) ~name:"Hallowed Fountain" [ W; U ]
    ; Cr_mana.Mana_source.simple_land (id 2) ~name:"Godless Shrine" [ W; B ]
    ; Cr_mana.Mana_source.simple_land (id 3) ~name:"Steam Vents" [ U; R ]
    ]
  in
  let plan_res =
    Cr_mana.solve_payment
      ~pool:(Mana_pool.empty ())
      ~sources:sources2
      ~cost:(Cr_mana_cost.make ~generic:1 [ W ])
      ~leave_open:[ U ]
      ()
  in
  printf "Reserve {U} while paying {1}{W} solved=%b\n" (Option.is_some plan_res);
  (* Treasure penalty: prefer tapping basic land over sacrificing Treasure *)
  let sources3 =
    [ Cr_mana.Mana_source.treasure_source (id 10)
    ; Cr_mana.Mana_source.simple_land (id 11) ~name:"Island" [ U ]
    ]
  in
  let plan_t =
    Cr_mana.solve_payment
      ~pool:(Mana_pool.empty ())
      ~sources:sources3
      ~cost:(Cr_mana_cost.make [ U ])
      ()
    |> Option.value_exn
  in
  let sacrificed_treasure =
    List.exists plan_t.activations ~f:(fun a -> a.sacrifice_self)
  in
  printf "Sacrificed Treasure when Island available: %b\n" sacrificed_treasure;
  (* K'rrik Phyrexian black substitution: pay {B}{B}{B} with only 1 Swamp + 4 life! *)
  let plan_krrik =
    Cr_mana.solve_payment
      ~pool:(Mana_pool.empty ())
      ~sources:[ Cr_mana.Mana_source.simple_land (id 20) ~name:"Swamp" [ B ] ]
      ~cost:(Cr_mana_cost.make [ B; B; B ])
      ~life_available:40
      ~krrik_active:true
      ()
    |> Option.value_exn
  in
  printf "K'rrik paid {B}{B}{B} with 1 Swamp: life_paid=%d\n" plan_krrik.life_paid;
  (* Delve: pay {7}{U} (Treasure Cruise) with 1 Island + 7 graveyard cards! *)
  let gy = List.init 7 ~f:(fun i -> id (100 + i)) in
  let plan_delve =
    Cr_mana.solve_payment
      ~pool:(Mana_pool.empty ())
      ~sources:[ Cr_mana.Mana_source.simple_land (id 30) ~name:"Island" [ U ] ]
      ~cost:(Cr_mana_cost.make ~generic:7 [ U ])
      ~delve_cards:gy
      ()
    |> Option.value_exn
  in
  printf "Delve Treasure Cruise: exiled=%d tapped=%d\n"
    (List.length plan_delve.delve_exile)
    (List.length plan_delve.activations);
  (* Regression: Signets and Filter lands cannot bootstrap themselves; 14 duals solve without step cap *)
  let solve cost srcs =
    Option.is_some (Cr_mana.solve_payment ~pool:(Mana_pool.empty ()) ~sources:srcs ~cost ())
  in
  let orzhov_signet = Cr_mana.Mana_source.signet_source (id 40) ~name:"Orzhov Signet" W B in
  let dimir_signet = Cr_mana.Mana_source.signet_source (id 41) ~name:"Dimir Signet" U B in
  let mystic_gate = Cr_mana.Mana_source.filter_land_source (id 42) ~name:"Mystic Gate" W U in
  let mountain = Cr_mana.Mana_source.simple_land (id 43) ~name:"Mountain" [ R ] in
  let plains = Cr_mana.Mana_source.simple_land (id 44) ~name:"Plains" [ W ] in
  let duals_14 =
    List.init 14 ~f:(fun i ->
      Cr_mana.Mana_source.simple_land
        (id (200 + i))
        ~name:"Dual"
        (if i % 2 = 0 then [ W; U ] else [ U; B ]))
  in
  printf "Lone Signet pays {W}: %b\n" (solve (Cr_mana_cost.make [ W ]) [ orzhov_signet ]);
  printf "Lone Signet pays {1}: %b\n" (solve (Cr_mana_cost.make ~generic:1 []) [ orzhov_signet ]);
  printf "Two Signets pay {2}: %b\n" (solve (Cr_mana_cost.make ~generic:2 []) [ orzhov_signet; dimir_signet ]);
  printf "Signet + Mountain pays {W}{B}: %b\n" (solve (Cr_mana_cost.make [ W; B ]) [ orzhov_signet; mountain ]);
  printf "Lone Mystic Gate pays {W}: %b\n" (solve (Cr_mana_cost.make [ W ]) [ mystic_gate ]);
  printf "Lone Mystic Gate pays {1}: %b\n" (solve (Cr_mana_cost.make ~generic:1 []) [ mystic_gate ]);
  printf "Mystic Gate + Mountain pays {W}{W}: %b\n" (solve (Cr_mana_cost.make [ W; W ]) [ mystic_gate; mountain ]);
  printf "Mystic Gate + Plains pays {U}{U}: %b\n" (solve (Cr_mana_cost.make [ U; U ]) [ mystic_gate; plains ]);
  printf
    "14 duals (7 W/U + 7 U/B) pay 7W+7B: %b | pay 8W+6B: %b\n"
    (solve (Cr_mana_cost.make [ W; W; W; W; W; W; W; B; B; B; B; B; B; B ]) duals_14)
    (solve (Cr_mana_cost.make [ W; W; W; W; W; W; W; W; B; B; B; B; B; B ]) duals_14);
  [%expect
    {|
    Greedy-trap {W}{U} solved=true
    Reserve {U} while paying {1}{W} solved=true
    Sacrificed Treasure when Island available: false
    K'rrik paid {B}{B}{B} with 1 Swamp: life_paid=4
    Delve Treasure Cruise: exiled=7 tapped=1
    Lone Signet pays {W}: false
    Lone Signet pays {1}: false
    Two Signets pay {2}: false
    Signet + Mountain pays {W}{B}: true
    Lone Mystic Gate pays {W}: false
    Lone Mystic Gate pays {1}: true
    Mystic Gate + Mountain pays {W}{W}: false
    Mystic Gate + Plains pays {U}{U}: true
    14 duals (7 W/U + 7 U/B) pay 7W+7B: true | pay 8W+6B: false
    |}]
;;

(* ========================================================================= *)
(*  7. Noncreature-Only Counterspells, Swan Song, Fierce Guardianship, Ward  *)
(* ========================================================================= *)

let%expect_test "Noncreature-only counterspells reject creature spells and counter noncreature spells" =
  let pod = load_playgroup_pod () in
  let eng = make_test_engine () in
  let creature = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Baleful Strix") in
  let sorcery = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Night's Whisper") in
  let _negate = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_2 (find_pod_card pod "Negate") in
  let _swan = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_2 (find_pod_card pod "Swan Song") in
  Cr_engine.Inspect.add_mana eng Seat_0 (Color U) 1;
  Cr_engine.Inspect.add_mana eng Seat_0 (Color B) 3;
  Cr_engine.Inspect.add_mana eng Seat_2 (Color U) 4;
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  (* Cast creature Baleful Strix -> Seat_2 CANNOT cast Negate or Swan Song, so Strix resolves on advance! *)
  (match Cr_engine.advance eng with
   | Needs_decision { prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id creature.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  (* Advance auto-passes everyone (confirming Seat_2's Negate & Swan Song cannot target a creature spell!),
     resolves Strix + Strix ETB, and returns priority to Seat_0 in Precombat_main! *)
  let main_choices =
    match Cr_engine.advance eng with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } -> choices
    | _ -> assert false
  in
  printf
    "After creature cast + auto-pass, Strix on battlefield=%b\n"
    (Zone.equal creature.zone Battlefield);
  (* Now Seat_0 casts Night's Whisper (Sorcery) -> Seat_2 CAN counter with Swan Song and gives 2/2 Bird! *)
  let whisper_idx =
    find_choice_idx main_choices ~f:(function
      | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id sorcery.id
      | _ -> false)
    |> Option.value_exn
  in
  Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = whisper_idx; mana_constraint = None })
  |> Result.ok_or_failwith;
  (* Seat_0 passes -> Seat_2 gets priority with Negate and Swan Song! *)
  let rec wait_for_seat2 () =
    match Cr_engine.advance eng with
    | Needs_decision { seat = Seat_2; prompt = Priority choices; _ } -> choices
    | Needs_decision { seat; prompt = Priority _; _ } ->
      Cr_engine.apply_action eng seat (Pass { standing_yield = None }) |> Result.ok_or_failwith;
      wait_for_seat2 ()
    | _ -> assert false
  in
  let s2_choices = wait_for_seat2 () in
  let has_negate =
    List.exists s2_choices ~f:(function
      | Cast_spell { card_name; _ } -> String.equal card_name "Negate"
      | _ -> false)
  in
  let swan_idx =
    find_choice_idx s2_choices ~f:(function
      | Cast_spell { card_name; _ } -> String.equal card_name "Swan Song"
      | _ -> false)
    |> Option.value_exn
  in
  printf "Seat_2 can counter sorcery with Negate=%b Swan_Song=true\n" has_negate;
  Cr_engine.apply_action eng Seat_2 (Choose_legal_index { index = swan_idx; mana_constraint = None })
  |> Result.ok_or_failwith;
  Cr_engine.Inspect.resolve_all_stack eng;
  let bird_exists =
    List.exists (Cr_engine.Inspect.battlefield eng) ~f:(fun o ->
      o.is_token && String.equal o.oracle.name "Bird" && Seat.equal o.controller Seat_0)
  in
  printf
    "After Swan Song: Night's Whisper in GY=%b | Seat_0 got 2/2 Bird=%b\n"
    (Zone.equal sorcery.zone Graveyard)
    bird_exists;
  [%expect
    {|
    After creature cast + auto-pass, Strix on battlefield=true
    Seat_2 can counter sorcery with Negate=true Swan_Song=true
    After Swan Song: Night's Whisper in GY=true | Seat_0 got 2/2 Bird=true
    |}]
;;

(* ========================================================================= *)
(*  8. Exquisite Blood + Sanguine Bond True Win Detection & Interruptibility *)
(* ========================================================================= *)

let%expect_test "Exquisite Blood + Sanguine Bond: true stack loop wins when uninterrupted, stops when interrupted" =
  let pod = load_playgroup_pod () in
  (* Part A: Uninterrupted combo kills all 3 opponents and wins! *)
  let eng = make_test_engine () in
  let _eb = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Exquisite Blood") in
  let _sb = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Sanguine Bond") in
  let trigger_spell = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_1 (find_pod_card pod "Night's Whisper") in
  let _swamp = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Swamp") in
  (* Give Seat_1 a life-gain event via Soul Warden + creature *)
  let _sw = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Soul Warden") in
  let _c = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_1 (find_pod_card pod "Children of Korlis") in
  ignore trigger_spell;
  Cr_engine.Inspect.add_mana eng Seat_1 (Color W) 1;
  Cr_engine.Inspect.set_phase eng ~active:Seat_1 Precombat_main;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_name; _ } -> String.equal card_name "Children of Korlis"
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_1 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  Cr_engine.Inspect.resolve_all_stack eng;
  printf
    "Uninterrupted Exquisite+Sanguine outcome: %s\n"
    (Sexp.to_string ([%sexp_of: Event.Game_outcome.t option] (Cr_engine.Inspect.outcome eng)));
  (* Part B: Interrupted! Seat_0 exiles Exquisite Blood with Anguished Unmaking in response to Sanguine Bond trigger *)
  let eng2 = make_test_engine () in
  let eb2 = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_1 (find_pod_card pod "Exquisite Blood") in
  let _sb2 = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_1 (find_pod_card pod "Sanguine Bond") in
  let _sw2 = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_1 (find_pod_card pod "Soul Warden") in
  let korlis2 = Cr_engine.Inspect.put_in_hand eng2 ~owner:Seat_1 (find_pod_card pod "Children of Korlis") in
  let unmaking = Cr_engine.Inspect.put_in_hand eng2 ~owner:Seat_0 (find_pod_card pod "Anguished Unmaking") in
  Cr_engine.Inspect.add_mana eng2 Seat_1 (Color W) 1;
  Cr_engine.Inspect.add_mana eng2 Seat_0 (Color W) 2;
  Cr_engine.Inspect.add_mana eng2 Seat_0 (Color B) 2;
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_1 Precombat_main;
  (match Cr_engine.advance eng2 with
   | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id korlis2.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng2 Seat_1 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  (* Let Korlis resolve -> Soul Warden resolves -> Sanguine Bond trigger is on the stack!
     Seat_0 responds by exiling Exquisite Blood! *)
  let rec step_until_unmaking () =
    match Cr_engine.advance eng2 with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      let found =
        find_choice_idx choices ~f:(function
          | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
            Ids.Card_instance_id.equal card_id unmaking.id
            && Ids.Card_instance_id.equal tid eb2.id
          | _ -> false)
      in
      (match found with
       | Some idx ->
         Cr_engine.apply_action eng2 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
         |> Result.ok_or_failwith
       | None ->
         Cr_engine.apply_action eng2 Seat_0 (Pass { standing_yield = None }) |> Result.ok_or_failwith;
         step_until_unmaking ())
    | Needs_decision { seat; prompt = Priority _; _ } ->
      Cr_engine.apply_action eng2 seat (Pass { standing_yield = None }) |> Result.ok_or_failwith;
      step_until_unmaking ()
    | _ -> ()
  in
  step_until_unmaking ();
  Cr_engine.Inspect.resolve_all_stack eng2;
  printf
    "Interrupted Exquisite+Sanguine: EB zone=%s | outcome=%s\n"
    (Zone.to_string eb2.zone)
    (Sexp.to_string ([%sexp_of: Event.Game_outcome.t option] (Cr_engine.Inspect.outcome eng2)));
  [%expect
    {|
    Uninterrupted Exquisite+Sanguine outcome: ((Winner Seat_1))
    Interrupted Exquisite+Sanguine: EB zone=exile | outcome=()
    |}]
;;

(* ========================================================================= *)
(*  9. Propaganda / Ghostly Prison / Sphere of Safety Attack Taxes           *)
(* ========================================================================= *)

let%expect_test "Propaganda and Sphere of Safety enforce attack taxes during Declare_attackers" =
  let pod = load_playgroup_pod () in
  let eng = make_test_engine () in
  let _prop = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Propaganda") in
  let atk = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Liesa, Shroud of Dusk") in
  let swamp = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Swamp") in
  Cr_engine.Inspect.set_phase eng ~active:Seat_1 Declare_attackers;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_1; prompt = Declare_attackers _; _ } ->
     (* Only 1 mana available -> attacking Seat_0 (tax {2}) MUST be rejected! *)
     let res1 =
       Cr_engine.apply_action
         eng
         Seat_1
         (Declare_attackers [ { attacker = atk.id; defender = Seat_0 } ])
     in
     printf "Attack with 1 mana into Propaganda rejected=%b\n" (Result.is_error res1);
     (* Add a second land -> now 2 mana available -> attack succeeds and both lands tap! *)
     let plains = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Plains") in
     let res2 =
       Cr_engine.apply_action
         eng
         Seat_1
         (Declare_attackers [ { attacker = atk.id; defender = Seat_0 } ])
     in
     printf
       "Attack with 2 mana into Propaganda accepted=%b | lands tapped=(%b,%b)\n"
       (Result.is_ok res2)
       swamp.tapped
       plains.tapped
   | _ -> assert false);
  (* Sphere of Safety scales with enchantments controlled *)
  let _sphere = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Sphere of Safety") in
  let _gp = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Ghostly Prison") in
  (* Seat_0 has Propaganda (2) + Ghostly Prison (2) + Sphere of Safety (3 enchantments = 3) = 7 per attacker! *)
  printf
    "Total tax against Seat_0 for 1 attacker (Propaganda+Ghostly+Sphere w/3 ench): %d\n"
    (Cr_engine.Inspect.attack_tax_against eng ~defender:Seat_0 ~num_attackers:1);
  [%expect
    {|
    Attack with 1 mana into Propaganda rejected=true
    Attack with 2 mana into Propaganda accepted=true | lands tapped=(true,true)
    Total tax against Seat_0 for 1 attacker (Propaganda+Ghostly+Sphere w/3 ench): 7
    |}]
;;

(* ========================================================================= *)
(*  10. Zedruu the Greathearted Control Transfer & Upkeep Trigger            *)
(* ========================================================================= *)

let%expect_test "Zedruu activates {U}{R}{W} to transfer control (Layer 2) and triggers upkeep draw/life" =
  let pod = load_playgroup_pod () in
  let eng = make_test_engine () in
  let _zedruu = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Zedruu the Greathearted") in
  let gift = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Sol Ring") in
  Cr_engine.Inspect.add_mana eng Seat_0 (Color U) 1;
  Cr_engine.Inspect.add_mana eng Seat_0 (Color R) 1;
  Cr_engine.Inspect.add_mana eng Seat_0 (Color W) 1;
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_name; target = Some (Permanent tid); _ } ->
           String.is_substring card_name ~substring:"Zedruu"
           && Ids.Card_instance_id.equal tid gift.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith;
     Cr_engine.Inspect.resolve_all_stack eng;
     (match Cr_engine.advance eng with
      | Needs_decision { seat = Seat_0; prompt = Choose_options _; _ } ->
        Cr_engine.apply_action eng Seat_0 (Choose_option_indices [ 0 ])
        |> Result.ok_or_failwith
      | _ -> assert false)
   | _ -> assert false);
  let gift_ev = Cr_engine.Inspect.evaluated_object eng gift.id |> Option.value_exn in
  printf
    "After Zedruu donation: owner=%s controller=%s\n"
    (Seat.to_string gift_ev.owner)
    (Seat.to_string gift_ev.controller);
  let hand_before = List.length (Cr_engine.Inspect.hand eng Seat_0) in
  let life_before = Cr_engine.Inspect.life eng Seat_0 in
  (* Enter Seat_0's Upkeep -> Zedruu triggers (X=1) + normal Draw step (+1) -> total hand +2, life +1 *)
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Untap;
  ignore (Cr_engine.advance eng : Engine_intf.Step_result.t);
  Cr_engine.Inspect.resolve_all_stack eng;
  printf
    "After Zedruu upkeep + draw step: hand +%d, life +%d\n"
    (List.length (Cr_engine.Inspect.hand eng Seat_0) - hand_before)
    (Cr_engine.Inspect.life eng Seat_0 - life_before);
  [%expect
    {|
    After Zedruu donation: owner=Seat_0 controller=Seat_1
    After Zedruu upkeep + draw step: hand +2, life +1
    |}]
;;

(* ========================================================================= *)
(*  11. Bolas's Citadel, The Reality Chip, Smothering Tithe, Approach        *)
(* ========================================================================= *)

let%expect_test "Bolas's Citadel casts from top paying life, Reality Chip reconfigures, Smothering Tithe prompts, Approach wins on 2nd cast" =
  let pod = load_playgroup_pod () in
  (* 11a. Bolas's Citadel *)
  let eng = make_test_engine () in
  let _cit = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Bolas's Citadel") in
  let top_spell = Cr_engine.Inspect.put_on_top_of_library eng ~owner:Seat_1 (find_pod_card pod "Sol Ring") in
  Cr_engine.Inspect.set_phase eng ~active:Seat_1 Precombat_main;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id top_spell.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_1 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith;
     Cr_engine.Inspect.resolve_all_stack eng
   | _ -> assert false);
  printf
    "Bolas's Citadel cast Sol Ring from top: on_bf=%b Seat_1 life=%d\n"
    (Zone.equal top_spell.zone Battlefield)
    (Cr_engine.Inspect.life eng Seat_1);
  (* 11b. The Reality Chip Reconfigure -> cast from top of library *)
  let eng2 = make_test_engine () in
  let chip = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_3 (find_pod_card pod "The Reality Chip") in
  let strix = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_3 (find_pod_card pod "Baleful Strix") in
  let top_ring = Cr_engine.Inspect.put_on_top_of_library eng2 ~owner:Seat_3 (find_pod_card pod "Sol Ring") in
  Cr_engine.Inspect.add_mana eng2 Seat_3 (Color U) 4;
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_3 Precombat_main;
  (match Cr_engine.advance eng2 with
   | Needs_decision { seat = Seat_3; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_name; target = Some (Permanent tid); _ } ->
           String.is_substring card_name ~substring:"Reconfigure"
           && Ids.Card_instance_id.equal tid strix.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng2 Seat_3 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith;
     Cr_engine.Inspect.resolve_all_stack eng2
   | _ -> assert false);
  (* Now attached: top_ring should be castable from top of library! *)
  let can_cast_top =
    match Cr_engine.advance eng2 with
    | Needs_decision { seat = Seat_3; prompt = Priority choices; _ } ->
      List.exists choices ~f:(function
        | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id top_ring.id
        | _ -> false)
    | _ -> false
  in
  printf
    "Reality Chip attached=%b -> can cast top of library=%b\n"
    (Option.is_some chip.attached_to)
    can_cast_top;
  (* 11c. Smothering Tithe: decline -> Treasure; pay {2} -> no Treasure *)
  let eng3 = make_test_engine () in
  let _tithe = Cr_engine.Inspect.put_on_battlefield eng3 ~owner:Seat_0 (find_pod_card pod "Smothering Tithe") in
  let _land1 = Cr_engine.Inspect.put_on_battlefield eng3 ~owner:Seat_1 (find_pod_card pod "Plains") in
  let _land2 = Cr_engine.Inspect.put_on_battlefield eng3 ~owner:Seat_1 (find_pod_card pod "Swamp") in
  Cr_engine.Inspect.set_phase eng3 ~active:Seat_1 Draw;
  (* Seat_1 draws -> Smothering Tithe triggers -> resolve -> Seat_1 chooses Pay {2} (index 1) *)
  let rec resolve_tithe_choice ~pay =
    match Cr_engine.advance eng3 with
    | Needs_decision { seat; prompt = Choose_options _; _ } ->
      let idx = if pay then 1 else 0 in
      Cr_engine.apply_action eng3 seat (Choose_option_indices [ idx ]) |> Result.ok_or_failwith
    | Needs_decision { seat; prompt = Priority _; _ } ->
      Cr_engine.apply_action eng3 seat (Pass { standing_yield = None }) |> Result.ok_or_failwith;
      resolve_tithe_choice ~pay
    | _ -> ()
  in
  resolve_tithe_choice ~pay:true;
  let treasures_after_pay =
    List.count (Cr_engine.Inspect.battlefield eng3) ~f:(fun o ->
      o.is_token && String.equal o.oracle.name "Treasure")
  in
  (* Now Seat_1 has tapped lands and draws again -> auto-decline -> Seat_0 gets Treasure! *)
  Cr_engine.Inspect.set_phase eng3 ~active:Seat_1 Draw;
  ignore (Cr_engine.advance eng3 : Engine_intf.Step_result.t);
  Cr_engine.Inspect.resolve_all_stack eng3;
  let treasures_after_decline =
    List.count (Cr_engine.Inspect.battlefield eng3) ~f:(fun o ->
      o.is_token && String.equal o.oracle.name "Treasure")
  in
  printf
    "Smothering Tithe Treasures: after pay=%d, after tapped decline=%d\n"
    treasures_after_pay
    treasures_after_decline;
  (* 11d. Approach of the Second Sun: 1st cast -> +7 life & 7th from top; 2nd cast -> Winner! *)
  let eng4 = make_test_engine () in
  let app = Cr_engine.Inspect.put_in_hand eng4 ~owner:Seat_0 (find_pod_card pod "Approach of the Second Sun") in
  Cr_engine.Inspect.add_mana eng4 Seat_0 (Color W) 7;
  Cr_engine.Inspect.set_phase eng4 ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng4 with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id app.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng4 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith;
     Cr_engine.Inspect.resolve_all_stack eng4
   | _ -> assert false);
  let pos_in_lib =
    List.findi (Cr_engine.Inspect.library eng4 Seat_0) ~f:(fun _ o ->
      Ids.Card_instance_id.equal o.id app.id)
    |> Option.map ~f:(fun (i, _) -> i + 1)
  in
  printf
    "Approach 1st cast: life=%d library_pos=%s outcome=%s\n"
    (Cr_engine.Inspect.life eng4 Seat_0)
    (Sexp.to_string ([%sexp_of: int option] pos_in_lib))
    (Sexp.to_string ([%sexp_of: Event.Game_outcome.t option] (Cr_engine.Inspect.outcome eng4)));
  let app2 = Cr_engine.Inspect.put_in_hand eng4 ~owner:Seat_0 (find_pod_card pod "Approach of the Second Sun") in
  Cr_engine.Inspect.add_mana eng4 Seat_0 (Color W) 7;
  Cr_engine.Inspect.set_phase eng4 ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng4 with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id app2.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng4 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith;
     Cr_engine.Inspect.resolve_all_stack eng4
   | _ -> assert false);
  printf
    "Approach 2nd cast: outcome=%s\n"
    (Sexp.to_string ([%sexp_of: Event.Game_outcome.t option] (Cr_engine.Inspect.outcome eng4)));
  [%expect
    {|
    Bolas's Citadel cast Sol Ring from top: on_bf=true Seat_1 life=39
    Reality Chip attached=true -> can cast top of library=true
    Smothering Tithe Treasures: after pay=0, after tapped decline=1
    Approach 1st cast: life=47 library_pos=(7) outcome=()
    Approach 2nd cast: outcome=((Winner Seat_0))
    |}]
;;

(* ========================================================================= *)
(*  12. Signature Commanders (Liesa, Ghyrson Starn, Golbez) & CR 903         *)
(* ========================================================================= *)

let%expect_test "Signature commanders: Liesa tax, Ghyrson Starn +2 pings, Golbez 4/8 artifacts, CR 903.9a dies before CZ" =
  let pod = load_playgroup_pod () in
  (* 12a. Ghyrson Starn + Firebrand Archer *)
  let eng = make_test_engine () in
  let _ghyrson = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_2 (find_pod_card pod "Ghyrson Starn, Kelermorph") in
  let _archer = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_2 (find_pod_card pod "Firebrand Archer") in
  let opt = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_2 (find_pod_card pod "Opt") in
  Cr_engine.Inspect.add_mana eng Seat_2 (Color U) 1;
  Cr_engine.Inspect.set_phase eng ~active:Seat_2 Precombat_main;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_2; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id opt.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_2 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith;
     Cr_engine.Inspect.resolve_all_stack eng
   | _ -> assert false);
  printf
    "Ghyrson + Firebrand Archer + Opt -> Seat_0 life=%d Seat_1 life=%d Seat_3 life=%d\n"
    (Cr_engine.Inspect.life eng Seat_0)
    (Cr_engine.Inspect.life eng Seat_1)
    (Cr_engine.Inspect.life eng Seat_3);
  (* 12b. Golbez 8-artifact end step returns creature from GY and drains equal to its power! *)
  let eng2 = make_test_engine () in
  let _golbez = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_3 (find_pod_card pod "Golbez, Crystal Collector") in
  Fn.apply_n_times ~n:8 (fun () ->
    ignore (Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_3 (find_pod_card pod "Sol Ring") : Cr_object.t)) ();
  let shadow_gy = Cr_engine.Inspect.put_in_graveyard eng2 ~owner:Seat_3 (find_pod_card pod "Death's Shadow") in
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_3 Postcombat_main;
  (* Advance into End_step -> Golbez triggers! *)
  let rec step_to_end () =
    match Cr_engine.advance eng2 with
    | Needs_decision { seat; prompt = Priority _; _ } ->
      Cr_engine.apply_action eng2 seat (Pass { standing_yield = None }) |> Result.ok_or_failwith;
      if not (Phase.equal (Cr_engine.Inspect.phase eng2) End_step) then step_to_end ()
    | _ -> ()
  in
  step_to_end ();
  Cr_engine.Inspect.resolve_all_stack eng2;
  printf
    "Golbez (8 artifacts, 13-power Death's Shadow in GY): returned_to_hand=%b Seat_0 life=%d\n"
    (Zone.equal shadow_gy.zone Hand)
    (Cr_engine.Inspect.life eng2 Seat_0);
  (* 12c. Liesa spell tax + CR 903.9a commander death triggers fire before SBA returns to CZ *)
  let eng3 = make_test_engine ~decks:pod () in
  let liesa_cmd = List.hd_exn (Cr_engine.Inspect.command_zone eng3 Seat_1) in
  let sharpshooter =
    Cr_engine.Inspect.put_on_battlefield
      eng3
      ~owner:Seat_2
      ~tapped:true
      (find_pod_card pod "Goblin Sharpshooter")
  in
  (* Cast Liesa from command zone, then destroy her with Infernal Grasp *)
  Cr_engine.Inspect.add_mana eng3 Seat_1 (Color W) 3;
  Cr_engine.Inspect.add_mana eng3 Seat_1 (Color B) 2;
  Cr_engine.Inspect.set_phase eng3 ~active:Seat_1 Precombat_main;
  (match Cr_engine.advance eng3 with
   | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; from_command_zone = true; _ } ->
           Ids.Card_instance_id.equal card_id liesa_cmd.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng3 Seat_1 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith;
     Cr_engine.Inspect.resolve_all_stack eng3
   | _ -> assert false);
  let grasp = Cr_engine.Inspect.put_in_hand eng3 ~owner:Seat_3 (find_pod_card pod "Infernal Grasp") in
  Cr_engine.Inspect.add_mana eng3 Seat_3 (Color B) 2;
  Cr_engine.Inspect.set_phase eng3 ~active:Seat_3 Precombat_main;
  (match Cr_engine.advance eng3 with
   | Needs_decision { seat = Seat_3; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
           Ids.Card_instance_id.equal card_id grasp.id
           && Ids.Card_instance_id.equal tid liesa_cmd.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng3 Seat_3 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith;
     Cr_engine.Inspect.resolve_all_stack eng3
   | _ -> assert false);
  printf
    "After Liesa dies: Liesa zone=%s | Sharpshooter untapped=%b | Seat_3 life=%d (2 Liesa tax + 2 Grasp)\n"
    (Zone.to_string liesa_cmd.zone)
    (not sharpshooter.tapped)
    (Cr_engine.Inspect.life eng3 Seat_3);
  [%expect
    {|
    Ghyrson + Firebrand Archer + Opt -> Seat_0 life=37 Seat_1 life=37 Seat_3 life=37
    Golbez (8 artifacts, 13-power Death's Shadow in GY): returned_to_hand=true Seat_0 life=27
    After Liesa dies: Liesa zone=command zone | Sharpshooter untapped=true | Seat_3 life=36 (2 Liesa tax + 2 Grasp)
    |}]
;;

(* ========================================================================= *)
(*  13. Combat Mechanics, MDFCs & Modal Spells                               *)
(* ========================================================================= *)

let%expect_test "Combat (First strike, Deathtouch+Trample, Menace), MDFCs, and Modal spells" =
  let pod = load_playgroup_pod () in
  (* 13a. Deathtouch + Trample: 5/5 with Deathtouch+Trample blocked by 0/8 -> kills 0/8 with 1 dmg, tramples 4! *)
  let eng = make_test_engine () in
  let dt_trample =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_0
      (mk_card ~power:5 ~toughness:5 ~keywords:[ Deathtouch; Trample ] "Glissa Trample")
  in
  let wall =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_1
      (find_pod_card pod "The Council of Four")
  in
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Declare_attackers;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_0; prompt = Declare_attackers _; _ } ->
     Cr_engine.apply_action
       eng
       Seat_0
       (Declare_attackers [ { attacker = dt_trample.id; defender = Seat_1 } ])
     |> Result.ok_or_failwith
   | _ -> assert false);
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_1; prompt = Declare_blockers _; _ } ->
     Cr_engine.apply_action
       eng
       Seat_1
       (Declare_blockers [ { blocker = wall.id; attacker = dt_trample.id } ])
     |> Result.ok_or_failwith
   | _ -> assert false);
  ignore (Cr_engine.advance eng : Engine_intf.Step_result.t);
  printf
    "Deathtouch+Trample 5/5 vs 0/8: wall_zone=%s Seat_1_life=%d\n"
    (Zone.to_string wall.zone)
    (Cr_engine.Inspect.life eng Seat_1);
  (* 13b. First strike kills regular blocker before blocker deals damage back *)
  let eng2 = make_test_engine () in
  let fs_atk =
    Cr_engine.Inspect.put_on_battlefield
      eng2
      ~owner:Seat_0
      (mk_card ~power:4 ~toughness:2 ~keywords:[ First_strike ] "First Striker")
  in
  let reg_blk =
    Cr_engine.Inspect.put_on_battlefield
      eng2
      ~owner:Seat_1
      (mk_card ~power:4 ~toughness:4 "Regular Blocker")
  in
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.advance eng2 : Engine_intf.Step_result.t);
  Cr_engine.apply_action
    eng2
    Seat_0
    (Declare_attackers [ { attacker = fs_atk.id; defender = Seat_1 } ])
  |> Result.ok_or_failwith;
  ignore (Cr_engine.advance eng2 : Engine_intf.Step_result.t);
  Cr_engine.apply_action
    eng2
    Seat_1
    (Declare_blockers [ { blocker = reg_blk.id; attacker = fs_atk.id } ])
  |> Result.ok_or_failwith;
  ignore (Cr_engine.advance eng2 : Engine_intf.Step_result.t);
  printf
    "First Strike 4/2 vs 4/4: attacker_zone=%s blocker_zone=%s\n"
    (Zone.to_string fs_atk.zone)
    (Zone.to_string reg_blk.zone);
  (* 13c. MDFC (Boggart Trawler) playable as land Boggart Bog OR cast as creature *)
  let eng3 = make_test_engine () in
  let trawler = Cr_engine.Inspect.put_in_hand eng3 ~owner:Seat_1 (find_pod_card pod "Boggart Trawler") in
  Cr_engine.Inspect.add_mana eng3 Seat_1 (Color B) 3;
  Cr_engine.Inspect.set_phase eng3 ~active:Seat_1 Precombat_main;
  (match Cr_engine.advance eng3 with
   | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
     let has_land =
       List.exists choices ~f:(function
         | Play_land { card_id; _ } -> Ids.Card_instance_id.equal card_id trawler.id
         | _ -> false)
     in
     let has_spell =
       List.exists choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id trawler.id
         | _ -> false)
     in
     printf "MDFC Boggart Trawler choices: play_as_land=%b cast_as_creature=%b\n" has_land has_spell
   | _ -> assert false);
  (* 13d. Modal spell (Sheoldred's Edict) prompts Choose_options *)
  let eng4 = make_test_engine () in
  let _victim = Cr_engine.Inspect.put_on_battlefield eng4 ~owner:Seat_0 (find_pod_card pod "Baleful Strix") in
  let edict = Cr_engine.Inspect.put_in_hand eng4 ~owner:Seat_3 (find_pod_card pod "Sheoldred's Edict") in
  Cr_engine.Inspect.add_mana eng4 Seat_3 (Color B) 2;
  Cr_engine.Inspect.set_phase eng4 ~active:Seat_3 Precombat_main;
  (match Cr_engine.advance eng4 with
   | Needs_decision { seat = Seat_3; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id edict.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng4 Seat_3 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  (match Cr_engine.advance eng4 with
   | Needs_decision { seat = Seat_3; prompt = Choose_options { options; _ }; _ } ->
     printf "Modal Sheoldred's Edict options=%d\n" (List.length options);
     Cr_engine.apply_action eng4 Seat_3 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
     Cr_engine.Inspect.resolve_all_stack eng4;
     printf "After mode 0 (sac nontoken): Seat_0 Strix zone=%s\n" (Zone.to_string _victim.zone)
   | _ -> assert false);
  [%expect
    {|
    Deathtouch+Trample 5/5 vs 0/8: wall_zone=graveyard Seat_1_life=36
    First Strike 4/2 vs 4/4: attacker_zone=battlefield blocker_zone=graveyard
    MDFC Boggart Trawler choices: play_as_land=true cast_as_creature=true
    Modal Sheoldred's Edict options=3
    After mode 0 (sac nontoken): Seat_0 Strix zone=graveyard
    |}]
;;

let%expect_test "Ward {2}, Fierce Guardianship free cast, Menace blocking, Basilisk Collar Layer 6, and 21 combat commander damage" =
  let pod = load_playgroup_pod () in
  (* 1. Ward {2} on Ghyrson Starn counters removal when opponent lacks {2} *)
  let eng = make_test_engine () in
  let ghyrson = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_2 (find_pod_card pod "Ghyrson Starn, Kelermorph") in
  let grasp = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_3 (find_pod_card pod "Infernal Grasp") in
  Cr_engine.Inspect.add_mana eng Seat_3 (Color B) 2; (* Exact mana for Grasp, 0 left for Ward {2} *)
  Cr_engine.Inspect.set_phase eng ~active:Seat_3 Precombat_main;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_3; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
           Ids.Card_instance_id.equal card_id grasp.id
           && Ids.Card_instance_id.equal tid ghyrson.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_3 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith;
     Cr_engine.Inspect.resolve_all_stack eng
   | _ -> assert false);
  printf
    "Ward {2} unpaid -> Ghyrson zone=%s | Infernal Grasp zone=%s\n"
    (Zone.to_string ghyrson.zone)
    (Zone.to_string grasp.zone);
  (* 2. Fierce Guardianship is free ({0}) when controlling a commander *)
  let eng2 = make_test_engine ~decks:pod () in
  let cmd = List.hd_exn (Cr_engine.Inspect.command_zone eng2 Seat_2) in
  cmd.zone <- Battlefield;
  (* Put Ghyrson (commander) onto battlefield via cast/helper *)
  let ghyrson_cmd =
    Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_2 (find_pod_card pod "Ghyrson Starn, Kelermorph")
  in
  let _ = ghyrson_cmd in
  (* Mark actual commander on battlefield *)
  let _fg = Cr_engine.Inspect.put_in_hand eng2 ~owner:Seat_2 (find_pod_card pod "Fierce Guardianship") in
  let whisper = Cr_engine.Inspect.put_in_hand eng2 ~owner:Seat_0 (find_pod_card pod "Night's Whisper") in
  Cr_engine.Inspect.add_mana eng2 Seat_0 (Color B) 2;
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_0 Precombat_main;
  (* Seat_2 has 0 mana, yet if Seat_2 controls their commander, Fierce Guardianship costs {0}! *)
  let eng_fg = make_test_engine ~decks:pod () in
  let real_cmd = List.hd_exn (Cr_engine.Inspect.command_zone eng_fg Seat_2) in
  Cr_engine.Inspect.add_mana eng_fg Seat_2 (Color U) 2;
  Cr_engine.Inspect.add_mana eng_fg Seat_2 (Color R) 1;
  Cr_engine.Inspect.set_phase eng_fg ~active:Seat_2 Precombat_main;
  (match Cr_engine.advance eng_fg with
   | Needs_decision { seat = Seat_2; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; from_command_zone = true; _ } ->
           Ids.Card_instance_id.equal card_id real_cmd.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng_fg Seat_2 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith;
     Cr_engine.Inspect.resolve_all_stack eng_fg
   | _ -> assert false);
  let _fg2 = Cr_engine.Inspect.put_in_hand eng_fg ~owner:Seat_2 (find_pod_card pod "Fierce Guardianship") in
  let w2 = Cr_engine.Inspect.put_in_hand eng_fg ~owner:Seat_0 (find_pod_card pod "Night's Whisper") in
  let _ = whisper in
  Cr_engine.Inspect.add_mana eng_fg Seat_0 (Color B) 2;
  Cr_engine.Inspect.set_phase eng_fg ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng_fg with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id w2.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng_fg Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  let fg_free =
    match Cr_engine.advance eng_fg with
    | Needs_decision { seat = Seat_2; prompt = Priority choices; _ } ->
      List.exists choices ~f:(function
        | Cast_spell { card_name; effective_mana_value; _ } ->
          String.is_substring card_name ~substring:"Fierce Guardianship"
          && effective_mana_value = 0
        | _ -> false)
    | _ -> false
  in
  printf "Fierce Guardianship free ({0}) with commander on board: %b\n" fg_free;
  (* 3. Menace blocking: 1 blocker rejected, 2 blockers accepted *)
  let eng3 = make_test_engine () in
  Cr_engine.Inspect.set_life eng3 Seat_1 45; (* Elenda gets +1/+1 and Menace when life > 40! *)
  let elenda = Cr_engine.Inspect.put_on_battlefield eng3 ~owner:Seat_1 (find_pod_card pod "Elenda, Saint of Dusk") in
  let b1 = Cr_engine.Inspect.put_on_battlefield eng3 ~owner:Seat_0 (mk_card ~power:2 ~toughness:2 "Bear 1") in
  let b2 = Cr_engine.Inspect.put_on_battlefield eng3 ~owner:Seat_0 (mk_card ~power:2 ~toughness:2 "Bear 2") in
  Cr_engine.Inspect.set_phase eng3 ~active:Seat_1 Declare_attackers;
  ignore (Cr_engine.advance eng3 : Engine_intf.Step_result.t);
  Cr_engine.apply_action eng3 Seat_1 (Declare_attackers [ { attacker = elenda.id; defender = Seat_0 } ])
  |> Result.ok_or_failwith;
  ignore (Cr_engine.advance eng3 : Engine_intf.Step_result.t);
  let single_blk =
    Cr_engine.apply_action eng3 Seat_0 (Declare_blockers [ { blocker = b1.id; attacker = elenda.id } ])
  in
  let double_blk =
    Cr_engine.apply_action
      eng3
      Seat_0
      (Declare_blockers
         [ { blocker = b1.id; attacker = elenda.id }; { blocker = b2.id; attacker = elenda.id } ])
  in
  printf
    "Menace Elenda: single_block_rejected=%b double_block_accepted=%b\n"
    (Result.is_error single_blk)
    (Result.is_ok double_blk);
  (* 4. Basilisk Collar equips in Layer 6 granting Deathtouch + Lifelink *)
  let eng4 = make_test_engine () in
  let archer = Cr_engine.Inspect.put_on_battlefield eng4 ~owner:Seat_2 (find_pod_card pod "Firebrand Archer") in
  let collar = Cr_engine.Inspect.put_on_battlefield eng4 ~owner:Seat_2 (find_pod_card pod "Basilisk Collar") in
  Cr_engine.Inspect.add_mana eng4 Seat_2 Colorless 2;
  Cr_engine.Inspect.set_phase eng4 ~active:Seat_2 Precombat_main;
  (match Cr_engine.advance eng4 with
   | Needs_decision { seat = Seat_2; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_name; target = Some (Permanent tid); _ } ->
           String.is_substring card_name ~substring:"Equip"
           && Ids.Card_instance_id.equal tid archer.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng4 Seat_2 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith;
     Cr_engine.Inspect.resolve_all_stack eng4
   | _ -> assert false);
  let a_ev = Cr_engine.Inspect.evaluated_object eng4 archer.id |> Option.value_exn in
  printf
    "Basilisk Collar equipped (attached=%b): deathtouch=%b lifelink=%b\n"
    (Option.is_some collar.attached_to)
    (Evaluated_characteristics.has_keyword a_ev Deathtouch)
    (Evaluated_characteristics.has_keyword a_ev Lifelink);
  (* 5. CR 903.10a: 21 combat commander damage eliminates defender even above 0 life *)
  let eng5 = make_test_engine ~decks:pod () in
  let liesa_cmd = List.hd_exn (Cr_engine.Inspect.command_zone eng5 Seat_1) in
  Cr_engine.Inspect.add_mana eng5 Seat_1 (Color W) 3;
  Cr_engine.Inspect.add_mana eng5 Seat_1 (Color B) 2;
  Cr_engine.Inspect.set_phase eng5 ~active:Seat_1 Precombat_main;
  (match Cr_engine.advance eng5 with
   | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; from_command_zone = true; _ } ->
           Ids.Card_instance_id.equal card_id liesa_cmd.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng5 Seat_1 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith;
     Cr_engine.Inspect.resolve_all_stack eng5
   | _ -> assert false);
  (* Pump Liesa to 21/21 via +16/+16 counters so 1 unblocked swing deals 21 commander combat damage while Seat_0 has 40 life! *)
  Cr_object.add_counters liesa_cmd Plus_one 16;
  liesa_cmd.summoning_sick <- false;
  Cr_engine.Inspect.set_phase eng5 ~active:Seat_1 Declare_attackers;
  ignore (Cr_engine.advance eng5 : Engine_intf.Step_result.t);
  Cr_engine.apply_action eng5 Seat_1 (Declare_attackers [ { attacker = liesa_cmd.id; defender = Seat_0 } ])
  |> Result.ok_or_failwith;
  ignore (Cr_engine.advance eng5 : Engine_intf.Step_result.t);
  printf
    "21 combat commander damage: Seat_0 life=%d cmd_dmg=%d alive=%b\n"
    (Cr_engine.Inspect.life eng5 Seat_0)
    (Cr_engine.Inspect.commander_damage eng5 ~defender:Seat_0 ~from_commander_owner:Seat_1)
    (Cr_engine.Inspect.is_alive eng5 Seat_0);
  [%expect
    {|
    Ward {2} unpaid -> Ghyrson zone=battlefield | Infernal Grasp zone=graveyard
    Fierce Guardianship free ({0}) with commander on board: true
    Menace Elenda: single_block_rejected=true double_block_accepted=true
    Basilisk Collar equipped (attached=true): deathtouch=true lifelink=true
    21 combat commander damage: Seat_0 life=19 cmd_dmg=21 alive=false
    |}]
;;

(* ========================================================================= *)
(*  14. End-to-End 4-Player Commander Games on playgroup_pod.json            *)
(* ========================================================================= *)

module Cr_match_runner = Match_runner.Make (Cr_engine)

let%expect_test "Headless 4-player Commander game on data/playgroup_pod.json with Cr_engine is deterministic and sound" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let pod = load_playgroup_pod () in
    let make_agents () =
      [ Seat.Seat_0, Heuristic_agent.create ~persona:Politician ()
      ; Seat.Seat_1, Heuristic_agent.create ~persona:Stack_watcher ()
      ; Seat.Seat_2, Heuristic_agent.create ~persona:Aggro_police ()
      ; Seat.Seat_3, Heuristic_agent.create ~persona:Ramp_value ()
      ]
    in
    let%bind r1 =
      Cr_match_runner.run_game
        ~game_id:(Ids.Game_id.of_int 1001)
        ~seed:2026
        ~max_turns:12
        ~enable_talk:true
        ~decks:pod
        ~agents:(make_agents ())
        ()
    in
    let%bind r2 =
      Cr_match_runner.run_game
        ~game_id:(Ids.Game_id.of_int 1001)
        ~seed:2026
        ~max_turns:12
        ~enable_talk:true
        ~decks:pod
        ~agents:(make_agents ())
        ()
    in
    let m1 = Result.ok_or_failwith r1 in
    let m2 = Result.ok_or_failwith r2 in
    printf "Deterministic replay matches bit-for-bit: %b\n" ([%equal: Event.t list] m1.events m2.events);
    printf "Events recorded > 50: %b\n" (List.length m1.events > 50);
    printf "Turns elapsed >= 4: %b\n" (m1.stats.turns_elapsed >= 4);
    printf
      "Tier-0 compression > 30%%: %b\n"
      Float.(Engine_intf.Engine_stats.compression_ratio m1.stats > 0.30);
    (* Run a 4-game batch across different seeds to stress-test all 4 Bracket 3 decks! *)
    let%bind batch_res =
      Cr_match_runner.run_batch
        ~num_games:4
        ~base_seed:700
        ~max_concurrency:2
        ~max_turns:12
        ~enable_talk:false
        ~decks:pod
        ~make_agents
        ()
    in
    let summary, _ = Result.ok_or_failwith batch_res in
    printf "Batch games played=%d failed=%d\n" summary.games_played summary.failed_games;
    return ());
  [%expect
    {|
    Deterministic replay matches bit-for-bit: true
    Events recorded > 50: true
    Turns elapsed >= 4: true
    Tier-0 compression > 30%: true
    Batch games played=4 failed=0
    |}]
;;

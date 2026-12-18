open! Core
open Quadrille_protocol
open Quadrille_rules
open Quadrille_pod
open Cr_types

(* ========================================================================= *)
(*  Test Helpers                                                             *)
(* ========================================================================= *)

(* A nontoken payment fixture. The Treasure subtype by itself grants no ability. *)
let treasure_def =
  { (Cr_card_dsl.Card_def.default ~name:"Treasure" ~coverage:Full) with
    subtypes = [ Treasure ]
  ; mana_abilities = [ Treasure_sac ]
  }
;;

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

let make_test_engine ?(seed = 42) ?(decks = Sample_decks.default_pod) ?extra_defs () =
  Cr_engine.create
    ~game_id:(Ids.Game_id.of_int 1)
    ~seed
    ~enable_talk:false
    ~decks
    ?extra_defs
    ()
  |> Result.ok_or_failwith
;;

(* Legacy scenarios assert the outcomes for a particular placement order.
   Require the actual ordering prompt, controller and exact number of options
   before submitting that order. Never answer a different kind of decision. *)
let submit_order t seat count ~prefix =
  match Cr_engine.Inspect.pending_prompt t with
  | Some (actual, Choose_options { header; min_choices; max_choices; options })
    when String.is_prefix (List.last_exn (String.split_lines header)) ~prefix ->
    [%test_eq: Seat.t] seat actual;
    [%test_eq: int * int * int] (count, count, count)
      (min_choices, max_choices, List.length options);
    Cr_engine.apply_action t seat (Choose_option_indices (List.init count ~f:Fn.id))
    |> Result.ok_or_failwith
  | pending ->
    raise_s [%message "Expected order" prefix (pending : (Seat.t * Action.Prompt_kind.t) option)]
;;

let order_triggers = submit_order ~prefix:"Order your triggers"
let order_entries = submit_order ~prefix:"Order your entering permanents"
let order_graveyard = submit_order ~prefix:"Order your cards in the graveyard"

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
  printf "Partial cards (%d):\n" (List.length report.partial_entries);
  List.iter report.partial_entries ~f:(fun (name, reason) ->
    printf "  - %s: %s\n" name reason);
  printf "Fallback cards (%d): %s\n"
    (List.length report.fallback_names)
    (if List.is_empty report.fallback_names
     then "none"
     else String.concat ~sep:", " report.fallback_names);
  [%expect {|
    Total cards: 400 (Full: 400 [100.0%], Partial: 0 [0.0%], Fallback: 0) | Unique: 301 (Full: 301 [100.0%], Partial: 0 [0.0%], Fallback: 0)
    Partial cards (0):
    Fallback cards (0): none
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
    (Evaluated_characteristics.has_grant g_ev (Tap_for_mana Colorless))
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
  order_triggers eng Seat_0 2;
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

let%expect_test "Item 3 (Review 2): Uncapped mana solver, brute-force oracle agreement, CR 119.4 life rules, leave_open, and timing guard" =
  let id n = Ids.Card_instance_id.of_int n in
  let solve ?(life = 40) ?(leave_open = []) cost sources =
    Option.is_some
      (Cr_mana.solve_payment
         ~pool:(Mana_pool.empty ())
         ~sources
         ~cost
         ~life_available:life
         ~leave_open
         ())
  in
  (* 1. Uncapped Signets (5 Signets + 1 Plains pays {6}) and uncapped multi-mana (5 Sol Rings pays {10}) *)
  let plains = Cr_mana.Mana_source.simple_land (id 1) ~name:"Plains" [ W ] in
  let five_signets =
    [ Cr_mana.Mana_source.signet_source (id 10) ~name:"S1" W B
    ; Cr_mana.Mana_source.signet_source (id 11) ~name:"S2" U B
    ; Cr_mana.Mana_source.signet_source (id 12) ~name:"S3" U R
    ; Cr_mana.Mana_source.signet_source (id 13) ~name:"S4" R W
    ; Cr_mana.Mana_source.signet_source (id 14) ~name:"S5" W U
    ]
  in
  let five_sol_rings =
    List.init 5 ~f:(fun i ->
      Cr_mana.Mana_source.colorless_source (id (20 + i)) ~name:"Sol Ring" ~amount:2 ())
  in
  let pay_6_with_5_signets = solve (Cr_mana_cost.make ~generic:6 []) (plains :: five_signets) in
  let pay_7_with_5_signets = solve (Cr_mana_cost.make ~generic:7 []) (plains :: five_signets) in
  let pay_10_with_5_sol_rings = solve (Cr_mana_cost.make ~generic:10 []) five_sol_rings in
  let pay_11_with_5_sol_rings = solve (Cr_mana_cost.make ~generic:11 []) five_sol_rings in
  (* 2. CR 119.4: Phyrexian mana IS payable at exactly 2 life; Ancient Tomb IS tappable at 2 and 1 life *)
  let phy_u = Cr_mana_cost.make ~phyrexian:[ U ] [] in
  let tomb = Cr_mana.Mana_source.colorless_source (id 30) ~name:"Ancient Tomb" ~amount:2 ~self_damage:2 () in
  let phy_at_2 = solve ~life:2 phy_u [] in
  let phy_at_1 = solve ~life:1 phy_u [] in
  let tomb_at_2 = solve ~life:2 (Cr_mana_cost.make ~generic:2 []) [ tomb ] in
  let tomb_at_1 = solve ~life:1 (Cr_mana_cost.make ~generic:2 []) [ tomb ] in
  (* 3. leave_open does NOT count an unpowered Signet as an open color source *)
  let orzhov = Cr_mana.Mana_source.signet_source (id 40) ~name:"Orzhov Signet" W B in
  let lo_unpowered_signet =
    solve ~leave_open:[ W ] (Cr_mana_cost.make [ W ]) [ plains; orzhov ]
  in
  let lo_two_plains =
    solve
      ~leave_open:[ W ]
      (Cr_mana_cost.make [ W ])
      [ plains; Cr_mana.Mana_source.simple_land (id 41) ~name:"Plains 2" [ W ] ]
  in
  (* 4. Brute-force reference oracle on 500 small random pools with lands, Sol Ring, Ancient Tomb,
     Signets, fixed pairs, Filter lands, Hybrid, Phyrexian, and low life *)
  let brute_force_can_pay ~sources ~(cost : Cr_mana_cost.t) ~life_available =
    let sym_to_i = function
      | Mana_symbol.Color W -> 0
      | Color U -> 1
      | Color B -> 2
      | Color R -> 3
      | Color G -> 4
      | Colorless -> 5
    in
    let col_to_i = function
      | Card.Color.W -> 0
      | U -> 1
      | B -> 2
      | R -> 3
      | G -> 4
    in
    let can_pay_from_pool (p : int array) ~life_left =
      (* Check colored + colorless, then hybrid, then phyrexian, then generic *)
      let p = Array.copy p in
      let ok = ref true in
      List.iter cost.colored ~f:(fun c ->
        let i = col_to_i c in
        if p.(i) > 0 then p.(i) <- p.(i) - 1 else ok := false);
      if cost.colorless > 0
      then
        if p.(5) >= cost.colorless
        then p.(5) <- p.(5) - cost.colorless
        else ok := false;
      if not !ok
      then false
      else (
        let rec try_hybrid p hybs =
          match hybs with
          | [] ->
            let rec try_phy p life phys =
              match phys with
              | [] -> Array.fold p ~init:0 ~f:( + ) >= cost.generic
              | c :: tl ->
                let ci = col_to_i c in
                let by_mana =
                  if p.(ci) > 0
                  then (
                    let p2 = Array.copy p in
                    p2.(ci) <- p2.(ci) - 1;
                    try_phy p2 life tl)
                  else false
                in
                by_mana || (life >= 2 && try_phy p (life - 2) tl)
            in
            try_phy p life_left cost.phyrexian
          | (c1, c2) :: tl ->
            let i1 = col_to_i c1 in
            let i2 = col_to_i c2 in
            let b1 =
              if p.(i1) > 0
              then (
                let p2 = Array.copy p in
                p2.(i1) <- p2.(i1) - 1;
                try_hybrid p2 tl)
              else false
            in
            b1
            || (i1 <> i2
                && p.(i2) > 0
                &&
                let p2 = Array.copy p in
                p2.(i2) <- p2.(i2) - 1;
                try_hybrid p2 tl)
        in
        try_hybrid p cost.hybrid)
    in
    (* Exhaustive causal DFS: tap unused sources in any valid order (using a memo table on
       (mask, pool_tuple, life_left)) to find whether any legal activation sequence pays [cost]. *)
    let src_arr = Array.of_list sources in
    let n = Array.length src_arr in
    let seen = Hash_set.create (module String) in
    let rec dfs mask (p : int array) life_left =
      if can_pay_from_pool p ~life_left
      then true
      else (
        let key =
          sprintf "%d:%d,%d,%d,%d,%d,%d:%d" mask p.(0) p.(1) p.(2) p.(3) p.(4) p.(5) life_left
        in
        if Hash_set.mem seen key
        then false
        else (
          Hash_set.add seen key;
          let found = ref false in
          let i = ref 0 in
          while !i < n && not !found do
            if mask land (1 lsl !i) = 0
            then (
              let nmask = mask lor (1 lsl !i) in
              let s = src_arr.(!i) in
              List.iter s.Cr_mana.Mana_source.modes ~f:(fun mode ->
                if not !found
                then (
                  match mode with
                  | Produce_choice { options; amount; life_cost; self_damage; _ } ->
                    (* CR 119.4b, 601.2g. A later activation or payment
                       sees the damage, even when it left life negative. *)
                    if life_cost = 0 || life_left >= life_cost
                    then
                      List.iter options ~f:(fun sym ->
                        if not !found
                        then (
                          let p2 = Array.copy p in
                          let si = sym_to_i sym in
                          p2.(si) <- p2.(si) + amount;
                          if dfs nmask p2 (life_left - life_cost - self_damage) then found := true))
                  | Produce_bundle { symbols; choice; life_cost; self_damage; _ } ->
                    if life_cost = 0 || life_left >= life_cost
                    then (
                      let outputs =
                        if List.is_empty choice
                        then [ symbols ]
                        else List.map choice ~f:(fun extra -> extra :: symbols)
                      in
                      List.iter outputs ~f:(fun output ->
                        let p2 = Array.copy p in
                        List.iter output ~f:(fun sym ->
                          let i = sym_to_i sym in
                          p2.(i) <- p2.(i) + 1);
                        if dfs nmask p2 (life_left - life_cost - self_damage)
                        then found := true))
                  | Convert { activation_generic; output } ->
                    let rec fuel p n first =
                      if n = 0 then (
                        let outputs = match output with `One symbols -> List.map symbols ~f:List.return | `All symbols -> [ symbols ] in
                        List.iter outputs ~f:(fun symbols ->
                          let p2 = Array.copy p in
                          List.iter symbols ~f:(fun sym -> let i = sym_to_i sym in p2.(i) <- p2.(i) + 1);
                          if dfs nmask p2 life_left then found := true))
                      else for i = first to 5 do
                        if p.(i) > 0 then (
                          let p2 = Array.copy p in
                          p2.(i) <- p2.(i) - 1;
                          fuel p2 (n - 1) i)
                      done
                    in
                    fuel p activation_generic 0
                  | Nontapping _ | Conditional _ ->
                    failwith "This tap-only DFS does not generate independent activations"
                  | Tap_without_symbol sym ->
                    let p2 = Array.copy p in
                    let i = sym_to_i sym in
                    p2.(i) <- p2.(i) + 1;
                    if dfs nmask p2 life_left then found := true
                  | Produce_pair { first; second; activation_generic; _ } ->
                    if activation_generic = 0
                    then (
                      let p2 = Array.copy p in
                      p2.(col_to_i first) <- p2.(col_to_i first) + 1;
                      p2.(col_to_i second) <- p2.(col_to_i second) + 1;
                      if dfs nmask p2 life_left then found := true)
                    else if activation_generic = 1
                    then
                      for pay_s = 0 to 5 do
                        if (not !found) && p.(pay_s) > 0
                        then (
                          let p2 = Array.copy p in
                          p2.(pay_s) <- p2.(pay_s) - 1;
                          p2.(col_to_i first) <- p2.(col_to_i first) + 1;
                          p2.(col_to_i second) <- p2.(col_to_i second) + 1;
                          if dfs nmask p2 life_left then found := true)
                      done
                  | Filter_pair { color_a; color_b; _ } ->
                    let ia = col_to_i color_a in
                    let ib = col_to_i color_b in
                    let in_cols = if ia = ib then [ ia ] else [ ia; ib ] in
                    let out_pairs =
                      if ia = ib then [ ia, ia ] else [ ia, ia; ia, ib; ib, ib ]
                    in
                    List.iter in_cols ~f:(fun inc ->
                      if (not !found) && p.(inc) > 0
                      then
                        List.iter out_pairs ~f:(fun (o1, o2) ->
                          if not !found
                          then (
                            let p2 = Array.copy p in
                            p2.(inc) <- p2.(inc) - 1;
                            p2.(o1) <- p2.(o1) + 1;
                            p2.(o2) <- p2.(o2) + 1;
                            if dfs nmask p2 life_left then found := true))))));
            incr i
          done;
          !found))
    in
    dfs 0 (Array.create ~len:6 0) life_available
  in
  let rng = Splittable_random.of_int 202604 in
  let colors4 = [| Card.Color.W; U; B; R |] in
  let pick_col () = colors4.(Splittable_random.int rng ~lo:0 ~hi:3) in
  let mismatches = ref 0 in
  for tc = 1 to 12000 do
    let num_srcs = Splittable_random.int rng ~lo:1 ~hi:5 in
    let srcs =
      List.init num_srcs ~f:(fun k ->
        let sid = id (1000 + (tc * 10) + k) in
        match Splittable_random.int rng ~lo:0 ~hi:6 with
        | _ when tc > 500 && (k = 0 || (tc > 6000 && k = 1)) ->
          (* Exercise the new modes against an independent activation search while
             preserving the original 500 pools and their random stream. *)
          let src = Cr_mana.Mana_source.colorless_source sid ~name:"Converter" ~amount:1 () in
          let options : Mana_symbol.t list = [ Color (pick_col ()); Color (pick_col ()) ] in
          let mode : Cr_mana.Mana_mode.t =
            match (tc + k) % 3 with
            | 0 -> Convert { activation_generic = 1; output = `One options }
            | 1 -> Convert { activation_generic = 2; output = `All options }
            | _ ->
              Produce_bundle
                { symbols = [ Color (pick_col ()) ]
                ; choice = options
                ; life_cost = 0
                ; self_damage = 0
                ; sacrifice_self = false
                ; remove_counters = None
                }
          in
          { src with modes = mode :: src.modes }
        | _ when tc > 250 && k = 0 ->
          { Cr_mana.Mana_source.source_id = sid
          ; name = "Boilerworks"
          ; modes = [ Produce_pair { first = U; second = R; activation_generic = 0; tap_self = true } ]
          }
        | 0 -> Cr_mana.Mana_source.simple_land sid ~name:"Basic" [ pick_col () ]
        | 1 ->
          let c1 = pick_col () in
          let c2 = pick_col () in
          Cr_mana.Mana_source.simple_land sid ~name:"Dual" [ c1; c2 ]
        | 2 -> Cr_mana.Mana_source.pain_source sid ~name:"Pain" [ pick_col (); pick_col () ]
        | 3 -> Cr_mana.Mana_source.colorless_source sid ~name:"Sol" ~amount:2 ()
        | 4 -> Cr_mana.Mana_source.colorless_source sid ~name:"Tomb" ~amount:2 ~self_damage:2 ()
        | 5 -> Cr_mana.Mana_source.signet_source sid ~name:"Sig" (pick_col ()) (pick_col ())
        | _ -> Cr_mana.Mana_source.filter_land_source sid ~name:"Flt" (pick_col ()) (pick_col ()))
    in
    let n_col = Splittable_random.int rng ~lo:0 ~hi:3 in
    let n_gen = Splittable_random.int rng ~lo:0 ~hi:4 in
    let n_hyb = Splittable_random.int rng ~lo:0 ~hi:1 in
    let n_phy = Splittable_random.int rng ~lo:0 ~hi:1 in
    let cost =
      Cr_mana_cost.make
        ~generic:n_gen
        ~hybrid:(List.init n_hyb ~f:(fun _ -> pick_col (), pick_col ()))
        ~phyrexian:(List.init n_phy ~f:(fun _ -> pick_col ()))
        (List.init n_col ~f:(fun _ -> pick_col ()))
    in
    let life_available = if tc % 5 = 0 then 2 else 10 in
    let solver_ans = solve ~life:life_available cost srcs in
    let oracle_ans = brute_force_can_pay ~sources:srcs ~cost ~life_available in
    if Bool.(solver_ans <> oracle_ans)
    then (
      incr mismatches;
      print_s [%sexp (srcs : Cr_mana.Mana_source.t list)];
      printf
        "MISMATCH tc=%d solver=%b oracle=%b life=%d cost=%s\n"
        tc
        solver_ans
        oracle_ans
        life_available
        (Cr_mana_cost.to_string cost))
  done;
  (* 5. Timing stress guard: 12 lands + 8 Signets + 4 Filters + 3 Sol Rings,
     unpayable Hybrid+Phyrexian cost + max_affordable_x MUST complete well under 0.5 s! *)
  let stress_sources =
    List.init 12 ~f:(fun i ->
      Cr_mana.Mana_source.simple_land
        (id (500 + i))
        ~name:"Dual"
        [ colors4.(i % 4); colors4.((i + 1) % 4) ])
    @ List.init 8 ~f:(fun i ->
        Cr_mana.Mana_source.signet_source
          (id (520 + i))
          ~name:"Signet"
          colors4.(i % 4)
          colors4.((i + 1) % 4))
    @ [ Cr_mana.Mana_source.filter_land_source (id 540) ~name:"Mystic Gate" W U
      ; Cr_mana.Mana_source.filter_land_source (id 541) ~name:"Sunken Ruins" U B
      ; Cr_mana.Mana_source.filter_land_source (id 542) ~name:"Cascade Bluffs" U R
      ; Cr_mana.Mana_source.filter_land_source (id 543) ~name:"Fetid Heath" W B
      ]
    @ List.init 3 ~f:(fun i ->
        Cr_mana.Mana_source.colorless_source (id (550 + i)) ~name:"Sol Ring" ~amount:2 ())
  in
  let unpayable_hyb_phy =
    Cr_mana_cost.make
      ~generic:5
      ~hybrid:[ G, G; W, U; B, R; U, B ]
      ~phyrexian:[ G; G; G ]
      [ G; G ]
  in
  let x_cost = Cr_mana_cost.make ~x_count:1 [ W; U; B; R ] in
  let t0 = Time_float.now () in
  let unpayable_ans = solve ~life:4 unpayable_hyb_phy stress_sources in
  let max_x =
    Cr_mana.max_affordable_x ~pool:(Mana_pool.empty ()) ~sources:stress_sources ~cost:x_cost ()
  in
  let elapsed_ms = Time_float.Span.to_ms (Time_float.diff (Time_float.now ()) t0) in
  printf
    "Uncapped: 5_signets+plains {6}=%b {7}=%b | 5_sol_rings {10}=%b {11}=%b\n"
    pay_6_with_5_signets
    pay_7_with_5_signets
    pay_10_with_5_sol_rings
    pay_11_with_5_sol_rings;
  printf
    "CR 119.4 life: phy@2=%b phy@1=%b | tomb@2=%b tomb@1=%b\n"
    phy_at_2
    phy_at_1
    tomb_at_2
    tomb_at_1;
  printf
    "leave_open: unpowered_signet=%b two_plains=%b\n"
    lo_unpowered_signet
    lo_two_plains;
  printf
    "Brute-force oracle (12000 random pools): mismatches=%d\n"
    !mismatches;
  printf
    "Stress (12 duals + 8 signets + 4 filters + 3 sol rings): unpayable=%b max_x=%d under_500ms=%b\n"
    unpayable_ans
    max_x
    Float.(elapsed_ms < 500.0);
  [%expect
    {|
    Uncapped: 5_signets+plains {6}=true {7}=false | 5_sol_rings {10}=true {11}=false
    CR 119.4 life: phy@2=true phy@1=false | tomb@2=true tomb@1=true
    leave_open: unpowered_signet=false two_plains=true
    Brute-force oracle (12000 random pools): mismatches=0
    Stress (12 duals + 8 signets + 4 filters + 3 sol rings): unpayable=false max_x=26 under_500ms=true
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
      o.is_token && String.equal (Cr_object.physical_name o) "Bird Token" && Seat.equal o.controller Seat_0)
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
  Cr_engine.set_check_invariants eng true;
  let rec resolve_triggers limit =
    assert (limit > 0);
    match Cr_engine.advance eng with
    | Finished _ -> ()
    | Needs_decision { seat; prompt; _ } ->
      let action = match prompt with
        | Priority _ -> Action.Pass { standing_yield = None }
        | Choose_options _ -> Choose_option_indices [ 0 ]
        | _ -> assert false
      in
      Cr_engine.apply_action eng seat action |> Result.ok_or_failwith;
      resolve_triggers (limit - 1)
    | _ -> assert false
  in
  resolve_triggers 1500;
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
  Cr_engine.Inspect.resolve_all_stack eng;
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
      o.is_token && String.equal (Cr_object.physical_name o) "Treasure Token")
  in
  (* Now Seat_1 has tapped lands and draws again -> auto-decline -> Seat_0 gets Treasure! *)
  Cr_engine.Inspect.set_phase eng3 ~active:Seat_1 Draw;
  ignore (Cr_engine.advance eng3 : Engine_intf.Step_result.t);
  Cr_engine.Inspect.resolve_all_stack eng3;
  let treasures_after_decline =
    List.count (Cr_engine.Inspect.battlefield eng3) ~f:(fun o ->
      o.is_token && String.equal (Cr_object.physical_name o) "Treasure Token")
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
     Cr_engine.Inspect.resolve_all_stack eng;
     order_triggers eng Seat_2 3;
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
  [%test_eq: Zone.t] Graveyard liesa_cmd.zone;
  (match Cr_engine.advance eng3 with
   | Needs_decision { seat = Seat_1; prompt = Choose_options { options = "Command zone" :: _; _ }; _ } ->
     Cr_engine.apply_action eng3 Seat_1 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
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
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_0; prompt = Choose_options { options; _ }; _ } ->
     [%test_eq: int] 5 (List.length options);
     Cr_engine.apply_action eng Seat_0 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith
   | _ -> failwith "Expected trample assignment");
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
     Cr_engine.apply_action eng4 Seat_0 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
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

let%expect_test "Headless 4-player Commander game on data/playgroup_pod.json with Cr_engine is deterministic and finishes cleanly" =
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
    let elim_order (events : Event.t list) =
      List.filter_map events ~f:(fun e ->
        match e.payload with
        | Player_eliminated { seat; _ } -> Some (Seat.to_string seat)
        | _ -> None)
      |> String.concat ~sep:" -> "
    in
    let outcome_str o = Sexp.to_string (Event.Game_outcome.sexp_of_t o) in
    let%bind r1 =
      Cr_match_runner.run_game
        ~game_id:(Ids.Game_id.of_int 1001)
        ~seed:2026
        ~max_turns:40
        ~enable_talk:true
        ~decks:pod
        ~agents:(make_agents ())
        ()
    in
    let%bind r2 =
      Cr_match_runner.run_game
        ~game_id:(Ids.Game_id.of_int 1001)
        ~seed:2026
        ~max_turns:40
        ~enable_talk:true
        ~decks:pod
        ~agents:(make_agents ())
        ()
    in
    let m1 = Result.ok_or_failwith r1 in
    let m2 = Result.ok_or_failwith r2 in
    let finished_with_winner =
      match m1.outcome with
      | Winner _ -> true
      | _ -> false
    in
    printf "Deterministic replay matches bit-for-bit: %b\n" ([%equal: Event.t list] m1.events m2.events);
    printf "Events recorded > 50: %b\n" (List.length m1.events > 50);
    printf "Turns elapsed >= 4: %b\n" (m1.stats.turns_elapsed >= 4);
    printf
      "Tier-0 compression > 30%%: %b\n"
      Float.(Engine_intf.Engine_stats.compression_ratio m1.stats > 0.30);
    printf
      "Game 1001: outcome=%s | has_winner=%b | turns=%d | elims=[%s]\n"
      (outcome_str m1.outcome)
      finished_with_winner
      m1.stats.turns_elapsed
      (elim_order m1.events);
    let%bind batch_res =
      Cr_match_runner.run_batch
        ~num_games:4
        ~base_seed:700
        ~max_concurrency:2
        ~max_turns:40
        ~enable_talk:false
        ~decks:pod
        ~make_agents
        ()
    in
    let summary, games = Result.ok_or_failwith batch_res in
    let winners =
      List.count games ~f:(fun g ->
        match g.outcome with
        | Winner _ -> true
        | _ -> false)
    in
    printf
      "Batch games played=%d failed=%d finished_with_winner=%d\n"
      summary.games_played
      summary.failed_games
      winners;
    List.iteri games ~f:(fun i g ->
      printf
        "  Batch[%d]: %s in %d turns | elims=[%s]\n"
        i
        (outcome_str g.outcome)
        g.stats.turns_elapsed
        (elim_order g.events));
    return ());
  [%expect {|
    Deterministic replay matches bit-for-bit: true
    Events recorded > 50: true
    Turns elapsed >= 4: true
    Tier-0 compression > 30%: true
    Game 1001: outcome=(Winner Seat_1) | has_winner=true | turns=11 | elims=[Seat_3 -> Seat_0 -> Seat_2]
    Batch games played=4 failed=0 finished_with_winner=4
      Batch[0]: (Winner Seat_1) in 14 turns | elims=[Seat_2 -> Seat_0 -> Seat_3]
      Batch[1]: (Winner Seat_3) in 8 turns | elims=[Seat_0 -> Seat_1 -> Seat_2]
      Batch[2]: (Winner Seat_2) in 16 turns | elims=[Seat_1 -> Seat_0 -> Seat_3]
      Batch[3]: (Winner Seat_1) in 15 turns | elims=[Seat_0 -> Seat_2 -> Seat_3]
    |}]
;;

(* ========================================================================= *)
(*  15. Regression Suite: Combat Priority, Trigger Targeting, Lifecycle, etc *)
(* ========================================================================= *)

let pass_until_phase_or_prompt eng ~stop_on =
  let guard = ref 0 in
  let rec loop () =
    incr guard;
    if !guard > 1200 then failwith "pass_until_phase_or_prompt exceeded guard";
    match Cr_engine.advance eng with
    | Finished _ as r -> r
    | Needs_talk _ -> loop ()
    | Needs_decision { seat; prompt; _ } as res ->
      if stop_on seat prompt
      then res
      else (
        (match prompt with
         | Priority _ ->
           Cr_engine.apply_action eng seat (Pass { standing_yield = None })
           |> Result.ok_or_failwith
         | Declare_attackers _ ->
           Cr_engine.apply_action eng seat (Declare_attackers [])
           |> Result.ok_or_failwith
         | Declare_blockers _ ->
           Cr_engine.apply_action eng seat (Declare_blockers [])
           |> Result.ok_or_failwith
         | Choose_options { header; min_choices; _ }
           when String.is_prefix header ~prefix:"Order your triggers" ->
           order_triggers eng seat min_choices
         | Choose_options { header; min_choices; max_choices; options }
           when String.is_prefix header ~prefix:"Cleanup —" ->
           [%test_eq: Phase.t] Cleanup (Cr_engine.Inspect.phase eng);
           [%test_eq: Seat.t] seat (Cr_engine.Inspect.active_seat eng);
           [%test_eq: int] min_choices max_choices;
           [%test_eq: int] (List.length options) (List.length (Cr_engine.Inspect.hand eng seat));
           Cr_engine.apply_action eng seat (Choose_option_indices (List.init min_choices ~f:Fn.id))
           |> Result.ok_or_failwith
         | Choose_options _ ->
           Cr_engine.apply_action eng seat (Choose_option_indices [ 0 ])
           |> Result.ok_or_failwith);
        loop ())
  in
  loop ()
;;

let%expect_test "Item 2: Full APNAP priority rounds in Declare_attackers, Declare_blockers, and Combat_damage" =
  let pod = load_playgroup_pod () in
  (* 2a. Nelly Borca attack trigger resolves during Declare_attackers BEFORE Declare_blockers,
     so the suspected blocker has Menace & can't block during Declare_blockers! *)
  let eng = make_test_engine () in
  let nelly = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Nelly Borca, Impulsive Accuser") in
  let strix = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Baleful Strix") in
  let plains = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Plains") in
  ignore plains;
  let _swords = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_1 (find_pod_card pod "Swords to Plowshares") in
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.advance eng : Engine_intf.Step_result.t);
  Cr_engine.apply_action eng Seat_0 (Declare_attackers [ { attacker = nelly.id; defender = Seat_1 } ])
  |> Result.ok_or_failwith;
  let phase_after_attack = Cr_engine.Inspect.phase eng in
  let stack_after_attack = Cr_engine.Inspect.stack_labels eng in
  (* Defender Seat_1 gets priority in Declare_attackers with Swords to Plowshares while Nelly trigger is on stack! *)
  let got_swords_priority_in_da =
    match
      pass_until_phase_or_prompt eng ~stop_on:(fun seat prompt ->
        Seat.equal seat Seat_1
        && Phase.equal (Cr_engine.Inspect.phase eng) Declare_attackers
        && match prompt with
           | Priority _ -> true
           | _ -> false)
    with
    | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
      (* Pass so Nelly's trigger resolves while still in Declare_attackers *)
      let has_swords =
        List.exists choices ~f:(function
          | Cast_spell { card_name; _ } -> String.equal card_name "Swords to Plowshares"
          | _ -> false)
      in
      Cr_engine.apply_action eng Seat_1 (Pass { standing_yield = None }) |> Result.ok_or_failwith;
      has_swords
    | _ -> false
  in
  (* Advance through Declare_attackers priority (Nelly trigger resolves -> strix suspected!),
     then check if strix can block during Declare_blockers (it cannot because it's suspected!) *)
  let saw_swords_in_db = ref false in
  let saw_swords_in_cd = ref false in
  let strix_suspected_before_blocks = ref false in
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun seat prompt ->
       let ph = Cr_engine.Inspect.phase eng in
       if Phase.equal ph Declare_blockers && strix.suspected then strix_suspected_before_blocks := true;
       if Seat.equal seat Seat_1 && Phase.equal ph Declare_blockers
       then (
         match prompt with
         | Priority _ -> saw_swords_in_db := true
         | _ -> ());
       if Seat.equal seat Seat_1 && Phase.equal ph Combat_damage
       then (
         match prompt with
         | Priority _ -> saw_swords_in_cd := true
         | _ -> ());
       Phase.equal ph End_combat)
     : Engine_intf.Step_result.t);
  printf
    "After declare attackers: phase=%s stack_count=%d\n"
    (Sexp.to_string (Phase.sexp_of_t phase_after_attack))
    (List.length stack_after_attack);
  printf
    "Defender Swords priority: DA=%b DB=%b CD=%b | Strix suspected before blocks=%b | Seat_1 life=%d\n"
    got_swords_priority_in_da
    !saw_swords_in_db
    !saw_swords_in_cd
    !strix_suspected_before_blocks
    (Cr_engine.Inspect.life eng Seat_1);
  [%expect
    {|
    After declare attackers: phase=Declare_attackers stack_count=1
    Defender Swords priority: DA=true DB=true CD=true | Strix suspected before blocks=true | Seat_1 life=38
    |}]
;;

let%expect_test "Item 3: Kambal & Polluted Bonds drain only the triggering opponent; Niv-Mizzet tap drains all 3 for 1 and gains 1" =
  let pod = load_playgroup_pod () in
  (* 3a. Kambal: Seat_0 casts Night's Whisper (-2 life) -> Seat_1's Kambal drains ONLY Seat_0 for 2 -> 36/42/40/40 *)
  let eng = make_test_engine () in
  let _kambal = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Kambal, Consul of Allocation") in
  let nw = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Night's Whisper") in
  Cr_engine.Inspect.add_mana eng Seat_0 (Color B) 2;
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id nw.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun _ _ ->
       List.is_empty (Cr_engine.Inspect.stack_labels eng)
       && Phase.equal (Cr_engine.Inspect.phase eng) Precombat_main)
     : Engine_intf.Step_result.t);
  printf
    "Kambal after Seat_0 Night's Whisper: %d/%d/%d/%d\n"
    (Cr_engine.Inspect.life eng Seat_0)
    (Cr_engine.Inspect.life eng Seat_1)
    (Cr_engine.Inspect.life eng Seat_2)
    (Cr_engine.Inspect.life eng Seat_3);
  (* 3b. Polluted Bonds: Seat_0 plays Plains -> Seat_1's Polluted Bonds drains ONLY Seat_0 -> 38/42/40/40 *)
  let eng2 = make_test_engine () in
  let _pb = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_1 (find_pod_card pod "Polluted Bonds") in
  let pl = Cr_engine.Inspect.put_in_hand eng2 ~owner:Seat_0 (find_pod_card pod "Plains") in
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng2 with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Play_land { card_id; _ } -> Ids.Card_instance_id.equal card_id pl.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng2 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  ignore
    (pass_until_phase_or_prompt eng2 ~stop_on:(fun _ _ ->
       List.is_empty (Cr_engine.Inspect.stack_labels eng2))
     : Engine_intf.Step_result.t);
  printf
    "Polluted Bonds after Seat_0 Plains: %d/%d/%d/%d\n"
    (Cr_engine.Inspect.life eng2 Seat_0)
    (Cr_engine.Inspect.life eng2 Seat_1)
    (Cr_engine.Inspect.life eng2 Seat_2)
    (Cr_engine.Inspect.life eng2 Seat_3);
  (* 3c. Niv-Mizzet tap: each opponent loses 1, Seat_1 gains 1 (40->41), then Niv-Mizzet's own
     life-gain trigger pays 1 life (41->40) to draw 1 card -> lives 39/40/39/39, hand +1 *)
  let eng3 = make_test_engine () in
  let niv = Cr_engine.Inspect.put_on_battlefield eng3 ~owner:Seat_1 (find_pod_card pod "Niv-Mizzet, Ghost Counsel") in
  let niv_hand_before = List.length (Cr_engine.Inspect.hand eng3 Seat_1) in
  Cr_engine.Inspect.set_phase eng3 ~active:Seat_1 Precombat_main;
  (match Cr_engine.advance eng3 with
   | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id niv.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng3 Seat_1 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  (match pass_until_phase_or_prompt eng3 ~stop_on:(fun _ -> function
           | Priority _ -> false
           | _ -> true) with
   | Needs_decision { seat = Seat_1; prompt = Choose_options
         { options = [ "Decline"; "Pay 1 life and draw 1" ]; _ }; _ } -> ()
   | _ -> assert false);
  Cr_engine.apply_action eng3 Seat_1 (Choose_option_indices [ 1 ]) |> Result.ok_or_failwith;
  printf
    "Niv-Mizzet tap (Seat_1): %d/%d/%d/%d (Seat_1 hand +%d via Niv-Mizzet trigger)\n"
    (Cr_engine.Inspect.life eng3 Seat_0)
    (Cr_engine.Inspect.life eng3 Seat_1)
    (Cr_engine.Inspect.life eng3 Seat_2)
    (Cr_engine.Inspect.life eng3 Seat_3)
    (List.length (Cr_engine.Inspect.hand eng3 Seat_1) - niv_hand_before);
  [%expect
    {|
    Kambal after Seat_0 Night's Whisper: 36/42/40/40
    Polluted Bonds after Seat_0 Plains: 38/42/40/40
    Niv-Mizzet tap (Seat_1): 39/40/39/39 (Seat_1 hand +1 via Niv-Mizzet trigger)
    |}]
;;

let%expect_test "Item 4: CR 400.7 zone change clears Set_controller and MDFC copy_of" =
  let pod = load_playgroup_pod () in
  let eng = make_test_engine () in
  let _zedruu = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Zedruu the Greathearted") in
  let ring = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Sol Ring") in
  let rift = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Cyclonic Rift") in
  Cr_engine.Inspect.add_mana eng Seat_0 (Color U) 3;
  Cr_engine.Inspect.add_mana eng Seat_0 (Color R) 1;
  Cr_engine.Inspect.add_mana eng Seat_0 (Color W) 1;
  Cr_engine.Inspect.add_mana eng Seat_0 Colorless 2;
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  (* Step 1: Donate Sol Ring to Seat_1 via Zedruu *)
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_name; target = Some (Permanent tid); _ } ->
           String.is_substring card_name ~substring:"Zedruu"
           && Ids.Card_instance_id.equal tid ring.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun _ prompt ->
       match prompt with
       | Choose_options _ -> true
       | _ -> false)
     : Engine_intf.Step_result.t);
  Cr_engine.apply_action eng Seat_0 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  Cr_engine.Inspect.resolve_all_stack eng;
  let ctrl_after_donate =
    (Cr_engine.Inspect.evaluated_object eng ring.id |> Option.value_exn).controller
  in
  (* Step 2: Bounce Sol Ring with Cyclonic Rift (now controlled by Seat_1) *)
  (match
     pass_until_phase_or_prompt eng ~stop_on:(fun seat prompt ->
       Seat.equal seat Seat_0
       && match prompt with
          | Priority _ -> true
          | _ -> false)
   with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
           Ids.Card_instance_id.equal card_id rift.id
           && Ids.Card_instance_id.equal tid ring.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  (* Wait for Cyclonic Rift to resolve, then recast Sol Ring *)
  (match
     pass_until_phase_or_prompt eng ~stop_on:(fun seat prompt ->
       Seat.equal seat Seat_0
       && List.is_empty (Cr_engine.Inspect.stack_labels eng)
       && match prompt with
          | Priority _ -> true
          | _ -> false)
   with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id ring.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun _ _ ->
       List.is_empty (Cr_engine.Inspect.stack_labels eng))
     : Engine_intf.Step_result.t);
  let ctrl_after_recast =
    (Cr_engine.Inspect.evaluated_object eng ring.id |> Option.value_exn).controller
  in
  (* 4b. MDFC played as land -> bounced via Boomerang -> copy_of cleared -> recast as creature! *)
  let eng2 = make_test_engine () in
  Cr_engine.set_check_invariants eng2 true;
  let boggart = Cr_engine.Inspect.put_in_hand eng2 ~owner:Seat_0 (find_pod_card pod "Boggart Trawler") in
  let boomerang =
    Cr_engine.Inspect.put_in_hand
      eng2
      ~owner:Seat_0
      (mk_card ~colored:[ U; U ] ~types:[ Instant ] "Boomerang")
  in
  Cr_engine.Inspect.add_mana eng2 Seat_0 (Color U) 2;
  Cr_engine.Inspect.add_mana eng2 Seat_0 (Color B) 3;
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng2 with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Play_land { card_id; _ } -> Ids.Card_instance_id.equal card_id boggart.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng2 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  (* Complete Boggart Bog's as-entry payment choice before inspecting its face. *)
  Cr_engine.apply_action eng2 Seat_0 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  let is_land_on_bf =
    (Cr_engine.Inspect.evaluated_object eng2 boggart.id |> Option.value_exn)
    |> Evaluated_characteristics.is_land
  in
  (* Bounce Boggart Bog to hand via Boomerang *)
  (match
     pass_until_phase_or_prompt eng2 ~stop_on:(fun seat prompt ->
       Seat.equal seat Seat_0
       && List.is_empty (Cr_engine.Inspect.stack_labels eng2)
       && match prompt with
          | Priority _ -> true
          | _ -> false)
   with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
           Ids.Card_instance_id.equal card_id boomerang.id
           && Ids.Card_instance_id.equal tid boggart.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng2 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  (* Wait for Boomerang to resolve, check copy_of is cleared and zone is Hand, then cast Boggart Trawler as creature *)
  let copy_after_bounce = ref true in
  let zone_after_bounce = ref Zone.Battlefield in
  (match
     pass_until_phase_or_prompt eng2 ~stop_on:(fun seat prompt ->
       Seat.equal seat Seat_0
       && List.is_empty (Cr_engine.Inspect.stack_labels eng2)
       && match prompt with
          | Priority _ -> true
          | _ -> false)
   with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     copy_after_bounce := Option.is_some boggart.copy_of;
     zone_after_bounce := boggart.zone;
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id boggart.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng2 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  ignore
    (pass_until_phase_or_prompt eng2 ~stop_on:(fun _ _ ->
       List.is_empty (Cr_engine.Inspect.stack_labels eng2))
     : Engine_intf.Step_result.t);
  let is_creature_after_recast =
    (Cr_engine.Inspect.evaluated_object eng2 boggart.id |> Option.value_exn)
    |> Evaluated_characteristics.is_creature
  in
  printf
    "Sol Ring controller: after_donate=%s after_bounce_recast=%s\n"
    (Seat.to_string ctrl_after_donate)
    (Seat.to_string ctrl_after_recast);
  printf
    "MDFC Boggart Bog -> Boomerang -> recast: land_on_bf=%b after_bounce_zone=%s copy_of=%b recast_is_creature=%b\n"
    is_land_on_bf
    (Zone.to_string !zone_after_bounce)
    !copy_after_bounce
    is_creature_after_recast;
  [%expect
    {|
    Sol Ring controller: after_donate=Seat_1 after_bounce_recast=Seat_0
    MDFC Boggart Bog -> Boomerang -> recast: land_on_bf=true after_bounce_zone=hand copy_of=false recast_is_creature=true
    |}]
;;

let%expect_test "Item 5: CR 800.4a elimination returns donated permanent to owner and detaches Auras cleanly" =
  let pod = load_playgroup_pod () in
  let eng = make_test_engine () in
  let _zedruu = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Zedruu the Greathearted") in
  let ring = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Sol Ring") in
  let victim_cr = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Baleful Strix") in
  let aura = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_2 (find_pod_card pod "Darksteel Mutation") in
  Cr_engine.Inspect.attach_to eng ~attachment_id:aura.id ~target_id:victim_cr.id;
  (* Donate Seat_0's Sol Ring to Seat_1 via Zedruu *)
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
           && Ids.Card_instance_id.equal tid ring.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun _ prompt ->
       match prompt with
       | Choose_options _ -> true
       | _ -> false)
     : Engine_intf.Step_result.t);
  Cr_engine.apply_action eng Seat_0 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  Cr_engine.Inspect.resolve_all_stack eng;
  (* Now eliminate Seat_1 via SBA (life = 0) *)
  Cr_engine.Inspect.set_life eng Seat_1 0;
  Cr_engine.Inspect.run_sbas_and_flush_triggers eng;
  let ring_ev = Cr_engine.Inspect.evaluated_object eng ring.id |> Option.value_exn in
  printf
    "After Seat_1 dies: Sol Ring zone=%s controller=%s | Strix zone=%s | Aura zone=%s attached=%b\n"
    (Zone.to_string ring.zone)
    (Seat.to_string ring_ev.controller)
    (Zone.to_string victim_cr.zone)
    (Zone.to_string aura.zone)
    (Option.is_some aura.attached_to);
  [%expect
    {|
    After Seat_1 dies: Sol Ring zone=battlefield controller=Seat_0 | Strix zone=outside_game | Aura zone=graveyard attached=false
    |}]
;;

let%expect_test "Item 6: Target enumeration is untruncated — burn offers all 7 opposing creatures + all 4 players" =
  let pod = load_playgroup_pod () in
  let eng = make_test_engine () in
  for _ = 1 to 7 do
    ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Baleful Strix") : Cr_object.t)
  done;
  let shove = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Playful Shove") in
  Cr_engine.Inspect.add_mana eng Seat_0 (Color R) 2;
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  let shove_targets =
    match Cr_engine.advance eng with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      List.filter_map choices ~f:(function
        | Cast_spell { card_id; target; _ } when Ids.Card_instance_id.equal card_id shove.id ->
          target
        | _ -> None)
    | _ -> assert false
  in
  let creature_tgts =
    List.count shove_targets ~f:(function
      | Permanent _ -> true
      | _ -> false)
  in
  let player_tgts =
    List.count shove_targets ~f:(function
      | Player _ -> true
      | _ -> false)
  in
  let includes_self =
    List.exists shove_targets ~f:(function
      | Player Seat_0 -> true
      | _ -> false)
  in
  printf
    "Playful Shove targets with 7 opposing creatures: creatures=%d players=%d includes_self=%b\n"
    creature_tgts
    player_tgts
    includes_self;
  [%expect
    {|
    Playful Shove targets with 7 opposing creatures: creatures=7 players=4 includes_self=true
    |}]
;;

let%expect_test "Item 8: Lifelink assigns full power (5/5 blocked by 1/1 gains 5) and CR 506.4d blocked attacker stays blocked" =
  let pod = load_playgroup_pod () in
  (* 8a. 5/5 Lifelink Liesa blocked by 1/1 Baleful Strix -> Liesa deals 5 and Seat_0 gains 5 life (40 -> 45) *)
  let eng = make_test_engine () in
  let liesa = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Liesa, Shroud of Dusk") in
  let strix = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Baleful Strix") in
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.advance eng : Engine_intf.Step_result.t);
  Cr_engine.apply_action eng Seat_0 (Declare_attackers [ { attacker = liesa.id; defender = Seat_1 } ])
  |> Result.ok_or_failwith;
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun seat prompt ->
       Seat.equal seat Seat_1
       && match prompt with
          | Declare_blockers _ -> true
          | _ -> false)
     : Engine_intf.Step_result.t);
  Cr_engine.apply_action eng Seat_1 (Declare_blockers [ { blocker = strix.id; attacker = liesa.id } ])
  |> Result.ok_or_failwith;
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun _ _ ->
       Phase.equal (Cr_engine.Inspect.phase eng) End_combat)
     : Engine_intf.Step_result.t);
  printf
    "5/5 Lifelink Liesa blocked by 1/1 Strix: Seat_0 life=%d (expected 45) | Seat_1 life=%d\n"
    (Cr_engine.Inspect.life eng Seat_0)
    (Cr_engine.Inspect.life eng Seat_1);
  (* 8b. CR 506.4d: Attacker's blocker is exiled in Declare_blockers priority -> attacker remains blocked (0 dmg to Seat_1) *)
  let eng2 = make_test_engine () in
  let liesa2 = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_0 (find_pod_card pod "Liesa, Shroud of Dusk") in
  let strix2 = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_1 (find_pod_card pod "Baleful Strix") in
  let _plains2 = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_0 (find_pod_card pod "Plains") in
  let swords = Cr_engine.Inspect.put_in_hand eng2 ~owner:Seat_0 (find_pod_card pod "Swords to Plowshares") in
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.advance eng2 : Engine_intf.Step_result.t);
  Cr_engine.apply_action eng2 Seat_0 (Declare_attackers [ { attacker = liesa2.id; defender = Seat_1 } ])
  |> Result.ok_or_failwith;
  ignore
    (pass_until_phase_or_prompt eng2 ~stop_on:(fun seat prompt ->
       Seat.equal seat Seat_1
       && match prompt with
          | Declare_blockers _ -> true
          | _ -> false)
     : Engine_intf.Step_result.t);
  Cr_engine.apply_action eng2 Seat_1 (Declare_blockers [ { blocker = strix2.id; attacker = liesa2.id } ])
  |> Result.ok_or_failwith;
  (* In Declare_blockers priority, Seat_0 exiles Strix with Swords to Plowshares *)
  (match
     pass_until_phase_or_prompt eng2 ~stop_on:(fun seat prompt ->
       Seat.equal seat Seat_0
       && Phase.equal (Cr_engine.Inspect.phase eng2) Declare_blockers
       && match prompt with
          | Priority _ -> true
          | _ -> false)
   with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
           Ids.Card_instance_id.equal card_id swords.id
           && Ids.Card_instance_id.equal tid strix2.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng2 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  ignore
    (pass_until_phase_or_prompt eng2 ~stop_on:(fun _ _ ->
       Phase.equal (Cr_engine.Inspect.phase eng2) Postcombat_main)
     : Engine_intf.Step_result.t);
  (* Seat_1 gained 1 life from Swords on 1/1 Strix (=41) and took 0 from blocked Liesa! *)
  printf
    "CR 506.4d blocker exiled before damage: Seat_1 life=%d (expected 41, took 0 from blocked Liesa)\n"
    (Cr_engine.Inspect.life eng2 Seat_1);
  [%expect
    {|
    5/5 Lifelink Liesa blocked by 1/1 Strix: Seat_0 life=45 (expected 45) | Seat_1 life=40
    CR 506.4d blocker exiled before damage: Seat_1 life=41 (expected 41, took 0 from blocked Liesa)
    |}]
;;

let%expect_test "Items 9 & 10: Sign in Blood hits target player; Key to the City requires paying {2}" =
  let pod = load_playgroup_pod () in
  (* 9. Sign in Blood cast by Seat_1 targeting Seat_0 -> Seat_0 draws 2 & loses 2 *)
  let eng = make_test_engine () in
  let sib = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_1 (find_pod_card pod "Sign in Blood") in
  let s0_hand_before = List.length (Cr_engine.Inspect.hand eng Seat_0) in
  Cr_engine.Inspect.add_mana eng Seat_1 (Color B) 2;
  Cr_engine.Inspect.set_phase eng ~active:Seat_1 Precombat_main;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Player Seat_0); _ } ->
           Ids.Card_instance_id.equal card_id sib.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_1 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun _ _ ->
       List.is_empty (Cr_engine.Inspect.stack_labels eng))
     : Engine_intf.Step_result.t);
  printf
    "Sign in Blood (Seat_1 -> Seat_0): Seat_0 hand +%d | lives=%d/%d/%d/%d\n"
    (List.length (Cr_engine.Inspect.hand eng Seat_0) - s0_hand_before)
    (Cr_engine.Inspect.life eng Seat_0)
    (Cr_engine.Inspect.life eng Seat_1)
    (Cr_engine.Inspect.life eng Seat_2)
    (Cr_engine.Inspect.life eng Seat_3);
  (* 10a. Key to the City untapping with 0 mana draws 0 cards (+1 from normal Draw step only) *)
  let eng2 = make_test_engine () in
  let _key = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_0 ~tapped:true (find_pod_card pod "Key to the City") in
  let h0 = List.length (Cr_engine.Inspect.hand eng2 Seat_0) in
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_0 Untap;
  ignore
    (pass_until_phase_or_prompt eng2 ~stop_on:(fun _ _ ->
       Phase.equal (Cr_engine.Inspect.phase eng2) Precombat_main)
     : Engine_intf.Step_result.t);
  let drew_no_mana = List.length (Cr_engine.Inspect.hand eng2 Seat_0) - h0 - 1 in
  (* 10b. Key to the City untapping with 2 untapped Plains prompts; paying draws 1 (+1 Draw step) *)
  let eng3 = make_test_engine () in
  let _key3 = Cr_engine.Inspect.put_on_battlefield eng3 ~owner:Seat_0 ~tapped:true (find_pod_card pod "Key to the City") in
  let _p1 = Cr_engine.Inspect.put_on_battlefield eng3 ~owner:Seat_0 (find_pod_card pod "Plains") in
  let _p2 = Cr_engine.Inspect.put_on_battlefield eng3 ~owner:Seat_0 (find_pod_card pod "Plains") in
  let h3 = List.length (Cr_engine.Inspect.hand eng3 Seat_0) in
  Cr_engine.Inspect.set_phase eng3 ~active:Seat_0 Untap;
  let prompted = ref false in
  ignore
    (pass_until_phase_or_prompt eng3 ~stop_on:(fun _ prompt ->
       (match prompt with
        | Choose_options { header; _ } when String.is_substring header ~substring:"Key to the City" ->
          prompted := true
        | _ -> ());
       Phase.equal (Cr_engine.Inspect.phase eng3) Precombat_main)
     : Engine_intf.Step_result.t);
  let drew_with_pay = List.length (Cr_engine.Inspect.hand eng3 Seat_0) - h3 - 1 in
  printf
    "Key to the City untap: no_mana_draws=%d | with_2_mana_prompted=%b paid_draws=%d\n"
    drew_no_mana
    !prompted
    drew_with_pay;
  [%expect
    {|
    Sign in Blood (Seat_1 -> Seat_0): Seat_0 hand +2 | lives=38/40/40/40
    Key to the City untap: no_mana_draws=0 | with_2_mana_prompted=true paid_draws=1
    |}]
;;

let%expect_test "Item 11: Path to Exile only fetches true basic lands; effect/MDFC ETBs run full ETB pipeline" =
  let pod = load_playgroup_pod () in
  (* 11a. Path to Exile with Hallowed Fountain on top of library skips nonbasic and fetches true basic Plains *)
  let eng = make_test_engine () in
  let strix = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Baleful Strix") in
  let hf = Cr_engine.Inspect.put_on_top_of_library eng ~owner:Seat_1 (find_pod_card pod "Hallowed Fountain") in
  let path = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Path to Exile") in
  Cr_engine.Inspect.add_mana eng Seat_0 (Color W) 1;
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
           Ids.Card_instance_id.equal card_id path.id
           && Ids.Card_instance_id.equal tid strix.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  (match pass_until_phase_or_prompt eng ~stop_on:(fun _ -> function
           | Priority _ -> false
           | _ -> true) with
   | Needs_decision { seat = Seat_1; prompt = Choose_options { options = [ "Search"; "Decline" ]; _ }; _ } ->
     Cr_engine.apply_action eng Seat_1 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith
   | _ -> assert false);
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_1; prompt = Choose_options { header = "Search for a land"; _ }; _ } -> ()
   | _ -> assert false);
  Cr_engine.apply_action eng Seat_1 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  let seat1_bf_lands =
    Cr_engine.Inspect.battlefield eng
    |> List.filter ~f:(fun o ->
      Seat.equal o.controller Seat_1 && Card.Oracle_card.is_land (Cr_object.For_view.oracle o))
  in
  let fetched_names = List.map seat1_bf_lands ~f:(fun o -> Cr_object.physical_name o) in
  let all_tapped = List.for_all seat1_bf_lands ~f:(fun o -> o.tapped) in
  (* 11b. Playing MDFC Boggart Trawler as Boggart Bog triggers opponent's Polluted Bonds! *)
  let eng2 = make_test_engine () in
  let _pb = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_1 (find_pod_card pod "Polluted Bonds") in
  let bog = Cr_engine.Inspect.put_in_hand eng2 ~owner:Seat_0 (find_pod_card pod "Boggart Trawler") in
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng2 with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Play_land { card_id; _ } -> Ids.Card_instance_id.equal card_id bog.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng2 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  Cr_engine.apply_action eng2 Seat_0 (Choose_option_indices [ 1 ]) |> Result.ok_or_failwith;
  ignore
    (pass_until_phase_or_prompt eng2 ~stop_on:(fun _ _ ->
       List.is_empty (Cr_engine.Inspect.stack_labels eng2))
     : Engine_intf.Step_result.t);
  (* Seat_0 paid 3 life for bolt MDFC Boggart Bog (-3, MH3 #243) AND lost 2 to Polluted Bonds (-2) = 35; Seat_1 gained 2 = 42 *)
  printf
    "Path to Exile: Hallowed Fountain still in library=%b | fetched=%s tapped=%b\n"
    (Zone.equal hf.zone Library)
    (String.concat ~sep:"," fetched_names)
    all_tapped;
  printf
    "MDFC Boggart Bog ETB triggers Polluted Bonds: Seat_0=%d Seat_1=%d\n"
    (Cr_engine.Inspect.life eng2 Seat_0)
    (Cr_engine.Inspect.life eng2 Seat_1);
  [%expect
    {|
    Path to Exile: Hallowed Fountain still in library=true | fetched=Plains tapped=true
    MDFC Boggart Bog ETB triggers Polluted Bonds: Seat_0=35 Seat_1=42
    |}]
;;

let%expect_test "Item 12: Bloodchief Ascension checks >= 2 opponent life loss and fires on opponent graveyard entry" =
  let pod = load_playgroup_pod () in
  let eng = make_test_engine () in
  Cr_engine.set_check_invariants eng true;
  let bca = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Bloodchief Ascension") in
  (* End step with 0 life lost -> 0 quest counters *)
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Postcombat_main;
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun _ _ ->
       Phase.equal (Cr_engine.Inspect.phase eng) Cleanup
       || Seat.equal (Cr_engine.Inspect.active_seat eng) Seat_1)
     : Engine_intf.Step_result.t);
  let q_no_loss = Cr_object.counter_count bca Quest in
  (* Earn all 3 quest counters naturally via 3 turns where Seat_2 casts Night's Whisper (-2 life) -> end step adds 1 counter *)
  let earn_quest_counter () =
    let nw = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_2 (find_pod_card pod "Night's Whisper") in
    Cr_engine.Inspect.add_mana eng Seat_2 (Color B) 2;
    Cr_engine.Inspect.set_phase eng ~active:Seat_2 Precombat_main;
    (match Cr_engine.advance eng with
     | Needs_decision { seat = Seat_2; prompt = Priority choices; _ } ->
       let idx =
         find_choice_idx choices ~f:(function
           | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id nw.id
           | _ -> false)
         |> Option.value_exn
       in
       Cr_engine.apply_action eng Seat_2 (Choose_legal_index { index = idx; mana_constraint = None })
       |> Result.ok_or_failwith
     | _ -> assert false);
    ignore
      (pass_until_phase_or_prompt eng ~stop_on:(fun _ _ ->
         Seat.equal (Cr_engine.Inspect.active_seat eng) Seat_3)
       : Engine_intf.Step_result.t)
  in
  earn_quest_counter ();
  let q_after_1 = Cr_object.counter_count bca Quest in
  earn_quest_counter ();
  earn_quest_counter ();
  let q_after_3 = Cr_object.counter_count bca Quest in
  assert (List.is_empty (Cr_engine.Inspect.stack_labels eng));
  let s0_before = Cr_engine.Inspect.life eng Seat_0 in
  let s1_before = Cr_engine.Inspect.life eng Seat_1 in
  let s2_before = Cr_engine.Inspect.life eng Seat_2 in
  let s3_before = Cr_engine.Inspect.life eng Seat_3 in
  let opt_card = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_2 (find_pod_card pod "Opt") in
  Cr_engine.Inspect.add_mana eng Seat_2 (Color U) 1;
  Cr_engine.Inspect.set_phase eng ~active:Seat_2 Precombat_main;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_2; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id opt_card.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_2 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  (* Discard triggers resolved in cleanup. Finish Opt's scry and accept
     the trigger from Opt itself after the card reaches the graveyard. *)
  (match pass_until_phase_or_prompt eng ~stop_on:(fun _ -> function
     | Choose_options { header; _ } -> String.equal header "Bloodchief drain 2"
     | _ -> false) with
   | Needs_decision { seat = Seat_0; prompt = Choose_options { options = "Accept" :: _; _ }; _ } ->
     assert (Zone.equal opt_card.zone Graveyard);
     Cr_engine.apply_action eng Seat_0 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith
   | _ -> assert false);
  printf
    "Bloodchief quest counters (via real end steps): no_loss=%d after_1=%d after_3=%d\n"
    q_no_loss
    q_after_1
    q_after_3;
  printf
    "Bloodchief at 3 quest counters (Seat_2 Opt -> GY): deltas=%+d/%+d/%+d/%+d\n"
    (Cr_engine.Inspect.life eng Seat_0 - s0_before)
    (Cr_engine.Inspect.life eng Seat_1 - s1_before)
    (Cr_engine.Inspect.life eng Seat_2 - s2_before)
    (Cr_engine.Inspect.life eng Seat_3 - s3_before);
  [%expect
    {|
    Bloodchief quest counters (via real end steps): no_loss=0 after_1=1 after_3=3
    Bloodchief at 3 quest counters (Seat_2 Opt -> GY): deltas=+2/+0/-2/+0
    |}]
;;

let%expect_test "Item 15: Exquisite Blood + Sanguine Bond normal trigger resolution honors Teferi's Protection" =
  let pod = load_playgroup_pod () in
  let eng = make_test_engine () in
  let _eb = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Exquisite Blood") in
  let _sb = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Sanguine Bond") in
  let tp = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_2 (find_pod_card pod "Teferi's Protection") in
  let sw = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_1 (find_pod_card pod "Soul Warden") in
  let strix = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_1 (find_pod_card pod "Baleful Strix") in
  (* Seat_2 casts Teferi's Protection on Seat_2's turn *)
  Cr_engine.Inspect.add_mana eng Seat_2 (Color W) 3;
  Cr_engine.Inspect.set_phase eng ~active:Seat_2 Precombat_main;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_2; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id tp.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_2 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun _ _ ->
       List.is_empty (Cr_engine.Inspect.stack_labels eng))
     : Engine_intf.Step_result.t);
  (* Now Seat_1 puts Soul Warden + Baleful Strix on Seat_1's turn to trigger Exquisite+Sanguine loop! *)
  Cr_engine.Inspect.add_mana eng Seat_1 (Color W) 1;
  Cr_engine.Inspect.add_mana eng Seat_1 (Color U) 1;
  Cr_engine.Inspect.add_mana eng Seat_1 (Color B) 1;
  Cr_engine.Inspect.set_phase eng ~active:Seat_1 Precombat_main;
  let cast_card (c : Cr_object.t) =
    match
      pass_until_phase_or_prompt eng ~stop_on:(fun seat prompt ->
        Seat.equal seat Seat_1
        && List.is_empty (Cr_engine.Inspect.stack_labels eng)
        && match prompt with
           | Priority _ -> true
           | _ -> false)
    with
    | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
      let idx =
        find_choice_idx choices ~f:(function
          | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id c.id
          | _ -> false)
        |> Option.value_exn
      in
      Cr_engine.apply_action eng Seat_1 (Choose_legal_index { index = idx; mana_constraint = None })
      |> Result.ok_or_failwith
    | _ -> assert false
  in
  cast_card sw;
  cast_card strix;
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun _ prompt ->
       (match prompt with Priority _ -> true | _ -> false)
       && List.is_empty (Cr_engine.Inspect.stack_labels eng))
     : Engine_intf.Step_result.t);
  printf
    "Exquisite+Sanguine vs Seat_2 Teferi's Protection: alive=%b/%b/%b/%b | Seat_2 life=%d\n"
    (Cr_engine.Inspect.is_alive eng Seat_0)
    (Cr_engine.Inspect.is_alive eng Seat_1)
    (Cr_engine.Inspect.is_alive eng Seat_2)
    (Cr_engine.Inspect.is_alive eng Seat_3)
    (Cr_engine.Inspect.life eng Seat_2);
  [%expect
    {|
    Exquisite+Sanguine vs Seat_2 Teferi's Protection: alive=false/true/true/false | Seat_2 life=40
    |}]
;;

let%expect_test "Item 17: Player-chosen Toxic Deluge X, Zedruu recipient, Sanguine Bond target, and repeatable Greed" =
  let pod = load_playgroup_pod () in
  (* 17a. Toxic Deluge: player chooses X=5 -> pays 5 life + 2 life to Liesa's spell tax (40 -> 33) and kills 5/5 Liesa! *)
  let eng = make_test_engine () in
  let liesa = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Liesa, Shroud of Dusk") in
  let td = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Toxic Deluge") in
  Cr_engine.Inspect.add_mana eng Seat_0 (Color B) 3;
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id td.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_0; prompt = Choose_options { options; _ }; _ } ->
     let idx5 =
       List.findi options ~f:(fun _ o -> String.is_substring o ~substring:"X=5")
       |> Option.value_exn
       |> fst
     in
     Cr_engine.apply_action eng Seat_0 (Choose_option_indices [ idx5 ])
     |> Result.ok_or_failwith
   | _ -> assert false);
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun _ _ ->
       List.is_empty (Cr_engine.Inspect.stack_labels eng))
     : Engine_intf.Step_result.t);
  printf
    "Toxic Deluge X=5: Seat_0 life=%d | Liesa zone=%s\n"
    (Cr_engine.Inspect.life eng Seat_0)
    (Zone.to_string liesa.zone);
  (* 17b. Zedruu donates to chosen Seat_2 (index 1 in opponents [Seat_1; Seat_2; Seat_3]) *)
  let eng2 = make_test_engine () in
  let _z = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_0 (find_pod_card pod "Zedruu the Greathearted") in
  let gift = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_0 (find_pod_card pod "Sol Ring") in
  Cr_engine.Inspect.add_mana eng2 Seat_0 (Color U) 1;
  Cr_engine.Inspect.add_mana eng2 Seat_0 (Color R) 1;
  Cr_engine.Inspect.add_mana eng2 Seat_0 (Color W) 1;
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng2 with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_name; target = Some (Permanent tid); _ } ->
           String.is_substring card_name ~substring:"Zedruu"
           && Ids.Card_instance_id.equal tid gift.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng2 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  (match
     pass_until_phase_or_prompt eng2 ~stop_on:(fun _ prompt ->
       match prompt with
       | Choose_options _ -> true
       | _ -> false)
   with
   | Needs_decision { seat = Seat_0; prompt = Choose_options { options; _ }; _ } ->
     let idx_s2 =
       List.findi options ~f:(fun _ o -> String.equal o "Seat_2")
       |> Option.value_exn
       |> fst
     in
     Cr_engine.apply_action eng2 Seat_0 (Choose_option_indices [ idx_s2 ])
     |> Result.ok_or_failwith
   | _ -> assert false);
  Cr_engine.Inspect.resolve_all_stack eng2;
  printf
    "Zedruu player-chosen recipient: controller=%s\n"
    (Seat.to_string (Cr_engine.Inspect.evaluated_object eng2 gift.id |> Option.value_exn).controller);
  (* 17c. Greed can be activated twice in the same turn (no spurious once_per_turn cap) *)
  let eng3 = make_test_engine () in
  let greed = Cr_engine.Inspect.put_on_battlefield eng3 ~owner:Seat_0 (find_pod_card pod "Greed") in
  let h_before = List.length (Cr_engine.Inspect.hand eng3 Seat_0) in
  Cr_engine.Inspect.add_mana eng3 Seat_0 (Color B) 2;
  Cr_engine.Inspect.set_phase eng3 ~active:Seat_0 Precombat_main;
  for _ = 1 to 2 do
    match
      pass_until_phase_or_prompt eng3 ~stop_on:(fun seat prompt ->
        Seat.equal seat Seat_0
        && List.is_empty (Cr_engine.Inspect.stack_labels eng3)
        && match prompt with
           | Priority _ -> true
           | _ -> false)
    with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      let idx =
        find_choice_idx choices ~f:(function
          | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id greed.id
          | _ -> false)
        |> Option.value_exn
      in
      Cr_engine.apply_action eng3 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
      |> Result.ok_or_failwith
    | _ -> assert false
  done;
  ignore
    (pass_until_phase_or_prompt eng3 ~stop_on:(fun _ _ ->
       List.is_empty (Cr_engine.Inspect.stack_labels eng3))
     : Engine_intf.Step_result.t);
  printf
    "Greed activated twice in one turn: hand +%d | life=%d\n"
    (List.length (Cr_engine.Inspect.hand eng3 Seat_0) - h_before)
    (Cr_engine.Inspect.life eng3 Seat_0);
  (* 17d. Sanguine Bond trigger lets controller choose Seat_3 (instead of default Seat_1) *)
  let eng4 = make_test_engine () in
  let _sb4 = Cr_engine.Inspect.put_on_battlefield eng4 ~owner:Seat_0 (find_pod_card pod "Sanguine Bond") in
  let _sw4 = Cr_engine.Inspect.put_on_battlefield eng4 ~owner:Seat_0 (find_pod_card pod "Soul Warden") in
  let strix4 = Cr_engine.Inspect.put_in_hand eng4 ~owner:Seat_0 (find_pod_card pod "Baleful Strix") in
  Cr_engine.Inspect.add_mana eng4 Seat_0 (Color U) 1;
  Cr_engine.Inspect.add_mana eng4 Seat_0 (Color B) 1;
  Cr_engine.Inspect.set_phase eng4 ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng4 with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id strix4.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng4 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  (match
     pass_until_phase_or_prompt eng4 ~stop_on:(fun _ prompt ->
       match prompt with
       | Choose_options { header; _ } when String.is_substring header ~substring:"Sanguine Bond" -> true
       | _ -> false)
   with
   | Needs_decision { seat = Seat_0; prompt = Choose_options { options; _ }; _ } ->
     let idx_s3 =
       List.findi options ~f:(fun _ o -> String.is_substring o ~substring:"Seat_3")
       |> Option.value_exn
       |> fst
     in
     Cr_engine.apply_action eng4 Seat_0 (Choose_option_indices [ idx_s3 ])
     |> Result.ok_or_failwith
   | _ -> assert false);
  ignore
    (pass_until_phase_or_prompt eng4 ~stop_on:(fun _ _ ->
       List.is_empty (Cr_engine.Inspect.stack_labels eng4))
     : Engine_intf.Step_result.t);
  printf
    "Sanguine Bond player-chosen target Seat_3: lives=%d/%d/%d/%d\n"
    (Cr_engine.Inspect.life eng4 Seat_0)
    (Cr_engine.Inspect.life eng4 Seat_1)
    (Cr_engine.Inspect.life eng4 Seat_2)
    (Cr_engine.Inspect.life eng4 Seat_3);
  [%expect
    {|
    Toxic Deluge X=5: Seat_0 life=33 | Liesa zone=graveyard
    Zedruu player-chosen recipient: controller=Seat_2
    Greed activated twice in one turn: hand +2 | life=36
    Sanguine Bond player-chosen target Seat_3: lives=41/40/40/39
    |}]
;;

let%expect_test "Item 18: Goad via real Nelly Borca attack, Extort (Blind Obedience), and Tezzeret loyalty SBA via real cast/abilities" =
  let pod = load_playgroup_pod () in
  (* 18a. Goad applied via real Nelly Borca attack trigger (no direct field mutation!) *)
  let eng = make_test_engine () in
  let nelly = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Nelly Borca, Impulsive Accuser") in
  let liesa = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Liesa, Shroud of Dusk") in
  Cr_engine.Inspect.set_phase eng ~active:Seat_1 Declare_attackers;
  ignore (Cr_engine.advance eng : Engine_intf.Step_result.t);
  Cr_engine.apply_action eng Seat_1 (Declare_attackers [ { attacker = nelly.id; defender = Seat_2 } ])
  |> Result.ok_or_failwith;
  (* Resolve Nelly's attack trigger (suspects & goads Seat_0's Liesa!) and advance to Seat_0's Declare_attackers *)
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun seat prompt ->
       Seat.equal seat Seat_0
       && match prompt with
          | Declare_attackers _ -> true
          | _ -> false)
     : Engine_intf.Step_result.t);
  let empty_rejected = Result.is_error (Cr_engine.apply_action eng Seat_0 (Declare_attackers [])) in
  let goader_rejected =
    Result.is_error
      (Cr_engine.apply_action eng Seat_0 (Declare_attackers [ { attacker = liesa.id; defender = Seat_1 } ]))
  in
  let other_accepted =
    Result.is_ok
      (Cr_engine.apply_action eng Seat_0 (Declare_attackers [ { attacker = liesa.id; defender = Seat_2 } ]))
  in
  printf
    "Goad via Nelly Borca (CR 701.15b): empty_rejected=%b goader_rejected=%b other_accepted=%b\n"
    empty_rejected
    goader_rejected
    other_accepted;
  (* 18b. Extort (Blind Obedience): Seat_0 casts Opt with {U}{W}, pays Extort {W/B} -> opponents lose 1, Seat_0 gains 3 *)
  let eng2 = make_test_engine () in
  let _bo = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_0 (find_pod_card pod "Blind Obedience") in
  let opt_c = Cr_engine.Inspect.put_in_hand eng2 ~owner:Seat_0 (find_pod_card pod "Opt") in
  Cr_engine.Inspect.add_mana eng2 Seat_0 (Color U) 1;
  Cr_engine.Inspect.add_mana eng2 Seat_0 (Color W) 1;
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng2 with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id opt_c.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng2 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  let saw_extort = ref false in
  ignore
    (pass_until_phase_or_prompt eng2 ~stop_on:(fun _ prompt ->
       (match prompt with
        | Choose_options { header; _ } when String.is_substring header ~substring:"Extort" ->
          saw_extort := true
        | _ -> ());
       List.is_empty (Cr_engine.Inspect.stack_labels eng2) && !saw_extort)
     : Engine_intf.Step_result.t);
  printf
    "Extort (Blind Obedience): prompted=%b | lives=%d/%d/%d/%d\n"
    !saw_extort
    (Cr_engine.Inspect.life eng2 Seat_0)
    (Cr_engine.Inspect.life eng2 Seat_1)
    (Cr_engine.Inspect.life eng2 Seat_2)
    (Cr_engine.Inspect.life eng2 Seat_3);
  (* 18c. Planeswalker Loyalty SBA (CR 704.5i) driven entirely by casting Tezzeret (ETB 5 loyalty)
     and activating real loyalty abilities (-3 -> 2, +2 -> 4, -3 -> 1, +2 -> 3, -3 -> 0 -> GY!).
     Also verifies Tezzeret +2 does NOT count itself as an artifact (0 artifacts -> 0 damage!). *)
  let eng3 = make_test_engine () in
  let _ring_gy = Cr_engine.Inspect.put_in_graveyard eng3 ~owner:Seat_0 (find_pod_card pod "Sol Ring") in
  let _ring_gy2 = Cr_engine.Inspect.put_in_graveyard eng3 ~owner:Seat_0 (find_pod_card pod "Sol Ring") in
  let _ring_gy3 = Cr_engine.Inspect.put_in_graveyard eng3 ~owner:Seat_0 (find_pod_card pod "Sol Ring") in
  let tezz = Cr_engine.Inspect.put_in_hand eng3 ~owner:Seat_0 (find_pod_card pod "Tezzeret, Master of the Bridge") in
  Cr_engine.Inspect.add_mana eng3 Seat_0 (Color U) 2;
  Cr_engine.Inspect.add_mana eng3 Seat_0 (Color B) 2;
  Cr_engine.Inspect.add_mana eng3 Seat_0 Colorless 2;
  Cr_engine.Inspect.set_phase eng3 ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng3 with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id tezz.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng3 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  ignore
    (pass_until_phase_or_prompt eng3 ~stop_on:(fun _ _ ->
       List.is_empty (Cr_engine.Inspect.stack_labels eng3))
     : Engine_intf.Step_result.t);
  let loy_etb = Cr_object.counter_count tezz Loyalty in
  let act_tezz substr =
    ignore
      (pass_until_phase_or_prompt eng3 ~stop_on:(fun seat prompt ->
         Seat.equal seat Seat_0
         && Phase.equal (Cr_engine.Inspect.phase eng3) Precombat_main
         && List.is_empty (Cr_engine.Inspect.stack_labels eng3)
         && match prompt with
            | Priority _ -> true
            | _ -> false)
       : Engine_intf.Step_result.t);
    match Cr_engine.advance eng3 with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      let idx =
        find_choice_idx choices ~f:(function
          | Cast_spell { card_id; card_name; _ } ->
            Ids.Card_instance_id.equal card_id tezz.id
            && String.is_substring card_name ~substring:substr
          | _ -> false)
        |> Option.value_exn
      in
      Cr_engine.apply_action eng3 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
      |> Result.ok_or_failwith;
      ignore
        (pass_until_phase_or_prompt eng3 ~stop_on:(fun _ _ ->
           List.is_empty (Cr_engine.Inspect.stack_labels eng3))
         : Engine_intf.Step_result.t)
    | _ -> assert false
  in
  let next_s0_turn () =
    ignore
      (pass_until_phase_or_prompt eng3 ~stop_on:(fun _ _ ->
         Seat.equal (Cr_engine.Inspect.active_seat eng3) Seat_1)
       : Engine_intf.Step_result.t);
    ignore
      (pass_until_phase_or_prompt eng3 ~stop_on:(fun seat prompt ->
         Seat.equal seat Seat_0
         && Phase.equal (Cr_engine.Inspect.phase eng3) Precombat_main
         && match prompt with
            | Priority _ -> true
            | _ -> false)
       : Engine_intf.Step_result.t)
  in
  act_tezz "-3"; (* 5 -> 2 *)
  next_s0_turn ();
  let s1_life_before_plus2 = Cr_engine.Inspect.life eng3 Seat_1 in
  act_tezz "+2"; (* 2 -> 4; 0 artifacts on BF so Seat_1 takes 0 *)
  let s1_dmg_from_self_only = s1_life_before_plus2 - Cr_engine.Inspect.life eng3 Seat_1 in
  next_s0_turn ();
  act_tezz "-3"; (* 4 -> 1 *)
  next_s0_turn ();
  act_tezz "+2"; (* 1 -> 3 *)
  next_s0_turn ();
  let zone_at_3 = tezz.zone in
  act_tezz "-3"; (* 3 -> 0 -> SBA puts Tezzeret in GY! *)
  let zone_at_0 = tezz.zone in
  printf
    "Tezzeret loyalty SBA (real cast/abilities): etb=%d self_art_dmg=%d at_3=%s at_0=%s\n"
    loy_etb
    s1_dmg_from_self_only
    (Zone.to_string zone_at_3)
    (Zone.to_string zone_at_0);
  [%expect
    {|
    Goad via Nelly Borca (CR 701.15b): empty_rejected=true goader_rejected=true other_accepted=true
    Extort (Blind Obedience): prompted=true | lives=43/39/39/39
    Tezzeret loyalty SBA (real cast/abilities): etb=5 self_art_dmg=0 at_3=battlefield at_0=graveyard
    |}]
;;

let%expect_test "Item 14: Otawara channel cost reduction accepted + randomized combat & priority property test has 0 rejections" =
  let pod = load_playgroup_pod () in
  (* 14a. Otawara channel with 1 legendary creature costs {2}{U}, offered and accepted *)
  let eng = make_test_engine () in
  let _leg = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Ghyrson Starn, Kelermorph") in
  let target_ring = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Sol Ring") in
  let ota = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Otawara, Soaring City") in
  Cr_engine.Inspect.add_mana eng Seat_0 (Color U) 1;
  Cr_engine.Inspect.add_mana eng Seat_0 Colorless 2;
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  let otawara_ok =
    match Cr_engine.advance eng with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      let idx =
        find_choice_idx choices ~f:(function
          | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
            Ids.Card_instance_id.equal card_id ota.id
            && Ids.Card_instance_id.equal tid target_ring.id
          | _ -> false)
        |> Option.value_exn
      in
      Result.is_ok
        (Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None }))
    | _ -> false
  in
  (* 14b. Randomized legal-action property test over 10 full seeds with RANDOM ATTACKS AND RANDOM BLOCKS:
     EVERY offered Priority action MUST succeed, and winners are reported separately from turn-cap draws! *)
  let total_priority_actions = ref 0 in
  let rejected_priority_actions = ref 0 in
  let winner_games = ref 0 in
  let turn_cap_draws = ref 0 in
  let attacks_declared = ref 0 in
  let blocks_declared = ref 0 in
  for seed = 9001 to 9010 do
    let rng = Splittable_random.of_int seed in
    let g =
      Cr_engine.create
        ~game_id:(Ids.Game_id.of_int seed)
        ~seed
        ~max_turns:40
        ~enable_talk:false
        ~decks:pod
        ()
      |> Result.ok_or_failwith
    in
    let steps = ref 0 in
    let rec play () =
      incr steps;
      if !steps > 12000
      then ()
      else (
        match Cr_engine.advance g with
        | Finished (Winner _) -> incr winner_games
        | Finished (Draw_turn_limit _) -> incr turn_cap_draws
        | Finished (Draw_loop_detected _) -> failwithf "Unexpected loop on seed %d" seed ()
        | Needs_talk _ -> play ()
        | Needs_decision { seat; prompt; _ } ->
          (match prompt with
           | Priority choices ->
             incr total_priority_actions;
             let idx = Splittable_random.int rng ~lo:0 ~hi:(List.length choices - 1) in
             (match
                Cr_engine.apply_action g seat (Choose_legal_index { index = idx; mana_constraint = None })
              with
              | Ok () -> ()
              | Error err ->
                incr rejected_priority_actions;
                printf "REJECTED offered priority action (seed=%d): %s\n" seed err)
           | Declare_attackers { eligible_attackers; legal_defenders } ->
             let atk_res =
               match legal_defenders with
               | [] -> Cr_engine.apply_action g seat (Declare_attackers [])
               | _ ->
                 (* Randomly attack with ~60% of eligible attackers to random legal defenders *)
                 let rand_attacks =
                   List.filter_map eligible_attackers ~f:(fun attacker ->
                     if Splittable_random.int rng ~lo:0 ~hi:9 < 6
                     then (
                       let defender =
                         List.nth_exn
                           legal_defenders
                           (Splittable_random.int rng ~lo:0 ~hi:(List.length legal_defenders - 1))
                       in
                       Some ({ attacker; defender } : Action.Attack_assignment.t))
                     else None)
                 in
                 (match Cr_engine.apply_action g seat (Declare_attackers rand_attacks) with
                  | Ok () ->
                    if not (List.is_empty rand_attacks) then incr attacks_declared;
                    Ok ()
                  | Error _ ->
                    (* Empty may also be illegal if a creature must attack. *)
                    Cr_engine.apply_action g seat (Declare_attackers []))
             in
             (match atk_res with
              | Ok () -> ()
              | Error _ ->
                Cr_engine.apply_action g seat (Cr_engine.fallback_action g prompt)
                |> Result.ok_or_failwith)
           | Declare_blockers { incoming_attackers; eligible_blockers } ->
             (* Randomly attempt legal blocks (~50% of eligible blockers); use the legal compulsory block plan if illegal (e.g. Menace/Flying) *)
             let rand_blocks =
               if List.is_empty incoming_attackers
               then []
               else
                 List.filter_map eligible_blockers ~f:(fun blocker ->
                   if Splittable_random.bool rng
                   then (
                     let attacker =
                       List.nth_exn
                         incoming_attackers
                         (Splittable_random.int rng ~lo:0 ~hi:(List.length incoming_attackers - 1))
                     in
                     Some ({ blocker; attacker } : Action.Block_assignment.t))
                   else None)
             in
             (match Cr_engine.apply_action g seat (Declare_blockers rand_blocks) with
              | Ok () ->
                if not (List.is_empty rand_blocks) then incr blocks_declared
              | Error _ ->
                Cr_engine.apply_action g seat (Cr_engine.fallback_action g prompt) |> Result.ok_or_failwith)
           | Choose_options { min_choices; max_choices; options; _ } ->
             let k =
               Int.min
                 (List.length options)
                 (Splittable_random.int rng ~lo:min_choices ~hi:max_choices)
             in
             let idxs = List.init k ~f:Fn.id in
             Cr_engine.apply_action g seat (Choose_option_indices idxs) |> Result.ok_or_failwith);
          play ())
    in
    play ()
  done;
  printf
    "Otawara reduced channel=%b | Random combat+priority (10 seeds): actions>100=%b attacks>0=%b blocks>0=%b rejected_priority=%d winners=%d turn_cap_draws=%d\n"
    otawara_ok
    (!total_priority_actions > 100)
    (!attacks_declared > 0)
    (!blocks_declared > 0)
    !rejected_priority_actions
    !winner_games
    !turn_cap_draws;
  [%expect
    {| Otawara reduced channel=true | Random combat+priority (10 seeds): actions>100=true attacks>0=true blocks>0=true rejected_priority=0 winners=10 turn_cap_draws=0 |}]
;;

(* ========================================================================= *)
(*  16. Review 2 Regressions: Goad+Tax Loop, CR 800.4a Multi-Zone,           *)
(*      First-Strike Priority, Goad Expiration, Lossless Cache, SBA CR 704.5p*)
(* ========================================================================= *)

let%expect_test "Review 2 Item 1: Match_runner + Heuristic_agent with goaded creature + Propaganda terminates cleanly" =
  let pod = load_playgroup_pod () in
  (* Construct a deterministic scenario: Seat_0 has a goaded 4/4 and 0 mana,
     Seat_2 has Propaganda and is Seat_0's top threat (highest life + creature).
     Verify both explicit fallback after three attempts and a full Match_runner game with Nelly + Propaganda terminate! *)
  let eng = make_test_engine ~decks:pod () in
  let nelly = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Nelly Borca, Impulsive Accuser") in
  let _goaded = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Urabrask") in
  let _prop2 = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_2 (find_pod_card pod "Propaganda") in
  let _prop3 = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_3 (find_pod_card pod "Propaganda") in
  let _prop1 = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Propaganda") in
  Cr_engine.Inspect.add_mana eng Seat_1 Colorless 2;
  Cr_engine.Inspect.set_phase eng ~active:Seat_1 Declare_attackers;
  ignore (Cr_engine.advance eng : Engine_intf.Step_result.t);
  Cr_engine.apply_action eng Seat_1 (Declare_attackers [ { attacker = nelly.id; defender = Seat_2 } ])
  |> Result.ok_or_failwith;
  (* Advance to Seat_0's Declare_attackers with Urabrask goaded by Seat_1 and Propaganda on EVERY opponent *)
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun seat prompt ->
       Seat.equal seat Seat_0
       && match prompt with
          | Declare_attackers _ -> true
          | _ -> false)
     : Engine_intf.Step_result.t);
  (* CR 508.1d: Because EVERY opponent has Propaganda and Seat_0 has 0 mana, Declare_attackers [] is immediately legal! *)
  let all_taxed_empty_ok = Result.is_ok (Cr_engine.apply_action eng Seat_0 (Declare_attackers [])) in
  (* Now the exact reviewer hang scenario: ONLY Seat_2 has Propaganda AND Seat_2 is the heuristic's top threat
     (55 life), Seat_3 is untaxed, Seat_0 has a goaded 4/4 and 0 mana. Drive REAL Heuristic_agent with
     Match_runner's retry (max_retries=2) + explicit fallback loop — MUST resolve in 1 cycle! *)
  let eng2 = make_test_engine ~decks:pod () in
  let nelly2 = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_1 (find_pod_card pod "Nelly Borca, Impulsive Accuser") in
  let _goaded2 = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_0 (find_pod_card pod "Urabrask") in
  let _prop2b = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_2 (find_pod_card pod "Propaganda") in
  Cr_engine.Inspect.set_life eng2 Seat_2 55;
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_1 Declare_attackers;
  ignore (Cr_engine.advance eng2 : Engine_intf.Step_result.t);
  Cr_engine.apply_action eng2 Seat_1 (Declare_attackers [ { attacker = nelly2.id; defender = Seat_3 } ])
  |> Result.ok_or_failwith;
  let heuristic_cycles =
    Async.Thread_safe.block_on_async_exn (fun () ->
      let open Async in
      let agent0 = Heuristic_agent.create ~persona:Aggro_police () in
      ignore
        (pass_until_phase_or_prompt eng2 ~stop_on:(fun seat prompt ->
           Seat.equal seat Seat_0
           && match prompt with
              | Declare_attackers _ -> true
              | _ -> false)
         : Engine_intf.Step_result.t);
      let cycles = ref 0 in
      let rec drive () =
        match Cr_engine.advance eng2 with
        | Needs_decision { seat = Seat_0; prompt = Declare_attackers _ as prompt; _ } ->
          incr cycles;
          if !cycles > 5 then failwith "Infinite loop in goad+Propaganda Declare_attackers!";
          let view = Cr_engine.project_for_seat eng2 Seat_0 in
          let rec attempt retries_left feedback =
            let%bind action, _ =
              agent0.decide
                ~view
                ~prompt
                ~decision_id:(Ids.Decision_id.of_int 1)
                ~tier:Tier_2_strategic
                ~retry_error:feedback
            in
            match Cr_engine.apply_action eng2 Seat_0 action with
            | Ok () -> return ()
            | Error err ->
              if retries_left > 0
              then attempt (retries_left - 1) (Some err)
              else (
                Cr_engine.apply_action eng2 Seat_0 (Cr_engine.fallback_action eng2 prompt)
                |> Result.ok_or_failwith;
                return ())
          in
          let%bind () = attempt 2 None in
          drive ()
        | _ -> return !cycles
      in
      drive ())
  in
  (* Also drive a full Match_runner.Make (Cr_engine) game with Heuristic_agent *)
  let runner_finished =
    Async.Thread_safe.block_on_async_exn (fun () ->
      let open Async in
      let agents =
        [ Seat.Seat_0, Heuristic_agent.create ~persona:Aggro_police ()
        ; Seat.Seat_1, Heuristic_agent.create ~persona:Politician ()
        ; Seat.Seat_2, Heuristic_agent.create ~persona:Stack_watcher ()
        ; Seat.Seat_3, Heuristic_agent.create ~persona:Ramp_value ()
        ]
      in
      let%map res =
        Cr_match_runner.run_game
          ~game_id:(Ids.Game_id.of_int 7777)
          ~seed:7777
          ~max_turns:35
          ~enable_talk:false
          ~decks:pod
          ~agents
          ()
      in
      Result.is_ok res)
  in
  printf
    "Goad+Propaganda: all_taxed_empty_ok=%b | heuristic_declare_cycles=%d | Match_runner_ok=%b\n"
    all_taxed_empty_ok
    heuristic_cycles
    runner_finished;
  [%expect
    {|
    Goad+Propaganda: all_taxed_empty_ok=true | heuristic_declare_cycles=1 | Match_runner_ok=true
    |}]
;;

let%expect_test "Review 2 Items 4 & 6: Dead player's Grasp-exiled permanent never returns, direct-control permanent exiled, and goad survives goader death" =
  let pod = load_playgroup_pod () in
  (* 4a. Grasp of Fate exiles Seat_1's Lunar Convocation; Seat_1 dies; Grasp is bounced -> Lunar Convocation stays Outside_game *)
  let eng = make_test_engine () in
  let lunar = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Lunar Convocation") in
  let grasp = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Grasp of Fate") in
  let boom =
    Cr_engine.Inspect.put_in_hand
      eng
      ~owner:Seat_0
      (mk_card ~colored:[ U; U ] ~types:[ Instant ] "Boomerang")
  in
  Cr_engine.Inspect.add_mana eng Seat_0 (Color W) 3;
  Cr_engine.Inspect.add_mana eng Seat_0 (Color U) 2;
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id grasp.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun _ _ ->
       List.is_empty (Cr_engine.Inspect.stack_labels eng))
     : Engine_intf.Step_result.t);
  let lunar_zone_exiled = lunar.zone in
  (* Eliminate Seat_1 *)
  Cr_engine.Inspect.set_life eng Seat_1 0;
  Cr_engine.Inspect.run_sbas_and_flush_triggers eng;
  let lunar_zone_after_death = lunar.zone in
  (* Bounce Grasp of Fate with Boomerang *)
  (match
     pass_until_phase_or_prompt eng ~stop_on:(fun seat prompt ->
       Seat.equal seat Seat_0
       && List.is_empty (Cr_engine.Inspect.stack_labels eng)
       && match prompt with
          | Priority _ -> true
          | _ -> false)
   with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
           Ids.Card_instance_id.equal card_id boom.id
           && Ids.Card_instance_id.equal tid grasp.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun _ _ ->
       List.is_empty (Cr_engine.Inspect.stack_labels eng))
     : Engine_intf.Step_result.t);
  let lunar_zone_after_bounce = lunar.zone in
  let lunar_on_bf =
    List.exists (Cr_engine.Inspect.battlefield eng) ~f:(fun o ->
      Ids.Card_instance_id.equal o.id lunar.id)
  in
  (* 4b. Pendant of Prosperity enters directly under Seat_1's control -> when Seat_1 dies, CR 800.4a exiles it! *)
  let eng2 = make_test_engine () in
  let pend = Cr_engine.Inspect.put_in_hand eng2 ~owner:Seat_0 (find_pod_card pod "Pendant of Prosperity") in
  Cr_engine.Inspect.add_mana eng2 Seat_0 Colorless 3;
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng2 with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id pend.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng2 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  (match pass_until_phase_or_prompt eng2 ~stop_on:(fun _ -> function
           | Priority _ -> false
           | _ -> true) with
   | Needs_decision { seat = Seat_0; prompt = Choose_options { header = "Choose the entering permanent's controller"; _ }; _ } -> ()
   | _ -> assert false);
  Cr_engine.apply_action eng2 Seat_0 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  let pend_ctrl_before = pend.controller in
  Cr_engine.Inspect.set_life eng2 Seat_1 0;
  Cr_engine.Inspect.run_sbas_and_flush_triggers eng2;
  let pend_zone_after = pend.zone in
  (* 6. CR 800.4m. Goad persists until the departed goader's next turn. *)
  let eng3 = make_test_engine () in
  Cr_engine.set_check_invariants eng3 true;
  let nelly = Cr_engine.Inspect.put_on_battlefield eng3 ~owner:Seat_1 (find_pod_card pod "Nelly Borca, Impulsive Accuser") in
  let liesa = Cr_engine.Inspect.put_on_battlefield eng3 ~owner:Seat_0 (find_pod_card pod "Liesa, Shroud of Dusk") in
  Cr_engine.Inspect.set_phase eng3 ~active:Seat_1 Declare_attackers;
  ignore (Cr_engine.advance eng3 : Engine_intf.Step_result.t);
  Cr_engine.apply_action eng3 Seat_1 (Declare_attackers [ { attacker = nelly.id; defender = Seat_2 } ])
  |> Result.ok_or_failwith;
  (match Cr_engine.advance eng3 with
   | Needs_decision { seat = Seat_1; prompt = Choose_options { options; _ }; _ } ->
     let index = List.findi_exn options ~f:(fun _ s -> String.is_prefix s ~prefix:"Liesa") |> fst in
     Cr_engine.apply_action eng3 Seat_1 (Choose_option_indices [ index ]) |> Result.ok_or_failwith
   | _ -> assert false);
  Cr_engine.Inspect.resolve_all_stack eng3;
  assert (Set.equal liesa.goaded_by (Seat.Set.singleton Seat_1));
  Cr_engine.Inspect.set_life eng3 Seat_1 0;
  Cr_engine.Inspect.run_sbas_and_flush_triggers eng3;
  Cr_engine.Inspect.set_phase eng3 ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.advance eng3 : Engine_intf.Step_result.t);
  let can_pass_attack_after_goader_dies =
    Result.is_ok (Cr_engine.apply_action eng3 Seat_0 (Declare_attackers []))
  in
  printf
    "Grasp+DeadOwner: exiled=%s after_death=%s after_bounce=%s on_bf=%b\n"
    (Zone.to_string lunar_zone_exiled)
    (Zone.to_string lunar_zone_after_death)
    (Zone.to_string lunar_zone_after_bounce)
    lunar_on_bf;
  printf
    "Direct-control Pendant (CR 800.4a): ctrl_before=%s zone_after_ctrl_dies=%s\n"
    (Seat.to_string pend_ctrl_before)
    (Zone.to_string pend_zone_after);
  printf
    "Goad survives goader death: empty_attack_accepted=%b\n"
    can_pass_attack_after_goader_dies;
  [%expect
    {|
    Grasp+DeadOwner: exiled=exile after_death=outside_game after_bounce=outside_game on_bf=false
    Direct-control Pendant (CR 800.4a): ctrl_before=Seat_1 zone_after_ctrl_dies=exile
    Goad survives goader death: empty_attack_accepted=false
    |}]
;;

let%expect_test "Review 2 Item 5: CR 510.4 priority window between First-Strike damage and Regular damage" =
  let pod = load_playgroup_pod () in
  let eng = make_test_engine () in
  (* Seat_0 attacks Seat_1 with Urabrask (4/4 First Strike) and Boggart Trawler (3/1 regular).
     Seat_1 holds Plains + Swords to Plowshares and waits until AFTER first-strike damage
     (Seat_1 at 36 life) to exile Boggart Trawler BEFORE regular combat damage! *)
  let urabrask = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Urabrask") in
  let trawler = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Boggart Trawler") in
  let _pl = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Plains") in
  let swords = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_1 (find_pod_card pod "Swords to Plowshares") in
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.advance eng : Engine_intf.Step_result.t);
  Cr_engine.apply_action
    eng
    Seat_0
    (Declare_attackers
       [ { attacker = urabrask.id; defender = Seat_1 }
       ; { attacker = trawler.id; defender = Seat_1 }
       ])
  |> Result.ok_or_failwith;
  (* Pass through Declare_attackers and Declare_blockers; stop at Seat_1's FIRST Combat_damage priority! *)
  let life_at_fs_window = ref (-1) in
  (match
     pass_until_phase_or_prompt eng ~stop_on:(fun seat prompt ->
       Seat.equal seat Seat_1
       && Phase.equal (Cr_engine.Inspect.phase eng) Combat_damage
       && match prompt with
          | Priority _ -> true
          | _ -> false)
   with
   | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
     life_at_fs_window := Cr_engine.Inspect.life eng Seat_1;
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
           Ids.Card_instance_id.equal card_id swords.id
           && Ids.Card_instance_id.equal tid trawler.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_1 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun _ _ ->
       Phase.equal (Cr_engine.Inspect.phase eng) Postcombat_main)
     : Engine_intf.Step_result.t);
  (* Seat_1 took 4 from Urabrask (40 -> 36) in first-strike step, then exiled 3/1 Boggart Trawler
     before regular damage -> Seat_1 took 0 from Boggart Trawler (stays 36), Seat_0 gained 3 (43)! *)
  printf
    "CR 510.4 between FS and regular damage: Seat_1_at_fs_window=%d Seat_1_final=%d Seat_0_final=%d trawler=%s\n"
    !life_at_fs_window
    (Cr_engine.Inspect.life eng Seat_1)
    (Cr_engine.Inspect.life eng Seat_0)
    (Zone.to_string trawler.zone);
  [%expect
    {|
    CR 510.4 between FS and regular damage: Seat_1_at_fs_window=36 Seat_1_final=36 Seat_0_final=43 trawler=exile
    |}]
;;

let%expect_test "Review 2 Items 7 & 10: Lossless eval_cache invalidates on -17 life/+1 card; SBA unattaches Equipment that loses subtype" =
  let pod = load_playgroup_pod () in
  (* 7. Psychosis Crawler + Elenda: lose 17 life and add 1 card in one step (same life + 17*hand!) *)
  let eng = make_test_engine () in
  let crawler = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Psychosis Crawler") in
  let elenda = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Elenda, Saint of Dusk") in
  Cr_engine.Inspect.set_life eng Seat_0 57;
  let c1 = Cr_engine.Inspect.evaluated_object eng crawler.id |> Option.value_exn in
  let e1 = Cr_engine.Inspect.evaluated_object eng elenda.id |> Option.value_exn in
  let pt1 = Evaluated_characteristics.effective_power c1, Evaluated_characteristics.effective_power e1 in
  let menace1 = Evaluated_characteristics.has_keyword e1 Menace in
  (* Lose 17 life (57 -> 40) AND add 1 card to hand (7 -> 8): old linear hash (life + 17*hand) collided! *)
  Cr_engine.Inspect.set_life eng Seat_0 40;
  ignore (Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Plains") : Cr_object.t);
  let c2 = Cr_engine.Inspect.evaluated_object eng crawler.id |> Option.value_exn in
  let e2 = Cr_engine.Inspect.evaluated_object eng elenda.id |> Option.value_exn in
  let pt2 = Evaluated_characteristics.effective_power c2, Evaluated_characteristics.effective_power e2 in
  let menace2 = Evaluated_characteristics.has_keyword e2 Menace in
  (* 10. An attached Reality Chip stops being a creature (CR 702.151b).
     Animate it after attachment to make it a creature again (CR 613.7e).
     It must end up unattached under CR 704.5p even if Darksteel Mutation
     then removes the Equipment subtype. *)
  let eng2 = make_test_engine () in
  Cr_engine.set_check_invariants eng2 true;
  let chip = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_0 (find_pod_card pod "The Reality Chip") in
  let bear = Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_0 (find_pod_card pod "Baleful Strix") in
  let mut = Cr_engine.Inspect.put_in_hand eng2 ~owner:Seat_1 (find_pod_card pod "Darksteel Mutation") in
  Cr_engine.Inspect.attach_to eng2 ~attachment_id:chip.id ~target_id:bear.id;
  Cr_engine.Inspect.add_continuous_effect eng2
    { id = 80031; source_id = None; source_controller = Seat_0
    ; timestamp = Cr_object.layer_timestamp chip + 1; duration = Until_end_of_turn
    ; filter = Specific chip.id; modification = Add_type Creature; from_static_ability = false
    };
  Cr_engine.Inspect.add_mana eng2 Seat_1 (Color W) 2;
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_1 Precombat_main;
  (match Cr_engine.advance eng2 with
   | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
           Ids.Card_instance_id.equal card_id mut.id
           && Ids.Card_instance_id.equal tid chip.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng2 Seat_1 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  ignore
    (pass_until_phase_or_prompt eng2 ~stop_on:(fun _ _ ->
       List.is_empty (Cr_engine.Inspect.stack_labels eng2))
     : Engine_intf.Step_result.t);
  printf
    "Lossless eval_cache: before=(crawler=%d,elenda=%d,menace=%b) after_-17life_+1card=(crawler=%d,elenda=%d,menace=%b)\n"
    (fst pt1)
    (snd pt1)
    menace1
    (fst pt2)
    (snd pt2)
    menace2;
  printf
    "CR 704.5p removed-subtype Equipment unattached: attached=%b\n"
    (Option.is_some chip.attached_to);
  [%expect
    {|
    Lossless eval_cache: before=(crawler=7,elenda=10,menace=true) after_-17life_+1card=(crawler=8,elenda=4,menace=false)
    CR 704.5p removed-subtype Equipment unattached: attached=false
    |}]
;;

(* ========================================================================= *)
(*  VTT Inspection Helpers, Full Control (hold_priority), & Playful Shove    *)
(* ========================================================================= *)

let%expect_test "Inspect helpers: stack_entries, combat_attackers/blockers, open_mana_sources, pending_prompt, find_object, max_turns" =
  let pod = load_playgroup_pod () in
  let eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 99)
      ~seed:42
      ~max_turns:200
      ~enable_talk:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  (* 1. open_mana_sources & find_object / all_objects *)
  let m0 = Cr_engine.Inspect.open_mana_sources eng Seat_0 in
  let mountain =
    Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Mountain")
  in
  let island =
    Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Island")
  in
  let m1 = Cr_engine.Inspect.open_mana_sources eng Seat_0 in
  Cr_engine.Inspect.add_mana eng Seat_0 (Color R) 1;
  let m2 = Cr_engine.Inspect.open_mana_sources eng Seat_0 in
  let found_ok =
    match Cr_engine.Inspect.find_object eng mountain.id with
    | Some o -> String.equal (Cr_object.physical_name o) "Mountain"
    | None -> false
  in
  let missing_ok =
    Option.is_none (Cr_engine.Inspect.find_object eng (Ids.Card_instance_id.of_int 999999))
  in
  let all_has_island = Map.mem (Cr_engine.Inspect.all_objects eng) island.id in
  (* 2. stack_entries top-of-stack ordering & pending_prompt *)
  let bear =
    Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Baleful Strix")
  in
  let blocker =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_1
      (mk_card ~power:0 ~toughness:5 "Test Blocker")
  in
  let _pl1 = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Plains") in
  let swords =
    Cr_engine.Inspect.put_in_hand eng ~owner:Seat_1 (find_pod_card pod "Swords to Plowshares")
  in
  let _pl0 = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Plains") in
  let shove =
    Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Playful Shove")
  in
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  let prompt_before = Option.is_some (Cr_engine.Inspect.pending_prompt eng) in
  let atk_before_combat = List.length (Cr_engine.Inspect.combat_attackers eng) in
  let blk_before_combat = List.length (Cr_engine.Inspect.combat_blockers eng) in
  (* Seat_0 casts Playful Shove targeting Seat_1; Seat_1 responds with Swords targeting bear *)
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Player Seat_1); _ } ->
           Ids.Card_instance_id.equal card_id shove.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  let prompt_on_seat1 =
    match
      pass_until_phase_or_prompt eng ~stop_on:(fun seat prompt ->
        Seat.equal seat Seat_1
        && match prompt with
           | Priority _ -> true
           | _ -> false)
    with
    | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
      let p_matches =
        match Cr_engine.Inspect.pending_prompt eng with
        | Some (Seat_1, Priority _) -> true
        | _ -> false
      in
      let idx =
        find_choice_idx choices ~f:(function
          | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
            Ids.Card_instance_id.equal card_id swords.id
            && Ids.Card_instance_id.equal tid bear.id
          | _ -> false)
        |> Option.value_exn
      in
      Cr_engine.apply_action eng Seat_1 (Choose_legal_index { index = idx; mana_constraint = None })
      |> Result.ok_or_failwith;
      p_matches
    | _ -> assert false
  in
  let stack_names =
    List.map (Cr_engine.Inspect.stack_entries eng) ~f:(fun e ->
      sprintf "%s(%s)" e.card_name (Seat.to_string e.controller))
  in
  let stack_top_source_matches =
    match Cr_engine.Inspect.stack_entries eng with
    | top :: _ ->
      Ids.Card_instance_id.equal top.source_card_id swords.id
      && Option.equal Action.Target.equal top.target (Some (Permanent bear.id))
    | [] -> false
  in
  Cr_engine.Inspect.resolve_all_stack eng;
  let stack_after_resolve = List.length (Cr_engine.Inspect.stack_entries eng) in
  (* 3. combat_attackers & combat_blockers inside vs outside combat *)
  let attacker =
    Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Urabrask")
  in
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Declare_attackers;
  ignore (Cr_engine.advance eng : Engine_intf.Step_result.t);
  let prompt_is_attackers =
    match Cr_engine.Inspect.pending_prompt eng with
    | Some (Seat_0, Declare_attackers _) -> true
    | _ -> false
  in
  Cr_engine.apply_action
    eng
    Seat_0
    (Declare_attackers [ { attacker = attacker.id; defender = Seat_1 } ])
  |> Result.ok_or_failwith;
  let atk_in_combat =
    Cr_engine.Inspect.combat_attackers eng
    |> List.map ~f:(fun (id, def) -> Ids.Card_instance_id.equal id attacker.id, Seat.to_string def)
  in
  (match
     pass_until_phase_or_prompt eng ~stop_on:(fun seat prompt ->
       Seat.equal seat Seat_1
       && match prompt with
          | Declare_blockers _ -> true
          | _ -> false)
   with
   | Needs_decision { seat = Seat_1; prompt = Declare_blockers _; _ } ->
     Cr_engine.apply_action
       eng
       Seat_1
       (Declare_blockers [ { blocker = blocker.id; attacker = attacker.id } ])
     |> Result.ok_or_failwith
   | _ -> assert false);
  let blk_in_combat =
    Cr_engine.Inspect.combat_blockers eng
    |> List.map ~f:(fun (bid, aid) ->
      Ids.Card_instance_id.equal bid blocker.id, Ids.Card_instance_id.equal aid attacker.id)
  in
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun _ _ ->
       Phase.equal (Cr_engine.Inspect.phase eng) Postcombat_main)
     : Engine_intf.Step_result.t);
  let atk_after_combat = List.length (Cr_engine.Inspect.combat_attackers eng) in
  let blk_after_combat = List.length (Cr_engine.Inspect.combat_blockers eng) in
  printf "mana: %d -> %d -> %d | find=%b missing=%b all=%b\n" m0 m1 m2 found_ok missing_ok all_has_island;
  printf
    "prompt_before=%b prompt_on_seat1=%b stack=[%s] top_matches=%b stack_after=%d\n"
    prompt_before
    prompt_on_seat1
    (String.concat ~sep:"; " stack_names)
    stack_top_source_matches
    stack_after_resolve;
  printf
    "combat: before=(%d,%d) prompt_atk=%b atk=%s blk=%s after=(%d,%d)\n"
    atk_before_combat
    blk_before_combat
    prompt_is_attackers
    (Sexp.to_string ([%sexp_of: (bool * string) list] atk_in_combat))
    (Sexp.to_string ([%sexp_of: (bool * bool) list] blk_in_combat))
    atk_after_combat
    blk_after_combat;
  [%expect
    {|
    mana: 0 -> 2 -> 3 | find=true missing=true all=true
    prompt_before=false prompt_on_seat1=true stack=[Swords to Plowshares(Seat_1); Playful Shove(Seat_0)] top_matches=true stack_after=0
    combat: before=(0,0) prompt_atk=true atk=((true Seat_1)) blk=((true true)) after=(0,0)
    |}]
;;

let%expect_test "Inspect.set_hold_priority (Full Control) and Inspect.set_standing_yield" =
  let pod = load_playgroup_pod () in
  let eng = make_test_engine () in
  (* Default hold_priority is false *)
  let default_hp = Cr_engine.Inspect.hold_priority eng Seat_1 in
  (* Put a Playful Shove in Seat_0's hand + 2 Mountains so Seat_0 can cast it;
     Seat_1 has 0 open mana (tapped out, no legal non-pass actions). *)
  let _m1 = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Mountain") in
  let _m2 = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Mountain") in
  let shove1 = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Playful Shove") in
  let shove2 = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Playful Shove") in
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  (* Case A: hold_priority = false -> Seat_1 auto-passes after Seat_0 casts and passes *)
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Player Seat_1); _ } ->
           Ids.Card_instance_id.equal card_id shove1.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  let seat1_prompted_without_hold = ref false in
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun seat _ ->
       if Seat.equal seat Seat_1 then seat1_prompted_without_hold := true;
       List.is_empty (Cr_engine.Inspect.stack_entries eng))
     : Engine_intf.Step_result.t);
  (* Case B: hold_priority = true -> Seat_1 stops with [Pass] even while tapped out! *)
  Cr_engine.Inspect.set_hold_priority eng Seat_1 true;
  let hp_enabled = Cr_engine.Inspect.hold_priority eng Seat_1 in
  Cr_engine.Inspect.add_mana eng Seat_0 (Color R) 2;
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Player Seat_1); _ } ->
           Ids.Card_instance_id.equal card_id shove2.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  let seat1_choices_with_hold =
    match
      pass_until_phase_or_prompt eng ~stop_on:(fun seat _ -> Seat.equal seat Seat_1)
    with
    | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
      let names = List.map choices ~f:Action.Legal_choice.describe in
      Cr_engine.apply_action eng Seat_1 (Pass { standing_yield = None }) |> Result.ok_or_failwith;
      names
    | _ -> assert false
  in
  (* Case C: standing_yield round-trip, auto-pass under hold_priority, and clearing while another seat is waiting *)
  let sy0 = Cr_engine.Inspect.standing_yield eng Seat_1 in
  Cr_engine.Inspect.set_standing_yield eng Seat_1 (Some Until_my_turn);
  let sy1 = Cr_engine.Inspect.standing_yield eng Seat_1 in
  Cr_engine.Inspect.set_standing_yield eng Seat_1 (Some Until_combat);
  let sy2 = Cr_engine.Inspect.standing_yield eng Seat_1 in
  Cr_engine.Inspect.set_standing_yield eng Seat_1 (Some Wake_on_high_leverage);
  let sy3 = Cr_engine.Inspect.standing_yield eng Seat_1 in
  Cr_engine.Inspect.set_standing_yield eng Seat_1 None;
  let sy4 = Cr_engine.Inspect.standing_yield eng Seat_1 in
  (* Setting standing_yield = Some Until_my_turn clears hold_priority (mutual exclusion)
     and auto-passes throughout Seat_0's turn, waking Seat_1 on Seat_1's own turn! *)
  Cr_engine.Inspect.set_hold_priority eng Seat_1 true;
  Cr_engine.Inspect.set_standing_yield eng Seat_1 (Some Until_my_turn);
  let hp_cleared_by_yield = not (Cr_engine.Inspect.hold_priority eng Seat_1) in
  let seat1_prompted_during_seat0_turn = ref false in
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun seat _ ->
       if Seat.equal seat Seat_1 && Seat.equal (Cr_engine.Inspect.active_seat eng) Seat_0
       then seat1_prompted_during_seat0_turn := true;
       Seat.equal seat Seat_1 && Seat.equal (Cr_engine.Inspect.active_seat eng) Seat_1)
     : Engine_intf.Step_result.t);
  let woke_on_seat1_turn = Seat.equal (Cr_engine.Inspect.active_seat eng) Seat_1 in
  (* Enabling Full Control (hold_priority = true) while standing_yield is active MUST
     clear standing_yield and stop priority once priority reaches Seat_1! *)
  Cr_engine.Inspect.set_hold_priority eng Seat_0 true;
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  Cr_engine.Inspect.set_standing_yield eng Seat_1 (Some Until_my_turn);
  let seat0_waiting =
    match Cr_engine.advance eng with
    | Needs_decision { seat = Seat_0; prompt = Priority _; _ } -> true
    | _ -> false
  in
  Cr_engine.Inspect.set_hold_priority eng Seat_1 true;
  let yield_cleared_by_hp = Option.is_none (Cr_engine.Inspect.standing_yield eng Seat_1) in
  let seat1_stopped_after_clear =
    match
      pass_until_phase_or_prompt eng ~stop_on:(fun seat _ -> Seat.equal seat Seat_1)
    with
    | Needs_decision { seat = Seat_1; prompt = Priority [ Pass ]; _ } -> true
    | _ -> false
  in
  printf
    "hold_priority: default=%b enabled=%b prompted_without=%b choices_with=[%s] hp_cleared_by_yield=%b prompted_in_seat0_turn=%b woke_on_seat1_turn=%b\n"
    default_hp
    hp_enabled
    !seat1_prompted_without_hold
    (String.concat ~sep:", " seat1_choices_with_hold)
    hp_cleared_by_yield
    !seat1_prompted_during_seat0_turn
    woke_on_seat1_turn;
  printf
    "standing_yield round-trip: %s -> %s -> %s -> %s -> %s | seat0_waiting=%b yield_cleared_by_hp=%b stopped_after_clear=%b\n"
    (Sexp.to_string ([%sexp_of: Action.Standing_yield.t option] sy0))
    (Sexp.to_string ([%sexp_of: Action.Standing_yield.t option] sy1))
    (Sexp.to_string ([%sexp_of: Action.Standing_yield.t option] sy2))
    (Sexp.to_string ([%sexp_of: Action.Standing_yield.t option] sy3))
    (Sexp.to_string ([%sexp_of: Action.Standing_yield.t option] sy4))
    seat0_waiting
    yield_cleared_by_hp
    seat1_stopped_after_clear;
  [%expect
    {|
    hold_priority: default=false enabled=true prompted_without=false choices_with=[Pass priority] hp_cleared_by_yield=true prompted_in_seat0_turn=false woke_on_seat1_turn=true
    standing_yield round-trip: () -> (Until_my_turn) -> (Until_combat) -> (Wake_on_high_leverage) -> () | seat0_waiting=true yield_cleared_by_hp=true stopped_after_clear=true
    |}]
;;

let%expect_test "Playful Shove deals 1 damage to target player, draws 1 card, and emits Life_changed" =
  let pod = load_playgroup_pod () in
  let eng = make_test_engine () in
  let _m1 = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Mountain") in
  let _m2 = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Mountain") in
  let shove = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Playful Shove") in
  let life_before = Cr_engine.Inspect.life eng Seat_1 in
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  let hand_before_cast = List.length (Cr_engine.Inspect.hand eng Seat_0) in
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Player Seat_1); _ } ->
           Ids.Card_instance_id.equal card_id shove.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  let hand_after_cast = List.length (Cr_engine.Inspect.hand eng Seat_0) in
  let stack_entry_ok =
    match Cr_engine.Inspect.stack_entries eng with
    | [ e ] ->
      String.equal e.card_name "Playful Shove"
      && Seat.equal e.controller Seat_0
      && Option.equal Action.Target.equal e.target (Some (Player Seat_1))
    | _ -> false
  in
  Cr_engine.Inspect.resolve_all_stack eng;
  let life_after = Cr_engine.Inspect.life eng Seat_1 in
  let hand_after_resolve = List.length (Cr_engine.Inspect.hand eng Seat_0) in
  let life_events =
    Cr_engine.events eng
    |> List.filter_map ~f:(fun (ev : Event.t) ->
      match ev.payload with
      | Life_changed { seat; old_life; new_life; reason; cause = _ } ->
        Some (sprintf "%s:%d->%d(%s)" (Seat.to_string seat) old_life new_life reason)
      | _ -> None)
  in
  printf
    "Playful Shove: stack_ok=%b life=%d->%d hand=%d->%d->%d life_events=[%s]\n"
    stack_entry_ok
    life_before
    life_after
    hand_before_cast
    hand_after_cast
    hand_after_resolve
    (String.concat ~sep:"; " life_events);
  [%expect
    {|
    Playful Shove: stack_ok=true life=40->39 hand=8->7->8 life_events=[Seat_1:40->39(Playful Shove)]
    |}]
;;

let%expect_test "Variable player counts (2-player and 3-player Commander) and Turn 1 draw rule" =
  let pod4 = Sample_decks.default_pod in
  let single_seat_err =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 701)
      ~seed:1
      ~enable_talk:false
      ~decks:(List.take pod4 1)
      ()
    |> Result.is_error
  in
  (* 2-player game: Seat_0 skips Turn 1 draw (7 cards), Seat_1 draws on Turn 1 (8 cards) *)
  let eng2 =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 702)
      ~seed:11
      ~enable_talk:false
      ~decks:(List.take pod4 2)
      ()
    |> Result.ok_or_failwith
  in
  let seats2 = Cr_engine.Inspect.seats eng2 |> List.length in
  let view2_players = List.length (Cr_engine.project_for_seat eng2 Seat_0).players in
  let _ =
    pass_until_phase_or_prompt eng2 ~stop_on:(fun seat _ ->
      Seat.equal seat Seat_0 && Phase.equal (Cr_engine.Inspect.phase eng2) Precombat_main)
  in
  let s0_t1_hand_2p = List.length (Cr_engine.Inspect.hand eng2 Seat_0) in
  let _ =
    pass_until_phase_or_prompt eng2 ~stop_on:(fun seat _ ->
      Seat.equal seat Seat_1 && Phase.equal (Cr_engine.Inspect.phase eng2) Precombat_main)
  in
  let s1_t1_hand_2p = List.length (Cr_engine.Inspect.hand eng2 Seat_1) in
  (* Eliminating Seat_1 immediately wins the 2-player game for Seat_0 *)
  Cr_engine.Inspect.set_life eng2 Seat_1 0;
  Cr_engine.Inspect.run_sbas_and_flush_triggers eng2;
  let winner_2p =
    match Cr_engine.advance eng2 with
    | Finished (Winner winner) -> Seat.to_string winner
    | _ -> "not_finished"
  in
  (* 3-player game: Seat_0 DOES draw on Turn 1 (8 cards, CR 103.8c multiplayer rule) *)
  let eng3 =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 703)
      ~seed:11
      ~enable_talk:false
      ~decks:(List.take pod4 3)
      ()
    |> Result.ok_or_failwith
  in
  let seats3 = Cr_engine.Inspect.seats eng3 |> List.length in
  let view3_players = List.length (Cr_engine.project_for_seat eng3 Seat_0).players in
  let _ =
    pass_until_phase_or_prompt eng3 ~stop_on:(fun seat _ ->
      Seat.equal seat Seat_0 && Phase.equal (Cr_engine.Inspect.phase eng3) Precombat_main)
  in
  let s0_t1_hand_3p = List.length (Cr_engine.Inspect.hand eng3 Seat_0) in
  printf
    "single_seat_rejected=%b | 2p: seats=%d view_players=%d s0_hand=%d s1_hand=%d winner=%s | 3p: seats=%d view_players=%d s0_hand=%d\n"
    single_seat_err
    seats2
    view2_players
    s0_t1_hand_2p
    s1_t1_hand_2p
    winner_2p
    seats3
    view3_players
    s0_t1_hand_3p;
  [%expect
    {|
    single_seat_rejected=true | 2p: seats=2 view_players=2 s0_hand=7 s1_hand=8 winner=Seat_0 | 3p: seats=3 view_players=3 s0_hand=8
    |}]
;;

let%expect_test "Vanishing Verse enumerates all monocolored permanents and clears Smart Yield on cast" =
  let pod = load_playgroup_pod () in
  let eng = make_test_engine () in
  let _p = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Plains") in
  let _s = Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Swamp") in
  let mono_opp =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_1
      (mk_card ~generic:1 ~colored:[ B; B ] ~types:[ Enchantment ] "Phyrexian Arena")
  in
  let mono_self =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_0
      (mk_card ~generic:0 ~colored:[ W ] ~power:1 ~toughness:1 "Soul Warden")
  in
  let _colorless =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_1
      (mk_card ~generic:1 ~colored:[] ~types:[ Artifact ] "Sol Ring")
  in
  let _multicolor =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_1
      (mk_card ~generic:2 ~colored:[ W; B ] ~power:1 ~toughness:1 "Elenda, the Dusk Rose")
  in
  let verse =
    Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Vanishing Verse")
  in
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  let target_ids =
    match Cr_engine.advance eng with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      let verse_choices =
        List.filter_mapi choices ~f:(fun idx c ->
          match c with
          | Cast_spell { card_id; target = Some (Permanent tid); _ }
            when Ids.Card_instance_id.equal card_id verse.id -> Some (idx, tid)
          | _ -> None)
      in
      let opp_choice_idx =
        List.find_map_exn verse_choices ~f:(fun (idx, tid) ->
          if Ids.Card_instance_id.equal tid mono_opp.id then Some idx else None)
      in
      (* Set Wake_on_high_leverage while prompt is open and verify casting clears it *)
      Cr_engine.Inspect.set_standing_yield eng Seat_0 (Some Wake_on_high_leverage);
      Cr_engine.apply_action
        eng
        Seat_0
        (Choose_legal_index { index = opp_choice_idx; mana_constraint = None })
      |> Result.ok_or_failwith;
      List.map verse_choices ~f:snd
    | _ -> assert false
  in
  let yield_after_cast = Option.is_none (Cr_engine.Inspect.standing_yield eng Seat_0) in
  let has_mono_opp = List.mem target_ids mono_opp.id ~equal:Ids.Card_instance_id.equal in
  let has_mono_self = List.mem target_ids mono_self.id ~equal:Ids.Card_instance_id.equal in
  Cr_engine.Inspect.resolve_all_stack eng;
  let opp_exiled =
    List.exists (Cr_engine.Inspect.exile eng Seat_1) ~f:(fun o ->
      Ids.Card_instance_id.equal o.id mono_opp.id)
  in
  printf
    "verse_targets=%d has_mono_opp=%b has_mono_self=%b yield_cleared=%b opp_exiled=%b\n"
    (List.length target_ids)
    has_mono_opp
    has_mono_self
    yield_after_cast
    opp_exiled;
  [%expect
    {|
    verse_targets=2 has_mono_opp=true has_mono_self=true yield_cleared=true opp_exiled=true
    |}]
;;

let%expect_test "Non-contiguous seats (Seat_0 + Seat_2), token color targeting, Deed_tracker/Social_ledger filtering, and rejected cast preserves standing_yield" =
  let pod4 = Sample_decks.default_pod in
  let d0 = snd (List.nth_exn pod4 0) in
  let d2 = snd (List.nth_exn pod4 2) in
  let eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 704)
      ~seed:19
      ~enable_talk:false
      ~decks:[ Seat_0, d0; Seat_2, d2 ]
      ()
    |> Result.ok_or_failwith
  in
  (* Seat_0 Turn 1: skips first draw (7 cards), then passes to Seat_2 Turn 1 (8 cards),
     then wraps back to Seat_0 Turn 2 (turn counter increments to 2!) *)
  let _ =
    pass_until_phase_or_prompt eng ~stop_on:(fun seat _ ->
      Seat.equal seat Seat_0 && Phase.equal (Cr_engine.Inspect.phase eng) Precombat_main)
  in
  let s0_t1_hand = List.length (Cr_engine.Inspect.hand eng Seat_0) in
  let _ =
    pass_until_phase_or_prompt eng ~stop_on:(fun seat _ ->
      Seat.equal seat Seat_2 && Phase.equal (Cr_engine.Inspect.phase eng) Precombat_main)
  in
  let s2_t1_hand = List.length (Cr_engine.Inspect.hand eng Seat_2) in
  let _ =
    pass_until_phase_or_prompt eng ~stop_on:(fun seat _ ->
      Seat.equal seat Seat_0 && Cr_engine.Inspect.turn eng = 2)
  in
  let wrapped_turn = Cr_engine.Inspect.turn eng in
  (* Social_ledger & Deed_tracker must exclude unseated Seat_1 and Seat_3 *)
  let ledger =
    Table_talk.Social_ledger.empty ~self:Seat_0
    |> Table_talk.Social_ledger.filter_seats ~seats:(Cr_engine.Inspect.seats eng)
  in
  let ledger_seats =
    List.map ledger.trust_scores ~f:(fun (s, _) -> Seat.to_string s)
    |> String.concat ~sep:","
  in
  let tracker = Event.Deed_tracker.create () in
  let _max_seq, _ = Event.Deed_tracker.advance tracker (Cr_engine.events eng) in
  let burn_event : Event.t =
    { seq = Ids.Event_seq.of_int 9999
    ; turn = 2
    ; payload =
        Stack_resolved
          { stack_id = Ids.Stack_item_id.of_int 50
          ; controller = Seat_0
          ; card_name = "Purphoros Ping"
          ; effect_summary = "Entered battlefield and dealt 2 to each opponent"
          ; deeds = [ Damaged_each_opponent { amount = 2 } ]
          }
    }
  in
  let _, burn_deeds = Event.Deed_tracker.advance tracker (Cr_engine.events eng @ [ burn_event ]) in
  let deed_victims =
    List.filter_map burn_deeds ~f:(function
      | Table_talk.Public_deed.Spell_damage { victim; _ } -> Some (Seat.to_string victim)
      | _ -> None)
    |> String.concat ~sep:","
  in
  (* Token color test: Generous Gift creates a monocolored green Elephant token;
     Vanishing Verse must recognize that monocolored token as a legal target! *)
  let pod = load_playgroup_pod () in
  let eng_tok = make_test_engine () in
  let _p1 = Cr_engine.Inspect.put_on_battlefield eng_tok ~owner:Seat_0 (find_pod_card pod "Plains") in
  let _p2 = Cr_engine.Inspect.put_on_battlefield eng_tok ~owner:Seat_0 (find_pod_card pod "Plains") in
  let _p3 = Cr_engine.Inspect.put_on_battlefield eng_tok ~owner:Seat_0 (find_pod_card pod "Plains") in
  let _s1 = Cr_engine.Inspect.put_on_battlefield eng_tok ~owner:Seat_0 (find_pod_card pod "Swamp") in
  let _s2 = Cr_engine.Inspect.put_on_battlefield eng_tok ~owner:Seat_0 (find_pod_card pod "Swamp") in
  let _s3 = Cr_engine.Inspect.put_on_battlefield eng_tok ~owner:Seat_0 (find_pod_card pod "Swamp") in
  let sol_ring =
    Cr_engine.Inspect.put_on_battlefield
      eng_tok
      ~owner:Seat_1
      (mk_card ~generic:1 ~colored:[] ~types:[ Artifact ] "Sol Ring")
  in
  let gift =
    Cr_engine.Inspect.put_in_hand eng_tok ~owner:Seat_0 (find_pod_card pod "Generous Gift")
  in
  let verse =
    Cr_engine.Inspect.put_in_hand eng_tok ~owner:Seat_0 (find_pod_card pod "Vanishing Verse")
  in
  Cr_engine.Inspect.set_phase eng_tok ~active:Seat_0 Precombat_main;
  (* Cast Generous Gift targeting Sol Ring -> creates a 3/3 green Elephant token for Seat_1 *)
  (match Cr_engine.advance eng_tok with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
           Ids.Card_instance_id.equal card_id gift.id
           && Ids.Card_instance_id.equal tid sol_ring.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action
       eng_tok
       Seat_0
       (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  Cr_engine.Inspect.resolve_all_stack eng_tok;
  let elephant =
    List.find_exn (Cr_engine.Inspect.battlefield eng_tok) ~f:(fun o ->
      o.is_token && String.equal (Cr_object.physical_name o) "Elephant Token")
  in
  (* Verify Vanishing Verse sees the monocolored Elephant token, and a rejected cast keeps standing_yield! *)
  let token_targetable, yield_kept_on_reject =
    match Cr_engine.advance eng_tok with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      let verse_idx_opt =
        find_choice_idx choices ~f:(function
          | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
            Ids.Card_instance_id.equal card_id verse.id
            && Ids.Card_instance_id.equal tid elephant.id
          | _ -> false)
      in
      let idx = Option.value_exn verse_idx_opt in
      Cr_engine.Inspect.set_standing_yield eng_tok Seat_0 (Some Wake_on_high_leverage);
      (* Impossible leave_open constraint causes finish_cast_spell to reject *)
      let reject_res =
        Cr_engine.apply_action
          eng_tok
          Seat_0
          (Choose_legal_index
             { index = idx; mana_constraint = Some { leave_open = [ W; W; B; B ] } })
      in
      assert (Result.is_error reject_res);
      let kept =
        Option.equal
          Action.Standing_yield.equal
          (Cr_engine.Inspect.standing_yield eng_tok Seat_0)
          (Some Wake_on_high_leverage)
      in
      true, kept
    | _ -> assert false
  in
  printf
    "gap_seats: s0_t1=%d s2_t1=%d wrapped_turn=%d ledger=[%s] deeds=[%s] | token_targetable=%b yield_kept_on_reject=%b\n"
    s0_t1_hand
    s2_t1_hand
    wrapped_turn
    ledger_seats
    deed_victims
    token_targetable
    yield_kept_on_reject;
  [%expect
    {|
    gap_seats: s0_t1=7 s2_t1=8 wrapped_turn=2 ledger=[Seat_2] deeds=[Seat_2] | token_targetable=true yield_kept_on_reject=true
    |}]
;;

let%expect_test "CR 111.8 & CR 704.5d: Grasp of Fate exiled token ceases to exist and does not return; non-tokens return deterministically with Cr_engine.invariant" =
  let pod = load_playgroup_pod () in
  let eng = make_test_engine ~seed:101 () in
  Cr_engine.set_check_invariants eng true;
  (* Seat_0 lands to cast Generous Gift (2W) and Grasp of Fate (1WW) *)
  for _ = 1 to 6 do
    ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Plains") : Cr_object.t)
  done;
  (* Seat_3 dummy permanent destroyed by Generous Gift to create a real 3/3 Elephant token *)
  let dummy_s3 =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_3
      (mk_card ~generic:1 ~colored:[] ~types:[ Artifact ] "Dummy Relic")
  in
  let gift =
    Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Generous Gift")
  in
  let grasp_card =
    Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Grasp of Fate")
  in
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
           Ids.Card_instance_id.equal card_id gift.id
           && Ids.Card_instance_id.equal tid dummy_s3.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  Cr_engine.Inspect.resolve_all_stack eng;
  Cr_engine.invariant eng;
  let elephant =
    List.find_exn (Cr_engine.Inspect.battlefield eng) ~f:(fun o ->
      o.is_token && Seat.equal o.owner Seat_3 && String.equal (Cr_object.physical_name o) "Elephant Token")
  in
  (* Non-token permanents for Seat_1 and Seat_2 *)
  let s1_perm =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_1
      (mk_card ~generic:2 ~colored:[ W ] ~power:2 ~toughness:2 "Seat1 Knight")
  in
  let s2_perm =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_2
      (mk_card ~generic:2 ~colored:[ U ] ~power:2 ~toughness:2 "Seat2 Wizard")
  in
  (* Cast Grasp of Fate -> ETB exiles Seat1 Knight, Seat2 Wizard, and Seat3 Elephant token *)
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id grasp_card.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  Cr_engine.Inspect.resolve_all_stack eng;
  for _ = 1 to 3 do
    Cr_engine.apply_action eng Seat_0 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith
  done;
  Cr_engine.Inspect.resolve_all_stack eng;
  Cr_engine.Inspect.run_sbas_and_flush_triggers eng;
  Cr_engine.invariant eng;
  let elephant_after_exile = Cr_engine.Inspect.find_object eng elephant.id |> Option.value_exn in
  let token_outside_game = Zone.equal elephant_after_exile.zone Outside_game in
  let seat3_exile_empty = List.is_empty (Cr_engine.Inspect.exile eng Seat_3) in
  let s1_exiled_ok =
    let o = Cr_engine.Inspect.find_object eng s1_perm.id |> Option.value_exn in
    Zone.equal o.zone Exile
    && Option.equal Ids.Card_instance_id.equal o.exiled_by (Some grasp_card.id)
  in
  let s2_exiled_ok =
    let o = Cr_engine.Inspect.find_object eng s2_perm.id |> Option.value_exn in
    Zone.equal o.zone Exile
    && Option.equal Ids.Card_instance_id.equal o.exiled_by (Some grasp_card.id)
  in
  (* Seat_1 removes Grasp of Fate with Anguished Unmaking *)
  ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Plains") : Cr_object.t);
  ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Plains") : Cr_object.t);
  ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 (find_pod_card pod "Swamp") : Cr_object.t);
  let unmaking =
    Cr_engine.Inspect.put_in_hand eng ~owner:Seat_1 (find_pod_card pod "Anguished Unmaking")
  in
  Cr_engine.Inspect.set_phase eng ~active:Seat_1 Precombat_main;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
           Ids.Card_instance_id.equal card_id unmaking.id
           && Ids.Card_instance_id.equal tid grasp_card.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_1 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  Cr_engine.Inspect.resolve_all_stack eng;
  Cr_engine.Inspect.run_sbas_and_flush_triggers eng;
  Cr_engine.invariant eng;
  let bf = Cr_engine.Inspect.battlefield eng in
  let on_bf id = List.exists bf ~f:(fun o -> Ids.Card_instance_id.equal o.id id) in
  let s1_returned = on_bf s1_perm.id in
  let s2_returned = on_bf s2_perm.id in
  let token_returned = on_bf elephant.id in
  let token_still_outside =
    Zone.equal (Cr_engine.Inspect.find_object eng elephant.id |> Option.value_exn).zone Outside_game
  in
  let s1_ts = (Cr_engine.Inspect.find_object eng s1_perm.id |> Option.value_exn).timestamp in
  let s2_ts = (Cr_engine.Inspect.find_object eng s2_perm.id |> Option.value_exn).timestamp in
  let deterministic_return_order = s1_ts < s2_ts in
  printf
    "after_exile: token_outside=%b s3_exile_empty=%b s1_exiled=%b s2_exiled=%b | after_ltb: s1_returned=%b s2_returned=%b token_returned=%b token_still_outside=%b deterministic_order=%b\n"
    token_outside_game
    seat3_exile_empty
    s1_exiled_ok
    s2_exiled_ok
    s1_returned
    s2_returned
    token_returned
    token_still_outside
    deterministic_return_order;
  [%expect
    {|
    after_exile: token_outside=true s3_exile_empty=true s1_exiled=true s2_exiled=true | after_ltb: s1_returned=true s2_returned=true token_returned=false token_still_outside=true deterministic_order=true
    |}]
;;

let%expect_test "Cr_engine.invariant and Inspect.check_hidden_info_invariant hold across multi-turn 4-player pod gameplay" =
  let decisions_checked, turns =
    Async.Thread_safe.block_on_async_exn (fun () ->
      let open Async in
      let pod = load_playgroup_pod () in
      let eng =
        Cr_engine.create
          ~game_id:(Ids.Game_id.of_int 2026)
          ~seed:2026
          ~max_turns:8
          ~enable_talk:false
          ~decks:pod
          ()
        |> Result.ok_or_failwith
      in
      Cr_engine.set_check_invariants eng true;
      Cr_engine.invariant eng;
      let agents =
        Seat.Map.of_alist_exn
          [ Seat.Seat_0, Heuristic_agent.create ~persona:Politician ()
          ; Seat.Seat_1, Heuristic_agent.create ~persona:Stack_watcher ()
          ; Seat.Seat_2, Heuristic_agent.create ~persona:Aggro_police ()
          ; Seat.Seat_3, Heuristic_agent.create ~persona:Ramp_value ()
          ]
      in
      let safe_fallback (prompt : Action.Prompt_kind.t) : Action.t =
        match prompt with
        | Priority _ -> Pass { standing_yield = None }
        | Declare_attackers _ -> Declare_attackers []
        | Declare_blockers _ -> Declare_blockers []
        | Choose_options { min_choices; _ } ->
          Choose_option_indices (List.init min_choices ~f:Fn.id)
      in
      let decisions_checked = ref 0 in
      let rec loop () =
        match Cr_engine.advance eng with
        | Finished _ -> return (!decisions_checked, Cr_engine.Inspect.turn eng)
        | Needs_talk _ -> loop ()
        | Needs_decision { seat; tier; prompt } ->
          incr decisions_checked;
          (match prompt with
           | Choose_options { header; _ } when String.is_suffix header ~suffix:"to the command zone?" ->
             printf "%s %s\n" (Seat.to_string seat) header
           | Choose_options { header; options; _ } when String.is_prefix header ~prefix:"Order your triggers" ->
             printf "%s orders %d triggers\n" (Seat.to_string seat) (List.length options)
           | Choose_options { header; options; min_choices; max_choices }
             when String.is_suffix header ~suffix:"in the graveyard, top first." ->
             let n = List.length options in
             assert (min_choices = n && max_choices = n);
             printf "%s orders %d graveyard cards\n" (Seat.to_string seat) n
           | _ -> ());
          Cr_engine.Inspect.check_hidden_info_invariant eng;
          let agent = Map.find_exn agents seat in
          let view = Cr_engine.project_for_seat eng seat in
          let rec attempt retries_left feedback =
            let%bind action, _ =
              agent.decide
                ~decision_id:(Ids.Decision_id.of_int !decisions_checked)
                ~tier
                ~view
                ~prompt
                ~retry_error:feedback
            in
            match Cr_engine.apply_action eng seat action with
            | Ok () ->
              Cr_engine.invariant eng;
              return ()
            | Error err ->
              if retries_left > 0
              then attempt (retries_left - 1) (Some err)
              else (
                Cr_engine.apply_action eng seat (safe_fallback prompt) |> Result.ok_or_failwith;
                Cr_engine.invariant eng;
                return ())
          in
          let%bind () = attempt 2 None in
          loop ()
      in
      loop ())
  in
  assert (decisions_checked > 0);
  printf "decisions_checked=%d turns=%d invariants_ok=true\n" decisions_checked turns;
  [%expect
    {|
    Seat_3 Move Golbez, Crystal Collector from graveyard to the command zone?
    Seat_1 orders 8 graveyard cards
    Seat_2 orders 5 graveyard cards
    Seat_3 orders 4 graveyard cards
    Seat_1 orders 3 triggers
    Seat_0 orders 3 graveyard cards
    Seat_1 orders 10 graveyard cards
    Seat_2 orders 7 graveyard cards
    Seat_1 orders 3 triggers
    Seat_2 Move Ghyrson Starn, Kelermorph from exile to the command zone?
    Seat_2 orders 2 triggers
    Seat_2 Move Ghyrson Starn, Kelermorph from graveyard to the command zone?
    Seat_2 orders 2 triggers
    decisions_checked=108 turns=9 invariants_ok=true
    |}]
;;

let%expect_test "Review Cycle 1 regressions: H1 (CR 800.4j active-seat elimination), H2 (Humble Defector self-mill clears prompt), M1 (Choose_options error preserves prompt), M2 (hidden-info invariant with 2 revealed + 1-card library)" =
  let pod = load_playgroup_pod () in
  (* H1: CR 800.4j — active player Seat_0 dies during their own Turn 1 with invariant checks enabled *)
  let eng_h1 = make_test_engine ~seed:701 () in
  Cr_engine.set_check_invariants eng_h1 true;
  Cr_engine.Inspect.set_life eng_h1 Seat_0 2;
  let nw = Cr_engine.Inspect.put_in_hand eng_h1 ~owner:Seat_0 (find_pod_card pod "Night's Whisper") in
  Cr_engine.Inspect.add_mana eng_h1 Seat_0 (Color B) 2;
  Cr_engine.Inspect.set_hold_priority eng_h1 Seat_1 true;
  Cr_engine.Inspect.set_phase eng_h1 ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng_h1 with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id nw.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng_h1 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  let h1_next_seat =
    match
      pass_until_phase_or_prompt eng_h1 ~stop_on:(fun seat prompt ->
        (not (Cr_engine.Inspect.is_alive eng_h1 Seat_0))
        && Seat.equal seat Seat_1
        &&
        match prompt with
        | Priority _ -> true
        | _ -> false)
    with
    | Needs_decision { seat; _ } -> seat
    | _ -> assert false
  in
  Cr_engine.invariant eng_h1;
  printf
    "H1 CR 800.4j: active=%s alive=%b turn=%d next_priority=%s\n"
    (Seat.to_string (Cr_engine.Inspect.active_seat eng_h1))
    (Cr_engine.Inspect.is_alive eng_h1 Seat_0)
    (Cr_engine.Inspect.turn eng_h1)
    (Seat.to_string h1_next_seat);
  (* H2: Humble Defector selects the recipient, then draws from a one-card library *)
  let eng_h2 = make_test_engine ~seed:702 () in
  Cr_engine.set_check_invariants eng_h2 true;
  let defector =
    Cr_engine.Inspect.put_on_battlefield eng_h2 ~owner:Seat_0 (find_pod_card pod "Humble Defector")
  in
  let lib_len = List.length (Cr_engine.Inspect.library eng_h2 Seat_0) in
  let drain =
    Cr_engine.Inspect.put_in_hand
      eng_h2
      ~owner:Seat_0
      (mk_card
         ~generic:0
         ~colored:[]
         ~types:[ Sorcery ]
         ~effect_spec:(Draw_cards (lib_len - 1))
         "Drain Library")
  in
  Cr_engine.Inspect.set_phase eng_h2 ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng_h2 with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id drain.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng_h2 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  Cr_engine.Inspect.resolve_all_stack eng_h2;
  let lib_before_defector = List.length (Cr_engine.Inspect.library eng_h2 Seat_0) in
  assert (lib_before_defector = 1);
  Cr_engine.Inspect.set_hold_priority eng_h2 Seat_1 true;
  (match Cr_engine.advance eng_h2 with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id defector.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng_h2 Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  let h2_next_seat, h2_is_priority =
    match
      pass_until_phase_or_prompt eng_h2 ~stop_on:(fun _ prompt ->
        (not (Cr_engine.Inspect.is_alive eng_h2 Seat_0))
        &&
        match prompt with
        | Priority _ -> true
        | _ -> false)
    with
    | Needs_decision { seat; prompt = Priority _; _ } -> seat, true
    | _ -> assert false
  in
  Cr_engine.invariant eng_h2;
  printf
    "H2 Humble Defector self-mill: lib_before=%d s0_alive=%b next_seat=%s priority_prompt=%b\n"
    lib_before_defector
    (Cr_engine.Inspect.is_alive eng_h2 Seat_0)
    (Seat.to_string h2_next_seat)
    h2_is_priority;
  (* M1: Rejected Choose_option_indices preserves pending_prompt and runs Cr_engine.invariant on Error _ *)
  let eng_m = make_test_engine ~seed:703 () in
  Cr_engine.set_check_invariants eng_m true;
  let td = Cr_engine.Inspect.put_in_hand eng_m ~owner:Seat_0 (find_pod_card pod "Toxic Deluge") in
  Cr_engine.Inspect.add_mana eng_m Seat_0 (Color B) 3;
  Cr_engine.Inspect.set_phase eng_m ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng_m with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id td.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng_m Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  (match Cr_engine.advance eng_m with
   | Needs_decision { seat = Seat_0; prompt = Choose_options _; _ } -> ()
   | _ -> assert false);
  let bad_opt_rejected =
    Result.is_error (Cr_engine.apply_action eng_m Seat_0 (Choose_option_indices [ 999 ]))
  in
  let prompt_preserved = Option.is_some (Cr_engine.Inspect.pending_prompt eng_m) in
  let retry_ok =
    Result.is_ok (Cr_engine.apply_action eng_m Seat_0 (Choose_option_indices [ 0 ]))
  in
  Cr_engine.Inspect.resolve_all_stack eng_m;
  (* M2: Inspect.check_hidden_info_invariant with 2 revealed cards in opponent hand AND viewer's own 1-card library *)
  let m2_lib_len = List.length (Cr_engine.Inspect.library eng_m Seat_0) in
  let drain_m2 =
    Cr_engine.Inspect.put_in_hand
      eng_m
      ~owner:Seat_0
      (mk_card
         ~generic:0
         ~colored:[]
         ~types:[ Sorcery ]
         ~effect_spec:(Draw_cards (m2_lib_len - 1))
         "Drain Library M2")
  in
  Cr_engine.Inspect.set_phase eng_m ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng_m with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id drain_m2.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng_m Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  Cr_engine.Inspect.resolve_all_stack eng_m;
  let s0_lib = Cr_engine.Inspect.library eng_m Seat_0 in
  let s0_lib_len = List.length s0_lib in
  let s0_lib_orig_name = Cr_object.physical_name (List.hd_exn s0_lib) in
  let s1_hand = Cr_engine.Inspect.hand eng_m Seat_1 in
  let c1 = List.nth_exn s1_hand 0 in
  let c2 = List.nth_exn s1_hand 1 in
  Cr_engine.reveal_card_to_seat eng_m ~card_id:c1.id ~viewer:Seat_0;
  Cr_engine.reveal_card_to_seat eng_m ~card_id:c2.id ~viewer:Seat_0;
  let revealed_count =
    List.length (Cr_engine.project_for_seat eng_m Seat_0).privately_revealed_to_me
  in
  Cr_engine.Inspect.check_hidden_info_invariant eng_m;
  let s0_lib_restored =
    String.equal (Cr_object.physical_name (List.hd_exn (Cr_engine.Inspect.library eng_m Seat_0))) s0_lib_orig_name
  in
  printf
    "M1 Choose_options reject: rejected=%b prompt_preserved=%b retry_ok=%b\n"
    bad_opt_rejected
    prompt_preserved
    retry_ok;
  printf
    "M2 hidden_info_invariant: s0_lib_len=%d revealed_count=%d restored=%b ok=true\n"
    s0_lib_len
    revealed_count
    s0_lib_restored;
  [%expect
    {|
    H1 CR 800.4j: active=Seat_0 alive=false turn=1 next_priority=Seat_1
    H2 Humble Defector self-mill: lib_before=1 s0_alive=false next_seat=Seat_1 priority_prompt=true
    M1 Choose_options reject: rejected=true prompt_preserved=true retry_ok=true
    M2 hidden_info_invariant: s0_lib_len=1 revealed_count=2 restored=true ok=true
    |}]
;;

let resolve_grapeshot_storm eng =
  [%test_eq: string list]
    [ "Grapeshot (Storm)"; "Grapeshot" ] (Cr_engine.Inspect.stack_labels eng);
  match pass_until_phase_or_prompt eng ~stop_on:(fun _ -> function
      | Choose_options _ -> true
      | _ -> false) with
  | Needs_decision { seat = Seat_0; prompt = Choose_options { header; options; _ }; _ } ->
    assert (String.is_substring header ~substring:"Grapeshot (Storm copy)");
    let index = List.findi_exn options ~f:(fun _ s -> String.equal s (Seat.to_string Seat_1)) |> fst in
    Cr_engine.apply_action eng Seat_0 (Choose_option_indices [ index ]) |> Result.ok_or_failwith;
    [%test_eq: string list]
      [ "Grapeshot (Storm copy)"; "Grapeshot" ] (Cr_engine.Inspect.stack_labels eng)
  | _ -> failwith "Expected the Storm copy's target choice"
;;

let%expect_test "Phase 2 review fixes: forced sacrifice, Toxic Deluge -X/-X, voluntary tax sac under RIP, pre-deal Storm copy, deferred Trigger_payment_prompt" =
  let pod = load_playgroup_pod () in
  let cast_card eng seat card_id ?target () =
    match Cr_engine.advance eng with
    | Needs_decision { seat = s; prompt = Priority choices; _ } when Seat.equal s seat ->
      let idx =
        find_choice_idx choices ~f:(function
          | Cast_spell { card_id = cid; target = ct; _ } ->
            Ids.Card_instance_id.equal cid card_id
            && (Option.is_none target
                || Option.equal Action.Target.equal ct target)
          | _ -> false)
        |> Option.value_exn
      in
      Cr_engine.apply_action eng seat (Choose_legal_index { index = idx; mana_constraint = None })
      |> Result.ok_or_failwith
    | _ -> failwith "expected priority prompt for caster"
  in
  (* 1. Forced sacrifice from Sheoldred's Edict emits a hostile Destroyed_permanent deed. *)
  let eng_sac = make_test_engine ~seed:801 () in
  Cr_engine.Inspect.add_mana eng_sac Seat_0 (Color B) 2;
  let opp_bear =
    Cr_engine.Inspect.put_on_battlefield
      eng_sac
      ~owner:Seat_1
      (mk_card ~generic:1 ~colored:[ G ] ~types:[ Creature ] ~power:2 ~toughness:2 "Grizzly Bears")
  in
  let edict =
    Cr_engine.Inspect.put_in_hand eng_sac ~owner:Seat_0 (find_pod_card pod "Sheoldred's Edict")
  in
  Cr_engine.Inspect.set_phase eng_sac ~active:Seat_0 Precombat_main;
  cast_card eng_sac Seat_0 edict.id ();
  (* Modal choice: mode 0 = Each opponent sacrifices a nontoken creature *)
  (match Cr_engine.advance eng_sac with
   | Needs_decision { seat = Seat_0; prompt = Choose_options _; _ } ->
     Cr_engine.apply_action eng_sac Seat_0 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith
   | _ -> assert false);
  Cr_engine.Inspect.resolve_all_stack eng_sac;
  Cr_engine.apply_action eng_sac Seat_1 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  let _, sac_deeds = Event.extract_public_deeds_since ~after_seq:0 (Cr_engine.events eng_sac) in
  let sac_ok =
    Zone.equal opp_bear.zone Graveyard
    && List.count sac_deeds ~f:(function
      | Table_talk.Public_deed.Destroyed_permanent
          { actor = Seat_0; victim = Seat_1; card_name = "Grizzly Bears"; spell_name = "Sheoldred's Edict"; _ }
        -> true
      | _ -> false)
       = 1
  in
  (* 2. Toxic Deluge (-X/-X SBA wipe) attributes opponent creature deaths to caster, not self creature *)
  let eng_td = make_test_engine ~seed:802 () in
  Cr_engine.Inspect.add_mana eng_td Seat_0 (Color B) 3;
  let own_bear =
    Cr_engine.Inspect.put_on_battlefield
      eng_td
      ~owner:Seat_0
      (mk_card ~generic:1 ~colored:[ G ] ~types:[ Creature ] ~power:2 ~toughness:2 "Own Bear")
  in
  let opp_angel =
    Cr_engine.Inspect.put_on_battlefield
      eng_td
      ~owner:Seat_1
      (mk_card ~generic:3 ~colored:[ W; W ] ~types:[ Creature ] ~power:4 ~toughness:4 "Serra Angel")
  in
  let td =
    Cr_engine.Inspect.put_in_hand eng_td ~owner:Seat_0 (find_pod_card pod "Toxic Deluge")
  in
  Cr_engine.Inspect.set_phase eng_td ~active:Seat_0 Precombat_main;
  cast_card eng_td Seat_0 td.id ();
  (match Cr_engine.advance eng_td with
   | Needs_decision { seat = Seat_0; prompt = Choose_options _; _ } ->
     (* Option 0 is default_x = max toughness = 4 *)
     Cr_engine.apply_action eng_td Seat_0 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith
   | _ -> assert false);
  Cr_engine.Inspect.resolve_all_stack eng_td;
  let evs_td = Cr_engine.events eng_td in
  let _, td_deeds = Event.extract_public_deeds_since ~after_seq:0 evs_td in
  let td_cast_seq =
    List.find_map_exn evs_td ~f:(fun ev ->
      match ev.payload with
      | Spell_cast { card_name = "Toxic Deluge"; _ } -> Some (Ids.Event_seq.to_int ev.seq)
      | _ -> None)
  in
  let td_ok =
    Zone.equal own_bear.zone Graveyard
    && Zone.equal opp_angel.zone Graveyard
    && List.count td_deeds ~f:(function
      | Table_talk.Public_deed.Destroyed_permanent
          { seq; actor = Seat_0; victim = Seat_1; card_name = "Serra Angel"; spell_name = "Toxic Deluge" }
        -> seq = td_cast_seq
      | _ -> false)
       = 1
    && not
         (List.exists td_deeds ~f:(function
           | Table_talk.Public_deed.Destroyed_permanent { victim = Seat_0; _ } -> true
           | _ -> false))
  in
  (* 3. Voluntary Treasure sacrifice under Rest in Peace during opponent's Metallic Rebuke tax
        does NOT emit a false hostile Destroyed_permanent deed *)
  let extra_defs = String.Map.singleton "Treasure" treasure_def in
  let eng_tax = make_test_engine ~extra_defs ~seed:803 () in
  ignore
    (Cr_engine.Inspect.put_on_battlefield
       eng_tax
       ~owner:Seat_2
       (mk_card ~generic:1 ~colored:[ W ] ~types:[ Enchantment ] "Rest in Peace")
     : Cr_object.t);
  let mk_treasure () =
    Cr_engine.Inspect.put_on_battlefield
      eng_tax
      ~owner:Seat_0
      (mk_card ~generic:0 ~colored:[] ~types:[ Artifact ] "Treasure")
  in
  let tr1 = mk_treasure () in
  let tr2 = mk_treasure () in
  let tr3 = mk_treasure () in
  Cr_engine.Inspect.add_mana eng_tax Seat_0 (Color G) 2;
  Cr_engine.Inspect.add_mana eng_tax Seat_1 (Color U) 3;
  let bear_spell =
    Cr_engine.Inspect.put_in_hand
      eng_tax
      ~owner:Seat_0
      (mk_card ~generic:1 ~colored:[ G ] ~types:[ Creature ] ~power:2 ~toughness:2 "Grizzly Bears")
  in
  let rebuke =
    Cr_engine.Inspect.put_in_hand eng_tax ~owner:Seat_1 (find_pod_card pod "Metallic Rebuke")
  in
  Cr_engine.Inspect.set_phase eng_tax ~active:Seat_0 Precombat_main;
  cast_card eng_tax Seat_0 bear_spell.id ();
  let bear_sid = (List.hd_exn (Cr_engine.Inspect.stack_entries eng_tax)).stack_id in
  let _ =
    pass_until_phase_or_prompt eng_tax ~stop_on:(fun seat prompt ->
      Seat.equal seat Seat_1
      &&
      match prompt with
      | Priority _ -> true
      | _ -> false)
  in
  cast_card eng_tax Seat_1 rebuke.id ~target:(Action.Target.Stack_item bear_sid) ();
  Cr_engine.Inspect.resolve_all_stack eng_tax;
  Cr_engine.apply_action eng_tax Seat_0 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  Cr_engine.Inspect.resolve_all_stack eng_tax;
  let _, tax_deeds = Event.extract_public_deeds_since ~after_seq:0 (Cr_engine.events eng_tax) in
  let tax_ok =
    Zone.equal tr1.zone Exile
    && Zone.equal tr2.zone Exile
    && Zone.equal tr3.zone Exile
    && Zone.equal bear_spell.zone Battlefield
    && List.is_empty tax_deeds
  in
  (* 4. Pre-deal Grapeshot Storm copy preserves parent cast_seq (does NOT break post-cast deal),
        and countering a Storm copy attributes Countered_spell to the original caster *)
  let eng_storm = make_test_engine ~seed:804 () in
  Cr_engine.Inspect.add_mana eng_storm Seat_0 (Color R) 3;
  Cr_engine.Inspect.add_mana eng_storm Seat_1 (Color U) 2;
  let cantrip =
    Cr_engine.Inspect.put_in_hand
      eng_storm
      ~owner:Seat_0
      (mk_card ~generic:0 ~colored:[ R ] ~types:[ Sorcery ] ~effect_spec:(Draw_cards 1) "Zero Cantrip")
  in
  let grapeshot =
    Cr_engine.Inspect.put_in_hand eng_storm ~owner:Seat_0 (find_pod_card pod "Grapeshot")
  in
  let cs =
    Cr_engine.Inspect.put_in_hand eng_storm ~owner:Seat_1 (find_pod_card pod "Counterspell")
  in
  Cr_engine.Inspect.set_phase eng_storm ~active:Seat_0 Precombat_main;
  (* Cast 1 prior spell so Storm count = 1 (1 copy + 1 original) *)
  cast_card eng_storm Seat_0 cantrip.id ();
  Cr_engine.Inspect.resolve_all_stack eng_storm;
  cast_card eng_storm Seat_0 grapeshot.id ~target:(Action.Target.Player Seat_1) ();
  let evs_after_cast = Cr_engine.events eng_storm in
  let grapeshot_cast_seq =
    List.find_map_exn evs_after_cast ~f:(fun ev ->
      match ev.payload with
      | Spell_cast { card_name = "Grapeshot"; _ } -> Some (Ids.Event_seq.to_int ev.seq)
      | _ -> None)
  in
  (* The deal begins after the cast, before its Storm ability resolves. *)
  let deal_agreed_seq = grapeshot_cast_seq + 1 in
  resolve_grapeshot_storm eng_storm;
  Cr_engine.Inspect.resolve_all_stack eng_storm;
  let _, storm_deeds = Event.extract_public_deeds_since ~after_seq:0 (Cr_engine.events eng_storm) in
  let storm_dmg_deeds =
    List.filter storm_deeds ~f:(function
      | Table_talk.Public_deed.Spell_damage { actor = Seat_0; victim = Seat_1; _ } -> true
      | _ -> false)
  in
  let storm_all_pre_deal =
    List.length storm_dmg_deeds = 2
    && List.for_all storm_dmg_deeds ~f:(function
      | Table_talk.Public_deed.Spell_damage { seq; _ } ->
        seq = grapeshot_cast_seq && seq <= deal_agreed_seq
      | _ -> false)
  in
  (* Now test countering a Storm copy attributes Countered_spell to Seat_0 *)
  let eng_storm_ctr = make_test_engine ~seed:805 () in
  Cr_engine.Inspect.add_mana eng_storm_ctr Seat_0 (Color R) 3;
  Cr_engine.Inspect.add_mana eng_storm_ctr Seat_1 (Color U) 2;
  let cantrip2 =
    Cr_engine.Inspect.put_in_hand
      eng_storm_ctr
      ~owner:Seat_0
      (mk_card ~generic:0 ~colored:[ R ] ~types:[ Sorcery ] ~effect_spec:(Draw_cards 1) "Zero Cantrip")
  in
  let grapeshot2 =
    Cr_engine.Inspect.put_in_hand eng_storm_ctr ~owner:Seat_0 (find_pod_card pod "Grapeshot")
  in
  let cs2 =
    Cr_engine.Inspect.put_in_hand eng_storm_ctr ~owner:Seat_1 (Cr_object.For_view.oracle cs)
  in
  Cr_engine.Inspect.set_phase eng_storm_ctr ~active:Seat_0 Precombat_main;
  cast_card eng_storm_ctr Seat_0 cantrip2.id ();
  Cr_engine.Inspect.resolve_all_stack eng_storm_ctr;
  cast_card eng_storm_ctr Seat_0 grapeshot2.id ~target:(Action.Target.Player Seat_1) ();
  resolve_grapeshot_storm eng_storm_ctr;
  let copy_sid2 = (List.hd_exn (Cr_engine.Inspect.stack_entries eng_storm_ctr)).stack_id in
  let _ =
    pass_until_phase_or_prompt eng_storm_ctr ~stop_on:(fun seat prompt ->
      Seat.equal seat Seat_1
      &&
      match prompt with
      | Priority _ -> true
      | _ -> false)
  in
  cast_card eng_storm_ctr Seat_1 cs2.id ~target:(Action.Target.Stack_item copy_sid2) ();
  Cr_engine.Inspect.resolve_all_stack eng_storm_ctr;
  let _, storm_ctr_deeds =
    Event.extract_public_deeds_since ~after_seq:0 (Cr_engine.events eng_storm_ctr)
  in
  let storm_copy_countered_ok =
    List.exists storm_ctr_deeds ~f:(function
      | Table_talk.Public_deed.Countered_spell
          { actor = Seat_1; victim = Seat_0; card_name = "Grapeshot (Storm copy)"; _ } -> true
      | _ -> false)
  in
  (* 5. Deferred Trigger_payment_prompt emits Stack_resolved only after payment choice *)
  let eng_tithe = make_test_engine ~seed:806 () in
  ignore
    (Cr_engine.Inspect.put_on_battlefield
       eng_tithe
       ~owner:Seat_1
       (find_pod_card pod "Smothering Tithe")
     : Cr_object.t);
  Cr_engine.Inspect.add_mana eng_tithe Seat_0 (Color U) 3;
  let draw_spell =
    Cr_engine.Inspect.put_in_hand
      eng_tithe
      ~owner:Seat_0
      (mk_card ~generic:0 ~colored:[ U ] ~types:[ Sorcery ] ~effect_spec:(Draw_cards 1) "Draw One")
  in
  Cr_engine.Inspect.set_phase eng_tithe ~active:Seat_0 Precombat_main;
  cast_card eng_tithe Seat_0 draw_spell.id ();
  (* Resolve Draw One -> fires Smothering Tithe trigger -> resolve it -> pauses on Trigger_payment_prompt *)
  let _ =
    pass_until_phase_or_prompt eng_tithe ~stop_on:(fun seat prompt ->
      Seat.equal seat Seat_0
      &&
      match prompt with
      | Choose_options { header; _ } -> String.is_substring header ~substring:"Smothering Tithe"
      | _ -> false)
  in
  let resolved_before_choice =
    List.count (Cr_engine.events eng_tithe) ~f:(fun ev ->
      match ev.payload with
      | Stack_resolved { card_name; _ } -> String.is_substring card_name ~substring:"Smothering Tithe"
      | _ -> false)
  in
  (* Decline tax (option 0) -> Smothering Tithe resolves and emits Stack_resolved *)
  Cr_engine.apply_action eng_tithe Seat_0 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  let resolved_after_choice =
    List.count (Cr_engine.events eng_tithe) ~f:(fun ev ->
      match ev.payload with
      | Stack_resolved { card_name; effect_summary; _ } ->
        String.is_substring card_name ~substring:"Smothering Tithe"
        && not (String.is_substring effect_summary ~substring:"Awaiting")
      | _ -> false)
  in
  printf
    "sac=%b toxic_deluge=%b tax_under_rip=%b storm_pre_deal=%b storm_copy_ctr=%b deferred_tithe=%d->%d\n"
    sac_ok
    td_ok
    tax_ok
    storm_all_pre_deal
    storm_copy_countered_ok
    resolved_before_choice
    resolved_after_choice;
  [%expect
    {|
    sac=true toxic_deluge=true tax_under_rip=true storm_pre_deal=true storm_copy_ctr=true deferred_tithe=0->1
    |}]
;;

let%expect_test "Phase 2 Review Cycle 2 regression (M1): bouncing Grapeshot Storm copy via Sink into Stupor ceases copy without moving original card" =
  let pod = load_playgroup_pod () in
  let cast_card eng seat card_id ?target () =
    match Cr_engine.advance eng with
    | Needs_decision { seat = s; prompt = Priority choices; _ } when Seat.equal s seat ->
      let idx =
        find_choice_idx choices ~f:(function
          | Cast_spell { card_id = cid; target = ct; _ } ->
            Ids.Card_instance_id.equal cid card_id
            && (Option.is_none target || Option.equal Action.Target.equal ct target)
          | _ -> false)
        |> Option.value_exn
      in
      Cr_engine.apply_action eng seat (Choose_legal_index { index = idx; mana_constraint = None })
      |> Result.ok_or_failwith
    | _ -> failwith "expected priority prompt for caster"
  in
  let eng = make_test_engine ~seed:807 () in
  Cr_engine.set_check_invariants eng true;
  Cr_engine.Inspect.add_mana eng Seat_0 (Color R) 3;
  Cr_engine.Inspect.add_mana eng Seat_1 (Color U) 3;
  let cantrip =
    Cr_engine.Inspect.put_in_hand
      eng
      ~owner:Seat_0
      (mk_card ~generic:0 ~colored:[ R ] ~types:[ Sorcery ] ~effect_spec:(Draw_cards 1) "Zero Cantrip")
  in
  let grapeshot =
    Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Grapeshot")
  in
  let sink =
    Cr_engine.Inspect.put_in_hand eng ~owner:Seat_1 (find_pod_card pod "Sink into Stupor")
  in
  let life_before = Cr_engine.Inspect.life eng Seat_1 in
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  (* Cast 1 prior spell so Storm count = 1 (1 copy + 1 original) *)
  cast_card eng Seat_0 cantrip.id ();
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun seat prompt ->
       Seat.equal seat Seat_0
       && List.is_empty (Cr_engine.Inspect.stack_entries eng)
       &&
       match prompt with
       | Priority _ -> true
       | _ -> false)
     : Engine_intf.Step_result.t);
  Cr_engine.invariant eng;
  cast_card eng Seat_0 grapeshot.id ~target:(Action.Target.Player Seat_1) ();
  resolve_grapeshot_storm eng;
  let stack_after_grapeshot = Cr_engine.Inspect.stack_entries eng in
  let copy_entry = List.hd_exn stack_after_grapeshot in
  let copy_sid = copy_entry.stack_id in
  let two_on_stack =
    List.length stack_after_grapeshot = 2
    && String.equal copy_entry.card_name "Grapeshot (Storm copy)"
  in
  (* Pass priority to Seat_1 and bounce the Storm copy with Sink into Stupor *)
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun seat prompt ->
       Seat.equal seat Seat_1
       &&
       match prompt with
       | Priority _ -> true
       | _ -> false)
     : Engine_intf.Step_result.t);
  cast_card eng Seat_1 sink.id ~target:(Action.Target.Stack_item copy_sid) ();
  (* Hold priority for Seat_0 so advance stops right after Sink into Stupor resolves
     with the original Grapeshot still on the stack *)
  Cr_engine.Inspect.set_hold_priority eng Seat_0 true;
  (* Resolve Sink into Stupor via priority passing so Cr_engine.invariant runs after resolution *)
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun _seat prompt ->
       List.length (Cr_engine.Inspect.stack_entries eng) = 1
       &&
       match prompt with
       | Priority _ -> true
       | _ -> false)
     : Engine_intf.Step_result.t);
  Cr_engine.invariant eng;
  let stack_after_bounce = Cr_engine.Inspect.stack_entries eng in
  let orig_remains_on_stack =
    List.length stack_after_bounce = 1
    && String.equal (List.hd_exn stack_after_bounce).card_name "Grapeshot"
    && Zone.equal grapeshot.zone Stack
    && not
         (List.exists (Cr_engine.Inspect.hand eng Seat_0) ~f:(fun (o : Cr_object.t) ->
            Ids.Card_instance_id.equal o.id grapeshot.id))
  in
  (* Now resolve the original Grapeshot *)
  ignore
    (pass_until_phase_or_prompt eng ~stop_on:(fun _seat prompt ->
       List.is_empty (Cr_engine.Inspect.stack_entries eng)
       &&
       match prompt with
       | Priority _ -> true
       | _ -> false)
     : Engine_intf.Step_result.t);
  Cr_engine.invariant eng;
  let life_after = Cr_engine.Inspect.life eng Seat_1 in
  let resolved_cleanly =
    Zone.equal grapeshot.zone Graveyard
    && Zone.equal sink.zone Graveyard
    && life_before - life_after = 1
  in
  printf
    "two_on_stack=%b orig_remains_on_stack=%b resolved_cleanly=%b\n"
    two_on_stack
    orig_remains_on_stack
    resolved_cleanly;
  [%expect
    {|
    two_on_stack=true orig_remains_on_stack=true resolved_cleanly=true
    |}]
;;

let%expect_test "Phase 2 Review Cycle 3 regression (L1): bouncing opponent's Commander (CR 903.9b -> Command) emits Removed_permanent and Destroyed_permanent deed" =
  let pod = load_playgroup_pod () in
  let eng = make_test_engine ~decks:pod ~seed:808 () in
  Cr_engine.set_check_invariants eng true;
  let liesa_cmd = List.hd_exn (Cr_engine.Inspect.command_zone eng Seat_1) in
  (* Cast Seat_1's Commander (Liesa, Shroud of Dusk) onto the battlefield *)
  Cr_engine.Inspect.add_mana eng Seat_1 (Color W) 3;
  Cr_engine.Inspect.add_mana eng Seat_1 (Color B) 2;
  Cr_engine.Inspect.set_phase eng ~active:Seat_1 Precombat_main;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_1; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; from_command_zone = true; _ } ->
           Ids.Card_instance_id.equal card_id liesa_cmd.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_1 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith;
     Cr_engine.Inspect.resolve_all_stack eng
   | _ -> assert false);
  let on_bf = Zone.equal liesa_cmd.zone Battlefield in
  (* Seat_0 bounces Seat_1's Commander with Cyclonic Rift; CR 903.9b redirects Hand -> Command *)
  let rift = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Cyclonic Rift") in
  Cr_engine.Inspect.add_mana eng Seat_0 (Color U) 2;
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
           Ids.Card_instance_id.equal card_id rift.id
           && Ids.Card_instance_id.equal tid liesa_cmd.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action eng Seat_0 (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith;
     Cr_engine.Inspect.resolve_all_stack eng
   | _ -> assert false);
  [%test_eq: Zone.t] Battlefield liesa_cmd.zone;
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_1; prompt = Choose_options { options = "Command zone" :: _; _ }; _ } ->
     Cr_engine.apply_action eng Seat_1 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith
   | _ -> assert false);
  Cr_engine.invariant eng;
  let redirected_to_cz = Zone.equal liesa_cmd.zone Command in
  let evs = Cr_engine.events eng in
  let rift_cast_seq =
    List.find_map_exn evs ~f:(fun ev ->
      match ev.payload with
      | Spell_cast { seat = Seat_0; card_name = "Cyclonic Rift"; _ } ->
        Some (Ids.Event_seq.to_int ev.seq)
      | _ -> None)
  in
  let has_removed_deed =
    List.exists evs ~f:(fun ev ->
      match ev.payload with
      | Stack_resolved { controller = Seat_0; card_name = "Cyclonic Rift"; deeds; _ } ->
        List.exists deeds ~f:(function
          | Event.Resolution_deed.Removed_permanent { victim = Seat_1; card_name } ->
            String.equal card_name (Cr_object.physical_name liesa_cmd)
          | _ -> false)
      | _ -> false)
  in
  let tracker = Event.Deed_tracker.create () in
  let _max_seq, public_deeds = Event.Deed_tracker.advance tracker evs in
  let deed_tracker_ok =
    List.count public_deeds ~f:(function
      | Table_talk.Public_deed.Destroyed_permanent
          { seq; actor = Seat_0; victim = Seat_1; card_name; spell_name = "Cyclonic Rift" } ->
        seq = rift_cast_seq && String.equal card_name (Cr_object.physical_name liesa_cmd)
      | _ -> false)
    = 1
  in
  printf
    "on_bf=%b redirected_to_cz=%b has_removed_deed=%b deed_tracker_ok=%b\n"
    on_bf
    redirected_to_cz
    has_removed_deed
    deed_tracker_ok;
  [%expect
    {|
    on_bf=true redirected_to_cz=true has_removed_deed=true deed_tracker_ok=true
    |}]
;;

let%expect_test "CR 605.3b: Vivi Ornitier {0} activated mana ability shows up, prompts U/R split, resolves off-stack, works tapped, enforces once-per-turn & your-turn-only" =
  let pod = load_playgroup_pod () in
  let eng = make_test_engine ~seed:707 () in
  Cr_engine.set_check_invariants eng true;
  let vivi =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_0
      (find_pod_card pod "Vivi Ornitier")
  in
  let island =
    Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_0 (find_pod_card pod "Island")
  in
  let has_vivi_act choices =
    List.find_mapi choices ~f:(fun idx c ->
      match c with
      | Action.Legal_choice.Cast_spell { card_id; card_name; _ }
        when Ids.Card_instance_id.equal card_id vivi.id -> Some (idx, card_name)
      | _ -> None)
  in
  (* 1. Power 0 (base 0/3): do not offer 0-mana no-op activation *)
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  Cr_engine.Inspect.set_hold_priority eng Seat_0 true;
  let at_power_0 =
    match Cr_engine.advance eng with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      Option.is_some (has_vivi_act choices)
    | _ -> assert false
  in
  (* 2. Put +3/+3 counters on Vivi and tap Vivi (summoning sick + tapped still legal for {0}!) *)
  Cr_object.add_counters vivi Plus_one 3;
  vivi.tapped <- true;
  vivi.summoning_sick <- true;
  (* Check opponent's turn: must NOT be legal (Your_turn_only) *)
  Cr_engine.Inspect.set_phase eng ~active:Seat_1 Upkeep;
  Cr_engine.Inspect.set_hold_priority eng Seat_1 false;
  let on_opp_turn =
    match Cr_engine.advance eng with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      Option.is_some (has_vivi_act choices)
    | _ -> assert false
  in
  (* 3. Back to Seat_0 Upkeep: Vivi tapped + power 3 counts in open_mana_sources and shows ACT *)
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Upkeep;
  let open_before = Cr_engine.Inspect.open_mana_sources eng Seat_0 in
  let opt_card = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (find_pod_card pod "Opt") in
  (* Cast Opt ({U}) — solver should tap Island and preserve Vivi's once-per-turn activation! *)
  (match Cr_engine.advance eng with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id opt_card.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action
       eng
       Seat_0
       (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  Cr_engine.Inspect.resolve_all_stack eng;
  Cr_engine.apply_action eng Seat_0 (Choose_option_indices []) |> Result.ok_or_failwith;
  let island_tapped_not_vivi = island.tapped && vivi.activated_this_turn = 0 in
  (* Vivi now has +4/+4 (power 4) from casting Opt! Activate Vivi explicitly. *)
  let act_label, prompt_options =
    match Cr_engine.advance eng with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      let idx, label = has_vivi_act choices |> Option.value_exn in
      Cr_engine.apply_action
        eng
        Seat_0
        (Choose_legal_index { index = idx; mana_constraint = None })
      |> Result.ok_or_failwith;
      (match Cr_engine.advance eng with
       | Needs_decision
           { seat = Seat_0; prompt = Choose_options { options; min_choices = 1; max_choices = 1; _ }; _ } ->
         (* Pick index 2 -> "2 {U}, 2 {R}" *)
         Cr_engine.apply_action eng Seat_0 (Choose_option_indices [ 2 ])
         |> Result.ok_or_failwith;
         label, options
       | _ -> assert false)
    | _ -> assert false
  in
  let stack_empty_cr605 = List.is_empty (Cr_engine.Inspect.stack_entries eng) in
  let pool = Cr_engine.Inspect.mana_pool eng Seat_0 in
  let open_after = Cr_engine.Inspect.open_mana_sources eng Seat_0 in
  (* Once per turn: Vivi ACT must no longer appear on Seat_0's next priority check *)
  let still_offered_after =
    match Cr_engine.advance eng with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      Option.is_some (has_vivi_act choices)
    | _ -> assert false
  in
  (* 4. Auto-pay fallback: on a fresh engine with no lands and power-2 Vivi, casting a 2-mana
     spell uses Vivi_power_mana and sets activated_this_turn = 1 so ACT is consumed. *)
  let eng2 = make_test_engine ~seed:708 () in
  Cr_engine.set_check_invariants eng2 true;
  let vivi2 =
    Cr_engine.Inspect.put_on_battlefield
      eng2
      ~owner:Seat_0
      (find_pod_card pod "Vivi Ornitier")
  in
  Cr_object.add_counters vivi2 Plus_one 2;
  vivi2.tapped <- true;
  let rift2 =
    Cr_engine.Inspect.put_in_hand eng2 ~owner:Seat_0 (find_pod_card pod "Cyclonic Rift")
  in
  let opp_perm =
    Cr_engine.Inspect.put_on_battlefield eng2 ~owner:Seat_1 (find_pod_card pod "Sol Ring")
  in
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_0 Precombat_main;
  Cr_engine.Inspect.set_hold_priority eng2 Seat_0 true;
  (match Cr_engine.advance eng2 with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
           Ids.Card_instance_id.equal card_id rift2.id
           && Ids.Card_instance_id.equal tid opp_perm.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action
       eng2
       Seat_0
       (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> assert false);
  let autopay_consumed_vivi = vivi2.activated_this_turn = 1 in
  let autopay_act_gone =
    match Cr_engine.advance eng2 with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      not
        (List.exists choices ~f:(function
           | Action.Legal_choice.Cast_spell { card_id; _ } ->
             Ids.Card_instance_id.equal card_id vivi2.id
           | _ -> false))
    | _ -> assert false
  in
  printf
    "at_power_0=%b on_opp_turn=%b open_before=%d island_tapped_not_vivi=%b\n\
     label=%s\n\
     options=[%s]\n\
     stack_empty=%b pool_u=%d pool_r=%d open_after=%d still_offered=%b\n\
     autopay_consumed=%b autopay_act_gone=%b\n"
    at_power_0
    on_opp_turn
    open_before
    island_tapped_not_vivi
    act_label
    (String.concat ~sep:"; " prompt_options)
    stack_empty_cr605
    pool.u
    pool.r
    open_after
    still_offered_after
    autopay_consumed_vivi
    autopay_act_gone;
  [%expect
    {|
    at_power_0=false on_opp_turn=false open_before=4 island_tapped_not_vivi=true
    label=Activate: Vivi Ornitier — Add 4 mana ({U}/{R})
    options=[4 {U}; 3 {U}, 1 {R}; 2 {U}, 2 {R}; 1 {U}, 3 {R}; 4 {R}]
    stack_empty=true pool_u=2 pool_r=2 open_after=4 still_offered=false
    autopay_consumed=true autopay_act_gone=true
    |}]
;;

module Activation_test = struct
  module I = Cr_engine.Inspect

  let setup ?extra_defs () =
    let t = make_test_engine ~seed:730 ?extra_defs () in
    Cr_engine.set_check_invariants t true;
    I.set_phase t ~active:Seat_0 Precombat_main;
    I.set_hold_priority t Seat_0 true;
    t
  ;;

  let put t card = I.put_on_battlefield t ~owner:Seat_0 card
  let artifact t name = put t (mk_card ~types:[ Artifact ] name)
  let creature t name power = put t (mk_card ~power ~toughness:3 name)
  let eval t (o : Cr_object.t) = I.evaluated_object t o.id |> Option.value_exn
  let power t o = Evaluated_characteristics.effective_power (eval t o)

  let action t a = Cr_engine.apply_action t Seat_0 a |> Result.ok_or_failwith

  let find t ?target (o : Cr_object.t) label =
    match Cr_engine.advance t with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      find_choice_idx choices ~f:(function
        | Cast_spell { card_id; card_name; target = actual; _ } ->
          Ids.Card_instance_id.equal card_id o.id
          && String.is_substring card_name ~substring:label
          && Option.equal Action.Target.equal target actual
        | _ -> false)
    | _ -> failwith ("Expected priority for " ^ label)
  ;;

  let activate t ?target o label =
    match find t ?target o label with
    | Some index -> action t (Choose_legal_index { index; mana_constraint = None })
    | None -> failwith ("Missing activation for " ^ Cr_object.physical_name o ^ " " ^ label)
  ;;

  let choose t names =
    match Cr_engine.advance t with
    | Needs_decision { seat = Seat_0; prompt = Choose_options { options; _ }; _ } ->
      let indices =
        List.map names ~f:(fun substring ->
          List.findi options ~f:(fun _ text -> String.is_substring text ~substring)
          |> Option.value_exn ~message:("Missing option " ^ substring)
          |> fst)
      in
      action t (Choose_option_indices indices)
    | _ -> failwith "Expected a payment or resolution choice"
  ;;

  let equip t eq (wearer : Cr_object.t) =
    activate t ~target:(Permanent wearer.id) eq "Equip {0}";
    I.resolve_all_stack t
  ;;

  let%test_unit "Command Tower and Arcane Signet produce nothing with no identity colors" =
    let decks =
      List.map Sample_decks.default_pod ~f:(fun (seat, (deck : Deck.t)) ->
        if Seat.equal seat Seat_0
        then (
          let commander = mk_card ~is_legendary:true ~power:2 ~toughness:2 "Colorless commander" in
          let mainboard =
            List.init 99 ~f:(fun i -> mk_card ~types:[ Artifact ] (sprintf "Artifact %d" i))
          in
          seat, { deck with commander; mainboard })
        else seat, deck)
    in
    let t = make_test_engine ~decks () in
    Cr_engine.set_check_invariants t true;
    I.set_phase t ~active:Seat_0 Precombat_main;
    ignore (put t (mk_card ~types:[ Land ] "Command Tower") : Cr_object.t);
    ignore (artifact t "Arcane Signet" : Cr_object.t);
    assert (I.open_mana_sources t Seat_0 = 0)
  ;;

  let%test_unit "a land produces only the colors of its chosen face" =
    let pod = load_playgroup_pod () in
    let check front back use_back color other =
      let t = setup () in
      let source = I.put_in_hand t ~owner:Seat_0 (find_pod_card pod front) in
      let spell color =
        I.put_in_hand t ~owner:Seat_0 (mk_card ~colored:[ color ] "Test spell")
      in
      let yes = spell color in
      let no = spell other in
      let index =
        match Cr_engine.advance t with
        | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
          find_choice_idx choices ~f:(function
            | Play_land { card_id; card_name } ->
              Ids.Card_instance_id.equal card_id source.id
              && Bool.equal (String.is_substring card_name ~substring:back) use_back
            | _ -> false)
          |> Option.value_exn
        | _ -> assert false
      in
      action t (Choose_legal_index { index; mana_constraint = None });
      if String.equal back "Boggart Bog" then choose t [ "Pay 3 life" ];
      assert (String.equal (eval t source).name (if use_back then back else front));
      assert (Option.is_some (find t yes "Test spell"));
      assert (Option.is_none (find t no "Test spell"))
    in
    check "Brightclimb Pathway" "Grimclimb Pathway" false W B;
    check "Brightclimb Pathway" "Grimclimb Pathway" true B W;
    check "Riverglide Pathway" "Lavaglide Pathway" false U R;
    check "Riverglide Pathway" "Lavaglide Pathway" true R U;
    check "Boggart Trawler" "Boggart Bog" true B W
  ;;

  let%test_unit "mana activations choose a payment or recipient and bypass the stack" =
    let t = setup () in
    let urza = creature t "Urza, Lord High Artificer" 1 in
    let ring = artifact t "Sol Ring" in
    let prototype = artifact t "Moonsnare Prototype" in
    let chimes = artifact t "Victory Chimes" in
    let scene = put t (mk_card ~types:[ Land ] "Scene of the Crime") in
    let helper = creature t "Helper" 1 in
    helper.summoning_sick <- true;
    activate t urza "Tap an artifact";
    choose t [ "Sol Ring" ];
    assert (ring.tapped && not urza.tapped && (I.mana_pool t Seat_0).u = 1);
    activate t prototype "Tap another";
    choose t [ "Helper" ];
    assert (prototype.tapped && helper.tapped && (I.mana_pool t Seat_0).c = 1);
    activate t scene "Tap a creature";
    choose t [ "{G}" ];
    assert (scene.tapped && urza.tapped && (I.mana_pool t Seat_0).g = 1);
    activate t chimes "Choose a player";
    choose t [ Seat.to_string Seat_2 ];
    assert (chimes.tapped && (I.mana_pool t Seat_2).c = 1);
    assert (List.is_empty (I.stack_entries t))
  ;;

  let%test_unit "Colossus activates from the graveyard and sacrifices exactly two chosen artifacts" =
    let t = setup () in
    let col = I.put_in_graveyard t ~owner:Seat_0 (mk_card ~types:[ Creature; Artifact ] "Metalwork Colossus") in
    let saved = artifact t "Mind Stone" in
    let a = artifact t "Sol Ring" in
    let b = artifact t "Arcane Signet" in
    activate t col "Return from GY";
    assert (Result.is_error (Cr_engine.apply_action t Seat_0 (Choose_option_indices [ 0; 0 ])));
    choose t [ "Sol Ring"; "Arcane Signet" ];
    assert (Zone.equal saved.zone Battlefield && Zone.equal a.zone Graveyard && Zone.equal b.zone Graveyard);
    I.resolve_all_stack t;
    assert (Zone.equal col.zone Hand)
  ;;

  let%test_unit "crew rejects insufficient total power, taps chosen creatures and animates on resolution" =
    let t = setup () in
    let bank = artifact t "Reckoner Bankbuster" in
    let a = creature t "A" 2 in
    let b = creature t "B" 1 in
    let c = creature t "C" 1 in
    activate t bank "Crew 3";
    assert (Result.is_error (Cr_engine.apply_action t Seat_0 (Choose_option_indices [ 1; 2 ])));
    assert (not (a.tapped || b.tapped || c.tapped));
    choose t [ "A (#"; "C (#" ];
    assert (a.tapped && not b.tapped && c.tapped);
    assert (not (Evaluated_characteristics.is_creature (eval t bank)));
    I.resolve_all_stack t;
    assert (power t bank = 4 && Evaluated_characteristics.is_creature (eval t bank))
  ;;

  let%test_unit "equip, shroud, ward, once-per-turn, detach trigger and granted untap ability" =
    let t = setup () in
    let a = creature t "A" 2 in
    let b = creature t "B" 1 in
    let armor = artifact t "Leather Armor" in
    let gear = artifact t "Grafted Wargear" in
    let boots = artifact t "Lightning Greaves" in
    let mantle = artifact t "Umbral Mantle" in
    equip t armor b;
    assert (Evaluated_characteristics.has_keyword (eval t b) (Ward 1));
    assert (Option.is_none (find t ~target:(Permanent a.id) armor "Equip"));
    equip t gear a;
    assert (power t a = 5);
    equip t gear b;
    assert (Zone.equal a.zone Graveyard && power t b = 4);
    equip t mantle b;
    equip t boots b;
    assert (Evaluated_characteristics.has_keyword (eval t b) Haste);
    assert (Option.is_none (find t ~target:(Permanent b.id) gear "Equip"));
    b.tapped <- true;
    I.add_mana t Seat_0 Colorless 3;
    I.set_phase t ~active:Seat_0 Precombat_main;
    activate t b "Untap: +2/+2";
    assert (not b.tapped);
    I.resolve_all_stack t;
    assert (power t b = 6)
  ;;

  let%test_unit "metalcraft grants equip and Nahiri creates, attaches and recovers Equipment" =
    let t = setup () in
    let paladin = creature t "Puresteel Paladin" 2 in
    let collar = artifact t "Basilisk Collar" in
    let nahiri = artifact t "Nahiri, the Lithomancer" in
    Cr_object.add_counters nahiri Loyalty 10;
    ignore (artifact t "Sol Ring" : Cr_object.t);
    ignore (artifact t "Mind Stone" : Cr_object.t);
    equip t collar paladin;
    activate t nahiri "-10";
    I.resolve_all_stack t;
    choose t [ "Decline" ];
    let blade =
      List.find_exn (I.battlefield t) ~f:(fun o ->
        String.equal (Cr_object.physical_name o) "Stoneforged Blade")
    in
    equip t blade paladin;
    assert (power t paladin = 7);
    let t = setup () in
    let walker = artifact t "Nahiri, the Lithomancer" in
    Cr_object.add_counters walker Loyalty 3;
    let eq = artifact t "Lightning Greaves" in
    activate t walker "+2";
    assert (Cr_object.counter_count walker Loyalty = 5);
    I.resolve_all_stack t;
    choose t [ "Lightning Greaves" ];
    assert (Option.is_some eq.attached_to && Option.is_none (find t walker "-2"));
    let t = setup () in
    let walker = artifact t "Nahiri, the Lithomancer" in
    Cr_object.add_counters walker Loyalty 3;
    let eq = I.put_in_graveyard t ~owner:Seat_0 (mk_card ~types:[ Artifact ] "Leather Armor") in
    activate t walker "-2";
    I.resolve_all_stack t;
    choose t [ "Leather Armor" ];
    assert (Zone.equal eq.zone Battlefield)
  ;;

  let%test_unit "Ghost Town timing and Fumarole animation and switching" =
    let t = setup () in
    let town = put t (mk_card ~types:[ Land ] "Ghost Town") in
    let fumarole = put t (mk_card ~types:[ Land ] "Wandering Fumarole") in
    I.add_mana t Seat_0 (Color U) 2;
    I.add_mana t Seat_0 (Color R) 2;
    assert (Option.is_none (find t town "Return to hand"));
    assert (Option.is_none (find t fumarole "Switch"));
    activate t fumarole "Become";
    I.resolve_all_stack t;
    assert (power t fumarole = 1);
    activate t fumarole "Switch";
    I.resolve_all_stack t;
    assert (power t fumarole = 4);
    I.set_phase t ~active:Seat_1 Upkeep;
    activate t town "Return to hand";
    I.resolve_all_stack t;
    assert (Zone.equal town.zone Hand)
  ;;

  let%test_unit "independent Nature's Chosen activations plus Instill Energy and Reconnaissance" =
    let t = setup () in
    let white = put t (mk_card ~colored:[ W ] ~power:2 ~toughness:2 "White creature") in
    white.summoning_sick <- true;
    let ring = artifact t "Sol Ring" in
    ring.tapped <- true;
    let aura name =
      let a = put t (mk_card ~types:[ Enchantment ] name) in
      I.attach_to t ~attachment_id:a.id ~target_id:white.id;
      a
    in
    let chosen = aura "Nature's Chosen" in
    let energy = aura "Instill Energy" in
    let recon = put t (mk_card ~types:[ Enchantment ] "Reconnaissance") in
    activate t ~target:(Permanent ring.id) chosen "Tap enchanted";
    I.resolve_all_stack t;
    assert (white.tapped && not ring.tapped);
    activate t chosen "Untap enchanted";
    I.resolve_all_stack t;
    assert (not white.tapped && Option.is_none (find t chosen "Untap enchanted"));
    white.tapped <- true;
    activate t energy "Untap enchanted";
    I.resolve_all_stack t;
    assert (not white.tapped);
    I.set_phase t ~active:Seat_0 Declare_attackers;
    ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
    action t (Declare_attackers [ { attacker = white.id; defender = Seat_1 } ]);
    activate t ~target:(Permanent white.id) recon "Remove from combat";
    I.resolve_all_stack t;
    assert (not white.tapped && List.is_empty (I.combat_attackers t))
  ;;
end

(* Scryfall Oracle front faces. Columns are name, casting cost, mana components
   of explicit activations and automatic mana abilities (as S-expressions). Zero can still
   require nonmana costs, exercised in the scenarios above. *)
let%test_unit "registered spell and activation costs match Oracle" =
  let module D = Cr_card_dsl in
  let pod = load_playgroup_pod () in
  let parse s = Quadrille_core.Mana.Cost.of_string_exn (if String.equal s "-" then "{0}" else s) in
  let normalize c = Cr_mana_cost.of_core (Cr_mana_cost.to_core c) in
  let costs xs = List.map xs ~f:normalize |> List.sort ~compare:Cr_mana_cost.compare in
  let mismatches = ref [] in
  let report fmt = Printf.ksprintf (fun msg -> mismatches := msg :: !mismatches) fmt in
  let names =
    In_channel.read_lines "oracle_costs.txt"
    |> List.map ~f:(fun line ->
      match String.split line ~on:'|' with
      | [ name; spell; abilities; mana ] ->
        let def = D.lookup_by_name name |> Option.value_exn ~message:name in
        let expected = parse spell in
        let check_spell cost =
          let actual = Option.value def.mana_cost_override ~default:(Cr_mana_cost.of_protocol cost) in
          if not (Cr_mana_cost.equal (normalize actual) (Cr_mana_cost.of_core expected))
          then report "%s spell cost differs from %s" name spell
        in
        check_spell (Card.Mana_cost.of_core expected);
        List.iter pod ~f:(fun (_, (deck : Deck.t)) ->
          List.iter (deck.commander :: deck.mainboard) ~f:(fun c ->
            if String.equal c.name name then check_spell c.mana_cost));
        let printed =
          if String.equal abilities "-" then []
          else String.split abilities ~on:',' |> List.map ~f:(fun s -> Cr_mana_cost.of_core (parse s))
        in
        let actual =
          List.map def.activated ~f:(fun ab -> ab.cost.mana)
          @ Option.to_list def.cycling
          @ Option.to_list (Option.map def.channel ~f:fst)
          (* Oracle lists the cost of an ability granted by the card too. *)
          @ (let grants mods =
               List.filter_map mods ~f:(function
                 | D.Static_mod.Grant_ability (Untap_and_modify_pt _ | Switch_power_toughness | Clue_draw as grant) ->
                   Option.map (D.granted_activation grant) ~f:(fun ab -> ab.cost.mana)
                 | _ -> None)
             in
             List.concat_map def.statics ~f:(function
               | Continuous_grant { mods; _ } -> grants mods
               | _ -> [])
             @ List.concat_map def.activated ~f:(fun ab ->
               match ab.body with
               | Core (Apply_continuous { mods; _ }) -> grants mods
               | _ -> []))
        in
        if not (List.equal Cr_mana_cost.equal (costs printed) (costs actual))
        then report "%s activation costs differ from %s" name abilities;
        let sources =
          if String.equal mana "-"
          then []
          else String.split mana ~on:';' |> List.map ~f:(fun spec -> D.Mana_ability_spec.t_of_sexp (Sexp.of_string spec))
        in
        if not (List.equal D.Mana_ability_spec.equal def.mana_abilities sources)
        then report "%s automatic mana ability differs from %s" name mana;
        name
      | _ -> failwith line)
  in
  [%test_eq: string list] (D.registered_card_names ()) names;
  [%test_eq: string list] [] !mismatches
;;

let%test_unit "X activation excludes its own tap source and can choose zero" =
  let open Activation_test in
  let t = setup () in
  let vault = put t (mk_card ~types:[ Land ] "Treasure Vault") in
  I.add_mana t Seat_0 Colorless 3;
  activate t vault "Create X";
  choose t [ "X = 0" ];
  I.resolve_all_stack t;
  assert (Zone.equal vault.zone Graveyard && (I.mana_pool t Seat_0).c = 3)
;;

let%test_unit "Heliod pays Phyrexian mana and Urabrask needs three instant or sorcery casts" =
  let open Activation_test in
  let t = setup () in
  let heliod = creature t "Heliod, the Radiant Dawn" 4 in
  I.add_mana t Seat_0 Colorless 3;
  activate t heliod "Transform";
  I.resolve_all_stack t;
  assert (I.life t Seat_0 = 38 && String.equal (eval t heliod).name "Heliod, the Warped Eclipse");
  assert (Option.is_none (find t heliod "Transform"));
  let t = setup () in
  let ura = creature t "Urabrask" 4 in
  I.add_mana t Seat_0 (Color R) 1;
  assert (Option.is_none (find t ura "Transform"));
  for i = 1 to 3 do
    let name = sprintf "Free instant %d" i in
    let card = I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Instant ] name) in
    I.set_phase t ~active:Seat_0 Precombat_main;
    activate t card name;
    choose t [ Seat.to_string Seat_1 ];
    I.resolve_all_stack t
  done;
  activate t ura "Transform";
  I.resolve_all_stack t;
  choose t [ Seat.to_string Seat_1 ];
  I.resolve_all_stack t;
  assert (String.equal (eval t ura).name "The Great Work");
  assert (not (Evaluated_characteristics.is_creature (eval t ura)));
  let cruise = I.put_in_graveyard t ~owner:Seat_0 (mk_card ~generic:7 ~types:[ Sorcery ] "Treasure Cruise") in
  let other = I.put_in_graveyard t ~owner:Seat_2 (mk_card ~types:[ Instant ] "Borrowed instant") in
  for chapter = 2 to 3 do
    I.set_phase t ~active:Seat_0 Draw;
    ignore (pass_until_phase_or_prompt t ~stop_on:(fun _ _ -> Phase.equal (I.phase t) Precombat_main)
            : Engine_intf.Step_result.t);
    I.set_phase t ~active:Seat_0 Precombat_main;
    I.resolve_all_stack t;
    if chapter = 2 then (
      assert (Cr_object.counter_count ura (Generic "Lore") = 2);
      assert (
        List.count (I.battlefield t) ~f:(fun o -> String.equal (Cr_object.physical_name o) "Treasure Token")
        = 3))
  done;
  assert (String.equal (eval t ura).name "Urabrask");
  (* Three instants and three Treasures are one short. Cruise cannot delve itself. *)
  assert (Option.is_none (find t cruise "Treasure Cruise"));
  activate t other "Borrowed instant";
  choose t [ Seat.to_string Seat_1 ];
  I.resolve_all_stack t;
  assert (Zone.equal other.zone Exile)
;;

let%test_unit "Top, Bauble and Waker reveal private options and respect the selected order" =
  let open Activation_test in
  let t = setup () in
  let top = artifact t "Sensei's Divining Top" in
  let bauble = artifact t "Mishra's Bauble" in
  let waker = I.put_in_hand t ~owner:Seat_0 (mk_card "Waker of Waves") in
  let add name = I.put_on_top_of_library t ~owner:Seat_0 (mk_card name) in
  let a = add "First" in
  let b = add "Second" in
  let c = add "Third" in
  I.add_mana t Seat_0 (Color U) 3;
  activate t top "Look at top";
  I.resolve_all_stack t;
  choose t [ "Second → First → Third" ];
  let hand_size = List.length (I.hand t Seat_0) in
  activate t ~target:(Player Seat_0) bauble "Sacrifice";
  I.resolve_all_stack t;
  choose t [ "Second" ];
  assert (List.length (I.hand t Seat_0) = hand_size);
  activate t waker "[Channel]";
  I.resolve_all_stack t;
  choose t [ "First" ];
  assert (Zone.equal a.zone Hand && Zone.equal b.zone Graveyard && Zone.equal c.zone Library)
;;

let%test_unit "Moonsnare lets owner choose library end and Otawara can bounce own artifact land" =
  let open Activation_test in
  let t = setup () in
  let victim = artifact t "Mind Stone" in
  let seat = put t (mk_card ~types:[ Land; Artifact ] "Seat of the Synod") in
  let hand name = I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Artifact ] name) in
  let prototype = hand "Moonsnare Prototype" in
  let otawara = hand "Otawara, Soaring City" in
  I.add_mana t Seat_0 (Color U) 9;
  activate t ~target:(Permanent victim.id) prototype "[Channel]";
  I.resolve_all_stack t;
  choose t [ "Top" ];
  assert (Ids.Card_instance_id.equal (List.hd_exn (I.library t Seat_0)).id victim.id);
  activate t ~target:(Permanent seat.id) otawara "[Channel]";
  I.resolve_all_stack t;
  assert (Zone.equal seat.zone Hand)
;;

let%test_unit "graveyard targets, discard choices and K'rrik payment are respected" =
  let open Activation_test in
  let t = setup () in
  let frog = creature t "Psychic Frog" 1 in
  let ruin = put t (mk_card ~types:[ Land ] "Buried Ruin") in
  let greed = put t (mk_card ~types:[ Enchantment ] "Greed") in
  ignore (creature t "K'rrik, Son of Yawgmoth" 2 : Cr_object.t);
  let ring = I.put_in_graveyard t ~owner:Seat_0 (mk_card ~types:[ Artifact ] "Sol Ring") in
  let stone = I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Artifact ] "Mind Stone") in
  I.add_mana t Seat_0 Colorless 2;
  activate t frog "Discard";
  choose t [ "Mind Stone" ];
  I.resolve_all_stack t;
  activate t ~target:(Permanent ring.id) ruin "Return artifact";
  I.resolve_all_stack t;
  assert (Zone.equal ring.zone Hand && Zone.equal stone.zone Graveyard && power t frog = 2);
  activate t greed "Draw";
  I.resolve_all_stack t;
  assert (I.life t Seat_0 = 36)
;;

let%test_unit "Kwain offers each player a separate decision and Geier Reach asks each to discard" =
  let open Activation_test in
  let t = setup () in
  let kwain = creature t "Kwain, Itinerant Meddler" 1 in
  let sanitarium = put t (mk_card ~types:[ Land ] "Geier Reach Sanitarium") in
  let decide seat index =
    match Cr_engine.advance t with
    | Needs_decision { seat = s; prompt = Choose_options _; _ } ->
      assert (Seat.equal seat s);
      Cr_engine.apply_action t seat (Choose_option_indices [ index ]) |> Result.ok_or_failwith
    | _ -> failwith "Missing individual choice"
  in
  I.add_mana t Seat_0 Colorless 2;
  activate t kwain "Each player";
  I.resolve_all_stack t;
  List.iter Seat.all ~f:(fun seat -> decide seat (if Seat.equal seat Seat_1 then 0 else 1));
  assert (I.life t Seat_0 = 40 && I.life t Seat_1 = 41);
  let sizes () = List.map Seat.all ~f:(fun seat -> List.length (I.hand t seat)) in
  let before = sizes () in
  activate t sanitarium "Each player";
  I.resolve_all_stack t;
  List.iter Seat.all ~f:(fun seat -> decide seat 0);
  assert (List.equal Int.equal before (sizes ()))
;;

let%test_unit "land search and looting respect chosen cards" =
  let open Activation_test in
  let t = setup () in
  let vault = artifact t "Collector's Vault" in
  let bauble = artifact t "Wayfarer's Bauble" in
  let forest = I.put_on_top_of_library t ~owner:Seat_0 (mk_card ~types:[ Land ] "Forest") in
  let old = I.put_in_hand t ~owner:Seat_0 (mk_card "Discard this") in
  I.add_mana t Seat_0 Colorless 4;
  activate t bauble "Activate:";
  I.resolve_all_stack t;
  choose t [ "Forest" ];
  assert (Zone.equal forest.zone Battlefield && forest.tapped);
  activate t vault "Loot";
  I.resolve_all_stack t;
  choose t [ "Discard this" ];
  assert (Zone.equal old.zone Graveyard);
  assert (List.exists (I.battlefield t) ~f:(fun o -> String.equal (Cr_object.physical_name o) "Treasure Token"))
;;

let%test_unit "Tezzeret pays loyalty before resolving the ultimate" =
  let open Activation_test in
  let t = setup () in
  let walker = artifact t "Tezzeret, Master of the Bridge" in
  Cr_object.add_counters walker Loyalty 8;
  let rock = I.put_on_top_of_library t ~owner:Seat_0 (mk_card ~types:[ Artifact ] "Mind Stone") in
  let other = I.put_on_top_of_library t ~owner:Seat_0 (mk_card "Test Bear") in
  activate t walker "-8";
  assert (Zone.equal walker.zone Graveyard && Zone.equal rock.zone Library);
  I.resolve_all_stack t;
  assert (Zone.equal rock.zone Battlefield && Zone.equal other.zone Exile)
;;

module Card_choice_test = struct
  open Activation_test

  let card t name = I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Sorcery ] name)
  let top t name = I.put_on_top_of_library t ~owner:Seat_0 (mk_card name)
  let cast t name =
    let spell = card t name in
    activate t spell name;
    I.resolve_all_stack t
  ;;

  let%test_unit "scry and surveil finish before their draws, including reordering" =
    let t = setup () in
    let a = top t "Alpha" in
    let b = top t "Beta" in
    cast t "Preordain";
    assert (Zone.equal b.zone Library);
    choose t [];
    choose t [ "Alpha"; "Beta" ];
    assert (Zone.equal a.zone Hand && Zone.equal b.zone Library);
    let grave = top t "Surveilled" in
    cast t "Consider";
    choose t [ "Surveilled" ];
    assert (Zone.equal grave.zone Graveyard && Zone.equal b.zone Hand)
  ;;

  let%test_unit "Ponder, Brainstorm and Iteration respect all named destinations" =
    let t = setup () in
    let a = top t "Alpha" in
    let b = top t "Beta" in
    let c = top t "Gamma" in
    cast t "Ponder";
    choose t [ "Alpha"; "Gamma"; "Beta" ];
    choose t [ "Keep" ];
    assert (Zone.equal a.zone Hand);
    cast t "Brainstorm";
    choose t [ "Gamma"; "Alpha" ];
    assert (Ids.Card_instance_id.equal (List.hd_exn (I.library t Seat_0)).id c.id);
    let d = top t "Delta" in
    cast t "Expressive Iteration";
    choose t [ "Gamma" ];
    choose t [ "Delta" ];
    assert (Zone.equal c.zone Hand && Zone.equal b.zone Hand && Zone.equal a.zone Exile);
    assert (Ids.Card_instance_id.equal (List.last_exn (I.library t Seat_0)).id d.id)
  ;;

  let%test_unit "discard, then untap chosen lands including opposing lands" =
    let t = setup () in
    let a = top t "Alpha" in
    let b = top t "Beta" in
    let island = I.put_on_battlefield t ~owner:Seat_1 ~tapped:true (mk_card ~types:[ Land ] "Island") in
    cast t "Frantic Search";
    choose t [ "Alpha"; "Beta" ];
    assert (island.tapped && Zone.equal a.zone Graveyard && Zone.equal b.zone Graveyard);
    choose t [ "Island" ];
    assert (not island.tapped)
  ;;

  let%test_unit "private library access reveals only the current top to the controller" =
    List.iter [ "Mystic Forge"; "Bolas's Citadel"; "The Reality Chip" ] ~f:(fun name ->
      let t = setup () in
      let hidden = top t "Hidden" in
      let visible = top t "Visible" in
      ignore (artifact t name : Cr_object.t);
      let knows seat id =
        List.exists (Cr_engine.project_for_seat t seat).privately_revealed_to_me
          ~f:(fun (_, c) -> Ids.Card_instance_id.equal id c.instance_id)
      in
      assert (knows Seat_0 visible.id && not (knows Seat_0 hidden.id) && not (knows Seat_1 visible.id));
      I.check_hidden_info_invariant t)
  ;;

  let%test_unit "Mystic Forge and Citadel offer distinct payments for the same library card" =
    let t = setup () in
    ignore (artifact t "Mystic Forge" : Cr_object.t);
    ignore (artifact t "Bolas's Citadel" : Cr_object.t);
    let spell = I.put_on_top_of_library t ~owner:Seat_0
        (mk_card ~types:[ Artifact ] ~generic:2 "Relic") in
    I.add_mana t Seat_0 Colorless 2;
    assert (Option.is_some (find t spell "[Citadel]"));
    activate t spell "[Top]";
    I.resolve_all_stack t;
    assert (Zone.equal spell.zone Battlefield && I.life t Seat_0 = 40)
  ;;

  let%test_unit "delve, retrace and Bitter Triumph honor the selected card" =
    let t = setup () in
    let a = I.put_in_graveyard t ~owner:Seat_0 (mk_card "Keep") in
    let b = I.put_in_graveyard t ~owner:Seat_0 (mk_card "Exile this") in
    let cruise = I.put_in_hand t ~owner:Seat_0 (mk_card ~generic:1 ~types:[ Sorcery ] "Treasure Cruise") in
    activate t cruise "Treasure Cruise";
    choose t [ "Exile this" ];
    I.resolve_all_stack t;
    assert (Zone.equal a.zone Graveyard && Zone.equal b.zone Exile);
    let jab = I.put_in_graveyard t ~owner:Seat_0 (mk_card ~types:[ Sorcery ] "Flame Jab") in
    let mountain = I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Land ] "Mountain") in
    activate t ~target:(Player Seat_1) jab "Retrace";
    choose t [ "Mountain" ];
    I.resolve_all_stack t;
    assert (Zone.equal mountain.zone Graveyard && I.life t Seat_1 = 39);
    let victim = creature t "Victim" 1 in
    let discard = card t "Spare" in
    let bitter = card t "Bitter Triumph" in
    activate t ~target:(Permanent victim.id) bitter "Bitter";
    choose t [ "Spare" ];
    I.resolve_all_stack t;
    assert (Zone.equal discard.zone Graveyard && Zone.equal victim.zone Graveyard && I.life t Seat_0 = 40)
  ;;

  let%test_unit "Forked Bolt divides damage and Clever Concealment phases only selected permanents" =
    let t = setup () in
    let bolt = card t "Forked Bolt" in
    activate t ~target:(Player Seat_1) bolt "Forked";
    choose t [ Seat.to_string Seat_2 ];
    I.resolve_all_stack t;
    assert (I.life t Seat_1 = 39 && I.life t Seat_2 = 39);
    let a = creature t "Alpha" 1 in
    let b = creature t "Beta" 1 in
    let aura = I.put_on_battlefield t ~owner:Seat_1 (mk_card ~types:[ Enchantment ] "Curiosity") in
    I.attach_to t ~attachment_id:aura.id ~target_id:a.id;
    cast t "Clever Concealment";
    choose t [ "Alpha" ];
    I.resolve_all_stack t;
    assert (a.phased_out && aura.phased_out && not b.phased_out)
  ;;
end

module Card_mechanic_test = struct
  open Activation_test
  open Card_choice_test

  let hand t ?(types = [ Card.Card_type.Creature ]) ?(power = 2) name =
    I.put_in_hand t ~owner:Seat_0 (mk_card ~types ~power ~toughness:3 name)
  ;;

  let play t ?target obj label =
    activate t ?target obj label;
    I.resolve_all_stack t
  ;;

  let advance_to t phase =
    ignore (pass_until_phase_or_prompt t ~stop_on:(fun _ _ -> Phase.equal (I.phase t) phase)
            : Engine_intf.Step_result.t)
  ;;

  let%test_unit "a disguised Falcon is concealed on stack and battlefield and donates chosen permanents" =
    let t = setup () in
    let falcon = hand t "Coveted Falcon" in
    let gift = artifact t "Gift" in
    I.add_mana t Seat_0 Colorless 4;
    I.add_mana t Seat_0 (Color U) 1;
    activate t falcon "Disguise";
    let view = Cr_engine.project_for_seat t Seat_1 in
    assert (String.equal (List.hd_exn view.stack).card_name "Face-down creature");
    I.resolve_all_stack t;
    assert (falcon.face_down && Evaluated_characteristics.has_keyword (eval t falcon) (Ward 2));
    let view = Cr_engine.project_for_seat t Seat_1 in
    assert (not (String.is_substring (Sexp.to_string (View.Seat_view.sexp_of_t view)) ~substring:"Coveted Falcon"));
    let bolt = card t "Forked Bolt" in
    activate t ~target:(Player Seat_1) bolt "Forked";
    (match I.pending_prompt t with
     | Some (_, Choose_options { options; _ }) ->
       assert (List.exists options ~f:(String.is_substring ~substring:"Face-down creature"));
       assert (not (List.exists options ~f:(String.is_substring ~substring:"Coveted Falcon")))
     | _ -> assert false);
    choose t [ "Deal 2" ];
    I.resolve_all_stack t;
    activate t falcon "Turn face up";
    assert (not falcon.face_down);
    let count = List.length (I.hand t Seat_0) in
    choose t [ "Gift" ];
    choose t [ Seat.to_string Seat_2 ];
    I.resolve_all_stack t;
    assert (Seat.equal gift.controller Seat_2 && List.length (I.hand t Seat_0) = count + 1)
  ;;

  let%test_unit "Offspring creates a one-power copy that also triggers" =
    let t = setup () in
    let mage = hand t "Coruscation Mage" in
    I.add_mana t Seat_0 (Color R) 4;
    play t mage "Offspring";
    let token = List.find_exn (I.battlefield t) ~f:(fun o -> o.is_token) in
    assert (power t token = 1);
    cast t "Noncreature";
    order_triggers t Seat_0 2;
    I.resolve_all_stack t;
    assert (I.life t Seat_1 = 38)
  ;;

  let%test_unit "Warp exiles at end step, then allows a later normal cast" =
    let t = setup () in
    let obj = hand t "Haliya, Guided by Light" in
    I.add_mana t Seat_0 (Color W) 1;
    play t obj "Warp";
    assert (I.life t Seat_0 = 41);
    I.set_phase t ~active:Seat_0 Postcombat_main;
    advance_to t End_step;
    order_triggers t Seat_0 2;
    assert (not (I.has_play_permission t Seat_0 obj));
    I.set_phase t ~active:Seat_0 End_step;
    I.resolve_all_stack t;
    assert (Zone.equal obj.zone Exile);
    I.set_phase t ~active:Seat_0 Cleanup;
    ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
    I.set_phase t ~active:Seat_0 Precombat_main;
    assert (Option.is_none (find t obj "Warp"));
    play t obj "Exile";
    assert (Zone.equal obj.zone Battlefield)
  ;;

  let%test_unit "Harnfel is an artifact and discards the selected card to exile two" =
    let t = setup () in
    let birgi = hand t "Birgi, God of Storytelling" in
    let discard = card t "Discard this" in
    I.add_mana t Seat_0 (Color R) 5;
    play t birgi "Harnfel";
    assert (Evaluated_characteristics.is_artifact (eval t birgi));
    activate t birgi "Discard a card";
    choose t [ "Discard this" ];
    I.resolve_all_stack t;
    assert (Zone.equal discard.zone Graveyard && List.length (I.exile t Seat_0) = 2)
  ;;

  let%test_unit "both halves of Revival have distinct targets and costs" =
    let t = setup () in
    let small = I.put_in_graveyard t ~owner:Seat_0 (mk_card ~generic:3 ~power:2 ~toughness:3 "Small") in
    let big = I.put_in_graveyard t ~owner:Seat_0 (mk_card ~generic:4 "Big") in
    let revival = card t "Revival" in
    I.add_mana t Seat_0 (Color B) 4;
    I.add_mana t Seat_0 (Color W) 4;
    assert (Option.is_none (find t ~target:(Permanent big.id) revival "Revival"));
    play t ~target:(Permanent small.id) revival "Revival";
    assert (Zone.equal small.zone Battlefield);
    let revenge = card t "Revival" in
    play t ~target:(Player Seat_2) revenge "Revenge";
    assert (I.life t Seat_0 = 80 && I.life t Seat_2 = 20)
  ;;

  let%test_unit "Torrential Gearhulk casts a real spell and exiles it after resolution" =
    let t = setup () in
    let inst = I.put_in_graveyard t ~owner:Seat_0 (mk_card ~types:[ Instant ] ~generic:9 "Instant") in
    let gear = hand t "Torrential Gearhulk" in
    play t gear "Torrential";
    choose t [ "Cast Instant" ];
    assert (Zone.equal inst.zone Stack && List.length (I.stack_entries t) = 1);
    I.resolve_all_stack t;
    assert (Zone.equal inst.zone Exile)
  ;;

  let%test_unit "Infernal Grasp loses its only target before resolution" =
    let t = setup () in
    let victim = creature t "Target" 4 in
    let grasp = card t "Infernal Grasp" in
    let rescue = hand t ~types:[ Instant ] "Clever Concealment" in
    activate t ~target:(Permanent victim.id) grasp "Infernal";
    activate t rescue "Clever";
    choose t [ "Target" ];
    I.resolve_all_stack t;
    assert (victim.phased_out && Zone.equal victim.zone Battlefield);
    assert (Zone.equal grasp.zone Graveyard && I.life t Seat_0 = 40)
  ;;

  let%test_unit "each Grapeshot copy can retarget and triggers magecraft" =
    let t = setup () in
    ignore (creature t "Archmage Emeritus" 2 : Cr_object.t);
    cast t "First spell";
    cast t "Second spell";
    let shot = card t "Grapeshot" in
    let before = List.length (I.hand t Seat_0) in
    activate t ~target:(Player Seat_1) shot "Grapeshot";
    (* Cast and copy trigger magecraft in different priority rounds. *)
    choose t [ "Archmage Emeritus"; "Grapeshot (Storm)" ];
    I.resolve_all_stack t;
    choose t [ Seat.to_string Seat_2 ];
    choose t [ Seat.to_string Seat_3 ];
    order_triggers t Seat_0 2;
    I.resolve_all_stack t;
    assert (List.length (I.hand t Seat_0) = before + 2);
    List.iter [ Seat.Seat_1; Seat_2; Seat_3 ] ~f:(fun seat -> assert (I.life t seat = 39))
  ;;

  let%test_unit "ward on Forked Bolt's second target counters the whole spell" =
    let t = setup () in
    let warded = I.put_on_battlefield t ~owner:Seat_1 (mk_card ~power:1 ~toughness:3 "Face-down creature") in
    let bolt = card t "Forked Bolt" in
    activate t ~target:(Player Seat_2) bolt "Forked";
    choose t [ "Face-down creature" ];
    I.resolve_all_stack t;
    assert (warded.damage_marked = 0 && I.life t Seat_2 = 40 && Zone.equal bolt.zone Graveyard)
  ;;

  let%test_unit "Gearhulk cannot cast Drown in the Loch when neither mode is legal" =
    let t = setup () in
    let drown = I.put_in_graveyard t ~owner:Seat_0 (mk_card ~types:[ Instant ] "Drown in the Loch") in
    let gear = I.put_in_hand t ~owner:Seat_0
      (mk_card ~types:[ Artifact; Creature ] ~power:5 ~toughness:6 ~generic:6 "Torrential Gearhulk") in
    I.add_mana t Seat_0 Colorless 6;
    play t gear "Torrential";
    (match I.pending_prompt t with
     | Some (_, Choose_options { options = [ "Decline" ]; _ }) -> choose t [ "Decline" ]
     | _ -> assert false);
    assert (Zone.equal drown.zone Graveyard)
  ;;

  let%test_unit "Khârn prevents damage and the previous controller draws two" =
    let t = setup () in
    let kharn = creature t "Khârn the Betrayer" 5 in
    let before = List.length (I.hand t Seat_0) in
    let jab = card t "Flame Jab" in
    play t ~target:(Permanent kharn.id) jab "Flame Jab";
    choose t [ Seat.to_string Seat_3 ];
    I.resolve_all_stack t;
    assert (kharn.damage_marked = 0 && Seat.equal (eval t kharn).controller Seat_3);
    assert (List.length (I.hand t Seat_0) = before + 2)
  ;;

  let%test_unit "Yes Man adds a quest counter after donation and the owner gets the Soldiers" =
    let t = setup () in
    let robot = creature t "Yes Man, Personal Securitron" 2 in
    let before = List.length (I.hand t Seat_0) in
    activate t robot "Donate Yes Man";
    choose t [ Seat.to_string Seat_2 ];
    I.resolve_all_stack t;
    assert (Seat.equal (eval t robot).controller Seat_2 && Cr_object.counter_count robot Quest = 1);
    assert (List.length (I.hand t Seat_0) = before + 2);
    Cr_object.add_counters robot Quest 2;
    let exile = card t "Swords to Plowshares" in
    play t ~target:(Permanent robot.id) exile "Swords";
    assert (
      List.count (I.battlefield t) ~f:(fun o ->
        o.tapped
        && o.is_token
        && Seat.equal o.controller Seat_0
        && String.equal (Cr_object.physical_name o) "Soldier Token")
      = 3)
  ;;

  let%test_unit "Harmless Offering gives Khârn to the named opponent, the donor draws" =
    let t = setup () in
    let kharn = creature t "Khârn the Betrayer" 5 in
    let before = List.length (I.hand t Seat_0) in
    let offering = card t "Harmless Offering" in
    activate t ~target:(Permanent kharn.id) offering "Harmless";
    choose t [ Seat.to_string Seat_2 ];
    I.resolve_all_stack t;
    assert (Seat.equal (eval t kharn).controller Seat_2);
    assert (List.length (I.hand t Seat_0) = before + 2)
  ;;

  let%test_unit "Promise of Loyalty's restriction ends with the last vow counter" =
    let t = setup () in
    let keep = creature t "Keep" 3 in
    let other = creature t "Other" 2 in
    cast t "Promise of Loyalty";
    choose t [ "Keep" ];
    let restricted () = List.mem (eval t keep).cant_attack_seats Seat_0 ~equal:Seat.equal in
    assert (Zone.equal other.zone Graveyard && restricted ());
    assert (Cr_object.remove_counters keep Vow 1 = 1);
    assert (not (restricted ()))
  ;;

  let%test_unit "Wedding Ring mirrors its partner's draw and life gain only on their turn" =
    let t = setup () in
    ignore (artifact t "Wedding Ring" : Cr_object.t);
    ignore (I.put_on_battlefield t ~owner:Seat_2 (mk_card ~types:[ Artifact ] "Wedding Ring") : Cr_object.t);
    let before = List.length (I.hand t Seat_2) in
    let ally = creature t "Ally" 3 in
    let removal = card t "Swords to Plowshares" in
    play t ~target:(Permanent ally.id) removal "Swords";
    assert (I.life t Seat_0 = 43 && I.life t Seat_2 = 43);
    I.set_phase t ~active:Seat_0 Draw;
    advance_to t Precombat_main;
    assert (List.length (I.hand t Seat_2) = before + 1)
  ;;

  let%test_unit "Black Market Connections charges only for chosen modes" =
    let t = setup () in
    ignore (put t (mk_card ~types:[ Enchantment ] "Black Market Connections") : Cr_object.t);
    I.set_phase t ~active:Seat_0 Draw;
    advance_to t Precombat_main;
    let before = List.length (I.hand t Seat_0) in
    I.set_phase t ~active:Seat_0 Precombat_main;
    I.resolve_all_stack t;
    choose t [ "Hire"; "Sell" ];
    assert (I.life t Seat_0 = 36 && List.length (I.hand t Seat_0) = before);
    assert (List.count (I.battlefield t) ~f:(fun o -> o.is_token) = 2);
    let mercenary = List.find_exn (I.battlefield t) ~f:(fun o ->
      o.is_token && String.equal (Cr_object.physical_name o) "Shapeshifter Token") in
    assert (Evaluated_characteristics.has_creature_type (eval t mercenary) "Vampire");
    assert (Evaluated_characteristics.has_creature_type (eval t mercenary) "Wizard")
  ;;

  let%test_unit "Tandem Lookout pairs and unpairs when a creature leaves" =
    let t = setup () in
    let ally = creature t "Ally" 1 in
    let lookout = hand t "Tandem Lookout" in
    play t lookout "Tandem";
    choose t [ "Ally" ];
    assert (Option.equal Ids.Card_instance_id.equal ally.paired_with (Some lookout.id));
    let removal = card t "Swords to Plowshares" in
    play t ~target:(Permanent ally.id) removal "Swords";
    assert (Option.is_none lookout.paired_with)
  ;;

  let%test_unit "a planeswalker can be attacked directly and is not an artifact" =
    let t = setup () in
    let walker = I.put_on_battlefield t ~owner:Seat_1
        (mk_card ~types:[ Artifact ] "Tezzeret, Master of the Bridge") in
    Cr_object.add_counters walker Loyalty 5;
    let attacker = creature t "Attacker" 3 in
    attacker.summoning_sick <- false;
    assert (not (Evaluated_characteristics.is_artifact (eval t walker)));
    I.set_phase t ~active:Seat_0 Declare_attackers;
    ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
    action t (Declare_attackers [ { attacker = attacker.id; defender = Seat_1 } ]);
    choose t [ "Tezzeret" ];
    advance_to t End_combat;
    assert (I.life t Seat_1 = 40 && Cr_object.counter_count walker Loyalty = 2)
  ;;

  let%test_unit "Sorin transforms after gaining three and spends loyalty once per turn" =
    let t = setup () in
    let sorin = creature t "Sorin of House Markov" 1 in
    let ally = creature t "Ally" 3 in
    let removal = card t "Swords to Plowshares" in
    play t ~target:(Permanent ally.id) removal "Swords";
    I.set_phase t ~active:Seat_0 End_combat;
    advance_to t Postcombat_main;
    I.set_phase t ~active:Seat_0 Postcombat_main;
    I.resolve_all_stack t;
    assert (String.equal (eval t sorin).name "Sorin, Ravenous Neonate");
    assert (Cr_object.counter_count sorin Loyalty = 3);
    play t ~target:(Player Seat_1) sorin "Deal damage";
    assert (I.life t Seat_1 = 37 && Option.is_none (find t sorin "Create a Food"));
    let fell = card t "Fell the Profane" in
    I.set_phase t ~active:Seat_0 Postcombat_main;
    play t ~target:(Permanent sorin.id) fell "Fell the Profane";
    assert (Zone.equal sorin.zone Graveyard)
  ;;

  let%test_unit "Trouble in Pairs suppresses only opposing extra turns" =
    List.iter [ Seat.Seat_0; Seat_2 ] ~f:(fun seat ->
      let t = setup () in
      ignore (put t (mk_card ~types:[ Enchantment ] "Trouble in Pairs") : Cr_object.t);
      I.grant_extra_turn t seat;
      I.set_phase t ~active:Seat_0 Cleanup;
      ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
      assert (Seat.equal (I.active_seat t) (if Seat.equal seat Seat_0 then Seat_0 else Seat_1)))
  ;;

  let%test_unit "Untimely Malfunction redirects a spell and can stop two blockers" =
    let t = setup () in
    let a = creature t "Alpha" 1 in
    let b = creature t "Beta" 2 in
    let spell = card t "Swords to Plowshares" in
    let trick = hand t ~types:[ Instant ] "Untimely Malfunction" in
    activate t ~target:(Permanent a.id) spell "Swords";
    activate t trick "Untimely";
    choose t [ "Redirect" ];
    I.resolve_all_stack t;
    choose t [ "Beta" ];
    I.resolve_all_stack t;
    assert (Zone.equal a.zone Battlefield && Zone.equal b.zone Exile);
    let c = creature t "Gamma" 3 in
    let trick = card t "Untimely Malfunction" in
    activate t trick "Untimely";
    choose t [ "can't block" ];
    choose t [ "Alpha"; "Gamma" ];
    I.resolve_all_stack t;
    assert ((Option.exists (I.evaluated_object t a.id) ~f:(fun ev -> ev.cant_block)) && (Option.exists (I.evaluated_object t c.id) ~f:(fun ev -> ev.cant_block)))
  ;;
end

module Cast_payment_test = struct
  open Activation_test

  let with_treasures count =
    let spell =
      { (Cr_card_dsl.Card_def.default ~name:"Test Treasures" ~coverage:Full) with
        spell =
          Resolve (Core (Create_token { who = Controller; tokens = `Batch [ Cr_card_dsl.Token_spec.treasure ]; count = Const count }))
      }
    in
    let t = setup ~extra_defs:(String.Map.singleton spell.name spell) () in
    Card_choice_test.cast t spell.name;
    let tokens = List.filter (I.battlefield t) ~f:(fun o -> o.is_token) in
    assert (List.length tokens = count);
    t, tokens
  ;;

  let%test_unit "Role Reversal announces both targets before sacrificing its first target for mana" =
    let t, tokens = with_treasures 1 in
    let first = List.hd_exn tokens in
    let other =
      I.put_on_battlefield t ~owner:Seat_1 (mk_card ~types:[ Artifact ] "Other artifact")
    in
    let spell =
      I.put_in_hand t ~owner:Seat_0 (mk_card ~types:[ Sorcery ] ~colored:[ U; U; R ] "Role Reversal")
    in
    I.add_mana t Seat_0 (Color U) 2;
    activate t ~target:(Permanent first.id) spell "Role Reversal";
    assert (Zone.equal first.zone Battlefield && Zone.equal spell.zone Stack);
    choose t [ "Other artifact" ];
    assert (Zone.equal first.zone Outside_game);
    I.resolve_all_stack t;
    assert (Zone.equal spell.zone Graveyard && Seat.equal (eval t other).controller Seat_1)
  ;;

  let%test_unit "Untimely Malfunction can target a Treasure spent on its own cost" =
    let t, tokens = with_treasures 2 in
    let a = List.hd_exn tokens and b = List.last_exn tokens in
    let spell =
      I.put_in_hand t ~owner:Seat_0
        (mk_card ~types:[ Instant ] ~generic:1 ~colored:[ R ] "Untimely Malfunction")
    in
    activate t spell "Untimely";
    choose t [ "Destroy target artifact" ];
    assert (Zone.equal a.zone Battlefield && Zone.equal b.zone Battlefield);
    choose t [ sprintf "#%d)" (Ids.Card_instance_id.to_int a.id) ];
    assert (Zone.equal a.zone Outside_game && Zone.equal b.zone Outside_game);
    let item = List.hd_exn (I.stack_entries t) in
    assert (Option.equal Action.Target.equal item.target (Some (Permanent a.id)));
    I.resolve_all_stack t;
    assert (Zone.equal spell.zone Graveyard && List.is_empty (I.stack_entries t))
  ;;
end

let%test_unit "Emry grants one cast of this graveyard object, even for a free Bauble" =
  let open Activation_test in
  let t = setup () in
  let emry = creature t "Emry, Lurker of the Loch" 1 in
  let bauble = I.put_in_graveyard t ~owner:Seat_0 (mk_card ~types:[ Artifact ] "Mishra's Bauble") in
  ignore (I.put_on_top_of_library t ~owner:Seat_0 (mk_card "Revealed") : Cr_object.t);
  assert (Option.is_none (find t bauble "[GY]"));
  activate t ~target:(Permanent bauble.id) emry "Enable casting";
  I.resolve_all_stack t;
  let second = I.put_in_graveyard t ~owner:Seat_0 (mk_card ~types:[ Artifact ] "Another artifact") in
  emry.tapped <- false;
  I.set_phase t ~active:Seat_0 Precombat_main;
  activate t ~target:(Permanent second.id) emry "Enable casting";
  I.resolve_all_stack t;
  assert (Option.is_some (find t second "[GY]"));
  activate t bauble "[GY]";
  I.resolve_all_stack t;
  assert (Zone.equal bauble.zone Battlefield);
  activate t ~target:(Player Seat_0) bauble "Sacrifice";
  I.resolve_all_stack t;
  choose t [ "Revealed" ];
  assert (Zone.equal bauble.zone Graveyard && Option.is_none (find t bauble "[GY]"));
  assert (Option.is_some (find t second "[GY]"));
  I.set_phase t ~active:Seat_0 Cleanup;
  ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
  I.set_phase t ~active:Seat_0 Precombat_main;
  assert (Option.is_none (find t second "[GY]"))
;;

let%test_unit "mandatory blocking fallback handles evasion, menace, and optional partners" =
  let open Activation_test in
  let check card ~helpers ~expected =
    let t = setup () in
    I.set_life t Seat_1 45;
    let attacker = I.put_on_battlefield t ~owner:Seat_1 card in
    let kharn = creature t "Khârn the Betrayer" 5 in
    for _ = 1 to helpers do
      ignore (put t (mk_card ~power:1 ~toughness:1 ~keywords:[ Reach ] "Ally") : Cr_object.t)
    done;
    I.set_hold_priority t Seat_0 false;
    I.set_phase t ~active:Seat_1 Declare_attackers;
    ignore (Cr_engine.advance t : Engine_intf.Step_result.t);
    Cr_engine.apply_action t Seat_1 (Declare_attackers [ { attacker = attacker.id; defender = Seat_0 } ])
    |> Result.ok_or_failwith;
    let step = pass_until_phase_or_prompt t ~stop_on:(fun _ p ->
      match p with Declare_blockers _ -> true | _ -> false)
    in
    match step with
    | Needs_decision { seat = Seat_0; prompt = Declare_blockers _ as prompt; _ } ->
      if expected > 0 then (
        assert (Result.is_error (Cr_engine.apply_action t Seat_0 (Declare_blockers [])));
        assert (List.is_empty (I.combat_blockers t)));
      let fallback = Cr_engine.fallback_action t prompt in
      assert (List.is_empty (I.combat_blockers t));
      action t fallback;
      let blocks = I.combat_blockers t in
      assert (List.length blocks = expected);
      if expected > 0 then
        assert (List.exists blocks ~f:(fun (blocker, atk) ->
          Ids.Card_instance_id.equal blocker kharn.id && Ids.Card_instance_id.equal atk attacker.id))
    | _ -> failwith "Expected a declaration of blockers"
  in
  let menace = find_pod_card (load_playgroup_pod ()) "Elenda, Saint of Dusk" in
  check (mk_card ~power:2 ~toughness:2 "Attacker") ~helpers:1 ~expected:1;
  check menace ~helpers:1 ~expected:2;
  check menace ~helpers:0 ~expected:0;
  check (mk_card ~keywords:[ Flying ] ~power:2 ~toughness:2 "Flyer") ~helpers:1 ~expected:0
;;

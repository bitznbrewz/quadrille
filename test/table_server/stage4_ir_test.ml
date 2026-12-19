open! Core
open Quadrille_protocol
open Quadrille_rules
open Quadrille_table_server
open Cr_types
module D = Cr_card_dsl
module I = Cr_engine.Inspect

(* Use names absent from the registry. Exercise the public compiler path, the persisted
   envelope and the same announced actions as a player. *)
let card = Card_compiler_test.mk_card
let oracle = Rules_deck.card_ref_to_enriched_oracle

let instant ?(mana_cost = "{0}") name =
  card ~is_permanent:false ~type_line:"Instant" ~mana_cost name
;;

let compile card ir =
  let def, warnings =
    Card_compiler.lower_cr_dsl_json ~card (Yojson.Safe.from_string ir)
    |> Result.ok_or_failwith
  in
  assert (not (D.has_builtin def.name));
  [%test_eq: string list] [] warnings;
  [%test_eq: D.Coverage_tier.t] Full def.coverage;
  let restored = D.Card_def.t_of_yojson (D.Card_def.yojson_of_t def) in
  [%test_eq: D.Card_def.t] def restored;
  def.name, restored
;;

let game definitions =
  let t =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 405)
      ~seed:1042
      ~enable_talk:false
      ~decks:(List.take Sample_decks.default_pod 2)
      ~extra_defs:(String.Map.of_alist_exn definitions)
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants t true;
  List.iter (I.seats t) ~f:(fun s -> I.set_hold_priority t s true);
  I.set_phase t ~active:Seat_0 Precombat_main;
  t
;;

let priority t =
  match Cr_engine.advance t with
  | Needs_decision { seat; prompt = Priority choices; _ } ->
    I.check_hidden_info_invariant t;
    seat, choices
  | step -> raise_s [%message "Expected priority" (step : Engine_intf.Step_result.t)]
;;

let index ?target choices (obj : Cr_object.t) =
  List.find_mapi choices ~f:(fun index -> function
    | Action.Legal_choice.Cast_spell { card_id; target = selected; _ } ->
      Option.some_if
        (Ids.Card_instance_id.equal card_id obj.id
         && Option.equal Action.Target.equal selected target)
        index
    | Pass | Play_land _ | Special_action _ -> None)
;;

let cast ?target t obj =
  let seat, choices = priority t in
  [%test_eq: Seat.t] Seat_0 seat;
  let index =
    index ?target choices obj |> Option.value_exn ~message:(Cr_object.physical_name obj)
  in
  Cr_engine.apply_action t seat (Choose_legal_index { index; mana_constraint = None })
  |> Result.ok_or_failwith;
  [%test_eq: Zone.t] Stack obj.zone;
  I.resolve_all_stack t;
  Cr_engine.invariant t
;;

let in_hand t card = I.put_in_hand t ~owner:Seat_0 (oracle card)
let put ?(owner = Seat.Seat_0) t card = I.put_on_battlefield t ~owner (oracle card)
let evaluated t (obj : Cr_object.t) = I.evaluated_object t obj.id |> Option.value_exn

let%test_unit "CR 613. A compiled Aura changes layers 4, 5, 6 and 7 only while attached" =
  let aura =
    card ~type_line:"Enchantment — Aura" ~oracle_text:"Enchant creature" "Insect Binding"
  in
  let victim =
    card
      ~type_line:"Creature — Bird"
      ~mana_cost:"{3}{R}"
      ~power:"4"
      ~toughness:"3"
      ~oracle_text:"Flying"
      "Crimson Heron"
  in
  let release = instant "End the Binding" in
  let t =
    game
      [ compile
          aura
          {|{"spell":{"kind":"permanent_aura","enchant":{"domain":"creature"}},
           "statics":[{"kind":"continuous_grant","cond":"always","filter":"attached_to_source",
             "mods":[{"kind":"set_types_and_subtypes","types":["Creature"],"subtypes":["Insect"]},
                     {"kind":"set_colors","colors":[]},"remove_all_abilities",
                     {"kind":"set_base_pt","power":1,"toughness":1}]}]}|}
      ; compile victim {|{"extra_keywords":["flying"]}|}
      ; compile
          release
          {|{"spell":{"kind":"move_object","destination":"destroy",
                   "target":{"domain":"permanent","filter":{"type":"Enchantment"}}}}|}
      ]
  in
  let bird = put t ~owner:Seat_1 victim in
  let before = evaluated t bird in
  assert (Evaluated_characteristics.has_keyword before Flying);
  [%test_eq: Card.Color.t list] [ R ] before.colors;
  let enchantment = in_hand t aura in
  let removal = in_hand t release in
  cast t enchantment ~target:(Permanent bird.id);
  [%test_eq: Ids.Card_instance_id.t option] (Some bird.id) enchantment.attached_to;
  let ev = evaluated t bird in
  [%test_eq: Card.Card_type.t list] [ Creature ] ev.types;
  [%test_eq: Subtype.t list] [ Creature_type "Insect" ] ev.subtypes;
  [%test_eq: Card.Color.t list] [] ev.colors;
  [%test_eq: Cr_keyword.t list] [] ev.keywords;
  assert ev.abilities_removed;
  [%test_eq: int option * int option] (Some 1, Some 1) (ev.power, ev.toughness);
  cast t removal ~target:(Permanent enchantment.id);
  [%test_eq: Zone.t] Graveyard enchantment.zone;
  [%test_eq: Evaluated_characteristics.t] before (evaluated t bird)
;;

let%test_unit "CR 208.2a, 601.2f. A compiled CDA and cost reduction track different \
               filters"
  =
  let reducer = card ~type_line:"Artifact" "Foundry Discount" in
  let machine = card ~type_line:"Artifact" "Spare Machine" in
  let creature =
    card
      ~type_line:"Creature — Construct"
      ~power:"*"
      ~toughness:"*"
      ~mana_cost:"{3}"
      ~cmc:3
      "Counting Construct"
  in
  let spell = instant ~mana_cost:"{3}" "Expensive Study" in
  let t =
    game
      [ compile
          reducer
          {|{"statics":[{"kind":"cost_modifier","applies_to":"you","filter":{"type":"Creature"},
             "delta":{"scale":[-1,{"count_objects":{"and":[{"type":"Artifact"},{"controlled_by":"you"}]}}]}}]}|}
      ; compile
          creature
          {|{"statics":[{"kind":"continuous_grant","filter":"self",
             "mods":[{"kind":"set_cda_pt","power":{"count_objects":{"type":"Artifact"}},
                      "toughness":"controller_hand_size"}]}]}|}
      ; compile spell {|{"spell":{"kind":"draw","count":1}}|}
      ]
  in
  let obj = in_hand t creature in
  let other = in_hand t spell in
  ignore (put t reducer : Cr_object.t);
  ignore (put t ~owner:Seat_1 machine : Cr_object.t);
  I.add_mana t Seat_0 Colorless 1;
  assert (I.matches_filter t ~controller:Seat_0 (Power (Eq, Const 2)) obj.id);
  let _, actions = priority t in
  assert (Option.is_none (index actions obj));
  ignore (put t machine : Cr_object.t);
  I.set_phase t ~active:Seat_0 Precombat_main;
  let _, actions = priority t in
  assert (Option.is_none (index actions other));
  let hand_size = List.length (I.hand t Seat_0) in
  assert (I.matches_filter t ~controller:Seat_0 (Power (Eq, Const 3)) obj.id);
  cast t obj;
  [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0));
  [%test_eq: Zone.t] Battlefield obj.zone;
  [%test_eq: int option] (Some (hand_size - 1)) (evaluated t obj).toughness;
  [%test_eq: int option] (Some 3) (evaluated t obj).power;
  ignore (put t ~owner:Seat_1 machine : Cr_object.t);
  [%test_eq: int option] (Some 4) (evaluated t obj).power;
  Cr_engine.invariant t
;;

let pass_round t =
  for _ = 1 to 2 do
    let seat, _ = priority t in
    Cr_engine.apply_action t seat (Pass { standing_yield = None })
    |> Result.ok_or_failwith
  done;
  ignore (priority t : Seat.t * Action.Legal_choice.t list)
;;

let next_turn t =
  I.set_phase t ~active:(I.active_seat t) Cleanup;
  let next, _ = priority t in
  [%test_eq: Phase.t] Upkeep (I.phase t);
  next
;;

let%test_unit "CR 603.7, 601.2. A compiled permission expires independently of a future \
               trigger"
  =
  let setup = instant "Borrowed Moment" in
  let prize = instant ~mana_cost:"{6}{U}" "Borrowed Moment Reward" in
  let t =
    game
      [ compile
          setup
          {|{"spell":{"kind":"sequence","effects":[
           {"kind":"grant_play_permission","cards":{"from_graveyards":{"and":[{"owned_by":"opponent"},{"type":"Instant"}]}},
            "duration":"until_end_of_turn","free_cast":true,"stack_exit":"exile_on_exit"},
           {"kind":"schedule_delayed_trigger","step":"upkeep","whose":"opponent","label":"Recover",
            "body":{"kind":"gain_life","amount":3}}]}}|}
      ; compile prize {|{"spell":{"kind":"gain_life","amount":2}}|}
      ]
  in
  let own = I.put_in_graveyard t ~owner:Seat_0 (oracle prize) in
  let first = I.put_in_graveyard t ~owner:Seat_1 (oracle prize) in
  let source = in_hand t setup in
  cast t source;
  [%test_eq: Zone.t] Graveyard source.zone;
  [%test_eq: int] 1 (I.delayed_trigger_count t);
  [%test_eq: int] 1 (I.play_permission_count t);
  assert (not (I.has_play_permission t Seat_0 own));
  assert (I.has_play_permission t Seat_0 first);
  assert (not (I.has_play_permission t Seat_1 first));
  (* A filter permission also sees a new card that enters the zone later. *)
  let second = I.put_in_graveyard t ~owner:Seat_1 (oracle prize) in
  assert (I.has_play_permission t Seat_0 second);
  [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0));
  cast t first;
  [%test_eq: Zone.t] Exile first.zone;
  [%test_eq: int] 42 (I.life t Seat_0);
  [%test_eq: Seat.t] Seat_1 (next_turn t);
  [%test_eq: int] 0 (I.play_permission_count t);
  assert (not (I.has_play_permission t Seat_0 second));
  [%test_eq: int] 0 (I.delayed_trigger_count t);
  [%test_eq: int] 1 (List.length (I.stack_entries t));
  [%test_eq: int] 42 (I.life t Seat_0);
  pass_round t;
  [%test_eq: int] 45 (I.life t Seat_0);
  [%test_eq: Seat.t] Seat_0 (next_turn t);
  [%test_eq: Seat.t] Seat_1 (next_turn t);
  assert (List.is_empty (I.stack_entries t));
  [%test_eq: int] 45 (I.life t Seat_0);
  Cr_engine.invariant t
;;

let%test_unit "CR 106.4. Mixed mana retention spends step mana first and clears on \
               cleanup"
  =
  let spell = instant "Long Green Summer" in
  let spend = instant ~mana_cost:"{G}" "Short Green Summer" in
  let t =
    game
      [ compile
          spell
          {|{"spell":{"kind":"sequence","effects":[
           {"kind":"add_mana","mana":"G","amount":2,"retention":"until_turn_end"},
           {"kind":"add_mana","mana":"G","amount":1},
           {"kind":"add_mana","mana":"C","amount":1,"retention":"until_turn_end"},
           {"kind":"add_mana","mana":"W","amount":1}]}}|}
      ; compile spend {|{"spell":{"kind":"gain_life","amount":1}}|}
      ]
  in
  let a = in_hand t spell
  and b = in_hand t spend in
  let amount symbol = Mana_pool.get (I.mana_pool t Seat_0) symbol in
  cast t a;
  [%test_eq: int] 3 (amount (Color G));
  cast t b;
  [%test_eq: int] 2 (amount (Color G));
  pass_round t;
  assert (not (Phase.equal (I.phase t) Precombat_main));
  [%test_eq: int] 2 (amount (Color G));
  [%test_eq: int] 1 (amount Colorless);
  [%test_eq: int] 0 (amount (Color W));
  [%test_eq: Seat.t] Seat_1 (next_turn t);
  [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0));
  Cr_engine.invariant t
;;

let%test_unit "Compiler boundaries reject private operations and invalid bindings at any \
               depth"
  =
  let reject card json =
    match Card_compiler.lower_cr_dsl_json ~card (Yojson.Safe.from_string json) with
    | Error _ -> ()
    | Ok _ -> failwithf "Accepted invalid IR %s" json ()
  in
  let spell = instant "Illegal instructions" in
  List.iter
    [ {|{"kind":"special","effect":"chaos_warp"}|}
    ; {|{"kind":"win_game","who":{"each":"opponent"}}|}
    ; {|{"kind":"create_token","token":{"colors":["orange"]}}|}
    ; {|{"kind":"create_token","token":{"keywords":["impossible"]}}|}
    ; {|{"kind":"create_token","token":{"abilities":[{"kind":"continuous_grant","filter":"self","mods":[{"kind":"modify_pt","power":"previous_count","toughness":0}]}]}}|}
    ; {|{"kind":"create_token","token":{"abilities":[{"kind":"continuous_grant","filter":"self","mods":[{"kind":"modify_pt","power":900,"toughness":0}]}]}}|}
    ; {|{"kind":"add_mana","mana":"G","amount":{"scale":[2,"recipient_hand_size"]}}|}
    ; {|{"kind":"deal_damage_each","players":{"each":"any"},"amount":"recipient_life_lost_this_turn"}|}
    ; {|{"kind":"may","effect":{"kind":"chaos_warp"}}|}
    ; {|{"kind":"deal_damage","target":{"divide_between_two":{"domain":"creature"}},"amount":3}|}
    ; {|{"kind":"sequence","effects":[{"kind":"deal_damage","target":{"divide_between_two":{"domain":"creature"}},"amount":2}]}|}
    ; {|{"kind":"sequence","effects":[{"kind":"draw"},{"kind":"gain_life","amount":{"previous_matching":"any"}}]}|}
    ; {|{"kind":"sequence","effects":[{"kind":"move_object","target":{"domain":"creature"},"destination":"exile"},{"kind":"grant_play_permission","cards":"exiled_source","duration":"while_in_zone"}]}|}
    ; {|{"kind":"draw","count":{"scale":[20,{"scale":[20,5]}]}}|}
    ; {|{"kind":"choose_cards","from_zone":"hand","filter":{"type":"Sorcery"},"destination":"battlefield","prompt":"Choose cards"}|}
    ; {|{"kind":"sequence","effects":[{"kind":"draw"},{"kind":"gain_life","amount":"previous_power"}]}|}
    ; {|{"kind":"draw","who":"previous_controller"}|}
    ; {|{"kind":"if","cond":{"compare":[1,"ge",1]},"then":{"kind":"mill","count":"trigger_amount"}}|}
    ; {|{"kind":"deal_damage","target":{"domain":"spell"},"amount":2}|}
    ; {|{"kind":"move_object","target":{"domain":"gy_card"},"destination":"reanimate"}|}
    ; {|{"kind":"gain_life","amount":{"scale":[2,{"add":["x",1]}]}}|}
    ; {|{"kind":"add_mana","mana":"G","retention":"forever"}|}
    ; {|{"kind":"grant_play_permission","cards":{"from_graveyards":"any"},"duration":"until_end_of_turn","stack_exit":"invalid"}|}
    ; {|{"kind":"schedule_delayed_trigger","step":"upkeep","whose":"any","label":"Later","body":{"kind":"draw","count":"previous_count"}}|}
    ; {|{"kind":"apply_continuous","target":{"matching":"self"},"duration":"until_end_of_turn","mods":[{"kind":"set_cda_pt","power":1,"toughness":1}]}|}
    ]
    ~f:(fun instruction -> reject spell (sprintf {|{"spell":%s}|} instruction));
  let perm = card ~type_line:"Artifact" "Illegal static" in
  List.iter
    [ {|{"kind":"special","static":"urza_artifacts_tap_for_blue"}|}
    ; {|{"kind":"cost_modifier","filter":"any","delta":"previous_count"}|}
    ; {|{"kind":"continuous_grant","filter":"any","mods":[{"kind":"set_cda_pt","power":1,"toughness":1}]}|}
    ; {|{"kind":"continuous_grant","filter":"self","mods":[{"kind":"set_colors","colors":["invisible"]}]}|}
    ; {|{"kind":"continuous_grant","filter":"self","mods":[{"kind":"modify_pt","power":"x","toughness":0}]}|}
    ; {|{"kind":"continuous_grant","filter":"self","mods":[{"kind":"remove_all_abilities","unless":false}]}|}
    ; {|{"kind":"continuous_grant","filter":"self","mods":["darksteel_mutation_aura"]}|}
    ]
    ~f:(fun static -> reject perm (sprintf {|{"statics":[%s]}|} static));
  List.iter
    [ {|{"statics":[{"kind":"choose_on_entry","choices":["A"]},{"kind":"choose_on_entry","choices":["B"]}]}|}
    ; {|{"statics":[{"kind":"saga_chapters","chapters":[{"kind":"draw"}]},{"kind":"saga_chapters","chapters":[{"kind":"mill"}]}]}|}
    ; {|{"statics":[{"kind":"choose_on_entry","choices":["A"]}],
         "triggers":[{"event":{"kind":"enters_battlefield","filter":"self"},
                      "condition":{"kind":"chosen_mode","index":1},"effect":{"kind":"draw"}}]}|}
    ]
    ~f:(reject perm)
;;

let%test_unit "CR 701.28. A compiled permanent can transform in place in both directions" =
  let front = card ~type_line:"Creature — Wolf" ~power:"2" ~toughness:"2" "Autumn Wolf" in
  (* The reverse name deliberately collides with an unrelated built-in. *)
  let back = card ~type_line:"Creature — Wolf" ~power:"4" ~toughness:"5" "Humility" in
  let dfc =
    { front with
      name = front.name ^ " // " ^ back.name
    ; layout = "transform"
    ; faces = front.faces @ back.faces
    }
  in
  let name, def =
    compile
      dfc
      {|{"triggers":[{"event":{"kind":"enters_battlefield","filter":"self"},
                     "effect":{"kind":"transform","action":"in_place"}}],
         "other_face":{
           "triggers":[{"event":{"kind":"step_begins","step":"postcombat_main","player":"you"},
                        "effect":{"kind":"transform","action":"in_place"}}],
           "statics":[{"kind":"continuous_grant","filter":"self",
                       "mods":[{"kind":"modify_pt","power":2,"toughness":0}]}]}}|}
  in
  let t = game [ name, def ] in
  let creature = in_hand t dfc in
  cast t creature;
  let back_ev = evaluated t creature in
  [%test_eq: string] back.name back_ev.name;
  [%test_eq: int option * int option] (Some 6, Some 5) (back_ev.power, back_ev.toughness);
  assert (not back_ev.abilities_removed);
  let visit = creature.timestamp in
  I.set_phase t ~active:Seat_0 End_combat;
  pass_round t;
  [%test_eq: int] 1 (List.length (I.stack_entries t));
  pass_round t;
  [%test_eq: Timestamp.t] visit creature.timestamp;
  let front_ev = evaluated t creature in
  [%test_eq: int option * int option] (Some 2, Some 2) (front_ev.power, front_ev.toughness);
  assert (String.is_prefix front_ev.name ~prefix:front.name);
  assert (List.is_empty (I.stack_entries t));
  Cr_engine.invariant t;
  let reverse =
    match def.faces with
    | Transforming back -> back
    | _ -> assert false
  in
  let forged =
    { def with
      faces = Transforming { reverse with statics = [ Special Liesa_commander_life_tax ] }
    }
  in
  match Cr_engine.validate_card_def ~oracle:(oracle dfc) forged with
  | Ok _ -> failwith "Reverse face escaped the static quarantine"
  | Error errors ->
    assert (List.exists errors ~f:(String.is_substring ~substring:"built-in-only static"))
;;

let%test_unit "CR 613.1f. A compiled grant supplies a mana ability and an untap ability" =
  let creature =
    card ~type_line:"Creature — Cat" ~power:"2" ~toughness:"3" "Forest Cat"
  in
  let enchantment = card ~type_line:"Enchantment" "Green Channel" in
  let spend = instant ~mana_cost:"{G}" "Green Spark" in
  let t =
    game
      [ compile
          enchantment
          {|{"statics":[{"kind":"continuous_grant","filter":{"and":[{"type":"Creature"},{"controlled_by":"you"}]},
             "mods":[{"kind":"grant_ability","ability":{"kind":"tap_for_mana","mana":"G"}},
                     {"kind":"grant_ability","ability":{"kind":"untap_and_modify_pt","mana":"{1}","power":3,"toughness":1}}]}]}|}
      ; compile spend {|{"spell":{"kind":"gain_life","amount":1}}|}
      ]
  in
  let cat = put t creature in
  let other = put t ~owner:Seat_1 creature in
  ignore (put t enchantment : Cr_object.t);
  let has_mana obj =
    Evaluated_characteristics.has_grant (evaluated t obj) (Tap_for_mana (Color G))
  in
  assert (has_mana cat && not (has_mana other));
  cast t (in_hand t spend);
  assert cat.tapped;
  I.add_mana t Seat_0 Colorless 1;
  I.set_phase t ~active:Seat_0 Precombat_main;
  let seat, choices = priority t in
  let index = Option.value_exn (index choices cat) in
  Cr_engine.apply_action t seat (Choose_legal_index { index; mana_constraint = None })
  |> Result.ok_or_failwith;
  assert (not cat.tapped);
  I.resolve_all_stack t;
  let ev = evaluated t cat in
  [%test_eq: int option * int option] (Some 5, Some 4) (ev.power, ev.toughness);
  [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0));
  Cr_engine.invariant t
;;

let%test_unit "CR 111.3. Tokens use the same copiable continuous grants as cards" =
  let spell = instant "Foundry helper" in
  let t =
    game
      [ compile
          spell
          {|{"spell":{"kind":"create_token","token":{"name":"Automaton",
          "types":["Creature","Artifact"],"subtypes":["Construct"],"power":0,"toughness":1,
          "abilities":[{"kind":"continuous_grant","filter":"self",
            "mods":[{"kind":"modify_pt","power":{"count_objects":{"type":"Artifact"}},
                     "toughness":{"count_objects":{"controlled_by":"you"}}}]}]}}}|}
      ]
  in
  cast t (in_hand t spell);
  let token = List.find_exn (I.battlefield t) ~f:(fun obj -> obj.is_token) in
  let expect p tgh =
    let ev = evaluated t token in
    [%test_eq: int option * int option] (Some p, Some tgh) (ev.power, ev.toughness);
    Cr_engine.invariant t
  in
  expect 1 2;
  ignore (put ~owner:Seat_1 t (card ~type_line:"Artifact" "Other machine") : Cr_object.t);
  expect 2 2;
  ignore (put t (card ~type_line:"Artifact" "My machine") : Cr_object.t);
  expect 3 3
;;

let%test_unit "CR 119.4. A compiled optional payment and draw share the trigger amount" =
  let transmute = card ~type_line:"Enchantment" "Change of Fortune" in
  let gain = instant "Receive three" in
  let enchantment =
    compile
      transmute
      {|{"triggers":[{"event":{"kind":"life_change","player":"you","change":"gain"},
         "optional_payment":{"kind":"controller_may_pay_life_to_resolve","amount":"trigger_amount"},
         "effect":{"kind":"draw","count":"trigger_amount"}}]}|}
  in
  List.iter [ false; true ] ~f:(fun pay ->
    let t =
      game [ enchantment; compile gain {|{"spell":{"kind":"gain_life","amount":3}}|} ]
    in
    ignore (put t transmute : Cr_object.t);
    let a = in_hand t gain in
    let _, choices = priority t in
    let index = index choices a |> Option.value_exn in
    let act seat action = Cr_engine.apply_action t seat action |> Result.ok_or_failwith in
    act Seat_0 (Choose_legal_index { index; mana_constraint = None });
    let before = List.length (I.hand t Seat_0) in
    for _ = 1 to 4 do
      let seat, _ = priority t in
      act seat (Pass { standing_yield = None })
    done;
    (match Cr_engine.advance t with
     | Needs_decision { seat = Seat_0; prompt = Choose_options { options; _ }; _ } ->
       [%test_eq: string list] [ "Decline"; "Pay 3 life and draw 3" ] options
     | step ->
       raise_s [%message "Missing life payment" (step : Engine_intf.Step_result.t)]);
    [%test_eq: int] 43 (I.life t Seat_0);
    act Seat_0 (Choose_option_indices [ Bool.to_int pay ]);
    [%test_eq: int] (if pay then 40 else 43) (I.life t Seat_0);
    [%test_eq: int] (before + if pay then 3 else 0) (List.length (I.hand t Seat_0));
    Cr_engine.invariant t)
;;

let%test_unit "CR 113.6, 601.2. A filtered self grant sees the spell outside its hand" =
  let creature =
    card
      ~type_line:"Creature — Knight"
      ~mana_cost:"{1}"
      ~cmc:1
      ~power:"1"
      ~toughness:"2"
      "Solitary Guard"
  in
  let t =
    game
      [ compile
          creature
          {|{"statics":[
               {"kind":"grant_cast_keyword","filter":{"and":["self",{"type":"Creature"}]},"keyword":"flash"},
               {"kind":"cost_modifier","filter":{"and":["self",{"type":"Creature"}]},"delta":"controller_hand_size"}
             ]}|}
      ]
  in
  let guard = in_hand t creature in
  ignore (in_hand t (instant "Card left in hand") : Cr_object.t);
  let other_cards = List.length (I.hand t Seat_0) - 1 in
  let respond () =
    I.set_phase t ~active:Seat_1 Precombat_main;
    let seat, _ = priority t in
    [%test_eq: Seat.t] Seat_1 seat;
    Cr_engine.apply_action t seat (Pass { standing_yield = None })
    |> Result.ok_or_failwith;
    let seat, actions = priority t in
    [%test_eq: Seat.t] Seat_0 seat;
    actions
  in
  I.add_mana t Seat_0 Colorless other_cards;
  assert (Option.is_none (index (respond ()) guard));
  I.add_mana t Seat_0 Colorless 1;
  assert (Option.is_some (index (respond ()) guard));
  cast t guard;
  [%test_eq: Zone.t] Battlefield guard.zone;
  [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0));
  [%test_eq: int] other_cards (List.length (I.hand t Seat_0));
  Cr_engine.invariant t
;;

let%test_unit "CR 614.12. A compiled entry mode and an independent life payment both \
               apply"
  =
  let gate = card ~is_land:true ~type_line:"Land" "Solstice Gate" in
  let def =
    compile
      gate
      {|{"land_etb":"shock_pay_2_life",
         "statics":[{"kind":"choose_on_entry","choices":["Sun","Moon"]}],
         "triggers":[{"event":{"kind":"enters_battlefield","filter":"self"},
                      "condition":{"kind":"chosen_mode","index":1},
                      "effect":{"kind":"gain_life","amount":3}}]}|}
  in
  List.iter
    [ 0, 0; 0, 1; 1, 0; 1, 1 ]
    ~f:(fun (mode, pay) ->
      let t = game [ def ] in
      let obj = in_hand t gate in
      let seat, choices = priority t in
      let index =
        List.findi_exn choices ~f:(fun _ -> function
          | Play_land { card_id; _ } -> Ids.Card_instance_id.equal card_id obj.id
          | Pass | Cast_spell _ | Special_action _ -> false)
        |> fst
      in
      let act a = Cr_engine.apply_action t seat a |> Result.ok_or_failwith in
      let choose expected i =
        match Cr_engine.advance t with
        | Needs_decision
            { seat = Seat_0
            ; prompt = Choose_options { options; min_choices = 1; max_choices = 1; _ }
            ; _
            } ->
          [%test_eq: Zone.t] Hand obj.zone;
          [%test_eq: int option] None obj.chosen_mode;
          [%test_eq: string list] expected options;
          act (Choose_option_indices [ i ])
        | step ->
          raise_s [%message "Missing entry decision" (step : Engine_intf.Step_result.t)]
      in
      act (Choose_legal_index { index; mana_constraint = None });
      choose [ "Sun"; "Moon" ] mode;
      choose [ "Enter tapped"; "Pay 2 life to enter untapped" ] pay;
      [%test_eq: Zone.t] Battlefield obj.zone;
      [%test_eq: int option] (Some mode) obj.chosen_mode;
      [%test_eq: bool] (pay = 0) obj.tapped;
      [%test_eq: int] (40 - (2 * pay)) (I.life t Seat_0);
      I.resolve_all_stack t;
      [%test_eq: int] (40 - (2 * pay) + (3 * mode)) (I.life t Seat_0);
      Cr_engine.invariant t)
;;

let%test_unit "A compiled prepare face casts from the battlefield, copies on a prepared \
               cast, and pays its own costs"
  =
  let front =
    card
      ~type_line:"Creature — Wizard"
      ~power:"2"
      ~toughness:"2"
      ~oracle_text:"This creature enters prepared."
      ~mana_cost:"{0}"
      "Campus Poet"
  in
  let back = instant ~mana_cost:"{G/W}" "Quick Rhyme" in
  let source =
    { front with
      name = front.name ^ " // " ^ back.name
    ; layout = "prepare"
    ; faces = front.faces @ back.faces
    }
  in
  let listener = card ~type_line:"Artifact" "Refrain" in
  let t =
    game
      [ compile
          source
          {|{"statics":[{"kind":"enters_prepared"}],
             "other_face":{"spell":{"kind":"sequence","effects":[
               {"kind":"if","cond":"kicked","then":{"kind":"gain_life","amount":2}},
               {"kind":"if","cond":{"cast_from":"exile"},"then":{"kind":"gain_life","amount":3}},
               {"kind":"if","cond":{"paid_with":"G"},"then":{"kind":"gain_life","amount":5}}]},
                           "additional_costs":[{"kind":"kicker","cost":"{1}"}]}}|}
      ; compile
          listener
          {|{"triggers":[{"event":{"kind":"cast_spell","caster":"you","origin":"prepared"},
                           "effect":{"kind":"copy_spell","spell":"event_spell"}}],
             "statics":[{"kind":"additional_copies","count":1}]}|}
      ]
  in
  let poet = in_hand t source in
  ignore (put t listener : Cr_object.t);
  cast t poet;
  assert poet.prepared;
  [%test_eq: string option] (Some back.name) (I.prepared_spell_name t poet);
  I.add_mana t Seat_0 (Color G) 1;
  I.add_mana t Seat_0 Colorless 1;
  I.set_phase t ~active:Seat_0 Upkeep;
  let _, choices = priority t in
  let names =
    List.filter_map choices ~f:(function
      | Cast_spell { card_id; card_name; _ }
        when Ids.Card_instance_id.equal card_id poet.id -> Some card_name
      | _ -> None)
  in
  [%test_eq: string list] [ back.name; back.name ^ " [Kicked]" ] names;
  let index =
    List.find_mapi choices ~f:(fun i -> function
      | Cast_spell { card_name; _ } when String.is_suffix card_name ~suffix:"[Kicked]" ->
        Some i
      | _ -> None)
    |> Option.value_exn
  in
  Cr_engine.apply_action t Seat_0 (Choose_legal_index { index; mana_constraint = None })
  |> Result.ok_or_failwith;
  [%test_eq: Zone.t] Battlefield poet.zone;
  assert (not poet.prepared);
  [%test_eq: int] 0 (Mana_pool.total (I.mana_pool t Seat_0));
  I.resolve_all_stack t;
  Cr_engine.invariant t;
  (* Kicker applies to the original and both copies. Only the prepared cast originated in
     exile and spent a green mana. *)
  [%test_eq: int] (40 + (3 * 2) + 3 + 5) (I.life t Seat_0)
;;

let%test_unit "A compiled roll trigger sees the final die and the player who rolled" =
  let house = card ~type_line:"Enchantment — Class" "Festival School" in
  let prize = instant "Try the Big Wheel" in
  let t =
    game
      [ compile
          house
          {|{"statics":[{"kind":"ignore_lowest"}],
             "triggers":[{"event":{"kind":"roll","player":"you"},
               "condition":{"enabled":{"compare":["source_level","ge",1]}},
               "effect":{"kind":"add_player_counters","counter":"ticket",
                         "who":{"each":"affected_player"},"count":"trigger_amount"}}]}|}
      ; compile
          prize
          {|{"spell":{"kind":"sequence","effects":[{"kind":"open_attraction"},
                                                    {"kind":"roll_to_visit"}]}}|}
      ]
  in
  ignore (put t house : Cr_object.t);
  cast t (in_hand t prize);
  let rolls =
    List.filter_map (Cr_engine.events t) ~f:(fun e ->
      match e.payload with
      | Dice_rolled { visit = true; rolls = [ a; b ]; result; _ } -> Some (a, b, result)
      | _ -> None)
  in
  let a, b, result = List.hd_exn rolls in
  [%test_eq: int] 1 (List.length rolls);
  [%test_eq: int] (Int.max a b) result;
  [%test_eq: int] result (I.tickets t Seat_0);
  [%test_eq: int] 0 (I.tickets t Seat_1)
;;

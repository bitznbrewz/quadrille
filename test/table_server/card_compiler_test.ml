open! Core
open Quadrille_table
open Quadrille_table_server
module Dsl = Quadrille_rules.Cr_card_dsl
module Catalog = Quadrille_core.Catalog

let run_async f = Async.Thread_safe.block_on_async_exn f

let mk_card
  ?(scryfall_id = "00000000-0000-0000-0000-000000000099")
  ?(type_line = "")
  ?(mana_cost = "")
  ?(oracle_text = "")
  ?power
  ?toughness
  ?(cmc = 0)
  ?(is_land = false)
  ?(is_permanent = true)
  name
  : Card_ref.t
  =
  Card_ref.simple
    ~scryfall_id
    ~type_line
    ~mana_cost
    ~oracle_text
    ?power
    ?toughness
    ~cmc
    ~is_land
    ~is_permanent
    name
;;

let%test_unit "Opponent damage includes planeswalkers only when requested" =
  let card = mk_card ~type_line:"Sorcery" ~is_permanent:false "Custom Volley" in
  List.iter
    [ {|{"type":"Creature"}|}, Quadrille_rules.Cr_types.Object_filter.Has_type Creature
    ; {|{"or":[{"type":"Creature"},"planeswalker"]}|}, Or [ Has_type Creature; Planeswalker ]
    ]
    ~f:(fun (objects, predicate) ->
      let expected =
        Dsl.Effect.Core
          (Deal_damage_each
             { players = Some (Each Opponent)
             ; objects = Some (And [ Controlled_by Opponent; predicate ])
             ; amount = Const 1
             })
      in
      let json amount =
        sprintf
          {|{"coverage":"full","spell":{"kind":"deal_damage_each","players":{"each":"opponent"},"objects":{"and":[{"controlled_by":"opponent"},%s]},"amount":%d}}|}
          objects
          amount
        |> Yojson.Safe.from_string
      in
      let lower amount = Card_compiler.lower_cr_dsl_json ~card (json amount) in
      let def, _ = lower 1 |> Result.ok_or_failwith in
      [%test_eq: Dsl.Effect.t] expected (Dsl.Spell.body def.spell);
      assert (Result.is_error (lower 999)))
;;

let%test_unit "Activation costs reject dropped payments and zero counter removal" =
  let card = mk_card ~type_line:"Artifact" "Compiled payment" in
  let lower cost =
    sprintf {|{"activated":[{"cost":%s,"effect":{"kind":"draw"}}]}|} cost
    |> Yojson.Safe.from_string
    |> Card_compiler.lower_cr_dsl_json ~card
  in
  let def, _ =
    lower {|{"mana":"{0}","pay_life":0,"tap_self":true,"sacrifice_creatures":0}|}
    |> Result.ok_or_failwith
  in
  [%test_eq: Dsl.Activation_cost.t]
    { Dsl.Activation_cost.empty with tap_self = true }
    (List.hd_exn def.activated).cost;
  List.iter
    [ {|{"remove_counters":{"counter":"charge","count":0}}|}
    ; {|{"remove_counters":{"counter":"charge","count":1.2}}|}
    ; {|{"remove_counters":true}|}
    ; {|{"tap_self":"true","pay_life":1}|}
    ; {|{"tap":true,"pay_life":1}|}
    ; {|{"tap_self":true,"tap_self":false}|}
    ; {|{"tap_self":true,"mana":{"generic":1}}|}
    ; {|{"tap_self":true,"pay_life":"{B}"}|}
    ; {|{"tap_self":true,"sacrifice_creatures":0.5}|}
    ]
    ~f:(fun cost -> if Result.is_ok (lower cost) then failwith cost)
;;

let%test_unit "Optional payments retain their payer, amount and mana requirements" =
  let card = mk_card ~type_line:"Enchantment" "Compiled payment" in
  let lower kind fields =
    sprintf
      {|{"triggers":[{"event":{"kind":"cast_spell","caster":"opponent"},"optional_payment":{"kind":"%s",%s},"effect":{"kind":"draw"}}]}|}
      kind
      fields
    |> Yojson.Safe.from_string
    |> Card_compiler.lower_cr_dsl_json ~card
  in
  let payment kind fields =
    let def, _ = lower kind fields |> Result.ok_or_failwith in
    (List.hd_exn def.triggers).optional_payment
  in
  let prevent = "affected_player_may_pay_to_prevent"
  and resolve = "controller_may_pay_to_resolve"
  and hybrid = "controller_may_pay_hybrid_to_resolve" in
  [%test_eq: Dsl.Trigger_payment.t option]
    (Some (Affected_player_may_pay_to_prevent 0))
    (payment prevent {|"amount":0|});
  [%test_eq: Dsl.Trigger_payment.t option]
    (Some (Controller_may_pay_mana_to_resolve (Quadrille_rules.Cr_types.Cr_mana_cost.make ~colorless:2 [])))
    (payment "controller_may_pay_mana_to_resolve" {|"mana":"{C}{C}"|});
  [%test_eq: Dsl.Trigger_payment.t option]
    (Some (Controller_may_pay_mana_to_resolve (Quadrille_rules.Cr_types.Cr_mana_cost.make ~hybrid:[ W, B ] [])))
    (payment hybrid {|"c1":"W","c2":"B"|});
  List.iter
    [ prevent, {|"amount":"{B}"|}
    ; resolve, {|"amount":"{W/B}"|}
    ; resolve, {|"amount":1.9|}
    ; resolve, {|"mana":"{B}"|}
    ; resolve, {|"c1":"W","c2":"B"|}
    ; hybrid, {|"c1":"W","c2":"B","amount":2|}
    ; hybrid, {|"c1":"W","c2":"C"|}
    ; hybrid, {|"c1":"B","c2":"B"|}
    ]
    ~f:(fun (kind, fields) -> if Result.is_ok (lower kind fields) then failwith fields)
;;

let%test_unit "An invalid counterspell payment cannot become unconditional" =
  let card = mk_card ~type_line:"Instant" ~is_permanent:false "Compiled counter" in
  let lower amount =
    sprintf
      {|{"spell":{"target":{"domain":"spell"},"kind":"counter_spell","unless_pay":%s}}|}
      amount
    |> Yojson.Safe.from_string
    |> Card_compiler.lower_cr_dsl_json ~card
  in
  assert (Result.is_ok (lower "0"));
  assert (Result.is_error (lower {|"{U}"|}))
;;

let%test_unit "Compiled costs reject unsupported mana symbols instead of changing them" =
  let card = mk_card ~type_line:"Instant" ~is_permanent:false "Compiled cost" in
  let lower fields =
    sprintf {|{"spell":{"kind":"draw"},%s}|} fields
    |> Yojson.Safe.from_string
    |> Card_compiler.lower_cr_dsl_json ~card
  in
  let def, _ =
    lower {|"alt_costs":[{"kind":"flashback","cost":"{W/B}{C}{U/P}{C/G}"}],"cycling":"{0}"|} |> Result.ok_or_failwith
  in
  let open Quadrille_rules.Cr_types in
  [%test_eq: Dsl.Alt_cost.t list]
    [ Flashback (Cr_mana_cost.make ~colorless:1 ~hybrid:[ W, B ] ~phyrexian:[ U ] ~colorless_hybrid:[ G ] []) ]
    def.alt_costs;
  [%test_eq: Cr_mana_cost.t option] (Some Cr_mana_cost.zero) def.cycling;
  List.iter
    [ {|"alt_costs":[{"kind":"flashback","cost":"{S}"}]|}
    ; {|"cycling":"{2/R}"|}
    ; {|"cycling":"{U/B/P}"|}
    ; {|"alt_costs":[{"kind":"flashback","cost":2}]|}
    ; {|"additional_costs":[{"kind":"pay_life_or_discard","life":"{B}"}]|}
    ; {|"additional_costs":[{"kind":"pay_x_life","amount":"true"}]|}
    ]
    ~f:(fun fields -> if Result.is_ok (lower fields) then failwith fields)
;;

let%expect_test "Deterministic fast-path compilation for basic lands, creatures, and \
                 dual lands"
  =
  let forest =
    mk_card
      ~type_line:"Basic Land — Forest"
      ~oracle_text:"({T}: Add {G}.)"
      ~is_land:true
      "Forest"
  in
  let wastes =
    mk_card ~type_line:"Basic Land" ~oracle_text:"{T}: Add {C}." ~is_land:true "Wastes"
  in
  let bears =
    mk_card
      ~type_line:"Creature — Bear"
      ~mana_cost:"{1}{G}"
      ~oracle_text:""
      ~power:"2"
      ~toughness:"2"
      ~cmc:2
      "Grizzly Bears"
  in
  let serra =
    mk_card
      ~type_line:"Creature — Angel"
      ~mana_cost:"{3}{W}{W}"
      ~oracle_text:"Flying, vigilance, ward {2}"
      ~power:"4"
      ~toughness:"4"
      ~cmc:5
      "Custom Ward Angel"
  in
  let guildgate =
    mk_card
      ~type_line:"Land — Gate"
      ~oracle_text:"Custom Simic Gate enters tapped.\n{T}: Add {G} or {U}."
      ~is_land:true
      "Custom Simic Gate"
  in
  let fetch =
    mk_card
      ~type_line:"Land"
      ~oracle_text:
        "{T}, Sacrifice Custom Wilds: Search your library for a basic land card, put it \
         onto the battlefield tapped, then shuffle."
      ~is_land:true
      "Custom Wilds"
  in
  let check_fast card =
    let cat_ok = Option.is_some (Card_compiler.try_fast_path_catalog card) in
    let rules_str =
      match Card_compiler.try_fast_path_rules card with
      | None -> "none"
      | Some (def, _) ->
        sprintf
          "%s (%s)"
          (Dsl.Coverage_tier.to_string def.coverage)
          (Card_compiler.summarize_card_def def)
    in
    printf "%s: catalog=%b rules=%s\n" card.name cat_ok rules_str
  in
  List.iter [ forest; wastes; bears; serra; guildgate; fetch ] ~f:check_fast;
  [%expect
    {|
    Forest: catalog=true rules=Full (Mana: {G})
    Wastes: catalog=true rules=Full (Mana: {C})
    Grizzly Bears: catalog=true rules=Full (Vanilla permanent)
    Custom Ward Angel: catalog=true rules=Full (Keywords: Flying, Vigilance, (Ward 2))
    Custom Simic Gate: catalog=true rules=Full (ETB: Tapped · Mana: {U}/{G})
    Custom Wilds: catalog=true rules=none
    |}]
;;

let%test_unit "Fast-path and JSON versions of Explore and Rampant Growth resolve interactively" =
  let open Quadrille_rules in
  let open Quadrille_protocol in
  let module I = Cr_engine.Inspect in
  let compile name oracle_text json ~abilities =
    (* Use distinct names so the engine cannot satisfy the test via built-in precedence. *)
    let card =
      mk_card
        ~type_line:"Sorcery"
        ~mana_cost:"{1}{G}"
        ~cmc:2
        ~is_permanent:false
        ~oracle_text
        ("Compiled " ^ name)
    in
    assert (not (Dsl.has_builtin card.name));
    let fast, fast_warnings = Card_compiler.try_fast_path_rules card |> Option.value_exn in
    let lowered, warnings =
      Card_compiler.lower_cr_dsl_json ~card (Yojson.Safe.from_string json)
      |> Result.ok_or_failwith
    in
    let builtin = Dsl.lookup_by_name name |> Option.value_exn in
    assert (Dsl.Spell.equal fast.spell builtin.spell);
    assert (Dsl.Coverage_tier.is_full fast.coverage && List.is_empty fast_warnings);
    assert (Dsl.Coverage_tier.is_full lowered.coverage && List.is_empty warnings);
    let entry = Card_compiler.try_fast_path_catalog card |> Option.value_exn in
    [%test_eq: Catalog.Ability.t list]
      entry.abilities
      (List.sort abilities ~compare:Catalog.Ability.compare);
    Rules_deck.card_ref_to_enriched_oracle card, fast, lowered
  in
  let explore, fast_explore, ir_explore =
    compile
      "Explore"
      "You may play an additional land this turn.\nDraw a card."
      ~abilities:[ Extra_land_drop 1; Card_draw 1 ]
      {|{"coverage":"full","spell":{"kind":"sequence","effects":[
          {"kind":"additional_land_drops","count":1},{"kind":"draw","count":1}]}}|}
  in
  let growth, fast_growth, ir_growth =
    compile
      "Rampant Growth"
      "Search your library for a basic land card, put that card onto the battlefield tapped, \
       then shuffle."
      ~abilities:[ Ramp { lands_fetched = 1; tapped = true; basic_only = true; to_hand = 0 } ]
      {|{"coverage":"full","spell":{"kind":"search_library","filter":{"and":[{"type":"Land"},"basic"]},"reveal":true,"to_zone":"Battlefield","tapped":true,"count":1}}|}
  in
  let basic name =
    mk_card ~type_line:("Basic Land — " ^ name) ~is_land:true name
    |> Rules_deck.card_ref_to_enriched_oracle
  in
  List.iter
    [ fast_explore, fast_growth; ir_explore, ir_growth ]
    ~f:(fun (e, g) ->
      let extra_defs = String.Map.of_alist_exn [ explore.name, e; growth.name, g ] in
      let t =
        Cr_engine.create
          ~game_id:(Ids.Game_id.of_int 91)
          ~seed:42
          ~enable_talk:false
          ~decks:(List.take Sample_decks.default_pod 2)
          ~extra_defs
          ()
        |> Result.ok_or_failwith
      in
      Cr_engine.set_check_invariants t true;
      I.set_phase t ~active:Seat_0 Precombat_main;
      I.set_hold_priority t Seat_0 true;
      I.add_mana t Seat_0 (Color G) 4;
      let in_hand card = I.put_in_hand t ~owner:Seat_0 card in
      let on_top name = I.put_on_top_of_library t ~owner:Seat_0 (basic name) in
      let first = in_hand (basic "Plains") in
      let draw_spell = in_hand explore in
      let search_spell = in_hand growth in
      let island = on_top "Island" in
      let forest = on_top "Forest" in
      let second = on_top "Mountain" in
      let play (obj : Cr_types.Cr_object.t) =
        let index =
          match Cr_engine.advance t with
          | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
            List.find_mapi_exn choices ~f:(fun i -> function
              | Play_land { card_id; _ } | Cast_spell { card_id; _ }
              | Special_action { card_id; _ } ->
                Option.some_if (Ids.Card_instance_id.equal card_id obj.id) i
              | Pass -> None)
          | _ -> failwith ("Expected priority to play " ^ Cr_types.Cr_object.physical_name obj)
        in
        Cr_engine.apply_action t Seat_0 (Choose_legal_index { index; mana_constraint = None })
        |> Result.ok_or_failwith;
        I.resolve_all_stack t
      in
      play first;
      play draw_spell;
      assert (Cr_types.Zone.equal second.zone Hand);
      play second;
      assert (Cr_types.Zone.equal second.zone Battlefield);
      play search_spell;
      (match Cr_engine.advance t with
       | Needs_decision { seat = Seat_0; prompt = Choose_options { options; _ }; _ } ->
         [%test_eq: string list] (List.take options 2) [ "Forest"; "Island" ];
         [%test_eq: string] (List.last_exn options) "Fail to find"
       | _ -> failwith "Expected the controller to choose a basic land");
      Cr_engine.apply_action t Seat_0 (Choose_option_indices [ 1 ]) |> Result.ok_or_failwith;
      assert (Cr_types.Zone.equal forest.zone Library);
      assert (Cr_types.Zone.equal island.zone Battlefield && island.tapped))
;;

let%test_unit "Temporary land play compilation is bounded and requires complete spell text" =
  let spell oracle_text =
    mk_card ~type_line:"Sorcery" ~is_permanent:false ~oracle_text "Custom land spell"
  in
  let grant = "You may play an additional land this turn" in
  let card = spell grant in
  let def, _ = Card_compiler.try_fast_path_rules card |> Option.value_exn in
  [%test_eq: Dsl.Effect.t] (Dsl.Spell.body def.spell) (Core (Extra (`Land_plays 1)));
  [%test_eq: string] (Card_compiler.summarize_card_def def) "Effect: +1 land play this turn";
  List.iter
    [ grant ^ ". Discard a card."
    ; "You may play an additional land on each of your turns."
    ; "Search your library for a basic land card, put it onto the battlefield tapped, \
       then shuffle. You lose 1 life."
    ]
    ~f:(fun text -> assert (Option.is_none (Card_compiler.try_fast_path_rules (spell text))));
  List.iter [ -1; 21 ] ~f:(fun amount ->
    let json =
      sprintf {|{"spell":{"kind":"additional_land_drops","count":%d}}|} amount
      |> Yojson.Safe.from_string
    in
    assert (Result.is_error (Card_compiler.lower_cr_dsl_json ~card json)))
;;

let%expect_test "JSON IR lowering, mechanical Honesty Rule, MDFC back face, and \
                 malicious JSON rejection"
  =
  let test_lowering ~card ~raw_json =
    match Card_compiler.extract_json_object raw_json with
    | Error err -> printf "%s: json_err=%s\n" card.Card_ref.name (Error.to_string_hum err)
    | Ok json ->
      (match Card_compiler.lower_cr_dsl_json ~card json with
       | Error err -> printf "%s: REJECTED (%s)\n" card.name err
       | Ok (def, warnings) ->
         let cat_abs = Card_compiler.lower_catalog_abilities_json ~card json in
         printf
           "%s: OK coverage=%s cat_abilities=%d warnings=%d summary=%s\n"
           card.name
           (Dsl.Coverage_tier.to_string def.coverage)
           (List.length cat_abs)
           (List.length warnings)
           (Card_compiler.summarize_card_def def))
  in
  (* 1. Cultivate (both searches now ask the controller to choose) *)
  let cultivate =
    mk_card
      ~type_line:"Sorcery"
      ~mana_cost:"{2}{G}"
      ~cmc:3
      ~is_permanent:false
      ~oracle_text:
        "Search your library for up to two basic land cards, reveal those cards, put one \
         onto the battlefield tapped and the other into your hand, then shuffle."
      "Cultivate"
  in
  test_lowering
    ~card:cultivate
    ~raw_json:
      {|<think>Split ramp into sequence of two searches.</think>
```json
{
  "coverage": "full",

  "spell": {
    "kind": "sequence",
    "effects": [
      {"kind": "search_library", "filter":{"and":[{"type":"Land"},"basic"]},"reveal":true, "to_zone": "Battlefield", "tapped": true, "count": 1},
      {"kind": "search_library", "filter":{"and":[{"type":"Land"},"basic"]},"reveal":true, "to_zone": "Hand", "tapped": false, "count": 1}
    ]
  },
  "catalog_abilities": [
    {"kind": "ramp", "lands_fetched": 1, "tapped": true, "basic_only": true, "to_hand": 1}
  ]
}
```|};
  (* 2. Llanowar Elves (mana dork -> mana_abilities, Full) *)
  let llanowar =
    mk_card
      ~type_line:"Creature — Elf Druid"
      ~mana_cost:"{G}"
      ~power:"1"
      ~toughness:"1"
      ~cmc:1
      ~oracle_text:"{T}: Add {G}."
      "Llanowar Elves"
  in
  test_lowering
    ~card:llanowar
    ~raw_json:
      {|{"coverage":"full","mana_abilities":[{"kind":"simple_colors","colors":["G"]}],"catalog_abilities":[{"kind":"mana_producer","produces":"G","amount":1}]}|};
  (* 3. Aesi, Tyrant of Gyre Strait (extra land drop + landfall draw, Full) *)
  let aesi =
    mk_card
      ~type_line:"Legendary Creature — Serpent"
      ~mana_cost:"{4}{G}{U}"
      ~power:"5"
      ~toughness:"5"
      ~cmc:6
      ~oracle_text:
        "You may play an additional land on each of your turns. Whenever a land enters \
         under your control, you may draw a card."
      "Aesi, Tyrant of Gyre Strait"
  in
  test_lowering
    ~card:aesi
    ~raw_json:
      {|{"coverage":"full","statics":[{"kind":"additional_land_drops","count":1}],"triggers":[{"event":{"kind":"enters_battlefield","controller":"you","filter":{"type":"Land"}},"label":"Landfall draw","effect":{"kind":"draw","count":1}}],"catalog_abilities":[{"kind":"extra_land_drop","amount":1},{"kind":"landfall_draw","amount":1}]}|};
  (* 4. Beast Within (destroy target permanent + 3/3 Beast token, Full) *)
  let beast_within =
    mk_card
      ~type_line:"Instant"
      ~mana_cost:"{2}{G}"
      ~cmc:3
      ~is_permanent:false
      ~oracle_text:
        "Destroy target permanent. Its controller creates a 3/3 green Beast creature \
         token."
      "Beast Within"
  in
  test_lowering
    ~card:beast_within
    ~raw_json:
      {|{"coverage":"full","spell":{"kind":"sequence","effects":[{"kind":"move_object","target":{"domain":"permanent"},"destination":"destroy"},{"kind":"create_token","who":"previous_controller","token":{"name":"Beast","types":["Creature"],"subtypes":["Beast"],"colors":["G"],"power":3,"toughness":3,"keywords":[],"tapped":false}}]},"catalog_abilities":[{"kind":"interaction","interaction_kind":"removal"}]}|};
  (* 5. Reanimate lets the caster select a graveyard target. *)
  let reanimate =
    mk_card
      ~type_line:"Sorcery"
      ~mana_cost:"{B}"
      ~cmc:1
      ~is_permanent:false
      ~oracle_text:
        "Put target creature card from a graveyard onto the battlefield under your \
         control. You lose life equal to its mana value."
      "Reanimate"
  in
  test_lowering
    ~card:reanimate
    ~raw_json:
      {|{"coverage":"full","spell":{"kind":"sequence","effects":[{"kind":"move_object","destination":"reanimate","target":{"domain":"gy_permanent","filter":{"type":"Creature"}},"tapped":false},{"kind":"lose_life","amount":"previous_mana_value"}]},"catalog_abilities":[]}|};
  (* 6. Viscera Seer prompts for both the sacrifice cost and the scry. *)
  let viscera =
    mk_card
      ~type_line:"Creature — Vampire Wizard"
      ~mana_cost:"{B}"
      ~power:"1"
      ~toughness:"1"
      ~cmc:1
      ~oracle_text:"Sacrifice a creature: Scry 1."
      "Viscera Seer"
  in
  test_lowering
    ~card:viscera
    ~raw_json:
      {|{"coverage":"full","activated":[{"label":"Sacrifice a creature: Scry 1","cost":{"mana":"{0}","sacrifice_creatures":1},"timing":"instant_speed","effect":{"kind":"look_at","action":"scry","count":1}}],"catalog_abilities":[]}|};
  (* 7. MDFC back face land populated deterministically *)
  let mdfc_card : Card_ref.t =
    let front : Card_face.t =
      { name = "Custom Recovery"
      ; image_uri = None
      ; image_uri_small = None
      ; image_uri_large = None
      ; art_crop_uri = None
      ; type_line = "Sorcery"
      ; mana_cost = "{2}{G}"
      ; oracle_text = "Draw 1 card."
      ; power = None
      ; toughness = None
      ; loyalty = None
      }
    in
    let back : Card_face.t =
      { name = "Custom Sanctuary"
      ; image_uri = None
      ; image_uri_small = None
      ; image_uri_large = None
      ; art_crop_uri = None
      ; type_line = "Land"
      ; mana_cost = ""
      ; oracle_text = "Custom Sanctuary enters tapped.\n{T}: Add {G}."
      ; power = None
      ; toughness = None
      ; loyalty = None
      }
    in
    { name = "Custom Recovery // Custom Sanctuary"
    ; scryfall_id = Some "mdfc-01"
    ; faces = [ front; back ]
    ; type_line = "Sorcery // Land"
    ; mana_cost = "{2}{G}"
    ; oracle_text = front.oracle_text
    ; power = None
    ; toughness = None
    ; loyalty = None
    ; cmc = 3
    ; is_land = false
    ; is_permanent = false
    ; is_token = false
    ; layout = "modal_dfc"
    }
  in
  let mdfc_def, _ =
    Card_compiler.lower_cr_dsl_json
      ~card:mdfc_card
      (Yojson.Safe.from_string
         {|{"coverage":"full","spell":{"kind":"draw","count":1}}|})
    |> Result.ok_or_failwith
  in
  printf
    "MDFC land side: %s\n"
    (Option.value_map (Dsl.Face_def.back_land mdfc_def.faces) ~default:"none" ~f:(fun m ->
       sprintf
         "%s (etb=%s)"
         m.name
         (Sexp.to_string (Dsl.Land_etb_condition.sexp_of_t m.etb))));
  (* An optional payment is an interactive entry choice. Preserve genuine
     omissions on the other face even when the payment itself is modeled. *)
  let front, back = List.hd_exn mdfc_card.faces, List.last_exn mdfc_card.faces in
  List.iter [ 2; 3 ] ~f:(fun cost ->
    let oracle_text =
      sprintf "As this land enters, you may pay %d life. If you don't, it enters tapped.\n{T}: Add {G}." cost
    in
    let lower ?(text = oracle_text) json =
      let card = { mdfc_card with faces = [ front; { back with oracle_text = text } ] } in
      Card_compiler.lower_cr_dsl_json ~card (Yojson.Safe.from_string json)
      |> Result.ok_or_failwith
    in
    let full = {|{"coverage":"full","spell":{"kind":"draw","count":1}}|} in
    let def, warnings = lower full in
    assert (Dsl.Coverage_tier.is_full def.coverage && List.is_empty warnings);
    let expected = if cost = 2 then Dsl.Land_etb_condition.Shock_pay_2_life else Bolt_pay_3_life in
    assert (Dsl.Land_etb_condition.equal (Option.value_exn (Dsl.Face_def.back_land def.faces)).etb expected);
    let legacy =
      sprintf
        "As %s enters the battlefield, you may pay %d life. If you don't, it enters the battlefield tapped.\n{T}: Add {G}."
        back.name cost
    in
    let old_def, _ = lower ~text:legacy full in
    assert (Dsl.Coverage_tier.is_full old_def.coverage);
    let text = String.substr_replace_all oracle_text ~pattern:"tapped." ~with_:"tapped. Scry 1." in
    let omitted, _ = lower ~text full in
    assert (not (Dsl.Coverage_tier.is_full omitted.coverage));
    let partial, _ = lower {|{"coverage":"partial","omissions":"front effect omitted"}|} in
    assert (Dsl.Coverage_tier.equal partial.coverage (Partial "front effect omitted")));
  (* 8. Malicious / broken LLM JSON rejections *)
  test_lowering
    ~card:beast_within
    ~raw_json:
      {|{"coverage":"full","spell":{"target":{"domain":"damageable"},"kind":"deal_damage","amount":999}}|};
  test_lowering
    ~card:viscera
    ~raw_json:
      {|{"coverage":"full","activated":[{"label":"Infinite draw","cost":{"mana":"{0}"},"timing":"instant_speed","once_per_turn":false,"effect":{"kind":"draw","count":1}}]}|};
  test_lowering
    ~card:cultivate
    ~raw_json:{|{"coverage":"full","spell":{"kind":"destroy_the_universe"}}|};
  [%expect
    {|
    Cultivate: OK coverage=Full cat_abilities=1 warnings=0 summary=Effect: Search 1 basic -> battlefield tapped; Search 1 basic -> hand
    Llanowar Elves: OK coverage=Full cat_abilities=1 warnings=0 summary=Mana: {G}
    Aesi, Tyrant of Gyre Strait: OK coverage=Full cat_abilities=2 warnings=0 summary=Static: +1 land drop · Trigger: Landfall -> Draw 1
    Beast Within: OK coverage=Full cat_abilities=1 warnings=0 summary=Effect: Destroy target (+Beast token)
    Reanimate: OK coverage=Full cat_abilities=0 warnings=0 summary=Effect: Reanimate (lose MV life)
    Viscera Seer: OK coverage=Full cat_abilities=0 warnings=0 summary=Activated: Scry 1
    MDFC land side: Custom Sanctuary (etb=Always_tapped)
    Beast Within: REJECTED (spell out of bounds (999; expected 0..20))
    Viscera Seer: REJECTED (activated[0] is a repeatable zero-cost activated ability (infinite loop risk))
    Cultivate: REJECTED (Unknown effect kind "destroy_the_universe")
    |}]
;;

type ws_client =
  { send : Protocol.Client_msg.t -> unit
  ; reader : Protocol.Server_msg.t Async.Pipe.Reader.t
  ; close : unit -> unit
  }

let connect_ws (mgr : Room.Manager.t) : ws_client =
  let open Async in
  let c2s_r, c2s_w = Pipe.create () in
  let s2c_r, s2c_w = Pipe.create () in
  let dec_r, dec_w = Pipe.create () in
  don't_wait_for (Room.Manager.handle_connection mgr ~reader:c2s_r ~writer:s2c_w);
  don't_wait_for
    (let%map () =
       Pipe.iter s2c_r ~f:(fun raw ->
         let msg = Protocol.decode_server_msg raw |> Or_error.ok_exn in
         if not (Pipe.is_closed dec_w) then Pipe.write_without_pushback dec_w msg;
         return ())
     in
     Pipe.close dec_w);
  let send msg =
    if not (Pipe.is_closed c2s_w)
    then Pipe.write_without_pushback c2s_w (Protocol.encode_client_msg msg)
  in
  let close () =
    Pipe.close c2s_w;
    Pipe.close_read s2c_r;
    Pipe.close_read dec_r
  in
  { send; reader = dec_r; close }
;;

let read_until ?(timeout_sec = 5.0) (client : ws_client) ~f =
  let open Async in
  let rec loop () =
    match%bind
      Clock_ns.with_timeout (Time_ns.Span.of_sec timeout_sec) (Pipe.read client.reader)
    with
    | `Timeout -> failwith "Timed out waiting for expected server message"
    | `Result `Eof -> failwith "Unexpected EOF waiting for server message"
    | `Result (`Ok msg) ->
      (match f msg with
       | Some v -> return v
       | None -> loop ())
  in
  loop ()
;;

let make_temp_dir prefix =
  let dir = Filename_unix.temp_dir prefix "" in
  dir
;;

let homebrew_deck_resolver () : Scryfall.resolver =
  let open Async in
  let commander =
    mk_card
      ~type_line:"Legendary Creature — Elf Warrior"
      ~mana_cost:"{1}{G}"
      ~power:"2"
      ~toughness:"2"
      ~cmc:2
      ~oracle_text:"Trample"
      "Homebrew Sylvan Leader"
  in
  let ritual =
    mk_card
      ~type_line:"Sorcery"
      ~mana_cost:"{G}"
      ~cmc:1
      ~is_permanent:false
      ~oracle_text:"Draw two cards and gain 3 life."
      "Homebrew Verdant Ritual"
  in
  let forest =
    mk_card
      ~type_line:"Basic Land — Forest"
      ~oracle_text:"({T}: Add {G}.)"
      ~is_land:true
      "Forest"
  in
  let by_name =
    List.fold [ commander; ritual; forest ] ~init:String.Map.empty ~f:(fun acc c ->
      Map.set acc ~key:(String.lowercase c.name) ~data:c)
  in
  fun names ->
    let map =
      List.fold names ~init:String.Map.empty ~f:(fun acc name ->
        let key = String.lowercase (String.strip name) in
        match Map.find by_name key with
        | Some c -> Map.set acc ~key ~data:c
        | None -> acc)
    in
    return (map, [])
;;

let offline_homebrew_compiler ?gate () : Card_compiler.custom_compiler =
  let open Async in
  fun req ->
    let%map () =
      match gate with
      | None -> return ()
      | Some ivar -> Ivar.read ivar
    in
    let card = req.card in
    match String.lowercase card.name with
    | "homebrew verdant ritual" ->
      let json =
        Yojson.Safe.from_string
          {|{
          "coverage": "full",

          "spell": {
            "kind": "sequence",
            "effects": [
              {"kind": "draw", "count": 2},
              {"kind": "gain_life", "amount": 3}
            ]
          },
          "catalog_abilities": [{"kind": "card_draw", "amount": 2}]
        }|}
      in
      let def, warnings =
        Card_compiler.lower_cr_dsl_json ~card json |> Result.ok_or_failwith
      in
      let entry =
        Card_compiler.build_catalog_entry
          card
          (Card_compiler.lower_catalog_abilities_json ~card json)
      in
      { Card_compiler.card_name = card.name
      ; catalog_entry = (if req.need_catalog then Some entry else None)
      ; rules_def = (if req.need_rules then Some def else None)
      ; rules_status = (if req.need_rules then `Compiled_full else `Skipped)
      ; summary = Card_compiler.summarize_card_def def
      ; sexp_preview = Some (Sexp.to_string_hum (Dsl.Card_def.sexp_of_t def))
      ; warnings
      }
    | _ ->
      let catalog_entry =
        if req.need_catalog then Card_compiler.try_fast_path_catalog card else None
      in
      let rules_def, rules_status, summary, sexp_preview =
        if not req.need_rules
        then None, `Skipped, "Catalog compiled", None
        else (
          match Card_compiler.try_fast_path_rules card with
          | Some (def, _) ->
            ( Some def
            , `Compiled_full
            , Card_compiler.summarize_card_def def
            , Some (Sexp.to_string_hum (Dsl.Card_def.sexp_of_t def)) )
          | None -> None, `Failed "Not handled in mock", "Failed", None)
      in
      { Card_compiler.card_name = card.name
      ; catalog_entry
      ; rules_def
      ; rules_status
      ; summary
      ; sexp_preview
      ; warnings = []
      }
;;

let%expect_test "End-to-end WS Import_deck -> Compile_missing_cards -> disk overlay -> \
                 reload -> Cr_engine"
  =
  run_async (fun () ->
    let open Async in
    let data_dir = make_temp_dir "quadrille_cc_e2e" in
    let scryfall =
      Scryfall.create
        ~cache_dir:(Filename.concat data_dir "scryfall_cache")
        ~custom_resolver:(homebrew_deck_resolver ())
        ()
    in
    let presets =
      Bot_decks.load_presets ()
      |> List.filter ~f:(fun p ->
        match p.kind with
        | `Pod_deck _ -> true
        | `Text_deck _ -> false)
    in
    let mgr1 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~presets
        ~bot_think_delay:Time_ns.Span.zero
        ~custom_card_compiler:(offline_homebrew_compiler ())
        ()
    in
    let c1 = connect_ws mgr1 in
    c1.send
      (Protocol.Client_msg.Hello
         { room = "compile-room"
         ; name = "Alice"
         ; token = None
         ; max_seats = Some 2
         ; as_spectator = None
         });
    let%bind () =
      read_until c1 ~f:(function
        | Protocol.Server_msg.Welcome _ -> Some ()
        | _ -> None)
    in
    c1.send
      (Protocol.Client_msg.Set_rules_mode
         { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
    let%bind () =
      read_until c1 ~f:(function
        | Protocol.Server_msg.Rules_state rs
          when Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced ->
          Some ()
        | _ -> None)
    in
    let decklist_text =
      "Commander:\n\
       1 Homebrew Sylvan Leader\n\n\
       Deck:\n\
       1 Homebrew Verdant Ritual\n\
       98 Forest\n"
    in
    c1.send
      (Protocol.Client_msg.Import_deck
         { seq = 2; decklist_text; shuffle_and_draw_opening = true });
    let%bind cov_before =
      read_until c1 ~f:(function
        | Protocol.Server_msg.Import_result { seq = 2; coverage = Some cov; _ } ->
          Some cov
        | _ -> None)
    in
    printf
      "Before compile: missing_catalog=%d missing_rules=%d runtime=%d\n"
      (List.length cov_before.missing_catalog_cards)
      (List.length cov_before.missing_rules_cards)
      cov_before.rules_runtime_compiled;
    c1.send
      (Protocol.Client_msg.Compile_missing_cards
         { seq = 3; compile_catalog = true; compile_rules = true; target_seat = None });
    let progress_seen = ref 0 in
    let%bind catalog_added, rules_compiled, rules_failed, updated_coverage =
      read_until c1 ~f:(function
        | Protocol.Server_msg.Compile_missing_progress { seq = 3; _ } ->
          incr progress_seen;
          None
        | Protocol.Server_msg.Compile_missing_result
            { seq = 3; catalog_added; rules_compiled; rules_failed; updated_coverage; _ }
          -> Some (catalog_added, rules_compiled, rules_failed, updated_coverage)
        | _ -> None)
    in
    let cov_after = Option.value_exn updated_coverage in
    printf
      "Compile result: progress_frames>=1=%b catalog_added=%d rules_compiled=%d \
       rules_failed=%d\n"
      (!progress_seen >= 1)
      catalog_added
      rules_compiled
      rules_failed;
    printf
      "After compile: missing_catalog=%d missing_rules=%d runtime=%d\n"
      (List.length cov_after.missing_catalog_cards)
      (List.length cov_after.missing_rules_cards)
      cov_after.rules_runtime_compiled;
    let%bind () = Room.Manager.flush_all mgr1 in
    c1.close ();
    let cat_exists =
      match Sys_unix.file_exists (Filename.concat data_dir "catalog_overlay.sexp") with
      | `Yes -> true
      | _ -> false
    in
    let dsl_exists =
      match Sys_unix.file_exists (Filename.concat data_dir "cr_dsl_overlay.sexp") with
      | `Yes -> true
      | _ -> false
    in
    printf "Overlay files persisted: catalog=%b cr_dsl=%b\n" cat_exists dsl_exists;
    (* Reload into a brand-new Room.Manager and start a Rules_session executing the
       compiled card! *)
    let mgr2 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~presets
        ~bot_think_delay:Time_ns.Span.zero
        ~seed_generator:(fun () -> 42)
        ()
    in
    let c2 = connect_ws mgr2 in
    c2.send
      (Protocol.Client_msg.Hello
         { room = "reload-room"
         ; name = "Alice"
         ; token = None
         ; max_seats = Some 2
         ; as_spectator = None
         });
    let%bind () =
      read_until c2 ~f:(function
        | Protocol.Server_msg.Welcome _ -> Some ()
        | _ -> None)
    in
    c2.send
      (Protocol.Client_msg.Set_rules_mode
         { seq = 10; mode = Protocol.Rules_mode.Rules_enforced });
    let%bind () =
      read_until c2 ~f:(function
        | Protocol.Server_msg.Rules_state rs
          when Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced ->
          Some ()
        | _ -> None)
    in
    c2.send
      (Protocol.Client_msg.Import_deck
         { seq = 11; decklist_text; shuffle_and_draw_opening = true });
    let%bind cov_reloaded =
      read_until c2 ~f:(function
        | Protocol.Server_msg.Import_result { seq = 11; coverage = Some cov; _ } ->
          Some cov
        | _ -> None)
    in
    printf
      "Reloaded manager coverage: missing_catalog=%d missing_rules=%d runtime=%d\n"
      (List.length cov_reloaded.missing_catalog_cards)
      (List.length cov_reloaded.missing_rules_cards)
      cov_reloaded.rules_runtime_compiled;
    c2.send
      (Protocol.Client_msg.Add_bot
         { seq = 12
         ; name = Some "Opponent Bot"
         ; persona = Protocol.Bot_persona.Timmy
         ; engine = Protocol.Bot_engine.Heuristic
         ; deck = Protocol.Bot_deck_source.Preset { preset_id = (List.hd_exn presets).id }
         ; spark_host = None
         });
    let%bind () =
      read_until c2 ~f:(function
        | Protocol.Server_msg.Rules_state rs when rs.can_start -> Some ()
        | _ -> None)
    in
    c2.send (Protocol.Client_msg.Start_rules_game { seq = 13; seed = Some 1337 });
    let%bind () =
      read_until c2 ~f:(function
        | Protocol.Server_msg.Rules_state rs
          when Protocol.Rules_game_phase.equal rs.phase Protocol.Rules_game_phase.Active
          -> Some ()
        | _ -> None)
    in
    printf "Reloaded Rules_session started with compiled overlay: true\n";
    (* Verify the persisted cr_dsl_overlay.sexp actually executes in Cr_engine *)
    let persisted_defs =
      Sexp.load_sexps_conv_exn
        (Filename.concat data_dir "cr_dsl_overlay.sexp")
        Dsl.Card_def.t_of_sexp
      |> List.fold ~init:String.Map.empty ~f:(fun acc d ->
        Map.set acc ~key:(Dsl.normalize_name d.name) ~data:d)
    in
    let open Quadrille_rules in
    let module P_seat = Quadrille_protocol.Seat in
    let module P_ids = Quadrille_protocol.Ids in
    let module P_action = Quadrille_protocol.Action in
    let module P_phase = Quadrille_protocol.Phase in
    let ritual_oracle =
      Rules_deck.card_ref_to_enriched_oracle
        (mk_card
           ~type_line:"Sorcery"
           ~mana_cost:"{G}"
           ~cmc:1
           ~is_permanent:false
           ~oracle_text:"Draw two cards and gain 3 life."
           "Homebrew Verdant Ritual")
    in
    let d0 = List.hd_exn Sample_decks.default_pod |> snd in
    let d1 = List.nth_exn Sample_decks.default_pod 1 |> snd in
    let eng =
      Cr_engine.create
        ~game_id:(P_ids.Game_id.of_int 999)
        ~seed:7
        ~extra_defs:persisted_defs
        ~decks:[ P_seat.Seat_0, d0; P_seat.Seat_1, d1 ]
        ()
      |> Result.ok_or_failwith
    in
    Cr_engine.set_check_invariants eng true;
    Cr_engine.Inspect.set_phase eng ~active:P_seat.Seat_0 P_phase.Precombat_main;
    let hand_before = List.length (Cr_engine.Inspect.hand eng P_seat.Seat_0) in
    let life_before = Cr_engine.Inspect.life eng P_seat.Seat_0 in
    let obj = Cr_engine.Inspect.put_in_hand eng ~owner:P_seat.Seat_0 ritual_oracle in
    Cr_engine.Inspect.add_mana eng P_seat.Seat_0 (Cr_types.Mana_symbol.Color G) 1;
    let cast_idx =
      match Cr_engine.advance eng with
      | Engine_intf.Step_result.Needs_decision
          { seat; prompt = P_action.Prompt_kind.Priority choices; _ }
        when P_seat.equal seat P_seat.Seat_0 ->
        List.find_mapi choices ~f:(fun idx ch ->
          match ch with
          | P_action.Legal_choice.Cast_spell { card_id; _ }
            when P_ids.Card_instance_id.equal card_id obj.id -> Some idx
          | _ -> None)
        |> Option.value_exn
      | _ -> failwith "Expected Priority decision for Seat_0"
    in
    Cr_engine.apply_action
      eng
      P_seat.Seat_0
      (P_action.Choose_legal_index { index = cast_idx; mana_constraint = None })
    |> Result.ok_or_failwith;
    Cr_engine.Inspect.resolve_all_stack eng;
    let hand_after = List.length (Cr_engine.Inspect.hand eng P_seat.Seat_0) in
    let life_after = Cr_engine.Inspect.life eng P_seat.Seat_0 in
    printf
      "Cr_engine executed compiled ritual: hand_delta=%+d life_delta=%+d\n"
      (hand_after - hand_before)
      (life_after - life_before);
    Room.Manager.close_all_bots mgr2;
    c2.close ();
    return ());
  [%expect
    {|
    Before compile: missing_catalog=2 missing_rules=2 runtime=0
    Compile result: progress_frames>=1=true catalog_added=2 rules_compiled=2 rules_failed=0
    After compile: missing_catalog=0 missing_rules=0 runtime=2
    Overlay files persisted: catalog=true cr_dsl=true
    Reloaded manager coverage: missing_catalog=0 missing_rules=0 runtime=2
    Reloaded Rules_session started with compiled overlay: true
    Cr_engine executed compiled ritual: hand_delta=+2 life_delta=+3
    |}]
;;

let%expect_test "Non-blocking Ping/Pong, duplicate-click guard, and spectator permission \
                 denial"
  =
  run_async (fun () ->
    let open Async in
    let data_dir = make_temp_dir "quadrille_cc_guards" in
    let scryfall =
      Scryfall.create
        ~cache_dir:(Filename.concat data_dir "scryfall_cache")
        ~custom_resolver:(homebrew_deck_resolver ())
        ()
    in
    let gate = Ivar.create () in
    let mgr =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~presets:[]
        ~custom_card_compiler:(offline_homebrew_compiler ~gate ())
        ()
    in
    let human = connect_ws mgr in
    human.send
      (Protocol.Client_msg.Hello
         { room = "guard-room"
         ; name = "Alice"
         ; token = None
         ; max_seats = Some 4
         ; as_spectator = None
         });
    let%bind () =
      read_until human ~f:(function
        | Protocol.Server_msg.Welcome _ -> Some ()
        | _ -> None)
    in
    let decklist_text =
      "Commander:\n\
       1 Homebrew Sylvan Leader\n\n\
       Deck:\n\
       1 Homebrew Verdant Ritual\n\
       98 Forest\n"
    in
    human.send
      (Protocol.Client_msg.Import_deck
         { seq = 1; decklist_text; shuffle_and_draw_opening = false });
    let%bind () =
      read_until human ~f:(function
        | Protocol.Server_msg.Import_result { seq = 1; _ } -> Some ()
        | _ -> None)
    in
    (* Start slow gated compilation *)
    human.send
      (Protocol.Client_msg.Compile_missing_cards
         { seq = 2; compile_catalog = true; compile_rules = true; target_seat = None });
    let%bind () =
      read_until human ~f:(function
        | Protocol.Server_msg.Compile_missing_progress { seq = 2; _ } -> Some ()
        | _ -> None)
    in
    (* 1. Ping/Pong must succeed immediately while compile is in flight *)
    human.send (Protocol.Client_msg.Ping { ts = 987654 });
    let%bind pong_ts =
      read_until human ~f:(function
        | Protocol.Server_msg.Pong { ts } -> Some ts
        | _ -> None)
    in
    printf "Non-blocking Pong received while compiling: ts=%d\n" pong_ts;
    (* 2. Duplicate Compile_missing_cards must be rejected immediately *)
    human.send
      (Protocol.Client_msg.Compile_missing_cards
         { seq = 3; compile_catalog = true; compile_rules = true; target_seat = None });
    let%bind dup_err =
      read_until human ~f:(function
        | Protocol.Server_msg.Error { seq = Some 3; message } -> Some message
        | _ -> None)
    in
    printf "Duplicate guard error: %s\n" dup_err;
    (* Release gate and wait for completion *)
    Ivar.fill_exn gate ();
    let%bind () =
      read_until human ~f:(function
        | Protocol.Server_msg.Compile_missing_result { seq = 2; _ } -> Some ()
        | _ -> None)
    in
    (* 3. Spectator in a human room must be denied *)
    let spec = connect_ws mgr in
    spec.send
      (Protocol.Client_msg.Hello
         { room = "guard-room"
         ; name = "Watcher"
         ; token = None
         ; max_seats = None
         ; as_spectator = Some true
         });
    let%bind () =
      read_until spec ~f:(function
        | Protocol.Server_msg.Welcome { viewer = Viewer.Spectator; _ } -> Some ()
        | _ -> None)
    in
    spec.send
      (Protocol.Client_msg.Compile_missing_cards
         { seq = 4; compile_catalog = true; compile_rules = true; target_seat = Some 0 });
    let%bind spec_err =
      read_until spec ~f:(function
        | Protocol.Server_msg.Error { seq = Some 4; message } -> Some message
        | _ -> None)
    in
    printf "Spectator denial error: %s\n" spec_err;
    human.close ();
    spec.close ();
    return ());
  [%expect
    {|
    Non-blocking Pong received while compiling: ts=987654
    Duplicate guard error: Card compilation is already in progress for this room
    Spectator denial error: Spectators cannot compile cards while human players are seated
    |}]
;;

let mdfc_glasswing_card () : Card_ref.t =
  let front : Card_face.t =
    { name = "Glasswing Grace"
    ; image_uri = None
    ; image_uri_small = None
    ; image_uri_large = None
    ; art_crop_uri = None
    ; type_line = "Enchantment — Aura"
    ; mana_cost = "{3}{W/B}{W/B}"
    ; oracle_text =
        "Enchant creature\nEnchanted creature gets +2/+2 and has flying and lifelink."
    ; power = None
    ; toughness = None
    ; loyalty = None
    }
  in
  let back : Card_face.t =
    { name = "Age-Graced Chapel"
    ; image_uri = None
    ; image_uri_small = None
    ; image_uri_large = None
    ; art_crop_uri = None
    ; type_line = "Land"
    ; mana_cost = ""
    ; oracle_text = "Age-Graced Chapel enters tapped.\n{T}: Add {W} or {B}."
    ; power = None
    ; toughness = None
    ; loyalty = None
    }
  in
  { name = "Glasswing Grace // Age-Graced Chapel"
  ; scryfall_id = Some "mdfc-glasswing-01"
  ; faces = [ front; back ]
  ; type_line = "Enchantment — Aura // Land"
  ; mana_cost = "{3}{W/B}{W/B}"
  ; oracle_text = front.oracle_text
  ; power = None
  ; toughness = None
  ; loyalty = None
  ; cmc = 5
  ; is_land = false
  ; is_permanent = true
  ; is_token = false
  ; layout = "modal_dfc"
  }
;;

let mdfc_deck_resolver () : Scryfall.resolver =
  let open Async in
  let liesa =
    mk_card
      ~type_line:"Legendary Creature — Angel"
      ~mana_cost:"{2}{W}{W}{B}"
      ~power:"5"
      ~toughness:"5"
      ~cmc:5
      ~oracle_text:"Flying, lifelink"
      "Liesa, Shroud of Dusk"
  in
  let glasswing = mdfc_glasswing_card () in
  let plains =
    mk_card
      ~type_line:"Basic Land — Plains"
      ~oracle_text:"({T}: Add {W}.)"
      ~is_land:true
      "Plains"
  in
  let by_name =
    List.fold [ liesa; glasswing; plains ] ~init:String.Map.empty ~f:(fun acc c ->
      let acc = Map.set acc ~key:(String.lowercase c.name) ~data:c in
      let front = String.lowercase (Dsl.front_face_name c.name) in
      Map.set acc ~key:front ~data:c)
  in
  fun names ->
    let map =
      List.fold names ~init:String.Map.empty ~f:(fun acc name ->
        let key = String.lowercase (String.strip name) in
        match Map.find by_name key with
        | Some c -> Map.set acc ~key ~data:c
        | None -> acc)
    in
    return (map, [])
;;

let mdfc_compiler () : Card_compiler.custom_compiler =
  let open Async in
  fun req ->
    let card = req.card in
    match String.lowercase card.name with
    | "glasswing grace // age-graced chapel" ->
      let json =
        Yojson.Safe.from_string
          {|{
          "coverage": "full",
          "spell": {"kind":"permanent_aura","enchant":{"domain":"creature"}},
          "statics": [
            {"kind":"continuous_grant","filter":"attached_to_source","mods":[
              {"kind":"modify_pt","power":2,"toughness":2},
              {"kind":"add_keyword","keyword":"flying"},
              {"kind":"add_keyword","keyword":"lifelink"}
            ]}
          ],
          "catalog_abilities": []
        }|}
      in
      let def, warnings =
        Card_compiler.lower_cr_dsl_json ~card json |> Result.ok_or_failwith
      in
      let entry = Card_compiler.build_catalog_entry card [] in
      return
        { Card_compiler.card_name = card.name
        ; catalog_entry = (if req.need_catalog then Some entry else None)
        ; rules_def = (if req.need_rules then Some def else None)
        ; rules_status = (if req.need_rules then `Compiled_full else `Skipped)
        ; summary = Card_compiler.summarize_card_def def
        ; sexp_preview = Some (Sexp.to_string_hum (Dsl.Card_def.sexp_of_t def))
        ; warnings
        }
    | _ ->
      let catalog_entry =
        if req.need_catalog then Card_compiler.try_fast_path_catalog card else None
      in
      return
        { Card_compiler.card_name = card.name
        ; catalog_entry
        ; rules_def = None
        ; rules_status = `Skipped
        ; summary = "Catalog only"
        ; sexp_preview = None
        ; warnings = []
        }
;;

let%expect_test "H2: Multi-face MDFC normalization, coverage consistency, and \
                 single-entry disk persistence"
  =
  run_async (fun () ->
    let open Async in
    let data_dir = make_temp_dir "quadrille_cc_h2_mdfc" in
    let scryfall =
      Scryfall.create
        ~cache_dir:(Filename.concat data_dir "scryfall_cache")
        ~custom_resolver:(mdfc_deck_resolver ())
        ()
    in
    let mgr1 =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~presets:[]
        ~custom_card_compiler:(mdfc_compiler ())
        ()
    in
    let c1 = connect_ws mgr1 in
    c1.send
      (Protocol.Client_msg.Hello
         { room = "mdfc-room"
         ; name = "Alice"
         ; token = None
         ; max_seats = Some 2
         ; as_spectator = None
         });
    let%bind () =
      read_until c1 ~f:(function
        | Protocol.Server_msg.Welcome _ -> Some ()
        | _ -> None)
    in
    c1.send
      (Protocol.Client_msg.Set_rules_mode
         { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
    let%bind () =
      read_until c1 ~f:(function
        | Protocol.Server_msg.Rules_state rs
          when Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced ->
          Some ()
        | _ -> None)
    in
    let decklist_text =
      "Commander:\n\
       1 Liesa, Shroud of Dusk\n\n\
       Deck:\n\
       1 Glasswing Grace // Age-Graced Chapel\n\
       98 Plains\n"
    in
    c1.send
      (Protocol.Client_msg.Import_deck
         { seq = 2; decklist_text; shuffle_and_draw_opening = true });
    let%bind cov_before =
      read_until c1 ~f:(function
        | Protocol.Server_msg.Import_result { seq = 2; coverage = Some cov; _ } ->
          Some cov
        | _ -> None)
    in
    printf
      "Before compile: missing_rules=%d runtime=%d\n"
      (List.length cov_before.missing_rules_cards)
      cov_before.rules_runtime_compiled;
    c1.send
      (Protocol.Client_msg.Compile_missing_cards
         { seq = 3; compile_catalog = true; compile_rules = true; target_seat = None });
    let%bind rules_compiled, cov_after =
      read_until c1 ~f:(function
        | Protocol.Server_msg.Compile_missing_result
            { seq = 3; rules_compiled; updated_coverage = Some cov; _ } ->
          Some (rules_compiled, cov)
        | _ -> None)
    in
    printf
      "After compile: rules_compiled=%d missing_rules=%d runtime=%d\n"
      rules_compiled
      (List.length cov_after.missing_rules_cards)
      cov_after.rules_runtime_compiled;
    let overlay_snap = Room.Manager.cr_dsl_overlay_snapshot mgr1 in
    printf
      "Overlay keys: full=%b front=%b\n"
      (Map.mem overlay_snap "glasswing grace // age-graced chapel")
      (Map.mem overlay_snap "glasswing grace");
    let%bind () = Room.Manager.flush_all mgr1 in
    c1.close ();
    let persisted_entries =
      Sexp.load_sexps (Filename.concat data_dir "cr_dsl_overlay.sexp")
    in
    printf "Persisted cr_dsl_overlay.sexp entries=%d\n" (List.length persisted_entries);
    let mgr2 = Room.Manager.create ~data_dir ~scryfall ~presets:[] () in
    let reloaded_snap = Room.Manager.cr_dsl_overlay_snapshot mgr2 in
    printf
      "Reloaded overlay keys: full=%b front=%b\n"
      (Map.mem reloaded_snap "glasswing grace // age-graced chapel")
      (Map.mem reloaded_snap "glasswing grace");
    let c2 = connect_ws mgr2 in
    c2.send
      (Protocol.Client_msg.Hello
         { room = "mdfc-reload"
         ; name = "Alice"
         ; token = None
         ; max_seats = Some 2
         ; as_spectator = None
         });
    let%bind () =
      read_until c2 ~f:(function
        | Protocol.Server_msg.Welcome _ -> Some ()
        | _ -> None)
    in
    c2.send
      (Protocol.Client_msg.Import_deck
         { seq = 4; decklist_text; shuffle_and_draw_opening = false });
    let%bind cov_reloaded =
      read_until c2 ~f:(function
        | Protocol.Server_msg.Import_result { seq = 4; coverage = Some cov; _ } ->
          Some cov
        | _ -> None)
    in
    printf
      "Reloaded coverage: missing_rules=%d runtime=%d\n"
      (List.length cov_reloaded.missing_rules_cards)
      cov_reloaded.rules_runtime_compiled;
    c2.close ();
    return ());
  [%expect
    {|
    Before compile: missing_rules=1 runtime=0
    After compile: rules_compiled=1 missing_rules=0 runtime=1
    Overlay keys: full=true front=true
    Persisted cr_dsl_overlay.sexp entries=1
    Reloaded overlay keys: full=true front=true
    Reloaded coverage: missing_rules=0 runtime=1
    |}]
;;

let%expect_test "M3: Reject Start_rules_game and Fill_bots_and_start_rules while card \
                 compilation is in flight"
  =
  run_async (fun () ->
    let open Async in
    let data_dir = make_temp_dir "quadrille_cc_m3_race" in
    let scryfall =
      Scryfall.create
        ~cache_dir:(Filename.concat data_dir "scryfall_cache")
        ~custom_resolver:(homebrew_deck_resolver ())
        ()
    in
    let presets =
      Bot_decks.load_presets ()
      |> List.filter ~f:(fun p ->
        match p.kind with
        | `Pod_deck _ -> true
        | `Text_deck _ -> false)
    in
    let gate = Ivar.create () in
    let mgr =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~presets
        ~bot_think_delay:Time_ns.Span.zero
        ~custom_card_compiler:(offline_homebrew_compiler ~gate ())
        ()
    in
    let c = connect_ws mgr in
    c.send
      (Protocol.Client_msg.Hello
         { room = "race-room"
         ; name = "Alice"
         ; token = None
         ; max_seats = Some 2
         ; as_spectator = None
         });
    let%bind () =
      read_until c ~f:(function
        | Protocol.Server_msg.Welcome _ -> Some ()
        | _ -> None)
    in
    c.send
      (Protocol.Client_msg.Set_rules_mode
         { seq = 1; mode = Protocol.Rules_mode.Rules_enforced });
    let%bind () =
      read_until c ~f:(function
        | Protocol.Server_msg.Rules_state rs
          when Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced ->
          Some ()
        | _ -> None)
    in
    let decklist_text =
      "Commander:\n\
       1 Homebrew Sylvan Leader\n\n\
       Deck:\n\
       1 Homebrew Verdant Ritual\n\
       98 Forest\n"
    in
    c.send
      (Protocol.Client_msg.Import_deck
         { seq = 2; decklist_text; shuffle_and_draw_opening = true });
    let%bind () =
      read_until c ~f:(function
        | Protocol.Server_msg.Import_result { seq = 2; _ } -> Some ()
        | _ -> None)
    in
    c.send
      (Protocol.Client_msg.Add_bot
         { seq = 3
         ; name = Some "Opponent Bot"
         ; persona = Protocol.Bot_persona.Timmy
         ; engine = Protocol.Bot_engine.Heuristic
         ; deck = Protocol.Bot_deck_source.Preset { preset_id = (List.hd_exn presets).id }
         ; spark_host = None
         });
    let%bind () =
      read_until c ~f:(function
        | Protocol.Server_msg.Rules_state rs when List.length rs.seats_readiness = 2 ->
          let seat = List.hd_exn rs.seats_readiness in
          assert (not rs.can_start && not seat.deck_valid);
          let error = Option.value_exn seat.deck_error in
          assert (String.is_substring error ~substring:"Homebrew Sylvan Leader");
          assert (String.is_substring error ~substring:"Homebrew Verdant Ritual");
          Some ()
        | _ -> None)
    in
    (* Kick off gated compilation — server must immediately broadcast can_start=false *)
    c.send
      (Protocol.Client_msg.Compile_missing_cards
         { seq = 4; compile_catalog = true; compile_rules = true; target_seat = None });
    let%bind blocker =
      read_until c ~f:(function
        | Protocol.Server_msg.Rules_state rs when not rs.can_start ->
          Some (Option.value rs.start_blocker ~default:"<none>")
        | _ -> None)
    in
    printf "In-flight Rules_state: can_start=false blocker=%s\n" blocker;
    c.send (Protocol.Client_msg.Start_rules_game { seq = 5; seed = Some 123 });
    let%bind start_err =
      read_until c ~f:(function
        | Protocol.Server_msg.Error { seq = Some 5; message } -> Some message
        | _ -> None)
    in
    printf "Start_rules_game error: %s\n" start_err;
    c.send
      (Protocol.Client_msg.Fill_bots_and_start_rules
         { seq = 6; engine = Protocol.Bot_engine.Heuristic });
    let%bind fill_err =
      read_until c ~f:(function
        | Protocol.Server_msg.Error { seq = Some 6; message } -> Some message
        | _ -> None)
    in
    printf "Fill_bots_and_start_rules error: %s\n" fill_err;
    (* Release gate -> compile completes -> Rules_state restores can_start=true *)
    Ivar.fill_exn gate ();
    let%bind () =
      read_until c ~f:(function
        | Protocol.Server_msg.Compile_missing_result { seq = 4; rules_compiled = 2; _ } ->
          Some ()
        | _ -> None)
    in
    let%bind () =
      read_until c ~f:(function
        | Protocol.Server_msg.Rules_state rs
          when rs.can_start && Option.is_none rs.start_blocker -> Some ()
        | _ -> None)
    in
    printf "Post-compile Rules_state: can_start=true\n";
    c.send (Protocol.Client_msg.Start_rules_game { seq = 7; seed = Some 123 });
    let%bind () =
      read_until c ~f:(function
        | Protocol.Server_msg.Rules_state rs
          when Protocol.Rules_game_phase.equal rs.phase Protocol.Rules_game_phase.Active
          -> Some ()
        | _ -> None)
    in
    printf "Start_rules_game succeeded after compile: true\n";
    Room.Manager.close_all_bots mgr;
    c.close ();
    return ());
  [%expect
    {|
    In-flight Rules_state: can_start=false blocker=Card compilation in progress…
    Start_rules_game error: Cannot start a rules game while card compilation is in progress
    Fill_bots_and_start_rules error: Cannot start a rules game while card compilation is in progress
    Post-compile Rules_state: can_start=true
    Start_rules_game succeeded after compile: true
    |}]
;;

let%expect_test "M5: Evaluator.run_stage_0 and Refine_api respect runtime-compiled \
                 cr_dsl_overlay"
  =
  run_async (fun () ->
    let open Async in
    let data_dir = make_temp_dir "quadrille_cc_m5_refine" in
    let scryfall =
      Scryfall.create
        ~cache_dir:(Filename.concat data_dir "scryfall_cache")
        ~custom_resolver:(mdfc_deck_resolver ())
        ()
    in
    let mgr =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~presets:[]
        ~custom_card_compiler:(mdfc_compiler ())
        ()
    in
    let decklist_text =
      "Commander:\n\
       1 Liesa, Shroud of Dusk\n\n\
       Deck:\n\
       1 Glasswing Grace // Age-Graced Chapel\n\
       98 Plains\n"
    in
    let dl =
      Quadrille_core.Decklist.of_string ~name:"Liesa MDFC Test" decklist_text
      |> Or_error.ok_exn
    in
    let catalog = Room.Manager.catalog_snapshot mgr in
    let s0_before =
      Quadrille_refine.Evaluator.run_stage_0
        ~catalog
        ~target_bracket:Quadrille_core.Bracket.Tier.Bracket_3
        ~extra_defs:(Room.Manager.cr_dsl_overlay_snapshot mgr)
        dl
    in
    printf
      "Stage 0 before compile: unique_fallback=%d\n"
      s0_before.dsl_coverage.unique_fallback;
    (* Compile via WS so mgr.cr_dsl_overlay is populated *)
    let c = connect_ws mgr in
    c.send
      (Protocol.Client_msg.Hello
         { room = "m5-room"
         ; name = "Alice"
         ; token = None
         ; max_seats = Some 2
         ; as_spectator = None
         });
    let%bind () =
      read_until c ~f:(function
        | Protocol.Server_msg.Welcome _ -> Some ()
        | _ -> None)
    in
    c.send
      (Protocol.Client_msg.Import_deck
         { seq = 1; decklist_text; shuffle_and_draw_opening = false });
    let%bind () =
      read_until c ~f:(function
        | Protocol.Server_msg.Import_result { seq = 1; _ } -> Some ()
        | _ -> None)
    in
    c.send
      (Protocol.Client_msg.Compile_missing_cards
         { seq = 2; compile_catalog = true; compile_rules = true; target_seat = None });
    let%bind () =
      read_until c ~f:(function
        | Protocol.Server_msg.Compile_missing_result { seq = 2; rules_compiled = 1; _ } ->
          Some ()
        | _ -> None)
    in
    let catalog_after = Room.Manager.catalog_snapshot mgr in
    let extra_defs_after = Room.Manager.cr_dsl_overlay_snapshot mgr in
    let s0_after =
      Quadrille_refine.Evaluator.run_stage_0
        ~catalog:catalog_after
        ~target_bracket:Quadrille_core.Bracket.Tier.Bracket_3
        ~extra_defs:extra_defs_after
        dl
    in
    printf
      "Stage 0 after compile: unique_fallback=%d unique_full=%d\n"
      s0_after.dsl_coverage.unique_fallback
      s0_after.dsl_coverage.unique_full;
    (* Also verify Refine_api threads extra_defs_snapshot into POST /api/refine/sessions *)
    let token = String.make 64 'b' in
    let api =
      Refine_api.create
        ~data_dir
        ~owner_token:(Refine_api.Owner_token.of_string token |> Or_error.ok_exn)
        ~catalog_snapshot:(fun () -> Room.Manager.catalog_snapshot mgr)
        ~extra_defs_snapshot:(fun () -> Room.Manager.cr_dsl_overlay_snapshot mgr)
        ()
    in
    let req_body =
      `Assoc
        [ "deck_text", `String decklist_text
        ; "deck_name", `String "Liesa MDFC Test"
        ; "target_bracket", `Int 3
        ]
      |> Yojson.Safe.to_string
      |> Cohttp_async.Body.of_string
    in
    let req =
      Cohttp.Request.make
        ~meth:`POST
        ~headers:(Cohttp.Header.init_with "authorization" ("Bearer " ^ token))
        (Uri.of_string "http://localhost/api/refine/sessions")
    in
    let%bind resp, resp_body = Refine_api.handle_request api ~body:req_body req in
    let status = Cohttp.Response.status resp |> Cohttp.Code.code_of_status in
    let%bind body_str = Cohttp_async.Body.to_string resp_body in
    let sess =
      Yojson.Safe.from_string body_str |> Quadrille_refine.Types.Session.t_of_yojson
    in
    let rev = Quadrille_refine.Types.Session.current_revision sess in
    let api_s0 = Option.value_exn rev.stage_0 in
    printf
      "Refine_api POST /api/refine/sessions: status=%d unique_fallback=%d\n"
      status
      api_s0.dsl_coverage.unique_fallback;
    c.close ();
    return ());
  [%expect
    {|
    Stage 0 before compile: unique_fallback=1
    Stage 0 after compile: unique_fallback=0 unique_full=3
    Refine_api POST /api/refine/sessions: status=201 unique_fallback=0
    |}]
;;

let%expect_test "M-NEW-1 & M-NEW-4: Multi-face fast-path guards, Pathway MDFC, prompt \
                 secondary faces, honesty downgrade, and forbidden mana ability \
                 rejection"
  =
  let foulmire : Card_ref.t =
    let front : Card_face.t =
      { name = "Foulmire Knight"
      ; image_uri = None
      ; image_uri_small = None
      ; image_uri_large = None
      ; art_crop_uri = None
      ; type_line = "Creature — Zombie Knight"
      ; mana_cost = "{B}"
      ; oracle_text = "Deathtouch"
      ; power = Some "1"
      ; toughness = Some "1"
      ; loyalty = None
      }
    in
    let back : Card_face.t =
      { name = "Profane Insight"
      ; image_uri = None
      ; image_uri_small = None
      ; image_uri_large = None
      ; art_crop_uri = None
      ; type_line = "Instant — Adventure"
      ; mana_cost = "{2}{B}"
      ; oracle_text = "You draw a card and you lose 1 life."
      ; power = None
      ; toughness = None
      ; loyalty = None
      }
    in
    { name = "Foulmire Knight // Profane Insight"
    ; scryfall_id = Some "adv-foulmire-01"
    ; faces = [ front; back ]
    ; type_line = "Creature — Zombie Knight // Instant — Adventure"
    ; mana_cost = "{B} // {2}{B}"
    ; oracle_text = front.oracle_text
    ; power = Some "1"
    ; toughness = Some "1"
    ; loyalty = None
    ; cmc = 1
    ; is_land = false
    ; is_permanent = true
    ; is_token = false
    ; layout = "adventure"
    }
  in
  printf
    "Foulmire fast-path: catalog=%b rules=%b\n"
    (Option.is_some (Card_compiler.try_fast_path_catalog foulmire))
    (Option.is_some (Card_compiler.try_fast_path_rules foulmire));
  let prompt = Card_compiler.format_user_prompt ~card:foulmire ~rulings:[] in
  printf
    "Foulmire prompt includes Adventure face: name=%b text=%b\n"
    (String.is_substring prompt ~substring:"Profane Insight")
    (String.is_substring prompt ~substring:"You draw a card and you lose 1 life.");
  let foulmire_def, _ =
    Card_compiler.lower_cr_dsl_json
      ~card:foulmire
      (Yojson.Safe.from_string {|{"coverage":"full","extra_keywords":["deathtouch"]}|})
    |> Result.ok_or_failwith
  in
  printf
    "Foulmire lowered coverage: %s\n"
    (Dsl.Coverage_tier.to_string foulmire_def.coverage);
  let pathway : Card_ref.t =
    let front : Card_face.t =
      { name = "Needleverge Pathway"
      ; image_uri = None
      ; image_uri_small = None
      ; image_uri_large = None
      ; art_crop_uri = None
      ; type_line = "Land"
      ; mana_cost = ""
      ; oracle_text = "{T}: Add {R}."
      ; power = None
      ; toughness = None
      ; loyalty = None
      }
    in
    let back : Card_face.t =
      { name = "Pillarverge Pathway"
      ; image_uri = None
      ; image_uri_small = None
      ; image_uri_large = None
      ; art_crop_uri = None
      ; type_line = "Land"
      ; mana_cost = ""
      ; oracle_text = "{T}: Add {W}."
      ; power = None
      ; toughness = None
      ; loyalty = None
      }
    in
    { name = "Needleverge Pathway // Pillarverge Pathway"
    ; scryfall_id = Some "pathway-needleverge-01"
    ; faces = [ front; back ]
    ; type_line = "Land // Land"
    ; mana_cost = ""
    ; oracle_text = front.oracle_text
    ; power = None
    ; toughness = None
    ; loyalty = None
    ; cmc = 0
    ; is_land = true
    ; is_permanent = true
    ; is_token = false
    ; layout = "modal_dfc"
    }
  in
  let pathway_cat = Card_compiler.try_fast_path_catalog pathway |> Option.value_exn in
  printf
    "Pathway catalog abilities: %s\n"
    (Sexp.to_string_hum ([%sexp_of: Catalog.Ability.t list] pathway_cat.abilities));
  let pathway_def, _ = Card_compiler.try_fast_path_rules pathway |> Option.value_exn in
  printf
    "Pathway rules: coverage=%s summary=%s mdfc=%s\n"
    (Dsl.Coverage_tier.to_string pathway_def.coverage)
    (Card_compiler.summarize_card_def pathway_def)
    (Option.value_map (Dsl.Face_def.back_land pathway_def.faces) ~default:"none" ~f:(fun m ->
       sprintf
         "%s (%s)"
         m.name
         (Sexp.to_string ([%sexp_of: Quadrille_protocol.Card.Color.t list] m.colors))));
  (* M-NEW-4: card-specific mana_ability kinds are rejected by JSON IR lowering *)
  let generic_land =
    mk_card ~type_line:"Land" ~oracle_text:"{T}: Add {C}." ~is_land:true "Custom Land"
  in
  List.iter
    [ "forbidden_orchard"; "moonsnare_tap_other"; "river_of_tears"; "spire_of_industry" ]
    ~f:(fun kind ->
      let json =
        Yojson.Safe.from_string
          (sprintf {|{"coverage":"full","mana_abilities":[{"kind":%S}]}|} kind)
      in
      match Card_compiler.lower_cr_dsl_json ~card:generic_land json with
      | Ok _ -> printf "M-NEW-4 %s: UNEXPECTED OK\n" kind
      | Error err -> printf "M-NEW-4 %s: REJECTED (%s)\n" kind err);
  [%expect
    {|
    Foulmire fast-path: catalog=false rules=false
    Foulmire prompt includes Adventure face: name=true text=true
    Foulmire lowered coverage: Partial (secondary face (Profane Insight) not modeled in CR DSL)
    Pathway catalog abilities: ((Mana_producer (produces (Choice (White Red))) (amount 1)))
    Pathway rules: coverage=Full summary=Mana: {R} mdfc=Pillarverge Pathway ((W))
    M-NEW-4 forbidden_orchard: REJECTED (Unknown mana_ability kind "forbidden_orchard")
    M-NEW-4 moonsnare_tap_other: REJECTED (Unknown mana_ability kind "moonsnare_tap_other")
    M-NEW-4 river_of_tears: REJECTED (Unknown mana_ability kind "river_of_tears")
    M-NEW-4 spire_of_industry: REJECTED (Unknown mana_ability kind "spire_of_industry")
    |}]
;;

let%expect_test "L-NEW-1: Switching Manual -> Rules_enforced hydrates previously \
                 imported human deck"
  =
  run_async (fun () ->
    let open Async in
    let data_dir = make_temp_dir "quadrille_l_new_1" in
    let scryfall =
      Scryfall.create
        ~cache_dir:(Filename.concat data_dir "scryfall_cache")
        ~custom_resolver:(mdfc_deck_resolver ())
        ()
    in
    let mgr =
      Room.Manager.create
        ~data_dir
        ~scryfall
        ~presets:[]
        ~bot_think_delay:Time_ns.Span.zero
        ()
    in
    let c = connect_ws mgr in
    c.send
      (Protocol.Client_msg.Hello
         { room = "l-new-1-room"
         ; name = "Alice"
         ; token = None
         ; max_seats = Some 2
         ; as_spectator = None
         });
    let%bind () =
      read_until c ~f:(function
        | Protocol.Server_msg.Welcome _ -> Some ()
        | _ -> None)
    in
    (* Import a legal 100-card Commander deck while still in Manual mode *)
    let legal_deck = "Commander:\n1 Liesa, Shroud of Dusk\n\nDeck:\n99 Plains\n" in
    c.send
      (Protocol.Client_msg.Import_deck
         { seq = 1; decklist_text = legal_deck; shuffle_and_draw_opening = false });
    let%bind () =
      read_until c ~f:(function
        | Protocol.Server_msg.Import_result { seq = 1; _ } -> Some ()
        | _ -> None)
    in
    (* Switch Manual -> Rules_enforced *)
    c.send
      (Protocol.Client_msg.Set_rules_mode
         { seq = 2; mode = Protocol.Rules_mode.Rules_enforced });
    let%bind rs =
      read_until c ~f:(function
        | Protocol.Server_msg.Rules_state rs
          when Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced ->
          Some rs
        | _ -> None)
    in
    let seat0 = List.hd_exn rs.seats_readiness in
    printf
      "Hydrated seat0: deck_valid=%b commander=%s deck_error=%s has_coverage=%b\n"
      seat0.deck_valid
      (Option.value seat0.commander_name ~default:"<none>")
      (Option.value seat0.deck_error ~default:"<none>")
      (Option.is_some seat0.coverage);
    (* L-NEW-2: Rules_enforced -> Manual -> Import new deck -> Rules_enforced must
       re-hydrate new deck *)
    c.send
      (Protocol.Client_msg.Set_rules_mode { seq = 3; mode = Protocol.Rules_mode.Manual });
    let%bind () =
      read_until c ~f:(function
        | Protocol.Server_msg.Rules_state rs
          when Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Manual -> Some ()
        | _ -> None)
    in
    let deck_b = "Commander:\n1 Custom MDFC // Custom Back\n\nDeck:\n5 Plains\n" in
    c.send
      (Protocol.Client_msg.Import_deck
         { seq = 4; decklist_text = deck_b; shuffle_and_draw_opening = false });
    let%bind () =
      read_until c ~f:(function
        | Protocol.Server_msg.Import_result { seq = 4; _ } -> Some ()
        | _ -> None)
    in
    c.send
      (Protocol.Client_msg.Set_rules_mode
         { seq = 5; mode = Protocol.Rules_mode.Rules_enforced });
    let%bind rs2 =
      read_until c ~f:(function
        | Protocol.Server_msg.Rules_state rs
          when Protocol.Rules_mode.equal rs.mode Protocol.Rules_mode.Rules_enforced ->
          Some rs
        | _ -> None)
    in
    let seat0_after = List.hd_exn rs2.seats_readiness in
    printf
      "Round-trip seat0: deck_valid=%b commander=%s has_error=%b\n"
      seat0_after.deck_valid
      (Option.value seat0_after.commander_name ~default:"<none>")
      (Option.is_some seat0_after.deck_error);
    c.close ();
    return ());
  [%expect
    {|
    Hydrated seat0: deck_valid=true commander=Liesa, Shroud of Dusk deck_error=<none> has_coverage=true
    Round-trip seat0: deck_valid=false commander=<none> has_error=true
    |}]
;;

let%test_unit "Rules-deck import reports unsupported Oracle clauses separately from \
               validated vanilla creatures"
  =
  let commander =
    mk_card
      ~type_line:"Legendary Creature — Tiefling Warlock"
      ~mana_cost:"{2}{B}{R}"
      ~power:"1"
      ~toughness:"4"
      "Prosper, Tome-Bound"
  in
  let swamp = mk_card ~type_line:"Basic Land — Swamp" ~is_land:true "Swamp" in
  let scrap =
    mk_card
      ~type_line:"Sorcery"
      ~mana_cost:"{3}{R}{R}"
      ~is_permanent:false
      ~oracle_text:
        "Each player exiles all artifact cards from their graveyard, then sacrifices all \
         artifacts they control, then puts all cards they exiled this way onto the \
         battlefield."
      "Scrap Mastery"
  in
  let obliterator =
    mk_card
      ~type_line:"Creature — Phyrexian Horror"
      ~mana_cost:"{B}{B}{B}{B}"
      ~power:"5"
      ~toughness:"5"
      ~oracle_text:
        "Trample\n\
         Whenever a source deals damage to this creature, that source's controller \
         sacrifices that many permanents of their choice."
      "Phyrexian Obliterator"
  in
  let hexmage =
    mk_card
      ~type_line:"Creature — Vampire Shaman"
      ~mana_cost:"{B}{B}"
      ~power:"2"
      ~toughness:"1"
      ~oracle_text:
        "First strike\n\
         Sacrifice this creature: Remove all counters from target permanent."
      "Vampire Hexmage"
  in
  let cards = [ scrap; obliterator; hexmage ] in
  let prepared =
    Rules_deck.of_card_refs
      ~name:"Audit"
      ~commanders:[ commander ]
      ~mainboard:(cards @ List.init 96 ~f:(fun _ -> swamp))
      ()
    |> Result.ok_or_failwith
  in
  let report = Dsl.Coverage_report.compute [ Seat_0, prepared.deck ] in
  List.iter cards ~f:(fun c ->
    assert (Option.is_none (Card_compiler.try_fast_path_rules c));
    assert (List.mem report.fallback_names c.name ~equal:String.equal);
    assert (not (Dsl.has_compiled c.name)));
  let bears =
    mk_card
      ~type_line:"Creature — Bear"
      ~mana_cost:"{1}{G}"
      ~power:"2"
      ~toughness:"2"
      "Grizzly Bears"
  in
  let def, _ = Card_compiler.try_fast_path_rules bears |> Option.value_exn in
  let extra_defs = String.Map.singleton bears.name def in
  let oracle = Rules_deck.card_ref_to_enriched_oracle bears in
  assert (Dsl.Coverage_tier.is_fallback (Dsl.lookup oracle).coverage);
  assert (Dsl.Coverage_tier.is_full (Dsl.lookup ~extra_defs oracle).coverage);
  let deck = { prepared.deck with mainboard = [ oracle ] } in
  [%test_eq: string list]
    (Quadrille_rules.Deck_support.unsupported_names deck)
    [ bears.name; commander.name ];
  [%test_eq: string list]
    (Quadrille_rules.Deck_support.unsupported_names ~extra_defs deck)
    [ commander.name ]
;;

let%test_unit "Outer duplicate keys cannot hide supplied costs or optional payments" =
  let artifact = mk_card ~type_line:"Artifact" "Compiled source" in
  let instant = mk_card ~type_line:"Instant" ~is_permanent:false "Compiled spell" in
  let cases =
    [ ( artifact
      , {|{"activated":[{"cost":{"tap_self":true},"cost":{"mana":"{B}"},"effect":{"kind":"draw"}}]}|}
      )
    ; ( artifact
      , {|{"triggers":[{"event":{"kind":"enters_battlefield","filter":"self"},"optional_payment":null,"optional_payment":{"kind":"controller_may_pay_to_resolve","amount":1},"effect":{"kind":"draw"}}]}|}
      )
    ; ( artifact
      , {|{"mana_abilities":[{"kind":"colored_amount","colors":["U"],"life_cost":0,"life_cost":2}]}|}
      )
    ; ( instant
      , {|{"spell":{"target":{"domain":"spell"},"kind":"counter_spell","unless_pay":null,"unless_pay":"{U}"}}|}
      )
    ; instant, {|{"spell":{"kind":"draw"},"cycling":"{0}","cycling":"{G}"}|}
    ; ( instant
      , {|{"spell":{"kind":"draw"},"additional_costs":[{"kind":"pay_life_or_discard","life":1,"life":3}]}|}
      )
    ]
  in
  List.iter cases ~f:(fun (card, raw) ->
    match Card_compiler.lower_cr_dsl_json ~card (Yojson.Safe.from_string raw) with
    | Error msg when String.is_substring msg ~substring:"Duplicate" -> ()
    | _ -> failwith raw)
;;

let%test_unit "Reject lost mana source costs and fractional or colored generic modifiers" =
  let card = mk_card ~type_line:"Artifact" "Compiled source" in
  let lower raw = Card_compiler.lower_cr_dsl_json ~card (Yojson.Safe.from_string raw) in
  List.iter
    [ {|{"mana_abilities":[{"kind":"any_color","life_cost":2}]}|}
    ; {|{"mana_abilities":[{"kind":"simple_colors","colors":["U"],"sacrifice_self":true}]}|}
    ; {|{"mana_abilities":[{"kind":"colorless","self_damage":"{U}"}]}|}
    ; {|{"mana_abilities":[{"kind":"colored_amount","colors":["U"],"life_cost":0.5}]}|}
    ; {|{"statics":[{"kind":"attack_tax","amount":"{U}"}]}|}
    ; {|{"statics":[{"kind":"attack_tax","amount":0.5}]}|}
    ; {|{"statics":[{"kind":"cost_modifier","filter":{"type":"Instant"},"delta":"{U}"}]}|}
    ; {|{"statics":[{"kind":"cost_modifier","filter":{"color":"W"},"delta":1.5}]}|}
    ; {|{"statics":[{"kind":"cost_modifier","filter":{"or":[{"type":"Instant"},{"type":"Sorcery"}]},"delta":false}]}|}
    ]
    ~f:(fun raw -> if Result.is_ok (lower raw) then failwith raw);
  let def, _ =
    lower
      {|{"mana_abilities":[{"kind":"colored_amount","colors":["U"],"life_cost":2,"sacrifice_self":true}],"statics":[{"kind":"attack_tax","amount":1e0},{"kind":"cost_modifier","filter":{"color":"W"},"delta":-1.0}]}|}
    |> Result.ok_or_failwith
  in
  [%test_eq: Dsl.Mana_ability_spec.t list]
    [ Colored_amount
        { colors = [ U ]; amount = 1; any_color = false; life_cost = 2; sacrifice_self = true }
    ]
    def.mana_abilities;
  [%test_eq: Dsl.Static_def.t list]
    [ Attack_tax { amount = Const 1; planeswalkers = false }
    ; Cost_modifier { filter = Has_color W; delta = Const (-1); applies_to = You }
    ]
    def.statics
;;

let%test_unit "Generic mana overflow is rejected across explicit cost routes" =
  let artifact = mk_card ~type_line:"Artifact" "Compiled source" in
  let instant = mk_card ~type_line:"Instant" ~is_permanent:false "Compiled spell" in
  let check cost ~accepted =
    let cases =
      [ ( artifact
        , sprintf
            {|{"activated":[{"cost":{"tap_self":true,"mana":"%s"},"effect":{"kind":"draw"}}]}|}
            cost )
      ; instant, sprintf {|{"spell":{"kind":"draw"},"cycling":"%s"}|} cost
      ; instant, sprintf {|{"spell":{"kind":"draw"},"alt_costs":[{"kind":"flashback","cost":"%s"}]}|} cost
      ; ( instant
        , sprintf
            {|{"spell":{"kind":"draw"},"channel":{"cost":"%s","effect":{"kind":"draw"}}}|}
            cost )
      ; ( instant
        , sprintf
            {|{"spell":{"kind":"draw"},"alt_costs":[{"kind":"overload","cost":"%s","effect":{"kind":"draw"}}]}|}
            cost )
      ]
    in
    List.iter cases ~f:(fun (card, json) ->
      let result = Card_compiler.lower_cr_dsl_json ~card (Yojson.Safe.from_string json) in
      if Bool.(Result.is_ok result <> accepted) then failwith json)
  in
  check "{1}{1}" ~accepted:true;
  check (sprintf "{%d}{1}" Int.max_value) ~accepted:false;
  check (sprintf "{%d}{%d}{2}" Int.max_value Int.max_value) ~accepted:false
;;

let%test_unit "Compiled overlays require schema 9 on disk and in session JSON" =
  let module Def = Dsl.Card_def in
  let def = Def.default ~name:"Test overlay" ~coverage:Full in
  let body =
    match Def.sexp_of_t def with
    | List [ List [ Atom "schema_version"; Atom "9" ]; List [ Atom "definition"; body ] ] -> body
    | _ -> failwith "Expected a v9 envelope"
  in
  let rejects f =
    match Result.try_with f with
    | Ok _ -> failwith "Accepted incompatible overlay"
    | Error exn ->
      let msg = String.lowercase (Exn.to_string exn) in
      assert (String.is_substring msg ~substring:"schema_version");
      assert (String.is_substring msg ~substring:"recompile")
  in
  let encoded = `String (Sexp.to_string_mach body) in
  assert (Def.equal def (Def.t_of_yojson (Def.yojson_of_t def)));
  let card = mk_card ~type_line:"Artifact" def.name in
  assert (Result.is_error (Card_compiler.lower_cr_dsl_json ~card (Def.yojson_of_t def)));
  rejects (fun () -> Def.t_of_yojson encoded);
  List.iter [ 2; 3; 4; 5; 6; 7; 8; 10 ] ~f:(fun version ->
    rejects (fun () ->
      Def.t_of_yojson (`Assoc [ "schema_version", `Int version; "definition", encoded ])));
  rejects (fun () ->
    Def.t_of_yojson (`Assoc [ "schema_version", `Int 2; "definition", `String "invalid" ]));
  let data_dir = make_temp_dir "quadrille_overlay_version" in
  let scryfall =
    Scryfall.create ~cache_dir:data_dir ~custom_resolver:(homebrew_deck_resolver ()) ()
  in
  let path = Filename.concat data_dir "cr_dsl_overlay.sexp" in
  List.iter
    [ body
    ; Sexp.of_string "((schema_version 1)(definition invalid))"
    ; Sexp.List [ List [ Atom "schema_version"; Atom "2" ]; List [ Atom "definition"; body ] ]
    ; Sexp.List [ List [ Atom "schema_version"; Atom "3" ]; List [ Atom "definition"; body ] ]
    ; Sexp.List [ List [ Atom "schema_version"; Atom "4" ]; List [ Atom "definition"; body ] ]
    ; Sexp.List [ List [ Atom "schema_version"; Atom "5" ]; List [ Atom "definition"; body ] ]
    ; Sexp.List [ List [ Atom "schema_version"; Atom "6" ]; List [ Atom "definition"; body ] ]
    ; Sexp.List [ List [ Atom "schema_version"; Atom "7" ]; List [ Atom "definition"; body ] ]
    ; Sexp.List [ List [ Atom "schema_version"; Atom "8" ]; List [ Atom "definition"; body ] ]
    ]
    ~f:(fun sexp ->
      Out_channel.write_all path ~data:(Sexp.to_string_mach sexp);
      rejects (fun () -> Room.Manager.create ~data_dir ~scryfall ~presets:[] ()))
;;

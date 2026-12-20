open! Core
open Quadrille_protocol
open Quadrille_rules
open Quadrille_table_server
open Cr_types
module D = Cr_card_dsl
module I = Cr_engine.Inspect

let card = Card_compiler_test.mk_card

let instant =
  card ~type_line:"Instant" ~is_permanent:false ~mana_cost:"{R}" "New red spell"
;;

let artifact = card ~type_line:"Artifact" "New source"
let lower card raw = Yojson.Safe.from_string raw |> Card_compiler.lower_cr_dsl_json ~card

let accept card raw =
  match lower card raw with
  | Ok (def, _) -> def
  | Error reason -> failwithf "Expected a valid card for %s, got %s" raw reason ()
;;

let reject card raw =
  if Result.is_ok (lower card raw) then failwithf "Unexpectedly accepted %s" raw ()
;;

let%test_unit "R49. Every consuming position rejects missing and incompatible operands" =
  let routes =
    [ (instant, fun e -> sprintf {|{"spell":%s}|} e)
    ; (instant, fun e -> sprintf {|{"spell":{"kind":"may","effect":%s}}|} e)
    ; ( instant
      , fun e -> sprintf {|{"spell":{"kind":"sequence","effects":[{"kind":"draw"},%s]}}|} e )
    ; ( instant
      , fun e ->
          sprintf
            {|{"spell":{"kind":"modal","modes":[{"label":"One","effect":{"kind":"draw"}},{"label":"Two","effect":%s}]}}|}
            e )
    ; (instant, fun e -> sprintf {|{"channel":{"cost":"{X}","effect":%s}}|} e)
    ; (artifact, fun e -> sprintf {|{"activated":[{"cost":{"tap_self":true},"effect":%s}]}|} e)
    ; ( artifact
      , fun e ->
          sprintf
            {|{"triggers":[{"event":{"kind":"enters_battlefield","filter":"self"},"effect":%s}]}|}
            e )
    ]
  in
  List.iter routes ~f:(fun (card, wrap) ->
    List.iter
      [ {|{"kind":"deal_damage","amount":3}|}
      ; {|{"kind":"deal_damage","target":{"domain":"no_target"},"amount":3}|}
      ; {|{"kind":"deal_damage","target":{"domain":"spell"},"amount":3}|}
      ; {|{"kind":"deal_damage","target":{"domain":"permanent","filter":{"type":"Artifact"}},"amount":3}|}
      ; {|{"kind":"draw","who":{"domain":"creature","filter":{"controlled_by":"opponent"}},"count":2}|}
      ; {|{"kind":"discard","who":{"domain":"damageable"},"count":1}|}
      ; {|{"kind":"move_object","destination":"destroy","target":{"domain":"player","player":"opponent"}}|}
      ; {|{"kind":"counter_spell","target":{"domain":"permanent"}}|}
      ; {|{"kind":"move_object","destination":"flicker","target":{"domain":"gy_permanent","filter":{"type":"Creature"}}}|}
      ; {|{"kind":"sequence","effects":[{"kind":"move_object","destination":"reanimate","target":{"domain":"gy_card"}},{"kind":"lose_life","amount":"previous_mana_value"}]}|}
      ; {|{"kind":"move_object","destination":"reanimate","target":{"domain":"gy_permanent","filter":{"type":"Creature"}},"spec":"target_gy_card","any_gy":true}|}
      ; {|{"kind":"move_object","destination":"hand","target":{"domain":"gy_permanent","filter":{"type":"Creature"}}}|}
      ; {|{"kind":"move_object","destination":"hand","target":{"domain":"own_gy_permanent","filter":{"type":"Creature"}},"spec":"target_land"}|}
      ; {|{"kind":"draw","target":{"domain":"player"},"count":2}|}
      ; {|{"kind":"sequence","effects":[{"kind":"deal_damage","target":{"domain":"creature"},"amount":3},{"kind":"draw","who":{"domain":"player","player":"opponent"},"count":2}]}|}
      ]
      ~f:(fun raw -> reject card (wrap raw));
    List.iter
      [ {|{"kind":"deal_damage","target":{"domain":"player","player":"opponent"},"amount":3}|}
      ; {|{"kind":"deal_damage","target":{"domain":"creature","filter":{"controlled_by":"opponent"}},"amount":3}|}
      ; {|{"kind":"draw","who":{"domain":"player"},"count":2}|}
      ; {|{"kind":"sequence","effects":[{"kind":"move_object","destination":"reanimate","target":{"domain":"gy_permanent","filter":{"type":"Creature"}}},{"kind":"lose_life","amount":"previous_mana_value"}]}|}
      ; {|{"kind":"move_object","destination":"hand","target":{"domain":"own_gy_permanent","filter":{"type":"Creature"}}}|}
      ]
      ~f:(fun raw -> ignore (accept card (wrap raw) : D.Card_def.t)));
  reject
    instant
    {|{"spell":{"kind":"draw"},"alt_costs":[{"kind":"overload","cost":"{X}","effect":{"kind":"may","effect":{"kind":"deal_damage","target":{"domain":"damageable"}}}}]}|};
  (* Two independent modal targets are legal. A third targeting slot is not representable
     and must not silently reuse an earlier target. *)
  ignore
    (accept
       instant
       {|{"spell":{"kind":"modal","max_choices":2,"modes":[{"label":"Draw","effect":{"kind":"draw","who":{"domain":"player"}}},{"label":"Destroy","effect":{"kind":"move_object","destination":"destroy","target":{"domain":"permanent","filter":{"type":"Artifact"}}}}]}}|}
     : D.Card_def.t);
  reject
    instant
    {|{"spell":{"kind":"modal","max_choices":3,"modes":[{"label":"Damage","effect":{"kind":"deal_damage","target":{"domain":"creature"},"amount":3}},{"label":"Draw","effect":{"kind":"draw","who":{"domain":"player"}}},{"label":"Destroy","effect":{"kind":"move_object","destination":"destroy","target":{"domain":"permanent","filter":{"type":"Artifact"}}}}]}}|}
;;

let%test_unit "R49. An enchant filter is mandatory for an Aura and illegal on other cards"
  =
  let aura =
    card ~type_line:"Enchantment — Aura" ~oracle_text:"Enchant creature" "New Aura"
  in
  let spell = {|{"spell":{"kind":"permanent_aura","enchant":{"domain":"creature"}}}|} in
  reject aura {|{"coverage":"full"}|};
  reject aura {|{"spell":{"kind":"permanent_aura"}}|};
  reject aura {|{"spell":{"kind":"permanent_aura","enchant":{"domain":"player","player":"opponent"}}}|};
  reject artifact spell;
  reject (card ~type_line:"Enchantment" "Ordinary enchantment") spell;
  [%test_eq: D.Spell.t]
    (Permanent_aura { enchant = `Creature Object_filter.Any })
    (accept aura spell).spell
;;

let%test_unit "R49. Only events supplying the recipient may consume one or ask it for payment" =
  let trigger event body = sprintf {|{"triggers":[{"event":%s,"effect":%s}]}|} event body in
  let payment event =
    sprintf
      {|{"triggers":[{"event":%s,"optional_payment":{"kind":"affected_player_may_pay_to_prevent","amount":1},"effect":{"kind":"draw"}}]}|}
      event
  in
  reject artifact (payment {|{"kind":"enters_battlefield","filter":"self"}|});
  ignore (accept artifact (payment {|{"kind":"cast_spell","caster":"opponent"}|}) : D.Card_def.t);
  List.iter
    [ {|{"kind":"sequence","effects":[{"kind":"lose_life","who":{"each":"affected_player"},"amount":1},{"kind":"gain_life","amount":"previous_count"}]}|}
    ; {|{"kind":"deal_damage","target":"affected_player","amount":1}|}
    ; {|{"kind":"lose_life","who":{"each":"affected_player"},"amount":1}|}
    ; {|{"kind":"draw","who":{"each":"affected_player"},"count":1}|}
    ]
    ~f:(fun kind ->
      reject artifact (trigger {|{"kind":"enters_battlefield","filter":"self"}|} kind);
      ignore
        (accept artifact (trigger {|{"kind":"draw_card","player":"opponent"}|} kind)
         : D.Card_def.t));
  reject
    artifact
    (trigger
       {|{"kind":"draw_card","player":"opponent"}|}
       {|{"kind":"deal_damage","target":"event_subject","amount":1}|});
  ignore
    (accept
       artifact
       (trigger
          {|{"kind":"deals_damage","exact_amount":1,"source":{"and":[{"not":"self"},{"controlled_by":"you"}]},"target":"any"}|}
          {|{"kind":"deal_damage","target":"event_subject","amount":1}|})
     : D.Card_def.t);
  reject
    instant
    {|{"spell":{"kind":"may","effect":{"kind":"sequence","effects":[{"kind":"lose_life","who":{"each":"affected_player"},"amount":1},{"kind":"gain_life","amount":"previous_count"}]}}}|}
;;

let%test_unit "R49. X comes from this body's cost only and payment structures are strict" =
  List.iter
    [ {|{"spell":{"kind":"draw","count":"x"}}|}
    ; {|{"spell":{"kind":"may","effect":{"kind":"gain_life","amount":"x"}}}|}
    ; {|{"spell":{"kind":"draw","count":"x"},"channel":{"cost":"{X}","effect":{"kind":"draw"}}}|}
    ; {|{"spell":{"kind":"draw"},"channel":{"cost":"{1}","effect":{"kind":"draw","count":"x"}}}|}
    ; {|{"spell":{"kind":"draw"},"alt_costs":[{"kind":"overload","cost":"{1}","effect":{"kind":"draw","count":"x"}}]}|}
    ; {|{"spell":{"kind":"draw"},"additional_costs":[{"kind":"pay_x_life"},{"kind":"pay_x_life"}]}|}
    ; {|{"spell":{"kind":"draw"},"alt_costs":[{"kind":"bolas_citadel_life"}]}|}
    ; {|{"spell":{"kind":"draw"},"alt_costs":[{"kind":"flashback","cost":"{1}","effect":{"kind":"draw"}}]}|}
    ; {|{"spell":{"kind":"draw"},"mana_cost_override":"{0}"}|}
    ]
    ~f:(reject instant);
  let def =
    accept
      instant
      {|{"spell":{"kind":"draw"},"alt_costs":[{"kind":"overload","cost":"{X}","effect":{"kind":"draw","count":"x"}}],"additional_costs":[{"kind":"pay_x_life"}],"cycling":"{X}","channel":{"cost":"{X}","effect":{"kind":"deal_damage","amount":"x","target":{"domain":"damageable"}}}}|}
  in
  let mana = Cr_mana_cost.make ~x_count:1 [] in
  [%test_eq: Cr_mana_cost.t option] (Some mana) def.cycling;
  [%test_eq: (Cr_mana_cost.t * D.Effect.t) option]
    (Some (mana, Core (Deal_damage (Target (`Damageable (Player_rel.Any, Object_filter.Any)), X))))
    def.channel;
  [%test_eq: D.Additional_cost.t list] [ Pay_x_life ] def.additional_costs;
  let summary = Card_compiler.summarize_card_def def in
  List.iter [ "Overload {X}"; "Pay X life"; "Channel {X}"; "Cycling {X}" ] ~f:(fun substring ->
    assert (String.is_substring summary ~substring));
  match def.alt_costs with
  | [ Overload { cost; body } ] ->
    [%test_eq: Cr_mana_cost.t] mana cost;
    [%test_eq: D.Effect.t] (Core (Draw (Controller, X))) (D.Untargeted_effect.body body)
  | _ -> failwith "Missing overload"
;;

let variable_card mana_cost =
  card
    ~type_line:"Creature — Bear"
    ~mana_cost
    ~power:"2"
    ~toughness:"2"
    ("Unregistered pip " ^ mana_cost)
;;

let exercise_payment raw def mana ~should_cast ~life =
  let oracle = Rules_deck.card_ref_to_enriched_oracle raw in
  assert (not (D.has_builtin oracle.name));
  let def = D.Card_def.t_of_sexp (D.Card_def.sexp_of_t def) in
  let extra_defs = String.Map.singleton oracle.name def in
  let t =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 92)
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
  let obj = I.put_in_hand t ~owner:Seat_0 oracle in
  Option.iter mana ~f:(fun color -> I.add_mana t Seat_0 color 1);
  let index =
    match Cr_engine.advance t with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      List.find_mapi choices ~f:(fun i -> function
        | Cast_spell { card_id; _ } when Ids.Card_instance_id.equal card_id obj.id ->
          Some i
        | _ -> None)
    | _ -> failwith "Expected a priority decision"
  in
  [%test_eq: bool] should_cast (Option.is_some index);
  Option.iter index ~f:(fun index ->
    Cr_engine.apply_action t Seat_0 (Choose_legal_index { index; mana_constraint = None })
    |> Result.ok_or_failwith;
    I.resolve_all_stack t);
  [%test_eq: int] life (I.life t Seat_0);
  [%test_eq: int] (if should_cast then 0 else 1) (Mana_pool.total (I.mana_pool t Seat_0));
  [%test_eq: Zone.t] (if should_cast then Battlefield else Hand) obj.zone
;;

let%test_unit "R49. Printed colorless, hybrid and Phyrexian pips survive both compiler \
               routes"
  =
  let rules = {|{"coverage":"full"}|} in
  List.iter
    [ "{C}", Some (Mana_symbol.Color R), false, 40
    ; "{C}", Some Colorless, true, 40
    ; "{C/G}", Some Colorless, true, 40
    ; "{C/G}", Some (Color G), true, 40
    ; "{C/G}", Some (Color U), false, 40
    ; "{W/B}", Some (Color B), true, 40
    ; "{W/B}", Some (Color W), true, 40
    ; "{W/B}", Some (Color R), false, 40
    ; "{U/P}", None, true, 38
    ; "{U/P}", Some (Color U), true, 40
    ]
    ~f:(fun (cost, mana, should_cast, life) ->
      let raw = variable_card cost in
      let fast = Card_compiler.try_fast_path_rules raw |> Option.value_exn |> fst in
      let lowered = accept raw rules in
      List.iter [ fast; lowered ] ~f:(fun def ->
        assert (Option.is_some def.mana_cost_override);
        exercise_payment raw def mana ~should_cast ~life));
  List.iter [ "{S}"; "{2/W}"; "{U/B/P}" ] ~f:(fun cost ->
    let raw = variable_card cost in
    assert (Option.is_none (Card_compiler.try_fast_path_rules raw));
    reject raw rules);
  let raw =
    card ~mana_cost:"{X}{R}" ~is_permanent:false ~type_line:"Sorcery" "Variable spell"
  in
  let def =
    accept raw {|{"spell":{"kind":"deal_damage","amount":"x","target":{"domain":"damageable"}}}|}
  in
  [%test_eq: Cr_mana_cost.t option]
    (Some (Cr_mana_cost.make ~x_count:1 [ R ]))
    def.mana_cost_override
;;

let%test_unit "R49. Only explicit up-to-one abilities can omit an otherwise required \
               target"
  =
  let ability body =
    sprintf {|{"activated":[{"cost":{"tap_self":true},"effect":%s}]}|} body
  in
  let optional body = sprintf {|{"kind":"up_to_one_target","chosen":%s}|} body in
  let damage =
    {|{"kind":"deal_damage","target":{"domain":"creature"},"amount":3}|}
  in
  ignore (accept artifact (ability (optional damage)) : D.Card_def.t);
  reject artifact (ability (optional {|{"kind":"draw"}|}));
  reject
    artifact
    (ability (optional {|{"kind":"deal_damage","target":{"domain":"spell"}}|}));
  reject artifact (ability (optional (optional damage)));
  reject instant (sprintf {|{"spell":%s}|} (optional damage));
  reject
    instant
    {|{"spell":{"kind":"deal_damage","target":{"domain":"damageable"},"amount":"X"}}|};
  reject
    artifact
    {|{"activated":[{"timing":"unknown","cost":{"tap_self":true},"effect":"draw"}]}|};
  reject
    artifact
    {|{"activated":[{"from_zone":"unknown","cost":{"tap_self":true},"effect":"draw"}]}|}
;;

let%test_unit "Stage 2. Split, modal back spell and disguise use the printed face metadata" =
  let front = card ~type_line:"Sorcery" ~is_permanent:false ~mana_cost:"{R}" "First" in
  let two_faces layout (back : Quadrille_table.Card_ref.t) =
    { front with
      name = front.name ^ " // " ^ back.name
    ; layout
    ; faces = front.faces @ back.faces
    }
  in
  let split =
    two_faces "split" (card ~type_line:"Instant" ~is_permanent:false ~mana_cost:"{X}{B}" "Second")
  in
  let def =
    accept
      split
      {|{"spell":{"kind":"draw"},"other_face":{"spell":{"kind":"deal_damage","amount":"x","target":{"domain":"player","player":"opponent"}}}}|}
  in
  let face, alt =
    List.last_exn (D.Card_def.cast_faces def (Rules_deck.card_ref_to_enriched_oracle split))
  in
  assert (Option.is_none alt && D.Coverage_tier.is_full def.coverage);
  [%test_eq: string] "Second" face.oracle.name;
  [%test_eq: Cr_mana_cost.t] (Cr_mana_cost.make ~x_count:1 [ B ]) face.printed;
  [%test_eq: D.Spell.t]
    (Resolve (Core (Deal_damage (Target (`Player Player_rel.Opponent), X))))
    face.spell;
  reject
    split
    {|{"spell":{"kind":"draw"},"other_face":{"spell":{"kind":"deal_damage","target":{"domain":"spell"}}}}|};
  reject
    split
    {|{"spell":{"kind":"draw"},"other_face":{"mana_cost":"{0}","spell":{"kind":"draw"}}}|};
  let modal =
    two_faces "modal_dfc" (card ~type_line:"Legendary Artifact" ~mana_cost:"{C}" "Other")
  in
  let def =
    accept
      modal
      {|{"spell":{"kind":"draw"},"other_face":{"activated":[{"cost":{"tap_self":true},"effect":{"kind":"draw","who":{"domain":"player"}}}]}}|}
  in
  let other = D.Face_def.back_spell def.faces |> Option.value_exn in
  assert other.is_legendary;
  [%test_eq: Cr_mana_cost.t] (Cr_mana_cost.make ~colorless:1 []) other.mana_cost;
  [%test_eq: D.Effect.t]
    (Core (Draw (Target (`Player Player_rel.Any), Const 1)))
    (List.hd_exn other.activated).body;
  reject
    modal
    {|{"spell":{"kind":"draw"},"other_face":{"activated":[{"cost":{"tap_self":true},"effect":{"kind":"draw","count":"x"}}]}}|};
  let bird power =
    two_faces
      "modal_dfc"
      (card
         ~type_line:"Creature — Bird"
         ~oracle_text:"Flash, flying"
         ~mana_cost:"{W}"
         ~power
         ~toughness:"3"
         "Other bird")
  in
  let raw = {|{"spell":{"kind":"draw"},"other_face":{}}|} in
  reject (bird "*") raw;
  let side = D.Face_def.back_spell (accept (bird "4") raw).faces |> Option.value_exn in
  [%test_eq: Subtype.t list] [ Creature_type "Bird" ] side.subtypes;
  [%test_eq: int option] (Some 4) side.power;
  [%test_eq: int option] (Some 3) side.toughness;
  List.iter [ Cr_keyword.Flying; Flash ] ~f:(fun kw ->
    assert (List.mem side.extra_keywords kw ~equal:Cr_keyword.equal));
  let aura =
    two_faces "modal_dfc" (card ~type_line:"Enchantment — Aura" ~mana_cost:"{W}" "Second aura")
  in
  reject aura raw;
  ignore
    (accept
       aura
       {|{"spell":{"kind":"draw"},"other_face":{"spell":{"kind":"permanent_aura","enchant":{"domain":"creature"}}}}|}
     : D.Card_def.t);
  let forest =
    two_faces
      "modal_dfc"
      (card
         ~type_line:"Legendary Land — Forest"
         ~is_land:true
         ~oracle_text:"{T}: Add {G}."
         "Back wood")
  in
  let side =
    D.Face_def.back_land (accept forest {|{"spell":{"kind":"draw"}}|}).faces |> Option.value_exn
  in
  [%test_eq: Basic_land_type.t list] [ Forest ] side.land_types;
  let projected = D.Face_def.land_oracle (Rules_deck.card_ref_to_enriched_oracle forest) side in
  assert projected.is_legendary;
  [%test_eq: string] "{T}: Add {G}." projected.oracle_text;
  let creature = variable_card "{3}" in
  let def =
    accept creature {|{"disguise":{"turn_up_cost":"{G}","when_turned_up":{"kind":"draw"}}}|}
  in
  let _, alt =
    List.last_exn (D.Card_def.cast_faces def (Rules_deck.card_ref_to_enriched_oracle creature))
  in
  [%test_eq: D.Alt_cost.t option] (Some (Disguise (Cr_mana_cost.make ~generic:3 []))) alt;
  reject
    creature
    {|{"disguise":{"turn_up_cost":"{G}","when_turned_up":{"kind":"draw","who":{"domain":"creature"}}}}|};
  reject instant {|{"disguise":{"turn_up_cost":"{1}"}}|}
;;

let%test_unit "Adventures lower from printed land, artifact and creature fronts" =
  let side =
    card ~type_line:"Sorcery — Adventure" ~is_permanent:false ~mana_cost:"{G}" "Journey"
  in
  List.iter [ "Land"; "Artifact"; "Creature" ] ~f:(fun type_line ->
    let is_land = String.equal type_line "Land" in
    let front =
      card ~type_line ~is_land ~mana_cost:(if is_land then "" else "{1}") "Destination"
    in
    let card =
      { front with
        name = front.name ^ " // " ^ side.name
      ; layout = "adventure"
      ; faces = front.faces @ side.faces
      }
    in
    let def = accept card {|{"other_face":{"spell":{"kind":"investigate"}}}|} in
    (match def.faces with
     | Adventure { name; spell; mana_cost; _ } ->
       [%test_eq: string] side.name name;
       [%test_eq: Cr_mana_cost.t] (Cr_mana_cost.make [ G ]) mana_cost;
       [%test_eq: D.Spell.t]
         (Resolve
            (Core
               (Create_token { who = Controller; tokens = `Investigate; count = Const 1 })))
         spell
     | _ -> failwith "Adventure was not preserved");
    reject card {|{"other_face":{"spell":{"kind":"nop"}}}|})
;;

let%test_unit "Token creation, replacement, costs and mana retain their typed operands" =
  let def =
    accept
      artifact
      {|{
        "statics":[{"kind":"replace_tokens","subtypes":["Food"],"instead":["clue","blood"]},
                   {"kind":"activation_cost_modifier","filter":{"type":"Artifact"},"reduction":1,"minimum":1},
                   {"kind":"must_be_blocked"}],
        "mana_abilities":[{"kind":"restricted","symbol":"C","filter":{"type":"Artifact"}},
                          {"kind":"counted","symbol":"U","amount":{"count_objects":{"subtype":"Clue"}}}],
        "activated":[{"cost":{"tap_self":true,"sacrifice_matching":{"filter":"token","count":3,"different_names":true}},
                      "effect":{"kind":"grant_next_cast_keyword","keyword":"improvise"}}]
      }|}
  in
  [%test_eq: D.Static_def.t list]
    [ Replace_tokens
        { subtypes = [ Food ]; instead = [ D.Token_spec.clue; D.Token_spec.blood ] }
    ; Activation_cost_modifier { filter = Has_type Artifact; reduction = Const 1; minimum = 1 }
    ; Combat_requirement `Be_blocked
    ]
    def.statics;
  [%test_eq: D.Mana_ability_spec.t list]
    [ Restricted (Colorless, Has_type Artifact)
    ; Counted (Color U, Count_objects (Has_subtype Clue))
    ]
    def.mana_abilities;
  assert (D.Coverage_tier.is_full def.coverage);
  let activation = List.hd_exn def.activated in
  [%test_eq: D.Activation_cost.sacrifice option]
    (D.Activation_cost.sacrifice ~count:(`Fixed 3) ~different_names:true Token)
    activation.cost.sacrifice_matching;
  [%test_eq: D.Effect.t] (Core (Grant_next_cast_keyword `Improvise)) activation.body;
  let spell =
    accept
      instant
      {|{"additional_costs":[{"kind":"kicker","cost":"{2}"}],
          "extra_keywords":["gravestorm"],"spell":{"kind":"create_tokens","tokens":["clue","food"]}}|}
  in
  [%test_eq: Cr_keyword.t list] [ Gravestorm ] spell.extra_keywords;
  [%test_eq: D.Additional_cost.t list]
    [ Kicker (Cr_mana_cost.make ~generic:2 []) ]
    spell.additional_costs;
  [%test_eq: D.Spell.t]
    (Resolve
       (Core
          (Create_token
             { who = Controller
             ; tokens = `Batch [ D.Token_spec.clue; D.Token_spec.food ]
             ; count = Const 1
             })))
    spell.spell;
  List.iter
    [ {|{"mana_abilities":[{"kind":"counted","symbol":"U","amount":"x"}]}|}
    ; {|{"mana_abilities":[{"kind":"counted","symbol":"U","amount":1000}]}|}
    ; {|{"statics":[{"kind":"replace_tokens","subtypes":[],"instead":["clue"]}]}|}
    ; {|{"statics":[{"kind":"activation_cost_modifier","filter":"any","reduction":2,"minimum":-1}]}|}
    ]
    ~f:(reject artifact);
  reject instant {|{"spell":{"kind":"create_tokens","tokens":[]}}|}
;;

let%test_unit "Spell events, delayed listeners and entry abilities preserve their \
               operands"
  =
  let def =
    accept
      artifact
      {|{"statics":[{"kind":"additional_spell_triggers","filter":{"type":"Instant"}},
                   {"kind":"grant_cast_keyword","filter":{"type":"Sorcery"},"keyword":"storm","applies_to":"you"},
                   {"kind":"spend_as_any_color"},{"kind":"retain_mana","mana":"R"},
                   {"kind":"enters_untapped","filter":{"type":"Land"}}],
         "triggers":[{"event":{"kind":"cast_spell","caster":"you","amount":"mana_value","include_copies":true},
            "effect":{"kind":"if","cond":{"resolution_number":2},
                      "then":{"kind":"gain_life","amount":"trigger_amount"}}}],
         "mana_abilities":[{"kind":"produce_colors","colors":["U","R"],"all":true,"activation_generic":2},
                           {"kind":"colors_among","filter":{"controlled_by":"you"}}]}|}
  in
  [%test_eq: D.Static_def.t list]
    [ Additional_spell_triggers (Has_type Instant)
    ; Grant_cast_keyword { filter = Has_type Sorcery; keyword = `Storm; applies_to = You }
    ; Mana_rule `Spend_as_any_color
    ; Mana_rule (`Retain (Color R))
    ; Entry (Untapped (Has_type Land))
    ]
    def.statics;
  [%test_eq: D.Mana_ability_spec.t list]
    [ Produce_colors { colors = [ U; R ]; all = true; activation_generic = 2 }
    ; Colors_among (Controlled_by You)
    ]
    def.mana_abilities;
  [%test_eq: D.Trigger_event.t]
    (D.Trigger_event.cast ~amount:`Mana_value ~include_copies:true Any)
    (List.hd_exn def.triggers).event;
  let delayed =
    accept
      instant
      {|{"spell":{"kind":"schedule_delayed_trigger","next_cast_this_turn":{"type":"Sorcery"},
                "whose":"you","label":"Echo","body":{"kind":"copy_spell","spell":"event_spell","count":"commander_casts"}}}|}
  in
  [%test_eq: D.Card_def.t]
    delayed
    (D.Card_def.t_of_yojson (D.Card_def.yojson_of_t delayed));
  reject artifact {|{"statics":[{"kind":"enters_prepared"}]}|};
  reject artifact {|{"mana_abilities":[{"kind":"chosen_color"}]}|};
  List.iter
    [ {|{"spell":{"kind":"copy_spell","spell":"event_spell"}}|}
    ; {|{"spell":{"kind":"copy_spell","spell":{"domain":"creature"}}}|}
    ; {|{"spell":{"kind":"cast_now","from_zone":"hand","filter":"any","cost":"{0}","put_lands":true}}|}
    ; {|{"spell":{"kind":"schedule_delayed_trigger","tapped_for_mana_this_turn":"any",
                  "whose":"you","label":"Invalid","body":{"kind":"draw"}}}|}
    ; {|{"spell":{"kind":"if","cond":{"resolution_number":1},"then":{"kind":"draw"}}}|}
    ; {|{"triggers":[{"event":{"kind":"cast_spell","caster":"you","include_copies":true,"origin":"prepared"},
                      "effect":{"kind":"draw"}}]}|}
    ]
    ~f:(reject instant)
;;

let%test_unit "A generated Spawn can sacrifice itself for colorless mana without tapping" =
  let spawn symbol =
    sprintf
      {|{"spell":{"kind":"create_token","token":{"name":"Eldrazi Spawn","types":["Creature"],
         "subtypes":["Eldrazi","Spawn"],"power":0,"toughness":1,
         "abilities":[{"kind":"sacrifice_for_mana","symbol":"%s"}]}}}|}
      symbol
  in
  let def = accept instant (spawn "C") in
  let token : D.Token_spec.t =
    { name = "Eldrazi Spawn"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Eldrazi"; Creature_type "Spawn" ]
    ; colors = []
    ; power = Some 0
    ; toughness = Some 1
    ; keywords = []
    ; tapped = false
    ; abilities = [ Sacrifice_for_mana Colorless ]
    }
  in
  [%test_eq: D.Spell.t]
    (Resolve
       (Core
          (Create_token { who = Controller; tokens = `Batch [ token ]; count = Const 1 })))
    def.spell;
  reject instant (spawn "X")
;;

let%test_unit "Cast grants, colorless payments and stack copies round-trip through typed IR" =
  let def =
    accept
      artifact
      {|{"statics":[{"kind":"grant_cast_keyword","keyword":"cascade","from_zone":"hand","filter":"any","applies_to":"you"},
                    {"kind":"grant_cast_keyword","keyword":"casualty","power":1,"filter":{"type":"Instant"},"applies_to":"you"}],
         "activated":[{"cost":{"sacrifice_self":true},"effect":{"kind":"add_mana","mana":"C","amount":1}}],
         "triggers":[{"event":{"kind":"cast_spell","caster":"you"},
            "optional_payment":{"kind":"controller_may_pay_mana_to_resolve","mana":"{C}{C}"},
            "effect":{"kind":"copy_spell","spell":"controlled_stack","count":1}}]}|}
  in
  [%test_eq: D.Static_def.t list]
    [ Grant_cast_keyword { filter = Any; keyword = `Cascade (Some Hand); applies_to = You }
    ; Grant_cast_keyword { filter = Has_type Instant; keyword = `Casualty 1; applies_to = You }
    ]
    def.statics;
  let ability = List.hd_exn def.activated in
  [%test_eq: (Mana_symbol.t * int) option]
    (Some (Colorless, 1))
    (D.Activated_ability_def.sacrifice_mana ability);
  (* The payment solver cannot spend this mana if doing so would bypass
     an additional tap cost, timing restriction or activation limit. *)
  List.iter
    [ { ability with cost = { ability.cost with tap_self = true } }
    ; { ability with once_per_turn = true }
    ; { ability with from_zone = Graveyard }
    ; { ability with timing = Sorcery_speed }
    ]
    ~f:(fun conditional ->
      [%test_eq: (Mana_symbol.t * int) option]
        None
        (D.Activated_ability_def.sacrifice_mana conditional));
  let trigger = List.hd_exn def.triggers in
  [%test_eq: D.Trigger_payment.t option]
    (Some (Controller_may_pay_mana_to_resolve (Cr_mana_cost.make ~colorless:2 [])))
    trigger.optional_payment;
  [%test_eq: D.Effect.t]
    (Core (Copy_spell { spell = `Controlled_stack; count = Const 1 }))
    trigger.body;
  [%test_eq: D.Card_def.t]
    def
    (D.Card_def.t_of_yojson (D.Card_def.yojson_of_t def));
  List.iter
    [ {|{"statics":[{"kind":"grant_cast_keyword","keyword":"casualty","filter":"any","applies_to":"you"}]}|}
    ; {|{"statics":[{"kind":"grant_cast_keyword","keyword":"casualty","power":-1,"filter":"any","applies_to":"you"}]}|}
    ; {|{"statics":[{"kind":"grant_cast_keyword","keyword":"cascade","power":1,"filter":"any","applies_to":"you"}]}|}
    ; {|{"triggers":[{"event":{"kind":"cast_spell","caster":"you"},
          "optional_payment":{"kind":"controller_may_pay_mana_to_resolve","mana":"{X}"},
          "effect":{"kind":"draw"}}]}|}
    ]
    ~f:(reject artifact)
;;

let%test_unit "Circus effects lower without built-in names and require valid choice \
               bindings"
  =
  List.iter
    [ {|{"spell":{"kind":"choose_in_turn","who":{"each":"opponent"},"header":"Choose",
          "choices":[{"label":"First","effect":{"kind":"draw","who":{"each":"affected_player"}}},
                     {"label":"Second","effect":{"kind":"random_discard"}}]}}|}
    ; {|{"spell":{"kind":"choose_cards","from_zone":"wishboard","destination":"hand",
          "filter":{"and":[{"type":"Instant"},{"in_zone":"wishboard"}]},"min":0,"max":1}}|}
    ; {|{"spell":{"kind":"choose_cards","from_zone":"wishboard","destination":"hand",
          "filter":{"not":{"or":[{"in_zone":"attraction_deck"},{"in_zone":"junkyard"}]}},"min":0,"max":1}}|}
    ; {|{"spell":{"kind":"copy_onto_others","target":{"domain":"creature"},
          "filter":{"type":"Creature"},"duration":"until_end_of_turn","nonlegendary":true}}|}
    ; {|{"spell":{"kind":"sequence","effects":[{"kind":"exile_top","count":1},
          {"kind":"schedule_delayed_trigger","whose":"you","label":"Repeat",
           "visit_chosen":{"filter":{"subtype":"Attraction"},"counter":"midway"},
           "body":{"kind":"cast_now","from_zone":"copies_of_linked","filter":{"type":"Instant"},"cost":"{0}"}}]}}|}
    ; {|{"spell":{"kind":"apply_continuous","target":{"domain":"creature"},
          "mods":[{"kind":"set_base_power","value":2},{"kind":"grant_ability","ability":"must_be_blocked"}],
          "duration":{"until_end_of_turn_or_roll":1}}}|}
    ; {|{"spell":{"kind":"draw"},"additional_costs":[{"kind":"discard_card"}],
          "alt_costs":[{"kind":"foretell","cost":"{R}"}]}|}
    ; {|{"spell":{"kind":"draw"},"alt_costs":[{"kind":"suspend","time":2,"cost":"{U}"}]}|}
    ]
    ~f:(fun raw ->
      let def = accept instant raw in
      [%test_eq: D.Card_def.t] def (D.Card_def.t_of_yojson (D.Card_def.yojson_of_t def)));
  List.iter
    [ {|{"spell":{"kind":"choose_in_turn","header":"Choose","choices":[]}}|}
    ; {|{"spell":{"kind":"choose_cards","from_zone":"wishboard","destination":"battlefield"}}|}
    ; {|{"spell":{"kind":"search_library","filter":"any","to_zone":"attraction_deck"}}|}
    ; {|{"spell":{"kind":"search_library","filter":"any","to_zone":"junkyard"}}|}
    ; {|{"spell":{"kind":"search_library","filter":"any","to_zone":"wishboard"}}|}
    ; {|{"spell":{"kind":"exile_top","count":3,"until":{"type":"Land"}}}|}
    ; {|{"spell":{"kind":"cast_now","from_zone":"copies_of_linked","filter":"any","cost":"{0}"}}|}
    ; {|{"spell":{"kind":"cast_now","from_zone":"hand_sharing_type","filter":"any","cost":"{0}"}}|}
    ; {|{"spell":{"kind":"sequence","effects":[{"kind":"exile_top","count":2},
          {"kind":"cast_now","from_zone":"copies_of_previous","filter":"any","cost":"{1}"}]}}|}
    ; {|{"spell":{"kind":"add_player_counters","counter":"ticket","count":"trigger_amount"}}|}
    ; {|{"spell":{"kind":"schedule_delayed_trigger","whose":"you","label":"No link",
          "visit_chosen":{"filter":"self","counter":"midway"},"body":{"kind":"draw"}}}|}
    ; {|{"spell":{"kind":"schedule_delayed_trigger","step":"end_step","whose":"you","label":"Missing zone",
          "if_links_remain":true,"body":{"kind":"draw"}}}|}
    ; {|{"spell":{"kind":"set_status","target":{"matching":"self"},"action":"untap","threshold":3}}|}
    ; {|{"spell":{"kind":"set_status","target":{"domain":"creature"},"action":"phase_until_visit","threshold":0}}|}
    ; {|{"spell":{"kind":"apply_continuous","target":{"domain":"creature"},
          "mods":["cant_block"],"duration":{"until_end_of_turn_or_roll":-1}}}|}
    ; {|{"spell":{"kind":"draw"},"alt_costs":[{"kind":"suspend","time":0,"cost":"{U}"}]}|}
    ; {|{"spell":{"kind":"draw"},"alt_costs":[{"kind":"suspend","time":3,"cost":"{X}"}]}|}
    ]
    ~f:(reject instant);
  List.iter
    [ {|{"statics":[{"kind":"roll_base_pt","sides":0}]}|}
    ; {|{"statics":[{"kind":"exchange_base_pt","sides":0}]}|}
    ; {|{"statics":[{"kind":"reroll","cost":"{X}"}]}|}
    ; {|{"statics":[{"kind":"continuous_grant","filter":"self","cond":"always","mods":[
          {"kind":"grant_ability","ability":{"kind":"tap_for_spells","amount":0,"types":["Instant"]}}]}]}|}
    ]
    ~f:(reject artifact)
;;

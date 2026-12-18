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
      , fun e ->
          sprintf {|{"spell":{"kind":"sequence","effects":[{"kind":"draw"},%s]}}|} e )
    ; ( instant
      , fun e ->
          sprintf
            {|{"spell":{"kind":"modal","modes":[{"label":"One","effect":{"kind":"draw"}},{"label":"Two","effect":%s}]}}|}
            e )
    ; (instant, fun e -> sprintf {|{"channel":{"cost":"{X}","effect":%s}}|} e)
    ; ( artifact
      , fun e -> sprintf {|{"activated":[{"cost":{"tap_self":true},"effect":%s}]}|} e )
    ; (artifact, fun e -> sprintf {|{"triggers":[{"event":{"kind":"enters_battlefield","filter":"self"},"effect":%s}]}|} e)
    ]
  in
  List.iter routes ~f:(fun (card, wrap) ->
    List.iter
      [ {|{"kind":"deal_damage_to_target","amount":3}|}
      ; {|{"kind":"deal_damage_to_target","target":{"domain":"no_target"},"amount":3}|}
      ; {|{"kind":"deal_damage_to_target","target":{"domain":"spell"},"amount":3}|}
      ; {|{"kind":"deal_damage_to_target","target":{"domain":"permanent","filter":{"type":"Artifact"}},"amount":3}|}
      ; {|{"kind":"target_player_draws","target":{"domain":"creature","filter":{"controlled_by":"opponent"}},"amount":2}|}
      ; {|{"kind":"target_player_discards","target":{"domain":"damageable"},"amount":1}|}
      ; {|{"kind":"destroy_target","target":{"domain":"player","player":"opponent"}}|}
      ; {|{"kind":"counter_target_spell","target":{"domain":"permanent"}}|}
      ; {|{"kind":"flicker_target","target":{"domain":"gy_permanent","filter":{"type":"Creature"}}}|}
      ; {|{"kind":"reanimate_gy_card","target":{"domain":"gy_card"},"lose_mv_life":true}|}
      ; {|{"kind":"reanimate_gy_card","target":{"domain":"gy_permanent","filter":{"type":"Creature"}},"spec":"target_gy_card","any_gy":true}|}
      ; {|{"kind":"return_gy_card_to_hand","target":{"domain":"gy_permanent","filter":{"type":"Creature"}}}|}
      ; {|{"kind":"return_gy_card_to_hand","target":{"domain":"own_gy_permanent","filter":{"type":"Creature"}},"spec":"target_land"}|}
      ; {|{"kind":"draw","target":{"domain":"player"},"amount":2}|}
      ; {|{"kind":"sequence","effects":[{"kind":"deal_damage_to_target","target":{"domain":"creature"},"amount":3},{"kind":"target_player_draws","target":{"domain":"player","player":"opponent"},"amount":2}]}|}
      ]
      ~f:(fun raw -> reject card (wrap raw));
    List.iter
      [ {|{"kind":"deal_damage_to_target","target":{"domain":"player","player":"opponent"},"amount":3}|}
      ; {|{"kind":"deal_damage_to_target","target":{"domain":"creature","filter":{"controlled_by":"opponent"}},"amount":3}|}
      ; {|{"kind":"target_player_draws","target":{"domain":"player"},"amount":2}|}
      ; {|{"kind":"reanimate_gy_card","target":{"domain":"gy_permanent","filter":{"type":"Creature"}},"lose_mv_life":true}|}
      ; {|{"kind":"return_gy_card_to_hand","target":{"domain":"own_gy_permanent","filter":{"type":"Creature"}}}|}
      ]
      ~f:(fun raw -> ignore (accept card (wrap raw) : D.Card_def.t)));
  reject
    instant
    {|{"spell":{"kind":"draw"},"alt_costs":[{"kind":"overload","cost":"{X}","effect":{"kind":"may","effect":{"kind":"deal_damage_to_target","target":{"domain":"damageable"}}}}]}|};
  reject
    instant
    {|{"spell":{"kind":"modal","max_choices":2,"modes":[{"effect":{"kind":"target_player_draws","target":{"domain":"player"}}},{"effect":{"kind":"destroy_target","target":{"domain":"permanent","filter":{"type":"Artifact"}}}}]}}|}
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

let%test_unit "R49. Only events supplying the recipient may consume one or ask it for \
               payment"
  =
  let trigger event body =
    sprintf {|{"triggers":[{"event":%s,"effect":{"kind":"%s","amount":1}}]}|} event body
  in
  let payment event =
    sprintf
      {|{"triggers":[{"event":%s,"optional_payment":{"kind":"affected_player_may_pay_to_prevent","amount":1},"effect":{"kind":"draw"}}]}|}
      event
  in
  reject artifact (payment {|{"kind":"enters_battlefield","filter":"self"}|});
  ignore (accept artifact (payment {|{"kind":"cast_spell","caster":"opponent"}|}) : D.Card_def.t);
  List.iter
    [ "drain_affected_player"
    ; "deal_damage_to_affected_player"
    ; "affected_player_loses_life"
    ; "affected_player_draws"
    ]
    ~f:(fun kind ->
      reject artifact (trigger {|{"kind":"enters_battlefield","filter":"self"}|} kind);
      ignore (accept artifact (trigger {|{"kind":"draw_card","player":"opponent"}|} kind) : D.Card_def.t));
  reject artifact (trigger {|{"kind":"draw_card","player":"opponent"}|} "deal_damage_to_event_subject");
  ignore
    (accept
       artifact
       (trigger {|{"kind":"deals_damage","exact_amount":1,"source":{"and":[{"not":"self"},{"controlled_by":"you"}]},"target":"any"}|} "deal_damage_to_event_subject")
     : D.Card_def.t);
  reject instant {|{"spell":{"kind":"may","effect":{"kind":"drain_affected_player"}}}|}
;;

let%test_unit "R49. X comes from this body's cost only and payment structures are strict" =
  List.iter
    [ {|{"spell":{"kind":"draw_x"}}|}
    ; {|{"spell":{"kind":"may","effect":{"kind":"gain_life_x"}}}|}
    ; {|{"spell":{"kind":"draw_x"},"channel":{"cost":"{X}","effect":{"kind":"draw"}}}|}
    ; {|{"spell":{"kind":"draw"},"channel":{"cost":"{1}","effect":{"kind":"draw_x"}}}|}
    ; {|{"spell":{"kind":"draw"},"alt_costs":[{"kind":"overload","cost":"{1}","effect":{"kind":"draw_x"}}]}|}
    ; {|{"spell":{"kind":"draw"},"additional_costs":[{"kind":"pay_x_life"},{"kind":"pay_x_life"}]}|}
    ; {|{"spell":{"kind":"draw"},"alt_costs":[{"kind":"bolas_citadel_life"}]}|}
    ; {|{"spell":{"kind":"draw"},"alt_costs":[{"kind":"flashback","cost":"{1}","effect":{"kind":"draw"}}]}|}
    ; {|{"spell":{"kind":"draw"},"mana_cost_override":"{0}"}|}
    ]
    ~f:(reject instant);
  let def =
    accept
      instant
      {|{"spell":{"kind":"draw"},"alt_costs":[{"kind":"overload","cost":"{X}","effect":{"kind":"draw_x"}}],"additional_costs":[{"kind":"pay_x_life"}],"cycling":"{X}","channel":{"cost":"{X}","effect":{"kind":"deal_damage_x_to_target","target":{"domain":"damageable"}}}}|}
  in
  let mana = Cr_mana_cost.make ~x_count:1 [] in
  [%test_eq: Cr_mana_cost.t option] (Some mana) def.cycling;
  [%test_eq: (Cr_mana_cost.t * D.Effect.t) option]
    (Some (mana, Deal_damage_x_to_target (`Damageable (Player_rel.Any, Object_filter.Any))))
    def.channel;
  [%test_eq: D.Additional_cost.t list] [ Pay_x_life ] def.additional_costs;
  let summary = Card_compiler.summarize_card_def def in
  List.iter
    [ "Overload {X}"; "Pay X life"; "Channel {X}"; "Cycling {X}" ]
    ~f:(fun substring -> assert (String.is_substring summary ~substring));
  match def.alt_costs with
  | [ Overload { cost; body } ] ->
    [%test_eq: Cr_mana_cost.t] mana cost;
    [%test_eq: D.Effect.t] Draw_x (D.Untargeted_effect.body body)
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
  List.iter [ "{S}"; "{2/W}"; "{U/B/P}"; "{C/G}" ] ~f:(fun cost ->
    let raw = variable_card cost in
    assert (Option.is_none (Card_compiler.try_fast_path_rules raw));
    reject raw rules);
  let raw =
    card ~mana_cost:"{X}{R}" ~is_permanent:false ~type_line:"Sorcery" "Variable spell"
  in
  let def =
    accept raw {|{"spell":{"kind":"deal_damage_x_to_target","target":{"domain":"damageable"}}}|}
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
  let optional body = sprintf {|{"kind":"up_to_one_target","effect":%s}|} body in
  let damage =
    {|{"kind":"deal_damage_to_target","target":{"domain":"creature"},"amount":3}|}
  in
  ignore (accept artifact (ability (optional damage)) : D.Card_def.t);
  reject artifact (ability (optional {|{"kind":"draw"}|}));
  reject
    artifact
    (ability (optional {|{"kind":"deal_damage_to_target","target":{"domain":"spell"}}|}));
  reject artifact (ability (optional (optional damage)));
  reject instant (sprintf {|{"spell":%s}|} (optional damage));
  reject
    instant
    {|{"spell":{"kind":"deal_damage_to_target","target":{"domain":"damageable"},"amount":"X"}}|};
  reject
    artifact
    {|{"activated":[{"timing":"unknown","cost":{"tap_self":true},"effect":"draw"}]}|};
  reject
    artifact
    {|{"activated":[{"from_zone":"unknown","cost":{"tap_self":true},"effect":"draw"}]}|}
;;

let%test_unit "Stage 2. Split, modal back spell and disguise use the printed face \
               metadata"
  =
  let front = card ~type_line:"Sorcery" ~is_permanent:false ~mana_cost:"{R}" "First" in
  let two_faces layout (back : Quadrille_table.Card_ref.t) =
    { front with
      name = front.name ^ " // " ^ back.name
    ; layout
    ; faces = front.faces @ back.faces
    }
  in
  let split =
    two_faces
      "split"
      (card ~type_line:"Instant" ~is_permanent:false ~mana_cost:"{X}{B}" "Second")
  in
  let def =
    accept
      split
      {|{"spell":{"kind":"draw"},"other_face":{"spell":{"kind":"deal_damage_x_to_target","target":{"domain":"player","player":"opponent"}}}}|}
  in
  let face, alt =
    List.last_exn
      (D.Card_def.cast_faces def (Rules_deck.card_ref_to_enriched_oracle split))
  in
  assert (Option.is_none alt && D.Coverage_tier.is_full def.coverage);
  [%test_eq: string] "Second" face.oracle.name;
  [%test_eq: Cr_mana_cost.t] (Cr_mana_cost.make ~x_count:1 [ B ]) face.printed;
  [%test_eq: D.Spell.t] (Resolve (Deal_damage_x_to_target (`Player Player_rel.Opponent))) face.spell;
  reject
    split
    {|{"spell":{"kind":"draw"},"other_face":{"spell":{"kind":"deal_damage_to_target","target":{"domain":"spell"}}}}|};
  reject
    split
    {|{"spell":{"kind":"draw"},"other_face":{"mana_cost":"{0}","spell":{"kind":"draw"}}}|};
  let modal =
    two_faces "modal_dfc" (card ~type_line:"Legendary Artifact" ~mana_cost:"{C}" "Other")
  in
  let def =
    accept
      modal
      {|{"spell":{"kind":"draw"},"other_face":{"activated":[{"cost":{"tap_self":true},"effect":{"kind":"target_player_draws","target":{"domain":"player"}}}]}}|}
  in
  let other = D.Face_def.back_spell def.faces |> Option.value_exn in
  assert other.is_legendary;
  [%test_eq: Cr_mana_cost.t] (Cr_mana_cost.make ~colorless:1 []) other.mana_cost;
  [%test_eq: D.Effect.t]
    (Target_player_draws (`Player Player_rel.Any, 1))
    (List.hd_exn other.activated).body;
  reject
    modal
    {|{"spell":{"kind":"draw"},"other_face":{"activated":[{"cost":{"tap_self":true},"effect":"draw_x"}]}}|};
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
    two_faces
      "modal_dfc"
      (card ~type_line:"Enchantment — Aura" ~mana_cost:"{W}" "Second aura")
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
    D.Face_def.back_land (accept forest {|{"spell":{"kind":"draw"}}|}).faces
    |> Option.value_exn
  in
  [%test_eq: Basic_land_type.t list] [ Forest ] side.land_types;
  let projected =
    D.Face_def.land_oracle (Rules_deck.card_ref_to_enriched_oracle forest) side
  in
  assert projected.is_legendary;
  [%test_eq: string] "{T}: Add {G}." projected.oracle_text;
  let creature = variable_card "{3}" in
  let def =
    accept
      creature
      {|{"disguise":{"turn_up_cost":"{G}","when_turned_up":{"kind":"draw"}}}|}
  in
  let _, alt =
    List.last_exn
      (D.Card_def.cast_faces def (Rules_deck.card_ref_to_enriched_oracle creature))
  in
  [%test_eq: D.Alt_cost.t option] (Some (Disguise (Cr_mana_cost.make ~generic:3 []))) alt;
  reject
    creature
    {|{"disguise":{"turn_up_cost":"{G}","when_turned_up":{"kind":"target_player_draws","target":{"domain":"creature"}}}}|};
  reject instant {|{"disguise":{"turn_up_cost":"{1}"}}|}
;;

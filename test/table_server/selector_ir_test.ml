open! Core
open Typed_card_ir_test
module Event = D.Trigger_event

let trigger event body = sprintf {|{"triggers":[{"event":%s,"effect":%s}]}|} event body

let%test_unit "Every compositional event lowers into its specified AST and round-trips" =
  let events : (string * Event.t) list =
    [ ( {|{"kind":"enters_battlefield","controller":"you","filter":{"and":[{"type":"Creature"},{"not":"self"}]},"cast_only":true}|}
      , Event.enters ~controller:You ~cast_only:true (And [ Has_type Creature; Not Self ])
      )
    ; {|{"kind":"leaves_battlefield","filter":"self"}|}, Leaves_battlefield Self
    ; ( {|{"kind":"dies","filter":{"and":[{"type":"Creature"},"attached_to_source"]}}|}
      , Dies (And [ Has_type Creature; Attached_to_source ]) )
    ; ( {|{"kind":"cast_spell","caster":"you","include_copies":true,"filter":{"or":[{"type":"Instant"},{"type":"Sorcery"}]}}|}
      , Event.cast ~include_copies:true (Or [ Has_type Instant; Has_type Sorcery ]) )
    ; ( {|{"kind":"draw_card","player":"opponent","nth_this_turn":2}|}
      , Draw_card (Opponent, Some 2) )
    ; {|{"kind":"life_change","player":"you","change":"pay"}|}, Life_change (You, `Pay)
    ; ( {|{"kind":"counter_added","filter":{"controlled_by":"you"}}|}
      , Counter_added (Controlled_by You, None) )
    ; ( {|{"kind":"deals_damage","damage_kind":"noncombat","exact_amount":1,"source":{"controlled_by":"you"},"target":{"affected":"opponent"}}|}
      , Event.damage
          ~kind:Noncombat
          ~exact_amount:1
          (Controlled_by You)
          (Affected Opponent) )
    ; {|{"kind":"deals_damage","target":{"creature":"any"}}|}, Event.damage_received Any
    ; ( {|{"kind":"deals_damage","source":"any","target":{"creature":"any"}}|}
      , Event.damage Any (Creature Any) )
    ; ( {|{"kind":"attacks","attacker":"self","player":"you","minimum":3,"defending":"opponent","first_time":true}|}
      , Event.attacks
          ~attacker:Self
          ~player:You
          ~minimum:3
          ~defending:Opponent
          ~first_time:true
          () )
    ; ( {|{"kind":"step_begins","step":"postcombat_main","player":"you"}|}
      , Step_begins (Postcombat_main, You) )
    ; ( {|{"kind":"untaps","filter":{"and":[{"type":"Land"},{"not":"basic"}]}}|}
      , Tap_change (`Untap, And [ Has_type Land; Not Basic ]) )
    ; {|{"kind":"lose_control","filter":"self"}|}, Object_action (`Lose_control, Self)
    ; ( {|{"kind":"graveyard_move","direction":"leaving","player":"you","filter":{"type":"Artifact"}}|}
      , Graveyard_move (`Leaving, You, Has_type Artifact) )
    ; ( {|{"kind":"tapped_for_mana","filter":{"basic_land_type":"Forest"}}|}
      , Tap_change (`For_mana, Has_basic_land_type Forest) )
    ; {|{"kind":"sacrificed","filter":{"subtype":"Clue"}}|}, Object_action (`Sacrificed, Has_subtype Clue)
    ; ( {|{"kind":"counter_added","filter":"self","counter":"plus_one"}|}
      , Counter_added (Self, Some Plus_one) )
    ; ( {|{"kind":"cast_spell","caster":"you","origin":"outside_hand","expend":4}|}
      , Event.cast ~origin:`Outside_hand ~expend:4 Any )
    ; ( {|{"kind":"cast_spell","caster":"you","origin":"exile"}|}
      , Event.cast ~origin:(`From Exile) Any )
    ; ( {|{"kind":"deals_damage","source":"self","target":"one_or_more_creatures"}|}
      , Deals_damage
          { pattern = To_one_or_more_creatures_from Self; kind = Either; exact_amount = None } )
    ; {|{"kind":"final_chapter","player":"you"}|}, Final_chapter You
    ]
  in
  List.iter events ~f:(fun (event, expected) ->
    let def = accept artifact (trigger event {|{"kind":"nop"}|}) in
    [%test_eq: Event.t] expected (List.hd_exn def.triggers).event;
    [%test_eq: D.Card_def.t] def (D.Card_def.t_of_sexp (D.Card_def.sexp_of_t def));
    [%test_eq: D.Card_def.t] def (D.Card_def.t_of_yojson (D.Card_def.yojson_of_t def)))
;;

let%test_unit "Nested relations, quantities and domain predicates survive lowering" =
  let def =
    accept
      instant
      {|{"spell":{"kind":"deal_damage","amount":2,"target":{"domain":"creature","filter":{"and":[{"controlled_by":"opponent"},{"not":{"keyword":"flying"}},{"power":{"cmp":"le","value":{"count_objects":{"and":[{"type":"Artifact"},{"controlled_by":"you"}]}}}},{"mana_value":{"cmp":"lt","value":"controller_graveyard_size"}}]}}}}|}
  in
  [%test_eq: D.Spell.t]
    (Resolve
       (Core
          (Deal_damage
             ( Target
                 (`Creature
                   (And
                      [ Controlled_by Opponent
                      ; Not (Has_keyword Flying)
                      ; Power (Le, Count_objects (And [ Has_type Artifact; Controlled_by You ]))
                      ; Mana_value (Lt, Controller_graveyard_size)
                      ]))
             , Const 2 ))))
    def.spell;
  let def =
    accept
      instant
      {|{"spell":{"kind":"move_object","destination":"bounce","target":{"domain":"spell_or_permanent","spell":{"not":{"type":"Creature"}},"permanent":{"controlled_by":"opponent"}}}}|}
  in
  [%test_eq: D.Spell.t]
    (Resolve
       (Core
          (Move_object
             (Bounce (`Spell_or_permanent (Not (Has_type Creature), Controlled_by Opponent))))))
    def.spell
;;

let%test_unit "Selector parsing never silently drops an invalid restriction or legacy tag"
  =
  let damage target =
    sprintf {|{"spell":{"kind":"deal_damage","target":%s}}|} target
  in
  List.iter
    [ {|"any_target"|}
    ; {|{"domain":"no_target"}|}
    ; {|{"domain":"creature","player":"opponent"}|}
    ; {|{"domain":"spell","filter":{"type":"Creature"}}|}
    ; {|{"domain":"permanent","filter":{"type":"Creature"}}|}
    ; {|{"domain":"player","player":"affected_player"}|}
    ; {|{"domain":"player","player":"seat_1"}|}
    ; {|{"domain":"player","filter":"self"}|}
    ; {|{"domain":"creature","filter":{"bad":"any"}}|}
    ; {|{"domain":"creature","filter":{"and":[]}}|}
    ; {|{"domain":"creature","filter":{"type":"Artifact","controlled_by":"opponent"}}|}
    ; {|{"domain":"creature","filter":{"keyword":"flying","keyword":"haste"}}|}
    ; {|{"domain":"creature","filter":{"not":{"specific":17}}}|}
    ; {|{"domain":"creature","filter":{"power":{"cmp":"le","value":"x"}}}|}
    ; {|{"domain":"creature","filter":{"power":{"cmp":"ge","value":"trigger_amount"}}}|}
    ; {|{"domain":"creature","filter":{"power":{"cmp":"eq","value":{"count_objects":{"owned_by":"affected_player"}}}}}|}
    ; {|{"domain":"creature","filter":{"power":{"cmp":"gt","value":"2"}}}|}
    ; {|{"domain":"creature","filter":{"power":{"cmp":"gt","value":1,"ignored":true}}}|}
    ; {|{"domain":"creature","filter":{"mana_value":{"cmp":"lte","value":4}}}|}
    ; {|{"domain":"damageable","filter":null}|}
    ]
    ~f:(fun target -> reject instant (damage target));
  List.iter
    [ {|"on_etb_self"|}
    ; {|{"kind":"dies","filter":"self","controller":"opponent"}|}
    ; {|{"kind":"draw_card","player":"you","nth_this_turn":0}|}
    ; {|{"kind":"cast_spell","caster":"you","include_copies":true,"nth_this_turn":2}|}
    ; {|{"kind":"cast_spell","caster":"you","include_copies":true,"origin":"exile"}|}
    ; {|{"kind":"cast_spell","caster":"you","include_copies":true,"expend":4}|}
    ; {|{"kind":"cast_spell","caster":"you","expend":0}|}
    ; {|{"kind":"cast_spell","caster":"you","origin":"unknown"}|}
    ; {|{"kind":"attacks","player":"you","first_time":true}|}
    ; {|{"kind":"deals_damage","source":"self","target":{"affected":"opponent"},"exact_amount":-2}|}
    ; {|{"kind":"enters_battlefield","controller":"affected_player"}|}
    ; {|{"kind":"tapped_for_mana","filter":{"and":["self",{"keyword":"nonsense"}]}}|}
    ]
    ~f:(fun event -> reject artifact (trigger event {|{"kind":"draw"}|}))
;;

let%test_unit "Damage recipients determine the exact binding environment of a trigger" =
  let event target =
    sprintf {|{"kind":"deals_damage","source":"self","target":%s}|} target
  in
  let affected =
    {|{"kind":"draw","who":{"domain":"player","player":"affected_player"}}|}
  in
  let subject = {|{"kind":"deal_damage","target":"event_subject","amount":1}|} in
  let check target ~player ~object_ =
    List.iter
      [ affected, player; subject, object_ ]
      ~f:(fun (body, legal) ->
        let raw = trigger (event target) body in
        if legal then ignore (accept artifact raw : D.Card_def.t) else reject artifact raw)
  in
  check {|"any"|} ~player:false ~object_:true;
  check {|{"player":"opponent"}|} ~player:false ~object_:false;
  check {|{"affected":"opponent"}|} ~player:true ~object_:false;
  check {|{"creature":{"controlled_by":"you"}}|} ~player:true ~object_:true
;;

(* Read-only index of the built-in definitions. A row identifies a caller to exercise, not
   a claim about its rules text or engine support. *)
open Core
open Quadrille_rules
open Cr_types
module D = Cr_card_dsl

(* Take the tag only at a known variant boundary. Fields, arbitrary strings and nested
   values in the payload must never become constructor names. *)
let tag sexp_of value =
  match sexp_of value with
  | Sexp.Atom name | List (Atom name :: _) -> name
  | other -> failwith ("Expected variant: " ^ Sexp.to_string other)
;;

let child path index = sprintf "%s[%d]" path index

let index ~observe (def : D.Card_def.t) =
  let row ?(target = "-") path family constructor =
    observe family constructor def.name;
    printf "%s\t%s\t%s\t%s\t%s\n" family constructor def.name path target
  in
  let mana path (cost : Cr_mana_cost.t) =
    let flag present kind = if present then row path "cost" kind in
    flag (cost.generic > 0) "generic";
    flag (cost.colorless > 0) "colorless";
    flag (not (List.is_empty cost.colored)) "colored";
    flag (not (List.is_empty cost.hybrid)) "hybrid";
    flag (not (List.is_empty cost.colorless_hybrid)) "colorless_hybrid";
    flag (not (List.is_empty cost.phyrexian)) "phyrexian";
    flag (cost.x_count > 0) "x"
  in
  let player path relation = row path "player" (tag Player_rel.sexp_of_t relation) in
  let rec filter path (f : Object_filter.t) =
    row path "filter" (tag Object_filter.sexp_of_t f);
    match f with
    | And children | Or children -> List.iteri children ~f:(fun i -> filter (child path i))
    | Not f -> filter (path ^ ".not") f
    | Controlled_by who | Owned_by who -> player path who
    | Power (cmp, q) | Toughness (cmp, q) | Mana_value (cmp, q) ->
      row path "comparison" (tag Cmp.sexp_of_t cmp);
      quantity path q
    | Any
    | Self
    | Attached_to_source
    | Paired_with_source
    | Named _ | In_zone _
    | Has_type _
    | Has_subtype _
    | Has_basic_land_type _
    | Has_color _
    | Colorless
    | Monocolored
    | Legendary
    | Basic
    | Token
    | Historic
    | Planeswalker
    | Permanent
    | Tapped
    | Attacking
    | Attacked_this_turn
    | Phased_by_source
    | Has_counter _
    | Prepared
    | Damaged_by_source_this_turn
    | Suspected
    | Dealt_damage_this_turn
    | Has_keyword _
    | Specific _
    | Resolved_group _ -> ()
  and quantity path q =
    row path "quantity" (tag Quantity.sexp_of_t q);
    match q with
    | Count_objects f | Count_colors f | Count_basic_land_types f | Count_distinct_names f | Count_graveyard f | Sum_power f | Least_toughness f | Greatest_power f | Total_mana_value f | Previous_matching f
      -> filter (path ^ ".filter") f
    | Half_rounded_up n -> quantity (path ^ ".half") n
    | Scale (_, n) -> quantity (path ^ ".scale") n
    | Add (a, b) | Max (a, b) ->
      quantity (path ^ ".left") a;
      quantity (path ^ ".right") b
    | Life_lost_this_turn p | Cards_drawn_this_turn p | Target_hand_size (`Player p) ->
      player path p
    | Const _
    | X
    | Trigger_amount
    | Controller_life
    | Source_level
    | Visits_this_turn
    | Controller_hand_size
    | Controller_library_size
    | Commander_casts | Creatures_died_this_turn | Smallest_hand_size
    | Controller_graveyard_size
    | Source_counters _
    | Opponent_noncombat_damage_this_turn
    | Attacking_creature_count
    | Devotion _
    | Source_counter_total
    | Spells_cast_this_turn
    | Instants_sorceries_cast_this_turn
    | Life_gained_this_turn
    | Experience_counters
    | Rad_counters
    | Recipient_hand_size
    | Recipient_life_lost_this_turn
    | Half_recipient_life_rounded_up
    | Previous_max_count
    | Previous_count
    | Previous_power
    | Previous_mana_value -> ()
  in
  let target_tag path spec =
    let domain = tag Target_spec.sexp_of_t spec in
    let path = path ^ ".target" in
    (match spec with
     | `No_target | `Single_target_stack_item | `Stack_item -> ()
     | `Player rel -> player path rel
     | `Damageable (rel, f) ->
       player path rel;
       filter path f
     | `Spell_or_permanent (spell, permanent) ->
       filter (path ^ ".spell") spell;
       filter (path ^ ".permanent") permanent
     | `Creature f
     | `Permanent f
     | `Damageable_permanent f
     | `Spell f
     | `Own_gy_card f
     | `Own_gy_permanent f
     | `Gy_card f
     | `Gy_permanent f -> filter path f);
    domain
  in
  let event path (event : D.Trigger_event.t) =
    row path "event" (tag D.Trigger_event.sexp_of_t event);
    let path = path ^ ".event" in
    match event with
    | Enters_battlefield { controller; filter = f; _ }
    | Cast_spell { caster = controller; filter = f; _ }
    | Graveyard_move (_, controller, f) ->
      player path controller;
      filter path f
    | Leaves_battlefield f
    | Dies f
    | Counter_added (f, _)
    | Tap_change (_, f)
    | Object_action (_, f) -> filter path f
    | Player_action (_, rel) | Draw_card (rel, _) | Life_change (rel, _) | Step_begins (_, rel) | Final_chapter rel ->
      player path rel
    | Deals_damage { pattern; _ } ->
      row path "damage_pattern" (tag D.Trigger_event.sexp_of_damage_pattern pattern);
      (match pattern with
       | To_player_from_group f | To_one_or_more_creatures_from f ->
         filter (path ^ ".source") f
       | To_creature f -> filter (path ^ ".target") f
       | From_source (source, target) ->
         filter (path ^ ".source") source;
         row path "damage_target" (tag D.Trigger_event.sexp_of_damage_target target);
         (match target with
          | Any_recipient -> ()
          | Creature f -> filter (path ^ ".target") f
          | Player rel | Affected rel -> player (path ^ ".target") rel))
    | Attacks { attacker; player = who; defending; _ } ->
      player path who;
      Option.iter attacker ~f:(filter (path ^ ".attacker"));
      Option.iter defending ~f:(player (path ^ ".defending"))
  in
  let condition path (cond : D.Static_condition.t) =
    row path "Static_condition" (tag D.Static_condition.sexp_of_t cond);
    match cond with
    | Compare (a, cmp, b) ->
      row path "comparison" (tag Cmp.sexp_of_t cmp);
      quantity (path ^ ".left") a;
      quantity (path ^ ".right") b
    | Always | Your_turn | Untapped | Attached | Paired -> ()
  in
  let modifications path mods =
    List.iteri mods ~f:(fun i mod_ ->
      let path = child (path ^ ".mods") i in
      row path "Static_mod" (tag D.Static_mod.sexp_of_t mod_);
      match mod_ with
      | Set_base_stat (_, q) -> quantity (path ^ ".value") q
      | Modify_pt (p, t) | Set_base_pt (p, t) | Set_cda_pt (p, t) ->
        quantity (path ^ ".power") p;
        quantity (path ^ ".toughness") t
      | Add_keyword kw -> row path "keyword" (tag Cr_keyword.sexp_of_t kw)
      | Add_legendary
      | Remove_legendary
      | Add_type _
      | Add_subtype _
      | Set_types_and_subtypes _
      | Become_basic_land _
      | Add_basic_land_type _
      | Set_colors _
      | Add_color _
      | Remove_all_abilities
      | Restrict _
      | Cant_block
      | Switch_pt -> ()
      | Grant_ability ability ->
        row path "Granted_ability" (tag Granted_ability.sexp_of_t ability);
        Option.iter (D.granted_activation ability) ~f:(fun ab -> mana path ab.cost.mana))
  in
  let rec core path (eff : D.Core_effect.t) =
    let target = target_tag path (D.Effect.target (Core eff)) in
    Option.iter (D.Effect.secondary_target (Core eff)) ~f:(fun spec ->
      row path "secondary_target" (target_tag (path ^ ".secondary") spec));
    row ~target path "Core_effect" (tag D.Core_effect.sexp_of_t eff);
    let who (recipient : D.Recipient.player) =
      row path "recipient" (tag D.Recipient.sexp_of_player recipient);
      match recipient with
      | Each rel -> player path rel
      | Controller | Target _ | Previous_controller | Previous_decliners | You_and _ -> ()
    in
    let objects (r : D.Recipient.objects) =
      match r with
      | Matching f -> filter path f
      | Up_to (_, limit) -> quantity path limit
      | Target _ | Event_permanent | Previous_permanents | One_or_two _ -> ()
    in
    let permission d = row path "Permission_duration" (tag D.Permission_duration.sexp_of_t d) in
    match eff with
    | Create_token { tokens; who = p; count } ->
      who p;
      quantity path count;
      let tokens = match tokens with `Batch ts -> ts | `Legendary token -> [token] | `Investigate -> [ D.Token_spec.clue ] in
      List.iter tokens ~f:(fun token -> List.iter token.abilities ~f:(fun ability ->
        row path "token_ability" (tag Token_ability.sexp_of_t ability);
        match ability with
        | Triggered (`Cast f, _) -> filter path f
        | Search_land { filter = f; mana = cost; _ } ->
          filter path f;
          mana path cost
        | Triggered ((`Attacks | `Dies), _)
        | Treasure_mana | Sacrifice_for_mana _ | Food_life | Clue_draw | Blood_filter | Dies_create _ -> ()
        | Continuous_grant { cond; filter = f; mods } ->
          condition path cond;
          filter path f;
          modifications path mods))
    | May e -> core (path ^ ".may") e
    | Up_to_one_target { chosen; declined; _ } ->
      core (path ^ ".chosen") chosen;
      core (path ^ ".declined") declined
    | If { cond; then_; else_ } ->
      (match cond with
       | Check c -> condition path c
       | Graveyard_contains f | Hand_contains f | Graveyard_target_matches (_, f) -> filter path f
       | Cast_outside_hand | Cast_from _ | Kicked | Dealt_excess_damage | Active_opponent_with_cards _ | Resolution_number _ | Paid_with _ -> ());
      core (path ^ ".then") then_;
      core (path ^ ".else") else_
    | Sequence es -> List.iteri es ~f:(fun i -> core (child (path ^ ".sequence") i))
    | Choose_in_turn {choices=modes;_}
    | Modal { modes; _ } ->
      List.iteri modes ~f:(fun i (_, e) -> core (child (path ^ ".mode") i) e)
    | Reflexive_sacrifice { filter=f; body; _ } -> filter path f; core (path ^ ".reflexive") body
    | Schedule_delayed_trigger { event; whose; controller; body; _ } ->
      row path "delayed_event" (tag D.Core_effect.sexp_of_delayed_event event);
      (match event with
       | Visit_chosen (f, _) | Next_cast_this_turn f | Tapped_for_mana_this_turn f ->
         filter (path ^ ".event") f
       | Combat_damage_this_combat _ | Linked_step _ | Step _ | Attacks_until_next_turn _
         -> ());
      player path whose;
      who controller;
      core (path ^ ".delayed") body
    | Change_control { on_change; _ } ->
      Option.iter on_change ~f:(function `Resolve body | `Trigger (_, body) ->
        core (path ^ ".on_change") body)
    | Apply_continuous { target; mods; _ } ->
      objects target;
      modifications path mods
    | Set_status { target; _ } -> objects target
    | Counters (On_source _, q) -> quantity path q
    | Counters (On_permanents (target, _), count) ->
      objects target;
      quantity path count
    | Draw (p, q)
    | Mill (p, q)
    | Gain_life (p, q)
    | Lose_life (p, q)
    | Counters (On_player (p, _), q) ->
      who p;
      quantity path q
    | Discard { who = p; count; filter = f } | Sacrifice_choice { who = p; count; filter = f } ->
      who p;
      quantity path count;
      filter path f
    | Deal_damage (_, amount) | Add_mana { amount; _ } -> quantity path amount
    | Deal_damage_each { players; objects; amount } ->
      Option.iter players ~f:who;
      Option.iter objects ~f:(filter path);
      quantity path amount
    | Move_matching { from_zone; filter = f; _ } ->
      filter path f;
      (match from_zone with
       | `Previous_cards -> ()
       | `Graveyards p -> who p
       | `Battlefield -> ())
    | Move_object movement -> row path "Movement" (tag D.Movement.sexp_of_t movement)
    | Choose_cards { who = p; filter = f; _ } ->
      who p;
      filter path f
    | Search_library { who = p; filter = f; _ } ->
      who p;
      filter path f
    | Counter_spell { unless_pay; _ } -> Option.iter unless_pay ~f:(quantity path)
    | Grant_play_permission { cards; duration; _ } ->
      permission duration;
      (match cards with
       | From_graveyards f -> filter path f
       | Flashback_card (_, cost) -> mana path cost
       | Graveyard_card _ | Exiled_source -> ())
    | Exile_impulse { count; duration; _ } ->
      quantity path count;
      Option.iter duration ~f:permission
    | Extra (`After_first_combat (_, body)) -> core (path ^ ".combat") body
    | Create_copy { copy = `Onto_others (_, f, _); _ } -> filter path f
    | Create_copy { who = p; _ } | Extra (`Turn p) | Win_game p -> who p
    | Prevent (`Life_gain rel) -> player path rel
    | Look_at action ->
      row path "look" (tag D.Core_effect.sexp_of_look action);
      (match action with
       | Reveal_for_battlefield { count; filter = f; _ } -> quantity path count; filter path f
       | Hand _ | Top_card _ | Scry _ | Surveil _ | Reorder_top _ | Choose_from_top _ -> ())
    | Cast_now { filter = f; cost; _ } ->
      filter path f;
      mana path cost
    | Copy_spell { count; _ } -> quantity path count
    | Nop
    | Require_target _
    | Attach_self _
    | Extra (`Land_plays _)
    | Prevent `All_combat
    | Extra `Combat
    | Grant_next_cast_keyword _
    | Randomize _
    | Player_rule _
    | Redirect _
    | Transform _
    | Pair _ -> ()
  in
  let visit_effect path (eff : D.Effect.t) =
    match eff with
    | Core body -> core path body
    | Special special ->
      let target = target_tag path (D.Effect.target eff) in
      row ~target path "Special_effect" (tag D.Special_effect.sexp_of_t special)
  in
  let spell path = function
    | D.Spell.Resolve (Core Nop) -> ()
    | Resolve body -> visit_effect path body
    | Permanent_aura { enchant } ->
      row path "enchant" (target_tag path (enchant :> Target_spec.t))
  in
  row "card" "coverage" (tag D.Coverage_tier.sexp_of_t def.coverage);
  spell "spell" def.spell;
  Option.iter def.mana_cost_override ~f:(mana "override");
  List.iteri def.alt_costs ~f:(fun i alt ->
    let path = child "alternative" i in
    row path "alternative" (tag D.Alt_cost.sexp_of_t alt);
    mana path (D.Alt_cost.mana alt);
    match alt with
    | Overload { body; _ } -> visit_effect path (D.Untargeted_effect.body body)
    | Suspend _
    | Foretell _
    | Flashback _
    | Disguise _
    | Warp _
    | Free_if_commander
    | For_mana _
    | Without_paying_mana_cost
    | Bolas_citadel_life -> ());
  let additional prefix i cost =
    let path = child prefix i in
    row path "additional" (tag D.Additional_cost.sexp_of_t cost);
    match cost with
    | Sacrifice_for_reduction { filter = f; _ } -> filter path f
    | Kicker cost | Offspring cost -> mana path cost
    | Pay_life_or_discard _ | Discard_card | Pay_x_life | Retrace_discard_land -> ()
  in
  List.iteri def.additional_costs ~f:(additional "additional");
  Option.iter def.cycling ~f:(mana "cycling");
  Option.iter def.channel ~f:(fun (cost, body) ->
    mana "channel" cost;
    visit_effect "channel" body);
  let trigger prefix i (trigger : D.Trigger_def.t) =
    let path = child prefix i in
    event path trigger.event;
    row path "condition" (tag D.Trigger_condition.sexp_of_t trigger.condition);
    (match trigger.condition with
     | Enabled c | Check c -> condition (path ^ ".condition") c
     | _ -> ());
    Option.iter trigger.optional_payment ~f:(fun payment ->
      row path "payment" (tag D.Trigger_payment.sexp_of_t payment);
      match payment with
      | Controller_may_pay_life_to_resolve q -> quantity path q
      | Controller_may_pay_mana_to_resolve cost -> mana path cost
      | Affected_player_may_pay_life_to_prevent _
      | Affected_player_may_pay_to_prevent _ -> ());
    visit_effect path trigger.body
  in
  List.iteri def.triggers ~f:(trigger "trigger");
  let activation prefix i (ability : D.Activated_ability_def.t) =
    let path = child prefix i in
    let c = ability.cost in
    let cost present name = if present then row path "cost" name in
    mana path c.mana;
    cost c.tap_self "tap_self";
    cost c.untap_self "untap_self";
    cost (Option.is_some c.crew) "crew";
    cost (c.add_loyalty > 0) "add_loyalty";
    condition path c.requires;
    Option.iter c.tap_attached ~f:(fun f ->
      cost true "tap_attached";
      filter path f);
    Option.iter c.tap_matching ~f:(fun f ->
      cost true "tap_matching";
      filter path f);
    cost c.sacrifice_self "sacrifice_self";
    cost (c.sacrifice_artifacts > 0) "sacrifice_artifacts";
    cost (c.sacrifice_nonlands > 0) "sacrifice_nonlands";
    cost (c.sacrifice_creatures > 0) "sacrifice_creatures";
    cost (c.pay_life > 0) "pay_life";
    cost c.pay_commander_colors_life "pay_commander_colors_life";
    cost c.discard_card "discard_card";
    cost (c.exile_gy_cards > 0) "exile_gy_cards";
    if c.exile_gy_cards > 0 then filter (path ^ ".exile") c.exile_gy_filter;
    cost (Option.is_some c.remove_counters) "remove_counters";
    cost (Option.is_some c.sacrifice_token_named) "sacrifice_token_named";
    Option.iter c.sacrifice_matching ~f:(fun f ->
      cost true "sacrifice_matching";
      filter (path ^ ".sacrifice") f.filter);
    visit_effect path ability.body
  in
  List.iteri def.activated ~f:(activation "activation");
  let static prefix i (st : D.Static_def.t) =
    let path = child prefix i in
    row path "Static_def" (tag D.Static_def.sexp_of_t st);
    match st with
    | Special special -> row path "Special_static" (tag D.Special_static.sexp_of_t special)
    | Continuous_grant { cond; filter = f; mods } ->
      condition path cond;
      filter path f;
      modifications path mods
    | Cost_modifier { filter = f; delta; applies_to } ->
      player path applies_to;
      filter path f;
      quantity path delta
    | Activation_cost_modifier { filter = f; reduction; _ } ->
      filter path f;
      quantity path reduction
    | Replace_tokens { instead; _ } ->
      core path (Create_token { who = Controller; tokens = `Batch instead; count = Const 1 })
    | Grant_cast_keyword { filter = f; applies_to; _ } ->
      player path applies_to;
      filter path f
    | Play_from_top { cond; filter = f; _ } ->
      condition path cond;
      filter path f
    | Cant_be_countered f | Untap_on_others_steps f | Additional_spell_triggers f -> filter path f
    | Max_hand_size { applies_to; _ } -> player path applies_to
    | Attack_tax { amount; _ } | Channel_reduction amount -> quantity path amount
    | Saga_chapters chapters ->
      List.iteri chapters ~f:(fun i -> core (child (path ^ ".chapter") i))
    | Look_at_library_top _
    | Additional_land_drops _
    | Replace_graveyard_with_exile
    | Mana_rule _ | Opening_hand_battlefield
    | Doesnt_untap_in_untap_step
    | Skip_opp_extra_turns
    | Replace _
    | Extra_modes_with_commander
    | Sacrifice_when_unattached
    | Combat_requirement _ -> ()
    | Entry e ->
      row path "entry" (tag D.Static_def.sexp_of_entry e);
      (match e with
       | Tapped f | Untapped f -> filter path f
       | Counters (_, n) -> quantity path n
       | Roll_base_pt _ | Under_opponent_control | Prepared | Choose _ -> ())
  in
  List.iteri def.statics ~f:(static "static");
  let mana_ability path m =
    row path "mana" (tag D.Mana_ability_spec.sexp_of_t m);
    match m with
    | Counted (_, value) -> quantity path value
    | Colors_among f -> filter path f
    | Restricted (_, spending) -> filter path spending
    | Commander_color_scry _ | Command_tower | Simple_colors _ | Pain _ | Horizon _
    | Chosen_color | Produce_colors _
    | Colorless _ | Fixed_pair _ | Signet _ | Filter _ | Exotic_orchard | Any_color
    | Verge _ | Tainted _ | Treasure_sac | Colored_amount _ | Vivi_power_mana
    | Forbidden_orchard | River_of_tears | Spire_of_industry -> ()
  in
  List.iter def.mana_abilities ~f:(mana_ability "card");
  List.iter def.extra_keywords ~f:(fun k -> row "card" "keyword" (tag Cr_keyword.sexp_of_t k));
  let entry path etb =
    row path "entry" (tag D.Land_etb_condition.sexp_of_t etb);
    match etb with
    | Untapped_if_control (predicate, _) -> filter path predicate
    | Untapped_first_turns _ | Always_untapped | Always_tapped | Shock_pay_2_life | Bolt_pay_3_life
    | Untapped_if_two_or_more_opponents | Untapped_if_two_or_more_other_lands
    | Untapped_if_two_or_fewer_other_lands | Untapped_if_controls_basic_type _
    | Untapped_if_reveal _ | Untapped_if_two_or_more_basic_lands -> ()
  in
  if not (D.Land_etb_condition.equal def.land_etb Always_untapped) then entry "card" def.land_etb;
  match def.faces with
  | Single -> ()
  | faces ->
    row "back" "face" (tag D.Face_def.sexp_of_t faces);
    (match faces with
     | Single -> ()
     | Transforming back ->
       List.iteri back.activated ~f:(activation "back.activation");
       List.iteri back.triggers ~f:(trigger "back.trigger");
       List.iteri back.statics ~f:(static "back.static");
       List.iter back.mana_abilities ~f:(mana_ability "back");
       List.iter back.extra_keywords ~f:(fun k ->
         row "back" "keyword" (tag Cr_keyword.sexp_of_t k))
     | Modal_land side -> entry "back" side.etb
     | Disguisable { turn_up_cost; when_turned_up } ->
       mana "disguise" D.Face_def.disguise_cost;
       mana "turn_up" turn_up_cost;
       Option.iter when_turned_up ~f:(fun (_, body) -> visit_effect "turned_up" body)
     | Split { other = side; _ } | Modal_spell side | Adventure side | Prepare side ->
       mana "back" side.mana_cost;
       spell "back" side.spell;
       List.iteri side.additional_costs ~f:(additional "back.additional");
       List.iter side.extra_keywords ~f:(fun k ->
         row "back" "keyword" (tag Cr_keyword.sexp_of_t k));
       List.iteri side.activated ~f:(activation "back.activation"))
;;

let () =
  let totals = ref String.Map.empty in
  let observe family constructor card =
    totals
    := Map.update !totals family ~f:(fun old ->
         let n, tags, cards = Option.value old ~default:(0, String.Set.empty, String.Set.empty) in
         n + 1, Set.add tags constructor, Set.add cards card)
  in
  let registered = D.registered_card_names () in
  printf "family\tconstructor\tname\tpath\ttarget\n";
  List.iter registered ~f:(fun name ->
    index ~observe (D.lookup_by_name name |> Option.value_exn ~message:name));
  (* Keep stdout machine-readable. These counts are usages in the registry. The parser boundary
     checks also count unused constructors. *)
  eprintf "%d registered cards\n" (List.length registered);
  List.iter
    [ "Core_effect"; "Special_effect"; "Static_def"; "Special_static"; "Static_mod" ]
    ~f:(fun family ->
      let n, tags, cards =
        Map.find !totals family |> Option.value ~default:(0, String.Set.empty, String.Set.empty)
      in
      eprintf
        "%s  %d distinct constructors, %d occurrences on %d cards\n"
        family
        (Set.length tags)
        n
        (Set.length cards))
;;

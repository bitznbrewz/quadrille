open! Core
open Quadrille_protocol
open Cr_types
module Dsl = Cr_card_dsl

let max_bound = 20
let max_sequence_depth = 8

(* A declaration is portable. Runtime identities and values without a
   binding must be rejected before an overlay reaches the engine. *)
type scope =
  { has_x : bool
  ; has_amount : bool
  ; has_spell : bool
  ; has_links : bool
  ; has_ability : bool
  ; recipients : Dsl.Trigger_event.recipients
  }

let unbound =
  { has_x = false
  ; has_amount = false
  ; has_spell = false
  ; has_links = false
  ; has_ability = false
  ; recipients = Neither
  }
;;

let check_player ~error scope (relation : Player_rel.t) =
  match relation with
  | Any | You | Opponent | Owner | Active_player | Dealt_damage_this_turn -> ()
  | Seat _ -> error "cannot reference a runtime seat"
  | Affected_player ->
    (match scope.recipients with
     | Affected_player | Creature_and_controller -> ()
     | Neither | Damageable -> error "requires an affected player")
;;

let rec check_selector ~error scope depth (filter : Object_filter.t) =
  if depth > max_sequence_depth
  then error "exceeds maximum object filter depth"
  else (
    let child = check_selector ~error scope (depth + 1) in
    match filter with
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
    | Dealt_damage_this_turn
    | Damaged_by_source_this_turn
    | Suspected
    | Has_keyword _ -> ()
    | Controlled_by who | Owned_by who -> check_player ~error scope who
    | Specific _ | Resolved_group _ -> error "cannot reference runtime object identities"
    | Not f -> child f
    | And children | Or children ->
      if List.is_empty children || List.length children > max_bound
      then error "invalid number of filter operands";
      List.iter children ~f:child
    | Toughness (_, qty) | Power (_, qty) | Mana_value (_, qty) -> check_quantity ~error scope (depth + 1) qty)

(* Selectors and static abilities have no access to the resolving instruction's target, recipient, or last
   result. Their quantities are evaluated afresh. *)
and check_quantity ~error scope depth (qty : Quantity.t) =
  if depth > max_sequence_depth
  then error "exceeds maximum quantity depth"
  else (
    let child = check_quantity ~error scope (depth + 1) in
    match qty with
    | Const _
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
    | Source_counter_total
    | Spells_cast_this_turn
    | Instants_sorceries_cast_this_turn
    | Devotion _
    | Life_gained_this_turn
    | Experience_counters
    | Rad_counters -> ()
    | Recipient_hand_size
    | Recipient_life_lost_this_turn
    | Half_recipient_life_rounded_up
    | Previous_matching _
    | Previous_max_count
    | Previous_count
    | Previous_power
    | Previous_mana_value
    | Target_hand_size _ -> error "requires a resolving effect"
    | Half_rounded_up q | Scale (_, q) -> child q
    | Add (a, b) | Max (a, b) ->
      child a;
      child b
    | Life_lost_this_turn rel | Cards_drawn_this_turn rel -> check_player ~error scope rel
    | Count_objects f | Count_colors f | Count_basic_land_types f | Count_distinct_names f | Count_graveyard f | Sum_power f | Least_toughness f | Greatest_power f | Total_mana_value f ->
      check_selector ~error scope (depth + 1) f
    | X -> if not scope.has_x then error "uses X without an X cost"
    | Trigger_amount -> if not scope.has_amount then error "requires a trigger amount")
;;

let check_filter ~error scope = check_selector ~error scope 0

let check_condition ~error scope (cond : Dsl.Static_condition.t) =
  match cond with
  | Compare (left, _, right) ->
    check_quantity ~error scope 0 left;
    check_quantity ~error scope 0 right
  | Always | Your_turn | Untapped | Attached | Paired -> ()
;;

let check_grant ~error ({ cond; filter; mods } : Continuous_grant.t) =
  let value = check_quantity ~error unbound 0 in
  check_condition ~error unbound cond;
  check_filter ~error unbound filter;
  List.iter mods ~f:(function
    | Dsl.Static_mod.Set_cda_pt (p, t) ->
      if not (Object_filter.equal filter Self && Dsl.Static_condition.equal cond Always)
      then error "CDA must be unconditional and apply to self";
      value p;
      value t
    | Set_base_stat (_, q) -> value q
    | Set_base_pt (p, t) | Modify_pt (p, t) ->
      value p;
      value t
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
    | Add_keyword _
    | Grant_ability _
    | Restrict _
    | Cant_block
    | Switch_pt -> ())
;;

let check_target ~error scope (target : Target_spec.chosen) =
  let player = check_player ~error scope in
  let filter = check_filter ~error scope in
  match target with
  | `Player who -> player who
  | `Damageable (who, f) -> player who; filter f
  | `Spell_or_permanent (spell, permanent) -> filter spell; filter permanent
  | `Creature f | `Damageable_permanent f | `Permanent f | `Spell f
  | `Own_gy_permanent f | `Gy_permanent f | `Own_gy_card f | `Gy_card f -> filter f
  | `Single_target_stack_item | `Stack_item -> ()
;;

let check_event ~error (event : Dsl.Trigger_event.t) =
  let has_amount, has_spell =
    match event with
    | Cast_spell _ -> true, true
    | Player_action ((`Roll | `Roll_to_visit), _)
    | Leaves_battlefield _ | Life_change _ | Deals_damage _ | Counter_added _
    | Attacks { attacker = None; _ } -> true, false
    | Enters_battlefield _ | Dies _ | Draw_card _ | Attacks _
    | Step_begins _ | Tap_change _ | Object_action _ | Graveyard_move _ | Player_action _
    | Final_chapter _ -> false, false
  in
  let scope = { unbound with has_amount; has_spell } in
  let player = check_player ~error scope in
  let check = check_filter ~error scope in
  let positive n = if n < 1 then error "requires a positive event count" in
  (match event with
   | Enters_battlefield { controller; filter; _ } -> player controller; check filter
   | Leaves_battlefield f | Dies f | Counter_added (f, _) | Tap_change (_, f) | Object_action (_, f) -> check f
   | Cast_spell { caster; filter; nth_this_turn; expend; origin; include_copies; _ } ->
     player caster;
     check_filter ~error { scope with has_x = true } filter;
     Option.iter nth_this_turn ~f:positive;
     Option.iter expend ~f:positive;
     if include_copies
        && (Option.is_some nth_this_turn || Option.is_some expend || not (Poly.equal origin `Anywhere))
     then error "spell copies have no cast number, mana spent or cast origin"
   | Draw_card (who, nth) -> player who; Option.iter nth ~f:positive
   | Player_action (_, who) | Life_change (who, _) | Step_begins (_, who) | Final_chapter who -> player who
   | Deals_damage { pattern; exact_amount; _ } ->
     Option.iter exact_amount ~f:positive;
     (match pattern with
      | To_player_from_group f | To_one_or_more_creatures_from f | To_creature f ->
        check f
      | From_source (source, target) ->
        check source;
        (match target with
         | Any_recipient -> ()
         | Creature f -> check f
         | Player who | Affected who -> player who))
   | Attacks { attacker; player = who; minimum; first_time; per_player; defending } ->
     if per_player && Option.is_some attacker then error "per_player counts defending players, not attackers";
     player who;
     positive minimum;
     Option.iter defending ~f:player;
     Option.iter attacker ~f:check;
     if first_time && Option.is_none attacker then error "first_time requires an attacker"
   | Graveyard_move (_, who, filter) -> player who; check filter);
  { scope with recipients = Dsl.Trigger_event.recipients event; has_ability = true }
;;

let iter_activations (def : Dsl.Card_def.t) ~f =
  let visit label = List.iteri ~f:(fun i ab -> f ~label:(sprintf "%s[%d]" label i) ab) in
  visit "activated" def.activated;
  Option.iter (Dsl.Face_def.back_spell def.faces) ~f:(fun side ->
    visit "other.activated" side.activated)
;;

let validate_face_bindings ~reverse ~entry_mode_count ~(oracle : Card.Oracle_card.t) (def : Dsl.Card_def.t) =
  let errors = ref [] in
  let add_error message = errors := message :: !errors in
  let error label message = add_error (label ^ " " ^ message) in
  let check_entry = function
    | Dsl.Land_etb_condition.Untapped_if_control (filter, minimum) ->
      check_filter ~error:(error "entry") unbound filter;
      if minimum < 1 then error "entry" "requires a positive count"
    | Untapped_first_turns n -> if n < 1 then error "entry" "requires a positive turn count"
    | Always_untapped | Always_tapped | Shock_pay_2_life | Bolt_pay_3_life
    | Untapped_if_two_or_more_opponents | Untapped_if_two_or_more_other_lands
    | Untapped_if_two_or_fewer_other_lands | Untapped_if_controls_basic_type _
    | Untapped_if_reveal _ | Untapped_if_two_or_more_basic_lands -> ()
  in
  List.iter def.mana_abilities ~f:(function
    | Counted (_, value) -> check_quantity ~error:(error "mana amount") unbound 0 value
    | Colors_among filter | Restricted (_, filter) -> check_filter ~error:(error "mana spending") unbound filter
    | Chosen_color ->
      if entry_mode_count <> List.length Card.Color.all
      then add_error "chosen_color needs a five-color choice on entry in WUBRG order"
    | Commander_color_scry _ | Command_tower | Simple_colors _ | Pain _ | Horizon _
    | Produce_colors _
    | Colorless _ | Fixed_pair _ | Signet _ | Filter _ | Exotic_orchard | Any_color
    | Verge _ | Tainted _ | Treasure_sac | Colored_amount _ | Vivi_power_mana
    | Forbidden_orchard | River_of_tears | Spire_of_industry -> ());
  check_entry def.land_etb;
  Option.iter (Dsl.Face_def.back_land def.faces) ~f:(fun side -> check_entry side.etb);
  let check_requirements ~scope ~label ~previous body =
    let error = error label in
    List.iter (Dsl.Effect.requirements body) ~f:(function
      | Chosen spec -> check_target ~error scope spec
      | Secondary spec -> check_target ~error scope (spec :> Target_spec.chosen)
      | X -> if not scope.has_x then error "uses X without an X cost"
      | Amount -> if not scope.has_amount then error "requires a trigger amount"
      | Recipient -> error "requires a per-player quantity"
      | Relation who -> check_player ~error scope who
      | Filter f -> check_filter ~error scope f
      | Previous kind ->
        if not (List.mem previous kind ~equal:Poly.equal)
        then error "requires a compatible previous result"
      | Event_subject `Cards -> if not scope.has_links then error "requires linked cards"
      | Event_subject `Spell -> if not scope.has_spell then error "requires a spell event"
      | Event_subject ((`Stack_item | `Damageable | `Permanent) as domain) ->
        (match scope.recipients, domain with
         | Creature_and_controller, (`Permanent | `Damageable) | Damageable, `Damageable -> ()
         | (Creature_and_controller | Damageable), `Stack_item
         | Damageable, `Permanent
         | (Affected_player | Neither), _ -> error "requires a compatible event subject"))
  in
  let check_body ?(scope = unbound) ?(previous = []) ?(allow_modal = false) ?(ability = false) ~has_x ~label body =
    let check_target_consistency ~label body =
      match Dsl.Effect.target_result body with
      | Error reason -> add_error (label ^ ": " ^ reason)
      | Ok _ -> ()
    in
    let rec visit ~depth ~scope ~allow_modal ~ability ~label ~previous (body : Dsl.Core_effect.t) =
      if depth > max_sequence_depth
      then (
        add_error (sprintf "%s exceeds maximum nesting depth (%d)" label max_sequence_depth);
        [])
      else (
        let nested = visit ~depth:(depth + 1) ~scope ~allow_modal:false ~ability:false in
        let independent ?(scope = unbound) ~label body =
          if Option.is_some (Dsl.Effect.secondary_target (Core body))
          then add_error (label ^ " triggered bodies cannot announce paired targets");
          check_target_consistency ~label (Core body);
          ignore
            (visit
               ~depth:(depth + 1)
               ~scope
               ~allow_modal:false
               ~ability:true
               ~label
               ~previous:[]
               body
             : _ list)
        in
        let check body = check_requirements ~scope ~label ~previous (Core body) in
        let branch suffix body = ignore (nested ~label:(label ^ suffix) ~previous body : _ list) in
        match body with
        | Up_to_one_target { chosen; declined; _ } ->
          if not ability then add_error (label ^ ".Up_to_one_target must be the body of an ability");
          if not (Dsl.Effect.has_chosen_target (Core chosen))
          then add_error (label ^ ".Up_to_one_target requires a chosen target");
          if Dsl.Effect.has_chosen_target (Core declined)
          then add_error (label ^ ".Up_to_one_target cannot target when declined");
          branch ".chosen" chosen;
          branch ".declined" declined;
          []
        | May sub ->
          branch ".May" sub;
          []
        | If { cond; then_; else_ } ->
          (match cond with
           | Resolution_number _ when not scope.has_ability ->
             add_error (label ^ " resolution_number needs a permanent trigger")
           | Resolution_number _ | Check _ | Graveyard_target_matches _ | Dealt_excess_damage
           | Hand_contains _ | Graveyard_contains _ | Paid_with _ | Cast_from _ | Cast_outside_hand
           | Kicked | Active_opponent_with_cards _ -> ());
          check (If { cond; then_ = Nop; else_ = Nop });
          branch ".then" then_;
          branch ".else" else_;
          []
        | Sequence children ->
          List.foldi children ~init:previous ~f:(fun i previous child ->
            nested ~label:(sprintf "%s[%d]" label i) ~previous child)
        | Choose_in_turn { choices; _ } ->
          check body;
          if List.length choices < 2
          then add_error (label ^ " requires at least two choices");
          List.iteri choices ~f:(fun i (_, child) ->
            let label = sprintf "%s.choices[%d]" label i in
            if Dsl.Effect.has_chosen_target (Core child)
            then add_error (label ^ " cannot announce a target during resolution");
            let scope = { scope with recipients = Dsl.Trigger_event.Affected_player } in
            ignore
              (visit
                 ~depth:(depth + 1)
                 ~scope
                 ~allow_modal:false
                 ~ability:false
                 ~label
                 ~previous
                 child
               : _ list));
          []
        | Modal { modes; min_choices; max_choices; _ } ->
          let count = List.length modes in
          if count = 0
          then add_error (label ^ ".Modal must have at least one mode")
          else if min_choices < 1 || max_choices < min_choices || max_choices > count
          then
            add_error
              (sprintf
                 "%s.Modal invalid choice bounds (min=%d, max=%d, modes=%d)"
                 label
                 min_choices
                 max_choices
                 count);
          let targeted =
            List.count modes ~f:(fun (_, mode) -> Dsl.Effect.has_chosen_target (Core mode))
          in
          if targeted > 0 && not allow_modal
          then add_error (label ^ ".Modal must announce targets on a top-level spell or trigger");
          if (ability && targeted > 0 && max_choices > 1)
             || (targeted > 1 && max_choices > 2)
          then add_error (label ^ ".Modal cannot combine separately targeted modes");
          List.iteri modes ~f:(fun i (_, mode) ->
            let label = sprintf "%s.Modal[%d]" label i in
            if Option.is_some (Dsl.Effect.secondary_target (Core mode)) then
              add_error (label ^ " paired targets cannot be combined with modal targeting");
            check_target_consistency ~label (Core mode);
            ignore (nested ~label ~previous mode : _ list));
          []
        | Reflexive_sacrifice { count; body = future; _ } ->
          check body;
          (match count with
           | `Fixed n when n <= 0 -> add_error (label ^ " requires a positive sacrifice count")
           | `Fixed _ | `X -> ());
          independent ~scope:{ unbound with has_amount = true }
            ~label:(label ^ ".reflexive") future;
          []
        | Schedule_delayed_trigger { event; body = future; whose; _ } ->
          check body;
          check_player ~error:(error label) unbound whose;
          let scope =
            match event with
            | Step _ -> unbound
            | Linked_step _ | Visit_chosen _ -> {unbound with has_links=true}
            | Combat_damage_this_combat _ -> { unbound with recipients = Affected_player; has_amount = true }
            | Tapped_for_mana_this_turn filter ->
              check_filter ~error:(error label) unbound filter;
              if Option.is_none (Dsl.Core_effect.fixed_mana_output future)
              then add_error (label ^ " triggered mana needs a fixed positive mana output");
              unbound
            | Next_cast_this_turn f ->
              check_filter ~error:(error label) unbound f;
              { unbound with has_spell = true }
            | Attacks_until_next_turn _ -> { unbound with recipients = Creature_and_controller }
          in
          independent ~scope ~label:(label ^ ".delayed") future;
          []
        | Change_control { control; duration; on_change } ->
          check (Change_control { control; duration; on_change = None });
          (match on_change with
           | Some (`Resolve sub) -> branch ".on_change" sub
           | Some (`Trigger (_, sub)) -> independent ~label:(label ^ ".on_change") sub
           | None -> ());
          []
        | Move_object (Source (_, `Exile)) ->
          check body;
          [ `Count; `Controller; `Object; `Exiled_source ]
        | Move_object _ ->
          check body;
          [ `Count; `Controller; `Object; `Cards ]
        | Choose_cards _ ->
          check body;
          [ `Count; `Cards; `Decliners ]
        | Sacrifice_choice { who; count; filter } ->
          check (Sacrifice_choice { who; count; filter = Any });
          check_filter ~error:(error label) { scope with recipients = Affected_player } filter;
          [ `Count ]
        | Mill _ | Move_matching _ | Apply_continuous _ | Exile_impulse _ ->
          check body;
          [ `Count; `Cards ]
        | Counter_spell _ ->
          check body;
          [ `Count; `Controller ]
        | Deal_damage_each { players = Some (Target _) as players; objects = Some f; amount } ->
          (* A player targeted by this instruction is also the reference player in its object filter. It
             does not bind the quantity. *)
          check (Deal_damage_each { players; objects = None; amount });
          check_filter ~error:(error label) { scope with recipients = Affected_player } f;
          [ `Count ]
        | Create_token { tokens; _ } ->
          check body;
          let tokens = match tokens with `Batch ts -> ts | `Legendary token -> [token] | `Investigate -> [ Dsl.Token_spec.clue ] in
          List.iter tokens ~f:(fun token -> List.iter token.abilities ~f:(function
            | Triggered (`Cast filter, _) | Search_land { filter; _ } -> check_filter ~error:(error label) unbound filter
            | Triggered ((`Dies | `Attacks), _)
            | Treasure_mana | Sacrifice_for_mana _ | Food_life | Clue_draw | Blood_filter | Dies_create _ -> ()
            | Continuous_grant grant -> check_grant ~error:(error label) grant));
          [ `Count; `Cards ]
        | Deal_damage _ -> check body; [ `Damage; `Count ]
        | Draw _
        | Discard _
        | Gain_life _
        | Lose_life _
        | Deal_damage_each _
        | Search_library _
        | Counters _
        | Cast_now _
        | Randomize (`Die _ | `Coin | `Visit)
        | Look_at (Choose_from_top _ | Reveal_for_battlefield _) ->
          check body;
          [ `Count ]
        | Transform action ->
          (match def.faces, reverse, action with
           | Transforming _, false, (`In_place | `Exile_return) | Single, true, (`In_place | `Return_front)
             -> ()
           | (Single | Transforming _ | Modal_spell _ | Adventure _ | Prepare _ | Modal_land _ | Split _ | Disguisable _), _, _ ->
             add_error (label ^ " requires a compatible transforming face"));
          []
        | Extra (`After_first_combat (_, body)) ->
          independent ~label:(label ^ ".combat") body;
          []
        | Win_game (You_and _ | Each (Any | Opponent | Dealt_damage_this_turn)) ->
          add_error (label ^ " requires a single winner");
          []
        | Nop
        | Require_target _
        | Create_copy _
        | Grant_play_permission _
        | Set_status _
        | Attach_self _
        | Add_mana _
        | Copy_spell _
        | Prevent _
        | Extra (`Combat | `Turn _ | `Land_plays _)
        | Grant_next_cast_keyword _
        | Win_game _
        | Player_rule _
        | Randomize (`Shuffle | `Next_ignore _)
        | Redirect _
        | Pair _
        | Look_at (Hand _ | Top_card _ | Scry _ | Surveil _ | Reorder_top _) ->
          check body;
          [])
    in
    let scope = { scope with has_x } in
    check_target_consistency ~label body;
    match body with
    | Core core -> ignore (visit ~depth:0 ~scope ~allow_modal ~ability ~label ~previous core : _ list)
    | Special _ -> check_requirements ~scope ~label ~previous body
  in
  let printed_x = Option.exists def.mana_cost_override ~f:(fun cost -> cost.x_count > 0) in
  let life_x = List.mem def.additional_costs Pay_x_life ~equal:Dsl.Additional_cost.equal in
  let has_x = printed_x || life_x in
  let check_spell ~label ~has_x (card : Card.Oracle_card.t) ~subtypes spell =
    let enchantment = List.mem card.types Enchantment ~equal:Card.Card_type.equal in
    let aura =
      List.mem subtypes Subtype.Aura ~equal:Subtype.equal
      || (enchantment
          && List.exists (String.split_lines card.oracle_text) ~f:(fun line ->
            String.is_prefix (String.lowercase (String.strip line)) ~prefix:"enchant "))
    in
    match spell with
    | Dsl.Spell.Permanent_aura { enchant } ->
      check_target ~error:(error label) unbound (enchant :> Target_spec.chosen);
      if not (enchantment && aura) then add_error (label ^ " requires an Aura enchantment")
    | Resolve body ->
      if aura then add_error (label ^ " Aura requires an enchant target");
      if Card.Oracle_card.is_permanent card && not (Dsl.Effect.equal body (Core Nop))
      then add_error "permanent card must use triggers/activated/statics instead of a spell body";
      check_body ~has_x ~label ~allow_modal:true body
  in
  let permanent = Card.Oracle_card.is_permanent oracle in
  let creature = Card.Oracle_card.is_creature oracle in
  check_spell ~label:"spell" ~has_x oracle ~subtypes:def.subtypes def.spell;
  (match def.faces with
   | Single | Modal_land _ -> ()
   | Transforming back ->
     if not (permanent && (back.is_planeswalker || Card.Oracle_card.is_permanent back.oracle))
     then add_error "Transforming cards require two permanent faces";
     if String.is_empty (String.strip back.oracle.name) then add_error "Missing reverse face name";
     if Card.Oracle_card.is_creature back.oracle
        && (Option.is_none back.oracle.power || Option.is_none back.oracle.toughness)
     then add_error "Reverse creature face needs printed power and toughness"
   | Disguisable { when_turned_up; _ } ->
     if not creature then add_error "Disguise requires a creature";
     Option.iter when_turned_up ~f:(fun (_, body) ->
       check_body ~ability:true ~has_x:false ~label:"when_turned_up" body)
   | Split { other; _ } | Modal_spell other | Adventure other | Prepare other ->
     let face = Dsl.Face_def.alternate oracle Mdfc_back other in
     if String.is_empty (String.strip other.name) then add_error "Missing second face name";
     if Card.Oracle_card.is_land face.oracle then add_error "Use a land face for a back land";
     if Card.Oracle_card.is_creature face.oracle
        && (Option.is_none other.power || Option.is_none other.toughness)
     then add_error "Second creature face needs printed power and toughness";
     (match def.faces with
      | Prepare _ when not creature || Card.Oracle_card.is_permanent face.oracle ->
        add_error "Only a creature can have an instant or sorcery prepare spell"
      | Adventure _ when Card.Oracle_card.is_permanent face.oracle || not permanent ->
        add_error "Only a permanent can have an instant or sorcery Adventure"
      | Split _ when Card.Oracle_card.is_permanent face.oracle || permanent ->
        add_error "Split halves must be instants or sorceries"
      | Split _ | Modal_spell _ | Adventure _ | Prepare _ | Single | Disguisable _ | Modal_land _ | Transforming _ -> ());
     check_spell
       ~label:"other.spell"
       ~has_x:(other.mana_cost.x_count > 0 || List.mem other.additional_costs Pay_x_life ~equal:Dsl.Additional_cost.equal)
       face.oracle
       ~subtypes:other.subtypes
       other.spell);
  let check_distinct ~label tags =
    if List.contains_dup tags ~compare:String.compare then add_error (label ^ " contains duplicate costs")
  in
  let check_additional creature (costs : Dsl.Additional_cost.t list) =
  List.map costs ~f:(function
    | Sacrifice_for_reduction { filter; generic } ->
      check_filter ~error:(error "additional_costs") unbound filter;
      if generic < 1 then add_error "Sacrifice reduction must be positive";
      "Sacrifice_for_reduction"
    | Pay_life_or_discard _ | Discard_card -> "Discard"
    | Kicker _ -> "Kicker"
    | Offspring _ ->
      if not creature then add_error "Offspring requires a creature";
      "Offspring"
    | Pay_x_life -> "Pay_x_life"
    | Retrace_discard_land ->
      add_error "Retrace discard is added only when using retrace";
      "Retrace_discard_land")
  |> check_distinct ~label:"additional_costs"
  in
  check_additional creature def.additional_costs;
  Option.iter (Dsl.Face_def.back_spell def.faces) ~f:(fun other ->
    check_additional (List.mem other.types Creature ~equal:Card.Card_type.equal) other.additional_costs);
  List.map def.alt_costs ~f:(function
    | Overload { cost; body } ->
      if permanent then add_error "permanent card cannot have overload";
      check_body
        ~has_x:(has_x || cost.x_count > 0)
        ~label:"overload.body"
        (Dsl.Untargeted_effect.body body);
      "Overload"
    | Flashback _ ->
      if permanent then add_error "permanent card cannot have flashback";
      "Flashback"
    | Warp _ ->
      if not permanent then add_error "Warp requires a permanent";
      "Warp"
    | Foretell _ -> "Foretell"
    | Suspend _ -> "Suspend"
    | Free_if_commander -> "Free_if_commander"
    | Disguise _ | Bolas_citadel_life | Without_paying_mana_cost | For_mana _ ->
      add_error "The selected face or casting permission must supply this alternative cost";
      "permission")
  |> check_distinct ~label:"alt_costs";
  Option.iter def.channel ~f:(fun (cost, body) ->
    check_body ~ability:true ~has_x:(cost.x_count > 0) ~label:"channel.body" body);
  iter_activations def ~f:(fun ~label ab ->
    check_condition ~error:(error label) unbound ab.cost.requires;
    List.iter
      [ Option.map ab.cost.sacrifice_matching ~f:(fun s -> s.filter); ab.cost.tap_attached; ab.cost.tap_matching; Some ab.cost.exile_gy_filter ]
      ~f:(Option.iter ~f:(check_filter ~error:(error label) unbound));
    let previous, variable =
      match ab.cost.sacrifice_matching with
      | Some cost -> [ `Cards; `Count ], Poly.equal cost.count `X
      | None -> [], false
    in
    check_body ~ability:true ~previous ~has_x:(variable || ab.cost.mana.x_count > 0)
      ~label:(label ^ ".body") ab.body);
  List.iteri def.triggers ~f:(fun i tr ->
    let label = sprintf "triggers[%d]" i in
    let scope = check_event ~error:(error label) tr.event in
    let condition_needs_affected =
      match tr.condition with
      | Enabled cond | Check cond ->
        check_condition ~error:(error label) scope cond;
        false
      | Affected_player_controls_more_lands -> true
      | Greater_power_or_toughness ->
        (match tr.event with
         | Enters_battlefield _ -> ()
         | Cast_spell _ | Leaves_battlefield _ | Life_change _ | Deals_damage _ | Counter_added _
         | Dies _ | Draw_card _ | Attacks _ | Step_begins _ | Tap_change _ | Object_action _
         | Graveyard_move _ | Player_action _ | Final_chapter _ ->
           error label "comparison requires an entering permanent");
        false
      | Controllers_turn | Controller_attacked | Controller_cast_creature_and_noncreature
      | Controller_sacrificed _ -> false
      | Chosen_mode n ->
        if n < 0 || n >= entry_mode_count
        then error label "requires an index supplied by Choose_on_entry";
        false
      | Always
      | Controller_gained_three_life
      | Opp_lost_at_least_2_life_this_turn
      | Self_has_at_least_counters _
      | Self_has_fewer_than_counters _
      | Self_is_untapped
      | Self_power_below_mana_spent
      | Controller_gained_life
      | Controller_gained_and_lost_life
      | Controller_controls_four_or_more_artifacts
      | Controller_controls_power_four_or_more -> false
    in
    let needs_affected =
      condition_needs_affected ||
      match tr.optional_payment with
      | Some (Affected_player_may_pay_to_prevent _ | Affected_player_may_pay_life_to_prevent _) -> true
      | Some (Controller_may_pay_life_to_resolve _)
      | None
      | Some (Controller_may_pay_mana_to_resolve _) -> false
    in
    (match tr.optional_payment with
     | Some (Controller_may_pay_life_to_resolve q) -> check_quantity ~error:(error label) scope 0 q
     | None
     | Some
         ( Affected_player_may_pay_to_prevent _
         | Affected_player_may_pay_life_to_prevent _
         | Controller_may_pay_mana_to_resolve _ ) -> ());
    if Option.is_some (Dsl.Effect.secondary_target tr.body)
    then error label "paired targets require a spell or activated ability";
    if needs_affected then check_player ~error:(error label) scope Affected_player;
    check_body ~ability:true ~allow_modal:true ~has_x:false ~scope ~label:(label ^ ".body") tr.body);
  let has_chapters = ref false and has_entry_choice = ref false in
  List.iteri def.statics ~f:(fun i st ->
    let label = sprintf "statics[%d]" i in
    let error = error label in
    let selector = check_filter ~error unbound in
    let value = check_quantity ~error unbound 0 in
    match st with
    | Continuous_grant grant -> check_grant ~error grant
    | Cost_modifier { filter; applies_to; delta } ->
      selector filter;
      value delta;
      check_player ~error unbound applies_to
    | Activation_cost_modifier { filter; reduction; _ } -> selector filter; value reduction
    | Replace_tokens { instead; _ } ->
      List.iter instead ~f:(fun tok ->
        List.iter tok.abilities ~f:(function
          | Continuous_grant grant -> check_grant ~error grant
          | Triggered (`Cast filter, _) | Search_land { filter; _ } -> selector filter
          | Triggered ((`Dies | `Attacks), _)
          | Treasure_mana | Sacrifice_for_mana _ | Food_life | Clue_draw | Blood_filter | Dies_create _ -> ()))
    | Grant_cast_keyword { filter; applies_to; _ } ->
      selector filter;
      check_player ~error unbound applies_to
    | Additional_spell_triggers f | Entry (Tapped f | Untapped f) | Cant_be_countered f | Untap_on_others_steps f -> selector f
    | Max_hand_size { applies_to; _ } -> check_player ~error unbound applies_to
    | Play_from_top { cond; filter; _ } ->
      check_condition ~error unbound cond;
      selector filter
    | Attack_tax { amount; _ } | Channel_reduction amount -> value amount
    | Saga_chapters chapters ->
      if !has_chapters then error "duplicates Saga_chapters";
      has_chapters := true;
      List.iteri chapters ~f:(fun i body ->
        check_body ~ability:true ~has_x:false ~label:(sprintf "%s.chapter[%d]" label i) (Core body))
    | Entry (Choose _) ->
      if !has_entry_choice then error "duplicates Choose_on_entry";
      has_entry_choice := true
    | Entry Prepared ->
      (match def.faces with
       | Prepare _ -> ()
       | Single | Split _ | Modal_spell _ | Adventure _ | Modal_land _
       | Disguisable _ | Transforming _ -> error "enters_prepared requires a prepare spell")
    | Entry (Counters (_, n)) -> value n
    | Look_at_library_top _
    | Combat_requirement _
    | Sacrifice_when_unattached
    | Extra_modes_with_commander
    | Mana_rule _ | Opening_hand_battlefield | Replace _
    | Skip_opp_extra_turns
    | Doesnt_untap_in_untap_step
    | Entry (Under_opponent_control | Roll_base_pt _)
    | Replace_graveyard_with_exile
    | Additional_land_drops _
    | Special _ -> ());
  match List.rev !errors with
  | [] -> Ok ()
  | errors -> Error errors
;;

(* A reverse face uses the same checks as the front, including the
   built-in quarantine. It cannot itself contain another face. *)
let check_both_faces ~oracle (def : Dsl.Card_def.t) ~check ~combine =
  let open Result.Let_syntax in
  (* Transforming in place preserves the choice made on entry. A condition
     on either face may refer to an index declared on the other face. *)
  let modes statics =
    Option.value_map (Dsl.Static_def.entry_choices statics) ~default:0 ~f:List.length
  in
  let entry_mode_count =
    match def.faces with
    | Transforming back -> Int.max (modes def.statics) (modes back.statics)
    | Single | Split _ | Modal_spell _ | Adventure _ | Prepare _ | Modal_land _ | Disguisable _ -> modes def.statics
  in
  let%bind front = check ~reverse:false ~entry_mode_count ~oracle def in
  match def.faces with
  | Single | Split _ | Modal_spell _ | Adventure _ | Prepare _ | Modal_land _ | Disguisable _ -> Ok front
  | Transforming back ->
    let side = Dsl.Card_def.transformed_side ~coverage:def.coverage back in
    let%map reverse =
      check ~reverse:true ~entry_mode_count ~oracle:back.oracle side
      |> Result.map_error ~f:(List.map ~f:(fun error -> "reverse face: " ^ error))
    in
    combine front reverse
;;

let validate_bindings ~oracle def =
  check_both_faces ~oracle def ~check:validate_face_bindings ~combine:(fun () () -> ())
;;

let lint_face ~reverse ~entry_mode_count ~(oracle : Card.Oracle_card.t) (def : Dsl.Card_def.t)
  : (Dsl.Card_def.t * string list, string list) Result.t
  =
  let errors = ref [] in
  (match validate_face_bindings ~reverse ~entry_mode_count ~oracle def with
   | Ok () -> ()
   | Error problems -> errors := List.rev problems);
  let warnings = ref [] in
  let auto_pick_reasons = ref [] in
  let add_error msg = errors := msg :: !errors in
  let add_warning msg = warnings := msg :: !warnings in
  let add_auto_pick reason = auto_pick_reasons := reason :: !auto_pick_reasons in
  let check_range ~label ~lo ~hi v =
    if v < lo || v > hi then add_error (sprintf "%s out of bounds (%d; expected %d..%d)" label v lo hi)
  in
  let check_nonneg ~label v = check_range ~label ~lo:0 ~hi:max_bound v in
  let check_pos ~label v = check_range ~label ~lo:1 ~hi:max_bound v in
  let check_signed_pt ~label v = check_range ~label ~lo:(-max_bound) ~hi:max_bound v in
  let check_len ~label ~max xs =
    let n = List.length xs in
    if n > max then add_error (sprintf "%s length exceeds maximum (%d; expected <= %d)" label n max)
  in
  (* 1. Sexp round-trip equality *)
  (match Result.try_with (fun () -> Dsl.Card_def.t_of_sexp (Dsl.Card_def.sexp_of_t def)) with
   | Error exn -> add_error (sprintf "Card_def Sexp round-trip raised: %s" (Exn.to_string exn))
   | Ok rt -> if not (Dsl.Card_def.equal def rt) then add_error "Card_def failed Sexp round-trip equality");
  (* 2. Normalized name match *)
  let norm_oracle = Dsl.normalize_name oracle.name in
  let norm_oracle_front = Dsl.normalize_name (Dsl.front_face_name oracle.name) in
  let norm_def = Dsl.normalize_name def.name in
  let norm_def_front = Dsl.normalize_name (Dsl.front_face_name def.name) in
  let name_matches =
    (not (String.is_empty norm_def))
    && (String.equal norm_def norm_oracle
        || String.equal norm_def norm_oracle_front
        || String.equal norm_def_front norm_oracle
        || String.equal norm_def_front norm_oracle_front)
  in
  if not name_matches
  then add_error (sprintf "Card_def name %S does not match oracle name %S" def.name oracle.name);
  let check_mana_cost ~label (mc : Cr_mana_cost.t) =
    check_nonneg ~label:(label ^ ".generic") mc.generic;
    check_nonneg ~label:(label ^ ".colorless") mc.colorless;
    check_range ~label:(label ^ ".x_count") ~lo:0 ~hi:3 mc.x_count;
    check_nonneg ~label:(label ^ ".colored.length") (List.length mc.colored);
    check_nonneg ~label:(label ^ ".phyrexian.length") (List.length mc.phyrexian);
    check_nonneg ~label:(label ^ ".hybrid.length") (List.length mc.hybrid);
    check_nonneg ~label:(label ^ ".colorless_hybrid.length") (List.length mc.colorless_hybrid)
  in
  let check_keyword ~label = function
    | Cr_keyword.Ward n | Ward_life n -> check_nonneg ~label:(label ^ ".Ward") n
    | Cr_keyword.Delve -> add_auto_pick "keyword.Delve"
    | Cr_keyword.Retrace -> add_auto_pick "keyword.Retrace"
    | Cr_keyword.Soulbond -> add_auto_pick "keyword.Soulbond"
    | Cr_keyword.Casualty n -> check_nonneg ~label:(label ^ ".Casualty") n
    | Cr_keyword.Gravestorm | Cr_keyword.Storm | Cr_keyword.Cascade
    | Flying
    | First_strike
    | Double_strike
    | Deathtouch
    | Trample
    | Lifelink
    | Vigilance
    | Haste
    | Reach
    | Flash
    | Indestructible
    | Shroud
    | Attack_haste
    | Hexproof
    | Hexproof_from_instants
    | Menace
    | Defender
    | Cant_be_blocked
    | Prowess
    | Extort
    | Affinity_for_artifacts
    | Improvise
    | Convoke
    | Changeling
    | Devoid
    | Horsemanship
    | Protection_from_creature_type _
    | Crew_power_plus_two -> ()
  in
  let check_value ?(signed = false) ~label q =
    (* Cap the entire expression, not just its literals. Otherwise nested scaling bypasses the limit on
       e.g. the number of tokens to create. A dynamic term has weight one, independent of the game state. *)
    let literal n =
      (if signed then check_signed_pt else check_nonneg) ~label n;
      if n < -max_bound || n > max_bound then 0 else Int.abs n
    in
    let rec weight depth (q : Quantity.t) =
      if depth > max_sequence_depth
      then (
        add_error (label ^ " exceeds maximum quantity depth");
        0)
      else (
        match q with
        | Const n -> literal n
        | Add (l, r) -> weight (depth + 1) l + weight (depth + 1) r
        | Max (l, r) -> Int.max (weight (depth + 1) l) (weight (depth + 1) r)
        | Half_rounded_up qty -> weight (depth + 1) qty
        | Scale (factor, qty) -> literal factor * weight (depth + 1) qty
        | X
        | Trigger_amount
        | Count_objects _ | Count_colors _ | Count_basic_land_types _ | Count_distinct_names _ | Count_graveyard _
        | Controller_life
        | Source_level
        | Visits_this_turn
        | Controller_hand_size
        | Controller_library_size
    | Commander_casts | Creatures_died_this_turn | Smallest_hand_size
        | Controller_graveyard_size
        | Source_counters _
        | Opponent_noncombat_damage_this_turn
        | Sum_power _
        | Least_toughness _
        | Greatest_power _
        | Total_mana_value _
        | Devotion _
        | Source_counter_total
        | Spells_cast_this_turn
        | Instants_sorceries_cast_this_turn
        | Life_gained_this_turn
        | Life_lost_this_turn _
        | Cards_drawn_this_turn _
        | Experience_counters
        | Rad_counters
        | Recipient_hand_size
        | Recipient_life_lost_this_turn
        | Half_recipient_life_rounded_up
        | Target_hand_size _
        | Previous_max_count
        | Previous_count
        | Previous_matching _
        | Previous_power
        | Previous_mana_value
        | Attacking_creature_count -> 1)
    in
    if weight 0 q > max_bound then add_error (label ^ " expression exceeds numeric bounds")
  in
  let check_mods ~label ~continuous mods =
    check_len ~label ~max:16 mods;
    if List.is_empty mods then add_error (label ^ " requires at least one modification");
    List.iter mods ~f:(function
      | Dsl.Static_mod.Add_keyword kw -> check_keyword ~label kw
      | Set_cda_pt _ when not continuous -> add_error (label ^ " CDA must be a static ability")
      | Set_base_stat (_, q) -> check_value ~signed:true ~label q
      | Set_cda_pt (p, t) | Set_base_pt (p, t) | Modify_pt (p, t) ->
        check_value ~signed:true ~label:(label ^ ".power") p;
        check_value ~signed:true ~label:(label ^ ".toughness") t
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
      | Grant_ability
          (Sacrifice_for_any_color | Clue_draw | Create_on_attack _
          | Must_be_blocked | Tap_for_any_color | Tap_for_mana _ | Equip_zero | Switch_power_toughness | Prevent_combat_damage_and_draw _)
      | Restrict _ | Cant_block | Switch_pt -> ()
      | Grant_ability (Tap_for_spells { amount; types }) ->
        check_pos ~label amount;
        if List.is_empty types then add_error (label ^ " requires at least one spell type")
      | Grant_ability (Draw_on_damage_to_player { count; _ }) -> check_pos ~label count
      | Grant_ability (Untap_and_modify_pt { mana; power; toughness }) ->
        check_mana_cost ~label mana;
        if mana.x_count > 0 then add_error (label ^ " cannot bind X in an untap cost");
        check_signed_pt ~label power;
        check_signed_pt ~label toughness)
  in
  let check_token_spec ~label (tok : Dsl.Token_spec.t) =
    if String.is_empty (String.strip tok.name) then add_error (sprintf "%s.name must not be empty" label);
    Option.iter tok.power ~f:(check_nonneg ~label:(label ^ ".power"));
    Option.iter tok.toughness ~f:(check_nonneg ~label:(label ^ ".toughness"));
    List.iter tok.keywords ~f:(check_keyword ~label:(label ^ ".keywords"));
    List.iter tok.abilities ~f:(function
      | Triggered (_, (`Gain_life n | `Damage_opponents n)) -> check_pos ~label n
      | Search_land { mana; _ } -> check_mana_cost ~label mana
      | Treasure_mana | Sacrifice_for_mana _ | Food_life | Clue_draw | Blood_filter | Dies_create _ -> ()
      | Continuous_grant grant -> check_mods ~label ~continuous:true grant.mods)
  in
  let rec includes_spell_type = function
    | Object_filter.Or fs | And fs -> List.exists fs ~f:includes_spell_type
    | Has_type (Instant | Sorcery) -> true
    | Has_type (Land | Creature | Artifact | Enchantment)
    | Any
    | Self
    | Attached_to_source
    | Paired_with_source
    | Named _ | In_zone _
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
    | Controlled_by _
    | Owned_by _
    | Tapped
    | Attacking
    | Attacked_this_turn
    | Phased_by_source
    | Has_counter _
    | Prepared
    | Dealt_damage_this_turn
    | Damaged_by_source_this_turn
    | Suspected
    | Has_keyword _
    | Toughness _
    | Power _
    | Mana_value _
    | Not _
    | Specific _
    | Resolved_group _ -> false
  in
  let rec check_core ~depth ~position ~label (eff : Dsl.Core_effect.t) =
    if depth > max_sequence_depth
    then add_error (sprintf "%s exceeds maximum nesting depth (%d)" label max_sequence_depth)
    else (
      let child = check_core ~depth:(depth + 1) in
      let nested = child ~position:`Nested in
      (* Multi-target instructions require a corresponding announcement. Do not accept them in a position
         where a second target would otherwise be silently dropped or chosen during resolution. *)
      let objects (target : Dsl.Recipient.objects) =
        match target with
        | Up_to (_, limit) ->
          check_value ~label limit;
          if not (Poly.equal position `Trigger) then add_error (label ^ " expects a triggered ability")
        | One_or_two _ ->
          if not (Poly.equal position `Single_mode || Poly.equal position `Spell)
          then add_error (label ^ " requires a spell or a spell mode chosen alone")
        | Matching _ | Target _ | Event_permanent | Previous_permanents -> ()
      in
      let count = check_value ~label in
      match eff with
      | Nop
      | Require_target _
      | Prevent _
      | Attach_self _
      | Extra (`Turn _ | `Combat)
      | Grant_next_cast_keyword _
      | Win_game _
      | Randomize (`Shuffle | `Coin | `Visit | `Next_ignore _)
      | Redirect _
      | Pair _
      | Grant_play_permission _
      | Transform _ -> ()
      | Up_to_one_target { chosen; declined; _ } ->
        nested ~label:(label ^ ".chosen") chosen;
        nested ~label:(label ^ ".declined") declined
      | May sub -> nested ~label:(label ^ ".May") sub
      | If { cond; then_; else_ } ->
        (match cond with
         | Resolution_number n -> check_pos ~label n
         | Active_opponent_with_cards n -> check_nonneg ~label n
         | Cast_from _
         | Cast_outside_hand
         | Kicked
         | Dealt_excess_damage
         | Graveyard_contains _
         | Paid_with _
         | Hand_contains _
         | Graveyard_target_matches _
         | Check _ -> ());
        nested ~label:(label ^ ".then") then_;
        nested ~label:(label ^ ".else") else_
      | Sequence children ->
        check_len ~label ~max:max_bound children;
        let position = if Poly.equal position `Activation then `Activation_part else `Nested in
        List.iteri children ~f:(fun i sub -> child ~position ~label:(sprintf "%s[%d]" label i) sub)
      | Choose_in_turn { choices; _ } ->
        check_len ~label ~max:max_bound choices;
        List.iteri choices ~f:(fun i (_, sub) ->
          nested ~label:(sprintf "%s.choices[%d]" label i) sub)
      | Modal { modes; max_choices; _ } ->
        check_len ~label ~max:max_bound modes;
        let spell = Poly.equal position `Spell in
        (* Binding validation already rejects a trigger combining targeted modes. *)
        let announced_trigger = Poly.equal position `Trigger in
        if not (spell || announced_trigger)
        then add_auto_pick "non_top_level_Modal (modes chosen during resolution)";
        let position = if spell && max_choices = 1 then `Single_mode else `Nested in
        List.iteri modes ~f:(fun i (_, sub) ->
          child ~position ~label:(sprintf "%s.Modal[%d]" label i) sub)
      | Reflexive_sacrifice { body; _ } -> child ~position:`Trigger ~label:(label ^ ".reflexive") body
      | Extra (`After_first_combat (_,body)) -> nested ~label:(label ^ ".combat") body
      | Schedule_delayed_trigger { body; _ } -> nested ~label:(label ^ ".delayed") body
      | Deal_damage (Divide_between_two _, q) ->
        if not (Poly.equal position `Spell && Quantity.equal q (Const 2))
        then add_error (label ^ " can only divide two damage as a top-level spell")
      | Draw (_, q)
      | Gain_life (_, q)
      | Lose_life (_, q)
      | Deal_damage (_, q)
      | Mill (_, q)
      | Add_mana { amount = q; _ }
      | Discard { count = q; _ } -> count q
      | Counters (On_permanents (target, _), q) ->
        objects target;
        count q
      | Counters ((On_player _ | On_source _), q) -> check_value ~signed:true ~label q
      | Deal_damage_each { players; objects; amount } ->
        if Option.is_none players && Option.is_none objects then add_error (label ^ " needs a recipient");
        count amount
      | Move_object (From_graveyard_up_to (_, max)) ->
        if max < 1 || not (Poly.equal position `Spell)
        then add_error (label ^ " requires an up-to limit on a spell")
      | Move_object (From_graveyard _ | Reanimate _ | Exile_card _) -> ()
      | Move_object (Source ((`Graveyard | `Stack), `Sacrifice)) ->
        add_error (label ^ " cannot sacrifice a card in a graveyard")
      | Move_object (Exile_top (_, `Count q)) -> count q
      | Move_object (Exile_top (_, `Until _) | Permanent _ | Bounce _ | Tuck _ | Flicker _ | Source _ | Linked _ | Event_permanent _ | Random_card _ | Open_attraction) -> ()
      | Move_matching { from_zone = `Graveyards _ | `Previous_cards; destination = Destroy _ | Sacrifice; _ } ->
        add_error (label ^ " cannot destroy or sacrifice cards in graveyards")
      | Move_matching { from_zone = `Battlefield; _ } | Move_matching { destination = Exile | Hand; _ } ->
        ()
      | Choose_cards { min; max; from_zone; destination; filter; decline; _ } ->
        if Poly.equal from_zone `Wishboard && not (Poly.equal destination `Hand)
        then add_error (label ^ " a wish must reveal a card and put it into hand");
        if (Poly.equal destination `Discard && not (Poly.equal from_zone `Hand))
           || (Poly.equal destination `Sacrifice && not (Poly.equal from_zone `Battlefield))
        then add_error (label ^ " needs a legal source zone for discard or sacrifice");
        if Option.is_some decline && (min <> 0 || not (Option.equal Int.equal max (Some 1)))
        then add_error (label ^ ".Choose_cards decline label requires min=0 and max=1");
        if Poly.equal destination `Battlefield && includes_spell_type filter
        then add_error (label ^ ".Choose_cards cannot put Instant or Sorcery cards onto the Battlefield");
        check_nonneg ~label min;
        Option.iter max ~f:(fun n -> check_range ~label ~lo:min ~hi:max_bound n);
        if Poly.equal from_zone `Battlefield && Poly.equal destination `Battlefield
        then add_error (label ^ " permanent is already on the battlefield")
      | Sacrifice_choice { count = q; _ } -> count q
      (* Counter payments are a prompt to the affected caster and a token's targeted
         recipient is bound at announcement. *)
      | Counter_spell { unless_pay; _ } -> Option.iter unless_pay ~f:count
      | Create_token { tokens; count = q; _ } ->
        (match tokens with
         | `Legendary token -> check_token_spec ~label:(label ^ ".token") token
         | `Investigate -> ()
         | `Batch tokens ->
           if List.is_empty tokens then add_error (label ^ " requires a token");
           check_len ~label ~max:max_bound tokens;
           List.iter tokens ~f:(check_token_spec ~label:(label ^ ".token")));
        count q
      | Create_copy { base_pt; copy; who; tapped; _ } ->
        (match copy with
         | `Onto_others _ when tapped || not (Dsl.Recipient.equal_player who Controller)
           -> add_error (label ^ " a continuous copy does not create a token")
         | `Onto_others _ | `Source | `Attacking_other_opponents | #Target_spec.permanent
           -> ());
        Option.iter base_pt ~f:(fun (p, t) ->
          check_signed_pt ~label p;
          check_signed_pt ~label t)
      | Search_library { filter; to_zone; count; _ } ->
        check_nonneg ~label:(label ^ ".Search_library.count") count;
        (match to_zone with
         | Battlefield | Hand | Library | Graveyard | Exile -> ()
         | Stack | Command | Outside_game | Junkyard | Attraction_deck | Wishboard ->
           add_error
             (sprintf "%s.Search_library has unsupported to_zone %s" label (Zone.to_string to_zone)));
        if Zone.equal to_zone Battlefield && includes_spell_type filter
        then add_error (label ^ ".Search_library cannot put Instant or Sorcery cards onto the Battlefield")
      | Exile_impulse {count=q;_} -> count q
      | Extra (`Land_plays count) -> check_nonneg ~label count
      | Set_status { target; up_to; action } ->
        (match action with
         | `Phase_until_visit n -> check_pos ~label n
         | `Gain_level
         | `Prepare
         | `Unprepare
         | `Tap
         | `Untap
         | `Choose_tap_state
         | `Remove_from_combat_and_untap -> ());
        objects target;
        Option.iter up_to ~f:(fun n ->
          check_nonneg ~label n;
          match action with
          | `Tap | `Untap | `Prepare | `Unprepare | `Remove_from_combat_and_untap -> ()
          | `Gain_level | `Phase_until_visit _ | `Choose_tap_state ->
            add_error (label ^ " cannot limit this status action with up_to"))
      | Apply_continuous { target; mods; duration } ->
        (match duration with
         | Until_end_of_turn_or_roll n -> check_pos ~label n
         | While_source_on_battlefield
         | Until_end_of_turn
         | Until_controllers_next_turn
         | Permanent_indefinite -> ());
        objects target;
        check_mods ~label ~continuous:false mods
      | Change_control { control; on_change; _ } ->
        (match control with
         | Take _ | Pass_right -> ()
         | Exchange_between _ ->
           if not (Poly.equal position `Spell || Poly.equal position `Activation) || Option.is_some on_change
           then add_error (label ^ " exchange requires a spell or activated ability without on_change")
         | Exchange _ ->
           if (not (Poly.equal position `Spell)) || Option.is_some on_change
           then add_error (label ^ " exchange requires a top-level spell without on_change");
           add_auto_pick "Change_control.recipient"
         | Give (obj, _) ->
           (match obj, position with
            | `Self, _ | #Target_spec.permanent, (`Spell | `Activation | `Activation_part) -> ()
            | #Target_spec.permanent, (`Nested | `Single_mode | `Trigger) ->
              add_error (label ^ " giving another permanent requires a spell or activation announcement"));
           add_auto_pick "Change_control.recipient");
        (match on_change with
         | None -> ()
         | Some (`Resolve sub | `Trigger (_, sub)) -> nested ~label:(label ^ ".on_change") sub)
      | Copy_spell { count = q; _ } -> count q
      | Cast_now { cost; from_zone; put_lands; _ } ->
        if (Poly.equal from_zone `Copies_of_previous
            || Poly.equal from_zone `Copies_of_linked)
           && not (Cr_mana_cost.equal cost Cr_mana_cost.zero)
        then add_error (label ^ " card copies require a free cast");
        if put_lands && not (Poly.equal from_zone `Reveal_top)
        then add_error (label ^ " putting a land directly requires a revealed top card");
        check_mana_cost ~label cost;
        if cost.x_count <> 0 then add_error (label ^ " requires a fixed alternative cost")
      | Randomize (`Die sides) -> check_pos ~label sides
      | Player_rule `Ring_tempts -> ()
      | Player_rule (`Max_hand_size (limit, _)) ->
        Option.iter limit ~f:(check_nonneg ~label)
      | Look_at look ->
        (match look with
         | Scry n | Surveil n -> check_nonneg ~label n
         | Hand _ | Top_card _ -> ()
         | Reveal_for_battlefield { count = n; _ } -> count n
         | Reorder_top { count; _ } -> check_nonneg ~label count
         | Choose_from_top { look; take; _ } ->
           check_nonneg ~label look;
           check_range ~label ~lo:0 ~hi:look take))
  in
  let check_body ?(position = `Nested) ~label (body : Dsl.Effect.t) =
    match body with
    | Core core -> check_core ~position ~label ~depth:0 core
    | Special _ -> add_error (label ^ " uses a built-in-only effect")
  in
  Option.iter def.mana_cost_override ~f:(check_mana_cost ~label:"mana_cost_override");
  check_len ~label:"extra_keywords" ~max:16 def.extra_keywords;
  List.iter def.extra_keywords ~f:(check_keyword ~label:"extra_keywords");
  check_body ~label:"spell" ~position:`Spell (Dsl.Spell.body def.spell);
  (match def.faces with
   | Single | Transforming _ -> ()
   | Modal_land side ->
     if String.is_empty (String.strip side.name) then add_error "Missing land face name"
   | Disguisable { turn_up_cost; when_turned_up } ->
     check_mana_cost ~label:"turn_up_cost" turn_up_cost;
     Option.iter when_turned_up ~f:(fun (_, body) -> check_body ~label:"when_turned_up" body)
   | Split { other; _ } | Modal_spell other | Adventure other | Prepare other ->
     check_mana_cost ~label:"other.mana_cost" other.mana_cost;
     check_len ~label:"other.activated" ~max:16 other.activated;
     check_len ~label:"other.extra_keywords" ~max:16 other.extra_keywords;
     List.iter other.extra_keywords ~f:(check_keyword ~label:"other.extra_keywords");
     check_body ~label:"other.spell" ~position:`Spell (Dsl.Spell.body other.spell));
  let extra_costs = Option.value_map (Dsl.Face_def.back_spell def.faces) ~default:[]
      ~f:(fun spell -> spell.additional_costs) in
  List.iter (def.additional_costs @ extra_costs) ~f:(function
    | Sacrifice_for_reduction { generic; _ } -> check_pos ~label:"sacrifice_for_reduction" generic
    | Pay_life_or_discard { life } ->
      check_pos ~label:"Pay_life_or_discard.life" life;
      add_auto_pick "Pay_life_or_discard"
    | Kicker cost -> check_mana_cost ~label:"Kicker" cost
    | Offspring cost -> check_mana_cost ~label:"Offspring" cost
    | Pay_x_life | Discard_card | Retrace_discard_land -> ());
  List.iter def.alt_costs ~f:(function
    | Overload { cost; body } ->
      check_mana_cost ~label:"overload.cost" cost;
      check_body ~label:"overload.body" ~position:`Spell (Dsl.Untargeted_effect.body body)
    | Flashback cost -> check_mana_cost ~label:"flashback" cost
    | Suspend { time; cost; _ } ->
      check_pos ~label:"suspend.time" time;
      check_mana_cost ~label:"suspend.cost" cost;
      if cost.x_count > 0 then add_error "Suspend requires a fixed special action cost"
    | Foretell cost -> check_mana_cost ~label:"foretell" cost
    | Warp cost -> check_mana_cost ~label:"warp" cost
    | Free_if_commander | Disguise _ | Bolas_citadel_life | Without_paying_mana_cost | For_mana _ -> ());
  Option.iter def.cycling ~f:(check_mana_cost ~label:"cycling");
  Option.iter def.channel ~f:(fun (cost, body) ->
    check_mana_cost ~label:"channel.cost" cost;
    check_body ~label:"channel.body" body);
  let def = Dsl.Card_def.with_spell_subtypes def in
  (* Mana abilities *)
  check_len ~label:"mana_abilities" ~max:8 def.mana_abilities;
  List.iteri def.mana_abilities ~f:(fun i ma ->
    let label = sprintf "mana_abilities[%d]" i in
    match ma with
    | (Vivi_power_mana | Forbidden_orchard | River_of_tears | Spire_of_industry) as forbidden ->
      add_error
        (sprintf
           "%s uses card-specific hardcoded Mana_ability_spec %s"
           label
           (Sexp.to_string (Dsl.Mana_ability_spec.sexp_of_t forbidden)))
    | Commander_color_scry n -> check_pos ~label n
    | Counted (_, amount) -> check_value ~label amount
    | Restricted _ -> ()
    | Colorless { amount; self_damage } ->
      check_pos ~label:(label ^ ".amount") amount;
      check_nonneg ~label:(label ^ ".self_damage") self_damage
    | Colored_amount { colors = _; amount; any_color = _; life_cost; sacrifice_self = _ } ->
      check_pos ~label:(label ^ ".amount") amount;
      check_nonneg ~label:(label ^ ".life_cost") life_cost
    | Produce_colors { colors; all; activation_generic } ->
      if List.is_empty colors then add_error (label ^ " needs at least one color");
      check_nonneg ~label:(label ^ ".activation_generic") activation_generic;
      if activation_generic > 0 && activation_generic < (if all then List.length colors else 1)
      then add_error (label ^ " use a Signet for net-positive conversions")
    | Chosen_color
    | Colors_among _
    | Simple_colors _
    | Pain _
    | Horizon _
    | Fixed_pair _
    | Signet _
    | Filter _
    | Command_tower
    | Exotic_orchard
    | Any_color
    | Verge _
    | Tainted _
    | Treasure_sac -> ());
  (* Triggers *)
  check_len ~label:"triggers" ~max:16 def.triggers;
  List.iteri def.triggers ~f:(fun i tr ->
    let label = sprintf "triggers[%d]" i in
    (match tr.condition with
     | Always
     | Controller_gained_three_life
     | Opp_lost_at_least_2_life_this_turn
     | Self_is_untapped
     | Self_power_below_mana_spent
     | Controller_gained_life
     | Controller_gained_and_lost_life
     | Controller_controls_four_or_more_artifacts
     | Enabled _ | Check _ | Controller_controls_power_four_or_more -> ()
     | Controllers_turn | Controller_attacked | Controller_cast_creature_and_noncreature
     | Greater_power_or_toughness | Affected_player_controls_more_lands | Chosen_mode _ -> ()
     | Controller_sacrificed (_, n) -> check_pos ~label n
     | Self_has_at_least_counters (_, n) | Self_has_fewer_than_counters (_, n) ->
       check_nonneg ~label:(label ^ ".condition.count") n);
    (match tr.optional_payment with
     | Some (Controller_may_pay_life_to_resolve q) -> check_value ~label q
     | None -> ()
     | Some (Controller_may_pay_mana_to_resolve cost) ->
       check_mana_cost ~label:(label ^ ".optional_payment") cost;
       if cost.x_count <> 0 then add_error (label ^ ": variable trigger payments are unsupported")
     | Some (Affected_player_may_pay_to_prevent n | Affected_player_may_pay_life_to_prevent n) ->
       check_nonneg ~label:(label ^ ".optional_payment") n);
    check_body ~position:`Trigger ~label:(label ^ ".body") tr.body);
  (* Activated abilities *)
  check_len ~label:"activated" ~max:16 def.activated;
  let is_zero_cost (c : Dsl.Activation_cost.t) =
    Cr_mana_cost.equal c.mana Cr_mana_cost.zero
    && (not c.tap_self)
    && (not c.untap_self)
    && Option.is_none c.crew
    && Option.is_none c.tap_attached
    && Option.is_none c.tap_matching
    && (not c.sacrifice_self)
    && c.sacrifice_artifacts = 0
    && c.sacrifice_nonlands = 0
    && c.sacrifice_creatures = 0
    && c.pay_life = 0
    && (not c.pay_commander_colors_life)
    && (not c.discard_card)
    && c.exile_gy_cards = 0
    && Option.is_none c.remove_counters
    && Option.is_none c.sacrifice_matching
    && Option.is_none c.sacrifice_token_named
  in
  iter_activations def ~f:(fun ~label ab ->
    if not (Zone.equal ab.from_zone Battlefield)
    then
      add_error
        (sprintf
           "%s has unsupported from_zone %s (only Battlefield is supported)"
           label
           (Zone.to_string ab.from_zone));
    check_mana_cost ~label:(label ^ ".cost.mana") ab.cost.mana;
    check_nonneg ~label:(label ^ ".cost.add_loyalty") ab.cost.add_loyalty;
    Option.iter ab.cost.crew ~f:(check_pos ~label:(label ^ ".cost.crew"));
    if ab.cost.untap_self && ab.cost.tap_self then add_error (label ^ " cannot both tap and untap");
    check_nonneg ~label:(label ^ ".cost.sacrifice_artifacts") ab.cost.sacrifice_artifacts;
    check_nonneg ~label:(label ^ ".cost.sacrifice_nonlands") ab.cost.sacrifice_nonlands;
    check_nonneg ~label:(label ^ ".cost.sacrifice_creatures") ab.cost.sacrifice_creatures;
    check_nonneg ~label:(label ^ ".cost.pay_life") ab.cost.pay_life;
    check_nonneg ~label:(label ^ ".cost.exile_gy_cards") ab.cost.exile_gy_cards;
    Option.iter ab.cost.remove_counters ~f:(fun (_, n) ->
      check_pos ~label:(label ^ ".cost.remove_counters") n);
    Option.iter ab.cost.sacrifice_matching ~f:(fun s ->
      match s.count with
      | `Fixed n -> check_pos ~label n
      | `X ->
        if not ab.cost.tap_self && not ab.once_per_turn && Cr_mana_cost.equal ab.cost.mana Cr_mana_cost.zero
        then add_error (label ^ ".cost allows unlimited zero sacrifices");
        if ab.cost.discard_card || ab.cost.exile_gy_cards > 0
        then add_error (label ^ ".cost combines sacrifice X and another card choice"));
    let sacrifice_kinds =
      List.count
        [ ab.cost.sacrifice_artifacts > 0
        ; ab.cost.sacrifice_creatures > 0
        ; ab.cost.sacrifice_nonlands > 0
        ; Option.is_some ab.cost.sacrifice_token_named
        ; Option.is_some ab.cost.sacrifice_matching
        ]
        ~f:Fn.id
    in
    if sacrifice_kinds > 1 then add_error (label ^ ".cost combines unsupported sacrifice categories");
    let card_choices =
      sacrifice_kinds + Bool.to_int ab.cost.discard_card + Bool.to_int (ab.cost.exile_gy_cards > 0)
    in
    let separate_prompt =
      Option.is_some (Dsl.Effect.recipient_choice ab.body)
      ||
      match ab.body with
      | Core (Add_mana { mana = Chosen_player _; _ }) -> true
      | Core _ | Special _ -> false
    in
    let prompts =
      Bool.to_int separate_prompt
      + Bool.to_int (Option.is_some ab.cost.crew)
      + Bool.to_int (Option.is_some ab.cost.tap_matching)
      + Bool.to_int (Option.is_some ab.cost.tap_attached)
      + Bool.to_int (card_choices > 0)
    in
    if prompts > 1 then add_error (label ^ ".cost combines incompatible choice prompts");
    if ab.cost.mana.x_count > 0 && card_choices > 0
    then add_error (label ^ ".cost combines X and a card payment choice");
    (* A single payment group, including multi-card sacrifices, is
       selected explicitly by the controller. Payment order across
       different groups is still fixed. *)
    if card_choices + Bool.to_int ab.cost.sacrifice_self > 1
    then add_auto_pick "activated.cost.payment_order (fixed order, cards chosen from their starting zones)";
    if is_zero_cost ab.cost && not ab.once_per_turn
    then add_error (sprintf "%s is a repeatable zero-cost activated ability (infinite loop risk)" label);
    check_body ~position:`Activation ~label:(label ^ ".body") ab.body);
  (* Statics *)
  check_len ~label:"statics" ~max:16 def.statics;
  List.iteri def.statics ~f:(fun i st ->
    let label = sprintf "statics[%d]" i in
    match st with
    | Special _ -> add_error (label ^ " uses a built-in-only static ability")
    | Continuous_grant { mods; _ } -> check_mods ~label ~continuous:true mods
    | Activation_cost_modifier { reduction; minimum; _ } ->
      check_value ~label reduction;
      check_nonneg ~label minimum
    | Replace_tokens { subtypes; instead } ->
      if List.is_empty subtypes || List.is_empty instead then add_error (label ^ " requires token types and replacements");
      check_len ~label ~max:max_bound instead;
      List.iter instead ~f:(check_token_spec ~label)
    | Cost_modifier { delta; _ } -> check_value ~signed:true ~label delta
    | Attack_tax { amount; _ } | Channel_reduction amount -> check_value ~label amount
    | Entry (Choose choices) ->
      check_len ~label ~max:max_bound choices;
      if List.is_empty choices then add_error (label ^ " requires at least one choice")
    | Max_hand_size { limit; _ } -> Option.iter limit ~f:(check_nonneg ~label)
    | Additional_land_drops n | Entry (Counters (_, Const n)) -> check_nonneg ~label n
    | Entry (Counters (_, q)) -> check_value ~label q
    | Replace (`Additional_copies n)
    | Replace (`Exchange_base_pt n)
    | Entry (Roll_base_pt n) -> check_pos ~label n
    | Replace (`Reroll cost) ->
      check_mana_cost ~label cost;
      if cost.x_count > 0 then add_error (label ^ " requires a fixed reroll cost")
    | Saga_chapters chapters ->
      check_len ~label ~max:max_bound chapters;
      if List.is_empty chapters then add_error (label ^ " requires at least one chapter");
      List.iteri chapters ~f:(fun i chapter ->
        check_core ~label:(sprintf "%s.chapter[%d]" label i) ~depth:0 ~position:`Trigger chapter)
    | Grant_cast_keyword { keyword = `Casualty n; _ } -> check_nonneg ~label:(label ^ ".Casualty") n
    | Grant_cast_keyword _
    | Look_at_library_top _
    | Entry (Tapped _ | Untapped _ | Prepared)
    | Additional_spell_triggers _ | Mana_rule _ | Opening_hand_battlefield
    | Play_from_top _
    | Cant_be_countered _
    | Untap_on_others_steps _
    | Combat_requirement _
    | Sacrifice_when_unattached
    | Extra_modes_with_commander
    | Replace (`Double_life_gain | `Ignore_lowest)
    | Skip_opp_extra_turns
    | Doesnt_untap_in_untap_step
    | Replace_graveyard_with_exile -> ()
    | Entry Under_opponent_control -> add_auto_pick "Static_def.Enters_under_opp_control");
  match List.rev !errors with
  | _ :: _ as errs -> Error errs
  | [] ->
    (* Mechanical honesty enforcement *)
    let unique_auto_picks = List.dedup_and_sort !auto_pick_reasons ~compare:String.compare in
    let sanitized_def =
      if Dsl.Coverage_tier.is_full def.coverage && not (List.is_empty unique_auto_picks)
      then (
        let note = sprintf "auto-picked choice(s): %s" (String.concat ~sep:", " unique_auto_picks) in
        add_warning
          (sprintf
             "Restricted authoring lint downgraded coverage from Full to Partial (%s); \
              built-in card definitions with bespoke prompts are verified via engine tests"
             note);
        { def with coverage = Partial note })
      else def
    in
    Ok (sanitized_def, List.rev !warnings)
;;

let lint_card_def ~oracle def =
  check_both_faces ~oracle def ~check:lint_face ~combine:(fun (front, warnings) (back, other_warnings) ->
    let coverage =
      match front.coverage, back.coverage with
      | Full, Partial reason -> Dsl.Coverage_tier.Partial ("reverse face: " ^ reason)
      | (Full | Fallback | Partial _), (Full | Fallback | Partial _) -> front.coverage
    in
    { front with coverage }, warnings @ List.map other_warnings ~f:(fun w -> "reverse face: " ^ w))
;;

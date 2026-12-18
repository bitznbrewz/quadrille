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
  ; recipients : Dsl.Trigger_event.recipients
  }

let unbound = { has_x = false; has_amount = false; recipients = Neither }

let check_player ~error scope (relation : Player_rel.t) =
  match relation with
  | Any | You | Opponent | Owner | Active_player | Dealt_damage_this_turn -> ()
  | Seat _ -> error "cannot reference a runtime seat"
  | Affected_player ->
    (match scope.recipients with
     | Affected_player | Damaged_creature -> ()
     | Neither | Damageable -> error "requires an affected player")
;;

let check_filter ~error scope =
  let rec visit depth (filter : Object_filter.t) =
    if depth > max_sequence_depth then error "exceeds maximum object filter depth"
    else
      match filter with
      | Any | Self | Attached_to_source | Paired_with_source | In_zone _
      | Has_type _ | Has_subtype _ | Has_basic_land_type _ | Has_color _
      | Colorless | Monocolored | Legendary | Basic | Token | Historic
      | Planeswalker | Permanent | Tapped | Attacking | Dealt_damage_this_turn
      | Has_keyword _ -> ()
      | Controlled_by who | Owned_by who -> check_player ~error scope who
      | Specific _ | Resolved_group _ -> error "cannot reference runtime object identities"
      | Not child -> visit (depth + 1) child
      | And children | Or children ->
        if List.is_empty children || List.length children > max_bound
        then error "invalid number of filter operands";
        List.iter children ~f:(visit (depth + 1))
      | Power (_, qty) | Mana_value (_, qty) ->
        (match qty with
         | Const _ | Controller_life | Controller_hand_size | Controller_graveyard_size
         | Source_counters _ | Opponent_noncombat_damage_this_turn | Attacking_creature_count -> ()
         | Count_objects child -> visit (depth + 1) child
         | X -> if not scope.has_x then error "uses X without an X cost"
         | Trigger_amount -> if not scope.has_amount then error "requires a trigger amount")
  in
  visit 0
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
  | `Single_target_stack_item -> ()
;;

let check_event ~error (event : Dsl.Trigger_event.t) =
  let has_amount =
    match event with
    | Cast_spell _ | Leaves_battlefield _ | Life_change _ | Deals_damage _ -> true
    | Enters_battlefield _ | Dies _ | Draw_card _ | Counter_added _ | Attacks _
    | Step_begins _ | Untaps _ | Lose_control _ | Graveyard_move _ | Tapped_for_mana _
    | Final_chapter _ -> false
  in
  let scope = { unbound with has_amount } in
  let player = check_player ~error scope in
  let check = check_filter ~error scope in
  let positive n = if n < 1 then error "requires a positive event count" in
  (match event with
   | Enters_battlefield { controller; filter; _ } -> player controller; check filter
   | Leaves_battlefield f | Dies f | Counter_added f | Untaps f | Lose_control f
   | Tapped_for_mana f -> check f
   | Cast_spell { caster; filter; nth_this_turn; include_copies; _ } ->
     player caster;
     check_filter ~error { scope with has_x = true } filter;
     Option.iter nth_this_turn ~f:positive;
     if include_copies && Option.is_some nth_this_turn
     then error "spell copies do not count as casts"
   | Draw_card (who, nth) -> player who; Option.iter nth ~f:positive
   | Life_change (who, _) | Step_begins (_, who) | Final_chapter who -> player who
   | Deals_damage { pattern; exact_amount; _ } ->
     Option.iter exact_amount ~f:positive;
     (match pattern with
      | To_creature f -> check f
      | From_source (source, target) ->
        check source;
        (match target with
         | Any_recipient -> ()
         | Creature f -> check f
         | Player who | Affected who -> player who))
   | Attacks { attacker; player = who; minimum; first_time; defending } ->
     player who;
     positive minimum;
     Option.iter defending ~f:player;
     Option.iter attacker ~f:check;
     if first_time && Option.is_none attacker then error "first_time requires an attacker"
   | Graveyard_move (_, who, filter) -> player who; check filter);
  { scope with recipients = Dsl.Trigger_event.recipients event }
;;

let iter_activations (def : Dsl.Card_def.t) ~f =
  let visit label = List.iteri ~f:(fun i ab -> f ~label:(sprintf "%s[%d]" label i) ab) in
  visit "activated" def.activated;
  Option.iter (Dsl.Face_def.back_spell def.faces) ~f:(fun side ->
    visit "other.activated" side.activated)
;;

let validate_bindings ~(oracle : Card.Oracle_card.t) (def : Dsl.Card_def.t) =
  let errors = ref [] in
  let add_error message = errors := message :: !errors in
  let error label message = add_error (label ^ " " ^ message) in
  let check_requirements ~scope ~label body =
    (match Dsl.Effect.target_result body with
     | Error reason -> add_error (label ^ ": " ^ reason)
     | Ok _ -> ());
    List.iter (Dsl.Effect.requirements body) ~f:(function
      | Chosen spec -> check_target ~error:(error label) scope spec
      | X -> if not scope.has_x then error label "uses X without an X cost"
      | Affected_player -> check_player ~error:(error label) scope Affected_player
      | Event_subject domain ->
        (match scope.recipients, domain with
         | Damaged_creature, (`Permanent | `Damageable)
         | Damageable, `Damageable -> ()
         | (Damaged_creature | Damageable), `Stack_item
         | Damageable, `Permanent
         | (Affected_player | Neither), _ ->
           error label "requires a compatible event subject"))
  in
  let check_body
    ?(scope = unbound)
    ?(allow_modal = false)
    ?(ability = false)
    ~has_x
    ~label
    body
    =
    let rec visit ~depth ~allow_modal ~label (body : Dsl.Effect.t) =
      if depth > max_sequence_depth then
        add_error (sprintf "%s exceeds maximum nesting depth (%d)" label max_sequence_depth)
      else (
        let nested = visit ~depth:(depth + 1) ~allow_modal:false in
        match body with
        | Up_to_one_target sub ->
          if not ability || depth > 0
          then add_error (label ^ ".Up_to_one_target must be the body of an ability");
          if not (Dsl.Effect.has_chosen_target sub)
          then add_error (label ^ ".Up_to_one_target requires a chosen target");
          nested ~label:(label ^ ".Up_to_one_target") sub
        | May sub -> nested ~label:(label ^ ".May") sub
        | Sequence children ->
          (match Dsl.Effect.target_result body with
           | Error reason -> add_error (label ^ ": " ^ reason)
           | Ok _ -> ());
          List.iteri children ~f:(fun i -> nested ~label:(sprintf "%s[%d]" label i))
        | Modal { modes; min_choices; max_choices; _ } ->
          let count = List.length modes in
          if count = 0 then add_error (label ^ ".Modal must have at least one mode")
          else if min_choices < 1 || max_choices < min_choices || max_choices > count then
            add_error (sprintf "%s.Modal invalid choice bounds (min=%d, max=%d, modes=%d)"
              label min_choices max_choices count);
          let targeted = List.count modes ~f:(fun (_, mode) -> Dsl.Effect.has_chosen_target mode) in
          if targeted > 0 && not allow_modal then
            add_error (label ^ ".Modal must announce targets on a top-level spell");
          if targeted > 1 && max_choices > 1 then
            add_error (label ^ ".Modal cannot combine separately targeted modes");
          List.iteri modes ~f:(fun i (_, mode) ->
            nested ~label:(sprintf "%s.Modal[%d]" label i) mode)
        | leaf -> check_requirements ~scope:{ scope with has_x } ~label leaf)
    in
    visit ~depth:0 ~allow_modal ~label body
  in
  let printed_x = Option.exists def.mana_cost_override ~f:(fun cost -> cost.x_count > 0) in
  let life_x = List.mem def.additional_costs Pay_x_life ~equal:Dsl.Additional_cost.equal in
  let has_x = printed_x || life_x in
  let check_spell ~label ~has_x (card : Card.Oracle_card.t) ~subtypes spell =
    let enchantment = List.mem card.types Enchantment ~equal:Card.Card_type.equal in
    let aura =
      List.mem subtypes Subtype.Aura ~equal:Subtype.equal
      || (enchantment && List.exists (String.split_lines card.oracle_text) ~f:(fun line ->
        String.is_prefix (String.lowercase (String.strip line)) ~prefix:"enchant "))
    in
    match spell with
    | Dsl.Spell.Permanent_aura { enchant } ->
      check_target ~error:(error label) unbound (enchant :> Target_spec.chosen);
      if not (enchantment && aura) then add_error (label ^ " requires an Aura enchantment")
    | Resolve body ->
      if aura then add_error (label ^ " Aura requires an enchant target");
      if Card.Oracle_card.is_permanent card && not (Dsl.Effect.equal body Nop)
      then add_error "permanent card must use triggers/activated/statics instead of a spell body";
      check_body ~has_x ~label ~allow_modal:true body
  in
  let permanent = Card.Oracle_card.is_permanent oracle in
  let creature = Card.Oracle_card.is_creature oracle in
  check_spell ~label:"spell" ~has_x oracle ~subtypes:def.subtypes def.spell;
  (match def.faces with
   | Single | Modal_land _ -> ()
   | Disguisable { when_turned_up; _ } ->
     if not creature then add_error "Disguise requires a creature";
     Option.iter when_turned_up ~f:(fun (_, body) ->
       check_body ~ability:true ~has_x:false ~label:"when_turned_up" body)
   | Split { other; _ } | Modal_spell other ->
     let face, _ = List.last_exn (Dsl.Card_def.cast_faces def oracle) in
     if String.is_empty (String.strip other.name) then add_error "Missing second face name";
     if Card.Oracle_card.is_land face.oracle then add_error "Use a land face for a back land";
     if Card.Oracle_card.is_creature face.oracle
        && (Option.is_none other.power || Option.is_none other.toughness)
     then add_error "Second creature face needs printed power and toughness";
     (match def.faces with
      | Split _ when Card.Oracle_card.is_permanent face.oracle || permanent ->
        add_error "Split halves must be instants or sorceries"
      | Split _ | Modal_spell _ | Single | Disguisable _ | Modal_land _ -> ());
     check_spell ~label:"other.spell" ~has_x:(other.mana_cost.x_count > 0) face.oracle
       ~subtypes:other.subtypes other.spell);
  let check_distinct ~label tags =
    if List.contains_dup tags ~compare:String.compare
    then add_error (label ^ " contains duplicate costs")
  in
  List.map def.additional_costs ~f:(function
    | Pay_life_or_discard _ -> "Pay_life_or_discard"
    | Offspring _ ->
      if not creature then add_error "Offspring requires a creature";
      "Offspring"
    | Pay_x_life -> "Pay_x_life"
    | Retrace_discard_land ->
      add_error "Retrace discard is added only when using retrace";
      "Retrace_discard_land")
  |> check_distinct ~label:"additional_costs";
  List.map def.alt_costs ~f:(function
    | Overload { cost; body } ->
      if permanent then add_error "permanent card cannot have overload";
      check_body ~has_x:(has_x || cost.x_count > 0) ~label:"overload.body"
        (Dsl.Untargeted_effect.body body);
      "Overload"
    | Flashback _ ->
      if permanent then add_error "permanent card cannot have flashback";
      "Flashback"
    | Warp _ ->
      if not permanent then add_error "Warp requires a permanent";
      "Warp"
    | Free_if_commander -> "Free_if_commander"
    | Disguise _ | Bolas_citadel_life | Without_paying_mana_cost ->
      add_error "The selected face or casting permission must supply this alternative cost";
      "permission")
  |> check_distinct ~label:"alt_costs";
  Option.iter def.channel ~f:(fun (cost, body) ->
    check_body ~ability:true ~has_x:(cost.x_count > 0) ~label:"channel.body" body);
  iter_activations def ~f:(fun ~label ab ->
    Option.iter ab.cost.sacrifice_matching ~f:(check_filter ~error:(error label) unbound);
    check_body ~ability:true ~has_x:(ab.cost.mana.x_count > 0) ~label:(label ^ ".body") ab.body);
  List.iteri def.triggers ~f:(fun i tr ->
    let label = sprintf "triggers[%d]" i in
    let scope = check_event ~error:(error label) tr.event in
    let needs_affected =
      Dsl.Trigger_condition.equal tr.condition Affected_player_controls_more_lands
      || match tr.optional_payment with
         | Some (Affected_player_may_pay_to_prevent _) -> true
         | None | Some (Controller_may_pay_to_resolve _ | Controller_may_pay_hybrid_to_resolve _) -> false
    in
    if needs_affected then check_player ~error:(error label) scope Affected_player;
    check_body ~ability:true ~has_x:false ~scope ~label:(label ^ ".body") tr.body);
  match List.rev !errors with [] -> Ok () | errors -> Error errors
;;

let lint_card_def ~(oracle : Card.Oracle_card.t) (def : Dsl.Card_def.t)
  : (Dsl.Card_def.t * string list, string list) Result.t
  =
  let errors = ref [] in
  (match validate_bindings ~oracle def with
   | Ok () -> ()
   | Error problems -> errors := List.rev problems);
  let warnings = ref [] in
  let auto_pick_reasons = ref [] in
  let add_error msg = errors := msg :: !errors in
  let add_warning msg = warnings := msg :: !warnings in
  let add_auto_pick reason = auto_pick_reasons := reason :: !auto_pick_reasons in
  let check_range ~label ~lo ~hi v =
    if v < lo || v > hi
    then add_error (sprintf "%s out of bounds (%d; expected %d..%d)" label v lo hi)
  in
  let check_nonneg ~label v = check_range ~label ~lo:0 ~hi:max_bound v in
  let check_pos ~label v = check_range ~label ~lo:1 ~hi:max_bound v in
  let check_signed_pt ~label v = check_range ~label ~lo:(-max_bound) ~hi:max_bound v in
  let check_len ~label ~max xs =
    let n = List.length xs in
    if n > max
    then add_error (sprintf "%s length exceeds maximum (%d; expected <= %d)" label n max)
  in
  (* 1. Sexp round-trip equality *)
  (match
     Result.try_with (fun () -> Dsl.Card_def.t_of_sexp (Dsl.Card_def.sexp_of_t def))
   with
   | Error exn ->
     add_error (sprintf "Card_def Sexp round-trip raised: %s" (Exn.to_string exn))
   | Ok rt ->
     if not (Dsl.Card_def.equal def rt)
     then add_error "Card_def failed Sexp round-trip equality");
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
  then
    add_error
      (sprintf "Card_def name %S does not match oracle name %S" def.name oracle.name);
  let check_mana_cost ~label (mc : Cr_mana_cost.t) =
    check_nonneg ~label:(label ^ ".generic") mc.generic;
    check_nonneg ~label:(label ^ ".colorless") mc.colorless;
    check_range ~label:(label ^ ".x_count") ~lo:0 ~hi:3 mc.x_count;
    check_nonneg ~label:(label ^ ".colored.length") (List.length mc.colored);
    check_nonneg ~label:(label ^ ".phyrexian.length") (List.length mc.phyrexian);
    check_nonneg ~label:(label ^ ".hybrid.length") (List.length mc.hybrid)
  in
  let check_keyword ~label = function
    | Cr_keyword.Ward n -> check_nonneg ~label:(label ^ ".Ward") n
    | Cr_keyword.Delve -> add_auto_pick "keyword.Delve"
    | Cr_keyword.Retrace -> add_auto_pick "keyword.Retrace"
    | Cr_keyword.Soulbond -> add_auto_pick "keyword.Soulbond"
    | Cr_keyword.Storm ->
      if Dsl.Effect.has_chosen_target (Dsl.Spell.body def.spell)
      then add_auto_pick "keyword.Storm (targeted)"
    | Flying | First_strike | Double_strike | Deathtouch | Trample | Lifelink
    | Vigilance | Haste | Reach | Flash | Indestructible | Shroud | Attack_haste
    | Hexproof | Hexproof_from_instants | Menace | Defender | Cant_be_blocked
    | Prowess | Extort | Affinity_for_artifacts | Improvise | Convoke
    | Changeling | Crew_power_plus_two -> ()
  in
  let check_token_spec ~label (tok : Dsl.Token_spec.t) =
    if String.is_empty (String.strip tok.name)
    then add_error (sprintf "%s.name must not be empty" label);
    Option.iter tok.power ~f:(check_nonneg ~label:(label ^ ".power"));
    Option.iter tok.toughness ~f:(check_nonneg ~label:(label ^ ".toughness"));
    List.iter tok.keywords ~f:(check_keyword ~label:(label ^ ".keywords"));
    List.iter tok.abilities ~f:(function
      | Treasure_mana | Food_life | Artifact_count_bonus -> ()
      | Free_equip_with_bonus (power, toughness, keywords) ->
        check_signed_pt ~label:(label ^ ".bonus.power") power;
        check_signed_pt ~label:(label ^ ".bonus.toughness") toughness;
        List.iter keywords ~f:(check_keyword ~label:(label ^ ".bonus.keywords")))
  in
  let check_target_spec (spec : Target_spec.chosen) =
    match spec with
    | `Gy_card _ -> add_auto_pick "graveyard card"
    | `Own_gy_card Any | `Gy_permanent _ -> ()
    | `Own_gy_card _ | `Own_gy_permanent _ -> add_auto_pick "own graveyard card"
    | #Target_spec.player | #Target_spec.bounce | `Damageable _ | `Single_target_stack_item -> ()
  in
  let rec check_effect ~depth ~allow_modal ~label (eff : Dsl.Effect.t) =
    if depth > max_sequence_depth
    then
      add_error (sprintf "%s exceeds maximum nesting depth (%d)" label max_sequence_depth)
    else (
      List.iter (Dsl.Effect.requirements eff) ~f:(function
        | Chosen spec -> check_target_spec spec
        | Affected_player | Event_subject _ | X -> ());
      match eff with
      | Nop
      | Require_target _
      | Draw_x
      | Gain_life_x
      | Prevent_combat_damage_this_turn
      | Gain_experience
      | Each_player_sacrifices_creature
      | Put_creatures_from_hand
      | Each_player_draws_x
      | Exile_target _
      | Exile_target_and_gain_power_life
      | Bounce_target _
      | Tuck_target_to_library _
      | Board_wipe_creatures _
      | Board_exile_by_type _
      | Return_controlled_land
      | Bounce_attackers
      | Mana_geyser
      | Board_bounce_nonland _
      | Each_opp_mills_hand_size
      | Untap_self
      | Untap_all_own_nonlands
      | Target_cant_be_blocked_eot _
      | Target_cant_block_eot _
      | Reclaim_owned_permanent
      | Exile_target_gy _
      | Exile_each_opp_gy
      | Make_target_artifact_eot _
      | Equip_self_to_target
      | Reconfigure_toggle
      | Return_self_from_gy_to_hand
      | Deal_damage_x_to_target _
      | Flicker_target _
      | Sacrifice_self
      | Destroy_target _ -> ()
      | Grant_keywords_own_creatures_eot kws -> List.iter kws ~f:(check_keyword ~label)
      | Grant_self_keyword_eot kw -> check_keyword ~label kw
      | Exile_target_and_fetch_basic -> add_auto_pick "Exile_target_and_fetch_basic"
      | Return_gy_instant_or_sorcery_to_top ->
        add_auto_pick "Return_gy_instant_or_sorcery_to_top"
      | Exile_target_gy_card _ -> add_auto_pick "Exile_target_gy_card"
      | Donate_target_to_opponent -> add_auto_pick "Donate_target_to_opponent"
      | Top_reorder -> add_auto_pick "Top_reorder"
      | Top_draw_and_tuck -> add_auto_pick "Top_draw_and_tuck"
      | Exchange_control_targets _ -> add_auto_pick "Exchange_control_targets"
      | Up_to_one_target sub ->
        check_effect ~depth:(depth + 1) ~allow_modal:false
          ~label:(label ^ ".Up_to_one_target") sub
      | May sub ->
        check_effect ~depth:(depth + 1) ~allow_modal:false
          ~label:(label ^ ".May") sub
      | Sequence effs ->
        List.iteri effs ~f:(fun i sub ->
          check_effect
            ~depth:(depth + 1)
            ~allow_modal:false
            ~label:(sprintf "%s[%d]" label i)
            sub)
      | Draw n -> check_nonneg ~label:(label ^ ".Draw") n
      | Additional_land_drops_this_turn n ->
        check_nonneg ~label:(label ^ ".Additional_land_drops_this_turn") n
      | Each_player_draws n -> check_nonneg ~label:(label ^ ".Each_player_draws") n
      | Target_player_draws (_, n) -> check_nonneg ~label:(label ^ ".Target_player_draws") n
      | Gain_life n -> check_nonneg ~label:(label ^ ".Gain_life") n
      | Lose_life n -> check_nonneg ~label:(label ^ ".Lose_life") n
      | Target_player_loses_life (_, n) ->
        check_nonneg ~label:(label ^ ".Target_player_loses_life") n
      | Affected_player_draws n -> check_nonneg ~label:(label ^ ".Affected_player_draws") n
      | Deal_damage_to_event_subject n -> check_nonneg ~label:(label ^ ".Deal_damage_to_event_subject") n
      | Affected_player_loses_life n ->
        check_nonneg ~label:(label ^ ".Affected_player_loses_life") n
      | Each_opp_loses_life n -> check_nonneg ~label:(label ^ ".Each_opp_loses_life") n
      | Each_player_takes_damage n ->
        check_nonneg ~label:(label ^ ".Each_player_takes_damage") n
      | Drain_each_opponent n -> check_nonneg ~label:(label ^ ".Drain_each_opponent") n
      | Drain_affected_player n ->
        check_nonneg ~label:(label ^ ".Drain_affected_player") n
      | Deal_damage_to_affected_player n ->
        check_nonneg ~label:(label ^ ".Deal_damage_to_affected_player") n
      | Deal_damage_to_target (_, n) ->
        check_nonneg ~label:(label ^ ".Deal_damage_to_target") n
      | Deal_damage_each_opponent n ->
        check_nonneg ~label:(label ^ ".Deal_damage_each_opponent") n
      | Deal_damage_each_opp_and_creatures n ->
        check_nonneg ~label:(label ^ ".Deal_damage_each_opp_and_creatures") n
      | Deal_damage_each_opp_creatures_and_planeswalkers n ->
        check_nonneg ~label:(label ^ ".Deal_damage_each_opp_creatures_and_planeswalkers") n
      | Deal_damage_each_creature n ->
        check_nonneg ~label:(label ^ ".Deal_damage_each_creature") n
      | Deal_damage_each_opp_creature n ->
        check_nonneg ~label:(label ^ ".Deal_damage_each_opp_creature") n
      | Destroy_target_and_give_token (_, tok) ->
        check_token_spec ~label:(label ^ ".token") tok
      | Exile_target_and_give_token (_, tok) -> check_token_spec ~label:(label ^ ".token") tok
      | Counter_target_spell { unless_pay; give_tokens; arcane_denial = _; _ } ->
        Option.iter unless_pay ~f:(fun n ->
          check_nonneg ~label:(label ^ ".unless_pay") n;
          add_auto_pick "Counter_target_spell.unless_pay");
        Option.iter give_tokens ~f:(fun (tok, cnt) ->
          check_token_spec ~label:(label ^ ".give_tokens.token") tok;
          check_nonneg ~label:(label ^ ".give_tokens.count") cnt)
      | Create_tokens { token; count; recipient } ->
        check_token_spec ~label:(label ^ ".token") token;
        check_nonneg ~label:(label ^ ".count") count;
        (match recipient with
         | `Controller -> ()
         | #Target_spec.player -> add_auto_pick "Create_tokens.recipient")
      | Create_x_tokens tok -> check_token_spec ~label:(label ^ ".token") tok
      | Scry n ->
        check_nonneg ~label:(label ^ ".Scry") n;
        add_auto_pick "Scry"
      | Surveil n ->
        check_nonneg ~label:(label ^ ".Surveil") n;
        add_auto_pick "Surveil"
      | Mill_self n -> check_nonneg ~label:(label ^ ".Mill_self") n
      | Mill_target_player (_, n) -> check_nonneg ~label:(label ^ ".Mill_target_player") n
      | Discard_self n ->
        check_nonneg ~label:(label ^ ".Discard_self") n
      | Loot { draw; discard } ->
        check_nonneg ~label:(label ^ ".Loot.draw") draw;
        check_nonneg ~label:(label ^ ".Loot.discard") discard
      | Untap_lands n ->
        check_nonneg ~label:(label ^ ".Untap_lands") n;
        if n > 0 then add_auto_pick "Untap_lands"
      | Add_mana (_, n) -> check_nonneg ~label:(label ^ ".Add_mana") n
      | Add_persistent_red n -> check_nonneg ~label:(label ^ ".Add_persistent_red") n
      | Add_counters_self (_, n) -> check_nonneg ~label:(label ^ ".Add_counters_self") n
      | Add_counters_target (_, _, n) ->
        check_nonneg ~label:(label ^ ".Add_counters_target") n
      | Pump_self_eot (p, t) ->
        check_signed_pt ~label:(label ^ ".Pump_self_eot.power") p;
        check_signed_pt ~label:(label ^ ".Pump_self_eot.toughness") t
      | Pump_target_eot (_, p, t) ->
        check_signed_pt ~label:(label ^ ".Pump_target_eot.power") p;
        check_signed_pt ~label:(label ^ ".Pump_target_eot.toughness") t
      | Pump_all_own_creatures { power; toughness; permanent_counters = _ } ->
        check_signed_pt ~label:(label ^ ".Pump_all_own_creatures.power") power;
        check_signed_pt ~label:(label ^ ".Pump_all_own_creatures.toughness") toughness
      | Search_land_to_battlefield _ -> ()
      | Search_basic_to_hand (_, n) ->
        check_nonneg ~label:(label ^ ".Search_basic_to_hand") n;
        add_auto_pick "Search_basic_to_hand"
      | Search_artifact_to_hand { max_mv; exact_mv = _ } ->
        check_nonneg ~label:(label ^ ".Search_artifact_to_hand.max_mv") max_mv;
        add_auto_pick "Search_artifact_to_hand"
      | Search_nonlegendary_to_gy -> add_auto_pick "Search_nonlegendary_to_gy"
      | Return_gy_card_to_hand _ -> add_auto_pick "Return_gy_card_to_hand"
      | Reanimate_gy_card _ -> add_auto_pick "Reanimate_gy_card"
      | Board_wipe_by_types
          { types = _; exile = _; opp_only = _; exclude_self = _; max_mv } ->
        Option.iter max_mv ~f:(check_nonneg ~label:(label ^ ".max_mv"))
      | Search_library
          { card_types
          ; basic_only = _
          ; land_subtypes = _
          ; to_zone
          ; to_top = _
          ; tapped = _
          ; count
          } ->
        check_nonneg ~label:(label ^ ".Search_library.count") count;
        (match to_zone with
         | Battlefield | Hand | Library | Graveyard | Exile -> ()
         | Stack | Command | Outside_game ->
           add_error
             (sprintf
                "%s.Search_library has unsupported to_zone %s (expected Battlefield, \
                 Hand, Library, Graveyard, or Exile)"
                label
                (Zone.to_string to_zone)));
        if Zone.equal to_zone Battlefield
           && List.exists card_types ~f:(function
             | Card.Card_type.Instant | Sorcery -> true
             | _ -> false)
        then
          add_error
            (sprintf
               "%s.Search_library cannot put Instant or Sorcery cards onto the \
                Battlefield (CR 304.4 / 307.4)"
               label)
      | Each_opp_discards n ->
        check_nonneg ~label:(label ^ ".Each_opp_discards") n
      | Target_player_discards (_, n) ->
        check_nonneg ~label:(label ^ ".Target_player_discards") n
      | Wheel { each_player = _; draw } ->
        check_nonneg ~label:(label ^ ".Wheel.draw") draw
      | Each_opp_sacrifices_creature _ -> add_auto_pick "Each_opp_sacrifices_creature"
      | Impulse_exile { count; until_next_turn = _ } ->
        check_nonneg ~label:(label ^ ".Impulse_exile.count") count
      | Modal { modes; _ } ->
        if not allow_modal then add_auto_pick "non_top_level_Modal (modes chosen during resolution)";
        if Dsl.Effect.has_chosen_target eff then add_auto_pick "targeted_Modal";
        List.iteri modes ~f:(fun i (_, mode_eff) ->
          check_effect ~depth:(depth + 1) ~allow_modal:false
            ~label:(sprintf "%s.Modal[%d]" label i) mode_eff)
      (* Card-specific hardcoded Effect constructors forbidden in runtime-compiled defs *)
      | ( Brainstorm
        | Ponder
        | Thirst_for_knowledge
        | Expressive_iteration
        | Dig_through_time
        | Valakut_awakening
        | Sea_gate_restoration
        | Toxic_deluge
        | Chaos_warp
        | Gifts_ungiven
        | Aetherflux_beam
        | Reins_of_power
        | Mystic_forge_exile_top
        | Grasp_of_fate_etb
        | Golbez_end_step
        | Aurelia_attack
        | Battle_cry
        | Assemble_the_legion
        | Hour_of_reckoning
        | Heroic_intervention
        | Meren_end_step
        | Overwhelming_stampede
        | Craterhoof_etb
        | End_raze_etb
        | Goreclaw_attack
        | Astarion_end_step
        | Zedruu_upkeep
        | Wound_reflection_end_step
        | Lunar_convocation_end_step
        | Prevent_opponents_life_gain
        | Witch_of_the_moors_end_step
        | Haliya_end_step
        | Bolas_citadel_drain
        | Children_of_korlis_gain
        | Tainted_sigil_gain
        | Wedding_ring_etb
        | Descent_into_avernus_upkeep
        | Black_market_connections
        | Approach_of_the_second_sun
        | Teferis_protection
        | Clever_concealment
        | Dawns_truce
        | Exsanguinate
        | Fevered_visions_end_step
        | Debt_to_the_deathless
        | Batwing_brume
        | Promise_of_loyalty
        | Minds_aglow
        | Starfall_invocation
        | Gray_merchant_drain
        | Revival
        | Urza_spin
        | Reckoner_bankbuster_draw
        | Tezzeret_plus_two
        | Pendant_of_prosperity_activate
        | Kwain_activate
        | Loran_activate
        | Sokrates_activate
        | Nelly_borca_attack
        | Niv_mizzet_pay_life_draw
        | Emry_allow_cast_gy_artifact
        | Torrential_gearhulk_etb
        | Donate_self_to_right_and_roll_d4_treasures
        | Look_at_hand
        | Exile_all_gy
        | Toad_win
        | Repercussion_damage
        | Revenge
        | Warp_exile
        | Offspring_token
        | Sorin_transform
        | Sorin_food
        | Sorin_damage
        | Sorin_steal
        | Brotherhood
        | Redirect
        | Turn_face_up
        | Denial_draw
        | Schedule_locust
        | Map_land
        | Oath_land
        | Yes_man_reward
        | Yes_man_soldiers
        | Jeska_mana
        | Sacrifice_planeswalker
        | Grant_menace _
        | Divide_two_damage _
        | Waker_choose_card
        | Tap_artifact_for_blue
        | Tap_other_for_colorless
        | Tap_creature_for_color
        | Give_colorless
        | Return_land_to_hand
        | Untap_enchanted
        | Tap_enchanted_to_untap
        | Withdraw_attacker
        | Animate_fumarole
        | Switch_power_toughness
        | Mantle_pump
        | Optional_equipment_draw
        | Nahiri_soldier
        | Nahiri_equipment
        | Nahiri_blade
        | Transform_heliod
        | Transform_urabrask
        | Great_work_damage
        | Great_work_final
        | Tezzeret_ultimate
        | Vivi_add_mana
        | Each_player_loots
        | Bauble_peek
        | Counter_event_source _
        | Pump_event_subject_eot _
        | Draw_with_affected_player
        | Radiation _
        | Falcon_give _
        | Crew _
        | Sacrifice_former_wearer _
        | Activate_donation (_, _)
        | Choose_loot _
        | Soulbond_pair _
        | Deathmark _
        | Grasp_selected _ ) as forbidden ->
        add_error
          (sprintf
             "%s uses card-specific hardcoded Effect constructor %s"
             label
             (Sexp.to_string (Dsl.Effect.sexp_of_t forbidden))))
  in
  (* Top-level Card_def fields *)
  Option.iter def.mana_cost_override ~f:(check_mana_cost ~label:"mana_cost_override");
  check_len ~label:"extra_keywords" ~max:16 def.extra_keywords;
  List.iter def.extra_keywords ~f:(check_keyword ~label:"extra_keywords");
  let check_body ?(allow_modal = false) ~label body =
    check_effect ~allow_modal ~label ~depth:0 body
  in
  check_body ~label:"spell" ~allow_modal:true (Dsl.Spell.body def.spell);
  (match def.faces with
   | Single -> ()
   | Modal_land side ->
     if String.is_empty (String.strip side.name) then add_error "Missing land face name"
   | Disguisable { turn_up_cost; when_turned_up } ->
     check_mana_cost ~label:"turn_up_cost" turn_up_cost;
     Option.iter when_turned_up ~f:(fun (_, body) -> check_body ~label:"when_turned_up" body)
   | Split { other; _ } | Modal_spell other ->
     check_mana_cost ~label:"other.mana_cost" other.mana_cost;
     check_len ~label:"other.activated" ~max:16 other.activated;
     check_len ~label:"other.extra_keywords" ~max:16 other.extra_keywords;
     List.iter other.extra_keywords ~f:(check_keyword ~label:"other.extra_keywords");
     check_body ~label:"other.spell" ~allow_modal:true (Dsl.Spell.body other.spell));
  List.iter def.additional_costs ~f:(function
    | Pay_life_or_discard { life } ->
      check_pos ~label:"Pay_life_or_discard.life" life;
      add_auto_pick "Pay_life_or_discard"
    | Offspring cost -> check_mana_cost ~label:"Offspring" cost
    | Pay_x_life | Retrace_discard_land -> ());
  List.iter def.alt_costs ~f:(function
    | Overload { cost; body } ->
      check_mana_cost ~label:"overload.cost" cost;
      check_body ~label:"overload.body" ~allow_modal:true (Dsl.Untargeted_effect.body body)
    | Flashback cost -> check_mana_cost ~label:"flashback" cost
    | Warp cost -> check_mana_cost ~label:"warp" cost
    | Free_if_commander | Disguise _ | Bolas_citadel_life | Without_paying_mana_cost -> ());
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
    | ( Vivi_power_mana
      | Forbidden_orchard
      | River_of_tears
      | Spire_of_industry ) as forbidden ->
      add_error
        (sprintf
           "%s uses card-specific hardcoded Mana_ability_spec %s"
           label
           (Sexp.to_string (Dsl.Mana_ability_spec.sexp_of_t forbidden)))
    | Colorless { amount; self_damage } ->
      check_pos ~label:(label ^ ".amount") amount;
      check_nonneg ~label:(label ^ ".self_damage") self_damage
    | Colored_amount { colors = _; amount; any_color = _; life_cost; sacrifice_self = _ }
      ->
      check_pos ~label:(label ^ ".amount") amount;
      check_nonneg ~label:(label ^ ".life_cost") life_cost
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
     | Always | Controller_gained_three_life | Opp_lost_at_least_2_life_this_turn
     | Self_is_untapped | Self_power_below_mana_spent | Controller_gained_life
     | Controller_gained_and_lost_life | Controller_controls_four_or_more_artifacts
     | Controller_controls_power_four_or_more -> ()
     | Affected_player_controls_more_lands -> ()
     | Self_has_at_least_counters (_, n) | Self_has_fewer_than_counters (_, n) ->
       check_nonneg ~label:(label ^ ".condition.count") n);
    (match tr.optional_payment with
     | None | Some (Controller_may_pay_hybrid_to_resolve _) -> ()
     | Some (Affected_player_may_pay_to_prevent n | Controller_may_pay_to_resolve n) ->
       check_nonneg ~label:(label ^ ".optional_payment") n);
    check_body ~label:(label ^ ".body") tr.body);
  (* Activated abilities *)
  check_len ~label:"activated" ~max:16 def.activated;
  let is_zero_cost (c : Dsl.Activation_cost.t) =
    Cr_mana_cost.equal c.mana Cr_mana_cost.zero
    && (not c.tap_self)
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
    check_nonneg ~label:(label ^ ".cost.sacrifice_artifacts") ab.cost.sacrifice_artifacts;
    check_nonneg ~label:(label ^ ".cost.sacrifice_nonlands") ab.cost.sacrifice_nonlands;
    check_nonneg ~label:(label ^ ".cost.sacrifice_creatures") ab.cost.sacrifice_creatures;
    check_nonneg ~label:(label ^ ".cost.pay_life") ab.cost.pay_life;
    check_nonneg ~label:(label ^ ".cost.exile_gy_cards") ab.cost.exile_gy_cards;
    Option.iter ab.cost.remove_counters ~f:(fun (_, n) ->
      check_pos ~label:(label ^ ".cost.remove_counters") n);
    let sacrifice_kinds =
      List.count
        [ ab.cost.sacrifice_artifacts > 0; ab.cost.sacrifice_creatures > 0
        ; ab.cost.sacrifice_nonlands > 0; Option.is_some ab.cost.sacrifice_token_named
        ; Option.is_some ab.cost.sacrifice_matching ]
        ~f:Fn.id
    in
    if sacrifice_kinds > 1 then
      add_error (label ^ ".cost combines unsupported sacrifice categories");
    let card_choices =
      sacrifice_kinds + Bool.to_int ab.cost.discard_card + Bool.to_int (ab.cost.exile_gy_cards > 0)
    in
    if ab.cost.mana.x_count > 0 && card_choices > 0
    then add_error (label ^ ".cost combines X and a card payment choice");
    if card_choices + Bool.to_int ab.cost.sacrifice_self > 1
    then add_auto_pick "activated.cost.payment_order (fixed order, cards chosen from their starting zones)"
    else (
      if ab.cost.discard_card then add_auto_pick "activated.cost.discard_card";
      if ab.cost.exile_gy_cards > 0 then add_auto_pick "activated.cost.exile_gy_cards";
      if ab.cost.sacrifice_artifacts > 0
      then add_auto_pick "activated.cost.sacrifice_artifacts";
      if ab.cost.sacrifice_nonlands > 0
      then add_auto_pick "activated.cost.sacrifice_nonlands";
      if ab.cost.sacrifice_creatures > 0
      then add_auto_pick "activated.cost.sacrifice_creatures";
      if Option.is_some ab.cost.sacrifice_matching
      then add_auto_pick "activated.cost.sacrifice_matching";
      if Option.is_some ab.cost.sacrifice_token_named
      then add_auto_pick "activated.cost.sacrifice_token_named");
    if is_zero_cost ab.cost && not ab.once_per_turn
    then
      add_error
        (sprintf
           "%s is a repeatable zero-cost activated ability (infinite loop risk)"
           label);
    check_body ~label:(label ^ ".body") ab.body);
  (* Statics *)
  check_len ~label:"statics" ~max:16 def.statics;
  List.iteri def.statics ~f:(fun i st ->
    let label = sprintf "statics[%d]" i in
    match st with
    | ( Liesa_commander_life_tax
      | Krrik_phyrexian_black
      | Deaths_shadow_pt
      | Elenda_life_pt
      | Master_of_etherium_cda_and_lord
      | Psychosis_crawler_cda
      | Storm_kiln_artist_power
      | Waker_of_waves_debuff
      | Razorkin_first_strike_your_turn
      | Sokrates_hexproof_untapped
      | Victory_chimes_untap
      | Urza_artifacts_tap_for_blue
      | Darksteel_mutation_aura
      | Imprisoned_in_the_moon_aura
      | Mirror_turn_draw_and_life
      | Prevent_damage_and_donate
      | Grant_attached_untap_pump
      | Paired_damage_draw
      | Opponent_combat_draw
      | Choose_faction_on_entry
      | Saga_chapters _
      | Boast_twice ) as forbidden ->
      add_error
        (sprintf
           "%s uses card-specific hardcoded Static_def %s"
           label
           (Sexp.to_string (Dsl.Static_def.sexp_of_t forbidden)))
    | Opponent_spell_tax n -> check_nonneg ~label:(label ^ ".Opponent_spell_tax") n
    | Uncounterable_creatures min_power ->
      Option.iter min_power ~f:(check_nonneg ~label:(label ^ ".Uncounterable_creatures"))
    | Cost_reduction_power_four_or_more n ->
      check_nonneg ~label:(label ^ ".Cost_reduction_power_four_or_more") n
    | Channel_reduction filter -> check_filter ~error:(fun s -> add_error (label ^ " " ^ s)) unbound filter
    | Must_block | No_max_hand_size_for_all | Grant_flash | Reduce_by_opponents_draws
    | Metalcraft_free_equip | Sacrifice_when_unattached | Extra_modes_with_commander
    | Artifact_count_bonus
    | Must_attack | Cant_block | Cant_be_countered | Cost_reduction_creature_count
    | Cost_reduction_own_power -> ()
    | Attack_tax_fixed n -> check_nonneg ~label:(label ^ ".Attack_tax_fixed") n
    | Cost_reduction_instants_sorceries n ->
      check_nonneg ~label:(label ^ ".Cost_reduction_instants_sorceries") n
    | Cost_reduction_white n -> check_nonneg ~label:(label ^ ".Cost_reduction_white") n
    | Cost_reduction { card_types = _; colors = _; amount } ->
      check_nonneg ~label:(label ^ ".Cost_reduction.amount") amount
    | Additional_land_drops n -> check_nonneg ~label:(label ^ ".Additional_land_drops") n
    | Enters_with_counters (_, n) ->
      check_nonneg ~label:(label ^ ".Enters_with_counters") n
    | Lord_buff { power; toughness; keywords; other_only = _; subtype = _; opp_only = _ }
      ->
      check_signed_pt ~label:(label ^ ".Lord_buff.power") power;
      check_signed_pt ~label:(label ^ ".Lord_buff.toughness") toughness;
      check_len ~label:(label ^ ".Lord_buff.keywords") ~max:16 keywords;
      List.iter keywords ~f:(check_keyword ~label:(label ^ ".Lord_buff.keywords"))
    | Attached_modify_pt (p, t) ->
      check_signed_pt ~label:(label ^ ".Attached_modify_pt.power") p;
      check_signed_pt ~label:(label ^ ".Attached_modify_pt.toughness") t
    | Equipment_grant_keywords kws ->
      check_len ~label:(label ^ ".Equipment_grant_keywords") ~max:16 kws;
      List.iter kws ~f:(check_keyword ~label:(label ^ ".Equipment_grant_keywords"))
    | Equipment_bonus (p, t) ->
      check_signed_pt ~label:(label ^ ".Equipment_bonus.power") p;
      check_signed_pt ~label:(label ^ ".Equipment_bonus.toughness") t
    | Attack_tax_per_enchantment
    | No_max_hand_size
    | Max_hand_size_twenty
    | Play_from_top_life
    | Play_from_top_when_attached
    | Play_artifacts_colorless_from_top
    | Cost_reduction_attacking_creatures
    | Cost_reduction_opp_noncombat_damage
    | Cost_reduction_noncreature_artifacts_mv
    | Grant_affinity_to_creatures
    | Grant_improvise_to_nonartifacts
    | Grant_flash_to_artifacts_colorless
    | Unwinding_clock
    | Double_own_life_gain
    | Opps_creatures_enter_tapped
    | Opps_artifacts_creatures_enter_tapped
    | Skip_opp_extra_turns
    | Doesnt_untap_in_untap_step
    | Blood_moon_nonbasics_mountains
    | Urborg_all_lands_swamps
    | Humility_all_creatures_1_1
    | Dress_down_remove_abilities
    | Rest_in_peace_exile_gy -> ()
    | Enters_under_opp_control -> add_auto_pick "Static_def.Enters_under_opp_control");
  match List.rev !errors with
  | _ :: _ as errs -> Error errs
  | [] ->
    (* Mechanical honesty enforcement *)
    let unique_auto_picks =
      List.dedup_and_sort !auto_pick_reasons ~compare:String.compare
    in
    let sanitized_def =
      if Dsl.Coverage_tier.is_full def.coverage && not (List.is_empty unique_auto_picks)
      then (
        let note =
          sprintf "auto-picked choice(s): %s" (String.concat ~sep:", " unique_auto_picks)
        in
        add_warning (sprintf "Downgraded coverage from Full to Partial (%s)" note);
        { def with coverage = Partial note })
      else def
    in
    Ok (sanitized_def, List.rev !warnings)
;;

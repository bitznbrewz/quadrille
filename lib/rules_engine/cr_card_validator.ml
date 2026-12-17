open! Core
open Quadrille_protocol
open Cr_types
module Dsl = Cr_card_dsl

let max_bound = 20
let max_sequence_depth = 8

let lint_card_def ~(oracle : Card.Oracle_card.t) (def : Dsl.Card_def.t)
  : (Dsl.Card_def.t * string list, string list) Result.t
  =
  let errors = ref [] in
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
      if not (Target_spec.equal def.spell_target No_target)
      then add_auto_pick "keyword.Storm (targeted)"
    | _ -> ()
  in
  let check_token_spec ~label (tok : Dsl.Token_spec.t) =
    if String.is_empty (String.strip tok.name)
    then add_error (sprintf "%s.name must not be empty" label);
    Option.iter tok.power ~f:(check_nonneg ~label:(label ^ ".power"));
    Option.iter tok.toughness ~f:(check_nonneg ~label:(label ^ ".toughness"));
    List.iter tok.keywords ~f:(check_keyword ~label:(label ^ ".keywords"))
  in
  let check_target_spec (spec : Target_spec.t) =
    match spec with
    | Target_gy_card -> add_auto_pick "Target_gy_card"
    | Target_own_gy_creature -> add_auto_pick "Target_own_gy_creature"
    | Target_own_gy_artifact -> add_auto_pick "Target_own_gy_artifact"
    | Target_own_gy_instant_or_sorcery -> add_auto_pick "Target_own_gy_instant_or_sorcery"
    | Target_own_gy_enchantment -> add_auto_pick "Target_own_gy_enchantment"
    | _ -> ()
  in
  let rec check_effect ~(target : Target_spec.t) ~depth ~allow_modal ~label (eff : Dsl.Effect.t) =
    if depth > max_sequence_depth
    then
      add_error (sprintf "%s exceeds maximum nesting depth (%d)" label max_sequence_depth)
    else (
      match eff with
      | Nop
      | Draw_x
      | Gain_life_x
      | Prevent_combat_damage_this_turn
      | Gain_experience
      | Each_player_sacrifices_creature
      | Put_creatures_from_hand
      | Each_player_draws_x
      | Exile_target
      | Exile_target_and_gain_power_life
      | Bounce_target
      | Tuck_target_to_library
      | Board_wipe_creatures _
      | Board_exile_by_type _
      | Return_controlled_land
      | Bounce_attackers
      | Mana_geyser
      | Board_bounce_nonland _
      | Each_opp_mills_hand_size
      | Untap_self
      | Untap_all_own_nonlands
      | Grant_keywords_own_creatures_eot _
      | Grant_self_keyword_eot _
      | Target_cant_be_blocked_eot
      | Target_cant_block_eot
      | Reclaim_owned_permanent
      | Exile_target_gy
      | Exile_each_opp_gy
      | Make_target_artifact_eot
      | Equip_self_to_target
      | Reconfigure_toggle
      | Return_self_from_gy_to_hand
      | Deal_damage_x_to_target
      | Flicker_target
      | Sacrifice_self
      | Destroy_target _ ->
        (match eff with
         | Grant_keywords_own_creatures_eot kws -> List.iter kws ~f:(check_keyword ~label)
         | Grant_self_keyword_eot kw -> check_keyword ~label kw
         | _ -> ())
      | Exile_target_and_fetch_basic -> add_auto_pick "Exile_target_and_fetch_basic"
      | Return_gy_instant_or_sorcery_to_top ->
        add_auto_pick "Return_gy_instant_or_sorcery_to_top"
      | Exile_target_gy_card -> add_auto_pick "Exile_target_gy_card"
      | Donate_target_to_opponent -> add_auto_pick "Donate_target_to_opponent"
      | Top_reorder -> add_auto_pick "Top_reorder"
      | Top_draw_and_tuck -> add_auto_pick "Top_draw_and_tuck"
      | Exchange_control_targets -> add_auto_pick "Exchange_control_targets"
      | Sequence effs ->
        List.iteri effs ~f:(fun i sub ->
          check_effect ~target
            ~depth:(depth + 1)
            ~allow_modal:false
            ~label:(sprintf "%s[%d]" label i)
            sub)
      | Draw n -> check_nonneg ~label:(label ^ ".Draw") n
      | Additional_land_drops_this_turn n ->
        check_nonneg ~label:(label ^ ".Additional_land_drops_this_turn") n
      | Each_player_draws n -> check_nonneg ~label:(label ^ ".Each_player_draws") n
      | Target_player_draws n -> check_nonneg ~label:(label ^ ".Target_player_draws") n
      | Gain_life n -> check_nonneg ~label:(label ^ ".Gain_life") n
      | Lose_life n -> check_nonneg ~label:(label ^ ".Lose_life") n
      | Target_player_loses_life n ->
        check_nonneg ~label:(label ^ ".Target_player_loses_life") n
      | Target_opp_loses_life n ->
        check_nonneg ~label:(label ^ ".Target_opp_loses_life") n
      | Each_opp_loses_life n -> check_nonneg ~label:(label ^ ".Each_opp_loses_life") n
      | Each_player_takes_damage n ->
        check_nonneg ~label:(label ^ ".Each_player_takes_damage") n
      | Drain_each_opponent n -> check_nonneg ~label:(label ^ ".Drain_each_opponent") n
      | Drain_affected_player n ->
        check_nonneg ~label:(label ^ ".Drain_affected_player") n
      | Deal_damage_to_affected_player n ->
        check_nonneg ~label:(label ^ ".Deal_damage_to_affected_player") n
      | Deal_damage_to_target n ->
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
      | Destroy_target_and_give_token tok ->
        check_token_spec ~label:(label ^ ".token") tok
      | Exile_target_and_give_token tok -> check_token_spec ~label:(label ^ ".token") tok
      | Counter_target_spell { unless_pay; give_tokens; arcane_denial = _ } ->
        Option.iter unless_pay ~f:(fun n ->
          check_nonneg ~label:(label ^ ".unless_pay") n;
          add_auto_pick "Counter_target_spell.unless_pay");
        Option.iter give_tokens ~f:(fun (tok, cnt) ->
          check_token_spec ~label:(label ^ ".give_tokens.token") tok;
          check_nonneg ~label:(label ^ ".give_tokens.count") cnt)
      | Create_tokens { token; count; for_opponent } ->
        check_token_spec ~label:(label ^ ".token") token;
        check_nonneg ~label:(label ^ ".count") count;
        if for_opponent then add_auto_pick "Create_tokens.for_opponent"
      | Create_x_tokens tok -> check_token_spec ~label:(label ^ ".token") tok
      | Scry n ->
        check_nonneg ~label:(label ^ ".Scry") n;
        add_auto_pick "Scry"
      | Surveil n ->
        check_nonneg ~label:(label ^ ".Surveil") n;
        add_auto_pick "Surveil"
      | Mill_self n -> check_nonneg ~label:(label ^ ".Mill_self") n
      | Mill_target_player n -> check_nonneg ~label:(label ^ ".Mill_target_player") n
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
      | Add_counters_target (_, n) ->
        check_nonneg ~label:(label ^ ".Add_counters_target") n
      | Pump_self_eot (p, t) ->
        check_signed_pt ~label:(label ^ ".Pump_self_eot.power") p;
        check_signed_pt ~label:(label ^ ".Pump_self_eot.toughness") t
      | Pump_target_eot (p, t) ->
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
      | Return_gy_card_to_hand spec ->
        check_target_spec spec;
        add_auto_pick "Return_gy_card_to_hand"
      | Reanimate_gy_card { spec; any_gy = _; tapped = _; lose_mv_life = _ } ->
        check_target_spec spec;
        add_auto_pick "Reanimate_gy_card"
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
      | Target_player_discards n ->
        check_nonneg ~label:(label ^ ".Target_player_discards") n;
        (match target with
         | Any_player | Opponent_player -> ()
         | _ -> add_error (label ^ ".Target_player_discards requires a player target"))
      | Wheel { each_player = _; draw } ->
        check_nonneg ~label:(label ^ ".Wheel.draw") draw
      | Each_opp_sacrifices_creature _ -> add_auto_pick "Each_opp_sacrifices_creature"
      | Impulse_exile { count; until_next_turn = _ } ->
        check_nonneg ~label:(label ^ ".Impulse_exile.count") count
      | Modal { header = _; min_choices; max_choices; modes } ->
        if not allow_modal then add_auto_pick "non_top_level_Modal";
        let n_modes = List.length modes in
        if n_modes = 0
        then add_error (sprintf "%s.Modal must have at least one mode" label)
        else (
          if min_choices < 1 || max_choices < min_choices || max_choices > n_modes
          then
            add_error
              (sprintf
                 "%s.Modal invalid choice bounds (min=%d, max=%d, modes=%d)"
                 label
                 min_choices
                 max_choices
                 n_modes);
          if List.exists modes ~f:(fun (_, mode_target, _) ->
               not (Target_spec.equal mode_target No_target))
          then add_auto_pick "targeted_Modal";
          List.iteri modes ~f:(fun i (_, mode_target, mode_eff) ->
            check_target_spec mode_target;
            check_effect ~target:mode_target
              ~depth:(depth + 1)
              ~allow_modal:false
              ~label:(sprintf "%s.Modal[%d]" label i)
              mode_eff))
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
        | Revival_revenge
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
        | Grant_menace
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
        | May _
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
  Option.iter def.additional_life_or_discard ~f:(fun n ->
    check_nonneg ~label:"additional_life_or_discard" n;
    add_auto_pick "additional_life_or_discard");
  Option.iter def.flashback ~f:(check_mana_cost ~label:"flashback");
  Option.iter def.cycling ~f:(check_mana_cost ~label:"cycling");
  Option.iter def.overload ~f:(fun (mc, eff) ->
    check_mana_cost ~label:"overload.cost" mc;
    check_effect ~target:No_target ~depth:0 ~allow_modal:false ~label:"overload.effect" eff);
  Option.iter def.channel ~f:(fun (mc, tgt, eff) ->
    check_mana_cost ~label:"channel.cost" mc;
    check_target_spec tgt;
    check_effect ~target:tgt ~depth:0 ~allow_modal:false ~label:"channel.effect" eff);
  Option.iter def.aura_target ~f:check_target_spec;
  check_target_spec def.spell_target;
  check_effect ~target:def.spell_target ~depth:0 ~allow_modal:true ~label:"spell_effect" def.spell_effect;
  (* Permanent vs non-permanent structural checks *)
  if Card.Oracle_card.is_permanent oracle
  then (
    if not (Dsl.Effect.equal def.spell_effect Nop)
    then
      add_error
        "permanent card must use triggers/activated/statics instead of spell_effect";
    if not (Target_spec.equal def.spell_target No_target)
    then
      add_error
        "permanent card must not set spell_target (use aura_target for Auras or \
         trigger/activated targets)";
    if Option.is_some def.flashback then add_error "permanent card cannot have flashback";
    if Option.is_some def.overload then add_error "permanent card cannot have overload");
  if Option.is_some def.aura_target
  then (
    let is_aura =
      List.mem oracle.types Card.Card_type.Enchantment ~equal:Card.Card_type.equal
      && (List.mem def.subtypes Subtype.Aura ~equal:Subtype.equal
          || String.is_substring
               (String.lowercase oracle.oracle_text)
               ~substring:"enchant ")
    in
    if not is_aura
    then
      add_error
        "aura_target may only be set on Aura enchantments (include Subtype.Aura in \
         subtypes)");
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
    (match tr.event with
     | On_self_tapped_for_mana ->
       add_error
         (sprintf
            "%s uses card-specific hardcoded Trigger_event On_self_tapped_for_mana"
            label)
     | _ -> ());
    (match tr.condition with
     | Always | Controller_gained_three_life | Opp_lost_at_least_2_life_this_turn
     | Self_is_untapped | Self_power_below_mana_spent | Controller_gained_life
     | Controller_gained_and_lost_life | Controller_controls_four_or_more_artifacts
     | Controller_controls_power_four_or_more | Affected_player_controls_more_lands -> ()
     | Self_has_at_least_counters (_, n) | Self_has_fewer_than_counters (_, n) ->
       check_nonneg ~label:(label ^ ".condition.count") n);
    (match tr.optional_payment with
     | None | Some (Controller_may_pay_hybrid_to_resolve _) -> ()
     | Some (Affected_player_may_pay_to_prevent n)
     | Some (Controller_may_pay_to_resolve n) ->
       check_nonneg ~label:(label ^ ".optional_payment") n);
    check_target_spec tr.target;
    check_effect ~target:tr.target ~depth:0 ~allow_modal:false ~label:(label ^ ".eff") tr.eff);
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
    && Option.is_none c.sacrifice_token_named
  in
  List.iteri def.activated ~f:(fun i ab ->
    let label = sprintf "activated[%d]" i in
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
      check_nonneg ~label:(label ^ ".cost.remove_counters") n);
    let sacrifice_kinds =
      List.count
        [ ab.cost.sacrifice_artifacts > 0; ab.cost.sacrifice_creatures > 0
        ; ab.cost.sacrifice_nonlands > 0; Option.is_some ab.cost.sacrifice_token_named ]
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
      if Option.is_some ab.cost.sacrifice_token_named
      then add_auto_pick "activated.cost.sacrifice_token_named");
    if is_zero_cost ab.cost && not ab.once_per_turn
    then
      add_error
        (sprintf
           "%s is a repeatable zero-cost activated ability (infinite loop risk)"
           label);
    check_target_spec ab.target;
    check_effect ~target:ab.target ~depth:0 ~allow_modal:false ~label:(label ^ ".eff") ab.eff);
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

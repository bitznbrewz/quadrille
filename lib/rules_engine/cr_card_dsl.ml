open! Core
open Quadrille_protocol
open Cr_types

module Coverage_tier = struct
  type t =
    | Full
    | Partial of string
    | Fallback
  [@@deriving sexp, compare, equal]

  let is_full = function
    | Full -> true
    | _ -> false
  ;;

  let is_partial = function
    | Partial _ -> true
    | _ -> false
  ;;

  let is_fallback = function
    | Fallback -> true
    | _ -> false
  ;;

  let to_string = function
    | Full -> "Full"
    | Partial note -> sprintf "Partial (%s)" note
    | Fallback -> "Fallback"
  ;;
end

module Token_spec = struct
  type t =
    { name : string
    ; types : Card.Card_type.t list
    ; subtypes : Subtype.t list
    ; colors : Card.Color.t list
    ; power : int option
    ; toughness : int option
    ; keywords : Cr_keyword.t list
    ; tapped : bool
    ; abilities : Token_ability.t list
    }
  [@@deriving sexp, compare, equal]

  (* CR 111.4. [name] is the final name. Unnamed tokens use the
     printed subtypes in order plus "Token". Named and copy tokens
     keep their specified names even when their types change. *)
  let treasure =
    { name = "Treasure Token"
    ; types = [ Artifact ]
    ; subtypes = [ Treasure ]
    ; colors = []
    ; power = None
    ; toughness = None
    ; keywords = []
    ; tapped = false
    ; abilities = [ Treasure_mana ]
    }
  ;;

  let food = { treasure with name = "Food Token"; subtypes = [ Food ]; abilities = [ Food_life ] }

  let stoneforged_blade =
    { treasure with name = "Stoneforged Blade"; subtypes = [ Equipment ]
    ; abilities = [ Free_equip_with_bonus (5, 5, [ Double_strike ]) ]
    ; keywords = [ Indestructible ] }
  ;;

  let bird_2_2 =
    { name = "Bird Token"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Bird" ]
    ; colors = [ U ]
    ; power = Some 2
    ; toughness = Some 2
    ; keywords = [ Flying ]
    ; tapped = false
    ; abilities = []
    }
  ;;

  let elephant_3_3 =
    { name = "Elephant Token"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Elephant" ]
    ; colors = [ G ]
    ; power = Some 3
    ; toughness = Some 3
    ; keywords = []
    ; tapped = false
    ; abilities = []
    }
  ;;

  let ape_3_3 =
    { name = "Ape Token"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Ape" ]
    ; colors = [ G ]
    ; power = Some 3
    ; toughness = Some 3
    ; keywords = []
    ; tapped = false
    ; abilities = []
    }
  ;;

  let elemental_4_4 =
    { name = "Elemental Token"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Elemental" ]
    ; colors = [ U; R ]
    ; power = Some 4
    ; toughness = Some 4
    ; keywords = []
    ; tapped = false
    ; abilities = []
    }
  ;;

  let spirit_1_1 =
    { name = "Spirit Token"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Spirit" ]
    ; colors = []
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = []
    ; tapped = false
    ; abilities = []
    }
  ;;

  let insect_1_1_haste =
    { name = "Insect Token"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Insect" ]
    ; colors = [ U; R ]
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = [ Flying; Haste ]
    ; tapped = false
    ; abilities = []
    }
  ;;

  let knight_2_2 =
    { name = "Knight Token"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Knight" ]
    ; colors = [ W ]
    ; power = Some 2
    ; toughness = Some 2
    ; keywords = []
    ; tapped = false
    ; abilities = []
    }
  ;;

  let soldier_1_1_tapped =
    { name = "Soldier Token"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Soldier" ]
    ; colors = [ W ]
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = []
    ; tapped = true
    ; abilities = []
    }
  ;;

  let bat_1_1_flying =
    { name = "Bat Token"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Bat" ]
    ; colors = [ B ]
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = [ Flying ]
    ; tapped = false
    ; abilities = []
    }
  ;;

  let shapeshifter_3_2 =
    { name = "Shapeshifter Token"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Shapeshifter" ]
    ; colors = []
    ; power = Some 3
    ; toughness = Some 2
    ; keywords = [ Changeling ]
    ; tapped = false
    ; abilities = []
    }
  ;;

  let thopter_1_1 =
    { name = "Thopter Token"
    ; types = [ Artifact; Creature ]
    ; subtypes = [ Artifact_creature_type "Thopter" ]
    ; colors = []
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = [ Flying ]
    ; tapped = false
    ; abilities = []
    }
  ;;

  let servo_1_1 =
    { name = "Servo Token"
    ; types = [ Artifact; Creature ]
    ; subtypes = [ Artifact_creature_type "Servo" ]
    ; colors = []
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = []
    ; tapped = false
    ; abilities = []
    }
  ;;

  let construct_4_4 =
    { name = "Construct Token"
    ; types = [ Artifact; Creature ]
    ; subtypes = [ Artifact_creature_type "Construct" ]
    ; colors = []
    ; power = Some 4
    ; toughness = Some 4
    ; keywords = []
    ; tapped = false
    ; abilities = []
    }
  ;;

  let construct_6_12_trample =
    { name = "Construct Token"
    ; types = [ Artifact; Creature ]
    ; subtypes = [ Artifact_creature_type "Construct" ]
    ; colors = []
    ; power = Some 6
    ; toughness = Some 12
    ; keywords = [ Trample ]
    ; tapped = false
    ; abilities = []
    }
  ;;

  let necron_2_2 =
    { name = "Necron Warrior Token"
    ; types = [ Artifact; Creature ]
    ; subtypes = [ Artifact_creature_type "Necron"; Artifact_creature_type "Warrior" ]
    ; colors = [ B ]
    ; power = Some 2
    ; toughness = Some 2
    ; keywords = []
    ; tapped = false
    ; abilities = []
    }
  ;;

  let pilot_1_1 =
    { name = "Pilot Token"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Pilot" ]
    ; colors = []
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = [ Crew_power_plus_two ]
    ; tapped = false
    ; abilities = []
    }
  ;;

  let urza_construct =
    { name = "Construct Token"
    ; types = [ Artifact; Creature ]
    ; subtypes = [ Artifact_creature_type "Construct" ]
    ; colors = []
    ; power = Some 0
    ; toughness = Some 0
    ; keywords = []
    ; tapped = false
    ; abilities = [ Artifact_count_bonus ]
    }
  ;;
end

module Land_etb_condition = struct
  type t =
    | Always_untapped
    | Always_tapped
    | Shock_pay_2_life
    | Bolt_pay_3_life
    | Untapped_if_two_or_more_opponents
    | Untapped_if_two_or_more_other_lands
    | Untapped_if_two_or_fewer_other_lands
    | Untapped_if_controls_basic_type of Basic_land_type.t list
    | Untapped_if_reveal of Basic_land_type.t list
    | Untapped_if_two_or_more_basic_lands
    | Untapped_if_three_or_more_other_islands
  [@@deriving sexp, compare, equal]
end

module Mana_ability_spec = struct
  type t =
    | Simple_colors of Card.Color.t list
    | Colorless of
        { amount : int
        ; self_damage : int
        }
    | Pain of Card.Color.t list
    | Horizon of Card.Color.t list
    | Signet of Card.Color.t * Card.Color.t
    | Fixed_pair of Card.Color.t * Card.Color.t
    | Filter of Card.Color.t * Card.Color.t
    | Command_tower
    | Exotic_orchard
    | Any_color
    | Forbidden_orchard
    | Verge of
        { always : Card.Color.t
        ; conditional : Card.Color.t
        ; requires : Basic_land_type.t list
        }
    | Tainted of
        { colors : Card.Color.t list
        ; requires : Basic_land_type.t
        }
    | River_of_tears
    | Spire_of_industry
    | Treasure_sac
    | Vivi_power_mana
    | Colored_amount of
        { colors : Card.Color.t list
        ; amount : int
        ; any_color : bool
        ; life_cost : int
        ; sacrifice_self : bool
        }
  [@@deriving sexp, compare, equal]
end

module Effect = struct
  type t =
    | Nop
    | Require_target of Target_spec.chosen
    | Affected_player_draws of int
    | Draw_with_affected_player
    | Affected_player_loses_life of int
    | Deal_damage_to_event_subject of int
    | Counter_event_source of int option
    | Pump_event_subject_eot of int * int
    | May of t
    | Up_to_one_target of t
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
    | Radiation of int
    | Redirect
    | Turn_face_up
    | Falcon_give of Ids.Card_instance_id.t list
    | Denial_draw
    | Schedule_locust
    | Map_land
    | Oath_land
    | Yes_man_reward
    | Yes_man_soldiers
    | Jeska_mana
    | Sacrifice_planeswalker
    | Grant_menace of Target_spec.creature
    | Divide_two_damage of Target_spec.damageable
    | Sequence of t list
    | Draw of int
    | Additional_land_drops_this_turn of int
    | Each_player_draws of int
    | Target_player_draws of Target_spec.player * int
    | Draw_x
    | Gain_life_x
    | Each_player_draws_x
    | Gain_life of int
    | Lose_life of int
    | Target_player_loses_life of Target_spec.player * int
    | Each_opp_loses_life of int
    | Each_player_takes_damage of int
    | Drain_each_opponent of int
    | Drain_affected_player of int
    | Deal_damage_to_target of Target_spec.damageable * int
    | Deal_damage_to_affected_player of int
    | Prevent_opponents_life_gain
    | Deal_damage_each_opponent of int
    | Deal_damage_each_opp_and_creatures of int
    | Deal_damage_each_opp_creatures_and_planeswalkers of int
    | Deal_damage_each_opp_creature of int
    | Deal_damage_each_creature of int
    | Destroy_target of { target : Target_spec.permanent; cant_regenerate : bool }
    | Exile_target of Target_spec.permanent
    | Exile_target_and_gain_power_life
    | Exile_target_and_fetch_basic
    | Destroy_target_and_give_token of Target_spec.permanent * Token_spec.t
    | Exile_target_and_give_token of Target_spec.permanent * Token_spec.t
    | Bounce_target of Target_spec.bounce
    | Bounce_attackers
    | Mana_geyser
    | Waker_choose_card
    | Tuck_target_to_library of Target_spec.permanent
    | Board_wipe_creatures of
        { gain_life_per_destroyed : bool
        ; nonartifact_only : bool
        ; exile : bool
        }
    | Board_exile_by_type of Card.Card_type.t
    | Board_bounce_nonland of
        { opp_only : bool
        ; nonhistoric_only : bool
        }
    | Counter_target_spell of
        { target : Target_spec.spell
        ; unless_pay : int option
        ; give_tokens : (Token_spec.t * int) option
        ; arcane_denial : bool
        }
    | Create_tokens of
        { token : Token_spec.t
        ; count : int
        ; recipient : [ `Controller | Target_spec.player ]
        }
    | Create_x_tokens of Token_spec.t
    | Scry of int
    | Surveil of int
    | Mill_self of int
    | Mill_target_player of Target_spec.player * int
    | Each_opp_mills_hand_size
    | Discard_self of int
    | Loot of
        { draw : int
        ; discard : int
        }
    | Thirst_for_knowledge
    | Untap_lands of int
    | Untap_self
    | Untap_all_own_nonlands
    | Aurelia_attack
    | Battle_cry
    | Assemble_the_legion
    | Prevent_combat_damage_this_turn
    | Hour_of_reckoning
    | Heroic_intervention
    | Gain_experience
    | Meren_end_step
    | Each_player_sacrifices_creature
    | Put_creatures_from_hand
    | Overwhelming_stampede
    | Craterhoof_etb
    | End_raze_etb
    | Goreclaw_attack
    | Add_mana of Mana_symbol.t * int
    | Add_persistent_red of int
    | Tap_artifact_for_blue
    | Tap_other_for_colorless
    | Tap_creature_for_color
    | Give_colorless
    | Crew of int
    | Return_land_to_hand
    | Return_controlled_land
    | Untap_enchanted
    | Tap_enchanted_to_untap
    | Withdraw_attacker
    | Animate_fumarole
    | Switch_power_toughness
    | Mantle_pump
    | Sacrifice_former_wearer of Ids.Card_instance_id.t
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
    | Add_counters_self of Counter_kind.t * int
    | Add_counters_target of Target_spec.permanent * Counter_kind.t * int
    | Pump_target_eot of Target_spec.creature * int * int
    | Pump_self_eot of int * int
    | Pump_all_own_creatures of
        { power : int
        ; toughness : int
        ; permanent_counters : bool
        }
    | Grant_keywords_own_creatures_eot of Cr_keyword.t list
    | Grant_self_keyword_eot of Cr_keyword.t
    | Target_cant_be_blocked_eot of Target_spec.creature
    | Target_cant_block_eot of Target_spec.creature
    | Donate_target_to_opponent
    | Activate_donation of [ `Trader | `Zedruu | `Defector | `Stiltzkin | `Yes_man ] * Seat.t option
    | Each_player_loots
    | Choose_loot of { treasure : bool }
    | Donate_self_to_right_and_roll_d4_treasures
    | Exchange_control_targets of Target_spec.permanent
    | Reclaim_owned_permanent
    | Reins_of_power
    | Search_land_to_battlefield of
        { basic_only : bool
        ; subtypes : Basic_land_type.t list option
        ; tapped : bool
        }
    | Search_basic_to_hand of Basic_land_type.t * int
    | Search_artifact_to_hand of
        { max_mv : int
        ; exact_mv : bool
        }
    | Search_nonlegendary_to_gy
    | Return_gy_card_to_hand of Target_spec.own_gy_card
    | Return_gy_instant_or_sorcery_to_top
    | Exile_target_gy of Target_spec.player
    | Exile_each_opp_gy
    | Exile_target_gy_card of Target_spec.gy_card
    | Impulse_exile of
        { count : int
        ; until_next_turn : bool
        }
    | Expressive_iteration
    | Dig_through_time
    | Brainstorm
    | Ponder
    | Valakut_awakening
    | Sea_gate_restoration
    | Approach_of_the_second_sun
    | Teferis_protection
    | Clever_concealment
    | Dawns_truce
    | Toxic_deluge
    | Debt_to_the_deathless
    | Exsanguinate
    | Fevered_visions_end_step
    | Batwing_brume
    | Chaos_warp
    | Gifts_ungiven
    | Promise_of_loyalty
    | Minds_aglow
    | Starfall_invocation
    | Gray_merchant_drain
    | Soulbond_pair of Ids.Card_instance_id.t option
    | Deathmark of Ids.Card_instance_id.t option
    | Grasp_selected of Ids.Card_instance_id.t list
    | Grasp_of_fate_etb
    | Wedding_ring_etb
    | Golbez_end_step
    | Astarion_end_step
    | Black_market_connections
    | Descent_into_avernus_upkeep
    | Zedruu_upkeep
    | Wound_reflection_end_step
    | Lunar_convocation_end_step
    | Witch_of_the_moors_end_step
    | Haliya_end_step
    | Aetherflux_beam
    | Bolas_citadel_drain
    | Children_of_korlis_gain
    | Tainted_sigil_gain
    | Each_opp_sacrifices_creature of
        { nontoken_only : bool
        ; token_only : bool
        }
    | Make_target_artifact_eot of Target_spec.permanent
    | Equip_self_to_target
    | Reconfigure_toggle
    | Bauble_peek
    | Top_reorder
    | Top_draw_and_tuck
    | Mystic_forge_exile_top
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
    | Return_self_from_gy_to_hand
    | Revival
    | Reanimate_gy_card of
        { target : Target_spec.gy_permanent
        ; tapped : bool
        ; lose_mv_life : bool
        }
    | Board_wipe_by_types of
        { types : Card.Card_type.t list
        ; exile : bool
        ; opp_only : bool
        ; exclude_self : bool
        ; max_mv : int option
        }
    | Search_library of
        { card_types : Card.Card_type.t list
        ; basic_only : bool
        ; land_subtypes : Basic_land_type.t list option
        ; to_zone : Zone.t
        ; to_top : bool
        ; tapped : bool
        ; count : int
        }
    | Each_opp_discards of int
    | Target_player_discards of Target_spec.player * int
    | Wheel of
        { each_player : bool
        ; draw : int
        }
    | Deal_damage_x_to_target of Target_spec.damageable
    | Flicker_target of Target_spec.permanent
    | Sacrifice_self
    | Modal of
        { header : string
        ; min_choices : int
        ; max_choices : int
        ; modes : (string * t) list
        }
  [@@deriving sexp, compare, equal]

  type requirement =
    | Chosen of Target_spec.chosen
    | Affected_player
    | Event_subject of [ `Damageable | `Permanent | `Stack_item ]
    | X
  (* This projection is exhaustive. Adding a new opcode forces an explicit
     decision about the data it consumes. The types of the operands already
     exclude filters from other domains, including in deserialized bodies. *)
  let rec requirements = function
    | May body | Up_to_one_target body -> requirements body
    | Sequence bodies -> List.concat_map bodies ~f:requirements
    | Modal _ -> [] (* Each mode declares its own binding. *)
    | Deal_damage_x_to_target target -> [ Chosen (target :> Target_spec.chosen); X ]
    | Create_tokens { recipient = `Controller; _ } -> []
    | Create_tokens { recipient = #Target_spec.player as target; _ } ->
      [ Chosen (target :> Target_spec.chosen) ]
    | Activate_donation (kind, _) ->
      (match kind with
       | `Trader ->
         [ Chosen
             (`Permanent
               (Object_filter.And
                  [ Controlled_by You; Or [ Has_type Artifact; Has_type Creature; Has_type Land ] ]))
         ]
       | `Zedruu -> [ Chosen (`Permanent (Object_filter.Controlled_by You)) ]
       | `Stiltzkin -> [ Chosen (`Permanent (Object_filter.And [ Controlled_by You; Not Self ])) ]
       | `Defector | `Yes_man -> []) (* Recipient chosen during activation. *)
    | Oath_land -> [ Chosen (`Player Player_rel.Opponent); Affected_player ]
    | Require_target target -> [ Chosen (target :> Target_spec.chosen) ]
    | Exile_target target -> [ Chosen (target :> Target_spec.chosen) ]
    | Bounce_target target -> [ Chosen (target :> Target_spec.chosen) ]
    | Tuck_target_to_library target -> [ Chosen (target :> Target_spec.chosen) ]
    | Return_gy_card_to_hand target -> [ Chosen (target :> Target_spec.chosen) ]
    | Exile_target_gy target -> [ Chosen (target :> Target_spec.chosen) ]
    | Exile_target_gy_card target -> [ Chosen (target :> Target_spec.chosen) ]
    | Target_cant_be_blocked_eot target -> [ Chosen (target :> Target_spec.chosen) ]
    | Target_cant_block_eot target -> [ Chosen (target :> Target_spec.chosen) ]
    | Exchange_control_targets target -> [ Chosen (target :> Target_spec.chosen) ]
    | Make_target_artifact_eot target -> [ Chosen (target :> Target_spec.chosen) ]
    | Flicker_target target -> [ Chosen (target :> Target_spec.chosen) ]
    | Target_player_draws (target, _) -> [ Chosen (target :> Target_spec.chosen) ]
    | Target_player_loses_life (target, _) -> [ Chosen (target :> Target_spec.chosen) ]
    | Target_player_discards (target, _) -> [ Chosen (target :> Target_spec.chosen) ]
    | Mill_target_player (target, _) -> [ Chosen (target :> Target_spec.chosen) ]
    | Deal_damage_to_target (target, _) -> [ Chosen (target :> Target_spec.chosen) ]
    | Destroy_target_and_give_token (target, _) -> [ Chosen (target :> Target_spec.chosen) ]
    | Exile_target_and_give_token (target, _) -> [ Chosen (target :> Target_spec.chosen) ]
    | Pump_target_eot (target, _, _) -> [ Chosen (target :> Target_spec.chosen) ]
    | Add_counters_target (target, _, _) -> [ Chosen (target :> Target_spec.chosen) ]
    | Destroy_target { target; _ } -> [ Chosen (target :> Target_spec.chosen) ]
    | Counter_target_spell { target; _ } -> [ Chosen (target :> Target_spec.chosen) ]
    | Reanimate_gy_card { target; _ } -> [ Chosen (target :> Target_spec.chosen) ]
    | Revenge
    | Falcon_give _
    | Jeska_mana
    | Great_work_damage
    | Reins_of_power
    | Gifts_ungiven
    | Wedding_ring_etb
    | Astarion_end_step
    | Loran_activate -> [ Chosen (`Player Player_rel.Opponent) ]
    | Look_at_hand
    | Deathmark _
    | Bauble_peek -> [ Chosen (`Player Player_rel.Any) ]
    | Exile_target_and_gain_power_life
    | Exile_target_and_fetch_basic
    | Sorin_steal
    | Sokrates_activate
    | Nelly_borca_attack -> [ Chosen (`Creature Object_filter.Any) ]
    | Equip_self_to_target -> [ Chosen (`Creature (Controlled_by You)) ]
    | Reconfigure_toggle -> [ Chosen (`Creature (And [ Controlled_by You; Not Self ])) ]
    | Withdraw_attacker ->
      [ Chosen (`Creature (And [ Controlled_by You; Attacking ])) ]
    | Grant_menace target -> [ Chosen (target :> Target_spec.chosen) ]
    | Divide_two_damage target -> [ Chosen (target :> Target_spec.chosen) ]
    | Donate_target_to_opponent -> [ Chosen (`Permanent (Object_filter.Controlled_by You)) ]
    | Tap_enchanted_to_untap ->
      [ Chosen (`Permanent (Or [ Has_type Artifact; Has_type Land; Has_type Creature ])) ]
    | Chaos_warp -> [ Chosen (`Permanent Object_filter.Any) ]
    | Reclaim_owned_permanent ->
      [ Chosen (`Permanent (Object_filter.And [ Owned_by You; Controlled_by Opponent ])) ]
    | Redirect -> [ Chosen `Single_target_stack_item ]
    | Aetherflux_beam
    | Sorin_damage -> [ Chosen (`Damageable (Player_rel.Any, Object_filter.Any)) ]
    | Meren_end_step
    | Golbez_end_step
    | Witch_of_the_moors_end_step
      -> [ Chosen (`Own_gy_permanent (Object_filter.Has_type Creature)) ]
    | Revival ->
      [ Chosen (`Own_gy_permanent (And [ Has_type Creature; Mana_value (Le, Const 3) ])) ]
    | Return_gy_instant_or_sorcery_to_top
      -> [ Chosen (`Own_gy_card (Object_filter.Or [ Has_type Instant; Has_type Sorcery ])) ]
    | Torrential_gearhulk_etb -> [ Chosen (`Own_gy_card (Has_type Instant)) ]
    | Emry_allow_cast_gy_artifact -> [ Chosen (`Own_gy_permanent (Object_filter.Has_type Artifact)) ]
    | Draw_x
    | Gain_life_x
    | Each_player_draws_x
    | Create_x_tokens _
    | Toxic_deluge
    | Exsanguinate
    | Debt_to_the_deathless -> [ X ]
    | Affected_player_draws _
    | Draw_with_affected_player
    | Affected_player_loses_life _
    | Drain_affected_player _
    | Deal_damage_to_affected_player _
    | Map_land -> [ Affected_player ]
    | Deal_damage_to_event_subject _ -> [ Event_subject `Damageable ]
    | Counter_event_source _ -> [ Event_subject `Stack_item ]
    | Pump_event_subject_eot _
    | Repercussion_damage
    | Sacrifice_former_wearer _ -> [ Event_subject `Permanent ]
    | Nop
    | Exile_all_gy
    | Toad_win
    | Warp_exile
    | Offspring_token
    | Sorin_transform
    | Sorin_food
    | Brotherhood
    | Radiation _
    | Turn_face_up
    | Denial_draw
    | Schedule_locust
    | Yes_man_reward
    | Yes_man_soldiers
    | Sacrifice_planeswalker
    | Draw _
    | Additional_land_drops_this_turn _
    | Each_player_draws _
    | Gain_life _
    | Lose_life _
    | Each_opp_loses_life _
    | Each_player_takes_damage _
    | Drain_each_opponent _
    | Prevent_opponents_life_gain
    | Deal_damage_each_opponent _
    | Deal_damage_each_opp_and_creatures _
    | Deal_damage_each_opp_creatures_and_planeswalkers _
    | Deal_damage_each_opp_creature _
    | Deal_damage_each_creature _
    | Bounce_attackers
    | Mana_geyser
    | Waker_choose_card
    | Board_wipe_creatures _
    | Board_exile_by_type _
    | Board_bounce_nonland _
    | Scry _
    | Surveil _
    | Mill_self _
    | Each_opp_mills_hand_size
    | Discard_self _
    | Loot _
    | Thirst_for_knowledge
    | Untap_lands _
    | Untap_self
    | Untap_all_own_nonlands
    | Aurelia_attack
    | Battle_cry
    | Assemble_the_legion
    | Prevent_combat_damage_this_turn
    | Hour_of_reckoning
    | Heroic_intervention
    | Gain_experience
    | Each_player_sacrifices_creature
    | Put_creatures_from_hand
    | Overwhelming_stampede
    | Craterhoof_etb
    | End_raze_etb
    | Goreclaw_attack
    | Add_mana _
    | Add_persistent_red _
    | Tap_artifact_for_blue
    | Tap_other_for_colorless
    | Tap_creature_for_color
    | Give_colorless
    | Crew _
    | Return_land_to_hand
    | Return_controlled_land
    | Untap_enchanted
    | Animate_fumarole
    | Switch_power_toughness
    | Mantle_pump
    | Optional_equipment_draw
    | Nahiri_soldier
    | Nahiri_equipment
    | Nahiri_blade
    | Transform_heliod
    | Transform_urabrask
    | Great_work_final
    | Tezzeret_ultimate
    | Vivi_add_mana
    | Add_counters_self _
    | Pump_self_eot _
    | Pump_all_own_creatures _
    | Grant_keywords_own_creatures_eot _
    | Grant_self_keyword_eot _
    | Each_player_loots
    | Choose_loot _
    | Donate_self_to_right_and_roll_d4_treasures
    | Search_land_to_battlefield _
    | Search_basic_to_hand _
    | Search_artifact_to_hand _
    | Search_nonlegendary_to_gy
    | Exile_each_opp_gy
    | Impulse_exile _
    | Expressive_iteration
    | Dig_through_time
    | Brainstorm
    | Ponder
    | Valakut_awakening
    | Sea_gate_restoration
    | Approach_of_the_second_sun
    | Teferis_protection
    | Clever_concealment
    | Dawns_truce
    | Fevered_visions_end_step
    | Batwing_brume
    | Promise_of_loyalty
    | Minds_aglow
    | Starfall_invocation
    | Gray_merchant_drain
    | Soulbond_pair _
    | Grasp_selected _
    | Grasp_of_fate_etb
    | Black_market_connections
    | Descent_into_avernus_upkeep
    | Zedruu_upkeep
    | Wound_reflection_end_step
    | Lunar_convocation_end_step
    | Haliya_end_step
    | Bolas_citadel_drain
    | Children_of_korlis_gain
    | Tainted_sigil_gain
    | Each_opp_sacrifices_creature _
    | Top_reorder
    | Top_draw_and_tuck
    | Mystic_forge_exile_top
    | Urza_spin
    | Reckoner_bankbuster_draw
    | Tezzeret_plus_two
    | Pendant_of_prosperity_activate
    | Kwain_activate
    | Niv_mizzet_pay_life_draw
    | Return_self_from_gy_to_hand
    | Board_wipe_by_types _
    | Search_library _
    | Each_opp_discards _
    | Wheel _
    | Sacrifice_self -> []
  ;;

  (* A trigger must capture an event subject before any modal choice,
     even when only one of the available modes refers to it. *)
  let rec needs body ~f =
    match body with
    | Modal { modes; _ } -> List.exists modes ~f:(fun (_, body) -> needs body ~f)
    | Sequence bodies -> List.exists bodies ~f:(needs ~f)
    | May sub | Up_to_one_target sub -> needs sub ~f
    | leaf -> List.exists (requirements leaf) ~f
  ;;

  let has_chosen_target body =
    needs body ~f:(function
      | Chosen _ -> true
      | Affected_player | Event_subject _ | X -> false)
  ;;

  let uses_event_subject body =
    needs body ~f:(function
      | Event_subject _ -> true
      | Chosen _ | Affected_player | X -> false)
  ;;

  let target_result body =
    let targets =
      requirements body
      |> List.filter_map ~f:(function
        | Chosen target -> Some (target :> Target_spec.t)
        | Affected_player | Event_subject _ | X -> None)
      |> List.dedup_and_sort ~compare:Target_spec.compare
    in
    match targets with
    | [] -> Ok `No_target
    | [ target ] -> Ok target
    | _ -> Error "Conflicting target filters within one body. Use separate modes."
  ;;

  let target body = target_result body |> Result.ok_or_failwith
end

module Trigger_event = struct
  type step = Upkeep | Draw | First_main | Postcombat_main | Begin_combat | End_step
  [@@deriving sexp, compare, equal]

  type damage_kind = Either | Combat | Noncombat [@@deriving sexp, compare, equal]

  (** [Affected] binds the damaged player for the body and its target
      filters. [Player] only restricts the event. [Creature] captures the
      damaged object and its controller, [Any_recipient] only the object
      or player. These are not chosen targets. *)
  type damage_target =
    | Any_recipient
    | Creature of Object_filter.t
    | Player of Player_rel.t
    | Affected of Player_rel.t
  [@@deriving sexp, compare, equal]

  (** CR 700.1. "A creature is dealt damage" can observe several
      sources at once. "A source deals damage" observes each one. *)
  type damage_pattern =
    | From_source of Object_filter.t * damage_target
    | To_creature of Object_filter.t
  [@@deriving sexp, compare, equal]

  type t =
    | Enters_battlefield of
        { controller : Player_rel.t; filter : Object_filter.t; cast_only : bool }
    | Leaves_battlefield of Object_filter.t
    | Dies of Object_filter.t
    | Cast_spell of
        { caster : Player_rel.t
        ; filter : Object_filter.t
        ; nth_this_turn : int option
        ; without_mana : bool
        ; include_copies : bool
        }
    | Draw_card of Player_rel.t * int option
    | Life_change of Player_rel.t * [ `Gain | `Lose | `Pay ]
    | Counter_added of Object_filter.t
    | Deals_damage of
        { pattern : damage_pattern
        ; kind : damage_kind
        ; exact_amount : int option
        }
    (** [Some attacker] fires once per matching attacker. [None] fires
        once for the declaration, even when several creatures attack. *)
    | Attacks of
        { attacker : Object_filter.t option
        ; player : Player_rel.t
        ; minimum : int
        ; first_time : bool
        ; defending : Player_rel.t option
        }
    | Step_begins of step * Player_rel.t
    | Untaps of Object_filter.t
    | Lose_control of Object_filter.t
    | Graveyard_move of [ `Entering | `Leaving ] * Player_rel.t * Object_filter.t
    | Tapped_for_mana of Object_filter.t
    | Final_chapter of Player_rel.t
  [@@deriving sexp, compare, equal]

  type recipients = Neither | Affected_player | Damageable | Damaged_creature

  (* Shared by validation and the event producer. A declaration which
     doesn't bind a participant cannot acquire one by choosing a target. *)
  let recipients = function
    | Deals_damage { pattern = (To_creature _ | From_source (_, Creature _)); _ } ->
      Damaged_creature
    | Deals_damage { pattern = From_source (_, Any_recipient); _ } -> Damageable
    | Deals_damage { pattern = From_source (_, Affected _); _ }
    | Enters_battlefield { controller = Opponent; _ }
    | Cast_spell { caster = (Any | Opponent); nth_this_turn = None; _ }
    | Draw_card (Opponent, None)
    | Life_change (Opponent, `Lose)
    | Graveyard_move (`Entering, Opponent, _)
    | Step_begins ((Upkeep | Draw), Any) -> Affected_player
    | Enters_battlefield _ | Leaves_battlefield _ | Dies _ | Cast_spell _
    | Draw_card _ | Life_change _ | Counter_added _
    | Deals_damage { pattern = From_source (_, Player _); _ } | Attacks _ | Step_begins _
    | Untaps _ | Lose_control _ | Graveyard_move _ | Tapped_for_mana _
    | Final_chapter _ -> Neither
  ;;

  let enters ?(controller = Player_rel.Any) ?(cast_only = false) filter =
    Enters_battlefield { controller; filter; cast_only }
  ;;

  let cast ?(caster = Player_rel.You) ?nth_this_turn ?(without_mana = false)
      ?(include_copies = false) filter =
    Cast_spell { caster; filter; nth_this_turn; without_mana; include_copies }
  ;;

  let damage ?(kind = Either) ?exact_amount source target =
    Deals_damage { pattern = From_source (source, target); kind; exact_amount }
  ;;

  let damage_received ?(kind = Either) ?exact_amount filter =
    Deals_damage { pattern = To_creature filter; kind; exact_amount }
  ;;

  let attacks ?attacker ?(player = Player_rel.Any) ?(minimum = 1)
      ?(first_time = false) ?defending () =
    Attacks { attacker; player; minimum; first_time; defending }
  ;;
end

module Trigger_payment = struct
  type t =
    | Affected_player_may_pay_to_prevent of int
    | Controller_may_pay_to_resolve of int
    | Controller_may_pay_hybrid_to_resolve of Card.Color.t * Card.Color.t
  [@@deriving sexp, compare, equal]
end

module Trigger_condition = struct
  type t =
    | Always
    | Opp_lost_at_least_2_life_this_turn
    | Controller_gained_three_life
    | Self_has_at_least_counters of Counter_kind.t * int
    | Self_has_fewer_than_counters of Counter_kind.t * int
    | Self_is_untapped
    | Self_power_below_mana_spent
    | Controller_gained_life
    | Controller_gained_and_lost_life
    | Controller_controls_four_or_more_artifacts
    | Controller_controls_power_four_or_more
    | Affected_player_controls_more_lands
  [@@deriving sexp, compare, equal]
end

module Trigger_def = struct
  type t =
    { event : Trigger_event.t
    ; label : string
    ; body : Effect.t
    ; once_per_turn : bool
    ; requires_untapped : bool
    ; condition : Trigger_condition.t
    ; optional_payment : Trigger_payment.t option
    }
  [@@deriving sexp, compare, equal]
end

module Activation_cost = struct
  type t =
    { mana : Cr_mana_cost.t
    ; tap_self : bool
    ; sacrifice_self : bool
    ; sacrifice_artifacts : int
    ; sacrifice_nonlands : int
    ; sacrifice_creatures : int [@sexp.default 0]
    ; pay_life : int
    ; pay_commander_colors_life : bool
    ; discard_card : bool
    ; exile_gy_cards : int
    ; remove_counters : (Counter_kind.t * int) option
    ; sacrifice_token_named : string option
    ; sacrifice_matching : Object_filter.t option
    }
  [@@deriving sexp, compare, equal]

  let empty =
    { mana = Cr_mana_cost.zero
    ; tap_self = false
    ; sacrifice_self = false
    ; sacrifice_artifacts = 0
    ; sacrifice_nonlands = 0
    ; sacrifice_creatures = 0
    ; pay_life = 0
    ; pay_commander_colors_life = false
    ; discard_card = false
    ; exile_gy_cards = 0
    ; remove_counters = None
    ; sacrifice_token_named = None
    ; sacrifice_matching = None
    }
  ;;
end

module Activated_ability_def = struct
  type timing =
    | Instant_speed
    | Sorcery_speed
    | Opponent_turn_only
    | Your_turn_only
    | Boast
  [@@deriving sexp, compare, equal]

  type t =
    { label : string
    ; cost : Activation_cost.t
    ; timing : timing
    ; once_per_turn : bool
    ; from_zone : Zone.t
    ; body : Effect.t
    }
  [@@deriving sexp, compare, equal]
end

module Static_def = struct
  type t =
    | Boast_twice
    | Must_attack
    | Must_block
    | Prevent_damage_and_donate
    | Mirror_turn_draw_and_life
    | No_max_hand_size_for_all
    | Grant_flash
    | Reduce_by_opponents_draws
    | Metalcraft_free_equip
    | Grant_attached_untap_pump
    | Paired_damage_draw
    | Sacrifice_when_unattached
    | Opponent_combat_draw
    | Choose_faction_on_entry
    | Channel_reduction of Object_filter.t
    | Extra_modes_with_commander
    | Saga_chapters of Effect.t list
    | Artifact_count_bonus
    | Cant_block
    | Cant_be_countered
    | Uncounterable_creatures of int option
    | Opponent_spell_tax of int
    | Cost_reduction_creature_count
    | Cost_reduction_own_power
    | Cost_reduction_power_four_or_more of int
    | Attack_tax_fixed of int
    | Attack_tax_per_enchantment
    | No_max_hand_size
    | Max_hand_size_twenty
    | Play_from_top_life
    | Play_from_top_when_attached
    | Play_artifacts_colorless_from_top
    | Cost_reduction_instants_sorceries of int
    | Cost_reduction_white of int
    | Cost_reduction_attacking_creatures
    | Cost_reduction_opp_noncombat_damage
    | Cost_reduction_noncreature_artifacts_mv
    | Grant_affinity_to_creatures
    | Grant_improvise_to_nonartifacts
    | Grant_flash_to_artifacts_colorless
    | Liesa_commander_life_tax
    | Krrik_phyrexian_black
    | Unwinding_clock
    | Victory_chimes_untap
    | Urza_artifacts_tap_for_blue
    | Double_own_life_gain
    | Opps_creatures_enter_tapped
    | Opps_artifacts_creatures_enter_tapped
    | Skip_opp_extra_turns
    | Doesnt_untap_in_untap_step
    | Enters_with_counters of Counter_kind.t * int
    | Enters_under_opp_control
    | Deaths_shadow_pt
    | Elenda_life_pt
    | Master_of_etherium_cda_and_lord
    | Psychosis_crawler_cda
    | Storm_kiln_artist_power
    | Waker_of_waves_debuff
    | Razorkin_first_strike_your_turn
    | Sokrates_hexproof_untapped
    | Equipment_bonus of int * int
    | Equipment_grant_keywords of Cr_keyword.t list
    | Darksteel_mutation_aura
    | Imprisoned_in_the_moon_aura
    | Blood_moon_nonbasics_mountains
    | Urborg_all_lands_swamps
    | Humility_all_creatures_1_1
    | Dress_down_remove_abilities
    | Rest_in_peace_exile_gy
    | Lord_buff of
        { power : int
        ; toughness : int
        ; keywords : Cr_keyword.t list
        ; other_only : bool
        ; subtype : Subtype.t option
        ; opp_only : bool
        }
    | Attached_modify_pt of int * int
    | Cost_reduction of
        { card_types : Card.Card_type.t list
        ; colors : Card.Color.t list
        ; amount : int
        }
    | Additional_land_drops of int
  [@@deriving sexp, compare, equal]
end

module Spell = struct
  type t =
    | Resolve of Effect.t
    | Permanent_aura of { enchant : Target_spec.permanent }
  [@@deriving sexp, compare, equal]

  let body = function Resolve body -> body | Permanent_aura _ -> Effect.Nop
  let enchant = function Resolve _ -> None | Permanent_aura { enchant } -> Some enchant

  let target = function
    | Resolve body -> Effect.target body
    | Permanent_aura { enchant } -> (enchant :> Target_spec.t)
  ;;
end

module Untargeted_effect = struct
  type t = Effect.t [@@deriving sexp, compare, equal]

  let create body =
    if Effect.has_chosen_target body then Error "Overload cannot have a chosen target"
    else Ok body
  ;;

  let body t = t
  let t_of_sexp sexp = t_of_sexp sexp |> create |> Result.ok_or_failwith
end

module Alt_cost = struct
  type t =
    | Overload of { cost : Cr_mana_cost.t; body : Untargeted_effect.t }
    | Flashback of Cr_mana_cost.t
    | Warp of Cr_mana_cost.t
    | Disguise of Cr_mana_cost.t
    | Free_if_commander
    | Without_paying_mana_cost
    | Bolas_citadel_life
  [@@deriving sexp, compare, equal]

  let mana = function
    | Overload { cost; _ } | Flashback cost | Warp cost | Disguise cost -> cost
    | Free_if_commander | Without_paying_mana_cost | Bolas_citadel_life -> Cr_mana_cost.zero
  ;;
end

module Additional_cost = struct
  type t =
    | Offspring of Cr_mana_cost.t
    | Pay_life_or_discard of { life : int }
    | Pay_x_life
    | Retrace_discard_land
  [@@deriving sexp, compare, equal]
end

module Face_def = struct
  type transformation = Warped_eclipse | Great_work | Ravenous_neonate

  let transform back front =
    let oracle = Printed_characteristics.For_layers_and_view.to_oracle front in
    Printed_characteristics.of_oracle
      (match back with
       | Warped_eclipse ->
         { oracle with name = "Heliod, the Warped Eclipse"; power = Some 4; toughness = Some 6
         ; types = [ Enchantment; Creature ]; mana_cost = Card.Mana_cost.make ~generic:2 [ W; U ] }
       | Great_work ->
         { oracle with name = "The Great Work"; types = [ Enchantment ]
         ; power = None; toughness = None; keywords = [] }
       | Ravenous_neonate ->
         { oracle with name = "Sorin, Ravenous Neonate"; types = []
         ; power = None; toughness = None; keywords = [] })
  ;;

  type land_face =
    { name : string
    ; colors : Card.Color.t list
    ; land_types : Basic_land_type.t list
    ; is_legendary : bool
    ; oracle_text : string
    ; etb : Land_etb_condition.t
    }
  [@@deriving sexp, compare, equal]

  type spell =
    { name : string
    ; mana_cost : Cr_mana_cost.t
    ; types : Card.Card_type.t list
    ; subtypes : Subtype.t list
    ; extra_keywords : Cr_keyword.t list
    ; power : int option
    ; toughness : int option
    ; is_legendary : bool
    ; oracle_text : string
    ; spell : Spell.t
    ; activated : Activated_ability_def.t list
    }
  [@@deriving sexp, compare, equal]

  type t =
    | Single
    | Split of { front_text : string; other : spell }
    | Modal_spell of spell
    | Modal_land of land_face
    | Disguisable of
        { turn_up_cost : Cr_mana_cost.t
        ; when_turned_up : (string * Effect.t) option
        }
  [@@deriving sexp, compare, equal]

  type kind = Primary | Split_half | Mdfc_back | Face_down_disguise

  (** Selected before checking timing, permissions, reductions or targets.
      The protocol projection cannot preserve hybrid pips or X. *)
  type selected =
    { kind : kind
    ; oracle : Card.Oracle_card.t
    ; printed : Cr_mana_cost.t
    ; spell : Spell.t
    }

  let back_spell = function
    | Split { other; _ } | Modal_spell other -> Some other
    | Single | Modal_land _ | Disguisable _ -> None
  ;;

  let back_land = function
    | Modal_land side -> Some side
    | Single | Split _ | Modal_spell _ | Disguisable _ -> None
  ;;

  let land_oracle (card : Card.Oracle_card.t) (side : land_face) =
    { card with
      name = side.name
    ; mana_cost = Card.Mana_cost.zero
    ; types = [ Land ]
    ; is_legendary = side.is_legendary
    ; oracle_text = side.oracle_text
    ; keywords = []
    ; power = None
    ; toughness = None
    ; effect_spec = Basic_or_dual_land side.colors
    }
  ;;

  let alternate (card : Card.Oracle_card.t) kind (side : spell) =
    let oracle =
      { card with
        name = side.name
      ; mana_cost = Card.Mana_cost.of_core (Cr_mana_cost.to_core side.mana_cost)
      ; types = side.types
      ; is_legendary = side.is_legendary
      ; oracle_text = side.oracle_text
      ; power = side.power
      ; toughness = side.toughness
      ; keywords = []
      ; effect_spec = External
      }
    in
    { kind; oracle; printed = side.mana_cost; spell = side.spell }
  ;;

  let disguise_cost = Cr_mana_cost.make ~generic:3 []

  let face_down =
    let oracle : Card.Oracle_card.t =
      { name = "Face-down creature"
      ; mana_cost = Card.Mana_cost.zero
      ; types = [ Creature ]
      ; is_legendary = false
      ; oracle_text = "Ward {2}"
      ; color_identity = []
      ; power = Some 2
      ; toughness = Some 2
      ; keywords = []
      ; effect_spec = Vanilla_creature
      }
    in
    { kind = Face_down_disguise; oracle; printed = Cr_mana_cost.zero; spell = Resolve Nop }
  ;;
end

module Card_def = struct
  type t =
    { name : string
    ; coverage : Coverage_tier.t
    ; is_planeswalker : bool
    ; mana_cost_override : Cr_mana_cost.t option
    ; extra_keywords : Cr_keyword.t list
    ; subtypes : Subtype.t list
    ; land_etb : Land_etb_condition.t
    ; mana_abilities : Mana_ability_spec.t list
    ; spell : Spell.t
    ; faces : Face_def.t
    ; alt_costs : Alt_cost.t list
    ; additional_costs : Additional_cost.t list
    ; cycling : Cr_mana_cost.t option
    ; channel : (Cr_mana_cost.t * Effect.t) option
    ; triggers : Trigger_def.t list
    ; activated : Activated_ability_def.t list
    ; statics : Static_def.t list
    }
  [@@deriving sexp, compare, equal]

  (* Check the envelope before decoding any constructors from a cached AST. *)
  let schema_version = 4
  let encode = sexp_of_t
  let decode = t_of_sexp

  let incompatible () =
    failwithf
      "Missing or incompatible Card_def schema_version (expected %d). Recompile the card overlay."
      schema_version
      ()
  ;;

  let sexp_of_t def : Sexp.t =
    List [ List [ Atom "schema_version"; Int.sexp_of_t schema_version ]
         ; List [ Atom "definition"; encode def ] ]
  ;;

  let t_of_sexp (sexp : Sexp.t) =
    match sexp with
    | List [ List [ Atom "schema_version"; Atom version ]; List [ Atom "definition"; body ] ]
      when String.equal version (Int.to_string schema_version) -> decode body
    | _ -> incompatible ()
  ;;

  let yojson_of_t def : Yojson.Safe.t =
    `Assoc [ "schema_version", `Int schema_version
           ; "definition", `String (Sexp.to_string_mach (encode def)) ]
  ;;

  let t_of_yojson : Yojson.Safe.t -> t = function
    | `Assoc [ "schema_version", `Int version; "definition", `String body ]
    | `Assoc [ "definition", `String body; "schema_version", `Int version ]
      when version = schema_version -> decode (Sexp.of_string body)
    | _ -> incompatible ()
  ;;

  let default ~name ~coverage : t =
    { name
    ; coverage
    ; is_planeswalker = false
    ; mana_cost_override = None
    ; extra_keywords = []
    ; subtypes = []
    ; land_etb = Land_etb_condition.Always_untapped
    ; mana_abilities = []
    ; spell = Resolve Nop
    ; faces = Single
    ; alt_costs = []
    ; additional_costs = []
    ; cycling = None
    ; channel = None
    ; triggers = []
    ; activated = []
    ; statics = []
    }
  ;;

  let with_spell_subtypes def =
    match def.spell with
    | Permanent_aura _ when not (List.mem def.subtypes Subtype.Aura ~equal:Subtype.equal) ->
      { def with subtypes = Aura :: def.subtypes }
    | Permanent_aura _ | Resolve _ -> def
  ;;

  let cast_faces def (card : Card.Oracle_card.t)
    : (Face_def.selected * Alt_cost.t option) list
    =
    let printed =
      Option.value_or_thunk def.mana_cost_override
        ~default:(fun () -> Cr_mana_cost.of_protocol card.mana_cost)
    in
    let primary oracle : Face_def.selected * Alt_cost.t option =
      { kind = Primary; oracle; printed; spell = def.spell }, None
    in
    match def.faces with
    | Single | Modal_land _ -> [ primary card ]
    | Split { front_text; other } ->
      let front =
        { card with name = Quadrille_core.Card_metadata.front_face_name def.name; oracle_text = front_text
        ; mana_cost = Card.Mana_cost.of_core (Cr_mana_cost.to_core printed) }
      in
      [ primary front; Face_def.alternate card Split_half other, None ]
    | Modal_spell back ->
      [ primary card; Face_def.alternate card Mdfc_back back, None ]
    | Disguisable _ ->
      (* CR 702.168. The face-down spell always costs {3}. Its
         face-up special action has the individual card's cost. *)
      [ primary card; Face_def.face_down, Some (Disguise Face_def.disguise_cost) ]
  ;;
end

module Bound_targets = struct
  (* A graveyard card has the same wire ID as a permanent. Retain its
     zone here, before erasing to the public protocol for a prompt. *)
  type recipient =
    | Player of Seat.t
    | Permanent of Ids.Card_instance_id.t
    | Graveyard_card of Ids.Card_instance_id.t
    | Stack_item of Ids.Stack_item_id.t

  type t =
    { rule : Target_spec.t
    ; first : recipient option
    ; others : recipient list
    }

  let recipient (spec : Target_spec.t) (target : Action.Target.t) =
    match spec, target with
    | (#Target_spec.player | `Damageable _), Player seat -> Player seat
    | #Target_spec.gy_card, Permanent id -> Graveyard_card id
    | (#Target_spec.permanent | `Damageable _ | `Spell_or_permanent _), Permanent id ->
      Permanent id
    | (#Target_spec.spell | `Single_target_stack_item | `Spell_or_permanent _), Stack_item id ->
      Stack_item id
    | _ -> invalid_arg "Chosen target does not belong to the binding domain"
  ;;

  let bind ?additional rule target =
    let first =
      match rule, target with
      | `No_target, None -> None
      | #Target_spec.chosen, None -> invalid_arg "Missing chosen target"
      | _, Some target -> Some (recipient rule target)
    in
    let others =
      Option.value_map additional ~default:[] ~f:(fun (filter, targets) ->
        List.map targets ~f:(recipient filter))
    in
    { rule; first; others }
  ;;

  let for_ability (body : Effect.t) target =
    match body, target with
    | (Up_to_one_target _ | Reconfigure_toggle), None -> bind `No_target None
    | _ -> bind (Effect.target body) target
  ;;

  let to_action : recipient -> Action.Target.t = function
    | Player seat -> Player seat
    | Permanent id | Graveyard_card id -> Permanent id
    | Stack_item id -> Stack_item id
  ;;

  let rule t = t.rule
  let primary t = Option.map t.first ~f:to_action
  let additional t = List.map t.others ~f:to_action
end

module Cast_plan = struct
  type t =
    { obj_id : Ids.Card_instance_id.t
    ; from_zone : Zone.t
    ; face : Face_def.selected
    ; spell : Spell.t
    ; alt_cost : Alt_cost.t option
    ; additional_costs : Additional_cost.t list
    ; chosen_x : int option
    ; targets : Bound_targets.t
    }

  let spell (face : Face_def.selected) = function
    | Some (Alt_cost.Overload { body; _ }) -> Spell.Resolve (Untargeted_effect.body body)
    | Some (Flashback _ | Warp _ | Disguise _ | Free_if_commander
           | Without_paying_mana_cost | Bolas_citadel_life)
    | None -> face.spell
  ;;

  let create ~obj_id ~from_zone ~face ~alt_cost ~additional_costs ~target =
    let spell = spell face alt_cost in
    let targets = Bound_targets.bind (Spell.target spell) target in
    { obj_id; from_zone; face; spell; alt_cost; additional_costs; chosen_x = None; targets }
  ;;

  (* CR 601.2b–c. Resolve the mode before binding its targets. Copies
     inherit this announcement even if their targets subsequently change. *)
  let announce ?modes t ~target ~additional =
    let spell =
      match modes, t.spell with
      | None, spell -> spell
      | Some chosen, Resolve (Modal { modes; min_choices; max_choices; _ }) ->
        let count = List.length chosen in
        if count < min_choices || count > max_choices
           || not (List.for_all chosen ~f:(List.mem modes ~equal:[%equal: string * Effect.t]))
        then invalid_arg "Invalid mode selection";
        Spell.Resolve (Sequence (List.map chosen ~f:snd))
      | Some _, _ -> invalid_arg "Modes require a modal spell"
    in
    let rule =
      match spell, target with
      | Resolve Clever_concealment, Some _ ->
        `Permanent (Object_filter.And [ Controlled_by You; Not (Has_type Land) ])
      | _ -> Spell.target spell
    in
    let targets = Bound_targets.bind ?additional rule target in
    { t with spell; targets }
  ;;

  let requires_x t =
    t.face.printed.x_count > 0
    || Option.exists t.alt_cost ~f:(fun alt -> (Alt_cost.mana alt).x_count > 0)
    || List.exists t.additional_costs ~f:(function
      | Pay_x_life -> true
      | Offspring cost -> cost.x_count > 0
      | Pay_life_or_discard _ | Retrace_discard_land -> false)
  ;;

  let choose_x t x =
    if not (requires_x t) || Option.is_some t.chosen_x || x < 0
    then invalid_arg "Invalid or duplicate X binding";
    { t with chosen_x = Some x }
  ;;

  let mana_value t =
    let cost = t.face.printed in
    if cost.x_count > 0 then Cr_mana_cost.mana_value ~x:(Option.value_exn t.chosen_x) cost
    else Cr_mana_cost.mana_value cost
  ;;
end

let base_def
  ~coverage
  ?(is_planeswalker = false)
  ?mana_cost_override
  ?(extra_keywords = [])
  ?(subtypes = [])
  ?(land_etb = Land_etb_condition.Always_untapped)
  ?(mana_abilities = [])
  ?(spell = Spell.Resolve Nop)
  ?(faces = Face_def.Single)
  ?(alt_costs = [])
  ?(additional_costs = [])
  ?cycling
  ?channel
  ?(triggers = [])
  ?(activated = [])
  ?(statics = [])
  name
  : Card_def.t
  =
  { name
  ; coverage
  ; is_planeswalker
  ; mana_cost_override
  ; extra_keywords
  ; subtypes
  ; land_etb
  ; mana_abilities
  ; spell
  ; faces
  ; alt_costs
  ; additional_costs
  ; cycling
  ; channel
  ; triggers
  ; activated
  ; statics
  }
;;

let trig
  ?(once_per_turn = false)
  ?(requires_untapped = false)
  ?(condition = Trigger_condition.Always)
  ?optional_payment
  ~label
  event
  body
  : Trigger_def.t
  =
  { event; label; body; once_per_turn; requires_untapped; condition; optional_payment }
;;

let act
  ?(cost = Activation_cost.empty)
  ?(timing = Activated_ability_def.Instant_speed)
  ?(once_per_turn = false)
  ?(from_zone = Zone.Battlefield)
  ~label
  body
  : Activated_ability_def.t
  =
  { label; cost; timing; once_per_turn; from_zone; body }
;;

let turn_face_up mana =
  act ~label:"Turn face up" ~cost:{ Activation_cost.empty with mana } Turn_face_up
;;

let mc = Cr_mana_cost.make

let mana_land_face name color entry =
  let etb, entry_text =
    match entry with
    | `Untapped -> Land_etb_condition.Always_untapped, ""
    | `Tapped -> Always_tapped, "This land enters tapped.\n"
    | `Pay_three ->
      Bolt_pay_3_life,
      "As this land enters, you may pay 3 life. If you don't, it enters tapped.\n"
  in
  Face_def.Modal_land
    { name; colors = [ color ]; land_types = []; is_legendary = false; etb
    ; oracle_text = entry_text ^ sprintf "{T}: Add {%s}." (Card.Color.to_symbol color) }
;;

let basic_land name blt =
  base_def
    ~coverage:Full
    name
    ~subtypes:[ Basic blt ]
    ~mana_abilities:[ Simple_colors [ Basic_land_type.color blt ] ]
;;

let shock_land name b1 b2 =
  base_def
    ~coverage:Full
    name
    ~subtypes:[ Basic b1; Basic b2 ]
    ~land_etb:Shock_pay_2_life
    ~mana_abilities:[ Simple_colors [ Basic_land_type.color b1; Basic_land_type.color b2 ] ]
;;

let bond_land name c1 c2 =
  base_def
    ~coverage:Full
    name
    ~land_etb:Untapped_if_two_or_more_opponents
    ~mana_abilities:[ Simple_colors [ c1; c2 ] ]
;;

let slow_land name c1 c2 =
  base_def
    ~coverage:Full
    name
    ~land_etb:Untapped_if_two_or_more_other_lands
    ~mana_abilities:[ Simple_colors [ c1; c2 ] ]
;;

let fast_land name c1 c2 =
  base_def
    ~coverage:Full
    name
    ~land_etb:Untapped_if_two_or_fewer_other_lands
    ~mana_abilities:[ Simple_colors [ c1; c2 ] ]
;;

let check_land name b1 b2 =
  base_def
    ~coverage:Full
    name
    ~land_etb:(Untapped_if_controls_basic_type [ b1; b2 ])
    ~mana_abilities:[ Simple_colors [ Basic_land_type.color b1; Basic_land_type.color b2 ] ]
;;

let pain_land name c1 c2 =
  base_def ~coverage:Full name ~mana_abilities:[ Pain [ c1; c2 ] ]
;;

let filter_land name c1 c2 =
  base_def ~coverage:Full name ~mana_abilities:[ Filter (c1, c2) ]
;;

let signet_land name c1 c2 =
  base_def ~coverage:Full name ~mana_abilities:[ Signet (c1, c2) ]
;;

let horizon_land name c1 c2 =
  base_def
    ~coverage:Full
    name
    ~mana_abilities:[ Horizon [ c1; c2 ] ]
    ~activated:
      [ act
          ~label:"Sacrifice: Draw a card"
          ~cost:{ Activation_cost.empty with mana = mc ~generic:1 []; tap_self = true; sacrifice_self = true }
          (Draw 1)
      ]
;;

let surveil_land name b1 b2 =
  base_def
    ~coverage:Full
    name
    ~subtypes:[ Basic b1; Basic b2 ]
    ~land_etb:Always_tapped
    ~mana_abilities:[ Simple_colors [ Basic_land_type.color b1; Basic_land_type.color b2 ] ]
    ~triggers:[ trig ~label:(name ^ " surveil 1") (Trigger_event.enters Self) (Surveil 1) ]
;;

let talisman name c1 c2 =
  base_def ~coverage:Full name ~mana_abilities:[ Pain [ c1; c2 ] ]
;;

let signet_artifact name c1 c2 =
  base_def ~coverage:Full name ~mana_abilities:[ Signet (c1, c2) ]
;;

let overload cost body : Alt_cost.t =
  Overload { cost; body = Untargeted_effect.create body |> Result.ok_or_failwith }
;;

let free_equip =
  act ~label:"Equip {0}" ~timing:Sorcery_speed Equip_self_to_target
;;

let fumarole_switch = act ~label:"Switch power and toughness" Switch_power_toughness

let mantle_pump =
  act ~label:"{3}, Untap: +2/+2" ~cost:{ Activation_cost.empty with mana = mc ~generic:3 [] } Mantle_pump
;;

let ping =
  act
    ~label:"Deal 1 damage"
    ~cost:{ Activation_cost.empty with tap_self = true }
    (Deal_damage_to_target (`Damageable (Player_rel.Any, Object_filter.Any), 1))
;;

(* Named Commander lists use the same definitions in the table, simulator
   and replays. Keep shared cycles and repeated effects in one place. *)
let fetch_land name first second =
  base_def ~coverage:Full name
    ~activated:
      [ act
          ~label:(sprintf "Fetch %s or %s"
                    (Basic_land_type.to_string first) (Basic_land_type.to_string second))
          ~cost:{ Activation_cost.empty with tap_self = true; pay_life = 1; sacrifice_self = true }
          (Search_land_to_battlefield
             { basic_only = false; subtypes = Some [ first; second ]; tapped = false })
      ]
;;

let guild_deck_defs =
  let open Card.Color in
  let card = base_def ~coverage:Full in
  let creature ?extra_keywords ?triggers ?activated ?statics ?mana_abilities ?mana_cost_override name types =
    card name ?extra_keywords ?triggers ?activated ?statics ?mana_abilities ?mana_cost_override
      ~subtypes:(List.map types ~f:(fun t -> Subtype.Creature_type t))
  in
  let token ?(keywords = []) name colors size : Token_spec.t =
    { Token_spec.soldier_1_1_tapped with name = name ^ " Token"; tapped = false; colors; keywords
    ; subtypes = String.split name ~on:' ' |> List.map ~f:(fun s -> Subtype.Creature_type s)
    ; power = Some size; toughness = Some size }
  in
  let make count token : Effect.t = Create_tokens { token; count; recipient = `Controller } in
  let soldiers n = make n (token "Soldier" [ W ] 1) in
  let goblins n = make n (token "Goblin" [ R ] 1) in
  let zombies n = make n (token "Zombie" [ B ] 2) in
  let saproling = make 1 (token "Saproling" [ G ] 1) in
  let pump power toughness : Effect.t =
    Pump_all_own_creatures { power; toughness; permanent_counters = false }
  in
  let lord ?(other_only = false) ?subtype ?(opp_only = false) power toughness keywords : Static_def.t =
    Lord_buff { power; toughness; keywords; other_only; subtype; opp_only }
  in
  let haste = lord 0 0 [ Haste ] in
  let other_trample = lord ~other_only:true 0 0 [ Trample ] in
  let attack = trig ~label:"Battle cry" (Trigger_event.attacks ~attacker:Self ()) Battle_cry in
  let destroy target : Effect.t = Destroy_target { target; cant_regenerate = false } in
  let counter target : Effect.t =
    Counter_target_spell { target; unless_pay = None; give_tokens = None; arcane_denial = false }
  in
  let destroy_all : Effect.t =
    Board_wipe_creatures { gain_life_per_destroyed = false; nonartifact_only = false; exile = false }
  in
  let land_search : Effect.t =
    Search_land_to_battlefield { basic_only = true; subtypes = None; tapped = true }
  in
  let forest_search : Effect.t =
    Search_land_to_battlefield { basic_only = false; subtypes = Some [ Forest ]; tapped = false }
  in
  let sac_self ?(mana = Cr_mana_cost.zero) label eff =
    act ~label ~cost:{ Activation_cost.empty with mana; sacrifice_self = true } eff
  in
  let sac_creature ?(mana = Cr_mana_cost.zero) label eff =
    act ~label ~cost:{ Activation_cost.empty with mana; sacrifice_creatures = 1 } eff
  in
  let edict : Effect.t = Each_opp_sacrifices_creature { nontoken_only = false; token_only = false } in
  let cutthroat = trig ~label:"Each opponent loses 1, gain 1" (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You ]))
      (Sequence [ Each_opp_loses_life 1; Gain_life 1 ]) in
  let firebreathing = act ~label:"{R}: +1/+0" ~cost:{ Activation_cost.empty with mana = mc [ R ] }
      (Pump_self_eot (1, 0)) in
  [ (* Commanders *)
    base_def ~coverage:Full "Grand Arbiter Augustin IV"
      ~subtypes:[ Creature_type "Human"; Creature_type "Advisor" ]
      ~statics:
        [ Cost_reduction { card_types = []; colors = [ W ]; amount = 1 }
        ; Cost_reduction { card_types = []; colors = [ U ]; amount = 1 }
        ; Opponent_spell_tax 1 ]
  ; base_def ~coverage:Full "Aurelia, the Warleader"
      ~subtypes:[ Creature_type "Angel" ] ~extra_keywords:[ Flying; Vigilance; Haste ]
      ~triggers:[ trig ~label:"Aurelia — untap and add a combat" (Trigger_event.attacks ~attacker:Self ~first_time:true ()) Aurelia_attack ]
  ; base_def ~coverage:Full "Meren of Clan Nel Toth"
      ~subtypes:[ Creature_type "Human"; Creature_type "Shaman" ]
      ~triggers:
        [ trig ~label:"Meren — gain experience" (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You; Not Self ])) Gain_experience
        ; trig ~label:"Meren — return a creature"
            (Trigger_event.Step_begins (End_step, You)) Meren_end_step ]
  ; base_def ~coverage:Full "Ruric Thar, the Unbowed"
      ~subtypes:[ Creature_type "Ogre"; Creature_type "Warrior" ]
      ~extra_keywords:[ Reach; Vigilance ] ~statics:[ Must_attack ]
      ~triggers:[ trig ~label:"Ruric Thar — 6 damage to caster" (Trigger_event.cast ~caster:Any (Not (Has_type Creature)))
                    (Deal_damage_to_affected_player 6) ]

  (* Mana bases *)
  ; shock_land "Overgrown Tomb" Swamp Forest
  ; shock_land "Stomping Ground" Mountain Forest
  ; bond_land "Undergrowth Stadium" B G
  ; bond_land "Spire Garden" R G
  ; check_land "Woodland Cemetery" Swamp Forest
  ; check_land "Rootbound Crag" Mountain Forest
  ; pain_land "Llanowar Wastes" B G
  ; pain_land "Karplusan Forest" R G
  ; slow_land "Deathcap Glade" B G
  ; slow_land "Rockfall Vale" R G
  ; filter_land "Twilight Mire" B G
  ; filter_land "Fire-Lit Thicket" R G
  ; fetch_land "Flooded Strand" Plains Island
  ; fetch_land "Arid Mesa" Mountain Plains
  ; fetch_land "Verdant Catacombs" Swamp Forest
  ; fetch_land "Wooded Foothills" Mountain Forest
  ; surveil_land "Meticulous Archive" Plains Island
  ; surveil_land "Elegant Parlor" Mountain Plains
  ; surveil_land "Underground Mortuary" Swamp Forest
  ; surveil_land "Commercial District" Mountain Forest
  ; horizon_land "Sunbaked Canyon" R W
  ; horizon_land "Nurturing Peatland" B G
  ; signet_artifact "Azorius Signet" W U
  ; signet_artifact "Boros Signet" R W

  (* Control, card advantage and interaction *)
  ; creature "Wall of Omens" [ "Wall" ] ~extra_keywords:[ Defender ]
      ~triggers:[ trig ~label:"Wall of Omens — draw" (Trigger_event.enters Self) (Draw 1) ]
  ; card "Rhystic Study" ~triggers:
      [ trig ~label:"Rhystic Study" ~optional_payment:(Affected_player_may_pay_to_prevent 1)
          (Trigger_event.cast ~caster:Opponent Any) (May (Draw 1)) ]
  ; card "Sphinx's Revelation" ~mana_cost_override:(mc ~x_count:1 [ W; U; U ])
      ~spell:(Resolve (Sequence [ Gain_life_x; Draw_x ]))
  ; card "Dovin's Veto" ~statics:[ Cant_be_countered ]
      ~spell:(Resolve (counter (`Spell (Object_filter.Not (Has_type Creature)))))
  ; card "Absorb" ~spell:(Resolve (Sequence [ counter (`Spell Object_filter.Any); Gain_life 3 ]))
  ; card "Supreme Verdict" ~statics:[ Cant_be_countered ] ~spell:(Resolve destroy_all)
  ; creature "Windborn Muse" [ "Spirit" ] ~extra_keywords:[ Flying ] ~statics:[ Attack_tax_fixed 2 ]
  ; creature "Cloudblazer" [ "Human"; "Scout" ] ~extra_keywords:[ Flying ]
      ~triggers:[ trig ~label:"Cloudblazer" (Trigger_event.enters Self) (Sequence [ Gain_life 2; Draw 2 ]) ]
  ; creature "Azorius Skyguard" [ "Human"; "Knight" ] ~extra_keywords:[ Flying; First_strike ]
      ~statics:[ lord ~opp_only:true (-1) 0 [] ]
  ; creature "Drogskol Reaver" [ "Spirit" ] ~extra_keywords:[ Flying; Double_strike; Lifelink ]
      ~triggers:[ trig ~label:"Drogskol Reaver — draw" (Trigger_event.Life_change (You, `Gain)) (Draw 1) ]

  (* Combat, tokens and anthems *)
  ; card "Skullclamp" ~subtypes:[ Equipment ] ~statics:[ Equipment_bonus (1, -1) ]
      ~activated:[ act ~label:"Equip {1}" ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [] }
                     ~timing:Sorcery_speed Equip_self_to_target ]
      ~triggers:[ trig ~label:"Skullclamp — draw two" (Trigger_event.Dies (And [ Has_type Creature; Attached_to_source ])) (Draw 2) ]
  ; creature "Welcoming Vampire" [ "Vampire" ] ~extra_keywords:[ Flying ]
      ~triggers:[ trig ~label:"Welcoming Vampire — draw" ~once_per_turn:true
                    (Trigger_event.enters ~controller:You (And [ Has_type Creature; Not Self; Power (Le, Const 2) ])) (Draw 1) ]
  ; creature "Aurelia, the Law Above" [ "Angel" ] ~extra_keywords:[ Flying; Vigilance; Haste ]
      ~triggers:
        [ trig ~label:"Aurelia — draw" (Trigger_event.attacks ~minimum:3 ()) (Draw 1)
        ; trig ~label:"Aurelia — damage and gain life" (Trigger_event.attacks ~minimum:5 ())
            (Sequence [ Deal_damage_each_opponent 3; Gain_life 3 ]) ]
  ; card "Rip Apart" ~spell:(Resolve (Modal
      { header = "Rip Apart"; min_choices = 1; max_choices = 1
      ; modes =
          [ "Deal 3 damage", Deal_damage_to_target (`Damageable_permanent Object_filter.Any, 3)
          ; "Destroy an artifact or enchantment", (destroy (`Permanent (Object_filter.Or [ Has_type Artifact; Has_type Enchantment ]))) ] }))
  ; card "Hour of Reckoning" ~extra_keywords:[ Convoke ] ~spell:(Resolve Hour_of_reckoning)
  ; card "Raise the Alarm" ~spell:(Resolve (soldiers 2))
  ; creature "Resolute Reinforcements" [ "Human"; "Soldier" ] ~extra_keywords:[ Flash ]
      ~triggers:[ trig ~label:"Create a Soldier" (Trigger_event.enters Self) (soldiers 1) ]
  ; creature "Goblin Instigator" [ "Goblin"; "Rogue" ]
      ~triggers:[ trig ~label:"Create a Goblin" (Trigger_event.enters Self) (goblins 1) ]
  ; card "Dragon Fodder" ~spell:(Resolve (goblins 2))
  ; card "Krenko's Command" ~spell:(Resolve (goblins 2))
  ; card "Hordeling Outburst" ~spell:(Resolve (goblins 3))
  ; card "Captain's Call" ~spell:(Resolve (soldiers 3))
  ; card "Heroic Reinforcements"
      ~spell:(Resolve (Sequence [ soldiers 2; pump 1 1; Grant_keywords_own_creatures_eot [ Haste ] ]))
  ; creature "Captain of the Watch" [ "Human"; "Soldier" ] ~extra_keywords:[ Vigilance ]
      ~statics:[ lord ~other_only:true ~subtype:(Creature_type "Soldier") 1 1 [ Vigilance ] ]
      ~triggers:[ trig ~label:"Create three Soldiers" (Trigger_event.enters Self) (soldiers 3) ]
  ; card "Secure the Wastes" ~mana_cost_override:(mc ~x_count:1 [ W ])
      ~spell:(Resolve (Create_x_tokens (token "Warrior" [ W ] 1)))
  ; creature "Swiftblade Vindicator" [ "Human"; "Soldier" ] ~extra_keywords:[ Double_strike; Vigilance; Trample ]
  ; creature "Boros Swiftblade" [ "Human"; "Soldier" ] ~extra_keywords:[ Double_strike ]
  ; creature "Accorder Paladin" [ "Human"; "Knight" ] ~triggers:[ attack ]
  ; creature "Goblin Wardriver" [ "Goblin"; "Warrior" ] ~triggers:[ attack ]
  ; creature "Honored Crop-Captain" [ "Human"; "Warrior" ] ~triggers:[ attack ]
  ; creature "Tajic, Blade of the Legion" [ "Human"; "Soldier" ] ~extra_keywords:[ Indestructible ]
      ~triggers:[ trig ~label:"Tajic — battalion" (Trigger_event.attacks ~attacker:Self ~minimum:3 ()) (Pump_self_eot (5, 5)) ]
  ; creature "Goldnight Commander" [ "Human"; "Cleric"; "Soldier" ]
      ~triggers:[ trig ~label:"Goldnight Commander" (Trigger_event.enters ~controller:You (And [ Has_type Creature; Not Self ])) (pump 1 1) ]
  ; card "Impact Tremors" ~triggers:[ trig ~label:"Impact Tremors" (Trigger_event.enters ~controller:You (Has_type Creature)) (Deal_damage_each_opponent 1) ]
  ; creature "Witty Roastmaster" [ "Devil"; "Citizen" ]
      ~triggers:[ trig ~label:"Witty Roastmaster" (Trigger_event.enters ~controller:You (And [ Has_type Creature; Not Self ])) (Deal_damage_each_opponent 1) ]
  ; card "Warleader's Call" ~statics:[ lord 1 1 [] ]
      ~triggers:[ trig ~label:"Warleader's Call" (Trigger_event.enters ~controller:You (Has_type Creature)) (Deal_damage_each_opponent 1) ]
  ; card "Glorious Anthem" ~statics:[ lord 1 1 [] ]
  ; card "Fervor" ~statics:[ haste ]
  ; card "Rally the Peasants" ~alt_costs:[ Flashback (mc ~generic:2 [ R ]) ] ~spell:(Resolve (pump 2 0))
  ; card "True Conviction" ~statics:[ lord 0 0 [ Double_strike; Lifelink ] ]
  ; card "Assemble the Legion" ~triggers:[ trig ~label:"Assemble the Legion" (Trigger_event.Step_begins (Upkeep, You)) Assemble_the_legion ]
  ; card "Cathars' Crusade" ~triggers:[ trig ~label:"Cathars' Crusade" (Trigger_event.enters ~controller:You (Has_type Creature))
      (Pump_all_own_creatures { power = 1; toughness = 1; permanent_counters = true }) ]
  ; card "Make a Stand" ~spell:(Resolve (Sequence [ pump 1 0; Grant_keywords_own_creatures_eot [ Indestructible ] ]))

  (* Ramp, landfall and card draw *)
  ; creature "Solemn Simulacrum" [ "Golem" ]
      ~triggers:
        [ trig ~label:"Solemn Simulacrum — find a basic" (Trigger_event.enters Self) (May land_search)
        ; trig ~label:"Solemn Simulacrum — draw" (Trigger_event.Dies Self) (May (Draw 1)) ]
  ; creature "Birds of Paradise" [ "Bird" ] ~extra_keywords:[ Flying ] ~mana_abilities:[ Any_color ]
  ; creature "Llanowar Elves" [ "Elf"; "Druid" ] ~mana_abilities:[ Simple_colors [ G ] ]
  ; creature "Elvish Mystic" [ "Elf"; "Druid" ] ~mana_abilities:[ Simple_colors [ G ] ]
  ; creature "Fyndhorn Elves" [ "Elf"; "Druid" ] ~mana_abilities:[ Simple_colors [ G ] ]
  ; creature "Llanowar Tribe" [ "Elf"; "Druid" ]
      ~mana_abilities:
        [ Colored_amount { colors = [ G ]; amount = 3; any_color = false; life_cost = 0; sacrifice_self = false } ]
  ; creature "Skull Prophet" [ "Human"; "Druid" ] ~mana_abilities:[ Simple_colors [ B; G ] ]
      ~activated:[ act ~label:"Mill two" ~cost:{ Activation_cost.empty with tap_self = true } (Mill_self 2) ]
  ; creature "Zhur-Taa Druid" [ "Human"; "Druid" ] ~mana_abilities:[ Simple_colors [ G ] ]
      ~triggers:[ trig ~label:"Zhur-Taa Druid" (Trigger_event.Tapped_for_mana Self) (Deal_damage_each_opponent 1) ]
  ; creature "Sakura-Tribe Elder" [ "Snake"; "Shaman" ]
      ~activated:[ sac_self "Find a basic land" land_search ]
  ; creature "Dawntreader Elk" [ "Elk" ]
      ~activated:[ sac_self ~mana:(mc [ G ]) "Find a basic land" land_search ]
  ; creature "Wood Elves" [ "Elf"; "Scout" ]
      ~triggers:[ trig ~label:"Wood Elves — find a Forest" (Trigger_event.enters Self) forest_search ]
  ; creature "Farhaven Elf" [ "Elf"; "Druid" ]
      ~triggers:[ trig ~label:"Farhaven Elf — find a basic" (Trigger_event.enters Self) (May land_search) ]
  ; creature "Llanowar Visionary" [ "Elf"; "Druid" ] ~mana_abilities:[ Simple_colors [ G ] ]
      ~triggers:[ trig ~label:"Llanowar Visionary — draw" (Trigger_event.enters Self) (Draw 1) ]
  ; card "Nature's Lore" ~spell:(Resolve forest_search)
  ; card "Three Visits" ~spell:(Resolve forest_search)
  ; card "Skyshroud Claim" ~spell:(Resolve (Search_library
      { card_types = [ Land ]; basic_only = false; land_subtypes = Some [ Forest ]
      ; to_zone = Battlefield; to_top = false; tapped = false; count = 2 }))
  ; creature "Elvish Visionary" [ "Elf"; "Shaman" ]
      ~triggers:[ trig ~label:"Elvish Visionary — draw" (Trigger_event.enters Self) (Draw 1) ]
  ; creature "Wall of Blossoms" [ "Plant"; "Wall" ] ~extra_keywords:[ Defender ]
      ~triggers:[ trig ~label:"Wall of Blossoms — draw" (Trigger_event.enters Self) (Draw 1) ]
  ; card "Harmonize" ~spell:(Resolve (Draw 3))
  ; creature "Beast Whisperer" [ "Elf"; "Druid" ]
      ~triggers:[ trig ~label:"Beast Whisperer — draw" (Trigger_event.cast (Has_type Creature)) (Draw 1) ]
  ; creature "Primordial Sage" [ "Spirit" ]
      ~triggers:[ trig ~label:"Primordial Sage — draw" (Trigger_event.cast (Has_type Creature)) (May (Draw 1)) ]
  ; creature "Soul of the Harvest" [ "Elemental" ] ~extra_keywords:[ Trample ]
      ~triggers:[ trig ~label:"Soul of the Harvest" (Trigger_event.enters ~controller:You (And [ Has_type Creature; Not Self; Not Token ])) (May (Draw 1)) ]
  ; creature "Garruk's Packleader" [ "Beast" ]
      ~triggers:[ trig ~label:"Garruk's Packleader" (Trigger_event.enters ~controller:You (And [ Has_type Creature; Not Self; Power (Ge, Const 3) ])) (May (Draw 1)) ]
  ; card "Elemental Bond" ~triggers:[ trig ~label:"Elemental Bond" (Trigger_event.enters ~controller:You (And [ Has_type Creature; Power (Ge, Const 3) ])) (Draw 1) ]
  ; card "Garruk's Uprising" ~statics:[ lord 0 0 [ Trample ] ]
      ~triggers:
        [ trig ~label:"Garruk's Uprising — enter" ~condition:Controller_controls_power_four_or_more (Trigger_event.enters Self) (Draw 1)
        ; trig ~label:"Garruk's Uprising — draw" (Trigger_event.enters ~controller:You (And [ Has_type Creature; Power (Ge, Const 4) ])) (Draw 1) ]
  ; creature "Rampaging Baloths" [ "Beast" ] ~extra_keywords:[ Trample ]
      ~triggers:[ trig ~label:"Rampaging Baloths — landfall" (Trigger_event.enters ~controller:You (Has_type Land)) (make 1 (token "Beast" [ G ] 4)) ]

  (* Sacrifice, death triggers and graveyard recursion *)
  ; creature "Viscera Seer" [ "Vampire"; "Wizard" ] ~activated:[ sac_creature "Scry 1" (Scry 1) ]
  ; creature "Carrion Feeder" [ "Zombie" ] ~statics:[ Cant_block ]
      ~activated:[ sac_creature "Add a +1/+1 counter" (Add_counters_self (Plus_one, 1)) ]
  ; creature "Bloodthrone Vampire" [ "Vampire" ]
      ~activated:[ sac_creature "Bloodthrone Vampire gets +2/+2" (Pump_self_eot (2, 2)) ]
  ; card "Vampiric Rites"
      ~activated:[ sac_creature ~mana:(mc ~generic:1 [ B ]) "Gain 1 life, draw" (Sequence [ Gain_life 1; Draw 1 ]) ]
  ; card "Attrition"
      ~activated:[ sac_creature ~mana:(mc [ B ]) "Destroy a nonblack creature" (destroy (`Creature (Object_filter.Not (Has_color B)))) ]
  ; creature "Spore Frog" [ "Frog" ]
      ~activated:[ sac_self "Prevent combat damage" Prevent_combat_damage_this_turn ]
  ; creature "Blood Artist" [ "Vampire" ]
      ~triggers:[ trig ~label:"Blood Artist" (Trigger_event.Dies (Has_type Creature))
                    (Sequence [ Target_player_loses_life (`Player Player_rel.Any, 1); Gain_life 1 ]) ]
  ; creature "Zulaport Cutthroat" [ "Human"; "Rogue"; "Ally" ] ~triggers:[ cutthroat ]
  ; card "Bastion of Remembrance"
      ~triggers:[ trig ~label:"Create a Human Soldier" (Trigger_event.enters Self) (make 1 (token "Human Soldier" [ W ] 1)); cutthroat ]
  ; creature "Poison-Tip Archer" [ "Elf"; "Archer" ] ~extra_keywords:[ Reach; Deathtouch ]
      ~triggers:[ trig ~label:"Poison-Tip Archer" (Trigger_event.Dies (And [ Has_type Creature; Not Self ])) (Each_opp_loses_life 1) ]
  ; creature "Kokusho, the Evening Star" [ "Dragon"; "Spirit" ] ~extra_keywords:[ Flying ]
      ~triggers:[ trig ~label:"Kokusho" (Trigger_event.Dies Self) (Drain_each_opponent 5) ]
  ; card "Phyrexian Arena"
      ~triggers:[ trig ~label:"Phyrexian Arena" (Trigger_event.Step_begins (Upkeep, You)) (Sequence [ Draw 1; Lose_life 1 ]) ]
  ; card "Moldervine Reclamation"
      ~triggers:[ trig ~label:"Moldervine Reclamation" (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You ])) (Sequence [ Gain_life 1; Draw 1 ]) ]
  ; card "Golgari Germination" ~triggers:[ trig ~label:"Golgari Germination" (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You; Not Token ])) saproling ]
  ; creature "Deathbloom Thallid" [ "Fungus" ] ~triggers:[ trig ~label:"Create a Saproling" (Trigger_event.Dies Self) saproling ]
  ; creature "Doomed Dissenter" [ "Human" ] ~triggers:[ trig ~label:"Create a Zombie" (Trigger_event.Dies Self) (zombies 1) ]
  ; creature "Feral Prowler" [ "Cat" ] ~triggers:[ trig ~label:"Feral Prowler — draw" (Trigger_event.Dies Self) (Draw 1) ]
  ; creature "Stitcher's Supplier" [ "Zombie" ]
      ~triggers:
        [ trig ~label:"Stitcher's Supplier — enter" (Trigger_event.enters Self) (Mill_self 3)
        ; trig ~label:"Stitcher's Supplier — die" (Trigger_event.Dies Self) (Mill_self 3) ]
  ; creature "Mire Triton" [ "Zombie"; "Merfolk" ] ~extra_keywords:[ Deathtouch ]
      ~triggers:[ trig ~label:"Mire Triton" (Trigger_event.enters Self) (Sequence [ Mill_self 2; Gain_life 2 ]) ]
  ; creature "Grave Titan" [ "Giant" ] ~extra_keywords:[ Deathtouch ]
      ~triggers:
        [ trig ~label:"Grave Titan — enter" (Trigger_event.enters Self) (zombies 2)
        ; trig ~label:"Grave Titan — attack" (Trigger_event.attacks ~attacker:Self ()) (zombies 2) ]
  ; creature "Fleshbag Marauder" [ "Zombie"; "Warrior" ]
      ~triggers:[ trig ~label:"Fleshbag Marauder" (Trigger_event.enters Self) Each_player_sacrifices_creature ]
  ; creature "Merciless Executioner" [ "Orc"; "Warrior" ]
      ~triggers:[ trig ~label:"Merciless Executioner" (Trigger_event.enters Self) Each_player_sacrifices_creature ]
  ; card "Grave Pact" ~triggers:[ trig ~label:"Grave Pact" (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You ])) edict ]
  ; card "Dictate of Erebos" ~extra_keywords:[ Flash ]
      ~triggers:[ trig ~label:"Dictate of Erebos" (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You ])) edict ]
  ; creature "Butcher of Malakir" [ "Vampire"; "Warrior" ] ~extra_keywords:[ Flying ]
      ~triggers:[ trig ~label:"Butcher of Malakir" (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You ])) edict ]
  ; card "Regrowth" ~spell:(Resolve (Return_gy_card_to_hand (`Own_gy_card Object_filter.Any)))
  ; creature "Eternal Witness" [ "Human"; "Shaman" ]
      ~triggers:[ trig ~label:"Eternal Witness" (Trigger_event.enters Self)
                    (May (Return_gy_card_to_hand (`Own_gy_card Object_filter.Any))) ]
  ; creature "Gravedigger" [ "Zombie" ]
      ~triggers:[ trig ~label:"Gravedigger" (Trigger_event.enters Self)
                    (May (Return_gy_card_to_hand (`Own_gy_permanent (Object_filter.Has_type Creature)))) ]
  ; card "Reanimate"
      ~spell:(Resolve (Reanimate_gy_card { target = `Gy_permanent (Object_filter.Has_type Creature); tapped = false; lose_mv_life = true }))

  (* Removal and protection *)
  ; card "Lightning Bolt" ~spell:(Resolve (Deal_damage_to_target (`Damageable (Player_rel.Any, Object_filter.Any), 3)))
  ; card "Beast Within" ~spell:(Resolve (Destroy_target_and_give_token (`Permanent Object_filter.Any, (token "Beast" [ G ] 3))))
  ; card "Putrefy" ~spell:(Resolve (Destroy_target { target = `Permanent (Object_filter.Or [ Has_type Artifact; Has_type Creature ]); cant_regenerate = true }))
  ; card "Deathsprout" ~spell:(Resolve (Sequence [ (destroy (`Creature Object_filter.Any)); land_search ]))
  ; card "Blasphemous Act" ~statics:[ Cost_reduction_creature_count ] ~spell:(Resolve (Deal_damage_each_creature 13))
  ; card "Heroic Intervention" ~spell:(Resolve Heroic_intervention)
  ; creature "Caustic Caterpillar" [ "Insect" ]
      ~activated:[ sac_self ~mana:(mc ~generic:1 [ G ])
                     "Destroy an artifact or enchantment" (destroy (`Permanent (Object_filter.Or [ Has_type Artifact; Has_type Enchantment ]))) ]
  ; creature "Thrashing Brontodon" [ "Dinosaur" ]
      ~activated:[ sac_self ~mana:(mc ~generic:1 [])
                     "Destroy an artifact or enchantment" (destroy (`Permanent (Object_filter.Or [ Has_type Artifact; Has_type Enchantment ]))) ]
  ; creature "Reclamation Sage" [ "Elf"; "Shaman" ]
      ~triggers:[ trig ~label:"Reclamation Sage" (Trigger_event.enters Self) (May (destroy (`Permanent (Object_filter.Or [ Has_type Artifact; Has_type Enchantment ])))) ]
  ; creature "Ravenous Chupacabra" [ "Beast"; "Horror" ]
      ~triggers:[ trig ~label:"Ravenous Chupacabra" (Trigger_event.enters Self) (destroy (`Creature (Object_filter.Controlled_by Opponent))) ]
  ; creature "Flametongue Kavu" [ "Kavu" ]
      ~triggers:[ trig ~label:"Flametongue Kavu" (Trigger_event.enters Self) (Deal_damage_to_target (`Creature Object_filter.Any, 4)) ]
  ; creature "Tyrant of Kher Ridges" [ "Dragon" ] ~extra_keywords:[ Flying ] ~activated:[ firebreathing ]
      ~triggers:[ trig ~label:"Tyrant of Kher Ridges" (Trigger_event.enters Self) (Deal_damage_to_target (`Damageable (Player_rel.Any, Object_filter.Any), 4)) ]

  (* Large creatures, combat and finishers *)
  ; creature "Shivan Dragon" [ "Dragon" ] ~extra_keywords:[ Flying ] ~activated:[ firebreathing ]
  ; creature "Raging Regisaur" [ "Dinosaur" ]
      ~triggers:[ trig ~label:"Raging Regisaur" (Trigger_event.attacks ~attacker:Self ()) (Deal_damage_to_target (`Damageable (Player_rel.Any, Object_filter.Any), 1)) ]
  ; creature "Burning-Tree Emissary" [ "Human"; "Shaman" ] ~mana_cost_override:(mc ~hybrid:[ R, G; R, G ] [])
      ~triggers:[ trig ~label:"Burning-Tree Emissary" (Trigger_event.enters Self) (Sequence [ Add_mana (Color R, 1); Add_mana (Color G, 1) ]) ]
  ; creature "Rumbling Slum" [ "Elemental" ]
      ~triggers:[ trig ~label:"Rumbling Slum" (Trigger_event.Step_begins (Upkeep, You)) (Each_player_takes_damage 1) ]
  ; creature "Tuktuk Rubblefort" [ "Wall" ] ~extra_keywords:[ Defender; Reach ] ~statics:[ haste ]
  ; card "Fires of Yavimaya" ~statics:[ haste ]
      ~activated:[ sac_self "Give +2/+2" (Pump_target_eot (`Creature Object_filter.Any, 2, 2)) ]
  ; creature "Garruk's Companion" [ "Beast" ] ~extra_keywords:[ Trample ]
  ; creature "Colossal Dreadmaw" [ "Dinosaur" ] ~extra_keywords:[ Trample ]
  ; creature "Giant Solifuge" [ "Insect" ] ~mana_cost_override:(mc ~generic:2 ~hybrid:[ R, G; R, G ] [])
      ~extra_keywords:[ Trample; Haste; Shroud ]
  ; creature "Plated Crusher" [ "Beast" ] ~extra_keywords:[ Trample; Hexproof ]
  ; creature "Khenra Charioteer" [ "Jackal"; "Warrior" ] ~extra_keywords:[ Trample ] ~statics:[ other_trample ]
  ; creature "Aggressive Mammoth" [ "Elephant" ] ~extra_keywords:[ Trample ] ~statics:[ other_trample ]
  ; creature "Pelakka Wurm" [ "Wurm" ] ~extra_keywords:[ Trample ]
      ~triggers:
        [ trig ~label:"Pelakka Wurm — gain life" (Trigger_event.enters Self) (Gain_life 7)
        ; trig ~label:"Pelakka Wurm — draw" (Trigger_event.Dies Self) (Draw 1) ]
  ; creature "Prowling Serpopard" [ "Cat"; "Snake" ]
      ~statics:[ Cant_be_countered; Uncounterable_creatures None ]
  ; creature "Spellbreaker Behemoth" [ "Beast" ]
      ~statics:[ Cant_be_countered; Uncounterable_creatures (Some 5) ]
  ; creature "Carnage Tyrant" [ "Dinosaur" ] ~extra_keywords:[ Trample; Hexproof ] ~statics:[ Cant_be_countered ]
  ; creature "Terra Stomper" [ "Beast" ] ~extra_keywords:[ Trample ] ~statics:[ Cant_be_countered ]
  ; creature "Ghalta, Primal Hunger" [ "Elder"; "Dinosaur" ] ~extra_keywords:[ Trample ] ~statics:[ Cost_reduction_own_power ]
  ; creature "Ghalta, Stampede Tyrant" [ "Elder"; "Dinosaur" ] ~extra_keywords:[ Trample ]
      ~triggers:[ trig ~label:"Ghalta — put creatures onto the battlefield" (Trigger_event.enters Self) Put_creatures_from_hand ]
  ; creature "Goreclaw, Terror of Qal Sisma" [ "Bear" ] ~statics:[ Cost_reduction_power_four_or_more 2 ]
      ~triggers:[ trig ~label:"Goreclaw" (Trigger_event.attacks ~attacker:Self ()) Goreclaw_attack ]
  ; card "Overrun" ~spell:(Resolve (Sequence [ pump 3 3; Grant_keywords_own_creatures_eot [ Trample ] ]))
  ; card "Overwhelming Stampede" ~spell:(Resolve Overwhelming_stampede)
  ; creature "Pathbreaker Ibex" [ "Goat" ]
      ~triggers:[ trig ~label:"Pathbreaker Ibex" (Trigger_event.attacks ~attacker:Self ()) Overwhelming_stampede ]
  ; creature "Craterhoof Behemoth" [ "Beast" ] ~extra_keywords:[ Haste ]
      ~triggers:[ trig ~label:"Craterhoof Behemoth" (Trigger_event.enters Self) Craterhoof_etb ]
  ; creature "End-Raze Forerunners" [ "Boar" ] ~extra_keywords:[ Vigilance; Trample; Haste ]
      ~triggers:[ trig ~label:"End-Raze Forerunners" (Trigger_event.enters Self) End_raze_etb ]
  ]
;;

let all_card_defs : Card_def.t list =
  let open Card.Color in
  [ (* ==================== LANDS ==================== *)
    basic_land "Plains" Plains
  ; basic_land "Island" Island
  ; basic_land "Swamp" Swamp
  ; basic_land "Mountain" Mountain
  ; basic_land "Forest" Forest
  ; base_def ~coverage:Full "Ghost Town"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:[ act ~label:"Return to hand" ~timing:Opponent_turn_only Return_land_to_hand ]
  ; base_def ~coverage:Full "Wandering Fumarole"
      ~land_etb:Always_tapped ~mana_abilities:[ Simple_colors [ U; R ] ]
      ~activated:
        [ act ~label:"Become a 1/4 Elemental"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [ U; R ] } Animate_fumarole
        ]
  ; base_def ~coverage:Full "Reconnaissance"
      ~activated:[ act ~label:"Remove from combat and untap" Withdraw_attacker ]
  ; base_def ~coverage:Full "Instill Energy"
      ~subtypes:[ Aura ] ~spell:(Permanent_aura { enchant = `Creature Object_filter.Any })
      ~statics:[ Equipment_grant_keywords [ Attack_haste ] ]
      ~activated:[ act ~label:"Untap enchanted creature" ~timing:Your_turn_only ~once_per_turn:true Untap_enchanted ]
  ; base_def ~coverage:Full "Nature's Chosen"
      ~subtypes:[ Aura ] ~spell:(Permanent_aura { enchant = `Creature (Object_filter.Controlled_by You) })
      ~activated:
        [ act ~label:"Untap enchanted creature" ~timing:Your_turn_only ~once_per_turn:true Untap_enchanted
        ; act ~label:"Tap enchanted creature to untap permanent" ~once_per_turn:true
            Tap_enchanted_to_untap
        ]
  ; base_def ~coverage:Full "Lightning Greaves"
      ~subtypes:[ Equipment ] ~statics:[ Equipment_grant_keywords [ Haste; Shroud ] ]
      ~activated:[ free_equip ]
  ; base_def ~coverage:Full "Grafted Wargear"
      ~subtypes:[ Equipment ] ~statics:[ Equipment_bonus (3, 2); Sacrifice_when_unattached ]
      ~activated:[ free_equip ]
  ; base_def ~coverage:Full "Leather Armor"
      ~subtypes:[ Equipment ]
      ~statics:[ Equipment_bonus (0, 1); Equipment_grant_keywords [ Ward 1 ] ]
      ~activated:[ { free_equip with once_per_turn = true } ]
  ; base_def ~coverage:Full "Umbral Mantle"
      ~statics:[ Grant_attached_untap_pump ]
      ~subtypes:[ Equipment ] ~activated:[ free_equip ]
  ; base_def ~coverage:Full "Puresteel Paladin"
      ~statics:[ Metalcraft_free_equip ]
      ~subtypes:[ Creature_type "Human"; Creature_type "Knight" ]
      ~triggers:[ trig ~label:"Equipment entered — draw a card?" (Trigger_event.enters ~controller:You (Has_subtype Equipment)) Optional_equipment_draw ]
  ; base_def ~coverage:Full
      "Nahiri, the Lithomancer" ~is_planeswalker:true
      ~statics:[ Enters_with_counters (Loyalty, 3) ]
      ~activated:
        [ act ~label:"+2: Create a Kor Soldier" ~timing:Sorcery_speed ~once_per_turn:true Nahiri_soldier
        ; act ~label:"-2: Put Equipment onto the battlefield"
            ~cost:{ Activation_cost.empty with remove_counters = Some (Loyalty, 2) }
            ~timing:Sorcery_speed ~once_per_turn:true Nahiri_equipment
        ; act ~label:"-10: Create Stoneforged Blade"
            ~cost:{ Activation_cost.empty with remove_counters = Some (Loyalty, 10) }
            ~timing:Sorcery_speed ~once_per_turn:true Nahiri_blade
        ]
  ; base_def ~coverage:Full "Stoneforged Blade"
      ~subtypes:[ Equipment ] ~extra_keywords:[ Indestructible ]
      ~statics:[ Equipment_bonus (5, 5); Equipment_grant_keywords [ Double_strike ] ]
      ~activated:[ free_equip ]
  ; shock_land "Godless Shrine" Plains Swamp
  ; shock_land "Hallowed Fountain" Plains Island
  ; shock_land "Sacred Foundry" Mountain Plains
  ; shock_land "Steam Vents" Island Mountain
  ; shock_land "Watery Grave" Island Swamp
  ; bond_land "Sea of Clouds" W U
  ; bond_land "Spectator Seating" R W
  ; bond_land "Training Center" U R
  ; bond_land "Vault of Champions" W B
  ; slow_land "Deserted Beach" W U
  ; slow_land "Shattered Sanctum" W B
  ; slow_land "Shipwreck Marsh" U B
  ; slow_land "Stormcarved Coast" U R
  ; slow_land "Sundown Pass" R W
  ; fast_land "Concealed Courtyard" W B
  ; fast_land "Spirebluff Canal" U R
  ; fast_land "Darkslick Shores" U B
  ; check_land "Clifftop Retreat" Mountain Plains
  ; check_land "Drowned Catacomb" Island Swamp
  ; check_land "Glacial Fortress" Plains Island
  ; check_land "Isolated Chapel" Plains Swamp
  ; check_land "Sulfur Falls" Island Mountain
  ; pain_land "Adarkar Wastes" W U
  ; pain_land "Battlefield Forge" R W
  ; pain_land "Caves of Koilos" W B
  ; pain_land "Shivan Reef" U R
  ; pain_land "Underground River" U B
  ; filter_land "Cascade Bluffs" U R
  ; filter_land "Fetid Heath" W B
  ; filter_land "Mystic Gate" W U
  ; filter_land "Rugged Prairie" R W
  ; filter_land "Sunken Ruins" U B
  ; base_def
      ~coverage:Full
      "Frostboil Snarl"
      ~land_etb:(Untapped_if_reveal [ Island; Mountain ])
      ~mana_abilities:[ Simple_colors [ U; R ] ]
  ; base_def
      ~coverage:Full
      "Izzet Boilerworks"
      ~land_etb:Always_tapped
      ~mana_abilities:[ Fixed_pair (U, R) ]
      ~triggers:[ trig ~label:"Izzet Boilerworks" (Trigger_event.enters Self) Return_controlled_land ]
  ; signet_land "Ferrous Lake" U R
  ; base_def
      ~coverage:Full
      "Desolate Lighthouse"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Draw, then discard"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [ U; R ]; tap_self = true }
            (Loot { draw = 1; discard = 1 })
        ]
  ; signet_land "Darkwater Catacombs" U B
  ; signet_land "Desolate Mire" W B
  ; horizon_land "Fiery Islet" U R
  ; horizon_land "Silent Clearing" W B
  ; surveil_land "Shadowy Backstreet" Plains Swamp
  ; surveil_land "Thundering Falls" Island Mountain
  ; base_def
      ~coverage:Full
      "Sunken Hollow"
      ~subtypes:[ Basic Island; Basic Swamp ]
      ~land_etb:Untapped_if_two_or_more_basic_lands
      ~mana_abilities:[ Simple_colors [ U; B ] ]
  ; base_def
      ~coverage:Full
      "Raugrin Triome"
      ~subtypes:[ Basic Island; Basic Mountain; Basic Plains ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ U; R; W ] ]
      ~cycling:(mc ~generic:3 [])
  ; base_def
      ~coverage:Full
      "Bleachbone Verge"
      ~mana_abilities:[ Verge { always = B; conditional = W; requires = [ Plains; Swamp ] } ]
  ; base_def
      ~coverage:Full
      "Riverpyre Verge"
      ~mana_abilities:[ Verge { always = R; conditional = U; requires = [ Island; Mountain ] } ]
  ; base_def
      ~coverage:Full
      "Tainted Field"
      ~mana_abilities:[ Tainted { colors = [ W; B ]; requires = Swamp } ]
  ; base_def
      ~coverage:Full
      "Tainted Isle"
      ~mana_abilities:[ Tainted { colors = [ U; B ]; requires = Swamp } ]
  ; base_def
      ~coverage:Full
      "Brightclimb Pathway"
      ~mana_abilities:[ Simple_colors [ W ] ]
      ~faces:(mana_land_face "Grimclimb Pathway" B `Untapped)
  ; base_def
      ~coverage:Full
      "Riverglide Pathway"
      ~mana_abilities:[ Simple_colors [ U ] ]
      ~faces:(mana_land_face "Lavaglide Pathway" R `Untapped)
  ; base_def ~coverage:Full "Command Tower" ~mana_abilities:[ Command_tower ]
  ; base_def ~coverage:Full "Exotic Orchard" ~mana_abilities:[ Exotic_orchard ]
  ; base_def
      ~coverage:Full
      "Forbidden Orchard"
      ~mana_abilities:[ Forbidden_orchard ]
      ~triggers:
        [ trig
            ~label:"Forbidden Orchard spirit"
            (Trigger_event.Tapped_for_mana Self)
            (Create_tokens { token = Token_spec.spirit_1_1; count = 1; recipient = `Player Player_rel.Opponent })
        ]
  ; base_def ~coverage:Full "Ancient Tomb" ~mana_abilities:[ Colorless { amount = 2; self_damage = 2 } ]
  ; base_def
      ~coverage:Full
      "Bojuka Bog"
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ B ] ]
      ~triggers:
        [ trig
            ~label:"Bojuka Bog exile GY"
            (Trigger_event.enters Self)
            (Exile_target_gy (`Player Player_rel.Any))
        ]
  ; base_def
      ~coverage:Full
      "Buried Ruin"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Return artifact from GY"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true; sacrifice_self = true }
            (Return_gy_card_to_hand (`Own_gy_permanent (Object_filter.Has_type Artifact)))
        ]
  ; base_def
      ~coverage:Full
      "Castle Locthwain"
      ~land_etb:(Untapped_if_controls_basic_type [ Swamp ])
      ~mana_abilities:[ Simple_colors [ B ] ]
      ~activated:
        [ act
            ~label:"Draw a card and lose life = hand size"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [ B; B ]; tap_self = true }
            (Sequence [ Draw 1; Lose_life (-2) ])
        ]
  ; base_def
      ~coverage:Full
      "Darksteel Citadel"
      ~extra_keywords:[ Indestructible ]
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
  ; base_def
      ~coverage:Full
      "Mistvault Bridge"
      ~extra_keywords:[ Indestructible ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ U; B ] ]
  ; base_def ~coverage:Full "Seat of the Synod" ~mana_abilities:[ Simple_colors [ U ] ]
  ; base_def ~coverage:Full "Vault of Whispers" ~mana_abilities:[ Simple_colors [ B ] ]
  ; base_def
      ~coverage:Full
      "Scene of the Crime"
      ~subtypes:[ Clue ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act ~label:"Tap a creature: Add any color" ~cost:{ Activation_cost.empty with tap_self = true } Tap_creature_for_color
        ; act
            ~label:"Sacrifice: Draw a card"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; sacrifice_self = true }
            (Draw 1)
        ]
  ; base_def
      ~coverage:Full
      "Treasure Vault"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Create X Treasure tokens"
            ~cost:{ Activation_cost.empty with mana = mc ~x_count:2 []; tap_self = true; sacrifice_self = true }
            (Create_x_tokens Token_spec.treasure)
        ]
  ; base_def
      ~coverage:Full
      "Geier Reach Sanitarium"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Each player loots"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            Each_player_loots
        ]
  ; base_def
      ~coverage:Full
      "Mikokoro, Center of the Sea"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Each player draws a card"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            (Each_player_draws 1)
        ]
  ; base_def
      ~coverage:Full
      "Mystic Sanctuary"
      ~subtypes:[ Basic Island ]
      ~land_etb:Untapped_if_three_or_more_other_islands
      ~mana_abilities:[ Simple_colors [ U ] ]
      ~triggers:
        [ trig
            ~label:"Mystic Sanctuary reclaim spell"
            ~requires_untapped:true
            (Trigger_event.enters Self) (May Return_gy_instant_or_sorcery_to_top)
        ]
  ; base_def
      ~coverage:Full
      "Otawara, Soaring City"
      ~statics:[ Channel_reduction (And [ Controlled_by You; Legendary; Has_type Creature ]) ]
      ~mana_abilities:[ Simple_colors [ U ] ]
      ~channel:
        ( mc ~generic:3 [ U ]
        , Bounce_target
            (`Permanent
              (Object_filter.Or [ Has_type Artifact; Has_type Creature; Has_type Enchantment; Planeswalker ]))
        )
  ; base_def
      ~coverage:Full
      "Reliquary Tower"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~statics:[ No_max_hand_size ]
  ; base_def ~coverage:Full "River of Tears" ~mana_abilities:[ River_of_tears ]
  ; fetch_land "Scalding Tarn" Island Mountain
  ; base_def ~coverage:Full "Spire of Industry" ~mana_abilities:[ Spire_of_industry ]
  ; base_def
      ~coverage:Full
      "Vault of the Archangel"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Grant deathtouch and lifelink"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [ W; B ]; tap_self = true }
            (Grant_keywords_own_creatures_eot [ Deathtouch; Lifelink ])
        ]
  ; base_def
      ~coverage:Full
      "War Room"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Draw a card"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:3 []; tap_self = true; pay_commander_colors_life = true }
            (Draw 1)
        ]

  (* ==================== ARTIFACTS ==================== *)
  ; base_def ~coverage:Full "Sol Ring" ~mana_abilities:[ Colorless { amount = 2; self_damage = 0 } ]
  ; base_def ~coverage:Full "Arcane Signet" ~mana_abilities:[ Command_tower ]
  ; base_def ~coverage:Full "Fellwar Stone" ~mana_abilities:[ Exotic_orchard ]
  ; signet_artifact "Dimir Signet" U B
  ; signet_artifact "Izzet Signet" U R
  ; signet_artifact "Orzhov Signet" W B
  ; talisman "Talisman of Conviction" R W
  ; talisman "Talisman of Creativity" U R
  ; talisman "Talisman of Dominance" U B
  ; talisman "Talisman of Hierarchy" W B
  ; talisman "Talisman of Progress" W U
  ; base_def
      ~coverage:Full
      "Decanter of Endless Water"
      ~mana_abilities:[ Any_color ]
      ~statics:[ No_max_hand_size ]
  ; base_def
      ~coverage:Full
      "Thought Vessel"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~statics:[ No_max_hand_size ]
  ; base_def
      ~coverage:Full
      "Mind Stone"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Sacrifice: Draw a card"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 []; tap_self = true; sacrifice_self = true }
            (Draw 1)
        ]
  ; base_def
      ~coverage:Full
      "Liquimetal Torque"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Make permanent an artifact"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Make_target_artifact_eot (`Permanent (Object_filter.Not (Has_type Land))))
        ]
  ; base_def
      ~coverage:Full
      "Moonsnare Prototype"
      ~activated:[ act ~label:"Tap another artifact or creature: Add {C}" ~cost:{ Activation_cost.empty with tap_self = true } Tap_other_for_colorless ]
      ~channel:(mc ~generic:4 [ U ], (Tuck_target_to_library (`Permanent (Object_filter.Not (Has_type Land)))))
  ; base_def
      ~coverage:Full
      "Victory Chimes"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~statics:[ Victory_chimes_untap ]
      ~activated:[ act ~label:"Choose a player to add {C}" ~cost:{ Activation_cost.empty with tap_self = true } Give_colorless ]
  ; base_def
      ~coverage:Full
      "Basilisk Collar"
      ~subtypes:[ Equipment ]
      ~statics:[ Equipment_grant_keywords [ Deathtouch; Lifelink ] ]
      ~activated:
        [ act
            ~label:"Equip {2}"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [] }
            ~timing:Sorcery_speed
            Equip_self_to_target
        ]
  ; base_def
      ~coverage:Full
      "Gorgon's Head"
      ~subtypes:[ Equipment ]
      ~statics:[ Equipment_grant_keywords [ Deathtouch ] ]
      ~activated:
        [ act
            ~label:"Equip {2}"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [] }
            ~timing:Sorcery_speed
            Equip_self_to_target
        ]
  ; base_def
      ~coverage:Full
      "Swiftfoot Boots"
      ~subtypes:[ Equipment ]
      ~statics:[ Equipment_grant_keywords [ Hexproof; Haste ] ]
      ~activated:
        [ act
            ~label:"Equip {1}"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [] }
            ~timing:Sorcery_speed
            Equip_self_to_target
        ]
  ; base_def
      ~coverage:Full
      "Aether Spellbomb"
      ~activated:
        [ act
            ~label:"Bounce creature"
            ~cost:{ Activation_cost.empty with mana = mc [ U ]; sacrifice_self = true }
            (Bounce_target (`Creature Object_filter.Any))
        ; act
            ~label:"Draw a card"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 []; sacrifice_self = true }
            (Draw 1)
        ]
  ; base_def
      ~coverage:Full
      "Aetherflux Reservoir"
      ~triggers:
        [ trig ~label:"Aetherflux storm life" (Trigger_event.cast Any) (Gain_life (-1)) ]
      ~activated:
        [ act
            ~label:"Pay 50 life: Deal 50 damage"
            ~cost:{ Activation_cost.empty with pay_life = 50 }
            Aetherflux_beam
        ]
  ; base_def
      ~coverage:Full
      "Archaeomancer's Map"
      ~triggers:
        [ trig
            ~label:"Archaeomancer's Map search Plains"
            (Trigger_event.enters Self)
            (Search_basic_to_hand (Plains, 2))
        ; trig
            ~label:"Map — land"
            ~condition:Affected_player_controls_more_lands
            (Trigger_event.enters ~controller:Opponent (Has_type Land))
            Map_land
        ]
  ; base_def
      ~coverage:Full
      "Bolas's Citadel"
      ~statics:[ Play_from_top_life ]
      ~activated:
        [ act
            ~label:"Sacrifice 10 nonlands: Each opponent loses 10 life"
            ~cost:{ Activation_cost.empty with tap_self = true; sacrifice_nonlands = 10 }
            Bolas_citadel_drain
        ]
  ; base_def
      ~coverage:Full
      "Bucknard's Everfull Purse"
      ~activated:
        [ act
            ~label:"Roll d4 for Treasures and pass right"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 []; tap_self = true }
            Donate_self_to_right_and_roll_d4_treasures
        ]
  ; base_def
      ~coverage:Full
      "Collector's Vault"
      ~activated:
        [ act
            ~label:"Loot and create Treasure"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            (Choose_loot { treasure = true })
        ]
  ; base_def
      ~coverage:Full
      "Cryogen Relic"
      ~triggers:
        [ trig ~label:"Cryogen Relic ETB draw" (Trigger_event.enters Self) (Draw 1)
        ; trig ~label:"Cryogen Relic LTB draw" (Trigger_event.Leaves_battlefield Self) (Draw 1)
        ]
      ~activated:
        [ act
            ~label:"Put stun counter on tapped creature"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [ U ]; sacrifice_self = true }
            (Up_to_one_target (Add_counters_target (`Creature Object_filter.Tapped, Stun, 1)))
        ]
  ; base_def
      ~coverage:Full
      "Executioner's Capsule"
      ~activated:
        [ act
            ~label:"Destroy nonblack creature"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [ B ]; tap_self = true; sacrifice_self = true }
            (Destroy_target { target = `Creature (Object_filter.Not (Has_color B)); cant_regenerate = false })
        ]
  ; base_def
      ~coverage:Full
      "Folio of Fancies"
      ~statics:[ No_max_hand_size_for_all ]
      ~activated:
        [ act
            ~label:"Each player draws X"
            ~cost:{ Activation_cost.empty with mana = mc ~x_count:2 []; tap_self = true }
            Each_player_draws_x
        ; act
            ~label:"Each opponent mills hand size"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [ U ]; tap_self = true }
            Each_opp_mills_hand_size
        ]
  ; base_def
      ~coverage:Full
      "Font of Mythos"
      ~triggers:
        [ trig
            ~label:"Font of Mythos draw 2"
            (Trigger_event.Step_begins (Draw, Any))
            (Affected_player_draws 2)
        ]
  ; base_def
      ~coverage:Full
      "Howling Mine"
      ~triggers:
        [ trig
            ~label:"Howling Mine draw"
            ~condition:Self_is_untapped
            (Trigger_event.Step_begins (Draw, Any))
            (Affected_player_draws 1)
        ]
  ; base_def
      ~coverage:Full
      "Ichor Wellspring"
      ~triggers:
        [ trig ~label:"Ichor Wellspring ETB draw" (Trigger_event.enters Self) (Draw 1)
        ; trig ~label:"Ichor Wellspring dies draw" (Trigger_event.Dies Self) (Draw 1)
        ]
  ; base_def ~coverage:Full "Inspiring Statuary" ~statics:[ Grant_improvise_to_nonartifacts ]
  ; base_def
      ~coverage:Full
      "Key to the City"
      ~triggers:
        [ trig
            ~label:"Key to the City untap draw"
            ~optional_payment:(Controller_may_pay_to_resolve 2)
            (Trigger_event.Untaps Self)
            (Draw 1)
        ]
      ~activated:
        [ act
            ~label:"Make creature unblockable"
            ~cost:{ Activation_cost.empty with tap_self = true; discard_card = true }
            (Up_to_one_target (Target_cant_be_blocked_eot (`Creature Object_filter.Any)))
        ]
  ; base_def
      ~coverage:Full
      "Mishra's Bauble"
      ~activated:
        [ act
            ~label:"Sacrifice: Look at top card and draw next upkeep"
            ~cost:{ Activation_cost.empty with tap_self = true; sacrifice_self = true }
            Bauble_peek
        ]
  ; base_def
      ~coverage:Full
      "Mystic Forge"
      ~statics:[ Play_artifacts_colorless_from_top ]
      ~activated:
        [ act
            ~label:"Exile top card"
            ~cost:{ Activation_cost.empty with tap_self = true; pay_life = 1 }
            Mystic_forge_exile_top
        ]
  ; base_def
      ~coverage:Full
      "Pendant of Prosperity"
      ~statics:[ Enters_under_opp_control ]
      ~activated:
        [ act
            ~label:"Draw and drop land with owner"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            Pendant_of_prosperity_activate
        ]
  ; base_def
      ~coverage:Full
      "Reckoner Bankbuster"
      ~subtypes:[ Vehicle ]
      ~statics:[ Enters_with_counters (Charge, 3) ]
      ~activated:
        [ act
            ~label:"Remove charge counter: Draw"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:2 []
              ; tap_self = true
              ; remove_counters = Some (Charge, 1)
              }
            Reckoner_bankbuster_draw
        ; act ~label:"Crew 3" (Crew 3)
        ]
  ; base_def
      ~coverage:Full
      "Retrofitter Foundry"
      ~activated:
        [ act
            ~label:"Create 1/1 Servo"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            (Create_tokens { token = Token_spec.servo_1_1; count = 1; recipient = `Controller })
        ; act
            ~label:"Sac Servo -> 1/1 Thopter"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:1 []
              ; tap_self = true
              ; sacrifice_matching = Some (Has_subtype (Creature_type "Servo"))
              }
            (Create_tokens { token = Token_spec.thopter_1_1; count = 1; recipient = `Controller })
        ; act
            ~label:"Sac Thopter -> 4/4 Construct"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; sacrifice_matching = Some (Has_subtype (Creature_type "Thopter"))
              }
            (Create_tokens { token = Token_spec.construct_4_4; count = 1; recipient = `Controller })
        ; act
            ~label:"Untap Foundry"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:3 [] }
            Untap_self
        ]
  ; base_def
      ~coverage:Full
      "Sensei's Divining Top"
      ~activated:
        [ act
            ~label:"Look at top 3"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [] }
            Top_reorder
        ; act
            ~label:"Draw and put Top on library"
            ~cost:{ Activation_cost.empty with tap_self = true }
            Top_draw_and_tuck
        ]
  ; base_def
      ~coverage:Full
      "Soul-Guide Lantern"
      ~triggers:
        [ trig
            ~label:"Soul-Guide Lantern ETB"
            (Trigger_event.enters Self)
            (Exile_target_gy_card (`Gy_card Object_filter.Any))
        ]
      ~activated:
        [ act
            ~label:"Exile opponents' graveyards"
            ~cost:{ Activation_cost.empty with tap_self = true; sacrifice_self = true }
            Exile_each_opp_gy
        ; act
            ~label:"Draw a card"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 []; tap_self = true; sacrifice_self = true }
            (Draw 1)
        ]
  ; base_def
      ~coverage:Full
      "Tainted Sigil"
      ~activated:
        [ act
            ~label:"Gain life = total life lost this turn"
            ~cost:{ Activation_cost.empty with tap_self = true; sacrifice_self = true }
            Tainted_sigil_gain
        ]
  ; base_def
      ~coverage:Full
      "Temple Bell"
      ~activated:
        [ act
            ~label:"Each player draws a card"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Each_player_draws 1)
        ]
  ; base_def
      ~coverage:Full
      "Tezzeret, Master of the Bridge"
      ~is_planeswalker:true
      ~statics:[ Grant_affinity_to_creatures; Enters_with_counters (Loyalty, 5) ]
      ~activated:
        [ act
            ~label:"+2: Drain X = artifacts"
            ~timing:Sorcery_speed
            ~once_per_turn:true
            Tezzeret_plus_two
        ; act ~label:"-8: Exile ten and put artifacts onto battlefield"
            ~cost:{ Activation_cost.empty with remove_counters = Some (Loyalty, 8) }
            ~timing:Sorcery_speed ~once_per_turn:true Tezzeret_ultimate
        ; act
            ~label:"-3: Return artifact from GY"
            ~cost:{ Activation_cost.empty with remove_counters = Some (Loyalty, 3) }
            ~timing:Sorcery_speed
            ~once_per_turn:true
            (Return_gy_card_to_hand (`Own_gy_permanent (Object_filter.Has_type Artifact)))
        ]
  ; base_def
      ~coverage:Full
      "The Wind Crystal"
      ~statics:[ Cost_reduction_white 1; Double_own_life_gain ]
      ~activated:
        [ act
            ~label:"Grant flying and lifelink"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:4 [ W; W ]; tap_self = true }
            (Grant_keywords_own_creatures_eot [ Flying; Lifelink ])
        ]
  ; base_def ~coverage:Full "Unwinding Clock" ~statics:[ Unwinding_clock ]
  ; base_def
      ~coverage:Full
      "Wayfarer's Bauble"
      ~activated:
        [ act
            ~label:"Search basic land tapped"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true; sacrifice_self = true }
            (Search_land_to_battlefield { basic_only = true; subtypes = None; tapped = true })
        ]
  ; base_def
      ~coverage:Full
      "Wedding Ring"
      ~statics:[ Mirror_turn_draw_and_life ]
      ~triggers:[ trig ~label:"Wedding Ring copy" (Trigger_event.enters ~cast_only:true Self) Wedding_ring_etb ]

  (* ==================== ENCHANTMENTS + CR STAPLES ==================== *)
  ; base_def
      ~coverage:Full
      "Roiling Vortex"
      ~triggers:
        [ trig
            ~label:"Roiling Vortex upkeep"
            (Trigger_event.Step_begins (Upkeep, Any))
            (Deal_damage_to_affected_player 1)
        ; trig
            ~label:"Roiling Vortex free spell"
            (Trigger_event.cast ~caster:Any ~without_mana:true Any)
            (Deal_damage_to_affected_player 5)
        ]
      ~activated:
        [ act ~label:"Opponents can't gain life this turn"
            ~cost:{ Activation_cost.empty with mana = mc [ R ] }
            Prevent_opponents_life_gain ]
  ; base_def
      ~coverage:Full
      "Fevered Visions"
      ~triggers:
        [ trig ~label:"Fevered Visions" (Trigger_event.Step_begins (End_step, Any)) Fevered_visions_end_step ]
  ; base_def
      ~coverage:Full
      "Authority of the Consuls"
      ~statics:[ Opps_creatures_enter_tapped ]
      ~triggers:
        [ trig
            ~label:"Authority of the Consuls gain 1"
            (Trigger_event.enters ~controller:Opponent (Has_type Creature))
            (Gain_life 1)
        ]
  ; base_def
      ~coverage:Full
      "Black Market Connections"
      ~triggers:
        [ trig
            ~label:"Black Market Connections"
            (Trigger_event.Step_begins (First_main, You))
            Black_market_connections
        ]
  ; base_def
      ~coverage:Full
      "Blind Obedience"
      ~extra_keywords:[ Extort ]
      ~statics:[ Opps_artifacts_creatures_enter_tapped ]
  ; base_def
      ~coverage:Full
      "Bloodchief Ascension"
      ~triggers:
        [ trig
            ~label:"Bloodchief quest counter"
            ~condition:Opp_lost_at_least_2_life_this_turn
            (Trigger_event.Step_begins (End_step, Any))
            (May (Add_counters_self (Quest, 1)))
        ; trig
            ~label:"Bloodchief drain 2"
            ~condition:(Self_has_at_least_counters (Quest, 3))
            (Trigger_event.Graveyard_move (`Entering, Opponent, Any))
            (May (Drain_affected_player 2))
        ]
  ; base_def
      ~coverage:Full
      "Curiosity"
      ~subtypes:[ Aura ]
      ~spell:(Permanent_aura { enchant = `Creature Object_filter.Any })
      ~triggers:
        [ trig
            ~label:"Curiosity draw"
            (Trigger_event.damage Attached_to_source (Player Opponent))
            (May (Draw 1))
        ]
  ; base_def
      ~coverage:Full
      "Darksteel Mutation"
      ~subtypes:[ Aura ]
      ~spell:(Permanent_aura { enchant = `Creature Object_filter.Any })
      ~statics:[ Darksteel_mutation_aura ]
  ; base_def
      ~coverage:Full
      "Descent into Avernus"
      ~triggers:
        [ trig
            ~label:"Descent into Avernus"
            (Trigger_event.Step_begins (Upkeep, You))
            Descent_into_avernus_upkeep
        ]
  ; base_def
      ~coverage:Full
      "Dictate of Kruphix"
      ~extra_keywords:[ Flash ]
      ~triggers:
        [ trig
            ~label:"Dictate of Kruphix draw"
            (Trigger_event.Step_begins (Draw, Any))
            (Affected_player_draws 1)
        ]
  ; base_def
      ~coverage:Full
      "Exquisite Blood"
      ~triggers:
        [ trig ~label:"Exquisite Blood gain" (Trigger_event.Life_change (Opponent, `Lose)) (Gain_life (-2)) ]
  ; base_def
      ~coverage:Full
      "Font of Agonies"
      ~triggers:
        [ trig
            ~label:"Font of Agonies blood counters"
            (Trigger_event.Life_change (You, `Pay))
            (Add_counters_self (Blood, 1))
        ]
      ~activated:
        [ act
            ~label:"Remove 4 blood counters: Destroy creature"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:1 [ B ]
              ; remove_counters = Some (Blood, 4)
              }
            (Destroy_target { target = `Creature Object_filter.Any; cant_regenerate = false })
        ]
  ; base_def ~coverage:Full "Ghostly Prison" ~statics:[ Attack_tax_fixed 2 ]
  ; base_def
      ~coverage:Full
      "Grasp of Fate"
      ~triggers:[ trig ~label:"Grasp of Fate ETB exile" (Trigger_event.enters Self) Grasp_of_fate_etb ]
  ; base_def
      ~coverage:Full
      "Greed"
      ~activated:
        [ act
            ~label:"Pay B + 2 life: Draw"
            ~cost:{ Activation_cost.empty with mana = mc [ B ]; pay_life = 2 }
            (Draw 1)
        ]
  ; base_def
      ~coverage:Full
      "Imprisoned in the Moon"
      ~subtypes:[ Aura ]
      ~spell:
        (Permanent_aura
           { enchant = `Permanent (Object_filter.Or [ Has_type Creature; Has_type Land; Planeswalker ]) })
      ~statics:[ Imprisoned_in_the_moon_aura ]
  ; base_def
      ~coverage:Full
      "Lunar Convocation"
      ~triggers:
        [ trig ~label:"Lunar Convocation end step" ~condition:Controller_gained_life
            (Trigger_event.Step_begins (End_step, You)) (Each_opp_loses_life 1)
        ; trig ~label:"Lunar Convocation Bat" ~condition:Controller_gained_and_lost_life
            (Trigger_event.Step_begins (End_step, You))
            (Create_tokens { token = Token_spec.bat_1_1_flying; count = 1; recipient = `Controller })
        ]
      ~activated:
        [ act
            ~label:"Pay 1B + 2 life: Draw"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [ B ]; pay_life = 2 }
            (Draw 1)
        ]
  ; base_def
      ~coverage:Full
      "Oath of Lieges"
      ~triggers:
        [ trig
            ~label:"Oath of Lieges land fetch"
            (Trigger_event.Step_begins (Upkeep, Any))
            Oath_land
        ]
  ; base_def
      ~coverage:Full
      "Ophidian Eye"
      ~extra_keywords:[ Flash ]
      ~subtypes:[ Aura ]
      ~spell:(Permanent_aura { enchant = `Creature Object_filter.Any })
      ~triggers:
        [ trig
            ~label:"Ophidian Eye draw"
            (Trigger_event.damage Attached_to_source (Player Opponent))
            (May (Draw 1))
        ]
  ; base_def
      ~coverage:Full
      "Phyrexian Reclamation"
      ~activated:
        [ act
            ~label:"Return creature from GY"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [ B ]; pay_life = 2 }
            (Return_gy_card_to_hand (`Own_gy_permanent (Object_filter.Has_type Creature)))
        ]
  ; base_def
      ~coverage:Full
      "Polluted Bonds"
      (* CR 609.3. The gain is independent of whether the opponent can lose life. *)
      ~triggers:[ trig ~label:"Polluted Bonds drain 2" (Trigger_event.enters ~controller:Opponent (Has_type Land))
                    (Sequence [ Affected_player_loses_life 2; Gain_life 2 ]) ]
  ; base_def ~coverage:Full "Propaganda" ~statics:[ Attack_tax_fixed 2 ]
  ; base_def
      ~coverage:Full
      "Repercussion"
      ~triggers:[ trig ~label:"Repercussion redirect" (Trigger_event.damage_received Any) Repercussion_damage ]
  ; base_def
      ~coverage:Full
      "Sanguine Bond"
      ~triggers:
        [ trig
            ~label:"Sanguine Bond drain"
            (Trigger_event.Life_change (You, `Gain))
            (Target_player_loses_life (`Player Player_rel.Opponent, -2))
        ]
  ; base_def
      ~coverage:Full
      "Sigil of Sleep"
      ~subtypes:[ Aura ]
      ~spell:(Permanent_aura { enchant = `Creature Object_filter.Any })
      ~triggers:
        [ trig
            ~label:"Sigil of Sleep bounce"
            (Trigger_event.damage Attached_to_source (Affected Any))
            (Bounce_target (`Creature (Controlled_by Affected_player)))
        ]
  ; base_def
      ~coverage:Full
      "Smothering Tithe"
      ~triggers:
        [ trig
            ~label:"Smothering Tithe"
            ~optional_payment:(Affected_player_may_pay_to_prevent 2)
            (Trigger_event.Draw_card (Opponent, None))
            (Create_tokens { token = Token_spec.treasure; count = 1; recipient = `Controller })
        ]
  ; base_def ~coverage:Full "Sphere of Safety" ~statics:[ Attack_tax_per_enchantment ]
  ; base_def
      ~coverage:Full
      "Struggle for Project Purity"
      ~statics:[ Choose_faction_on_entry ]
      ~triggers:
        [ trig
            ~label:"Struggle for Project Purity Brotherhood"
            (Trigger_event.Step_begins (Upkeep, You))
            Brotherhood
        ]
  ; base_def
      ~coverage:Full
      "Trouble in Pairs"
      ~statics:[ Skip_opp_extra_turns ]
      ~triggers:
        [ trig ~label:"Trouble in Pairs (2nd draw)" (Trigger_event.Draw_card (Opponent, Some 2)) (Draw 1)
        ; trig
            ~label:"Trouble in Pairs (2nd spell)"
            (Trigger_event.cast ~caster:Opponent ~nth_this_turn:2 Any)
            (Draw 1)
        ; trig
            ~label:"Trouble in Pairs (2+ attackers)"
            (Trigger_event.attacks ~player:Opponent ~defending:You ~minimum:2 ())
            (Draw 1)
        ]
  ; base_def
      ~coverage:Full
      "Unstoppable Plan"
      ~triggers:
        [ trig
            ~label:"Unstoppable Plan untap"
            (Trigger_event.Step_begins (End_step, You))
            Untap_all_own_nonlands
        ]
  ; base_def
      ~coverage:Full
      "Wound Reflection"
      ~triggers:[ trig ~label:"Wound Reflection" (Trigger_event.Step_begins (End_step, Any)) Wound_reflection_end_step ]
  (* Classic CR Layer & Replacement test staples *)
  ; base_def ~coverage:Full "Blood Moon" ~statics:[ Blood_moon_nonbasics_mountains ]
  ; base_def ~coverage:Full "Magus of the Moon"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~statics:[ Blood_moon_nonbasics_mountains ]
  ; base_def ~coverage:Full "Urborg, Tomb of Yawgmoth" ~statics:[ Urborg_all_lands_swamps ]
  ; base_def ~coverage:Full "Humility" ~statics:[ Humility_all_creatures_1_1 ]
  ; base_def ~coverage:Full "Dress Down"
      ~extra_keywords:[ Flash ]
      ~statics:[ Dress_down_remove_abilities ]
      ~triggers:
        [ trig ~label:"Dress Down — draw" (Trigger_event.enters Self) (Draw 1)
        ; trig ~label:"Dress Down — sacrifice" (Trigger_event.Step_begins (End_step, Any)) Sacrifice_self
        ]
  ; base_def ~coverage:Full "Rest in Peace"
      ~statics:[ Rest_in_peace_exile_gy ]
      ~triggers:[ trig ~label:"Rest in Peace exile all graveyards" (Trigger_event.enters Self) Exile_all_gy ]
  ; base_def ~coverage:Full "Boomerang" ~spell:(Resolve (Bounce_target (`Permanent Object_filter.Any)))

  (* ==================== CREATURES ==================== *)
  ; base_def
      ~coverage:Full
      "Runaway Steam-Kin"
      ~subtypes:[ Creature_type "Elemental" ]
      ~triggers:
        [ trig ~label:"Runaway Steam-Kin" ~condition:(Self_has_fewer_than_counters (Plus_one, 3))
            (Trigger_event.cast (Has_color R)) (Add_counters_self (Plus_one, 1)) ]
      ~activated:
        [ act ~label:"Remove three +1/+1 counters to add {R}{R}{R}"
            ~cost:{ Activation_cost.empty with remove_counters = Some (Plus_one, 3) }
            (Add_mana (Color R, 3)) ]
  ; base_def ~coverage:Full "Prodigal Pyromancer"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~activated:[ ping ]
  ; base_def
      ~coverage:Full
      "Third Path Iconoclast"
      ~subtypes:[ Creature_type "Human"; Creature_type "Monk" ]
      ~triggers:
        [ trig ~label:"Third Path Iconoclast" (Trigger_event.cast (Not (Has_type Creature)))
            (Create_tokens
               { token = { Token_spec.servo_1_1 with name = "Soldier Token"
                         ; subtypes = [ Artifact_creature_type "Soldier" ] }
               ; count = 1
               ; recipient = `Controller
               })
        ]
  ; base_def
      ~coverage:Full
      "Thought Monitor"
      ~subtypes:[ Creature_type "Construct" ]
      ~extra_keywords:[ Flying; Affinity_for_artifacts ]
      ~triggers:[ trig ~label:"Thought Monitor" (Trigger_event.enters Self) (Draw 2) ]
  ; base_def
      ~coverage:Full
      "The Gaffer"
      ~subtypes:[ Creature_type "Halfling"; Creature_type "Peasant" ]
      ~triggers:
        [ trig
            ~label:"The Gaffer"
            ~condition:Controller_gained_three_life
            (Trigger_event.Step_begins (End_step, Any))
            (Draw 1)
        ]
  ; base_def
      ~coverage:Full
      "Indulging Patrician"
      ~subtypes:[ Creature_type "Vampire"; Creature_type "Noble" ]
      ~extra_keywords:[ Flying; Lifelink ]
      ~triggers:
        [ trig
            ~label:"Indulging Patrician"
            ~condition:Controller_gained_three_life
            (Trigger_event.Step_begins (End_step, You))
            (Each_opp_loses_life 3)
        ]
  ; base_def
      ~coverage:Full
      "Gelectrode"
      ~subtypes:[ Creature_type "Weird" ]
      ~triggers:
        [ trig
            ~label:"Untap Gelectrode"
            (Trigger_event.cast (Or [ Has_type Instant; Has_type Sorcery ]))
            (May Untap_self)
        ]
      ~activated:[ ping ]
  ; base_def
      ~coverage:Full
      "Ancient Stone Idol"
      ~subtypes:[ Creature_type "Golem" ]
      ~extra_keywords:[ Flash; Trample ]
      ~statics:[ Cost_reduction_attacking_creatures ]
      ~triggers:
        [ trig
            ~label:"Ancient Stone Idol Construct token"
            (Trigger_event.Dies Self)
            (Create_tokens
               { token = Token_spec.construct_6_12_trample; count = 1; recipient = `Controller })
        ]
  ; base_def
      ~coverage:Full
      "Archmage Emeritus"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~triggers:
        [ trig
            ~label:"Archmage Emeritus Magecraft"
            (Trigger_event.cast ~include_copies:true (Or [ Has_type Instant; Has_type Sorcery ]))
            (Draw 1)
        ]
  ; base_def
      ~coverage:Full
      "Astarion, the Decadent"
      ~subtypes:[ Creature_type "Vampire"; Creature_type "Elf"; Creature_type "Rogue" ]
      ~extra_keywords:[ Deathtouch; Lifelink ]
      ~triggers:[ trig ~label:"Astarion end step" (Trigger_event.Step_begins (End_step, You)) Astarion_end_step ]
  ; base_def
      ~coverage:Full
      "Baleful Strix"
      ~subtypes:[ Creature_type "Bird" ]
      ~extra_keywords:[ Flying; Deathtouch ]
      ~triggers:[ trig ~label:"Baleful Strix ETB" (Trigger_event.enters Self) (Draw 1) ]
  ; base_def
      ~coverage:Full
      "Bazaar Trader"
      ~subtypes:[ Creature_type "Goblin" ]
      ~activated:
        [ act
            ~label:"Donate permanent"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Activate_donation (`Trader, None))
        ]
  ; base_def
      ~coverage:Full
      "Birgi, God of Storytelling"
      ~subtypes:[ Creature_type "God" ]
      ~statics:[ Boast_twice ]
      ~faces:(Modal_spell
        { name = "Harnfel, Horn of Bounty"
        ; mana_cost = mc ~generic:4 [ R ]
        ; types = [ Artifact ]
        ; subtypes = []
        ; extra_keywords = []
        ; power = None
        ; toughness = None
        ; is_legendary = true
        ; oracle_text = "Discard a card: Exile the top two cards of your library. You may play those cards this turn."
        ; spell = Resolve Nop
        ; activated =
            [ act ~label:"Discard a card to exile two"
                ~cost:{ Activation_cost.empty with discard_card = true }
                (Impulse_exile { count = 2; until_next_turn = false })
            ]
        })
      ~triggers:[ trig ~label:"Birgi red mana" (Trigger_event.cast Any) (Add_persistent_red 1) ]
  (* Back face verified via Scryfall MH3 #243:
     https://scryfall.com/card/mh3/243/boggart-trawler-boggart-bog
     "As this land enters, you may pay 3 life. If you don't, it enters tapped. {T}: Add {B}." *)
  ; base_def
      ~coverage:Full
      "Boggart Trawler"
      ~subtypes:[ Creature_type "Goblin" ]
      ~faces:(mana_land_face "Boggart Bog" B `Pay_three)
      ~triggers:
        [ trig
            ~label:"Boggart Trawler exile GY"
            (Trigger_event.enters Self)
            (Exile_target_gy (`Player Player_rel.Any))
        ]
  ; base_def
      ~coverage:Full
      "Chandra's Incinerator"
      ~subtypes:[ Creature_type "Elemental" ]
      ~extra_keywords:[ Trample ]
      ~statics:[ Cost_reduction_opp_noncombat_damage ]
      ~triggers:
        [ trig
            ~label:"Chandra's Incinerator burn"
            (Trigger_event.damage ~kind:Noncombat (Controlled_by You) (Affected Opponent))
            (Deal_damage_to_target (`Damageable_permanent (Controlled_by Affected_player), -1))
        ]
  ; base_def
      ~coverage:Full
      "Children of Korlis"
      ~subtypes:[ Creature_type "Human"; Creature_type "Rebel"; Creature_type "Cleric" ]
      ~activated:
        [ act
            ~label:"Sacrifice: Gain life lost this turn"
            ~cost:{ Activation_cost.empty with sacrifice_self = true }
            Children_of_korlis_gain
        ]
  ; base_def
      ~coverage:Full
      "Consecrated Sphinx"
      ~subtypes:[ Creature_type "Sphinx" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig ~label:"Consecrated Sphinx draw 2" (Trigger_event.Draw_card (Opponent, None)) (May (Draw 2)) ]
  ; base_def
      ~coverage:Full
      "Coruscation Mage"
      ~subtypes:[ Creature_type "Otter"; Creature_type "Wizard" ]
      (* CR 702.175a. The optional payment is in addition to the
         spell's cost, including when cast without paying that cost. *)
      ~additional_costs:[ Offspring (mc ~generic:2 []) ]
      ~triggers:
        [ trig
            ~label:"Coruscation Mage ping"
            (Trigger_event.cast (Not (Has_type Creature)))
            (Deal_damage_each_opponent 1)
        ]
  ; base_def
      ~coverage:Full
      "Coveted Falcon"
      ~subtypes:[ Creature_type "Bird" ]
      ~faces:
        (Disguisable
           { turn_up_cost = mc ~generic:1 [ U ]
           ; when_turned_up = Some ("Coveted Falcon — donate", Falcon_give [])
           })
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Coveted Falcon reclaim"
            (Trigger_event.attacks ~attacker:Self ())
            Reclaim_owned_permanent
        ]
  ; base_def ~coverage:Full "Death's Shadow"
      ~subtypes:[ Creature_type "Avatar" ]
      ~statics:[ Deaths_shadow_pt ]
  ; base_def
      ~coverage:Full
      "Electrostatic Field"
      ~subtypes:[ Creature_type "Wall" ]
      ~extra_keywords:[ Defender ]
      ~triggers:
        [ trig
            ~label:"Electrostatic Field ping"
            (Trigger_event.cast (Or [ Has_type Instant; Has_type Sorcery ]))
            (Deal_damage_each_opponent 1)
        ]
  ; base_def
      ~coverage:Full
      "Elenda, Saint of Dusk"
      ~subtypes:[ Creature_type "Vampire"; Creature_type "Knight" ]
      ~extra_keywords:[ Lifelink; Hexproof_from_instants ]
      ~statics:[ Elenda_life_pt ]
  ; base_def
      ~coverage:Full
      "Emry, Lurker of the Loch"
      ~subtypes:[ Creature_type "Merfolk"; Creature_type "Wizard" ]
      ~extra_keywords:[ Affinity_for_artifacts ]
      ~triggers:[ trig ~label:"Emry mill 4" (Trigger_event.enters Self) (Mill_self 4) ]
      ~activated:
        [ act
            ~label:"Enable casting GY artifact"
            ~cost:{ Activation_cost.empty with tap_self = true }
            Emry_allow_cast_gy_artifact
        ]
  ; base_def
      ~coverage:Full
      "Erebor Flamesmith"
      ~subtypes:[ Creature_type "Dwarf"; Creature_type "Artificer" ]
      ~triggers:
        [ trig
            ~label:"Erebor Flamesmith ping"
            (Trigger_event.cast (Or [ Has_type Instant; Has_type Sorcery ]))
            (Deal_damage_each_opponent 1)
        ]
  ; base_def
      ~coverage:Full
      "Exemplar of Light"
      ~subtypes:[ Creature_type "Angel" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Exemplar +1/+1 counter"
            (Trigger_event.Life_change (You, `Gain))
            (Add_counters_self (Plus_one, 1))
        ; trig ~label:"Exemplar draw" ~once_per_turn:true (Trigger_event.Counter_added Self) (Draw 1)
        ]
  ; base_def
      ~coverage:Full
      "Faerie Mastermind"
      ~subtypes:[ Creature_type "Faerie"; Creature_type "Rogue" ]
      ~extra_keywords:[ Flash; Flying ]
      ~triggers:[ trig ~label:"Faerie Mastermind draw" (Trigger_event.Draw_card (Opponent, Some 2)) (Draw 1) ]
      ~activated:
        [ act
            ~label:"Each player draws"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:3 [ U ] }
            (Each_player_draws 1)
        ]
  ; base_def
      ~coverage:Full
      "Firebrand Archer"
      ~subtypes:[ Creature_type "Human"; Creature_type "Archer" ]
      ~triggers:
        [ trig
            ~label:"Firebrand Archer ping"
            (Trigger_event.cast (Not (Has_type Creature)))
            (Deal_damage_each_opponent 1)
        ]
  ; base_def
      ~coverage:Full
      "Ghyrson Starn, Kelermorph"
      ~subtypes:[ Creature_type "Tyranid"; Creature_type "Human" ]
      ~extra_keywords:[ Ward 2 ]
      ~triggers:
        [ trig
            ~label:"Three Autostubs (+2 dmg)"
            (Trigger_event.damage ~exact_amount:1 (And [ Not Self; Controlled_by You ]) Any_recipient)
            (Deal_damage_to_event_subject 2)
        ]
  ; base_def
      ~coverage:Full
      "Goblin Electromancer"
      ~subtypes:[ Creature_type "Goblin"; Creature_type "Wizard" ]
      ~statics:[ Cost_reduction_instants_sorceries 1 ]
  ; base_def
      ~coverage:Full
      "Goblin Sharpshooter"
      ~subtypes:[ Creature_type "Goblin" ]
      ~statics:[ Doesnt_untap_in_untap_step ]
      ~triggers:[ trig ~label:"Goblin Sharpshooter untap" (Trigger_event.Dies (Has_type Creature)) Untap_self ]
      ~activated:[ ping ]
  ; base_def
      ~coverage:Full
      "Golbez, Crystal Collector"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~triggers:
        [ trig
            ~label:"Golbez surveil 1"
            (Trigger_event.enters ~controller:You (Has_type Artifact))
            (Surveil 1)
        ; trig
            ~label:"Golbez end step"
            ~condition:Controller_controls_four_or_more_artifacts
            (Trigger_event.Step_begins (End_step, You))
            Golbez_end_step
        ]
  ; base_def
      ~coverage:Full
      "Gray Merchant of Asphodel"
      ~subtypes:[ Creature_type "Zombie" ]
      ~triggers:[ trig ~label:"Gray Merchant devotion drain" (Trigger_event.enters Self) Gray_merchant_drain ]
  ; base_def
      ~coverage:Full
      "Haliya, Guided by Light"
      ~subtypes:[ Creature_type "Human"; Creature_type "Soldier" ]
      ~alt_costs:[ Warp (mc [ W ]) ]
      ~triggers:
        [ trig
            ~label:"Haliya gain 1 life"
            (Trigger_event.enters ~controller:You (Or [ Has_type Creature; Has_type Artifact ]))
            (Gain_life 1)
        ; trig ~label:"Haliya end step draw" (Trigger_event.Step_begins (End_step, You)) Haliya_end_step
        ]
  ; base_def
      ~coverage:Full
      "Heliod, the Radiant Dawn"
      ~subtypes:[ Creature_type "God" ]
      ~activated:[ act ~label:"Transform Heliod" ~timing:Sorcery_speed
                     ~cost:{ Activation_cost.empty with mana = mc ~generic:3 ~phyrexian:[ U ] [] }
                     Transform_heliod ]
      ~triggers:
        [ trig
            ~label:"Heliod return enchantment"
            (Trigger_event.enters Self)
            (Return_gy_card_to_hand
               (`Own_gy_permanent (And [ Has_type Enchantment; Not (Has_subtype (Creature_type "God")) ])))
        ]
  ; base_def
      ~coverage:Full
      "Humble Defector"
      ~subtypes:[ Creature_type "Human"; Creature_type "Rogue" ]
      ~activated:
        [ act
            ~label:"Draw 2 and donate"
            ~cost:{ Activation_cost.empty with tap_self = true }
            ~timing:Your_turn_only
            (Activate_donation (`Defector, None))
        ]
  ; base_def
      ~coverage:Full
      "Imotekh the Stormlord"
      ~subtypes:[ Creature_type "Necron" ]
      ~triggers:
        [ trig
            ~label:"Imotekh create two 2/2 Necrons"
            (Trigger_event.Graveyard_move (`Leaving, You, Has_type Artifact))
            (Create_tokens { token = Token_spec.necron_2_2; count = 2; recipient = `Controller })
        ; trig
            ~label:"Imotekh Grand Strategist"
            (Trigger_event.Step_begins (Begin_combat, You))
            (let target : Target_spec.creature =
               `Creature (And [ Controlled_by You; Has_type Artifact; Not Self ])
             in
             Sequence [ Pump_target_eot (target, 2, 2); Grant_menace target ])
        ]
  ; base_def
      ~coverage:Full
      "K'rrik, Son of Yawgmoth"
      ~subtypes:[ Creature_type "Phyrexian"; Creature_type "Horror"; Creature_type "Minion" ]
      ~mana_cost_override:(mc ~generic:4 ~phyrexian:[ B; B; B ] [])
      ~extra_keywords:[ Lifelink ]
      ~statics:[ Krrik_phyrexian_black ]
      ~triggers:
        [ trig ~label:"K'rrik +1/+1" (Trigger_event.cast (Has_color B)) (Add_counters_self (Plus_one, 1)) ]
  ; base_def
      ~coverage:Full
      "Kambal, Consul of Allocation"
      ~subtypes:[ Creature_type "Human"; Creature_type "Advisor" ]
      ~triggers:
        [ trig
            ~label:"Kambal drain 2"
            (Trigger_event.cast ~caster:Opponent (Not (Has_type Creature)))
            (Drain_affected_player 2)
        ]
  ; base_def
      ~coverage:Full
      "Kami of the Crescent Moon"
      ~subtypes:[ Creature_type "Spirit" ]
      ~triggers:[ trig ~label:"Kami draw" (Trigger_event.Step_begins (Draw, Any)) (Affected_player_draws 1) ]
  ; base_def
      ~coverage:Full
      "Karlov of the Ghost Council"
      ~subtypes:[ Creature_type "Spirit"; Creature_type "Advisor" ]
      ~triggers:
        [ trig
            ~label:"Karlov +2/+2 counters"
            (Trigger_event.Life_change (You, `Gain))
            (Add_counters_self (Plus_one, 2))
        ]
      ~activated:
        [ act
            ~label:"Exile target creature"
            ~cost:
              { Activation_cost.empty with
                mana = mc [ W; B ]
              ; remove_counters = Some (Plus_one, 6)
              }
            (Exile_target (`Creature Object_filter.Any))
        ]
  ; base_def
      ~coverage:Full
      "Kessig Flamebreather"
      ~subtypes:[ Creature_type "Human"; Creature_type "Shaman" ]
      ~triggers:
        [ trig
            ~label:"Kessig Flamebreather ping"
            (Trigger_event.cast (Not (Has_type Creature)))
            (Deal_damage_each_opponent 1)
        ]
  ; base_def
      ~coverage:Full
      "Khârn the Betrayer"
      ~statics:[ Must_attack; Must_block; Prevent_damage_and_donate ]
      ~subtypes:[ Creature_type "Astartes"; Creature_type "Berserker" ]
      ~triggers:[ trig ~label:"Khârn Sigil of Corruption" (Trigger_event.Lose_control Self) (Draw 2) ]
  ; base_def
      ~coverage:Full
      "Kwain, Itinerant Meddler"
      ~subtypes:[ Creature_type "Rabbit"; Creature_type "Wizard" ]
      ~activated:
        [ act
            ~label:"Each player draws and gains 1"
            ~cost:{ Activation_cost.empty with tap_self = true }
            Kwain_activate
        ]
  ; base_def
      ~coverage:Full
      "Liberator, Urza's Battlethopter"
      ~subtypes:[ Creature_type "Thopter" ]
      ~extra_keywords:[ Flash; Flying ]
      ~statics:[ Grant_flash_to_artifacts_colorless ]
      ~triggers:
        [ trig
            ~label:"Liberator grow"
            ~condition:Self_power_below_mana_spent
            (Trigger_event.cast Any)
            (Add_counters_self (Plus_one, 1))
        ]
  ; base_def
      ~coverage:Full
      "Liesa, Shroud of Dusk"
      ~subtypes:[ Creature_type "Angel" ]
      ~extra_keywords:[ Flying; Lifelink ]
      ~statics:[ Liesa_commander_life_tax ]
      ~triggers:
        [ trig ~label:"Liesa spell tax" (Trigger_event.cast ~caster:Any Any) (Affected_player_loses_life 2) ]
  ; base_def
      ~coverage:Full
      "Loran of the Third Path"
      ~subtypes:[ Creature_type "Human"; Creature_type "Artificer" ]
      ~extra_keywords:[ Vigilance ]
      ~triggers:
        [ trig
            ~label:"Loran destroy artifact/enchantment"
            (Trigger_event.enters Self)
            (Up_to_one_target
               (Destroy_target
                  { target = `Permanent (Object_filter.Or [ Has_type Artifact; Has_type Enchantment ])
                  ; cant_regenerate = false
                  }))
        ]
      ~activated:
        [ act
            ~label:"You and opponent draw"
            ~cost:{ Activation_cost.empty with tap_self = true }
            Loran_activate
        ]
  ; base_def
      ~coverage:Full
      "Lotho, Corrupt Shirriff"
      ~subtypes:[ Creature_type "Halfling"; Creature_type "Rogue" ]
      ~triggers:
        [ trig
            ~label:"Lotho Treasure"
            (Trigger_event.cast ~caster:Any ~nth_this_turn:2 Any)
            (Sequence
               [ Lose_life 1
               ; Create_tokens { token = Token_spec.treasure; count = 1; recipient = `Controller }
               ])
        ]
  ; base_def ~coverage:Full "Master of Etherium"
      ~subtypes:[ Creature_type "Vedalken"; Creature_type "Wizard" ]
      ~statics:[ Master_of_etherium_cda_and_lord ]
  ; base_def
      ~coverage:Full
      "Metalwork Colossus"
      ~subtypes:[ Creature_type "Construct" ]
      ~statics:[ Cost_reduction_noncreature_artifacts_mv ]
      ~activated:
        [ act
            ~label:"Return from GY"
            ~cost:{ Activation_cost.empty with sacrifice_artifacts = 2 }
            ~from_zone:Graveyard
            Return_self_from_gy_to_hand
        ]
  ; base_def
      ~coverage:Full
      "Necron Deathmark"
      ~subtypes:[ Creature_type "Necron" ]
      ~extra_keywords:[ Flash ]
      ~triggers:
        [ trig
            ~label:"Necron Deathmark destroy + mill 3"
            (Trigger_event.enters Self)
            (Deathmark None)
        ]
  ; base_def
      ~coverage:Full
      "Nelly Borca, Impulsive Accuser"
      ~statics:[ Opponent_combat_draw ]
      ~subtypes:[ Creature_type "Human"; Creature_type "Detective" ]
      ~extra_keywords:[ Vigilance ]
      ~triggers:
        [ trig ~label:"Nelly Borca suspect & goad" (Trigger_event.attacks ~attacker:Self ()) Nelly_borca_attack ]
  ; base_def
      ~coverage:Full
      "Niv-Mizzet, Ghost Counsel"
      ~subtypes:[ Creature_type "Spirit"; Creature_type "Dragon" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Niv-Mizzet life-to-cards"
            (Trigger_event.Life_change (You, `Gain))
            Niv_mizzet_pay_life_draw
        ]
      ~activated:
        [ act
            ~label:"Each opponent loses 1, you gain 1"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Sequence [ Each_opp_loses_life 1; Gain_life 1 ])
        ]
  (* Back face verified via Scryfall MH3 #246:
     https://scryfall.com/card/mh3/246/pinnacle-monk-mystic-peak
     "As this land enters, you may pay 3 life. If you don't, it enters tapped. {T}: Add {R}." *)
  ; base_def
      ~coverage:Full
      "Pinnacle Monk"
      ~subtypes:[ Creature_type "Djinn"; Creature_type "Monk" ]
      ~extra_keywords:[ Prowess ]
      ~faces:(mana_land_face "Mystic Peak" R `Pay_three)
      ~triggers:
        [ trig
            ~label:"Pinnacle Monk return spell"
            (Trigger_event.enters Self)
            (Return_gy_card_to_hand (`Own_gy_card (Object_filter.Or [ Has_type Instant; Has_type Sorcery ])))
        ]
  ; base_def
      ~coverage:Full
      "Psychic Frog"
      ~subtypes:[ Creature_type "Frog" ]
      ~triggers:[ trig ~label:"Psychic Frog draw" (Trigger_event.damage ~kind:Combat Self (Player Any)) (Draw 1) ]
      ~activated:
        [ act
            ~label:"Discard: +1/+1 counter"
            ~cost:{ Activation_cost.empty with discard_card = true }
            (Add_counters_self (Plus_one, 1))
        ; act
            ~label:"Exile 3 GY cards: Flying"
            ~cost:{ Activation_cost.empty with exile_gy_cards = 3 }
            (Grant_self_keyword_eot Flying)
        ]
  ; base_def
      ~coverage:Full
      "Psychosis Crawler"
      ~subtypes:[ Creature_type "Phyrexian"; Creature_type "Horror" ]
      ~statics:[ Psychosis_crawler_cda ]
      ~triggers:
        [ trig ~label:"Psychosis Crawler drain" (Trigger_event.Draw_card (You, None)) (Each_opp_loses_life 1)
        ]
  ; base_def
      ~coverage:Full
      "Razorkin Needlehead"
      ~subtypes:[ Creature_type "Human"; Creature_type "Assassin" ]
      ~statics:[ Razorkin_first_strike_your_turn ]
      ~triggers:
        [ trig
            ~label:"Razorkin Needlehead ping"
            (Trigger_event.Draw_card (Opponent, None))
            (Deal_damage_to_affected_player 1)
        ]
  ; base_def
      ~coverage:Full
      "Sai, Master Thopterist"
      ~subtypes:[ Creature_type "Human"; Creature_type "Artificer" ]
      ~triggers:
        [ trig
            ~label:"Sai Thopter token"
            (Trigger_event.cast (Has_type Artifact))
            (Create_tokens { token = Token_spec.thopter_1_1; count = 1; recipient = `Controller })
        ]
      ~activated:
        [ act
            ~label:"Sacrifice 2 artifacts: Draw"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [ U ]; sacrifice_artifacts = 2 }
            (Draw 1)
        ]
  ; base_def
      ~coverage:Full
      "Scrawling Crawler"
      ~subtypes:[ Creature_type "Phyrexian"; Creature_type "Construct" ]
      ~triggers:
        [ trig
            ~label:"Scrawling Crawler upkeep draw"
            (Trigger_event.Step_begins (Upkeep, You))
            (Each_player_draws 1)
        ; trig
            ~label:"Scrawling Crawler draw ping"
            (Trigger_event.Draw_card (Opponent, None))
            (Affected_player_loses_life 1)
        ]
  ; base_def
      ~coverage:Full
      "Sokrates, Athenian Teacher"
      ~subtypes:[ Creature_type "Human"; Creature_type "Advisor" ]
      ~extra_keywords:[ Defender ]
      ~statics:[ Sokrates_hexproof_untapped ]
      ~activated:
        [ act
            ~label:"Sokratic Dialogue"
            ~cost:{ Activation_cost.empty with tap_self = true }
            Sokrates_activate
        ]
  ; base_def
      ~coverage:Full
      "Sorin of House Markov"
      ~triggers:[ trig ~label:"Transform Sorin" ~condition:Controller_gained_three_life
                    (Trigger_event.Step_begins (Postcombat_main, You)) Sorin_transform ]
      ~subtypes:[ Creature_type "Human"; Creature_type "Noble" ]
      ~extra_keywords:[ Lifelink; Extort ]
  ; base_def
      ~coverage:Full
      "Soul Warden"
      ~subtypes:[ Creature_type "Human"; Creature_type "Cleric" ]
      ~triggers:
        [ trig
            ~label:"Soul Warden gain 1"
            (Trigger_event.enters (And [ Has_type Creature; Not Self ]))
            (Gain_life 1)
        ]
  ; base_def
      ~coverage:Full
      "Stiltzkin, Moogle Merchant"
      ~subtypes:[ Creature_type "Moogle" ]
      ~extra_keywords:[ Lifelink ]
      ~activated:
        [ act
            ~label:"Donate permanent and draw"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            (Activate_donation (`Stiltzkin, None))
        ]
  ; base_def
      ~coverage:Full
      "Storm-Kiln Artist"
      ~subtypes:[ Creature_type "Dwarf"; Creature_type "Shaman" ]
      ~statics:[ Storm_kiln_artist_power ]
      ~triggers:
        [ trig
            ~label:"Storm-Kiln Artist Treasure"
            (Trigger_event.cast ~include_copies:true (Or [ Has_type Instant; Has_type Sorcery ]))
            (Create_tokens { token = Token_spec.treasure; count = 1; recipient = `Controller })
        ]
  ; base_def
      ~coverage:Full
      "Suture Priest"
      ~subtypes:[ Creature_type "Phyrexian"; Creature_type "Cleric" ]
      ~triggers:
        [ trig
            ~label:"Suture Priest gain 1"
            (Trigger_event.enters ~controller:You (And [ Has_type Creature; Not Self ]))
            (May (Gain_life 1))
        ; trig
            ~label:"Suture Priest opp loses 1"
            (Trigger_event.enters ~controller:Opponent (Has_type Creature))
            (May (Affected_player_loses_life 1))
        ]
  ; base_def
      ~coverage:Full
      "Tandem Lookout"
      ~statics:[ Paired_damage_draw ]
      ~subtypes:[ Creature_type "Human"; Creature_type "Scout" ]
      ~extra_keywords:[ Soulbond ]
      ~triggers:[ trig ~label:"Soulbond" (Trigger_event.enters Self) (Soulbond_pair None) ]
  ; base_def
      ~coverage:Full
      "The Council of Four"
      ~subtypes:[ Creature_type "Human"; Creature_type "Noble" ]
      ~triggers:
        [ trig ~label:"Council of Four draw" (Trigger_event.Draw_card (Active_player, Some 2)) (Draw 1)
        ; trig
            ~label:"Council of Four Knight"
            (Trigger_event.cast ~caster:Any ~nth_this_turn:2 Any)
            (Create_tokens { token = Token_spec.knight_2_2; count = 1; recipient = `Controller })
        ]
  ; base_def
      ~coverage:Full
      "The Locust God"
      ~subtypes:[ Creature_type "God" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Locust God Insect token"
            (Trigger_event.Draw_card (You, None))
            (Create_tokens { token = Token_spec.insect_1_1_haste; count = 1; recipient = `Controller })
        ; trig ~label:"Locust God return to hand" (Trigger_event.Dies Self) Schedule_locust
        ]
      ~activated:
        [ act
            ~label:"Loot"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [ U; R ] }
            (Choose_loot { treasure = false })
        ]
  ; base_def
      ~coverage:Full
      "The Reality Chip"
      ~subtypes:[ Equipment; Creature_type "Jellyfish" ]
      ~statics:[ Play_from_top_when_attached ]
      ~activated:
        [ act
            ~label:"Reconfigure {2}{U}"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [ U ] }
            ~timing:Sorcery_speed
            Reconfigure_toggle
        ]
  ; base_def
      ~coverage:Full
      "Thermo-Alchemist"
      ~subtypes:[ Creature_type "Human"; Creature_type "Shaman" ]
      ~extra_keywords:[ Defender ]
      ~triggers:
        [ trig
            ~label:"Thermo-Alchemist untap"
            (Trigger_event.cast (Or [ Has_type Instant; Has_type Sorcery ]))
            Untap_self
        ]
      ~activated:
        [ act
            ~label:"Deal 1 damage to each opponent"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Deal_damage_each_opponent 1)
        ]
  ; base_def
      ~coverage:Full
      "Torrential Gearhulk"
      ~subtypes:[ Creature_type "Construct" ]
      ~extra_keywords:[ Flash ]
      ~triggers:
        [ trig ~label:"Torrential Gearhulk cast instant" (Trigger_event.enters Self) Torrential_gearhulk_etb ]
  ; base_def
      ~coverage:Full
      "Tribute Mage"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~triggers:
        [ trig
            ~label:"Tribute Mage tutor MV 2 artifact"
            (Trigger_event.enters Self)
            (Search_artifact_to_hand { max_mv = 2; exact_mv = true })
        ]
  ; base_def
      ~coverage:Full
      "Trinket Mage"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~triggers:
        [ trig
            ~label:"Trinket Mage tutor MV <= 1 artifact"
            (Trigger_event.enters Self)
            (Search_artifact_to_hand { max_mv = 1; exact_mv = false })
        ]
  ; base_def
      ~coverage:Full
      "Twenty-Toed Toad"
      ~subtypes:[ Creature_type "Frog"; Creature_type "Wizard" ]
      ~statics:[ Max_hand_size_twenty ]
      ~triggers:
        [ trig
            ~label:"Twenty-Toed Toad grow & draw"
            (Trigger_event.attacks ~player:You ~minimum:2 ())
            (Sequence [ Add_counters_self (Plus_one, 1); Draw 1 ])
        ; trig ~label:"Twenty-Toed Toad win check" (Trigger_event.attacks ~attacker:Self ()) Toad_win
        ]
  ; base_def
      ~coverage:Full
      "Unruly Catapult"
      ~subtypes:[ Creature_type "Construct" ]
      ~extra_keywords:[ Defender ]
      ~triggers:
        [ trig
            ~label:"Unruly Catapult untap"
            (Trigger_event.cast (Or [ Has_type Instant; Has_type Sorcery ]))
            Untap_self
        ]
      ~activated:
        [ act
            ~label:"Deal 1 damage to each opponent"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Deal_damage_each_opponent 1)
        ]
  ; base_def
      ~coverage:Full
      "Urabrask"
      ~subtypes:[ Creature_type "Phyrexian"; Creature_type "Praetor" ]
      ~activated:[ act ~label:"Transform into The Great Work" ~timing:Sorcery_speed
                     ~cost:{ Activation_cost.empty with mana = mc [ R ] } Transform_urabrask ]
      ~extra_keywords:[ First_strike ]
      ~triggers:
        [ trig
            ~label:"Urabrask ping + R"
            (Trigger_event.cast (Or [ Has_type Instant; Has_type Sorcery ]))
            (Sequence [ Deal_damage_to_target (`Player Player_rel.Opponent, 1); Add_mana (Color R, 1) ])
        ]
  ; base_def
      ~coverage:Full
      "Urza, Lord High Artificer"
      ~subtypes:[ Creature_type "Human"; Creature_type "Artificer" ]
      ~statics:[ Urza_artifacts_tap_for_blue ]
      ~triggers:
        [ trig
            ~label:"Urza Construct token"
            (Trigger_event.enters Self)
            (Create_tokens { token = Token_spec.urza_construct; count = 1; recipient = `Controller })
        ]
      ~activated:
        [ act
            ~label:"Exile and play top card"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:5 [] }
            Urza_spin
        ; act ~label:"Tap an artifact: Add {U}" Tap_artifact_for_blue
        ]
  ; base_def
      ~coverage:Full
      "Vilis, Broker of Blood"
      ~subtypes:[ Creature_type "Demon" ]
      ~extra_keywords:[ Flying ]
      ~triggers:[ trig ~label:"Vilis draw on life loss" (Trigger_event.Life_change (You, `Lose)) (Draw (-1)) ]
      ~activated:
        [ act
            ~label:"Give creature -1/-1"
            ~cost:{ Activation_cost.empty with mana = mc [ B ]; pay_life = 2 }
            (Pump_target_eot (`Creature Object_filter.Any, -1, -1))
        ]
  ; base_def
      ~coverage:Full
      "Vivi Ornitier"
      ~subtypes:[ Creature_type "Wizard" ]
      ~mana_abilities:[ Vivi_power_mana ]
      ~activated:
        [ act
            ~label:"Add X mana ({U}/{R})"
            ~cost:Activation_cost.empty
            ~timing:Your_turn_only
            ~once_per_turn:true
            Vivi_add_mana
        ]
      ~triggers:
        [ trig
            ~label:"Vivi grow + ping"
            (Trigger_event.cast (Not (Has_type Creature)))
            (Sequence [ Add_counters_self (Plus_one, 1); Deal_damage_each_opponent 1 ])
        ]
  ; base_def
      ~coverage:Full
      "Waker of Waves"
      ~subtypes:[ Creature_type "Whale" ]
      ~statics:[ Waker_of_waves_debuff ]
      ~channel:(mc ~generic:1 [ U ], Waker_choose_card)
  (* Back face verified via Scryfall MH3 #239:
     https://scryfall.com/card/mh3/239/witch-enchanter-witch-blessed-meadow
     "As this land enters, you may pay 3 life. If you don't, it enters tapped. {T}: Add {W}." *)
  ; base_def
      ~coverage:Full
      "Witch Enchanter"
      ~subtypes:[ Creature_type "Human"; Creature_type "Warlock" ]
      ~faces:(mana_land_face "Witch-Blessed Meadow" W `Pay_three)
      ~triggers:
        [ trig
            ~label:"Witch Enchanter destroy artifact/enchantment"
            (Trigger_event.enters Self)
            (Destroy_target
               { target =
                   `Permanent
                     (Object_filter.And
                        [ Controlled_by Opponent; Or [ Has_type Artifact; Has_type Enchantment ] ])
               ; cant_regenerate = false
               })
        ]
  ; base_def
      ~coverage:Full
      "Witch of the Moors"
      ~subtypes:[ Creature_type "Human"; Creature_type "Warlock" ]
      ~extra_keywords:[ Deathtouch ]
      ~triggers:
        [ trig
            ~label:"Witch of the Moors end step"
            ~condition:Controller_gained_life
            (Trigger_event.Step_begins (End_step, You))
            Witch_of_the_moors_end_step
        ]
  ; base_def
      ~coverage:Full
      "Yes Man, Personal Securitron"
      ~subtypes:[ Creature_type "Robot" ]
      ~triggers:
        [ trig
            ~label:"Yes Man Soldiers"
            (Trigger_event.Leaves_battlefield Self)
            Yes_man_soldiers
        ]
      ~activated:
        [ act
            ~label:"Donate Yes Man and draw 2"
            ~cost:{ Activation_cost.empty with tap_self = true }
            ~timing:Your_turn_only
            (Activate_donation (`Yes_man, None))
        ]
  ; base_def
      ~coverage:Full
      "Zedruu the Greathearted"
      ~subtypes:[ Creature_type "Minotaur"; Creature_type "Monk" ]
      ~triggers:[ trig ~label:"Zedruu upkeep" (Trigger_event.Step_begins (Upkeep, You)) Zedruu_upkeep ]
      ~activated:
        [ act
            ~label:"Donate target permanent to opponent"
            ~cost:{ Activation_cost.empty with mana = mc [ U; R; W ] }
            (Activate_donation (`Zedruu, None))
        ]

  (* ==================== INSTANTS ==================== *)
  ; base_def ~coverage:Full "Aetherize" ~spell:(Resolve Bounce_attackers)
  ; base_def
      ~coverage:Full
      "Spell Pierce"
      ~spell:
        (Resolve
           (Counter_target_spell
              { target = `Spell (Object_filter.Not (Has_type Creature))
              ; unless_pay = Some 2
              ; give_tokens = None
              ; arcane_denial = false
              }))
  ; base_def
      ~coverage:Full
      "An Offer You Can't Refuse"
      ~spell:
        (Resolve (Counter_target_spell
           { target = `Spell (Object_filter.Not (Has_type Creature)); unless_pay = None
           ; give_tokens = Some (Token_spec.treasure, 2)
           ; arcane_denial = false
           }))
  ; base_def
      ~coverage:Full
      "Anguished Unmaking"
      ~spell:(Resolve (Sequence [ (Exile_target (`Permanent (Object_filter.Not (Has_type Land)))); Lose_life 3 ]))
  ; base_def
      ~coverage:Full
      "Arcane Denial"
      ~spell:
        (Resolve
           (Counter_target_spell
              { target = `Spell Object_filter.Any
              ; unless_pay = None
              ; give_tokens = None
              ; arcane_denial = true
              }))
  ; base_def
      ~coverage:Full
      "Batwing Brume"
      ~mana_cost_override:(mc ~generic:1 ~hybrid:[ W, B ] [])
      ~spell:(Resolve Batwing_brume)
  ; base_def
      ~coverage:Full
      "Bitter Triumph"
      ~additional_costs:[ Pay_life_or_discard { life = 3 } ]
      ~spell:(Resolve (Destroy_target { target = `Damageable_permanent Object_filter.Any; cant_regenerate = false }))
  ; base_def
      ~coverage:Full
      "Brainstorm"
      ~spell:(Resolve Brainstorm)
  ; base_def
      ~coverage:Full
      "Chaos Warp"
      ~spell:(Resolve Chaos_warp)
  ; base_def
      ~coverage:Full
      "Clever Concealment"
      ~extra_keywords:[ Convoke ]
      ~spell:(Resolve Clever_concealment)
  ; base_def
      ~coverage:Full
      "Consider"
      ~spell:(Resolve (Sequence [ Surveil 1; Draw 1 ]))
  ; base_def
      ~coverage:Full
      "Counterspell"
      ~spell:
        (Resolve
           (Counter_target_spell
              { target = `Spell Object_filter.Any
              ; unless_pay = None
              ; give_tokens = None
              ; arcane_denial = false
              }))
  ; base_def
      ~coverage:Full
      "Cyclonic Rift"
      ~spell:(Resolve (Bounce_target (`Permanent (Object_filter.And [ Controlled_by Opponent; Not (Has_type Land) ]))))
      ~alt_costs:[ overload (mc ~generic:6 [ U ]) (Board_bounce_nonland { opp_only = true; nonhistoric_only = false }) ]
  ; base_def
      ~coverage:Full
      "Dawn's Truce"
      ~spell:(Resolve Dawns_truce)
  ; base_def ~coverage:Full "Despark" ~spell:(Resolve (Exile_target (`Permanent (Object_filter.Mana_value (Ge, Const 4)))))
  ; base_def
      ~coverage:Full
      "Desynchronization"
      ~spell:(Resolve (Board_bounce_nonland { opp_only = false; nonhistoric_only = true }))
  ; base_def
      ~coverage:Full
      "Dig Through Time"
      ~extra_keywords:[ Delve ]
      ~spell:(Resolve Dig_through_time)
  ; base_def
      ~coverage:Full
      "Drown in the Loch"
      ~spell:
        (Resolve (Modal
           { header = "Drown in the Loch — choose one"
           ; min_choices = 1
           ; max_choices = 1
           ; modes =
               [ ( "Counter target spell (MV <= controller GY)"
                 , Counter_target_spell { target = `Spell (Object_filter.Mana_value (Le, Controller_graveyard_size)); unless_pay = None; give_tokens = None; arcane_denial = false } )
               ; ( "Destroy target creature (MV <= controller GY)"
                 , Destroy_target { target = `Creature (Object_filter.Mana_value (Le, Controller_graveyard_size)); cant_regenerate = false } )
               ]
           }))
  ; base_def
      ~coverage:Full
      "Electrickery"
      ~spell:(Resolve (Deal_damage_to_target (`Creature (Object_filter.Controlled_by Opponent), 1)))
      ~alt_costs:[ overload (mc ~generic:1 [ R ]) (Deal_damage_each_opp_creature 1) ]
  (* Back face verified via Scryfall MH3 #244:
     https://scryfall.com/card/mh3/244/fell-the-profane-fell-mire
     "As this land enters, you may pay 3 life. If you don't, it enters tapped. {T}: Add {B}." *)
  ; base_def
      ~coverage:Full
      "Fell the Profane"
      ~faces:(mana_land_face "Fell Mire" B `Pay_three)
      ~spell:
        (Resolve
           (Destroy_target { target = `Damageable_permanent Object_filter.Any; cant_regenerate = false }))
  ; base_def
      ~coverage:Full
      "Fierce Guardianship"
      ~alt_costs:[ Free_if_commander ]
      ~spell:
        (Resolve
           (Counter_target_spell
              { target = `Spell (Object_filter.Not (Has_type Creature))
              ; unless_pay = None
              ; give_tokens = None
              ; arcane_denial = false
              }))
  ; base_def
      ~coverage:Full
      "Frantic Search"
      ~spell:(Resolve (Sequence [ Loot { draw = 2; discard = 2 }; Untap_lands 3 ]))
  ; base_def
      ~coverage:Full
      "Generous Gift"
      ~spell:(Resolve (Destroy_target_and_give_token (`Permanent Object_filter.Any, Token_spec.elephant_3_3)))
  ; base_def
      ~coverage:Full
      "Gifts Ungiven"
      ~spell:(Resolve Gifts_ungiven)
  ; base_def
      ~coverage:Full
      "Go for the Throat"
      ~spell:
        (Resolve
           (Destroy_target
              { target = `Creature (Object_filter.Not (Has_type Artifact)); cant_regenerate = false }))
  ; base_def
      ~coverage:Full
      "Infernal Grasp"
      ~spell:
        (Resolve
           (Sequence
              [ Destroy_target { target = `Creature Object_filter.Any; cant_regenerate = false }
              ; Lose_life 2
              ]))
  ; base_def
      ~coverage:Full
      "Metallic Rebuke"
      ~extra_keywords:[ Improvise ]
      ~spell:
        (Resolve
           (Counter_target_spell
              { target = `Spell Object_filter.Any
              ; unless_pay = Some 3
              ; give_tokens = None
              ; arcane_denial = false
              }))
  ; base_def
      ~coverage:Full
      "Needle Drop"
      ~spell:
        (Resolve
           (Sequence
              [ Deal_damage_to_target
                  (`Damageable (Player_rel.Dealt_damage_this_turn, Object_filter.Dealt_damage_this_turn), 1)
              ; Draw 1
              ]))
  ; base_def
      ~coverage:Full
      "Negate"
      ~spell:
        (Resolve (Counter_target_spell { target = `Spell (Object_filter.Not (Has_type Creature)); unless_pay = None; give_tokens = None; arcane_denial = false }))
  ; base_def
      ~coverage:Full
      "Opt"
      ~spell:(Resolve (Sequence [ Scry 1; Draw 1 ]))
  ; base_def
      ~coverage:Full
      "Path to Exile"
      ~spell:(Resolve Exile_target_and_fetch_basic)
  ; base_def
      ~coverage:Full
      "Pongify"
      ~spell:(Resolve (Destroy_target_and_give_token (`Creature Object_filter.Any, Token_spec.ape_3_3)))
  ; base_def ~coverage:Full "Reins of Power" ~spell:(Resolve Reins_of_power)
  ; base_def
      ~coverage:Full
      "Resculpt"
      ~spell:
        (Resolve
           (Exile_target_and_give_token
              ( `Permanent (Object_filter.Or [ Has_type Artifact; Has_type Creature ])
              , Token_spec.elemental_4_4 )))
  ; base_def
      ~coverage:Full
      "Sheoldred's Edict"
      ~spell:
        (Resolve (Modal
           { header = "Sheoldred's Edict — choose one"
           ; min_choices = 1
           ; max_choices = 1
           ; modes =
               [ ( "Each opponent sacrifices a nontoken creature"
                 , Each_opp_sacrifices_creature { nontoken_only = true; token_only = false } )
               ; ( "Each opponent sacrifices a creature token"
                 , Each_opp_sacrifices_creature { nontoken_only = false; token_only = true } )
               ; ( "Each opponent sacrifices a planeswalker"
                 , Sacrifice_planeswalker )
               ]
           }))
  (* Back face verified via Scryfall MH3 #241:
     https://scryfall.com/card/mh3/241/sink-into-stupor-soporific-springs
     "As this land enters, you may pay 3 life. If you don't, it enters tapped. {T}: Add {U}." *)
  ; base_def
      ~coverage:Full
      "Sink into Stupor"
      ~faces:(mana_land_face "Soporific Springs" U `Pay_three)
      ~spell:
        (Resolve
           (Bounce_target
              (`Spell_or_permanent
                (Object_filter.Any, Object_filter.And [ Controlled_by Opponent; Not (Has_type Land) ]))))
  ; base_def
      ~coverage:Full
      "Swan Song"
      ~spell:
        (Resolve (Counter_target_spell
           { target = `Spell (Object_filter.Or [ Has_type Enchantment; Has_type Instant; Has_type Sorcery ]); unless_pay = None
           ; give_tokens = Some (Token_spec.bird_2_2, 1)
           ; arcane_denial = false
           }))
  ; base_def
      ~coverage:Full
      "Swords to Plowshares"
      ~spell:(Resolve Exile_target_and_gain_power_life)
  ; base_def
      ~coverage:Full
      "Teferi's Protection"
      ~spell:(Resolve Teferis_protection)
  ; base_def
      ~coverage:Full
      "Thirst for Knowledge"
      ~spell:(Resolve Thirst_for_knowledge)
  ; base_def
      ~coverage:Full
      "Untimely Malfunction"
      ~spell:
        (Resolve (Modal
           { header = "Untimely Malfunction — choose one"
           ; min_choices = 1
           ; max_choices = 1
           ; modes =
               [ "Destroy target artifact", Destroy_target { target = `Permanent (Object_filter.Has_type Artifact); cant_regenerate = false }
               ; "One or two target creatures can't block this turn", (Target_cant_block_eot (`Creature Object_filter.Any))
               ; "Redirect target spell/ability", Redirect
               ]
           }))
  (* Back face verified via Scryfall ZNR #174:
     https://scryfall.com/card/znr/174/valakut-awakening-valakut-stoneforge
     "This land enters tapped. {T}: Add {R}." *)
  ; base_def
      ~coverage:Full
      "Valakut Awakening"
      ~faces:(mana_land_face "Valakut Stoneforge" R `Tapped)
      ~spell:(Resolve Valakut_awakening)
  ; base_def
      ~coverage:Full
      "Vanishing Verse"
      ~spell:(Resolve (Exile_target (`Permanent Object_filter.Monocolored)))
  ; base_def
      ~coverage:Full
      "Withering Torment"
      ~spell:(Resolve (Sequence [ Destroy_target { target = `Permanent (Object_filter.Or [ Has_type Creature; Has_type Enchantment ]); cant_regenerate = false }; Lose_life 2 ]))

  (* ==================== SORCERIES ==================== *)
  ; base_def
      ~coverage:Full
      "Explore"
      ~spell:(Resolve (Sequence [ Additional_land_drops_this_turn 1; Draw 1 ]))
  ; base_def
      ~coverage:Full
      "Rampant Growth"
      ~spell:
        (Resolve (Search_land_to_battlefield { basic_only = true; subtypes = None; tapped = true }))
  ; base_def ~coverage:Full "Summer Bloom" ~spell:(Resolve (Additional_land_drops_this_turn 3))
  ; base_def
      ~coverage:Full
      "Urban Evolution"
      ~spell:(Resolve (Sequence [ Draw 3; Additional_land_drops_this_turn 1 ]))
  ; base_def ~coverage:Full "Mana Geyser" ~spell:(Resolve Mana_geyser)
  ; base_def
      ~coverage:Full
      "Exsanguinate"
      ~mana_cost_override:(mc ~x_count:1 [ B; B ])
      ~spell:(Resolve Exsanguinate)
  ; base_def ~coverage:Full "Blazing Volley" ~spell:(Resolve (Deal_damage_each_opp_creature 1))
  ; base_def ~coverage:Full "Approach of the Second Sun" ~spell:(Resolve Approach_of_the_second_sun)
  ; base_def
      ~coverage:Full
      "Damn"
      ~spell:(Resolve (Destroy_target { target = `Creature Object_filter.Any; cant_regenerate = true }))
      ~alt_costs:[ overload (mc ~generic:2 [ W; W ]) (Board_wipe_creatures { gain_life_per_destroyed = false; nonartifact_only = false; exile = false }) ]
  ; base_def
      ~coverage:Full
      "Debt to the Deathless"
      ~mana_cost_override:(mc ~x_count:1 [ W; W; B; B ])
      ~spell:(Resolve Debt_to_the_deathless)
  ; base_def
      ~coverage:Full
      "End the Festivities"
      ~spell:(Resolve (Deal_damage_each_opp_creatures_and_planeswalkers 1))
  ; base_def
      ~coverage:Full
      "Expressive Iteration"
      ~spell:(Resolve Expressive_iteration)
  ; base_def
      ~coverage:Full
      "Faithless Looting"
      ~alt_costs:[ Flashback (mc ~generic:2 [ R ]) ]
      ~spell:(Resolve (Loot { draw = 2; discard = 2 }))
  ; base_def
      ~coverage:Full
      "Farewell"
      ~spell:
        (Resolve (Modal
           { header = "Farewell — choose one or more"
           ; min_choices = 1
           ; max_choices = 4
           ; modes =
               [ "Exile all artifacts", Board_exile_by_type Artifact
               ; ( "Exile all creatures"
                 , Board_wipe_creatures { gain_life_per_destroyed = false; nonartifact_only = false; exile = true } )
               ; "Exile all enchantments", Board_exile_by_type Enchantment
               ; "Exile all graveyards", Exile_all_gy
               ]
           }))
  ; base_def
      ~coverage:Full
      "Flame Jab"
      ~extra_keywords:[ Retrace ]
      ~spell:(Resolve (Deal_damage_to_target (`Damageable (Player_rel.Any, Object_filter.Any), 1)))
  ; base_def
      ~coverage:Full
      "Forked Bolt"
      ~spell:(Resolve (Divide_two_damage (`Damageable (Player_rel.Any, Object_filter.Any))))
  ; base_def
      ~coverage:Full
      "Fumigate"
      ~spell:
        (Resolve (Board_wipe_creatures { gain_life_per_destroyed = true; nonartifact_only = false; exile = false }))
  ; base_def
      ~coverage:Full
      "Gitaxian Probe"
      ~mana_cost_override:(mc ~phyrexian:[ U ] [])
      ~spell:(Resolve (Sequence [ Look_at_hand; Draw 1 ]))
  ; base_def
      ~coverage:Full
      "Grapeshot"
      ~extra_keywords:[ Storm ]
      ~spell:(Resolve (Deal_damage_to_target (`Damageable (Player_rel.Any, Object_filter.Any), 1)))
  ; base_def
      ~coverage:Full
      "Harmless Offering"
      ~spell:(Resolve Donate_target_to_opponent)
  ; base_def
      ~coverage:Full
      "Jeska's Will"
      ~statics:[ Extra_modes_with_commander ]
      ~spell:
        (Resolve (Modal
           { header = "Jeska's Will — choose one (or both with commander)"
           ; min_choices = 1
           ; max_choices = 2
           ; modes =
               [ "Add {R} per card in opponent's hand", Jeska_mana
               ; "Exile top 3 (playable this turn)", Impulse_exile { count = 3; until_next_turn = false }
               ]
           }))
  ; base_def
      ~coverage:Full
      "Minds Aglow"
      ~spell:(Resolve Minds_aglow)
  ; base_def ~coverage:Full "Night's Whisper" ~spell:(Resolve (Sequence [ Draw 2; Lose_life 2 ]))
  ; base_def
      ~coverage:Full
      "Playful Shove"
      ~spell:(Resolve (Sequence [ Deal_damage_to_target (`Damageable (Player_rel.Any, Object_filter.Any), 1); Draw 1 ]))
  ; base_def
      ~coverage:Full
      "Ponder"
      ~spell:(Resolve Ponder)
  ; base_def
      ~coverage:Full
      "Preordain"
      ~spell:(Resolve (Sequence [ Scry 2; Draw 1 ]))
  ; base_def
      ~coverage:Full
      "Promise of Loyalty"
      ~spell:(Resolve Promise_of_loyalty)
  ; base_def
      ~coverage:Full
      "Prosperity"
      ~mana_cost_override:(mc ~x_count:1 [ U ])
      ~spell:(Resolve Each_player_draws_x)
  ; base_def ~coverage:Full "Reckless Impulse" ~spell:(Resolve (Impulse_exile { count = 2; until_next_turn = true }))
  ; base_def
      ~coverage:Full
      "Revival"
      ~mana_cost_override:(mc ~hybrid:[ W, B; W, B ] [])
      ~faces:(Split
        { front_text = "Return target creature card with mana value 3 or less from your graveyard to the battlefield."
        ; other =
            { name = "Revenge"
            ; mana_cost = mc ~generic:4 [ W; B ]
            ; types = [ Sorcery ]
            ; subtypes = []
            ; extra_keywords = []
            ; power = None
            ; toughness = None
            ; is_legendary = false
            ; oracle_text = "Double your life total. Target opponent loses half their life, rounded up."
            ; spell = Resolve Revenge
            ; activated = []
            }
        })
      ~spell:(Resolve Revival)
  ; base_def
      ~coverage:Full
      "Role Reversal"
      ~spell:(Resolve (Exchange_control_targets (`Permanent Object_filter.Any)))
  (* Back face verified via Scryfall ZNR #76:
     https://scryfall.com/card/znr/76/sea-gate-restoration-sea-gate-reborn
     "As this land enters, you may pay 3 life. If you don't, it enters tapped. {T}: Add {U}." *)
  ; base_def
      ~coverage:Full
      "Sea Gate Restoration"
      ~faces:(mana_land_face "Sea Gate, Reborn" U `Pay_three)
      ~spell:(Resolve Sea_gate_restoration)
  ; base_def
      ~coverage:Full
      "Sign in Blood"
      ~spell:
        (Resolve
           (Sequence
              [ Target_player_draws (`Player Player_rel.Any, 2)
              ; Target_player_loses_life (`Player Player_rel.Any, 2)
              ]))
  ; base_def
      ~coverage:Full
      "Smash to Dust"
      ~spell:
        (Resolve (Modal
           { header = "Smash to Dust — choose one"
           ; min_choices = 1
           ; max_choices = 1
           ; modes =
               [ "Deal 1 damage to each opponent's creature", Deal_damage_each_opp_creature 1
               ; "Destroy target artifact", Destroy_target { target = `Permanent (Object_filter.Has_type Artifact); cant_regenerate = false }
               ; "Destroy target creature with defender", Destroy_target { target = `Creature (Object_filter.Has_keyword Defender); cant_regenerate = false }
               ]
           }))
  ; base_def
      ~coverage:Full
      "Starfall Invocation"
      ~spell:(Resolve Starfall_invocation)
  ; base_def ~coverage:Full "Tectonic Hazard" ~spell:(Resolve (Deal_damage_each_opp_and_creatures 1))
  ; base_def
      ~coverage:Full
      "Their Name Is Death"
      ~spell:
        (Resolve (Board_wipe_creatures { gain_life_per_destroyed = false; nonartifact_only = true; exile = false }))
  ; base_def ~coverage:Full "Toxic Deluge" ~additional_costs:[ Pay_x_life ] ~spell:(Resolve Toxic_deluge)
  ; base_def
      ~coverage:Full
      "Treasure Cruise"
      ~extra_keywords:[ Delve ]
      ~spell:(Resolve (Draw 3))
  ; base_def
      ~coverage:Full
      "Unmarked Grave"
      ~spell:(Resolve Search_nonlegendary_to_gy)
  ; base_def ~coverage:Full "Wrenn's Resolve" ~spell:(Resolve (Impulse_exile { count = 2; until_next_turn = true }))
  ]
  @ guild_deck_defs
;;

let normalize_name (name : string) : string =
  name
  |> String.substr_replace_all ~pattern:"\xe2\x80\x99" ~with_:"'"
  |> String.strip
  |> String.lowercase
;;

let front_face_name (name : string) : string =
  match String.substr_index name ~pattern:"//" with
  | Some idx -> String.prefix name idx |> String.strip
  | None -> String.strip name
;;

let normalize_extra_defs (defs : Card_def.t String.Map.t) : Card_def.t String.Map.t =
  let entries = Map.to_alist ~key_order:`Increasing defs in
  (* Insert front-face aliases first, then exact normalized keys so exact matches win *)
  let with_front =
    List.fold entries ~init:String.Map.empty ~f:(fun acc (k, def) ->
      let fk = normalize_name (front_face_name k) in
      let fd = normalize_name (front_face_name def.Card_def.name) in
      let acc = if String.is_empty fk then acc else Map.set acc ~key:fk ~data:def in
      if String.is_empty fd then acc else Map.set acc ~key:fd ~data:def)
  in
  List.fold entries ~init:with_front ~f:(fun acc (k, def) ->
    let nk = normalize_name k in
    let nd = normalize_name def.Card_def.name in
    let acc = if String.is_empty nk then acc else Map.set acc ~key:nk ~data:def in
    if String.is_empty nd then acc else Map.set acc ~key:nd ~data:def)
;;

let registry : Card_def.t String.Map.t =
  List.map all_card_defs ~f:(fun d -> d.name, d)
  |> String.Map.of_alist_exn
;;

let normalized_registry : Card_def.t String.Map.t =
  List.map all_card_defs ~f:(fun d -> normalize_name d.name, d)
  |> String.Map.of_alist_exn
;;

let front_face_registry : Card_def.t String.Map.t =
  List.fold all_card_defs ~init:String.Map.empty ~f:(fun acc d ->
    let ff = normalize_name (front_face_name d.name) in
    if Map.mem acc ff then acc else Map.set acc ~key:ff ~data:d)
;;

let lookup_builtin_by_name (name : string) : Card_def.t option =
  let norm = normalize_name name in
  match Map.find normalized_registry norm with
  | Some _ as hit -> hit
  | None ->
    let norm_front = normalize_name (front_face_name name) in
    (match Map.find normalized_registry norm_front with
     | Some _ as hit -> hit
     | None -> Map.find front_face_registry norm_front)
;;

let lookup_in_extra (extra_defs : Card_def.t String.Map.t) (name : string)
  : Card_def.t option
  =
  let norm = normalize_name name in
  match Map.find extra_defs norm with
  | Some _ as hit -> hit
  | None ->
    (match Map.find extra_defs name with
     | Some _ as hit -> hit
     | None ->
       let front = front_face_name name in
       let norm_front = normalize_name front in
       (match Map.find extra_defs norm_front with
        | Some _ as hit -> hit
        | None -> Map.find extra_defs front))
;;

let lookup_by_name ?extra_defs (name : string) : Card_def.t option =
  match lookup_builtin_by_name name with
  | Some _ as hit -> hit
  | None ->
    (match extra_defs with
     | None -> None
     | Some extra -> lookup_in_extra extra name)
;;

let has_builtin (name : string) : bool = Option.is_some (lookup_builtin_by_name name)

let has_compiled ?extra_defs (name : string) : bool =
  match lookup_by_name ?extra_defs name with
  | Some def -> not (Coverage_tier.is_fallback def.coverage)
  | None -> false
;;

let registered_card_names () = Map.keys registry

let fallback_def (oracle : Card.Oracle_card.t) : Card_def.t =
  match oracle.effect_spec with
  | Basic_or_dual_land cols ->
    let mana_abilities =
      if List.is_empty cols
      then [ Mana_ability_spec.Colorless { amount = 1; self_damage = 0 } ]
      else [ Simple_colors cols ]
    in
    base_def ~coverage:Fallback oracle.name ~mana_abilities
  | Mana_rock { produces; amount } ->
    let mana_abilities =
      if List.is_empty produces
      then [ Mana_ability_spec.Colorless { amount; self_damage = 0 } ]
      else if amount = 1
      then [ Simple_colors produces ]
      else [ Colorless { amount; self_damage = 0 } ]
    in
    base_def ~coverage:Fallback oracle.name ~mana_abilities
  | Vanilla_creature -> base_def ~coverage:Fallback oracle.name
  | Etb_draw n ->
    base_def
      ~coverage:Fallback
      oracle.name
      ~triggers:[ trig ~label:(oracle.name ^ " ETB draw") (Trigger_event.enters Self) (Draw n) ]
  | Etb_damage_each_opponent dmg ->
    base_def
      ~coverage:Fallback
      oracle.name
      ~triggers:
        [ trig
            ~label:(oracle.name ^ " ETB damage")
            (Trigger_event.enters Self)
            (Deal_damage_each_opponent dmg)
        ]
  | Etb_destroy_target_creature ->
    base_def
      ~coverage:Fallback
      oracle.name
      ~triggers:
        [ trig
            ~label:(oracle.name ^ " ETB destroy")
            (Trigger_event.enters Self)
            (Destroy_target
               { target = `Creature (Object_filter.Controlled_by Opponent); cant_regenerate = false })
        ]
  | Draw_cards n -> base_def ~coverage:Fallback oracle.name ~spell:(Resolve (Draw n))
  | Direct_damage { amount; can_target_player } ->
    let target =
      if can_target_player
      then `Damageable (Player_rel.Any, Object_filter.Any)
      else `Creature (Object_filter.Controlled_by Opponent)
    in
    base_def
      ~coverage:Fallback
      oracle.name
      ~spell:(Resolve (Deal_damage_to_target (target, amount)))
  | Destroy_target_permanent { nonland_only; creatures_only } ->
    let target =
      if creatures_only
      then `Creature (Object_filter.Controlled_by Opponent)
      else if nonland_only
      then (`Permanent (Object_filter.And [ Controlled_by Opponent; Not (Has_type Land) ]))
      else `Permanent Object_filter.Any
    in
    base_def
      ~coverage:Fallback
      oracle.name
      ~spell:(Resolve (Destroy_target { target; cant_regenerate = false }))
  | Board_wipe_creatures ->
    base_def
      ~coverage:Fallback
      oracle.name
      ~spell:
        (Resolve (Board_wipe_creatures { gain_life_per_destroyed = false; nonartifact_only = false; exile = false }))
  | Counter_target_spell { noncreature_only } ->
    let target =
      if noncreature_only then (`Spell (Object_filter.Not (Has_type Creature))) else `Spell Object_filter.Any
    in
    base_def
      ~coverage:Fallback
      oracle.name
      ~spell:
        (Resolve (Counter_target_spell { target; unless_pay = None; give_tokens = None; arcane_denial = false }))
  | Gain_life n -> base_def ~coverage:Fallback oracle.name ~spell:(Resolve (Gain_life n))
  | Pump_all_own_creatures { power; toughness } ->
    base_def
      ~coverage:Fallback
      oracle.name
      ~spell:(Resolve (Pump_all_own_creatures { power; toughness; permanent_counters = false }))
  | External -> base_def ~coverage:Fallback oracle.name
;;

(* Alternate faces and generated objects are not independent deck cards. *)
let other_spell_definition (def : Card_def.t) =
  Option.map (Face_def.back_spell def.faces) ~f:(fun side ->
    base_def ~coverage:def.coverage ~mana_cost_override:side.mana_cost
      ~subtypes:side.subtypes ~extra_keywords:side.extra_keywords
      ~spell:side.spell ~activated:side.activated side.name
    |> Card_def.with_spell_subtypes)
;;

let companion_faces =
  List.filter_map all_card_defs ~f:other_spell_definition
  @ [ base_def ~coverage:Full Face_def.face_down.oracle.name ~extra_keywords:[ Ward 2 ]
  ; base_def ~coverage:Full "Sorin, Ravenous Neonate" ~is_planeswalker:true
      ~extra_keywords:[ Extort ]
      ~statics:[ Enters_with_counters (Loyalty, 3) ]
      ~activated:
        [ act ~label:"+2: Create a Food" ~timing:Sorcery_speed ~once_per_turn:true Sorin_food
        ; act ~label:"-1: Deal damage" ~timing:Sorcery_speed ~once_per_turn:true
            ~cost:{ Activation_cost.empty with remove_counters = Some (Loyalty, 1) } Sorin_damage
        ; act ~label:"-6: Gain control" ~timing:Sorcery_speed ~once_per_turn:true
            ~cost:{ Activation_cost.empty with remove_counters = Some (Loyalty, 6) } Sorin_steal ]
  ; base_def ~coverage:Full "Heliod, the Warped Eclipse"
      ~subtypes:[ Creature_type "Phyrexian"; Creature_type "God" ]
      ~statics:[ Grant_flash; Reduce_by_opponents_draws ]
  ; base_def ~coverage:Full "The Great Work" ~subtypes:[ Saga ]
      ~statics:[ Saga_chapters
        [ Great_work_damage
        ; Create_tokens { token = Token_spec.treasure; count = 3; recipient = `Controller }
        ; Great_work_final ] ]
  ]
;;

module Resolution = struct
  type t =
    | Builtin of Card_def.t
    | Compiled of Card_def.t
    | Fallback of Card_def.t
end

let resolve ?extra_defs (oracle : Card.Oracle_card.t) : Resolution.t =
  match lookup_builtin_by_name oracle.name with
  | Some def -> Builtin def
  | None ->
    (match Option.bind extra_defs ~f:(fun defs -> lookup_in_extra defs oracle.name) with
     | Some def when not (Coverage_tier.is_fallback def.coverage) -> Compiled def
     | Some def -> Fallback def
     | None -> Fallback (fallback_def oracle))
;;

(* Gameplay also looks up generated objects and alternate faces. These are
   deliberately not registered as independent cards for deck admission. *)
let lookup ?extra_defs (oracle : Card.Oracle_card.t) =
  match lookup_by_name ?extra_defs oracle.name with
  | Some def -> Card_def.with_spell_subtypes def
  | None ->
    (match List.find companion_faces ~f:(fun def -> String.equal def.name oracle.name) with
     | Some def -> def
     | None ->
       let compiled_face =
         Option.bind extra_defs ~f:(fun defs ->
           List.find_map (Map.data defs) ~f:(fun def ->
             match Face_def.back_spell def.Card_def.faces with
             | Some side when String.equal side.name oracle.name -> other_spell_definition def
             | None | Some _ -> None))
       in
       Option.value_or_thunk compiled_face ~default:(fun () -> fallback_def oracle))
;;

let rules_for_face ~extra_defs face =
  let module Printed = Printed_characteristics.For_layers_and_view in
  match Printed.token_text face with
  | None -> lookup ~extra_defs (Printed.to_oracle face)
  | Some (keywords, abilities) ->
    let def =
      base_def ~coverage:Full (Printed_characteristics.name face)
        ~extra_keywords:keywords ~subtypes:(Option.value (Printed.subtypes face) ~default:[])
    in
    List.fold abilities ~init:def ~f:(fun def -> function
      | Token_ability.Treasure_mana -> { def with mana_abilities = Treasure_sac :: def.mana_abilities }
      | Artifact_count_bonus -> { def with statics = Artifact_count_bonus :: def.statics }
      | Free_equip_with_bonus (power, toughness, keywords) ->
        { def with activated = free_equip :: def.activated
        ; statics = Equipment_bonus (power, toughness) :: Equipment_grant_keywords keywords :: def.statics }
      | Food_life ->
        let ability =
          act ~label:"Sacrifice Food to gain 3 life"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true; sacrifice_self = true }
            (Gain_life 3)
        in
        { def with activated = ability :: def.activated })
;;

module Coverage_report = struct
  type t =
    { total_cards : int
    ; unique_cards : int
    ; full_cards : int
    ; partial_cards : int
    ; fallback_cards : int
    ; unique_full : int
    ; unique_partial : int
    ; unique_fallback : int
    ; partial_entries : (string * string) list
    ; fallback_names : string list
    }
  [@@deriving sexp]

  let compute ?extra_defs (decks : (Seat.t * Deck.t) list) =
    let extra_defs = Option.map extra_defs ~f:normalize_extra_defs in
    let all_cards =
      List.concat_map decks ~f:(fun (_, deck) -> deck.commander :: deck.mainboard)
    in
    let total_cards = List.length all_cards in
    let full_cards = ref 0 in
    let partial_cards = ref 0 in
    let fallback_cards = ref 0 in
    let unique_tbl = String.Table.create () in
    List.iter all_cards ~f:(fun oracle ->
      let def =
        match resolve ?extra_defs oracle with
        | Builtin d | Compiled d | Fallback d -> d
      in
      (match def.coverage with
       | Full -> incr full_cards
       | Partial _ -> incr partial_cards
       | Fallback -> incr fallback_cards);
      ignore (Hashtbl.add unique_tbl ~key:oracle.name ~data:def.coverage : [ `Duplicate | `Ok ]));
    let unique_full = ref 0 in
    let unique_partial = ref 0 in
    let unique_fallback = ref 0 in
    let partial_entries = ref [] in
    let fallback_names = ref [] in
    (* @deterministic-order-ok: accumulates counts and sorts partial_entries/fallback_names below *)
    Hashtbl.iteri unique_tbl ~f:(fun ~key:name ~data:tier ->
      match tier with
      | Full -> incr unique_full
      | Partial note ->
        incr unique_partial;
        partial_entries := (name, note) :: !partial_entries
      | Fallback ->
        incr unique_fallback;
        fallback_names := name :: !fallback_names);
    { total_cards
    ; unique_cards = Hashtbl.length unique_tbl
    ; full_cards = !full_cards
    ; partial_cards = !partial_cards
    ; fallback_cards = !fallback_cards
    ; unique_full = !unique_full
    ; unique_partial = !unique_partial
    ; unique_fallback = !unique_fallback
    ; partial_entries =
        List.sort !partial_entries ~compare:(fun (a, _) (b, _) -> String.compare a b)
    ; fallback_names = List.sort !fallback_names ~compare:String.compare
    }
  ;;

  let to_string t =
    let pct num denom =
      if denom = 0 then 0.0 else Float.of_int num /. Float.of_int denom *. 100.0
    in
    sprintf
      "Total cards: %d (Full: %d [%.1f%%], Partial: %d [%.1f%%], Fallback: %d) | Unique: %d (Full: %d [%.1f%%], Partial: %d [%.1f%%], Fallback: %d)"
      t.total_cards
      t.full_cards
      (pct t.full_cards t.total_cards)
      t.partial_cards
      (pct t.partial_cards t.total_cards)
      t.fallback_cards
      t.unique_cards
      t.unique_full
      (pct t.unique_full t.unique_cards)
      t.unique_partial
      (pct t.unique_partial t.unique_cards)
      t.unique_fallback
  ;;
end

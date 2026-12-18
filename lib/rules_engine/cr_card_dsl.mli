open! Core
open Quadrille_protocol
open Cr_types

(** Composable card effects and built-in registry for the playgroup pod
    and the four guild decks, plus fallback compilation for other cards. *)

module Coverage_tier : sig
  type t =
    | Full
    | Partial of string
    | Fallback
  [@@deriving sexp, compare, equal]

  val is_full : t -> bool
  val is_partial : t -> bool
  val is_fallback : t -> bool
  val to_string : t -> string
end

module Token_spec : sig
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

  val treasure : t
  val food : t
  val stoneforged_blade : t
  val bird_2_2 : t
  val elephant_3_3 : t
  val ape_3_3 : t
  val elemental_4_4 : t
  val spirit_1_1 : t
  val insect_1_1_haste : t
  val knight_2_2 : t
  val soldier_1_1_tapped : t
  val bat_1_1_flying : t
  val shapeshifter_3_2 : t
  val thopter_1_1 : t
  val servo_1_1 : t
  val construct_4_4 : t
  val construct_6_12_trample : t
  val necron_2_2 : t
  val pilot_1_1 : t
  val urza_construct : t
end

module Land_etb_condition : sig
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

module Mana_ability_spec : sig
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

module Effect : sig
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
    (** Increase the controller's land play limit for the current turn (CR 305.2). *)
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
    | Exile_target_and_gain_power_life (** Swords to Plowshares *)
    | Exile_target_and_fetch_basic (** Path to Exile *)
    | Destroy_target_and_give_token of Target_spec.permanent * Token_spec.t (** Generous Gift / Pongify *)
    | Exile_target_and_give_token of Target_spec.permanent * Token_spec.t (** Resculpt *)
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
    | Board_bounce_nonland of { opp_only : bool; nonhistoric_only : bool }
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
    | Search_artifact_to_hand of { max_mv : int; exact_mv : bool }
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
    | Each_opp_sacrifices_creature of { nontoken_only : bool; token_only : bool }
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

  (** A body binds one primary target. [May] and [Sequence] share that binding.
      Each mode is a separate body, checked and announced independently. *)
  val requirements : t -> requirement list
  val has_chosen_target : t -> bool
  val uses_event_subject : t -> bool
  val target_result : t -> (Target_spec.t, string) Result.t
  val target : t -> Target_spec.t
end

module Trigger_event : sig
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
  val recipients : t -> recipients
  val enters : ?controller:Player_rel.t -> ?cast_only:bool -> Object_filter.t -> t
  val cast
    :  ?caster:Player_rel.t
    -> ?nth_this_turn:int
    -> ?without_mana:bool
    -> ?include_copies:bool
    -> Object_filter.t
    -> t
  val damage
    :  ?kind:damage_kind
    -> ?exact_amount:int
    -> Object_filter.t
    -> damage_target
    -> t
  val damage_received : ?kind:damage_kind -> ?exact_amount:int -> Object_filter.t -> t
  val attacks
    :  ?attacker:Object_filter.t
    -> ?player:Player_rel.t
    -> ?minimum:int
    -> ?first_time:bool
    -> ?defending:Player_rel.t
    -> unit
    -> t
end

module Trigger_payment : sig
  type t =
    | Affected_player_may_pay_to_prevent of int
    | Controller_may_pay_to_resolve of int
    | Controller_may_pay_hybrid_to_resolve of Card.Color.t * Card.Color.t
  [@@deriving sexp, compare, equal]
end

module Trigger_condition : sig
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

module Trigger_def : sig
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

module Activation_cost : sig
  type t =
    { mana : Cr_mana_cost.t
    ; tap_self : bool
    ; sacrifice_self : bool
    ; sacrifice_artifacts : int
    ; sacrifice_nonlands : int
    ; sacrifice_creatures : int
    ; pay_life : int
    ; pay_commander_colors_life : bool
    ; discard_card : bool
    ; exile_gy_cards : int
    ; remove_counters : (Counter_kind.t * int) option
    ; sacrifice_token_named : string option
    ; sacrifice_matching : Object_filter.t option
    }
  [@@deriving sexp, compare, equal]

  val empty : t
end

module Activated_ability_def : sig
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

module Static_def : sig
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
    | Attack_tax_fixed of int (** Propaganda / Ghostly Prison *)
    | Attack_tax_per_enchantment (** Sphere of Safety *)
    | No_max_hand_size
    | Max_hand_size_twenty
    | Play_from_top_life (** Bolas's Citadel *)
    | Play_from_top_when_attached (** The Reality Chip *)
    | Play_artifacts_colorless_from_top (** Mystic Forge *)
    | Cost_reduction_instants_sorceries of int (** Goblin Electromancer *)
    | Cost_reduction_white of int (** The Wind Crystal *)
    | Cost_reduction_attacking_creatures (** Ancient Stone Idol *)
    | Cost_reduction_opp_noncombat_damage (** Chandra's Incinerator *)
    | Cost_reduction_noncreature_artifacts_mv (** Metalwork Colossus *)
    | Grant_affinity_to_creatures (** Tezzeret *)
    | Grant_improvise_to_nonartifacts (** Inspiring Statuary *)
    | Grant_flash_to_artifacts_colorless (** Liberator *)
    | Liesa_commander_life_tax
    | Krrik_phyrexian_black
    | Unwinding_clock
    | Victory_chimes_untap
    | Urza_artifacts_tap_for_blue
    | Double_own_life_gain (** The Wind Crystal *)
    | Opps_creatures_enter_tapped (** Authority of the Consuls *)
    | Opps_artifacts_creatures_enter_tapped (** Blind Obedience *)
    | Skip_opp_extra_turns (** Trouble in Pairs *)
    | Doesnt_untap_in_untap_step (** Goblin Sharpshooter *)
    | Enters_with_counters of Counter_kind.t * int
    | Enters_under_opp_control (** Pendant of Prosperity *)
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

module Spell : sig
  type t =
    | Resolve of Effect.t
    | Permanent_aura of { enchant : Target_spec.permanent }
  [@@deriving sexp, compare, equal]

  val body : t -> Effect.t
  val enchant : t -> Target_spec.permanent option
  val target : t -> Target_spec.t
end

module Untargeted_effect : sig
  type t [@@deriving sexp, compare, equal]

  val create : Effect.t -> (t, string) Result.t
  val body : t -> Effect.t
end

module Alt_cost : sig
  type t =
    | Overload of { cost : Cr_mana_cost.t; body : Untargeted_effect.t }
    | Flashback of Cr_mana_cost.t
    | Warp of Cr_mana_cost.t
    | Disguise of Cr_mana_cost.t
    | Free_if_commander
    | Without_paying_mana_cost
    | Bolas_citadel_life
  [@@deriving sexp, compare, equal]

  val mana : t -> Cr_mana_cost.t
end

module Additional_cost : sig
  type t =
    | Offspring of Cr_mana_cost.t
    | Pay_life_or_discard of { life : int }
    | Pay_x_life
    | Retrace_discard_land
  [@@deriving sexp, compare, equal]
end

module Face_def : sig
  type transformation = Warped_eclipse | Great_work | Ravenous_neonate

  val transform : transformation -> Printed_characteristics.t -> Printed_characteristics.t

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

  val disguise_cost : Cr_mana_cost.t
  val back_spell : t -> spell option
  val back_land : t -> land_face option
  val land_oracle : Card.Oracle_card.t -> land_face -> Card.Oracle_card.t
end

module Card_def : sig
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

  (** Apply after checking the spell against the printed card. *)
  val with_spell_subtypes : t -> t
  val cast_faces
    :  t
    -> Card.Oracle_card.t
    -> (Face_def.selected * Alt_cost.t option) list

  val schema_version : int
  val yojson_of_t : t -> Yojson.Safe.t
  val t_of_yojson : Yojson.Safe.t -> t
  val default : name:string -> coverage:Coverage_tier.t -> t
end

(** A chosen recipient, retaining the distinction between battlefield and
    graveyard objects that share the same protocol representation. *)
module Bound_targets : sig
  type t

  val for_ability : Effect.t -> Action.Target.t option -> t
  val rule : t -> Target_spec.t
  val primary : t -> Action.Target.t option
  val additional : t -> Action.Target.t list
end

(** [create] binds the selected face and cost. [announce] completes mode
    and target choices before payment. [choose_x] assigns X once, including
    zero. The immutable announcement survives redirection and copying. *)
module Cast_plan : sig
  type t = private
    { obj_id : Ids.Card_instance_id.t
    ; from_zone : Zone.t
    ; face : Face_def.selected
    ; spell : Spell.t
    ; alt_cost : Alt_cost.t option
    ; additional_costs : Additional_cost.t list
    ; chosen_x : int option
    ; targets : Bound_targets.t
    }

  val create
    :  obj_id:Ids.Card_instance_id.t
    -> from_zone:Zone.t
    -> face:Face_def.selected
    -> alt_cost:Alt_cost.t option
    -> additional_costs:Additional_cost.t list
    -> target:Action.Target.t option
    -> t

  val announce
    :  ?modes:(string * Effect.t) list
    -> t
    -> target:Action.Target.t option
    -> additional:(Target_spec.t * Action.Target.t list) option
    -> t

  val requires_x : t -> bool
  val choose_x : t -> int -> t
  val spell : Face_def.selected -> Alt_cost.t option -> Spell.t
  val mana_value : t -> int
end

val turn_face_up : Cr_mana_cost.t -> Activated_ability_def.t
val free_equip : Activated_ability_def.t
val fumarole_switch : Activated_ability_def.t
val mantle_pump : Activated_ability_def.t

val normalize_name : string -> string
val front_face_name : string -> string
val normalize_extra_defs : Card_def.t String.Map.t -> Card_def.t String.Map.t
module Resolution : sig
  type t =
    | Builtin of Card_def.t
    | Compiled of Card_def.t
    | Fallback of Card_def.t
end

(** Resolve a deck card against validated overlays. For untrusted definitions use
    [Deck_support] to run the engine validator before admission. *)
val resolve : ?extra_defs:Card_def.t String.Map.t -> Card.Oracle_card.t -> Resolution.t

val lookup : ?extra_defs:Card_def.t String.Map.t -> Card.Oracle_card.t -> Card_def.t

(** Includes the intrinsic text of a generated token, independent of its name. *)
val rules_for_face : extra_defs:Card_def.t String.Map.t -> Printed_characteristics.t -> Card_def.t

val lookup_by_name : ?extra_defs:Card_def.t String.Map.t -> string -> Card_def.t option
val has_builtin : string -> bool
val has_compiled : ?extra_defs:Card_def.t String.Map.t -> string -> bool
val registered_card_names : unit -> string list

module Coverage_report : sig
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

  val compute : ?extra_defs:Card_def.t String.Map.t -> (Seat.t * Deck.t) list -> t
  val to_string : t -> string
end

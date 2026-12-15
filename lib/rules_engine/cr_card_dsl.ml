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
    ; dynamic_artifact_pt : bool
    }
  [@@deriving sexp, compare, equal]

  let treasure =
    { name = "Treasure"
    ; types = [ Artifact ]
    ; subtypes = [ Treasure ]
    ; colors = []
    ; power = None
    ; toughness = None
    ; keywords = []
    ; tapped = false
    ; dynamic_artifact_pt = false
    }
  ;;

  let bird_2_2 =
    { name = "Bird"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Bird" ]
    ; colors = [ U ]
    ; power = Some 2
    ; toughness = Some 2
    ; keywords = [ Flying ]
    ; tapped = false
    ; dynamic_artifact_pt = false
    }
  ;;

  let elephant_3_3 =
    { name = "Elephant"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Elephant" ]
    ; colors = [ G ]
    ; power = Some 3
    ; toughness = Some 3
    ; keywords = []
    ; tapped = false
    ; dynamic_artifact_pt = false
    }
  ;;

  let ape_3_3 =
    { name = "Ape"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Ape" ]
    ; colors = [ G ]
    ; power = Some 3
    ; toughness = Some 3
    ; keywords = []
    ; tapped = false
    ; dynamic_artifact_pt = false
    }
  ;;

  let elemental_4_4 =
    { name = "Elemental"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Elemental" ]
    ; colors = [ U; R ]
    ; power = Some 4
    ; toughness = Some 4
    ; keywords = []
    ; tapped = false
    ; dynamic_artifact_pt = false
    }
  ;;

  let spirit_1_1 =
    { name = "Spirit"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Spirit" ]
    ; colors = []
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = []
    ; tapped = false
    ; dynamic_artifact_pt = false
    }
  ;;

  let insect_1_1_haste =
    { name = "Insect"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Insect" ]
    ; colors = [ U; R ]
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = [ Flying; Haste ]
    ; tapped = false
    ; dynamic_artifact_pt = false
    }
  ;;

  let knight_2_2 =
    { name = "Knight"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Knight" ]
    ; colors = [ W ]
    ; power = Some 2
    ; toughness = Some 2
    ; keywords = []
    ; tapped = false
    ; dynamic_artifact_pt = false
    }
  ;;

  let soldier_1_1_tapped =
    { name = "Soldier"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Soldier" ]
    ; colors = [ W ]
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = []
    ; tapped = true
    ; dynamic_artifact_pt = false
    }
  ;;

  let bat_1_1_flying =
    { name = "Bat"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Bat" ]
    ; colors = [ B ]
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = [ Flying ]
    ; tapped = false
    ; dynamic_artifact_pt = false
    }
  ;;

  let shapeshifter_3_2 =
    { name = "Shapeshifter"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Shapeshifter" ]
    ; colors = []
    ; power = Some 3
    ; toughness = Some 2
    ; keywords = []
    ; tapped = false
    ; dynamic_artifact_pt = false
    }
  ;;

  let thopter_1_1 =
    { name = "Thopter"
    ; types = [ Artifact; Creature ]
    ; subtypes = [ Artifact_creature_type "Thopter" ]
    ; colors = []
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = [ Flying ]
    ; tapped = false
    ; dynamic_artifact_pt = false
    }
  ;;

  let servo_1_1 =
    { name = "Servo"
    ; types = [ Artifact; Creature ]
    ; subtypes = [ Artifact_creature_type "Servo" ]
    ; colors = []
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = []
    ; tapped = false
    ; dynamic_artifact_pt = false
    }
  ;;

  let construct_4_4 =
    { name = "Construct"
    ; types = [ Artifact; Creature ]
    ; subtypes = [ Artifact_creature_type "Construct" ]
    ; colors = []
    ; power = Some 4
    ; toughness = Some 4
    ; keywords = []
    ; tapped = false
    ; dynamic_artifact_pt = false
    }
  ;;

  let construct_6_12_trample =
    { name = "Construct"
    ; types = [ Artifact; Creature ]
    ; subtypes = [ Artifact_creature_type "Construct" ]
    ; colors = []
    ; power = Some 6
    ; toughness = Some 12
    ; keywords = [ Trample ]
    ; tapped = false
    ; dynamic_artifact_pt = false
    }
  ;;

  let necron_2_2 =
    { name = "Necron Warrior"
    ; types = [ Artifact; Creature ]
    ; subtypes = [ Artifact_creature_type "Necron" ]
    ; colors = [ B ]
    ; power = Some 2
    ; toughness = Some 2
    ; keywords = []
    ; tapped = false
    ; dynamic_artifact_pt = false
    }
  ;;

  let pilot_1_1 =
    { name = "Pilot"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type "Pilot" ]
    ; colors = []
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = []
    ; tapped = false
    ; dynamic_artifact_pt = false
    }
  ;;

  let urza_construct =
    { name = "Construct"
    ; types = [ Artifact; Creature ]
    ; subtypes = [ Artifact_creature_type "Construct" ]
    ; colors = []
    ; power = Some 0
    ; toughness = Some 0
    ; keywords = []
    ; tapped = false
    ; dynamic_artifact_pt = true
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
    | Moonsnare_tap_other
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
    | Sequence of t list
    | Draw of int
    | Each_player_draws of int
    | Target_player_draws of int
    | Draw_x
    | Each_player_draws_x
    | Gain_life of int
    | Lose_life of int
    | Target_player_loses_life of int
    | Target_opp_loses_life of int
    | Each_opp_loses_life of int
    | Each_player_takes_damage of int
    | Drain_each_opponent of int
    | Drain_affected_player of int
    | Deal_damage_to_target of int
    | Deal_damage_each_opponent of int
    | Deal_damage_each_opp_and_creatures of int
    | Deal_damage_each_opp_creature of int
    | Destroy_target of { cant_regenerate : bool }
    | Exile_target
    | Exile_target_and_gain_power_life
    | Exile_target_and_fetch_basic
    | Destroy_target_and_give_token of Token_spec.t
    | Exile_target_and_give_token of Token_spec.t
    | Bounce_target
    | Tuck_target_to_library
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
        { unless_pay : int option
        ; give_tokens : (Token_spec.t * int) option
        ; arcane_denial : bool
        }
    | Create_tokens of
        { token : Token_spec.t
        ; count : int
        ; for_opponent : bool
        }
    | Create_x_tokens of Token_spec.t
    | Scry of int
    | Surveil of int
    | Mill_self of int
    | Mill_target_player of int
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
    | Add_mana of Mana_symbol.t * int
    | Add_persistent_red of int
    | Add_counters_self of Counter_kind.t * int
    | Add_counters_target of Counter_kind.t * int
    | Pump_target_eot of int * int
    | Pump_all_own_creatures of
        { power : int
        ; toughness : int
        ; permanent_counters : bool
        }
    | Grant_keywords_own_creatures_eot of Cr_keyword.t list
    | Grant_self_keyword_eot of Cr_keyword.t
    | Target_cant_be_blocked_eot
    | Target_cant_block_eot
    | Donate_target_to_opponent
    | Donate_self_to_opponent
    | Donate_self_to_right_and_roll_d4_treasures
    | Exchange_control_targets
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
    | Return_gy_card_to_hand of Target_spec.t
    | Return_gy_instant_or_sorcery_to_top
    | Exile_target_gy
    | Exile_each_opp_gy
    | Exile_target_gy_card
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
    | Batwing_brume
    | Chaos_warp
    | Gifts_ungiven
    | Promise_of_loyalty
    | Minds_aglow
    | Starfall_invocation
    | Gray_merchant_drain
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
    | Make_target_artifact_eot
    | Equip_self_to_target
    | Reconfigure_toggle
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
    | Revival_revenge
    | Reanimate_gy_card of
        { spec : Target_spec.t
        ; any_gy : bool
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
    | Target_player_discards of int
    | Wheel of
        { each_player : bool
        ; draw : int
        }
    | Deal_damage_x_to_target
    | Flicker_target
    | Modal of
        { header : string
        ; min_choices : int
        ; max_choices : int
        ; modes : (string * Target_spec.t * t) list
        }
  [@@deriving sexp, compare, equal]
end

module Trigger_event = struct
  type t =
    | On_etb_self
    | On_etb_other_creature
    | On_etb_own_creature_or_artifact
    | On_etb_own_artifact
    | On_etb_opp_creature
    | On_etb_opp_land
    | On_etb_own_land
    | On_etb_own_creature
    | On_ltb_self
    | On_dies_self
    | On_dies_any_creature
    | On_dies_own_creature
    | On_you_cast_any_spell
    | On_you_cast_noncreature
    | On_you_cast_creature
    | On_you_cast_enchantment
    | On_you_cast_instant_or_sorcery
    | On_you_cast_artifact
    | On_you_cast_black_spell
    | On_any_player_casts_spell
    | On_any_player_casts_second_spell
    | On_opp_casts_spell
    | On_opp_casts_noncreature
    | On_opp_casts_second_spell
    | On_you_draw
    | On_opp_draws
    | On_opp_draws_second_card
    | On_any_player_draws_second_card
    | On_you_gain_life
    | On_you_lose_life
    | On_opp_loses_life
    | On_you_pay_life
    | On_counter_put_on_self
    | On_source_deals_exact_1_damage
    | On_noncombat_damage_to_opp
    | On_creature_dealt_damage
    | On_enchanted_deals_damage_to_opp
    | On_enchanted_deals_damage_to_player
    | On_self_combat_damage_to_player
    | On_self_attacks
    | On_you_attack_with_two_or_more
    | On_opp_attacks_you_with_two_or_more
    | On_your_upkeep
    | On_each_upkeep
    | On_each_draw_step
    | On_your_first_main
    | On_your_begin_combat
    | On_your_end_step
    | On_each_end_step
    | On_self_untaps
    | On_lose_control_of_self
    | On_card_put_into_opp_gy
    | On_artifact_leaves_your_gy
    | On_self_tapped_for_mana
  [@@deriving sexp, compare, equal]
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
    | Self_has_at_least_counters of Counter_kind.t * int
  [@@deriving sexp, compare, equal]
end

module Trigger_def = struct
  type t =
    { event : Trigger_event.t
    ; label : string
    ; target : Target_spec.t
    ; eff : Effect.t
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
    }
  ;;
end

module Activated_ability_def = struct
  type timing =
    | Instant_speed
    | Sorcery_speed
    | Your_turn_only
  [@@deriving sexp, compare, equal]

  type t =
    { label : string
    ; cost : Activation_cost.t
    ; timing : timing
    ; once_per_turn : bool
    ; from_zone : Zone.t
    ; target : Target_spec.t
    ; eff : Effect.t
    }
  [@@deriving sexp, compare, equal]
end

module Static_def = struct
  type t =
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

module Mdfc_land_side = struct
  type t =
    { name : string
    ; colors : Card.Color.t list
    ; etb : Land_etb_condition.t
    }
  [@@deriving sexp, compare, equal]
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
    ; spell_target : Target_spec.t
    ; spell_effect : Effect.t
    ; overload : (Cr_mana_cost.t * Effect.t) option
    ; flashback : Cr_mana_cost.t option
    ; cycling : Cr_mana_cost.t option
    ; channel : (Cr_mana_cost.t * Target_spec.t * Effect.t) option
    ; free_if_commander : bool
    ; additional_life_or_discard : int option
    ; additional_pay_x_life : bool
    ; aura_target : Target_spec.t option
    ; mdfc_land : Mdfc_land_side.t option
    ; triggers : Trigger_def.t list
    ; activated : Activated_ability_def.t list
    ; statics : Static_def.t list
    }
  [@@deriving sexp, compare, equal]

  let yojson_of_t (t : t) : Yojson.Safe.t =
    `String (Sexp.to_string_mach (sexp_of_t t))
  ;;

  let t_of_yojson : Yojson.Safe.t -> t = function
    | `String s -> t_of_sexp (Sexp.of_string s)
    | other ->
      failwithf
        "Card_def.t_of_yojson: expected string Sexp, got %s"
        (Yojson.Safe.to_string other)
        ()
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
    ; spell_target = Target_spec.No_target
    ; spell_effect = Effect.Nop
    ; overload = None
    ; flashback = None
    ; cycling = None
    ; channel = None
    ; free_if_commander = false
    ; additional_life_or_discard = None
    ; additional_pay_x_life = false
    ; aura_target = None
    ; mdfc_land = None
    ; triggers = []
    ; activated = []
    ; statics = []
    }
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
  ?(spell_target = Target_spec.No_target)
  ?(spell_effect = Effect.Nop)
  ?overload
  ?flashback
  ?cycling
  ?channel
  ?(free_if_commander = false)
  ?additional_life_or_discard
  ?(additional_pay_x_life = false)
  ?aura_target
  ?mdfc_land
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
  ; spell_target
  ; spell_effect
  ; overload
  ; flashback
  ; cycling
  ; channel
  ; free_if_commander
  ; additional_life_or_discard
  ; additional_pay_x_life
  ; aura_target
  ; mdfc_land
  ; triggers
  ; activated
  ; statics
  }
;;

let trig
  ?(target = Target_spec.No_target)
  ?(once_per_turn = false)
  ?(requires_untapped = false)
  ?(condition = Trigger_condition.Always)
  ?optional_payment
  ~label
  event
  eff
  : Trigger_def.t
  =
  { event; label; target; eff; once_per_turn; requires_untapped; condition; optional_payment }
;;

let act
  ?(cost = Activation_cost.empty)
  ?(timing = Activated_ability_def.Instant_speed)
  ?(once_per_turn = false)
  ?(from_zone = Zone.Battlefield)
  ?(target = Target_spec.No_target)
  ~label
  eff
  : Activated_ability_def.t
  =
  { label; cost; timing; once_per_turn; from_zone; target; eff }
;;

let mc = Cr_mana_cost.make

let basic_land name blt =
  base_def
    ~coverage:Full
    name
    ~subtypes:[ Basic blt ]
    ~mana_abilities:[ Simple_colors [ Basic_land_type.color blt ] ]
;;

let shock_land name b1 b2 =
  base_def
    ~coverage:(Partial "shock payment auto-decided (pays 2 life if life > 6) instead of player-chosen")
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
    ~coverage:(Partial "surveil 1 uses heuristic instead of player choice")
    name
    ~subtypes:[ Basic b1; Basic b2 ]
    ~land_etb:Always_tapped
    ~mana_abilities:[ Simple_colors [ Basic_land_type.color b1; Basic_land_type.color b2 ] ]
    ~triggers:[ trig ~label:(name ^ " surveil 1") On_etb_self (Surveil 1) ]
;;

let talisman name c1 c2 =
  base_def ~coverage:Full name ~mana_abilities:[ Pain [ c1; c2 ] ]
;;

let signet_artifact name c1 c2 =
  base_def ~coverage:Full name ~mana_abilities:[ Signet (c1, c2) ]
;;

let all_card_defs : Card_def.t list =
  let open Card.Color in
  [ (* ==================== 72 LANDS + FOREST ==================== *)
    basic_land "Plains" Plains
  ; basic_land "Island" Island
  ; basic_land "Swamp" Swamp
  ; basic_land "Mountain" Mountain
  ; basic_land "Forest" Forest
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
      ~coverage:(Partial "modeled as dual land instead of choosing MDFC front/back face on play")
      "Brightclimb Pathway"
      ~mana_abilities:[ Simple_colors [ W; B ] ]
  ; base_def
      ~coverage:(Partial "modeled as dual land instead of choosing MDFC front/back face on play")
      "Riverglide Pathway"
      ~mana_abilities:[ Simple_colors [ U; R ] ]
  ; base_def ~coverage:Full "Command Tower" ~mana_abilities:[ Command_tower ]
  ; base_def ~coverage:Full "Exotic Orchard" ~mana_abilities:[ Exotic_orchard ]
  ; base_def
      ~coverage:(Partial "Spirit token trigger gives token to first opponent instead of player-chosen target opponent")
      "Forbidden Orchard"
      ~mana_abilities:[ Forbidden_orchard ]
      ~triggers:
        [ trig
            ~label:"Forbidden Orchard spirit"
            On_self_tapped_for_mana
            (Create_tokens { token = Token_spec.spirit_1_1; count = 1; for_opponent = true })
        ]
  ; base_def ~coverage:Full "Ancient Tomb" ~mana_abilities:[ Colorless { amount = 2; self_damage = 2 } ]
  ; base_def
      ~coverage:(Partial "target player restricted to opponents (cannot target self)")
      "Bojuka Bog"
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ B ] ]
      ~triggers:[ trig ~label:"Bojuka Bog exile GY" ~target:Opponent_player On_etb_self Exile_target_gy ]
  ; base_def
      ~coverage:(Partial "auto-picks first artifact in graveyard instead of player-chosen target")
      "Buried Ruin"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Return artifact from GY"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true; sacrifice_self = true }
            ~target:Target_own_gy_artifact
            (Return_gy_card_to_hand Target_own_gy_artifact)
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
      ~coverage:(Partial "omits tap-creature-for-any-color mana ability")
      "Scene of the Crime"
      ~land_etb:Always_tapped
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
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
      ~coverage:(Partial "opponents do not discard and controller discard is engine-chosen")
      "Geier Reach Sanitarium"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Each player loots"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            (Sequence [ Each_player_draws 1; Discard_self 1 ])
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
      ~coverage:(Partial "auto-picks first instant/sorcery in graveyard instead of player-chosen may trigger")
      "Mystic Sanctuary"
      ~subtypes:[ Basic Island ]
      ~land_etb:Untapped_if_three_or_more_other_islands
      ~mana_abilities:[ Simple_colors [ U ] ]
      ~triggers:
        [ trig
            ~label:"Mystic Sanctuary reclaim spell"
            ~requires_untapped:true
            On_etb_self
            Return_gy_instant_or_sorcery_to_top
        ]
  ; base_def
      ~coverage:(Partial "channel target restricted to opponent nonland permanents")
      "Otawara, Soaring City"
      ~mana_abilities:[ Simple_colors [ U ] ]
      ~channel:(mc ~generic:3 [ U ], Target_opponent_nonland_permanent, Bounce_target)
  ; base_def
      ~coverage:Full
      "Reliquary Tower"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~statics:[ No_max_hand_size ]
  ; base_def ~coverage:Full "River of Tears" ~mana_abilities:[ River_of_tears ]
  ; base_def
      ~coverage:(Partial "auto-picks first Island/Mountain in library instead of player-chosen search")
      "Scalding Tarn"
      ~activated:
        [ act
            ~label:"Fetch Island or Mountain"
            ~cost:{ Activation_cost.empty with tap_self = true; pay_life = 1; sacrifice_self = true }
            (Search_land_to_battlefield
               { basic_only = false; subtypes = Some [ Island; Mountain ]; tapped = false })
        ]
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

  (* ==================== 48 ARTIFACTS ==================== *)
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
            ~target:Target_nonland_permanent
            Make_target_artifact_eot
        ]
  ; base_def
      ~coverage:(Partial "channel always bottoms without owner's top/bottom choice")
      "Moonsnare Prototype"
      ~mana_abilities:[ Moonsnare_tap_other ]
      ~channel:(mc ~generic:4 [ U ], Target_opponent_nonland_permanent, Tuck_target_to_library)
  ; base_def
      ~coverage:(Partial "always adds {C} to controller instead of player of your choice")
      "Victory Chimes"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~statics:[ Victory_chimes_untap ]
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
            ~target:Target_own_creature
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
            ~target:Target_own_creature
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
            ~target:Target_own_creature
            Equip_self_to_target
        ]
  ; base_def
      ~coverage:(Partial "bounce target restricted to opponent creatures")
      "Aether Spellbomb"
      ~activated:
        [ act
            ~label:"Bounce creature"
            ~cost:{ Activation_cost.empty with mana = mc [ U ]; sacrifice_self = true }
            ~target:Target_opponent_creature
            Bounce_target
        ; act
            ~label:"Draw a card"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 []; sacrifice_self = true }
            (Draw 1)
        ]
  ; base_def
      ~coverage:(Partial "50-damage beam targets only opponents instead of any target")
      "Aetherflux Reservoir"
      ~triggers:
        [ trig ~label:"Aetherflux storm life" On_you_cast_any_spell (Gain_life (-1)) ]
      ~activated:
        [ act
            ~label:"Pay 50 life: Deal 50 damage"
            ~cost:{ Activation_cost.empty with pay_life = 50 }
            ~target:Opponent_player
            Aetherflux_beam
        ]
  ; base_def
      ~coverage:(Partial "omits opponent-land-ETB land-drop trigger and auto-picks Plains")
      "Archaeomancer's Map"
      ~triggers:
        [ trig ~label:"Archaeomancer's Map search Plains" On_etb_self (Search_basic_to_hand (Plains, 2)) ]
  ; base_def
      ~coverage:(Partial "sacrifice-10-nonlands ability auto-picks permanents and top peek not in Seat_view")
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
      ~coverage:(Partial "loot discard is engine-chosen instead of player-chosen")
      "Collector's Vault"
      ~activated:
        [ act
            ~label:"Loot and create Treasure"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            (Sequence
               [ Loot { draw = 1; discard = 1 }
               ; Create_tokens { token = Token_spec.treasure; count = 1; for_opponent = false }
               ])
        ]
  ; base_def
      ~coverage:(Partial "sacrifice ability requires a tapped creature target instead of 'up to one'")
      "Cryogen Relic"
      ~triggers:
        [ trig ~label:"Cryogen Relic ETB draw" On_etb_self (Draw 1)
        ; trig ~label:"Cryogen Relic LTB draw" On_ltb_self (Draw 1)
        ]
      ~activated:
        [ act
            ~label:"Put stun counter on tapped creature"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [ U ]; sacrifice_self = true }
            ~target:Target_tapped_creature
            (Add_counters_target (Stun, 1))
        ]
  ; base_def
      ~coverage:Full
      "Executioner's Capsule"
      ~activated:
        [ act
            ~label:"Destroy nonblack creature"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [ B ]; tap_self = true; sacrifice_self = true }
            ~target:Target_nonblack_creature
            (Destroy_target { cant_regenerate = false })
        ]
  ; base_def
      ~coverage:Full
      "Folio of Fancies"
      ~statics:[ No_max_hand_size ]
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
      ~triggers:[ trig ~label:"Font of Mythos draw 2" On_each_draw_step (Target_player_draws 2) ]
  ; base_def
      ~coverage:Full
      "Howling Mine"
      ~triggers:[ trig ~label:"Howling Mine draw" ~requires_untapped:true On_each_draw_step (Target_player_draws 1) ]
  ; base_def
      ~coverage:Full
      "Ichor Wellspring"
      ~triggers:
        [ trig ~label:"Ichor Wellspring ETB draw" On_etb_self (Draw 1)
        ; trig ~label:"Ichor Wellspring dies draw" On_dies_self (Draw 1)
        ]
  ; base_def ~coverage:Full "Inspiring Statuary" ~statics:[ Grant_improvise_to_nonartifacts ]
  ; base_def
      ~coverage:(Partial "discard cost is engine-chosen and unblockable target restricted to own creatures")
      "Key to the City"
      ~triggers:
        [ trig
            ~label:"Key to the City untap draw"
            ~optional_payment:(Controller_may_pay_to_resolve 2)
            On_self_untaps
            (Draw 1)
        ]
      ~activated:
        [ act
            ~label:"Make creature unblockable"
            ~cost:{ Activation_cost.empty with tap_self = true; discard_card = true }
            ~target:Target_own_creature
            Target_cant_be_blocked_eot
        ]
  ; base_def
      ~coverage:(Partial "draws immediately instead of next upkeep and omits library peek")
      "Mishra's Bauble"
      ~activated:
        [ act
            ~label:"Sacrifice: Delayed draw"
            ~cost:{ Activation_cost.empty with tap_self = true; sacrifice_self = true }
            (Draw 1)
        ]
  ; base_def
      ~coverage:(Partial "top-of-library peek is not exposed in Seat_view")
      "Mystic Forge"
      ~statics:[ Play_artifacts_colorless_from_top ]
      ~activated:
        [ act
            ~label:"Exile top card"
            ~cost:{ Activation_cost.empty with tap_self = true; pay_life = 1 }
            Mystic_forge_exile_top
        ]
  ; base_def
      ~coverage:(Partial "opponent on ETB is not player-chosen and omits optional land drops from hand")
      "Pendant of Prosperity"
      ~statics:[ Enters_under_opp_control ]
      ~activated:
        [ act
            ~label:"Draw and drop land with owner"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            Pendant_of_prosperity_activate
        ]
  ; base_def
      ~coverage:(Partial "Vehicle Crew 3 ability not implemented")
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
        ]
  ; base_def
      ~coverage:Full
      "Retrofitter Foundry"
      ~activated:
        [ act
            ~label:"Create 1/1 Servo"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            (Create_tokens { token = Token_spec.servo_1_1; count = 1; for_opponent = false })
        ; act
            ~label:"Sac Servo -> 1/1 Thopter"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:1 []
              ; tap_self = true
              ; sacrifice_token_named = Some "Servo"
              }
            (Create_tokens { token = Token_spec.thopter_1_1; count = 1; for_opponent = false })
        ; act
            ~label:"Sac Thopter -> 4/4 Construct"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; sacrifice_token_named = Some "Thopter"
              }
            (Create_tokens { token = Token_spec.construct_4_4; count = 1; for_opponent = false })
        ; act
            ~label:"Untap Foundry"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:3 [] }
            Untap_self
        ]
  ; base_def
      ~coverage:(Partial "{1} top-3 library reorder is a no-op (no reorder choice in Engine_intf)")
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
      ~coverage:(Partial "ETB graveyard exile auto-picks first graveyard card instead of player-chosen target")
      "Soul-Guide Lantern"
      ~triggers:[ trig ~label:"Soul-Guide Lantern ETB" ~target:Target_gy_card On_etb_self Exile_target_gy_card ]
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
      ~coverage:(Partial "Card_type.t encodes planeswalkers as Artifact (affected by artifact effects); omits -8 ultimate, planeswalker combat targeting, and -3 auto-picks GY artifact")
      "Tezzeret, Master of the Bridge"
      ~is_planeswalker:true
      ~statics:[ Grant_affinity_to_creatures; Enters_with_counters (Loyalty, 5) ]
      ~activated:
        [ act
            ~label:"+2: Drain X = artifacts"
            ~timing:Sorcery_speed
            ~once_per_turn:true
            Tezzeret_plus_two
        ; act
            ~label:"-3: Return artifact from GY"
            ~cost:{ Activation_cost.empty with remove_counters = Some (Loyalty, 3) }
            ~timing:Sorcery_speed
            ~once_per_turn:true
            ~target:Target_own_gy_artifact
            (Return_gy_card_to_hand Target_own_gy_artifact)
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
      ~coverage:(Partial "auto-picks first basic land in library instead of player-chosen search")
      "Wayfarer's Bauble"
      ~activated:
        [ act
            ~label:"Search basic land tapped"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true; sacrifice_self = true }
            (Search_land_to_battlefield { basic_only = true; subtypes = None; tapped = true })
        ]
  ; base_def
      ~coverage:(Partial "omits opponent Wedding Ring mirror draw and life-gain triggers")
      "Wedding Ring"
      ~triggers:[ trig ~label:"Wedding Ring copy" ~target:Opponent_player On_etb_self Wedding_ring_etb ]

  (* ==================== 29 ENCHANTMENTS + CR STAPLES ==================== *)
  ; base_def
      ~coverage:Full
      "Authority of the Consuls"
      ~statics:[ Opps_creatures_enter_tapped ]
      ~triggers:[ trig ~label:"Authority of the Consuls gain 1" On_etb_opp_creature (Gain_life 1) ]
  ; base_def
      ~coverage:(Partial "engine-fixed mode selection; omits Hire a Mercenary 3/2 Shapeshifter mode")
      "Black Market Connections"
      ~triggers:[ trig ~label:"Black Market Connections" On_your_first_main Black_market_connections ]
  ; base_def
      ~coverage:Full
      "Blind Obedience"
      ~extra_keywords:[ Extort ]
      ~statics:[ Opps_artifacts_creatures_enter_tapped ]
  ; base_def
      ~coverage:(Partial "optional 'may' on both triggers is auto-accepted")
      "Bloodchief Ascension"
      ~triggers:
        [ trig
            ~label:"Bloodchief quest counter"
            ~condition:Opp_lost_at_least_2_life_this_turn
            On_each_end_step
            (Add_counters_self (Quest, 1))
        ; trig
            ~label:"Bloodchief drain 2"
            ~condition:(Self_has_at_least_counters (Quest, 3))
            On_card_put_into_opp_gy
            (Drain_affected_player 2)
        ]
  ; base_def
      ~coverage:(Partial "enchant target restricted to own creatures and 'may draw' auto-accepted")
      "Curiosity"
      ~subtypes:[ Aura ]
      ~aura_target:Target_own_creature
      ~triggers:[ trig ~label:"Curiosity draw" On_enchanted_deals_damage_to_opp (Draw 1) ]
  ; base_def
      ~coverage:(Partial "enchant target restricted to opponent creatures")
      "Darksteel Mutation"
      ~subtypes:[ Aura ]
      ~aura_target:Target_opponent_creature
      ~statics:[ Darksteel_mutation_aura ]
  ; base_def
      ~coverage:Full
      "Descent into Avernus"
      ~triggers:[ trig ~label:"Descent into Avernus" On_your_upkeep Descent_into_avernus_upkeep ]
  ; base_def
      ~coverage:Full
      "Dictate of Kruphix"
      ~extra_keywords:[ Flash ]
      ~triggers:[ trig ~label:"Dictate of Kruphix draw" On_each_draw_step (Target_player_draws 1) ]
  ; base_def
      ~coverage:(Partial "infinite combo with Sanguine Bond uses a name-keyed shortcut after 4 ticks")
      "Exquisite Blood"
      ~triggers:[ trig ~label:"Exquisite Blood gain" On_opp_loses_life (Gain_life (-2)) ]
  ; base_def
      ~coverage:Full
      "Font of Agonies"
      ~triggers:[ trig ~label:"Font of Agonies blood counters" On_you_pay_life (Add_counters_self (Blood, 1)) ]
      ~activated:
        [ act
            ~label:"Remove 4 blood counters: Destroy creature"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:1 [ B ]
              ; remove_counters = Some (Blood, 4)
              }
            ~target:Target_creature
            (Destroy_target { cant_regenerate = false })
        ]
  ; base_def ~coverage:Full "Ghostly Prison" ~statics:[ Attack_tax_fixed 2 ]
  ; base_def
      ~coverage:(Partial "ETB auto-picks one nonland per opponent instead of player-chosen targets")
      "Grasp of Fate"
      ~triggers:[ trig ~label:"Grasp of Fate ETB exile" On_etb_self Grasp_of_fate_etb ]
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
      ~aura_target:Target_creature_land_or_planeswalker
      ~statics:[ Imprisoned_in_the_moon_aura ]
  ; base_def
      ~coverage:Full
      "Lunar Convocation"
      ~triggers:[ trig ~label:"Lunar Convocation end step" On_your_end_step Lunar_convocation_end_step ]
      ~activated:
        [ act
            ~label:"Pay 1B + 2 life: Draw"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [ B ]; pay_life = 2 }
            (Draw 1)
        ]
  ; base_def
      ~coverage:(Partial "omits fewer-lands condition, searches for controller instead of active player, and auto-picks basic")
      "Oath of Lieges"
      ~triggers:
        [ trig
            ~label:"Oath of Lieges land fetch"
            On_each_upkeep
            (Search_land_to_battlefield { basic_only = true; subtypes = None; tapped = false })
        ]
  ; base_def
      ~coverage:(Partial "enchant target restricted to own creatures and 'may draw' auto-accepted")
      "Ophidian Eye"
      ~extra_keywords:[ Flash ]
      ~subtypes:[ Aura ]
      ~aura_target:Target_own_creature
      ~triggers:[ trig ~label:"Ophidian Eye draw" On_enchanted_deals_damage_to_opp (Draw 1) ]
  ; base_def
      ~coverage:(Partial "auto-picks first creature in graveyard instead of player-chosen target")
      "Phyrexian Reclamation"
      ~activated:
        [ act
            ~label:"Return creature from GY"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [ B ]; pay_life = 2 }
            ~target:Target_own_gy_creature
            (Return_gy_card_to_hand Target_own_gy_creature)
        ]
  ; base_def
      ~coverage:Full
      "Polluted Bonds"
      ~triggers:[ trig ~label:"Polluted Bonds drain 2" On_etb_opp_land (Drain_affected_player 2) ]
  ; base_def ~coverage:Full "Propaganda" ~statics:[ Attack_tax_fixed 2 ]
  ; base_def
      ~coverage:(Partial "approximates damage as life loss rather than damage dealt by Repercussion")
      "Repercussion"
      ~triggers:[ trig ~label:"Repercussion redirect" On_creature_dealt_damage (Lose_life (-1)) ]
  ; base_def
      ~coverage:(Partial "infinite combo with Exquisite Blood uses a name-keyed shortcut after 4 ticks")
      "Sanguine Bond"
      ~triggers:
        [ trig ~label:"Sanguine Bond drain" ~target:Opponent_player On_you_gain_life (Target_opp_loses_life (-2)) ]
  ; base_def
      ~coverage:(Partial "bounce target not restricted to the specific player dealt damage")
      "Sigil of Sleep"
      ~subtypes:[ Aura ]
      ~aura_target:Target_own_creature
      ~triggers:
        [ trig
            ~label:"Sigil of Sleep bounce"
            ~target:Target_opponent_creature
            On_enchanted_deals_damage_to_player
            Bounce_target
        ]
  ; base_def
      ~coverage:Full
      "Smothering Tithe"
      ~triggers:
        [ trig
            ~label:"Smothering Tithe"
            ~optional_payment:(Affected_player_may_pay_to_prevent 2)
            On_opp_draws
            (Create_tokens { token = Token_spec.treasure; count = 1; for_opponent = false })
        ]
  ; base_def ~coverage:Full "Sphere of Safety" ~statics:[ Attack_tax_per_enchantment ]
  ; base_def
      ~coverage:(Partial "always chooses Brotherhood (omits Enclave mode) and hardcodes Draw 2 instead of scaling with opponent draws")
      "Struggle for Project Purity"
      ~triggers:
        [ trig
            ~label:"Struggle for Project Purity Brotherhood"
            On_your_upkeep
            (Sequence [ Each_player_draws 1; Draw 2 ])
        ]
  ; base_def
      ~coverage:(Partial "extra-turn skip static has no extra-turn mechanic to interact with")
      "Trouble in Pairs"
      ~statics:[ Skip_opp_extra_turns ]
      ~triggers:
        [ trig ~label:"Trouble in Pairs (2nd draw)" On_opp_draws_second_card (Draw 1)
        ; trig ~label:"Trouble in Pairs (2nd spell)" On_opp_casts_second_spell (Draw 1)
        ; trig ~label:"Trouble in Pairs (2+ attackers)" On_opp_attacks_you_with_two_or_more (Draw 1)
        ]
  ; base_def
      ~coverage:Full
      "Unstoppable Plan"
      ~triggers:[ trig ~label:"Unstoppable Plan untap" On_your_end_step Untap_all_own_nonlands ]
  ; base_def
      ~coverage:Full
      "Wound Reflection"
      ~triggers:[ trig ~label:"Wound Reflection" On_each_end_step Wound_reflection_end_step ]
  (* Classic CR Layer & Replacement test staples *)
  ; base_def ~coverage:Full "Blood Moon" ~statics:[ Blood_moon_nonbasics_mountains ]
  ; base_def ~coverage:Full "Magus of the Moon" ~statics:[ Blood_moon_nonbasics_mountains ]
  ; base_def ~coverage:Full "Urborg, Tomb of Yawgmoth" ~statics:[ Urborg_all_lands_swamps ]
  ; base_def ~coverage:Full "Humility" ~statics:[ Humility_all_creatures_1_1 ]
  ; base_def ~coverage:Full "Dress Down" ~extra_keywords:[ Flash ] ~statics:[ Dress_down_remove_abilities ]
  ; base_def ~coverage:Full "Rest in Peace" ~statics:[ Rest_in_peace_exile_gy ]
  ; base_def ~coverage:Full "Boomerang" ~spell_target:Target_permanent ~spell_effect:Bounce_target

  (* ==================== 76 CREATURES ==================== *)
  ; base_def
      ~coverage:Full
      "Ancient Stone Idol"
      ~extra_keywords:[ Flash; Trample ]
      ~statics:[ Cost_reduction_attacking_creatures ]
      ~triggers:
        [ trig
            ~label:"Ancient Stone Idol Construct token"
            On_dies_self
            (Create_tokens
               { token = Token_spec.construct_6_12_trample; count = 1; for_opponent = false })
        ]
  ; base_def
      ~coverage:(Partial "triggers on casting instant/sorcery only; does not trigger on copies")
      "Archmage Emeritus"
      ~triggers:[ trig ~label:"Archmage Emeritus Magecraft" On_you_cast_instant_or_sorcery (Draw 1) ]
  ; base_def
      ~coverage:(Partial "engine-fixed choice between Feed and Friends instead of player modal choice")
      "Astarion, the Decadent"
      ~extra_keywords:[ Deathtouch; Lifelink ]
      ~triggers:[ trig ~label:"Astarion end step" On_your_end_step Astarion_end_step ]
  ; base_def
      ~coverage:Full
      "Baleful Strix"
      ~extra_keywords:[ Flying; Deathtouch ]
      ~triggers:[ trig ~label:"Baleful Strix ETB" On_etb_self (Draw 1) ]
  ; base_def
      ~coverage:(Partial "recipient restricted to opponents and chosen on resolution instead of on activation")
      "Bazaar Trader"
      ~activated:
        [ act
            ~label:"Donate permanent"
            ~cost:{ Activation_cost.empty with tap_self = true }
            ~target:Target_own_artifact_creature_or_land
            Donate_target_to_opponent
        ]
  ; base_def
      ~coverage:(Partial "omits Harnfel MDFC back face and boast-twice static ability")
      "Birgi, God of Storytelling"
      ~triggers:[ trig ~label:"Birgi red mana" On_you_cast_any_spell (Add_persistent_red 1) ]
  (* Back face verified via Scryfall MH3 #243:
     https://scryfall.com/card/mh3/243/boggart-trawler-boggart-bog
     "As this land enters, you may pay 3 life. If you don't, it enters tapped. {T}: Add {B}." *)
  ; base_def
      ~coverage:(Partial "MDFC 3-life bolt payment auto-decided and ETB exile restricted to opponents")
      "Boggart Trawler"
      ~mdfc_land:{ name = "Boggart Bog"; colors = [ B ]; etb = Bolt_pay_3_life }
      ~triggers:[ trig ~label:"Boggart Trawler exile GY" ~target:Opponent_player On_etb_self Exile_target_gy ]
  ; base_def
      ~coverage:(Partial "burn trigger targets only opponent creatures (omits planeswalkers)")
      "Chandra's Incinerator"
      ~extra_keywords:[ Trample ]
      ~statics:[ Cost_reduction_opp_noncombat_damage ]
      ~triggers:
        [ trig
            ~label:"Chandra's Incinerator burn"
            ~target:Target_opponent_creature
            On_noncombat_damage_to_opp
            (Deal_damage_to_target (-1))
        ]
  ; base_def
      ~coverage:Full
      "Children of Korlis"
      ~activated:
        [ act
            ~label:"Sacrifice: Gain life lost this turn"
            ~cost:{ Activation_cost.empty with sacrifice_self = true }
            Children_of_korlis_gain
        ]
  ; base_def
      ~coverage:(Partial "optional 'may draw two' trigger is auto-accepted")
      "Consecrated Sphinx"
      ~extra_keywords:[ Flying ]
      ~triggers:[ trig ~label:"Consecrated Sphinx draw 2" On_opp_draws (Draw 2) ]
  ; base_def
      ~coverage:(Partial "Offspring {2} mechanic not implemented")
      "Coruscation Mage"
      ~triggers:
        [ trig ~label:"Coruscation Mage ping" On_you_cast_noncreature (Deal_damage_each_opponent 1) ]
  ; base_def
      ~coverage:(Partial "Disguise {1}{U} and face-up mass-donation trigger not implemented")
      "Coveted Falcon"
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Coveted Falcon reclaim"
            ~target:Target_permanent_owned_not_controlled
            On_self_attacks
            Reclaim_owned_permanent
        ]
  ; base_def ~coverage:Full "Death's Shadow" ~statics:[ Deaths_shadow_pt ]
  ; base_def
      ~coverage:Full
      "Electrostatic Field"
      ~extra_keywords:[ Defender ]
      ~triggers:
        [ trig ~label:"Electrostatic Field ping" On_you_cast_instant_or_sorcery (Deal_damage_each_opponent 1) ]
  ; base_def
      ~coverage:Full
      "Elenda, Saint of Dusk"
      ~extra_keywords:[ Lifelink; Hexproof_from_instants ]
      ~statics:[ Elenda_life_pt ]
  ; base_def
      ~coverage:(Partial "activated ability auto-picks first artifact in graveyard instead of player-chosen target")
      "Emry, Lurker of the Loch"
      ~extra_keywords:[ Affinity_for_artifacts ]
      ~triggers:[ trig ~label:"Emry mill 4" On_etb_self (Mill_self 4) ]
      ~activated:
        [ act
            ~label:"Enable casting GY artifact"
            ~cost:{ Activation_cost.empty with tap_self = true }
            ~target:Target_own_gy_artifact
            Emry_allow_cast_gy_artifact
        ]
  ; base_def
      ~coverage:Full
      "Erebor Flamesmith"
      ~triggers:
        [ trig ~label:"Erebor Flamesmith ping" On_you_cast_instant_or_sorcery (Deal_damage_each_opponent 1) ]
  ; base_def
      ~coverage:Full
      "Exemplar of Light"
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig ~label:"Exemplar +1/+1 counter" On_you_gain_life (Add_counters_self (Plus_one, 1))
        ; trig ~label:"Exemplar draw" ~once_per_turn:true On_counter_put_on_self (Draw 1)
        ]
  ; base_def
      ~coverage:Full
      "Faerie Mastermind"
      ~extra_keywords:[ Flash; Flying ]
      ~triggers:[ trig ~label:"Faerie Mastermind draw" On_opp_draws_second_card (Draw 1) ]
      ~activated:
        [ act
            ~label:"Each player draws"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:3 [ U ] }
            (Each_player_draws 1)
        ]
  ; base_def
      ~coverage:Full
      "Firebrand Archer"
      ~triggers:
        [ trig ~label:"Firebrand Archer ping" On_you_cast_noncreature (Deal_damage_each_opponent 1) ]
  ; base_def
      ~coverage:Full
      "Ghyrson Starn, Kelermorph"
      ~extra_keywords:[ Ward 2 ]
      ~triggers:
        [ trig ~label:"Three Autostubs (+2 dmg)" On_source_deals_exact_1_damage (Deal_damage_to_target 2) ]
  ; base_def ~coverage:Full "Goblin Electromancer" ~statics:[ Cost_reduction_instants_sorceries 1 ]
  ; base_def
      ~coverage:Full
      "Goblin Sharpshooter"
      ~statics:[ Doesnt_untap_in_untap_step ]
      ~triggers:[ trig ~label:"Goblin Sharpshooter untap" On_dies_any_creature Untap_self ]
      ~activated:
        [ act
            ~label:"Deal 1 damage"
            ~cost:{ Activation_cost.empty with tap_self = true }
            ~target:Any_target
            (Deal_damage_to_target 1)
        ]
  ; base_def
      ~coverage:(Partial "surveil 1 is heuristic and end-step return auto-picks first creature in graveyard")
      "Golbez, Crystal Collector"
      ~triggers:
        [ trig ~label:"Golbez surveil 1" On_etb_own_artifact (Surveil 1)
        ; trig ~label:"Golbez end step" On_your_end_step Golbez_end_step
        ]
  ; base_def
      ~coverage:Full
      "Gray Merchant of Asphodel"
      ~triggers:[ trig ~label:"Gray Merchant devotion drain" On_etb_self Gray_merchant_drain ]
  ; base_def
      ~coverage:(Partial "Warp {W} alternative casting/exile mechanic not implemented")
      "Haliya, Guided by Light"
      ~triggers:
        [ trig ~label:"Haliya gain 1 life" On_etb_own_creature_or_artifact (Gain_life 1)
        ; trig ~label:"Haliya end step draw" On_your_end_step Haliya_end_step
        ]
  ; base_def
      ~coverage:(Partial "Transform ability and back face not implemented; ETB auto-picks graveyard enchantment")
      "Heliod, the Radiant Dawn"
      ~triggers:
        [ trig
            ~label:"Heliod return enchantment"
            ~target:Target_own_gy_enchantment
            On_etb_self
            (Return_gy_card_to_hand Target_own_gy_enchantment)
        ]
  ; base_def
      ~coverage:(Partial "donation recipient chosen on resolution instead of as activation target")
      "Humble Defector"
      ~activated:
        [ act
            ~label:"Draw 2 and donate"
            ~cost:{ Activation_cost.empty with tap_self = true }
            ~timing:Your_turn_only
            (Sequence [ Draw 2; Donate_self_to_opponent ])
        ]
  ; base_def
      ~coverage:(Partial "Grand Strategist omits granting menace and targets any own creature instead of another artifact creature")
      "Imotekh the Stormlord"
      ~triggers:
        [ trig
            ~label:"Imotekh create two 2/2 Necrons"
            On_artifact_leaves_your_gy
            (Create_tokens { token = Token_spec.necron_2_2; count = 2; for_opponent = false })
        ; trig
            ~label:"Imotekh Grand Strategist"
            ~target:Target_own_creature
            On_your_begin_combat
            (Pump_target_eot (2, 2))
        ]
  ; base_def
      ~coverage:Full
      "K'rrik, Son of Yawgmoth"
      ~mana_cost_override:(mc ~generic:4 ~phyrexian:[ B; B; B ] [])
      ~extra_keywords:[ Lifelink ]
      ~statics:[ Krrik_phyrexian_black ]
      ~triggers:[ trig ~label:"K'rrik +1/+1" On_you_cast_black_spell (Add_counters_self (Plus_one, 1)) ]
  ; base_def
      ~coverage:Full
      "Kambal, Consul of Allocation"
      ~triggers:[ trig ~label:"Kambal drain 2" On_opp_casts_noncreature (Drain_affected_player 2) ]
  ; base_def
      ~coverage:Full
      "Kami of the Crescent Moon"
      ~triggers:[ trig ~label:"Kami draw" On_each_draw_step (Target_player_draws 1) ]
  ; base_def
      ~coverage:(Partial "exile ability target restricted to opponent creatures")
      "Karlov of the Ghost Council"
      ~triggers:[ trig ~label:"Karlov +2/+2 counters" On_you_gain_life (Add_counters_self (Plus_one, 2)) ]
      ~activated:
        [ act
            ~label:"Exile target creature"
            ~cost:
              { Activation_cost.empty with
                mana = mc [ W; B ]
              ; remove_counters = Some (Plus_one, 6)
              }
            ~target:Target_opponent_creature
            Exile_target
        ]
  ; base_def
      ~coverage:Full
      "Kessig Flamebreather"
      ~triggers:
        [ trig ~label:"Kessig Flamebreather ping" On_you_cast_noncreature (Deal_damage_each_opponent 1) ]
  ; base_def
      ~coverage:(Partial "Berzerker forced combat omitted and damage-prevention transfer picks first opponent")
      "Khârn the Betrayer"
      ~triggers:[ trig ~label:"Khârn Sigil of Corruption" On_lose_control_of_self (Draw 2) ]
  ; base_def
      ~coverage:(Partial "optional 'may draw' for each player is auto-accepted")
      "Kwain, Itinerant Meddler"
      ~activated:
        [ act
            ~label:"Each player draws and gains 1"
            ~cost:{ Activation_cost.empty with tap_self = true }
            Kwain_activate
        ]
  ; base_def
      ~coverage:(Partial "grow trigger omits mana-spent > power condition")
      "Liberator, Urza's Battlethopter"
      ~extra_keywords:[ Flash; Flying ]
      ~statics:[ Grant_flash_to_artifacts_colorless ]
      ~triggers:[ trig ~label:"Liberator grow" On_you_cast_any_spell (Add_counters_self (Plus_one, 1)) ]
  ; base_def
      ~coverage:Full
      "Liesa, Shroud of Dusk"
      ~extra_keywords:[ Flying; Lifelink ]
      ~statics:[ Liesa_commander_life_tax ]
      ~triggers:[ trig ~label:"Liesa spell tax" On_any_player_casts_spell (Lose_life 2) ]
  ; base_def
      ~coverage:(Partial "ETB destroy restricted to opponent artifacts/enchantments")
      "Loran of the Third Path"
      ~extra_keywords:[ Vigilance ]
      ~triggers:
        [ trig
            ~label:"Loran destroy artifact/enchantment"
            ~target:Target_opponent_artifact_or_enchantment
            On_etb_self
            (Destroy_target { cant_regenerate = false })
        ]
      ~activated:
        [ act
            ~label:"You and opponent draw"
            ~cost:{ Activation_cost.empty with tap_self = true }
            ~target:Opponent_player
            Loran_activate
        ]
  ; base_def
      ~coverage:Full
      "Lotho, Corrupt Shirriff"
      ~triggers:
        [ trig
            ~label:"Lotho Treasure"
            On_any_player_casts_second_spell
            (Sequence
               [ Lose_life 1
               ; Create_tokens { token = Token_spec.treasure; count = 1; for_opponent = false }
               ])
        ]
  ; base_def ~coverage:Full "Master of Etherium" ~statics:[ Master_of_etherium_cda_and_lord ]
  ; base_def
      ~coverage:(Partial "sacrifice-2-artifacts cost auto-picks artifacts instead of player choice")
      "Metalwork Colossus"
      ~statics:[ Cost_reduction_noncreature_artifacts_mv ]
      ~activated:
        [ act
            ~label:"Return from GY"
            ~cost:{ Activation_cost.empty with sacrifice_artifacts = 2 }
            ~from_zone:Graveyard
            Return_self_from_gy_to_hand
        ]
  ; base_def
      ~coverage:(Partial "mill 3 always targets controller instead of target player")
      "Necron Deathmark"
      ~extra_keywords:[ Flash ]
      ~triggers:
        [ trig
            ~label:"Necron Deathmark destroy + mill 3"
            ~target:Target_opponent_creature
            On_etb_self
            (Sequence [ Destroy_target { cant_regenerate = false }; Mill_self 3 ])
        ]
  ; base_def
      ~coverage:(Partial "goads only target instead of all suspected creatures and omits opponent-combat-damage draw trigger")
      "Nelly Borca, Impulsive Accuser"
      ~extra_keywords:[ Vigilance ]
      ~triggers:
        [ trig ~label:"Nelly Borca suspect & goad" ~target:Target_opponent_creature On_self_attacks Nelly_borca_attack ]
  ; base_def
      ~coverage:(Partial "life-gain trigger auto-pays capped at 3 life instead of optional full payment")
      "Niv-Mizzet, Ghost Counsel"
      ~extra_keywords:[ Flying ]
      ~triggers:[ trig ~label:"Niv-Mizzet life-to-cards" On_you_gain_life Niv_mizzet_pay_life_draw ]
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
      ~coverage:(Partial "MDFC 3-life bolt payment auto-decided and ETB auto-picks graveyard instant/sorcery")
      "Pinnacle Monk"
      ~extra_keywords:[ Prowess ]
      ~mdfc_land:{ name = "Mystic Peak"; colors = [ R ]; etb = Bolt_pay_3_life }
      ~triggers:
        [ trig
            ~label:"Pinnacle Monk return spell"
            ~target:Target_own_gy_instant_or_sorcery
            On_etb_self
            (Return_gy_card_to_hand Target_own_gy_instant_or_sorcery)
        ]
  ; base_def
      ~coverage:(Partial "discard and graveyard-exile costs are engine-chosen instead of player-chosen")
      "Psychic Frog"
      ~triggers:[ trig ~label:"Psychic Frog draw" On_self_combat_damage_to_player (Draw 1) ]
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
      ~statics:[ Psychosis_crawler_cda ]
      ~triggers:[ trig ~label:"Psychosis Crawler drain" On_you_draw (Each_opp_loses_life 1) ]
  ; base_def
      ~coverage:Full
      "Razorkin Needlehead"
      ~statics:[ Razorkin_first_strike_your_turn ]
      ~triggers:[ trig ~label:"Razorkin Needlehead ping" On_opp_draws (Deal_damage_to_target 1) ]
  ; base_def
      ~coverage:(Partial "sacrifice-2-artifacts cost auto-picks artifacts instead of player choice")
      "Sai, Master Thopterist"
      ~triggers:
        [ trig
            ~label:"Sai Thopter token"
            On_you_cast_artifact
            (Create_tokens { token = Token_spec.thopter_1_1; count = 1; for_opponent = false })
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
      ~triggers:
        [ trig ~label:"Scrawling Crawler upkeep draw" On_your_upkeep (Each_player_draws 1)
        ; trig ~label:"Scrawling Crawler draw ping" On_opp_draws (Target_opp_loses_life 1)
        ]
  ; base_def
      ~coverage:(Partial "Sokratic Dialogue target restricted to opponent creatures")
      "Sokrates, Athenian Teacher"
      ~extra_keywords:[ Defender ]
      ~statics:[ Sokrates_hexproof_untapped ]
      ~activated:
        [ act
            ~label:"Sokratic Dialogue"
            ~cost:{ Activation_cost.empty with tap_self = true }
            ~target:Target_opponent_creature
            Sokrates_activate
        ]
  ; base_def
      ~coverage:(Partial "Transform into Sorin, Ravenous Neonate planeswalker back face not implemented")
      "Sorin of House Markov"
      ~extra_keywords:[ Lifelink; Extort ]
  ; base_def
      ~coverage:Full
      "Soul Warden"
      ~triggers:[ trig ~label:"Soul Warden gain 1" On_etb_other_creature (Gain_life 1) ]
  ; base_def
      ~coverage:(Partial "donation recipient chosen on resolution instead of on activation")
      "Stiltzkin, Moogle Merchant"
      ~extra_keywords:[ Lifelink ]
      ~activated:
        [ act
            ~label:"Donate permanent and draw"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            ~target:Target_other_own_permanent
            (Sequence [ Donate_target_to_opponent; Draw 1 ])
        ]
  ; base_def
      ~coverage:(Partial "Magecraft triggers on casting instant/sorcery only; does not trigger on copies")
      "Storm-Kiln Artist"
      ~statics:[ Storm_kiln_artist_power ]
      ~triggers:
        [ trig
            ~label:"Storm-Kiln Artist Treasure"
            On_you_cast_instant_or_sorcery
            (Create_tokens { token = Token_spec.treasure; count = 1; for_opponent = false })
        ]
  ; base_def
      ~coverage:(Partial "gain-1 trigger also fires on own artifacts and omits optional 'may' choice")
      "Suture Priest"
      ~triggers:
        [ trig ~label:"Suture Priest gain 1" On_etb_own_creature_or_artifact (Gain_life 1)
        ; trig ~label:"Suture Priest opp loses 1" On_etb_opp_creature (Target_opp_loses_life 1)
        ]
  ; base_def
      ~coverage:(Partial "Soulbond pairing mechanic not implemented")
      "Tandem Lookout"
      ~extra_keywords:[ Soulbond ]
      ~triggers:[ trig ~label:"Tandem Lookout draw" On_enchanted_deals_damage_to_opp (Draw 1) ]
  ; base_def
      ~coverage:Full
      "The Council of Four"
      ~triggers:
        [ trig ~label:"Council of Four draw" On_any_player_draws_second_card (Draw 1)
        ; trig
            ~label:"Council of Four Knight"
            On_any_player_casts_second_spell
            (Create_tokens { token = Token_spec.knight_2_2; count = 1; for_opponent = false })
        ]
  ; base_def
      ~coverage:(Partial "loot discard is engine-chosen and dies trigger returns immediately instead of next end step")
      "The Locust God"
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Locust God Insect token"
            On_you_draw
            (Create_tokens { token = Token_spec.insect_1_1_haste; count = 1; for_opponent = false })
        ; trig ~label:"Locust God return to hand" On_dies_self Return_self_from_gy_to_hand
        ]
      ~activated:
        [ act
            ~label:"Loot"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [ U; R ] }
            (Loot { draw = 1; discard = 1 })
        ]
  ; base_def
      ~coverage:(Partial "top-of-library peek not exposed in Seat_view and standalone unattach not offered")
      "The Reality Chip"
      ~subtypes:[ Equipment ]
      ~statics:[ Play_from_top_when_attached ]
      ~activated:
        [ act
            ~label:"Reconfigure {2}{U}"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [ U ] }
            ~timing:Sorcery_speed
            ~target:Target_own_creature
            Reconfigure_toggle
        ]
  ; base_def
      ~coverage:Full
      "Thermo-Alchemist"
      ~extra_keywords:[ Defender ]
      ~triggers:[ trig ~label:"Thermo-Alchemist untap" On_you_cast_instant_or_sorcery Untap_self ]
      ~activated:
        [ act
            ~label:"Deal 1 damage to each opponent"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Deal_damage_each_opponent 1)
        ]
  ; base_def
      ~coverage:(Partial "ETB auto-picks first graveyard instant and resolves directly instead of casting on stack")
      "Torrential Gearhulk"
      ~extra_keywords:[ Flash ]
      ~triggers:[ trig ~label:"Torrential Gearhulk cast instant" On_etb_self Torrential_gearhulk_etb ]
  ; base_def
      ~coverage:(Partial "auto-picks first matching artifact in library instead of player-chosen search")
      "Tribute Mage"
      ~triggers:
        [ trig ~label:"Tribute Mage tutor MV 2 artifact" On_etb_self (Search_artifact_to_hand { max_mv = 2; exact_mv = true }) ]
  ; base_def
      ~coverage:(Partial "auto-picks first matching artifact in library instead of player-chosen search")
      "Trinket Mage"
      ~triggers:
        [ trig ~label:"Trinket Mage tutor MV <= 1 artifact" On_etb_self (Search_artifact_to_hand { max_mv = 1; exact_mv = false }) ]
  ; base_def
      ~coverage:(Partial "attack win condition executes inline during Declare_attackers instead of via stack trigger")
      "Twenty-Toed Toad"
      ~statics:[ Max_hand_size_twenty ]
      ~triggers:
        [ trig
            ~label:"Twenty-Toed Toad grow & draw"
            On_you_attack_with_two_or_more
            (Sequence [ Add_counters_self (Plus_one, 1); Draw 1 ])
        ; trig ~label:"Twenty-Toed Toad win check" On_self_attacks Nop
        ]
  ; base_def
      ~coverage:Full
      "Unruly Catapult"
      ~extra_keywords:[ Defender ]
      ~triggers:[ trig ~label:"Unruly Catapult untap" On_you_cast_instant_or_sorcery Untap_self ]
      ~activated:
        [ act
            ~label:"Deal 1 damage to each opponent"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Deal_damage_each_opponent 1)
        ]
  ; base_def
      ~coverage:(Partial "Transform into The Great Work Saga back face not implemented")
      "Urabrask"
      ~extra_keywords:[ First_strike ]
      ~triggers:
        [ trig
            ~label:"Urabrask ping + R"
            ~target:Opponent_player
            On_you_cast_instant_or_sorcery
            (Sequence [ Deal_damage_to_target 1; Add_mana (Color R, 1) ])
        ]
  ; base_def
      ~coverage:(Partial "activated {5} spin requires paying exiled card's mana cost instead of casting for free")
      "Urza, Lord High Artificer"
      ~statics:[ Urza_artifacts_tap_for_blue ]
      ~triggers:
        [ trig
            ~label:"Urza Construct token"
            On_etb_self
            (Create_tokens { token = Token_spec.urza_construct; count = 1; for_opponent = false })
        ]
      ~activated:
        [ act
            ~label:"Exile and play top card"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:5 [] }
            Urza_spin
        ]
  ; base_def
      ~coverage:Full
      "Vilis, Broker of Blood"
      ~extra_keywords:[ Flying ]
      ~triggers:[ trig ~label:"Vilis draw on life loss" On_you_lose_life (Draw (-1)) ]
      ~activated:
        [ act
            ~label:"Give creature -1/-1"
            ~cost:{ Activation_cost.empty with mana = mc [ B ]; pay_life = 2 }
            ~target:Target_creature
            (Pump_target_eot (-1, -1))
        ]
  ; base_def
      ~coverage:Full
      "Vivi Ornitier"
      ~mana_abilities:[ Vivi_power_mana ]
      ~triggers:
        [ trig
            ~label:"Vivi grow + ping"
            On_you_cast_noncreature
            (Sequence [ Add_counters_self (Plus_one, 1); Deal_damage_each_opponent 1 ])
        ]
  ; base_def
      ~coverage:(Partial "channel approximates look-2-pick-1 as heuristic surveil 1 + draw 1")
      "Waker of Waves"
      ~statics:[ Waker_of_waves_debuff ]
      ~channel:(mc ~generic:1 [ U ], No_target, Sequence [ Surveil 1; Draw 1 ])
  (* Back face verified via Scryfall MH3 #239:
     https://scryfall.com/card/mh3/239/witch-enchanter-witch-blessed-meadow
     "As this land enters, you may pay 3 life. If you don't, it enters tapped. {T}: Add {W}." *)
  ; base_def
      ~coverage:(Partial "MDFC 3-life bolt payment auto-decided instead of player-chosen")
      "Witch Enchanter"
      ~mdfc_land:{ name = "Witch-Blessed Meadow"; colors = [ W ]; etb = Bolt_pay_3_life }
      ~triggers:
        [ trig
            ~label:"Witch Enchanter destroy artifact/enchantment"
            ~target:Target_opponent_artifact_or_enchantment
            On_etb_self
            (Destroy_target { cant_regenerate = false })
        ]
  ; base_def
      ~coverage:(Partial "opponent sacrifices and controller graveyard return are engine-chosen")
      "Witch of the Moors"
      ~extra_keywords:[ Deathtouch ]
      ~triggers:[ trig ~label:"Witch of the Moors end step" On_your_end_step Witch_of_the_moors_end_step ]
  ; base_def
      ~coverage:(Partial "LTB creates fixed 2 Soldiers instead of scaling with quest counters")
      "Yes Man, Personal Securitron"
      ~triggers:
        [ trig
            ~label:"Yes Man Soldiers"
            On_ltb_self
            (Create_tokens { token = Token_spec.soldier_1_1_tapped; count = 2; for_opponent = false })
        ]
      ~activated:
        [ act
            ~label:"Donate Yes Man and draw 2"
            ~cost:{ Activation_cost.empty with tap_self = true }
            ~timing:Your_turn_only
            (Sequence [ Add_counters_self (Quest, 1); Draw 2; Donate_self_to_opponent ])
        ]
  ; base_def
      ~coverage:(Partial "donation recipient chosen on resolution instead of as activation target")
      "Zedruu the Greathearted"
      ~triggers:[ trig ~label:"Zedruu upkeep" On_your_upkeep Zedruu_upkeep ]
      ~activated:
        [ act
            ~label:"Donate target permanent to opponent"
            ~cost:{ Activation_cost.empty with mana = mc [ U; R; W ] }
            ~target:Target_own_permanent
            Donate_target_to_opponent
        ]

  (* ==================== 42 INSTANTS ==================== *)
  ; base_def
      ~coverage:Full
      "An Offer You Can't Refuse"
      ~spell_target:Target_noncreature_spell
      ~spell_effect:
        (Counter_target_spell
           { unless_pay = None
           ; give_tokens = Some (Token_spec.treasure, 2)
           ; arcane_denial = false
           })
  ; base_def
      ~coverage:(Partial "target restricted to opponent nonland permanents")
      "Anguished Unmaking"
      ~spell_target:Target_opponent_nonland_permanent
      ~spell_effect:(Sequence [ Exile_target; Lose_life 3 ])
  ; base_def
      ~coverage:(Partial "countered spell's controller automatically draws 2 at next upkeep instead of 'may draw up to two'")
      "Arcane Denial"
      ~spell_target:Target_spell
      ~spell_effect:
        (Counter_target_spell { unless_pay = None; give_tokens = None; arcane_denial = true })
  ; base_def
      ~coverage:Full
      "Batwing Brume"
      ~mana_cost_override:(mc ~generic:1 ~hybrid:[ W, B ] [])
      ~spell_effect:Batwing_brume
  ; base_def
      ~coverage:(Partial "always pays 3 life (omits discard option) and targets only opponent creatures")
      "Bitter Triumph"
      ~additional_life_or_discard:3
      ~spell_target:Target_opponent_creature
      ~spell_effect:(Destroy_target { cant_regenerate = false })
  ; base_def
      ~coverage:(Partial "put-back cards and order are engine-chosen instead of player-chosen")
      "Brainstorm"
      ~spell_effect:Brainstorm
  ; base_def
      ~coverage:(Partial "target restricted to opponent nonland permanents instead of any permanent")
      "Chaos Warp"
      ~spell_target:Target_opponent_nonland_permanent
      ~spell_effect:Chaos_warp
  ; base_def
      ~coverage:(Partial "phases out all own nonlands instead of player-chosen subset")
      "Clever Concealment"
      ~extra_keywords:[ Convoke ]
      ~spell_effect:Clever_concealment
  ; base_def
      ~coverage:(Partial "surveil 1 uses heuristic instead of player choice")
      "Consider"
      ~spell_effect:(Sequence [ Surveil 1; Draw 1 ])
  ; base_def
      ~coverage:Full
      "Counterspell"
      ~spell_target:Target_spell
      ~spell_effect:
        (Counter_target_spell { unless_pay = None; give_tokens = None; arcane_denial = false })
  ; base_def
      ~coverage:Full
      "Cyclonic Rift"
      ~spell_target:Target_opponent_nonland_permanent
      ~spell_effect:Bounce_target
      ~overload:(mc ~generic:6 [ U ], Board_bounce_nonland { opp_only = true; nonhistoric_only = false })
  ; base_def
      ~coverage:(Partial "always gifts first opponent (no gift choice) and omits player hexproof")
      "Dawn's Truce"
      ~spell_effect:Dawns_truce
  ; base_def ~coverage:Full "Despark" ~spell_target:Target_permanent_mv_ge_4 ~spell_effect:Exile_target
  ; base_def
      ~coverage:Full
      "Desynchronization"
      ~spell_effect:(Board_bounce_nonland { opp_only = false; nonhistoric_only = true })
  ; base_def
      ~coverage:(Partial "takes top 2 of 7 instead of player-chosen 2 cards and bottom order")
      "Dig Through Time"
      ~extra_keywords:[ Delve ]
      ~spell_effect:Dig_through_time
  ; base_def
      ~coverage:(Partial "target for chosen mode is auto-selected instead of player-chosen")
      "Drown in the Loch"
      ~spell_effect:
        (Modal
           { header = "Drown in the Loch — choose one"
           ; min_choices = 1
           ; max_choices = 1
           ; modes =
               [ ( "Counter target spell (MV <= controller GY)"
                 , Target_spell_mv_le_gy
                 , Counter_target_spell { unless_pay = None; give_tokens = None; arcane_denial = false } )
               ; ( "Destroy target creature (MV <= controller GY)"
                 , Target_creature_mv_le_gy
                 , Destroy_target { cant_regenerate = false } )
               ]
           })
  ; base_def
      ~coverage:Full
      "Electrickery"
      ~spell_target:Target_opponent_creature
      ~spell_effect:(Deal_damage_to_target 1)
      ~overload:(mc ~generic:1 [ R ], Deal_damage_each_opp_creature 1)
  (* Back face verified via Scryfall MH3 #244:
     https://scryfall.com/card/mh3/244/fell-the-profane-fell-mire
     "As this land enters, you may pay 3 life. If you don't, it enters tapped. {T}: Add {B}." *)
  ; base_def
      ~coverage:(Partial "MDFC 3-life bolt payment auto-decided and targets only opponent creatures (omits planeswalkers)")
      "Fell the Profane"
      ~mdfc_land:{ name = "Fell Mire"; colors = [ B ]; etb = Bolt_pay_3_life }
      ~spell_target:Target_opponent_creature
      ~spell_effect:(Destroy_target { cant_regenerate = false })
  ; base_def
      ~coverage:Full
      "Fierce Guardianship"
      ~free_if_commander:true
      ~spell_target:Target_noncreature_spell
      ~spell_effect:
        (Counter_target_spell { unless_pay = None; give_tokens = None; arcane_denial = false })
  ; base_def
      ~coverage:(Partial "discard 2 and untap 3 lands are engine-chosen instead of player-chosen")
      "Frantic Search"
      ~spell_effect:(Sequence [ Loot { draw = 2; discard = 2 }; Untap_lands 3 ])
  ; base_def
      ~coverage:(Partial "target restricted to opponent nonland permanents instead of any permanent")
      "Generous Gift"
      ~spell_target:Target_opponent_nonland_permanent
      ~spell_effect:(Destroy_target_and_give_token Token_spec.elephant_3_3)
  ; base_def
      ~coverage:(Partial "takes top 4 cards and splits 2/2 automatically without search or opponent choice")
      "Gifts Ungiven"
      ~spell_effect:Gifts_ungiven
  ; base_def
      ~coverage:Full
      "Go for the Throat"
      ~spell_target:Target_nonartifact_creature
      ~spell_effect:(Destroy_target { cant_regenerate = false })
  ; base_def
      ~coverage:(Partial "target restricted to opponent creatures")
      "Infernal Grasp"
      ~spell_target:Target_opponent_creature
      ~spell_effect:(Sequence [ Destroy_target { cant_regenerate = false }; Lose_life 2 ])
  ; base_def
      ~coverage:(Partial "opponent's optional {3} payment is auto-paid if affordable")
      "Metallic Rebuke"
      ~extra_keywords:[ Improvise ]
      ~spell_target:Target_spell
      ~spell_effect:
        (Counter_target_spell { unless_pay = Some 3; give_tokens = None; arcane_denial = false })
  ; base_def
      ~coverage:Full
      "Needle Drop"
      ~spell_target:Any_target_dealt_damage_this_turn
      ~spell_effect:(Sequence [ Deal_damage_to_target 1; Draw 1 ])
  ; base_def
      ~coverage:Full
      "Negate"
      ~spell_target:Target_noncreature_spell
      ~spell_effect:
        (Counter_target_spell { unless_pay = None; give_tokens = None; arcane_denial = false })
  ; base_def
      ~coverage:(Partial "scry 1 uses heuristic instead of player choice")
      "Opt"
      ~spell_effect:(Sequence [ Scry 1; Draw 1 ])
  ; base_def
      ~coverage:(Partial "auto-picks first basic land without optional 'may' choice; target restricted to opponent creatures")
      "Path to Exile"
      ~spell_target:Target_opponent_creature
      ~spell_effect:Exile_target_and_fetch_basic
  ; base_def
      ~coverage:(Partial "target restricted to opponent creatures")
      "Pongify"
      ~spell_target:Target_opponent_creature
      ~spell_effect:(Destroy_target_and_give_token Token_spec.ape_3_3)
  ; base_def ~coverage:Full "Reins of Power" ~spell_target:Opponent_player ~spell_effect:Reins_of_power
  ; base_def
      ~coverage:Full
      "Resculpt"
      ~spell_target:Target_artifact_or_creature
      ~spell_effect:(Exile_target_and_give_token Token_spec.elemental_4_4)
  ; base_def
      ~coverage:(Partial "planeswalker sacrifice mode is Nop and creature sacrifices are engine-chosen")
      "Sheoldred's Edict"
      ~spell_effect:
        (Modal
           { header = "Sheoldred's Edict — choose one"
           ; min_choices = 1
           ; max_choices = 1
           ; modes =
               [ ( "Each opponent sacrifices a nontoken creature"
                 , No_target
                 , Each_opp_sacrifices_creature { nontoken_only = true; token_only = false } )
               ; ( "Each opponent sacrifices a creature token"
                 , No_target
                 , Each_opp_sacrifices_creature { nontoken_only = false; token_only = true } )
               ; ( "Each opponent sacrifices a planeswalker"
                 , No_target
                 , Nop )
               ]
           })
  (* Back face verified via Scryfall MH3 #241:
     https://scryfall.com/card/mh3/241/sink-into-stupor-soporific-springs
     "As this land enters, you may pay 3 life. If you don't, it enters tapped. {T}: Add {U}." *)
  ; base_def
      ~coverage:(Partial "MDFC 3-life bolt payment auto-decided instead of player-chosen")
      "Sink into Stupor"
      ~mdfc_land:{ name = "Soporific Springs"; colors = [ U ]; etb = Bolt_pay_3_life }
      ~spell_target:Target_spell_or_opponent_nonland
      ~spell_effect:Bounce_target
  ; base_def
      ~coverage:Full
      "Swan Song"
      ~spell_target:Target_enchantment_instant_or_sorcery_spell
      ~spell_effect:
        (Counter_target_spell
           { unless_pay = None
           ; give_tokens = Some (Token_spec.bird_2_2, 1)
           ; arcane_denial = false
           })
  ; base_def
      ~coverage:(Partial "target restricted to opponent creatures")
      "Swords to Plowshares"
      ~spell_target:Target_opponent_creature
      ~spell_effect:Exile_target_and_gain_power_life
  ; base_def
      ~coverage:(Partial "omits protection-from-everything targeting immunity and attached-aura phasing details")
      "Teferi's Protection"
      ~spell_effect:Teferis_protection
  ; base_def
      ~coverage:(Partial "artifact-vs-two-card discard choice is engine-chosen")
      "Thirst for Knowledge"
      ~spell_effect:Thirst_for_knowledge
  ; base_def
      ~coverage:(Partial "redirect mode is Nop, can't-block targets 1 creature instead of 1-2, and modal targets are auto-selected")
      "Untimely Malfunction"
      ~spell_effect:
        (Modal
           { header = "Untimely Malfunction — choose one"
           ; min_choices = 1
           ; max_choices = 1
           ; modes =
               [ "Destroy target artifact", Target_artifact, Destroy_target { cant_regenerate = false }
               ; "Target creature can't block this turn", Target_opponent_creature, Target_cant_block_eot
               ; "Redirect target spell/ability", No_target, Nop
               ]
           })
  (* Back face verified via Scryfall ZNR #174:
     https://scryfall.com/card/znr/174/valakut-awakening-valakut-stoneforge
     "This land enters tapped. {T}: Add {R}." *)
  ; base_def
      ~coverage:(Partial "bottoms fixed half of hand instead of player-chosen cards")
      "Valakut Awakening"
      ~mdfc_land:{ name = "Valakut Stoneforge"; colors = [ R ]; etb = Always_tapped }
      ~spell_effect:Valakut_awakening
  ; base_def ~coverage:Full "Vanishing Verse" ~spell_target:Target_monocolored_permanent ~spell_effect:Exile_target
  ; base_def
      ~coverage:Full
      "Withering Torment"
      ~spell_target:Target_creature_or_enchantment
      ~spell_effect:(Sequence [ Destroy_target { cant_regenerate = false }; Lose_life 2 ])

  (* ==================== 34 SORCERIES ==================== *)
  ; base_def ~coverage:Full "Approach of the Second Sun" ~spell_effect:Approach_of_the_second_sun
  ; base_def
      ~coverage:(Partial "non-overload target restricted to opponent creatures")
      "Damn"
      ~spell_target:Target_opponent_creature
      ~spell_effect:(Destroy_target { cant_regenerate = true })
      ~overload:
        ( mc ~generic:2 [ W; W ]
        , Board_wipe_creatures { gain_life_per_destroyed = false; nonartifact_only = false; exile = false } )
  ; base_def
      ~coverage:Full
      "Debt to the Deathless"
      ~mana_cost_override:(mc ~x_count:1 [ W; W; B; B ])
      ~spell_effect:Debt_to_the_deathless
  ; base_def
      ~coverage:(Partial "omits 1 damage to opponents' planeswalkers")
      "End the Festivities"
      ~spell_effect:(Deal_damage_each_opp_and_creatures 1)
  ; base_def
      ~coverage:(Partial "top-3 assignment (hand/exile/bottom) is engine-fixed instead of player-chosen")
      "Expressive Iteration"
      ~spell_effect:Expressive_iteration
  ; base_def
      ~coverage:(Partial "discard 2 is engine-chosen instead of player-chosen")
      "Faithless Looting"
      ~flashback:(mc ~generic:2 [ R ])
      ~spell_effect:(Loot { draw = 2; discard = 2 })
  ; base_def
      ~coverage:(Partial "exile-graveyards mode exiles opponents' graveyards only instead of all graveyards")
      "Farewell"
      ~spell_effect:
        (Modal
           { header = "Farewell — choose one or more"
           ; min_choices = 1
           ; max_choices = 4
           ; modes =
               [ ( "Exile all creatures"
                 , No_target
                 , Board_wipe_creatures { gain_life_per_destroyed = false; nonartifact_only = false; exile = true } )
               ; "Exile all graveyards", No_target, Exile_each_opp_gy
               ; "Exile all artifacts", No_target, Board_exile_by_type Artifact
               ; "Exile all enchantments", No_target, Board_exile_by_type Enchantment
               ]
           })
  ; base_def
      ~coverage:(Partial "Retrace casting from graveyard not implemented")
      "Flame Jab"
      ~extra_keywords:[ Retrace ]
      ~spell_target:Any_target
      ~spell_effect:(Deal_damage_to_target 1)
  ; base_def
      ~coverage:(Partial "always deals 2 to one target; cannot divide 1+1 among two targets")
      "Forked Bolt"
      ~spell_target:Any_target
      ~spell_effect:(Deal_damage_to_target 2)
  ; base_def
      ~coverage:Full
      "Fumigate"
      ~spell_effect:
        (Board_wipe_creatures { gain_life_per_destroyed = true; nonartifact_only = false; exile = false })
  ; base_def
      ~coverage:(Partial "omits revealing target player's hand to caster")
      "Gitaxian Probe"
      ~mana_cost_override:(mc ~phyrexian:[ U ] [])
      ~spell_target:Opponent_player
      ~spell_effect:(Draw 1)
  ; base_def
      ~coverage:(Partial "Storm copies reuse original target instead of allowing new targets per copy")
      "Grapeshot"
      ~extra_keywords:[ Storm ]
      ~spell_target:Any_target
      ~spell_effect:(Deal_damage_to_target 1)
  ; base_def
      ~coverage:(Partial "donation recipient chosen on resolution instead of on cast")
      "Harmless Offering"
      ~spell_target:Target_own_permanent
      ~spell_effect:Donate_target_to_opponent
  ; base_def
      ~coverage:(Partial "mana mode hardcodes 4 {R} instead of opponent hand size and dual-mode not gated by commander")
      "Jeska's Will"
      ~spell_effect:
        (Modal
           { header = "Jeska's Will — choose one (or both with commander)"
           ; min_choices = 1
           ; max_choices = 2
           ; modes =
               [ "Exile top 3 (playable this turn)", No_target, Impulse_exile { count = 3; until_next_turn = false }
               ; "Add {R} per card in opponent's hand", Opponent_player, Add_mana (Color R, 4)
               ]
           })
  ; base_def
      ~coverage:(Partial "Join Forces opponent payments not implemented and mana cost omits X scaling")
      "Minds Aglow"
      ~spell_effect:Minds_aglow
  ; base_def ~coverage:Full "Night's Whisper" ~spell_effect:(Sequence [ Draw 2; Lose_life 2 ])
  ; base_def
      ~coverage:Full
      "Playful Shove"
      ~spell_target:Any_target
      ~spell_effect:(Sequence [ Deal_damage_to_target 1; Draw 1 ])
  ; base_def
      ~coverage:(Partial "omits top-3 reorder and optional shuffle (draws 1 directly)")
      "Ponder"
      ~spell_effect:Ponder
  ; base_def
      ~coverage:(Partial "scry 2 uses heuristic instead of player choice")
      "Preordain"
      ~spell_effect:(Sequence [ Scry 2; Draw 1 ])
  ; base_def
      ~coverage:(Partial "kept creature per player is engine-chosen instead of chosen by each player")
      "Promise of Loyalty"
      ~spell_effect:Promise_of_loyalty
  ; base_def
      ~coverage:Full
      "Prosperity"
      ~mana_cost_override:(mc ~x_count:1 [ U ])
      ~spell_effect:Each_player_draws_x
  ; base_def ~coverage:Full "Reckless Impulse" ~spell_effect:(Impulse_exile { count = 2; until_next_turn = true })
  ; base_def
      ~coverage:(Partial "omits Revenge split half and auto-picks graveyard creature for Revival")
      "Revival"
      ~spell_effect:Revival_revenge
  ; base_def
      ~coverage:(Partial "opponent permanent to exchange is auto-selected instead of player-chosen")
      "Role Reversal"
      ~spell_target:Target_own_permanent
      ~spell_effect:Exchange_control_targets
  (* Back face verified via Scryfall ZNR #76:
     https://scryfall.com/card/znr/76/sea-gate-restoration-sea-gate-reborn
     "As this land enters, you may pay 3 life. If you don't, it enters tapped. {T}: Add {U}." *)
  ; base_def
      ~coverage:(Partial "MDFC 3-life bolt payment auto-decided instead of player-chosen")
      "Sea Gate Restoration"
      ~mdfc_land:{ name = "Sea Gate, Reborn"; colors = [ U ]; etb = Bolt_pay_3_life }
      ~spell_effect:Sea_gate_restoration
  ; base_def
      ~coverage:Full
      "Sign in Blood"
      ~spell_target:Any_player
      ~spell_effect:(Sequence [ Target_player_draws 2; Target_player_loses_life 2 ])
  ; base_def
      ~coverage:(Partial "target for chosen mode is auto-selected instead of player-chosen")
      "Smash to Dust"
      ~spell_effect:
        (Modal
           { header = "Smash to Dust — choose one"
           ; min_choices = 1
           ; max_choices = 1
           ; modes =
               [ "Deal 1 damage to each opponent's creature", No_target, Deal_damage_each_opp_creature 1
               ; "Destroy target artifact", Target_artifact, Destroy_target { cant_regenerate = false }
               ; "Destroy target creature with defender", Target_creature_with_defender, Destroy_target { cant_regenerate = false }
               ]
           })
  ; base_def
      ~coverage:(Partial "Gift a card choice and creature reanimation not implemented")
      "Starfall Invocation"
      ~spell_effect:Starfall_invocation
  ; base_def ~coverage:Full "Tectonic Hazard" ~spell_effect:(Deal_damage_each_opp_and_creatures 1)
  ; base_def
      ~coverage:Full
      "Their Name Is Death"
      ~spell_effect:
        (Board_wipe_creatures { gain_life_per_destroyed = false; nonartifact_only = true; exile = false })
  ; base_def ~coverage:Full "Toxic Deluge" ~additional_pay_x_life:true ~spell_effect:Toxic_deluge
  ; base_def
      ~coverage:(Partial "Delve auto-selects graveyard cards to exile instead of player choice")
      "Treasure Cruise"
      ~extra_keywords:[ Delve ]
      ~spell_effect:(Draw 3)
  ; base_def
      ~coverage:(Partial "auto-picks first nonlegendary nonland in library instead of player-chosen search")
      "Unmarked Grave"
      ~spell_effect:Search_nonlegendary_to_gy
  ; base_def ~coverage:Full "Wrenn's Resolve" ~spell_effect:(Impulse_exile { count = 2; until_next_turn = true })
  ]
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
      ~triggers:[ trig ~label:(oracle.name ^ " ETB draw") On_etb_self (Draw n) ]
  | Etb_damage_each_opponent dmg ->
    base_def
      ~coverage:Fallback
      oracle.name
      ~triggers:[ trig ~label:(oracle.name ^ " ETB damage") On_etb_self (Deal_damage_each_opponent dmg) ]
  | Etb_destroy_target_creature ->
    base_def
      ~coverage:Fallback
      oracle.name
      ~triggers:
        [ trig
            ~label:(oracle.name ^ " ETB destroy")
            ~target:Target_opponent_creature
            On_etb_self
            (Destroy_target { cant_regenerate = false })
        ]
  | Draw_cards n -> base_def ~coverage:Fallback oracle.name ~spell_effect:(Draw n)
  | Direct_damage { amount; can_target_player } ->
    let spell_target =
      if can_target_player then Target_spec.Any_target else Target_opponent_creature
    in
    base_def
      ~coverage:Fallback
      oracle.name
      ~spell_target
      ~spell_effect:(Deal_damage_to_target amount)
  | Destroy_target_permanent { nonland_only; creatures_only } ->
    let spell_target =
      if creatures_only
      then Target_spec.Target_opponent_creature
      else if nonland_only
      then Target_opponent_nonland_permanent
      else Target_permanent
    in
    base_def
      ~coverage:Fallback
      oracle.name
      ~spell_target
      ~spell_effect:(Destroy_target { cant_regenerate = false })
  | Board_wipe_creatures ->
    base_def
      ~coverage:Fallback
      oracle.name
      ~spell_effect:
        (Board_wipe_creatures { gain_life_per_destroyed = false; nonartifact_only = false; exile = false })
  | Counter_target_spell { noncreature_only } ->
    let spell_target =
      if noncreature_only then Target_spec.Target_noncreature_spell else Target_spell
    in
    base_def
      ~coverage:Fallback
      oracle.name
      ~spell_target
      ~spell_effect:
        (Counter_target_spell { unless_pay = None; give_tokens = None; arcane_denial = false })
  | Gain_life n -> base_def ~coverage:Fallback oracle.name ~spell_effect:(Gain_life n)
  | Pump_all_own_creatures { power; toughness } ->
    base_def
      ~coverage:Fallback
      oracle.name
      ~spell_effect:(Pump_all_own_creatures { power; toughness; permanent_counters = false })
  | External -> base_def ~coverage:Fallback oracle.name
;;

let lookup ?extra_defs (oracle : Card.Oracle_card.t) =
  match lookup_by_name ?extra_defs oracle.name with
  | Some def -> def
  | None -> fallback_def oracle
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
      let def = lookup ?extra_defs oracle in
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

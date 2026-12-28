open! Core
open Quadrille_protocol
open Cr_types

(** Composable card effects and built-in registry for the playgroup pod and the four guild
    decks, plus fallback compilation for other cards. *)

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
  val clue : t
  val blood : t
  val predefined : Predefined_token.t -> t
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
    | Untapped_first_turns of int
    | Untapped_if_two_or_more_opponents
    | Untapped_if_two_or_more_other_lands
    | Untapped_if_two_or_fewer_other_lands
    | Untapped_if_controls_basic_type of Basic_land_type.t list
    | Untapped_if_reveal of Basic_land_type.t list
    | Untapped_if_two_or_more_basic_lands
    | Untapped_if_control of Object_filter.t * int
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
    | Chosen_color
    | Colors_among of Object_filter.t
    | Produce_colors of
        { colors : Card.Color.t list
        ; all : bool
        ; activation_generic : int
        }
    | Filter of Card.Color.t * Card.Color.t
    | Command_tower
    | Commander_color_scry of int
    | Counted of Mana_symbol.t * Quantity.t
    | Restricted of Mana_symbol.t * Object_filter.t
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

module Trigger_event : sig
  type step =
    | Upkeep
    | Draw
    | First_main
    | Postcombat_main
    | Begin_combat
    | End_combat
    | End_step
  [@@deriving sexp, compare, equal]

  type damage_kind =
    | Either
    | Combat
    | Noncombat
  [@@deriving sexp, compare, equal]

  (** [Affected] binds the damaged player for the body and its target filters. [Player]
      only restricts the event. [Creature] captures the damaged object and its controller,
      [Any_recipient] only the object or player. These are not chosen targets. *)
  type damage_target =
    | Any_recipient
    | Creature of Object_filter.t
    | Player of Player_rel.t
    | Affected of Player_rel.t
  [@@deriving sexp, compare, equal]

  (** CR 700.1. "A creature is dealt damage" can observe several sources at once. "A
      source deals damage" observes each one. *)
  type damage_pattern =
    | From_source of Object_filter.t * damage_target
    | To_creature of Object_filter.t
    | To_one_or_more_creatures_from of Object_filter.t
    | To_player_from_group of Object_filter.t
  [@@deriving sexp, compare, equal]

  type t =
    | Enters_battlefield of
        { controller : Player_rel.t
        ; filter : Object_filter.t
        ; cast_only : bool
        ; once_per_batch : bool
        }
    | Leaves_battlefield of Object_filter.t
    | Dies of Object_filter.t
    | Cast_spell of
        { caster : Player_rel.t
        ; filter : Object_filter.t
        ; nth_this_turn : int option
        ; origin : [ `Anywhere | `Outside_hand | `Prepared | `From of Zone.t ]
        ; expend : int option
        ; without_mana : bool
        ; include_copies : bool
        ; amount : [ `Mana_spent | `Mana_value | `Earlier_instants_sorceries ]
        }
    | Draw_card of Player_rel.t * int option
    | Life_change of Player_rel.t * [ `Gain | `First_gain | `Lose | `Pay ]
    | Counter_added of Object_filter.t * Counter_kind.t option
    | Deals_damage of
        { pattern : damage_pattern
        ; kind : damage_kind
        ; exact_amount : int option
        }
    (** [Some attacker] fires once per matching attacker. [None] fires once for the
        declaration, even when several creatures attack. *)
    | Attacks of
        { attacker : Object_filter.t option
        ; player : Player_rel.t
        ; minimum : int
        ; first_time : bool
        ; per_player : bool
        ; defending : Player_rel.t option
        }
    | Step_begins of step * Player_rel.t
    | Tap_change of [ `Untap | `For_mana ] * Object_filter.t
    | Object_action of [ `Lose_control | `Sacrificed | `Visit ] * Object_filter.t
    | Graveyard_move of [ `Entering | `Leaving ] * Player_rel.t * Object_filter.t
    | Player_action of
        [ `Scry | `Surveil | `Either | `Roll | `Roll_to_visit ] * Player_rel.t
    | Final_chapter of Player_rel.t
  [@@deriving sexp, compare, equal]

  type recipients =
    | Neither
    | Affected_player
    | Damageable
    | Creature_and_controller

  val recipients : t -> recipients

  val enters
    :  ?controller:Player_rel.t
    -> ?cast_only:bool
    -> ?once_per_batch:bool
    -> Object_filter.t
    -> t

  val cast
    :  ?caster:Player_rel.t
    -> ?nth_this_turn:int
    -> ?origin:[ `Anywhere | `Outside_hand | `Prepared | `From of Zone.t ]
    -> ?expend:int
    -> ?without_mana:bool
    -> ?include_copies:bool
    -> ?amount:[ `Mana_spent | `Mana_value | `Earlier_instants_sorceries ]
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
    -> ?per_player:bool
    -> ?defending:Player_rel.t
    -> unit
    -> t
end

module Permission_duration : sig
  type t =
    | Until_end_of_turn
    | Until_end_of_next_turn
    | While_in_zone
    | Starting_next_turn
  [@@deriving sexp, compare, equal]
end

module Static_condition = Cr_types.Static_condition
module Static_mod = Cr_types.Static_mod

module Recipient : sig
  type player =
    | Controller
    | Target of Target_spec.player
    | Each of Player_rel.t
    | You_and of [ `Affected_player | Target_spec.player ]
    | Previous_controller
    | Previous_decliners
  [@@deriving sexp, compare, equal]

  type damageable =
    | Target of Target_spec.damageable
    | Event_subject
    | Event_controller
    | Affected_player
    | Random_player of Player_rel.t
    | Divide_between_two of Target_spec.damageable
    | From_creature of Target_spec.creature * Target_spec.creature
  [@@deriving sexp, compare, equal]

  type objects =
    | Matching of Object_filter.t
    | Target of Target_spec.permanent
    | Event_permanent
    | Previous_permanents
    | One_or_two of Target_spec.creature
    | Up_to of Target_spec.creature * Quantity.t
  [@@deriving sexp, compare, equal]
end

module Movement : sig
  (* The source and the possible destinations are coupled. In particular, only a permanent
     card can be put onto the battlefield from a graveyard. *)
  type destination =
    | Destroy of { cant_regenerate : bool }
    | Exile
    | Hand
    | Sacrifice
  [@@deriving sexp, compare, equal]

  type t =
    | Permanent of Target_spec.permanent * destination
    | Bounce of Target_spec.bounce
    | Tuck of Target_spec.permanent
    | Flicker of Target_spec.permanent
    | From_graveyard_up_to of Target_spec.own_gy_card * int
    | From_graveyard of Target_spec.own_gy_card * [ `Hand | `Library_top ]
    | Reanimate of
        { target : Target_spec.gy_permanent
        ; tapped : bool
        }
    | Exile_card of Target_spec.gy_card
    | Source of
        [ `Battlefield | `Graveyard | `Stack ]
        * [ `Hand | `Library_top | `Library_bottom | `Sacrifice | `Exile ]
    | Event_permanent of destination
    | Linked of [ `Exile | `Return | `Bottom | `Sacrifice ]
    | Open_attraction
    | Exile_top of Recipient.player * [ `Count of Quantity.t | `Until of Object_filter.t ]
    | Random_card of [ `Discard | `Graveyard_to_hand ]
  [@@deriving sexp, compare, equal]
end

module Mana_output : sig
  type t =
    | Fixed of Mana_symbol.t
    | Any_color
    | Chosen_player of Mana_symbol.t
    | Split of Card.Color.t * Card.Color.t
  [@@deriving sexp, compare, equal]
end

module Core_effect : sig
  type delayed_event =
    | Step of Trigger_event.step
    | Linked_step of
        Trigger_event.step * Zone.t * [ `Previous | `Previous_if_present | `Event ]
    | Visit_chosen of Object_filter.t * Counter_kind.t
    | Attacks_until_next_turn of { include_planeswalkers : bool }
    | Next_cast_this_turn of Object_filter.t
    | Tapped_for_mana_this_turn of Object_filter.t
    | Combat_damage_this_combat of Target_spec.creature
  [@@deriving sexp, compare, equal]

  type condition =
    | Check of Static_condition.t
    | Paid_with of Card.Color.t
    | Cast_from of Zone.t
    | Cast_outside_hand
    | Kicked
    | Dealt_excess_damage
    | Graveyard_contains of Object_filter.t
    | Graveyard_target_matches of Target_spec.gy_card * Object_filter.t
    | Hand_contains of Object_filter.t
    | Active_opponent_with_cards of int
    | Resolution_number of int
  [@@deriving sexp, compare, equal]

  type control =
    | Give of [ `Self | Target_spec.permanent ] * Target_spec.player
    | Take of Target_spec.permanent
    | Exchange of Target_spec.permanent
    | Exchange_between of Target_spec.permanent * Target_spec.permanent
    | Pass_right
  [@@deriving sexp, compare, equal]

  type look =
    | Scry of int
    | Surveil of int
    | Hand of Target_spec.player
    | Top_card of Target_spec.player
    | Reveal_for_battlefield of
        { target : Target_spec.player
        ; count : Quantity.t
        ; filter : Object_filter.t
        }
    | Reorder_top of
        { count : int
        ; may_shuffle : bool
        }
    | Choose_from_top of
        { look : int
        ; take : int
        ; rest : [ `Graveyard | `Bottom ]
        }
  [@@deriving sexp, compare, equal]

  type permission =
    | From_graveyards of Object_filter.t
    | Graveyard_card of Target_spec.own_gy_card
    | Flashback_card of Target_spec.own_gy_card * Cr_mana_cost.t
    | Exiled_source
  [@@deriving sexp, compare, equal]

  type counter_subject =
    | On_permanents of Recipient.objects * Counter_kind.t
    | On_player of Recipient.player * [ `Experience | `Rad | `Ticket ]
    | On_source of Zone.t * Counter_kind.t
  [@@deriving sexp, compare, equal]

  type t =
    | Nop
    | Require_target of Target_spec.chosen
    | Sequence of t list
    | May of t
    | Up_to_one_target of
        { chosen : t
        ; declined : t
        ; labels : (string * string * string) option
        }
    | If of
        { cond : condition
        ; then_ : t
        ; else_ : t
        }
    | Choose_in_turn of
        { who : Recipient.player
        ; header : string
        ; choices : (string * t) list
        }
    | Modal of
        { header : string
        ; presentation : [ `Printed | `Reversed ]
        ; min_choices : int
        ; max_choices : int
        ; modes : (string * t) list
        }
    | Draw of Recipient.player * Quantity.t
    | Discard of
        { who : Recipient.player
        ; count : Quantity.t
        ; filter : Object_filter.t
        }
    | Mill of Recipient.player * Quantity.t
    | Gain_life of Recipient.player * Quantity.t
    | Lose_life of Recipient.player * Quantity.t
    | Deal_damage of Recipient.damageable * Quantity.t
    | Deal_damage_each of
        { players : Recipient.player option
        ; objects : Object_filter.t option
        ; amount : Quantity.t
        }
    | Move_object of Movement.t
    | Move_matching of
        { from_zone : [ `Battlefield | `Previous_cards | `Graveyards of Recipient.player ]
        ; filter : Object_filter.t
        ; destination : Movement.destination
        }
    | Choose_cards of
        { who : Recipient.player
        ; from_zone : [ `Battlefield | `Hand | `Hand_or_graveyard | `Wishboard ]
        ; filter : Object_filter.t
        ; min : int
        ; max : int option
        ; destination :
            [ `Battlefield
            | `Hand
            | `Library_top
            | `Library_bottom
            | `Discard
            | `Sacrifice
            ]
        ; prompt : string
        ; decline : string option
        (** Present a named alternative to choosing one card. Otherwise allow zero picks
            when [min = 0]. *)
        }
    | Sacrifice_choice of
        { who : Recipient.player
        ; filter : Object_filter.t
        ; count : Quantity.t
        }
    | Counter_spell of
        { target : [ `Event_stack_item | Target_spec.spell ]
        ; unless_pay : Quantity.t option
        }
    | Create_token of
        { who : Recipient.player
        ; tokens :
            [ `Batch of Token_spec.t list | `Investigate | `Legendary of Token_spec.t ]
        ; count : Quantity.t
        }
    | Create_copy of
        { who : Recipient.player
        ; copy :
            [ `Source
            | `Attacking_other_opponents
            | Target_spec.permanent
            | `Onto_others of Target_spec.permanent * Object_filter.t * Duration.t
            ]
        ; tapped : bool
        ; nonlegendary : bool
        ; base_pt : (int * int) option
        }
    | Search_library of
        { who : Recipient.player
        ; filter : Object_filter.t
        ; to_zone : Zone.t
        ; to_top : bool
        ; tapped : bool
        ; count : int
        ; reveal : bool
        ; optional : bool
        ; shuffle : bool
        ; by_controller : bool
        }
    | Exile_impulse of
        { count : Quantity.t
        ; duration : Permission_duration.t option
        ; free_cast : bool
        }
    | Grant_play_permission of
        { cards : permission
        ; lands : bool
        ; duration : Permission_duration.t
        ; free_cast : bool
        ; stack_exit : Cr_object.stack_exit
        }
    | Schedule_delayed_trigger of
        { event : delayed_event
        ; whose : Player_rel.t
        ; controller : Recipient.player
        ; source_zone : Zone.t option
        ; label : string
        ; body : t
        }
    | Counters of counter_subject * Quantity.t
    | Set_status of
        { target : Recipient.objects
        ; action :
            [ `Tap
            | `Untap
            | `Choose_tap_state
            | `Remove_from_combat_and_untap
            | `Prepare
            | `Unprepare
            | `Gain_level
            | `Phase_until_visit of int
            ]
        ; up_to : int option
        }
    | Apply_continuous of
        { target : Recipient.objects
        ; mods : Static_mod.t list
        ; duration : Duration.t
        }
    | Change_control of
        { control : control
        ; duration : Duration.t
        ; on_change : [ `Resolve of t | `Trigger of string * t ] option
        }
    | Attach_self of [ `Equip | `Reconfigure ]
    | Add_mana of
        { mana : Mana_output.t
        ; amount : Quantity.t
        ; retention : Mana_pool.retention
        }
    | Copy_spell of
        { spell : [ `Event_spell | `Controlled_stack | Target_spec.spell ]
        ; count : Quantity.t
        }
    | Prevent of [ `All_combat | `Life_gain of Player_rel.t ]
    | Reflexive_sacrifice of
        { filter : Object_filter.t
        ; count : [ `Fixed of int | `X ]
        ; label : string
        ; body : t
        }
    | Extra of
        [ `Turn of Recipient.player
        | `Combat
        | `After_first_combat of string * t
        | `Land_plays of int
        ]
    | Grant_next_cast_keyword of [ `Flash | `Affinity | `Improvise ]
    | Win_game of Recipient.player
    | Randomize of
        [ `Die of int | `Coin | `Shuffle | `Visit | `Next_ignore of Recipient.player ]
    | Player_rule of [ `Max_hand_size of int option * bool | `Ring_tempts ]
    | Look_at of look
    | Cast_now of
        { from_zone :
            [ `Hand
            | `Reveal_top
            | `Hand_sharing_type
            | `Source_in_exile
            | `Copies_of_previous
            | `Copies_of_linked
            | `Last_exiled
            | `Last_exiled_bottom_rest
            ]
        ; filter : Object_filter.t
        ; cost : Cr_mana_cost.t
        ; put_lands : bool
        }
    | Redirect of [ `Single | `Any ]
    | Transform of [ `In_place | `Exile_return | `Return_front ]
    | Pair of [ `Another | `Event_subject ]
  [@@deriving sexp, compare, equal]

  val fixed_mana_output : t -> (Mana_symbol.t * int) option
end

module Special_effect : sig
  type t =
    | Approach_of_the_second_sun
    | Gifts_ungiven
    | Chaos_warp
    | Tunnel_of_love
    | Reins_of_power
    | Promise_of_loyalty
    | Teferis_protection
    | Minds_aglow
    | Starfall_invocation
    | Grasp_of_fate_etb
    | Falcon_give
    | Deathmark
    | Oath_land
    | Expressive_iteration
    | Kwain_activate
    | Nahiri_soldier
    | Sorin_steal
    | Clever_concealment
    | Dawns_truce
    | Torrential_gearhulk_etb
    | Tezzeret_ultimate
    | Nelly_borca_attack
  [@@deriving sexp, compare, equal]
end

module Effect : sig
  type t =
    | Core of Core_effect.t
    | Special of Special_effect.t
  [@@deriving sexp, compare, equal]

  type requirement =
    | Chosen of Target_spec.chosen
    | Secondary of Target_spec.permanent
    | Relation of Player_rel.t
    | Filter of Object_filter.t
    | Event_subject of [ `Damageable | `Permanent | `Stack_item | `Spell | `Cards ]
    | X
    | Amount
    | Recipient
    | Previous of
        [ `Count
        | `Damage
        | `Controller
        | `Object
        | `Cards
        | `Decliners
        | `Exiled_source
        ]

  (** Each mode and each delayed trigger is a separate announcement. No recursive
      constructor of [Core_effect.t] can contain a [Special]. *)
  val requirements : t -> requirement list

  val has_chosen_target : t -> bool
  val uses_event_subject : t -> bool
  val target_result : t -> (Target_spec.t, string) Result.t
  val target : t -> Target_spec.t
  val activation_target : t -> Target_spec.t
  val secondary_target : t -> Target_spec.t option

  val recipient_choice
    :  t
    -> ([ `Self | Target_spec.permanent ] * Target_spec.player) option
end

module Trigger_payment : sig
  type t =
    | Affected_player_may_pay_to_prevent of int
    | Affected_player_may_pay_life_to_prevent of int
    | Controller_may_pay_mana_to_resolve of Cr_mana_cost.t
    | Controller_may_pay_life_to_resolve of Quantity.t
  [@@deriving sexp, compare, equal]
end

module Trigger_condition : sig
  type t =
    | Always
    | Controllers_turn
    | Enabled of Static_condition.t
    | Check of Static_condition.t
    | Controller_attacked
    | Controller_cast_creature_and_noncreature
    | Controller_sacrificed of Subtype.t * int
    | Greater_power_or_toughness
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
    | Chosen_mode of int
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
  type sacrifice =
    { filter : Object_filter.t
    ; count : [ `Fixed of int | `X ]
    ; different_names : bool
    }
  [@@deriving sexp, compare, equal]

  type t =
    { mana : Cr_mana_cost.t
    ; tap_self : bool
    ; untap_self : bool
    ; tap_attached : Object_filter.t option
    ; tap_matching : Object_filter.t option
    ; crew : int option
    ; add_loyalty : int
    ; requires : Static_condition.t
    ; sacrifice_self : bool
    ; sacrifice_artifacts : int
    ; sacrifice_nonlands : int
    ; sacrifice_creatures : int
    ; pay_life : int
    ; pay_commander_colors_life : bool
    ; discard_card : bool
    ; exile_gy_cards : int
    ; exile_gy_filter : Object_filter.t
    ; remove_counters : (Counter_kind.t * int) option
    ; sacrifice_token_named : string option
    ; sacrifice_matching : sacrifice option
    }
  [@@deriving sexp, compare, equal]

  val empty : t

  val sacrifice
    :  ?count:[ `Fixed of int | `X ]
    -> ?different_names:bool
    -> Object_filter.t
    -> sacrifice option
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
    ; resolution_text : string option
    (** Journal wording for the completed activation. Never used by the rules. *)
    ; cost : Activation_cost.t
    ; timing : timing
    ; once_per_turn : bool
    ; from_zone : Zone.t
    ; body : Effect.t
    }
  [@@deriving sexp, compare, equal]

  (** The same ability may be activated at priority or used during payment. *)
  val sacrifice_mana : t -> (Mana_symbol.t * int) option
end

module Special_static : sig
  type t =
    | Boast_twice
    | Prevent_damage_and_donate
    | Mirror_turn_draw_and_life
    | Opponent_combat_draw
    | Liesa_commander_life_tax
    | Krrik_phyrexian_black
    | Urza_artifacts_tap_for_blue
  [@@deriving sexp, compare, equal]
end

module Static_def : sig
  type entry =
    | Tapped of Object_filter.t
    | Untapped of Object_filter.t
    | Counters of Counter_kind.t * Quantity.t
    | Choose of string list
    | Under_opponent_control
    | Roll_base_pt of int
    | Prepared
  [@@deriving sexp, compare, equal]

  type t =
    | Continuous_grant of Continuous_grant.t
    (** Positive deltas are additional generic costs. [Self] also works outside the
        battlefield, on the face being announced. *)
    | Cost_modifier of
        { filter : Object_filter.t
        ; delta : Quantity.t
        ; applies_to : Player_rel.t
        }
    | Grant_cast_keyword of
        { filter : Object_filter.t
        ; keyword :
            [ `Flash
            | `Affinity
            | `Improvise
            | `Storm
            | `Cascade of Zone.t option
            | `Casualty of int
            ]
        ; applies_to : Player_rel.t
        }
    | Entry of entry
    | Additional_spell_triggers of Object_filter.t
    | Mana_rule of [ `Spend_as_any_color | `Retain of Mana_symbol.t ]
    | Opening_hand_battlefield
    | Max_hand_size of
        { applies_to : Player_rel.t
        ; limit : int option
        }
    (** Continuous visibility of the controller's top card, independent of play
        permission. *)
    | Look_at_library_top of { public : bool }
    (** While [cond] holds, the controller can look privately and play eligible faces. The
        filter and land restriction apply only to play. *)
    | Play_from_top of
        { cond : Static_condition.t
        ; filter : Object_filter.t
        ; lands : bool
        ; pay_life : bool
        }
    | Attack_tax of
        { amount : Quantity.t
        ; planeswalkers : bool
        }
    | Cant_be_countered of Object_filter.t
    | Channel_reduction of Quantity.t
    | Untap_on_others_steps of Object_filter.t
    | Combat_requirement of [ `Attack | `Block | `Be_blocked ]
    | Replace_tokens of
        { subtypes : Subtype.t list
        ; instead : Token_spec.t list
        }
    | Activation_cost_modifier of
        { filter : Object_filter.t
        ; reduction : Quantity.t
        ; minimum : int
        }
    | Sacrifice_when_unattached
    | Extra_modes_with_commander
    | Replace of
        [ `Double_life_gain
        | `Additional_copies of int
        | `Ignore_lowest
        | `Reroll of Cr_mana_cost.t
        | `Exchange_base_pt of int
        ]
    | Skip_opp_extra_turns
    | Doesnt_untap_in_untap_step
    | Replace_graveyard_with_exile
    | Additional_land_drops of int
    | Saga_chapters of Core_effect.t list
    | Special of Special_static.t
  [@@deriving sexp, compare, equal]

  (** A permanent remembers a single choice made as it enters. *)
  val entry_choices : t list -> string list option

  (** If these statics include a Layer-7a [*/*] characteristic-defining P/T
      ability on [Self], return its [(power, toughness)] quantities. *)
  val self_cda_pt : t list -> (Quantity.t * Quantity.t) option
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
    | Overload of
        { cost : Cr_mana_cost.t
        ; body : Untargeted_effect.t
        }
    | Flashback of Cr_mana_cost.t
    | Suspend of
        { time : int
        ; cost : Cr_mana_cost.t
        ; no_mana_cost : bool
        }
    | Foretell of Cr_mana_cost.t
    | Warp of Cr_mana_cost.t
    | Disguise of Cr_mana_cost.t
    | Free_if_commander
    | Without_paying_mana_cost
    | For_mana of Cr_mana_cost.t
    | Bolas_citadel_life
  [@@deriving sexp, compare, equal]

  val mana : t -> Cr_mana_cost.t
end

module Additional_cost : sig
  type t =
    | Offspring of Cr_mana_cost.t
    | Kicker of Cr_mana_cost.t
    | Pay_life_or_discard of { life : int }
    | Discard_card
    | Pay_x_life
    | Retrace_discard_land
    | Sacrifice_for_reduction of
        { filter : Object_filter.t
        ; generic : int
        }
  [@@deriving sexp, compare, equal]
end

module Face_def : sig
  type transformation =
    { oracle : Card.Oracle_card.t
    ; is_planeswalker : bool
    ; extra_keywords : Cr_keyword.t list
    ; subtypes : Subtype.t list
    ; mana_abilities : Mana_ability_spec.t list
    ; activated : Activated_ability_def.t list
    ; triggers : Trigger_def.t list
    ; statics : Static_def.t list
    }
  [@@deriving sexp, compare, equal]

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
    ; additional_costs : Additional_cost.t list
    ; activated : Activated_ability_def.t list
    }
  [@@deriving sexp, compare, equal]

  type t =
    | Single
    | Transforming of transformation
    | Split of
        { front_text : string
        ; other : spell
        }
    | Modal_spell of spell
    (** CR 715. The ordinary characteristics can belong to any permanent, including a
        land. Only the inset is cast as an Adventure. *)
    | Adventure of spell
    | Prepare of spell
    | Modal_land of land_face
    | Disguisable of
        { turn_up_cost : Cr_mana_cost.t
        ; when_turned_up : (string * Effect.t) option
        }
  [@@deriving sexp, compare, equal]

  type kind =
    | Primary
    | Split_half
    | Adventure_spell
    | Prepared_spell
    | Mdfc_back
    | Face_down_disguise
  [@@deriving sexp]

  (** Selected before checking timing, permissions, reductions or targets. The protocol
      projection cannot preserve hybrid pips or X. *)
  type selected =
    { kind : kind
    ; oracle : Card.Oracle_card.t
    ; printed : Cr_mana_cost.t
    ; spell : Spell.t
    ; additional_costs : Additional_cost.t list
    }
  [@@deriving sexp]

  val alternate : Card.Oracle_card.t -> kind -> spell -> selected
  val disguise_cost : Cr_mana_cost.t
  val face_down : selected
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

  (** Rules on the reverse of a transforming card. This face cannot be cast separately or
      resolve as an independent deck card. *)
  val transformed_side : coverage:Coverage_tier.t -> Face_def.transformation -> t

  val cast_faces : t -> Card.Oracle_card.t -> (Face_def.selected * Alt_cost.t option) list
  val schema_version : int
  val yojson_of_t : t -> Yojson.Safe.t
  val t_of_yojson : Yojson.Safe.t -> t
  val default : name:string -> coverage:Coverage_tier.t -> t
end

(** A chosen recipient, retaining the distinction between battlefield and graveyard
    objects that share the same protocol representation. *)
module Bound_targets : sig
  type t [@@deriving sexp]

  val for_ability : Effect.t -> Action.Target.t option -> t
  val with_secondary : t -> Target_spec.t -> Action.Target.t -> t
  val rule : t -> Target_spec.t
  val primary : t -> Action.Target.t option
  val additional : t -> Action.Target.t list
  val remap_ids : t -> f:(Ids.Card_instance_id.t -> Ids.Card_instance_id.t) -> t
end

(** [create] binds the selected face and cost. [announce] completes mode and target
    choices before payment. [choose_x] assigns X once, including zero. The immutable
    announcement survives redirection and copying. *)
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
    ; stack_exit : Cr_object.stack_exit
    ; copy_card : bool
    }
  [@@deriving sexp]

  val create
    :  obj_id:Ids.Card_instance_id.t
    -> from_zone:Zone.t
    -> face:Face_def.selected
    -> alt_cost:Alt_cost.t option
    -> additional_costs:Additional_cost.t list
    -> target:Action.Target.t option
    -> t

  val announce
    :  ?modes:(string * Core_effect.t) list
    -> t
    -> target:Action.Target.t option
    -> additional:(Target_spec.t * Action.Target.t list) option
    -> t

  val as_card_copy : t -> t
  val with_stack_exit : t -> Cr_object.stack_exit -> t
  val remap_ids : t -> f:(Ids.Card_instance_id.t -> Ids.Card_instance_id.t) -> t
  val independent_modes : t -> (Core_effect.t * Core_effect.t) option
  val requires_x : t -> bool
  val choose_x : t -> int -> t
  val spell : Face_def.selected -> Alt_cost.t option -> Spell.t
  val mana_value : t -> int
end

val turn_face_up : Cr_mana_cost.t -> Activated_ability_def.t
val granted_activation : Granted_ability.t -> Activated_ability_def.t option

val base_def
  :  coverage:Coverage_tier.t
  -> ?is_planeswalker:bool
  -> ?mana_cost_override:Cr_mana_cost.t
  -> ?extra_keywords:Cr_keyword.t list
  -> ?subtypes:Subtype.t list
  -> ?land_etb:Land_etb_condition.t
  -> ?mana_abilities:Mana_ability_spec.t list
  -> ?spell:Spell.t
  -> ?faces:Face_def.t
  -> ?alt_costs:Alt_cost.t list
  -> ?additional_costs:Additional_cost.t list
  -> ?cycling:Cr_mana_cost.t
  -> ?channel:Cr_mana_cost.t * Effect.t
  -> ?triggers:Trigger_def.t list
  -> ?activated:Activated_ability_def.t list
  -> ?statics:Static_def.t list
  -> string
  -> Card_def.t

val trig
  :  ?once_per_turn:bool
  -> ?requires_untapped:bool
  -> ?condition:Trigger_condition.t
  -> ?optional_payment:Trigger_payment.t
  -> label:string
  -> Trigger_event.t
  -> Effect.t
  -> Trigger_def.t

val act
  :  ?resolution_text:string
  -> ?cost:Activation_cost.t
  -> ?timing:Activated_ability_def.timing
  -> ?once_per_turn:bool
  -> ?from_zone:Zone.t
  -> label:string
  -> Effect.t
  -> Activated_ability_def.t

val mc
  :  ?generic:int
  -> ?colorless:int
  -> ?phyrexian:Card.Color.t list
  -> ?hybrid:(Card.Color.t * Card.Color.t) list
  -> ?colorless_hybrid:Card.Color.t list
  -> ?x_count:int
  -> Card.Color.t list
  -> Cr_mana_cost.t

val transforming
  :  ?is_planeswalker:bool
  -> ?is_legendary:bool
  -> ?mana_cost:Card.Mana_cost.t
  -> ?extra_keywords:Cr_keyword.t list
  -> ?subtypes:Subtype.t list
  -> ?activated:Activated_ability_def.t list
  -> ?statics:Static_def.t list
  -> ?triggers:Trigger_def.t list
  -> ?power:int
  -> ?toughness:int
  -> types:Card.Card_type.t list
  -> string
  -> Face_def.t

val mana_land_face
  :  string
  -> Card.Color.t
  -> [ `Untapped | `Tapped | `Pay_three ]
  -> Face_def.t

val basic_land : string -> Basic_land_type.t -> Card_def.t
val shock_land : string -> Basic_land_type.t -> Basic_land_type.t -> Card_def.t
val bond_land : string -> Card.Color.t -> Card.Color.t -> Card_def.t
val slow_land : string -> Card.Color.t -> Card.Color.t -> Card_def.t
val fast_land : string -> Card.Color.t -> Card.Color.t -> Card_def.t
val check_land : string -> Basic_land_type.t -> Basic_land_type.t -> Card_def.t
val pain_land : string -> Card.Color.t -> Card.Color.t -> Card_def.t
val filter_land : string -> Card.Color.t -> Card.Color.t -> Card_def.t
val signet_land : string -> Card.Color.t -> Card.Color.t -> Card_def.t
val horizon_land : string -> Card.Color.t -> Card.Color.t -> Card_def.t
val surveil_land : string -> Basic_land_type.t -> Basic_land_type.t -> Card_def.t
val talisman : string -> Card.Color.t -> Card.Color.t -> Card_def.t
val signet_artifact : string -> Card.Color.t -> Card.Color.t -> Card_def.t
val overload : Cr_mana_cost.t -> Effect.t -> Alt_cost.t
val free_equip : Activated_ability_def.t
val sacrifice_draw : blood:bool -> Activated_ability_def.t
val ping : Activated_ability_def.t
val resolves : Core_effect.t -> Spell.t

val grant
  :  ?cond:Static_condition.t
  -> Object_filter.t
  -> Static_mod.t list
  -> Static_def.t

val destroy : ?cant_regenerate:bool -> Target_spec.permanent -> Core_effect.t

val counter
  :  ?unless_pay:Quantity.t
  -> [ `Event_stack_item | Target_spec.spell ]
  -> Core_effect.t

val this_turn : Recipient.objects -> Static_mod.t list -> Core_effect.t

val create_token
  :  ?who:Recipient.player
  -> ?count:Quantity.t
  -> Token_spec.t
  -> Core_effect.t

val search_and_reveal
  :  ?who:Recipient.player
  -> ?count:int
  -> ?optional:bool
  -> ?tapped:bool
  -> ?shuffle:bool
  -> to_zone:Zone.t
  -> Object_filter.t
  -> Core_effect.t

val partner_with : string -> Trigger_def.t

val move_matching
  :  ?from_zone:[ `Battlefield | `Previous_cards | `Graveyards of Recipient.player ]
  -> Object_filter.t
  -> Movement.destination
  -> Core_effect.t

val damage_each
  :  ?players:Recipient.player
  -> ?objects:Object_filter.t
  -> Quantity.t
  -> Core_effect.t

val untap : Recipient.objects -> Core_effect.t

val add_counters
  :  ?target:Recipient.objects
  -> Counter_kind.t
  -> Quantity.t
  -> Core_effect.t

val fetch_land : string -> Basic_land_type.t -> Basic_land_type.t -> Card_def.t

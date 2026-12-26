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

  let clue = { treasure with name = "Clue Token"; subtypes = [ Clue ]; abilities = [ Clue_draw ] }
  let blood = { treasure with name = "Blood Token"; subtypes = [ Blood ]; abilities = [ Blood_filter ] }

  let predefined : Predefined_token.t -> t = function
    | Treasure -> treasure
    | Clue -> clue
    | Food -> food
    | Blood -> blood
  ;;

  let stoneforged_blade =
    { treasure with name = "Stoneforged Blade"; subtypes = [ Equipment ]
    ; abilities =
        [ Continuous_grant
            { cond = Always; filter = Self; mods = [ Grant_ability Equip_zero ] }
        ; Continuous_grant
            { cond = Always
            ; filter = Attached_to_source
            ; mods = [ Modify_pt (Const 5, Const 5); Add_keyword Double_strike ]
            }
        ]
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
    let artifacts = Quantity.Count_objects (And [ Has_type Artifact; Controlled_by You ]) in
    { name = "Construct Token"
    ; types = [ Artifact; Creature ]
    ; subtypes = [ Artifact_creature_type "Construct" ]
    ; colors = []
    ; power = Some 0
    ; toughness = Some 0
    ; keywords = []
    ; tapped = false
    ; abilities =
        [ Continuous_grant
            { cond = Always; filter = Self; mods = [ Modify_pt (artifacts, artifacts) ] }
        ]
    }
  ;;
end

module Land_etb_condition = struct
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
    | Chosen_color
    | Colors_among of Object_filter.t
    | Produce_colors of { colors : Card.Color.t list; all : bool; activation_generic : int }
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

module Trigger_event = struct
  type step = Upkeep | Draw | First_main | Postcombat_main | Begin_combat | End_combat | End_step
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
    | To_one_or_more_creatures_from of Object_filter.t
    | To_player_from_group of Object_filter.t
  [@@deriving sexp, compare, equal]

  type t =
    | Enters_battlefield of
        { controller : Player_rel.t; filter : Object_filter.t; cast_only : bool; once_per_batch : bool }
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
    (** [Some attacker] fires once per matching attacker. [None] fires
        once for the declaration, even when several creatures attack. *)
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

  type recipients = Neither | Affected_player | Damageable | Creature_and_controller

  (* Shared by validation and the event producer. A declaration which
     doesn't bind a participant cannot acquire one by choosing a target. *)
  let recipients = function
    | Deals_damage { pattern = (To_creature _ | From_source (_, Creature _)); _ } ->
      Creature_and_controller
    | Deals_damage { pattern = From_source (_, Any_recipient); _ } -> Damageable
    | Deals_damage { pattern = From_source (_, Affected _) | To_player_from_group _; _ }
    | Enters_battlefield { controller = Opponent; _ }
    | Cast_spell { caster = (Any | Opponent); nth_this_turn = None; _ }
    | Player_action ((`Roll | `Roll_to_visit), _)
    | Draw_card (Opponent, None)
    | Life_change (Opponent, `Lose)
    | Graveyard_move (`Entering, Opponent, _)
    | Attacks _
    | Step_begins ((Upkeep | Draw), Any)
    | Step_begins (End_step, Active_player) -> Affected_player
    | Enters_battlefield _ | Leaves_battlefield _ | Dies _ | Cast_spell _
    | Draw_card _ | Life_change _ | Counter_added _
    | Deals_damage { pattern = From_source (_, Player _) | To_one_or_more_creatures_from _; _ }
    | Step_begins _
    | Tap_change _
    | Object_action _
    | Graveyard_move _
    | Player_action _
    | Final_chapter _ -> Neither
  ;;

  let enters ?(controller = Player_rel.Any) ?(cast_only = false) ?(once_per_batch = false) filter =
    Enters_battlefield { controller; filter; cast_only; once_per_batch }
  ;;

  let cast ?(caster = Player_rel.You) ?nth_this_turn ?(origin = `Anywhere) ?expend ?(without_mana = false)
      ?(include_copies = false) ?(amount = `Mana_spent) filter =
    Cast_spell { caster; filter; nth_this_turn; origin; expend; without_mana; include_copies; amount }
  ;;

  let damage ?(kind = Either) ?exact_amount source target =
    Deals_damage { pattern = From_source (source, target); kind; exact_amount }
  ;;

  let damage_received ?(kind = Either) ?exact_amount filter =
    Deals_damage { pattern = To_creature filter; kind; exact_amount }
  ;;

  let attacks ?attacker ?(player = Player_rel.Any) ?(minimum = 1)
      ?(first_time = false) ?(per_player = false) ?defending () =
    Attacks { attacker; player; minimum; first_time; per_player; defending }
  ;;
end

module Permission_duration = struct
  type t =
    | Until_end_of_turn
    | Until_end_of_next_turn
    | While_in_zone
    | Starting_next_turn
  [@@deriving sexp, compare, equal]
end

module Static_condition = Cr_types.Static_condition
module Static_mod = Cr_types.Static_mod

module Recipient = struct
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

module Movement = struct
  (* The source and the possible destinations are coupled. In particular, only a permanent card can be put
     onto the battlefield from a graveyard. *)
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
    | Source of [ `Battlefield | `Graveyard | `Stack ] * [ `Hand | `Library_top | `Library_bottom | `Sacrifice | `Exile ]
    | Event_permanent of destination
    | Linked of [ `Exile | `Return | `Bottom | `Sacrifice ]
    | Open_attraction
    | Exile_top of Recipient.player * [ `Count of Quantity.t | `Until of Object_filter.t ]
    | Random_card of [ `Discard | `Graveyard_to_hand ]
  [@@deriving sexp, compare, equal]
end

module Mana_output = struct
  type t =
    | Fixed of Mana_symbol.t
    | Any_color
    | Chosen_player of Mana_symbol.t
    | Split of Card.Color.t * Card.Color.t
  [@@deriving sexp, compare, equal]
end

module Core_effect = struct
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
        ; destination : [ `Battlefield | `Hand | `Library_top | `Library_bottom | `Discard | `Sacrifice ]
        ; prompt : string
        ; decline : string option
        (** Present a named alternative to choosing one card. Otherwise allow zero picks when [min = 0]. *)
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

  (* An immediate, fixed amount is usable by the mana solver. *)
  let fixed_mana_output = function
    | Add_mana { mana = Fixed symbol; amount = Const n; retention = Until_step_end }
      when n > 0 -> Some (symbol, n)
    | _ -> None
  ;;
end

module Special_effect = struct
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

module Effect = struct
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
    | Previous of [ `Count | `Damage | `Controller | `Object | `Cards | `Decliners | `Exiled_source ]

  let chosen (target : [< Target_spec.chosen ]) = [ Chosen (target :> Target_spec.chosen) ]

  let player : Recipient.player -> requirement list = function
    | Controller -> []
    | Each p -> [ Relation p ]
    | Previous_controller -> [ Previous `Controller ]
    | Previous_decliners -> [ Previous `Decliners ]
    | Target target | You_and (#Target_spec.player as target) -> chosen target
    | You_and `Affected_player -> [ Relation Affected_player ]
  ;;

  let rec quantity ?(recipient = false) (q : Quantity.t) =
    let recur = quantity ~recipient in
    match q with
    | Target_hand_size p -> chosen p
    | Half_rounded_up q | Scale (_, q) -> recur q
    | Add (a, b) | Max (a, b) -> recur a @ recur b
    | Count_objects f
    | Count_colors f
    | Count_basic_land_types f
    | Count_distinct_names f
    | Count_graveyard f
    | Sum_power f
    | Least_toughness f
    | Greatest_power f
    | Total_mana_value f -> [ Filter f ]
    | Life_lost_this_turn rel | Cards_drawn_this_turn rel -> [ Relation rel ]
    | Previous_matching f -> [ Previous `Cards; Filter f ]
    | Previous_max_count | Previous_count -> [ Previous `Count ]
    | Previous_power | Previous_mana_value -> [ Previous `Object ]
    | X -> [ X ]
    | Trigger_amount -> [ Amount ]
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
    | Rad_counters -> []
    | Recipient_hand_size | Recipient_life_lost_this_turn | Half_recipient_life_rounded_up ->
      if recipient then [] else [ Recipient ]
  ;;

  let objects : Recipient.objects -> requirement list = function
    | Previous_permanents -> [ Previous `Cards ]
    | Matching f -> [ Filter f ]
    | Target t -> chosen t
    | One_or_two t -> chosen t
    | Up_to (t, n) -> chosen t @ quantity n
    | Event_permanent -> [ Event_subject `Permanent ]
  ;;

  let pair a b = quantity a @ quantity b

  let modifications mods =
    List.concat_map mods ~f:(function
      | Static_mod.Modify_pt (p, t) | Set_base_pt (p, t) | Set_cda_pt (p, t) -> pair p t
      | Set_base_stat (_, q) -> quantity q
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
      | Switch_pt -> [])
  ;;

  (* Modes and future triggers each have their own announcement. In a sequence the instructions share one
     primary target, even through May. The second recipient of Give is separately announced and rechecked. *)
  let rec core_requirements (body : Core_effect.t) =
    let recur = core_requirements in
    match body with
    | Nop
    | Extra (`Land_plays _)
    | Prevent `All_combat
    | Randomize (`Die _ | `Coin | `Visit | `Shuffle)
    | Player_rule _
    | Extra (`Combat | `After_first_combat _)
    | Grant_next_cast_keyword _
    | Transform _
    | Pair `Another
    | Modal _ -> []
    | Choose_in_turn { who; _ } -> player who
    | Copy_spell { spell; count } ->
      (match spell with
       | `Event_spell -> [ Event_subject `Spell ]
       | `Controlled_stack -> []
       | #Target_spec.spell as target -> chosen target)
      @ quantity count
    | Exile_impulse { count; _ } -> quantity count
    | Cast_now { filter; from_zone; _ } ->
      Filter filter
      ::
      (match from_zone with
       | `Copies_of_previous | `Last_exiled | `Last_exiled_bottom_rest -> [ Previous `Cards ]
       | `Copies_of_linked -> [ Event_subject `Cards ]
       | `Hand_sharing_type -> [ Event_subject `Spell ]
       | `Hand | `Reveal_top | `Source_in_exile -> [])
    | Require_target target -> chosen target
    | May e -> recur e
    | Up_to_one_target { chosen; declined; _ } -> recur chosen @ recur declined
    | Sequence es -> List.concat_map es ~f:recur
    | If { cond; then_; else_ } ->
      let test =
        match cond with
        | Check (Compare (a, _, b)) -> pair a b
        | Graveyard_target_matches (t, f) -> Filter f :: chosen t
        | Dealt_excess_damage -> [ Previous `Damage ]
        | Hand_contains f | Graveyard_contains f -> [ Filter f ]
        | Check (Always | Your_turn | Untapped | Attached | Paired)
        | Paid_with _
        | Cast_from _
        | Cast_outside_hand
        | Kicked
        | Active_opponent_with_cards _
        | Resolution_number _ -> []
      in
      test @ recur then_ @ recur else_
    | Randomize (`Next_ignore who) -> player who
    | Draw (who, q)
    | Mill (who, q)
    | Gain_life (who, q)
    | Lose_life (who, q)
    | Create_token { who; count = q; _ }
    | Counters (On_player (who, _), q) -> player who @ quantity ~recipient:true q
    | Discard { who; count; filter } | Sacrifice_choice { who; count; filter } ->
      (Filter filter :: player who) @ quantity ~recipient:true count
    | Search_library { who; filter; _ } -> Filter filter :: player who
    | Win_game who | Extra (`Turn who) -> player who
    | Create_copy { who; copy; _ } ->
      player who @ (match copy with
        | `Source -> []
        | `Attacking_other_opponents -> [ Relation Affected_player ]
        | `Onto_others (target, filter, _) -> Filter filter :: chosen target
        | #Target_spec.permanent as target -> chosen target)
    | Deal_damage (recipient, q) ->
      let target =
        match recipient with
        | Target t | Divide_between_two t -> chosen t
        | From_creature (source, victim) ->
          Secondary (victim :> Target_spec.permanent) :: chosen source
        | Random_player rel -> [ Relation rel ]
        | Affected_player -> [ Relation Affected_player ]
        | Event_subject -> [ Event_subject `Damageable ]
        | Event_controller -> [ Event_subject `Permanent ]
      in
      target @ quantity q
    | Deal_damage_each { players; objects; amount } ->
      Option.value_map players ~default:[] ~f:player
      @ Option.value_map objects ~default:[] ~f:(fun f -> [ Filter f ])
      @ quantity amount
    | Move_object move ->
      (match move with
       | Permanent (t, _) | Tuck t | Flicker t -> chosen t
       | Bounce t -> chosen t
       | From_graveyard_up_to (t, _) | From_graveyard (t, _) -> chosen t
       | Reanimate { target; _ } -> chosen target
       | Exile_card t -> chosen t
       | Exile_top (who, `Count q) -> player who @ quantity q
       | Exile_top (who, `Until f) -> Filter f :: player who
       | Source _ | Open_attraction | Random_card _ -> []
       | Linked _ -> [ Event_subject `Cards ]
       | Event_permanent _ -> [ Event_subject `Permanent ])
    | Move_matching { from_zone; filter; _ } ->
      Filter filter
      ::
      (match from_zone with
       | `Battlefield -> []
       | `Previous_cards -> [ Previous `Cards ]
       | `Graveyards who -> player who)
    | Choose_cards { who; filter; _ } -> Filter filter :: player who
    | Counter_spell { target; unless_pay } ->
      (match target with
       | `Event_stack_item -> [ Event_subject `Stack_item ]
       | #Target_spec.spell as t -> chosen t)
      @ Option.value_map unless_pay ~default:[] ~f:quantity
    | Grant_play_permission { cards; _ } ->
      (match cards with
       | From_graveyards filter -> [ Filter filter ]
       | Graveyard_card target | Flashback_card (target, _) -> chosen target
       | Exiled_source -> [ Previous `Exiled_source ])
    | Schedule_delayed_trigger { event; controller; whose; _ } ->
      Relation whose :: player controller
      @ (match event with
         | Combat_damage_this_combat spec -> chosen spec
         | Visit_chosen (filter,_) -> [ Filter filter; Previous `Cards ]
         | Linked_step (_,_,(`Previous | `Previous_if_present)) -> [ Previous `Cards ]
         | Linked_step (_,_,`Event) -> [ Event_subject `Cards ]
         | _ -> [])
    | Counters (On_permanents (target,_), count) -> objects target @ quantity count
    | Counters (On_source _, q) -> quantity q
    | Set_status { target; _ } -> objects target
    | Apply_continuous { target; mods; _ } -> objects target @ modifications mods
    | Change_control { control; on_change; _ } ->
      (match control with
       | Take t | Exchange t -> chosen t
       | Exchange_between (first, second) -> Secondary second :: chosen first
       | Give (`Self, target) -> chosen target
       | Give ((#Target_spec.permanent as t), `Player p) -> Relation p :: chosen t
       | Pass_right -> [])
      @
        (match on_change with
        | Some (`Resolve e) -> recur e
        | Some (`Trigger _) | None -> [])
    | Attach_self `Equip -> chosen (`Creature (Object_filter.Controlled_by You))
    | Attach_self `Reconfigure -> chosen (`Creature (Object_filter.And [ Controlled_by You; Not Self ]))
    | Add_mana { amount; _ } -> quantity amount
    | Prevent (`Life_gain relation) -> [ Relation relation ]
    | Reflexive_sacrifice { filter; _ } -> [ Filter filter ]
    | Look_at (Reveal_for_battlefield { target; count; filter }) ->
      Filter filter :: chosen target @ quantity count
    | Look_at (Top_card target | Hand target) -> chosen target
    | Look_at (Reorder_top _ | Choose_from_top _ | Scry _ | Surveil _) -> []
    | Redirect `Single -> chosen `Single_target_stack_item
    | Redirect `Any -> chosen `Stack_item
    | Pair `Event_subject -> [ Event_subject `Permanent ]
  ;;

  let requirements = function
    | Core body -> core_requirements body
    | Special special ->
      (match special with
       | Oath_land -> [ Chosen (`Player Player_rel.Opponent); Relation Affected_player ]
       | Reins_of_power | Gifts_ungiven | Falcon_give -> chosen (`Player Player_rel.Opponent)
       | Deathmark -> chosen (`Player Player_rel.Any)
       | Sorin_steal | Nelly_borca_attack -> chosen (`Creature Object_filter.Any)
       | Chaos_warp -> chosen (`Permanent Object_filter.Any)
       | Torrential_gearhulk_etb -> chosen (`Own_gy_card (Object_filter.Has_type Instant))
       | Approach_of_the_second_sun
       | Promise_of_loyalty
       | Tunnel_of_love
       | Teferis_protection
       | Minds_aglow
       | Starfall_invocation
       | Grasp_of_fate_etb
       | Expressive_iteration
       | Kwain_activate
       | Nahiri_soldier
       | Clever_concealment
       | Dawns_truce
       | Tezzeret_ultimate -> [])
  ;;

  (* Include modes when checking whether to capture a subject and whether an overload has targets. A
     scheduled trigger is a different ability. *)
  let rec needs body ~f =
    match body with
    | Core (Modal { modes; _ } | Choose_in_turn { choices = modes; _ }) ->
      List.exists modes ~f:(fun (_, e) -> needs (Core e) ~f)
    | Core (Sequence children) -> List.exists children ~f:(fun e -> needs (Core e) ~f)
    | Core (May e) -> needs (Core e) ~f
    | Core (Up_to_one_target { chosen; declined; _ }) ->
      needs (Core chosen) ~f || needs (Core declined) ~f
    | Core (If { then_; else_; _ }) ->
      List.exists (requirements body) ~f || needs (Core then_) ~f || needs (Core else_) ~f
    | Core _ | Special _ -> List.exists (requirements body) ~f
  ;;

  let has_chosen_target body =
    needs body ~f:(function
      | Chosen _ | Secondary _ -> true
      | Relation _ | Filter _ | Event_subject _ | Previous _ | Amount | Recipient | X -> false)
  ;;

  let uses_event_subject body =
    needs body ~f:(function
      | Event_subject _ -> true
      | Chosen _ | Secondary _ | Relation _ | Filter _ | Previous _ | Amount | Recipient | X -> false)
  ;;

  let secondary_targets body =
    List.filter_map (requirements body) ~f:(function
      | Secondary spec -> Some (spec :> Target_spec.t)
      | _ -> None)
  ;;

  let secondary_target body = List.hd (secondary_targets body)

  let target_result body =
    let targets =
      requirements body
      |> List.filter_map ~f:(function
        | Chosen target -> Some (target :> Target_spec.t)
        | Secondary _ | Relation _ | Filter _ | Event_subject _ | Previous _ | Amount | Recipient | X -> None)
      |> List.dedup_and_sort ~compare:Target_spec.compare
    in
    if List.length (secondary_targets body) > 1 then Error "More than one secondary target"
    else match targets with
    | [] -> Ok `No_target
    | [ target ] -> Ok target
    | _ -> Error "Conflicting target filters within one body. Use separate modes."
  ;;

  let target body = target_result body |> Result.ok_or_failwith

  let recipient_choice = function
    | Core (Change_control { control = Give (source, who); _ }) -> Some (source, who)
    | Core (Sequence children) ->
      List.find_map children ~f:(function
        | Core_effect.Change_control { control = Give (source, who); _ } -> Some (source, who)
        | _ -> None)
    | _ -> None
  ;;

  (* For a gift of the source itself the player is announced in the recipient prompt. A gift of another
     permanent has two targets. *)
  let activation_target body =
    match recipient_choice body with
    | Some (`Self, _) -> `No_target
    | Some (#Target_spec.permanent, _) | None -> target body
  ;;
end

module Trigger_payment = struct
  type t =
    | Affected_player_may_pay_to_prevent of int
    | Affected_player_may_pay_life_to_prevent of int
    | Controller_may_pay_mana_to_resolve of Cr_mana_cost.t
    | Controller_may_pay_life_to_resolve of Quantity.t
  [@@deriving sexp, compare, equal]
end

module Trigger_condition = struct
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
    ; sacrifice_creatures : int [@sexp.default 0]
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

  let empty =
    { mana = Cr_mana_cost.zero
    ; tap_self = false
    ; untap_self = false
    ; tap_attached = None
    ; tap_matching = None
    ; crew = None
    ; add_loyalty = 0
    ; requires = Always
    ; sacrifice_self = false
    ; sacrifice_artifacts = 0
    ; sacrifice_nonlands = 0
    ; sacrifice_creatures = 0
    ; pay_life = 0
    ; pay_commander_colors_life = false
    ; discard_card = false
    ; exile_gy_cards = 0
    ; exile_gy_filter = Any
    ; remove_counters = None
    ; sacrifice_token_named = None
    ; sacrifice_matching = None
    }
  ;;

  let sacrifice ?(count = `Fixed 1) ?(different_names = false) filter =
    Some { filter; count; different_names }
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
    ; resolution_text : string option
        (** Journal wording for the completed activation. Never used by the rules. *)
    ; cost : Activation_cost.t
    ; timing : timing
    ; once_per_turn : bool
    ; from_zone : Zone.t
    ; body : Effect.t
    }
  [@@deriving sexp, compare, equal]

  (* Only a pure self-sacrifice with immediate, fixed output can fund a
     payment automatically. Keep any other costs or restrictions explicit. *)
  let sacrifice_mana (ab : t) =
    match ab.body with
    | Core body
      when ab.cost.sacrifice_self
           && not ab.once_per_turn
           && equal_timing ab.timing Instant_speed
           && Zone.equal ab.from_zone Battlefield
           && Activation_cost.equal ab.cost { Activation_cost.empty with sacrifice_self = true } ->
      Core_effect.fixed_mana_output body
    | Core _ | Special _ -> None
  ;;
end

module Special_static = struct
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

module Static_def = struct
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
    (** Positive deltas are additional generic costs. [Self] also works outside the battlefield, on the
        face being announced. *)
    | Cost_modifier of
        { filter : Object_filter.t
        ; delta : Quantity.t
        ; applies_to : Player_rel.t
        }
    | Grant_cast_keyword of
        { filter : Object_filter.t
        ; keyword : [ `Flash | `Affinity | `Improvise | `Storm | `Cascade of Zone.t option | `Casualty of int ]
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
    | Look_at_library_top of { public : bool }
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

  let entry_choices statics =
    List.find_map statics ~f:(function
      | Entry (Choose choices) -> Some choices
      | _ -> None)
  ;;
end


module Spell = struct
  type t =
    | Resolve of Effect.t
    | Permanent_aura of { enchant : Target_spec.permanent }
  [@@deriving sexp, compare, equal]

  let body = function Resolve body -> body | Permanent_aura _ -> Effect.Core Nop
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

  let mana = function
    | Suspend { cost; _ } | Foretell cost | For_mana cost | Overload { cost; _ } | Flashback cost | Warp cost | Disguise cost -> cost
    | Free_if_commander | Without_paying_mana_cost | Bolas_citadel_life -> Cr_mana_cost.zero
  ;;
end

module Additional_cost = struct
  type t =
    | Offspring of Cr_mana_cost.t
    | Kicker of Cr_mana_cost.t
    | Pay_life_or_discard of { life : int }
    | Discard_card
    | Pay_x_life
    | Retrace_discard_land
    | Sacrifice_for_reduction of { filter : Object_filter.t; generic : int }
  [@@deriving sexp, compare, equal]
end

module Face_def = struct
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

  let transform (back : transformation) front =
    let module Printed = Printed_characteristics.For_layers_and_view in
    (* The back of a transforming double-faced card uses the front's mana value. A color indicator may
       supply the color projection. *)
    let oracle =
      if Card.Mana_cost.equal back.oracle.mana_cost Card.Mana_cost.zero
      then { back.oracle with mana_cost = (Printed.to_oracle front).mana_cost }
      else back.oracle
    in
    Printed.reverse ~front ~subtypes:back.subtypes oracle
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
    (** CR 715. The ordinary characteristics can belong to any permanent,
        including a land. Only the inset is cast as an Adventure. *)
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

  (** Selected before checking timing, permissions, reductions or targets. The protocol projection cannot
      preserve hybrid pips or X. *)
  type selected =
    { kind : kind
    ; oracle : Card.Oracle_card.t
    ; printed : Cr_mana_cost.t
    ; spell : Spell.t
    ; additional_costs : Additional_cost.t list
    }
  [@@deriving sexp]

  let back_spell = function
    | Split { other; _ } | Modal_spell other | Adventure other | Prepare other -> Some other
    | Single | Transforming _ | Modal_land _ | Disguisable _ -> None
  ;;

  let back_land = function
    | Modal_land side -> Some side
    | Single | Transforming _ | Split _ | Modal_spell _ | Adventure _ | Prepare _ | Disguisable _ -> None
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
    { kind; oracle; printed = side.mana_cost; spell = side.spell; additional_costs = side.additional_costs }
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
    { kind = Face_down_disguise; oracle; printed = Cr_mana_cost.zero; spell = Resolve (Core Nop); additional_costs = [] }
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
  let schema_version = 9
  let encode = sexp_of_t
  let decode = t_of_sexp

  let incompatible () =
    failwithf
      "Missing or incompatible Card_def schema_version (expected %d). Recompile the card overlay."
      schema_version
      ()
  ;;

  let sexp_of_t def : Sexp.t =
    List
      [ List [ Atom "schema_version"; Int.sexp_of_t schema_version ]
      ; List [ Atom "definition"; encode def ]
      ]
  ;;

  let t_of_sexp (sexp : Sexp.t) =
    match sexp with
    | List [ List [ Atom "schema_version"; Atom version ]; List [ Atom "definition"; body ] ]
      when String.equal version (Int.to_string schema_version) -> decode body
    | _ -> incompatible ()
  ;;

  let yojson_of_t def : Yojson.Safe.t =
    `Assoc
      [ "schema_version", `Int schema_version; "definition", `String (Sexp.to_string_mach (encode def)) ]
  ;;

  let t_of_yojson : Yojson.Safe.t -> t = function
    | `Assoc [ ("schema_version", `Int version); ("definition", `String body) ]
    | `Assoc [ ("definition", `String body); ("schema_version", `Int version) ]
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
    ; spell = Resolve (Core Nop)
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

  let transformed_side ~coverage (back : Face_def.transformation) =
    { (default ~name:back.oracle.name ~coverage) with
      is_planeswalker = back.is_planeswalker
    ; extra_keywords = back.extra_keywords
    ; subtypes = back.subtypes
    ; mana_abilities = back.mana_abilities
    ; activated = back.activated
    ; triggers = back.triggers
    ; statics = back.statics
    }
  ;;

  let with_spell_subtypes def =
    match def.spell with
    | Permanent_aura _ when not (List.mem def.subtypes Subtype.Aura ~equal:Subtype.equal) ->
      { def with subtypes = Aura :: def.subtypes }
    | Permanent_aura _ | Resolve _ -> def
  ;;

  let cast_faces def (card : Card.Oracle_card.t) : (Face_def.selected * Alt_cost.t option) list =
    let printed =
      Option.value_or_thunk def.mana_cost_override ~default:(fun () ->
        Cr_mana_cost.of_protocol card.mana_cost)
    in
    let primary oracle : Face_def.selected * Alt_cost.t option =
      { kind = Primary; oracle; printed; spell = def.spell; additional_costs = def.additional_costs }, None
    in
    match def.faces with
    | Single | Transforming _ | Modal_land _ | Prepare _ -> [ primary card ]
    | Split { front_text; other } ->
      let front =
        { card with
          name = Quadrille_core.Card_metadata.front_face_name def.name
        ; oracle_text = front_text
        ; mana_cost = Card.Mana_cost.of_core (Cr_mana_cost.to_core printed)
        }
      in
      [ primary front; Face_def.alternate card Split_half other, None ]
    | Modal_spell back -> [ primary card; Face_def.alternate card Mdfc_back back, None ]
    | Adventure inset -> [ primary card; Face_def.alternate card Adventure_spell inset, None ]
    | Disguisable _ ->
      (* CR 702.168. The face-down spell always costs
         {3}
         . Its face-up special action has the individual card's cost. *)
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
  [@@deriving sexp, equal]

  type t =
    { rule : Target_spec.t
    ; first : recipient option
    ; others : (Target_spec.t * recipient list) option
    }
  [@@deriving sexp, equal]

  let recipient (spec : Target_spec.t) (target : Action.Target.t) =
    match spec, target with
    | (#Target_spec.player | `Damageable _), Player seat -> Player seat
    | #Target_spec.gy_card, Permanent id -> Graveyard_card id
    | (#Target_spec.permanent | `Damageable _ | `Spell_or_permanent _), Permanent id ->
      Permanent id
    | (#Target_spec.spell | `Stack_item | `Single_target_stack_item | `Spell_or_permanent _), Stack_item id ->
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
      Option.map additional ~f:(fun (filter, targets) ->
        filter, List.map targets ~f:(recipient filter))
    in
    { rule; first; others }
  ;;

  let for_ability (body : Effect.t) target =
    match body, target with
    | Core (Up_to_one_target _ | Attach_self `Reconfigure), None -> bind `No_target None
    | _ -> bind (Effect.activation_target body) target
  ;;

  let to_action : recipient -> Action.Target.t = function
    | Player seat -> Player seat
    | Permanent id | Graveyard_card id -> Permanent id
    | Stack_item id -> Stack_item id
  ;;

  let rule t = t.rule
  let primary t = Option.map t.first ~f:to_action
  let with_secondary t rule target =
    { t with others = Some (rule, [ recipient rule target ]) }
  ;;

  let additional t =
    Option.value_map t.others ~default:[] ~f:(fun (_, others) -> List.map others ~f:to_action)
  ;;

  (* Do not let the suspension decoder bypass the recipient-domain checks.
     In particular the wire representation erases the permanent/graveyard distinction. *)
  let t_of_sexp sexp =
    let t = t_of_sexp sexp in
    let additional = Option.map t.others ~f:(fun (rule, _) -> rule, additional t) in
    let rebound = bind ?additional t.rule (primary t) in
    if not (equal t rebound) then invalid_arg "Incorrect target zone in suspended choice";
    rebound
  ;;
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
    ; stack_exit : Cr_object.stack_exit
    ; copy_card : bool
    }
  [@@deriving sexp]

  let spell (face : Face_def.selected) = function
    | Some (Alt_cost.Overload { body; _ }) -> Spell.Resolve (Untargeted_effect.body body)
    | Some
        ( Flashback _
        | Suspend _
        | Foretell _
        | Warp _
        | Disguise _
        | Free_if_commander
        | Without_paying_mana_cost
        | For_mana _
        | Bolas_citadel_life )
    | None -> face.spell
  ;;

  (* CR 700.2, 115.3. A mode's text is a distinct occurrence of the word target. In
     particular, two modes may target the same player. *)
  let mode_pair original selected =
    match original, selected with
    | Spell.Resolve (Core (Modal _)), Spell.Resolve (Core (Sequence [ first; second ]))
      when Effect.has_chosen_target (Core first) && Effect.has_chosen_target (Core second)
      -> Some (first, second)
    | _ -> None
  ;;

  let independent_modes t = mode_pair (spell t.face t.alt_cost) t.spell

  let announced_rule spell target =
    match spell, target with
    | Spell.Resolve (Core (Move_object (From_graveyard_up_to _))), None -> `No_target
    | _ -> Spell.target spell
  ;;

  let create ~obj_id ~from_zone ~face ~alt_cost ~additional_costs ~target =
    let spell = spell face alt_cost in
    let targets = Bound_targets.bind (announced_rule spell target) target in
    { obj_id
    ; from_zone
    ; face
    ; spell
    ; alt_cost
    ; additional_costs
    ; chosen_x = None
    ; targets
    ; stack_exit = Normal
    ; copy_card = false
    }
  ;;

  (* CR 601.2b–c. Resolve the mode before binding its targets. Copies inherit this announcement even if
     their targets subsequently change. *)
  let announce ?modes t ~target ~additional =
    let original = spell t.face t.alt_cost in
    let spell =
      match modes, t.spell with
      | None, spell -> spell
      | Some chosen, Resolve (Core (Modal { modes; min_choices; max_choices; _ })) ->
        let count = List.length chosen in
        if count < min_choices
           || count > max_choices
           || not (List.for_all chosen ~f:(List.mem modes ~equal:[%equal: string * Core_effect.t]))
        then invalid_arg "Invalid mode selection";
        Spell.Resolve (Core (Sequence (List.map chosen ~f:snd)))
      | Some _, _ -> invalid_arg "Modes require a modal spell"
    in
    let rule =
      match spell, target with
      | Resolve (Special Clever_concealment), Some _ ->
        `Permanent (Object_filter.And [ Controlled_by You; Not (Has_type Land) ])
      | _ ->
        (match mode_pair original spell with
         | None -> announced_rule spell target
         | Some (first, second) ->
           let second_rule = Effect.target (Core second) in
           (match additional with
            | Some (rule, [ _ ]) when Target_spec.equal rule second_rule -> ()
            | _ -> invalid_arg "Missing or invalid target for the second mode");
           Effect.target (Core first))
    in
    let targets = Bound_targets.bind ?additional rule target in
    { t with spell; targets }
  ;;

  let as_card_copy t = { t with copy_card = true }
  let with_stack_exit t stack_exit = { t with stack_exit }

  let requires_x t =
    t.face.printed.x_count > 0
    || Option.exists t.alt_cost ~f:(fun alt -> (Alt_cost.mana alt).x_count > 0)
    || List.exists t.additional_costs ~f:(function
      | Pay_x_life -> true
      | Offspring cost | Kicker cost -> cost.x_count > 0
      | Pay_life_or_discard _
      | Discard_card
      | Retrace_discard_land
      | Sacrifice_for_reduction _ -> false)
  ;;

  let choose_x t x =
    if (not (requires_x t)) || Option.is_some t.chosen_x || x < 0
    then invalid_arg "Invalid or duplicate X binding";
    { t with chosen_x = Some x }
  ;;

  (* A private plan decoded from a frame must obey the same X, mode and
     target constraints as a newly announced spell. *)
  let t_of_sexp sexp =
    let t = t_of_sexp sexp in
    let original = spell t.face t.alt_cost in
    let modes =
      if Spell.equal original t.spell
      then None
      else (
        match original, t.spell with
        | Resolve (Core (Modal { modes; _ })), Resolve (Core (Sequence bodies)) ->
          Some
            (List.map bodies ~f:(fun chosen ->
               List.find_exn modes ~f:(fun (_, body) -> Core_effect.equal body chosen)))
        | _ -> invalid_arg "Invalid spell in suspended cast")
    in
    let announced =
      let additional =
        Option.map t.targets.others ~f:(fun (rule, _) ->
          rule, Bound_targets.additional t.targets)
      in
      announce ?modes { t with spell = original }
        ~target:(Bound_targets.primary t.targets) ~additional
    in
    if not (Target_spec.equal (Bound_targets.rule announced.targets) (Bound_targets.rule t.targets))
    then invalid_arg "Incorrect target domain in suspended cast";
    match t.chosen_x with
    | None -> t
    | Some x -> choose_x { t with chosen_x = None } x
  ;;

  let mana_value t =
    let cost = t.face.printed in
    if cost.x_count > 0
    then Cr_mana_cost.mana_value ~x:(Option.value_exn t.chosen_x) cost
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
  ?(spell = Spell.Resolve (Core Nop))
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
  ?resolution_text
  ?(cost = Activation_cost.empty)
  ?(timing = Activated_ability_def.Instant_speed)
  ?(once_per_turn = false)
  ?(from_zone = Zone.Battlefield)
  ~label
  body
  : Activated_ability_def.t
  =
  { label; resolution_text; cost; timing; once_per_turn; from_zone; body }
;;

let turn_face_up mana =
  act ~label:"Turn face up" ~cost:{ Activation_cost.empty with mana } (Core Nop)
;;

let mc = Cr_mana_cost.make

let transforming
  ?(is_planeswalker = false)
  ?(is_legendary = true)
  ?(mana_cost = Card.Mana_cost.zero)
  ?(extra_keywords = [])
  ?(subtypes = [])
  ?(activated = [])
  ?(statics = [])
  ?(triggers = [])
  ?power
  ?toughness
  ~types
  name
  =
  let oracle : Card.Oracle_card.t =
    { name
    ; types
    ; power
    ; toughness
    ; mana_cost
    ; is_legendary
    ; oracle_text = ""
    ; color_identity = []
    ; keywords = []
    ; effect_spec = External
    }
  in
  Face_def.Transforming
    { oracle
    ; is_planeswalker
    ; extra_keywords
    ; subtypes
    ; mana_abilities = []
    ; activated
    ; statics
    ; triggers
    }
;;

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
          (Core (Draw (Controller, Const 1)))
      ]
;;

let surveil_land name b1 b2 =
  base_def
    ~coverage:Full
    name
    ~subtypes:[ Basic b1; Basic b2 ]
    ~land_etb:Always_tapped
    ~mana_abilities:[ Simple_colors [ Basic_land_type.color b1; Basic_land_type.color b2 ] ]
    ~triggers:
      [ trig ~label:(name ^ " surveil 1") (Trigger_event.enters Self) (Core (Look_at (Surveil 1))) ]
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
  act ~label:"Equip {0}" ~timing:Sorcery_speed (Core (Attach_self `Equip))
;;

let sacrifice_draw ~blood =
  act
    ~label:(if blood then "Discard a card and sacrifice Blood to draw" else "Sacrifice to draw a card")
    ~cost:
      { Activation_cost.empty with
        mana = mc ~generic:(if blood then 1 else 2) []
      ; tap_self = blood
      ; discard_card = blood
      ; sacrifice_self = true
      }
    (Core (Draw (Controller, Const 1)))
;;

let granted_activation (ability : Granted_ability.t) =
  let apply modification =
    Effect.Core
      (Apply_continuous { target = Matching Self; mods = [ modification ]; duration = Until_end_of_turn })
  in
  match ability with
  | Equip_zero -> Some free_equip
  | Switch_power_toughness -> Some (act ~label:"Switch power and toughness" (apply Switch_pt))
  | Untap_and_modify_pt { mana; power; toughness } ->
    let label = sprintf "%s, Untap: %+d/%+d" (Cr_mana_cost.to_string mana) power toughness in
    Some
      (act
         ~label
         ~cost:{ Activation_cost.empty with untap_self = true; mana }
         (apply (Modify_pt (Const power, Const toughness))))
  | Clue_draw -> Some (sacrifice_draw ~blood:false)
  | Tap_for_spells _
  | Tap_for_any_color
  | Sacrifice_for_any_color
  | Create_on_attack _
  | Must_be_blocked
  | Tap_for_mana _
  | Draw_on_damage_to_player _
  | Prevent_combat_damage_and_draw _ -> None
;;

let ping =
  act
    ~label:"Deal 1 damage"
    ~cost:{ Activation_cost.empty with tap_self = true }
    (Core (Deal_damage (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 1)))
;;

(* Short forms for repeated declarations. The registry stores the complete
   expressions, so compiled and built-in cards take the same path. *)
let resolves body : Spell.t = Resolve (Core body)

let grant ?(cond = Static_condition.Always) filter mods : Static_def.t =
  Continuous_grant { cond; filter; mods }
;;

let destroy ?(cant_regenerate = false) target : Core_effect.t =
  Move_object (Permanent (target, Destroy { cant_regenerate }))
;;

let counter ?unless_pay target : Core_effect.t = Counter_spell { target; unless_pay }

let this_turn target mods : Core_effect.t =
  Apply_continuous { target; mods; duration = Until_end_of_turn }
;;

let create_token ?(who = Recipient.Controller) ?(count = Quantity.Const 1) token : Core_effect.t =
  Create_token { who; tokens = `Batch [ token ]; count }
;;

let search_and_reveal ?(who = Recipient.Controller) ?(count = 1)
    ?(optional = false) ?(tapped = false) ?(shuffle = true) ~to_zone filter : Core_effect.t =
  Search_library { who; filter; to_zone; to_top = false; tapped; count; reveal = true; optional; shuffle; by_controller = false }
;;

(* CR 702.124j. The controller announces the player. That player decides
   whether to search, and can fail to find even after accepting. *)
let partner_with name =
  trig ~label:("Partner with " ^ name) (Trigger_event.enters Self)
    (Core (search_and_reveal ~who:(Target (`Player Any)) ~optional:true ~to_zone:Hand (Named name)))
;;

let move_matching ?(from_zone = `Battlefield) filter destination : Core_effect.t =
  Move_matching { from_zone; filter; destination }
;;

let damage_each ?players ?objects amount : Core_effect.t =
  Deal_damage_each { players; objects; amount }
;;

let untap target : Core_effect.t = Set_status { target; action = `Untap; up_to = None }

let add_counters ?(target = Recipient.Matching Self) kind count : Core_effect.t =
  Counters (On_permanents (target, kind), count)
;;


(* Named Commander lists use the same definitions in the table, simulator
   and replays. Keep shared cycles and repeated effects in one place. *)
let fetch_land name first second =
  base_def
    ~coverage:Full
    name
    ~activated:
      [ act
          ~label:
            (sprintf
               "Fetch %s or %s"
               (Basic_land_type.to_string first)
               (Basic_land_type.to_string second))
          ~cost:{ Activation_cost.empty with tap_self = true; pay_life = 1; sacrifice_self = true }
          (Core
             (search_and_reveal
                ~to_zone:Battlefield
                (And [ Has_type Land; Or [ Has_basic_land_type first; Has_basic_land_type second ] ])))
      ]
;;

let guild_deck_defs =
  let open Card.Color in
  let card = base_def ~coverage:Full in
  let creature
    ?extra_keywords
    ?triggers
    ?activated
    ?statics
    ?mana_abilities
    ?mana_cost_override
    name
    types
    =
    card
      name
      ?extra_keywords
      ?triggers
      ?activated
      ?statics
      ?mana_abilities
      ?mana_cost_override
      ~subtypes:(List.map types ~f:(fun t -> Subtype.Creature_type t))
  in
  let token ?(keywords = []) name colors size : Token_spec.t =
    { Token_spec.soldier_1_1_tapped with
      name = name ^ " Token"
    ; tapped = false
    ; colors
    ; keywords
    ; subtypes = String.split name ~on:' ' |> List.map ~f:(fun s -> Subtype.Creature_type s)
    ; power = Some size
    ; toughness = Some size
    }
  in
  let make count token : Core_effect.t = create_token ~count:(Const count) token in
  let soldiers n = make n (token "Soldier" [ W ] 1) in
  let goblins n = make n (token "Goblin" [ R ] 1) in
  let zombies n = make n (token "Zombie" [ B ] 2) in
  let saproling = make 1 (token "Saproling" [ G ] 1) in
  let pump power toughness : Core_effect.t =
    this_turn
      (Matching (And [ Has_type Creature; Controlled_by You ]))
      [ Modify_pt (Const power, Const toughness) ]
  in
  let lord ?(other_only = false) ?subtype ?(opp_only = false) power toughness keywords : Static_def.t =
    let filter =
      Object_filter.And
        ([ Object_filter.Has_type Creature; Controlled_by (if opp_only then Opponent else You) ]
         @ (if other_only then [ Object_filter.Not Self ] else [])
         @ Option.to_list (Option.map subtype ~f:(fun ty -> Object_filter.Has_subtype ty)))
    in
    let mods = List.map keywords ~f:(fun kw -> Static_mod.Add_keyword kw) in
    let mods =
      if Int.equal power 0 && Int.equal toughness 0
      then mods
      else Static_mod.Modify_pt (Const power, Const toughness) :: mods
    in
    grant filter mods
  in
  let haste = lord 0 0 [ Haste ] in
  let other_trample = lord ~other_only:true 0 0 [ Trample ] in
  let attack =
    trig
      ~label:"Battle cry"
      (Trigger_event.attacks ~attacker:Self ())
      (Core
         (this_turn
            (Matching (And [ Has_type Creature; Controlled_by You; Attacking; Not Self ]))
            [ Modify_pt (Const 1, Const 0) ]))
  in
  let destroy_all : Core_effect.t =
    move_matching (Has_type Creature) (Destroy { cant_regenerate = false })
  in
  let land_search : Core_effect.t =
    search_and_reveal ~tapped:true ~to_zone:Battlefield (And [ Has_type Land; Basic ])
  in
  let forest_search : Core_effect.t =
    search_and_reveal ~to_zone:Battlefield (And [ Has_type Land; Has_basic_land_type Forest ])
  in
  let sac_self ?(mana = Cr_mana_cost.zero) label eff =
    act ~label ~cost:{ Activation_cost.empty with mana; sacrifice_self = true } eff
  in
  let sac_creature ?(mana = Cr_mana_cost.zero) label eff =
    act ~label ~cost:{ Activation_cost.empty with mana; sacrifice_creatures = 1 } eff
  in
  let edict : Core_effect.t =
    Sacrifice_choice { who = Each Opponent; filter = Has_type Creature; count = Const 1 }
  in
  let cutthroat =
    trig
      ~label:"Each opponent loses 1, gain 1"
      (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You ]))
      (Core (Sequence [ Lose_life (Each Opponent, Const 1); Gain_life (Controller, Const 1) ]))
  in
  let firebreathing =
    act
      ~label:"{R}: +1/+0"
      ~cost:{ Activation_cost.empty with mana = mc [ R ] }
      (Core (this_turn (Matching Self) [ Modify_pt (Const 1, Const 0) ]))
  in
  [ (* Commanders *)
    base_def
      ~coverage:Full
      "Grand Arbiter Augustin IV"
      ~subtypes:[ Creature_type "Human"; Creature_type "Advisor" ]
      ~statics:
        [ Cost_modifier { filter = Has_color W; delta = Const (-1); applies_to = You }
        ; Cost_modifier { filter = Has_color U; delta = Const (-1); applies_to = You }
        ; Cost_modifier { filter = Any; delta = Const 1; applies_to = Opponent }
        ]
  ; base_def
      ~coverage:Full
      "Aurelia, the Warleader"
      ~subtypes:[ Creature_type "Angel" ]
      ~extra_keywords:[ Flying; Vigilance; Haste ]
      ~triggers:
        [ trig
            ~label:"Aurelia — untap and add a combat"
            (Trigger_event.attacks ~attacker:Self ~first_time:true ())
            (Core
               (Sequence [ untap (Matching (And [ Has_type Creature; Controlled_by You ])); Extra `Combat ]))
        ]
  ; base_def
      ~coverage:Full
      "Meren of Clan Nel Toth"
      ~subtypes:[ Creature_type "Human"; Creature_type "Shaman" ]
      ~triggers:
        [ trig
            ~label:"Meren — gain experience"
            (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You; Not Self ]))
            (Core (Counters (On_player (Controller, `Experience), Const 1)))
        ; trig
            ~label:"Meren — return a creature"
            (Trigger_event.Step_begins (End_step, You))
            (Core
               (If
                  { cond =
                      Graveyard_target_matches
                        (`Own_gy_permanent (Has_type Creature), Mana_value (Le, Experience_counters))
                  ; then_ =
                      Move_object
                        (Reanimate { target = `Own_gy_permanent (Has_type Creature); tapped = false })
                  ; else_ = Move_object (From_graveyard (`Own_gy_permanent (Has_type Creature), `Hand))
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Ruric Thar, the Unbowed"
      ~subtypes:[ Creature_type "Ogre"; Creature_type "Warrior" ]
      ~extra_keywords:[ Reach; Vigilance ]
      ~statics:[ Combat_requirement `Attack ]
      ~triggers:
        [ trig
            ~label:"Ruric Thar — 6 damage to caster"
            (Trigger_event.cast ~caster:Any (Not (Has_type Creature)))
            (Core (Deal_damage (Affected_player, Const 6)))
        ]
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
  ; signet_artifact "Boros Signet" R W (* Control, card advantage and interaction *)
  ; creature
      "Wall of Omens"
      [ "Wall" ]
      ~extra_keywords:[ Defender ]
      ~triggers:
        [ trig
            ~label:"Wall of Omens — draw"
            (Trigger_event.enters Self)
            (Core (Draw (Controller, Const 1)))
        ]
  ; card
      "Rhystic Study"
      ~triggers:
        [ trig
            ~label:"Rhystic Study"
            ~optional_payment:(Affected_player_may_pay_to_prevent 1)
            (Trigger_event.cast ~caster:Opponent Any)
            (Core (May (Draw (Controller, Const 1))))
        ]
  ; card
      "Sphinx's Revelation"
      ~mana_cost_override:(mc ~x_count:1 [ W; U; U ])
      ~spell:(resolves (Sequence [ Gain_life (Controller, X); Draw (Controller, X) ]))
  ; card
      "Dovin's Veto"
      ~statics:[ Cant_be_countered Self ]
      ~spell:(resolves (counter (`Spell (Object_filter.Not (Has_type Creature)))))
  ; card
      "Absorb"
      ~spell:(resolves (Sequence [ counter (`Spell Object_filter.Any); Gain_life (Controller, Const 3) ]))
  ; card "Supreme Verdict" ~statics:[ Cant_be_countered Self ] ~spell:(resolves destroy_all)
  ; creature
      "Windborn Muse"
      [ "Spirit" ]
      ~extra_keywords:[ Flying ]
      ~statics:[ Attack_tax { amount = Const 2; planeswalkers = false } ]
  ; creature
      "Cloudblazer"
      [ "Human"; "Scout" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Cloudblazer"
            (Trigger_event.enters Self)
            (Core (Sequence [ Gain_life (Controller, Const 2); Draw (Controller, Const 2) ]))
        ]
  ; creature
      "Azorius Skyguard"
      [ "Human"; "Knight" ]
      ~extra_keywords:[ Flying; First_strike ]
      ~statics:[ lord ~opp_only:true (-1) 0 [] ]
  ; creature
      "Drogskol Reaver"
      [ "Spirit" ]
      ~extra_keywords:[ Flying; Double_strike; Lifelink ]
      ~triggers:
        [ trig
            ~label:"Drogskol Reaver — draw"
            (Trigger_event.Life_change (You, `Gain))
            (Core (Draw (Controller, Const 1)))
        ]
    (* Combat, tokens and anthems *)
  ; card
      "Skullclamp"
      ~subtypes:[ Equipment ]
      ~statics:[ grant Attached_to_source [ Modify_pt (Const 1, Const (-1)) ] ]
      ~activated:
        [ act
            ~label:"Equip {1}"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [] }
            ~timing:Sorcery_speed
            (Core (Attach_self `Equip))
        ]
      ~triggers:
        [ trig
            ~label:"Skullclamp — draw two"
            (Trigger_event.Dies (And [ Has_type Creature; Attached_to_source ]))
            (Core (Draw (Controller, Const 2)))
        ]
  ; creature
      "Welcoming Vampire"
      [ "Vampire" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Welcoming Vampire — draw"
            ~once_per_turn:true
            (Trigger_event.enters
               ~controller:You
               (And [ Has_type Creature; Not Self; Power (Le, Const 2) ]))
            (Core (Draw (Controller, Const 1)))
        ]
  ; creature
      "Aurelia, the Law Above"
      [ "Angel" ]
      ~extra_keywords:[ Flying; Vigilance; Haste ]
      ~triggers:
        [ trig
            ~label:"Aurelia — draw"
            (Trigger_event.attacks ~minimum:3 ())
            (Core (Draw (Controller, Const 1)))
        ; trig
            ~label:"Aurelia — damage and gain life"
            (Trigger_event.attacks ~minimum:5 ())
            (Core
               (Sequence
                  [ damage_each ~players:(Each Opponent) (Const 3); Gain_life (Controller, Const 3) ]))
        ]
  ; card
      "Rip Apart"
      ~spell:
        (resolves
           (Modal
              { presentation = `Printed
              ; header = "Rip Apart"
              ; min_choices = 1
              ; max_choices = 1
              ; modes =
                  [ ( "Deal 3 damage"
                    , Deal_damage (Target (`Damageable_permanent Object_filter.Any), Const 3) )
                  ; ( "Destroy an artifact or enchantment"
                    , destroy (`Permanent (Object_filter.Or [ Has_type Artifact; Has_type Enchantment ]))
                    )
                  ]
              }))
  ; card
      "Hour of Reckoning"
      ~extra_keywords:[ Convoke ]
      ~spell:
        (resolves
           (move_matching (And [ Has_type Creature; Not Token ]) (Destroy { cant_regenerate = false })))
  ; card "Raise the Alarm" ~spell:(resolves (soldiers 2))
  ; creature
      "Resolute Reinforcements"
      [ "Human"; "Soldier" ]
      ~extra_keywords:[ Flash ]
      ~triggers:[ trig ~label:"Create a Soldier" (Trigger_event.enters Self) (Core (soldiers 1)) ]
  ; creature
      "Goblin Instigator"
      [ "Goblin"; "Rogue" ]
      ~triggers:[ trig ~label:"Create a Goblin" (Trigger_event.enters Self) (Core (goblins 1)) ]
  ; card "Dragon Fodder" ~spell:(resolves (goblins 2))
  ; card "Krenko's Command" ~spell:(resolves (goblins 2))
  ; card "Hordeling Outburst" ~spell:(resolves (goblins 3))
  ; card "Captain's Call" ~spell:(resolves (soldiers 3))
  ; card
      "Heroic Reinforcements"
      ~spell:
        (resolves
           (Sequence
              [ soldiers 2
              ; pump 1 1
              ; this_turn (Matching (And [ Has_type Creature; Controlled_by You ])) [ Add_keyword Haste ]
              ]))
  ; creature
      "Captain of the Watch"
      [ "Human"; "Soldier" ]
      ~extra_keywords:[ Vigilance ]
      ~statics:[ lord ~other_only:true ~subtype:(Creature_type "Soldier") 1 1 [ Vigilance ] ]
      ~triggers:[ trig ~label:"Create three Soldiers" (Trigger_event.enters Self) (Core (soldiers 3)) ]
  ; card
      "Secure the Wastes"
      ~mana_cost_override:(mc ~x_count:1 [ W ])
      ~spell:(resolves (create_token ~count:X (token "Warrior" [ W ] 1)))
  ; creature
      "Swiftblade Vindicator"
      [ "Human"; "Soldier" ]
      ~extra_keywords:[ Double_strike; Vigilance; Trample ]
  ; creature "Boros Swiftblade" [ "Human"; "Soldier" ] ~extra_keywords:[ Double_strike ]
  ; creature "Accorder Paladin" [ "Human"; "Knight" ] ~triggers:[ attack ]
  ; creature "Goblin Wardriver" [ "Goblin"; "Warrior" ] ~triggers:[ attack ]
  ; creature "Honored Crop-Captain" [ "Human"; "Warrior" ] ~triggers:[ attack ]
  ; creature
      "Tajic, Blade of the Legion"
      [ "Human"; "Soldier" ]
      ~extra_keywords:[ Indestructible ]
      ~triggers:
        [ trig
            ~label:"Tajic — battalion"
            (Trigger_event.attacks ~attacker:Self ~minimum:3 ())
            (Core (this_turn (Matching Self) [ Modify_pt (Const 5, Const 5) ]))
        ]
  ; creature
      "Goldnight Commander"
      [ "Human"; "Cleric"; "Soldier" ]
      ~triggers:
        [ trig
            ~label:"Goldnight Commander"
            (Trigger_event.enters ~controller:You (And [ Has_type Creature; Not Self ]))
            (Core (pump 1 1))
        ]
  ; card
      "Impact Tremors"
      ~triggers:
        [ trig
            ~label:"Impact Tremors"
            (Trigger_event.enters ~controller:You (Has_type Creature))
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; creature
      "Witty Roastmaster"
      [ "Devil"; "Citizen" ]
      ~triggers:
        [ trig
            ~label:"Witty Roastmaster"
            (Trigger_event.enters ~controller:You (And [ Has_type Creature; Not Self ]))
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; card
      "Warleader's Call"
      ~statics:[ lord 1 1 [] ]
      ~triggers:
        [ trig
            ~label:"Warleader's Call"
            (Trigger_event.enters ~controller:You (Has_type Creature))
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; card "Glorious Anthem" ~statics:[ lord 1 1 [] ]
  ; card "Fervor" ~statics:[ haste ]
  ; card "Rally the Peasants" ~alt_costs:[ Flashback (mc ~generic:2 [ R ]) ] ~spell:(resolves (pump 2 0))
  ; card "True Conviction" ~statics:[ lord 0 0 [ Double_strike; Lifelink ] ]
  ; card
      "Assemble the Legion"
      ~triggers:
        [ trig
            ~label:"Assemble the Legion"
            (Trigger_event.Step_begins (Upkeep, You))
            (Core
               (Sequence
                  [ add_counters (Generic "Muster") (Const 1)
                  ; create_token
                      ~count:(Source_counters (Generic "Muster"))
                      { Token_spec.soldier_1_1_tapped with
                        tapped = false
                      ; colors = [ R; W ]
                      ; keywords = [ Haste ]
                      }
                  ]))
        ]
  ; card
      "Cathars' Crusade"
      ~triggers:
        [ trig
            ~label:"Cathars' Crusade"
            (Trigger_event.enters ~controller:You (Has_type Creature))
            (Core
               (add_counters
                  ~target:(Matching (And [ Has_type Creature; Controlled_by You ]))
                  Plus_one
                  (Const 1)))
        ]
  ; card
      "Make a Stand"
      ~spell:
        (resolves
           (Sequence
              [ pump 1 0
              ; this_turn
                  (Matching (And [ Has_type Creature; Controlled_by You ]))
                  [ Add_keyword Indestructible ]
              ]))
    (* Ramp, landfall and card draw *)
  ; creature
      "Solemn Simulacrum"
      [ "Golem" ]
      ~triggers:
        [ trig
            ~label:"Solemn Simulacrum — find a basic"
            (Trigger_event.enters Self)
            (Core (May land_search))
        ; trig
            ~label:"Solemn Simulacrum — draw"
            (Trigger_event.Dies Self)
            (Core (May (Draw (Controller, Const 1))))
        ]
  ; creature "Birds of Paradise" [ "Bird" ] ~extra_keywords:[ Flying ] ~mana_abilities:[ Any_color ]
  ; creature "Llanowar Elves" [ "Elf"; "Druid" ] ~mana_abilities:[ Simple_colors [ G ] ]
  ; creature "Elvish Mystic" [ "Elf"; "Druid" ] ~mana_abilities:[ Simple_colors [ G ] ]
  ; creature "Fyndhorn Elves" [ "Elf"; "Druid" ] ~mana_abilities:[ Simple_colors [ G ] ]
  ; creature
      "Llanowar Tribe"
      [ "Elf"; "Druid" ]
      ~mana_abilities:
        [ Colored_amount
            { colors = [ G ]; amount = 3; any_color = false; life_cost = 0; sacrifice_self = false }
        ]
  ; creature
      "Skull Prophet"
      [ "Human"; "Druid" ]
      ~mana_abilities:[ Simple_colors [ B; G ] ]
      ~activated:
        [ act
            ~label:"Mill two"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core (Mill (Controller, Const 2)))
        ]
  ; creature
      "Zhur-Taa Druid"
      [ "Human"; "Druid" ]
      ~mana_abilities:[ Simple_colors [ G ] ]
      ~triggers:
        [ trig
            ~label:"Zhur-Taa Druid"
            (Trigger_event.Tap_change (`For_mana, Self))
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; creature
      "Sakura-Tribe Elder"
      [ "Snake"; "Shaman" ]
      ~activated:[ sac_self "Find a basic land" (Core land_search) ]
  ; creature
      "Dawntreader Elk"
      [ "Elk" ]
      ~activated:[ sac_self ~mana:(mc [ G ]) "Find a basic land" (Core land_search) ]
  ; creature
      "Wood Elves"
      [ "Elf"; "Scout" ]
      ~triggers:
        [ trig ~label:"Wood Elves — find a Forest" (Trigger_event.enters Self) (Core forest_search) ]
  ; creature
      "Farhaven Elf"
      [ "Elf"; "Druid" ]
      ~triggers:
        [ trig ~label:"Farhaven Elf — find a basic" (Trigger_event.enters Self) (Core (May land_search)) ]
  ; creature
      "Llanowar Visionary"
      [ "Elf"; "Druid" ]
      ~mana_abilities:[ Simple_colors [ G ] ]
      ~triggers:
        [ trig
            ~label:"Llanowar Visionary — draw"
            (Trigger_event.enters Self)
            (Core (Draw (Controller, Const 1)))
        ]
  ; card "Nature's Lore" ~spell:(resolves forest_search)
  ; card "Three Visits" ~spell:(resolves forest_search)
  ; card
      "Skyshroud Claim"
      ~spell:
        (resolves
           (search_and_reveal
              ~count:2
              ~to_zone:Battlefield
              (And [ Has_type Land; Has_basic_land_type Forest ])))
  ; creature
      "Elvish Visionary"
      [ "Elf"; "Shaman" ]
      ~triggers:
        [ trig
            ~label:"Elvish Visionary — draw"
            (Trigger_event.enters Self)
            (Core (Draw (Controller, Const 1)))
        ]
  ; creature
      "Wall of Blossoms"
      [ "Plant"; "Wall" ]
      ~extra_keywords:[ Defender ]
      ~triggers:
        [ trig
            ~label:"Wall of Blossoms — draw"
            (Trigger_event.enters Self)
            (Core (Draw (Controller, Const 1)))
        ]
  ; card "Harmonize" ~spell:(resolves (Draw (Controller, Const 3)))
  ; creature
      "Beast Whisperer"
      [ "Elf"; "Druid" ]
      ~triggers:
        [ trig
            ~label:"Beast Whisperer — draw"
            (Trigger_event.cast (Has_type Creature))
            (Core (Draw (Controller, Const 1)))
        ]
  ; creature
      "Primordial Sage"
      [ "Spirit" ]
      ~triggers:
        [ trig
            ~label:"Primordial Sage — draw"
            (Trigger_event.cast (Has_type Creature))
            (Core (May (Draw (Controller, Const 1))))
        ]
  ; creature
      "Soul of the Harvest"
      [ "Elemental" ]
      ~extra_keywords:[ Trample ]
      ~triggers:
        [ trig
            ~label:"Soul of the Harvest"
            (Trigger_event.enters ~controller:You (And [ Has_type Creature; Not Self; Not Token ]))
            (Core (May (Draw (Controller, Const 1))))
        ]
  ; creature
      "Garruk's Packleader"
      [ "Beast" ]
      ~triggers:
        [ trig
            ~label:"Garruk's Packleader"
            (Trigger_event.enters
               ~controller:You
               (And [ Has_type Creature; Not Self; Power (Ge, Const 3) ]))
            (Core (May (Draw (Controller, Const 1))))
        ]
  ; card
      "Elemental Bond"
      ~triggers:
        [ trig
            ~label:"Elemental Bond"
            (Trigger_event.enters ~controller:You (And [ Has_type Creature; Power (Ge, Const 3) ]))
            (Core (Draw (Controller, Const 1)))
        ]
  ; card
      "Garruk's Uprising"
      ~statics:[ lord 0 0 [ Trample ] ]
      ~triggers:
        [ trig
            ~label:"Garruk's Uprising — enter"
            ~condition:Controller_controls_power_four_or_more
            (Trigger_event.enters Self)
            (Core (Draw (Controller, Const 1)))
        ; trig
            ~label:"Garruk's Uprising — draw"
            (Trigger_event.enters ~controller:You (And [ Has_type Creature; Power (Ge, Const 4) ]))
            (Core (Draw (Controller, Const 1)))
        ]
  ; creature
      "Rampaging Baloths"
      [ "Beast" ]
      ~extra_keywords:[ Trample ]
      ~triggers:
        [ trig
            ~label:"Rampaging Baloths — landfall"
            (Trigger_event.enters ~controller:You (Has_type Land))
            (Core (make 1 (token "Beast" [ G ] 4)))
        ]
    (* Sacrifice, death triggers and graveyard recursion *)
  ; creature
      "Viscera Seer"
      [ "Vampire"; "Wizard" ]
      ~activated:[ sac_creature "Scry 1" (Core (Look_at (Scry 1))) ]
  ; creature
      "Carrion Feeder"
      [ "Zombie" ]
      ~statics:[ grant Self [ Cant_block ] ]
      ~activated:[ sac_creature "Add a +1/+1 counter" (Core (add_counters Plus_one (Const 1))) ]
  ; creature
      "Bloodthrone Vampire"
      [ "Vampire" ]
      ~activated:
        [ sac_creature
            "Bloodthrone Vampire gets +2/+2"
            (Core (this_turn (Matching Self) [ Modify_pt (Const 2, Const 2) ]))
        ]
  ; card
      "Vampiric Rites"
      ~activated:
        [ sac_creature
            ~mana:(mc ~generic:1 [ B ])
            "Gain 1 life, draw"
            (Core (Sequence [ Gain_life (Controller, Const 1); Draw (Controller, Const 1) ]))
        ]
  ; card
      "Attrition"
      ~activated:
        [ sac_creature
            ~mana:(mc [ B ])
            "Destroy a nonblack creature"
            (Core (destroy (`Creature (Object_filter.Not (Has_color B)))))
        ]
  ; creature
      "Spore Frog"
      [ "Frog" ]
      ~activated:[ sac_self "Prevent combat damage" (Core (Prevent `All_combat)) ]
  ; creature
      "Blood Artist"
      [ "Vampire" ]
      ~triggers:
        [ trig
            ~label:"Blood Artist"
            (Trigger_event.Dies (Has_type Creature))
            (Core
               (Sequence
                  [ Lose_life (Target (`Player Player_rel.Any), Const 1)
                  ; Gain_life (Controller, Const 1)
                  ]))
        ]
  ; creature "Zulaport Cutthroat" [ "Human"; "Rogue"; "Ally" ] ~triggers:[ cutthroat ]
  ; card
      "Bastion of Remembrance"
      ~triggers:
        [ trig
            ~label:"Create a Human Soldier"
            (Trigger_event.enters Self)
            (Core (make 1 (token "Human Soldier" [ W ] 1)))
        ; cutthroat
        ]
  ; creature
      "Poison-Tip Archer"
      [ "Elf"; "Archer" ]
      ~extra_keywords:[ Reach; Deathtouch ]
      ~triggers:
        [ trig
            ~label:"Poison-Tip Archer"
            (Trigger_event.Dies (And [ Has_type Creature; Not Self ]))
            (Core (Lose_life (Each Opponent, Const 1)))
        ]
  ; creature
      "Kokusho, the Evening Star"
      [ "Dragon"; "Spirit" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Kokusho"
            (Trigger_event.Dies Self)
            (Core
               (Sequence [ Lose_life (Each Opponent, Const 5); Gain_life (Controller, Previous_count) ]))
        ]
  ; card
      "Phyrexian Arena"
      ~triggers:
        [ trig
            ~label:"Phyrexian Arena"
            (Trigger_event.Step_begins (Upkeep, You))
            (Core (Sequence [ Draw (Controller, Const 1); Lose_life (Controller, Const 1) ]))
        ]
  ; card
      "Moldervine Reclamation"
      ~triggers:
        [ trig
            ~label:"Moldervine Reclamation"
            (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You ]))
            (Core (Sequence [ Gain_life (Controller, Const 1); Draw (Controller, Const 1) ]))
        ]
  ; card
      "Golgari Germination"
      ~triggers:
        [ trig
            ~label:"Golgari Germination"
            (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You; Not Token ]))
            (Core saproling)
        ]
  ; creature
      "Deathbloom Thallid"
      [ "Fungus" ]
      ~triggers:[ trig ~label:"Create a Saproling" (Trigger_event.Dies Self) (Core saproling) ]
  ; creature
      "Doomed Dissenter"
      [ "Human" ]
      ~triggers:[ trig ~label:"Create a Zombie" (Trigger_event.Dies Self) (Core (zombies 1)) ]
  ; creature
      "Feral Prowler"
      [ "Cat" ]
      ~triggers:
        [ trig ~label:"Feral Prowler — draw" (Trigger_event.Dies Self) (Core (Draw (Controller, Const 1)))
        ]
  ; creature
      "Stitcher's Supplier"
      [ "Zombie" ]
      ~triggers:
        [ trig
            ~label:"Stitcher's Supplier — enter"
            (Trigger_event.enters Self)
            (Core (Mill (Controller, Const 3)))
        ; trig
            ~label:"Stitcher's Supplier — die"
            (Trigger_event.Dies Self)
            (Core (Mill (Controller, Const 3)))
        ]
  ; creature
      "Mire Triton"
      [ "Zombie"; "Merfolk" ]
      ~extra_keywords:[ Deathtouch ]
      ~triggers:
        [ trig
            ~label:"Mire Triton"
            (Trigger_event.enters Self)
            (Core (Sequence [ Mill (Controller, Const 2); Gain_life (Controller, Const 2) ]))
        ]
  ; creature
      "Grave Titan"
      [ "Giant" ]
      ~extra_keywords:[ Deathtouch ]
      ~triggers:
        [ trig ~label:"Grave Titan — enter" (Trigger_event.enters Self) (Core (zombies 2))
        ; trig ~label:"Grave Titan — attack" (Trigger_event.attacks ~attacker:Self ()) (Core (zombies 2))
        ]
  ; creature
      "Fleshbag Marauder"
      [ "Zombie"; "Warrior" ]
      ~triggers:
        [ trig
            ~label:"Fleshbag Marauder"
            (Trigger_event.enters Self)
            (Core (Sacrifice_choice { who = Each Any; filter = Has_type Creature; count = Const 1 }))
        ]
  ; creature
      "Merciless Executioner"
      [ "Orc"; "Warrior" ]
      ~triggers:
        [ trig
            ~label:"Merciless Executioner"
            (Trigger_event.enters Self)
            (Core (Sacrifice_choice { who = Each Any; filter = Has_type Creature; count = Const 1 }))
        ]
  ; card
      "Grave Pact"
      ~triggers:
        [ trig
            ~label:"Grave Pact"
            (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You ]))
            (Core edict)
        ]
  ; card
      "Dictate of Erebos"
      ~extra_keywords:[ Flash ]
      ~triggers:
        [ trig
            ~label:"Dictate of Erebos"
            (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You ]))
            (Core edict)
        ]
  ; creature
      "Butcher of Malakir"
      [ "Vampire"; "Warrior" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Butcher of Malakir"
            (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You ]))
            (Core edict)
        ]
  ; card
      "Regrowth"
      ~spell:(resolves (Move_object (From_graveyard (`Own_gy_card Object_filter.Any, `Hand))))
  ; creature
      "Eternal Witness"
      [ "Human"; "Shaman" ]
      ~triggers:
        [ trig
            ~label:"Eternal Witness"
            (Trigger_event.enters Self)
            (Core (May (Move_object (From_graveyard (`Own_gy_card Object_filter.Any, `Hand)))))
        ]
  ; creature
      "Gravedigger"
      [ "Zombie" ]
      ~triggers:
        [ trig
            ~label:"Gravedigger"
            (Trigger_event.enters Self)
            (Core
               (May
                  (Move_object
                     (From_graveyard (`Own_gy_permanent (Object_filter.Has_type Creature), `Hand)))))
        ]
  ; card
      "Reanimate"
      ~spell:
        (resolves
           (Sequence
              [ Move_object
                  (Reanimate { target = `Gy_permanent (Object_filter.Has_type Creature); tapped = false })
              ; Lose_life (Controller, Previous_mana_value)
              ]))
    (* Removal and protection *)
  ; card
      "Lightning Bolt"
      ~spell:(resolves (Deal_damage (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 3)))
  ; card
      "Beast Within"
      ~spell:
        (resolves
           (Sequence
              [ destroy (`Permanent Object_filter.Any)
              ; create_token ~who:Previous_controller (token "Beast" [ G ] 3)
              ]))
  ; card
      "Putrefy"
      ~spell:
        (resolves
           (destroy
              ~cant_regenerate:true
              (`Permanent (Object_filter.Or [ Has_type Artifact; Has_type Creature ]))))
  ; card "Deathsprout" ~spell:(resolves (Sequence [ destroy (`Creature Object_filter.Any); land_search ]))
  ; card
      "Blasphemous Act"
      ~statics:
        [ Cost_modifier
            { filter = Self; delta = Scale (-1, Count_objects (Has_type Creature)); applies_to = You }
        ]
      ~spell:(resolves (damage_each ~objects:(Has_type Creature) (Const 13)))
  ; card
      "Heroic Intervention"
      ~spell:
        (resolves
           (this_turn (Matching (Controlled_by You)) [ Add_keyword Hexproof; Add_keyword Indestructible ]))
  ; creature
      "Caustic Caterpillar"
      [ "Insect" ]
      ~activated:
        [ sac_self
            ~mana:(mc ~generic:1 [ G ])
            "Destroy an artifact or enchantment"
            (Core (destroy (`Permanent (Object_filter.Or [ Has_type Artifact; Has_type Enchantment ]))))
        ]
  ; creature
      "Thrashing Brontodon"
      [ "Dinosaur" ]
      ~activated:
        [ sac_self
            ~mana:(mc ~generic:1 [])
            "Destroy an artifact or enchantment"
            (Core (destroy (`Permanent (Object_filter.Or [ Has_type Artifact; Has_type Enchantment ]))))
        ]
  ; creature
      "Reclamation Sage"
      [ "Elf"; "Shaman" ]
      ~triggers:
        [ trig
            ~label:"Reclamation Sage"
            (Trigger_event.enters Self)
            (Core
               (May (destroy (`Permanent (Object_filter.Or [ Has_type Artifact; Has_type Enchantment ])))))
        ]
  ; creature
      "Ravenous Chupacabra"
      [ "Beast"; "Horror" ]
      ~triggers:
        [ trig
            ~label:"Ravenous Chupacabra"
            (Trigger_event.enters Self)
            (Core (destroy (`Creature (Object_filter.Controlled_by Opponent))))
        ]
  ; creature
      "Flametongue Kavu"
      [ "Kavu" ]
      ~triggers:
        [ trig
            ~label:"Flametongue Kavu"
            (Trigger_event.enters Self)
            (Core (Deal_damage (Target (`Creature Object_filter.Any), Const 4)))
        ]
  ; creature
      "Tyrant of Kher Ridges"
      [ "Dragon" ]
      ~extra_keywords:[ Flying ]
      ~activated:[ firebreathing ]
      ~triggers:
        [ trig
            ~label:"Tyrant of Kher Ridges"
            (Trigger_event.enters Self)
            (Core (Deal_damage (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 4)))
        ]
    (* Large creatures, combat and finishers *)
  ; creature "Shivan Dragon" [ "Dragon" ] ~extra_keywords:[ Flying ] ~activated:[ firebreathing ]
  ; creature
      "Raging Regisaur"
      [ "Dinosaur" ]
      ~triggers:
        [ trig
            ~label:"Raging Regisaur"
            (Trigger_event.attacks ~attacker:Self ())
            (Core (Deal_damage (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 1)))
        ]
  ; creature
      "Burning-Tree Emissary"
      [ "Human"; "Shaman" ]
      ~mana_cost_override:(mc ~hybrid:[ R, G; R, G ] [])
      ~triggers:
        [ trig
            ~label:"Burning-Tree Emissary"
            (Trigger_event.enters Self)
            (Core
               (Sequence
                  [ Add_mana { mana = Fixed (Color R); amount = Const 1; retention = Until_step_end }
                  ; Add_mana { mana = Fixed (Color G); amount = Const 1; retention = Until_step_end }
                  ]))
        ]
  ; creature
      "Rumbling Slum"
      [ "Elemental" ]
      ~triggers:
        [ trig
            ~label:"Rumbling Slum"
            (Trigger_event.Step_begins (Upkeep, You))
            (Core (damage_each ~players:(Each Any) (Const 1)))
        ]
  ; creature "Tuktuk Rubblefort" [ "Wall" ] ~extra_keywords:[ Defender; Reach ] ~statics:[ haste ]
  ; card
      "Fires of Yavimaya"
      ~statics:[ haste ]
      ~activated:
        [ sac_self
            "Give +2/+2"
            (Core (this_turn (Target (`Creature Object_filter.Any)) [ Modify_pt (Const 2, Const 2) ]))
        ]
  ; creature "Garruk's Companion" [ "Beast" ] ~extra_keywords:[ Trample ]
  ; creature "Colossal Dreadmaw" [ "Dinosaur" ] ~extra_keywords:[ Trample ]
  ; creature
      "Giant Solifuge"
      [ "Insect" ]
      ~mana_cost_override:(mc ~generic:2 ~hybrid:[ R, G; R, G ] [])
      ~extra_keywords:[ Trample; Haste; Shroud ]
  ; creature "Plated Crusher" [ "Beast" ] ~extra_keywords:[ Trample; Hexproof ]
  ; creature
      "Khenra Charioteer"
      [ "Jackal"; "Warrior" ]
      ~extra_keywords:[ Trample ]
      ~statics:[ other_trample ]
  ; creature "Aggressive Mammoth" [ "Elephant" ] ~extra_keywords:[ Trample ] ~statics:[ other_trample ]
  ; creature
      "Pelakka Wurm"
      [ "Wurm" ]
      ~extra_keywords:[ Trample ]
      ~triggers:
        [ trig
            ~label:"Pelakka Wurm — gain life"
            (Trigger_event.enters Self)
            (Core (Gain_life (Controller, Const 7)))
        ; trig ~label:"Pelakka Wurm — draw" (Trigger_event.Dies Self) (Core (Draw (Controller, Const 1)))
        ]
  ; creature
      "Prowling Serpopard"
      [ "Cat"; "Snake" ]
      ~statics:
        [ Cant_be_countered Self; Cant_be_countered (And [ Controlled_by You; Has_type Creature ]) ]
  ; creature
      "Spellbreaker Behemoth"
      [ "Beast" ]
      ~statics:
        [ Cant_be_countered Self
        ; Cant_be_countered (And [ Controlled_by You; Has_type Creature; Power (Ge, Const 5) ])
        ]
  ; creature
      "Carnage Tyrant"
      [ "Dinosaur" ]
      ~extra_keywords:[ Trample; Hexproof ]
      ~statics:[ Cant_be_countered Self ]
  ; creature "Terra Stomper" [ "Beast" ] ~extra_keywords:[ Trample ] ~statics:[ Cant_be_countered Self ]
  ; creature
      "Ghalta, Primal Hunger"
      [ "Elder"; "Dinosaur" ]
      ~extra_keywords:[ Trample ]
      ~statics:
        [ Cost_modifier
            { filter = Self
            ; delta = Scale (-1, Max (Const 0, Sum_power (And [ Has_type Creature; Controlled_by You ])))
            ; applies_to = You
            }
        ]
  ; creature
      "Ghalta, Stampede Tyrant"
      [ "Elder"; "Dinosaur" ]
      ~extra_keywords:[ Trample ]
      ~triggers:
        [ trig
            ~label:"Ghalta — put creatures onto the battlefield"
            (Trigger_event.enters Self)
            (Core
               (Choose_cards
                  { who = Controller
                  ; decline = None
                  ; from_zone = `Hand
                  ; filter = Has_type Creature
                  ; min = 0
                  ; max = None
                  ; destination = `Battlefield
                  ; prompt = "Put any number of creatures onto the battlefield"
                  }))
        ]
  ; creature
      "Goreclaw, Terror of Qal Sisma"
      [ "Bear" ]
      ~statics:
        [ Cost_modifier
            { filter = And [ Has_type Creature; Power (Ge, Const 4) ]
            ; delta = Const (-2)
            ; applies_to = You
            }
        ]
      ~triggers:
        [ trig
            ~label:"Goreclaw"
            (Trigger_event.attacks ~attacker:Self ())
            (Core
               (this_turn
                  (Matching (And [ Has_type Creature; Controlled_by You; Power (Ge, Const 4) ]))
                  [ Modify_pt (Const 1, Const 1); Add_keyword Trample ]))
        ]
  ; card
      "Overrun"
      ~spell:
        (resolves
           (Sequence
              [ pump 3 3
              ; this_turn
                  (Matching (And [ Has_type Creature; Controlled_by You ]))
                  [ Add_keyword Trample ]
              ]))
  ; card
      "Overwhelming Stampede"
      ~spell:
        (resolves
           (this_turn
              (Matching (And [ Has_type Creature; Controlled_by You ]))
              [ Modify_pt
                  ( Greatest_power (And [ Has_type Creature; Controlled_by You ])
                  , Greatest_power (And [ Has_type Creature; Controlled_by You ]) )
              ; Add_keyword Trample
              ]))
  ; creature
      "Pathbreaker Ibex"
      [ "Goat" ]
      ~triggers:
        [ trig
            ~label:"Pathbreaker Ibex"
            (Trigger_event.attacks ~attacker:Self ())
            (Core
               (this_turn
                  (Matching (And [ Has_type Creature; Controlled_by You ]))
                  [ Modify_pt
                      ( Greatest_power (And [ Has_type Creature; Controlled_by You ])
                      , Greatest_power (And [ Has_type Creature; Controlled_by You ]) )
                  ; Add_keyword Trample
                  ]))
        ]
  ; creature
      "Craterhoof Behemoth"
      [ "Beast" ]
      ~extra_keywords:[ Haste ]
      ~triggers:
        [ trig
            ~label:"Craterhoof Behemoth"
            (Trigger_event.enters Self)
            (Core
               (this_turn
                  (Matching (And [ Has_type Creature; Controlled_by You ]))
                  [ Modify_pt
                      ( Count_objects (And [ Has_type Creature; Controlled_by You ])
                      , Count_objects (And [ Has_type Creature; Controlled_by You ]) )
                  ; Add_keyword Trample
                  ]))
        ]
  ; creature
      "End-Raze Forerunners"
      [ "Boar" ]
      ~extra_keywords:[ Vigilance; Trample; Haste ]
      ~triggers:
        [ trig
            ~label:"End-Raze Forerunners"
            (Trigger_event.enters Self)
            (Core
               (this_turn
                  (Matching (And [ Has_type Creature; Controlled_by You; Not Self ]))
                  [ Modify_pt (Const 2, Const 2); Add_keyword Vigilance; Add_keyword Trample ]))
        ]
  ]
;;

(* Clues, Foods and their supporting cards. An investigation is a separate
   creation event, even when one instruction investigates several times. *)
let investigation_defs =
  let open Card.Color in
  let card = base_def ~coverage:Full in
  let creature
    ?faces
    ?extra_keywords
    ?triggers
    ?activated
    ?statics
    ?mana_abilities
    ?mana_cost_override
    name
    types
    =
    card
      name
      ?faces
      ?extra_keywords
      ?triggers
      ?activated
      ?statics
      ?mana_abilities
      ?mana_cost_override
      ~subtypes:(List.map types ~f:(fun s -> Subtype.Creature_type s))
  in
  let token ?(abilities = []) name colors power toughness : Token_spec.t =
    { Token_spec.bird_2_2 with
      name = name ^ " Token"
    ; subtypes =
        List.map (String.split name ~on:' ') ~f:(fun s -> Subtype.Creature_type s)
    ; colors
    ; power = Some power
    ; toughness = Some toughness
    ; abilities
    ; keywords = []
    }
  in
  let investigate_n count : Core_effect.t =
    Create_token { who = Controller; tokens = `Investigate; count }
  in
  let investigate = investigate_n (Const 1) in
  let food = create_token Token_spec.food in
  let clue = create_token Token_spec.clue in
  let treasure = create_token Token_spec.treasure in
  let each tokens : Core_effect.t =
    Create_token { who = Controller; tokens = `Batch tokens; count = Const 1 }
  in
  let trio = Token_spec.[ clue; food; treasure ] in
  let yours filter : Object_filter.t = And [ Controlled_by You; filter ] in
  let foods = yours (Has_subtype Food) in
  let clue_count = Quantity.Count_objects (yours (Has_subtype Clue)) in
  let creature_target = Recipient.Target (`Creature Any) in
  let plus = add_counters Plus_one (Const 1) in
  let plus_target filter =
    add_counters ~target:(Target (`Creature filter)) Plus_one (Const 1)
  in
  let evasive = [ Static_mod.Restrict Be_blocked ] in
  let on_entry label body = trig ~label (Trigger_event.enters Self) (Core body) in
  let creates_food = on_entry "Create a Food" food in
  let investigates = on_entry "Investigate" investigate in
  let on_sacrifice filter label body =
    trig ~label (Object_action (`Sacrificed, yours filter)) (Core body)
  in
  let on_clue = on_sacrifice (Has_subtype Clue) in
  let on_food = on_sacrifice (Has_subtype Food) in
  let tap ?(mana = Cr_mana_cost.zero) label body =
    act ~label ~cost:{ Activation_cost.empty with mana; tap_self = true } (Core body)
  in
  let tap_investigate n = tap ~mana:(mc ~generic:n []) "Investigate" investigate in
  let room name colors =
    card
      name
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors colors ]
      ~activated:[ tap_investigate 4 ]
  in
  let colorless = [ Mana_ability_spec.Colorless { amount = 1; self_damage = 0 } ] in
  let sacrifice_food ?once_per_turn mana label body =
    act
      ~label
      ?once_per_turn
      ~cost:
        { Activation_cost.empty with
          mana
        ; sacrifice_matching = Activation_cost.sacrifice (Has_subtype Food)
        }
      (Core body)
  in
  let loyalty n label body =
    let cost =
      if Int.(n >= 0)
      then { Activation_cost.empty with add_loyalty = n }
      else { Activation_cost.empty with remove_counters = Some (Loyalty, -n) }
    in
    act
      ~label:(sprintf "%+d: %s" n label)
      ~cost
      ~timing:Sorcery_speed
      ~once_per_turn:true
      (Core body)
  in
  let evolve body =
    trig
      ~label:"Greater power or toughness"
      ~condition:Greater_power_or_toughness
      (Trigger_event.enters ~controller:You (Has_type Creature))
      (Core body)
  in
  let land_search ?optional () =
    search_and_reveal
      ?optional
      ~to_zone:Battlefield
      ~tapped:true
      (And [ Has_type Land; Basic ])
  in
  let adventure name =
    Face_def.Adventure
      { name
      ; mana_cost = mc [ G ]
      ; types = [ Sorcery ]
      ; subtypes = [ Adventure ]
      ; extra_keywords = []
      ; power = None
      ; toughness = None
      ; is_legendary = false
      ; oracle_text = "Create a Food token."
      ; spell = resolves food
      ; additional_costs = []
      ; activated = []
      }
  in
  let choice ?(count = 1) header modes : Core_effect.t =
    Modal
      { header; presentation = `Printed; min_choices = count; max_choices = count; modes }
  in
  [ creature
      "Academy Manufactor"
      [ "Assembly-Worker" ]
      ~statics:[ Replace_tokens { subtypes = [ Clue; Food; Treasure ]; instead = trio } ]
  ; creature
      "Jenny Flint"
      [ "Human"; "Detective" ]
      ~extra_keywords:[ First_strike ]
      ~triggers:
        [ partner_with "Madame Vastra"
        ; trig
            ~label:"Training"
            (Trigger_event.attacks
               ~minimum:2
               ~attacker:
                 (And [ Self; Power (Lt, Greatest_power (And [ Attacking; Not Self ])) ])
               ())
            (Core plus)
        ; on_sacrifice
            (Or [ Has_subtype Clue; Has_subtype Food ])
            "Put a counter on another creature"
            (plus_target (yours (Not Self)))
        ]
  ; creature
      "Madame Vastra"
      [ "Lizard"; "Detective" ]
      ~statics:[ Combat_requirement `Be_blocked ]
      ~triggers:
        [ partner_with "Jenny Flint"
        ; trig
            ~label:"Create a Clue and a Food"
            (Dies (And [ Has_type Creature; Damaged_by_source_this_turn ]))
            (Core (each Token_spec.[ clue; food ]))
        ]
  ; creature
      "Briarbridge Patrol"
      [ "Human"; "Warrior" ]
      ~triggers:
        [ trig
            ~label:"Investigate"
            (Deals_damage
               { pattern = To_one_or_more_creatures_from Self
               ; kind = Either
               ; exact_amount = None
               })
            (Core investigate)
        ; trig
            ~label:"Put a creature onto the battlefield"
            ~condition:(Controller_sacrificed (Clue, 3))
            (Step_begins (End_step, Any))
            (Core
               (Choose_cards
                  { who = Controller
                  ; from_zone = `Hand
                  ; filter = Has_type Creature
                  ; min = 0
                  ; max = Some 1
                  ; destination = `Battlefield
                  ; prompt = "Choose a creature to put onto the battlefield"
                  ; decline = None
                  }))
        ]
  ; creature
      "Daring Sleuth"
      [ "Human"; "Rogue" ]
      ~triggers:[ on_clue "Transform" (Transform `In_place) ]
      ~faces:
        (transforming
           "Bearer of Overwhelming Truths"
           ~is_legendary:false
           ~types:[ Creature ]
           ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
           ~power:3
           ~toughness:2
           ~extra_keywords:[ Prowess ]
           ~triggers:
             [ trig
                 ~label:"Investigate"
                 (Trigger_event.damage ~kind:Combat Self (Player Any))
                 (Core investigate)
             ])
  ; card
      "Torch the Witness"
      ~mana_cost_override:(mc ~x_count:1 [ R ])
      ~spell:
        (resolves
           (Sequence
              [ Deal_damage (Target (`Creature Any), Scale (2, X))
              ; If { cond = Dealt_excess_damage; then_ = investigate; else_ = Nop }
              ]))
  ; card
      "Campsite Cuisine"
      ~triggers:
        [ trig
            ~label:"Create a Food"
            (Trigger_event.enters
               (Or [ Self; yours (And [ Has_type Creature; Legendary ]) ]))
            (Core food)
        ; trig
            ~label:"Sacrifice X Foods?"
            (Trigger_event.attacks ~player:You ())
            (Core
               (May
                  (Reflexive_sacrifice
                     { filter = Has_subtype Food
                     ; count = `X
                     ; label = "Strengthen attacking creatures"
                     ; body =
                         this_turn
                           (Up_to (`Creature Attacking, Trigger_amount))
                           [ Modify_pt (Const 3, Const 3)
                           ; Add_keyword Trample
                           ; Add_keyword Indestructible
                           ]
                     })))
        ]
  ; creature
      "The Fugitive Doctor"
      [ "Time Lord"; "Doctor" ]
      ~triggers:
        [ investigates
        ; trig
            ~label:"Sacrifice a Clue?"
            (Trigger_event.attacks ~attacker:Self ())
            (Core
               (May
                  (Reflexive_sacrifice
                     { filter = Has_subtype Clue
                     ; count = `Fixed 1
                     ; label = "Grant flashback"
                     ; body =
                         Grant_play_permission
                           { cards =
                               Flashback_card
                                 ( `Own_gy_card (Or [ Has_type Instant; Has_type Sorcery ])
                                 , mc ~generic:2 [ R; G ] )
                           ; duration = Until_end_of_turn
                           ; lands = false
                           ; free_cast = false
                           ; stack_exit = Exile_on_exit
                           }
                     })))
        ]
  ; (let gift =
       choice
         "Choose a gift"
         [ "Give another creature a counter", plus_target (Not Self)
         ; "Create a Food", food
         ; "Create a Treasure", treasure
         ]
     in
     creature
       "Galadriel, Gift-Giver"
       [ "Elf"; "Noble" ]
       ~triggers:
         [ on_entry "Choose a gift" gift
         ; trig
             ~label:"Choose a gift"
             (Trigger_event.attacks ~attacker:Self ())
             (Core gift)
         ])
  ; card
      "Leaves from the Vine"
      ~subtypes:[ Saga ]
      ~statics:
        [ Saga_chapters
            [ Sequence [ Mill (Controller, Const 3); food ]
            ; add_counters
                ~target:(Up_to (`Creature (Controlled_by You), Const 2))
                Plus_one
                (Const 1)
            ; If
                { cond = Graveyard_contains (Or [ Has_type Creature; Has_subtype Lesson ])
                ; then_ = Draw (Controller, Const 1)
                ; else_ = Nop
                }
            ]
        ]
  ; card
      "Stew the Coneys"
      ~spell:
        (resolves
           (Sequence
              [ Deal_damage
                  ( From_creature
                      (`Creature (Controlled_by You), `Creature (Not (Controlled_by You)))
                  , Sum_power Self )
              ; food
              ]))
  ; (let eligible = Object_filter.Or [ Has_type Artifact; Has_type Creature ] in
     card
       "Oko, Thief of Crowns"
       ~is_planeswalker:true
       ~statics:[ Entry (Counters (Loyalty, Const 4)) ]
       ~activated:
         [ loyalty 2 "Create a Food" food
         ; loyalty
             1
             "Turn an artifact or creature into an Elk"
             (Apply_continuous
                { target = Target (`Permanent eligible)
                ; duration = Permanent_indefinite
                ; mods =
                    [ Set_types_and_subtypes
                        { types = [ Creature ]; subtypes = [ Creature_type "Elk" ] }
                    ; Set_colors [ G ]
                    ; Remove_all_abilities
                    ; Set_base_pt (Const 3, Const 3)
                    ]
                })
         ; loyalty
             (-5)
             "Exchange control"
             (Change_control
                { control =
                    Exchange_between
                      ( `Permanent (yours eligible)
                      , `Creature (And [ Controlled_by Opponent; Power (Le, Const 3) ]) )
                ; duration = Permanent_indefinite
                ; on_change = None
                })
         ])
  ; (let target =
       `Own_gy_card (Object_filter.Or [ Has_type Instant; Has_type Sorcery ])
     in
     let recover = Core_effect.Move_object (From_graveyard (target, `Hand)) in
     creature
       "Tamiyo, Inquisitive Student"
       [ "Moonfolk"; "Wizard" ]
       ~extra_keywords:[ Flying ]
       ~triggers:
         [ trig
             ~label:"Investigate"
             (Trigger_event.attacks ~attacker:Self ())
             (Core investigate)
         ; trig
             ~label:"Exile and return transformed"
             (Draw_card (You, Some 3))
             (Core (Transform `Exile_return))
         ]
       ~faces:
         (transforming
            "Tamiyo, Seasoned Scholar"
            ~types:[ Enchantment ]
            ~is_planeswalker:true
            ~statics:[ Entry (Counters (Loyalty, Const 2)) ]
            ~activated:
              [ loyalty
                  2
                  "Weaken attackers until your next turn"
                  (Schedule_delayed_trigger
                     { event = Attacks_until_next_turn { include_planeswalkers = true }
                     ; whose = You
                     ; controller = Controller
                     ; source_zone = None
                     ; label = "Attacking creature gets -1/-0"
                     ; body =
                         this_turn Event_permanent [ Modify_pt (Const (-1), Const 0) ]
                     })
              ; loyalty
                  (-3)
                  "Return an instant or sorcery"
                  (If
                     { cond = Graveyard_target_matches (target, Has_color G)
                     ; then_ =
                         Sequence
                           [ recover
                           ; Add_mana
                               { mana = Any_color
                               ; amount = Const 1
                               ; retention = Until_step_end
                               }
                           ]
                     ; else_ = recover
                     })
              ; loyalty
                  (-7)
                  "Draw half your library and get an emblem"
                  (Sequence
                     [ Draw (Controller, Half_rounded_up Controller_library_size)
                     ; Player_rule (`Max_hand_size (None, true))
                     ])
              ]))
  ; creature
      "Bilbo, Fellow Conspirator"
      [ "Halfling"; "Citizen" ]
      ~statics:
        [ Replace_tokens { subtypes = [ Food ]; instead = Token_spec.[ food; treasure ] }
        ]
  ; creature
      "Bakersbane Duo"
      [ "Squirrel"; "Raccoon" ]
      ~triggers:
        [ creates_food
        ; trig
            ~label:"Expend 4"
            (Trigger_event.cast ~expend:4 Any)
            (Core (this_turn (Matching Self) [ Modify_pt (Const 1, Const 1) ]))
        ]
  ; creature
      "Bosco, Just a Bear"
      [ "Bear" ]
      ~triggers:
        [ on_entry
            "Create a Food for each legendary creature"
            (create_token
               Token_spec.food
               ~count:(Count_objects (yours (And [ Legendary; Has_type Creature ]))))
        ]
      ~activated:
        [ sacrifice_food
            (mc ~generic:2 [ G ])
            "Two counters and trample"
            (Sequence
               [ add_counters Plus_one (Const 2)
               ; this_turn (Matching Self) [ Add_keyword Trample ]
               ])
        ]
  ; creature
      "Briarbridge Tracker"
      [ "Human"; "Scout" ]
      ~extra_keywords:[ Vigilance ]
      ~triggers:[ investigates ]
      ~statics:
        [ grant
            ~cond:(Compare (Count_objects (yours Token), Gt, Const 0))
            Self
            [ Modify_pt (Const 2, Const 0) ]
        ]
  ; card
      "Confirm Suspicions"
      ~spell:(resolves (Sequence [ counter (`Spell Any); investigate_n (Const 3) ]))
  ; card
      "Confront the Unknown"
      ~spell:
        (resolves
           (Sequence
              [ investigate
              ; this_turn creature_target [ Modify_pt (clue_count, clue_count) ]
              ]))
  ; card
      "Creeping Crystal Coating"
      ~subtypes:[ Aura ]
      ~extra_keywords:[ Flash ]
      ~spell:(Permanent_aura { enchant = `Creature Any })
      ~statics:
        [ grant
            Attached_to_source
            [ Modify_pt (Const 0, Const 3); Grant_ability (Create_on_attack Food) ]
        ]
  ; card
      "Cunning Maneuver"
      ~spell:
        (resolves
           (Sequence [ this_turn creature_target [ Modify_pt (Const 3, Const 1) ]; clue ]))
  ; creature "Curious Pair" [ "Human"; "Peasant" ] ~faces:(adventure "Treats to Share")
  ; creature
      "Hollow Scavenger"
      [ "Wolf" ]
      ~faces:(adventure "Bakery Raid")
      ~activated:
        [ sacrifice_food
            ~once_per_turn:true
            (mc ~generic:1 [])
            "+2/+2"
            (this_turn (Matching Self) [ Modify_pt (Const 2, Const 2) ])
        ]
  ; card
      "Secrets of the Key"
      ~alt_costs:[ Flashback (mc ~generic:3 [ U ]) ]
      ~spell:
        (resolves
           (If
              { cond = Cast_from Graveyard
              ; then_ = investigate_n (Const 2)
              ; else_ = investigate
              }))
  ; card
      "Jet's Brainwashing"
      ~additional_costs:[ Kicker (mc ~generic:3 []) ]
      ~spell:
        (resolves
           (Sequence
              [ this_turn creature_target [ Cant_block ]
              ; If
                  { cond = Kicked
                  ; then_ =
                      Sequence
                        [ Change_control
                            { control = Take (`Creature Any)
                            ; duration = Until_end_of_turn
                            ; on_change = None
                            }
                        ; untap creature_target
                        ; this_turn creature_target [ Add_keyword Haste ]
                        ]
                  ; else_ = Nop
                  }
              ; clue
              ]))
  ; card
      "Replicator"
      ~triggers:[ creates_food ]
      ~activated:
        [ tap
            ~mana:(mc ~generic:2 [])
            "Copy a token"
            (Create_copy
               { who = Controller
               ; copy = `Permanent (yours Token)
               ; tapped = true
               ; nonlegendary = false
               ; base_pt = None
               })
        ]
  ; creature
      "Elanor Gardner"
      [ "Halfling"; "Scout" ]
      ~triggers:
        [ creates_food
        ; trig
            ~label:"Search for a basic land"
            ~condition:(Controller_sacrificed (Food, 1))
            (Step_begins (End_step, You))
            (Core (land_search ~optional:true ()))
        ]
  ; card
      "Fae Offering"
      ~triggers:
        [ trig
            ~label:"Create a Clue, a Food and a Treasure"
            ~condition:Controller_cast_creature_and_noncreature
            (Step_begins (End_step, Any))
            (Core (each trio))
        ]
  ; card
      "Five Hundred Year Diary"
      ~subtypes:[ Clue; Book ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Counted (Color U, clue_count) ]
      ~activated:[ sacrifice_draw ~blood:false ]
  ; creature
      "Osgood, Operation Double"
      [ "Human"; "Alien"; "Shapeshifter" ]
      ~mana_abilities:[ Restricted (Colorless, Has_type Artifact) ]
      ~triggers:
        [ trig
            ~label:"Create a nonlegendary copy"
            (Trigger_event.cast Self)
            (Core
               (Create_copy
                  { who = Controller
                  ; copy = `Source
                  ; nonlegendary = true
                  ; tapped = false
                  ; base_pt = None
                  }))
        ; trig
            ~label:"Paradox"
            (Trigger_event.cast ~origin:`Outside_hand Any)
            (Core investigate)
        ]
  ; card
      "Archway of Innovation"
      ~mana_abilities:[ Simple_colors [ U ] ]
      ~land_etb:(Untapped_if_control (Has_basic_land_type Island, 1))
      ~activated:
        [ tap
            ~mana:(mc [ U ])
            "Next spell has improvise"
            (Grant_next_cast_keyword `Improvise)
        ]
  ; card
      "Path of Ancestry"
      ~land_etb:Always_tapped
      ~mana_abilities:[ Commander_color_scry 1 ]
  ; card
      "Fleeting Memories"
      ~triggers:
        [ investigates; on_clue "Mill three" (Mill (Target (`Player Any), Const 3)) ]
  ; creature "Floodhound" [ "Elemental"; "Dog" ] ~activated:[ tap_investigate 3 ]
  ; card "Follow the Bodies" ~extra_keywords:[ Gravestorm ] ~spell:(resolves investigate)
  ; creature
      "Forecasting Fortune Teller"
      [ "Human"; "Advisor"; "Ally" ]
      ~triggers:[ on_entry "Create a Clue" clue ]
  ; creature
      "Forensic Gadgeteer"
      [ "Vedalken"; "Artificer"; "Detective" ]
      ~triggers:
        [ trig
            ~label:"Investigate"
            (Trigger_event.cast (Has_type Artifact))
            (Core investigate)
        ]
      ~statics:
        [ Activation_cost_modifier
            { filter = yours (Has_type Artifact); reduction = Const 1; minimum = 1 }
        ]
  ; creature
      "Gilded Goose"
      [ "Bird" ]
      ~extra_keywords:[ Flying ]
      ~triggers:[ creates_food ]
      ~activated:
        [ tap ~mana:(mc ~generic:1 [ G ]) "Create a Food" food
        ; act
            ~label:"Sacrifice a Food for mana"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; sacrifice_matching = Activation_cost.sacrifice (Has_subtype Food)
              }
            (Core
               (Add_mana
                  { mana = Any_color; amount = Const 1; retention = Until_step_end }))
        ]
  ; creature
      "Gleaming Geardrake"
      [ "Drake" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ investigates; on_sacrifice (Has_type Artifact) "Put a +1/+1 counter" plus ]
  ; creature
      "Graf Mole"
      [ "Mole"; "Beast" ]
      ~triggers:[ on_clue "Gain 3 life" (Gain_life (Controller, Const 3)) ]
  ; card
      "Hard Evidence"
      ~spell:(resolves (Sequence [ create_token (token "Crab" [ U ] 0 3); investigate ]))
  ; card
      "Hold for Questioning"
      ~subtypes:[ Aura ]
      ~spell:(Permanent_aura { enchant = `Damageable_permanent Any })
      ~triggers:
        [ on_entry
            "Tap enchanted permanent and investigate"
            (Sequence
               [ Set_status
                   { target = Matching Attached_to_source; action = `Tap; up_to = None }
               ; investigate
               ])
        ]
      ~statics:[ grant Attached_to_source [ Restrict Untap_step; Restrict Activate ] ]
  ; card "Hot Dog Cart" ~mana_abilities:[ Any_color ] ~triggers:[ creates_food ]
  ; creature
      "Knowledge Seeker"
      [ "Fox"; "Spirit" ]
      ~extra_keywords:[ Vigilance ]
      ~triggers:
        [ trig ~label:"Second card" (Draw_card (You, Some 2)) (Core plus)
        ; trig ~label:"Create a Clue" (Dies Self) (Core clue)
        ]
  ; creature
      "Lonis, Cryptozoologist"
      [ "Snake"; "Elf"; "Scout" ]
      ~triggers:
        [ trig
            ~label:"Investigate"
            (Trigger_event.enters
               ~controller:You
               (And [ Has_type Creature; Not Token; Not Self ]))
            (Core investigate)
        ]
      ~activated:
        [ act
            ~label:"Sacrifice X Clues to reveal cards"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; sacrifice_matching =
                  Activation_cost.sacrifice ~count:`X (Has_subtype Clue)
              }
            (Core
               (Look_at
                  (Reveal_for_battlefield
                     { target = `Player Opponent
                     ; count = X
                     ; filter = And [ Not (Has_type Land); Mana_value (Le, X) ]
                     })))
        ]
  ; creature
      "Lonis, Genetics Expert"
      [ "Snake"; "Elf"; "Detective" ]
      ~mana_cost_override:(mc ~generic:1 ~hybrid:[ G, U; G, U ] [])
      ~triggers:
        [ evolve plus
        ; trig
            ~label:"Investigate for each counter"
            (Counter_added (Self, Some Plus_one))
            (Core (investigate_n Trigger_amount))
        ; on_clue "Put a counter on another creature" (plus_target (yours (Not Self)))
        ]
  ; card "Magnifying Glass" ~mana_abilities:colorless ~activated:[ tap_investigate 4 ]
  ; card
      "Many Partings"
      ~spell:
        (resolves
           (Sequence
              [ search_and_reveal ~to_zone:Hand (And [ Basic; Has_type Land ]); food ]))
  ; creature
      "Martha Jones"
      [ "Human"; "Cleric" ]
      ~triggers:
        [ investigates
        ; on_clue
            "Cannot be blocked"
            (Up_to_one_target
               { chosen =
                   Sequence
                     [ this_turn (Matching Self) evasive
                     ; this_turn (Target (`Creature (Not Self))) evasive
                     ]
               ; declined = this_turn (Matching Self) evasive
               ; labels = None
               })
        ]
  ; creature
      "Michelangelo, the Heart"
      [ "Mutant"; "Ninja"; "Turtle" ]
      ~extra_keywords:[ Trample ]
      ~triggers:
        [ trig
            ~label:"Raid"
            ~condition:Controller_attacked
            (Step_begins (Postcombat_main, You))
            (Core (Sequence [ plus_target Any; food ]))
        ]
  ; creature
      "Neelix, Moral Support"
      [ "Talaxian"; "Advisor" ]
      ~triggers:
        [ creates_food; trig ~label:"Life gain" (Life_change (You, `Gain)) (Core plus) ]
  ; card
      "Night of the Sweets' Revenge"
      ~triggers:[ creates_food ]
      ~statics:[ grant foods [ Grant_ability (Tap_for_mana (Color G)) ] ]
      ~activated:
        [ act
            ~label:"Give creatures +X/+X"
            ~timing:Sorcery_speed
            ~cost:
              { Activation_cost.empty with
                sacrifice_self = true
              ; mana = mc ~generic:5 [ G; G ]
              }
            (Core
               (this_turn
                  (Matching (yours (Has_type Creature)))
                  [ Modify_pt (Count_objects foods, Count_objects foods) ]))
        ]
  ; card
      "Ninja Pizza"
      ~statics:[ grant foods [ Grant_ability Sacrifice_for_any_color ] ]
      ~triggers:
        [ trig ~label:"Create a Food" (Step_begins (Postcombat_main, You)) (Core food) ]
  ; card
      "Nuka-Cola Vending Machine"
      ~activated:[ tap ~mana:(mc ~generic:1 []) "Create a Food" food ]
      ~triggers:
        [ on_food
            "Create a tapped Treasure"
            (create_token { Token_spec.treasure with tapped = true })
        ]
  ; creature
      "Piper Wright, Publick Reporter"
      [ "Human"; "Detective" ]
      ~triggers:
        [ trig
            ~label:"Investigate for damage"
            (Trigger_event.damage ~kind:Combat Self (Player Any))
            (Core (investigate_n Trigger_amount))
        ; on_clue "Put a +1/+1 counter" (plus_target (Controlled_by You))
        ]
  ; card
      "Return from the Wilds"
      ~spell:
        (resolves
           (choice
              ~count:2
              "Choose two"
              [ "Search for a basic land", land_search ()
              ; "Create a Human", create_token (token "Human" [ W ] 1 1)
              ; "Create a Food", food
              ]))
  ; creature
      "Sam Kirk, Xenoanthropologist"
      [ "Human"; "Scientist" ]
      ~triggers:
        [ trig
            ~label:"Investigate"
            (Trigger_event.cast ~caster:Opponent (Has_type Creature))
            (Core investigate)
        ]
  ; creature
      "Senator Peacock"
      [ "Human"; "Advisor" ]
      ~statics:
        [ grant (yours (Has_type Artifact)) [ Add_subtype Clue; Grant_ability Clue_draw ]
        ]
      ~triggers:[ on_clue "Cannot be blocked" (this_turn creature_target evasive) ]
  ; creature
      "Sharp-Eyed Rookie"
      [ "Human"; "Detective" ]
      ~extra_keywords:[ Vigilance ]
      ~triggers:[ evolve (Sequence [ plus; investigate ]) ]
  ; creature
      "Starfleet Security"
      [ "Human"; "Officer" ]
      ~extra_keywords:[ Haste ]
      ~triggers:
        [ trig
            ~condition:Controllers_turn
            ~label:"Investigate"
            (Dies Self)
            (Core investigate)
        ]
  ; creature
      "The Third Doctor"
      [ "Time Lord"; "Doctor" ]
      ~extra_keywords:[ Trample ]
      ~statics:
        [ (let n =
             Quantity.Count_objects (yours (And [ Token; Not (Has_type Creature) ]))
           in
           grant Self [ Modify_pt (n, n) ])
        ]
      ~triggers:
        [ on_entry
            "Create a token"
            (Choose_in_turn
               { who = Controller
               ; header = "Choose a token"
               ; choices = [ "Clue", clue; "Food", food; "Treasure", treasure ]
               })
        ]
  ; card "They Went This Way" ~spell:(resolves (Sequence [ land_search (); investigate ]))
  ; creature
      "Tireless Tracker"
      [ "Human"; "Scout" ]
      ~triggers:
        [ trig
            ~label:"Landfall"
            (Trigger_event.enters ~controller:You (Has_type Land))
            (Core investigate)
        ; on_clue "Put a +1/+1 counter" plus
        ]
  ; card
      "Ulvenwald Mysteries"
      ~triggers:
        [ trig
            ~label:"Investigate"
            (Dies (yours (And [ Has_type Creature; Not Token ])))
            (Core investigate)
        ; on_clue
            "Create a Human Soldier"
            (create_token (token "Human Soldier" [ W ] 1 1))
        ]
  ; card
      "Tamiyo's Journal"
      ~subtypes:[ Book ]
      ~triggers:
        [ trig ~label:"Investigate" (Step_begins (Upkeep, You)) (Core investigate) ]
      ~activated:
        [ act
            ~label:"Sacrifice three Clues to search"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; sacrifice_matching =
                  Activation_cost.sacrifice ~count:(`Fixed 3) (Has_subtype Clue)
              }
            (Core
               (Search_library
                  { who = Controller
                  ; filter = Any
                  ; to_zone = Hand
                  ; to_top = false
                  ; tapped = false
                  ; count = 1
                  ; reveal = false
                  ; optional = false
                  ; shuffle = true
                  ; by_controller = false
                  }))
        ]
  ; card
      "Transmutation Font"
      ~activated:
        [ tap
            "Create a token"
            (choice
               "Choose a token"
               [ "Blood", create_token Token_spec.blood; "Clue", clue; "Food", food ])
        ; act
            ~label:"Sacrifice three artifact tokens with different names"
            ~timing:Sorcery_speed
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:3 []
              ; tap_self = true
              ; sacrifice_matching =
                  Activation_cost.sacrifice
                    ~count:(`Fixed 3)
                    ~different_names:true
                    (And [ Token; Has_type Artifact ])
              }
            (Core (search_and_reveal ~to_zone:Battlefield (Has_type Artifact)))
        ]
  ; creature
      "Unlucky Cabbage Merchant"
      [ "Human"; "Citizen" ]
      ~triggers:
        [ creates_food
        ; on_food
            "Search for a basic land and put this creature on the bottom"
            (May
               (Sequence
                  [ search_and_reveal
                      ~to_zone:Battlefield
                      ~tapped:true
                      ~shuffle:false
                      (And [ Basic; Has_type Land ])
                  ; Move_object (Source (`Battlefield, `Library_bottom))
                  ; Randomize `Shuffle
                  ]))
        ]
  ; card
      "Witch's Oven"
      ~activated:
        [ act
            ~label:"Sacrifice a creature to create Food"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; sacrifice_matching = Activation_cost.sacrifice (Has_type Creature)
              }
            (Core
               (If
                  { cond =
                      Check
                        (Compare (Previous_matching (Toughness (Ge, Const 4)), Gt, Const 0))
                  ; then_ = create_token Token_spec.food ~count:(Const 2)
                  ; else_ = food
                  }))
        ]
  ; card
      "Wolf's Quarry"
      ~spell:
        (resolves
           (create_token
              ~count:(Const 3)
              (token "Boar" [ G ] 1 1 ~abilities:[ Dies_create Food ])))
  ; shock_land "Breeding Pool" Island Forest
  ; room "Dining Room" [ R; G ]
  ; slow_land "Dreamroot Cascade" G U
  ; card
      "Frontier Bivouac"
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ G; U; R ] ]
  ; check_land "Hinterland Harbor" Forest Island
  ; card
      "Ketria Triome"
      ~subtypes:[ Basic Island; Basic Mountain; Basic Forest ]
      ~land_etb:Always_tapped
      ~cycling:(mc ~generic:3 [])
      ~mana_abilities:[ Simple_colors [ G; U; R ] ]
  ; card
      "Gingerbread Cabin"
      ~subtypes:[ Basic Forest ]
      ~mana_abilities:[ Simple_colors [ G ] ]
      ~land_etb:(Untapped_if_control (Has_basic_land_type Forest, 3))
      ~triggers:
        [ trig
            ~label:"Create a Food"
            ~requires_untapped:true
            (Trigger_event.enters Self)
            (Core food)
        ]
  ; card
      "The Shire"
      ~mana_abilities:[ Simple_colors [ G ] ]
      ~land_etb:(Untapped_if_control (And [ Has_type Creature; Legendary ], 1))
      ~activated:
        [ act
            ~label:"Tap a creature to create a Food"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; tap_matching = Some (Has_type Creature)
              ; mana = mc ~generic:1 [ G ]
              }
            (Core food)
        ]
  ; room "Kitchen" [ G; U ]
  ; room "Library" [ U; R ]
  ; bond_land "Rejuvenating Springs" G U
  ; card
      "Rogue's Passage"
      ~mana_abilities:colorless
      ~activated:
        [ tap
            ~mana:(mc ~generic:4 [])
            "Cannot be blocked"
            (this_turn creature_target evasive)
        ]
  ; card
      "Temple of Mystery"
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ G; U ] ]
      ~triggers:[ on_entry "Scry 1" (Look_at (Scry 1)) ]
  ; card
      "Vineglimmer Snarl"
      ~land_etb:(Untapped_if_reveal [ Forest; Island ])
      ~mana_abilities:[ Simple_colors [ G; U ] ]
  ; pain_land "Yavimaya Coast" G U
  ]
;;








(* Inset spells use the same target, payment and resolution language as standalone spells.
   Their layout determines how they can be cast. *)
let spellcraft_defs =
  let open Card.Color in
  let card = base_def ~coverage:Full in
  let inset ?(additional_costs = []) name mana_cost kind oracle_text body : Face_def.spell
    =
    { name
    ; mana_cost
    ; types = [ kind ]
    ; subtypes = []
    ; extra_keywords = []
    ; power = None
    ; toughness = None
    ; is_legendary = false
    ; oracle_text
    ; spell = resolves body
    ; additional_costs
    ; activated = []
    }
  in
  let adventure name mana kind text body =
    { (inset name mana kind text body) with subtypes = [ Adventure ] }
  in
  let five = [ W; U; B; R; G ] in
  let spells = Object_filter.Or [ Has_type Instant; Has_type Sorcery ] in
  let creatures = Object_filter.And [ Controlled_by You; Has_type Creature ] in
  let lands = Object_filter.And [ Controlled_by You; Has_type Land ] in
  let reduce =
    Static_def.Cost_modifier { filter = spells; delta = Const (-1); applies_to = You }
  in
  let grant_spells keyword =
    Static_def.Grant_cast_keyword { filter = spells; applies_to = You; keyword }
  in
  let status action target = Core_effect.Set_status { target; action; up_to = None } in
  let prepare = status `Prepare (Matching Self) in
  let prepare_on ?condition event =
    trig ~label:"Become prepared" ?condition event (Core prepare)
  in
  let magecraft body =
    trig
      ~label:"Magecraft"
      (Trigger_event.cast ~amount:`Mana_value ~include_copies:true spells)
      (Core body)
  in
  let etb label body = trig ~label (Trigger_event.enters Self) (Core body) in
  let tap ?timing mana label body =
    act
      ~label
      ?timing
      ~cost:{ Activation_cost.empty with mana; tap_self = true }
      (Core body)
  in
  let draw n = Core_effect.Draw (Controller, Const n) in
  let gain n = Core_effect.Gain_life (Controller, Const n) in
  let drain n = Core_effect.Sequence [ Lose_life (Each Opponent, Const n); gain n ] in
  let player_target : Recipient.player = Target (`Player Any) in
  let pump target p t = this_turn target [ Modify_pt (Const p, Const t) ] in
  let self : Recipient.objects = Matching Self in
  let make_red n =
    Core_effect.Add_mana
      { mana = Fixed (Color R); amount = Const n; retention = Until_step_end }
  in
  let when_ cond then_ = Core_effect.If { cond; then_; else_ = Nop } in
  let compare_then q op n = when_ (Check (Compare (q, op, Const n))) in
  let token ?(keywords = []) ?(abilities = []) name colors power toughness : Token_spec.t =
    { name = name ^ " Token"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type name ]
    ; colors
    ; power = Some power
    ; toughness = Some toughness
    ; keywords
    ; tapped = false
    ; abilities
    }
  in
  let copy count = Core_effect.Copy_spell { spell = `Event_spell; count } in
  let copy_next count =
    Core_effect.Schedule_delayed_trigger
      { event = Next_cast_this_turn spells
      ; whose = You
      ; controller = Controller
      ; source_zone = None
      ; label = "Copy the next instant or sorcery"
      ; body = copy count
      }
  in
  let tutor =
    Core_effect.Search_library
      { who = Controller
      ; filter = Any
      ; to_zone = Hand
      ; to_top = false
      ; tapped = false
      ; count = 1
      ; reveal = false
      ; optional = false
      ; shuffle = true
      ; by_controller = false
      }
  in
  let put_lands max =
    Core_effect.Choose_cards
      { who = Controller
      ; from_zone = `Hand
      ; filter = Has_type Land
      ; min = 0
      ; max
      ; destination = `Battlefield
      ; prompt = "Put land cards from your hand onto the battlefield"
      ; decline = None
      }
  in
  let loyalty n label body =
    let cost =
      if Int.(n >= 0)
      then { Activation_cost.empty with add_loyalty = n }
      else { Activation_cost.empty with remove_counters = Some (Loyalty, -n) }
    in
    act
      ~label:(sprintf "%+d: %s" n label)
      ~cost
      ~timing:Sorcery_speed
      ~once_per_turn:true
      (Core body)
  in
  let colorless = [ Mana_ability_spec.Colorless { amount = 1; self_damage = 0 } ] in
  [ card
      "Adventurer's Inn"
      ~subtypes:[ Town ]
      ~mana_abilities:colorless
      ~triggers:[ etb "Gain 2 life" (gain 2) ]
  ; card
      "Aeve, Progenitor Ooze"
      ~subtypes:[ Creature_type "Ooze" ]
      ~extra_keywords:[ Storm ]
      ~statics:
        [ grant (And [ Self; Token ]) [ Remove_legendary ]
        ; Entry
            (Counters
               ( Plus_one
               , Count_objects
                   (And
                      [ Controlled_by You; Has_subtype (Creature_type "Ooze"); Not Self ])
               ))
        ]
  ; card
      "Ashling, Flame Dancer"
      ~subtypes:[ Creature_type "Elemental"; Creature_type "Shaman" ]
      ~statics:[ Mana_rule (`Retain (Color R)) ]
      ~triggers:
        [ magecraft
            (Sequence
               [ Discard { who = Controller; count = Const 1; filter = Any }
               ; draw 1
               ; when_
                   (Resolution_number 2)
                   (damage_each
                      ~players:(Each Opponent)
                      ~objects:(And [ Has_type Creature; Controlled_by Opponent ])
                      (Const 2))
               ; when_ (Resolution_number 3) (make_red 4)
               ])
        ]
  ; card
      "Biblioplex Tomekeeper"
      ~subtypes:[ Creature_type "Construct" ]
      ~triggers:
        [ etb
            "Choose up to one"
            (Modal
               { header = "Choose up to one"
               ; presentation = `Printed
               ; min_choices = 1
               ; max_choices = 1
               ; modes =
                   [ "Prepare", status `Prepare (Target (`Creature Any))
                   ; "Unprepare", status `Unprepare (Target (`Creature Any))
                   ; "Choose no mode", Nop
                   ]
               })
        ]
  ; card
      "Blazing Firesinger"
      ~subtypes:[ Creature_type "Dwarf"; Creature_type "Bard" ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Seething Song"
              (mc ~generic:2 [ R ])
              Instant
              "Add {R}{R}{R}{R}{R}."
              (make_red 5)))
  ; card
      "Bloom Tender"
      ~subtypes:[ Creature_type "Elf"; Creature_type "Druid" ]
      ~mana_abilities:[ Colors_among (Controlled_by You) ]
  ; card
      "Blossom-Blessed Angel"
      ~subtypes:[ Creature_type "Angel"; Creature_type "Cleric" ]
      ~extra_keywords:[ Flying; Vigilance ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Seed Suture"
              (mc ~hybrid:[ G, W ] [])
              Sorcery
              "Put a +1/+1 counter on target creature. You gain 1 life."
              (Sequence
                 [ add_counters ~target:(Target (`Creature Any)) Plus_one (Const 1)
                 ; gain 1
                 ])))
  ; card
      "Campus Composer"
      ~subtypes:[ Creature_type "Merfolk"; Creature_type "Bard" ]
      ~extra_keywords:[ Ward 2 ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Aqueous Aria"
              (mc ~generic:4 [ U ])
              Sorcery
              "Create a 3/3 blue and red Elemental creature token with flying."
              (create_token (token ~keywords:[ Flying ] "Elemental" [ U; R ] 3 3))))
  ; card
      "Capital City"
      ~subtypes:[ Town ]
      ~mana_abilities:
        (colorless
         @ [ Produce_colors { colors = five; all = false; activation_generic = 1 } ])
      ~cycling:(mc ~generic:2 [])
  ; card
      "Cheerful Osteomancer"
      ~subtypes:[ Creature_type "Orc"; Creature_type "Warlock" ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Raise Dead"
              (mc [ B ])
              Sorcery
              "Return target creature card from your graveyard to your hand."
              (Move_object (From_graveyard (`Own_gy_permanent (Has_type Creature), `Hand)))))
  ; card
      "Chromatic Lantern"
      ~mana_abilities:[ Any_color ]
      ~statics:[ grant lands [ Grant_ability Tap_for_any_color ] ]
  ; card
      "Chromatic Orrery"
      ~mana_abilities:[ Colorless { amount = 5; self_damage = 0 } ]
      ~statics:[ Mana_rule `Spend_as_any_color ]
      ~activated:
        [ tap
            (mc ~generic:5 [])
            "Draw for each color among permanents you control"
            (Draw (Controller, Count_colors (Controlled_by You)))
        ]
  ; card
      "Clever Lumimancer"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~triggers:[ magecraft (pump self 2 2) ]
  ; card
      "Coalition Victory"
      ~spell:
        (resolves
           (compare_then
              (Count_basic_land_types lands)
              Eq
              5
              (compare_then (Count_colors creatures) Eq 5 (Win_game Controller))))
  ; card
      "Codie, Ravenous Codex"
      ~subtypes:[ Book; Creature_type "Construct" ]
      ~triggers:
        [ trig
            ~label:"Copy a prepared spell"
            (Trigger_event.cast ~origin:`Prepared Any)
            (Core (copy (Const 1)))
        ]
      ~activated:
        [ tap
            (mc five)
            "Prepare each creature you control"
            (status `Prepare (Matching creatures))
        ]
  ; card
      "Crossroads Village"
      ~subtypes:[ Town ]
      ~mana_abilities:[ Chosen_color ]
      ~land_etb:Always_tapped
      ~statics:[ Entry (Choose [ "White"; "Blue"; "Black"; "Red"; "Green" ]) ]
  ; card
      "Crystal Quarry"
      ~mana_abilities:
        (colorless
         @ [ Produce_colors { colors = five; all = true; activation_generic = 5 } ])
  ; card
      "Defacing Duskmage"
      ~subtypes:[ Creature_type "Dog"; Creature_type "Warlock" ]
      ~extra_keywords:[ Deathtouch ]
      ~faces:
        (Prepare
           (inset
              "Vandal's Edit"
              (mc ~generic:1 [ W; B ])
              Instant
              "Draw two cards. Each player loses 2 life."
              (Sequence [ draw 2; Lose_life (Each Any, Const 2) ])))
      ~triggers:[ prepare_on (Draw_card (Opponent, Some 2)) ]
  ; card "Demonic Tutor" ~spell:(resolves tutor)
  ; card
      "Dirgur Focusmage"
      ~subtypes:[ Creature_type "Djinn"; Creature_type "Monk" ]
      ~faces:
        (Prepare
           (inset
              "Braingeyser"
              (mc ~x_count:1 [ U; U ])
              Sorcery
              "Target player draws X cards."
              (Draw (player_target, X))))
      ~statics:[ reduce ]
      ~triggers:
        [ prepare_on
            (Trigger_event.cast
               ~origin:(`From Hand)
               (And [ spells; Mana_value (Ge, Const 5) ]))
        ]
  ; card
      "Diviner of Victory"
      ~subtypes:[ Creature_type "Dwarf"; Creature_type "Wizard" ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Unwind History"
              (mc ~generic:1 [ U ])
              Sorcery
              "Return target creature an opponent controls with mana value 3 or less to \
               its owner's hand. Surveil 1."
              (Sequence
                 [ Move_object
                     (Bounce
                        (`Creature
                          (And [ Controlled_by Opponent; Mana_value (Le, Const 3) ])))
                 ; Look_at (Surveil 1)
                 ])))
      ~triggers:
        [ trig
            ~label:"Scry or surveil"
            (Player_action (`Either, You))
            (Core (pump self 1 1))
        ]
  ; card
      "Dragonsguard Elite"
      ~subtypes:[ Creature_type "Human"; Creature_type "Druid" ]
      ~triggers:[ magecraft (add_counters Plus_one (Const 1)) ]
      ~activated:
        [ act
            ~label:"Double +1/+1 counters"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:4 [ G; G ] }
            (Core (add_counters Plus_one (Source_counters Plus_one)))
        ]
  ; card
      "Elite Interceptor"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Rejoinder"
              (mc ~generic:1 [ W ])
              Sorcery
              "You may tap or untap target creature.\nDraw a card."
              (Sequence [ status `Choose_tap_state (Target (`Creature Any)); draw 1 ])))
  ; card
      "Emeritus of Conflict"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~extra_keywords:[ First_strike ]
      ~faces:
        (Prepare
           (inset
              "Lightning Bolt"
              (mc [ R ])
              Instant
              "Lightning Bolt deals 3 damage to any target."
              (Deal_damage (Target (`Damageable (Any, Any)), Const 3))))
      ~triggers:[ prepare_on (Trigger_event.cast ~nth_this_turn:3 Any) ]
  ; card
      "Emeritus of Woe"
      ~subtypes:[ Creature_type "Vampire"; Creature_type "Warlock" ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Demonic Tutor"
              (mc ~generic:1 [ B ])
              Sorcery
              "Search your library for a card, put that card into your hand, then \
               shuffle."
              tutor))
      ~triggers:
        [ prepare_on
            ~condition:(Check (Compare (Creatures_died_this_turn, Ge, Const 2)))
            (Step_begins (End_step, You))
        ]
  ; card
      "Extus, Oriq Overlord"
      ~subtypes:[ Creature_type "Human"; Creature_type "Warlock" ]
      ~extra_keywords:[ Double_strike ]
      ~faces:
        (Modal_spell
           (inset
              ~additional_costs:
                [ Sacrifice_for_reduction { filter = Has_type Creature; generic = 2 } ]
              "Awaken the Blood Avatar"
              (mc ~generic:6 [ B; R ])
              Sorcery
              "As an additional cost to cast this spell, you may sacrifice any number of \
               creatures. This spell costs {2} less to cast for each creature sacrificed \
               this way.\n\
               Each opponent sacrifices a creature of their choice. Create a 3/6 black \
               and red Avatar creature token with haste and \"Whenever this token \
               attacks, it deals 3 damage to each opponent.\""
              (Sequence
                 [ Sacrifice_choice
                     { who = Each Opponent; filter = Has_type Creature; count = Const 1 }
                 ; create_token
                     (token
                        "Avatar"
                        [ B; R ]
                        3
                        6
                        ~keywords:[ Haste ]
                        ~abilities:[ Triggered (`Attacks, `Damage_opponents 3) ])
                 ])))
      ~triggers:
        [ magecraft
            (Move_object
               (From_graveyard
                  (`Own_gy_permanent (And [ Has_type Creature; Not Legendary ]), `Hand)))
        ]
  ; card
      "Glamdring, Foe-hammer"
      ~subtypes:[ Equipment ]
      ~faces:
        (Adventure
           (adventure
              "Gleam of Death"
              (mc ~generic:3 [ U ])
              Sorcery
              "Mill six cards, then put all instant and sorcery cards from among them \
               into your hand. (Then exile this card. You may cast the artifact later \
               from exile.)"
              (Sequence
                 [ Mill (Controller, Const 6)
                 ; move_matching ~from_zone:`Previous_cards spells Hand
                 ])))
      ~statics:
        [ Cost_modifier
            { filter = spells
            ; applies_to = You
            ; delta = Scale (-1, Max (Const 0, Greatest_power Attached_to_source))
            }
        ]
      ~activated:
        [ act
            ~label:"Equip {2}"
            ~timing:Sorcery_speed
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [] }
            (Core (Attach_self `Equip))
        ]
  ; card
      "Goblin Glasswright"
      ~subtypes:[ Creature_type "Goblin"; Creature_type "Sorcerer" ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Craft with Pride"
              (mc [ R ])
              Sorcery
              "Create a Treasure token. (It's an artifact with \"{T}, Sacrifice this \
               token: Add one mana of any color.\")"
              (create_token Token_spec.treasure)))
  ; card
      "Gohn, Town of Ruin"
      ~subtypes:[ Town ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ B; G ] ]
  ; card
      "Gongaga, Reactor Town"
      ~subtypes:[ Town ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ R; G ] ]
  ; card
      "Grave Researcher"
      ~subtypes:[ Creature_type "Troll"; Creature_type "Warlock" ]
      ~faces:
        (Prepare
           (inset
              "Reanimate"
              (mc [ B ])
              Sorcery
              "Put target creature card from a graveyard onto the battlefield under your \
               control. You lose life equal to that card's mana value."
              (Sequence
                 [ Move_object
                     (Reanimate
                        { target = `Gy_permanent (Has_type Creature); tapped = false })
                 ; Lose_life (Controller, Previous_mana_value)
                 ])))
      ~triggers:
        [ trig
            ~label:"Surveil, then check for three creature cards"
            (Step_begins (Upkeep, You))
            (Core
               (Sequence
                  [ Look_at (Surveil 1)
                  ; compare_then (Count_graveyard (Has_type Creature)) Ge 3 prepare
                  ]))
        ]
  ; card
      "Guadosalam, Farplane Gateway"
      ~subtypes:[ Town ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ G; U ] ]
  ; card
      "Hexhaven Dueling Arena"
      ~mana_abilities:colorless
      ~activated:
        [ tap
            ~timing:Sorcery_speed
            (mc ~generic:2 [])
            "Prepare a creature that attacked this turn"
            (status `Prepare (Target (`Creature Attacked_this_turn)))
        ; tap
            (mc ~generic:4 [])
            "Prepare a creature"
            (status `Prepare (Target (`Creature Any)))
        ]
  ; card
      "Horizon Explorer"
      ~subtypes:[ Creature_type "Insect"; Creature_type "Scout" ]
      ~statics:[ Entry (Untapped lands) ]
      ~triggers:
        [ trig
            ~label:"Create a Lander"
            (Trigger_event.attacks ~player:You ~per_player:true ())
            (Core
               (create_token
                  { Token_spec.clue with
                    name = "Lander Token"
                  ; subtypes = [ Lander ]
                  ; abilities =
                      [ Search_land
                          { mana = mc ~generic:2 []; filter = Basic; tapped = true }
                      ]
                  }))
        ]
  ; card
      "Infirmary Healer"
      ~subtypes:[ Creature_type "Cat"; Creature_type "Cleric" ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Stream of Life"
              (mc ~x_count:1 [ G ])
              Sorcery
              "Target player gains X life."
              (Gain_life (player_target, X))))
  ; card
      "Insomnia, Crown City"
      ~subtypes:[ Town ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ W; B ] ]
  ; card
      "Ishgard, the Holy See"
      ~subtypes:[ Town ]
      ~faces:
        (Adventure
           (adventure
              "Faith & Grief"
              (mc ~generic:3 [ W; W ])
              Sorcery
              "Return up to two target artifact and/or enchantment cards from your \
               graveyard to your hand. (Then exile this card. You may play the land \
               later from exile.)"
              (Move_object
                 (From_graveyard_up_to
                    (`Own_gy_permanent (Or [ Has_type Artifact; Has_type Enchantment ]), 2)))))
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ W ] ]
  ; card
      "Jadzi, Oracle of Arcavios"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~faces:
        (Modal_spell
           (inset
              "Journey to the Oracle"
              (mc ~generic:2 [ G; G ])
              Sorcery
              "You may put any number of land cards from your hand onto the battlefield. \
               Then if you control eight or more lands, you may discard a card. If you \
               do, return Journey to the Oracle to its owner's hand."
              (Sequence
                 [ put_lands None
                 ; compare_then
                     (Count_objects lands)
                     Ge
                     8
                     (Sequence
                        [ Choose_cards
                            { who = Controller
                            ; from_zone = `Hand
                            ; filter = Any
                            ; min = 0
                            ; max = Some 1
                            ; destination = `Discard
                            ; prompt = "Discard to return this spell to your hand?"
                            ; decline = None
                            }
                        ; compare_then
                            Previous_count
                            Gt
                            0
                            (Move_object (Source (`Stack, `Hand)))
                        ])
                 ])))
      ~triggers:
        [ magecraft
            (Cast_now
               { from_zone = `Reveal_top
               ; filter = Any
               ; cost = mc ~generic:1 []
               ; put_lands = true
               })
        ]
      ~activated:
        [ act
            ~label:"Discard a card to return this creature to hand"
            ~cost:{ Activation_cost.empty with discard_card = true }
            (Core (Move_object (Source (`Battlefield, `Hand))))
        ]
  ; card
      "Kellan, the Kid"
      ~subtypes:[ Creature_type "Human"; Creature_type "Faerie"; Creature_type "Rogue" ]
      ~extra_keywords:[ Flying; Lifelink ]
      ~triggers:
        [ trig
            ~label:"Cast a permanent or put a land onto the battlefield"
            (Trigger_event.cast ~origin:`Outside_hand ~amount:`Mana_value Any)
            (Core
               (Sequence
                  [ Cast_now
                      { from_zone = `Hand
                      ; filter = And [ Permanent; Mana_value (Le, Trigger_amount) ]
                      ; cost = mc []
                      ; put_lands = false
                      }
                  ; compare_then Previous_count Eq 0 (put_lands (Some 1))
                  ]))
        ]
  ; card
      "Leech Collector"
      ~subtypes:[ Creature_type "Human"; Creature_type "Warlock" ]
      ~faces:
        (Prepare
           (inset
              "Bloodletting"
              (mc [ B ])
              Sorcery
              "Each opponent loses 2 life."
              (Lose_life (Each Opponent, Const 2))))
      ~triggers:[ prepare_on (Life_change (You, `First_gain)) ]
  ; card
      "Leonin Lightscribe"
      ~subtypes:[ Creature_type "Cat"; Creature_type "Cleric" ]
      ~triggers:[ magecraft (pump (Matching creatures) 1 1) ]
  ; card
      "Leyline of the Guildpact"
      ~mana_cost_override:(mc ~hybrid:[ G, W; G, U; B, G; R, G ] [])
      ~statics:
        [ Opening_hand_battlefield
        ; grant (And [ Controlled_by You; Not (Has_type Land) ]) [ Set_colors five ]
        ; grant
            lands
            (List.map
               [ Basic_land_type.Plains; Island; Swamp; Mountain; Forest ]
               ~f:(fun ty -> Static_mod.Add_basic_land_type ty))
        ]
  ; card
      "Lindblum, Industrial Regency"
      ~subtypes:[ Town ]
      ~faces:
        (Adventure
           (adventure
              "Mage Siege"
              (mc ~generic:2 [ R ])
              Instant
              "Create a 0/1 black Wizard creature token with \"Whenever you cast a \
               noncreature spell, this token deals 1 damage to each opponent.\""
              (create_token
                 (token
                    "Wizard"
                    [ B ]
                    0
                    1
                    ~abilities:
                      [ Triggered (`Cast (Not (Has_type Creature)), `Damage_opponents 1) ]))))
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ R ] ]
  ; card
      "Lluwen, Exchange Student"
      ~subtypes:[ Creature_type "Elf"; Creature_type "Druid" ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Pest Friend"
              (mc ~hybrid:[ B, G ] [])
              Sorcery
              "Create a 1/1 black and green Pest creature token with \"Whenever this \
               token attacks, you gain 1 life.\""
              (create_token
                 (token
                    "Pest"
                    [ B; G ]
                    1
                    1
                    ~abilities:[ Triggered (`Attacks, `Gain_life 1) ]))))
      ~activated:
        [ act
            ~label:"Exile a creature card to prepare"
            ~timing:Sorcery_speed
            ~cost:
              { Activation_cost.empty with
                exile_gy_cards = 1
              ; exile_gy_filter = Has_type Creature
              }
            (Core prepare)
        ]
  ; card
      "Maelstrom Artisan"
      ~subtypes:[ Creature_type "Minotaur"; Creature_type "Sorcerer" ]
      ~extra_keywords:[ Haste ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Rocket Volley"
              (mc ~generic:1 [ R ])
              Sorcery
              "Destroy target nonbasic land."
              (destroy (`Permanent (And [ Has_type Land; Not Basic ])))))
  ; card
      "Midgar, City of Mako"
      ~subtypes:[ Town ]
      ~faces:
        (Adventure
           (adventure
              "Reactor Raid"
              (mc ~generic:2 [ B ])
              Sorcery
              "You may sacrifice an artifact or creature. If you do, draw two cards. \
               (Then exile this card. You may play the land later from exile.)"
              (Sequence
                 [ Choose_cards
                     { who = Controller
                     ; from_zone = `Battlefield
                     ; filter = Or [ Has_type Artifact; Has_type Creature ]
                     ; min = 0
                     ; max = Some 1
                     ; destination = `Sacrifice
                     ; prompt = "Sacrifice an artifact or creature?"
                     ; decline = None
                     }
                 ; compare_then Previous_count Gt 0 (draw 2)
                 ])))
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ B ] ]
  ; card
      "Naktamun Lorespinner"
      ~subtypes:[ Creature_type "Jackal"; Creature_type "Wizard" ]
      ~faces:
        (Prepare
           (inset
              "Wheel of Fortune"
              (mc ~generic:2 [ R ])
              Sorcery
              "Each player discards their hand, then draws seven cards."
              (Sequence
                 [ Discard { who = Each Any; count = Recipient_hand_size; filter = Any }
                 ; Draw (Each Any, Const 7)
                 ])))
      ~triggers:
        [ prepare_on
            ~condition:(Check (Compare (Smallest_hand_size, Le, Const 1)))
            (Step_begins (Upkeep, You))
        ]
  ; card
      "Pigment Wrangler"
      ~subtypes:[ Creature_type "Orc"; Creature_type "Sorcerer" ]
      ~extra_keywords:[ Flying ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Striking Palette"
              (mc [ R ])
              Sorcery
              "When you next cast an instant or sorcery spell this turn, copy that \
               spell. You may choose new targets for the copy."
              (copy_next (Const 1))))
  ; card
      "Prismari, the Inspiration"
      ~subtypes:[ Creature_type "Elder"; Creature_type "Dragon" ]
      ~extra_keywords:[ Flying; Ward_life 5 ]
      ~statics:[ grant_spells `Storm ]
  ; card
      "Professor Onyx"
      ~subtypes:[ Planeswalker_type "Liliana" ]
      ~is_planeswalker:true
      ~statics:[ Entry (Counters (Loyalty, Const 5)) ]
      ~triggers:[ magecraft (drain 2) ]
      ~activated:
        [ loyalty
            1
            "Look at the top three cards"
            (Sequence
               [ Lose_life (Controller, Const 1)
               ; Look_at (Choose_from_top { look = 3; take = 1; rest = `Graveyard })
               ])
        ; loyalty
            (-3)
            "Each opponent sacrifices a creature with greatest power"
            (Sacrifice_choice
               { who = Each Opponent
               ; count = Const 1
               ; filter =
                   And
                     [ Has_type Creature
                     ; Power
                         ( Eq
                         , Greatest_power
                             (And [ Controlled_by Affected_player; Has_type Creature ]) )
                     ]
               })
        ; loyalty
            (-8)
            "Each opponent discards or loses 3 life seven times"
            (Sequence
               (List.init 7 ~f:(fun i ->
                  Core_effect.Sequence
                    [ Choose_cards
                        { who = Each Opponent
                        ; from_zone = `Hand
                        ; filter = Any
                        ; min = 0
                        ; max = Some 1
                        ; destination = `Discard
                        ; prompt = sprintf "Discard a card or lose 3 life (%d/7)" (i + 1)
                        ; decline = Some "Lose 3 life"
                        }
                    ; Lose_life (Previous_decliners, Const 3)
                    ])))
        ]
  ; card
      "Pyre Rhymer"
      ~subtypes:[ Creature_type "Elemental"; Creature_type "Sorcerer" ]
      ~extra_keywords:[ Prowess ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Molten Tide"
              (mc [ R ])
              Instant
              "Until end of turn, whenever you tap a Mountain for mana, add an \
               additional {R}."
              (Schedule_delayed_trigger
                 { event = Tapped_for_mana_this_turn (Has_basic_land_type Mountain)
                 ; whose = You
                 ; controller = Controller
                 ; source_zone = None
                 ; label = "Additional red mana"
                 ; body = make_red 1
                 })))
  ; card
      "Rabanastre, Royal City"
      ~subtypes:[ Town ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ R; W ] ]
  ; card
      "Ral, Storm Conduit"
      ~subtypes:[ Planeswalker_type "Ral" ]
      ~is_planeswalker:true
      ~statics:[ Entry (Counters (Loyalty, Const 4)) ]
      ~triggers:
        [ magecraft (Deal_damage (Target (`Damageable (Opponent, Planeswalker)), Const 1))
        ]
      ~activated:
        [ loyalty 2 "Scry 1" (Look_at (Scry 1))
        ; loyalty (-2) "Copy your next instant or sorcery" (copy_next (Const 1))
        ]
  ; card
      "Scheming Silvertongue"
      ~subtypes:[ Creature_type "Vampire"; Creature_type "Warlock" ]
      ~extra_keywords:[ Flying; Lifelink ]
      ~faces:
        (Prepare
           (inset
              "Sign in Blood"
              (mc [ B; B ])
              Sorcery
              "Target player draws two cards and loses 2 life."
              (Sequence
                 [ Draw (player_target, Const 2); Lose_life (player_target, Const 2) ])))
      ~triggers:
        [ prepare_on
            ~condition:(Check (Compare (Life_gained_this_turn, Ge, Const 2)))
            (Step_begins (Postcombat_main, You))
        ]
  ; card
      "Sedgemoor Witch"
      ~subtypes:[ Creature_type "Human"; Creature_type "Warlock" ]
      ~extra_keywords:[ Menace; Ward_life 3 ]
      ~triggers:
        [ magecraft
            (create_token
               (token "Pest" [ B; G ] 1 1 ~abilities:[ Triggered (`Dies, `Gain_life 1) ]))
        ]
  ; card
      "Sharlayan, Nation of Scholars"
      ~subtypes:[ Town ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ W; U ] ]
  ; card
      "Skycoach Conductor"
      ~subtypes:[ Creature_type "Bird"; Creature_type "Pilot" ]
      ~extra_keywords:[ Flash; Flying; Vigilance ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "All Aboard"
              (mc [ U ])
              Instant
              "Exile target non-Pilot creature you control, then return that card to the \
               battlefield under its owner's control."
              (Move_object
                 (Flicker
                    (`Creature
                      (And
                         [ Controlled_by You; Not (Has_subtype (Creature_type "Pilot")) ]))))))
  ; card
      "Skycoach Waypoint"
      ~mana_abilities:colorless
      ~activated:
        [ tap
            (mc ~generic:3 [])
            "Prepare a creature"
            (status `Prepare (Target (`Creature Any)))
        ]
  ; card
      "Spell Satchel"
      ~triggers:[ magecraft (add_counters (Generic "book") (Const 1)) ]
      ~activated:
        [ act
            ~label:"Remove a book counter: Add {C}"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; remove_counters = Some (Generic "book", 1)
              }
            (Core
               (Add_mana
                  { mana = Fixed Colorless; amount = Const 1; retention = Until_step_end }))
        ; act
            ~label:"Remove three book counters: Draw a card"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:3 []
              ; tap_self = true
              ; remove_counters = Some (Generic "book", 3)
              }
            (Core (draw 1))
        ]
  ; card
      "Spelunking"
      ~statics:[ Entry (Untapped lands) ]
      ~triggers:
        [ etb
            "Draw a card and put a land onto the battlefield"
            (Sequence
               [ draw 1
               ; put_lands (Some 1)
               ; compare_then (Previous_matching (Has_subtype Cave)) Gt 0 (gain 4)
               ])
        ]
  ; card
      "Spiritcall Enthusiast"
      ~subtypes:[ Creature_type "Cat"; Creature_type "Cleric" ]
      ~faces:
        (Prepare
           (inset
              "Scrollboost"
              (mc ~generic:1 [ W ])
              Sorcery
              "One or two target creatures each get +2/+2 until end of turn."
              (pump (One_or_two (`Creature Any)) 2 2)))
      ~triggers:
        [ prepare_on (Trigger_event.enters ~controller:You ~once_per_batch:true Token) ]
  ; card
      "Starting Town"
      ~subtypes:[ Town ]
      ~land_etb:(Untapped_first_turns 3)
      ~mana_abilities:
        (colorless
         @ [ Colored_amount
               { colors = []
               ; any_color = true
               ; amount = 1
               ; life_cost = 1
               ; sacrifice_self = false
               }
           ])
  ; card
      "Stensian Sanguinist"
      ~subtypes:[ Creature_type "Vampire"; Creature_type "Cleric" ]
      ~faces:
        (Prepare
           (inset
              "Exsanguinate"
              (mc ~x_count:1 [ B; B ])
              Sorcery
              "Each opponent loses X life. You gain life equal to the life lost this way."
              (Sequence
                 [ Lose_life (Each Opponent, X); Gain_life (Controller, Previous_count) ])))
      ~triggers:
        [ trig
            ~label:"Grant deathtouch"
            (Trigger_event.attacks ~player:You ())
            (Core
               (Sequence
                  [ this_turn (Target (`Creature Any)) [ Add_keyword Deathtouch ]
                  ; Schedule_delayed_trigger
                      { event = Combat_damage_this_combat (`Creature Any)
                      ; whose = Any
                      ; controller = Controller
                      ; source_zone = None
                      ; label = "Become prepared"
                      ; body = prepare
                      }
                  ]))
        ]
  ; card
      "Stingerquill Voxmancer"
      ~subtypes:[ Creature_type "Goblin"; Creature_type "Sorcerer" ]
      ~mana_cost_override:(mc ~hybrid:[ B, R ] [])
      ~faces:
        (Prepare
           (inset
              "Vicious Verse"
              (mc ~hybrid:[ B, R ] [])
              Sorcery
              "Vicious Verse deals 1 damage to target opponent."
              (Deal_damage (Target (`Player Opponent), Const 1))))
      ~triggers:
        [ prepare_on
            ~condition:
              (Check (Compare (Count_objects (And [ Self; Prepared ]), Eq, Const 0)))
            (Step_begins (Upkeep, You))
        ]
  ; card
      "Storm Skreelix"
      ~subtypes:[ Creature_type "Drake"; Creature_type "Horror" ]
      ~extra_keywords:[ Flying ]
      ~statics:[ reduce ]
      ~triggers:
        [ trig
            ~label:"Instant or sorcery"
            (Trigger_event.cast spells)
            (Core (pump self 2 0))
        ]
  ; card
      "Stormcatch Mentor"
      ~subtypes:[ Creature_type "Otter"; Creature_type "Wizard" ]
      ~extra_keywords:[ Haste; Prowess ]
      ~statics:[ reduce ]
  ; card
      "Tendrils of Agony"
      ~extra_keywords:[ Storm ]
      ~spell:(resolves (Sequence [ Lose_life (player_target, Const 2); gain 2 ]))
  ; card
      "The Gold Saucer"
      ~subtypes:[ Town ]
      ~mana_abilities:colorless
      ~activated:
        [ tap
            (mc ~generic:2 [])
            "Flip a coin for a Treasure"
            (Sequence
               [ Randomize `Coin
               ; compare_then Previous_count Eq 1 (create_token Token_spec.treasure)
               ])
        ; act
            ~label:"Sacrifice two artifacts: Draw a card"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:3 []
              ; tap_self = true
              ; sacrifice_artifacts = 2
              }
            (Core (draw 1))
        ]
  ; card
      "The Wandering Minstrel"
      ~subtypes:[ Creature_type "Human"; Creature_type "Bard" ]
      ~statics:[ Entry (Untapped lands) ]
      ~triggers:
        [ trig
            ~label:"The Minstrel's Ballad"
            (Step_begins (Begin_combat, You))
            ~condition:
              (Check
                 (Compare (Count_objects (And [ lands; Has_subtype Town ]), Ge, Const 5)))
            (Core (create_token (token "Elemental" five 2 2)))
        ]
      ~activated:
        [ act
            ~label:"Boost other creatures for each Town"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:3 five }
            (let n = Quantity.Count_objects (And [ lands; Has_subtype Town ]) in
             Core
               (this_turn (Matching (And [ creatures; Not Self ])) [ Modify_pt (n, n) ]))
        ]
  ; card
      "Thunderclap Drake"
      ~subtypes:[ Creature_type "Drake" ]
      ~extra_keywords:[ Flying ]
      ~statics:[ reduce ]
      ~activated:
        [ act
            ~label:"Copy your next instant or sorcery for each commander cast"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:2 [ U ]
              ; sacrifice_self = true
              }
            (Core (copy_next Commander_casts))
        ]
  ; card
      "Timeless Lotus"
      ~land_etb:Always_tapped
      ~mana_abilities:
        [ Produce_colors { colors = five; all = true; activation_generic = 0 } ]
  ; card
      "Treno, Dark City"
      ~subtypes:[ Town ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ U; B ] ]
  ; card
      "Twinning Staff"
      ~statics:[ Replace (`Additional_copies 1) ]
      ~activated:
        [ tap
            (mc ~generic:7 [])
            "Copy an instant or sorcery you control"
            (Copy_spell
               { spell = `Spell (And [ spells; Controlled_by You ]); count = Const 1 })
        ]
  ; card
      "Veyran, Voice of Duality"
      ~subtypes:[ Creature_type "Efreet"; Creature_type "Wizard" ]
      ~statics:[ Additional_spell_triggers spells ]
      ~triggers:[ magecraft (pump self 1 1) ]
  ; card
      "Warp Speed"
      ~statics:
        [ Entry (Untapped lands)
        ; Activation_cost_modifier
            { filter = Self; reduction = Count_distinct_names lands; minimum = 0 }
        ]
      ~triggers:
        [ etb
            "Search for a basic land or Planet"
            (search_and_reveal
               ~to_zone:Hand
               (Or [ And [ Has_type Land; Basic ]; Has_subtype Planet ]))
        ]
      ~activated:
        [ act
            ~label:"Strange new worlds"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:7 [ U; U ]
              ; sacrifice_self = true
              }
            (Core (draw 2))
        ]
  ; card
      "Witherbloom Apprentice"
      ~subtypes:[ Creature_type "Human"; Creature_type "Druid" ]
      ~triggers:[ magecraft (drain 1) ]
  ; card
      "Witherbloom Pledgemage"
      ~subtypes:[ Creature_type "Treefolk"; Creature_type "Warlock" ]
      ~mana_cost_override:(mc ~generic:3 ~hybrid:[ B, G; B, G ] [])
      ~triggers:[ magecraft (gain 1) ]
  ; card
      "Wizards of Thay"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~statics:
        [ reduce
        ; Grant_cast_keyword
            { filter = Has_type Sorcery; keyword = `Flash; applies_to = You }
        ]
      ~triggers:
        [ trig
            ~label:"Myriad"
            (Trigger_event.attacks ~attacker:Self ())
            (Core
               (Create_copy
                  { who = Controller
                  ; copy = `Attacking_other_opponents
                  ; tapped = true
                  ; nonlegendary = false
                  ; base_pt = None
                  }))
        ]
  ; card
      "Zaffai, Thunder Conductor"
      ~subtypes:[ Creature_type "Human"; Creature_type "Shaman" ]
      ~triggers:
        [ magecraft
            (Sequence
               [ Look_at (Scry 1)
               ; compare_then
                   Trigger_amount
                   Ge
                   5
                   (create_token (token "Elemental" [ U; R ] 4 4))
               ; compare_then
                   Trigger_amount
                   Ge
                   10
                   (Deal_damage (Random_player Opponent, Const 10))
               ])
        ]
  ]
;;

(* One set of portable instructions serves the preset, imported lists, and copies cast by
   a different player. The printing controls the Visit lights. *)
let circus_defs =
  let open Card.Color in
  let open Core_effect in
  let card = base_def ~coverage:Full in
  let spell ?alt_costs ?additional_costs name body =
    card ?alt_costs ?additional_costs name ~spell:(resolves body)
  in
  let spells = Object_filter.Or [ Has_type Instant; Has_type Sorcery ] in
  let yours filter = Object_filter.And [ Controlled_by You; filter ] in
  let on_spell label body = trig ~label (Trigger_event.cast spells) (Core body) in
  let etb label body = trig ~label (Trigger_event.enters Self) (Core body) in
  let creature ?(extra_keywords = []) ?statics ?activated ?triggers name types =
    card
      name
      ~subtypes:(List.map types ~f:(fun s -> Subtype.Creature_type s))
      ~extra_keywords
      ?statics
      ?activated
      ?triggers
  in
  let token ?(types = [ Card.Card_type.Creature ]) ?(keywords = []) subtypes colors p t
    : Token_spec.t
    =
    { name = String.concat ~sep:" " subtypes ^ " Token"
    ; types
    ; subtypes = List.map subtypes ~f:(fun s -> Subtype.Creature_type s)
    ; colors
    ; power = Some p
    ; toughness = Some t
    ; keywords
    ; tapped = false
    ; abilities = []
    }
  in
  let treasure = create_token Token_spec.treasure in
  let draw n = Draw (Controller, Const n) in
  let loot who =
    Sequence [ Draw (who, Const 2); Discard { who; count = Const 2; filter = Any } ]
  in
  let rummage name n =
    spell
      ~additional_costs:[ Discard_card ]
      name
      (if Int.equal n 0
       then draw 2
       else Sequence [ draw 2; create_token ~count:(Const n) Token_spec.treasure ])
  in
  let modal n header modes =
    Modal { header; presentation = `Printed; min_choices = n; max_choices = n; modes }
  in
  let player : Recipient.player = Target (`Player Any) in
  let creature_target = `Creature Object_filter.Any in
  let damage n = Deal_damage (Target (`Damageable (Any, Any)), Const n) in
  let damage_creature n = Deal_damage (Target creature_target, Const n) in
  let destroy_artifact = destroy (`Permanent (Has_type Artifact)) in
  let opponents n = damage_each ~players:(Each Opponent) (Const n) in
  let ritual n =
    Add_mana { mana = Fixed (Color R); amount = Const n; retention = Until_step_end }
  in
  let extra_turn = Extra (`Turn Controller) in
  let select look take = Look_at (Choose_from_top { look; take; rest = `Bottom }) in
  let search
    ?(who = Recipient.Controller)
    ?(by_controller = false)
    ?(shuffle = true)
    ?(reveal = true)
    filter
    to_zone
    =
    Search_library
      { who
      ; filter
      ; to_zone
      ; to_top = true
      ; tapped = false
      ; count = 1
      ; reveal
      ; optional = false
      ; shuffle
      ; by_controller
      }
  in
  let wish ty prompt =
    Sequence
      [ Choose_cards
          { who = Controller
          ; from_zone = `Wishboard
          ; filter = Has_type ty
          ; min = 0
          ; max = Some 1
          ; destination = `Hand
          ; prompt
          ; decline = Some "Decline"
          }
      ; Move_object (Source (`Stack, `Exile))
      ]
  in
  let gain = Effect.Core (Gain_life (Controller, Const 1)) in
  let owned_creatures = yours (Has_type Creature) in
  let foe_creatures = Object_filter.And [ Has_type Creature; Controlled_by Opponent ] in
  let your_target = Recipient.Target (`Creature (Controlled_by You)) in
  let open_ride = Move_object Open_attraction in
  let sticker =
    Coverage_tier.Partial
      "Sticker placement requires Unfinity sticker sheets (not modeled)"
  in
  let visit ?(coverage = Coverage_tier.Full) name body =
    base_def
      ~coverage
      name
      ~subtypes:[ Attraction ]
      ~triggers:
        [ trig ~label:("Visit — " ^ name) (Object_action (`Visit, Self)) (Core body) ]
  in
  let pump n = this_turn (Matching owned_creatures) [ Modify_pt (Const n, Const 0) ] in
  let on_roll ?condition label body =
    trig ~label ?condition (Player_action (`Roll, You)) (Core body)
  in
  let level cost n =
    act
      ~label:(sprintf "Level %d" n)
      ~timing:Sorcery_speed
      ~cost:
        { Activation_cost.empty with
          mana = cost
        ; requires = Compare (Source_level, Eq, Const (n - 1))
        }
      (Core (Set_status { target = Matching Self; action = `Gain_level; up_to = None }))
  in
  let advantage = Static_def.Replace `Ignore_lowest in
  let luck = Counter_kind.Generic "luck" in
  let when_at_least q n body =
    If { cond = Check (Compare (q, Ge, Const n)); then_ = body; else_ = Nop }
  in
  let midway = Counter_kind.Generic "midway" in
  let cast_now from_zone filter =
    Cast_now { from_zone; filter; cost = Cr_mana_cost.zero; put_lands = false }
  in
  let mastery exile =
    Sequence
      [ exile
      ; cast_now `Copies_of_previous spells
      ; Move_object (Source (`Stack, `Exile))
      ]
  in
  let animate target =
    Sequence
      [ Apply_continuous
          { target
          ; mods = [ Add_type Creature; Set_base_pt (Const 0, Const 0) ]
          ; duration = Permanent_indefinite
          }
      ; add_counters ~target:Previous_permanents Plus_one (Const 4)
      ]
  in
  let noncreature_artifact = yours (And [ Has_type Artifact; Not (Has_type Creature) ]) in
  let delayed_move ?(if_present = false) ~whose ~zone ~label action =
    let links = if if_present then `Previous_if_present else `Previous in
    Schedule_delayed_trigger
      { event = Linked_step (End_step, zone, links)
      ; whose
      ; controller = Controller
      ; source_zone = None
      ; label
      ; body = Move_object (Linked action)
      }
  in
  let first_mate =
    { (token [ "Monkey"; "Pirate" ] [ R ] 2 1) with name = "First Mate Ragavan" }
  in
  let tap_for_spells kind amount =
    grant
      (yours (Has_type kind))
      [ Grant_ability (Tap_for_spells { amount; types = [ Instant; Sorcery ] }) ]
  in
  let suspend time cost = Alt_cost.Suspend { time; cost; no_mana_cost = true } in
  let blast n = damage_each ~players:(Each Opponent) ~objects:foe_creatures (Const n) in
  [ spell ~alt_costs:[ suspend 4 (mc [ U ]) ] "Ancestral Vision" (Draw (player, Const 3))
  ; spell
      ~alt_costs:[ suspend 3 (mc ~generic:1 [ U; U ]) ]
      "Inevitable Betrayal"
      (search
         ~who:(Target (`Player Opponent))
         ~by_controller:true
         ~reveal:false
         (Has_type Creature)
         Battlefield)
  ; spell
      ~alt_costs:[ Foretell (mc ~generic:4 [ R; R ]) ]
      "Delayed Blast Fireball"
      (If { cond = Cast_from Exile; then_ = blast 5; else_ = blast 2 })
  ; spell
      "Ensnared by the Mara"
      (Choose_in_turn
         { who = Each Opponent
         ; header = "Face a villainous choice"
         ; choices =
             [ ( "Exile through the first nonland card. The caster may cast it for free."
               , Sequence
                   [ Move_object
                       (Exile_top (Each Affected_player, `Until (Not (Has_type Land))))
                   ; cast_now `Last_exiled (Not (Has_type Land))
                   ] )
             ; ( "Exile four cards and take damage equal to their total mana value."
               , Sequence
                   [ Move_object (Exile_top (Each Affected_player, `Count (Const 4)))
                   ; Deal_damage (Affected_player, Previous_mana_value)
                   ] )
             ]
         })
  ; card
      "Fiery Inscription"
      ~triggers:
        [ etb "The Ring tempts you" (Player_rule `Ring_tempts)
        ; on_spell "Deal 2 damage to each opponent" (opponents 2)
        ]
  ; creature
      "Galazeth Prismari"
      [ "Elder"; "Dragon" ]
      ~extra_keywords:[ Flying ]
      ~triggers:[ etb "Create a Treasure" treasure ]
      ~statics:[ tap_for_spells Artifact 1 ]
  ; card
      "Resonating Lute"
      ~statics:[ tap_for_spells Land 2 ]
      ~activated:
        [ act
            ~label:"Draw a card"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; requires = Compare (Controller_hand_size, Ge, Const 7)
              }
            (Core (draw 1))
        ]
  ; creature
      "Baral and Kari Zev"
      [ "Human" ]
      ~extra_keywords:[ First_strike; Menace ]
      ~triggers:
        [ trig
            ~label:"Cast a lesser spell or create First Mate Ragavan"
            ~condition:
              (Enabled (Compare (Instants_sorceries_cast_this_turn, Eq, Const 1)))
            (Trigger_event.cast ~amount:`Mana_value spells)
            (Core
               (Sequence
                  [ cast_now `Hand_sharing_type (Mana_value (Lt, Trigger_amount))
                  ; If
                      { cond = Check (Compare (Previous_count, Eq, Const 0))
                      ; else_ = Nop
                      ; then_ =
                          Sequence
                            [ Create_token
                                { who = Controller
                                ; tokens = `Legendary first_mate
                                ; count = Const 1
                                }
                            ; this_turn Previous_permanents [ Add_keyword Haste ]
                            ]
                      }
                  ]))
        ]
  ; creature
      "Knuckles the Echidna"
      [ "Echidna"; "Warrior" ]
      ~extra_keywords:[ Double_strike; Trample; Haste ]
      ~triggers:
        [ trig
            ~label:"Create a Treasure"
            (Deals_damage
               { pattern = To_player_from_group owned_creatures
               ; kind = Combat
               ; exact_amount = None
               })
            (Core treasure)
        ; trig
            ~label:"Treasure Hunter"
            ~condition:
              (Check (Compare (Count_objects (yours (Has_type Artifact)), Ge, Const 30)))
            (Step_begins (Upkeep, You))
            (Core (Win_game Controller))
        ]
  ; visit
      "Hall of Mirrors"
      (Create_copy
         { who = Controller
         ; copy =
             `Onto_others
               (`Creature (Controlled_by You), owned_creatures, Until_end_of_turn)
         ; tapped = false
         ; nonlegendary = true
         ; base_pt = None
         })
  ; visit
      "Swinging Ship"
      (Extra
         (`After_first_combat
           ( "Untap creatures that attacked this turn"
           , untap (Matching (And [ Has_type Creature; Attacked_this_turn ])) )))
  ; card
      "Tunnel of Love"
      ~subtypes:[ Attraction ]
      ~triggers:
        [ trig
            ~label:"Visit — Tunnel of Love"
            (Object_action (`Visit, Self))
            (Special Tunnel_of_love)
        ]
  ; creature
      "Myra the Magnificent"
      [ "Human"; "Performer" ]
      ~triggers:
        [ trig
            ~label:"Open an Attraction"
            (Trigger_event.cast ~origin:(`From Hand) spells)
            (Core open_ride)
        ]
      ~activated:
        [ act
            ~label:"Exile a spell and put a midway counter on an Attraction"
            ~cost:{ Activation_cost.empty with mana = mc ~x_count:1 []; tap_self = true }
            (Core
               (Sequence
                  [ Move_object
                      (Exile_card (`Own_gy_card (And [ spells; Mana_value (Eq, X) ])))
                  ; Schedule_delayed_trigger
                      { event =
                          Visit_chosen
                            ( yours
                                (And [ Has_subtype Attraction; Not (Has_counter midway) ])
                            , midway )
                      ; whose = You
                      ; controller = Controller
                      ; source_zone = Some Battlefield
                      ; label = "Copy the exiled card"
                      ; body = cast_now `Copies_of_linked spells
                      }
                  ]))
        ]
  ; visit
      "Storybook Ride"
      (Sequence
         [ Exile_impulse
             { count = Visits_this_turn
             ; duration = Some Until_end_of_turn
             ; free_cast = false
             }
         ; delayed_move
             ~if_present:true
             ~whose:Any
             ~zone:Exile
             ~label:"Put the remaining cards on the bottom"
             `Bottom
         ])
  ; visit
      "Haunted House"
      (Sequence
         [ Move_object
             (Reanimate { target = `Own_gy_permanent (Has_type Creature); tapped = false })
         ; Apply_continuous
             { target = Previous_permanents
             ; mods = [ Add_keyword Haste ]
             ; duration = Permanent_indefinite
             }
         ; delayed_move
             ~whose:You
             ~zone:Battlefield
             ~label:"Exile the returned creature"
             `Exile
         ])
  ; spell
      "Mizzix's Mastery"
      ~alt_costs:
        [ overload
            (mc ~generic:5 [ R; R; R ])
            (Core
               (mastery (move_matching ~from_zone:(`Graveyards Controller) spells Exile)))
        ]
      (mastery (Move_object (Exile_card (`Own_gy_card spells))))
  ; spell
      "Rise and Shine"
      ~alt_costs:
        [ overload
            (mc ~generic:4 [ U; U ])
            (Core (animate (Matching noncreature_artifact)))
        ]
      (animate (Target (`Permanent noncreature_artifact)))
  ; creature
      "Bamboozling Beeble"
      [ "Beeble" ]
      ~extra_keywords:[ Protection_from_creature_type "Robot" ]
      ~activated:
        [ act
            ~label:"Choose a die to ignore on the next roll"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 []; tap_self = true }
            (Core (Randomize (`Next_ignore player)))
        ]
  ; card
      "Barbarian Class"
      ~subtypes:[ Class ]
      ~statics:
        [ advantage
        ; grant
            ~cond:(Compare (Source_level, Ge, Const 3))
            owned_creatures
            [ Add_keyword Haste ]
        ]
      ~activated:[ level (mc ~generic:1 [ R ]) 2; level (mc ~generic:2 [ R ]) 3 ]
      ~triggers:
        [ on_roll
            ~condition:(Enabled (Compare (Source_level, Ge, Const 2)))
            "Grant +2/+0 and menace"
            (this_turn your_target [ Modify_pt (Const 2, Const 0); Add_keyword Menace ])
        ]
  ; base_def
      ~coverage:sticker
      "Command Performance"
      ~spell:
        (resolves
           (modal
              2
              "Choose two"
              [ "Open an Attraction", open_ride
              ; "Roll to visit your Attractions", Randomize `Visit
              ; "Get two tickets", Counters (On_player (Controller, `Ticket), Const 2)
              ; "Put a sticker on a nonland permanent you own (not modeled)", Nop
              ]))
  ; creature
      "Monitor Monitor"
      [ "Human"; "Employee" ]
      ~statics:[ Replace (`Reroll (mc ~generic:1 [])) ]
      ~triggers:[ etb "Open an Attraction" open_ride ]
  ; creature "Pixie Guide" [ "Faerie" ] ~extra_keywords:[ Flying ] ~statics:[ advantage ]
  ; creature
      "Vedalken Squirrel-Whacker"
      [ "Vedalken"; "Guest" ]
      ~statics:[ Entry (Roll_base_pt 6); Replace (`Exchange_base_pt 6) ]
  ; creature
      "Wyll, Blade of Frontiers"
      [ "Human"; "Warlock" ]
      ~statics:[ advantage ]
      ~triggers:
        [ on_roll "Put a +1/+1 counter on this creature" (add_counters Plus_one (Const 1))
        ]
  ; visit
      "Balloon Stand"
      (modal
         1
         "Choose one"
         [ ( "Create a Balloon"
           , create_token (token ~keywords:[ Flying ] [ "Balloon" ] [ R ] 1 1) )
         ; ( "Sacrifice a Balloon to give target creature flying"
           , Sequence
               [ Choose_cards
                   { who = Controller
                   ; from_zone = `Battlefield
                   ; filter = Has_subtype (Creature_type "Balloon")
                   ; min = 1
                   ; max = Some 1
                   ; destination = `Sacrifice
                   ; prompt = "Sacrifice a Balloon"
                   ; decline = None
                   }
               ; when_at_least
                   Previous_count
                   1
                   (this_turn (Target creature_target) [ Add_keyword Flying ])
               ] )
         ])
  ; visit
      "Bounce Chamber"
      (Choose_cards
         { who = Controller
         ; from_zone = `Battlefield
         ; filter = And [ foe_creatures; Toughness (Eq, Least_toughness foe_creatures) ]
         ; min = 1
         ; max = Some 1
         ; destination = `Hand
         ; prompt = "Return a creature with the lowest toughness"
         ; decline = None
         })
  ; visit
      "Bumper Cars"
      (this_turn (Target creature_target) [ Grant_ability Must_be_blocked ])
  ; visit
      "Clown Extruder"
      (create_token (token ~types:[ Artifact; Creature ] [ "Clown"; "Robot" ] [ W ] 1 1))
  ; visit "Concession Stand" (create_token Token_spec.food)
  ; visit ~coverage:sticker "Costume Shop" Nop
  ; visit
      "Drop Tower"
      (Apply_continuous
         { target = Target creature_target
         ; mods = [ Add_keyword Flying ]
         ; duration = Until_end_of_turn_or_roll 1
         })
  ; visit
      "Ferris Wheel"
      (Set_status
         { target = Target (`Creature (Not Phased_by_source))
         ; action = `Phase_until_visit 3
         ; up_to = None
         })
  ; visit
      "Foam Weapons Kiosk"
      (Sequence
         [ add_counters ~target:your_target Plus_one (Const 1)
         ; this_turn your_target [ Add_keyword Vigilance ]
         ])
  ; visit "Fortune Teller" (Look_at (Scry 1))
  ; visit "Information Booth" (draw 1)
  ; visit "Kiddie Coaster" (pump 1)
  ; visit
      "Merry-Go-Round"
      (this_turn
         (Matching (And [ owned_creatures; Power (Le, Const 2) ]))
         [ Add_keyword Horsemanship ])
  ; visit
      "Pick-a-Beeble"
      (Sequence
         [ Randomize (`Die 6)
         ; add_counters luck Previous_count
         ; treasure
         ; when_at_least
             (Source_counters luck)
             6
             (Sequence
                [ create_token ~count:(Const 2) Token_spec.treasure
                ; Move_object (Source (`Battlefield, `Sacrifice))
                ; open_ride
                ])
         ])
  ; visit "Roller Coaster" (pump 2)
  ; visit
      "Spinny Ride"
      (Set_status
         { target = Target (`Creature (Controlled_by Opponent))
         ; action = `Tap
         ; up_to = None
         })
  ; visit
      "Trash Bin"
      (Sequence
         [ Mill (Controller, Const 2); Move_object (Random_card `Graveyard_to_hand) ])
  ; spell
      "Abrade"
      (modal
         1
         "Choose one"
         [ "Deal 3 damage to target creature", damage_creature 3
         ; "Destroy target artifact", destroy_artifact
         ])
  ; spell "Burning Wish" (wish Sorcery "Reveal a sorcery from your wishboard?")
  ; spell "Cunning Wish" (wish Instant "Reveal an instant from your wishboard?")
  ; spell ~alt_costs:[ Free_if_commander ] "Deflecting Swat" (Redirect `Any)
  ; spell
      "Gamble"
      (Sequence
         [ search ~shuffle:false ~reveal:false Any Hand
         ; Move_object (Random_card `Discard)
         ; Randomize `Shuffle
         ])
  ; creature
      "Guttersnipe"
      [ "Goblin"; "Shaman" ]
      ~triggers:[ on_spell "Deal 2 to each opponent" (opponents 2) ]
  ; spell
      "Izzet Charm"
      (modal
         1
         "Choose one"
         [ ( "Counter a noncreature spell unless its controller pays {2}"
           , counter ~unless_pay:(Const 2) (`Spell (Not (Has_type Creature))) )
         ; "Deal 2 damage to target creature", damage_creature 2
         ; "Draw two cards, then discard two cards", loot Controller
         ])
  ; creature
      "Niv-Mizzet, Parun"
      [ "Dragon"; "Wizard" ]
      ~extra_keywords:[ Flying ]
      ~statics:[ Cant_be_countered Self ]
      ~triggers:
        [ trig
            ~label:"Deal 1 damage to any target"
            (Draw_card (You, None))
            (Core (damage 1))
        ; trig
            ~label:"Draw a card"
            (Trigger_event.cast ~caster:Any spells)
            (Core (draw 1))
        ]
  ; spell
      "Prismari Command"
      (modal
         2
         "Choose two"
         [ "Deal 2 damage to any target", damage 2
         ; "Target player draws two, then discards two", loot player
         ; ( "Target player creates a Treasure"
           , create_token ~who:player Token_spec.treasure )
         ; "Destroy target artifact", destroy_artifact
         ])
  ; card
      "Scorched Geyser"
      ~subtypes:[ Basic Island; Basic Mountain ]
      ~land_etb:Untapped_if_two_or_more_basic_lands
      ~mana_abilities:[ Simple_colors [ U; R ] ]
  ; spell
      "See the Truth"
      (If { cond = Cast_outside_hand; then_ = select 3 3; else_ = select 3 1 })
  ; spell "Seething Song" (ritual 5)
  ; rummage "Seize the Spoils" 1
  ; spell "Serum Visions" (Sequence [ draw 1; Look_at (Scry 2) ])
  ; spell
      "Snap"
      (Sequence
         [ Move_object (Bounce creature_target)
         ; Set_status
             { target = Matching (Has_type Land); action = `Untap; up_to = Some 2 }
         ])
  ; spell "Solve the Equation" (search spells Hand)
  ; card
      "Staff of the Flame Magus"
      ~triggers:
        [ trig ~label:"Gain 1 life" (Trigger_event.cast (Has_color R)) gain
        ; trig
            ~label:"Gain 1 life"
            (Trigger_event.enters ~controller:You (Has_basic_land_type Mountain))
            gain
        ]
  ; creature
      "Talrand, Sky Summoner"
      [ "Merfolk"; "Wizard" ]
      ~triggers:
        [ on_spell
            "Create a Drake"
            (create_token (token ~keywords:[ Flying ] [ "Drake" ] [ U ] 2 2))
        ]
  ; card
      "Temple of Epiphany"
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ U; R ] ]
      ~triggers:[ etb "Scry 1" (Look_at (Scry 1)) ]
  ; card
      "Thousand-Year Storm"
      ~triggers:
        [ trig
            ~label:"Copy for each earlier instant or sorcery"
            (Trigger_event.cast ~amount:`Earlier_instants_sorceries spells)
            (Core (Copy_spell { spell = `Event_spell; count = Trigger_amount }))
        ]
  ; rummage "Thrill of Possibility" 0
  ; rummage "Unexpected Windfall" 2
  ; spell
      "Windfall"
      (Sequence
         [ Discard { who = Each Any; count = Recipient_hand_size; filter = Any }
         ; Draw (Each Any, Previous_max_count)
         ])
  ; creature
      "Young Pyromancer"
      [ "Human"; "Shaman" ]
      ~triggers:
        [ on_spell "Create an Elemental" (create_token (token [ "Elemental" ] [ R ] 1 1))
        ]
  ; rummage "Big Score" 2
  ; spell "Boltwave" (opponents 3)
  ; spell
      "Brass's Bounty"
      (create_token ~count:(Count_objects (yours (Has_type Land))) Token_spec.treasure)
  ; spell "Capture of Jingzhou" extra_turn
  ; spell "Dramatic Reversal" (untap (Matching (yours (Not (Has_type Land)))))
  ; card
      "Elemental Eruption"
      ~extra_keywords:[ Storm ]
      ~spell:
        (resolves
           (create_token
              (token ~keywords:[ Flying; Prowess ] [ "Dragon"; "Elemental" ] [ R ] 4 4)))
  ; spell
      "Flow State"
      (If
         { cond = Graveyard_contains (Has_type Instant)
         ; then_ =
             If
               { cond = Graveyard_contains (Has_type Sorcery)
               ; then_ = select 3 2
               ; else_ = select 3 1
               }
         ; else_ = select 3 1
         })
  ; spell "Mystical Tutor" (search spells Library)
  ; rummage "Pirate's Pillage" 2
  ; spell "Pyretic Ritual" (ritual 3)
  ; spell
      "Stitch in Time"
      (Sequence
         [ Randomize `Coin
         ; If
             { cond = Check (Compare (Previous_count, Eq, Const 1))
             ; then_ = extra_turn
             ; else_ = Nop
             }
         ])
  ; spell "Stock Up" (select 5 2)
  ; spell ~alt_costs:[ Flashback (mc ~generic:2 [ R ]) ] "Strike It Rich" treasure
  ; spell "Temporal Manipulation" extra_turn
  ; card
      "Thoughtcast"
      ~extra_keywords:[ Affinity_for_artifacts ]
      ~spell:(resolves (draw 2))
  ; spell "Time Warp" (Extra (`Turn player))
  ; (let filter = Object_filter.And [ Has_type Artifact; Controlled_by Opponent ] in
     spell
       ~alt_costs:
         [ overload
             (mc ~generic:4 [ R ])
             (Core (move_matching filter (Destroy { cant_regenerate = false })))
         ]
       "Vandalblast"
       (destroy (`Permanent filter)))
  ]
;;

(* The four Clash decks share tokens, large colorless spells and utility lands. Keep
   printed creature types and abilities here so all import paths agree. *)
let clash_deck_defs =
  let open Card.Color in
  let card = base_def ~coverage:Full in
  let subtypes names = List.map names ~f:(fun name -> Subtype.Creature_type name) in
  let creature
    name
    types
    ?extra_keywords
    ?triggers
    ?activated
    ?statics
    ?mana_abilities
    ?mana_cost_override
    ()
    =
    card
      name
      ~subtypes:(subtypes types)
      ?extra_keywords
      ?triggers
      ?activated
      ?statics
      ?mana_abilities
      ?mana_cost_override
  in
  let token
    ?(tapped = false)
    ?(artifact = false)
    ?(keywords = [])
    ?(abilities = [])
    names
    colors
    power
    toughness
    : Token_spec.t
    =
    { name = String.concat ~sep:" " names ^ " Token"
    ; types = (if artifact then [ Artifact; Creature ] else [ Creature ])
    ; subtypes = subtypes names
    ; colors
    ; power = Some power
    ; toughness = Some toughness
    ; keywords
    ; tapped
    ; abilities
    }
  in
  let make n spec = create_token ~count:(Const n) spec in
  let body label event instruction = trig ~label event (Core instruction) in
  let etb label instruction = body label (Trigger_event.enters Self) instruction in
  let dies label instruction = body label (Trigger_event.Dies Self) instruction in
  let activate label cost instruction = act ~label ~cost (Core instruction) in
  let tap
    ?(mana = Cr_mana_cost.zero)
    ?(requires = Static_condition.Always)
    ?(sacrifice_self = false)
    label
    instruction
    =
    activate
      label
      { Activation_cost.empty with tap_self = true; mana; requires; sacrifice_self }
      instruction
  in
  let draw n = Core_effect.Draw (Controller, Const n) in
  let own kind = Object_filter.And [ Controlled_by You; Has_type kind ] in
  let subtype name = Object_filter.Has_subtype (Creature_type name) in
  let landfall label instruction =
    body label (Trigger_event.enters ~controller:You (Has_type Land)) instruction
  in
  let colorless amount = [ Mana_ability_spec.Colorless { amount; self_damage = 0 } ] in
  let c = colorless 1 in
  let saproling = token [ "Saproling" ] [ G ] 1 1 in
  let grow = make 1 saproling in
  let grow_for mana =
    activate "Create a Saproling" { Activation_cost.empty with mana } grow
  in
  let saprolings = Object_filter.And [ Has_type Creature; subtype "Saproling" ] in
  let spirit = token ~keywords:[ Flying ] [ "Spirit" ] [ W ] 1 1 in
  let soldier = token ~keywords:[ Lifelink ] [ "Soldier" ] [ W ] 1 1 in
  let vampire = token ~keywords:[ Lifelink ] [ "Vampire" ] [ W ] 1 1 in
  let group name count spec = card name ~spell:(resolves (make count spec)) in
  let artifact_token = token ~artifact:true in
  let split_artifact name types keywords label =
    let tokens =
      List.map keywords ~f:(fun keyword ->
        artifact_token ~keywords:[ keyword ] types [] 3 3)
    in
    creature
      name
      types
      ~extra_keywords:keywords
      ~triggers:
        [ dies
            label
            (Create_token { who = Controller; count = Const 1; tokens = `Batch tokens })
        ]
      ()
  in
  let zombie = token [ "Zombie" ] [ B ] 2 2 in
  let mana_rock name amount =
    card
      name
      ~mana_abilities:(colorless amount)
      ~activated:
        [ tap
            ~mana:(mc ~generic:amount [])
            ~sacrifice_self:true
            (sprintf "Sacrifice to draw %d cards" amount)
            (draw amount)
        ]
  in
  let cost_reduction filter =
    Static_def.Cost_modifier { filter; delta = Const (-1); applies_to = You }
  in
  let other_creature = Object_filter.And [ own Creature; Not Self ] in
  let nonartifact_creatures =
    Object_filter.And [ Has_type Creature; Not (Has_type Artifact) ]
  in
  let all_artifacts_creatures_enchantments =
    Object_filter.Or [ Has_type Artifact; Has_type Creature; Has_type Enchantment ]
  in
  let generic generic = mc ~generic [] in
  let sacrifice_for_life mana filter =
    activate
      "Sacrifice to gain 1 life"
      { Activation_cost.empty with
        mana
      ; tap_self = true
      ; sacrifice_matching = Activation_cost.sacrifice filter
      }
      (Gain_life (Controller, Const 1))
  in
  let eldrazi ?(types = []) name = creature name ("Eldrazi" :: types) in
  let drone name = eldrazi ~types:[ "Drone" ] name in
  let brood name power =
    token ~abilities:[ Sacrifice_for_mana Colorless ] [ "Eldrazi"; name ] [] power 1
  in
  let spawn = brood "Spawn" 0 in
  let scion = brood "Scion" 1 in
  let spawns n = make n spawn in
  let scions n = make n scion in
  let eldrazi_type = subtype "Eldrazi" in
  let brood_type kind =
    Object_filter.And [ Has_type Creature; eldrazi_type; subtype kind ]
  in
  let large_spell = Object_filter.Mana_value (Ge, Const 7) in
  let own_colorless = Object_filter.And [ own Creature; Colorless ] in
  let annihilator =
    body
      "Annihilator 2"
      (Trigger_event.attacks ~attacker:Self ())
      (Sacrifice_choice
         { who = Each Affected_player; filter = Permanent; count = Const 2 })
  in
  let vanguard = body "Put a +1/+1 counter on each colorless creature you control" in
  let bolster = add_counters ~target:(Matching own_colorless) Plus_one (Const 1) in
  let colorless_spell = Trigger_event.cast Colorless in
  let cast_self = Trigger_event.cast Self in
  let kindred name instruction =
    card name ~subtypes:(subtypes [ "Eldrazi" ]) ~spell:(resolves instruction)
  in
  let cascade_from_hand =
    Static_def.Grant_cast_keyword
      { keyword = `Cascade (Some Hand)
      ; filter = And [ Colorless; large_spell ]
      ; applies_to = You
      }
  in
  [ eldrazi
      "Ulalek, Fused Atrocity"
      ~extra_keywords:[ Devoid ]
      ~mana_cost_override:(mc ~colorless_hybrid:[ W; U; B; R; G ] [])
      ~triggers:
        [ trig
            ~label:"Ulalek — copy spells and abilities"
            ~optional_payment:(Controller_may_pay_mana_to_resolve (mc ~colorless:2 []))
            (Trigger_event.cast eldrazi_type)
            (Core (Copy_spell { spell = `Controlled_stack; count = Const 1 }))
        ]
      ()
  ; eldrazi
      "Zhulodok, Void Gorger"
      ~mana_cost_override:(mc ~generic:5 ~colorless:1 [])
      ~statics:[ cascade_from_hand; cascade_from_hand ]
      ()
  ; creature
      "Silverquill, the Disputant"
      [ "Elder"; "Dragon" ]
      ~extra_keywords:[ Flying; Vigilance ]
      ~statics:
        [ Grant_cast_keyword
            { keyword = `Casualty 1
            ; filter = Or [ Has_type Instant; Has_type Sorcery ]
            ; applies_to = You
            }
        ]
      ()
  ; (* Slimefoot and Saprolings *)
    creature
      "Slimefoot, the Stowaway"
      [ "Fungus" ]
      ~activated:[ grow_for (mc ~generic:4 []) ]
      ~triggers:
        [ body
            "Slimefoot — damage each opponent and gain 1 life"
            (Dies (And [ Controlled_by You; saprolings ]))
            (Sequence
               [ damage_each ~players:(Each Opponent) (Const 1)
               ; Gain_life (Controller, Const 1)
               ])
        ]
      ()
  ; creature
      "Tukatongue Thallid"
      [ "Fungus" ]
      ~triggers:[ dies "Create a Saproling" grow ]
      ()
  ; card
      "Fungal Infection"
      ~spell:
        (resolves
           (Sequence
              [ this_turn (Target (`Creature Any)) [ Modify_pt (Const (-1), Const (-1)) ]
              ; grow
              ]))
  ; creature
      "Sporecrown Thallid"
      [ "Fungus" ]
      ~statics:
        [ grant
            (And [ other_creature; Or [ subtype "Fungus"; subtype "Saproling" ] ])
            [ Modify_pt (Const 1, Const 1) ]
        ]
      ()
  ; card
      "Saproling Migration"
      ~additional_costs:[ Kicker (mc ~generic:4 []) ]
      ~spell:
        (resolves
           (If { cond = Kicked; then_ = make 4 saproling; else_ = make 2 saproling }))
  ; creature
      "Jade Mage"
      [ "Human"; "Shaman" ]
      ~activated:[ grow_for (mc ~generic:2 [ G ]) ]
      ()
  ; card
      "Necrogenesis"
      ~activated:
        [ activate
            "Exile a creature card and create a Saproling"
            { Activation_cost.empty with mana = mc ~generic:2 [] }
            (Sequence [ Move_object (Exile_card (`Gy_card (Has_type Creature))); grow ])
        ]
  ; creature
      "Shroofus Sproutsire"
      [ "Saproling" ]
      ~extra_keywords:[ Trample ]
      ~triggers:
        [ body
            "Shroofus — create Saprolings"
            (Trigger_event.damage
               ~kind:Combat
               (And [ saprolings; Controlled_by You ])
               (Player Any))
            (create_token ~count:Trigger_amount saproling)
        ]
      ()
  ; creature
      "Undercellar Myconid"
      [ "Fungus" ]
      ~mana_abilities:[ Any_color ]
      ~triggers:[ etb "Create a Saproling" grow; dies "Create a Saproling" grow ]
      ()
  ; creature
      "Yavimaya Sapherd"
      [ "Fungus" ]
      ~triggers:[ etb "Create a Saproling" grow ]
      ()
  ; card
      "Fungal Sprouting"
      ~spell:(resolves (create_token ~count:(Greatest_power (own Creature)) saproling))
  ; group "Spore Swarm" 3 saproling
  ; card
      "Spontaneous Generation"
      ~spell:(resolves (create_token ~count:Controller_hand_size saproling))
  ; creature "Sporemound" [ "Fungus" ] ~triggers:[ landfall "Create a Saproling" grow ] ()
  ; creature
      "Nemata, Grove Guardian"
      [ "Treefolk" ]
      ~activated:
        [ grow_for (mc ~generic:2 [ G ])
        ; activate
            "Sacrifice a Saproling to give Saprolings +1/+1"
            { Activation_cost.empty with
              sacrifice_matching = Activation_cost.sacrifice saprolings
            }
            (this_turn (Matching saprolings) [ Modify_pt (Const 1, Const 1) ])
        ]
      ()
  ; creature
      "Verdant Force"
      [ "Elemental" ]
      ~triggers:[ body "Create a Saproling" (Step_begins (Upkeep, Any)) grow ]
      ()
  ; creature
      "Seedborn Muse"
      [ "Spirit" ]
      ~statics:[ Untap_on_others_steps (Controlled_by You) ]
      ()
    (* Silverquill's token spells and rewards *)
  ; group "Shadow Summoning" 2 { spirit with tapped = true }
  ; group "Hop to It" 3 (token [ "Rabbit" ] [ W ] 1 1)
  ; group "Midnight Haunting" 2 spirit
  ; group "Sworn Companions" 2 soldier
  ; group "Queen's Commission" 2 vampire
  ; group "Call to the Feast" 3 vampire
  ; group "Release the Dogs" 4 (token [ "Dog" ] [ W ] 1 1)
  ; card
      "Grand Crescendo"
      ~mana_cost_override:(mc ~x_count:1 [ W; W ])
      ~spell:
        (resolves
           (Sequence
              [ create_token ~count:X (token [ "Citizen" ] [ W; G ] 1 1)
              ; this_turn (Matching (own Creature)) [ Add_keyword Indestructible ]
              ]))
  ; card
      "Deploy to the Front"
      ~spell:
        (resolves
           (create_token
              ~count:(Count_objects (Has_type Creature))
              (token [ "Soldier" ] [ W ] 1 1)))
  ; creature
      "Doomed Traveler"
      [ "Human"; "Soldier" ]
      ~triggers:[ dies "Create a flying Spirit" (make 1 spirit) ]
      ()
  ; creature
      "Hunted Witness"
      [ "Human" ]
      ~triggers:[ dies "Create a Soldier with lifelink" (make 1 soldier) ]
      ()
  ; creature
      "Monastery Mentor"
      [ "Human"; "Monk" ]
      ~extra_keywords:[ Prowess ]
      ~triggers:
        [ body
            "Create a Monk with prowess"
            (Trigger_event.cast (Not (Has_type Creature)))
            (make 1 (token ~keywords:[ Prowess ] [ "Monk" ] [ W ] 1 1))
        ]
      ()
  ; creature
      "Elas il-Kor, Sadistic Pilgrim"
      [ "Phyrexian"; "Kor"; "Cleric" ]
      ~extra_keywords:[ Deathtouch ]
      ~triggers:
        [ body
            "Elas — gain 1 life"
            (Trigger_event.enters other_creature)
            (Gain_life (Controller, Const 1))
        ; body
            "Elas — each opponent loses 1 life"
            (Dies other_creature)
            (Lose_life (Each Opponent, Const 1))
        ]
      ()
  ; card
      "Read the Bones"
      ~spell:
        (resolves
           (Sequence [ Look_at (Scry 2); draw 2; Lose_life (Controller, Const 2) ]))
  ; card
      "Lingering Souls"
      ~alt_costs:[ Flashback (mc ~generic:1 [ B ]) ]
      ~spell:(resolves (make 2 spirit))
  ; card
      "Intangible Virtue"
      ~statics:
        [ grant
            (And [ Token; own Creature ])
            [ Modify_pt (Const 1, Const 1); Add_keyword Vigilance ]
        ]
  ; card
      "Tocasia's Welcome"
      ~triggers:
        [ trig
            ~once_per_turn:true
            ~label:"Tocasia's Welcome — draw"
            (Trigger_event.enters
               ~controller:You
               ~once_per_batch:true
               (And [ Has_type Creature; Mana_value (Le, Const 3) ]))
            (Core (draw 1))
        ]
    (* Lands and acceleration *)
  ; card "Wastes" ~mana_abilities:c
  ; card "Snow-Covered Wastes" ~mana_abilities:c
  ; pain_land "Brushland" G W
  ; pain_land "Sulfurous Springs" B R
  ; shock_land "Temple Garden" Forest Plains
  ; fetch_land "Misty Rainforest" Forest Island
  ; fetch_land "Marsh Flats" Plains Swamp
  ; talisman "Talisman of Curiosity" G U
  ; talisman "Talisman of Impulse" R G
  ; talisman "Talisman of Resilience" B G
  ; signet_artifact "Golgari Signet" B G
  ; card
      "Farseek"
      ~spell:
        (resolves
           (search_and_reveal
              ~to_zone:Battlefield
              ~tapped:true
              (And
                 [ Has_type Land
                 ; Or
                     (List.map
                        [ Basic_land_type.Plains; Island; Swamp; Mountain ]
                        ~f:(fun ty -> Object_filter.Has_basic_land_type ty))
                 ])))
  ; card "Mana Confluence" ~mana_abilities:[ Horizon Card.Color.all ]
  ; card
      "Field of the Dead"
      ~land_etb:Always_tapped
      ~mana_abilities:c
      ~triggers:
        [ trig
            ~label:"Field of the Dead — create a Zombie"
            ~condition:(Check (Compare (Count_distinct_names (own Land), Ge, Const 7)))
            (Trigger_event.enters ~controller:You (Has_type Land))
            (Core (make 1 zombie))
        ]
  ; card
      "Tomb of the Spirit Dragon"
      ~mana_abilities:c
      ~activated:
        [ tap
            ~mana:(generic 2)
            "Gain life for each colorless creature"
            (Gain_life (Controller, Count_objects (And [ own Creature; Colorless ])))
        ]
  ; card
      "Guildless Commons"
      ~land_etb:Always_tapped
      ~mana_abilities:(colorless 2)
      ~triggers:
        [ etb
            "Guildless Commons"
            (Choose_cards
               { who = Controller
               ; from_zone = `Battlefield
               ; filter = own Land
               ; min = 1
               ; max = Some 1
               ; destination = `Hand
               ; prompt = "Return a land you control to its owner's hand"
               ; decline = None
               })
        ]
  ; card
      "Bonders' Enclave"
      ~mana_abilities:c
      ~activated:
        [ tap
            ~mana:(generic 3)
            ~requires:
              (Compare
                 (Count_objects (And [ own Creature; Power (Ge, Const 4) ]), Ge, Const 1))
            "Draw a card"
            (draw 1)
        ]
  ; card
      "Sea Gate Wreckage"
      ~mana_abilities:c
      ~activated:
        [ tap
            ~mana:(mc ~generic:2 ~colorless:1 [])
            ~requires:(Compare (Controller_hand_size, Eq, Const 0))
            "Draw a card"
            (draw 1)
        ]
  ; card
      "High Market"
      ~mana_abilities:c
      ~activated:[ sacrifice_for_life Cr_mana_cost.zero (Has_type Creature) ]
  ; card "Zhalfirin Void" ~mana_abilities:c ~triggers:[ etb "Scry 1" (Look_at (Scry 1)) ]
  ; card
      "Radiant Fountain"
      ~mana_abilities:c
      ~triggers:[ etb "Gain 2 life" (Gain_life (Controller, Const 2)) ]
  ; card
      "Phyrexia's Core"
      ~mana_abilities:c
      ~activated:[ sacrifice_for_life (generic 1) (Has_type Artifact) ]
  ; card
      "Foundry of the Consuls"
      ~mana_abilities:c
      ~activated:
        [ tap
            ~mana:(generic 5)
            ~sacrifice_self:true
            "Create two flying Thopters"
            (make 2 Token_spec.thopter_1_1)
        ]
  ; creature "Hedron Crawler" [ "Construct" ] ~mana_abilities:c ()
  ; card "Worn Powerstone" ~land_etb:Always_tapped ~mana_abilities:(colorless 2)
  ; creature "Palladium Myr" [ "Myr" ] ~mana_abilities:(colorless 2) ()
  ; creature
      "Foundry Inspector"
      [ "Construct" ]
      ~statics:[ cost_reduction (Has_type Artifact) ]
      ()
  ; creature
      "Jhoira's Familiar"
      [ "Bird" ]
      ~extra_keywords:[ Flying ]
      ~statics:[ cost_reduction Historic ]
      ()
  ; card "Thran Dynamo" ~mana_abilities:(colorless 3)
  ; mana_rock "Hedron Archive" 2
  ; mana_rock "Dreamstone Hedron" 3 (* Colorless spells to cast and find with cascade *)
  ; creature
      "Skyscanner"
      [ "Thopter" ]
      ~extra_keywords:[ Flying ]
      ~triggers:[ etb "Draw a card" (draw 1) ]
      ()
  ; creature
      "Filigree Familiar"
      [ "Fox" ]
      ~triggers:
        [ etb "Gain 2 life" (Gain_life (Controller, Const 2))
        ; dies "Draw a card" (draw 1)
        ]
      ()
  ; card
      "Mind's Eye"
      ~triggers:
        [ trig
            ~label:"Mind's Eye — draw a card"
            ~optional_payment:(Controller_may_pay_mana_to_resolve (mc ~generic:1 []))
            (Draw_card (Opponent, None))
            (Core (draw 1))
        ]
  ; card
      "Spatial Contortion"
      ~mana_cost_override:(mc ~generic:1 ~colorless:1 [])
      ~spell:
        (resolves
           (this_turn (Target (`Creature Any)) [ Modify_pt (Const 3, Const (-3)) ]))
  ; card
      "Introduction to Annihilation"
      ~subtypes:[ Lesson ]
      ~spell:
        (resolves
           (Sequence
              [ Move_object (Permanent (`Permanent (Not (Has_type Land)), Exile))
              ; Draw (Previous_controller, Const 1)
              ]))
  ; card
      "Zuko's Exile"
      ~subtypes:[ Lesson ]
      ~spell:
        (resolves
           (Sequence
              [ Move_object
                  (Permanent (`Permanent all_artifacts_creatures_enchantments, Exile))
              ; create_token ~who:Previous_controller Token_spec.clue
              ]))
  ; split_artifact
      "Wurmcoil Engine"
      [ "Phyrexian"; "Wurm" ]
      [ Deathtouch; Lifelink ]
      "Create two Phyrexian Wurms"
  ; card
      "Nevinyrral's Disk"
      ~land_etb:Always_tapped
      ~activated:
        [ tap
            ~mana:(generic 1)
            "Destroy all artifacts, creatures and enchantments"
            (move_matching
               all_artifacts_creatures_enchantments
               (Destroy { cant_regenerate = false }))
        ]
  ; card
      "Unstable Obelisk"
      ~mana_abilities:c
      ~activated:
        [ tap
            ~mana:(generic 7)
            ~sacrifice_self:true
            "Destroy target permanent"
            (destroy (`Permanent Any))
        ]
  ; creature
      "Meteor Golem"
      [ "Golem" ]
      ~triggers:
        [ etb
            "Destroy an opponent's nonland permanent"
            (destroy (`Permanent (And [ Not (Has_type Land); Controlled_by Opponent ])))
        ]
      ()
  ; card
      "Spine of Ish Sah"
      ~triggers:
        [ etb "Destroy target permanent" (destroy (`Permanent Any))
        ; dies "Return Spine to hand" (Move_object (Source (`Graveyard, `Hand)))
        ]
  ; card
      "Scour from Existence"
      ~spell:(resolves (Move_object (Permanent (`Permanent Any, Exile))))
  ; creature "Myr Enforcer" [ "Myr" ] ~extra_keywords:[ Affinity_for_artifacts ] ()
  ; creature "Iron Giant" [ "Demon" ] ~extra_keywords:[ Reach; Vigilance; Trample ] ()
  ; creature
      "Barricade Breaker"
      [ "Juggernaut" ]
      ~extra_keywords:[ Improvise ]
      ~statics:[ Combat_requirement `Attack ]
      ()
  ; creature
      "Crystalline Entity"
      [ "Elemental" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ body
            "Destroy all nonartifact creatures"
            (Trigger_event.enters ~cast_only:true Self)
            (move_matching nonartifact_creatures (Destroy { cant_regenerate = false }))
        ]
      ()
  ; creature
      "Krang, Utrom Warlord"
      [ "Utrom"; "Robot" ]
      ~extra_keywords:[ Flying; Trample; Indestructible; Haste ]
      ~statics:
        [ grant
            (And [ other_creature; Has_type Artifact ])
            [ Add_keyword Flying
            ; Add_keyword Trample
            ; Add_keyword Indestructible
            ; Add_keyword Haste
            ]
        ]
      ()
  ; split_artifact
      "Triplicate Titan"
      [ "Golem" ]
      [ Flying; Vigilance; Trample ]
      "Create three Golems"
  ; creature
      "Memnarch, the Warden"
      [ "Wizard" ]
      ~extra_keywords:[ Indestructible ]
      ~triggers:
        [ etb "Create two Myr" (make 2 (artifact_token [ "Myr" ] [] 1 1))
        ; body
            "Draw for each artifact"
            (Trigger_event.attacks ~attacker:Self ())
            (Draw (Controller, Count_objects (own Artifact)))
        ]
      ()
  ; creature
      "Panther Robot"
      [ "Cat"; "Robot" ]
      ~extra_keywords:[ Affinity_for_artifacts; Reach; Trample ]
      ()
  ; (* Eldrazi and their brood *)
    drone
      "Blisterpod"
      ~extra_keywords:[ Devoid ]
      ~triggers:[ dies "Create a Scion" (scions 1) ]
      ()
  ; drone "Nest Invader" ~triggers:[ etb "Create a Spawn" (spawns 1) ] ()
  ; drone "Kozilek's Predator" ~triggers:[ etb "Create two Spawn" (spawns 2) ] ()
  ; drone "Emrakul's Hatcher" ~triggers:[ etb "Create three Spawn" (spawns 3) ] ()
  ; drone
      "Scion Summoner"
      ~extra_keywords:[ Devoid ]
      ~triggers:[ etb "Create a Scion" (scions 1) ]
      ()
  ; drone
      "Eyeless Watcher"
      ~extra_keywords:[ Devoid ]
      ~triggers:[ etb "Create two Scions" (scions 2) ]
      ()
  ; drone
      "Brood Monitor"
      ~extra_keywords:[ Devoid ]
      ~triggers:[ etb "Create three Scions" (scions 3) ]
      ()
  ; drone
      "Eldrazi Skyspawner"
      ~extra_keywords:[ Devoid; Flying ]
      ~triggers:[ etb "Create a Scion" (scions 1) ]
      ()
  ; drone
      "Eldrazi Repurposer"
      ~extra_keywords:[ Devoid ]
      ~triggers:
        [ body "Create a Spawn" cast_self (spawns 1); dies "Create a Spawn" (spawns 1) ]
      ()
  ; drone
      "Catacomb Sifter"
      ~extra_keywords:[ Devoid ]
      ~triggers:
        [ etb "Create a Scion" (scions 1)
        ; body "Scry 1" (Dies other_creature) (Look_at (Scry 1))
        ]
      ()
  ; eldrazi
      "Sifter of Skulls"
      ~extra_keywords:[ Devoid ]
      ~triggers:
        [ body "Create a Scion" (Dies (And [ other_creature; Not Token ])) (scions 1) ]
      ()
  ; eldrazi
      ~types:[ "Faerie"; "Rogue" ]
      "Emrakul's Messenger"
      ~extra_keywords:[ Devoid; Flying ]
      ~triggers:[ body "Create a Spawn" (Draw_card (You, Some 2)) (spawns 1) ]
      ()
  ; drone
      "Glaring Fleshraker"
      ~mana_cost_override:(mc ~generic:2 ~colorless:1 [])
      ~triggers:
        [ body "Create a Spawn" colorless_spell (spawns 1)
        ; body
            "Deal 1 damage to each opponent"
            (Trigger_event.enters
               ~controller:You
               (And [ Has_type Creature; Not Self; Colorless ]))
            (damage_each ~players:(Each Opponent) (Const 1))
        ]
      ()
  ; drone
      "Nettle Drone"
      ~extra_keywords:[ Devoid ]
      ~activated:
        [ tap
            "Deal 1 damage to each opponent"
            (damage_each ~players:(Each Opponent) (Const 1))
        ]
      ~triggers:[ body "Untap Nettle Drone" colorless_spell (untap (Matching Self)) ]
      ()
  ; drone
      "Herald of Kozilek"
      ~extra_keywords:[ Devoid ]
      ~statics:[ cost_reduction Colorless ]
      ()
  ; drone
      "It That Heralds the End"
      ~mana_cost_override:(mc ~generic:1 ~colorless:1 [])
      ~statics:
        [ cost_reduction (And [ Colorless; large_spell ])
        ; grant (And [ own_colorless; Not Self ]) [ Modify_pt (Const 1, Const 1) ]
        ]
      ()
  ; drone
      "Broodwarden"
      ~statics:
        [ grant
            (And [ Controlled_by You; brood_type "Spawn" ])
            [ Modify_pt (Const 2, Const 1) ]
        ]
      ()
  ; drone
      "Rapacious One"
      ~extra_keywords:[ Trample ]
      ~triggers:
        [ body
            "Create a Spawn for each point of combat damage"
            (Trigger_event.damage ~kind:Combat Self (Player Any))
            (create_token ~count:Trigger_amount spawn)
        ]
      ()
  ; eldrazi
      "Titans' Vanguard"
      ~extra_keywords:[ Devoid; Trample ]
      ~triggers:
        [ vanguard cast_self bolster
        ; vanguard (Trigger_event.attacks ~attacker:Self ()) bolster
        ]
      ()
  ; eldrazi "Kozilek's Channeler" ~mana_abilities:(colorless 2) ()
  ; eldrazi
      ~types:[ "Turtle" ]
      "Snapping Voidcraw"
      ~extra_keywords:[ Devoid ]
      ~mana_abilities:(colorless 2)
      ~activated:[ tap ~mana:(mc ~generic:3 ~colorless:1 []) "Draw a card" (draw 1) ]
      ()
  ; eldrazi
      ~types:[ "Snake" ]
      "Hope-Ender Coatl"
      ~extra_keywords:[ Devoid; Flash; Flying ]
      ~triggers:
        [ body
            "Counter an opposing spell unless its controller pays {1}"
            cast_self
            (counter ~unless_pay:(Const 1) (`Spell (Controlled_by Opponent)))
        ]
      ()
  ; eldrazi
      "Drowner of Hope"
      ~extra_keywords:[ Devoid ]
      ~triggers:[ etb "Create two Scions" (scions 2) ]
      ~activated:
        [ activate
            "Sacrifice an Eldrazi Scion to tap a creature"
            { Activation_cost.empty with
              sacrifice_matching = Activation_cost.sacrifice (brood_type "Scion")
            }
            (Set_status { target = Target (`Creature Any); action = `Tap; up_to = None })
        ]
      ()
  ; eldrazi
      "Sire of Stagnation"
      ~extra_keywords:[ Devoid ]
      ~triggers:
        [ body
            "Opponent exiles two cards, you draw two"
            (Trigger_event.enters ~controller:Opponent (Has_type Land))
            (Sequence
               [ Move_object (Exile_top (Each Affected_player, `Count (Const 2)))
               ; draw 2
               ])
        ]
      ()
  ; eldrazi
      "Spawnbed Protector"
      ~triggers:
        [ body
            "Recover up to one Eldrazi creature and create two Scions"
            (Step_begins (End_step, You))
            (Up_to_one_target
               { chosen =
                   Sequence
                     [ Move_object
                         (From_graveyard
                            (`Own_gy_card (And [ Has_type Creature; eldrazi_type ]), `Hand))
                     ; scions 2
                     ]
               ; declined = scions 2
               ; labels = None
               })
        ]
      ()
  ; eldrazi
      "Sire of Seven Deaths"
      ~extra_keywords:
        [ Reach; First_strike; Vigilance; Menace; Trample; Lifelink; Ward_life 7 ]
      ()
  ; eldrazi "Eldrazi Devastator" ~extra_keywords:[ Trample ] ()
  ; eldrazi
      "Ulamog's Crusher"
      ~triggers:[ annihilator ]
      ~statics:[ Combat_requirement `Attack ]
      ()
  ; eldrazi
      "Artisan of Kozilek"
      ~triggers:
        [ body
            "Return target creature card to the battlefield"
            cast_self
            (May
               (Move_object
                  (Reanimate
                     { target = `Own_gy_permanent (Has_type Creature); tapped = false })))
        ; annihilator
        ]
      ()
  ; eldrazi
      "Desolation Twin"
      ~triggers:
        [ body "Create a 10/10 Eldrazi" cast_self (make 1 (token [ "Eldrazi" ] [] 10 10))
        ]
      ()
  ; kindred "All Is Dust" (move_matching (Not Colorless) Sacrifice)
  ; kindred "Skittering Invasion" (spawns 5)
  ; card
      "Awakening Zone"
      ~triggers:[ body "Create a Spawn" (Step_begins (Upkeep, You)) (May (spawns 1)) ]
  ; card
      "From Beyond"
      ~extra_keywords:[ Devoid ]
      ~triggers:[ body "Create a Scion" (Step_begins (Upkeep, You)) (scions 1) ]
      ~activated:
        [ activate
            "Find an Eldrazi"
            { Activation_cost.empty with
              mana = mc ~generic:1 [ G ]
            ; sacrifice_self = true
            }
            (search_and_reveal ~to_zone:Hand eldrazi_type)
        ]
  ; card
      "Kozilek's Unsealing"
      ~extra_keywords:[ Devoid ]
      ~triggers:
        [ body
            "Create two Spawn"
            (Trigger_event.cast
               (And
                  [ Has_type Creature
                  ; Mana_value (Ge, Const 4)
                  ; Mana_value (Le, Const 6)
                  ]))
            (spawns 2)
        ; body
            "Draw three cards"
            (Trigger_event.cast (And [ Has_type Creature; large_spell ]))
            (draw 3)
        ]
  ; card
      "Spawning Bed"
      ~mana_abilities:c
      ~activated:
        [ tap ~mana:(generic 6) ~sacrifice_self:true "Create three Scions" (scions 3) ]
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
  ; base_def
      ~coverage:Full
      "Ghost Town"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Return to hand"
            ~timing:Opponent_turn_only
            (Core (Move_object (Source (`Battlefield, `Hand))))
        ]
  ; base_def
      ~coverage:Full
      "Wandering Fumarole"
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ U; R ] ]
      ~activated:
        [ act
            ~label:"Become a 1/4 Elemental"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [ U; R ] }
            (Core
               (this_turn
                  (Matching Self)
                  [ Set_types_and_subtypes
                      { types = [ Land; Creature ]; subtypes = [ Creature_type "Elemental" ] }
                  ; Set_colors [ U; R ]
                  ; Grant_ability Switch_power_toughness
                  ; Set_base_pt (Const 1, Const 4)
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Reconnaissance"
      ~activated:
        [ act
            ~label:"Remove from combat and untap"
            (Core
               (Set_status
                  { target = Target (`Creature (And [ Controlled_by You; Attacking ]))
                  ; action = `Remove_from_combat_and_untap
                  ; up_to = None
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Instill Energy"
      ~subtypes:[ Aura ]
      ~spell:(Permanent_aura { enchant = `Creature Object_filter.Any })
      ~statics:[ grant Attached_to_source [ Add_keyword Attack_haste ] ]
      ~activated:
        [ act
            ~label:"Untap enchanted creature"
            ~timing:Your_turn_only
            ~once_per_turn:true
            (Core (untap (Matching Attached_to_source)))
        ]
  ; base_def
      ~coverage:Full
      "Nature's Chosen"
      ~subtypes:[ Aura ]
      ~spell:(Permanent_aura { enchant = `Creature (Object_filter.Controlled_by You) })
      ~activated:
        [ act
            ~label:"Untap enchanted creature"
            ~timing:Your_turn_only
            ~once_per_turn:true
            (Core (untap (Matching Attached_to_source)))
        ; act
            ~label:"Tap enchanted creature to untap permanent"
            ~once_per_turn:true
            ~cost:{ Activation_cost.empty with tap_attached = Some (Has_color W) }
            (Core
               (untap (Target (`Permanent (Or [ Has_type Land; Has_type Artifact; Has_type Creature ])))))
        ]
  ; base_def
      ~coverage:Full
      "Lightning Greaves"
      ~subtypes:[ Equipment ]
      ~statics:[ grant Attached_to_source [ Add_keyword Haste; Add_keyword Shroud ] ]
      ~activated:[ free_equip ]
  ; base_def
      ~coverage:Full
      "Grafted Wargear"
      ~subtypes:[ Equipment ]
      ~statics:[ grant Attached_to_source [ Modify_pt (Const 3, Const 2) ]; Sacrifice_when_unattached ]
      ~activated:[ free_equip ]
  ; base_def
      ~coverage:Full
      "Leather Armor"
      ~subtypes:[ Equipment ]
      ~statics:
        [ grant Attached_to_source [ Modify_pt (Const 0, Const 1) ]
        ; grant Attached_to_source [ Add_keyword (Ward 1) ]
        ]
      ~activated:[ { free_equip with once_per_turn = true } ]
  ; base_def
      ~coverage:Full
      "Umbral Mantle"
      ~statics:
        [ grant
            Attached_to_source
            [ Grant_ability (Untap_and_modify_pt { mana = mc ~generic:3 []; power = 2; toughness = 2 }) ]
        ]
      ~subtypes:[ Equipment ]
      ~activated:[ free_equip ]
  ; base_def
      ~coverage:Full
      "Puresteel Paladin"
      ~statics:
        [ grant
            ~cond:(Compare (Count_objects (And [ Has_type Artifact; Controlled_by You ]), Ge, Const 3))
            (And [ Has_subtype Equipment; Controlled_by You ])
            [ Grant_ability Equip_zero ]
        ]
      ~subtypes:[ Creature_type "Human"; Creature_type "Knight" ]
      ~triggers:
        [ trig
            ~label:"Equipment entered — draw a card?"
            (Trigger_event.enters ~controller:You (Has_subtype Equipment))
            (Core (May (Draw (Controller, Const 1))))
        ]
  ; base_def
      ~coverage:Full
      "Nahiri, the Lithomancer"
      ~is_planeswalker:true
      ~statics:[ Entry (Counters (Loyalty, Const 3)) ]
      ~activated:
        [ act
            ~label:"+2: Create a Kor Soldier"
            ~timing:Sorcery_speed
            ~once_per_turn:true
            ~cost:{ Activation_cost.empty with add_loyalty = 2 }
            (Special Nahiri_soldier)
        ; act
            ~label:"-2: Put Equipment onto the battlefield"
            ~cost:{ Activation_cost.empty with remove_counters = Some (Loyalty, 2) }
            ~timing:Sorcery_speed
            ~once_per_turn:true
            (Core
               (Choose_cards
                  { who = Controller
                  ; decline = Some "Decline"
                  ; from_zone = `Hand_or_graveyard
                  ; filter = Has_subtype Equipment
                  ; min = 0
                  ; max = Some 1
                  ; destination = `Battlefield
                  ; prompt = "Nahiri — put Equipment onto the battlefield?"
                  }))
        ; act
            ~label:"-10: Create Stoneforged Blade"
            ~cost:{ Activation_cost.empty with remove_counters = Some (Loyalty, 10) }
            ~timing:Sorcery_speed
            ~once_per_turn:true
            (Core (create_token Token_spec.stoneforged_blade))
        ]
  ; base_def
      ~coverage:Full
      "Stoneforged Blade"
      ~subtypes:[ Equipment ]
      ~extra_keywords:[ Indestructible ]
      ~statics:
        [ grant Attached_to_source [ Modify_pt (Const 5, Const 5) ]
        ; grant Attached_to_source [ Add_keyword Double_strike ]
        ]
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
      ~triggers:
        [ trig
            ~label:"Izzet Boilerworks"
            (Trigger_event.enters Self)
            (Core
               (Choose_cards
                  { who = Controller
                  ; decline = None
                  ; from_zone = `Battlefield
                  ; filter = And [ Has_type Land; Controlled_by You ]
                  ; min = 1
                  ; max = Some 1
                  ; destination = `Hand
                  ; prompt = "Return a land you control to its owner's hand"
                  }))
        ]
  ; signet_land "Ferrous Lake" U R
  ; base_def
      ~coverage:Full
      "Desolate Lighthouse"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Draw, then discard"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [ U; R ]; tap_self = true }
            (Core
               (Sequence
                  [ Draw (Controller, Const 1)
                  ; Discard { who = Controller; count = Const 1; filter = Any }
                  ]))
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
            (Trigger_event.Tap_change (`For_mana, Self))
            (Core (create_token ~who:(Target (`Player Player_rel.Opponent)) Token_spec.spirit_1_1))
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
            (Core (move_matching ~from_zone:(`Graveyards (Target (`Player Player_rel.Any))) Any Exile))
        ]
  ; base_def
      ~coverage:Full
      "Buried Ruin"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Return artifact from GY"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:2 []
              ; tap_self = true
              ; sacrifice_self = true
              }
            (Core
               (Move_object (From_graveyard (`Own_gy_permanent (Object_filter.Has_type Artifact), `Hand))))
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
            (Core (Sequence [ Draw (Controller, Const 1); Lose_life (Controller, Controller_hand_size) ]))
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
        [ act
            ~label:"Tap a creature: Add any color"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; tap_matching = Some (And [ Not Self; Has_type Creature ])
              }
            (Core (Add_mana { mana = Any_color; amount = Const 1; retention = Until_step_end }))
        ; act
            ~label:"Sacrifice: Draw a card"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; sacrifice_self = true }
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Treasure Vault"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Create X Treasure tokens"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~x_count:2 []
              ; tap_self = true
              ; sacrifice_self = true
              }
            (Core (create_token ~count:X Token_spec.treasure))
        ]
  ; base_def
      ~coverage:Full
      "Geier Reach Sanitarium"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Each player loots"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            (Core
               (Sequence
                  [ Draw (Each Any, Const 1); Discard { who = Each Any; count = Const 1; filter = Any } ]))
        ]
  ; base_def
      ~coverage:Full
      "Mikokoro, Center of the Sea"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Each player draws a card"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            (Core (Draw (Each Any, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Mystic Sanctuary"
      ~subtypes:[ Basic Island ]
      ~land_etb:(Untapped_if_control (Has_basic_land_type Island, 3))
      ~mana_abilities:[ Simple_colors [ U ] ]
      ~triggers:
        [ trig
            ~label:"Mystic Sanctuary reclaim spell"
            ~requires_untapped:true
            (Trigger_event.enters Self)
            (Core
               (May
                  (Move_object
                     (From_graveyard
                        (`Own_gy_card (Or [ Has_type Instant; Has_type Sorcery ]), `Library_top)))))
        ]
  ; base_def
      ~coverage:Full
      "Otawara, Soaring City"
      ~statics:
        [ Channel_reduction (Count_objects (And [ Controlled_by You; Legendary; Has_type Creature ])) ]
      ~mana_abilities:[ Simple_colors [ U ] ]
      ~channel:
        ( mc ~generic:3 [ U ]
        , Core
            (Move_object
               (Bounce
                  (`Permanent
                    (Object_filter.Or
                       [ Has_type Artifact; Has_type Creature; Has_type Enchantment; Planeswalker ])))) )
  ; base_def
      ~coverage:Full
      "Reliquary Tower"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~statics:[ Max_hand_size { applies_to = You; limit = None } ]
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
            (Core
               (this_turn
                  (Matching (And [ Has_type Creature; Controlled_by You ]))
                  [ Add_keyword Deathtouch; Add_keyword Lifelink ]))
        ]
  ; base_def
      ~coverage:Full
      "War Room"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Draw a card"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:3 []
              ; tap_self = true
              ; pay_commander_colors_life = true
              }
            (Core (Draw (Controller, Const 1)))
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
      ~statics:[ Max_hand_size { applies_to = You; limit = None } ]
  ; base_def
      ~coverage:Full
      "Thought Vessel"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~statics:[ Max_hand_size { applies_to = You; limit = None } ]
  ; base_def
      ~coverage:Full
      "Mind Stone"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Sacrifice: Draw a card"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:1 []
              ; tap_self = true
              ; sacrifice_self = true
              }
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Liquimetal Torque"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Make permanent an artifact"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core
               (this_turn (Target (`Permanent (Object_filter.Not (Has_type Land)))) [ Add_type Artifact ]))
        ]
  ; base_def
      ~coverage:Full
      "Moonsnare Prototype"
      ~activated:
        [ act
            ~label:"Tap another artifact or creature: Add {C}"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; tap_matching = Some (And [ Not Self; Or [ Has_type Artifact; Has_type Creature ] ])
              }
            (Core (Add_mana { mana = Fixed Colorless; amount = Const 1; retention = Until_step_end }))
        ]
      ~channel:
        (mc ~generic:4 [ U ], Core (Move_object (Tuck (`Permanent (Object_filter.Not (Has_type Land))))))
  ; base_def
      ~coverage:Full
      "Victory Chimes"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~statics:[ Untap_on_others_steps Self ]
      ~activated:
        [ act
            ~label:"Choose a player to add {C}"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core
               (Add_mana { mana = Chosen_player Colorless; amount = Const 1; retention = Until_step_end }))
        ]
  ; base_def
      ~coverage:Full
      "Basilisk Collar"
      ~subtypes:[ Equipment ]
      ~statics:[ grant Attached_to_source [ Add_keyword Deathtouch; Add_keyword Lifelink ] ]
      ~activated:
        [ act
            ~label:"Equip {2}"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [] }
            ~timing:Sorcery_speed
            (Core (Attach_self `Equip))
        ]
  ; base_def
      ~coverage:Full
      "Gorgon's Head"
      ~subtypes:[ Equipment ]
      ~statics:[ grant Attached_to_source [ Add_keyword Deathtouch ] ]
      ~activated:
        [ act
            ~label:"Equip {2}"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [] }
            ~timing:Sorcery_speed
            (Core (Attach_self `Equip))
        ]
  ; base_def
      ~coverage:Full
      "Swiftfoot Boots"
      ~subtypes:[ Equipment ]
      ~statics:[ grant Attached_to_source [ Add_keyword Hexproof; Add_keyword Haste ] ]
      ~activated:
        [ act
            ~label:"Equip {1}"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [] }
            ~timing:Sorcery_speed
            (Core (Attach_self `Equip))
        ]
  ; base_def
      ~coverage:Full
      "Aether Spellbomb"
      ~activated:
        [ act
            ~label:"Bounce creature"
            ~cost:{ Activation_cost.empty with mana = mc [ U ]; sacrifice_self = true }
            (Core (Move_object (Bounce (`Creature Object_filter.Any))))
        ; act
            ~label:"Draw a card"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 []; sacrifice_self = true }
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Aetherflux Reservoir"
      ~triggers:
        [ trig
            ~label:"Aetherflux storm life"
            (Trigger_event.cast Any)
            (Core (Gain_life (Controller, Spells_cast_this_turn)))
        ]
      ~activated:
        [ act
            ~label:"Pay 50 life: Deal 50 damage"
            ~cost:{ Activation_cost.empty with pay_life = 50 }
            (Core (Deal_damage (Target (`Damageable (Any, Any)), Const 50)))
        ]
  ; base_def
      ~coverage:Full
      "Archaeomancer's Map"
      ~triggers:
        [ trig
            ~label:"Archaeomancer's Map search Plains"
            (Trigger_event.enters Self)
            (Core (search_and_reveal ~count:2 ~to_zone:Hand (And [ Basic; Has_basic_land_type Plains ])))
        ; trig
            ~label:"Map — land"
            ~condition:Affected_player_controls_more_lands
            (Trigger_event.enters ~controller:Opponent (Has_type Land))
            (Core
               (Choose_cards
                  { who = Controller
                  ; decline = None
                  ; from_zone = `Hand
                  ; filter = Has_type Land
                  ; min = 0
                  ; max = Some 1
                  ; destination = `Battlefield
                  ; prompt = "Put a land onto the battlefield?"
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Bolas's Citadel"
      ~statics:[ Play_from_top { cond = Always; filter = Any; lands = true; pay_life = true } ]
      ~activated:
        [ act
            ~label:"Sacrifice 10 nonlands: Each opponent loses 10 life"
            ~resolution_text:"Bolas's Citadel drained each opponent for 10"
            ~cost:{ Activation_cost.empty with tap_self = true; sacrifice_nonlands = 10 }
            (Core (Lose_life (Each Opponent, Const 10)))
        ]
  ; base_def
      ~coverage:Full
      "Bucknard's Everfull Purse"
      ~activated:
        [ act
            ~label:"Roll d4 for Treasures and pass right"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 []; tap_self = true }
            (Core
               (Sequence
                  [ Randomize (`Die 4)
                  ; create_token ~count:Previous_count Token_spec.treasure
                  ; Change_control
                      { control = Pass_right; duration = Permanent_indefinite; on_change = None }
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Collector's Vault"
      ~activated:
        [ act
            ~label:"Loot and create Treasure"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            (Core
               (Sequence
                  [ Draw (Controller, Const 1)
                  ; Discard { who = Controller; count = Const 1; filter = Any }
                  ; create_token Token_spec.treasure
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Cryogen Relic"
      ~triggers:
        [ trig
            ~label:"Cryogen Relic ETB draw"
            (Trigger_event.enters Self)
            (Core (Draw (Controller, Const 1)))
        ; trig
            ~label:"Cryogen Relic LTB draw"
            (Trigger_event.Leaves_battlefield Self)
            (Core (Draw (Controller, Const 1)))
        ]
      ~activated:
        [ act
            ~label:"Put stun counter on tapped creature"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [ U ]; sacrifice_self = true }
            (Core
               (Up_to_one_target
                  { labels = None
                  ; chosen = add_counters ~target:(Target (`Creature Object_filter.Tapped)) Stun (Const 1)
                  ; declined = Nop
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Executioner's Capsule"
      ~activated:
        [ act
            ~label:"Destroy nonblack creature"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:1 [ B ]
              ; tap_self = true
              ; sacrifice_self = true
              }
            (Core (destroy (`Creature (Object_filter.Not (Has_color B)))))
        ]
  ; base_def
      ~coverage:Full
      "Folio of Fancies"
      ~statics:[ Max_hand_size { applies_to = Any; limit = None } ]
      ~activated:
        [ act
            ~label:"Each player draws X"
            ~cost:{ Activation_cost.empty with mana = mc ~x_count:2 []; tap_self = true }
            (Core (Draw (Each Any, X)))
        ; act
            ~label:"Each opponent mills hand size"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [ U ]; tap_self = true }
            (Core (Mill (Each Opponent, Recipient_hand_size)))
        ]
  ; base_def
      ~coverage:Full
      "Font of Mythos"
      ~triggers:
        [ trig
            ~label:"Font of Mythos draw 2"
            (Trigger_event.Step_begins (Draw, Any))
            (Core (Draw (Each Affected_player, Const 2)))
        ]
  ; base_def
      ~coverage:Full
      "Howling Mine"
      ~triggers:
        [ trig
            ~label:"Howling Mine draw"
            ~condition:Self_is_untapped
            (Trigger_event.Step_begins (Draw, Any))
            (Core (Draw (Each Affected_player, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Ichor Wellspring"
      ~triggers:
        [ trig
            ~label:"Ichor Wellspring ETB draw"
            (Trigger_event.enters Self)
            (Core (Draw (Controller, Const 1)))
        ; trig
            ~label:"Ichor Wellspring dies draw"
            (Trigger_event.Dies Self)
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Inspiring Statuary"
      ~statics:
        [ Grant_cast_keyword { filter = Not (Has_type Artifact); keyword = `Improvise; applies_to = You }
        ]
  ; base_def
      ~coverage:Full
      "Key to the City"
      ~triggers:
        [ trig
            ~label:"Key to the City untap draw"
            ~optional_payment:(Controller_may_pay_mana_to_resolve (mc ~generic:2 []))
            (Trigger_event.Tap_change (`Untap, Self))
            (Core (Draw (Controller, Const 1)))
        ]
      ~activated:
        [ act
            ~label:"Make creature unblockable"
            ~cost:{ Activation_cost.empty with tap_self = true; discard_card = true }
            (Core
               (Up_to_one_target
                  { labels = None
                  ; chosen =
                      this_turn (Target (`Creature Object_filter.Any)) [ Add_keyword Cant_be_blocked ]
                  ; declined = Nop
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Mishra's Bauble"
      ~activated:
        [ act
            ~label:"Sacrifice: Look at top card and draw next upkeep"
            ~resolution_text:"Looked at the top card"
            ~cost:{ Activation_cost.empty with tap_self = true; sacrifice_self = true }
            (Core
               (Sequence
                  [ Look_at (Top_card (`Player Any))
                  ; Schedule_delayed_trigger
                      { event = Step Upkeep
                      ; whose = Any
                      ; controller = Controller
                      ; source_zone = None
                      ; label = "Mishra's Bauble — delayed draw"
                      ; body = Draw (Controller, Const 1)
                      }
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Mystic Forge"
      ~statics:
        [ Play_from_top
            { cond = Always
            ; filter = Or [ Has_type Artifact; Colorless ]
            ; lands = false
            ; pay_life = false
            }
        ]
      ~activated:
        [ act
            ~label:"Exile top card"
            ~cost:{ Activation_cost.empty with tap_self = true; pay_life = 1 }
            (Core (Exile_impulse { count = Const 1; duration = None; free_cast = false }))
        ]
  ; base_def
      ~coverage:Full
      "Pendant of Prosperity"
      ~statics:[ (Entry Under_opponent_control) ]
      ~activated:
        [ (let draw_and_drop who : Core_effect.t =
             Sequence
               [ Draw (who, Const 1)
               ; Choose_cards
                   { who
                   ; from_zone = `Hand
                   ; filter = Has_type Land
                   ; min = 0
                   ; max = Some 1
                   ; destination = `Battlefield
                   ; decline = Some "Decline"
                   ; prompt = "Pendant of Prosperity — put a land onto the battlefield?"
                   }
               ]
           in
           act
             ~label:"Draw and drop land with owner"
             ~resolution_text:"Pendant of Prosperity activated"
             ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
             (Core (Sequence [ draw_and_drop Controller; draw_and_drop (Each Owner) ])))
        ]
  ; base_def
      ~coverage:Full
      "Reckoner Bankbuster"
      ~subtypes:[ Vehicle ]
      ~statics:[ Entry (Counters (Charge, Const 3)) ]
      ~activated:
        [ act
            ~label:"Remove charge counter: Draw"
            ~resolution_text:"Bankbuster drew a card"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:2 []
              ; tap_self = true
              ; remove_counters = Some (Charge, 1)
              }
            (Core
               (Sequence
                  [ Draw (Controller, Const 1)
                  ; If
                      { cond = Check (Compare (Source_counters Charge, Eq, Const 0))
                      ; then_ =
                          Sequence [ create_token Token_spec.treasure; create_token Token_spec.pilot_1_1 ]
                      ; else_ = Nop
                      }
                  ]))
        ; act
            ~label:"Crew 3"
            ~cost:{ Activation_cost.empty with crew = Some 3 }
            (Core (this_turn (Matching Self) [ Add_type Creature; Set_base_pt (Const 4, Const 4) ]))
        ]
  ; base_def
      ~coverage:Full
      "Retrofitter Foundry"
      ~activated:
        [ act
            ~label:"Create 1/1 Servo"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            (Core (create_token Token_spec.servo_1_1))
        ; act
            ~label:"Sac Servo -> 1/1 Thopter"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:1 []
              ; tap_self = true
              ; sacrifice_matching = Activation_cost.sacrifice (Has_subtype (Creature_type "Servo"))
              }
            (Core (create_token Token_spec.thopter_1_1))
        ; act
            ~label:"Sac Thopter -> 4/4 Construct"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; sacrifice_matching = Activation_cost.sacrifice (Has_subtype (Creature_type "Thopter"))
              }
            (Core (create_token Token_spec.construct_4_4))
        ; act
            ~label:"Untap Foundry"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:3 [] }
            (Core (untap (Matching Self)))
        ]
  ; base_def
      ~coverage:Full
      "Sensei's Divining Top"
      ~activated:
        [ act
            ~label:"Look at top 3"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [] }
            (Core (Look_at (Reorder_top { count = 3; may_shuffle = false })))
        ; act
            ~label:"Draw and put Top on library"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core
               (Sequence [ Draw (Controller, Const 1); Move_object (Source (`Battlefield, `Library_top)) ]))
        ]
  ; base_def
      ~coverage:Full
      "Soul-Guide Lantern"
      ~triggers:
        [ trig
            ~label:"Soul-Guide Lantern ETB"
            (Trigger_event.enters Self)
            (Core (Move_object (Exile_card (`Gy_card Object_filter.Any))))
        ]
      ~activated:
        [ act
            ~label:"Exile opponents' graveyards"
            ~cost:{ Activation_cost.empty with tap_self = true; sacrifice_self = true }
            (Core (move_matching ~from_zone:(`Graveyards (Each Opponent)) Any Exile))
        ; act
            ~label:"Draw a card"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:1 []
              ; tap_self = true
              ; sacrifice_self = true
              }
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Tainted Sigil"
      ~activated:
        [ act
            ~label:"Gain life = total life lost this turn"
            ~cost:{ Activation_cost.empty with tap_self = true; sacrifice_self = true }
            (Core (Gain_life (Controller, Life_lost_this_turn Any)))
        ]
  ; base_def
      ~coverage:Full
      "Temple Bell"
      ~activated:
        [ act
            ~label:"Each player draws a card"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core (Draw (Each Any, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Tezzeret, Master of the Bridge"
      ~is_planeswalker:true
      ~statics:
        [ Grant_cast_keyword
            { filter = Or [ Has_type Creature; Planeswalker ]; keyword = `Affinity; applies_to = You }
        ; Entry (Counters (Loyalty, Const 5))
        ]
      ~activated:
        [ act
            ~label:"+2: Drain X = artifacts"
            ~timing:Sorcery_speed
            ~once_per_turn:true
            ~cost:{ Activation_cost.empty with add_loyalty = 2 }
            (Core
               (Sequence
                  [ damage_each
                      ~players:(Each Opponent)
                      (Count_objects (And [ Has_type Artifact; Controlled_by You ]))
                  ; Gain_life (Controller, Count_objects (And [ Has_type Artifact; Controlled_by You ]))
                  ]))
        ; act
            ~label:"-8: Exile ten and put artifacts onto battlefield"
            ~cost:{ Activation_cost.empty with remove_counters = Some (Loyalty, 8) }
            ~timing:Sorcery_speed
            ~once_per_turn:true
            (Special Tezzeret_ultimate)
        ; act
            ~label:"-3: Return artifact from GY"
            ~cost:{ Activation_cost.empty with remove_counters = Some (Loyalty, 3) }
            ~timing:Sorcery_speed
            ~once_per_turn:true
            (Core
               (Move_object (From_graveyard (`Own_gy_permanent (Object_filter.Has_type Artifact), `Hand))))
        ]
  ; base_def
      ~coverage:Full
      "The Wind Crystal"
      ~statics:
        [ Cost_modifier { filter = Has_color W; delta = Const (-1); applies_to = You }
        ; Replace `Double_life_gain
        ]
      ~activated:
        [ act
            ~label:"Grant flying and lifelink"
            ~resolution_text:"Granted keywords to own creatures until EOT"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:4 [ W; W ]; tap_self = true }
            (Core
               (this_turn
                  (Matching (And [ Has_type Creature; Controlled_by You ]))
                  [ Add_keyword Flying; Add_keyword Lifelink ]))
        ]
  ; base_def
      ~coverage:Full
      "Unwinding Clock"
      ~statics:[ Untap_on_others_steps (And [ Controlled_by You; Has_type Artifact ]) ]
  ; base_def
      ~coverage:Full
      "Wayfarer's Bauble"
      ~activated:
        [ act
            ~label:"Search basic land tapped"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:2 []
              ; tap_self = true
              ; sacrifice_self = true
              }
            (Core (search_and_reveal ~tapped:true ~to_zone:Battlefield (And [ Has_type Land; Basic ])))
        ]
  ; base_def
      ~coverage:Full
      "Wedding Ring"
      ~statics:[ Special Mirror_turn_draw_and_life ]
      ~triggers:
        [ trig
            ~label:"Wedding Ring copy"
            (Trigger_event.enters ~cast_only:true Self)
            (Core (Create_copy { who = Target (`Player Opponent); copy = `Source; tapped = false; nonlegendary = false; base_pt = None }))
        ]
    (* ==================== ENCHANTMENTS + CR STAPLES ==================== *)
  ; base_def
      ~coverage:Full
      "Roiling Vortex"
      ~triggers:
        [ trig
            ~label:"Roiling Vortex upkeep"
            (Trigger_event.Step_begins (Upkeep, Any))
            (Core (Deal_damage (Affected_player, Const 1)))
        ; trig
            ~label:"Roiling Vortex free spell"
            (Trigger_event.cast ~caster:Any ~without_mana:true Any)
            (Core (Deal_damage (Affected_player, Const 5)))
        ]
      ~activated:
        [ act
            ~label:"Opponents can't gain life this turn"
            ~cost:{ Activation_cost.empty with mana = mc [ R ] }
            (Core (Prevent (`Life_gain Opponent)))
        ]
  ; base_def
      ~coverage:Full
      "Fevered Visions"
      ~triggers:
        [ trig
            ~label:"Fevered Visions"
            (Trigger_event.Step_begins (End_step, Active_player))
            (Core
               (Sequence
                  [ Draw (Each Affected_player, Const 1)
                  ; If
                      { cond = Active_opponent_with_cards 4
                      ; then_ = Deal_damage (Affected_player, Const 2)
                      ; else_ = Nop
                      }
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Authority of the Consuls"
      ~statics:[ Entry (Tapped (And [ Controlled_by Opponent; Has_type Creature ])) ]
      ~triggers:
        [ trig
            ~label:"Authority of the Consuls gain 1"
            (Trigger_event.enters ~controller:Opponent (Has_type Creature))
            (Core (Gain_life (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Black Market Connections"
      ~triggers:
        [ trig
            ~label:"Black Market Connections"
            (Trigger_event.Step_begins (First_main, You))
            (Core
               (Modal
                  { header = "Black Market Connections"
                  ; presentation = `Printed
                  ; min_choices = 1
                  ; max_choices = 3
                  ; modes =
                      [ ( "Sell Contraband — Treasure"
                        , Sequence [ create_token Token_spec.treasure; Lose_life (Controller, Const 1) ] )
                      ; ( "Buy Information — draw"
                        , Sequence [ Draw (Controller, Const 1); Lose_life (Controller, Const 2) ] )
                      ; ( "Hire a Mercenary — 3/2 Shapeshifter"
                        , Sequence
                            [ create_token Token_spec.shapeshifter_3_2; Lose_life (Controller, Const 3) ]
                        )
                      ]
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Blind Obedience"
      ~extra_keywords:[ Extort ]
      ~statics:
        [ Entry (Tapped (And [ Controlled_by Opponent; Or [ Has_type Artifact; Has_type Creature ] ])) ]
  ; base_def
      ~coverage:Full
      "Bloodchief Ascension"
      ~triggers:
        [ trig
            ~label:"Bloodchief quest counter"
            ~condition:Opp_lost_at_least_2_life_this_turn
            (Trigger_event.Step_begins (End_step, Any))
            (Core (May (add_counters Quest (Const 1))))
        ; trig
            ~label:"Bloodchief drain 2"
            ~condition:(Self_has_at_least_counters (Quest, 3))
            (Trigger_event.Graveyard_move (`Entering, Opponent, Any))
            (Core
               (May
                  (Sequence
                     [ Lose_life (Each Affected_player, Const 2); Gain_life (Controller, Previous_count) ])))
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
            (Core (May (Draw (Controller, Const 1))))
        ]
  ; base_def
      ~coverage:Full
      "Darksteel Mutation"
      ~subtypes:[ Aura ]
      ~spell:(Permanent_aura { enchant = `Creature Object_filter.Any })
      ~statics:
        [ grant
            Attached_to_source
            [ Set_types_and_subtypes
                { types = [ Artifact; Creature ]; subtypes = [ Creature_type "Insect" ] }
            ; Remove_all_abilities
            ; Add_keyword Indestructible
            ; Set_base_pt (Const 0, Const 1)
            ]
        ]
  ; base_def
      ~coverage:Full
      "Descent into Avernus"
      ~triggers:
        [ trig
            ~label:"Descent into Avernus"
            (Trigger_event.Step_begins (Upkeep, You))
            (Core
               (Sequence
                  [ add_counters Descent (Const 2)
                  ; create_token ~who:(Each Any) ~count:(Source_counters Descent) Token_spec.treasure
                  ; damage_each ~players:(Each Any) (Source_counters Descent)
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Dictate of Kruphix"
      ~extra_keywords:[ Flash ]
      ~triggers:
        [ trig
            ~label:"Dictate of Kruphix draw"
            (Trigger_event.Step_begins (Draw, Any))
            (Core (Draw (Each Affected_player, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Exquisite Blood"
      ~triggers:
        [ trig
            ~label:"Exquisite Blood gain"
            (Trigger_event.Life_change (Opponent, `Lose))
            (Core (Gain_life (Controller, Trigger_amount)))
        ]
  ; base_def
      ~coverage:Full
      "Font of Agonies"
      ~triggers:
        [ trig
            ~label:"Font of Agonies blood counters"
            (Trigger_event.Life_change (You, `Pay))
            (Core (add_counters Blood Trigger_amount))
        ]
      ~activated:
        [ act
            ~label:"Remove 4 blood counters: Destroy creature"
            ~cost:
              { Activation_cost.empty with mana = mc ~generic:1 [ B ]; remove_counters = Some (Blood, 4) }
            (Core (destroy (`Creature Object_filter.Any)))
        ]
  ; base_def
      ~coverage:Full
      "Courser of Kruphix"
      ~subtypes:[ Creature_type "Centaur" ]
      ~statics:
        [ Look_at_library_top { public = true }
        ; Play_from_top { cond = Always; filter = Has_type Land; lands = true; pay_life = false }
        ]
      ~triggers:
        [ trig
            ~label:"Courser of Kruphix — landfall"
            (Trigger_event.enters ~controller:You (Has_type Land))
            (Core (Gain_life (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Future Sight"
      ~statics:
        [ Look_at_library_top { public = true }
        ; Play_from_top { cond = Always; filter = Any; lands = true; pay_life = false }
        ]
  ; base_def
      ~coverage:Full
      "Ghostly Prison"
      ~statics:[ Attack_tax { amount = Const 2; planeswalkers = false } ]
  ; base_def
      ~coverage:Full
      "Grasp of Fate"
      ~triggers:
        [ trig ~label:"Grasp of Fate ETB exile" (Trigger_event.enters Self) (Special Grasp_of_fate_etb) ]
  ; base_def
      ~coverage:Full
      "Greed"
      ~activated:
        [ act
            ~label:"Pay B + 2 life: Draw"
            ~cost:{ Activation_cost.empty with mana = mc [ B ]; pay_life = 2 }
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Imprisoned in the Moon"
      ~subtypes:[ Aura ]
      ~spell:
        (Permanent_aura
           { enchant = `Permanent (Object_filter.Or [ Has_type Creature; Has_type Land; Planeswalker ]) })
      ~statics:
        [ grant
            Attached_to_source
            [ Set_types_and_subtypes { types = [ Land ]; subtypes = [] }
            ; Set_colors []
            ; Remove_all_abilities
            ; Grant_ability (Tap_for_mana Colorless)
            ]
        ]
  ; base_def
      ~coverage:Full
      "Lunar Convocation"
      ~triggers:
        [ trig
            ~label:"Lunar Convocation end step"
            ~condition:Controller_gained_life
            (Trigger_event.Step_begins (End_step, You))
            (Core (Lose_life (Each Opponent, Const 1)))
        ; trig
            ~label:"Lunar Convocation Bat"
            ~condition:Controller_gained_and_lost_life
            (Trigger_event.Step_begins (End_step, You))
            (Core (create_token Token_spec.bat_1_1_flying))
        ]
      ~activated:
        [ act
            ~label:"Pay 1B + 2 life: Draw"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [ B ]; pay_life = 2 }
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Oath of Lieges"
      ~triggers:
        [ trig
            ~label:"Oath of Lieges land fetch"
            (Trigger_event.Step_begins (Upkeep, Any))
            (Special Oath_land)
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
            (Core (May (Draw (Controller, Const 1))))
        ]
  ; base_def
      ~coverage:Full
      "Phyrexian Reclamation"
      ~activated:
        [ act
            ~label:"Return creature from GY"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [ B ]; pay_life = 2 }
            (Core
               (Move_object (From_graveyard (`Own_gy_permanent (Object_filter.Has_type Creature), `Hand))))
        ]
  ; base_def
      ~coverage:Full
      "Polluted Bonds" (* CR 609.3. The gain is independent of whether the opponent can lose life. *)
      ~triggers:
        [ trig
            ~label:"Polluted Bonds drain 2"
            (Trigger_event.enters ~controller:Opponent (Has_type Land))
            (Core
               (Sequence [ Lose_life (Each Affected_player, Const 2); Gain_life (Controller, Const 2) ]))
        ]
  ; base_def
      ~coverage:Full
      "Propaganda"
      ~statics:[ Attack_tax { amount = Const 2; planeswalkers = false } ]
  ; base_def
      ~coverage:Full
      "Repercussion"
      ~triggers:
        [ trig
            ~label:"Repercussion redirect"
            (Trigger_event.damage_received Any)
            (Core (Deal_damage (Event_controller, Trigger_amount)))
        ]
  ; base_def
      ~coverage:Full
      "Sanguine Bond"
      ~triggers:
        [ trig
            ~label:"Sanguine Bond drain"
            (Trigger_event.Life_change (You, `Gain))
            (Core (Lose_life (Target (`Player Player_rel.Opponent), Trigger_amount)))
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
            (Core (Move_object (Bounce (`Creature (Controlled_by Affected_player)))))
        ]
  ; base_def
      ~coverage:Full
      "Smothering Tithe"
      ~triggers:
        [ trig
            ~label:"Smothering Tithe"
            ~optional_payment:(Affected_player_may_pay_to_prevent 2)
            (Trigger_event.Draw_card (Opponent, None))
            (Core (create_token Token_spec.treasure))
        ]
  ; base_def
      ~coverage:Full
      "Sphere of Safety"
      ~statics:
        [ Attack_tax
            { amount = Count_objects (And [ Has_type Enchantment; Controlled_by You ])
            ; planeswalkers = true
            }
        ]
  ; base_def
      ~coverage:Full
      "Struggle for Project Purity"
      ~statics:[ Entry (Choose [ "Brotherhood"; "Enclave" ]) ]
      ~triggers:
        [ trig
            ~label:"Struggle for Project Purity Brotherhood"
            ~condition:(Chosen_mode 0)
            (Trigger_event.Step_begins (Upkeep, You))
            (Core (Sequence [ Draw (Each Opponent, Const 1); Draw (Controller, Previous_count) ]))
        ; trig
            ~label:"Enclave"
            ~condition:(Chosen_mode 1)
            (Trigger_event.attacks ~player:Opponent ~defending:You ())
            (Core
               (Counters
                  (On_player (Each Affected_player, `Rad), Scale (2, Trigger_amount))))
        ]
  ; base_def
      ~coverage:Full
      "Trouble in Pairs"
      ~statics:[ Skip_opp_extra_turns ]
      ~triggers:
        [ trig
            ~label:"Trouble in Pairs (2nd draw)"
            (Trigger_event.Draw_card (Opponent, Some 2))
            (Core (Draw (Controller, Const 1)))
        ; trig
            ~label:"Trouble in Pairs (2nd spell)"
            (Trigger_event.cast ~caster:Opponent ~nth_this_turn:2 Any)
            (Core (Draw (Controller, Const 1)))
        ; trig
            ~label:"Trouble in Pairs (2+ attackers)"
            (Trigger_event.attacks ~player:Opponent ~defending:You ~minimum:2 ())
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Unstoppable Plan"
      ~triggers:
        [ trig
            ~label:"Unstoppable Plan untap"
            (Trigger_event.Step_begins (End_step, You))
            (Core (untap (Matching (And [ Controlled_by You; Not (Has_type Land) ]))))
        ]
  ; base_def
      ~coverage:Full
      "Wound Reflection"
      ~triggers:
        [ trig
            ~label:"Wound Reflection"
            (Trigger_event.Step_begins (End_step, Any))
            (Core (Lose_life (Each Opponent, Recipient_life_lost_this_turn)))
        ]
    (* Classic CR Layer & Replacement test staples *)
  ; base_def
      ~coverage:Full
      "Blood Moon"
      ~statics:[ grant (And [ Has_type Land; Not Basic ]) [ Become_basic_land Mountain ] ]
  ; base_def
      ~coverage:Full
      "Magus of the Moon"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~statics:[ grant (And [ Has_type Land; Not Basic ]) [ Become_basic_land Mountain ] ]
  ; base_def
      ~coverage:Full
      "Urborg, Tomb of Yawgmoth"
      ~statics:[ grant (Has_type Land) [ Add_basic_land_type Swamp ] ]
  ; base_def
      ~coverage:Full
      "Humility"
      ~statics:[ grant (Has_type Creature) [ Remove_all_abilities; Set_base_pt (Const 1, Const 1) ] ]
  ; base_def
      ~coverage:Full
      "Dress Down"
      ~extra_keywords:[ Flash ]
      ~statics:[ grant (Has_type Creature) [ Remove_all_abilities ] ]
      ~triggers:
        [ trig ~label:"Dress Down — draw" (Trigger_event.enters Self) (Core (Draw (Controller, Const 1)))
        ; trig
            ~label:"Dress Down — sacrifice"
            (Trigger_event.Step_begins (End_step, Any))
            (Core (Move_object (Source (`Battlefield, `Sacrifice))))
        ]
  ; base_def
      ~coverage:Full
      "Rest in Peace"
      ~statics:[ Replace_graveyard_with_exile ]
      ~triggers:
        [ trig
            ~label:"Rest in Peace exile all graveyards"
            (Trigger_event.enters Self)
            (Core (move_matching ~from_zone:(`Graveyards (Each Any)) Any Exile))
        ]
  ; base_def
      ~coverage:Full
      "Boomerang"
      ~spell:(resolves (Move_object (Bounce (`Permanent Object_filter.Any))))
    (* ==================== CREATURES ==================== *)
  ; base_def
      ~coverage:Full
      "Runaway Steam-Kin"
      ~subtypes:[ Creature_type "Elemental" ]
      ~triggers:
        [ trig
            ~label:"Runaway Steam-Kin"
            ~condition:(Self_has_fewer_than_counters (Plus_one, 3))
            (Trigger_event.cast (Has_color R))
            (Core (add_counters Plus_one (Const 1)))
        ]
      ~activated:
        [ act
            ~label:"Remove three +1/+1 counters to add {R}{R}{R}"
            ~cost:{ Activation_cost.empty with remove_counters = Some (Plus_one, 3) }
            (Core (Add_mana { mana = Fixed (Color R); amount = Const 3; retention = Until_step_end }))
        ]
  ; base_def
      ~coverage:Full
      "Prodigal Pyromancer"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~activated:[ ping ]
  ; base_def
      ~coverage:Full
      "Third Path Iconoclast"
      ~subtypes:[ Creature_type "Human"; Creature_type "Monk" ]
      ~triggers:
        [ trig
            ~label:"Third Path Iconoclast"
            (Trigger_event.cast (Not (Has_type Creature)))
            (Core
               (create_token
                  { Token_spec.servo_1_1 with
                    name = "Soldier Token"
                  ; subtypes = [ Artifact_creature_type "Soldier" ]
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Thought Monitor"
      ~subtypes:[ Creature_type "Construct" ]
      ~extra_keywords:[ Flying; Affinity_for_artifacts ]
      ~triggers:
        [ trig ~label:"Thought Monitor" (Trigger_event.enters Self) (Core (Draw (Controller, Const 2))) ]
  ; base_def
      ~coverage:Full
      "The Gaffer"
      ~subtypes:[ Creature_type "Halfling"; Creature_type "Peasant" ]
      ~triggers:
        [ trig
            ~label:"The Gaffer"
            ~condition:Controller_gained_three_life
            (Trigger_event.Step_begins (End_step, Any))
            (Core (Draw (Controller, Const 1)))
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
            (Core (Lose_life (Each Opponent, Const 3)))
        ]
  ; base_def
      ~coverage:Full
      "Gelectrode"
      ~subtypes:[ Creature_type "Weird" ]
      ~triggers:
        [ trig
            ~label:"Untap Gelectrode"
            (Trigger_event.cast (Or [ Has_type Instant; Has_type Sorcery ]))
            (Core (May (untap (Matching Self))))
        ]
      ~activated:[ ping ]
  ; base_def
      ~coverage:Full
      "Ancient Stone Idol"
      ~subtypes:[ Creature_type "Golem" ]
      ~extra_keywords:[ Flash; Trample ]
      ~statics:
        [ Cost_modifier { filter = Self; delta = Scale (-1, Attacking_creature_count); applies_to = You }
        ]
      ~triggers:
        [ trig
            ~label:"Ancient Stone Idol Construct token"
            (Trigger_event.Dies Self)
            (Core (create_token Token_spec.construct_6_12_trample))
        ]
  ; base_def
      ~coverage:Full
      "Archmage Emeritus"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~triggers:
        [ trig
            ~label:"Archmage Emeritus Magecraft"
            (Trigger_event.cast ~include_copies:true (Or [ Has_type Instant; Has_type Sorcery ]))
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Astarion, the Decadent"
      ~subtypes:[ Creature_type "Vampire"; Creature_type "Elf"; Creature_type "Rogue" ]
      ~extra_keywords:[ Deathtouch; Lifelink ]
      ~triggers:
        [ trig
            ~label:"Astarion end step"
            (Trigger_event.Step_begins (End_step, You))
            (Core
               (Up_to_one_target
                  { labels = Some ("Astarion — choose Feed or Friends", "Feed", "Friends")
                  ; chosen = Lose_life (Target (`Player Opponent), Recipient_life_lost_this_turn)
                  ; declined = Gain_life (Controller, Life_gained_this_turn)
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Baleful Strix"
      ~subtypes:[ Creature_type "Bird" ]
      ~extra_keywords:[ Flying; Deathtouch ]
      ~triggers:
        [ trig ~label:"Baleful Strix ETB" (Trigger_event.enters Self) (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Bazaar Trader"
      ~subtypes:[ Creature_type "Goblin" ]
      ~activated:
        [ act
            ~label:"Donate permanent"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core
               (Change_control
                  { control =
                      Give
                        ( `Permanent
                            (And
                               [ Controlled_by You
                               ; Or [ Has_type Artifact; Has_type Creature; Has_type Land ]
                               ])
                        , `Player Any )
                  ; duration = Permanent_indefinite
                  ; on_change = None
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Birgi, God of Storytelling"
      ~subtypes:[ Creature_type "God" ]
      ~statics:[ Special Boast_twice ]
      ~faces:
        (Modal_spell
           { name = "Harnfel, Horn of Bounty"
           ; mana_cost = mc ~generic:4 [ R ]
           ; types = [ Artifact ]
           ; subtypes = []
           ; extra_keywords = []
           ; power = None
           ; toughness = None
           ; is_legendary = true
           ; oracle_text =
               "Discard a card: Exile the top two cards of your library. You may play those cards this \
                turn."
           ; spell = resolves Nop
           ; additional_costs = []
           ; activated =
               [ act
                   ~label:"Discard a card to exile two"
                   ~cost:{ Activation_cost.empty with discard_card = true }
                   (Core
                      (Exile_impulse
                         { count = Const 2
                         ; duration = Some Until_end_of_turn
                         ; free_cast = false
                         }))
               ]
           })
      ~triggers:
        [ trig
            ~label:"Birgi red mana"
            (Trigger_event.cast Any)
            (Core (Add_mana { mana = Fixed (Color R); amount = Const 1; retention = Until_turn_end }))
        ]
    (* Back face verified via Scryfall MH3 #243:
       https://scryfall.com/card/mh3/243/boggart-trawler-boggart-bog "As this land enters, you may pay 3
       life. If you don't, it enters tapped. [{T}]: Add [{B}]." *)
  ; base_def
      ~coverage:Full
      "Boggart Trawler"
      ~subtypes:[ Creature_type "Goblin" ]
      ~faces:(mana_land_face "Boggart Bog" B `Pay_three)
      ~triggers:
        [ trig
            ~label:"Boggart Trawler exile GY"
            (Trigger_event.enters Self)
            (Core (move_matching ~from_zone:(`Graveyards (Target (`Player Player_rel.Any))) Any Exile))
        ]
  ; base_def
      ~coverage:Full
      "Chandra's Incinerator"
      ~subtypes:[ Creature_type "Elemental" ]
      ~extra_keywords:[ Trample ]
      ~statics:
        [ Cost_modifier
            { filter = Self; delta = Scale (-1, Opponent_noncombat_damage_this_turn); applies_to = You }
        ]
      ~triggers:
        [ trig
            ~label:"Chandra's Incinerator burn"
            (Trigger_event.damage ~kind:Noncombat (Controlled_by You) (Affected Opponent))
            (Core
               (Deal_damage
                  (Target (`Damageable_permanent (Controlled_by Affected_player)), Trigger_amount)))
        ]
  ; base_def
      ~coverage:Full
      "Children of Korlis"
      ~subtypes:[ Creature_type "Human"; Creature_type "Rebel"; Creature_type "Cleric" ]
      ~activated:
        [ act
            ~label:"Sacrifice: Gain life lost this turn"
            ~cost:{ Activation_cost.empty with sacrifice_self = true }
            (Core (Gain_life (Controller, Life_lost_this_turn You)))
        ]
  ; base_def
      ~coverage:Full
      "Consecrated Sphinx"
      ~subtypes:[ Creature_type "Sphinx" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Consecrated Sphinx draw 2"
            (Trigger_event.Draw_card (Opponent, None))
            (Core (May (Draw (Controller, Const 2))))
        ]
  ; base_def
      ~coverage:Full
      "Coruscation Mage"
      ~subtypes:[ Creature_type "Otter"; Creature_type "Wizard" ]
        (* CR 702.175a. The optional payment is in addition to the spell's cost, including when cast
           without paying that cost. *)
      ~additional_costs:[ Offspring (mc ~generic:2 []) ]
      ~triggers:
        [ trig
            ~label:"Coruscation Mage ping"
            (Trigger_event.cast (Not (Has_type Creature)))
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Coveted Falcon"
      ~subtypes:[ Creature_type "Bird" ]
      ~faces:
        (Disguisable
           { turn_up_cost = mc ~generic:1 [ U ]
           ; when_turned_up = Some ("Coveted Falcon — donate", Special Falcon_give)
           })
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Coveted Falcon reclaim"
            (Trigger_event.attacks ~attacker:Self ())
            (Core
               (Change_control
                  { control = Take (`Permanent (And [ Owned_by You; Controlled_by Opponent ]))
                  ; duration = Permanent_indefinite
                  ; on_change = None
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Death's Shadow"
      ~subtypes:[ Creature_type "Avatar" ]
      ~statics:[ grant Self [ Modify_pt (Scale (-1, Controller_life), Scale (-1, Controller_life)) ] ]
  ; base_def
      ~coverage:Full
      "Electrostatic Field"
      ~subtypes:[ Creature_type "Wall" ]
      ~extra_keywords:[ Defender ]
      ~triggers:
        [ trig
            ~label:"Electrostatic Field ping"
            (Trigger_event.cast (Or [ Has_type Instant; Has_type Sorcery ]))
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Elenda, Saint of Dusk"
      ~subtypes:[ Creature_type "Vampire"; Creature_type "Knight" ]
      ~extra_keywords:[ Lifelink; Hexproof_from_instants ]
      ~statics:
        [ grant
            ~cond:(Compare (Controller_life, Gt, Const 40))
            Self
            [ Modify_pt (Const 1, Const 1); Add_keyword Menace ]
        ; grant ~cond:(Compare (Controller_life, Ge, Const 50)) Self [ Modify_pt (Const 5, Const 5) ]
        ]
  ; base_def
      ~coverage:Full
      "Emry, Lurker of the Loch"
      ~subtypes:[ Creature_type "Merfolk"; Creature_type "Wizard" ]
      ~extra_keywords:[ Affinity_for_artifacts ]
      ~triggers:
        [ trig ~label:"Emry mill 4" (Trigger_event.enters Self) (Core (Mill (Controller, Const 4))) ]
      ~activated:
        [ act
            ~label:"Enable casting GY artifact"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core
               (Grant_play_permission
                  { lands = false
                  ; cards = Graveyard_card (`Own_gy_permanent (Has_type Artifact))
                  ; duration = Until_end_of_turn
                  ; free_cast = false
                  ; stack_exit = Normal
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Erebor Flamesmith"
      ~subtypes:[ Creature_type "Dwarf"; Creature_type "Artificer" ]
      ~triggers:
        [ trig
            ~label:"Erebor Flamesmith ping"
            (Trigger_event.cast (Or [ Has_type Instant; Has_type Sorcery ]))
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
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
            (Core (add_counters Plus_one (Const 1)))
        ; trig
            ~label:"Exemplar draw"
            ~once_per_turn:true
            (Trigger_event.Counter_added (Self, None))
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Faerie Mastermind"
      ~subtypes:[ Creature_type "Faerie"; Creature_type "Rogue" ]
      ~extra_keywords:[ Flash; Flying ]
      ~triggers:
        [ trig
            ~label:"Faerie Mastermind draw"
            (Trigger_event.Draw_card (Opponent, Some 2))
            (Core (Draw (Controller, Const 1)))
        ]
      ~activated:
        [ act
            ~label:"Each player draws"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:3 [ U ] }
            (Core (Draw (Each Any, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Firebrand Archer"
      ~subtypes:[ Creature_type "Human"; Creature_type "Archer" ]
      ~triggers:
        [ trig
            ~label:"Firebrand Archer ping"
            (Trigger_event.cast (Not (Has_type Creature)))
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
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
            (Core (Deal_damage (Event_subject, Const 2)))
        ]
  ; base_def
      ~coverage:Full
      "Goblin Electromancer"
      ~subtypes:[ Creature_type "Goblin"; Creature_type "Wizard" ]
      ~statics:
        [ Cost_modifier
            { filter = Or [ Has_type Instant; Has_type Sorcery ]; delta = Const (-1); applies_to = You }
        ]
  ; base_def
      ~coverage:Full
      "Goblin Sharpshooter"
      ~subtypes:[ Creature_type "Goblin" ]
      ~statics:[ Doesnt_untap_in_untap_step ]
      ~triggers:
        [ trig
            ~label:"Goblin Sharpshooter untap"
            (Trigger_event.Dies (Has_type Creature))
            (Core (untap (Matching Self)))
        ]
      ~activated:[ ping ]
  ; base_def
      ~coverage:Full
      "Golbez, Crystal Collector"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~triggers:
        [ trig
            ~label:"Golbez surveil 1"
            (Trigger_event.enters ~controller:You (Has_type Artifact))
            (Core (Look_at (Surveil 1)))
        ; trig
            ~label:"Golbez end step"
            ~condition:Controller_controls_four_or_more_artifacts
            (Trigger_event.Step_begins (End_step, You))
            (Core
               (If
                  { cond =
                      Check
                        (Compare
                           (Count_objects (And [ Has_type Artifact; Controlled_by You ]), Ge, Const 4))
                  ; then_ =
                      Sequence
                        [ Move_object (From_graveyard (`Own_gy_permanent (Has_type Creature), `Hand))
                        ; If
                            { cond =
                                Check
                                  (Compare
                                     ( Count_objects (And [ Has_type Artifact; Controlled_by You ])
                                     , Ge
                                     , Const 8 ))
                            ; then_ = Lose_life (Each Opponent, Previous_power)
                            ; else_ = Nop
                            }
                        ]
                  ; else_ = Nop
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Gray Merchant of Asphodel"
      ~subtypes:[ Creature_type "Zombie" ]
      ~triggers:
        [ trig
            ~label:"Gray Merchant devotion drain"
            (Trigger_event.enters Self)
            (Core
               (Sequence [ Lose_life (Each Opponent, Devotion B); Gain_life (Controller, Previous_count) ]))
        ]
  ; base_def
      ~coverage:Full
      "Haliya, Guided by Light"
      ~subtypes:[ Creature_type "Human"; Creature_type "Soldier" ]
      ~alt_costs:[ Warp (mc [ W ]) ]
      ~triggers:
        [ trig
            ~label:"Haliya gain 1 life"
            (Trigger_event.enters ~controller:You (Or [ Has_type Creature; Has_type Artifact ]))
            (Core (Gain_life (Controller, Const 1)))
        ; trig
            ~label:"Haliya end step draw"
            (Trigger_event.Step_begins (End_step, You))
            (Core
               (If
                  { cond = Check (Compare (Life_gained_this_turn, Ge, Const 3))
                  ; then_ = Draw (Controller, Const 1)
                  ; else_ = Nop
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Heliod, the Radiant Dawn"
      ~faces:
        (transforming
           ~types:[ Enchantment; Creature ]
           ~power:4
           ~toughness:6
           ~mana_cost:(Card.Mana_cost.make ~generic:2 [ W; U ])
           "Heliod, the Warped Eclipse"
           ~subtypes:[ Creature_type "Phyrexian"; Creature_type "God" ]
           ~statics:
             [ Grant_cast_keyword { filter = Any; keyword = `Flash; applies_to = You }
             ; Cost_modifier
                 { filter = Any; delta = Scale (-1, Cards_drawn_this_turn Opponent); applies_to = You }
             ])
      ~subtypes:[ Creature_type "God" ]
      ~activated:
        [ act
            ~label:"Transform Heliod"
            ~timing:Sorcery_speed
            ~cost:{ Activation_cost.empty with mana = mc ~generic:3 ~phyrexian:[ U ] [] }
            (Core (Transform `In_place))
        ]
      ~triggers:
        [ trig
            ~label:"Heliod return enchantment"
            (Trigger_event.enters Self)
            (Core
               (Move_object
                  (From_graveyard
                     ( `Own_gy_permanent
                         (And [ Has_type Enchantment; Not (Has_subtype (Creature_type "God")) ])
                     , `Hand ))))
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
            (Core
               (Sequence
                  [ Draw (Controller, Const 2)
                  ; Change_control
                      { control = Give (`Self, `Player Opponent)
                      ; duration = Permanent_indefinite
                      ; on_change = None
                      }
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Imotekh the Stormlord"
      ~subtypes:[ Creature_type "Necron" ]
      ~triggers:
        [ trig
            ~label:"Imotekh create two 2/2 Necrons"
            (Trigger_event.Graveyard_move (`Leaving, You, Has_type Artifact))
            (Core (create_token ~count:(Const 2) Token_spec.necron_2_2))
        ; trig
            ~label:"Imotekh Grand Strategist"
            (Trigger_event.Step_begins (Begin_combat, You))
            (let target : Target_spec.creature =
               `Creature (And [ Controlled_by You; Has_type Artifact; Not Self ])
             in
             Core
               (this_turn
                  (Target (target :> Target_spec.permanent))
                  [ Modify_pt (Const 2, Const 2); Add_keyword Menace ]))
        ]
  ; base_def
      ~coverage:Full
      "K'rrik, Son of Yawgmoth"
      ~subtypes:[ Creature_type "Phyrexian"; Creature_type "Horror"; Creature_type "Minion" ]
      ~mana_cost_override:(mc ~generic:4 ~phyrexian:[ B; B; B ] [])
      ~extra_keywords:[ Lifelink ]
      ~statics:[ Special Krrik_phyrexian_black ]
      ~triggers:
        [ trig
            ~label:"K'rrik +1/+1"
            (Trigger_event.cast (Has_color B))
            (Core (add_counters Plus_one (Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Kambal, Consul of Allocation"
      ~subtypes:[ Creature_type "Human"; Creature_type "Advisor" ]
      ~triggers:
        [ trig
            ~label:"Kambal drain 2"
            (Trigger_event.cast ~caster:Opponent (Not (Has_type Creature)))
            (Core
               (Sequence
                  [ Lose_life (Each Affected_player, Const 2); Gain_life (Controller, Previous_count) ]))
        ]
  ; base_def
      ~coverage:Full
      "Kami of the Crescent Moon"
      ~subtypes:[ Creature_type "Spirit" ]
      ~triggers:
        [ trig
            ~label:"Kami draw"
            (Trigger_event.Step_begins (Draw, Any))
            (Core (Draw (Each Affected_player, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Karlov of the Ghost Council"
      ~subtypes:[ Creature_type "Spirit"; Creature_type "Advisor" ]
      ~triggers:
        [ trig
            ~label:"Karlov +2/+2 counters"
            (Trigger_event.Life_change (You, `Gain))
            (Core (add_counters Plus_one (Const 2)))
        ]
      ~activated:
        [ act
            ~label:"Exile target creature"
            ~cost:{ Activation_cost.empty with mana = mc [ W; B ]; remove_counters = Some (Plus_one, 6) }
            (Core (Move_object (Permanent (`Creature Object_filter.Any, Exile))))
        ]
  ; base_def
      ~coverage:Full
      "Kessig Flamebreather"
      ~subtypes:[ Creature_type "Human"; Creature_type "Shaman" ]
      ~triggers:
        [ trig
            ~label:"Kessig Flamebreather ping"
            (Trigger_event.cast (Not (Has_type Creature)))
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Khârn the Betrayer"
      ~statics:[ Combat_requirement `Attack; Combat_requirement `Block; Special Prevent_damage_and_donate ]
      ~subtypes:[ Creature_type "Astartes"; Creature_type "Berserker" ]
      ~triggers:
        [ trig
            ~label:"Khârn Sigil of Corruption"
            (Trigger_event.Object_action (`Lose_control, Self))
            (Core (Draw (Controller, Const 2)))
        ]
  ; base_def
      ~coverage:Full
      "Kwain, Itinerant Meddler"
      ~subtypes:[ Creature_type "Rabbit"; Creature_type "Wizard" ]
      ~activated:
        [ act
            ~label:"Each player draws and gains 1"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Special Kwain_activate)
        ]
  ; base_def
      ~coverage:Full
      "Liberator, Urza's Battlethopter"
      ~subtypes:[ Creature_type "Thopter" ]
      ~extra_keywords:[ Flash; Flying ]
      ~statics:
        [ Grant_cast_keyword
            { filter = Or [ Has_type Artifact; Colorless ]; keyword = `Flash; applies_to = You }
        ]
      ~triggers:
        [ trig
            ~label:"Liberator grow"
            ~condition:Self_power_below_mana_spent
            (Trigger_event.cast Any)
            (Core (add_counters Plus_one (Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Liesa, Shroud of Dusk"
      ~subtypes:[ Creature_type "Angel" ]
      ~extra_keywords:[ Flying; Lifelink ]
      ~statics:[ Special Liesa_commander_life_tax ]
      ~triggers:
        [ trig
            ~label:"Liesa spell tax"
            (Trigger_event.cast ~caster:Any Any)
            (Core (Lose_life (Each Affected_player, Const 2)))
        ]
  ; base_def
      ~coverage:Full
      "Loran of the Third Path"
      ~subtypes:[ Creature_type "Human"; Creature_type "Artificer" ]
      ~extra_keywords:[ Vigilance ]
      ~triggers:
        [ trig
            ~label:"Loran destroy artifact/enchantment"
            (Trigger_event.enters Self)
            (Core
               (Up_to_one_target
                  { labels = None
                  ; chosen =
                      destroy (`Permanent (Object_filter.Or [ Has_type Artifact; Has_type Enchantment ]))
                  ; declined = Nop
                  }))
        ]
      ~activated:
        [ act
            ~label:"You and opponent draw"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core (Draw (You_and (`Player Opponent), Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Lotho, Corrupt Shirriff"
      ~subtypes:[ Creature_type "Halfling"; Creature_type "Rogue" ]
      ~triggers:
        [ trig
            ~label:"Lotho Treasure"
            (Trigger_event.cast ~caster:Any ~nth_this_turn:2 Any)
            (Core (Sequence [ Lose_life (Controller, Const 1); create_token Token_spec.treasure ]))
        ]
  ; base_def
      ~coverage:Full
      "Master of Etherium"
      ~subtypes:[ Creature_type "Vedalken"; Creature_type "Wizard" ]
      ~statics:
        [ grant
            Self
            [ Set_cda_pt
                ( Count_objects (And [ Has_type Artifact; Controlled_by You ])
                , Count_objects (And [ Has_type Artifact; Controlled_by You ]) )
            ]
        ; grant
            (And [ Has_type Creature; Has_type Artifact; Controlled_by You; Not Self ])
            [ Modify_pt (Const 1, Const 1) ]
        ]
  ; base_def
      ~coverage:Full
      "Metalwork Colossus"
      ~subtypes:[ Creature_type "Construct" ]
      ~statics:
        [ Cost_modifier
            { filter = Self
            ; delta =
                Scale
                  ( -1
                  , Total_mana_value
                      (And [ Has_type Artifact; Not (Has_type Creature); Controlled_by You ]) )
            ; applies_to = You
            }
        ]
      ~activated:
        [ act
            ~label:"Return from GY"
            ~cost:{ Activation_cost.empty with sacrifice_artifacts = 2 }
            ~from_zone:Graveyard
            (Core (Move_object (Source (`Graveyard, `Hand))))
        ]
  ; base_def
      ~coverage:Full
      "Necron Deathmark"
      ~subtypes:[ Creature_type "Necron" ]
      ~extra_keywords:[ Flash ]
      ~triggers:
        [ trig ~label:"Necron Deathmark destroy + mill 3" (Trigger_event.enters Self) (Special Deathmark)
        ]
  ; base_def
      ~coverage:Full
      "Nelly Borca, Impulsive Accuser"
      ~statics:[ Special Opponent_combat_draw ]
      ~subtypes:[ Creature_type "Human"; Creature_type "Detective" ]
      ~extra_keywords:[ Vigilance ]
      ~triggers:
        [ trig
            ~label:"Nelly Borca suspect & goad"
            (Trigger_event.attacks ~attacker:Self ())
            (Special Nelly_borca_attack)
        ]
  ; base_def
      ~coverage:Full
      "Niv-Mizzet, Ghost Counsel"
      ~subtypes:[ Creature_type "Spirit"; Creature_type "Dragon" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Niv-Mizzet life-to-cards"
            (Trigger_event.Life_change (You, `Gain))
            ~optional_payment:(Controller_may_pay_life_to_resolve Trigger_amount)
            (Core (Draw (Controller, Trigger_amount)))
        ]
      ~activated:
        [ act
            ~label:"Each opponent loses 1, you gain 1"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core (Sequence [ Lose_life (Each Opponent, Const 1); Gain_life (Controller, Const 1) ]))
        ]
    (* Back face verified via Scryfall MH3 #246:
       https://scryfall.com/card/mh3/246/pinnacle-monk-mystic-peak "As this land enters, you may pay 3
       life. If you don't, it enters tapped. [{T}]: Add [{R}]." *)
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
            (Core
               (Move_object
                  (From_graveyard
                     (`Own_gy_card (Object_filter.Or [ Has_type Instant; Has_type Sorcery ]), `Hand))))
        ]
  ; base_def
      ~coverage:Full
      "Psychic Frog"
      ~subtypes:[ Creature_type "Frog" ]
      ~triggers:
        [ trig
            ~label:"Psychic Frog draw"
            (Trigger_event.damage ~kind:Combat Self (Player Any))
            (Core (Draw (Controller, Const 1)))
        ]
      ~activated:
        [ act
            ~label:"Discard: +1/+1 counter"
            ~cost:{ Activation_cost.empty with discard_card = true }
            (Core (add_counters Plus_one (Const 1)))
        ; act
            ~label:"Exile 3 GY cards: Flying"
            ~cost:{ Activation_cost.empty with exile_gy_cards = 3 }
            (Core (this_turn (Matching Self) [ Add_keyword Flying ]))
        ]
  ; base_def
      ~coverage:Full
      "Psychosis Crawler"
      ~subtypes:[ Creature_type "Phyrexian"; Creature_type "Horror" ]
      ~statics:[ grant Self [ Set_cda_pt (Controller_hand_size, Controller_hand_size) ] ]
      ~triggers:
        [ trig
            ~label:"Psychosis Crawler drain"
            (Trigger_event.Draw_card (You, None))
            (Core (Lose_life (Each Opponent, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Razorkin Needlehead"
      ~subtypes:[ Creature_type "Human"; Creature_type "Assassin" ]
      ~statics:[ grant ~cond:Your_turn Self [ Add_keyword First_strike ] ]
      ~triggers:
        [ trig
            ~label:"Razorkin Needlehead ping"
            (Trigger_event.Draw_card (Opponent, None))
            (Core (Deal_damage (Affected_player, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Sai, Master Thopterist"
      ~subtypes:[ Creature_type "Human"; Creature_type "Artificer" ]
      ~triggers:
        [ trig
            ~label:"Sai Thopter token"
            (Trigger_event.cast (Has_type Artifact))
            (Core (create_token Token_spec.thopter_1_1))
        ]
      ~activated:
        [ act
            ~label:"Sacrifice 2 artifacts: Draw"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [ U ]; sacrifice_artifacts = 2 }
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Scrawling Crawler"
      ~subtypes:[ Creature_type "Phyrexian"; Creature_type "Construct" ]
      ~triggers:
        [ trig
            ~label:"Scrawling Crawler upkeep draw"
            (Trigger_event.Step_begins (Upkeep, You))
            (Core (Draw (Each Any, Const 1)))
        ; trig
            ~label:"Scrawling Crawler draw ping"
            (Trigger_event.Draw_card (Opponent, None))
            (Core (Lose_life (Each Affected_player, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Sokrates, Athenian Teacher"
      ~subtypes:[ Creature_type "Human"; Creature_type "Advisor" ]
      ~extra_keywords:[ Defender ]
      ~statics:[ grant ~cond:Untapped Self [ Add_keyword Hexproof ] ]
      ~activated:
        [ act
            ~label:"Sokratic Dialogue"
            ~resolution_text:"Sokratic Dialogue applied"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core
               (this_turn
                  (Target (`Creature Any))
                  [ Grant_ability (Prevent_combat_damage_and_draw "Sokratic Dialogue") ]))
        ]
  ; base_def
      ~coverage:Full
      "Sorin of House Markov"
      ~faces:
        (transforming
           ~types:[]
           "Sorin, Ravenous Neonate"
           ~is_planeswalker:true
           ~extra_keywords:[ Extort ]
           ~statics:[ Entry (Counters (Loyalty, Const 3)) ]
           ~activated:
             [ act
                 ~label:"+2: Create a Food"
                 ~timing:Sorcery_speed
                 ~once_per_turn:true
                 ~cost:{ Activation_cost.empty with add_loyalty = 2 }
                 (Core (create_token Token_spec.food))
             ; act
                 ~label:"-1: Deal damage"
                 ~timing:Sorcery_speed
                 ~once_per_turn:true
                 ~cost:{ Activation_cost.empty with remove_counters = Some (Loyalty, 1) }
                 (Core (Deal_damage (Target (`Damageable (Any, Any)), Life_gained_this_turn)))
             ; act
                 ~label:"-6: Gain control"
                 ~timing:Sorcery_speed
                 ~once_per_turn:true
                 ~cost:{ Activation_cost.empty with remove_counters = Some (Loyalty, 6) }
                 (Special Sorin_steal)
             ])
      ~triggers:
        [ trig
            ~label:"Transform Sorin"
            ~condition:Controller_gained_three_life
            (Trigger_event.Step_begins (Postcombat_main, You))
            (Core (Transform `Exile_return))
        ]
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
            (Core (Gain_life (Controller, Const 1)))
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
            (Core
               (Change_control
                  { control = Give (`Permanent (And [ Controlled_by You; Not Self ]), `Player Opponent)
                  ; duration = Permanent_indefinite
                  ; on_change = Some (`Resolve (Draw (Controller, Const 1)))
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Storm-Kiln Artist"
      ~subtypes:[ Creature_type "Dwarf"; Creature_type "Shaman" ]
      ~statics:
        [ grant Self [ Modify_pt (Count_objects (And [ Has_type Artifact; Controlled_by You ]), Const 0) ]
        ]
      ~triggers:
        [ trig
            ~label:"Storm-Kiln Artist Treasure"
            (Trigger_event.cast ~include_copies:true (Or [ Has_type Instant; Has_type Sorcery ]))
            (Core (create_token Token_spec.treasure))
        ]
  ; base_def
      ~coverage:Full
      "Suture Priest"
      ~subtypes:[ Creature_type "Phyrexian"; Creature_type "Cleric" ]
      ~triggers:
        [ trig
            ~label:"Suture Priest gain 1"
            (Trigger_event.enters ~controller:You (And [ Has_type Creature; Not Self ]))
            (Core (May (Gain_life (Controller, Const 1))))
        ; trig
            ~label:"Suture Priest opp loses 1"
            (Trigger_event.enters ~controller:Opponent (Has_type Creature))
            (Core (May (Lose_life (Each Affected_player, Const 1))))
        ]
  ; base_def
      ~coverage:Full
      "Tandem Lookout"
      ~statics:
        [ grant
            ~cond:Paired
            (Or [ Self; Paired_with_source ])
            [ Grant_ability (Draw_on_damage_to_player { label = "Tandem Lookout draw"; count = 1 }) ]
        ]
      ~subtypes:[ Creature_type "Human"; Creature_type "Scout" ]
      ~extra_keywords:[ Soulbond ]
      ~triggers:[ trig ~label:"Soulbond" (Trigger_event.enters Self) (Core (Pair `Another)) ]
  ; base_def
      ~coverage:Full
      "The Council of Four"
      ~subtypes:[ Creature_type "Human"; Creature_type "Noble" ]
      ~triggers:
        [ trig
            ~label:"Council of Four draw"
            (Trigger_event.Draw_card (Active_player, Some 2))
            (Core (Draw (Controller, Const 1)))
        ; trig
            ~label:"Council of Four Knight"
            (Trigger_event.cast ~caster:Any ~nth_this_turn:2 Any)
            (Core (create_token Token_spec.knight_2_2))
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
            (Core (create_token Token_spec.insect_1_1_haste))
        ; trig
            ~label:"Locust God return to hand"
            (Trigger_event.Dies Self)
            (Core
               (Schedule_delayed_trigger
                  { event = Step End_step
                  ; whose = Any
                  ; controller = Controller
                  ; source_zone = Some Graveyard
                  ; label = "The Locust God — return"
                  ; body = Move_object (Source (`Graveyard, `Hand))
                  }))
        ]
      ~activated:
        [ act
            ~label:"Loot"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [ U; R ] }
            (Core
               (Sequence
                  [ Draw (Controller, Const 1)
                  ; Discard { who = Controller; count = Const 1; filter = Any }
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "The Reality Chip"
      ~subtypes:[ Equipment; Creature_type "Jellyfish" ]
      ~statics:
        [ Look_at_library_top { public = false }
        ; Play_from_top { cond = Attached; filter = Any; lands = true; pay_life = false }
        ]
      ~activated:
        [ act
            ~label:"Reconfigure {2}{U}"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [ U ] }
            ~timing:Sorcery_speed
            (Core (Attach_self `Reconfigure))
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
            (Core (untap (Matching Self)))
        ]
      ~activated:
        [ act
            ~label:"Deal 1 damage to each opponent"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Torrential Gearhulk"
      ~subtypes:[ Creature_type "Construct" ]
      ~extra_keywords:[ Flash ]
      ~triggers:
        [ trig
            ~label:"Torrential Gearhulk cast instant"
            (Trigger_event.enters Self)
            (Special Torrential_gearhulk_etb)
        ]
  ; base_def
      ~coverage:Full
      "Tribute Mage"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~triggers:
        [ trig
            ~label:"Tribute Mage tutor MV 2 artifact"
            (Trigger_event.enters Self)
            (Core (search_and_reveal ~to_zone:Hand (And [ Has_type Artifact; Mana_value (Eq, Const 2) ])))
        ]
  ; base_def
      ~coverage:Full
      "Trinket Mage"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~triggers:
        [ trig
            ~label:"Trinket Mage tutor MV <= 1 artifact"
            (Trigger_event.enters Self)
            (Core (search_and_reveal ~to_zone:Hand (And [ Has_type Artifact; Mana_value (Le, Const 1) ])))
        ]
  ; base_def
      ~coverage:Full
      "Twenty-Toed Toad"
      ~subtypes:[ Creature_type "Frog"; Creature_type "Wizard" ]
      ~statics:[ Max_hand_size { applies_to = You; limit = Some 20 } ]
      ~triggers:
        [ trig
            ~label:"Twenty-Toed Toad grow & draw"
            (Trigger_event.attacks ~player:You ~minimum:2 ())
            (Core (Sequence [ add_counters Plus_one (Const 1); Draw (Controller, Const 1) ]))
        ; trig
            ~label:"Twenty-Toed Toad win check"
            (Trigger_event.attacks ~attacker:Self ())
            (Core
               (If
                  { cond = Check (Compare (Source_counter_total, Ge, Const 20))
                  ; then_ = Win_game Controller
                  ; else_ =
                      If
                        { cond = Check (Compare (Controller_hand_size, Ge, Const 20))
                        ; then_ = Win_game Controller
                        ; else_ = Nop
                        }
                  }))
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
            (Core (untap (Matching Self)))
        ]
      ~activated:
        [ act
            ~label:"Deal 1 damage to each opponent"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Urabrask"
      ~faces:
        (transforming
           ~types:[ Enchantment ]
           ~is_legendary:false
           "The Great Work"
           ~subtypes:[ Saga ]
           ~statics:
             [ Saga_chapters
                 [ damage_each
                     ~players:(Target (`Player Opponent))
                     ~objects:(And [ Controlled_by Affected_player; Has_type Creature ])
                     (Const 3)
                 ; create_token ~count:(Const 3) Token_spec.treasure
                 ; Sequence
                     [ Grant_play_permission
                         { lands = false
                         ; cards = From_graveyards (Or [ Has_type Instant; Has_type Sorcery ])
                         ; duration = Until_end_of_turn
                         ; free_cast = false
                         ; stack_exit = Exile_instead_of_graveyard
                         }
                     ; Transform `Return_front
                     ]
                 ]
             ])
      ~subtypes:[ Creature_type "Phyrexian"; Creature_type "Praetor" ]
      ~activated:
        [ act
            ~label:"Transform into The Great Work"
            ~timing:Sorcery_speed
            ~cost:
              { Activation_cost.empty with
                mana = mc [ R ]
              ; requires = Compare (Instants_sorceries_cast_this_turn, Ge, Const 3)
              }
            (Core (Transform `Exile_return))
        ]
      ~extra_keywords:[ First_strike ]
      ~triggers:
        [ trig
            ~label:"Urabrask ping + R"
            (Trigger_event.cast (Or [ Has_type Instant; Has_type Sorcery ]))
            (Core
               (Sequence
                  [ Deal_damage (Target (`Player Player_rel.Opponent), Const 1)
                  ; Add_mana { mana = Fixed (Color R); amount = Const 1; retention = Until_step_end }
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Urza, Lord High Artificer"
      ~subtypes:[ Creature_type "Human"; Creature_type "Artificer" ]
      ~statics:[ Special Urza_artifacts_tap_for_blue ]
      ~triggers:
        [ trig
            ~label:"Urza Construct token"
            (Trigger_event.enters Self)
            (Core (create_token Token_spec.urza_construct))
        ]
      ~activated:
        [ act
            ~label:"Exile and play top card"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:5 [] }
            (Core
               (Sequence
                  [ Randomize `Shuffle
                  ; Exile_impulse
                      { count = Const 1
                      ; duration = Some Until_end_of_turn
                      ; free_cast = true
                      }
                  ]))
        ; act
            ~label:"Tap an artifact: Add {U}"
            ~cost:{ Activation_cost.empty with tap_matching = Some (Has_type Artifact) }
            (Core (Add_mana { mana = Fixed (Color U); amount = Const 1; retention = Until_step_end }))
        ]
  ; base_def
      ~coverage:Full
      "Vilis, Broker of Blood"
      ~subtypes:[ Creature_type "Demon" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Vilis draw on life loss"
            (Trigger_event.Life_change (You, `Lose))
            (Core (Draw (Controller, Trigger_amount)))
        ]
      ~activated:
        [ act
            ~label:"Give creature -1/-1"
            ~cost:{ Activation_cost.empty with mana = mc [ B ]; pay_life = 2 }
            (Core
               (this_turn (Target (`Creature Object_filter.Any)) [ Modify_pt (Const (-1), Const (-1)) ]))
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
            (Core
               (Add_mana { mana = Split (U, R); amount = Greatest_power Self; retention = Until_step_end }))
        ]
      ~triggers:
        [ trig
            ~label:"Vivi grow + ping"
            (Trigger_event.cast (Not (Has_type Creature)))
            (Core
               (Sequence
                  [ add_counters Plus_one (Const 1); damage_each ~players:(Each Opponent) (Const 1) ]))
        ]
  ; base_def
      ~coverage:Full
      "Waker of Waves"
      ~subtypes:[ Creature_type "Whale" ]
      ~statics:
        [ grant (And [ Has_type Creature; Controlled_by Opponent ]) [ Modify_pt (Const (-1), Const 0) ] ]
      ~channel:
        (mc ~generic:1 [ U ], Core (Look_at (Choose_from_top { look = 2; take = 1; rest = `Graveyard })))
    (* Back face verified via Scryfall MH3 #239:
       https://scryfall.com/card/mh3/239/witch-enchanter-witch-blessed-meadow "As this land enters, you
       may pay 3 life. If you don't, it enters tapped. [{T}]: Add [{W}]." *)
  ; base_def
      ~coverage:Full
      "Witch Enchanter"
      ~subtypes:[ Creature_type "Human"; Creature_type "Warlock" ]
      ~faces:(mana_land_face "Witch-Blessed Meadow" W `Pay_three)
      ~triggers:
        [ trig
            ~label:"Witch Enchanter destroy artifact/enchantment"
            (Trigger_event.enters Self)
            (Core
               (Move_object
                  (Permanent
                     ( `Permanent
                         (Object_filter.And
                            [ Controlled_by Opponent; Or [ Has_type Artifact; Has_type Enchantment ] ])
                     , Destroy { cant_regenerate = false } ))))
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
            (Core
               (Up_to_one_target
                  { labels = None
                  ; chosen =
                      Sequence
                        [ Sacrifice_choice
                            { who = Each Opponent; filter = Has_type Creature; count = Const 1 }
                        ; Move_object (From_graveyard (`Own_gy_permanent (Has_type Creature), `Hand))
                        ]
                  ; declined =
                      Sacrifice_choice
                        { who = Each Opponent; filter = Has_type Creature; count = Const 1 }
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Yes Man, Personal Securitron"
      ~subtypes:[ Creature_type "Robot" ]
      ~triggers:
        [ trig
            ~label:"Yes Man Soldiers"
            (Trigger_event.Leaves_battlefield Self)
            (Core (create_token ~who:(Each Owner) ~count:Trigger_amount Token_spec.soldier_1_1_tapped))
        ]
      ~activated:
        [ act
            ~label:"Donate Yes Man and draw 2"
            ~cost:{ Activation_cost.empty with tap_self = true }
            ~timing:Your_turn_only
            (Core
               (Change_control
                  { control = Give (`Self, `Player Opponent)
                  ; duration = Permanent_indefinite
                  ; on_change =
                      Some
                        (`Trigger
                          ( "Yes Man — draw and add a quest counter"
                          , Sequence [ Draw (Controller, Const 2); add_counters Quest (Const 1) ] ))
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Zedruu the Greathearted"
      ~subtypes:[ Creature_type "Minotaur"; Creature_type "Monk" ]
      ~triggers:
        [ trig
            ~label:"Zedruu upkeep"
            (Trigger_event.Step_begins (Upkeep, You))
            (Core
               (Sequence
                  [ Gain_life (Controller, Count_objects (And [ Owned_by You; Controlled_by Opponent ]))
                  ; Draw (Controller, Count_objects (And [ Owned_by You; Controlled_by Opponent ]))
                  ]))
        ]
      ~activated:
        [ act
            ~label:"Donate target permanent to opponent"
            ~cost:{ Activation_cost.empty with mana = mc [ U; R; W ] }
            (Core
               (Change_control
                  { control = Give (`Permanent (Controlled_by You), `Player Opponent)
                  ; duration = Permanent_indefinite
                  ; on_change = None
                  }))
        ]
    (* ==================== INSTANTS ==================== *)
  ; base_def
      ~coverage:Full
      "Aetherize"
      ~spell:(resolves (move_matching (And [ Has_type Creature; Attacking ]) Hand))
  ; base_def
      ~coverage:Full
      "Spell Pierce"
      ~spell:(resolves (counter ~unless_pay:(Const 2) (`Spell (Object_filter.Not (Has_type Creature)))))
  ; base_def
      ~coverage:Full
      "An Offer You Can't Refuse"
      ~spell:
        (resolves
           (Sequence
              [ counter (`Spell (Object_filter.Not (Has_type Creature)))
              ; create_token ~who:Previous_controller ~count:(Const 2) Token_spec.treasure
              ]))
  ; base_def
      ~coverage:Full
      "Anguished Unmaking"
      ~spell:
        (resolves
           (Sequence
              [ Move_object (Permanent (`Permanent (Object_filter.Not (Has_type Land)), Exile))
              ; Lose_life (Controller, Const 3)
              ]))
  ; base_def
      ~coverage:Full
      "Arcane Denial"
      ~spell:
        (resolves
           (Sequence
              [ counter (`Spell Object_filter.Any)
              ; Schedule_delayed_trigger
                  { event = Step Upkeep
                  ; whose = Any
                  ; controller = Previous_controller
                  ; source_zone = None
                  ; label = "Arcane Denial draw"
                  ; body =
                      Choose_in_turn
                        { who = Controller
                        ; header = "Arcane Denial draw"
                        ; choices =
                            [ "Draw two", Draw (Controller, Const 2)
                            ; "Draw one", Draw (Controller, Const 1)
                            ; "Decline", Nop
                            ]
                        }
                  }
              ; Schedule_delayed_trigger
                  { event = Step Upkeep
                  ; whose = Any
                  ; controller = Controller
                  ; source_zone = None
                  ; label = "Arcane Denial draw"
                  ; body = Draw (Controller, Const 1)
                  }
              ]))
  ; base_def
      ~coverage:Full
      "Batwing Brume"
      ~mana_cost_override:(mc ~generic:1 ~hybrid:[ W, B ] [])
      ~spell:
        (resolves
           (Sequence
              [ If { cond = Paid_with W; then_ = Prevent `All_combat; else_ = Nop }
              ; If
                  { cond = Paid_with B
                  ; then_ = Lose_life (Each Active_player, Attacking_creature_count)
                  ; else_ = Nop
                  }
              ]))
  ; base_def
      ~coverage:Full
      "Bitter Triumph"
      ~additional_costs:[ Pay_life_or_discard { life = 3 } ]
      ~spell:(resolves (destroy (`Damageable_permanent Object_filter.Any)))
  ; base_def
      ~coverage:Full
      "Brainstorm"
      ~spell:
        (resolves
           (Sequence
              [ Draw (Controller, Const 3)
              ; Choose_cards
                  { who = Controller
                  ; decline = None
                  ; from_zone = `Hand
                  ; filter = Any
                  ; min = 2
                  ; max = Some 2
                  ; destination = `Library_top
                  ; prompt = "Return two cards, top first"
                  }
              ]))
  ; base_def ~coverage:Full "Chaos Warp" ~spell:(Resolve (Special Chaos_warp))
  ; base_def
      ~coverage:Full
      "Clever Concealment"
      ~extra_keywords:[ Convoke ]
      ~spell:(Resolve (Special Clever_concealment))
  ; base_def
      ~coverage:Full
      "Consider"
      ~spell:(resolves (Sequence [ Look_at (Surveil 1); Draw (Controller, Const 1) ]))
  ; base_def ~coverage:Full "Counterspell" ~spell:(resolves (counter (`Spell Object_filter.Any)))
  ; base_def
      ~coverage:Full
      "Cyclonic Rift"
      ~spell:
        (resolves
           (Move_object
              (Bounce (`Permanent (Object_filter.And [ Controlled_by Opponent; Not (Has_type Land) ])))))
      ~alt_costs:
        [ overload
            (mc ~generic:6 [ U ])
            (Core (move_matching (And [ Not (Has_type Land); Controlled_by Opponent ]) Hand))
        ]
  ; base_def ~coverage:Full "Dawn's Truce" ~spell:(Resolve (Special Dawns_truce))
  ; base_def
      ~coverage:Full
      "Despark"
      ~spell:
        (resolves (Move_object (Permanent (`Permanent (Object_filter.Mana_value (Ge, Const 4)), Exile))))
  ; base_def
      ~coverage:Full
      "Desynchronization"
      ~spell:(resolves (move_matching (And [ Not (Has_type Land); Not Historic ]) Hand))
  ; base_def
      ~coverage:Full
      "Dig Through Time"
      ~extra_keywords:[ Delve ]
      ~spell:(resolves (Look_at (Choose_from_top { look = 7; take = 2; rest = `Bottom })))
  ; base_def
      ~coverage:Full
      "Drown in the Loch"
      ~spell:
        (resolves
           (Modal
              { presentation = `Printed
              ; header = "Drown in the Loch — choose one"
              ; min_choices = 1
              ; max_choices = 1
              ; modes =
                  [ ( "Counter target spell (MV <= controller GY)"
                    , counter (`Spell (Object_filter.Mana_value (Le, Controller_graveyard_size))) )
                  ; ( "Destroy target creature (MV <= controller GY)"
                    , destroy (`Creature (Object_filter.Mana_value (Le, Controller_graveyard_size))) )
                  ]
              }))
  ; base_def
      ~coverage:Full
      "Electrickery"
      ~spell:(resolves (Deal_damage (Target (`Creature (Object_filter.Controlled_by Opponent)), Const 1)))
      ~alt_costs:
        [ overload
            (mc ~generic:1 [ R ])
            (Core (damage_each ~objects:(And [ Controlled_by Opponent; Has_type Creature ]) (Const 1)))
        ]
    (* Back face verified via Scryfall MH3 #244:
       https://scryfall.com/card/mh3/244/fell-the-profane-fell-mire "As this land enters, you may pay 3
       life. If you don't, it enters tapped. [{T}]: Add [{B}]." *)
  ; base_def
      ~coverage:Full
      "Fell the Profane"
      ~faces:(mana_land_face "Fell Mire" B `Pay_three)
      ~spell:(resolves (destroy (`Damageable_permanent Object_filter.Any)))
  ; base_def
      ~coverage:Full
      "Fierce Guardianship"
      ~alt_costs:[ Free_if_commander ]
      ~spell:(resolves (counter (`Spell (Object_filter.Not (Has_type Creature)))))
  ; base_def
      ~coverage:Full
      "Frantic Search"
      ~spell:
        (resolves
           (Sequence
              [ Sequence
                  [ Draw (Controller, Const 2)
                  ; Discard { who = Controller; count = Const 2; filter = Any }
                  ]
              ; Set_status { target = Matching (Has_type Land); action = `Untap; up_to = Some 3 }
              ]))
  ; base_def
      ~coverage:Full
      "Generous Gift"
      ~spell:
        (resolves
           (Sequence
              [ destroy (`Permanent Object_filter.Any)
              ; create_token ~who:Previous_controller Token_spec.elephant_3_3
              ]))
  ; base_def ~coverage:Full "Gifts Ungiven" ~spell:(Resolve (Special Gifts_ungiven))
  ; base_def
      ~coverage:Full
      "Go for the Throat"
      ~spell:(resolves (destroy (`Creature (Object_filter.Not (Has_type Artifact)))))
  ; base_def
      ~coverage:Full
      "Infernal Grasp"
      ~spell:
        (resolves (Sequence [ destroy (`Creature Object_filter.Any); Lose_life (Controller, Const 2) ]))
  ; base_def
      ~coverage:Full
      "Metallic Rebuke"
      ~extra_keywords:[ Improvise ]
      ~spell:(resolves (counter ~unless_pay:(Const 3) (`Spell Object_filter.Any)))
  ; base_def
      ~coverage:Full
      "Needle Drop"
      ~spell:
        (resolves
           (Sequence
              [ Deal_damage
                  ( Target
                      (`Damageable
                        (Player_rel.Dealt_damage_this_turn, Object_filter.Dealt_damage_this_turn))
                  , Const 1 )
              ; Draw (Controller, Const 1)
              ]))
  ; base_def
      ~coverage:Full
      "Negate"
      ~spell:(resolves (counter (`Spell (Object_filter.Not (Has_type Creature)))))
  ; base_def
      ~coverage:Full
      "Opt"
      ~spell:(resolves (Sequence [ Look_at (Scry 1); Draw (Controller, Const 1) ]))
  ; base_def
      ~coverage:Full
      "Path to Exile"
      ~spell:
        (resolves
           (Sequence
              [ Move_object (Permanent (`Creature Any, Exile))
              ; search_and_reveal
                  ~who:Previous_controller
                  ~optional:true
                  ~tapped:true
                  ~to_zone:Battlefield
                  (And [ Has_type Land; Basic ])
              ]))
  ; base_def
      ~coverage:Full
      "Pongify"
      ~spell:
        (resolves
           (Sequence
              [ destroy (`Creature Object_filter.Any)
              ; create_token ~who:Previous_controller Token_spec.ape_3_3
              ]))
  ; base_def ~coverage:Full "Reins of Power" ~spell:(Resolve (Special Reins_of_power))
  ; base_def
      ~coverage:Full
      "Resculpt"
      ~spell:
        (resolves
           (Sequence
              [ Move_object
                  (Permanent
                     (`Permanent (Object_filter.Or [ Has_type Artifact; Has_type Creature ]), Exile))
              ; create_token ~who:Previous_controller Token_spec.elemental_4_4
              ]))
  ; base_def
      ~coverage:Full
      "Sheoldred's Edict"
      ~spell:
        (resolves
           (Modal
              { presentation = `Printed
              ; header = "Sheoldred's Edict — choose one"
              ; min_choices = 1
              ; max_choices = 1
              ; modes =
                  [ ( "Each opponent sacrifices a nontoken creature"
                    , Sacrifice_choice
                        { who = Each Opponent
                        ; filter = And [ Has_type Creature; Not Token ]
                        ; count = Const 1
                        } )
                  ; ( "Each opponent sacrifices a creature token"
                    , Sacrifice_choice
                        { who = Each Opponent
                        ; filter = And [ Has_type Creature; Token ]
                        ; count = Const 1
                        } )
                  ; ( "Each opponent sacrifices a planeswalker"
                    , Sacrifice_choice { who = Each Opponent; filter = Planeswalker; count = Const 1 } )
                  ]
              }))
    (* Back face verified via Scryfall MH3 #241:
       https://scryfall.com/card/mh3/241/sink-into-stupor-soporific-springs "As this land enters, you may
       pay 3 life. If you don't, it enters tapped. [{T}]: Add [{U}]." *)
  ; base_def
      ~coverage:Full
      "Sink into Stupor"
      ~faces:(mana_land_face "Soporific Springs" U `Pay_three)
      ~spell:
        (resolves
           (Move_object
              (Bounce
                 (`Spell_or_permanent
                   (Object_filter.Any, Object_filter.And [ Controlled_by Opponent; Not (Has_type Land) ])))))
  ; base_def
      ~coverage:Full
      "Swan Song"
      ~spell:
        (resolves
           (Sequence
              [ counter
                  (`Spell (Object_filter.Or [ Has_type Enchantment; Has_type Instant; Has_type Sorcery ]))
              ; create_token ~who:Previous_controller Token_spec.bird_2_2
              ]))
  ; base_def
      ~coverage:Full
      "Swords to Plowshares"
      ~spell:
        (resolves
           (Sequence
              [ Move_object (Permanent (`Creature Any, Exile))
              ; Gain_life (Previous_controller, Previous_power)
              ]))
  ; base_def ~coverage:Full "Teferi's Protection" ~spell:(Resolve (Special Teferis_protection))
  ; base_def
      ~coverage:Full
      "Thirst for Knowledge"
      ~spell:
        (let discard filter n : Core_effect.t = Discard { who = Controller; filter; count = Const n } in
         let two = discard Any 2 in
         resolves
           (Sequence
              [ Draw (Controller, Const 3)
              ; If
                  { cond = Hand_contains (Has_type Artifact)
                  ; then_ =
                      Modal
                        { header = "Thirst for Knowledge"
                        ; min_choices = 1
                        ; max_choices = 1
                        ; presentation = `Printed
                        ; modes =
                            [ "Discard an artifact", discard (Has_type Artifact) 1
                            ; "Discard two cards", two
                            ]
                        }
                  ; else_ = two
                  }
              ]))
  ; base_def
      ~coverage:Full
      "Untimely Malfunction"
      ~spell:
        (resolves
           (Modal
              { presentation = `Printed
              ; header = "Untimely Malfunction — choose one"
              ; min_choices = 1
              ; max_choices = 1
              ; modes =
                  [ "Destroy target artifact", destroy (`Permanent (Object_filter.Has_type Artifact))
                  ; ( "One or two target creatures can't block this turn"
                    , this_turn (One_or_two (`Creature Object_filter.Any)) [ Cant_block ] )
                  ; "Redirect target spell/ability", Redirect `Single
                  ]
              }))
    (* Back face verified via Scryfall ZNR #174:
       https://scryfall.com/card/znr/174/valakut-awakening-valakut-stoneforge "This land enters tapped.
       [{T}]: Add [{R}]." *)
  ; base_def
      ~coverage:Full
      "Valakut Awakening"
      ~faces:(mana_land_face "Valakut Stoneforge" R `Tapped)
      ~spell:
        (resolves
           (Sequence
              [ Choose_cards
                  { who = Controller
                  ; decline = None
                  ; from_zone = `Hand
                  ; filter = Any
                  ; min = 0
                  ; max = None
                  ; destination = `Library_bottom
                  ; prompt = "Select cards for the bottom in order"
                  }
              ; Draw (Controller, Add (Previous_count, Const 1))
              ]))
  ; base_def
      ~coverage:Full
      "Vanishing Verse"
      ~spell:(resolves (Move_object (Permanent (`Permanent Object_filter.Monocolored, Exile))))
  ; base_def
      ~coverage:Full
      "Withering Torment"
      ~spell:
        (resolves
           (Sequence
              [ destroy (`Permanent (Object_filter.Or [ Has_type Creature; Has_type Enchantment ]))
              ; Lose_life (Controller, Const 2)
              ]))
    (* ==================== SORCERIES ==================== *)
  ; base_def
      ~coverage:Full
      "Explore"
      ~spell:(resolves (Sequence [ Extra (`Land_plays 1); Draw (Controller, Const 1) ]))
  ; base_def
      ~coverage:Full
      "Rampant Growth"
      ~spell:
        (resolves (search_and_reveal ~tapped:true ~to_zone:Battlefield (And [ Has_type Land; Basic ])))
  ; base_def ~coverage:Full "Summer Bloom" ~spell:(resolves (Extra (`Land_plays 3)))
  ; base_def
      ~coverage:Full
      "Urban Evolution"
      ~spell:(resolves (Sequence [ Draw (Controller, Const 3); Extra (`Land_plays 1) ]))
  ; base_def
      ~coverage:Full
      "Mana Geyser"
      ~spell:
        (resolves
           (Add_mana
              { mana = Fixed (Color R)
              ; amount = Count_objects (And [ Has_type Land; Controlled_by Opponent; Tapped ])
              ; retention = Until_step_end
              }))
  ; base_def
      ~coverage:Full
      "Exsanguinate"
      ~mana_cost_override:(mc ~x_count:1 [ B; B ])
      ~spell:
        (resolves (Sequence [ Lose_life (Each Opponent, X); Gain_life (Controller, Previous_count) ]))
  ; base_def
      ~coverage:Full
      "Blazing Volley"
      ~spell:
        (resolves (damage_each ~objects:(And [ Controlled_by Opponent; Has_type Creature ]) (Const 1)))
  ; base_def
      ~coverage:Full
      "Approach of the Second Sun"
      ~spell:(Resolve (Special Approach_of_the_second_sun))
  ; base_def
      ~coverage:Full
      "Damn"
      ~spell:(resolves (destroy ~cant_regenerate:true (`Creature Object_filter.Any)))
      ~alt_costs:
        [ overload
            (mc ~generic:2 [ W; W ])
            (Core (move_matching (Has_type Creature) (Destroy { cant_regenerate = false })))
        ]
  ; base_def
      ~coverage:Full
      "Debt to the Deathless"
      ~mana_cost_override:(mc ~x_count:1 [ W; W; B; B ])
      ~spell:
        (resolves
           (Sequence [ Lose_life (Each Opponent, Scale (2, X)); Gain_life (Controller, Previous_count) ]))
  ; base_def
      ~coverage:Full
      "End the Festivities"
      ~spell:
        (resolves
           (damage_each
              ~players:(Each Opponent)
              ~objects:(And [ Controlled_by Opponent; Or [ Has_type Creature; Planeswalker ] ])
              (Const 1)))
  ; base_def ~coverage:Full "Expressive Iteration" ~spell:(Resolve (Special Expressive_iteration))
  ; base_def
      ~coverage:Full
      "Faithless Looting"
      ~alt_costs:[ Flashback (mc ~generic:2 [ R ]) ]
      ~spell:
        (resolves
           (Sequence
              [ Draw (Controller, Const 2); Discard { who = Controller; count = Const 2; filter = Any } ]))
  ; base_def
      ~coverage:Full
      "Farewell"
      ~spell:
        (resolves
           (Modal
              { presentation = `Printed
              ; header = "Farewell — choose one or more"
              ; min_choices = 1
              ; max_choices = 4
              ; modes =
                  [ "Exile all artifacts", move_matching (Has_type Artifact) Exile
                  ; "Exile all creatures", move_matching (Has_type Creature) Exile
                  ; "Exile all enchantments", move_matching (Has_type Enchantment) Exile
                  ; "Exile all graveyards", move_matching ~from_zone:(`Graveyards (Each Any)) Any Exile
                  ]
              }))
  ; base_def
      ~coverage:Full
      "Flame Jab"
      ~extra_keywords:[ Retrace ]
      ~spell:(resolves (Deal_damage (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 1)))
  ; base_def
      ~coverage:Full
      "Forked Bolt"
      ~spell:
        (resolves
           (Deal_damage (Divide_between_two (`Damageable (Player_rel.Any, Object_filter.Any)), Const 2)))
  ; base_def
      ~coverage:Full
      "Fumigate"
      ~spell:
        (resolves
           (Sequence
              [ move_matching (Has_type Creature) (Destroy { cant_regenerate = false })
              ; Gain_life (Controller, Previous_count)
              ]))
  ; base_def
      ~coverage:Full
      "Gitaxian Probe"
      ~mana_cost_override:(mc ~phyrexian:[ U ] [])
      ~spell:(resolves (Sequence [ Look_at (Hand (`Player Any)); Draw (Controller, Const 1) ]))
  ; base_def
      ~coverage:Full
      "Grapeshot"
      ~extra_keywords:[ Storm ]
      ~spell:(resolves (Deal_damage (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 1)))
  ; base_def
      ~coverage:Full
      "Harmless Offering"
      ~spell:
        (resolves
           (Change_control
              { control = Give (`Permanent (Controlled_by You), `Player Opponent)
              ; duration = Permanent_indefinite
              ; on_change = None
              }))
  ; base_def
      ~coverage:Full
      "Jeska's Will"
      ~statics:[ Extra_modes_with_commander ]
      ~spell:
        (resolves
           (Modal
              { presentation = `Reversed
              ; header = "Jeska's Will — choose one (or both with commander)"
              ; min_choices = 1
              ; max_choices = 2
              ; modes =
                  [ ( "Add {R} per card in opponent's hand"
                    , Add_mana
                        { mana = Fixed (Color R)
                        ; amount = Target_hand_size (`Player Opponent)
                        ; retention = Until_step_end
                        } )
                  ; ( "Exile top 3 (playable this turn)"
                    , Exile_impulse
                        { count = Const 3
                        ; duration = Some Until_end_of_turn
                        ; free_cast = false
                        } )
                  ]
              }))
  ; base_def ~coverage:Full "Minds Aglow" ~spell:(Resolve (Special Minds_aglow))
  ; base_def
      ~coverage:Full
      "Night's Whisper"
      ~spell:(resolves (Sequence [ Draw (Controller, Const 2); Lose_life (Controller, Const 2) ]))
  ; base_def
      ~coverage:Full
      "Playful Shove"
      ~spell:
        (resolves
           (Sequence
              [ Deal_damage (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 1)
              ; Draw (Controller, Const 1)
              ]))
  ; base_def
      ~coverage:Full
      "Ponder"
      ~spell:
        (resolves
           (Sequence
              [ Look_at (Reorder_top { count = 3; may_shuffle = true }); Draw (Controller, Const 1) ]))
  ; base_def
      ~coverage:Full
      "Preordain"
      ~spell:(resolves (Sequence [ Look_at (Scry 2); Draw (Controller, Const 1) ]))
  ; base_def ~coverage:Full "Promise of Loyalty" ~spell:(Resolve (Special Promise_of_loyalty))
  ; base_def
      ~coverage:Full
      "Prosperity"
      ~mana_cost_override:(mc ~x_count:1 [ U ])
      ~spell:(resolves (Draw (Each Any, X)))
  ; base_def
      ~coverage:Full
      "Reckless Impulse"
      ~spell:
        (resolves
           (Exile_impulse
              { count = Const 2
              ; duration = Some Until_end_of_next_turn
              ; free_cast = false
              }))
  ; base_def
      ~coverage:Full
      "Revival"
      ~mana_cost_override:(mc ~hybrid:[ W, B; W, B ] [])
      ~faces:
        (Split
           { front_text =
               "Return target creature card with mana value 3 or less from your graveyard to the \
                battlefield."
           ; other =
               { name = "Revenge"
               ; mana_cost = mc ~generic:4 [ W; B ]
               ; types = [ Sorcery ]
               ; subtypes = []
               ; extra_keywords = []
               ; power = None
               ; toughness = None
               ; is_legendary = false
               ; oracle_text =
                   "Double your life total. Target opponent loses half their life, rounded up."
               ; spell =
                   resolves
                     (Sequence
                        [ Gain_life (Controller, Controller_life)
                        ; Lose_life (Target (`Player Opponent), Half_recipient_life_rounded_up)
                        ])
               ; additional_costs = []
               ; activated = []
               }
           })
      ~spell:
        (resolves
           (Move_object
              (Reanimate
                 { target = `Own_gy_permanent (And [ Has_type Creature; Mana_value (Le, Const 3) ])
                 ; tapped = false
                 })))
  ; base_def
      ~coverage:Full
      "Role Reversal"
      ~spell:
        (resolves
           (Change_control
              { control = Exchange (`Permanent Object_filter.Any)
              ; duration = Permanent_indefinite
              ; on_change = None
              }))
    (* Back face verified via Scryfall ZNR #76:
       https://scryfall.com/card/znr/76/sea-gate-restoration-sea-gate-reborn "As this land enters, you may
       pay 3 life. If you don't, it enters tapped. [{T}]: Add [{U}]." *)
  ; base_def
      ~coverage:Full
      "Sea Gate Restoration"
      ~faces:(mana_land_face "Sea Gate, Reborn" U `Pay_three)
      ~spell:
        (resolves
           (Sequence
              [ Draw (Controller, Add (Controller_hand_size, Const 1))
              ; Player_rule (`Max_hand_size (None, false))
              ]))
  ; base_def
      ~coverage:Full
      "Sign in Blood"
      ~spell:
        (resolves
           (Sequence
              [ Draw (Target (`Player Player_rel.Any), Const 2)
              ; Lose_life (Target (`Player Player_rel.Any), Const 2)
              ]))
  ; base_def
      ~coverage:Full
      "Smash to Dust"
      ~spell:
        (resolves
           (Modal
              { presentation = `Printed
              ; header = "Smash to Dust — choose one"
              ; min_choices = 1
              ; max_choices = 1
              ; modes =
                  [ ( "Deal 1 damage to each opponent's creature"
                    , damage_each ~objects:(And [ Controlled_by Opponent; Has_type Creature ]) (Const 1) )
                  ; "Destroy target artifact", destroy (`Permanent (Object_filter.Has_type Artifact))
                  ; ( "Destroy target creature with defender"
                    , destroy (`Creature (Object_filter.Has_keyword Defender)) )
                  ]
              }))
  ; base_def ~coverage:Full "Starfall Invocation" ~spell:(Resolve (Special Starfall_invocation))
  ; base_def
      ~coverage:Full
      "Tectonic Hazard"
      ~spell:
        (resolves
           (damage_each
              ~players:(Each Opponent)
              ~objects:(And [ Controlled_by Opponent; Has_type Creature ])
              (Const 1)))
  ; base_def
      ~coverage:Full
      "Their Name Is Death"
      ~spell:
        (resolves
           (move_matching
              (And [ Has_type Creature; Not (Has_type Artifact) ])
              (Destroy { cant_regenerate = false })))
  ; base_def
      ~coverage:Full
      "Toxic Deluge"
      ~additional_costs:[ Pay_x_life ]
      ~spell:
        (resolves (this_turn (Matching (Has_type Creature)) [ Modify_pt (Scale (-1, X), Scale (-1, X)) ]))
  ; base_def
      ~coverage:Full
      "Treasure Cruise"
      ~extra_keywords:[ Delve ]
      ~spell:(resolves (Draw (Controller, Const 3)))
  ; base_def
      ~coverage:Full
      "Unmarked Grave"
      ~spell:(resolves (search_and_reveal ~to_zone:Graveyard (Not Legendary)))
  ; base_def
      ~coverage:Full
      "Wrenn's Resolve"
      ~spell:
        (resolves
           (Exile_impulse
              { count = Const 2
              ; duration = Some Until_end_of_next_turn
              ; free_cast = false
              }))
  ]
  @ guild_deck_defs
  @ investigation_defs
  @ spellcraft_defs
  @ circus_defs
  @ clash_deck_defs
;;

let curly_apostrophe_pattern = String.Search_pattern.create "\xe2\x80\x99"
let double_slash_pattern = String.Search_pattern.create "//"

let normalize_name (name : string) : string =
  let name =
    if String.contains name '\xe2'
    then String.Search_pattern.replace_all curly_apostrophe_pattern ~in_:name ~with_:"'"
    else name
  in
  let stripped = String.strip name in
  String.lowercase stripped
;;

let front_face_name (name : string) : string =
  if not (String.contains name '/')
  then String.strip name
  else (
    match String.Search_pattern.index double_slash_pattern ~in_:name with
    | Some idx -> String.prefix name idx |> String.strip
    | None -> String.strip name)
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

let exact_registry, normalized_registry, front_face_registry, registered_names =
  let n = List.length all_card_defs in
  let exact = String.Table.create ~size:(n * 2) () in
  let norm = String.Table.create ~size:(n * 2) () in
  let front = String.Table.create ~size:(n * 2) () in
  List.iter all_card_defs ~f:(fun d ->
    Hashtbl.add_exn exact ~key:d.name ~data:d;
    Hashtbl.add_exn norm ~key:(normalize_name d.name) ~data:d;
    let ff = normalize_name (front_face_name d.name) in
    if not (Hashtbl.mem front ff) then Hashtbl.set front ~key:ff ~data:d);
  let names =
    List.map all_card_defs ~f:(fun d -> d.name) |> List.sort ~compare:String.compare
  in
  exact, norm, front, names
;;

let lookup_builtin_by_name (name : string) : Card_def.t option =
  match Hashtbl.find exact_registry name with
  | Some _ as hit -> hit
  | None ->
    let norm = normalize_name name in
    (match Hashtbl.find normalized_registry norm with
     | Some _ as hit -> hit
     | None ->
       if String.contains name '/'
       then (
         let norm_front = normalize_name (front_face_name name) in
         match Hashtbl.find normalized_registry norm_front with
         | Some _ as hit -> hit
         | None -> Hashtbl.find front_face_registry norm_front)
       else Hashtbl.find front_face_registry norm)
;;

let lookup_in_extra (extra_defs : Card_def.t String.Map.t) (name : string)
  : Card_def.t option
  =
  if Map.is_empty extra_defs
  then None
  else (
    match Map.find extra_defs name with
    | Some _ as hit -> hit
    | None ->
      let norm = normalize_name name in
      (match Map.find extra_defs norm with
       | Some _ as hit -> hit
       | None ->
         let front = front_face_name name in
         let norm_front = normalize_name front in
         (match Map.find extra_defs norm_front with
          | Some _ as hit -> hit
          | None -> Map.find extra_defs front)))
;;

let lookup_by_name ?extra_defs (name : string) : Card_def.t option =
  match lookup_builtin_by_name name with
  | Some _ as hit -> hit
  | None ->
    (match extra_defs with
     | None -> None
     | Some extra -> lookup_in_extra extra name)
;;

let uses_wishboard name =
  let rec uses (body : Core_effect.t) =
    match body with
    | Choose_cards { from_zone = `Wishboard; _ } -> true
    | Sequence bodies -> List.exists bodies ~f:uses
    | May body -> uses body
    | Choose_in_turn { choices = modes; _ } | Modal { modes; _ } ->
      List.exists modes ~f:(fun (_, body) -> uses body)
    | If { then_; else_; _ } -> uses then_ || uses else_
    | _ -> false
  in
  match lookup_by_name name with
  | Some { spell = Resolve (Core body); _ } -> uses body
  | _ -> false
;;

let has_builtin (name : string) : bool = Option.is_some (lookup_builtin_by_name name)

let has_compiled ?extra_defs (name : string) : bool =
  match lookup_by_name ?extra_defs name with
  | Some def -> not (Coverage_tier.is_fallback def.coverage)
  | None -> false
;;

let registered_card_names () = registered_names

let inferred_def (oracle : Card.Oracle_card.t) : Card_def.t =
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
      ~triggers:
        [ trig
            ~label:(oracle.name ^ " ETB draw")
            (Trigger_event.enters Self)
            (Core (Draw (Controller, Const n)))
        ]
  | Etb_damage_each_opponent dmg ->
    base_def
      ~coverage:Fallback
      oracle.name
      ~triggers:
        [ trig
            ~label:(oracle.name ^ " ETB damage")
            (Trigger_event.enters Self)
            (Core (damage_each ~players:(Each Opponent) (Const dmg)))
        ]
  | Etb_destroy_target_creature ->
    base_def
      ~coverage:Fallback
      oracle.name
      ~triggers:
        [ trig
            ~label:(oracle.name ^ " ETB destroy")
            (Trigger_event.enters Self)
            (Core (destroy (`Creature (Object_filter.Controlled_by Opponent))))
        ]
  | Draw_cards n -> base_def ~coverage:Fallback oracle.name ~spell:(resolves (Draw (Controller, Const n)))
  | Direct_damage { amount; can_target_player } ->
    let target =
      if can_target_player
      then `Damageable (Player_rel.Any, Object_filter.Any)
      else `Creature (Object_filter.Controlled_by Opponent)
    in
    base_def ~coverage:Fallback oracle.name ~spell:(resolves (Deal_damage (Target target, Const amount)))
  | Destroy_target_permanent { nonland_only; creatures_only } ->
    let target =
      if creatures_only
      then `Creature (Object_filter.Controlled_by Opponent)
      else if nonland_only
      then `Permanent (Object_filter.And [ Controlled_by Opponent; Not (Has_type Land) ])
      else `Permanent Object_filter.Any
    in
    base_def ~coverage:Fallback oracle.name ~spell:(resolves (destroy target))
  | Board_wipe_creatures ->
    base_def
      ~coverage:Fallback
      oracle.name
      ~spell:(resolves (move_matching (Has_type Creature) (Destroy { cant_regenerate = false })))
  | Counter_target_spell { noncreature_only } ->
    let target =
      if noncreature_only
      then `Spell (Object_filter.Not (Has_type Creature))
      else `Spell Object_filter.Any
    in
    base_def
      ~coverage:Fallback
      oracle.name
      ~spell:(resolves (Counter_spell { target; unless_pay = None }))
  | Gain_life n ->
    base_def ~coverage:Fallback oracle.name ~spell:(resolves (Gain_life (Controller, Const n)))
  | Pump_all_own_creatures { power; toughness } ->
    base_def
      ~coverage:Fallback
      oracle.name
      ~spell:
        (resolves
           (this_turn
              (Matching (And [ Has_type Creature; Controlled_by You ]))
              [ Modify_pt (Const power, Const toughness) ]))
  | External -> base_def ~coverage:Fallback oracle.name
;;

let fallback_def oracle =
  let def = inferred_def oracle in
  match Partner_abilities.partner_with oracle with
  | None -> def
  | Some name -> { def with triggers = partner_with name :: def.triggers }
;;

(* Alternate faces and generated objects are not independent deck cards. *)
let other_spell_definition (def : Card_def.t) =
  Option.map (Face_def.back_spell def.faces) ~f:(fun side ->
    base_def ~coverage:def.coverage ~mana_cost_override:side.mana_cost
      ~subtypes:side.subtypes ~extra_keywords:side.extra_keywords
      ~spell:side.spell ~activated:side.activated ~additional_costs:side.additional_costs side.name
    |> Card_def.with_spell_subtypes)
;;

let companion_faces =
  let other (def : Card_def.t) =
    match def.faces with
    | Transforming back -> Some (Card_def.transformed_side ~coverage:def.coverage back)
    | _ -> other_spell_definition def
  in
  base_def ~coverage:Full Face_def.face_down.oracle.name ~extra_keywords:[ Ward 2 ]
  :: List.filter_map all_card_defs ~f:other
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
  match Printed.reverse_of face, Printed.token_text face with
  | Some front, _ ->
    (match lookup_by_name ~extra_defs front with
     | Some { faces = Transforming back; coverage; _ } -> Card_def.transformed_side ~coverage back
     | _ -> invalid_arg "Missing rules for the front of a transformed card")
  | None, None -> lookup ~extra_defs (Printed.to_oracle face)
  | None, Some (keywords, abilities) ->
    let def =
      base_def
        ~coverage:Full
        (Printed_characteristics.name face)
        ~extra_keywords:keywords
        ~subtypes:(Option.value (Printed.subtypes face) ~default:[])
    in
    List.fold_right abilities ~init:def ~f:(fun ability (def : Card_def.t) ->
      match ability with
      | Token_ability.Sacrifice_for_mana symbol ->
        let pip = match symbol with Colorless -> "C" | Color c -> Card.Color.to_symbol c in
        let ability =
          act
            ~label:(sprintf "Sacrifice: Add {%s}" pip)
            ~cost:{ Activation_cost.empty with sacrifice_self = true }
            (Core (Add_mana { mana = Fixed symbol; amount = Const 1; retention = Until_step_end }))
        in
        { def with activated = ability :: def.activated }
      | Token_ability.Treasure_mana -> { def with mana_abilities = Treasure_sac :: def.mana_abilities }
      | Continuous_grant grant -> { def with statics = Continuous_grant grant :: def.statics }
      | Clue_draw | Blood_filter ->
        let ability = sacrifice_draw ~blood:(Token_ability.equal ability Blood_filter) in
        { def with activated = ability :: def.activated }
      | Triggered (event, instruction) ->
        let event = match event with
          | `Dies -> Trigger_event.Dies Self
          | `Attacks -> Trigger_event.attacks ~attacker:Self ()
          | `Cast filter -> Trigger_event.cast filter
        in
        let label, body = match instruction with
          | `Gain_life n -> "Gain life", Core_effect.Gain_life (Controller, Const n)
          | `Damage_opponents n -> "Damage each opponent", damage_each ~players:(Each Opponent) (Const n)
        in
        { def with triggers = trig ~label event (Core body) :: def.triggers }
      | Search_land { mana; filter; tapped } ->
        let cost = { Activation_cost.empty with mana; tap_self = true; sacrifice_self = true } in
        let search = search_and_reveal ~tapped ~to_zone:Battlefield (And [ Has_type Land; filter ]) in
        { def with activated = act ~cost ~label:"Search for a land" (Core search) :: def.activated }
      | Dies_create token ->
        let spec = Token_spec.predefined token in
        let ability =
          trig ~label:("Create " ^ spec.name) (Dies Self) (Core (create_token spec))
        in
        { def with triggers = ability :: def.triggers }
      | Food_life ->
        let ability =
          act
            ~label:"Sacrifice Food to gain 3 life"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:2 []
              ; tap_self = true
              ; sacrifice_self = true
              }
            (Core (Gain_life (Controller, Const 3)))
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
      List.concat_map decks ~f:(fun (_, deck) -> Deck.cards deck)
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

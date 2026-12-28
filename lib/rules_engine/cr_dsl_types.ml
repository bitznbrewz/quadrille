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

  (* CR 111.4. [name] is the final name. Unnamed tokens use the printed subtypes in order
     plus "Token". Named and copy tokens keep their specified names even when their types
     change. *)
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

  let food =
    { treasure with name = "Food Token"; subtypes = [ Food ]; abilities = [ Food_life ] }
  ;;

  let clue =
    { treasure with name = "Clue Token"; subtypes = [ Clue ]; abilities = [ Clue_draw ] }
  ;;

  let blood =
    { treasure with
      name = "Blood Token"
    ; subtypes = [ Blood ]
    ; abilities = [ Blood_filter ]
    }
  ;;

  let predefined : Predefined_token.t -> t = function
    | Treasure -> treasure
    | Clue -> clue
    | Food -> food
    | Blood -> blood
  ;;

  let stoneforged_blade =
    { treasure with
      name = "Stoneforged Blade"
    ; subtypes = [ Equipment ]
    ; abilities =
        [ Continuous_grant
            { cond = Always; filter = Self; mods = [ Grant_ability Equip_zero ] }
        ; Continuous_grant
            { cond = Always
            ; filter = Attached_to_source
            ; mods = [ Modify_pt (Const 5, Const 5); Add_keyword Double_strike ]
            }
        ]
    ; keywords = [ Indestructible ]
    }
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
    let artifacts =
      Quantity.Count_objects (And [ Has_type Artifact; Controlled_by You ])
    in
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

module Trigger_event = struct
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

  (* Shared by validation and the event producer. A declaration which doesn't bind a
     participant cannot acquire one by choosing a target. *)
  let recipients = function
    | Deals_damage { pattern = To_creature _ | From_source (_, Creature _); _ } ->
      Creature_and_controller
    | Deals_damage { pattern = From_source (_, Any_recipient); _ } -> Damageable
    | Deals_damage { pattern = From_source (_, Affected _) | To_player_from_group _; _ }
    | Enters_battlefield { controller = Opponent; _ }
    | Cast_spell { caster = Any | Opponent; nth_this_turn = None; _ }
    | Player_action ((`Roll | `Roll_to_visit), _)
    | Draw_card (Opponent, None)
    | Life_change (Opponent, `Lose)
    | Graveyard_move (`Entering, Opponent, _)
    | Attacks _
    | Step_begins ((Upkeep | Draw), Any)
    | Step_begins (End_step, Active_player) -> Affected_player
    | Enters_battlefield _
    | Leaves_battlefield _
    | Dies _
    | Cast_spell _
    | Draw_card _
    | Life_change _
    | Counter_added _
    | Deals_damage
        { pattern = From_source (_, Player _) | To_one_or_more_creatures_from _; _ }
    | Step_begins _
    | Tap_change _
    | Object_action _
    | Graveyard_move _
    | Player_action _
    | Final_chapter _ -> Neither
  ;;

  let enters
    ?(controller = Player_rel.Any)
    ?(cast_only = false)
    ?(once_per_batch = false)
    filter
    =
    Enters_battlefield { controller; filter; cast_only; once_per_batch }
  ;;

  let cast
    ?(caster = Player_rel.You)
    ?nth_this_turn
    ?(origin = `Anywhere)
    ?expend
    ?(without_mana = false)
    ?(include_copies = false)
    ?(amount = `Mana_spent)
    filter
    =
    Cast_spell
      { caster
      ; filter
      ; nth_this_turn
      ; origin
      ; expend
      ; without_mana
      ; include_copies
      ; amount
      }
  ;;

  let damage ?(kind = Either) ?exact_amount source target =
    Deals_damage { pattern = From_source (source, target); kind; exact_amount }
  ;;

  let damage_received ?(kind = Either) ?exact_amount filter =
    Deals_damage { pattern = To_creature filter; kind; exact_amount }
  ;;

  let attacks
    ?attacker
    ?(player = Player_rel.Any)
    ?(minimum = 1)
    ?(first_time = false)
    ?(per_player = false)
    ?defending
    ()
    =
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
    | Previous of
        [ `Count
        | `Damage
        | `Controller
        | `Object
        | `Cards
        | `Decliners
        | `Exiled_source
        ]

  let chosen (target : [< Target_spec.chosen ]) =
    [ Chosen (target :> Target_spec.chosen) ]
  ;;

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
    | Commander_casts
    | Creatures_died_this_turn
    | Smallest_hand_size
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
    | Recipient_hand_size | Recipient_life_lost_this_turn | Half_recipient_life_rounded_up
      -> if recipient then [] else [ Recipient ]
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

  (* Modes and future triggers each have their own announcement. In a sequence the
     instructions share one primary target, even through May. The second recipient of Give
     is separately announced and rechecked. *)
  let rec core_requirements (body : Core_effect.t) =
    let recur = core_requirements in
    match body with
    | Nop
    | Extra (`Land_plays _)
    | Prevent `All_combat
    | Randomize (`Die _ | `Coin | `Visit | `Shuffle)
    | Player_rule _
    | Extra (`Combat | `After_first_combat _)
    | Grant_next_cast_keyword _ | Transform _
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
       | `Copies_of_previous | `Last_exiled | `Last_exiled_bottom_rest ->
         [ Previous `Cards ]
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
      player who
      @
        (match copy with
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
      (Relation whose :: player controller)
      @
        (match event with
        | Combat_damage_this_combat spec -> chosen spec
        | Visit_chosen (filter, _) -> [ Filter filter; Previous `Cards ]
        | Linked_step (_, _, (`Previous | `Previous_if_present)) -> [ Previous `Cards ]
        | Linked_step (_, _, `Event) -> [ Event_subject `Cards ]
        | _ -> [])
    | Counters (On_permanents (target, _), count) -> objects target @ quantity count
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
    | Attach_self `Reconfigure ->
      chosen (`Creature (Object_filter.And [ Controlled_by You; Not Self ]))
    | Add_mana { amount; _ } -> quantity amount
    | Prevent (`Life_gain relation) -> [ Relation relation ]
    | Reflexive_sacrifice { filter; _ } -> [ Filter filter ]
    | Look_at (Reveal_for_battlefield { target; count; filter }) ->
      (Filter filter :: chosen target) @ quantity count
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
       | Reins_of_power | Gifts_ungiven | Falcon_give ->
         chosen (`Player Player_rel.Opponent)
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

  (* Include modes when checking whether to capture a subject and whether an overload has
     targets. A scheduled trigger is a different ability. *)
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
      | Relation _ | Filter _ | Event_subject _ | Previous _ | Amount | Recipient | X ->
        false)
  ;;

  let uses_event_subject body =
    needs body ~f:(function
      | Event_subject _ -> true
      | Chosen _
      | Secondary _
      | Relation _
      | Filter _
      | Previous _
      | Amount
      | Recipient
      | X -> false)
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
        | Secondary _
        | Relation _
        | Filter _
        | Event_subject _
        | Previous _
        | Amount
        | Recipient
        | X -> None)
      |> List.dedup_and_sort ~compare:Target_spec.compare
    in
    if List.length (secondary_targets body) > 1
    then Error "More than one secondary target"
    else (
      match targets with
      | [] -> Ok `No_target
      | [ target ] -> Ok target
      | _ -> Error "Conflicting target filters within one body. Use separate modes.")
  ;;

  let target body = target_result body |> Result.ok_or_failwith

  let recipient_choice = function
    | Core (Change_control { control = Give (source, who); _ }) -> Some (source, who)
    | Core (Sequence children) ->
      List.find_map children ~f:(function
        | Core_effect.Change_control { control = Give (source, who); _ } ->
          Some (source, who)
        | _ -> None)
    | _ -> None
  ;;

  (* For a gift of the source itself the player is announced in the recipient prompt. A
     gift of another permanent has two targets. *)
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

  (* Only a pure self-sacrifice with immediate, fixed output can fund a payment
     automatically. Keep any other costs or restrictions explicit. *)
  let sacrifice_mana (ab : t) =
    match ab.body with
    | Core body
      when ab.cost.sacrifice_self
           && (not ab.once_per_turn)
           && equal_timing ab.timing Instant_speed
           && Zone.equal ab.from_zone Battlefield
           && Activation_cost.equal
                ab.cost
                { Activation_cost.empty with sacrifice_self = true } ->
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

  let self_cda_pt statics =
    let cda_mod : Static_mod.t -> (Quantity.t * Quantity.t) option = function
      | Set_cda_pt (pq, tq) -> Some (pq, tq)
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
      | Set_base_stat _
      | Set_base_pt _
      | Modify_pt _
      | Switch_pt -> None
    in
    let grant_of : t -> Continuous_grant.t option = function
      | Continuous_grant g -> Some g
      | Cost_modifier _
      | Grant_cast_keyword _
      | Entry _
      | Additional_spell_triggers _
      | Mana_rule _
      | Opening_hand_battlefield
      | Max_hand_size _
      | Look_at_library_top _
      | Play_from_top _
      | Attack_tax _
      | Cant_be_countered _
      | Channel_reduction _
      | Untap_on_others_steps _
      | Combat_requirement _
      | Replace_tokens _
      | Activation_cost_modifier _
      | Sacrifice_when_unattached
      | Extra_modes_with_commander
      | Replace _
      | Skip_opp_extra_turns
      | Doesnt_untap_in_untap_step
      | Replace_graveyard_with_exile
      | Additional_land_drops _
      | Saga_chapters _
      | Special _ -> None
    in
    List.find_map statics ~f:(fun st ->
      match grant_of st with
      | Some { filter = Self; mods; _ } -> List.find_map mods ~f:cda_mod
      | Some _ | None -> None)
  ;;
end

module Spell = struct
  type t =
    | Resolve of Effect.t
    | Permanent_aura of { enchant : Target_spec.permanent }
  [@@deriving sexp, compare, equal]

  let body = function
    | Resolve body -> body
    | Permanent_aura _ -> Effect.Core Nop
  ;;

  let enchant = function
    | Resolve _ -> None
    | Permanent_aura { enchant } -> Some enchant
  ;;

  let target = function
    | Resolve body -> Effect.target body
    | Permanent_aura { enchant } -> (enchant :> Target_spec.t)
  ;;
end

module Untargeted_effect = struct
  type t = Effect.t [@@deriving sexp, compare, equal]

  let create body =
    if Effect.has_chosen_target body
    then Error "Overload cannot have a chosen target"
    else Ok body
  ;;

  let body t = t
  let t_of_sexp sexp = t_of_sexp sexp |> create |> Result.ok_or_failwith
end

module Alt_cost = struct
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

  let mana = function
    | Suspend { cost; _ }
    | Foretell cost
    | For_mana cost
    | Overload { cost; _ }
    | Flashback cost
    | Warp cost
    | Disguise cost -> cost
    | Free_if_commander | Without_paying_mana_cost | Bolas_citadel_life ->
      Cr_mana_cost.zero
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
    | Sacrifice_for_reduction of
        { filter : Object_filter.t
        ; generic : int
        }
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
    (* The back of a transforming double-faced card uses the front's mana value. A color
       indicator may supply the color projection. *)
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

  let back_spell = function
    | Split { other; _ } | Modal_spell other | Adventure other | Prepare other ->
      Some other
    | Single | Transforming _ | Modal_land _ | Disguisable _ -> None
  ;;

  let back_land = function
    | Modal_land side -> Some side
    | Single
    | Transforming _
    | Split _
    | Modal_spell _
    | Adventure _
    | Prepare _
    | Disguisable _ -> None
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
    { kind
    ; oracle
    ; printed = side.mana_cost
    ; spell = side.spell
    ; additional_costs = side.additional_costs
    }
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
    { kind = Face_down_disguise
    ; oracle
    ; printed = Cr_mana_cost.zero
    ; spell = Resolve (Core Nop)
    ; additional_costs = []
    }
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
      "Missing or incompatible Card_def schema_version (expected %d). Recompile the card \
       overlay."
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
    | List
        [ List [ Atom "schema_version"; Atom version ]; List [ Atom "definition"; body ] ]
      when String.equal version (Int.to_string schema_version) -> decode body
    | _ -> incompatible ()
  ;;

  let yojson_of_t def : Yojson.Safe.t =
    `Assoc
      [ "schema_version", `Int schema_version
      ; "definition", `String (Sexp.to_string_mach (encode def))
      ]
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
    | Permanent_aura _ when not (List.mem def.subtypes Subtype.Aura ~equal:Subtype.equal)
      -> { def with subtypes = Aura :: def.subtypes }
    | Permanent_aura _ | Resolve _ -> def
  ;;

  let cast_faces def (card : Card.Oracle_card.t)
    : (Face_def.selected * Alt_cost.t option) list
    =
    let printed =
      Option.value_or_thunk def.mana_cost_override ~default:(fun () ->
        Cr_mana_cost.of_protocol card.mana_cost)
    in
    let primary oracle : Face_def.selected * Alt_cost.t option =
      ( { kind = Primary
        ; oracle
        ; printed
        ; spell = def.spell
        ; additional_costs = def.additional_costs
        }
      , None )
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
    | Adventure inset ->
      [ primary card; Face_def.alternate card Adventure_spell inset, None ]
    | Disguisable _ ->
      (* CR 702.168. The face-down spell always costs
         {3}
         . Its face-up special action has the individual card's cost. *)
      [ primary card; Face_def.face_down, Some (Disguise Face_def.disguise_cost) ]
  ;;
end

module Bound_targets = struct
  (* A graveyard card has the same wire ID as a permanent. Retain its zone here, before
     erasing to the public protocol for a prompt. *)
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
    | ( ( #Target_spec.spell
        | `Stack_item | `Single_target_stack_item | `Spell_or_permanent _ )
      , Stack_item id ) -> Stack_item id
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

  let remap_ids t ~f =
    let map_rec = function
      | Player s -> Player s
      | Permanent id -> Permanent (f id)
      | Graveyard_card id -> Graveyard_card (f id)
      | Stack_item id -> Stack_item id
    in
    { rule = t.rule
    ; first = Option.map t.first ~f:map_rec
    ; others =
        Option.map t.others ~f:(fun (rule, rs) -> rule, List.map rs ~f:map_rec)
    }
  ;;

  let additional t =
    Option.value_map t.others ~default:[] ~f:(fun (_, others) ->
      List.map others ~f:to_action)
  ;;

  (* Do not let the suspension decoder bypass the recipient-domain checks. In particular
     the wire representation erases the permanent/graveyard distinction. *)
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

  (* CR 601.2b–c. Resolve the mode before binding its targets. Copies inherit this
     announcement even if their targets subsequently change. *)
  let announce ?modes t ~target ~additional =
    let original = spell t.face t.alt_cost in
    let spell =
      match modes, t.spell with
      | None, spell -> spell
      | Some chosen, Resolve (Core (Modal { modes; min_choices; max_choices; _ })) ->
        let count = List.length chosen in
        if count < min_choices
           || count > max_choices
           || not
                (List.for_all
                   chosen
                   ~f:(List.mem modes ~equal:[%equal: string * Core_effect.t]))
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

  let remap_ids t ~f =
    { t with obj_id = f t.obj_id; targets = Bound_targets.remap_ids t.targets ~f }
  ;;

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

  (* A private plan decoded from a frame must obey the same X, mode and target constraints
     as a newly announced spell. *)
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
      announce
        ?modes
        { t with spell = original }
        ~target:(Bound_targets.primary t.targets)
        ~additional
    in
    if not
         (Target_spec.equal
            (Bound_targets.rule announced.targets)
            (Bound_targets.rule t.targets))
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
      ( Bolt_pay_3_life
      , "As this land enters, you may pay 3 life. If you don't, it enters tapped.\n" )
  in
  Face_def.Modal_land
    { name
    ; colors = [ color ]
    ; land_types = []
    ; is_legendary = false
    ; etb
    ; oracle_text = entry_text ^ sprintf "{T}: Add {%s}." (Card.Color.to_symbol color)
    }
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
    ~mana_abilities:
      [ Simple_colors [ Basic_land_type.color b1; Basic_land_type.color b2 ] ]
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
    ~mana_abilities:
      [ Simple_colors [ Basic_land_type.color b1; Basic_land_type.color b2 ] ]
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
          ~cost:
            { Activation_cost.empty with
              mana = mc ~generic:1 []
            ; tap_self = true
            ; sacrifice_self = true
            }
          (Core (Draw (Controller, Const 1)))
      ]
;;

let surveil_land name b1 b2 =
  base_def
    ~coverage:Full
    name
    ~subtypes:[ Basic b1; Basic b2 ]
    ~land_etb:Always_tapped
    ~mana_abilities:
      [ Simple_colors [ Basic_land_type.color b1; Basic_land_type.color b2 ] ]
    ~triggers:
      [ trig
          ~label:(name ^ " surveil 1")
          (Trigger_event.enters Self)
          (Core (Look_at (Surveil 1)))
      ]
;;

let talisman name c1 c2 = base_def ~coverage:Full name ~mana_abilities:[ Pain [ c1; c2 ] ]

let signet_artifact name c1 c2 =
  base_def ~coverage:Full name ~mana_abilities:[ Signet (c1, c2) ]
;;

let overload cost body : Alt_cost.t =
  Overload { cost; body = Untargeted_effect.create body |> Result.ok_or_failwith }
;;

let free_equip = act ~label:"Equip {0}" ~timing:Sorcery_speed (Core (Attach_self `Equip))

let sacrifice_draw ~blood =
  act
    ~label:
      (if blood
       then "Discard a card and sacrifice Blood to draw"
       else "Sacrifice to draw a card")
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
      (Apply_continuous
         { target = Matching Self; mods = [ modification ]; duration = Until_end_of_turn })
  in
  match ability with
  | Equip_zero -> Some free_equip
  | Switch_power_toughness ->
    Some (act ~label:"Switch power and toughness" (apply Switch_pt))
  | Untap_and_modify_pt { mana; power; toughness } ->
    let label =
      sprintf "%s, Untap: %+d/%+d" (Cr_mana_cost.to_string mana) power toughness
    in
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
    (Core
       (Deal_damage (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 1)))
;;

(* Short forms for repeated declarations. The registry stores the complete expressions, so
   compiled and built-in cards take the same path. *)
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

let create_token ?(who = Recipient.Controller) ?(count = Quantity.Const 1) token
  : Core_effect.t
  =
  Create_token { who; tokens = `Batch [ token ]; count }
;;

let search_and_reveal
  ?(who = Recipient.Controller)
  ?(count = 1)
  ?(optional = false)
  ?(tapped = false)
  ?(shuffle = true)
  ~to_zone
  filter
  : Core_effect.t
  =
  Search_library
    { who
    ; filter
    ; to_zone
    ; to_top = false
    ; tapped
    ; count
    ; reveal = true
    ; optional
    ; shuffle
    ; by_controller = false
    }
;;

(* CR 702.124j. The controller announces the player. That player decides whether to
   search, and can fail to find even after accepting. *)
let partner_with name =
  trig
    ~label:("Partner with " ^ name)
    (Trigger_event.enters Self)
    (Core
       (search_and_reveal
          ~who:(Target (`Player Any))
          ~optional:true
          ~to_zone:Hand
          (Named name)))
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

(* Named Commander lists use the same definitions in the table, simulator and replays.
   Keep shared cycles and repeated effects in one place. *)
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
          ~cost:
            { Activation_cost.empty with
              tap_self = true
            ; pay_life = 1
            ; sacrifice_self = true
            }
          (Core
             (search_and_reveal
                ~to_zone:Battlefield
                (And
                   [ Has_type Land
                   ; Or [ Has_basic_land_type first; Has_basic_land_type second ]
                   ])))
      ]
;;

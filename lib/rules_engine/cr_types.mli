open! Core
open Quadrille_protocol

module Zone : sig
  type t =
    | Library
    | Hand
    | Battlefield
    | Graveyard
    | Stack
    | Exile
    | Command
    | Outside_game
    | Attraction_deck
    | Junkyard
    | Wishboard
  [@@deriving sexp, compare, equal, hash]

  val to_string : t -> string
end

module Basic_land_type : sig
  type t =
    | Plains
    | Island
    | Swamp
    | Mountain
    | Forest
  [@@deriving sexp, compare, equal, hash, enumerate]

  val color : t -> Card.Color.t
  val to_string : t -> string
end

module Subtype : sig
  type t =
    | Basic of Basic_land_type.t
    | Treasure
    | Equipment
    | Aura
    | Vehicle
    | Artifact_creature_type of string
    | Planeswalker_type of string
    | Creature_type of string
    | Food
    | Clue
    | Adventure
    | Town
    | Planet
    | Cave
    | Lander
    | Book
    | Lesson
    | Blood
    | Saga
    | Attraction
    | Class
  [@@deriving sexp, compare, equal, hash]
end

module Cr_keyword : sig
  type t =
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
    | Ward of int
    | Ward_life of int
    | Prowess
    | Extort
    | Storm
    | Gravestorm
    | Cascade
    | Casualty of int
    | Affinity_for_artifacts
    | Improvise
    | Delve
    | Convoke
    | Retrace
    | Soulbond
    | Changeling
    | Devoid
    | Horsemanship
    | Protection_from_creature_type of string
    | Crew_power_plus_two
  [@@deriving sexp, compare, equal, hash]

  val of_protocol_keyword : Card.Keyword.t -> t
  val to_protocol_keyword : t -> Card.Keyword.t option
end

module Counter_kind : sig
  type t =
    | Plus_one
    | Minus_one
    | Charge
    | Quest
    | Blood
    | Descent
    | Stun
    | Vow
    | Loyalty
    | Generic of string
  [@@deriving sexp, compare, equal, hash]

  include Comparable.S with type t := t
end

module Mana_symbol : sig
  type t =
    | Color of Card.Color.t
    | Colorless
  [@@deriving sexp, compare, equal, hash]
end

module Cr_mana_cost : sig
  type t =
    { generic : int
    ; colored : Card.Color.t list
    ; colorless : int
    ; phyrexian : Card.Color.t list
    ; hybrid : (Card.Color.t * Card.Color.t) list
    ; colorless_hybrid : Card.Color.t list [@default []] [@sexp_drop_default.equal]
    ; x_count : int
    }
  [@@deriving sexp, compare, equal, hash]

  val zero : t
  val of_protocol : Card.Mana_cost.t -> t
  val of_core : Quadrille_core.Mana.Cost.t -> t
  val to_core : t -> Quadrille_core.Mana.Cost.t

  val make
    :  ?generic:int
    -> ?colorless:int
    -> ?phyrexian:Card.Color.t list
    -> ?hybrid:(Card.Color.t * Card.Color.t) list
    -> ?colorless_hybrid:Card.Color.t list
    -> ?x_count:int
    -> Card.Color.t list
    -> t

  val mana_value : ?x:int -> t -> int
  val has_color : t -> Card.Color.t -> bool
  val add : t -> t -> t
  val add_generic : t -> int -> t
  val reduce_generic : t -> int -> t

  (** Add the chosen X before applying generic reductions (CR 601.2f). *)
  val payable : t -> x:int -> reduction:int -> t
  val to_string : t -> string
end

module Mana_pool : sig
  type retention = Until_step_end | Until_turn_end [@@deriving sexp, compare, equal]

  type t =
    { mutable w : int
    ; mutable u : int
    ; mutable b : int
    ; mutable r : int
    ; mutable g : int
    ; mutable c : int
    ; mutable retained : (Mana_symbol.t * int) list
    }
  [@@deriving sexp, compare, equal]

  val empty : unit -> t

  (** Restore all mutable fields in place, preserving references held by observers. *)
  val restore : t -> from:t -> unit

  val copy : t -> t
  val total : t -> int
  val add : ?retention:retention -> t -> Mana_symbol.t -> int -> unit
  val get : t -> Mana_symbol.t -> int
  val spend : t -> Mana_symbol.t -> int -> bool
  val empty_between_steps : t -> unit
  val empty_end_of_turn : t -> unit
end

module Timestamp : sig
  type t = int [@@deriving sexp, compare, equal, hash]
end

module Effect_id : sig
  type t = int [@@deriving sexp, compare, equal, hash]
end

module Player_rel : sig
  type t =
    | Any
    | You
    | Opponent
    | Owner
    | Affected_player
    | Seat of Seat.t
    | Active_player
    | Dealt_damage_this_turn
  [@@deriving sexp, compare, equal]
end

module Cmp : sig
  type t = Eq | Ne | Lt | Le | Gt | Ge [@@deriving sexp, compare, equal]
end

module Object_filter : sig
  type t =
    | Any
    | Self
    | Attached_to_source
    | Paired_with_source
    | Named of string
    | In_zone of Zone.t
    | Has_type of Card.Card_type.t
    | Has_subtype of Subtype.t
    | Has_basic_land_type of Basic_land_type.t
    | Has_color of Card.Color.t
    | Colorless
    | Monocolored
    | Legendary
    | Basic
    | Token
    | Historic
    | Planeswalker
    | Permanent
    | Controlled_by of Player_rel.t
    | Owned_by of Player_rel.t
    | Tapped
    | Attacking
    | Attacked_this_turn
    | Prepared
    | Damaged_by_source_this_turn
    | Phased_by_source
    | Dealt_damage_this_turn
    | Suspected
    | Has_counter of Counter_kind.t
    | Has_keyword of Cr_keyword.t
    | Power of Cmp.t * quantity
    | Toughness of Cmp.t * quantity
    | Mana_value of Cmp.t * quantity
    | And of t list
    | Or of t list
    | Not of t
    (** Runtime object identities, never accepted from a card definition. CR 611.2c fixes group membership
        and CR 400.7 distinguishes a return. *)
    | Specific of Ids.Card_instance_id.t
    | Resolved_group of Timestamp.t Ids.Card_instance_id.Map.t

  and quantity =
    | Const of int
    | X
    | Trigger_amount
    | Count_objects of t
    | Count_colors of t
    | Count_basic_land_types of t
    | Count_distinct_names of t
    | Count_graveyard of t
    | Commander_casts
    | Creatures_died_this_turn
    | Smallest_hand_size
    | Controller_life
    | Controller_hand_size
    | Source_level
    | Visits_this_turn
    | Controller_library_size
    | Controller_graveyard_size
    | Source_counters of Counter_kind.t
    | Opponent_noncombat_damage_this_turn
    | Half_rounded_up of quantity
    | Scale of int * quantity
    | Add of quantity * quantity
    | Max of quantity * quantity
    | Sum_power of t
    | Greatest_power of t
    | Least_toughness of t
    | Total_mana_value of t
    | Devotion of Card.Color.t
    | Source_counter_total
    | Spells_cast_this_turn
    | Instants_sorceries_cast_this_turn
    | Life_gained_this_turn
    | Life_lost_this_turn of Player_rel.t
    | Cards_drawn_this_turn of Player_rel.t
    | Experience_counters
    | Rad_counters
    | Recipient_hand_size
    | Recipient_life_lost_this_turn
    | Half_recipient_life_rounded_up
    | Target_hand_size of [ `Player of Player_rel.t ]
    | Previous_max_count
    | Previous_count
    | Previous_matching of t
    | Previous_power
    | Previous_mana_value
    | Attacking_creature_count
  [@@deriving sexp, compare, equal]
end

module Quantity : sig
  type t = Object_filter.quantity =
    | Const of int
    | X
    | Trigger_amount
    | Count_objects of Object_filter.t
    | Count_colors of Object_filter.t
    | Count_basic_land_types of Object_filter.t
    | Count_distinct_names of Object_filter.t
    | Count_graveyard of Object_filter.t
    | Commander_casts
    | Creatures_died_this_turn
    | Smallest_hand_size
    | Controller_life
    | Controller_hand_size
    | Source_level
    | Visits_this_turn
    | Controller_library_size
    | Controller_graveyard_size
    | Source_counters of Counter_kind.t
    | Opponent_noncombat_damage_this_turn
    | Half_rounded_up of t
    | Scale of int * t
    | Add of t * t
    | Max of t * t
    | Sum_power of Object_filter.t
    | Greatest_power of Object_filter.t
    | Least_toughness of Object_filter.t
    | Total_mana_value of Object_filter.t
    | Devotion of Card.Color.t
    | Source_counter_total
    | Spells_cast_this_turn
    | Instants_sorceries_cast_this_turn
    | Life_gained_this_turn
    | Life_lost_this_turn of Player_rel.t
    | Cards_drawn_this_turn of Player_rel.t
    | Experience_counters
    | Rad_counters
    | Recipient_hand_size
    | Recipient_life_lost_this_turn
    | Half_recipient_life_rounded_up
    | Target_hand_size of [ `Player of Player_rel.t ]
    | Previous_max_count
    | Previous_count
    | Previous_matching of Object_filter.t
    | Previous_power
    | Previous_mana_value
    | Attacking_creature_count
  [@@deriving sexp, compare, equal]
end

module Target_spec : sig
  (** A domain supplies a mandatory predicate in addition to the caller's
      filter. Even [`Creature Any] cannot select a noncreature. The closed
      rows are also the S-expression decoders for each effect operand. *)
  type player = [ `Player of Player_rel.t ] [@@deriving sexp, compare, equal]
  type creature = [ `Creature of Object_filter.t ] [@@deriving sexp, compare, equal]

  type damageable_permanent = [ creature | `Damageable_permanent of Object_filter.t ]
  [@@deriving sexp, compare, equal]

  type damageable =
    [ player | damageable_permanent | `Damageable of Player_rel.t * Object_filter.t ]
  [@@deriving sexp, compare, equal]

  type permanent = [ damageable_permanent | `Permanent of Object_filter.t ]
  [@@deriving sexp, compare, equal]

  type spell = [ `Spell of Object_filter.t ] [@@deriving sexp, compare, equal]

  type bounce =
    [ permanent | spell | `Spell_or_permanent of Object_filter.t * Object_filter.t ]
  [@@deriving sexp, compare, equal]

  type own_gy_permanent = [ `Own_gy_permanent of Object_filter.t ]
  [@@deriving sexp, compare, equal]

  type gy_permanent = [ own_gy_permanent | `Gy_permanent of Object_filter.t ]
  [@@deriving sexp, compare, equal]

  type own_gy_card = [ own_gy_permanent | `Own_gy_card of Object_filter.t ]
  [@@deriving sexp, compare, equal]

  type gy_card = [ own_gy_card | `Gy_card of Object_filter.t | `Gy_permanent of Object_filter.t ]
  [@@deriving sexp, compare, equal]

  type chosen =
    [ player
    | bounce
    | gy_card
    | `Damageable of Player_rel.t * Object_filter.t
    | `Single_target_stack_item
    | `Stack_item
    ]
  [@@deriving sexp, compare, equal]

  type t = [ chosen | `No_target ] [@@deriving sexp, compare, equal]

  val uses_x : t -> bool
end

module Duration : sig
  type t =
    | While_source_on_battlefield
    | Until_end_of_turn
    | Until_end_of_turn_or_roll of int
    | Until_controllers_next_turn
    | Permanent_indefinite
  [@@deriving sexp, compare, equal, hash]
end

(** Layer 6 grants may be static or temporary. The parameters describe
   the granted rules, independently of which card produced them. *)
module Predefined_token : sig
  type t = Treasure | Clue | Food | Blood [@@deriving sexp, compare, equal]
end

module Granted_ability : sig
  type t =
    | Tap_for_mana of Mana_symbol.t
    | Tap_for_any_color
    | Tap_for_spells of
        { amount : int
        ; types : Card.Card_type.t list
        }
    | Must_be_blocked
    | Sacrifice_for_any_color
    | Clue_draw
    | Create_on_attack of Predefined_token.t
    | Equip_zero
    | Switch_power_toughness
    | Untap_and_modify_pt of
        { mana : Cr_mana_cost.t
        ; power : int
        ; toughness : int
        }
    | Draw_on_damage_to_player of
        { label : string
        ; count : int
        }
    | Prevent_combat_damage_and_draw of string
  [@@deriving sexp, compare, equal]
end

module Static_condition : sig
  type t =
    | Always
    | Your_turn
    | Untapped
    | Attached
    | Paired
    | Compare of Quantity.t * Cmp.t * Quantity.t
  [@@deriving sexp, compare, equal]
end

(* Card definitions contain expressions, never runtime layer effects (which
   already have identities, timestamps, controllers and concrete values). *)
module Restriction : sig
  type t = Activate | Untap_step | Be_blocked [@@deriving sexp, compare, equal]
end

module Static_mod : sig
  type t =
    | Add_legendary
    | Remove_legendary
    | Add_type of Card.Card_type.t
    | Add_subtype of Subtype.t
    | Set_types_and_subtypes of
        { types : Card.Card_type.t list
        ; subtypes : Subtype.t list
        }
    | Become_basic_land of Basic_land_type.t
    | Add_basic_land_type of Basic_land_type.t
    | Set_colors of Card.Color.t list
    | Add_color of Card.Color.t
    | Remove_all_abilities
    | Add_keyword of Cr_keyword.t
    | Grant_ability of Granted_ability.t
    | Restrict of Restriction.t
    | Cant_block
    | Set_cda_pt of Quantity.t * Quantity.t
    | Set_base_pt of Quantity.t * Quantity.t
    | Set_base_stat of [ `Power | `Toughness ] * Quantity.t
    | Modify_pt of Quantity.t * Quantity.t
    | Switch_pt
  [@@deriving sexp, compare, equal]
end

(* Static rules are copiable values on cards and non-copy tokens alike. *)
module Continuous_grant : sig
  type t =
    { cond : Static_condition.t
    ; filter : Object_filter.t
    ; mods : Static_mod.t list
    }
  [@@deriving sexp, compare, equal]
end

module Token_ability : sig
  type t =
    | Treasure_mana
    | Sacrifice_for_mana of Mana_symbol.t
    | Food_life
    | Clue_draw
    | Blood_filter
    | Dies_create of Predefined_token.t
    | Triggered of
        [ `Dies | `Attacks | `Cast of Object_filter.t ]
        * [ `Gain_life of int | `Damage_opponents of int ]
    | Search_land of { mana : Cr_mana_cost.t; filter : Object_filter.t; tapped : bool }
    | Continuous_grant of Continuous_grant.t
  [@@deriving sexp, compare, equal]
end

module Printed_characteristics : sig
  (** Copiable values, including text on a non-copy token (CR 111.3).
      Only the layer evaluator, card-definition lookup and presentation
      need access to the underlying protocol record. *)
  type t [@@deriving sexp, compare, equal]

  val of_oracle : ?subtypes:Subtype.t list -> Card.Oracle_card.t -> t

  val token
    :  subtypes:Subtype.t list
    -> keywords:Cr_keyword.t list
    -> abilities:Token_ability.t list
    -> Card.Oracle_card.t
    -> t

  val name : t -> string
  val legendary : t -> t
  val without_legendary : t -> t
  val with_power_toughness : t -> int -> int -> t

  module For_layers_and_view : sig
    val to_oracle : t -> Card.Oracle_card.t
    val is_basic : t -> bool
    val subtypes : t -> Subtype.t list option
    val token_text : t -> (Cr_keyword.t list * Token_ability.t list) option
    val reverse_of : t -> string option
    val reverse : front:t -> subtypes:Subtype.t list -> Card.Oracle_card.t -> t
  end
end

(** Characteristics after evaluating CR 613 Layers 1–7. *)
module Evaluated_characteristics : sig
  type t =
    { name : string
    ; face : Printed_characteristics.t
    ; controller : Seat.t
    ; owner : Seat.t
    ; types : Card.Card_type.t list
    ; subtypes : Subtype.t list
    ; is_planeswalker : bool [@default false] [@sexp_drop_default.equal]
        (** Card_type lacks a planeswalker constructor. This is its layer-4 result. *)
    ; all_creature_types : bool [@default false] [@sexp_drop_default.equal]
        (** Result of changeling in layer 4, independent of later ability loss. *)
    ; colors : Card.Color.t list
    ; keywords : Cr_keyword.t list
    ; base_power : int option
    ; base_toughness : int option
    ; power : int option
    ; toughness : int option
    ; abilities_removed : bool
    ; basic_land_mana_removed : bool [@default false] [@sexp_drop_default.equal]
        (** Layer 6 can remove intrinsic mana abilities without removing their land types. *)
    ; is_basic : bool [@default false] [@sexp_drop_default.equal]
        (** CR 205.4b–c. Basic is a supertype, independent of current types and name. *)
    ; is_legendary : bool
    ; mana_value : int
    ; mana_cost : Cr_mana_cost.t
    ; granted_abilities : Granted_ability.t list
    ; cant_attack_seats : Seat.t list
    ; restrictions : Restriction.t list
    ; cant_block : bool
    }
  [@@deriving sexp, compare, equal]

  val is_creature : t -> bool
  val is_land : t -> bool
  val is_artifact : t -> bool
  val is_enchantment : t -> bool
  val is_historic : t -> bool
  val is_creature_or_planeswalker : t -> bool
  val has_grant : t -> Granted_ability.t -> bool
  val has_keyword : t -> Cr_keyword.t -> bool
  val restricted : t -> Restriction.t -> bool
  val can_be_blocked : t -> bool
  val has_creature_type : t -> string -> bool
  val protected_from : t -> t -> bool
  val has_basic_land_type : t -> Basic_land_type.t -> bool
  val effective_power : t -> int
  val effective_toughness : t -> int
  val to_protocol_oracle : t -> Card.Oracle_card.t
end

module Cr_object : sig
  type stack_exit =
    | Normal
    | Exile_instead_of_graveyard
    | Exile_on_exit
  [@@deriving sexp, compare, equal]

  type t =
    { id : Ids.Card_instance_id.t
    ; printed : Printed_characteristics.t
    ; owner : Seat.t
    ; mutable controller : Seat.t
    ; mutable control_origin : Seat.t option [@sexp.option]
        (** Controller before any layer-2 effect in this battlefield visit.
            A permanent can enter under a player other than its owner. *)
    ; mutable zone : Zone.t
    ; mutable timestamp : Timestamp.t
        (** Time of the most recent zone change. This identifies the object
            for pending targets, sources and resolved control effects. *)
    ; mutable refreshed_timestamp : Timestamp.t option [@sexp.option]
    ; is_commander : bool
    ; is_token : bool
    ; mutable visibility : Card.Visibility.t
    ; mutable tapped : bool
    ; mutable summoning_sick : bool
        (** Control began after this controller’s last turn started. Track for every
            permanent, including noncreatures and permanents with haste. *)
    ; mutable phased_out : bool
    ; mutable face_down : bool
    ; mutable public_id : Ids.Card_instance_id.t option
    ; mutable prepared : bool
    ; mutable prepared_from : Printed_characteristics.t option [@sexp.option]
    ; mutable counters : int Counter_kind.Map.t
    ; mutable damage_marked : int
    ; mutable deathtouch_damage_marked : bool
    ; mutable last_noncombat_damage_source :
        (Seat.t * string * Ids.Stack_item_id.t option) option
    ; mutable attached_to : Ids.Card_instance_id.t option
    ; mutable last_lore : int
    ; mutable paired_with : Ids.Card_instance_id.t option
    ; mutable exiled_by : Ids.Card_instance_id.t option
    ; mutable entered_this_turn : bool
    ; mutable cast_from_hand : bool
    ; mutable mana_spent_colors : Card.Color.t list
    ; mutable mana_spent_total : int
    ; mutable chosen_mode : int option
    ; mutable copy_of : Printed_characteristics.t option
    ; mutable triggered_this_turn : Int.Set.t
    ; mutable activated_this_turn : int
    ; mutable attacked_this_turn : bool
    ; mutable used_abilities : int list
    ; mutable dealt_damage_this_turn : bool
    ; mutable suspected : bool
    ; mutable goaded_by : Seat.Set.t
    ; mutable stack_exit : stack_exit
    }
  [@@deriving sexp]

  (** Restore all mutable fields in place, preserving references held by observers. *)
  val restore : t -> from:t -> unit

  (** CR 613.7d–g. An attachment, face change or transformation can
      update the timestamp of a permanent without changing its identity. *)
  val layer_timestamp : t -> Timestamp.t
  val current_face : t -> Printed_characteristics.t
  val name : t -> string
  val physical_name : t -> string
  val is_attraction_card : t -> bool

  module For_view : sig
    val oracle : t -> Card.Oracle_card.t
    val face : t -> Card.Oracle_card.t
  end
  val base_controller : t -> Seat.t
  val public_id_for_viewer : viewer:Seat.t option -> t -> Ids.Card_instance_id.t
  val counter_count : t -> Counter_kind.t -> int
  val add_counters : t -> Counter_kind.t -> int -> unit
  val remove_counters : t -> Counter_kind.t -> int -> int
  val reset_for_zone_change : t -> new_zone:Zone.t -> new_timestamp:Timestamp.t -> unit
end

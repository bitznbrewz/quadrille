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
    | Creature_type of string
    | Food
    | Clue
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
    | Prowess
    | Extort
    | Storm
    | Affinity_for_artifacts
    | Improvise
    | Delve
    | Convoke
    | Retrace
    | Soulbond
    | Changeling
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
  type t =
    { mutable w : int
    ; mutable u : int
    ; mutable b : int
    ; mutable r : int
    ; mutable g : int
    ; mutable c : int
    ; mutable persistent_r : int (** Birgi red mana that doesn't empty until EOT *)
    }
  [@@deriving sexp, compare, equal]

  val empty : unit -> t
  val copy : t -> t
  val total : t -> int
  val add : t -> Mana_symbol.t -> int -> unit
  val add_persistent_red : t -> int -> unit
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

module Target_spec : sig
  (** The closed subsets are the legal operands for each targeting instruction.
      [No_target] is only a result of projecting a body with no chosen target. *)
  type player = [ `Any_player | `Opponent_player ]
  [@@deriving sexp, compare, equal, hash]

  type creature =
    [ `Target_creature
    | `Target_opponent_creature
    | `Target_own_creature
    | `Target_nonartifact_creature
    | `Target_nonblack_creature
    | `Target_creature_with_defender
    | `Target_tapped_creature
    | `Target_creature_mv_le_gy
    ]
  [@@deriving sexp, compare, equal, hash]

  type damageable_permanent =
    [ creature | `Target_planeswalker | `Target_creature_or_planeswalker ]
  [@@deriving sexp, compare, equal, hash]

  type damageable =
    [ player | damageable_permanent | `Any_target | `Any_target_dealt_damage_this_turn ]
  [@@deriving sexp, compare, equal, hash]

  type permanent =
    [ damageable_permanent
    | `Target_artifact
    | `Target_enchantment
    | `Target_land
    | `Target_artifact_or_creature
    | `Target_artifact_creature_enchantment_or_planeswalker
    | `Target_artifact_or_enchantment
    | `Target_opponent_artifact_or_enchantment
    | `Target_creature_or_enchantment
    | `Target_permanent
    | `Target_nonland_permanent
    | `Target_opponent_nonland_permanent
    | `Target_own_permanent
    | `Target_own_nonland_permanent
    | `Target_other_own_permanent
    | `Target_own_artifact_creature_or_land
    | `Target_monocolored_permanent
    | `Target_permanent_mv_ge_4
    | `Target_permanent_owned_not_controlled
    | `Target_creature_land_or_planeswalker
    ]
  [@@deriving sexp, compare, equal, hash]

  type spell =
    [ `Target_spell
    | `Target_noncreature_spell
    | `Target_enchantment_instant_or_sorcery_spell
    | `Target_spell_mv_le_gy
    ]
  [@@deriving sexp, compare, equal, hash]

  type bounce = [ permanent | spell | `Target_spell_or_opponent_nonland ]
  [@@deriving sexp, compare, equal, hash]

  type own_gy_permanent =
    [ `Target_own_gy_creature | `Target_own_gy_artifact | `Target_own_gy_enchantment ]
  [@@deriving sexp, compare, equal, hash]

  type gy_permanent = [ own_gy_permanent | `Target_gy_creature ]
  [@@deriving sexp, compare, equal, hash]

  type own_gy_card =
    [ own_gy_permanent | `Target_own_gy_card | `Target_own_gy_instant_or_sorcery ]
  [@@deriving sexp, compare, equal, hash]

  type gy_card = [ own_gy_card | `Target_gy_card | `Target_gy_creature ]
  [@@deriving sexp, compare, equal, hash]

  type chosen =
    [ player
    | bounce
    | gy_card
    | `Any_target
    | `Any_target_dealt_damage_this_turn
    | `Target_single_target_spell_or_ability
    ]
  [@@deriving sexp, compare, equal, hash]

  type t = [ chosen | `No_target ]
  [@@deriving sexp, compare, equal, hash]
end

module Duration : sig
  type t =
    | While_source_on_battlefield
    | Until_end_of_turn
    | Until_controllers_next_turn
    | Permanent_indefinite
  [@@deriving sexp, compare, equal, hash]
end

(** Characteristics after evaluating CR 613 Layers 1–7. *)
module Evaluated_characteristics : sig
  type t =
    { name : string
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
    ; cant_attack_seats : Seat.t list
    ; cant_block : bool
    ; extra_mana_ability_colorless : bool
    ; sokratic_dialogue : bool [@default false] [@sexp_drop_default.equal]
    ; can_switch_pt : bool [@default false] [@sexp_drop_default.equal]
    }
  [@@deriving sexp, compare, equal]

  val is_creature : t -> bool
  val is_land : t -> bool
  val is_artifact : t -> bool
  val is_enchantment : t -> bool
  val is_historic : t -> bool
  val is_creature_or_planeswalker : t -> bool
  val has_keyword : t -> Cr_keyword.t -> bool
  val has_creature_type : t -> string -> bool
  val has_basic_land_type : t -> Basic_land_type.t -> bool
  val effective_power : t -> int
  val effective_toughness : t -> int
  val to_protocol_oracle : base:Card.Oracle_card.t -> t -> Card.Oracle_card.t
end

module Cr_object : sig
  type stack_exit =
    | Normal
    | Exile_instead_of_graveyard
    | Exile_on_exit
  [@@deriving sexp]

  type exile_duration =
    | This_turn
    | Through_next_turn
    | Indefinite
  [@@deriving sexp]

  type t =
    { id : Ids.Card_instance_id.t
    ; oracle : Card.Oracle_card.t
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
    ; intrinsic_keywords : Cr_keyword.t list [@default []] [@sexp_drop_default.equal]
        (** Intrinsic characteristics absent from the protocol's keyword set.
            Includes token text (CR 111.3) and changeling on compiled cards. *)
    ; mutable visibility : Card.Visibility.t
    ; mutable tapped : bool
    ; mutable summoning_sick : bool
        (** Control began after this controller’s last turn started. Track for every
            permanent, including noncreatures and permanents with haste. *)
    ; mutable phased_out : bool
    ; mutable face_down : bool
    ; mutable counters : int Counter_kind.Map.t
    ; mutable damage_marked : int
    ; mutable deathtouch_damage_marked : bool
    ; mutable last_noncombat_damage_source :
        (Seat.t * string * Ids.Stack_item_id.t option) option
    ; mutable attached_to : Ids.Card_instance_id.t option
    ; mutable last_lore : int
    ; mutable paired_with : Ids.Card_instance_id.t option
    ; mutable exiled_by : Ids.Card_instance_id.t option
    ; mutable exiled_playable_by : (Seat.t * exile_duration) option
        (** [Through_next_turn] becomes [This_turn] when the named seat starts its next turn. *)
    ; mutable entered_this_turn : bool
    ; mutable cast_from_hand : bool
    ; mutable mana_spent_colors : Card.Color.t list
    ; mutable mana_spent_total : int
    ; mutable chosen_label : string option
        (** e.g., Brotherhood / Enclave on Struggle for Project Purity *)
    ; mutable subtypes : Subtype.t list
    ; mutable copy_of : Card.Oracle_card.t option
    ; mutable triggered_this_turn : int
    ; mutable activated_this_turn : int
    ; mutable used_abilities : string list
    ; mutable dealt_damage_this_turn : bool
    ; mutable suspected : bool
    ; mutable goaded_by : Seat.Set.t
    ; mutable stack_exit : stack_exit
    ; mutable cant_be_blocked_this_turn : bool
    ; mutable cant_block_this_turn : bool
    }
  [@@deriving sexp]

  (** CR 613.7d–g. An attachment, face change or transformation can
      update the timestamp of a permanent without changing its identity. *)
  val layer_timestamp : t -> Timestamp.t
  val current_face : t -> Card.Oracle_card.t
  val base_controller : t -> Seat.t
  val counter_count : t -> Counter_kind.t -> int
  val add_counters : t -> Counter_kind.t -> int -> unit
  val remove_counters : t -> Counter_kind.t -> int -> int
  val reset_for_zone_change : t -> new_zone:Zone.t -> new_timestamp:Timestamp.t -> unit
end

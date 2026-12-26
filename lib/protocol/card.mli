open! Core

module Color : sig
  type t =
    | W
    | U
    | B
    | R
    | G
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]

  include Comparable.S_binable with type t := t

  val to_symbol : t -> string
  val of_core : Quadrille_core.Color.t -> t
  val to_core : t -> Quadrille_core.Color.t
end

module Mana_cost : sig
  type t =
    { generic : int
    ; colored : Color.t list
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  val zero : t
  val make : ?generic:int -> Color.t list -> t
  val mana_value : t -> int
  val add_generic : t -> int -> t
  val to_string : t -> string
  val of_core : Quadrille_core.Mana.Cost.t -> t
  val to_core : t -> Quadrille_core.Mana.Cost.t
end

module Keyword : sig
  type t =
    | Flying
    | First_strike
    | Deathtouch
    | Trample
    | Lifelink
    | Vigilance
    | Haste
    | Reach
    | Flash
    | Indestructible
    | Double_strike
    | Menace
    | Horsemanship
    | Cant_be_blocked
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]
end

module Card_type : sig
  type t =
    | Land
    | Creature
    | Artifact
    | Enchantment
    | Instant
    | Sorcery
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]
end

(** Executable effect summary for the built-in OCaml Commander rules subset.
    When wrapping an external engine (XMage/Forge), the sidecar executes the
    full card script and this field can simply be [External]. *)
module Effect_spec : sig
  type t =
    | Basic_or_dual_land of Color.t list
    | Mana_rock of
        { produces : Color.t list
        ; amount : int
        }
    | Vanilla_creature
    | Etb_draw of int
    | Etb_damage_each_opponent of int
    | Etb_destroy_target_creature
    | Draw_cards of int
    | Direct_damage of
        { amount : int
        ; can_target_player : bool
        }
    | Destroy_target_permanent of
        { nonland_only : bool
        ; creatures_only : bool
        }
    | Board_wipe_creatures
    | Counter_target_spell of { noncreature_only : bool }
    | Gain_life of int
    | Pump_all_own_creatures of
        { power : int
        ; toughness : int
        }
    | External
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Oracle_card : sig
  type t =
    { name : string
    ; mana_cost : Mana_cost.t
    ; types : Card_type.t list
    ; is_legendary : bool
    ; color_identity : Color.t list
    ; oracle_text : string
    ; power : int option
    ; toughness : int option
    ; keywords : Keyword.t list
    ; effect_spec : Effect_spec.t
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  val is_land : t -> bool
  val is_creature : t -> bool
  val is_instant_speed : t -> bool
  val is_permanent : t -> bool
  val mana_value : t -> int
end

(** Strict per-object visibility metadata enforced by the authoritative engine. *)
module Visibility : sig
  type t =
    | Public
    | Only of Seat.t list
    | Hidden_from_all
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  val is_visible_to : t -> Seat.t -> bool
end

module Mana_capability : sig
  type t =
    | Choice of
        { colors : Color.t list
        ; colorless : bool
        ; amount : int
        ; activation_generic : int
        ; life_cost : int
        ; sacrifice_self : bool
        }
    | Pair of
        { first : Color.t
        ; second : Color.t
        ; activation_generic : int
        }
    | Filter of
        { color_a : Color.t
        ; color_b : Color.t
        }
    | Bundle of
        { colors : Color.t list
        ; colorless_count : int
        ; activation_generic : int
        }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Permanent_view : sig
  type t =
    { instance_id : Ids.Card_instance_id.t
    ; oracle : Oracle_card.t
    ; owner : Seat.t
    ; controller : Seat.t
    ; is_commander : bool
    ; is_token : bool [@yojson.default false] [@sexp.default false]
    ; tapped : bool
    ; prepared_spell : string option [@yojson.default None] [@sexp.default None]
    ; rules_status : Quadrille_core.Rules_view.object_status option [@yojson.default None] [@sexp.default None]
    ; evaluated_mana : Mana_capability.t list option [@yojson.default None] [@sexp.default None]
    ; summoning_sick : bool
    ; plus_one_counters : int
    ; damage_marked : int
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  val effective_power : t -> int
  val effective_toughness : t -> int
end

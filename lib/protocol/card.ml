open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives

module Color = struct
  module T = struct
    type t =
      | W
      | U
      | B
      | R
      | G
    [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]
  end

  include T
  include Comparable.Make_binable (T)

  let to_symbol = function
    | W -> "W"
    | U -> "U"
    | B -> "B"
    | R -> "R"
    | G -> "G"
  ;;
end

module Mana_cost = struct
  type t =
    { generic : int
    ; colored : Color.t list
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let zero = { generic = 0; colored = [] }
  let make ?(generic = 0) colored = { generic; colored }
  let mana_value t = t.generic + List.length t.colored
  let add_generic t extra = { t with generic = t.generic + extra }

  let to_string t =
    let gen =
      if t.generic > 0 || List.is_empty t.colored
      then sprintf "{%d}" t.generic
      else ""
    in
    let cols =
      List.map t.colored ~f:(fun c -> sprintf "{%s}" (Color.to_symbol c))
      |> String.concat
    in
    gen ^ cols
  ;;
end

module Keyword = struct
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
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]
end

module Card_type = struct
  type t =
    | Land
    | Creature
    | Artifact
    | Enchantment
    | Instant
    | Sorcery
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]
end

module Effect_spec = struct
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

module Oracle_card = struct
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

  let has_type t typ = List.mem t.types typ ~equal:Card_type.equal
  let is_land t = has_type t Land
  let is_creature t = has_type t Creature

  let is_instant_speed t =
    has_type t Instant || List.mem t.keywords Flash ~equal:Keyword.equal
  ;;

  let is_permanent t =
    has_type t Land
    || has_type t Creature
    || has_type t Artifact
    || has_type t Enchantment
  ;;

  let mana_value t = Mana_cost.mana_value t.mana_cost
end

module Visibility = struct
  type t =
    | Public
    | Only of Seat.t list
    | Hidden_from_all
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let is_visible_to t seat =
    match t with
    | Public -> true
    | Only seats -> List.mem seats seat ~equal:Seat.equal
    | Hidden_from_all -> false
  ;;
end

module Permanent_view = struct
  type t =
    { instance_id : Ids.Card_instance_id.t
    ; oracle : Oracle_card.t
    ; owner : Seat.t
    ; controller : Seat.t
    ; is_commander : bool
    ; tapped : bool
    ; summoning_sick : bool
    ; plus_one_counters : int
    ; damage_marked : int
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let effective_power t =
    Option.value t.oracle.power ~default:0 + t.plus_one_counters
  ;;

  let effective_toughness t =
    Option.value t.oracle.toughness ~default:0 + t.plus_one_counters
  ;;
end

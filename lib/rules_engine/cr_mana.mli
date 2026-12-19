open! Core
open Quadrille_protocol
open Cr_types

module Mana_mode : sig
  type conversion =
    { activation_generic : int
    ; output : [ `All of Mana_symbol.t list | `One of Mana_symbol.t list ]
    }
  [@@deriving sexp, compare, equal]

  type t =
    | Produce_bundle of
        { symbols : Mana_symbol.t list
        ; choice : Mana_symbol.t list (** If nonempty, choose one in addition to [symbols]. *)
        ; life_cost : int
        ; self_damage : int
        ; sacrifice_self : bool
        ; remove_counters : (Counter_kind.t * int) option
        }
    | Convert of conversion
    | Produce_choice of
        { options : Mana_symbol.t list
        ; amount : int
        ; life_cost : int
        ; self_damage : int
        ; sacrifice_self : bool
        ; tap_self : bool
        }
    | Conditional of
        { options : Mana_symbol.t list
        ; spend : [ `Cost | `Scry of int | `Ineligible | `Spell of int * Card.Card_type.t list ]
        ; abilities : Ids.Card_instance_id.t list
        }
        (** Keep the cost being paid separate from inputs
            to other mana abilities, including chained Signets. *)
    | Produce_pair of
        { first : Card.Color.t
        ; second : Card.Color.t
        ; activation_generic : int
        ; tap_self : bool
        }
    | Filter_pair of
        { color_a : Card.Color.t
        ; color_b : Card.Color.t
        ; tap_self : bool
        }
    | Nontapping of
        { options : Mana_symbol.t list
        ; amount : int
        ; uses : int
        }
        (** One independent ability per source. Each of [uses] activations
            adds [amount] mana in any combination of [options]. *)
    | Tap_without_symbol of Mana_symbol.t
        (** Tap this permanent as a cost of a mana ability without {T}, e.g. Urza. *)
  [@@deriving sexp, compare, equal]
end

module Mana_source : sig
  type t =
    { source_id : Ids.Card_instance_id.t
    ; name : string
    ; modes : Mana_mode.t list
    }
  [@@deriving sexp, compare, equal]

  val simple_land : Ids.Card_instance_id.t -> name:string -> Card.Color.t list -> t
  val colorless_source : Ids.Card_instance_id.t -> name:string -> amount:int -> ?self_damage:int -> unit -> t
  val pain_source : Ids.Card_instance_id.t -> name:string -> Card.Color.t list -> t
  val treasure_source : Ids.Card_instance_id.t -> t
  val signet_source : Ids.Card_instance_id.t -> name:string -> Card.Color.t -> Card.Color.t -> t
  val filter_land_source : Ids.Card_instance_id.t -> name:string -> Card.Color.t -> Card.Color.t -> t
  val max_mana_output : t -> int
end

module Source_activation : sig
  type tap_cost = No_tap | Tap_symbol | Tap_and_remove of Counter_kind.t * int | Tap_without_symbol
  [@@deriving sexp, compare, equal]

  type t =
    { source_id : Ids.Card_instance_id.t
    ; produced : Mana_symbol.t list
    ; life_cost : int
    ; self_damage : int
    ; sacrifice_self : bool
    ; tap_cost : tap_cost
    ; scry_on_spend : int [@default 0] [@sexp_drop_default.equal]
    }
  [@@deriving sexp, compare, equal]
end

module Payment_plan : sig
  type t =
    { pool_spent : Mana_symbol.t list
    ; activations : Source_activation.t list
    ; delve_exile : Ids.Card_instance_id.t list
    ; improvise_tap : Ids.Card_instance_id.t list
    ; convoke_tap : Ids.Card_instance_id.t list
    ; life_paid : int
    ; self_damage_taken : int
    ; colors_spent : Card.Color.t list
    ; total_mana_spent : int
    ; leftover_to_pool : Mana_symbol.t list
    ; restricted_spent : (Mana_symbol.t * Card.Card_type.t list) list
        [@sexp.default []] [@sexp_drop_default.equal]
    ; restricted_leftover : (Mana_symbol.t * Card.Card_type.t list) list
        [@sexp.default []] [@sexp_drop_default.equal]
    }
  [@@deriving sexp, compare, equal]
end

(** Upper bound before choosing mana sources. A negative [damage_loss]
    represents a net gain from lifelink. *)
val max_mana_life_gain
  :  damage_loss:(Ids.Card_instance_id.t -> int -> int)
  -> Mana_source.t list
  -> int

type improvise_bound = [ `At_least of int | `At_most of int ]

(** [life_available] includes any [life_due] after activating mana abilities.
    [improvise_bound] constrains taps without fixing which artifacts pay. *)
val solve_payment
  :  pool:Mana_pool.t
  -> sources:Mana_source.t list
  -> cost:Cr_mana_cost.t
  -> ?restricted_pool:(Mana_symbol.t * Card.Card_type.t list) list
  -> ?x:int
  -> ?leave_open:Card.Color.t list
  -> ?life_available:int
  -> ?life_due:int
  -> ?improvise_bound:improvise_bound
  -> ?damage_loss:(Ids.Card_instance_id.t -> int -> int)
  -> ?as_any_color:bool
  -> ?krrik_active:bool
  -> ?delve_cards:Ids.Card_instance_id.t list
  -> ?improvise_artifacts:Ids.Card_instance_id.t list
  -> ?convoke_creatures:(Ids.Card_instance_id.t * Card.Color.t list) list
  -> unit
  -> Payment_plan.t option

val total_available_mana : pool:Mana_pool.t -> sources:Mana_source.t list -> int

val max_affordable_x
  :  pool:Mana_pool.t
  -> sources:Mana_source.t list
  -> cost:Cr_mana_cost.t
  -> ?restricted_pool:(Mana_symbol.t * Card.Card_type.t list) list
  -> ?reduction:int
  -> ?life_available:int
  -> ?life_due:int
  -> ?damage_loss:(Ids.Card_instance_id.t -> int -> int)
  -> ?as_any_color:bool
  -> ?krrik_active:bool
  -> ?delve_cards:Ids.Card_instance_id.t list
  -> ?improvise_artifacts:Ids.Card_instance_id.t list
  -> ?convoke_creatures:(Ids.Card_instance_id.t * Card.Color.t list) list
  -> unit
  -> int

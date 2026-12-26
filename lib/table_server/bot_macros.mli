(** Clean high-level tabletop macros and exact [Quadrille_core.Mana] auto-tapper
    for AI bot seats operating strictly on [Quadrille_table.View.t]. *)

open! Core
open Quadrille_table

module Mana_source : sig
  type t =
    { object_id : int
    ; card_name : string
    ; productions : (Quadrille_core.Mana.Production.t * int * bool) list
    ; is_land : bool
    ; is_creature : bool
    ; keep_priority : int
    }
  [@@deriving sexp_of, compare, equal]
end

module Attack_assignment : sig
  type t =
    { object_id : int
    ; card_name : string
    ; power : int
    ; toughness : int
    ; vigilance : bool
    ; defender_seat : Seat.t
    ; defender_name : string
    }
  [@@deriving sexp_of, compare, equal]
end

module Macro : sig
  type t =
    | Play_land of
        { object_id : int
        ; card_name : string
        }
    | Cast_from_hand of
        { object_id : int
        ; card_name : string
        ; from_command_zone : bool
        ; tap_ids : int list
        ; targets : Target.t list
        }
    | Declare_attack of
        { assignments : Attack_assignment.t list
        ; combat_summary : string
        }
    | Resolve_top
    | Pass_priority
    | Set_auto_pass of { mode : Auto_pass.t }
    | Table_talk of { message : string }
  [@@deriving sexp_of, compare, equal]

  val describe : t -> string
end

(** Active face helper for a [Visible_object.t] (returns [None] for face-down hidden objects). *)
val active_face_opt : View.Visible_object.t -> Card_face.t option

(** Infer all currently tappable mana sources on a player's battlefield (respecting
    tapped state, face-down state, and creature summoning sickness). *)
val infer_mana_sources
  :  battlefield:View.Visible_object.t list
  -> summoning_sick_ids:Int.Set.t
  -> Mana_source.t list

(** Compute a minimal list of battlefield object IDs to tap to pay [mana_cost] plus
    [extra_generic] (e.g. commander tax) using [Quadrille_core.Mana.Pool.can_pay],
    preserving flexible/multi-color sources whenever possible. *)
val solve_mana_payment
  :  battlefield:View.Visible_object.t list
  -> summoning_sick_ids:Int.Set.t
  -> mana_cost:string
  -> extra_generic:int
  -> int list option

(** Like [solve_mana_payment], but additionally requires the remaining untapped
    sources to still cover every color in [leave_open]. *)
val solve_mana_payment_with_reservation
  :  leave_open:Quadrille_core.Color.t list
  -> battlefield:View.Visible_object.t list
  -> summoning_sick_ids:Int.Set.t
  -> mana_cost:string
  -> extra_generic:int
  -> int list option

(** Format a concise human-readable combat math line for room chat. *)
val format_combat_summary : Attack_assignment.t list -> string

(** Lower a high-level tabletop macro into concrete [Quadrille_table.Command.t] commands. *)
val to_commands : seat:Seat.t -> Macro.t -> Command.t list

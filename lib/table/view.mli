(** Strict hidden-information view projection for [quadrille.table].

    Hidden information is unrepresentable in [View.t]:
    - Other players' hands and all libraries appear as counts only (never object IDs).
    - Face-down objects have [card = None] for everyone except their controller and
      explicitly revealed viewers.
    - Private library looks/searches reach only the owning seat and expose indices,
      never internal library object IDs. *)

open! Core
open Types

module Visible_object : sig
  type t =
    { id : int
    ; card : Card_ref.t option
    ; owner : Seat.t
    ; controller : Seat.t
    ; zone : Zone.t
    ; tapped : bool
    ; does_not_untap : bool
    ; face_down : bool
    ; active_face : int
    ; flipped : bool
    ; counters : Counter_map.t
    ; attached_to : int option
    ; note : string
    ; position : Position.t
    ; is_commander : bool
    ; revealed_to_all : bool
    ; revealed_to_seats : Seat.t list
    }
  [@@deriving sexp, compare, equal, yojson]
end

module Visible_stack_item : sig
  type t =
    { id : int
    ; controller : Seat.t
    ; kind : Stack_item_kind.t
    ; card : Card_ref.t option
    ; label : string
    ; targets : Target.t list
    }
  [@@deriving sexp, compare, equal, yojson]
end

module Library_peek_card : sig
  type t =
    { index : int
    ; card : Card_ref.t
    }
  [@@deriving sexp, compare, equal, yojson]
end

module Library_view : sig
  type t =
    { seat : Seat.t
    ; total_count : int
    ; is_full_search : bool
    ; cards : Library_peek_card.t list
    }
  [@@deriving sexp, compare, equal, yojson]
end

module Player_view : sig
  type t =
    { seat : Seat.t
    ; name : string
    ; life : int
    ; commander_damage : Commander_damage_entry.t list
    ; counters : Counter_map.t
    ; commander_casts : Commander_cast_entry.t list
    ; auto_pass : Auto_pass.t
    ; mulligan_count : int
    ; library_count : int
    ; hand_count : int
    ; hand : Visible_object.t list
    ; revealed_hand_cards : Card_ref.t list
    ; battlefield : Visible_object.t list
    ; graveyard : Visible_object.t list
    ; exile : Visible_object.t list
    ; command : Visible_object.t list
    }
  [@@deriving sexp, compare, equal, yojson]
end

type t =
  { viewer : Viewer.t
  ; turn_number : int
  ; active_player : Seat.t
  ; step : Step.t
  ; priority : Seat.t option
  ; passed_seats : Seat.t list
  ; can_reopen_priority : bool
  ; players : Player_view.t list
  ; stack : Visible_stack_item.t list
  ; arrows : Arrow.t list
  ; library_view : Library_view.t option
  ; castable_ids : int list
  ; alerts : string list
  }
[@@deriving sexp, compare, equal, yojson]

val for_viewer : State.t -> Viewer.t -> t

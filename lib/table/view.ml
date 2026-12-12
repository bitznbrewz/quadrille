open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Types

module Visible_object = struct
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

module Visible_stack_item = struct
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

module Library_peek_card = struct
  type t =
    { index : int
    ; card : Card_ref.t
    }
  [@@deriving sexp, compare, equal, yojson]
end

module Library_view = struct
  type t =
    { seat : Seat.t
    ; total_count : int
    ; is_full_search : bool
    ; cards : Library_peek_card.t list
    }
  [@@deriving sexp, compare, equal, yojson]
end

module Player_view = struct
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
  }
[@@deriving sexp, compare, equal, yojson]

let can_see_card_identity ~(viewer : Viewer.t) (obj : Table_object.t) =
  if not obj.face_down
  then true
  else (
    match viewer with
    | Viewer.Seat s when s = obj.controller -> true
    | _ -> Table_object.is_revealed_to obj viewer)
;;

let visible_object_of ~viewer (obj : Table_object.t) : Visible_object.t =
  let can_see = can_see_card_identity ~viewer obj in
  { id = obj.id
  ; card = if can_see then Some obj.card else None
  ; owner = obj.owner
  ; controller = obj.controller
  ; zone = obj.zone
  ; tapped = obj.tapped
  ; does_not_untap = obj.does_not_untap
  ; face_down = obj.face_down
  ; active_face = if can_see then obj.active_face else 0
  ; flipped = if can_see then obj.flipped else false
  ; counters = obj.counters
  ; attached_to = obj.attached_to
  ; note = obj.note
  ; position = obj.position
  ; is_commander = obj.is_commander
  ; revealed_to_all = obj.revealed_to_all
  ; revealed_to_seats = obj.revealed_to_seats
  }
;;

let project_player (state : State.t) ~(viewer : Viewer.t) (p : Player.t) : Player_view.t =
  let seat = p.seat in
  let lib = State.objects_in_zone state (Zone.Library seat) in
  let hand_objs = State.objects_in_zone state (Zone.Hand seat) in
  let is_owner =
    match viewer with
    | Viewer.Seat s -> s = seat
    | Viewer.Spectator -> false
  in
  let hand =
    if is_owner then List.map hand_objs ~f:(visible_object_of ~viewer) else []
  in
  let revealed_hand_cards =
    if is_owner
    then []
    else
      List.filter_map hand_objs ~f:(fun obj ->
        if Table_object.is_revealed_to obj viewer then Some obj.card else None)
  in
  let project_public zone =
    State.objects_in_zone state zone |> List.map ~f:(visible_object_of ~viewer)
  in
  { seat
  ; name = p.name
  ; life = p.life
  ; commander_damage = p.commander_damage
  ; counters = p.counters
  ; commander_casts = p.commander_casts
  ; auto_pass = p.auto_pass
  ; mulligan_count = p.mulligan_count
  ; library_count = List.length lib
  ; hand_count = List.length hand_objs
  ; hand
  ; revealed_hand_cards
  ; battlefield = project_public (Zone.Battlefield seat)
  ; graveyard = project_public (Zone.Graveyard seat)
  ; exile = project_public (Zone.Exile seat)
  ; command = project_public (Zone.Command seat)
  }
;;

let project_stack_item (state : State.t) ~(viewer : Viewer.t) (item : Stack_item.t)
  : Visible_stack_item.t
  =
  let card, label =
    match item.kind with
    | Stack_item_kind.Placeholder { label; _ } -> None, label
    | Stack_item_kind.Card obj_id ->
      (match State.find_object state obj_id with
       | None -> None, "Unknown spell"
       | Some obj ->
         if can_see_card_identity ~viewer obj
         then Some obj.card, Table_object.active_face_name obj
         else None, "Face-down spell")
  in
  { id = item.id
  ; controller = item.controller
  ; kind = item.kind
  ; card
  ; label
  ; targets = item.targets
  }
;;

let project_library_view (state : State.t) ~(viewer : Viewer.t) : Library_view.t option =
  match viewer with
  | Viewer.Spectator -> None
  | Viewer.Seat s ->
    (match List.find state.library_views ~f:(fun lv -> lv.seat = s) with
     | None -> None
     | Some spec ->
       let lib = State.objects_in_zone state (Zone.Library s) in
       let total_count = List.length lib in
       let slice, is_full_search =
         match spec.count with
         | None -> lib, true
         | Some n -> List.take lib (Int.min n total_count), false
       in
       let cards =
         List.mapi slice ~f:(fun index obj -> { Library_peek_card.index; card = obj.card })
       in
       Some { seat = s; total_count; is_full_search; cards })
;;

let for_viewer (state : State.t) (viewer : Viewer.t) : t =
  { viewer
  ; turn_number = state.turn_number
  ; active_player = state.active_player
  ; step = state.step
  ; priority = state.priority
  ; passed_seats = state.passed_seats
  ; can_reopen_priority =
      Option.is_some state.reopen_snapshot || not (List.is_empty state.passed_seats)
  ; players = List.map state.players ~f:(project_player state ~viewer)
  ; stack = List.map state.stack ~f:(project_stack_item state ~viewer)
  ; arrows = state.arrows
  ; library_view = project_library_view state ~viewer
  }
;;

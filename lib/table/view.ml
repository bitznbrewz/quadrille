open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Types

module Visible_object = struct
  type t =
    { id : int
    ; card_id : int option [@yojson.default None]
    ; card : Card_ref.t option
    ; owner : Seat.t
    ; controller : Seat.t
    ; zone : Zone.t
    ; tapped : bool
    ; prepared_spell : string option [@yojson.default None] [@sexp.default None]
    ; rules_status : Quadrille_core.Rules_view.object_status option [@yojson.default None] [@sexp.default None]
    ; does_not_untap : bool
    ; face_down : bool
    ; active_face : int
    ; flipped : bool
    ; counters : Counter_map.t
    ; attached_to : int option
    ; note : string
    ; position : Position.t
    ; z_index : int [@yojson.default 0]
    ; hand_index : int option [@yojson.default None]
    ; stack_count : int [@yojson.default 1]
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
    ; card_id : int option [@yojson.default None]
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
    ; emblems : string list [@default []] [@sexp.default []]
    ; rules_status : Quadrille_core.Rules_view.player_status option [@yojson.default None] [@sexp.default None]
    ; auto_pass : Auto_pass.t
    ; mulligan_count : int
    ; library_count : int
    ; revealed_library_top : Card_ref.t option [@yojson.default None]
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

module Card_ref_map = Map.Make (Card_ref)

module Card_catalog = struct
  type t =
    { mutable by_card : int Card_ref_map.t
    ; by_id : Card_ref.t Int.Table.t
    ; mutable next_id : int
    }

  let create () =
    { by_card = Card_ref_map.empty
    ; by_id = Int.Table.create ()
    ; next_id = 1
    }
  ;;

  let intern t (card : Card_ref.t) =
    match Map.find t.by_card card with
    | Some id -> id
    | None ->
      let id = t.next_id in
      t.next_id <- id + 1;
      t.by_card <- Map.set t.by_card ~key:card ~data:id;
      Hashtbl.set t.by_id ~key:id ~data:card;
      id
  ;;

  let find t id = Hashtbl.find t.by_id id
  let size t = Hashtbl.length t.by_id
end

let can_see_card_identity ~(viewer : Viewer.t) (obj : Table_object.t) =
  if not obj.face_down
  then true
  else (
    match viewer with
    | Viewer.Seat s when s = obj.controller -> true
    | _ -> Table_object.is_revealed_to obj viewer)
;;

let visible_object_of
  ~intern_only
  ~record_card
  ~viewer
  (obj : Table_object.t)
  : Visible_object.t
  =
  let can_see = can_see_card_identity ~viewer obj in
  let card_id, card =
    if can_see
    then (
      let cid = record_card obj.card in
      Some cid, if intern_only then None else Some obj.card)
    else None, None
  in
  { id = obj.id
  ; card_id
  ; card
  ; owner = obj.owner
  ; controller = obj.controller
  ; zone = obj.zone
  ; tapped = obj.tapped
  ; prepared_spell = None
  ; rules_status = None
  ; does_not_untap = obj.does_not_untap
  ; face_down = obj.face_down
  ; active_face = if can_see then obj.active_face else 0
  ; flipped = if can_see then obj.flipped else false
  ; counters = obj.counters
  ; attached_to = obj.attached_to
  ; note = obj.note
  ; position = obj.position
  ; z_index = obj.z_index
  ; hand_index = obj.hand_index
  ; stack_count = obj.stack_count
  ; is_commander = obj.is_commander
  ; revealed_to_all = obj.revealed_to_all
  ; revealed_to_seats = obj.revealed_to_seats
  }
;;

let project_player
  ~intern_only
  ~record_card
  (state : State.t)
  ~(viewer : Viewer.t)
  (p : Player.t)
  : Player_view.t
  =
  let seat = p.seat in
  let lib = State.objects_in_zone state (Zone.Library seat) in
  let hand_objs = State.objects_in_zone state (Zone.Hand seat) in
  let is_owner =
    match viewer with
    | Viewer.Seat s -> s = seat
    | Viewer.Spectator -> false
  in
  let hand =
    if is_owner
    then List.map hand_objs ~f:(visible_object_of ~intern_only ~record_card ~viewer)
    else []
  in
  let revealed_hand_cards =
    if is_owner
    then []
    else
      List.filter_map hand_objs ~f:(fun obj ->
        if Table_object.is_revealed_to obj viewer then Some obj.card else None)
  in
  let project_public zone =
    State.objects_in_zone state zone
    |> List.map ~f:(visible_object_of ~intern_only ~record_card ~viewer)
  in
  { seat
  ; name = p.name
  ; life = p.life
  ; commander_damage = p.commander_damage
  ; counters = p.counters
  ; commander_casts = p.commander_casts
  ; emblems = []
  ; rules_status = None
  ; auto_pass = p.auto_pass
  ; mulligan_count = p.mulligan_count
  ; library_count = List.length lib
  ; revealed_library_top = None
  ; hand_count = List.length hand_objs
  ; hand
  ; revealed_hand_cards
  ; battlefield = project_public (Zone.Battlefield seat)
  ; graveyard = project_public (Zone.Graveyard seat)
  ; exile = project_public (Zone.Exile seat)
  ; command = project_public (Zone.Command seat)
  }
;;

let project_stack_item
  ~intern_only
  ~record_card
  (state : State.t)
  ~(viewer : Viewer.t)
  (item : Stack_item.t)
  : Visible_stack_item.t
  =
  let card_id, card, label =
    match item.kind with
    | Stack_item_kind.Placeholder { label; _ } -> None, None, label
    | Stack_item_kind.Card obj_id ->
      (match State.find_object state obj_id with
       | None -> None, None, "Unknown spell"
       | Some obj ->
         if can_see_card_identity ~viewer obj
         then (
           let cid = record_card obj.card in
           ( Some cid
           , (if intern_only then None else Some obj.card)
           , Table_object.active_face_name obj ))
         else None, None, "Face-down spell")
  in
  { id = item.id
  ; controller = item.controller
  ; kind = item.kind
  ; card_id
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

(* M4 soft assistance: infer untapped mana sources on a player's battlefield using
   Quadrille_core.Mana.Pool and highlight castable spells in that player's hand/command zone.
   Hint-only: never blocks casting and only inspects the viewer's own hand. *)
let infer_mana_productions (obj : Table_object.t)
  : (Quadrille_core.Mana.Production.t * int * bool) list
  =
  if obj.tapped || obj.face_down
  then []
  else (
    let module Color = Quadrille_core.Color in
    let module Prod = Quadrille_core.Mana.Production in
    let face =
      List.nth obj.card.faces obj.active_face
      |> Option.value
           ~default:
             { Card_face.name = obj.card.name
             ; image_uri = None
             ; image_uri_small = None
             ; image_uri_large = None
             ; art_crop_uri = None
             ; type_line = obj.card.type_line
             ; mana_cost = obj.card.mana_cost
             ; oracle_text = obj.card.oracle_text
             ; power = obj.card.power
             ; toughness = obj.card.toughness
             ; loyalty = obj.card.loyalty
             }
    in
    let tl = String.lowercase face.type_line in
    let oracle = String.lowercase face.oracle_text in
    let is_snow = String.is_substring tl ~substring:"snow" in
    let basic_colors =
      [ "plains", Color.White
      ; "island", Color.Blue
      ; "swamp", Color.Black
      ; "mountain", Color.Red
      ; "forest", Color.Green
      ]
      |> List.filter_map ~f:(fun (sub, c) ->
        if String.is_substring tl ~substring:sub then Some c else None)
    in
    let has_any_color =
      String.is_substring oracle ~substring:"any color"
      || String.is_substring oracle ~substring:"any one color"
      || String.is_substring oracle ~substring:"color in your commander"
    in
    let has_add =
      String.is_substring oracle ~substring:"add "
      && (String.is_substring oracle ~substring:"{t}"
          || String.is_substring oracle ~substring:"sacrifice"
          || obj.card.is_land)
    in
    if not (List.is_empty basic_colors)
    then (
      match basic_colors with
      | [ c ] -> [ Prod.Fixed c, 1, is_snow ]
      | cs -> [ Prod.Choice cs, 1, is_snow ])
    else if has_any_color && (obj.card.is_land || has_add)
    then [ Prod.Any_color, 1, is_snow ]
    else if has_add
    then (
      let double_colorless = String.is_substring oracle ~substring:"add {c}{c}" in
      let single_colorless = String.is_substring oracle ~substring:"add {c}" in
      let color_syms =
        [ "{w}", Color.White
        ; "{u}", Color.Blue
        ; "{b}", Color.Black
        ; "{r}", Color.Red
        ; "{g}", Color.Green
        ]
        |> List.filter_map ~f:(fun (sym, c) ->
          if String.is_substring oracle ~substring:("add " ^ sym)
             || String.is_substring oracle ~substring:("or " ^ sym)
          then Some c
          else None)
      in
      if double_colorless
      then [ Prod.Colorless, 2, is_snow ]
      else (
        match color_syms with
        | [] -> if single_colorless then [ Prod.Colorless, 1, is_snow ] else []
        | [ c ] -> [ Prod.Fixed c, 1, is_snow ]
        | cs -> [ Prod.Choice cs, 1, is_snow ]))
    else [])
;;

let compute_castable_ids (state : State.t) ~(viewer : Viewer.t) : int list =
  match viewer with
  | Viewer.Spectator -> []
  | Viewer.Seat seat ->
    let bf = State.objects_in_zone state (Zone.Battlefield seat) in
    let pool =
      List.fold bf ~init:Quadrille_core.Mana.Pool.empty ~f:(fun acc obj ->
        List.fold (infer_mana_productions obj) ~init:acc ~f:(fun p (prod, amount, snow) ->
          Quadrille_core.Mana.Pool.add ~amount ~snow prod p))
    in
    let player_opt = State.find_player state seat in
    let commander_tax_for card_name =
      match player_opt with
      | None -> 0
      | Some p ->
        List.find p.commander_casts ~f:(fun c -> String.equal c.commander_name card_name)
        |> Option.value_map ~default:0 ~f:(fun c -> c.count * 2)
    in
    let is_castable ~extra_generic (obj : Table_object.t) =
      let face =
        List.nth obj.card.faces obj.active_face
        |> Option.value
             ~default:
               { Card_face.name = obj.card.name
               ; image_uri = None
               ; image_uri_small = None
               ; image_uri_large = None
               ; art_crop_uri = None
               ; type_line = obj.card.type_line
               ; mana_cost = obj.card.mana_cost
               ; oracle_text = obj.card.oracle_text
               ; power = obj.card.power
               ; toughness = obj.card.toughness
               ; loyalty = obj.card.loyalty
               }
      in
      let cost_str = String.strip face.mana_cost in
      if obj.card.is_land || String.is_empty cost_str
      then false
      else (
        match Quadrille_core.Mana.Cost.of_string cost_str with
        | Error _ -> false
        | Ok base_cost ->
          let cost =
            if extra_generic > 0
            then Quadrille_core.Mana.Cost.add_generic base_cost extra_generic
            else base_cost
          in
          Quadrille_core.Mana.Pool.can_pay pool cost)
    in
    let hand_castable =
      State.objects_in_zone state (Zone.Hand seat)
      |> List.filter_map ~f:(fun obj ->
        if is_castable ~extra_generic:0 obj then Some obj.id else None)
    in
    let cmd_castable =
      State.objects_in_zone state (Zone.Command seat)
      |> List.filter_map ~f:(fun obj ->
        let tax = if obj.is_commander then commander_tax_for obj.card.name else 0 in
        if is_castable ~extra_generic:tax obj then Some obj.id else None)
    in
    hand_castable @ cmd_castable
;;

let compute_alerts (state : State.t) : string list =
  List.concat_map state.players ~f:(fun p ->
    let life_alerts =
      if p.life <= 0
      then [ sprintf "%s is at %d life." p.name p.life ]
      else []
    in
    let cmdr_alerts =
      List.filter_map p.commander_damage ~f:(fun entry ->
        if entry.damage >= 21
        then
          Some
            (sprintf
               "%s has taken %d commander damage from %s (21+)."
               p.name
               entry.damage
               entry.commander_name)
        else None)
    in
    let poison = Counter_map.get p.counters "poison" in
    let poison_alerts =
      if poison >= 10
      then [ sprintf "%s has %d poison counters (10+)." p.name poison ]
      else []
    in
    life_alerts @ cmdr_alerts @ poison_alerts)
;;

let project_view ~intern_only ~catalog (state : State.t) (viewer : Viewer.t)
  : t * Card_catalog_entry.t list
  =
  let seen = Int.Table.create () in
  let record_card card =
    let cid = Card_catalog.intern catalog card in
    Hashtbl.set seen ~key:cid ~data:card;
    cid
  in
  let view =
    { viewer
    ; turn_number = state.turn_number
    ; active_player = state.active_player
    ; step = state.step
    ; priority = state.priority
    ; passed_seats = state.passed_seats
    ; can_reopen_priority =
        Option.is_some state.reopen_snapshot || not (List.is_empty state.passed_seats)
    ; players =
        List.map state.players ~f:(project_player ~intern_only ~record_card state ~viewer)
    ; stack =
        List.map state.stack ~f:(project_stack_item ~intern_only ~record_card state ~viewer)
    ; arrows = state.arrows
    ; library_view = project_library_view state ~viewer
    ; castable_ids = compute_castable_ids state ~viewer
    ; alerts = compute_alerts state
    }
  in
  let catalog_entries =
    Hashtbl.to_alist seen
    |> List.sort ~compare:(fun (id1, _) (id2, _) -> Int.compare id1 id2)
    |> List.map ~f:(fun (card_id, card) -> { Card_catalog_entry.card_id; card })
  in
  view, catalog_entries
;;

let for_viewer_interned ~catalog (state : State.t) (viewer : Viewer.t) =
  project_view ~intern_only:true ~catalog state viewer
;;

let for_viewer (state : State.t) (viewer : Viewer.t) : t =
  let catalog = Card_catalog.create () in
  let view, _entries = project_view ~intern_only:false ~catalog state viewer in
  view
;;

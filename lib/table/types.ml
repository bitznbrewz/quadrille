open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives

module Seat = struct
  type t = int [@@deriving sexp_of, compare, equal, yojson]

  let min_seats = 2
  let max_seats = 6
  let to_string t = sprintf "Seat %d" (t + 1)
end

module Viewer = struct
  type t =
    | Seat of Seat.t
    | Spectator
  [@@deriving sexp_of, compare, equal, yojson]
end

module Counter_map = struct
  type t = int String.Map.t [@@deriving sexp_of, compare, equal]

  let empty = String.Map.empty
  let get t key = Map.find t key |> Option.value ~default:0

  let set t ~key ~data =
    let key = String.strip key in
    if String.is_empty key
    then t
    else if data <= 0
    then Map.remove t key
    else Map.set t ~key ~data
  ;;

  let adjust t ~key ~delta = set t ~key ~data:(get t key + delta)
  let to_alist t = Map.to_alist t
  let of_alist_exn alist = String.Map.of_alist_exn alist
  let is_empty = Map.is_empty

  let yojson_of_t t =
    `Assoc (Map.to_alist t |> List.map ~f:(fun (k, v) -> k, `Int v))
  ;;

  let t_of_yojson = function
    | `Assoc fields ->
      List.fold fields ~init:empty ~f:(fun acc (k, v) ->
        match v with
        | `Int n -> set acc ~key:k ~data:n
        | _ -> failwith ("Counter_map.t_of_yojson: expected int for key " ^ k))
    | _ -> failwith "Counter_map.t_of_yojson: expected JSON object"
  ;;
end

module Position = struct
  type t =
    { x : float
    ; y : float
    }
  [@@deriving sexp_of, compare, equal, yojson]

  let origin = { x = 0.0; y = 0.0 }
  let min_x = 0.0
  let max_x = 11.2
  let min_y = 0.0
  let max_y = 3.4

  let clamp t =
    { x = Float.clamp_exn t.x ~min:min_x ~max:max_x
    ; y = Float.clamp_exn t.y ~min:min_y ~max:max_y
    }
  ;;
end

module Card_face = struct
  type t =
    { name : string
    ; image_uri : string option
    ; image_uri_small : string option [@yojson.default None]
    ; image_uri_large : string option [@yojson.default None]
    ; art_crop_uri : string option
    ; type_line : string
    ; mana_cost : string
    ; oracle_text : string
    ; power : string option
    ; toughness : string option
    ; loyalty : string option
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Card_ref = struct
  type t =
    { name : string
    ; scryfall_id : string option
    ; faces : Card_face.t list
    ; type_line : string
    ; mana_cost : string
    ; oracle_text : string
    ; power : string option
    ; toughness : string option
    ; loyalty : string option
    ; cmc : int
    ; is_land : bool
    ; is_permanent : bool
    ; is_token : bool
    ; layout : string
    }
  [@@deriving sexp_of, compare, equal, yojson]

  let infer_is_land type_line =
    String.is_substring (String.lowercase type_line) ~substring:"land"
  ;;

  let infer_is_permanent type_line =
    let lower = String.lowercase type_line in
    if String.is_empty (String.strip lower)
    then true
    else
      not
        (String.is_substring lower ~substring:"instant"
         || String.is_substring lower ~substring:"sorcery")
  ;;

  let simple
    ?scryfall_id
    ?image_uri
    ?image_uri_small
    ?image_uri_large
    ?art_crop_uri
    ?(type_line = "")
    ?(mana_cost = "")
    ?(oracle_text = "")
    ?power
    ?toughness
    ?loyalty
    ?(cmc = 0)
    ?is_land
    ?is_permanent
    ?(is_token = false)
    ?(layout = "normal")
    name
    =
    let is_land = Option.value is_land ~default:(infer_is_land type_line) in
    let is_permanent =
      Option.value is_permanent ~default:(infer_is_permanent type_line)
    in
    let face : Card_face.t =
      { name
      ; image_uri
      ; image_uri_small
      ; image_uri_large
      ; art_crop_uri
      ; type_line
      ; mana_cost
      ; oracle_text
      ; power
      ; toughness
      ; loyalty
      }
    in
    { name
    ; scryfall_id
    ; faces = [ face ]
    ; type_line
    ; mana_cost
    ; oracle_text
    ; power
    ; toughness
    ; loyalty
    ; cmc
    ; is_land
    ; is_permanent
    ; is_token
    ; layout
    }
  ;;

  let token
    ~name
    ?(type_line = "Token Creature")
    ?(oracle_text = "")
    ?power
    ?toughness
    ?image_uri
    ()
    =
    simple
      ~type_line
      ~oracle_text
      ?power
      ?toughness
      ?image_uri
      ~is_token:true
      ~is_permanent:true
      name
  ;;
end

module Card_catalog_entry = struct
  type t =
    { card_id : int
    ; card : Card_ref.t
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Zone = struct
  type t =
    | Library of Seat.t
    | Hand of Seat.t
    | Battlefield of Seat.t
    | Graveyard of Seat.t
    | Exile of Seat.t
    | Command of Seat.t
    | Stack
  [@@deriving sexp_of, compare, equal, yojson]

  let is_hidden = function
    | Library _ | Hand _ -> true
    | Battlefield _ | Graveyard _ | Exile _ | Command _ | Stack -> false
  ;;

  let owner_opt = function
    | Library s | Hand s | Battlefield s | Graveyard s | Exile s | Command s -> Some s
    | Stack -> None
  ;;

  let to_string = function
    | Library _ -> "library"
    | Hand _ -> "hand"
    | Battlefield _ -> "battlefield"
    | Graveyard _ -> "graveyard"
    | Exile _ -> "exile"
    | Command _ -> "command zone"
    | Stack -> "stack"
  ;;
end

module Zone_destination = struct
  type t =
    | Library_top of Seat.t
    | Library_bottom of Seat.t
    | Library_index of
        { seat : Seat.t
        ; index : int
        }
    | Hand of Seat.t
    | Battlefield of
        { seat : Seat.t
        ; position : Position.t option
        }
    | Graveyard of Seat.t
    | Exile of Seat.t
    | Command of Seat.t
    | Stack
  [@@deriving sexp_of, compare, equal, yojson]

  let to_zone = function
    | Library_top s | Library_bottom s | Library_index { seat = s; _ } -> Zone.Library s
    | Hand s -> Zone.Hand s
    | Battlefield { seat = s; _ } -> Zone.Battlefield s
    | Graveyard s -> Zone.Graveyard s
    | Exile s -> Zone.Exile s
    | Command s -> Zone.Command s
    | Stack -> Zone.Stack
  ;;
end

module Target = struct
  type t =
    | Object of int
    | Player of Seat.t
    | Stack_item of int
  [@@deriving sexp_of, compare, equal, yojson]
end

module Arrow_source = struct
  type t =
    | Stack_item of int
    | Object of int
  [@@deriving sexp_of, compare, equal, yojson]
end

module Arrow = struct
  type t =
    { source : Arrow_source.t
    ; target : Target.t
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Reveal_audience = struct
  type t =
    | Everyone
    | Seats of Seat.t list
  [@@deriving sexp_of, compare, equal, yojson]

  let includes t viewer =
    match t with
    | Everyone -> true
    | Seats seats ->
      (match viewer with
       | Viewer.Spectator -> false
       | Viewer.Seat s -> List.mem seats s ~equal:Int.equal)
  ;;
end

module Auto_pass = struct
  type t =
    | Off
    | Until_stack_changes
    | Until_end_of_turn
    | Until_my_next_turn
  [@@deriving sexp_of, compare, equal, yojson]

  let to_string = function
    | Off -> "Off"
    | Until_stack_changes -> "Until stack changes"
    | Until_end_of_turn -> "Until end of turn"
    | Until_my_next_turn -> "Until my next turn"
  ;;
end

module Step = struct
  type t =
    | Untap
    | Upkeep
    | Draw
    | First_main
    | Beginning_of_combat
    | Declare_attackers
    | Declare_blockers
    | Combat_damage
    | End_of_combat
    | Second_main
    | End_step
    | Cleanup
  [@@deriving sexp_of, compare, equal, enumerate, yojson]

  let next = function
    | Untap -> Upkeep, `Same_turn
    | Upkeep -> Draw, `Same_turn
    | Draw -> First_main, `Same_turn
    | First_main -> Beginning_of_combat, `Same_turn
    | Beginning_of_combat -> Declare_attackers, `Same_turn
    | Declare_attackers -> Declare_blockers, `Same_turn
    | Declare_blockers -> Combat_damage, `Same_turn
    | Combat_damage -> End_of_combat, `Same_turn
    | End_of_combat -> Second_main, `Same_turn
    | Second_main -> End_step, `Same_turn
    | End_step -> Cleanup, `Same_turn
    | Cleanup -> Untap, `New_turn
  ;;

  let has_priority = function
    | Untap | Cleanup -> false
    | Upkeep
    | Draw
    | First_main
    | Beginning_of_combat
    | Declare_attackers
    | Declare_blockers
    | Combat_damage
    | End_of_combat
    | Second_main
    | End_step -> true
  ;;

  let to_string = function
    | Untap -> "Untap"
    | Upkeep -> "Upkeep"
    | Draw -> "Draw"
    | First_main -> "Main 1"
    | Beginning_of_combat -> "Begin Combat"
    | Declare_attackers -> "Attackers"
    | Declare_blockers -> "Blockers"
    | Combat_damage -> "Damage"
    | End_of_combat -> "End Combat"
    | Second_main -> "Main 2"
    | End_step -> "End Step"
    | Cleanup -> "Cleanup"
  ;;
end

module Table_object = struct
  type t =
    { id : int
    ; card : Card_ref.t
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
    ; z_index : int [@yojson.default 0]
    ; hand_index : int option [@yojson.default None]
    ; stack_count : int [@yojson.default 1]
    ; is_commander : bool
    ; revealed_to_all : bool
    ; revealed_to_seats : Seat.t list
    }
  [@@deriving sexp_of, compare, equal, yojson]

  let is_revealed_to t viewer =
    if t.revealed_to_all
    then true
    else (
      match viewer with
      | Viewer.Spectator -> false
      | Viewer.Seat s -> List.mem t.revealed_to_seats s ~equal:Int.equal)
  ;;

  let active_face_name t =
    match List.nth t.card.faces t.active_face with
    | Some face -> face.name
    | None -> t.card.name
  ;;
end

module Stack_item_kind = struct
  type t =
    | Card of int
    | Placeholder of
        { label : string
        ; source_object_id : int option
        }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Stack_item = struct
  type t =
    { id : int
    ; controller : Seat.t
    ; kind : Stack_item_kind.t
    ; targets : Target.t list
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Commander_damage_entry = struct
  type t =
    { from_seat : Seat.t
    ; commander_name : string
    ; damage : int
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Commander_cast_entry = struct
  type t =
    { commander_name : string
    ; count : int
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Player = struct
  type t =
    { seat : Seat.t
    ; name : string
    ; life : int
    ; commander_damage : Commander_damage_entry.t list
    ; counters : Counter_map.t
    ; commander_casts : Commander_cast_entry.t list
    ; auto_pass : Auto_pass.t
    ; mulligan_count : int
    }
  [@@deriving sexp_of, compare, equal, yojson]

  let create ~seat ~name =
    { seat
    ; name
    ; life = 40
    ; commander_damage = []
    ; counters = Counter_map.empty
    ; commander_casts = []
    ; auto_pass = Auto_pass.Off
    ; mulligan_count = 0
    }
  ;;
end

module Library_view_spec = struct
  type t =
    { seat : Seat.t
    ; count : int option
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Log_kind = struct
  type t =
    | Action
    | Chat
    | Turn
    | Undo
    | System
  [@@deriving sexp_of, compare, equal, yojson]
end

module Visible_log_entry = struct
  type t =
    { id : int
    ; actor : Seat.t option
    ; kind : Log_kind.t
    ; text : string
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Log_entry = struct
  type t =
    { id : int
    ; actor : Seat.t option
    ; kind : Log_kind.t
    ; public_text : string
    ; private_texts : (Seat.t * string) list
    ; revealed_hidden_info_to : Seat.t list
    }
  [@@deriving sexp_of, compare, equal, yojson]

  let make
    ~id
    ?actor
    ~kind
    ?(private_texts = [])
    ?(revealed_hidden_info_to = [])
    public_text
    =
    { id; actor; kind; public_text; private_texts; revealed_hidden_info_to }
  ;;

  let for_viewer t viewer : Visible_log_entry.t =
    let text =
      match viewer with
      | Viewer.Spectator -> t.public_text
      | Viewer.Seat s ->
        (match List.Assoc.find t.private_texts ~equal:Int.equal s with
         | Some priv -> priv
         | None -> t.public_text)
    in
    { id = t.id; actor = t.actor; kind = t.kind; text }
  ;;
end

module Table_event = struct
  type t =
    | Moved of
        { object_id : int option
        ; old_object_id : int option
        ; from_zone : Zone.t
        ; to_zone : Zone.t
        ; seat : Seat.t
        }
    | Tapped of
        { object_id : int
        ; tapped : bool
        ; seat : Seat.t
        }
    | Life_changed of
        { seat : Seat.t
        ; delta : int
        ; new_life : int
        }
    | Spell_cast of
        { stack_item_id : int
        ; object_id : int option
        ; seat : Seat.t
        ; label : string
        ; targets : Target.t list
        }
    | Stack_resolved of
        { stack_item_id : int
        ; label : string
        }
    | Stack_countered of
        { stack_item_id : int
        ; label : string
        }
    | Turn_changed of
        { turn_number : int
        ; active_player : Seat.t
        ; step : Step.t
        }
    | Priority_changed of { priority : Seat.t option }
    | Token_created of
        { object_ids : int list
        ; seat : Seat.t
        ; name : string
        ; count : int
        }
    | Counter_changed of
        { object_id : int
        ; counter : string
        ; delta : int
        ; new_value : int
        }
    | Attackers_declared of
        { seat : Seat.t
        ; attacker_ids : int list
        ; target_seat : Seat.t
        }
    | Arrow_added of { arrow : Arrow.t }
    | Chat_posted of
        { seat : Seat.t
        ; message : string
        }
  [@@deriving sexp_of, compare, equal, yojson]

  let zone_id_visible_to (zone : Zone.t) (viewer : Viewer.t) =
    match zone with
    | Zone.Library _ -> false
    | Zone.Hand owner ->
      (match viewer with
       | Viewer.Seat s -> s = owner
       | Viewer.Spectator -> false)
    | Zone.Battlefield _
    | Zone.Graveyard _
    | Zone.Exile _
    | Zone.Command _
    | Zone.Stack -> true
  ;;

  let for_viewer t viewer =
    match t with
    | Moved m ->
      Moved
        { m with
          object_id =
            if zone_id_visible_to m.to_zone viewer then m.object_id else None
        ; old_object_id =
            if zone_id_visible_to m.from_zone viewer then m.old_object_id else None
        }
    | other -> other
  ;;
end

module Command = struct
  type t =
    | Load_deck of
        { commanders : Card_ref.t list
        ; mainboard : Card_ref.t list
        ; shuffle_and_draw_opening : bool
        }
    | Move_object of
        { object_id : int
        ; destination : Zone_destination.t
        ; face_down : bool option
        }
    | Move_from_library of
        { seat : Seat.t
        ; index : int
        ; destination : Zone_destination.t
        ; face_down : bool option
        }
    | Reorder_library_top of
        { seat : Seat.t
        ; new_order : int list
        }
    | Move_position of
        { object_id : int
        ; position : Position.t
        }
    | Move_positions of { moves : (int * Position.t) list }
    | Bring_to_front of { object_id : int }
    | Reorder_hand of { order : int list }
    | Set_stack_count of
        { object_id : int
        ; count : int
        }
    | Declare_attackers of
        { attacker_ids : int list
        ; target_seat : Seat.t
        }
    | Draw of
        { seat : Seat.t
        ; count : int
        }
    | Shuffle of { seat : Seat.t }
    | Mill of
        { seat : Seat.t
        ; count : int
        }
    | Look_top_library of { count : int }
    | Search_library
    | Close_library_view
    | Reveal_objects of
        { object_ids : int list
        ; audience : Reveal_audience.t
        }
    | Reveal_hand of { audience : Reveal_audience.t }
    | Hide_reveal of { object_id : int }
    | Tap of { object_id : int }
    | Untap of { object_id : int }
    | Untap_all of { seat : Seat.t }
    | Set_does_not_untap of
        { object_id : int
        ; does_not_untap : bool
        }
    | Set_object_counter of
        { object_id : int
        ; counter : string
        ; value : int
        }
    | Adjust_object_counter of
        { object_id : int
        ; counter : string
        ; delta : int
        }
    | Set_player_counter of
        { seat : Seat.t
        ; counter : string
        ; value : int
        }
    | Adjust_player_counter of
        { seat : Seat.t
        ; counter : string
        ; delta : int
        }
    | Set_life of
        { seat : Seat.t
        ; life : int
        }
    | Adjust_life of
        { seat : Seat.t
        ; delta : int
        }
    | Adjust_commander_damage of
        { target_seat : Seat.t
        ; source_seat : Seat.t
        ; commander_name : string
        ; delta : int
        ; also_adjust_life : bool
        }
    | Adjust_commander_casts of
        { seat : Seat.t
        ; commander_name : string
        ; delta : int
        }
    | Create_token of
        { card : Card_ref.t
        ; count : int
        ; position : Position.t option
        }
    | Copy_object of
        { object_id : int
        ; position : Position.t option
        }
    | Remove_token of { object_id : int }
    | Attach of
        { object_id : int
        ; target_object_id : int
        }
    | Detach of { object_id : int }
    | Set_face_down of
        { object_id : int
        ; face_down : bool
        }
    | Transform of { object_id : int }
    | Flip of { object_id : int }
    | Change_controller of
        { object_id : int
        ; new_controller : Seat.t
        }
    | Set_note of
        { object_id : int
        ; note : string
        }
    | Cast of
        { object_id : int
        ; targets : Target.t list
        }
    | Add_stack_placeholder of
        { label : string
        ; source_object_id : int option
        ; targets : Target.t list
        }
    | Add_target_arrow of
        { source : Arrow_source.t
        ; target : Target.t
        }
    | Remove_target_arrow of
        { source : Arrow_source.t
        ; target : Target.t
        }
    | Clear_arrows
    | Pass_priority
    | Reopen_priority
    | Set_auto_pass of { mode : Auto_pass.t }
    | Resolve_top_of_stack
    | Counter_stack_item of { stack_item_id : int }
    | Next_step
    | Set_step of { step : Step.t }
    | End_turn
    | Mulligan of { free : bool }
    | Roll_die of { sides : int }
    | Flip_coin
    | Chat of { message : string }
    | Undo
  [@@deriving sexp_of, compare, equal, yojson]

  let short_description = function
    | Load_deck _ -> "load deck"
    | Move_object _ -> "move card"
    | Move_from_library _ -> "move card from library"
    | Reorder_library_top _ -> "reorder top of library"
    | Move_position _ -> "reposition card"
    | Move_positions _ -> "reposition cards"
    | Bring_to_front _ -> "bring card to front"
    | Reorder_hand _ -> "reorder hand"
    | Set_stack_count _ -> "set stack count"
    | Declare_attackers _ -> "declare attackers"
    | Draw { count; _ } -> sprintf "draw %d" count
    | Shuffle _ -> "shuffle library"
    | Mill { count; _ } -> sprintf "mill %d" count
    | Look_top_library { count } -> sprintf "look at top %d of library" count
    | Search_library -> "search library"
    | Close_library_view -> "close library view"
    | Reveal_objects _ -> "reveal card(s)"
    | Reveal_hand _ -> "reveal hand"
    | Hide_reveal _ -> "hide revealed card"
    | Tap _ -> "tap"
    | Untap _ -> "untap"
    | Untap_all _ -> "untap all"
    | Set_does_not_untap _ -> "toggle does-not-untap"
    | Set_object_counter _ | Adjust_object_counter _ -> "adjust card counter"
    | Set_player_counter _ | Adjust_player_counter _ -> "adjust player counter"
    | Set_life _ | Adjust_life _ -> "change life"
    | Adjust_commander_damage _ -> "record commander damage"
    | Adjust_commander_casts _ -> "adjust commander casts"
    | Create_token _ -> "create token"
    | Copy_object _ -> "copy object"
    | Remove_token _ -> "remove token"
    | Attach _ -> "attach"
    | Detach _ -> "detach"
    | Set_face_down _ -> "flip face-down/up"
    | Transform _ -> "transform"
    | Flip _ -> "flip"
    | Change_controller _ -> "change controller"
    | Set_note _ -> "edit note"
    | Cast _ -> "cast spell"
    | Add_stack_placeholder { label; _ } -> sprintf "add '%s' to stack" label
    | Add_target_arrow _ -> "add target arrow"
    | Remove_target_arrow _ -> "remove target arrow"
    | Clear_arrows -> "clear arrows"
    | Pass_priority -> "pass priority"
    | Reopen_priority -> "reopen priority"
    | Set_auto_pass { mode } -> sprintf "auto-pass (%s)" (Auto_pass.to_string mode)
    | Resolve_top_of_stack -> "resolve top of stack"
    | Counter_stack_item _ -> "counter stack item"
    | Next_step -> "next step"
    | Set_step { step } -> sprintf "set step (%s)" (Step.to_string step)
    | End_turn -> "end turn"
    | Mulligan _ -> "mulligan"
    | Roll_die { sides } -> sprintf "roll d%d" sides
    | Flip_coin -> "flip coin"
    | Chat _ -> "chat"
    | Undo -> "undo"
  ;;
end

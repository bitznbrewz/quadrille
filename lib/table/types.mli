(** Domain types for [quadrille.table] — pure, immutable, JSON/Sexp serializable. *)

open! Core

module Seat : sig
  type t = int [@@deriving sexp_of, compare, equal, yojson]

  val min_seats : int
  val max_seats : int
  val to_string : t -> string
end

module Viewer : sig
  type t =
    | Seat of Seat.t
    | Spectator
  [@@deriving sexp_of, compare, equal, yojson]
end

module Counter_map : sig
  type t [@@deriving sexp_of, compare, equal, yojson]

  val empty : t
  val get : t -> string -> int
  val set : t -> key:string -> data:int -> t
  val adjust : t -> key:string -> delta:int -> t
  val to_alist : t -> (string * int) list
  val of_alist_exn : (string * int) list -> t
  val is_empty : t -> bool
end

module Position : sig
  (** Logical board coordinates in card units: [x] in [0.0..12.0], [y] in [0.0..4.0]. *)
  type t =
    { x : float
    ; y : float
    }
  [@@deriving sexp_of, compare, equal, yojson]

  val origin : t
  val max_x : float
  val clamp : t -> t
end

module Card_face : sig
  type t =
    { name : string
    ; image_uri : string option
    ; image_uri_small : string option
    ; image_uri_large : string option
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

module Card_ref : sig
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

  val simple
    :  ?scryfall_id:string
    -> ?image_uri:string
    -> ?image_uri_small:string
    -> ?image_uri_large:string
    -> ?art_crop_uri:string
    -> ?type_line:string
    -> ?mana_cost:string
    -> ?oracle_text:string
    -> ?power:string
    -> ?toughness:string
    -> ?loyalty:string
    -> ?cmc:int
    -> ?is_land:bool
    -> ?is_permanent:bool
    -> ?is_token:bool
    -> ?layout:string
    -> string
    -> t

  val token
    :  name:string
    -> ?type_line:string
    -> ?oracle_text:string
    -> ?power:string
    -> ?toughness:string
    -> ?image_uri:string
    -> unit
    -> t
end

module Card_catalog_entry : sig
  type t =
    { card_id : int
    ; card : Card_ref.t
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Zone : sig
  type t =
    | Library of Seat.t
    | Hand of Seat.t
    | Battlefield of Seat.t
    | Graveyard of Seat.t
    | Exile of Seat.t
    | Command of Seat.t
    | Stack
  [@@deriving sexp_of, compare, equal, yojson]

  val is_hidden : t -> bool
  val owner_opt : t -> Seat.t option
  val to_string : t -> string
end

module Zone_destination : sig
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

  val to_zone : t -> Zone.t
end

module Target : sig
  type t =
    | Object of int
    | Player of Seat.t
    | Stack_item of int
  [@@deriving sexp_of, compare, equal, yojson]
end

module Arrow_source : sig
  type t =
    | Stack_item of int
    | Object of int
  [@@deriving sexp_of, compare, equal, yojson]
end

module Arrow : sig
  type t =
    { source : Arrow_source.t
    ; target : Target.t
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Reveal_audience : sig
  type t =
    | Everyone
    | Seats of Seat.t list
  [@@deriving sexp_of, compare, equal, yojson]

  val includes : t -> Viewer.t -> bool
end

module Auto_pass : sig
  type t =
    | Off
    | Until_stack_changes
    | Until_end_of_turn
    | Until_my_next_turn
  [@@deriving sexp_of, compare, equal, yojson]

  val to_string : t -> string
end

module Step : sig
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

  val next : t -> t * [ `Same_turn | `New_turn ]
  val has_priority : t -> bool
  val to_string : t -> string
end

module Table_object : sig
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
    ; z_index : int
    ; hand_index : int option
    ; stack_count : int
    ; is_commander : bool
    ; revealed_to_all : bool
    ; revealed_to_seats : Seat.t list
    }
  [@@deriving sexp_of, compare, equal, yojson]

  val is_revealed_to : t -> Viewer.t -> bool
  val active_face_name : t -> string
end

module Stack_item_kind : sig
  type t =
    | Card of int
    | Placeholder of
        { label : string
        ; source_object_id : int option
        }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Stack_item : sig
  type t =
    { id : int
    ; controller : Seat.t
    ; kind : Stack_item_kind.t
    ; targets : Target.t list
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Commander_damage_entry : sig
  type t =
    { from_seat : Seat.t
    ; commander_name : string
    ; damage : int
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Commander_cast_entry : sig
  type t =
    { commander_name : string
    ; count : int
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Player : sig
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

  val create : seat:Seat.t -> name:string -> t
end

module Library_view_spec : sig
  type t =
    { seat : Seat.t
    ; count : int option (** [None] means full library search *)
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Log_kind : sig
  type t =
    | Action
    | Chat
    | Turn
    | Undo
    | System
  [@@deriving sexp_of, compare, equal, yojson]
end

module Visible_log_entry : sig
  type t =
    { id : int
    ; actor : Seat.t option
    ; kind : Log_kind.t
    ; text : string
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Log_entry : sig
  type t =
    { id : int
    ; actor : Seat.t option
    ; kind : Log_kind.t
    ; public_text : string
    ; private_texts : (Seat.t * string) list
    ; revealed_hidden_info_to : Seat.t list
    }
  [@@deriving sexp_of, compare, equal, yojson]

  val make
    :  id:int
    -> ?actor:Seat.t
    -> kind:Log_kind.t
    -> ?private_texts:(Seat.t * string) list
    -> ?revealed_hidden_info_to:Seat.t list
    -> string
    -> t

  val for_viewer : t -> Viewer.t -> Visible_log_entry.t
end

module Table_event : sig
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

  val for_viewer : t -> Viewer.t -> t
end

module Command : sig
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

  val short_description : t -> string
end

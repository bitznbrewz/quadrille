(** JSON WebSocket protocol types for Quadrille Table (single source of truth). *)

open! Core
open Quadrille_table

module Bot_persona : sig
  type t =
    | Politician
    | Archenemy
    | Timmy
    | Control
  [@@deriving sexp, compare, equal, enumerate, yojson]

  val to_label : t -> string
  val to_pod_persona : t -> Quadrille_pod.Heuristic_agent.Persona.t
  val tabletop_flavor_blurb : t -> string
end

module Bot_engine : sig
  type t =
    | Heuristic
    | Sparky_llm
  [@@deriving sexp, compare, equal, yojson]

  val to_label : t -> string
end

module Bot_deck_source : sig
  type t =
    | Preset of { preset_id : string }
    | Custom_decklist of { decklist_text : string }
  [@@deriving sexp, compare, equal, yojson]
end

module Bot_control_action : sig
  type t =
    | Pause
    | Resume
    | Remove
  [@@deriving sexp, compare, equal, yojson]
end

module Bot_preset_deck : sig
  type t =
    { id : string
    ; name : string
    ; commander : string
    ; source_label : string
    }
  [@@deriving sexp, compare, equal, yojson]
end

module Bot_seat_info : sig
  type t =
    { seat : Seat.t
    ; name : string
    ; persona : Bot_persona.t
    ; engine : Bot_engine.t
    ; deck_name : string
    ; paused : bool
    ; status : string
    }
  [@@deriving sexp, compare, equal, yojson]
end

module Client_msg : sig
  type t =
    | Hello of
        { room : string
        ; name : string
        ; token : string option
        ; max_seats : int option
        ; as_spectator : bool option
        }
    | Command of
        { seq : int
        ; command : Command.t
        }
    | Import_deck of
        { seq : int
        ; decklist_text : string
        ; shuffle_and_draw_opening : bool
        }
    | Add_bot of
        { seq : int
        ; name : string option
        ; persona : Bot_persona.t
        ; engine : Bot_engine.t
        ; deck : Bot_deck_source.t
        ; spark_host : string option
        }
    | Control_bot of
        { seq : int
        ; seat : Seat.t
        ; action : Bot_control_action.t
        }
    | List_bot_presets of { seq : int }
    | Ping of { ts : int }
  [@@deriving sexp, compare, equal, yojson]
end

module Server_msg : sig
  type t =
    | Welcome of
        { room : string
        ; viewer : Viewer.t
        ; token : string option
        ; max_seats : int
        }
    | View of
        { version : int
        ; can_undo : bool
        ; ack_seq : int option
        ; catalog_reset : bool
        ; card_catalog : Card_catalog_entry.t list
        ; log_reset : bool
        ; view : View.t
        ; log : Visible_log_entry.t list
        ; events : Table_event.t list
        }
    | Log of { entries : Visible_log_entry.t list }
    | Bots of
        { bots : Bot_seat_info.t list
        ; max_seats : int
        ; sparky_default_host : string
        ; presets : Bot_preset_deck.t list
        ; has_human_players : bool
        }
    | Import_result of
        { seq : int
        ; imported_cards : int
        ; warnings : string list
        }
    | Error of
        { seq : int option
        ; message : string
        }
    | Pong of { ts : int }
  [@@deriving sexp, compare, equal, yojson]
end

val encode_server_msg : Server_msg.t -> string
val decode_client_msg : string -> Client_msg.t Or_error.t
val encode_client_msg : Client_msg.t -> string
val decode_server_msg : string -> Server_msg.t Or_error.t

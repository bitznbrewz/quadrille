open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Quadrille_table

module Bot_persona = struct
  type t =
    | Politician
    | Archenemy
    | Timmy
    | Control
  [@@deriving sexp, compare, equal, enumerate, yojson]

  let to_label = function
    | Politician -> "Politician"
    | Archenemy -> "Archenemy"
    | Timmy -> "Timmy"
    | Control -> "Control"
  ;;

  let to_pod_persona = function
    | Politician -> Quadrille_pod.Heuristic_agent.Persona.Politician
    | Archenemy -> Quadrille_pod.Heuristic_agent.Persona.Aggro_police
    | Timmy -> Quadrille_pod.Heuristic_agent.Persona.Ramp_value
    | Control -> Quadrille_pod.Heuristic_agent.Persona.Stack_watcher
  ;;

  let tabletop_flavor_blurb = function
    | Politician ->
      "Persona: Politician. Make friendly deals, propose truces, and redirect heat away from your board."
    | Archenemy ->
      "Persona: Archenemy. Play boldly as the table's villain, challenge the leader, and press relentless combat."
    | Timmy ->
      "Persona: Timmy. Ramp hard, slam massive creatures, and enthusiastically celebrate huge haymaker plays."
    | Control ->
      "Persona: Control. Stay calm and calculating, hold up open mana, and keep the biggest threats in check."
  ;;
end

module Bot_engine = struct
  type t =
    | Heuristic
    | Sparky_llm
  [@@deriving sexp, compare, equal, yojson]

  let to_label = function
    | Heuristic -> "Heuristic"
    | Sparky_llm -> "Sparky LLM"
  ;;
end

module Bot_deck_source = struct
  type t =
    | Preset of { preset_id : string }
    | Custom_decklist of { decklist_text : string }
  [@@deriving sexp, compare, equal, yojson]
end

module Bot_control_action = struct
  type t =
    | Pause
    | Resume
    | Remove
  [@@deriving sexp, compare, equal, yojson]
end

module Bot_preset_deck = struct
  type t =
    { id : string
    ; name : string
    ; commander : string
    ; source_label : string
    }
  [@@deriving sexp, compare, equal, yojson]
end

module Bot_seat_info = struct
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

module Client_msg = struct
  type t =
    | Hello of
        { room : string
        ; name : string
        ; token : string option [@yojson.option]
        ; max_seats : int option [@yojson.option]
        ; as_spectator : bool option [@yojson.option]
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
        ; name : string option [@yojson.option]
        ; persona : Bot_persona.t
        ; engine : Bot_engine.t
        ; deck : Bot_deck_source.t
        ; spark_host : string option [@yojson.option]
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

module Server_msg = struct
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

let encode_server_msg msg = Server_msg.yojson_of_t msg |> Yojson.Safe.to_string
let encode_client_msg msg = Client_msg.yojson_of_t msg |> Yojson.Safe.to_string

let decode_client_msg str =
  Or_error.try_with (fun () -> Yojson.Safe.from_string str |> Client_msg.t_of_yojson)
;;

let decode_server_msg str =
  Or_error.try_with (fun () -> Yojson.Safe.from_string str |> Server_msg.t_of_yojson)
;;

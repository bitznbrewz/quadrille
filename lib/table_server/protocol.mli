(** JSON WebSocket protocol types for Quadrille Table (single source of truth). *)

open! Core
open Quadrille_table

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

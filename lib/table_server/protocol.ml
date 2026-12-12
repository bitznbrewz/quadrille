open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Quadrille_table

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

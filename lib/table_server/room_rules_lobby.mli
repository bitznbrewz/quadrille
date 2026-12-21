(** Rules-Enforced lobby management, Rules_session lifecycle, bracket deck evaluation,
    bot selection, and rules-mode WebSocket message handlers. *)

open! Core
open Async
open Quadrille_table

val evaluate_imported_deck_bracket
  :  Room_types.manager_state
  -> commanders:Card_ref.t list
  -> mainboard:Card_ref.t list
  -> Protocol.Deck_bracket_summary.t

val close_active_rules_session : Room_types.room -> unit

val rebuild_clean_lobby_history
  :  Room_types.manager_state
  -> Room_types.room
  -> seats_to_keep:Int.Hash_set.t
  -> unit

val preview_cards_of_prepared
  :  Rules_deck.prepared_deck
  -> Card_ref.t list * Card_ref.t list

val seat_rules_lobby_bot
  :  Room_types.manager_state
  -> room:Room_types.room
  -> reuse_seat:Seat.t option
  -> name:string
  -> persona:Protocol.Bot_persona.t
  -> engine:Protocol.Bot_engine.t
  -> sparky_config:Bot_seat.Sparky_config.t
  -> prepared:Rules_deck.prepared_deck
  -> (Seat.t, string) Result.t

val start_rules_session_in_room
  :  Room_types.manager_state
  -> room:Room_types.room
  -> seed:int
  -> ack_for_conn:(int * int) option
  -> (unit, string) Deferred.Result.t

val restore_rules_session_in_room
  :  Room_types.manager_state
  -> room:Room_types.room
  -> persisted:Rules_session.Persisted_state.t
  -> (unit, string) Deferred.Result.t

val handle_init_rules_mode
  :  Room_types.manager_state
  -> joined:(Room_types.room * Room_types.client_conn) option
  -> conn_id:int
  -> writer:string Pipe.Writer.t
  -> seq:int
  -> mode:Protocol.Rules_mode.t
  -> unit Deferred.t

val handle_set_rules_mode
  :  Room_types.manager_state
  -> joined:(Room_types.room * Room_types.client_conn) option
  -> conn_id:int
  -> writer:string Pipe.Writer.t
  -> seq:int
  -> mode:Protocol.Rules_mode.t
  -> unit Deferred.t

val handle_fill_bots_and_start_rules
  :  Room_types.manager_state
  -> joined:(Room_types.room * Room_types.client_conn) option
  -> conn_id:int
  -> writer:string Pipe.Writer.t
  -> seq:int
  -> engine:Protocol.Bot_engine.t
  -> unit Deferred.t

val handle_start_rules_game
  :  Room_types.manager_state
  -> joined:(Room_types.room * Room_types.client_conn) option
  -> conn_id:int
  -> writer:string Pipe.Writer.t
  -> seq:int
  -> seed:int option
  -> unit Deferred.t

val handle_preview_payment
  :  joined:(Room_types.room * Room_types.client_conn) option
  -> writer:string Pipe.Writer.t
  -> seq:int
  -> decision_id:int
  -> payment:Protocol.Payment_request.t
  -> unit Deferred.t

val handle_rules_action
  :  joined:(Room_types.room * Room_types.client_conn) option
  -> conn_id:int
  -> writer:string Pipe.Writer.t
  -> seq:int
  -> decision_id:int
  -> action:Protocol.Rules_action.t
  -> unit Deferred.t

val handle_set_rules_standing_yield
  :  joined:(Room_types.room * Room_types.client_conn) option
  -> conn_id:int
  -> writer:string Pipe.Writer.t
  -> seq:int
  -> standing_yield:Protocol.Rules_standing_yield.t option
  -> unit Deferred.t

val handle_set_rules_hold_priority
  :  joined:(Room_types.room * Room_types.client_conn) option
  -> conn_id:int
  -> writer:string Pipe.Writer.t
  -> seq:int
  -> hold_priority:bool
  -> unit Deferred.t

val handle_reset_to_rules_lobby
  :  Room_types.manager_state
  -> joined:(Room_types.room * Room_types.client_conn) option
  -> conn_id:int
  -> writer:string Pipe.Writer.t
  -> seq:int
  -> unit Deferred.t

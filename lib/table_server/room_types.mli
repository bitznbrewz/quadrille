(** Shared internal types, constants, sanitization/token helpers, and room state
    predicates used across the [Room] implementation submodules. *)

open! Core
open Async
open Quadrille_table

module Local_update : sig
  type t =
    { version : int
    ; can_undo : bool
    ; view : View.t
    ; log : Visible_log_entry.t list
    ; events : Table_event.t list
    }
end

module Local_seat : sig
  type t =
    { room_code : string
    ; seat : Seat.t
    ; token : string
    ; updates : Local_update.t Pipe.Reader.t
    ; send_command_fn : Command.t -> unit Deferred.Or_error.t
    ; detach_fn : unit -> unit
    }

  val room_code : t -> string
  val seat : t -> Seat.t
  val token : t -> string
  val updates : t -> Local_update.t Pipe.Reader.t
  val send_command : t -> Command.t -> unit Deferred.Or_error.t
  val detach : t -> unit
end

module Journal_event : sig
  type payload =
    | Player_added of
        { seat : Seat.t
        ; name : string
        ; token : string
        }
    | Player_renamed of
        { seat : Seat.t
        ; name : string
        }
    | Command_applied of
        { actor : Seat.t
        ; command : Command.t
        }
    | Max_seats_changed of { max_seats : int }
  [@@deriving sexp, compare, equal, yojson]

  type t =
    { seq : int
    ; payload : payload
    }
  [@@deriving sexp, compare, equal, yojson]
end

module Room_snapshot : sig
  type t =
    { format_version : int
    ; room_code : string
    ; max_seats : int
    ; seat_tokens : (int * string) list
    ; state : State.t
    ; log : Log_entry.t list
    ; version : int
    ; next_log_id : int
    ; last_event_seq : int
    }
  [@@deriving sexp, compare, equal, yojson]
end

val snapshot_format_version : int
val default_max_rooms : int
val default_snapshot_interval : int
val max_inbound_message_bytes : int
val max_outbound_queue : int

type client_conn =
  { id : int
  ; viewer : Viewer.t
  ; writer : string Pipe.Writer.t
  ; card_catalog : View.Card_catalog.t
  ; mutable sent_card_ids : Int.Set.t
  ; mutable has_sent_initial_view : bool
  }

type local_conn =
  { id : int
  ; seat : Seat.t
  ; is_bot : bool
  ; writer : Local_update.t Pipe.Writer.t
  ; detached : bool ref
  }

type rules_lobby_bot =
  { persona : Protocol.Bot_persona.t
  ; engine : Protocol.Bot_engine.t
  ; name : string
  ; deck : Rules_deck.prepared_deck
  ; sparky_config : Bot_seat.Sparky_config.t
  }

type room =
  { room_code : string
  ; mutable max_seats : int
  ; mutable seat_tokens : (int * string) list
  ; mutable history : History.t
  ; clients : client_conn Int.Table.t
  ; local_seats : local_conn Int.Table.t
  ; bots : Bot_seat.t Int.Table.t
  ; human_seats : Int.Hash_set.t
  ; save_sequencer : unit Throttle.Sequencer.t
  ; mutable persisted_initialized : bool
  ; mutable next_event_seq : int
  ; mutable events_since_snapshot : int
  ; mutable debounce_gen : int
  ; mutable closed : bool
  ; mutable rules_mode : Protocol.Rules_mode.t
  ; rules_lobby_decks : Rules_deck.prepared_deck option array
  ; rules_lobby_deck_errors : string option array
  ; rules_lobby_bots : rules_lobby_bot option array
  ; mutable rules_session : Rules_session.t option
  ; mutable rules_starting : bool
  ; last_imported_decks : (Card_ref.t list * Card_ref.t list) option array
  ; mutable compiling_cards : bool
  ; mutable version_offset : int
  ; pending_rules_acks : int Int.Table.t
  }

type manager_state =
  { data_dir : string
  ; rooms_dir : string
  ; catalog_overlay_path : string
  ; cr_dsl_overlay_path : string
  ; scryfall : Scryfall.t
  ; sparky_config : Bot_seat.Sparky_config.t
  ; allow_spark_host_override : bool
  ; bot_think_delay : Time_ns.Span.t
  ; presets : Bot_decks.Preset.t list
  ; preset_summaries : Protocol.Bot_preset_deck.t list
  ; rooms : room String.Table.t
  ; room_op_sequencer : unit Throttle.Sequencer.t
  ; next_conn_id : int ref
  ; max_rooms : int
  ; snapshot_interval : int
  ; debounce_snapshot_delay : Time_ns.Span.t
  ; bracket_catalog : Quadrille_core.Catalog.t
  ; mutable catalog_overlay_entries : Quadrille_core.Catalog.Entry.t String.Map.t
  ; mutable cr_dsl_overlay : Quadrille_rules.Cr_card_dsl.Card_def.t String.Map.t
  ; card_compiler : Card_compiler.t
  ; overlay_save_sequencer : unit Throttle.Sequencer.t
  ; seed_generator : unit -> int
  }

val has_non_bot_local_seat : room -> bool
val is_room_idle : room -> bool
val maybe_pause_abandoned_bots : room -> unit
val has_non_bot_seated_player : room -> bool
val can_manage_bots : room -> client_conn -> bool
val close_room : room -> unit
val is_active_room : manager_state -> room -> bool
val cleanup_room_if_unused : manager_state -> room -> unit
val ensure_dir : string -> unit
val random_bytes : int -> bytes
val generate_token : unit -> string
val generate_seed : unit -> int
val sanitize_room_code : string -> string
val sanitize_player_name : string -> string
val short_commander_name : string -> string
val sparky_default_host : manager_state -> string
val rules_target_seats : room -> int
val rules_seat_indices : room -> int list
val is_rules_lobby_occupied_seat : room -> int -> bool
val is_vacated_rules_lobby_seat : room -> int -> bool
val is_fresh_uninitialized_room : room -> bool

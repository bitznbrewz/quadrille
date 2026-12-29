(** Room management, seat token authentication, per-viewer WebSocket broadcasting,
    append-only WAL + current-state snapshot persistence, in-process Fourtop AI bot
    management, and typed local-seat hooks for Quadrille Table. *)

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
  type t

  val room_code : t -> string
  val seat : t -> Seat.t
  val token : t -> string
  val updates : t -> Local_update.t Pipe.Reader.t
  val send_command : t -> Command.t -> unit Deferred.Or_error.t
  val detach : t -> unit
end

module Manager : sig
  type t

  val default_max_rooms : int
  val max_inbound_message_bytes : int
  val max_outbound_queue : int

  val create
    :  ?max_rooms:int
    -> ?snapshot_interval:int
    -> ?debounce_snapshot_delay:Time_ns.Span.t
    -> data_dir:string
    -> scryfall:Scryfall.t
    -> ?sparky_config:Bot_seat.Sparky_config.t
    -> ?allow_spark_host_override:bool
    -> ?bot_think_delay:Time_ns.Span.t
    -> ?presets:Bot_decks.Preset.t list
    -> ?catalog_path:string
    -> ?custom_card_compiler:Card_compiler.custom_compiler
    -> ?engine_upgrade_config:Engine_upgrade.Config.t
    -> ?allow_seated_engine_upgrade:bool
    -> ?seed_generator:(unit -> int)
    -> unit
    -> t

  val preset_summaries : t -> Protocol.Bot_preset_deck.t list
  val sparky_default_host : t -> string
  val catalog_snapshot : t -> Quadrille_core.Catalog.t
  val cr_dsl_overlay_snapshot : t -> Quadrille_rules.Cr_card_dsl.Card_def.t String.Map.t

  (** Stop all running in-process bot seats across all rooms (e.g. on server shutdown). *)
  val close_all_bots : t -> unit

  (** Handle one connection until disconnect. Only pass [~manual_chat_delta:true]
      for clients that requested compact manual chat updates at upgrade time. *)
  val handle_connection
    :  ?manual_chat_delta:bool
    -> t
    -> reader:string Pipe.Reader.t
    -> writer:string Pipe.Writer.t
    -> unit Deferred.t

  (** Attach an in-process OCaml bot/client directly to a room seat with typed
      [Command.t], hydrated [View.t], and redacted [Table_event.t list] — bypassing
      WebSocket JSON encoding/decoding. *)
  val attach_local_seat
    :  t
    -> room:string
    -> name:string
    -> ?token:string
    -> ?max_seats:int
    -> unit
    -> Local_seat.t Deferred.Or_error.t

  (** Wait for all pending asynchronous disk writes across all active rooms to complete. *)
  val flush_all : t -> unit Deferred.t
end

(** Snapshot capture, atomic snapshot and WAL file persistence, debounced compaction,
    journal replay, corruption quarantine, and room loading. *)

open! Core
open Async

type loaded_room =
  { room : Room_types.room
  ; persisted_rules_session : Rules_session.Persisted_state.t option
  ; persisted_manual_bots : Room_types.Persisted_manual_bot.t list
  ; rules_recovery_error : string option
  ; manual_recovery_error : string option
  }

val snapshot_file_path : Room_types.manager_state -> string -> string
val events_file_path : Room_types.manager_state -> string -> string

val archive_failed_room_files
  :  Room_types.manager_state
  -> code:string
  -> ?extra_rules_json:Yojson.Safe.t
  -> unit
  -> unit Deferred.Or_error.t

(** If a previous recovery archival failed ([room.pending_archive_before_compaction]),
    retry archiving the original files and establish a clean compacted baseline before
    allowing further mutations. *)
val ensure_archive_ready_for_write
  :  Room_types.manager_state
  -> Room_types.room
  -> unit Deferred.Or_error.t

val resolve_restored_sparky_config
  :  Room_types.manager_state
  -> Rules_session.Persisted_state.Sparky_config_wire.t
  -> Bot_seat.Sparky_config.t
val capture_snapshot : Room_types.room -> last_event_seq:int -> Room_types.Room_snapshot.t

val write_snapshot_atomic
  :  snap_path:string
  -> Room_types.Room_snapshot.t
  -> unit Deferred.t

val truncate_events_atomic : events_path:string -> unit Deferred.t

val append_event_line
  :  events_path:string
  -> Room_types.Journal_event.t
  -> unit Deferred.t

val ensure_persisted_initialized : Room_types.manager_state -> Room_types.room -> unit
val persist_room_snapshot : Room_types.manager_state -> Room_types.room -> unit
val schedule_debounced_snapshot : Room_types.manager_state -> Room_types.room -> unit

val record_journal_event
  :  Room_types.manager_state
  -> Room_types.room
  -> Room_types.Journal_event.payload
  -> unit

val replay_journal_event : Room_types.room -> Room_types.Journal_event.t -> unit
val quarantine_if_exists : string -> unit Deferred.t

val try_load_room
  :  Room_types.manager_state
  -> string
  -> loaded_room option Deferred.t

val flush_room : Room_types.room -> unit Deferred.t
val flush_all : Room_types.manager_state -> unit Deferred.t

(** Skip corrupt catalog entries. Incompatible compiled overlays raise with a recompile diagnostic. *)
val load_catalog_overlay : string -> Quadrille_core.Catalog.Entry.t String.Map.t
val load_cr_dsl_overlay : string -> Quadrille_rules.Cr_card_dsl.Card_def.t String.Map.t

(** Atomically persist overlay maps to [<data_dir>/catalog_overlay.sexp] and
    [<data_dir>/cr_dsl_overlay.sexp] inside [overlay_save_sequencer]. *)
val persist_catalog_overlay : Room_types.manager_state -> unit Deferred.t
val persist_cr_dsl_overlay : Room_types.manager_state -> unit Deferred.t

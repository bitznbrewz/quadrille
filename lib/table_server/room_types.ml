open! Core
open Async
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Quadrille_table

module Local_update = struct
  type t =
    { version : int
    ; can_undo : bool
    ; view : View.t
    ; log : Visible_log_entry.t list
    ; events : Table_event.t list
    }
end

module Local_seat = struct
  type t =
    { room_code : string
    ; seat : Seat.t
    ; token : string
    ; updates : Local_update.t Pipe.Reader.t
    ; send_command_fn : Command.t -> unit Deferred.Or_error.t
    ; detach_fn : unit -> unit
    }

  let room_code t = t.room_code
  let seat t = t.seat
  let token t = t.token
  let updates t = t.updates
  let send_command t cmd = t.send_command_fn cmd
  let detach t = t.detach_fn ()
end

module Persisted_rules_lobby_bot = struct
  type t =
    { seat : Seat.t
    ; persona : Protocol.Bot_persona.t
    ; engine : Protocol.Bot_engine.t
    ; name : string
    ; deck : Rules_session.Persisted_state.Deck_wire.t
    ; sparky_config : Rules_session.Persisted_state.Sparky_config_wire.t
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Persisted_manual_bot = struct
  type t =
    { seat : Seat.t
    ; name : string
    ; persona : Protocol.Bot_persona.t
    ; engine : Protocol.Bot_engine.t
    ; deck_name : string
    ; deck_primer : string
    ; commanders : Card_ref.t list
    ; mainboard : Card_ref.t list
    ; sparky_config : Rules_session.Persisted_state.Sparky_config_wire.t
    ; paused : bool [@yojson.default false]
    ; turn_bookkeeping : Bot_seat.Turn_bookkeeping.t
        [@yojson.default Bot_seat.Turn_bookkeeping.empty]
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Journal_event = struct
  type payload =
    | Player_added of
        { seat : Seat.t
        ; name : string
        ; token : string
        ; is_bot : bool [@yojson.default false]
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
    | Rules_steps_appended of
        { steps : Quadrille_pod.Replay_journal.Recorded_step.t list
        ; version : int option [@yojson.default None]
        }
    | Rules_chat_added of
        { after_step_count : int
        ; after_engine_event_seq : int option [@yojson.default None]
        ; seat : Seat.t
        ; message : string
        ; version : int option [@yojson.default None]
        }
    | Rules_bot_paused of
        { seat : Seat.t
        ; paused : bool
        }
    | Rules_session_finished of
        { outcome : Quadrille_protocol.Event.Game_outcome.t
        ; version : int option [@yojson.default None]
        }
  [@@deriving sexp_of, compare, equal, yojson]

  type t =
    { seq : int
    ; payload : payload
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Room_snapshot = struct
  (* Current-state-only snapshot: ZERO undo_stack history is ever persisted here! *)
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
    ; rules_mode : Protocol.Rules_mode.t [@yojson.default Protocol.Rules_mode.Manual]
    ; human_seats : Seat.t list option [@yojson.default None]
    ; rules_lobby_decks : (Seat.t * Rules_session.Persisted_state.Deck_wire.t) list
        [@yojson.default []]
    ; rules_lobby_bots : Persisted_rules_lobby_bot.t list [@yojson.default []]
    ; manual_bots : Persisted_manual_bot.t list [@yojson.default []]
    ; last_imported_decks : (Seat.t * (Card_ref.t list * Card_ref.t list)) list
        [@yojson.default []]
    ; rules_session : Rules_session.Persisted_state.t option [@yojson.default None]
    ; version_offset : int [@yojson.default 0]
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

let snapshot_format_version = 2
let default_max_rooms = 64
let default_snapshot_interval = 50
let max_inbound_message_bytes = 256 * 1024
let max_outbound_queue = 64

type client_conn =
  { id : int
  ; viewer : Viewer.t
  ; writer : string Pipe.Writer.t
  ; card_catalog : View.Card_catalog.t
  ; mutable sent_card_ids : Int.Set.t
  ; manual_chat_delta : bool
  ; mutable last_sent_version : int option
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
  ; manual_bot_configs : Persisted_manual_bot.t Int.Table.t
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
  ; mutable restored_from_disk : bool
  ; mutable restored_from_legacy : bool
  ; mutable recovery_notice : Protocol.Room_recovery_notice.t option
  ; mutable pending_archive_before_compaction : bool
  }

type cr_dsl_ir_entry =
  { card : Card_ref.t
  ; source : Card_compiler.ir_source
  ; effective_coverage : Quadrille_rules.Cr_card_dsl.Coverage_tier.t option
  }

type manager_state =
  { data_dir : string
  ; rooms_dir : string
  ; catalog_overlay_path : string
  ; cr_dsl_overlay_path : string
  ; cr_dsl_overlay_meta_path : string
  ; cr_dsl_ir_cache_path : string
  ; scryfall : Scryfall.t
  ; sparky_config : Bot_seat.Sparky_config.t
  ; allow_spark_host_override : bool
  ; allow_seated_engine_upgrade : bool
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
  ; mutable cr_dsl_ir_cache : cr_dsl_ir_entry String.Map.t
  ; mutable cr_dsl_ir_generation : int
  ; last_compile_failures : (int * Engine_upgrade.Diagnostic.t) String.Table.t
  ; last_compile_failure_order : string Queue.t
  ; card_compiler : Card_compiler.t
  ; engine_upgrade : Engine_upgrade.t
  ; overlay_save_sequencer : unit Throttle.Sequencer.t
  ; seed_generator : unit -> int
  }

let has_non_bot_local_seat (room : room) =
  Hashtbl.exists room.local_seats ~f:(fun lc -> not lc.is_bot)
;;

let is_room_idle (room : room) =
  Hashtbl.is_empty room.clients && not (has_non_bot_local_seat room)
;;

let maybe_pause_abandoned_bots (room : room) =
  if is_room_idle room
  then (
    if not (Hashtbl.is_empty room.bots) then Hashtbl.iter room.bots ~f:Bot_seat.pause;
    Option.iter room.rules_session ~f:Rules_session.pause_all_bots)
;;

let has_non_bot_seated_player (room : room) = not (Hash_set.is_empty room.human_seats)

let can_manage_bots (room : room) (client : client_conn) =
  match client.viewer with
  | Viewer.Seat _ -> true
  | Viewer.Spectator -> not (has_non_bot_seated_player room)
;;

let is_bot_seat_in_room (room : room) (seat : Seat.t) : bool =
  Hashtbl.mem room.bots seat
  || (seat >= 0 && seat < 4 && Option.is_some room.rules_lobby_bots.(seat))
;;

let can_viewer_request_engine_upgrade
      (t : manager_state)
      (room : room)
      ~(viewer : Viewer.t)
      ~(target_seat : Seat.t)
  : bool
  =
  Engine_upgrade.is_configured t.engine_upgrade
  && t.allow_seated_engine_upgrade
  && target_seat >= 0
  && target_seat < Array.length room.last_imported_decks
  &&
  match viewer with
  | Viewer.Spectator -> false
  | Viewer.Seat actor ->
    Int.equal target_seat actor || is_bot_seat_in_room room target_seat
;;

let close_room (room : room) =
  room.closed <- true;
  room.debounce_gen <- room.debounce_gen + 1;
  let bots = Hashtbl.data room.bots in
  Hashtbl.clear room.bots;
  List.iter bots ~f:Bot_seat.stop;
  Option.iter room.rules_session ~f:Rules_session.close;
  room.rules_session <- None
;;

let is_active_room (t : manager_state) (room : room) =
  (not room.closed)
  &&
  match Hashtbl.find t.rooms room.room_code with
  | Some cur -> phys_equal cur room
  | None -> false
;;

let cleanup_room_if_unused (t : manager_state) (room : room) =
  if is_room_idle room && not room.persisted_initialized
  then (
    close_room room;
    match Hashtbl.find t.rooms room.room_code with
    | Some cur when phys_equal cur room -> Hashtbl.remove t.rooms room.room_code
    | _ -> ())
;;

let ensure_dir dir =
  let rec loop d =
    match Sys_unix.file_exists d with
    | `Yes -> ()
    | `No | `Unknown ->
      let parent = Filename.dirname d in
      if not (String.equal parent d) then loop parent;
      (try Core_unix.mkdir d ~perm:0o755 with
       | Core_unix.Unix_error (Core_unix.EEXIST, _, _) -> ())
  in
  loop dir
;;

let random_bytes n =
  let buf = Bytes.create n in
  try
    let fd = Core_unix.openfile "/dev/urandom" ~mode:[ Core_unix.O_RDONLY ] in
    Exn.protect
      ~f:(fun () ->
        let rec read_all off =
          if off < n
          then (
            let k = Core_unix.read fd ~buf ~pos:off ~len:(n - off) in
            if k > 0 then read_all (off + k))
        in
        read_all 0)
      ~finally:(fun () -> Core_unix.close fd);
    buf
  with
  | _ ->
    let rng = Random.State.make_self_init () in
    for i = 0 to n - 1 do
      Bytes.set buf i (Char.of_int_exn (Random.State.int rng 256))
    done;
    buf
;;

let generate_token () =
  let bytes = random_bytes 16 in
  let buf = Buffer.create 32 in
  for i = 0 to Bytes.length bytes - 1 do
    bprintf buf "%02x" (Char.to_int (Bytes.get bytes i))
  done;
  Buffer.contents buf
;;

let generate_seed () =
  let bytes = random_bytes 4 in
  let acc = ref 0 in
  for i = 0 to 3 do
    acc := (!acc lsl 8) lor Char.to_int (Bytes.get bytes i)
  done;
  Int.abs !acc + 1
;;

let sanitize_room_code raw =
  let cleaned =
    String.strip raw
    |> String.lowercase
    |> String.filter ~f:(fun c ->
      Char.is_alphanum c || Char.equal c '-' || Char.equal c '_')
  in
  if String.is_empty cleaned then "lobby" else String.prefix cleaned 48
;;

let sanitize_player_name raw =
  String.filter raw ~f:(fun c ->
    let code = Char.to_int c in
    code >= 32 && code <> 127)
  |> String.strip
  |> fun s -> String.prefix s 32
;;

let short_commander_name (full : string) =
  let clean = String.strip full in
  match String.lsplit2 clean ~on:',' with
  | Some (prefix, _) when not (String.is_empty (String.strip prefix)) ->
    String.strip prefix
  | _ ->
    (match String.split clean ~on:' ' with
     | first :: _ when not (String.is_empty first) -> first
     | _ -> "Bot")
;;

let sparky_default_host (t : manager_state) =
  if t.allow_spark_host_override then t.sparky_config.host else ""
;;

let rules_target_seats (room : room) = Int.clamp_exn room.max_seats ~min:2 ~max:4
let rules_seat_indices (room : room) = List.init (rules_target_seats room) ~f:Fn.id

let is_rules_lobby_occupied_seat (room : room) (seat : int) =
  seat >= 0
  && seat < 4
  && (Hash_set.mem room.human_seats seat || Option.is_some room.rules_lobby_bots.(seat))
;;

let is_vacated_rules_lobby_seat (room : room) (seat : int) =
  seat >= 0
  && seat < 4
  && Option.is_none room.rules_session
  && Protocol.Rules_mode.equal room.rules_mode Protocol.Rules_mode.Rules_enforced
  && (not (Hash_set.mem room.human_seats seat))
  && Option.is_none room.rules_lobby_bots.(seat)
  && Option.is_none room.rules_lobby_decks.(seat)
  && not (Hashtbl.mem room.bots seat)
;;

let is_fresh_uninitialized_room (room : room) =
  let state = History.state room.history in
  let player_count = State.player_count state in
  (not (room.restored_from_disk && not room.restored_from_legacy))
  && Option.is_none room.rules_session
  && (not room.rules_starting)
  && Hashtbl.is_empty room.bots
  && player_count <= 1
  && History.version room.history <= 1 + player_count
  && List.is_empty state.objects
  && List.is_empty (History.full_log room.history)
  && Array.for_all room.rules_lobby_decks ~f:Option.is_none
  && Array.for_all room.rules_lobby_bots ~f:Option.is_none
;;

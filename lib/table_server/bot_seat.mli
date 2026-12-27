(** In-process Fourtop AI bot seat connected to a room strictly through a typed
    [Transport.t] (preserving the exact [View.for_viewer] hidden-information firewall
    as human players).

    Combines smart [Auto_pass] defaults (so humans never wait on LLM latency at trivial
    priority windows), a deterministic Tier-0 fast path, [Quadrille_pod.Openai_agent]
    (TensorFold [NemoChonk-Nano-95B-A7B-Preview]) + [Social_ledger] table talk, and
    automatic fast [Heuristic_agent] fallback whenever the model server is unreachable. *)

open! Core
open Async
open Quadrille_table

module Sparky_config : sig
  type t =
    { host : string
    ; port : int
    ; model : string
    ; api_key : string option
    ; allow_lan_http : bool
    ; http_timeout : Time_ns.Span.t
    ; cooldown : Time_ns.Span.t
    }
  [@@deriving sexp_of]

  val default
    :  ?host:string
    -> ?port:int
    -> ?model:string
    -> ?api_key:string
    -> ?allow_lan_http:bool
    -> ?http_timeout:Time_ns.Span.t
    -> ?cooldown:Time_ns.Span.t
    -> unit
    -> t

  (** Strictly validate a model host string (length <= 253, RFC 1123 hostname
      or valid IPv4/IPv6; rejects CR/LF, whitespace, ports, paths, userinfo, etc.). *)
  val validate_host : string -> string Or_error.t
end

(** Thin local room transport interface so [Bot_seat] stays completely agnostic to
    wire framing and can switch 1:1 to [Room.Manager.attach_local_seat] once typed
    in-process attachment lands. *)
module Transport : sig
  type incoming =
    | View_update of
        { version : int
        ; view : View.t
        ; log : Visible_log_entry.t list
        ; log_reset : bool
        ; events : Table_event.t list
        }
    | Batch_acked of
        { batch_id : int
        ; any_failed : bool
        }

  type t =
    { seat : Seat.t
    ; send_batch : batch_id:int -> Command.t list -> unit
    ; incoming : incoming Pipe.Reader.t
    ; close : unit -> unit
    }

  (** Typed in-process transport directly over [Room.Manager.attach_local_seat]
      callbacks: zero WebSocket JSON encode/decode, hydrated [View.t], and
      structured redacted [Table_event.t list]. *)
  val of_local_seat
    :  seat:Seat.t
    -> updates:'u Pipe.Reader.t
    -> unpack:('u -> int * View.t * Visible_log_entry.t list * Table_event.t list)
    -> send_command:(Command.t -> unit Deferred.Or_error.t)
    -> detach:(unit -> unit)
    -> t

  (** Legacy JSON pipe adapter over [Room.Manager.handle_connection] (kept for
      protocol compatibility). *)
  val of_json_pipe_connection
    :  room_code:string
    -> name:string
    -> attach_connection:
         (reader:string Pipe.Reader.t -> writer:string Pipe.Writer.t -> unit Deferred.t)
    -> t Deferred.Or_error.t
end

module Turn_bookkeeping : sig
  type t =
    { last_turn_key : (int * Seat.t) option
    ; land_played_this_turn : bool
    ; attacked_this_turn : bool
    ; summoning_sick_ids : int list
    }
  [@@deriving sexp_of, compare, equal, yojson]

  val empty : t
end

type t

val seat : t -> Seat.t
val info : t -> Protocol.Bot_seat_info.t
val is_stopped : t -> bool
val turn_bookkeeping : t -> Turn_bookkeeping.t
val pause : t -> unit
val resume : t -> unit
val stop : t -> unit

(** Spawn a bot seat directly over a typed local [Transport.t]. *)
val spawn_with_transport
  :  room_code:string
  -> name:string
  -> persona:Protocol.Bot_persona.t
  -> engine:Protocol.Bot_engine.t
  -> deck_name:string
  -> deck_primer:string
  -> commanders:Card_ref.t list
  -> mainboard:Card_ref.t list
  -> sparky_config:Sparky_config.t
  -> ?think_delay:Time_ns.Span.t
  -> ?load_deck_on_spawn:bool
  -> ?initial_turn_bookkeeping:Turn_bookkeeping.t
  -> transport:Transport.t
  -> on_status_change:(seat:Seat.t -> status:string -> paused:bool -> unit)
  -> ?on_stop:(seat:Seat.t -> unit)
  -> unit
  -> t Deferred.t

(** Convenience wrapper that attaches via [Transport.of_json_pipe_connection]. *)
val spawn
  :  room_code:string
  -> name:string
  -> persona:Protocol.Bot_persona.t
  -> engine:Protocol.Bot_engine.t
  -> deck_name:string
  -> deck_primer:string
  -> commanders:Card_ref.t list
  -> mainboard:Card_ref.t list
  -> sparky_config:Sparky_config.t
  -> ?think_delay:Time_ns.Span.t
  -> ?load_deck_on_spawn:bool
  -> attach_connection:
       (reader:string Pipe.Reader.t -> writer:string Pipe.Writer.t -> unit Deferred.t)
  -> on_status_change:(seat:Seat.t -> status:string -> paused:bool -> unit)
  -> ?on_stop:(seat:Seat.t -> unit)
  -> unit
  -> t Deferred.Or_error.t

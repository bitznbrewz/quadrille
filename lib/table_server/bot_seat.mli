(** In-process Fourtop AI bot seat connected to a room strictly over an in-memory
    [Async.Pipe] using [Protocol.Client_msg] / [Protocol.Server_msg].

    Preserves the exact [View.for_viewer] hidden-information firewall as human players,
    combining a deterministic Tier-0 fast path, [Quadrille_pod.Openai_agent] (Sparky Flare
    [inkling-2-mini]) + [Social_ledger] table talk, and automatic fast [Heuristic_agent]
    fallback whenever Sparky is unreachable. *)

open! Core
open Async
open Quadrille_table

module Sparky_config : sig
  type t =
    { host : string
    ; port : int
    ; model : string
    ; http_timeout : Time_ns.Span.t
    ; cooldown : Time_ns.Span.t
    }
  [@@deriving sexp]

  val default
    :  ?host:string
    -> ?port:int
    -> ?model:string
    -> ?http_timeout:Time_ns.Span.t
    -> ?cooldown:Time_ns.Span.t
    -> unit
    -> t
end

type t

val seat : t -> Seat.t
val info : t -> Protocol.Bot_seat_info.t
val pause : t -> unit
val resume : t -> unit
val stop : t -> unit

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
  -> attach_connection:
       (reader:string Pipe.Reader.t -> writer:string Pipe.Writer.t -> unit Deferred.t)
  -> on_status_change:(seat:Seat.t -> status:string -> paused:bool -> unit)
  -> unit
  -> t Deferred.Or_error.t

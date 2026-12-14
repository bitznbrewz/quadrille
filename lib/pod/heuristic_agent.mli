open! Core
open Quadrille_protocol

module Persona : sig
  type t =
    | Politician
    | Aggro_police
    | Stack_watcher
    | Ramp_value
  [@@deriving sexp, compare, equal, enumerate]

  val of_string : string -> t option
  val to_string : t -> string
  val system_prompt_blurb : t -> string
end

(** Fast deterministic Commander baseline pilot with table-talk persona and
    private social/threat tracking. *)
val create
  :  ?name:string
  -> ?initial_ledger:Table_talk.Social_ledger.t
  -> persona:Persona.t
  -> unit
  -> Seat_agent.t

module For_testing : sig
  (** Same as [create], also returning a read-only accessor for the agent's
      internal [Social_ledger.t] reference. *)
  val create_with_ledger_inspector
    :  ?name:string
    -> ?initial_ledger:Table_talk.Social_ledger.t
    -> persona:Persona.t
    -> unit
    -> Seat_agent.t * (unit -> Table_talk.Social_ledger.t option)
end

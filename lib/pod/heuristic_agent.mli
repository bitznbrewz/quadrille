open! Core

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
val create : ?name:string -> persona:Persona.t -> unit -> Seat_agent.t

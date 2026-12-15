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

(** Deterministic Commander London Mulligan decision (CR 103.4–103.5c):
    - Keeps if [2 <= lands <= 5] with at least one nonland of mana value [<= 3],
      or if [mulligans_taken >= 2], or if [not can_mulligan].
    - When bottoming [n] cards, bottoms excess lands above 3 first, then
      highest-mana-value nonlands, tie-breaking deterministically by card instance id. *)
val decide_opening_hand
  :  View.Seat_view.t
  -> mulligans_taken:int
  -> bottom_if_keep:int
  -> can_mulligan:bool
  -> hand_card_ids:Ids.Card_instance_id.t list
  -> [ `Keep_or_mull | `Bottom of int ]
  -> Action.t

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

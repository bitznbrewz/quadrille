(** Pure bridge from [Quadrille_table.View.t] (hidden-information-safe viewer
    projection) to [Quadrille_protocol.View.Seat_view.t] and [Action.Legal_choice.t]
    for reusing [Quadrille_pod] agents ([Openai_agent] & [Heuristic_agent]). *)

open! Core
open Quadrille_table

module Seat_mapping : sig
  type t

  (** Stable protocol seat assigned to [my_seat] for the lifetime of a bot seat:
      seats [0..3] keep their direct slot; seats [4..5] project to [Seat_0]. *)
  val stable_proto_seat_for : Seat.t -> Quadrille_protocol.Seat.t

  (** Build a stable projection from a 2–6 player tabletop into Fourtop's 4-seat
      [Quadrille_protocol.Seat.t]. Passing [~previous] keeps living opponents pinned
      to their existing protocol slots so [Social_ledger] deals/trust are never
      mis-attributed when life totals change in 5–6 player pods. *)
  val create
    :  ?previous:t
    -> my_seat:Seat.t
    -> players:View.Player_view.t list
    -> unit
    -> t

  val to_proto : t -> Seat.t -> Quadrille_protocol.Seat.t option
  val of_proto : t -> Quadrille_protocol.Seat.t -> Seat.t option
  val my_proto_seat : t -> Quadrille_protocol.Seat.t

  (** Deterministic fallback opponent slot (never [my_proto_seat]) for representing
      an unprojected 5th/6th player's active/priority turn without falsely making
      the agent think it is its own turn. *)
  val fallback_opponent_proto_seat : t -> Quadrille_protocol.Seat.t
end

val card_ref_to_oracle
  :  ?active_face:int
  -> Card_ref.t
  -> Quadrille_protocol.Card.Oracle_card.t

val step_to_phase : Step.t -> Quadrille_protocol.Phase.t

val build_seat_view
  :  game_id:Quadrille_protocol.Ids.Game_id.t
  -> mapping:Seat_mapping.t
  -> my_seat:Seat.t
  -> deck_name:string
  -> summoning_sick_ids:Int.Set.t
  -> log:Visible_log_entry.t list
  -> View.t
  -> Quadrille_protocol.View.Seat_view.t

(** Compute legal priority choices paired with their exact executable tabletop macros.
    Index 0 is always [(Legal_choice.Pass, Macro.Pass_priority)]. *)
val legal_priority_choices
  :  mapping:Seat_mapping.t
  -> my_seat:Seat.t
  -> land_played_this_turn:bool
  -> summoning_sick_ids:Int.Set.t
  -> View.t
  -> (Quadrille_protocol.Action.Legal_choice.t * Bot_macros.Macro.t) list

(** Whether the bot currently has at least one castable instant-speed (Instant/Flash)
    response in hand or command zone for the current priority window. *)
val has_castable_instant_response
  :  mapping:Seat_mapping.t
  -> my_seat:Seat.t
  -> summoning_sick_ids:Int.Set.t
  -> View.t
  -> bool

(** Eligible attackers (object IDs) and alive projected opponent seats for [Declare_attackers]. *)
val eligible_attackers
  :  mapping:Seat_mapping.t
  -> my_seat:Seat.t
  -> summoning_sick_ids:Int.Set.t
  -> View.t
  -> Quadrille_protocol.Ids.Card_instance_id.t list * Quadrille_protocol.Seat.t list

(** Convert protocol attack assignments back into a [Bot_macros.Macro.Declare_attack],
    strictly validating every attacker against [eligible_attackers] (respecting
    [summoning_sick_ids]), validating defenders, and deduplicating attacker IDs. *)
val attack_assignments_to_macro
  :  mapping:Seat_mapping.t
  -> my_seat:Seat.t
  -> ?summoning_sick_ids:Int.Set.t
  -> View.t
  -> Quadrille_protocol.Action.Attack_assignment.t list
  -> Bot_macros.Macro.t option

(** Isolated deed-extraction boundary for [Social_ledger] reconciliation.
    Primarily consumes structured redacted [Table_event.t list] directly from
    [Room.Local_seat]; keeps [of_visible_log] as a fallback for log-only streams. *)
module Deed_extractor : sig
  val of_events
    :  mapping:Seat_mapping.t
    -> seq:int
    -> view:View.t
    -> Table_event.t list
    -> Quadrille_protocol.Table_talk.Public_deed.t list

  val of_visible_log
    :  mapping:Seat_mapping.t
    -> players:View.Player_view.t list
    -> Visible_log_entry.t list
    -> Quadrille_protocol.Table_talk.Public_deed.t list
end

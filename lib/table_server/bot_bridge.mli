(** Pure bridge from [Quadrille_table.View.t] (hidden-information-safe viewer
    projection) to [Quadrille_protocol.View.Seat_view.t] and [Action.Legal_choice.t]
    for reusing [Quadrille_pod] agents ([Openai_agent] & [Heuristic_agent]). *)

open! Core
open Quadrille_table

module Seat_mapping : sig
  type t

  val create : my_seat:Seat.t -> players:View.Player_view.t list -> t
  val to_proto : t -> Seat.t -> Quadrille_protocol.Seat.t option
  val of_proto : t -> Quadrille_protocol.Seat.t -> Seat.t option
  val my_proto_seat : t -> Quadrille_protocol.Seat.t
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

(** Eligible attackers (object IDs) and alive opponent seats for [Declare_attackers]. *)
val eligible_attackers
  :  mapping:Seat_mapping.t
  -> my_seat:Seat.t
  -> summoning_sick_ids:Int.Set.t
  -> View.t
  -> Quadrille_protocol.Ids.Card_instance_id.t list * Quadrille_protocol.Seat.t list

(** Convert protocol attack assignments back into a [Bot_macros.Macro.Declare_attack]. *)
val attack_assignments_to_macro
  :  mapping:Seat_mapping.t
  -> my_seat:Seat.t
  -> View.t
  -> Quadrille_protocol.Action.Attack_assignment.t list
  -> Bot_macros.Macro.t option

(** Extract public deeds from recent visible log entries for [Social_ledger] reconciliation. *)
val extract_public_deeds
  :  mapping:Seat_mapping.t
  -> players:View.Player_view.t list
  -> Visible_log_entry.t list
  -> Quadrille_protocol.Table_talk.Public_deed.t list

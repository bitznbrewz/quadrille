open! Core
open Quadrille_protocol

(** Non-binding political pact, coalition, and grudge policy layer over
    [Table_talk.Social_ledger.t]. Strictly aligned with [Table_talk] deed reconciliation
    semantics, and kept orthogonal to raw [Bot_state_eval] so Phase 3 SO-ISMCTS never
    double-counts political rewards in leaf values. *)

(** True when [self] has an active deal at [view.turn] that forbids attacking [target]
    ([Truce], [Dont_attack_me], [Custom], [Attack_seat] protecting the proposer regardless
    of whether the target died, or a [Help_stop] coalition partner while the coalition
    target is still alive). *)
val is_attack_restricted
  :  Table_talk.Social_ledger.t
  -> view:View.Seat_view.t
  -> self:Seat.t
  -> target:Seat.t
  -> bool

(** True when [self] has an active deal at [view.turn] that protects [target]'s board from
    destruction ([Truce], [Custom], directional [Spare_board], or active coalition
    partner). *)
val is_board_protected
  :  Table_talk.Social_ledger.t
  -> view:View.Seat_view.t
  -> self:Seat.t
  -> target:Seat.t
  -> bool

(** Seats targeted by active [Help_stop] or [Attack_seat] coalitions involving [self]. *)
val coalition_targets
  :  Table_talk.Social_ledger.t
  -> view:View.Seat_view.t
  -> self:Seat.t
  -> Seat.Set.t

(** True if [self] holds a recorded culprit grudge against [seat]. *)
val has_grudge_against : Table_talk.Social_ledger.t -> Seat.t -> bool

(** Additive targeting/attack preference adjustment for directing hostile action (attack,
    targeted removal, or stack interaction) at [target]. Applies a large penalty to
    pact-protected allies unless [is_game_winning] is true, and a bonus for coalition
    targets and grudge culprits. *)
val hostile_action_adjustment
  :  Table_talk.Social_ledger.t
  -> view:View.Seat_view.t
  -> self:Seat.t
  -> target:Seat.t
  -> kind:[ `Attack | `Remove_permanent | `Harm_stack ]
  -> is_game_winning:bool
  -> float

(** Political adjustment for casting a creature board wipe, checking every opponent seat
    whose creatures would be destroyed (penalizing breaking active [Truce] / [Spare_board]
    / [Custom] pacts with allies that control creatures). *)
val board_wipe_adjustment
  :  Table_talk.Social_ledger.t
  -> view:View.Seat_view.t
  -> self:Seat.t
  -> float

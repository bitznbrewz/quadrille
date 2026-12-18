open! Core
open Quadrille_protocol
open Cr_types

(** CR 614–616 Replacement and Prevention Effects engine.
    Enforces CR 614.5 (each replacement effect applies at most once per event)
    and CR 616.1 (affected player / controller orders multiple applicable effects). *)

module Event_kind : sig
  type t =
    | Gain_life of
        { seat : Seat.t
        ; amount : int
        }
    | Lose_life of
        { seat : Seat.t
        ; amount : int
        }
    | Deal_damage of
        { source_id : Ids.Card_instance_id.t option
        ; target : Action.Target.t
        ; amount : int
        ; is_combat : bool
        }
    | Enters_battlefield of
        { obj_id : Ids.Card_instance_id.t
        ; controller : Seat.t
        ; types : Card.Card_type.t list
        ; tapped : bool
        ; extra_counters : (Counter_kind.t * int) list
        }
    | Zone_change of
        { obj_id : Ids.Card_instance_id.t
        ; owner : Seat.t
        ; is_commander : bool
        ; from_zone : Zone.t
        ; to_zone : Zone.t
        }
    | Untap_permanent of
        { obj_id : Ids.Card_instance_id.t
        ; controller : Seat.t
        ; is_untap_step : bool
        ; stun_counters : int
        }
    | Extra_turn of { seat : Seat.t }
  [@@deriving sexp, compare, equal]

  val affected_seat : t -> Seat.t
end

module Side_effect : sig
  type t =
    | Remove_stun_counter of Ids.Card_instance_id.t
    | Transfer_control_to_opponent of Ids.Card_instance_id.t
    | Draw_for_prevented_damage of
        { attacker_controller : Seat.t
        ; defender : Seat.t
        ; amount : int
        }
    | Pay_life_for_untapped_etb of
        { seat : Seat.t
        ; amount : int
        }
  [@@deriving sexp, compare, equal]
end

module Rule : sig
  type kind =
    | Double_life_gain of { seat : Seat.t }
    | Bonus_life_gain of
        { seat : Seat.t
        ; bonus : int
        }
    | Prevent_life_change of { seat : Seat.t }
    | Prevent_all_damage_to_player of { seat : Seat.t }
    | Prevent_all_combat_damage
    | Prevent_damage_to_object_and_donate of { obj_id : Ids.Card_instance_id.t }
    | Prevent_combat_damage_from_object_and_draw of
        { obj_id : Ids.Card_instance_id.t
        ; controller : Seat.t
        }
    | Opponents_creatures_enter_tapped of { controller : Seat.t }
    | Opponents_artifacts_and_creatures_enter_tapped of { controller : Seat.t }
    | Self_enters_tapped of { obj_id : Ids.Card_instance_id.t }
    | Self_enters_with_counters of
        { obj_id : Ids.Card_instance_id.t
        ; kind : Counter_kind.t
        ; count : int
        }
    | Self_enters_under_opponent_control of
        { obj_id : Ids.Card_instance_id.t
        ; new_controller : Seat.t
        }
    | Replace_graveyard_with_exile_all
    | Replace_object_gy_with_exile of { obj_id : Ids.Card_instance_id.t }
    | Exile_on_leaving_stack of { obj_id : Ids.Card_instance_id.t }
    | Commander_hand_or_library_to_cz
    | Stun_counter_replaces_untap
    | Skip_untap_step_for_object of { obj_id : Ids.Card_instance_id.t }
    | Skip_opponent_extra_turns of { controller : Seat.t }
  [@@deriving sexp, compare, equal]

  type t =
    { id : Effect_id.t
    ; label : string
    ; kind : kind
    }
  [@@deriving sexp, compare, equal]
end

module Outcome : sig
  type t =
    | Proceed of
        { event : Event_kind.t
        ; applied_labels : string list
        ; side_effects : Side_effect.t list
        }
    | Prevented of
        { applied_labels : string list
        ; side_effects : Side_effect.t list
        }
  [@@deriving sexp, compare, equal]
end

(** Distinct outcomes of the complete prevention effects applicable to an
    assigned combat hit. The affected player or permanent's controller selects
    among alternatives before the simultaneous damage event. *)
val combat_preventions
  :  rules:Rule.t list
  -> source_id:Ids.Card_instance_id.t
  -> target:Action.Target.t
  -> amount:int
  -> (string * Side_effect.t list) list

(** Applies all matching replacement/prevention effects to [event] until no unapplied
    effect matches (CR 614.5 + CR 616.1).
    When multiple replacement effects apply simultaneously, [choose_next] selects
    which one the affected player applies first (defaults to lowest [Effect_id.t],
    or prefers additive before multiplicative for life gain). *)
val apply
  :  ?choose_next:(affected:Seat.t -> Rule.t list -> Rule.t)
  -> rules:Rule.t list
  -> Event_kind.t
  -> Outcome.t

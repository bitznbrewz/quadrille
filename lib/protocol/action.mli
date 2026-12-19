open! Core

(** Hybrid Factored Action Protocol:
    - Enumerated legal top-level actions with auto-mana solver constraints
    - Structured combat declarations validated deterministically by the engine
    - Standing yield predicates for Tier-0 engine priority compression *)

module Target : sig
  type t =
    | Player of Seat.t
    | Permanent of Ids.Card_instance_id.t
    | Stack_item of Ids.Stack_item_id.t
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Standing_yield : sig
  type t =
    | Until_my_turn
    | Until_combat
    | Wake_on_high_leverage
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Mana_constraint : sig
  type t = { leave_open : Card.Color.t list }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Legal_choice : sig
  type t =
    | Pass
    | Play_land of
        { card_id : Ids.Card_instance_id.t
        ; card_name : string
        }
    | Cast_spell of
        { card_id : Ids.Card_instance_id.t
        ; card_name : string
        ; from_command_zone : bool
        ; effective_mana_value : int
        ; target : Target.t option
        }
    | Special_action of
        { card_id : Ids.Card_instance_id.t
        ; card_name : string
        ; action : [ `Foretell | `Suspend of int ]
        ; cost : string
        }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  val describe : t -> string
end

module Attack_assignment : sig
  type t =
    { attacker : Ids.Card_instance_id.t
    ; defender : Seat.t
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Block_assignment : sig
  type t =
    { blocker : Ids.Card_instance_id.t
    ; attacker : Ids.Card_instance_id.t
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Prompt_kind : sig
  type t =
    | Priority of Legal_choice.t list
    | Declare_attackers of
        { eligible_attackers : Ids.Card_instance_id.t list
        ; legal_defenders : Seat.t list
        }
    | Declare_blockers of
        { incoming_attackers : Ids.Card_instance_id.t list
        ; eligible_blockers : Ids.Card_instance_id.t list
        }
    | Choose_options of
        { header : string
        ; min_choices : int
        ; max_choices : int
        ; options : string list
        }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  (** Shared by the engine and pilots to distinguish an optional multi-card
      library search from other decisions that permit zero selections. *)
  val multi_card_search_header : string

  (** A feasible set of indices for constrained multi-card payments.
      The suggestion is public to the choosing player and never binding. *)
  val suggested_prefix : string
  val suggested_options : min_choices:int -> max_choices:int -> string list -> int list option
end

(** Strictly rules-side actions submitted by an agent. Cannot carry speech. *)
type t =
  | Pass of { standing_yield : Standing_yield.t option }
  | Choose_legal_index of
      { index : int
      ; mana_constraint : Mana_constraint.t option
      }
  | Declare_attackers of Attack_assignment.t list
  | Declare_blockers of Block_assignment.t list
  | Choose_option_indices of int list
[@@deriving sexp, bin_io, compare, equal, hash, yojson]

(** Ordered follow-up step in a main-phase turn plan executed sequentially by
    [Match_runner] while the stack stays empty and no opponent intervenes. *)
module Turn_plan_step : sig
  type action := t

  type t =
    | Play_or_cast of
        { card_id : Ids.Card_instance_id.t
        ; target : Target.t option
        ; mana_constraint : Mana_constraint.t option
        }
    | Pass of { standing_yield : Standing_yield.t option }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  (** Resolve a planned step against the engine's current legal priority choices.
      Returns [None] if the card is no longer playable/castable or target is ambiguous,
      signaling [Match_runner] to abort the plan and fall back to a live decision. *)
  val resolve_in_choices : t -> Legal_choice.t list -> action option
end

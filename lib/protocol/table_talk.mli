open! Core

(** Strictly non-binding Commander table talk.
    Separated at the type level from [Action.t] so speech can never directly
    mutate or bind rules-engine state. *)

module Trigger : sig
  type t =
    | Start_of_turn of { active : Seat.t }
    | Attack_bargaining of { attacker : Seat.t }
    | High_leverage_stack of
        { caster : Seat.t
        ; spell_name : string
        }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Public_utterance : sig
  type t =
    { seq : Ids.Event_seq.t
    ; turn : int
    ; speaker : Seat.t
    ; trigger : Trigger.t
    ; text : string
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

(** CICERO-inspired intent grounding: [private_plan] is stored strictly in the
    server's audit/replay log and NEVER transmitted to other seats. *)
module Submission : sig
  type t =
    | Silent
    | Speak of
        { text : string
        ; private_plan : string option
        }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  (** Enforces UTF-8 safe length cap so table talk stays punchy and token-bounded. *)
  val sanitize : max_chars:int -> t -> t

  (** Detects phrase-echoing against recent table utterances via word 3-gram overlap. *)
  val is_echo : recent:Public_utterance.t list -> candidate:string -> bool
end

module Deal_status : sig
  type t =
    | Active
    | Honored
    | Broken
    | Expired
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Deal_entry : sig
  type t =
    { proposer : Seat.t
    ; counterparty : Seat.t
    ; summary : string
    ; turn_made : int
    ; status : Deal_status.t
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

(** Private per-seat social/reputation ledger (never shared across seats). *)
module Social_ledger : sig
  type t =
    { trust_scores : (Seat.t * float) list
    ; threat_scores : (Seat.t * float) list
    ; active_deals : Deal_entry.t list
    ; grudges : (Seat.t * string) list
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  val empty : self:Seat.t -> t
  val adjust_trust : t -> Seat.t -> delta:float -> t
  val add_grudge : t -> Seat.t -> reason:string -> t
  val trust_of : t -> Seat.t -> float
  val to_prompt_text : t -> string
end

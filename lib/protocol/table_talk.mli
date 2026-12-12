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
    | Deal_reply of
        { proposer : Seat.t
        ; offer_text : string
        ; allow_counter : bool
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

  (** Truncate to at most [max_bytes] without slicing inside a multi-byte UTF-8 sequence. *)
  val utf8_safe_prefix : string -> max_bytes:int -> string

  (** Enforces UTF-8 safe length cap so table talk stays punchy and token-bounded. *)
  val sanitize : max_chars:int -> t -> t

  (** Detects phrase-echoing against recent table utterances via word 3-gram overlap. *)
  val is_echo : recent:Public_utterance.t list -> candidate:string -> bool
end

module Deal_kind : sig
  type t =
    | Truce
    | Dont_attack_me
    | Attack_seat of { target : Seat.t }
    | Spare_board
    | Help_stop of { target : Seat.t }
    | Custom
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  val to_short_string : t -> string
  val of_string_and_target : kind_str:string -> focus_seat:Seat.t option -> t
end

module Deal_intent : sig
  type t =
    | Banter
    | Propose of
        { to_seat : Seat.t option
        ; kind : Deal_kind.t
        ; summary : string
        ; duration_turns : int
        }
    | Accept of { proposer : Seat.t }
    | Decline of { proposer : Seat.t }
    | Counteroffer of
        { to_seat : Seat.t
        ; kind : Deal_kind.t
        ; summary : string
        ; duration_turns : int
        }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  (** Fallback classifier for text-only agents that do not emit structured JSON intent. *)
  val infer_from_text
    :  speaker:Seat.t
    -> trigger:Trigger.t
    -> text:string
    -> t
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
    ; kind : Deal_kind.t
    ; summary : string
    ; turn_made : int
    ; expires_turn : int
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
    ; past_deals : Deal_entry.t list
    ; grudges : (Seat.t * string) list
    ; last_reconciled_seq : int
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  val empty : self:Seat.t -> t
  val adjust_trust : t -> Seat.t -> delta:float -> t
  val add_grudge : t -> Seat.t -> reason:string -> t
  val record_deal : t -> Deal_entry.t -> t
  val trust_of : t -> Seat.t -> float

  (** Reconcile active non-binding commitments against actual [recent_public_log] deeds
      and turn expiration. Returns the updated ledger plus any newly Honored, Broken,
      or Expired deals with optional culprit seat and explanation. *)
  val reconcile_with_public_log
    :  t
    -> self:Seat.t
    -> current_turn:int
    -> recent_public_log:string list
    -> t * (Deal_entry.t * Seat.t option * string) list

  val to_prompt_text : t -> string
end

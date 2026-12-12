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

  (** Conservative fallback for text-only seats without structured JSON/RPC intent.
      Never produces [Accept], [Propose], or [Counteroffer] from free text; returns
      [Decline] on explicit refusal in a [Deal_reply] window and [Banter] otherwise. *)
  val infer_from_text : trigger:Trigger.t -> text:string -> t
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
    ; created_seq : int
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

(** Structured public deed extracted either from authoritative [Event.t list]
    or hardened [recent_public_log] parsing. *)
module Public_deed : sig
  type t =
    | Combat_damage of
        { seq : int
        ; attacker : Seat.t
        ; victim : Seat.t
        ; amount : int
        }
    | Destroyed_permanent of
        { seq : int
        ; actor : Seat.t
        ; victim : Seat.t
        ; card_name : string
        ; spell_name : string
        }
    | Countered_spell of
        { seq : int
        ; actor : Seat.t
        ; victim : Seat.t
        ; card_name : string
        }
    | Spell_damage of
        { seq : int
        ; actor : Seat.t
        ; victim : Seat.t
        ; amount : int
        ; spell_name : string
        }
  [@@deriving sexp, compare, equal]

  val seq : t -> int
  val actor_victim_desc : t -> Seat.t * Seat.t * string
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

  (** Like [record_deal], also returning any older active deal evicted by the cap
      (marked [Expired]) so the runner can emit a resolution audit event. *)
  val record_deal_with_evicted : t -> Deal_entry.t -> t * Deal_entry.t list

  (** Apply an authoritative deal status verdict (delivered by [Match_runner] or RPC)
      to a seat's private ledger without re-parsing text logs. *)
  val apply_deal_verdict
    :  t
    -> self:Seat.t
    -> deal:Deal_entry.t
    -> culprit:Seat.t option
    -> reason:string
    -> t

  val trust_of : t -> Seat.t -> float

  (** Reconcile active non-binding commitments against structured public deeds
      (ignoring any deed with [seq <= deal.created_seq]) and turn expiration. *)
  val reconcile_with_deeds
    :  t
    -> self:Seat.t
    -> current_turn:int
    -> max_seq:int
    -> deeds:Public_deed.t list
    -> t * (Deal_entry.t * Seat.t option * string) list

  (** Reconcile active non-binding commitments against [recent_public_log] deeds
      and turn expiration. Optional [active_seat] is used only when no subsequent
      turn header follows the [Combat:] line in the window. *)
  val reconcile_with_public_log
    :  ?active_seat:Seat.t
    -> t
    -> self:Seat.t
    -> current_turn:int
    -> recent_public_log:string list
    -> t * (Deal_entry.t * Seat.t option * string) list

  val to_prompt_text : t -> string
end

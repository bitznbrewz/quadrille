open! Core
open Quadrille_protocol
open Quadrille_rules

(** Executable deterministic record-and-replay journal for [Cr_engine] matches and live
    VTT [Rules_session] games. Captures the full initial pod setup (decks, seed, game_id,
    max_turns, enable_talk) plus every external step applied to [Cr_engine] so any match
    can be deterministically re-executed offline with full runtime invariants enabled and
    verified to a bit-identical engine gameplay event digest. *)

module Recorded_step : sig
  type t =
    | Advance_talk of { trigger : Table_talk.Trigger.t }
    | Action_step of
        { seat : Seat.t
        ; action : Action.t
        ; expected_ok : bool
        }
    | Talk_step of
        { seat : Seat.t
        ; trigger : Table_talk.Trigger.t
        ; submission : Table_talk.Submission.t
        ; intent : Table_talk.Deal_intent.t option
        }
    | Reveal_card of
        { card_id : Ids.Card_instance_id.t
        ; viewer : Seat.t
        ; at_prompt : bool
        }
    | Set_standing_yield of
        { seat : Seat.t
        ; standing_yield : Action.Standing_yield.t option
        ; at_prompt : bool
        }
    | Set_hold_priority of
        { seat : Seat.t
        ; hold_priority : bool
        ; at_prompt : bool
        }
  [@@deriving sexp, compare, equal, yojson]
end

(** Check the recorded inputs as well as the emitted events. Two different
    private decisions may have an identical event trace. *)
val compute_step_digest : Recorded_step.t list -> string

(** Returns [false] only for runner-injected audit/telemetry payloads
    ([Decision_recorded], [Deal_agreed], [Deal_status_changed]) and [true] for all
    deterministic [Cr_engine] gameplay event payloads. *)
val is_engine_gameplay_payload : Event.Payload.t -> bool

(** Extract the canonical deterministic [(turn, payload)] trace for all engine gameplay
    events, normalizing [Talk_spoken]'s [utterance.seq] to its 1-based engine gameplay
    sequence index so runner-injected audit events cannot shift sequence numbers during
    standalone [Cr_engine] verification. *)
val engine_event_trace : Event.t list -> (int * Event.Payload.t) list

(** Compute the hex MD5 digest over [engine_event_trace events]. *)
val compute_event_digest : Event.t list -> string

(** Snapshot digests carry a version because the room stores only a
    checksum. Use [legacy_counters] only for unversioned historical rooms. *)
val snapshot_digest : legacy_counters:bool -> (int * Event.Payload.t) list -> string

module Face_down_id_encoding : sig
  type t =
    | Physical_legacy
    | Shared_card_allocator
    | Disjoint_public_ids_v1
    | Disjoint_public_ids
    | Disjoint_public_ids_v2
  [@@deriving sexp, compare, equal, yojson]
end

type t =
  { game_id : Ids.Game_id.t
  ; seed : int
  ; max_turns : int
  ; enable_talk : bool
  ; opening_mulligans : bool
  ; round_mulligans : bool
      (** Paid redraws require bottoming before the next declaration. Older
          journals encoded a Keep at the same index as the first card. *)
  ; public_face_down_ids : bool
      (** Journals recorded after opaque face-down public IDs were introduced
          store projected combat IDs directly. *)
  ; face_down_id_encoding : Face_down_id_encoding.t option
      (** Explicit allocator/encoding version for face-down public IDs across
          journal generations. [None] allows backwards-compatible replay of
          unversioned physical-legacy and shared-allocator journals. *)
  ; legacy_pre_track_b_until_step : int option
      (** Step boundary [0 .. cutoff-1] replayed under pre-Track-B card/reservation
          compatibility when an unversioned legacy save is restored and continued under
          current rules. [None] for all new journals. *)
  ; extra_defs : (string * Cr_card_dsl.Card_def.t) list
  ; decks : (Seat.t * Deck.t) list
  ; steps : Recorded_step.t list
  ; expected_outcome : Event.Game_outcome.t option
  (** [Some outcome] for completed matches; [None] for mid-game VTT snapshots. *)
  ; events : Event.t list
  ; engine_event_count : int
  ; final_event_digest : string
  ; step_digest : string option
        (** Checksum of recorded inputs, absent in legacy journals. Some choices
            have no separate event in the gameplay digest. *)
  }
[@@deriving sexp, yojson]

module Recorder : sig
  type journal := t
  type t

  val create
    :  game_id:Ids.Game_id.t
    -> seed:int
    -> max_turns:int
    -> enable_talk:bool
    -> ?opening_mulligans:bool
    -> decks:(Seat.t * Deck.t) list
    -> unit
    -> t

  val set_extra_defs : t -> (string * Cr_card_dsl.Card_def.t) list -> unit
  val set_face_down_id_encoding : t -> Face_down_id_encoding.t -> unit
  val set_legacy_pre_track_b_until_step : t -> int option -> unit

  val record_advance_talk : t -> trigger:Table_talk.Trigger.t -> unit
  val record_action : t -> seat:Seat.t -> action:Action.t -> expected_ok:bool -> unit

  val record_talk
    :  t
    -> seat:Seat.t
    -> trigger:Table_talk.Trigger.t
    -> submission:Table_talk.Submission.t
    -> ?intent:Table_talk.Deal_intent.t
    -> unit
    -> unit

  val record_reveal
    :  t
    -> ?at_prompt:bool
    -> card_id:Ids.Card_instance_id.t
    -> viewer:Seat.t
    -> unit
    -> unit

  val record_standing_yield
    :  t
    -> ?at_prompt:bool
    -> seat:Seat.t
    -> standing_yield:Action.Standing_yield.t option
    -> unit
    -> unit

  val record_hold_priority
    :  t
    -> ?at_prompt:bool
    -> seat:Seat.t
    -> hold_priority:bool
    -> unit
    -> unit

  (** Return the recorded steps in chronological order without hashing events. *)
  val steps : t -> Recorded_step.t list

  (** Snapshot the recorded steps and events into an immutable [Replay_journal.t].
      Non-destructive: recording may continue afterwards. *)
  val finalize
    :  ?expected_outcome:Event.Game_outcome.t
    -> ?extra_defs:(string * Cr_card_dsl.Card_def.t) list
    -> events:Event.t list
    -> t
    -> journal
end

module Verify_report : sig
  type t =
    { game_id : Ids.Game_id.t
    ; seed : int
    ; steps_replayed : int
    ; engine_event_count : int
    ; digest : string
    ; outcome : Event.Game_outcome.t option
    ; stats : Engine_intf.Engine_stats.t
    }
  [@@deriving sexp, compare, equal, yojson]

  val to_summary_string : t -> string
end

(** Apply a single recorded step against a live [Cr_engine.t], maintaining the
    [in_talk_window] state across consecutive talk steps. Shared by [verify] and
    live VTT [Rules_session.restore]. *)
val apply_recorded_step
  :  round_mulligans:bool
  -> ?public_face_down_ids:bool
  -> Cr_engine.t
  -> in_talk_window:bool ref
  -> idx:int
  -> Recorded_step.t
  -> (unit, string) Result.t

(** Deterministically re-execute all recorded steps through a fresh [Cr_engine] instance
    (with runtime invariants enabled by default) and assert exact outcome, engine event
    trace, and digest equality. *)
val verify : ?check_invariants:bool -> t -> (Verify_report.t, string) Result.t

module Loaded_file : sig
  type journal := t

  type t =
    | Journal of journal
    | Legacy_events of Event.t list
end

val save_file : string -> t -> unit
val load_file : string -> (Loaded_file.t, string) Result.t

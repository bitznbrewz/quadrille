(** Live Rules-Enforced game session wrapping [Quadrille_rules.Cr_engine.t],
    native [Quadrille_pod] bot pilots, hidden-information-safe [View.t] projection,
    and [Protocol.Rules_state_view.t] projection. *)

open! Core
open Async
open Quadrille_table

module Bot_spec : sig
  type t =
    { persona : Protocol.Bot_persona.t
    ; engine : Protocol.Bot_engine.t
    ; sparky_config : Bot_seat.Sparky_config.t
    }
end

module Seat_setup : sig
  type t =
    { seat : Seat.t
    ; name : string
    ; deck : Rules_deck.prepared_deck
    ; bot : Bot_spec.t option
    }
end

module Persist_event : sig
  type t =
    | Steps of
        { steps : Quadrille_pod.Replay_journal.Recorded_step.t list
        ; version : int
        }
    | Chat of
        { after_step_count : int
        ; after_engine_event_seq : int option
        ; seat : Seat.t
        ; message : string
        ; version : int
        }
    | Bot_paused of
        { seat : Seat.t
        ; paused : bool
        }
    | Finished of
        { outcome : Quadrille_protocol.Event.Game_outcome.t
        ; version : int
        }
end

module Persisted_state : sig
  module Sparky_config_wire : sig
    type t =
      { host : string
      ; port : int
      ; model : string
      ; http_timeout_ms : float
      ; cooldown_ms : float
      }
    [@@deriving sexp_of, compare, equal, yojson]

    val of_config : Bot_seat.Sparky_config.t -> t
  end

  module Deck_wire : sig
    type t =
      { deck : Quadrille_rules.Deck.t
      ; card_art : (string * Card_ref.t) list
      ; commander_name : string
      ; deck_name : string
      }
    [@@deriving sexp_of, compare, equal, yojson]

    val of_prepared : Rules_deck.prepared_deck -> t
    val to_prepared : t -> Rules_deck.prepared_deck
  end

  module Bot_wire : sig
    type t =
      { persona : Protocol.Bot_persona.t
      ; engine : Protocol.Bot_engine.t
      ; sparky_config : Sparky_config_wire.t
      ; paused : bool
      }
    [@@deriving sexp_of, compare, equal, yojson]
  end

  module Seat_wire : sig
    type t =
      { seat : Seat.t
      ; name : string
      ; deck : Deck_wire.t
      ; bot : Bot_wire.t option
      }
    [@@deriving sexp_of, compare, equal, yojson]
  end

  module Chat_message : sig
    type t =
      { after_step_count : int
      ; after_engine_event_seq : int option
      ; seat : Seat.t
      ; message : string
      }
    [@@deriving sexp_of, compare, equal, yojson]
  end

  type t =
    { seed : int
    ; max_turns : int
    ; initial_version : int
    ; current_version : int option
    ; initial_log_id : int
    ; seats : Seat_wire.t list
    ; extra_defs : (string * Quadrille_rules.Cr_card_dsl.Card_def.t) list
    ; steps : Quadrille_pod.Replay_journal.Recorded_step.t list
    ; chat_messages : Chat_message.t list
    ; expected_outcome : Quadrille_protocol.Event.Game_outcome.t option
    ; round_mulligans : bool
    ; face_down_id_encoding : Quadrille_pod.Replay_journal.Face_down_id_encoding.t option
    ; legacy_pre_track_b_until_step : int option
    ; snapshot_step_count : int option
    ; snapshot_step_digest : string option
    ; snapshot_engine_event_count : int option
    ; snapshot_event_digest : string option
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

type t

val create
  :  room_code:string
  -> seed:int
  -> ?max_turns:int
  -> ?initial_version:int
  -> ?initial_log_id:int
  -> ?bot_think_delay:Time_ns.Span.t
  -> ?extra_defs:Quadrille_rules.Cr_card_dsl.Card_def.t String.Map.t
  -> seats:Seat_setup.t list
  -> on_update:(new_logs:Log_entry.t list -> unit)
  -> on_bots_changed:(unit -> unit)
  -> ?on_persist_event:(Persist_event.t -> unit)
  -> unit
  -> (t, string) Deferred.Result.t

(** Deterministically restore a live [Rules_session.t] from a persisted snapshot +
    recorded steps, recreating all bot pilots and replaying [Cr_engine] to the exact
    pre-restart state. *)
val restore
  :  room_code:string
  -> ?bot_think_delay:Time_ns.Span.t
  -> ?start_bots_auto_paused:bool
  -> ?resolve_sparky_config:
       (Persisted_state.Sparky_config_wire.t -> Bot_seat.Sparky_config.t)
  -> persisted:Persisted_state.t
  -> on_update:(new_logs:Log_entry.t list -> unit)
  -> on_bots_changed:(unit -> unit)
  -> ?on_persist_event:(Persist_event.t -> unit)
  -> unit
  -> (t, string) Deferred.Result.t

val version : t -> int
val phase : t -> Protocol.Rules_game_phase.t
val is_closed : t -> bool
val has_pending_prompt : t -> bool
val full_log_for_viewer : t -> Viewer.t -> Visible_log_entry.t list
val bot_infos : t -> Protocol.Bot_seat_info.t list
val is_bot_seat : t -> Seat.t -> bool

(** Project the live CR engine state into a compact interned tabletop [View.t],
    strictly respecting hidden information (opponents' hands and all libraries
    are never interned into [catalog]). *)
val project_view_interned
  :  catalog:View.Card_catalog.t
  -> viewer:Viewer.t
  -> t
  -> View.t * Card_catalog_entry.t list

(** Broadcast-local snapshot of viewer-independent public rules metadata
    (per-seat open mana, mana pools, alive flags, combat, mulligan status) so
    multi-client room broadcasts compute public totals once per revision. *)
module Public_rules_snapshot : sig
  type t
end

val public_rules_snapshot : t -> Public_rules_snapshot.t

(** Project the Rules-Enforced prompt, priority, mana, and combat metadata for [viewer].
    Each undecided seat receives its own opening prompt. After mulligans only
    the currently awaiting seat receives a prompt and playable card IDs. *)
val project_rules_state
  :  viewer:Viewer.t
  -> seats_readiness:Protocol.Rules_seat_readiness.t list
  -> ?recovery_notice:Protocol.Room_recovery_notice.t
  -> ?public_snapshot:Public_rules_snapshot.t
  -> t
  -> Protocol.Rules_state_view.t

(** Advance the rules engine through auto-passes, table-talk windows, and bot turns
    until a human decision is needed, a bot is paused, the session is closed, or
    the game finishes. All unpaused bots complete opening decisions independently
    of the humans and paused bots. Serialized against re-entrancy. *)
val advance_until_human_or_done : t -> unit Deferred.t

(** Trigger [advance_until_human_or_done] asynchronously without blocking the caller. *)
val schedule_advance : t -> unit

(** Read-only payment estimate for the acting seat's current priority choice. *)
val preview_payment
  :  t
  -> seat:Seat.t
  -> decision_id:int
  -> Protocol.Payment_request.t
  -> (Protocol.Payment_preview.t, string) Result.t

(** Apply a response to the [decision_id] from this seat's pending rules
    prompt. Repeated or stale submissions are rejected before interpreting
    any indices, writing replay steps or advancing the game. *)
val apply_human_action
  :  t
  -> seat:Seat.t
  -> decision_id:int
  -> Protocol.Rules_action.t
  -> (unit, string) Result.t

(** Set or clear a seat's standing yield policy. When setting [Some y] while the seat
    is currently awaiting a [Priority] prompt, immediately passes priority with that
    standing yield and resumes the advance loop. *)
val set_standing_yield
  :  t
  -> seat:Seat.t
  -> Protocol.Rules_standing_yield.t option
  -> (unit, string) Result.t

(** Toggle whether the CR engine holds priority for [seat] instead of auto-passing. *)
val set_hold_priority : t -> seat:Seat.t -> bool -> (unit, string) Result.t

val pause_bot : t -> Seat.t -> (unit, string) Result.t
val resume_bot : t -> Seat.t -> (unit, string) Result.t
val pause_all_bots : t -> unit
val resume_auto_paused_bots : t -> bool
val add_chat_message : t -> seat:Seat.t -> message:string -> (unit, string) Result.t

(** Export a deterministic executable replay journal capturing the session's
    initial setup and every rules action, talk speech, standing yield, and
    priority-hold step executed so far. *)
val export_replay_journal : t -> Quadrille_pod.Replay_journal.t

(** Export a complete serializable snapshot of the live session (decks, card art,
    bot specs, pause flags, extra card defs, recorded steps, chat messages, and
    expected outcome) suitable for atomic room persistence across server restarts. *)
val export_persisted_state : t -> Persisted_state.t

(** Deterministically re-execute and verify an exported [Replay_journal.t]
    through [Cr_engine] with runtime invariants enabled by default. *)
val verify_replay_journal
  :  ?check_invariants:bool
  -> Quadrille_pod.Replay_journal.t
  -> (Quadrille_pod.Replay_journal.Verify_report.t, string) Result.t

val close : t -> unit

module For_testing : sig
  (** Read-only accessor for a bot seat's tracked London-bottomed opening cards. *)
  val bot_opening_bottomed_cards : t -> Seat.t -> Quadrille_protocol.Card.Oracle_card.t list

  (** Read-only accessor for a bot seat's active [Social_ledger.t]. *)
  val bot_social_ledger : t -> Seat.t -> Quadrille_protocol.Table_talk.Social_ledger.t option

  (** Record a public deal across all seated bot ledgers via the live session dispatcher. *)
  val record_public_deal : t -> Quadrille_protocol.Table_talk.Deal_entry.t -> unit
end

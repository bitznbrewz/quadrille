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
  -> unit
  -> (t, string) Deferred.Result.t

val version : t -> int
val phase : t -> Protocol.Rules_game_phase.t
val is_closed : t -> bool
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

(** Project the Rules-Enforced prompt, priority, mana, and combat metadata for [viewer].
    [pending_prompt] and [playable_card_ids] are populated ONLY when [viewer] is the
    currently awaiting seat. *)
val project_rules_state
  :  viewer:Viewer.t
  -> seats_readiness:Protocol.Rules_seat_readiness.t list
  -> t
  -> Protocol.Rules_state_view.t

(** Advance the rules engine through auto-passes, table-talk windows, and bot turns
    until a human decision is needed, a bot is paused, the session is closed, or
    the game finishes. Serialized against re-entrancy. *)
val advance_until_human_or_done : t -> unit Deferred.t

(** Trigger [advance_until_human_or_done] asynchronously without blocking the caller. *)
val schedule_advance : t -> unit

(** Apply a human player's [Protocol.Rules_action.t], flush resulting events, notify
    observers, and resume the advance loop. *)
val apply_human_action : t -> seat:Seat.t -> Protocol.Rules_action.t -> (unit, string) Result.t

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
val resume_auto_paused_bots : t -> unit
val add_chat_message : t -> seat:Seat.t -> message:string -> (unit, string) Result.t

(** Export a deterministic executable replay journal capturing the session's
    initial setup and every rules action, talk speech, standing yield, and
    priority-hold step executed so far. *)
val export_replay_journal : t -> Quadrille_pod.Replay_journal.t

(** Deterministically re-execute and verify an exported [Replay_journal.t]
    through [Cr_engine] with runtime invariants enabled by default. *)
val verify_replay_journal
  :  ?check_invariants:bool
  -> Quadrille_pod.Replay_journal.t
  -> (Quadrille_pod.Replay_journal.Verify_report.t, string) Result.t

val close : t -> unit

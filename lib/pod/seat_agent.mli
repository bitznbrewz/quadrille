open! Core
open Async
open Quadrille_protocol

module Decision_meta : sig
  type t =
    { source : Event.Decision_source.t
    ; finish_reason : string option
    ; latency_ms : float
    ; prompt_tokens : int
    ; cached_tokens : int
    ; completion_tokens : int
    ; reasoning_tokens : int
    ; queued_plan : Action.Turn_plan_step.t list
    }
  [@@deriving sexp]

  val heuristic : ?latency_ms:float -> unit -> t
  val planned_batch : unit -> t
  val timeout : latency_ms:float -> t
end

module Speak_result : sig
  type t =
    { submission : Table_talk.Submission.t
    ; intent : Table_talk.Deal_intent.t option
    }
  [@@deriving sexp]

  val silent : t
  val of_submission : Table_talk.Submission.t -> t
end

(** Pluggable async interface for a single seat pilot.
    Can be backed by a local Spark LLM, Gemini API, remote Async_rpc client,
    heuristic persona bot, or interactive human terminal. *)
type t =
  { name : string
  ; on_seat_assigned :
      game_id:Ids.Game_id.t
      -> seat:Seat.t
      -> deck_name:string
      -> deck_primer:string
      -> unit Deferred.t
  ; decide :
      decision_id:Ids.Decision_id.t
      -> tier:Rpc_protocol.Decision_tier.t
      -> view:View.Seat_view.t
      -> prompt:Action.Prompt_kind.t
      -> retry_error:string option
      -> (Action.t * Decision_meta.t) Deferred.t
  ; speak :
      window_id:Ids.Talk_window_id.t
      -> trigger:Table_talk.Trigger.t
      -> view:View.Seat_view.t
      -> max_chars:int
      -> Speak_result.t Deferred.t
  ; on_deal_agreed : deal:Table_talk.Deal_entry.t -> unit
  ; on_deal_status_changed :
      deal:Table_talk.Deal_entry.t -> culprit:Seat.t option -> reason:string -> unit
  ; on_game_over :
      game_id:Ids.Game_id.t
      -> outcome:Event.Game_outcome.t
      -> unit Deferred.t
  }

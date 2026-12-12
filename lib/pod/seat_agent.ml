open! Core
open Async
open Quadrille_protocol

module Decision_meta = struct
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

  let heuristic ?(latency_ms = 0.0) () =
    { source = Heuristic
    ; finish_reason = None
    ; latency_ms
    ; prompt_tokens = 0
    ; cached_tokens = 0
    ; completion_tokens = 0
    ; reasoning_tokens = 0
    ; queued_plan = []
    }
  ;;

  let planned_batch () =
    { source = Planned_batch
    ; finish_reason = None
    ; latency_ms = 0.0
    ; prompt_tokens = 0
    ; cached_tokens = 0
    ; completion_tokens = 0
    ; reasoning_tokens = 0
    ; queued_plan = []
    }
  ;;

  let timeout ~latency_ms =
    { source = Timeout_fallback
    ; finish_reason = Some "timeout"
    ; latency_ms
    ; prompt_tokens = 0
    ; cached_tokens = 0
    ; completion_tokens = 0
    ; reasoning_tokens = 0
    ; queued_plan = []
    }
  ;;
end

module Speak_result = struct
  type t =
    { submission : Table_talk.Submission.t
    ; intent : Table_talk.Deal_intent.t option
    }
  [@@deriving sexp]

  let silent = { submission = Table_talk.Submission.Silent; intent = None }
  let of_submission submission = { submission; intent = None }
end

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

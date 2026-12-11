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
    }
  ;;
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
      -> Table_talk.Submission.t Deferred.t
  ; on_game_over :
      game_id:Ids.Game_id.t
      -> outcome:Event.Game_outcome.t
      -> unit Deferred.t
  }

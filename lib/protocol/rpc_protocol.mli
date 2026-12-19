open! Core
open Async_rpc_kernel

(** Typed Jane Street [Async_rpc] and NDJSON wire protocol between the
    authoritative OCaml Commander server and isolated seat agents. *)

module Decision_tier : sig
  type t =
    | Tier_1_routine
    | Tier_2_strategic
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Server_message : sig
  type t =
    | Seat_assigned of
        { game_id : Ids.Game_id.t
        ; seat : Seat.t
        ; deck_name : string
        ; deck_primer : string
        }
    | Decision_request of
        { decision_id : Ids.Decision_id.t
        ; tier : Decision_tier.t
        ; view : View.Seat_view.t
        ; prompt : Action.Prompt_kind.t
        ; retry_error : string option
        }
    | Talk_request of
        { window_id : Ids.Talk_window_id.t
        ; trigger : Table_talk.Trigger.t
        ; view : View.Seat_view.t
        ; max_chars : int
        }
    | Game_over of
        { game_id : Ids.Game_id.t
        ; outcome : Event.Game_outcome.t
        }
    | Deal_agreed of { deal : Table_talk.Deal_entry.t }
    | Deal_status_changed of
        { deal : Table_talk.Deal_entry.t
        ; culprit : Seat.t option
        ; reason : string
        }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Client_message : sig
  type t =
    | Register_seat of
        { preferred_seat : Seat.t option
        ; agent_name : string
        }
    | Action_response of
        { decision_id : Ids.Decision_id.t
        ; action : Action.t
        }
    | Speech_response of
        { window_id : Ids.Talk_window_id.t
        ; submission : Table_talk.Submission.t
        }
    | Lookup_rules of { query : string }
    | Speech_response_with_intent of
        { window_id : Ids.Talk_window_id.t
        ; submission : Table_talk.Submission.t
        ; intent : Table_talk.Deal_intent.t option
        }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Rules_hit : sig
  type t =
    { rule_id : string
    ; title : string
    ; text : string
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

(** Jane Street [Async_rpc] typed RPC definitions (Bin_prot wire format).
    Version 2 added structured deal intents and verdicts. [submit_speech_rpc]
    stays at v2. [join_seat_rpc] v3 includes public announcements and additional
    targets in the seat view. Version 4 tracks casts and damage separately for each
    commander and includes emblems. Version 5 adds prepared spells to battlefield
    views. Version 6 adds auxiliary deck counts, Visit results and object status to
    the seat view. Clients with older response layouts fail with a
    version error. Bump this version whenever [Server_message.t] changes. *)
val join_seat_rpc
  : ( Seat.t option * string
    , Server_message.t
    , string )
      Rpc.Pipe_rpc.t

val submit_action_rpc
  : ( Seat.t * Ids.Decision_id.t * Action.t
    , (unit, string) Result.t )
      Rpc.Rpc.t

val submit_speech_rpc
  : ( Seat.t * Ids.Talk_window_id.t * Table_talk.Submission.t * Table_talk.Deal_intent.t option
    , (unit, string) Result.t )
      Rpc.Rpc.t

val lookup_rules_rpc : (string, Rules_hit.t list) Rpc.Rpc.t

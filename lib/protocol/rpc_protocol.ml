open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Async_rpc_kernel

module Decision_tier = struct
  type t =
    | Tier_1_routine
    | Tier_2_strategic
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Server_message = struct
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

module Client_message = struct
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

module Rules_hit = struct
  type t =
    { rule_id : string
    ; title : string
    ; text : string
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Join_query = struct
  type t = Seat.t option * string [@@deriving bin_io]
end

module Action_query = struct
  type t = Seat.t * Ids.Decision_id.t * Action.t [@@deriving bin_io]
end

module Speech_query = struct
  type t =
    Seat.t * Ids.Talk_window_id.t * Table_talk.Submission.t * Table_talk.Deal_intent.t option
  [@@deriving bin_io]
end

module Unit_or_error_str = struct
  type t = (unit, string) Result.t [@@deriving bin_io]
end

module Rules_hit_list = struct
  type t = Rules_hit.t list [@@deriving bin_io]
end

let join_seat_rpc =
  Rpc.Pipe_rpc.create
    ~name:"commander.join_seat"
    ~version:2
    ~bin_query:Join_query.bin_t
    ~bin_response:Server_message.bin_t
    ~bin_error:String.bin_t
    ()
;;

let submit_action_rpc =
  Rpc.Rpc.create
    ~name:"commander.submit_action"
    ~version:1
    ~bin_query:Action_query.bin_t
    ~bin_response:Unit_or_error_str.bin_t
    ~include_in_error_count:Only_on_exn
;;

let submit_speech_rpc =
  Rpc.Rpc.create
    ~name:"commander.submit_speech"
    ~version:2
    ~bin_query:Speech_query.bin_t
    ~bin_response:Unit_or_error_str.bin_t
    ~include_in_error_count:Only_on_exn
;;

let lookup_rules_rpc =
  Rpc.Rpc.create
    ~name:"commander.lookup_rules"
    ~version:1
    ~bin_query:String.bin_t
    ~bin_response:Rules_hit_list.bin_t
    ~include_in_error_count:Only_on_exn
;;

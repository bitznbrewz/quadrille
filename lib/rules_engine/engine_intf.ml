open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Quadrille_protocol

module Engine_stats = struct
  type t =
    { raw_priority_checks : int
    ; auto_passes_compressed : int
    ; decisions_requested : int
    ; tier_1_decisions : int
    ; tier_2_decisions : int
    ; talk_windows_opened : int
    ; utterances_spoken : int
    ; illegal_actions_rejected : int
    ; turns_elapsed : int
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]

  let compression_ratio t =
    if t.raw_priority_checks = 0
    then 0.0
    else Float.of_int t.auto_passes_compressed /. Float.of_int t.raw_priority_checks
  ;;
end

module Step_result = struct
  type t =
    | Needs_decision of
        { seat : Seat.t
        ; tier : Rpc_protocol.Decision_tier.t
        ; prompt : Action.Prompt_kind.t
        }
    | Needs_talk of
        { trigger : Table_talk.Trigger.t
        ; seats_to_ask : Seat.t list
        }
    | Finished of Event.Game_outcome.t
  [@@deriving sexp, compare, equal]
end

module type S = sig
  type t

  val create
    :  game_id:Ids.Game_id.t
    -> seed:int
    -> ?max_turns:int
    -> ?enable_talk:bool
    -> ?opening_mulligans:bool
    -> ?extra_defs:Cr_card_dsl.Card_def.t String.Map.t
    -> decks:(Seat.t * Deck.t) list
    -> unit
    -> (t, string) Result.t

  val game_id : t -> Ids.Game_id.t
  val deck_name : t -> Seat.t -> string
  val deck_primer : t -> Seat.t -> string
  val advance : t -> Step_result.t

  (** A deterministic action for a timed-out or exhausted bot. Uses the
      current combat restrictions and requirements. Does not apply the action. *)
  val fallback_action : t -> Action.Prompt_kind.t -> Action.t

  val apply_action : t -> Seat.t -> Action.t -> (unit, string) Result.t

  val record_speech
    :  t
    -> Seat.t
    -> Table_talk.Trigger.t
    -> Table_talk.Submission.t
    -> unit

  val record_audit_event : t -> Event.Payload.t -> unit

  val project_for_seat : t -> Seat.t -> View.Seat_view.t

  val reveal_card_to_seat
    :  t
    -> card_id:Ids.Card_instance_id.t
    -> viewer:Seat.t
    -> unit

  val events : t -> Event.t list
  val stats : t -> Engine_stats.t
end

open! Core

(** Deterministic, append-only event log for replay, analytics, and expect tests. *)

module Elimination_reason : sig
  type t =
    | Zero_life
    | Commander_damage of { from_seat : Seat.t }
    | Empty_library_draw
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Game_outcome : sig
  type t =
    | Winner of Seat.t
    | Draw_loop_detected of { state_hash : int }
    | Draw_turn_limit of
        { max_turns : int
        ; surviving_seats : (Seat.t * int) list
        }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  (** Preserve the serialized outcome while distinguishing a simultaneous
      elimination (no surviving seats) from a draw at the turn cap. *)
  val to_display_string : t -> string
end

module Decision_source : sig
  type t =
    | Llm
    | Heuristic
    | Fallback_after_error of string
    | Timeout_fallback
    | Planned_batch
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Life_change_cause : sig
  type t =
    | Combat_damage of
        { attacker : Seat.t
        ; trample : bool
        }
    | Noncombat_damage of
        { actor : Seat.t
        ; source_name : string
        ; stack_id : Ids.Stack_item_id.t option
        }
    | Effect_life_loss of
        { actor : Seat.t
        ; source_name : string
        ; stack_id : Ids.Stack_item_id.t option
        }
    | Life_payment
    | Life_gain
    | Unattributed
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Destroy_cause : sig
  type t =
    | Effect of
        { actor : Seat.t
        ; source_name : string
        ; stack_id : Ids.Stack_item_id.t option
        }
    | Lethal_noncombat_damage of
        { actor : Seat.t
        ; source_name : string
        ; stack_id : Ids.Stack_item_id.t option
        }
    | Combat_or_sba
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Resolution_deed : sig
  type t =
    | Damaged_player of
        { victim : Seat.t
        ; amount : int
        }
    | Damaged_each_opponent of { amount : int }
    | Removed_permanent of
        { victim : Seat.t
        ; card_name : string
        }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Payload : sig
  type t =
    | Game_started of
        { game_id : Ids.Game_id.t
        ; seed : int
        ; decks : (Seat.t * string) list
        }
    | Decision_recorded of
        { seat : Seat.t
        ; decision_id : Ids.Decision_id.t
        ; tier_label : string
        ; num_choices : int
        ; action_summary : string
        ; source : Decision_source.t
        ; finish_reason : string option
        ; latency_ms : float
        ; prompt_tokens : int
        ; cached_tokens : int
        ; completion_tokens : int
        ; reasoning_tokens : int
        }
    | Turn_started of
        { turn : int
        ; active : Seat.t
        }
    | Phase_changed of
        { turn : int
        ; active : Seat.t
        ; phase : Phase.t
        }
    | Card_drawn of
        { seat : Seat.t
        ; card_name_private : string
        }
    | Land_played of
        { seat : Seat.t
        ; card_id : Ids.Card_instance_id.t
        ; card_name : string
        }
    | Spell_cast of
        { seat : Seat.t
        ; stack_id : Ids.Stack_item_id.t
        ; card_name : string
        ; from_command_zone : bool
        ; target : Action.Target.t option
        }
    | Stack_resolved of
        { stack_id : Ids.Stack_item_id.t
        ; card_name : string
        ; controller : Seat.t
        ; effect_summary : string
        ; deeds : Resolution_deed.t list
        }
    | Stack_countered of
        { stack_id : Ids.Stack_item_id.t
        ; card_name : string
        ; countered_by : Seat.t
        }
    | Combat_declared of
        { attacker_seat : Seat.t
        ; attacks : Action.Attack_assignment.t list
        }
    | Blockers_declared of
        { defender_seat : Seat.t
        ; blocks : Action.Block_assignment.t list
        }
    | Combat_damage_dealt of
        { summary : string
        ; commander_damage : (Seat.t * Seat.t * int) list
        }
    | Life_changed of
        { seat : Seat.t
        ; old_life : int
        ; new_life : int
        ; reason : string
        ; cause : Life_change_cause.t
        }
    | Permanent_destroyed of
        { card_id : Ids.Card_instance_id.t
        ; card_name : string
        ; owner : Seat.t
        ; returned_to_command_zone : bool
        ; cause : Destroy_cause.t
        }
    | Auto_pass_compressed of
        { seat : Seat.t
        ; phase : Phase.t
        ; reason : string
        }
    | Illegal_action_rejected of
        { seat : Seat.t
        ; reason : string
        }
    | Talk_spoken of
        { utterance : Table_talk.Public_utterance.t
        ; private_plan_audit : string option
        }
    | Player_eliminated of
        { seat : Seat.t
        ; reason : Elimination_reason.t
        }
    | Game_ended of { outcome : Game_outcome.t }
    | Deal_agreed of { deal : Table_talk.Deal_entry.t }
    | Deal_status_changed of
        { deal : Table_talk.Deal_entry.t
        ; culprit : Seat.t option
        ; reason : string
        }
    | Mulligan_taken of
        { seat : Seat.t
        ; mulligans_taken : int
        ; free : bool
        }
    | Opening_hand_kept of
        { seat : Seat.t
        ; hand_size : int
        ; bottomed : int
        }
    (* Append only. Older journals store [Stack_countered] without the cause.
       None means an ability, e.g. ward. Spell copies refer to their cast. *)
    | Stack_countered_with_source of
        { stack_id : Ids.Stack_item_id.t
        ; card_name : string
        ; countered_by : Seat.t
        ; counter_spell_id : Ids.Stack_item_id.t option
        }
    | Sacrifice_cost_announced of
        { seat : Seat.t
        ; source_name : string
        ; cards : (Ids.Card_instance_id.t * string) list
        }
    | Dice_rolled of
        { seat : Seat.t
        ; sides : int
        ; rolls : int list
        ; result : int
        ; visit : bool
        ; attractions : string list
        }
    | Card_foretold of { seat : Seat.t }
    | Card_suspended of
        { seat : Seat.t
        ; card_name : string
        ; time : int
        }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

type t =
  { seq : Ids.Event_seq.t
  ; turn : int
  ; payload : Payload.t
  }
[@@deriving sexp, bin_io, compare, equal, hash, yojson]

(** Incremental cursor over engine events so [Match_runner] processes each new
    event at most once instead of rescanning the full game history.
    Spell deeds are stamped with their [Spell_cast] sequence number (not resolution)
    so spells already on the stack when a deal is struck do not break it on resolution. *)
module Deed_tracker : sig
  type event := t
  type t

  val create : unit -> t

  (** Consume only the next unprocessed events, in chronological order.
      This also advances the prefix counted by [advance]. *)
  val advance_new : t -> event list -> Table_talk.Public_deed.t list

  (** Given the full chronological history, skip the processed prefix and
      return the highest event sequence seen and any newly resolved deeds. *)
  val advance : t -> event list -> int * Table_talk.Public_deed.t list
end

(** Extract authoritative structured public deeds from engine events whose
    resolution occurs strictly after [after_seq], returning [(max_seq_seen, deeds)].
    Spell deeds carry their [Spell_cast] sequence number so pre-deal spells on the
    stack do not violate deals agreed during [High_leverage_stack]. *)
val extract_public_deeds_since
  :  after_seq:int
  -> t list
  -> int * Table_talk.Public_deed.t list

(** Public battlefield selections awaiting graveyard orders. Names are
    taken at announcement, including the mask on face-down cards. *)
val dice_text
  :  actor:string
  -> sides:int
  -> rolls:int list
  -> result:int
  -> visit:bool
  -> attractions:string list
  -> string

val sacrifice_cost_text
  :  actor:string
  -> source_name:string
  -> (Ids.Card_instance_id.t * string) list
  -> string

(** Render a human-readable line for playgroup transcripts.
    Hidden card draws and private deception plans are omitted unless [reveal_private] is true. *)
val to_transcript_line : reveal_private:bool -> t -> string option

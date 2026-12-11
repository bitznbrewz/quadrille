open! Core

(** Type-safe per-seat observation projection.
    Other players' hidden hands and libraries are unrepresentable here. *)

module Stack_entry_view : sig
  type t =
    { stack_id : Ids.Stack_item_id.t
    ; source_card_id : Ids.Card_instance_id.t
    ; controller : Seat.t
    ; card_name : string
    ; oracle_text : string
    ; target : Action.Target.t option
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Hand_card_view : sig
  type t =
    { instance_id : Ids.Card_instance_id.t
    ; oracle : Card.Oracle_card.t
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Public_player_summary : sig
  type t =
    { seat : Seat.t
    ; deck_name : string
    ; alive : bool
    ; life : int
    ; hand_count : int
    ; library_count : int
    ; graveyard_top : string list
    ; command_zone : Hand_card_view.t list
    ; commander_casts : int
    ; commander_damage_taken : (Seat.t * int) list
    ; open_mana_sources : int
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Seat_view : sig
  type t =
    { game_id : Ids.Game_id.t
    ; for_seat : Seat.t
    ; turn : int
    ; active_seat : Seat.t
    ; priority_seat : Seat.t
    ; phase : Phase.t
    ; players : Public_player_summary.t list
    ; battlefield : Card.Permanent_view.t list
    ; stack : Stack_entry_view.t list
    ; my_hand : Hand_card_view.t list
    ; privately_revealed_to_me : (Seat.t * Hand_card_view.t) list
    ; recent_talk : Table_talk.Public_utterance.t list
    ; recent_public_log : string list
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  (** Stable-to-volatile board snapshot optimized for compact prompts & KV reuse:
      non-land glossary, public action deeds, optional social ledger summary,
      collapsed land mana counts, stack targets, and private hand. *)
  val to_prompt_text : ?include_verbatim_talk:bool -> ?social_ledger:string -> t -> string
end

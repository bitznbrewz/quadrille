open! Core

(** Type-safe per-seat observation projection.
    Other players' hidden hands and libraries are unrepresentable here. *)

module Stack_entry_view : sig
  type t =
    { stack_id : Ids.Stack_item_id.t
    ; source_card_id : Ids.Card_instance_id.t
    ; controller : Seat.t
    ; owner : Seat.t option [@sexp.default None] [@yojson.default None]
    ; is_copy : bool [@sexp.default false] [@yojson.default false]
    ; is_commander : bool [@sexp.default false] [@yojson.default false]
    ; card_name : string
    ; oracle_text : string
    ; target : Action.Target.t option
    ; additional_targets : Action.Target.t list [@sexp.default []] [@yojson.default []]
    ; announcements : string list [@sexp.default []] [@yojson.default []]
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  (** Public choices in resolution order, separate from the card's name. *)
  val label : t -> string
  val targets : t -> Action.Target.t list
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
    ; graveyard_top_cards : Card.Oracle_card.t list
        [@sexp.default []] [@yojson.default []]
    ; command_zone : Hand_card_view.t list
    ; commander_color_identity : Card.Color.t list
        [@sexp.default []] [@yojson.default []]
    ; has_commander_identity : bool [@sexp.default false] [@yojson.default false]
    ; commander_casts : (string * int) list
    ; emblems : string list
    ; rules_status : Quadrille_core.Rules_view.player_status option [@yojson.default None] [@sexp.default None]
    ; commander_damage_taken : (Seat.t * string * int) list
    ; open_mana_sources : int
    ; floating_mana : (Card.Color.t option * int) list
        [@sexp.default []] [@yojson.default []]
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Revealed_zone : sig
  type t =
    | Hand
    | Library_top
    | Library_other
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
    ; revealed_card_zones : (Ids.Card_instance_id.t * Revealed_zone.t) list
        [@sexp.default []] [@yojson.default []]
    ; recent_talk : Table_talk.Public_utterance.t list
    ; recent_public_log : string list
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  (** Transactional per-seat delta tracker for multi-turn KV-cached conversations:
      tracks which non-land oracle cards and public action log sequence numbers
      have already been delivered in committed turns. *)
  module Prompt_history : sig
    type t

    module Pending_delta : sig
      type t
    end

    val create : unit -> t
    val commit : t -> Pending_delta.t -> unit
  end

  (** Build a delta prompt for multi-turn KV-cached conversations WITHOUT mutating
      [history]. Call [Prompt_history.commit history delta] only after the LLM call
      succeeds so failed calls never permanently drop glossary or action-log deltas. *)
  val to_delta_prompt_text
    :  ?include_verbatim_talk:bool
    -> ?social_ledger:string
    -> history:Prompt_history.t
    -> t
    -> string * Prompt_history.Pending_delta.t

  (** Stable-to-volatile board snapshot optimized for compact prompts:
      non-land glossary, recent public action deeds, optional social ledger summary,
      collapsed land mana counts, stack targets, and private hand. *)
  val to_prompt_text
    :  ?include_verbatim_talk:bool
    -> ?social_ledger:string
    -> t
    -> string
end

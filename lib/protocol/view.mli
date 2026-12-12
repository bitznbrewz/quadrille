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

  (** Append-only per-seat prefix memory for KV-cache stability:
      - Insertion-ordered card oracle glossary (never re-sorts or drops seen cards)
      - Strictly append-only public action log (never slides/shifts old lines out) *)
  module Prompt_history : sig
    type view := t
    type t

    val create : unit -> t
    val observe : t -> view -> unit
    val observe_delta : t -> view -> (string * string) list * string list
    val glossary_count : t -> int
    val log_count : t -> int
  end

  (** Split view into [(append_only_prefix, volatile_board)] so callers can maximize
      LLM prefix KV-cache reuse while keeping volatile turn/hand/ledger state at the tail. *)
  val to_prompt_parts
    :  ?include_verbatim_talk:bool
    -> ?social_ledger:string
    -> ?history:Prompt_history.t
    -> t
    -> string * string

  (** Delta prompt for multi-turn KV-cached conversations: emits only newly seen
      glossary cards and newly arrived public log lines, plus the compact volatile board. *)
  val to_delta_prompt_text
    :  ?include_verbatim_talk:bool
    -> ?social_ledger:string
    -> history:Prompt_history.t
    -> t
    -> string

  (** Stable-to-volatile board snapshot optimized for compact prompts & KV reuse:
      append-only non-land glossary, append-only public action deeds, volatile social
      ledger summary, collapsed land mana counts, stack targets, and private hand. *)
  val to_prompt_text
    :  ?include_verbatim_talk:bool
    -> ?social_ledger:string
    -> ?history:Prompt_history.t
    -> t
    -> string
end

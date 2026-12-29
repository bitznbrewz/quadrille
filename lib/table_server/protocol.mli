(** JSON WebSocket protocol types for Quadrille Table (single source of truth). *)

open! Core
open Quadrille_table

module Bot_persona : sig
  type t =
    | Politician
    | Archenemy
    | Timmy
    | Control
  [@@deriving sexp_of, compare, equal, enumerate, yojson]

  val to_label : t -> string
  val to_pod_persona : t -> Quadrille_pod.Heuristic_agent.Persona.t
  val tabletop_flavor_blurb : t -> string
end

module Bot_engine : sig
  type t =
    | Heuristic
    | Sparky_llm
  [@@deriving sexp_of, compare, equal, yojson]

  val to_label : t -> string
end

module Bot_deck_source : sig
  type t =
    | Preset of { preset_id : string }
    | Custom_decklist of { decklist_text : string }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Bot_control_action : sig
  type t =
    | Pause
    | Resume
    | Remove
  [@@deriving sexp_of, compare, equal, yojson]
end

module Bot_preset_deck : sig
  type t =
    { id : string
    ; name : string
    ; commander : string
    ; source_label : string
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Bot_seat_info : sig
  type t =
    { seat : Seat.t
    ; name : string
    ; persona : Bot_persona.t
    ; engine : Bot_engine.t
    ; deck_name : string
    ; paused : bool
    ; status : string
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Rules_mode : sig
  type t =
    | Manual
    | Rules_enforced
  [@@deriving sexp_of, compare, equal, yojson]
end

module Rules_game_phase : sig
  type t =
    | Lobby
    | Active
    | Finished of
        { winner : Seat.t option
        ; reason : string
        }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Rules_standing_yield : sig
  type t =
    | Until_my_turn
    | Until_combat
    | Wake_on_high_leverage
  [@@deriving sexp_of, compare, equal, yojson]

  val to_protocol : t -> Quadrille_protocol.Action.Standing_yield.t
  val of_protocol : Quadrille_protocol.Action.Standing_yield.t -> t
end

module Rules_target : sig
  type t =
    | Player of Seat.t
    | Permanent of int
    | Stack_item of int
  [@@deriving sexp_of, compare, equal, yojson]

  val of_protocol : Quadrille_protocol.Action.Target.t -> t
  val to_protocol : t -> Quadrille_protocol.Action.Target.t
  val to_protocol_opt : t -> Quadrille_protocol.Action.Target.t option
end

module Rules_legal_choice : sig
  type kind =
    | Pass
    | Play_land of
        { card_id : int
        ; card_name : string
        }
    | Cast_spell of
        { card_id : int
        ; card_name : string
        ; from_command_zone : bool
        ; effective_mana_value : int
        ; target : Rules_target.t option
        }
    | Special_action of
        { card_id : int
        ; card_name : string
        ; action : [ `Foretell | `Suspend of int ]
        ; cost : string
        }
  [@@deriving sexp_of, compare, equal, yojson]

  type t =
    { index : int
    ; kind : kind
    ; description : string
    }
  [@@deriving sexp_of, compare, equal, yojson]

  val of_protocol : index:int -> Quadrille_protocol.Action.Legal_choice.t -> t
end

module Opening_hand_stage : sig
  type t =
    | Decide
    | Bottom
  [@@deriving sexp_of, compare, equal, enumerate, yojson]
end

module Mulligan_seat_status : sig
  type t =
    { seat : Seat.t
    ; mulligans_taken : int
    ; kept : bool
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Rules_prompt : sig
  type t =
    | Priority of { choices : Rules_legal_choice.t list }
    | Declare_attackers of
        { eligible_attackers : int list
        ; legal_defenders : Seat.t list
        }
    | Declare_blockers of
        { incoming_attackers : int list
        ; eligible_blockers : int list
        }
    | Choose_options of
        { header : string
        ; min_choices : int
        ; max_choices : int
        ; options : string list
        }
    | Opening_hand of
        { stage : Opening_hand_stage.t
        ; mulligans_taken : int
        ; next_mulligan_free : bool
        ; can_mulligan : bool
        ; bottom_count : int
        ; hand_card_ids : int list
        }
  [@@deriving sexp_of, compare, equal, yojson]

  val of_protocol : Quadrille_protocol.Action.Prompt_kind.t -> t
end

module Rules_attack_assignment : sig
  type t =
    { attacker : int
    ; defender : Seat.t
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Rules_block_assignment : sig
  type t =
    { blocker : int
    ; attacker : int
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Payment_request : sig
  type t =
    { index : int
    ; leave_open : Quadrille_protocol.Card.Color.t list
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Payment_preview : sig
  type t =
    { tapped : int list
    ; spent : int list
    ; life_paid : int
    ; open_sources : int
    ; needs_choice : bool
    ; is_activation : bool
    ; is_special_action : bool
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Rules_action : sig
  type t =
    | Pass of { standing_yield : Rules_standing_yield.t option }
    | Choose_legal_index of { index : int }
    | Choose_with_mana of Payment_request.t
    | Declare_attackers of { assignments : Rules_attack_assignment.t list }
    | Declare_blockers of { assignments : Rules_block_assignment.t list }
    | Choose_option_indices of { indices : int list }
  [@@deriving sexp_of, compare, equal, yojson]

  val to_protocol : t -> Quadrille_protocol.Action.t
  val to_protocol_or_error : t -> Quadrille_protocol.Action.t Or_error.t
end

module Deck_coverage_summary : sig
  type t =
    { total_unique : int
    ; catalog_covered : int
    ; missing_catalog_cards : string list
    ; rules_full : int
    ; rules_partial : int
    ; rules_fallback : int
    ; rules_runtime_compiled : int
    ; missing_rules_cards : string list
    ; partial_rules_cards : (string * string) list
    ; sparky_configured : bool
    ; upgrade_webhook_configured : bool
    ; upgrade_requested_cards : string list
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Compiled_rules_status : sig
  type t =
    | Builtin
    | Full
    | Partial
    | Failed
    | Skipped
  [@@deriving sexp_of, compare, equal, enumerate, yojson]
end

module Compile_stage : sig
  type t =
    | Queued
    | Fetching_rulings
    | Compiling
    | Validating
    | Persisting
    | Complete
  [@@deriving sexp_of, compare, equal, enumerate, yojson]
end

module Compiled_card_report : sig
  type t =
    { card_name : string
    ; catalog_added : bool
    ; catalog_roles : string list
    ; rules_status : Compiled_rules_status.t
    ; rules_omissions : string option
    ; summary : string
    ; sexp_preview : string option
    ; warnings : string list
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Rules_seat_readiness : sig
  type t =
    { seat : Seat.t
    ; name : string
    ; is_bot : bool
    ; deck_name : string option
    ; commander_name : string option
    ; deck_valid : bool
    ; deck_error : string option
    ; coverage : Deck_coverage_summary.t option
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Rules_player_meta : sig
  type t =
    { seat : Seat.t
    ; alive : bool
    ; open_mana_sources : int
    ; mana_pool : (string * int) list
    ; wishboard : string list [@yojson.default []]
    ; standing_yield : Rules_standing_yield.t option
    ; hold_priority : bool
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Rules_combat_state : sig
  type t =
    { attackers : Rules_attack_assignment.t list
    ; blockers : Rules_block_assignment.t list
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Room_recovery_kind : sig
  type t =
    | Legacy_disconnected_seats
    | Rules_replay_failed
    | Manual_bots_unavailable
  [@@deriving sexp_of, compare, equal, enumerate, yojson]
end

module Room_recovery_notice : sig
  type t =
    { kind : Room_recovery_kind.t
    ; message : string
    ; disconnected_seats : Seat.t list
    ; can_reset_to_rules_lobby : bool
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Rules_state_view : sig
  type t =
    { mode : Rules_mode.t
    ; phase : Rules_game_phase.t
    ; seats_readiness : Rules_seat_readiness.t list
    ; can_start : bool
    ; start_blocker : string option
    ; awaiting_seat : Seat.t option
    ; pending_prompt : Rules_prompt.t option
    ; decision_id : int option [@yojson.default None]
          (** Echo this seat-specific value in [Rules_action]. It changes on
              accepted actions, independently of unrelated room updates. *)
    ; playable_card_ids : int list
    ; playable_library_top_id : int option [@yojson.default None]
          (** The member of [playable_card_ids] for the viewer's current top card,
              only while the viewer can play it. Never exposed by a look alone. *)
    ; my_standing_yield : Rules_standing_yield.t option
    ; my_hold_priority : bool
    ; players_meta : Rules_player_meta.t list
    ; combat : Rules_combat_state.t
    ; auto_passes_compressed : int
    ; mulligan_status : Mulligan_seat_status.t list
    ; recovery_notice : Room_recovery_notice.t option
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Client_msg : sig
  type t =
    | Hello of
        { room : string
        ; name : string
        ; token : string option
        ; max_seats : int option
        ; as_spectator : bool option
        }
    | Command of
        { seq : int
        ; command : Command.t
        }
    | Import_deck of
        { seq : int
        ; decklist_text : string
        ; shuffle_and_draw_opening : bool
        }
    | Add_bot of
        { seq : int
        ; name : string option
        ; persona : Bot_persona.t
        ; engine : Bot_engine.t
        ; deck : Bot_deck_source.t
        ; spark_host : string option
        }
    | Control_bot of
        { seq : int
        ; seat : Seat.t
        ; action : Bot_control_action.t
        }
    | List_bot_presets of { seq : int }
    | Ping of { ts : int }
    | Set_rules_mode of
        { seq : int
        ; mode : Rules_mode.t
        }
    | Init_rules_mode of
        { seq : int
        ; mode : Rules_mode.t
        }
    | Load_preset_deck of
        { seq : int
        ; preset_id : string
        }
    | Fill_bots_and_start_rules of
        { seq : int
        ; engine : Bot_engine.t
        }
    | Start_rules_game of
        { seq : int
        ; seed : int option
        }
    | Rules_action of
        { seq : int
        ; decision_id : int [@yojson.default (-1)]
        ; action : Rules_action.t
        }
    | Preview_payment of
        { seq : int
        ; decision_id : int
        ; payment : Payment_request.t
        }
    | Set_rules_standing_yield of
        { seq : int
        ; standing_yield : Rules_standing_yield.t option
        }
    | Set_rules_hold_priority of
        { seq : int
        ; hold_priority : bool
        }
    | Set_max_seats of
        { seq : int
        ; max_seats : int
        }
    | Compile_missing_cards of
        { seq : int
        ; compile_catalog : bool
        ; compile_rules : bool
        ; target_seat : Seat.t option
        }
    | Request_engine_upgrade of
        { seq : int
        ; target_seat : Seat.t option
        }
    | Reset_to_rules_lobby of { seq : int }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Deck_bracket_summary : sig
  type t =
    { minimum_bracket : int
    ; estimated_bracket : int
    ; tier_name : string
    ; short_label : string
    ; expected_turns : string
    ; power_score : float
    ; game_changers : string list
    ; permanent_fast_mana_game_changers : string list
    ; mass_land_denial : string list
    ; extra_turns : string list
    ; extra_turn_chaining : bool
    ; two_card_combos : string list
    ; downgrade_suggestions : string list
    ; summary : string
    }
  [@@deriving sexp_of, compare, equal, yojson]

  val of_report : Quadrille_core.Bracket.Report.t -> t
end

module Server_msg : sig
  type t =
    | Welcome of
        { room : string
        ; viewer : Viewer.t
        ; token : string option
        ; max_seats : int
        }
    | View of
        { version : int
        ; can_undo : bool
        ; ack_seq : int option
        ; catalog_reset : bool
        ; card_catalog : Card_catalog_entry.t list
        ; log_reset : bool
        ; view : View.t
        ; log : Visible_log_entry.t list
        ; events : Table_event.t list
        }
    | Log of { entries : Visible_log_entry.t list }
    | Bots of
        { bots : Bot_seat_info.t list
        ; max_seats : int
        ; sparky_default_host : string
        ; presets : Bot_preset_deck.t list
        ; has_human_players : bool
        }
    | Import_result of
        { seq : int
        ; imported_cards : int
        ; warnings : string list
        ; bracket : Deck_bracket_summary.t option
        ; coverage : Deck_coverage_summary.t option
        }
    | Compile_missing_progress of
        { seq : int
        ; completed : int
        ; total : int
        ; current_card : string option
        ; stage : Compile_stage.t
        }
    | Compile_missing_result of
        { seq : int
        ; catalog_added : int
        ; rules_compiled : int
        ; rules_failed : int
        ; results : Compiled_card_report.t list
        ; updated_bracket : Deck_bracket_summary.t option
        ; updated_coverage : Deck_coverage_summary.t option
        ; warnings : string list
        }
    | Engine_upgrade_result of
        { seq : int
        ; submitted_cards : string list
        ; already_requested_cards : string list
        ; message : string
        ; updated_coverage : Deck_coverage_summary.t option
        }
    | Error of
        { seq : int option
        ; message : string
        }
    | Pong of { ts : int }
    | Rules_state of Rules_state_view.t
    | Payment_preview of
        { seq : int
        ; decision_id : int
        ; preview : Payment_preview.t
        }
    | Manual_chat_delta of
        { version : int
        ; can_undo : bool
        ; ack_seq : int option
        ; log : Visible_log_entry.t list
        ; events : Table_event.t list
        }
    (** Only on sockets requesting [/ws?manual_chat_delta=1]. Equivalent to a [View] with
        the preceding version's board, no resets and an empty catalog delta. Reconnect if
        the initial reset or preceding version is missing. *)
  [@@deriving sexp_of, compare, equal, yojson]
end

val encode_server_msg : Server_msg.t -> string
val decode_client_msg : string -> Client_msg.t Or_error.t
val encode_client_msg : Client_msg.t -> string
val decode_server_msg : string -> Server_msg.t Or_error.t

open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Quadrille_table

module Bot_persona = struct
  type t =
    | Politician
    | Archenemy
    | Timmy
    | Control
  [@@deriving sexp_of, compare, equal, enumerate, yojson]

  let to_label = function
    | Politician -> "Politician"
    | Archenemy -> "Archenemy"
    | Timmy -> "Timmy"
    | Control -> "Control"
  ;;

  let to_pod_persona = function
    | Politician -> Quadrille_pod.Heuristic_agent.Persona.Politician
    | Archenemy -> Quadrille_pod.Heuristic_agent.Persona.Aggro_police
    | Timmy -> Quadrille_pod.Heuristic_agent.Persona.Ramp_value
    | Control -> Quadrille_pod.Heuristic_agent.Persona.Stack_watcher
  ;;

  let tabletop_flavor_blurb = function
    | Politician ->
      "Persona: Politician. Make friendly deals, propose truces, and redirect heat away from your board."
    | Archenemy ->
      "Persona: Archenemy. Play boldly as the table's villain, challenge the leader, and press relentless combat."
    | Timmy ->
      "Persona: Timmy. Ramp hard, slam massive creatures, and enthusiastically celebrate huge haymaker plays."
    | Control ->
      "Persona: Control. Stay calm and calculating, hold up open mana, and keep the biggest threats in check."
  ;;
end

module Bot_engine = struct
  type t =
    | Heuristic
    | Sparky_llm
  [@@deriving sexp_of, compare, equal, yojson]

  let to_label = function
    | Heuristic -> "Heuristic"
    | Sparky_llm -> "Sparky LLM"
  ;;
end

module Bot_deck_source = struct
  type t =
    | Preset of { preset_id : string }
    | Custom_decklist of { decklist_text : string }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Bot_control_action = struct
  type t =
    | Pause
    | Resume
    | Remove
  [@@deriving sexp_of, compare, equal, yojson]
end

module Bot_preset_deck = struct
  type t =
    { id : string
    ; name : string
    ; commander : string
    ; source_label : string
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Bot_seat_info = struct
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

module Rules_mode = struct
  type t =
    | Manual
    | Rules_enforced
  [@@deriving sexp_of, compare, equal, yojson]
end

module Rules_game_phase = struct
  type t =
    | Lobby
    | Active
    | Finished of
        { winner : Seat.t option
        ; reason : string
        }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Rules_standing_yield = struct
  type t =
    | Until_my_turn
    | Until_combat
    | Wake_on_high_leverage
  [@@deriving sexp_of, compare, equal, yojson]

  let to_protocol = function
    | Until_my_turn -> Quadrille_protocol.Action.Standing_yield.Until_my_turn
    | Until_combat -> Quadrille_protocol.Action.Standing_yield.Until_combat
    | Wake_on_high_leverage ->
      Quadrille_protocol.Action.Standing_yield.Wake_on_high_leverage
  ;;

  let of_protocol = function
    | Quadrille_protocol.Action.Standing_yield.Until_my_turn -> Until_my_turn
    | Until_combat -> Until_combat
    | Wake_on_high_leverage -> Wake_on_high_leverage
  ;;
end

module Rules_target = struct
  type t =
    | Player of Seat.t
    | Permanent of int
    | Stack_item of int
  [@@deriving sexp_of, compare, equal, yojson]

  let of_protocol = function
    | Quadrille_protocol.Action.Target.Player seat ->
      Player (Quadrille_protocol.Seat.to_int seat)
    | Permanent id -> Permanent (Quadrille_protocol.Ids.Card_instance_id.to_int id)
    | Stack_item id -> Stack_item (Quadrille_protocol.Ids.Stack_item_id.to_int id)
  ;;

  let to_protocol_opt = function
    | Player seat ->
      Option.map
        (Quadrille_protocol.Seat.of_int seat)
        ~f:(fun s -> Quadrille_protocol.Action.Target.Player s)
    | Permanent id ->
      Some
        (Quadrille_protocol.Action.Target.Permanent
           (Quadrille_protocol.Ids.Card_instance_id.of_int id))
    | Stack_item id ->
      Some
        (Quadrille_protocol.Action.Target.Stack_item
           (Quadrille_protocol.Ids.Stack_item_id.of_int id))
  ;;

  let to_protocol t =
    match to_protocol_opt t with
    | Some target -> target
    | None -> invalid_argf "Rules_target.to_protocol: invalid seat in %s" (Sexp.to_string (sexp_of_t t)) ()
  ;;
end

module Rules_legal_choice = struct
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

  let of_protocol ~index (choice : Quadrille_protocol.Action.Legal_choice.t) : t =
    let kind =
      match choice with
      | Pass -> Pass
      | Play_land { card_id; card_name } ->
        Play_land
          { card_id = Quadrille_protocol.Ids.Card_instance_id.to_int card_id
          ; card_name
          }
      | Special_action { card_id; card_name; action; cost } ->
        Special_action { card_id = Quadrille_protocol.Ids.Card_instance_id.to_int card_id; card_name; action; cost }
      | Cast_spell
          { card_id
          ; card_name
          ; from_command_zone
          ; effective_mana_value
          ; target
          } ->
        Cast_spell
          { card_id = Quadrille_protocol.Ids.Card_instance_id.to_int card_id
          ; card_name
          ; from_command_zone
          ; effective_mana_value
          ; target = Option.map target ~f:Rules_target.of_protocol
          }
    in
    let description = Quadrille_protocol.Action.Legal_choice.describe choice in
    { index; kind; description }
  ;;
end

module Opening_hand_stage = struct
  type t =
    | Decide
    | Bottom
  [@@deriving sexp_of, compare, equal, enumerate, yojson]
end

module Mulligan_seat_status = struct
  type t =
    { seat : Seat.t
    ; mulligans_taken : int
    ; kept : bool
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Rules_prompt = struct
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

  let of_protocol (prompt : Quadrille_protocol.Action.Prompt_kind.t) : t =
    match prompt with
    | Priority choices ->
      Priority
        { choices =
            List.mapi choices ~f:(fun index choice ->
              Rules_legal_choice.of_protocol ~index choice)
        }
    | Declare_attackers { eligible_attackers; legal_defenders } ->
      Declare_attackers
        { eligible_attackers =
            List.map eligible_attackers ~f:Quadrille_protocol.Ids.Card_instance_id.to_int
        ; legal_defenders = List.map legal_defenders ~f:Quadrille_protocol.Seat.to_int
        }
    | Declare_blockers { incoming_attackers; eligible_blockers } ->
      Declare_blockers
        { incoming_attackers =
            List.map incoming_attackers ~f:Quadrille_protocol.Ids.Card_instance_id.to_int
        ; eligible_blockers =
            List.map eligible_blockers ~f:Quadrille_protocol.Ids.Card_instance_id.to_int
        }
    | Choose_options { header; min_choices; max_choices; options } ->
      Choose_options { header; min_choices; max_choices; options }
  ;;
end

module Rules_attack_assignment = struct
  type t =
    { attacker : int
    ; defender : Seat.t
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Rules_block_assignment = struct
  type t =
    { blocker : int
    ; attacker : int
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Payment_request = struct
  type t =
    { index : int
    ; leave_open : Quadrille_protocol.Card.Color.t list
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Payment_preview = struct
  type t =
    { tapped : int list
    ; spent : int list
    ; life_paid : int
    ; open_sources : int
    ; needs_choice : bool
    ; is_activation : bool
    ; is_special_action : bool [@yojson.default false]
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Rules_action = struct
  type t =
    | Pass of
        { standing_yield : Rules_standing_yield.t option [@yojson.default None]
        }
    | Choose_legal_index of { index : int }
    | Choose_with_mana of Payment_request.t
    | Declare_attackers of { assignments : Rules_attack_assignment.t list }
    | Declare_blockers of { assignments : Rules_block_assignment.t list }
    | Choose_option_indices of { indices : int list }
  [@@deriving sexp_of, compare, equal, yojson]

  let to_protocol_or_error = function
    | Pass { standing_yield } ->
      Ok
        (Quadrille_protocol.Action.Pass
           { standing_yield =
               Option.map standing_yield ~f:Rules_standing_yield.to_protocol
           })
    | Choose_legal_index { index } ->
      Ok (Quadrille_protocol.Action.Choose_legal_index { index; mana_constraint = None })
    | Choose_with_mana { index; leave_open } ->
      if List.length leave_open > 16
      then Or_error.error_string "Keep at most 16 colored mana available"
      else
        Ok
          (Quadrille_protocol.Action.Choose_legal_index
             { index; mana_constraint = Some { leave_open } })
    | Declare_attackers { assignments } ->
      let open Or_error.Let_syntax in
      let%map proto_assignments =
        List.map assignments ~f:(fun { Rules_attack_assignment.attacker; defender } ->
          match Quadrille_protocol.Seat.of_int defender with
          | Some proto_defender ->
            Ok
              { Quadrille_protocol.Action.Attack_assignment.attacker =
                  Quadrille_protocol.Ids.Card_instance_id.of_int attacker
              ; defender = proto_defender
              }
          | None -> Or_error.errorf "Invalid defending seat %d" defender)
        |> Or_error.all
      in
      Quadrille_protocol.Action.Declare_attackers proto_assignments
    | Declare_blockers { assignments } ->
      Ok
        (Quadrille_protocol.Action.Declare_blockers
           (List.map assignments ~f:(fun { Rules_block_assignment.blocker; attacker } ->
              { Quadrille_protocol.Action.Block_assignment.blocker =
                  Quadrille_protocol.Ids.Card_instance_id.of_int blocker
              ; attacker = Quadrille_protocol.Ids.Card_instance_id.of_int attacker
              })))
    | Choose_option_indices { indices } ->
      Ok (Quadrille_protocol.Action.Choose_option_indices indices)
  ;;

  let to_protocol t = Or_error.ok_exn (to_protocol_or_error t)
end

module Deck_coverage_summary = struct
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
    ; upgrade_webhook_configured : bool [@yojson.default false]
    ; upgrade_requested_cards : string list [@yojson.default []]
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Compiled_rules_status = struct
  type t =
    | Builtin
    | Full
    | Partial
    | Failed
    | Skipped
  [@@deriving sexp_of, compare, equal, enumerate, yojson]
end

module Compile_stage = struct
  type t =
    | Queued
    | Fetching_rulings
    | Compiling
    | Validating
    | Persisting
    | Complete
  [@@deriving sexp_of, compare, equal, enumerate, yojson]
end

module Compiled_card_report = struct
  type t =
    { card_name : string
    ; catalog_added : bool
    ; catalog_roles : string list
    ; rules_status : Compiled_rules_status.t
    ; rules_omissions : string option [@yojson.default None]
    ; summary : string
    ; sexp_preview : string option [@yojson.default None]
    ; warnings : string list
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Rules_seat_readiness = struct
  type t =
    { seat : Seat.t
    ; name : string
    ; is_bot : bool
    ; deck_name : string option
    ; commander_name : string option
    ; deck_valid : bool
    ; deck_error : string option
    ; coverage : Deck_coverage_summary.t option [@yojson.default None]
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Rules_player_meta = struct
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

module Rules_combat_state = struct
  type t =
    { attackers : Rules_attack_assignment.t list
    ; blockers : Rules_block_assignment.t list
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Room_recovery_kind = struct
  type t =
    | Legacy_disconnected_seats
    | Rules_replay_failed
    | Manual_bots_unavailable
  [@@deriving sexp_of, compare, equal, enumerate, yojson]
end

module Room_recovery_notice = struct
  type t =
    { kind : Room_recovery_kind.t
    ; message : string
    ; disconnected_seats : Seat.t list [@yojson.default []]
    ; can_reset_to_rules_lobby : bool [@yojson.default false]
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Rules_state_view = struct
  type t =
    { mode : Rules_mode.t
    ; phase : Rules_game_phase.t
    ; seats_readiness : Rules_seat_readiness.t list
    ; can_start : bool
    ; start_blocker : string option
    ; awaiting_seat : Seat.t option
    ; pending_prompt : Rules_prompt.t option
    ; decision_id : int option [@yojson.default None]
    ; playable_card_ids : int list
    ; playable_library_top_id : int option [@yojson.default None]
    ; my_standing_yield : Rules_standing_yield.t option
    ; my_hold_priority : bool
    ; players_meta : Rules_player_meta.t list
    ; combat : Rules_combat_state.t
    ; auto_passes_compressed : int
    ; mulligan_status : Mulligan_seat_status.t list [@yojson.default []]
    ; recovery_notice : Room_recovery_notice.t option [@yojson.default None]
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Client_msg = struct
  type t =
    | Hello of
        { room : string
        ; name : string
        ; token : string option [@yojson.option]
        ; max_seats : int option [@yojson.option]
        ; as_spectator : bool option [@yojson.option]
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
        ; name : string option [@yojson.option]
        ; persona : Bot_persona.t
        ; engine : Bot_engine.t
        ; deck : Bot_deck_source.t
        ; spark_host : string option [@yojson.option]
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
        ; seed : int option [@yojson.default None]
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
        ; standing_yield : Rules_standing_yield.t option [@yojson.default None]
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
        ; target_seat : Seat.t option [@yojson.default None]
        }
    | Request_engine_upgrade of
        { seq : int
        ; target_seat : Seat.t option [@yojson.default None]
        }
    | Reset_to_rules_lobby of { seq : int }
  [@@deriving sexp_of, compare, equal, yojson]
end

module Deck_bracket_summary = struct
  type t =
    { minimum_bracket : int
    ; estimated_bracket : int
    ; tier_name : string
    ; short_label : string
    ; expected_turns : string
    ; power_score : float
    ; game_changers : string list
    ; permanent_fast_mana_game_changers : string list [@yojson.default []]
    ; mass_land_denial : string list
    ; extra_turns : string list
    ; extra_turn_chaining : bool
    ; two_card_combos : string list
    ; downgrade_suggestions : string list
    ; summary : string
    }
  [@@deriving sexp_of, compare, equal, yojson]

  let of_report (r : Quadrille_core.Bracket.Report.t) : t =
    let module B = Quadrille_core.Bracket in
    { minimum_bracket = B.Tier.to_int r.minimum_bracket
    ; estimated_bracket = B.Tier.to_int r.estimated_bracket
    ; tier_name = B.Tier.name r.estimated_bracket
    ; short_label = B.Tier.short_label r.estimated_bracket
    ; expected_turns = B.Tier.expected_turns r.estimated_bracket
    ; power_score = r.power_score
    ; game_changers = r.game_changers
    ; permanent_fast_mana_game_changers = r.permanent_fast_mana_game_changers
    ; mass_land_denial = r.mass_land_denial
    ; extra_turns = List.map r.extra_turns ~f:(fun h -> h.card_name)
    ; extra_turn_chaining = r.extra_turn_chaining
    ; two_card_combos = List.map r.two_card_combos ~f:B.Combo_match.to_string
    ; downgrade_suggestions = r.downgrade_suggestions
    ; summary = B.Report.one_line_summary r
    }
  ;;
end

module Server_msg = struct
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
        ; bracket : Deck_bracket_summary.t option [@yojson.default None]
        ; coverage : Deck_coverage_summary.t option [@yojson.default None]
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
        ; updated_bracket : Deck_bracket_summary.t option [@yojson.default None]
        ; updated_coverage : Deck_coverage_summary.t option [@yojson.default None]
        ; warnings : string list
        }
    | Engine_upgrade_result of
        { seq : int
        ; submitted_cards : string list
        ; already_requested_cards : string list
        ; message : string
        ; updated_coverage : Deck_coverage_summary.t option [@yojson.default None]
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
  [@@deriving sexp_of, compare, equal, yojson]
end

let encode_server_msg msg = Server_msg.yojson_of_t msg |> Yojson.Safe.to_string
let encode_client_msg msg = Client_msg.yojson_of_t msg |> Yojson.Safe.to_string

let decode_client_msg str =
  Or_error.try_with (fun () -> Yojson.Safe.from_string str |> Client_msg.t_of_yojson)
;;

let decode_server_msg str =
  Or_error.try_with (fun () -> Yojson.Safe.from_string str |> Server_msg.t_of_yojson)
;;

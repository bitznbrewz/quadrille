open! Core
open Quadrille_table
module P_seat = Quadrille_protocol.Seat
module P_ids = Quadrille_protocol.Ids
module P_action = Quadrille_protocol.Action
module P_event = Quadrille_protocol.Event
module P_phase = Quadrille_protocol.Phase

let phase_label = function
  | P_phase.Untap -> "Untap"
  | Upkeep -> "Upkeep"
  | Draw -> "Draw"
  | Precombat_main -> "Main 1"
  | Begin_combat -> "Beginning of Combat"
  | Declare_attackers -> "Declare Attackers"
  | Declare_blockers -> "Declare Blockers"
  | Combat_damage -> "Combat Damage"
  | End_combat -> "End of Combat"
  | Postcombat_main -> "Main 2"
  | End_step -> "End Step"
  | Cleanup -> "Cleanup"
;;

let replace_seat_tokens ~seat_names text =
  List.fold P_seat.all ~init:text ~f:(fun acc seat ->
    String.substr_replace_all acc ~pattern:(P_seat.to_string seat) ~with_:(seat_names seat))
;;

let resolve_object_name ~object_name id =
  match object_name id with
  | Some name when not (String.is_empty (String.strip name)) -> name
  | _ -> sprintf "permanent #%d" (P_ids.Card_instance_id.to_int id)
;;

let resolve_target ~seat_names ~object_name ~stack_name = function
  | P_action.Target.Player s -> seat_names s
  | Permanent id -> resolve_object_name ~object_name id
  | Stack_item id ->
    (match stack_name id with
     | Some name when not (String.is_empty (String.strip name)) -> name
     | _ -> sprintf "spell #%d" (P_ids.Stack_item_id.to_int id))
;;

let format_attacks ~seat_names ~object_name ~attacker_seat (attacks : P_action.Attack_assignment.t list) =
  let by_defender =
    List.fold attacks ~init:P_seat.Map.empty ~f:(fun acc { attacker; defender } ->
      let creature = resolve_object_name ~object_name attacker in
      Map.add_multi acc ~key:defender ~data:creature)
  in
  let parts =
    Map.to_alist by_defender
    |> List.map ~f:(fun (defender, creatures_rev) ->
      let creatures = List.rev creatures_rev |> String.concat ~sep:", " in
      sprintf "%s with %s" (seat_names defender) creatures)
  in
  sprintf "%s attacks %s." (seat_names attacker_seat) (String.concat ~sep:"; " parts)
;;

let format_blocks ~seat_names ~object_name ~defender_seat (blocks : P_action.Block_assignment.t list) =
  let parts =
    List.map blocks ~f:(fun { blocker; attacker } ->
      sprintf
        "%s with %s"
        (resolve_object_name ~object_name attacker)
        (resolve_object_name ~object_name blocker))
  in
  sprintf "%s blocks %s." (seat_names defender_seat) (String.concat ~sep:", " parts)
;;

let event_to_log_entry_with_stack
      ~id
      ~seat_names
      ~object_name
      ~stack_name
      (ev : P_event.t)
  : Log_entry.t option
  =
  match ev.payload with
  | Auto_pass_compressed _ | Decision_recorded _ -> None
  | Game_started { decks; _ } ->
    let lineup =
      List.map decks ~f:(fun (seat, deck_name) ->
        sprintf "%s (%s)" (seat_names seat) deck_name)
      |> String.concat ~sep:", "
    in
    Some
      (Log_entry.make
         ~id
         ~kind:Log_kind.System
         (sprintf "Rules-enforced game started: %s." lineup))
  | Turn_started { turn; active } ->
    Some
      (Log_entry.make
         ~id
         ~actor:(P_seat.to_int active)
         ~kind:Log_kind.Turn
         (sprintf "Turn %d — %s's turn." turn (seat_names active)))
  | Phase_changed { active; phase; _ } ->
    Some
      (Log_entry.make
         ~id
         ~actor:(P_seat.to_int active)
         ~kind:Log_kind.Turn
         (sprintf "%s — %s." (seat_names active) (phase_label phase)))
  | Card_drawn { seat; card_name_private } ->
    let seat_idx = P_seat.to_int seat in
    let name = seat_names seat in
    Some
      (Log_entry.make
         ~id
         ~actor:seat_idx
         ~kind:Log_kind.Action
         ~private_texts:[ seat_idx, sprintf "%s draws %s." name card_name_private ]
         ~revealed_hidden_info_to:[ seat_idx ]
         (sprintf "%s draws a card." name))
  | Land_played { seat; card_name; _ } ->
    Some
      (Log_entry.make
         ~id
         ~actor:(P_seat.to_int seat)
         ~kind:Log_kind.Action
         (sprintf "%s plays %s." (seat_names seat) card_name))
  | Spell_cast { seat; card_name; from_command_zone; target; _ } ->
    let cz = if from_command_zone then " from command zone" else "" in
    let tgt =
      match target with
      | None -> ""
      | Some target ->
        sprintf " targeting %s" (resolve_target ~seat_names ~object_name ~stack_name target)
    in
    Some
      (Log_entry.make
         ~id
         ~actor:(P_seat.to_int seat)
         ~kind:Log_kind.Action
         (sprintf "%s casts %s%s%s." (seat_names seat) card_name cz tgt))
  | Stack_resolved { card_name; controller; effect_summary; _ } ->
    let trimmed = String.strip effect_summary in
    let text =
      if String.is_empty trimmed
      then sprintf "Resolves: %s." card_name
      else sprintf "Resolves: %s — %s" card_name (replace_seat_tokens ~seat_names trimmed)
    in
    Some
      (Log_entry.make
         ~id
         ~actor:(P_seat.to_int controller)
         ~kind:Log_kind.Action
         text)
  | Card_foretold {seat} ->
    Some (Log_entry.make ~id ~actor:(P_seat.to_int seat) ~kind:Log_kind.Action
      (sprintf "%s foretells a card face down." (seat_names seat)))
  | Card_suspended {seat;card_name;time} ->
    Some (Log_entry.make ~id ~actor:(P_seat.to_int seat) ~kind:Log_kind.Action
      (sprintf "%s suspends %s with %d time counters." (seat_names seat) card_name time))
  | Dice_rolled { seat; sides; rolls; result; visit; attractions } ->
    Some
      (Log_entry.make
         ~id
         ~actor:(P_seat.to_int seat)
         ~kind:Log_kind.Action
         (P_event.dice_text
            ~actor:(seat_names seat)
            ~sides
            ~rolls
            ~result
            ~visit
            ~attractions))
  | Sacrifice_cost_announced { seat; source_name; cards } ->
    Some (Log_entry.make ~id ~actor:(P_seat.to_int seat) ~kind:Log_kind.Action
      (P_event.sacrifice_cost_text ~actor:(seat_names seat) ~source_name cards))
  | Stack_countered { card_name; countered_by; _ }
  | Stack_countered_with_source { card_name; countered_by; _ } ->
    Some
      (Log_entry.make
         ~id
         ~actor:(P_seat.to_int countered_by)
         ~kind:Log_kind.Action
         (sprintf "%s is countered by %s." card_name (seat_names countered_by)))
  | Combat_declared { attacker_seat; attacks } ->
    if List.is_empty attacks
    then None
    else
      Some
        (Log_entry.make
           ~id
           ~actor:(P_seat.to_int attacker_seat)
           ~kind:Log_kind.Action
           (format_attacks ~seat_names ~object_name ~attacker_seat attacks))
  | Blockers_declared { defender_seat; blocks } ->
    if List.is_empty blocks
    then None
    else
      Some
        (Log_entry.make
           ~id
           ~actor:(P_seat.to_int defender_seat)
           ~kind:Log_kind.Action
           (format_blocks ~seat_names ~object_name ~defender_seat blocks))
  | Combat_damage_dealt { summary; commander_damage } ->
    let clean_summary = replace_seat_tokens ~seat_names (String.strip summary) in
    let cmd_suffix =
      if List.is_empty commander_damage
      then ""
      else (
        let cmd_parts =
          List.map commander_damage ~f:(fun (from_seat, to_seat, dmg) ->
            sprintf "%s → %s (%d cmd)" (seat_names from_seat) (seat_names to_seat) dmg)
        in
        sprintf " [%s]" (String.concat ~sep:", " cmd_parts))
    in
    let body =
      if String.is_empty clean_summary then "No combat damage dealt." else clean_summary
    in
    Some
      (Log_entry.make
         ~id
         ~kind:Log_kind.Action
         (sprintf "Combat damage: %s%s" body cmd_suffix))
  | Life_changed { seat; old_life; new_life; reason; cause = _ } ->
    let delta = new_life - old_life in
    let clean_reason = replace_seat_tokens ~seat_names (String.strip reason) in
    let reason_suffix =
      if String.is_empty clean_reason then "" else sprintf ": %s" clean_reason
    in
    let name = seat_names seat in
    let text =
      if delta < 0
      then sprintf "%s loses %d life (%d → %d)%s" name (-delta) old_life new_life reason_suffix
      else if delta > 0
      then sprintf "%s gains %d life (%d → %d)%s" name delta old_life new_life reason_suffix
      else sprintf "%s life unchanged (%d)%s" name new_life reason_suffix
    in
    Some
      (Log_entry.make
         ~id
         ~actor:(P_seat.to_int seat)
         ~kind:Log_kind.Action
         text)
  | Permanent_destroyed { card_name; owner; returned_to_command_zone; _ } ->
    let dest =
      if returned_to_command_zone then " (returned to command zone)" else ""
    in
    Some
      (Log_entry.make
         ~id
         ~actor:(P_seat.to_int owner)
         ~kind:Log_kind.Action
         (sprintf "%s's %s is destroyed%s." (seat_names owner) card_name dest))
  | Illegal_action_rejected { seat; reason } ->
    Some
      (Log_entry.make
         ~id
         ~actor:(P_seat.to_int seat)
         ~kind:Log_kind.System
         (sprintf
            "Illegal action by %s rejected: %s"
            (seat_names seat)
            (replace_seat_tokens ~seat_names reason)))
  | Talk_spoken { utterance; private_plan_audit = _ } ->
    (* Never leak private_plan_audit into tabletop logs. *)
    Some
      (Log_entry.make
         ~id
         ~actor:(P_seat.to_int utterance.speaker)
         ~kind:Log_kind.Chat
         (sprintf
            "%s: %s"
            (seat_names utterance.speaker)
            (replace_seat_tokens ~seat_names utterance.text)))
  | Player_eliminated { seat; reason } ->
    let reason_str =
      match reason with
      | Zero_life -> "0 life"
      | Commander_damage { from_seat } ->
        sprintf "21+ commander damage from %s" (seat_names from_seat)
      | Empty_library_draw -> "drawing from an empty library"
    in
    Some
      (Log_entry.make
         ~id
         ~actor:(P_seat.to_int seat)
         ~kind:Log_kind.System
         (sprintf "%s is eliminated (%s)." (seat_names seat) reason_str))
  | Game_ended { outcome } ->
    let text =
      match outcome with
      | Winner winner -> sprintf "Game over — %s wins!" (seat_names winner)
      | Draw_loop_detected _ -> "Game over — draw (infinite loop detected)."
      | Draw_turn_limit { surviving_seats = []; _ } ->
        "Game over — draw (all remaining players were eliminated)."
      | Draw_turn_limit { max_turns; _ } ->
        sprintf "Game over — draw (turn limit %d reached)." max_turns
    in
    Some (Log_entry.make ~id ~kind:Log_kind.System text)
  | Deal_agreed { deal } ->
    Some
      (Log_entry.make
         ~id
         ~actor:(P_seat.to_int deal.proposer)
         ~kind:Log_kind.System
         (sprintf
            "Deal agreed (%s ↔ %s, until T%d): %s"
            (seat_names deal.proposer)
            (seat_names deal.counterparty)
            deal.expires_turn
            deal.summary))
  | Deal_status_changed { deal; culprit; reason } ->
    let clean_reason = replace_seat_tokens ~seat_names reason in
    let p = seat_names deal.proposer in
    let c = seat_names deal.counterparty in
    (match deal.status with
     | Active -> None
     | Honored ->
       Some
         (Log_entry.make
            ~id
            ~kind:Log_kind.System
            (sprintf "Deal honored (%s ↔ %s): %s" p c clean_reason))
     | Broken ->
       let by_str =
         match culprit with
         | Some s -> sprintf " by %s" (seat_names s)
         | None -> ""
       in
       Some
         (Log_entry.make
            ~id
            ~kind:Log_kind.System
            (sprintf "Deal broken%s (%s ↔ %s): %s" by_str p c clean_reason))
     | Expired ->
       Some
         (Log_entry.make
            ~id
            ~kind:Log_kind.System
            (sprintf "Deal expired (%s ↔ %s): %s" p c clean_reason)))
  | Mulligan_taken { seat; mulligans_taken; free } ->
    let name = seat_names seat in
    let text =
      if free
      then sprintf "%s takes a free mulligan." name
      else sprintf "%s mulligans (mulligan #%d)." name mulligans_taken
    in
    Some
      (Log_entry.make ~id ~actor:(P_seat.to_int seat) ~kind:Log_kind.Action text)
  | Opening_hand_kept { seat; hand_size; bottomed } ->
    let name = seat_names seat in
    let text =
      if bottomed = 0
      then sprintf "%s keeps %d cards." name hand_size
      else sprintf "%s keeps %d cards (bottomed %d)." name hand_size bottomed
    in
    Some
      (Log_entry.make ~id ~actor:(P_seat.to_int seat) ~kind:Log_kind.Action text)
;;

let event_to_log_entry ~id ~seat_names ~object_name ev =
  event_to_log_entry_with_stack
    ~id
    ~seat_names
    ~object_name
    ~stack_name:(fun _ -> None)
    ev
;;

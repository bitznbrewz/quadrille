open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives

module Elimination_reason = struct
  type t =
    | Zero_life
    | Commander_damage of { from_seat : Seat.t }
    | Empty_library_draw
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Game_outcome = struct
  type t =
    | Winner of Seat.t
    | Draw_loop_detected of { state_hash : int }
    | Draw_turn_limit of
        { max_turns : int
        ; surviving_seats : (Seat.t * int) list
        }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let to_display_string = function
    | Draw_turn_limit { surviving_seats = []; _ } ->
      "Draw (all remaining players were eliminated)"
    | outcome -> Sexp.to_string (sexp_of_t outcome)
  ;;
end

module Decision_source = struct
  type t =
    | Llm
    | Heuristic
    | Fallback_after_error of string
    | Timeout_fallback
    | Planned_batch
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

module Life_change_cause = struct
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

module Destroy_cause = struct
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

module Resolution_deed = struct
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

module Payload = struct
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
        ; deeds : Resolution_deed.t list [@sexp.default []] [@yojson.default []]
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
            [@sexp.default Life_change_cause.Unattributed]
            [@yojson.default Life_change_cause.Unattributed]
        }
    | Permanent_destroyed of
        { card_id : Ids.Card_instance_id.t
        ; card_name : string
        ; owner : Seat.t
        ; returned_to_command_zone : bool
        ; cause : Destroy_cause.t
            [@sexp.default Destroy_cause.Combat_or_sba]
            [@yojson.default Destroy_cause.Combat_or_sba]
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

let dice_text ~actor ~sides ~rolls ~result ~visit ~attractions =
  let raw =
    match rolls with
    | [ n ] when Int.equal n result -> ""
    | _ -> " (rolled " ^ String.concat ~sep:", " (List.map rolls ~f:Int.to_string) ^ ")"
  in
  let visits =
    match attractions with
    | [] when visit -> " — no Attractions visited"
    | [] -> ""
    | names -> " — visits " ^ String.concat ~sep:", " names
  in
  sprintf
    "%s rolls a d%d%s for %d%s%s"
    actor
    sides
    (if visit then " to visit Attractions" else "")
    result
    raw
    visits
;;

let sacrifice_cost_text ~actor ~source_name cards =
  let labels = List.map cards ~f:(fun (id, name) ->
    sprintf "%s (#%d)" name (Ids.Card_instance_id.to_int id))
  in
  sprintf "%s chose to sacrifice %s for %s." actor (String.concat ~sep:", " labels) source_name
;;

let to_transcript_line ~reveal_private t =
  let prefix = sprintf "[T%02d #%04d]" t.turn (Ids.Event_seq.to_int t.seq) in
  match t.payload with
  | Game_started { game_id; seed; decks } ->
    let d =
      List.map decks ~f:(fun (s, name) -> sprintf "%s=%s" (Seat.to_string s) name)
      |> String.concat ~sep:", "
    in
    Some (sprintf "%s GAME START (%s, seed=%d): %s" prefix (Ids.Game_id.to_string game_id) seed d)
  | Turn_started { turn; active } ->
    Some (sprintf "%s --- Turn %d (%s) ---" prefix turn (Seat.to_string active))
  | Phase_changed _ | Auto_pass_compressed _ -> None
  | Decision_recorded { seat; source; action_summary; latency_ms; _ } ->
    (match source with
     | Llm | Heuristic | Planned_batch -> None
     | Fallback_after_error err ->
       if reveal_private
       then
         Some
           (sprintf
              "%s [FALLBACK %.0fms] %s -> %s (%s)"
              prefix
              latency_ms
              (Seat.to_string seat)
              action_summary
              err)
       else None
     | Timeout_fallback ->
       Some
         (sprintf
            "%s [TIMEOUT %.0fms] %s -> %s"
            prefix
            latency_ms
            (Seat.to_string seat)
            action_summary))
  | Card_drawn { seat; card_name_private } ->
    if reveal_private
    then Some (sprintf "%s %s drew [%s]" prefix (Seat.to_string seat) card_name_private)
    else None
  | Land_played { seat; card_name; _ } ->
    Some (sprintf "%s %s played land %s" prefix (Seat.to_string seat) card_name)
  | Spell_cast { seat; card_name; from_command_zone; _ } ->
    let cz = if from_command_zone then " from Command Zone" else "" in
    Some (sprintf "%s %s cast %s%s" prefix (Seat.to_string seat) card_name cz)
  | Stack_resolved { card_name; controller; effect_summary; _ } ->
    Some
      (sprintf
         "%s Resolved %s (%s): %s"
         prefix
         card_name
         (Seat.to_string controller)
         effect_summary)
  | Card_foretold { seat } ->
    Some (sprintf "%s %s foretold a card." prefix (Seat.to_string seat))
  | Card_suspended { seat; card_name; time } ->
    Some
      (sprintf
         "%s %s suspended %s with %d time counters."
         prefix
         (Seat.to_string seat)
         card_name
         time)
  | Dice_rolled { seat; sides; rolls; result; visit; attractions } ->
    Some
      (prefix
       ^ " "
       ^ dice_text ~actor:(Seat.to_string seat) ~sides ~rolls ~result ~visit ~attractions
      )
  | Sacrifice_cost_announced { seat; source_name; cards } ->
    Some (prefix ^ " " ^ sacrifice_cost_text ~actor:(Seat.to_string seat) ~source_name cards)
  | Stack_countered { card_name; countered_by; _ }
  | Stack_countered_with_source { card_name; countered_by; _ } ->
    Some
      (sprintf
         "%s COUNTERED %s by %s"
         prefix
         card_name
         (Seat.to_string countered_by))
  | Combat_declared { attacker_seat; attacks } ->
    if List.is_empty attacks
    then None
    else
      Some
        (sprintf
           "%s %s attacked with %d creature(s)"
           prefix
           (Seat.to_string attacker_seat)
           (List.length attacks))
  | Blockers_declared { defender_seat; blocks } ->
    if List.is_empty blocks
    then None
    else
      Some
        (sprintf
           "%s %s declared %d blocker(s)"
           prefix
           (Seat.to_string defender_seat)
           (List.length blocks))
  | Combat_damage_dealt { summary; _ } ->
    Some (sprintf "%s Combat: %s" prefix summary)
  | Life_changed { seat; old_life; new_life; reason; cause = _ } ->
    Some
      (sprintf
         "%s %s life %d -> %d (%s)"
         prefix
         (Seat.to_string seat)
         old_life
         new_life
         reason)
  | Permanent_destroyed { card_name; owner; returned_to_command_zone; _ } ->
    (* Exile replacements and later commander choices can change the destination. *)
    let dest = if returned_to_command_zone then " -> Command Zone" else "" in
    Some
      (sprintf
         "%s %s's %s destroyed%s"
         prefix
         (Seat.to_string owner)
         card_name
         dest)
  | Illegal_action_rejected { seat; reason } ->
    Some (sprintf "%s [ILLEGAL ACTION] %s: %s" prefix (Seat.to_string seat) reason)
  | Talk_spoken { utterance; private_plan_audit } ->
    let plan =
      match reveal_private, private_plan_audit with
      | true, Some p -> sprintf "  [PRIVATE PLAN: %s]" p
      | _ -> ""
    in
    Some
      (sprintf
         "%s TALK %s: \"%s\"%s"
         prefix
         (Seat.to_string utterance.speaker)
         utterance.text
         plan)
  | Deal_agreed { deal } ->
    Some
      (sprintf
         "%s DEAL AGREED (%s <-> %s, %s until T%d): \"%s\""
         prefix
         (Seat.to_string deal.proposer)
         (Seat.to_string deal.counterparty)
         (Table_talk.Deal_kind.to_short_string deal.kind)
         deal.expires_turn
         deal.summary)
  | Deal_status_changed { deal; culprit; reason } ->
    (match deal.status with
     | Honored ->
       Some
         (sprintf
            "%s DEAL HONORED (%s <-> %s): %s"
            prefix
            (Seat.to_string deal.proposer)
            (Seat.to_string deal.counterparty)
            reason)
     | Broken ->
       let by_str =
         Option.value_map culprit ~default:"unknown" ~f:Seat.to_string
       in
       Some
         (sprintf
            "%s DEAL BROKEN by %s (%s <-> %s): %s"
            prefix
            by_str
            (Seat.to_string deal.proposer)
            (Seat.to_string deal.counterparty)
            reason)
     | Expired ->
       Some
         (sprintf
            "%s DEAL EXPIRED (%s <-> %s): %s"
            prefix
            (Seat.to_string deal.proposer)
            (Seat.to_string deal.counterparty)
            reason)
     | Active -> None)
  | Player_eliminated { seat; reason } ->
    Some
      (sprintf
         "%s *** %s ELIMINATED (%s) ***"
         prefix
         (Seat.to_string seat)
         (Sexp.to_string (Elimination_reason.sexp_of_t reason)))
  | Game_ended { outcome } ->
    Some
      (sprintf
         "%s === GAME OVER: %s ==="
         prefix
         (Game_outcome.to_display_string outcome))
  | Mulligan_taken { seat; mulligans_taken; free } ->
    if free
    then Some (sprintf "%s %s took a free mulligan" prefix (Seat.to_string seat))
    else
      Some
        (sprintf
           "%s %s took mulligan #%d"
           prefix
           (Seat.to_string seat)
           mulligans_taken)
  | Opening_hand_kept { seat; hand_size; bottomed } ->
    if bottomed = 0
    then Some (sprintf "%s %s kept %d cards" prefix (Seat.to_string seat) hand_size)
    else
      Some
        (sprintf
           "%s %s kept %d cards (bottomed %d)"
           prefix
           (Seat.to_string seat)
           hand_size
           bottomed)
;;

(** Incremental structured-deed extractor over [Event.t list].

    Relies exclusively on typed provenance fields ([Life_change_cause.t],
    [Destroy_cause.t], [Resolution_deed.t] and counter events) with zero
    human-prose string parsing. *)
module Deed_tracker = struct
  type event = t

  type cast =
    { caster : Seat.t
    ; cast_seq : int
    ; stack_target : Ids.Stack_item_id.t option
    }

  type t =
    { mutable processed_count : int
    ; mutable max_seq : int
    ; mutable active_seats : Seat.t list
    ; stack_casters : cast Ids.Stack_item_id.Table.t
    ; counter_casts_by_target : (Seat.t * int) list Ids.Stack_item_id.Table.t
    }

  let create () =
    { processed_count = 0
    ; max_seq = 0
    ; active_seats = Seat.all
    ; stack_casters = Ids.Stack_item_id.Table.create ()
    ; counter_casts_by_target = Ids.Stack_item_id.Table.create ()
    }
  ;;

  let deed_seq_for_stack t ~fallback_seq = function
    | None -> fallback_seq
    | Some stack_id ->
      (match Hashtbl.find t.stack_casters stack_id with
       | Some cast -> cast.cast_seq
       | None -> fallback_seq)
  ;;

  (* A failed counterspell cannot explain a later counter by the same
     player. Retain its cast for damage and copy attribution, but remove
     just that attempt from the target's remaining candidates. *)
  let retire_attempt t stack_id =
    match Hashtbl.find t.stack_casters stack_id with
    | Some { stack_target = Some target; cast_seq; _ } ->
      Hashtbl.change t.counter_casts_by_target target ~f:(fun attempts ->
        Option.bind attempts ~f:(fun entries ->
          let rest = List.filter entries ~f:(fun (_, seq) -> seq <> cast_seq) in
          Option.some_if (not (List.is_empty rest)) rest))
    | _ -> ()
  ;;

  let process_event t ~emit (ev : event) =
    let seq = Ids.Event_seq.to_int ev.seq in
    if seq > t.max_seq then t.max_seq <- seq;
    match ev.payload with
    | Game_started { decks; _ } ->
      let seats = List.map decks ~f:fst in
      if not (List.is_empty seats) then t.active_seats <- seats
    | Spell_cast { seat; stack_id; target; _ } ->
      let stack_target =
        match target with Some (Action.Target.Stack_item id) -> Some id | _ -> None
      in
      Hashtbl.set t.stack_casters ~key:stack_id ~data:{ caster = seat; cast_seq = seq; stack_target };
      Option.iter stack_target ~f:(fun id ->
        Hashtbl.add_multi t.counter_casts_by_target ~key:id ~data:(seat, seq))
    | Stack_countered_with_source { stack_id; card_name; countered_by; counter_spell_id } ->
      (* A redirected spell can counter a different target than the one it
         was cast at. Ward is independent of a spell aimed at the original. *)
      (match Hashtbl.find t.stack_casters stack_id with
       | Some { caster = victim; _ } when not (Seat.equal countered_by victim) ->
         let deed_seq = deed_seq_for_stack t ~fallback_seq:seq counter_spell_id in
         emit seq
           (Table_talk.Public_deed.Countered_spell
              { seq = deed_seq; actor = countered_by; victim; card_name })
       | _ -> ())
    | Stack_countered { stack_id; card_name; countered_by } ->
      (* Legacy events recorded only the two seats and the target. *)
      retire_attempt t stack_id;
      (match Hashtbl.find t.stack_casters stack_id with
       | Some { caster = victim; _ } when not (Seat.equal countered_by victim) ->
         let rec pop_matching acc = function
           | [] -> None, List.rev acc
           | (caster, cast_seq) :: rest when Seat.equal caster countered_by ->
             Some cast_seq, List.rev_append acc rest
           | entry :: rest -> pop_matching (entry :: acc) rest
         in
         let counter_cast_seq, remaining =
           pop_matching [] (Hashtbl.find_multi t.counter_casts_by_target stack_id)
         in
         if List.is_empty remaining
         then Hashtbl.remove t.counter_casts_by_target stack_id
         else Hashtbl.set t.counter_casts_by_target ~key:stack_id ~data:remaining;
         let deed_seq = Option.value counter_cast_seq ~default:seq in
         emit
           seq
           (Table_talk.Public_deed.Countered_spell
              { seq = deed_seq; actor = countered_by; victim; card_name })
       | _ -> ())
    | Life_changed { seat = victim; old_life; new_life; cause; _ } ->
      if new_life < old_life
      then (
        let amount = old_life - new_life in
        match cause with
        | Combat_damage { attacker; _ } ->
          if not (Seat.equal attacker victim)
          then
            emit
              seq
              (Table_talk.Public_deed.Combat_damage { seq; attacker; victim; amount })
        | Noncombat_damage { actor; source_name; stack_id }
        | Effect_life_loss { actor; source_name; stack_id } ->
          if not (Seat.equal actor victim)
          then (
            let deed_seq = deed_seq_for_stack t ~fallback_seq:seq stack_id in
            emit
              seq
              (Table_talk.Public_deed.Spell_damage
                 { seq = deed_seq; actor; victim; amount; spell_name = source_name }))
        | Life_payment | Life_gain | Unattributed -> ())
    | Permanent_destroyed { owner = victim; card_name; cause; _ } ->
      (match cause with
       | Effect { actor; source_name; stack_id }
       | Lethal_noncombat_damage { actor; source_name; stack_id } ->
         if not (Seat.equal actor victim)
         then (
           let deed_seq = deed_seq_for_stack t ~fallback_seq:seq stack_id in
           emit
             seq
             (Table_talk.Public_deed.Destroyed_permanent
                { seq = deed_seq; actor; victim; card_name; spell_name = source_name }))
       | Combat_or_sba -> ())
    | Stack_resolved { stack_id; controller = actor; card_name = spell_name; deeds; _ } ->
      retire_attempt t stack_id;
      let deed_seq = deed_seq_for_stack t ~fallback_seq:seq (Some stack_id) in
      List.iter deeds ~f:(function
        | Resolution_deed.Damaged_player { victim; amount } ->
          if amount > 0 && not (Seat.equal actor victim)
          then
            emit
              seq
              (Table_talk.Public_deed.Spell_damage
                 { seq = deed_seq; actor; victim; amount; spell_name })
        | Damaged_each_opponent { amount } ->
          if amount > 0
          then
            Seat.opponents actor
            |> List.filter ~f:(fun s -> List.mem t.active_seats s ~equal:Seat.equal)
            |> List.iter ~f:(fun victim ->
              emit
                seq
                (Table_talk.Public_deed.Spell_damage
                   { seq = deed_seq; actor; victim; amount; spell_name }))
        | Removed_permanent { victim; card_name } ->
          if not (Seat.equal actor victim)
          then
            emit
              seq
              (Table_talk.Public_deed.Destroyed_permanent
                 { seq = deed_seq; actor; victim; card_name; spell_name }))
    | _ -> ()
  ;;

  let advance t (events : event list) =
    let rec drop_prefix n xs =
      if n <= 0
      then xs
      else (
        match xs with
        | [] -> []
        | _ :: tl -> drop_prefix (n - 1) tl)
    in
    let deeds_rev = ref [] in
    let newly = drop_prefix t.processed_count events in
    let count = ref 0 in
    List.iter newly ~f:(fun ev ->
      incr count;
      process_event
        t
        ~emit:(fun _resolve_seq deed -> deeds_rev := deed :: !deeds_rev)
        ev);
    t.processed_count <- t.processed_count + !count;
    t.max_seq, List.rev !deeds_rev
  ;;
end

let extract_public_deeds_since ~after_seq (events : t list) =
  let tracker = Deed_tracker.create () in
  let deeds_rev = ref [] in
  List.iter events ~f:(fun ev ->
    Deed_tracker.process_event
      tracker
      ~emit:(fun resolve_seq deed ->
        if resolve_seq > after_seq then deeds_rev := deed :: !deeds_rev)
      ev);
  Int.max after_seq tracker.max_seq, List.rev !deeds_rev
;;

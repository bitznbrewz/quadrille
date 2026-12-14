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
        }
    | Permanent_destroyed of
        { card_id : Ids.Card_instance_id.t
        ; card_name : string
        ; owner : Seat.t
        ; returned_to_command_zone : bool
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
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]
end

type t =
  { seq : Ids.Event_seq.t
  ; turn : int
  ; payload : Payload.t
  }
[@@deriving sexp, bin_io, compare, equal, hash, yojson]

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
  | Stack_countered { card_name; countered_by; _ } ->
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
  | Life_changed { seat; old_life; new_life; reason } ->
    Some
      (sprintf
         "%s %s life %d -> %d (%s)"
         prefix
         (Seat.to_string seat)
         old_life
         new_life
         reason)
  | Permanent_destroyed { card_name; owner; returned_to_command_zone; _ } ->
    let dest = if returned_to_command_zone then " -> Command Zone" else " -> Graveyard" in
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
         (Sexp.to_string (Game_outcome.sexp_of_t outcome)))
;;

(** Incremental structured-deed extractor over [Event.t list].

    Engine string contracts depended on (verified by expect test in [test/pod]):
    - [Life_changed.reason] prefixes for combat damage: ["combat ("] and ["trample ("]
    - [Stack_resolved.effect_summary]:
      - ["Destroyed "] or ["destroyed "] for destroy/board-wipe attribution
      - ["Dealt <N> damage to <Seat_K | creature_name>"] for direct damage / burn-kill SBA
      - ["Entered battlefield and dealt <N> to each opponent"] for ETB table burn *)
module Deed_tracker = struct
  type event = t

  type t =
    { mutable processed_count : int
    ; mutable max_seq : int
    ; mutable active_seats : Seat.t list
    ; mutable current_attacker : Seat.t option
    ; mutable in_combat_damage : bool
    ; stack_casters : (Seat.t * int) Ids.Stack_item_id.Table.t
    ; counter_casts_by_target : (Seat.t * int) list Ids.Stack_item_id.Table.t
    ; mutable pending_pre_resolve_destroys : (int * Seat.t * string) list
    ; mutable last_burn_resolve : (Seat.t * string * int * int) option
    }

  let create () =
    { processed_count = 0
    ; max_seq = 0
    ; active_seats = Seat.all
    ; current_attacker = None
    ; in_combat_damage = false
    ; stack_casters = Ids.Stack_item_id.Table.create ()
    ; counter_casts_by_target = Ids.Stack_item_id.Table.create ()
    ; pending_pre_resolve_destroys = []
    ; last_burn_resolve = None
    }
  ;;

  let process_event t ~emit (ev : event) =
    let seq = Ids.Event_seq.to_int ev.seq in
    if seq > t.max_seq then t.max_seq <- seq;
    match ev.payload with
    | Game_started { decks; _ } ->
      let seats = List.map decks ~f:fst in
      if not (List.is_empty seats) then t.active_seats <- seats
    | Turn_started _ ->
      t.current_attacker <- None;
      t.in_combat_damage <- false;
      t.pending_pre_resolve_destroys <- [];
      t.last_burn_resolve <- None
    | Phase_changed { phase; _ } ->
      t.pending_pre_resolve_destroys <- [];
      t.last_burn_resolve <- None;
      t.in_combat_damage <- Phase.equal phase Combat_damage;
      if not t.in_combat_damage
      then (
        match phase with
        | Declare_attackers | Declare_blockers -> ()
        | _ -> t.current_attacker <- None)
    | Combat_declared { attacker_seat; _ } ->
      t.current_attacker <- Some attacker_seat;
      t.pending_pre_resolve_destroys <- [];
      t.last_burn_resolve <- None
    | Life_changed { seat = victim; old_life; new_life; reason } ->
      if new_life < old_life
         && (String.is_prefix reason ~prefix:"combat ("
             || String.is_prefix reason ~prefix:"trample (")
      then (
        match t.current_attacker with
        | Some attacker when not (Seat.equal attacker victim) ->
          emit
            seq
            (Table_talk.Public_deed.Combat_damage
               { seq; attacker; victim; amount = old_life - new_life })
        | _ -> ())
    | Combat_damage_dealt _ ->
      t.current_attacker <- None;
      t.in_combat_damage <- false;
      t.pending_pre_resolve_destroys <- [];
      t.last_burn_resolve <- None
    | Spell_cast { seat; stack_id; target; _ } ->
      Hashtbl.set t.stack_casters ~key:stack_id ~data:(seat, seq);
      (match target with
       | Some (Action.Target.Stack_item target_id) ->
         Hashtbl.add_multi t.counter_casts_by_target ~key:target_id ~data:(seat, seq)
       | _ -> ());
      t.pending_pre_resolve_destroys <- [];
      t.last_burn_resolve <- None
    | Stack_countered { stack_id; card_name; countered_by } ->
      t.pending_pre_resolve_destroys <- [];
      t.last_burn_resolve <- None;
      (match Hashtbl.find t.stack_casters stack_id with
       | Some (victim, _victim_cast_seq) when not (Seat.equal countered_by victim) ->
         let counter_cast_seq =
           Hashtbl.find_multi t.counter_casts_by_target stack_id
           |> List.find_map ~f:(fun (caster, cast_seq) ->
             if Seat.equal caster countered_by then Some cast_seq else None)
         in
         Hashtbl.remove t.counter_casts_by_target stack_id;
         let deed_seq = Option.value counter_cast_seq ~default:seq in
         emit
           seq
           (Table_talk.Public_deed.Countered_spell
              { seq = deed_seq; actor = countered_by; victim; card_name })
       | _ -> ())
    | Permanent_destroyed { owner; card_name; _ } ->
      (match t.last_burn_resolve with
       | Some (actor, spell_name, burn_resolve_seq, burn_cast_seq)
         when seq - burn_resolve_seq <= 5 ->
         if not (Seat.equal actor owner)
         then
           emit
             seq
             (Table_talk.Public_deed.Destroyed_permanent
                { seq = burn_cast_seq; actor; victim = owner; card_name; spell_name })
       | _ ->
         if not t.in_combat_damage
         then
           t.pending_pre_resolve_destroys
           <- (seq, owner, card_name) :: t.pending_pre_resolve_destroys)
    | Stack_resolved { stack_id; controller = actor; card_name = spell_name; effect_summary } ->
      t.last_burn_resolve <- None;
      let deed_seq =
        match Hashtbl.find t.stack_casters stack_id with
        | Some (_caster, cast_seq) -> cast_seq
        | None -> seq
      in
      if String.is_substring effect_summary ~substring:"Destroyed "
         || String.is_substring effect_summary ~substring:"destroyed "
      then
        List.iter (List.rev t.pending_pre_resolve_destroys) ~f:(fun (dseq, victim, card_name) ->
          if seq - dseq <= 20 && not (Seat.equal actor victim)
          then
            emit
              seq
              (Table_talk.Public_deed.Destroyed_permanent
                 { seq = deed_seq; actor; victim; card_name; spell_name }));
      t.pending_pre_resolve_destroys <- [];
      if String.is_prefix effect_summary ~prefix:"Dealt "
      then (
        let after = String.drop_prefix effect_summary 6 in
        match String.substr_index after ~pattern:" damage to " with
        | Some idx ->
          let amt_s = String.prefix after idx |> String.strip in
          let tgt_s = String.drop_prefix after (idx + 11) |> String.strip in
          (match Int.of_string_opt amt_s, Seat.of_prefix tgt_s with
           | Some amount, Some victim when not (Seat.equal actor victim) ->
             emit
               seq
               (Table_talk.Public_deed.Spell_damage
                  { seq = deed_seq; actor; victim; amount; spell_name })
           | Some _, None -> t.last_burn_resolve <- Some (actor, spell_name, seq, deed_seq)
           | _ -> ())
        | None -> ())
      else if String.is_prefix effect_summary ~prefix:"Entered battlefield and dealt "
      then (
        let after = String.drop_prefix effect_summary 30 in
        match String.substr_index after ~pattern:" to each opponent" with
        | Some idx ->
          let amt_s = String.prefix after idx |> String.strip in
          (match Int.of_string_opt amt_s with
           | Some amount ->
             let active_opps =
               Seat.opponents actor
               |> List.filter ~f:(fun s -> List.mem t.active_seats s ~equal:Seat.equal)
             in
             List.iter active_opps ~f:(fun victim ->
               emit
                 seq
                 (Table_talk.Public_deed.Spell_damage
                    { seq = deed_seq; actor; victim; amount; spell_name }))
           | None -> ())
        | None -> ())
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

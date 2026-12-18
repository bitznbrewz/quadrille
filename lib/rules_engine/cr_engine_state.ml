open! Core
open Quadrille_protocol
open Cr_types
module Dsl = Cr_card_dsl

let split_n xs n = List.take xs n, List.drop xs n

(* Once-per-turn restrictions belong to an ability, independent of its label. *)
type activation_kind = Printed of int | Granted | Cycling | Channel | Turn_face_up

type activation_plan =
  { obj_id : Ids.Card_instance_id.t
  ; kind : activation_kind
  ; ability : Dsl.Activated_ability_def.t
  ; targets : Dsl.Bound_targets.t
  ; chosen_x : int option
  }

type internal_action =
  | Int_pass
  | Int_play_land of
      { obj_id : Ids.Card_instance_id.t
      ; from_zone : Zone.t
      ; back_land : Dsl.Face_def.land_face option
      }
  | Int_cast_spell of Dsl.Cast_plan.t
  | Int_activate_ability of activation_plan

type x_action =
  | Cast of Dsl.Cast_plan.t * Card.Color.t list
  | Activate of activation_plan

(* CR 113.7a, 608.2h. An ability outlives its source. Record only
   information needed by pending abilities at the moment the source leaves.
   [became] identifies the immediate destination object for CR 400.7e. *)
type source_snapshot =
  { characteristics : Evaluated_characteristics.t option
  ; counters : int Counter_kind.Map.t
  ; tapped : bool
  ; was_attached_to : (Ids.Card_instance_id.t * Timestamp.t) option
  ; was_paired_with : (Ids.Card_instance_id.t * Timestamp.t) option
  ; dealt_damage_this_turn : bool
  ; chosen_mode : int option
  ; became : Timestamp.t
  }

type ability_source =
  { source_id : Ids.Card_instance_id.t
  ; source_timestamp : Timestamp.t
  ; public_face : Printed_characteristics.t option
  ; mutable last_known : source_snapshot option
  }

(* The subject can be the spell copied by Storm, including its cast choices. *)
type 'subject trigger =
  { source : ability_source
  ; triggered_by_trigger : bool
  ; is_chapter : bool
  ; controller : Seat.t
  ; label : string
  ; subject : 'subject option
  ; intervening_if : Dsl.Trigger_condition.t
  ; eff : Dsl.Effect.t
  ; trigger_amount : int
  ; affected_seat : Seat.t option
  ; optional_payment : Dsl.Trigger_payment.t option
  }

(* Only Additional_targets contributes to ward, retargeting and CR 608.2b.
   An empty list after filtering retains the announced split of Forked Bolt. *)
type stack_choice =
  | No_choice
  | Promised_gift of Seat.t
  | Additional_targets of { rule : Target_spec.t; targets : Action.Target.t list }

type target_version =
  { stamp : Timestamp.t
  ; controller_at_choice : Seat.t
  }

type stack_kind =
  | Spell of
      { plan : Dsl.Cast_plan.t
      ; is_copy : bool
      }
  | Triggered of trigger_subject trigger
  | Activated of
      { source : ability_source
      ; label : string
      ; resolution_text : string option
      ; eff : Dsl.Effect.t
      ; chosen_x : int option
      }

and stack_item =
  { stack_id : Ids.Stack_item_id.t
  ; origin_stack_id : Ids.Stack_item_id.t
  ; controller : Seat.t
  ; card_name : string
  ; oracle_text : string
  ; source_card_id : Ids.Card_instance_id.t
  ; target : Action.Target.t option
  ; target_rule : Target_spec.t
  ; choice : stack_choice
  ; announcements : string list
  ; target_versions : (Ids.Card_instance_id.t * target_version) list
  ; kind : stack_kind
  }

(* A subject is fixed by the triggering event (e.g. Ghyrson or ward). It
   is not a chosen target, even when the effect uses the same operation. *)
and trigger_subject =
  | Event_permanent of ability_source
  | Event_player of Seat.t
  | Event_stack_item of Ids.Stack_item_id.t
  | Storm_spell of stack_item

type pending_trigger = trigger_subject trigger

(* CR 603.7. One occurrence, with its own controller and source visit.
   The optional zone guard is checked at the event, before announcement. *)
module Delayed_trigger = struct
  type t =
    { step : Dsl.Trigger_event.step
    ; whose : Player_rel.t
    ; source_zone : Zone.t option
    ; trigger : pending_trigger
    }
end

(* A grant to one object is tied to its visit to the zone (CR 400.7).
   A filter grant can cover cards arriving after the grant resolved. *)
module Play_permission = struct
  type scope =
    | One of Ids.Card_instance_id.t * Timestamp.t
    | Matching of
        { filter : Object_filter.t
        ; source : ability_source
        ; affected : Seat.t option
        ; x : int option
        ; trigger_amount : int
        }

  type t =
    { player : Seat.t
    ; lands : bool
    ; zone : Zone.t
    ; scope : scope
    ; duration : Dsl.Permission_duration.t
    ; free_cast : bool
    ; stack_exit : Cr_object.stack_exit
    }
end

(* Keep unplaced triggers separate from triggers created by announcing
   targets. The latter wait for the next CR 603.3b round. *)
type trigger_batch =
  | Order_triggers of pending_trigger list
  | Place_triggers of pending_trigger list

type payment_option =
  | Choose_recipient of Seat.t
  | Pay_card of Ids.Card_instance_id.t
  | Pay_mana_mode of Ids.Card_instance_id.t option * Seat.t * Mana_symbol.t

type resolution_context =
  { resolving : stack_item
  ; mutable deeds_rev : Event.Resolution_deed.t list
  ; mutable final_summary : string option
  }

type replacement_choice =
  | Damage
  | Entry of Ids.Card_instance_id.t

type choice_origin =
  | Standalone
  | Rule_action
  | During_resolution of resolution_context
  | Replacement of replacement_choice * resolution_context option

type choice_continuation =
  | Resume_choice of
      { origin : choice_origin
      ; validate : int list -> (unit, string) Result.t
      ; resume : int list -> unit
      }
  | Choose_activation_payment of
      { plan : activation_plan
      ; candidates : payment_option list
      }
  | Trigger_payment_prompt of
      { item : stack_item
      ; payer : Seat.t
      ; event_subject : Action.Target.t option
      ; mana : Cr_mana_cost.t
      ; if_paid : [ `Prevent | `Resolve ]
      }
  | Choose_x of { action : x_action; x_options : int list }
  | Choose_trigger_target of
      { stack_id : Ids.Stack_item_id.t
      ; candidates : Action.Target.t list
      }

module Opening = struct
  type seat_stage =
    | Decide
    | Redraw
    | Chosen of Ids.Card_instance_id.t list
    | Bottom of
        { hand : Ids.Card_instance_id.t list
        ; count : int
        }
    | Kept

  type t =
    { stage : seat_stage Array.t
    ; mulls : int Array.t
    ; free_first : bool
    }

  let is_kept t seat =
    match t.stage.(Seat.to_int seat) with
    | Kept -> true
    | Decide | Redraw | Chosen _ | Bottom _ -> false
  ;;

  let bottom_count ~free_first m = if free_first then Int.max 0 (m - 1) else m

end

(* CR 702.26g-i. Only a direct return is scheduled. Its indirect
   attachments follow it if that same object actually phases in. *)
type phase_return = Phase_in of Ids.Card_instance_id.t * Timestamp.t * phase_return list

type player_state =
  { deck_name : string
  ; deck_primer : string
  ; commander_colors : Card.Color.t list
  ; mutable alive : bool
  ; mutable life : int
  ; mana_pool : Mana_pool.t
  ; mutable library : Ids.Card_instance_id.t list
  ; mutable hand : Ids.Card_instance_id.t list
  ; mutable graveyard : Ids.Card_instance_id.t list
  ; mutable exile : Ids.Card_instance_id.t list
  ; mutable command_zone : Ids.Card_instance_id.t list
  ; mutable commander_casts : int
  ; commander_damage_from : int Array.t
  ; mutable standing_yield : Action.Standing_yield.t option
  ; mutable hold_priority : bool
  ; mutable drew_from_empty_library : bool
  ; mutable cards_drawn_this_turn : int
  ; mutable extra_land_drops_this_turn : int
  ; mutable spells_cast_this_turn : int
  ; mutable instants_sorceries_cast : int
  ; mutable life_gained_this_turn : int
  ; mutable cant_gain_life_this_turn : bool
  ; mutable life_lost_this_turn : int
  ; mutable dealt_damage_this_turn : bool
  ; mutable noncombat_damage_dealt_to_opps_this_turn : int
  ; mutable spells_cast_by_name : int String.Map.t
  ; mutable protected_until_next_turn : bool
  ; mutable hand_size_rule : (Timestamp.t * int option) option
  ; mutable hexproof_this_turn : bool
  ; mutable rad_counters : int
  ; mutable experience_counters : int
  ; mutable phase_in_at_untap : phase_return list
  }

type combat_damage_stage =
  | Pending_first_strike
  | In_first_strike_priority
  | Pending_regular
  | In_regular_priority
[@@deriving equal]

type walker_target =
  | Attacked of Ids.Card_instance_id.t
  | Removed_from_combat

type combat_state =
  { mutable attackers_declared : bool
  ; mutable walker_targets : walker_target Ids.Card_instance_id.Map.t
  ; mutable attacks : Action.Attack_assignment.t list
  ; mutable defenders_to_block : Seat.t list
  ; mutable blockers_declared : bool
  ; mutable blocks : Action.Block_assignment.t list
  ; mutable blocked_attackers : Ids.Card_instance_id.Set.t
  ; mutable blocking_creatures : Ids.Card_instance_id.Set.t
  ; mutable first_strikers : Ids.Card_instance_id.Set.t
  ; mutable damage_stage : combat_damage_stage
  ; mutable prevent_all_combat_damage : bool
  }

type eval_obj_key =
  { id : Ids.Card_instance_id.t
  ; controller : Seat.t
  ; owner : Seat.t
  ; timestamp : int
  ; tapped : bool
  ; phased_out : bool
  ; suspected : bool
  ; attached_to : Ids.Card_instance_id.t option
  ; copy_of : Printed_characteristics.t option
  ; paired_with : Ids.Card_instance_id.t option
  ; counter_state : int Counter_kind.Map.t
  ; attacking : bool
  ; dealt_damage : bool
  }
[@@deriving equal]

type eval_player_key =
  { alive : bool
  ; life : int
  ; hand_size : int
  ; graveyard_size : int
  ; dealt_damage : bool
  ; noncombat_damage : int
  ; lost : int
  ; gained : int
  ; draws : int
  ; casts : int
  ; instants : int
  ; experience : int
  ; rad : int
  }
[@@deriving equal]

type eval_cache_key =
  { active_seat : Seat.t
  ; player_filter_state : eval_player_key list
  ; effect_states : (int * int * bool) list
  ; objects : eval_obj_key list
  }
[@@deriving equal]

type t =
  { game_id : Ids.Game_id.t
  ; max_turns : int
  ; enable_talk : bool
  ; seats : Seat.t list
  ; extra_defs : Dsl.Card_def.t String.Map.t
  ; rng : Splittable_random.t
  ; objects : Cr_object.t Ids.Card_instance_id.Table.t
  ; players : player_state Array.t
  ; mutable battlefield : Ids.Card_instance_id.t list
  ; mutable stack : stack_item list
  ; mutable pending_triggers : pending_trigger list
  ; mutable delayed_triggers : Delayed_trigger.t list
  ; mutable play_permissions : Play_permission.t list
  ; mutable trigger_batches : trigger_batch list
  ; mutable active_effects : Cr_layers.Continuous_effect.t list
  ; mutable phased_static_grants : Int.Set.t Ids.Card_instance_id.Map.t
  ; mutable effect_provenance : (Seat.t * string * Ids.Stack_item_id.t option) Int.Map.t
  ; mutable commanders_pending_cz_sba : Ids.Card_instance_id.t list
  ; mutable extra_turns : Seat.t list
  ; mutable extra_combats : int
  ; mutable resume_turn : Seat.t option
  ; mutable turn : int
  ; mutable active_seat : Seat.t
  ; mutable priority_seat : Seat.t
  ; mutable phase : Phase.t
  ; mutable consecutive_passes : int
  ; mutable lands_played_this_turn : int
  ; mutable draw_step_done : bool
  ; mutable cleanup_priority : bool
  ; mutable total_spells_cast_this_turn : int
  ; mutable turn_talk_done : bool
  ; mutable combat_talk_done : bool
  ; mutable pending_talk : (Table_talk.Trigger.t * Seat.t list) option
  ; mutable pending_prompt : (Seat.t * Action.Prompt_kind.t) option
  ; mutable pending_internal_choices : internal_action list
  ; mutable pending_continuation : choice_continuation option
  ; mutable opening : Opening.t option
  ; mutable pending_first_turn : bool
  ; mutable pending_target_choices :
      (Ids.Stack_item_id.t * Seat.t * string * Action.Target.t list) list
  ; mutable combat : combat_state
  ; mutable next_card_id : Ids.Card_instance_id.t
  ; mutable next_stack_id : Ids.Stack_item_id.t
  ; mutable next_timestamp : int
  ; mutable next_effect_id : int
  ; mutable next_seq : Ids.Event_seq.t
  ; mutable events_rev : Event.t list
  ; mutable recent_talk_rev : Table_talk.Public_utterance.t list
  ; mutable recent_log_rev : string list
  ; mutable entry_reveals : (Ids.Card_instance_id.t * Timestamp.t * Card.Visibility.t) list
  ; state_hash_counts : (int * int list) Int.Table.t
  ; mutable outcome : Event.Game_outcome.t option
  ; mutable eval_cache :
      (eval_cache_key * Evaluated_characteristics.t Ids.Card_instance_id.Map.t) option
  ; mutable raw_priority_checks : int
  ; mutable auto_passes_compressed : int
  ; mutable prompt_reported : bool
  ; mutable decisions_requested : int
  ; mutable tier_1_decisions : int
  ; mutable tier_2_decisions : int
  ; mutable talk_windows_opened : int
  ; mutable utterances_spoken : int
  ; mutable illegal_actions_rejected : int
  ; mutable check_invariants : bool
  ; mutable resolving_stack_context : resolution_context option
  }

let player t seat = t.players.(Seat.to_int seat)
let game_id t = t.game_id
let deck_name t seat = (player t seat).deck_name
let deck_primer t seat = (player t seat).deck_primer

let next_ts t =
  let ts = t.next_timestamp in
  t.next_timestamp <- ts + 1;
  ts
;;

let next_eff_id t =
  let id = t.next_effect_id in
  t.next_effect_id <- id + 1;
  id
;;

let obj_exn t id = Hashtbl.find_exn t.objects id
let find_obj t id = Hashtbl.find t.objects id
let lookup_def t oracle = Dsl.lookup ~extra_defs:t.extra_defs oracle

(* Protocol cards encode a planeswalker as an artifact or enchantment.
   Outside play neither placeholder is part of the actual type line.
   Battlefield checks must use the current evaluated types instead. *)
let face_has_type t (face : Card.Oracle_card.t) typ =
  List.mem face.types typ ~equal:Card.Card_type.equal
  && not (lookup_def t face).is_planeswalker
;;

let track_source (obj : Cr_object.t) =
  { source_id = obj.id
  ; source_timestamp = obj.timestamp
  ; public_face = Option.some_if (not obj.face_down) (Cr_object.current_face obj)
  ; last_known = None
  }
;;

let ability_source item =
  match item.kind with
  | Spell _ -> None
  | Activated { source; _ } | Triggered { source; _ } -> Some source
;;

let same_source_object t source =
  Timestamp.equal (obj_exn t source.source_id).timestamp source.source_timestamp
;;

let additional_targets = function
  | Additional_targets { targets; _ } -> targets
  | No_choice | Promised_gift _ -> []
;;

(* CR 400.7. Instance IDs survive a zone change, the target does not. *)
let target_versions t target choice =
  List.filter_map (Option.to_list target @ additional_targets choice) ~f:(function
    | Action.Target.Permanent id ->
      let o = obj_exn t id in
      Some (id, { stamp = o.timestamp; controller_at_choice = o.controller })
    | Player _ | Stack_item _ -> None)
;;

let same_target_object t item = function
  | Action.Target.Permanent id ->
    Option.exists (List.Assoc.find item.target_versions id ~equal:Ids.Card_instance_id.equal)
      ~f:(fun version -> Timestamp.equal version.stamp (obj_exn t id).timestamp)
  | Player _ | Stack_item _ -> true
;;

(* Changing one target never renews any of the other targets. *)
let retarget t item target =
  let others =
    match item.target with
    | Some (Permanent id) -> List.Assoc.remove item.target_versions id ~equal:Ids.Card_instance_id.equal
    | _ -> item.target_versions
  in
  { item with target; target_versions = target_versions t target No_choice @ others }
;;

let prune_effect_provenance t =
  if not (Map.is_empty t.effect_provenance)
  then (
    let active_ids =
      List.fold t.active_effects ~init:Int.Set.empty ~f:(fun acc eff ->
        Set.add acc eff.id)
    in
    t.effect_provenance
    <- Map.filter_keys t.effect_provenance ~f:(fun id -> Set.mem active_ids id))
;;

let emit t payload =
  let seq = t.next_seq in
  t.next_seq <- Ids.Event_seq.succ seq;
  let ev : Event.t = { seq; turn = t.turn; payload } in
  t.events_rev <- ev :: t.events_rev;
  (match Event.to_transcript_line ~reveal_private:false ev with
   | Some line -> t.recent_log_rev <- line :: List.take t.recent_log_rev 19
   | None -> ());
  seq
;;

let all_seats t = t.seats

(* [t.seats] retains the original seating for logs and ownership. Turn-order
   choices and opponent lists must skip players who have left the game. *)
let still_playing t s = List.mem t.seats s ~equal:Seat.equal && (player t s).alive
let apnap_order_in_game t ~active = List.filter (Seat.apnap_order ~active) ~f:(still_playing t)
let opponents_in_game t seat = List.filter (Seat.opponents seat) ~f:(still_playing t)

let alive_seats t = List.filter t.seats ~f:(fun s -> (player t s).alive)

let next_alive_seat t from =
  let rec loop s steps =
    if steps > 4
    then None
    else if (player t s).alive
    then Some s
    else loop (Seat.next s) (steps + 1)
  in
  loop (Seat.next from) 1
;;

(* CR 800.4j. Keep the turn's seat as the turn-order anchor after
   elimination. Only the right to receive priority passes to a survivor. *)
let first_priority_seat t =
  if (player t t.active_seat).alive then t.active_seat
  else Option.value (next_alive_seat t t.active_seat) ~default:t.active_seat
;;

let prev_alive_seat t from =
  let alive = alive_seats t in
  match List.rev alive with
  | [] -> None
  | _ ->
    let rec step s n =
      if n > 4
      then None
      else (
        let prev =
          match s with
          | Seat.Seat_0 -> Seat.Seat_3
          | Seat_1 -> Seat_0
          | Seat_2 -> Seat_1
          | Seat_3 -> Seat_2
        in
        if (player t prev).alive then Some prev else step prev (n + 1))
    in
    step from 1
;;

let shuffle_ids rng ids =
  let arr = Array.of_list ids in
  let n = Array.length arr in
  for i = n - 1 downto 1 do
    let j = Splittable_random.int rng ~lo:0 ~hi:i in
    let tmp = arr.(i) in
    arr.(i) <- arr.(j);
    arr.(j) <- tmp
  done;
  Array.to_list arr
;;

(* CR 701.20d. A revealed library card becomes a new, hidden object
   when the cards containing it are shuffled or otherwise reordered.
   Continuous permission to see the top is evaluated separately. *)
let conceal_reordered_cards t ids =
  List.iter ids ~f:(fun id ->
    let obj = obj_exn t id in
    match obj.visibility with
    | Hidden_from_all -> ()
    | Public | Only _ ->
      assert (Zone.equal obj.zone Library);
      Cr_object.reset_for_zone_change obj ~new_zone:Library ~new_timestamp:(next_ts t))
;;

let shuffled_library t ids =
  conceal_reordered_cards t ids;
  shuffle_ids t.rng ids
;;

(* Opening draws do not fire in-game triggers or count against the turn's draws. *)
let draw_opening_hand t seat =
  let p = player t seat in
  let drawn, rest = split_n p.library 7 in
  p.library <- rest;
  List.iter drawn ~f:(fun id ->
    let o = obj_exn t id in
    o.zone <- Hand;
    o.visibility <- Only [ seat ];
    p.hand <- id :: p.hand;
    ignore
      (emit t (Card_drawn { seat; card_name_private = Cr_object.physical_name o }) : Ids.Event_seq.t))
;;

(* CR 103.5, 800.6. Resolve a round after all declarations. Shuffle in
   turn order so the shared random stream is independent of response timing.
   Bottom selections stay private and take effect together before a player
   may declare again. Recheck after a player leaves during setup too. *)
let advance_opening_round t (op : Opening.t) =
  let put_in_library ids =
    List.iter ids ~f:(fun id ->
      let obj = obj_exn t id in
      obj.zone <- Library;
      obj.visibility <- Hidden_from_all)
  in
  if not (Array.exists op.stage ~f:(function Decide -> true | _ -> false))
  then
    List.iter t.seats ~f:(fun seat ->
      let idx = Seat.to_int seat in
      match op.stage.(idx) with
      | Redraw ->
        let p = player t seat in
        put_in_library p.hand;
        p.library <- shuffled_library t (p.hand @ p.library);
        p.hand <- [];
        draw_opening_hand t seat;
        let count = Opening.bottom_count ~free_first:op.free_first op.mulls.(idx) in
        op.stage.(idx) <- (if count = 0 then Decide else Bottom { hand = p.hand; count })
      | _ -> ());
  if not (Array.exists op.stage ~f:(function Bottom _ -> true | _ -> false))
  then
    List.iter t.seats ~f:(fun seat ->
      let idx = Seat.to_int seat in
      match op.stage.(idx) with
      | Chosen ids ->
        let p = player t seat in
        let chosen = Ids.Card_instance_id.Set.of_list ids in
        p.hand <- List.filter p.hand ~f:(fun id -> not (Set.mem chosen id));
        put_in_library ids;
        p.library <- p.library @ ids;
        op.stage.(idx) <- Decide
      | _ -> ())
;;

let first_opening_prompt t (op : Opening.t) =
  List.find_map t.seats ~f:(fun seat ->
    let idx = Seat.to_int seat in
    let prompt header count options =
      Some
        ( seat
        , Action.Prompt_kind.Choose_options
            { header; min_choices = count; max_choices = count; options } )
    in
    match op.stage.(idx) with
    | Kept | Redraw | Chosen _ -> None
    | Decide ->
      let can_mull = not (List.is_empty (player t seat).hand) in
      let options = if can_mull then [ "Keep"; "Mulligan" ] else [ "Keep" ] in
      prompt "Opening hand: keep or mulligan?" 1 options
    | Bottom { hand; count } ->
      prompt
        (sprintf "Put %d card(s) on bottom of library" count)
        count
        (List.map hand ~f:(fun id -> Cr_object.physical_name (obj_exn t id))))
;;

let refresh_opening_prompt t op =
  advance_opening_round t op;
  t.pending_continuation <- None;
  t.pending_prompt <- first_opening_prompt t op;
  if Option.is_none t.pending_prompt
  then (
    t.opening <- None;
    t.pending_first_turn <- true)
;;

let empty_combat () =
  { attackers_declared = false
  ; walker_targets = Ids.Card_instance_id.Map.empty
  ; attacks = []
  ; defenders_to_block = []
  ; blockers_declared = false
  ; blocks = []
  ; blocked_attackers = Ids.Card_instance_id.Set.empty
  ; blocking_creatures = Ids.Card_instance_id.Set.empty
  ; first_strikers = Ids.Card_instance_id.Set.empty
  ; damage_stage = Pending_first_strike
  ; prevent_all_combat_damage = false
  }
;;

let is_high_leverage_card (oracle : Card.Oracle_card.t) ~from_command_zone =
  from_command_zone
  || Card.Oracle_card.mana_value oracle >= 5
  ||
  match oracle.effect_spec with
  | Board_wipe_creatures | Pump_all_own_creatures _ -> true
  | _ -> false
;;

let reject t seat reason =
  t.illegal_actions_rejected <- t.illegal_actions_rejected + 1;
  ignore (emit t (Illegal_action_rejected { seat; reason }) : Ids.Event_seq.t);
  Error reason
;;

(* Decisions suspend resolution locally. Only the ordered option indices travel
   over the wire and into the replay. Never capture an external source of state. *)
let pending_choice_origin t =
  match t.pending_continuation with
  | Some (Resume_choice { origin; _ }) -> origin
  | _ -> Standalone
;;

(* Restore the stack context around the entire chain, including subsequent
   players and any decisions caused by their actions. *)
let resume_choice t origin resume indices =
  let previous = t.resolving_stack_context in
  t.resolving_stack_context <-
    (match origin with
     | Standalone | Rule_action -> None
     | During_resolution context -> Some context
     | Replacement (_, context) -> context);
  Exn.protect ~f:(fun () -> resume indices)
    ~finally:(fun () -> t.resolving_stack_context <- previous)
;;

let choose ?replacement ?(suspend_sbas = false) ?(validate = fun _ -> Ok ())
    t seat header ~min ~max options resume =
  let max_choices = Int.min max (List.length options) in
  let min_choices = Int.min min max_choices in
  if max_choices = 0 then resume []
  else (
    assert (Option.is_none t.pending_prompt && Option.is_none t.pending_continuation);
    t.pending_prompt <- Some (seat, Choose_options { header; min_choices; max_choices; options });
    let origin =
      match replacement, t.resolving_stack_context with
      | Some event, context -> Replacement (event, context)
      | None, Some context -> During_resolution context
      | None, None -> if suspend_sbas then Rule_action else Standalone
    in
    t.pending_continuation <- Some (Resume_choice { origin; validate; resume }))
;;

let choose_one ?replacement ?suspend_sbas ?validate t seat header options f =
  let validate = Option.map validate ~f:(fun check -> function i :: _ -> check i | [] -> Ok ()) in
  choose ?replacement ?suspend_sbas ?validate t seat header ~min:1 ~max:1 options
    (function i :: _ -> f i | [] -> ())
;;

let choose_cards ?replacement ?suspend_sbas t seat header ~min ~max ids f =
  let options =
    List.map ids ~f:(fun id ->
      sprintf "%s (#%d)" (Cr_object.name (obj_exn t id)) (Ids.Card_instance_id.to_int id))
  in
  choose ?replacement ?suspend_sbas t seat header ~min ~max options (fun indices -> f (List.map indices ~f:(List.nth_exn ids)))
;;

(* CR 101.4b–c. Public simultaneous choices can include earlier decisions.
   A full permutation is required only when there is more than one task. *)
let question_with_prior announced question =
  String.concat ~sep:"\n" (List.rev (question :: announced))
;;

let choose_order t seat question choices ~describe finish =
  match choices with
  | [] | [ _ ] -> finish choices
  | _ ->
    let items = Array.of_list choices in
    let count = Array.length items in
    choose ~suspend_sbas:true t seat question ~min:count ~max:count
      (List.map choices ~f:describe)
      (fun indices -> finish (List.map indices ~f:(Array.get items)))
;;

let rec after_choice t f =
  match t.pending_continuation with
  | Some (Resume_choice { origin; validate; resume }) ->
    let resume indices =
      resume indices;
      after_choice t f
    in
    t.pending_continuation <- Some (Resume_choice { origin; validate; resume })
  | _ -> f ()
;;

let finish_resolution t context summary =
  after_choice t (fun () ->
    let item = context.resolving in
    ignore
      (emit t
         (Stack_resolved
            { stack_id = item.origin_stack_id
            ; card_name = item.card_name
            ; controller = item.controller
            ; effect_summary = Option.value context.final_summary ~default:summary
            ; deeds = List.rev context.deeds_rev
            })
       : Ids.Event_seq.t))
;;

open! Core
open Quadrille_protocol
open Cr_types
module Dsl = Cr_card_dsl

let split_n xs n = List.take xs n, List.drop xs n

type internal_action =
  | Int_pass
  | Int_play_land of
      { obj_id : Ids.Card_instance_id.t
      ; from_zone : Zone.t
      ; mdfc_land : Dsl.Mdfc_land_side.t option
      }
  | Int_cast_spell of
      { obj_id : Ids.Card_instance_id.t
      ; from_zone : Zone.t
      ; target : Action.Target.t option
      ; use_overload : bool
      ; use_flashback : bool
      ; use_retrace : bool
      ; pay_with_citadel_life : bool
      ; free_commander : bool
      ; x_value : int
      }
  | Int_activate_ability of
      { obj_id : Ids.Card_instance_id.t
      ; ability_index : int
      ; target : Action.Target.t option
      ; x_value : int
      }
  | Int_cycle of { obj_id : Ids.Card_instance_id.t }
  | Int_channel of
      { obj_id : Ids.Card_instance_id.t
      ; target : Action.Target.t option
      }

type pending_trigger =
  { source_id : Ids.Card_instance_id.t
  ; controller : Seat.t
  ; label : string
  ; target : Action.Target.t option
  ; target_spec : Target_spec.t
  ; eff : Dsl.Effect.t
  ; trigger_amount : int
  ; affected_seat : Seat.t option
  ; optional_payment : Dsl.Trigger_payment.t option
  }

type stack_kind =
  | Spell of
      { obj_id : Ids.Card_instance_id.t
      ; use_overload : bool
      ; x_value : int
      ; mode_indices : int list
      ; is_copy : bool
      }
  | Triggered of
      { source_id : Ids.Card_instance_id.t
      ; label : string
      ; eff : Dsl.Effect.t
      ; trigger_amount : int
      ; affected_seat : Seat.t option
      ; optional_payment : Dsl.Trigger_payment.t option
      }
  | Activated of
      { source_id : Ids.Card_instance_id.t
      ; label : string
      ; eff : Dsl.Effect.t
      ; x_value : int
      }

type stack_item =
  { stack_id : Ids.Stack_item_id.t
  ; controller : Seat.t
  ; card_name : string
  ; oracle_text : string
  ; source_card_id : Ids.Card_instance_id.t
  ; target : Action.Target.t option
  ; kind : stack_kind
  }

type choice_continuation =
  | Modal_spell_cast of
      { stack_id : Ids.Stack_item_id.t
      ; modes : (string * Target_spec.t * Dsl.Effect.t) list
      }
  | Trigger_payment_prompt of
      { controller : Seat.t
      ; payer : Seat.t
      ; source_id : Ids.Card_instance_id.t
      ; label : string
      ; target : Action.Target.t option
      ; eff : Dsl.Effect.t
      ; trigger_amount : int
      ; affected_seat : Seat.t option
      ; payment : Dsl.Trigger_payment.t
      }
  | Choose_toxic_deluge_x of
      { stack_id : Ids.Stack_item_id.t
      ; x_options : int list
      }
  | Choose_x_spell_cast of
      { obj_id : Ids.Card_instance_id.t
      ; from_zone : Zone.t
      ; target : Action.Target.t option
      ; use_overload : bool
      ; use_flashback : bool
      ; use_retrace : bool
      ; free_commander : bool
      ; leave_open : Card.Color.t list
      ; x_options : int list
      }
  | Choose_x_ability_activate of
      { obj_id : Ids.Card_instance_id.t
      ; ability_index : int
      ; target : Action.Target.t option
      ; x_options : int list
      }
  | Choose_donation_recipient of
      { controller : Seat.t
      ; source_id : Ids.Card_instance_id.t
      ; donated_id : Ids.Card_instance_id.t
      ; recipients : Seat.t list
      }
  | Choose_trigger_target of
      { stack_id : Ids.Stack_item_id.t
      ; candidates : Action.Target.t list
      }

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
  ; mutable spells_cast_this_turn : int
  ; mutable life_gained_this_turn : int
  ; mutable life_lost_this_turn : int
  ; mutable noncombat_damage_dealt_to_opps_this_turn : int
  ; mutable approaches_cast_this_game : int
  ; mutable teferis_protection_active : bool
  ; mutable no_max_hand_size_forever : bool
  ; mutable emry_castable_artifact : Ids.Card_instance_id.t option
  ; mutable arcane_denial_next_upkeep_draws : int
  }

type combat_damage_stage =
  | Pending_first_strike
  | In_first_strike_priority
  | Pending_regular
  | In_regular_priority
[@@deriving equal]

type combat_state =
  { mutable attackers_declared : bool
  ; mutable attacks : Action.Attack_assignment.t list
  ; mutable defenders_to_block : Seat.t list
  ; mutable blockers_declared : bool
  ; mutable blocks : Action.Block_assignment.t list
  ; mutable blocked_attackers : Ids.Card_instance_id.Set.t
  ; mutable damage_stage : combat_damage_stage
  ; mutable prevent_all_combat_damage : bool
  ; mutable sokrates_protected : (Ids.Card_instance_id.t * Seat.t) list
  }

type eval_obj_key =
  { id : Ids.Card_instance_id.t
  ; controller : Seat.t
  ; owner : Seat.t
  ; timestamp : int
  ; tapped : bool
  ; phased_out : bool
  ; suspected : bool
  ; cant_be_blocked : bool
  ; cant_block : bool
  ; attached_to : Ids.Card_instance_id.t option
  ; copy_of : Card.Oracle_card.t option
  ; subtypes : Subtype.t list
  ; plus_one : int
  ; minus_one : int
  ; vow : int
  }
[@@deriving equal]

type eval_cache_key =
  { active_seat : Seat.t
  ; player_lives : int * int * int * int
  ; player_hands : int * int * int * int
  ; effect_states : (int * int * bool) list
  ; objects : eval_obj_key list
  }
[@@deriving equal]

type t =
  { game_id : Ids.Game_id.t
  ; max_turns : int
  ; enable_talk : bool
  ; seats : Seat.t list
  ; rng : Splittable_random.t
  ; objects : Cr_object.t Ids.Card_instance_id.Table.t
  ; players : player_state Array.t
  ; mutable battlefield : Ids.Card_instance_id.t list
  ; mutable stack : stack_item list
  ; mutable pending_triggers : pending_trigger list
  ; mutable active_effects : Cr_layers.Continuous_effect.t list
  ; mutable commanders_pending_cz_sba : Ids.Card_instance_id.t list
  ; mutable turn : int
  ; mutable active_seat : Seat.t
  ; mutable priority_seat : Seat.t
  ; mutable phase : Phase.t
  ; mutable consecutive_passes : int
  ; mutable lands_played_this_turn : int
  ; mutable draw_step_done : bool
  ; mutable total_spells_cast_this_turn : int
  ; mutable turn_talk_done : bool
  ; mutable combat_talk_done : bool
  ; mutable pending_talk : (Table_talk.Trigger.t * Seat.t list) option
  ; mutable pending_prompt : (Seat.t * Action.Prompt_kind.t) option
  ; mutable pending_internal_choices : internal_action list
  ; mutable pending_continuation : choice_continuation option
  ; mutable pending_target_choices :
      (Ids.Stack_item_id.t * Seat.t * string * Action.Target.t list) list
  ; mutable attack_rejects_on_prompt : int
  ; mutable combat : combat_state
  ; mutable next_card_id : Ids.Card_instance_id.t
  ; mutable next_stack_id : Ids.Stack_item_id.t
  ; mutable next_timestamp : int
  ; mutable next_effect_id : int
  ; mutable next_seq : Ids.Event_seq.t
  ; mutable events_rev : Event.t list
  ; mutable recent_talk_rev : Table_talk.Public_utterance.t list
  ; mutable recent_log_rev : string list
  ; state_hash_counts : int Int.Table.t
  ; mutable outcome : Event.Game_outcome.t option
  ; mutable exquisite_sanguine_ticks : int
  ; mutable in_exquisite_sanguine_shortcut : bool
  ; mutable eval_cache :
      (eval_cache_key * Evaluated_characteristics.t Ids.Card_instance_id.Map.t) option
  ; mutable raw_priority_checks : int
  ; mutable auto_passes_compressed : int
  ; mutable decisions_requested : int
  ; mutable tier_1_decisions : int
  ; mutable tier_2_decisions : int
  ; mutable talk_windows_opened : int
  ; mutable utterances_spoken : int
  ; mutable illegal_actions_rejected : int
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

let apnap_order_in_game t ~active =
  Seat.apnap_order ~active
  |> List.filter ~f:(fun s -> List.mem t.seats s ~equal:Seat.equal)
;;

let opponents_in_game t seat =
  Seat.opponents seat
  |> List.filter ~f:(fun s -> List.mem t.seats s ~equal:Seat.equal)
;;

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

(* ========================================================================= *)
(*  CR 613 Continuous Effects Layer Evaluation                               *)
(* ========================================================================= *)

let eval_context t : Cr_layers.Eval_context.t =
  { active_seat = t.active_seat
  ; life_of = (fun s -> (player t s).life)
  ; hand_size_of = (fun s -> List.length (player t s).hand)
  }
;;

let static_effects_for_object
  ~(ctx : Cr_layers.Eval_context.t)
  ~(obj : Cr_object.t)
  ~(eval_so_far : Evaluated_characteristics.t Ids.Card_instance_id.Map.t)
  : Cr_layers.Continuous_effect.t list
  =
  let def = Dsl.lookup obj.oracle in
  let ctrl =
    match Map.find eval_so_far obj.id with
    | Some e -> e.controller
    | None -> obj.controller
  in
  let count_own_artifacts () =
    Map.count eval_so_far ~f:(fun e ->
      Seat.equal e.controller ctrl && Evaluated_characteristics.is_artifact e)
  in
  let base_id = -(Ids.Card_instance_id.to_int obj.id * 1000) in
  let mk offset filter modification : Cr_layers.Continuous_effect.t =
    { id = base_id + offset
    ; source_id = Some obj.id
    ; source_controller = ctrl
    ; timestamp = obj.timestamp
    ; duration = While_source_on_battlefield
    ; filter
    ; modification
    ; from_static_ability = true
    }
  in
  let from_extra_kws =
    List.mapi def.extra_keywords ~f:(fun i kw ->
      mk (1 + i) (Specific obj.id) (Add_keyword kw))
  in
  (* Urza Construct token dynamic +1/+1 per artifact *)
  let from_urza_token =
    if obj.is_token && String.equal obj.oracle.name "Construct"
       && Option.equal Int.equal obj.oracle.power (Some 0)
       && Option.equal Int.equal obj.oracle.toughness (Some 0)
    then (
      let n = count_own_artifacts () in
      [ mk 30 (Specific obj.id) (Modify_pt (n, n)) ])
    else []
  in
  (* Vow counters prevent attacking the player who placed them (here: opponents of controller) *)
  let from_vow =
    if Cr_object.counter_count obj Vow > 0
    then
      List.mapi (Seat.opponents ctrl) ~f:(fun i opp ->
        mk (35 + i) (Specific obj.id) (Cant_attack_seat opp))
    else []
  in
  let from_statics =
    List.concat_mapi def.statics ~f:(fun idx st ->
      let off = 40 + (idx * 5) in
      match st with
      | Deaths_shadow_pt ->
        let x = ctx.life_of ctrl in
        [ mk off (Specific obj.id) (Modify_pt (-x, -x)) ]
      | Elenda_life_pt ->
        let life = ctx.life_of ctrl in
        let l1 =
          if life > 40
          then
            [ mk off (Specific obj.id) (Modify_pt (1, 1))
            ; mk (off + 1) (Specific obj.id) (Add_keyword Menace)
            ]
          else []
        in
        let l2 =
          if life >= 50
          then [ mk (off + 2) (Specific obj.id) (Modify_pt (5, 5)) ]
          else []
        in
        l1 @ l2
      | Master_of_etherium_cda_and_lord ->
        let n = count_own_artifacts () in
        [ mk off (Specific obj.id) (Set_cda_pt (n, n))
        ; mk (off + 1) (Other_own_artifact_creatures ctrl) (Modify_pt (1, 1))
        ]
      | Psychosis_crawler_cda ->
        let h = ctx.hand_size_of ctrl in
        [ mk off (Specific obj.id) (Set_cda_pt (h, h)) ]
      | Storm_kiln_artist_power ->
        let n = count_own_artifacts () in
        [ mk off (Specific obj.id) (Modify_pt (n, 0)) ]
      | Waker_of_waves_debuff ->
        [ mk off (Opponent_creatures ctrl) (Modify_pt (-1, 0)) ]
      | Razorkin_first_strike_your_turn ->
        if Seat.equal ctx.active_seat ctrl
        then [ mk off (Specific obj.id) (Add_keyword First_strike) ]
        else []
      | Sokrates_hexproof_untapped ->
        if not obj.tapped
        then [ mk off (Specific obj.id) (Add_keyword Hexproof) ]
        else []
      | Equipment_grant_keywords kws ->
        if Option.is_some obj.attached_to
        then
          List.mapi kws ~f:(fun j kw ->
            mk (off + j) Attached_to_source (Add_keyword kw))
        else []
      | Darksteel_mutation_aura ->
        if Option.is_some obj.attached_to
        then
          (* Darksteel Mutation does NOT change color! *)
          [ mk
              off
              Attached_to_source
              (Set_types_and_subtypes
                 { types = [ Artifact; Creature ]; subtypes = [ Creature_type "Insect" ] })
          ; mk (off + 2) Attached_to_source Remove_all_abilities
          ; mk (off + 3) Attached_to_source (Add_keyword Indestructible)
          ; mk (off + 4) Attached_to_source (Set_base_pt (0, 1))
          ]
        else []
      | Imprisoned_in_the_moon_aura ->
        if Option.is_some obj.attached_to
        then
          [ mk off Attached_to_source (Set_types_and_subtypes { types = [ Land ]; subtypes = [] })
          ; mk (off + 1) Attached_to_source (Set_colors [])
          ; mk (off + 2) Attached_to_source Remove_all_abilities
          ; mk (off + 3) Attached_to_source Grant_tap_colorless
          ]
        else []
      | Blood_moon_nonbasics_mountains ->
        [ mk off All_nonbasic_lands (Become_basic_land Mountain) ]
      | Urborg_all_lands_swamps ->
        [ mk off All_lands (Add_basic_land_type Swamp) ]
      | Humility_all_creatures_1_1 ->
        [ mk off All_creatures Remove_all_abilities
        ; mk (off + 1) All_creatures (Set_base_pt (1, 1))
        ]
      | Dress_down_remove_abilities ->
        [ mk off All_creatures Remove_all_abilities ]
      | _ -> [])
  in
  from_extra_kws @ from_urza_token @ from_vow @ from_statics
;;

let is_effect_currently_active t (eff : Cr_layers.Continuous_effect.t) =
  match eff.duration with
  | While_source_on_battlefield ->
    (match eff.source_id with
     | None -> true
     | Some sid ->
       (match find_obj t sid with
        | Some o -> Zone.equal o.zone Battlefield && not o.phased_out
        | None -> false))
  | Until_end_of_turn | Until_controllers_next_turn | Permanent_indefinite -> true
;;

let eval_cache_key_now t : eval_cache_key =
  let p0 = t.players.(0) in
  let p1 = t.players.(1) in
  let p2 = t.players.(2) in
  let p3 = t.players.(3) in
  let effect_states =
    List.map t.active_effects ~f:(fun e -> e.id, e.timestamp, is_effect_currently_active t e)
  in
  let objects =
    List.filter_map t.battlefield ~f:(fun id ->
      match find_obj t id with
      | None -> None
      | Some o ->
        Some
          { id
          ; controller = o.controller
          ; owner = o.owner
          ; timestamp = o.timestamp
          ; tapped = o.tapped
          ; phased_out = o.phased_out
          ; suspected = o.suspected
          ; cant_be_blocked = o.cant_be_blocked_this_turn
          ; cant_block = o.cant_block_this_turn
          ; attached_to = o.attached_to
          ; copy_of = o.copy_of
          ; subtypes = o.subtypes
          ; plus_one = Cr_object.counter_count o Plus_one
          ; minus_one = Cr_object.counter_count o Minus_one
          ; vow = Cr_object.counter_count o Vow
          })
  in
  { active_seat = t.active_seat
  ; player_lives = p0.life, p1.life, p2.life, p3.life
  ; player_hands = List.length p0.hand, List.length p1.hand, List.length p2.hand, List.length p3.hand
  ; effect_states
  ; objects
  }
;;

let evaluate_battlefield t =
  let key_now = eval_cache_key_now t in
  match t.eval_cache with
  | Some (cached_key, cached_map) when equal_eval_cache_key cached_key key_now -> cached_map
  | _ ->
    let bf_objs = List.filter_map t.battlefield ~f:(find_obj t) in
    let active_effects = List.filter t.active_effects ~f:(is_effect_currently_active t) in
    let result =
      Cr_layers.evaluate_battlefield
        ~ctx:(eval_context t)
        ~objects:bf_objs
        ~active_effects
        ~static_effects_for:static_effects_for_object
    in
    t.eval_cache <- Some (key_now, result);
    result
;;

let has_active_static t ?controller (pred : Dsl.Static_def.t -> bool) =
  let eval = evaluate_battlefield t in
  List.exists t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev when (not obj.phased_out) && not ev.abilities_removed ->
      let ctrl_ok =
        Option.value_map controller ~default:true ~f:(fun c -> Seat.equal ev.controller c)
      in
      ctrl_ok && List.exists (Dsl.lookup obj.oracle).statics ~f:pred
    | _ -> false)
;;

let has_active_perm_named t ?controller name =
  let eval = evaluate_battlefield t in
  List.exists t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev when (not obj.phased_out) && not ev.abilities_removed ->
      String.equal ev.name name
      && Option.value_map controller ~default:true ~f:(fun c -> Seat.equal ev.controller c)
    | _ -> false)
;;

(* ========================================================================= *)
(*  CR 614–616 Replacement Effect Collection                                 *)
(* ========================================================================= *)

let collect_replacement_rules t ?etb_obj_id () : Cr_replacement.Rule.t list =
  let eval = evaluate_battlefield t in
  let rules = ref [] in
  let rid = ref 1 in
  let add label kind =
    let id = !rid in
    incr rid;
    rules := ({ Cr_replacement.Rule.id; label; kind } : Cr_replacement.Rule.t) :: !rules
  in
  (* Built-in game rules *)
  add "Commander hand/library to command zone (CR 903.9b)" Commander_hand_or_library_to_cz;
  add "Stun counter replaces untap" Stun_counter_replaces_untap;
  (* Player-level temporary protections *)
  List.iter (all_seats t) ~f:(fun s ->
    if (player t s).teferis_protection_active
    then (
      add "Teferi's Protection (life can't change)" (Prevent_life_change { seat = s });
      add "Teferi's Protection (protection from everything)" (Prevent_all_damage_to_player { seat = s })));
  if t.combat.prevent_all_combat_damage
  then add "Batwing Brume (prevent combat damage)" Prevent_all_combat_damage;
  List.iter t.combat.sokrates_protected ~f:(fun (obj_id, ctrl) ->
    add "Sokratic Dialogue" (Prevent_combat_damage_from_object_and_draw { obj_id; controller = ctrl }));
  (* Battlefield permanent replacement effects *)
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev when (not obj.phased_out) && not ev.abilities_removed ->
      let def = Dsl.lookup obj.oracle in
      if String.equal ev.name "Khârn the Betrayer"
      then add "Khârn the Betrayer (prevent damage & donate)" (Prevent_damage_to_object_and_donate { obj_id = id });
      List.iter def.statics ~f:(function
        | Double_own_life_gain ->
          add "The Wind Crystal (double life gain)" (Double_life_gain { seat = ev.controller })
        | Opps_creatures_enter_tapped ->
          add "Authority of the Consuls" (Opponents_creatures_enter_tapped { controller = ev.controller })
        | Opps_artifacts_creatures_enter_tapped ->
          add "Blind Obedience" (Opponents_artifacts_and_creatures_enter_tapped { controller = ev.controller })
        | Skip_opp_extra_turns ->
          add "Trouble in Pairs (skip extra turn)" (Skip_opponent_extra_turns { controller = ev.controller })
        | Doesnt_untap_in_untap_step ->
          add "Goblin Sharpshooter (doesn't untap)" (Skip_untap_step_for_object { obj_id = id })
        | Rest_in_peace_exile_gy ->
          add "Rest in Peace" Replace_graveyard_with_exile_all
        | _ -> ())
    | _ -> ());
  (* Per-object exile-instead-of-GY (Flashback / Torrential Gearhulk) *)
  Hashtbl.iter t.objects ~f:(fun obj ->
    if obj.exile_instead_of_gy
    then add (obj.oracle.name ^ " exile instead of GY") (Replace_object_gy_with_exile { obj_id = obj.id }));
  (* ETB self-replacement rules for an entering object *)
  (match etb_obj_id with
   | None -> ()
   | Some eid ->
     (match find_obj t eid with
      | None -> ()
      | Some obj ->
        let def = Dsl.lookup obj.oracle in
        List.iter def.statics ~f:(function
          | Enters_with_counters (kind, count) ->
            add (obj.oracle.name ^ " enters with counters") (Self_enters_with_counters { obj_id = eid; kind; count })
          | Enters_under_opp_control ->
            let opp =
              List.find (opponents_in_game t obj.controller) ~f:(fun s -> (player t s).alive)
              |> Option.value ~default:obj.controller
            in
            add (obj.oracle.name ^ " enters under opponent's control") (Self_enters_under_opponent_control { obj_id = eid; new_controller = opp })
          | _ -> ())));
  List.rev !rules
;;

(* ========================================================================= *)
(*  Mana Sources & Exact Payment Solver Integration                          *)
(* ========================================================================= *)

let opponent_land_colors t seat =
  let eval = evaluate_battlefield t in
  let cols = ref [] in
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev
      when (not obj.phased_out)
           && (not (Seat.equal ev.controller seat))
           && Evaluated_characteristics.is_land ev ->
      List.iter ev.subtypes ~f:(function
        | Subtype.Basic blt -> cols := Basic_land_type.color blt :: !cols
        | _ -> ());
      if not ev.abilities_removed
      then (
        let def = Dsl.lookup obj.oracle in
        List.iter def.mana_abilities ~f:(function
          | Simple_colors cs | Pain cs | Horizon cs -> cols := cs @ !cols
          | Signet (c1, c2) | Filter (c1, c2) -> cols := c1 :: c2 :: !cols
          | Verge { always; conditional; _ } -> cols := always :: conditional :: !cols
          | Tainted { colors; _ } -> cols := colors @ !cols
          | River_of_tears -> cols := Card.Color.U :: Card.Color.B :: !cols
          | Any_color | Forbidden_orchard | Spire_of_industry -> cols := Card.Color.all @ !cols
          | Command_tower -> cols := (player t ev.controller).commander_colors @ !cols
          | _ -> ()))
    | _ -> ());
  List.dedup_and_sort !cols ~compare:Card.Color.compare
;;

let untapped_mana_sources t seat : Cr_mana.Mana_source.t list =
  let eval = evaluate_battlefield t in
  let p = player t seat in
  let has_urza =
    has_active_static t ~controller:seat (function
      | Urza_artifacts_tap_for_blue -> true
      | _ -> false)
  in
  let own_basic_types =
    Map.fold eval ~init:[] ~f:(fun ~key:_ ~data:ev acc ->
      if Seat.equal ev.controller seat
      then
        List.filter_map ev.subtypes ~f:(function
          | Subtype.Basic blt -> Some blt
          | _ -> None)
        @ acc
      else acc)
  in
  let controls_basic blt =
    List.mem own_basic_types blt ~equal:Basic_land_type.equal
  in
  let controls_artifact =
    Map.exists eval ~f:(fun ev ->
      Seat.equal ev.controller seat && Evaluated_characteristics.is_artifact ev)
  in
  let opp_colors = lazy (opponent_land_colors t seat) in
  List.filter_map t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev
      when (not obj.phased_out)
           && (not obj.tapped)
           && Seat.equal ev.controller seat ->
      let modes = ref [] in
      (* Basic land subtypes always grant their intrinsic mana ability (e.g., Blood Moon / Urborg!) *)
      let basic_cols =
        List.filter_map ev.subtypes ~f:(function
          | Subtype.Basic blt -> Some (Mana_symbol.Color (Basic_land_type.color blt))
          | _ -> None)
      in
      if not (List.is_empty basic_cols)
      then
        modes
        := Cr_mana.Mana_mode.Produce_choice
             { options = basic_cols
             ; amount = 1
             ; life_cost = 0
             ; self_damage = 0
             ; sacrifice_self = false
             ; tap_self = true
             }
           :: !modes;
      (* Imprisoned in the Moon grants {T}: Add {C} *)
      if ev.extra_mana_ability_colorless
      then
        modes
        := Produce_choice
             { options = [ Colorless ]
             ; amount = 1
             ; life_cost = 0
             ; self_damage = 0
             ; sacrifice_self = false
             ; tap_self = true
             }
           :: !modes;
      (* Treasure token *)
      if List.mem ev.subtypes Subtype.Treasure ~equal:Subtype.equal
      then
        modes
        := Produce_choice
             { options = List.map Card.Color.all ~f:(fun c -> Mana_symbol.Color c)
             ; amount = 1
             ; life_cost = 0
             ; self_damage = 0
             ; sacrifice_self = true
             ; tap_self = true
             }
           :: !modes;
      (* Urza: tap any untapped artifact for {U} *)
      if has_urza && Evaluated_characteristics.is_artifact ev
      then
        modes
        := Produce_choice
             { options = [ Color U ]
             ; amount = 1
             ; life_cost = 0
             ; self_damage = 0
             ; sacrifice_self = false
             ; tap_self = true
             }
           :: !modes;
      (* Card's own mana abilities (only if abilities were NOT removed by Layer 4/6!) *)
      if not ev.abilities_removed
      then (
        let def = Dsl.lookup obj.oracle in
        List.iter def.mana_abilities ~f:(function
          | Simple_colors cols ->
            modes
            := Produce_choice
                 { options = List.map cols ~f:(fun c -> Mana_symbol.Color c)
                 ; amount = 1
                 ; life_cost = 0
                 ; self_damage = 0
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: !modes
          | Colorless { amount; self_damage } ->
            modes
            := Produce_choice
                 { options = [ Colorless ]
                 ; amount
                 ; life_cost = 0
                 ; self_damage
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: !modes
          | Pain cols ->
            modes
            := Produce_choice
                 { options = [ Colorless ]
                 ; amount = 1
                 ; life_cost = 0
                 ; self_damage = 0
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: Produce_choice
                    { options = List.map cols ~f:(fun c -> Mana_symbol.Color c)
                    ; amount = 1
                    ; life_cost = 0
                    ; self_damage = 1
                    ; sacrifice_self = false
                    ; tap_self = true
                    }
               :: !modes
          | Horizon cols ->
            modes
            := Produce_choice
                 { options = List.map cols ~f:(fun c -> Mana_symbol.Color c)
                 ; amount = 1
                 ; life_cost = 1
                 ; self_damage = 0
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: !modes
          | Signet (c1, c2) ->
            modes := Produce_pair { first = c1; second = c2; activation_generic = 1; tap_self = true } :: !modes
          | Filter (c1, c2) ->
            modes
            := Produce_choice
                 { options = [ Colorless ]
                 ; amount = 1
                 ; life_cost = 0
                 ; self_damage = 0
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: Filter_pair { color_a = c1; color_b = c2; tap_self = true }
               :: !modes
          | Command_tower ->
            let opts =
              if List.is_empty p.commander_colors
              then [ Mana_symbol.Colorless ]
              else List.map p.commander_colors ~f:(fun c -> Mana_symbol.Color c)
            in
            modes
            := Produce_choice
                 { options = opts
                 ; amount = 1
                 ; life_cost = 0
                 ; self_damage = 0
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: !modes
          | Exotic_orchard ->
            let cols = force opp_colors in
            if not (List.is_empty cols)
            then
              modes
              := Produce_choice
                   { options = List.map cols ~f:(fun c -> Mana_symbol.Color c)
                   ; amount = 1
                   ; life_cost = 0
                   ; self_damage = 0
                   ; sacrifice_self = false
                   ; tap_self = true
                   }
                 :: !modes
          | Any_color | Forbidden_orchard ->
            modes
            := Produce_choice
                 { options = List.map Card.Color.all ~f:(fun c -> Mana_symbol.Color c)
                 ; amount = 1
                 ; life_cost = 0
                 ; self_damage = 0
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: !modes
          | Verge { always; conditional; requires } ->
            let opts =
              if List.exists requires ~f:controls_basic
              then [ Mana_symbol.Color always; Color conditional ]
              else [ Color always ]
            in
            modes
            := Produce_choice
                 { options = opts
                 ; amount = 1
                 ; life_cost = 0
                 ; self_damage = 0
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: !modes
          | Tainted { colors; requires } ->
            let opts =
              if controls_basic requires
              then Mana_symbol.Colorless :: List.map colors ~f:(fun c -> Mana_symbol.Color c)
              else [ Colorless ]
            in
            modes
            := Produce_choice
                 { options = opts
                 ; amount = 1
                 ; life_cost = 0
                 ; self_damage = 0
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: !modes
          | River_of_tears ->
            let col = if t.lands_played_this_turn > 0 then Card.Color.B else Card.Color.U in
            modes
            := Produce_choice
                 { options = [ Color col ]
                 ; amount = 1
                 ; life_cost = 0
                 ; self_damage = 0
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: !modes
          | Spire_of_industry ->
            modes
            := Produce_choice
                 { options = [ Colorless ]
                 ; amount = 1
                 ; life_cost = 0
                 ; self_damage = 0
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: !modes;
            if controls_artifact
            then
              modes
              := Produce_choice
                   { options = List.map Card.Color.all ~f:(fun c -> Mana_symbol.Color c)
                   ; amount = 1
                   ; life_cost = 1
                   ; self_damage = 0
                   ; sacrifice_self = false
                   ; tap_self = true
                   }
                 :: !modes
          | Treasure_sac ->
            modes
            := Produce_choice
                 { options = List.map Card.Color.all ~f:(fun c -> Mana_symbol.Color c)
                 ; amount = 1
                 ; life_cost = 0
                 ; self_damage = 0
                 ; sacrifice_self = true
                 ; tap_self = true
                 }
               :: !modes
          | Moonsnare_tap_other ->
            let has_other =
              Map.existsi eval ~f:(fun ~key:oid ~data:oev ->
                (not (Ids.Card_instance_id.equal oid id))
                && Seat.equal oev.controller seat
                && (not (obj_exn t oid).tapped)
                && (Evaluated_characteristics.is_artifact oev
                    || Evaluated_characteristics.is_creature oev))
            in
            if has_other
            then
              modes
              := Produce_choice
                   { options = [ Colorless ]
                   ; amount = 1
                   ; life_cost = 0
                   ; self_damage = 0
                   ; sacrifice_self = false
                   ; tap_self = true
                   }
                 :: !modes
          | Vivi_power_mana ->
            let pow = Evaluated_characteristics.effective_power ev in
            if Seat.equal seat t.active_seat && obj.activated_this_turn = 0 && pow > 0
            then
              modes
              := Produce_choice
                   { options = [ Color U; Color R ]
                   ; amount = pow
                   ; life_cost = 0
                   ; self_damage = 0
                   ; sacrifice_self = false
                   ; tap_self = false
                   }
                 :: !modes));
      if List.is_empty !modes
      then None
      else Some ({ Cr_mana.Mana_source.source_id = id; name = ev.name; modes = !modes } : Cr_mana.Mana_source.t)
    | _ -> None)
;;

(* ========================================================================= *)
(*  Trigger Queue & Zone Movement Helpers                                    *)
(* ========================================================================= *)

let queue_trigger
  t
  ~source_id
  ~source_name:_
  ~controller
  ~label
  ?(target = None)
  ?(target_spec = Target_spec.No_target)
  ?(trigger_amount = 0)
  ?(affected_seat = None)
  ?(optional_payment = None)
  eff
  =
  t.pending_triggers
  <- { source_id
     ; controller
     ; label
     ; target
     ; target_spec
     ; eff
     ; trigger_amount
     ; affected_seat
     ; optional_payment
     }
     :: t.pending_triggers
;;

let remove_from_zone t (obj : Cr_object.t) =
  let id = obj.id in
  let owner_p = player t obj.owner in
  let drop xs = List.filter xs ~f:(fun x -> not (Ids.Card_instance_id.equal x id)) in
  match obj.zone with
  | Library -> owner_p.library <- drop owner_p.library
  | Hand -> owner_p.hand <- drop owner_p.hand
  | Battlefield -> t.battlefield <- drop t.battlefield
  | Graveyard -> owner_p.graveyard <- drop owner_p.graveyard
  | Exile -> owner_p.exile <- drop owner_p.exile
  | Command -> owner_p.command_zone <- drop owner_p.command_zone
  | Stack | Outside_game -> ()
;;

let check_trigger_condition t ~(obj : Cr_object.t) ~(controller : Seat.t) (cond : Dsl.Trigger_condition.t) =
  match cond with
  | Always -> true
  | Opp_lost_at_least_2_life_this_turn ->
    List.exists (opponents_in_game t controller) ~f:(fun opp ->
      (player t opp).life_lost_this_turn >= 2)
  | Self_has_at_least_counters (kind, n) -> Cr_object.counter_count obj kind >= n
;;

let enter_battlefield_hook
  : (t
     -> Cr_object.t
     -> controller:Seat.t
     -> aura_target:Action.Target.t option
     -> ?force_tapped:bool
     -> ?override_etb:Dsl.Land_etb_condition.t
     -> ?override_types:Card.Card_type.t list
     -> unit
     -> unit)
      ref
  =
  ref (fun _ _ ~controller:_ ~aura_target:_ ?force_tapped:_ ?override_etb:_ ?override_types:_ () -> ())
;;

let fire_triggers_for_event
  t
  ~(event : Dsl.Trigger_event.t)
  ?only_source
  ?(controller_filter : (Seat.t -> bool) = fun _ -> true)
  ?(trigger_amount = 0)
  ?(affected_seat = None)
  ?(default_target = None)
  ()
  =
  let eval = evaluate_battlefield t in
  List.iter t.battlefield ~f:(fun id ->
    let source_ok =
      Option.value_map only_source ~default:true ~f:(fun sid ->
        Ids.Card_instance_id.equal sid id)
    in
    if source_ok
    then (
      match find_obj t id, Map.find eval id with
      | Some obj, Some ev when (not obj.phased_out) && not ev.abilities_removed ->
        if controller_filter ev.controller
        then (
          let def = Dsl.lookup obj.oracle in
          List.iter def.triggers ~f:(fun trig ->
            if Dsl.Trigger_event.equal trig.event event
               && ((not trig.requires_untapped) || not obj.tapped)
               && ((not trig.once_per_turn) || obj.triggered_this_turn = 0)
               && check_trigger_condition t ~obj ~controller:ev.controller trig.condition
            then (
              if trig.once_per_turn then obj.triggered_this_turn <- obj.triggered_this_turn + 1;
              let resolved_target =
                match default_target with
                | Some _ as dt -> dt
                | None ->
                  (match trig.target with
                   | Opponent_player ->
                     (match affected_seat with
                      | Some s when (player t s).alive && not (Seat.equal s ev.controller) ->
                        Some (Action.Target.Player s)
                      | _ ->
                        List.find (opponents_in_game t ev.controller) ~f:(fun s -> (player t s).alive)
                        |> Option.map ~f:(fun s -> Action.Target.Player s))
                   | Target_opponent_creature ->
                     List.find_map t.battlefield ~f:(fun oid ->
                       match Map.find eval oid with
                       | Some oev
                         when (not (Seat.equal oev.controller ev.controller))
                              && Evaluated_characteristics.is_creature oev
                              && not (Evaluated_characteristics.has_keyword oev Hexproof) ->
                         Some (Action.Target.Permanent oid)
                       | _ -> None)
                   | Target_opponent_artifact_or_enchantment ->
                     List.find_map t.battlefield ~f:(fun oid ->
                       match Map.find eval oid with
                       | Some oev
                         when (not (Seat.equal oev.controller ev.controller))
                              && (Evaluated_characteristics.is_artifact oev
                                  || Evaluated_characteristics.is_enchantment oev)
                              && not (Evaluated_characteristics.has_keyword oev Hexproof) ->
                         Some (Action.Target.Permanent oid)
                       | _ -> None)
                   | Target_own_creature ->
                     List.find_map t.battlefield ~f:(fun oid ->
                       match Map.find eval oid with
                       | Some oev
                         when (not (Ids.Card_instance_id.equal oid id))
                              && Seat.equal oev.controller ev.controller
                              && Evaluated_characteristics.is_creature oev ->
                         Some (Action.Target.Permanent oid)
                       | _ -> None)
                   | Target_permanent_owned_not_controlled ->
                     List.find_map t.battlefield ~f:(fun oid ->
                       match Map.find eval oid with
                       | Some oev
                         when Seat.equal oev.owner ev.controller
                              && not (Seat.equal oev.controller ev.controller) ->
                         Some (Action.Target.Permanent oid)
                       | _ -> None)
                   | _ -> None)
              in
              let effective_target_spec =
                if Option.is_some default_target then Target_spec.No_target else trig.target
              in
              queue_trigger
                t
                ~source_id:id
                ~source_name:ev.name
                ~controller:ev.controller
                ~label:trig.label
                ~target:resolved_target
                ~target_spec:effective_target_spec
                ~trigger_amount
                ~affected_seat
                ~optional_payment:trig.optional_payment
                trig.eff)))
      | _ -> ()))
;;

let move_object_to_zone t (obj : Cr_object.t) ~(to_zone : Zone.t) ?(to_top = true) () =
  let from_zone = obj.zone in
  let rules = collect_replacement_rules t () in
  let ev =
    Cr_replacement.Event_kind.Zone_change
      { obj_id = obj.id; owner = obj.owner; is_commander = obj.is_commander; from_zone; to_zone }
  in
  let final_to_zone =
    match Cr_replacement.apply ~rules ev with
    | Proceed { event = Zone_change { to_zone = tz; _ }; _ } -> tz
    | _ -> to_zone
  in
  (* Fire LTB / dies triggers while object is still leaving battlefield *)
  let leaving_bf = Zone.equal from_zone Battlefield in
  let was_creature =
    leaving_bf
    &&
    match Map.find (evaluate_battlefield t) obj.id with
    | Some ev -> Evaluated_characteristics.is_creature ev
    | None -> Card.Oracle_card.is_creature obj.oracle
  in
  if leaving_bf
  then (
    fire_triggers_for_event t ~event:On_ltb_self ~only_source:obj.id ();
    if Zone.equal final_to_zone Graveyard
    then (
      fire_triggers_for_event t ~event:On_dies_self ~only_source:obj.id ();
      if was_creature
      then fire_triggers_for_event t ~event:On_dies_any_creature ());
    (* Return any permanents exiled by Grasp of Fate when it leaves battlefield (via full ETB pipeline!),
       skipping any card whose owner has already left the game (CR 800.4a). *)
    if String.equal obj.oracle.name "Grasp of Fate"
    then
      Hashtbl.iter t.objects ~f:(fun exiled_obj ->
        if Zone.equal exiled_obj.zone Exile
           && (player t exiled_obj.owner).alive
           && Option.equal Ids.Card_instance_id.equal exiled_obj.exiled_by (Some obj.id)
        then (
          exiled_obj.exiled_by <- None;
          remove_from_zone t exiled_obj;
          !enter_battlefield_hook t exiled_obj ~controller:exiled_obj.owner ~aura_target:None ())));
  let leaving_gy_artifact =
    Zone.equal from_zone Graveyard
    && List.mem obj.oracle.types Artifact ~equal:Card.Card_type.equal
  in
  remove_from_zone t obj;
  (* CR 400.7: An object that changes zones becomes a new object with no memory
     of continuous effects targeting it (e.g., Zedruu Set_controller) or generated
     by it while on the battlefield (e.g., MDFC Copy_oracle). *)
  t.active_effects
  <- List.filter t.active_effects ~f:(fun eff ->
       let targets_obj =
         match eff.filter with
         | Specific fid -> Ids.Card_instance_id.equal fid obj.id
         | _ -> false
       in
       let from_leaving_source =
         leaving_bf
         && Duration.equal eff.duration While_source_on_battlefield
         && Option.equal Ids.Card_instance_id.equal eff.source_id (Some obj.id)
       in
       (not targets_obj) && not from_leaving_source);
  Cr_object.reset_for_zone_change obj ~new_zone:final_to_zone ~new_timestamp:(next_ts t);
  let owner_p = player t obj.owner in
  (match final_to_zone with
   | Library ->
     owner_p.library <- if to_top then obj.id :: owner_p.library else owner_p.library @ [ obj.id ]
   | Hand -> owner_p.hand <- obj.id :: owner_p.hand
   | Battlefield -> t.battlefield <- obj.id :: t.battlefield
   | Graveyard ->
     owner_p.graveyard <- obj.id :: owner_p.graveyard;
     if not obj.is_token
     then
       fire_triggers_for_event
         t
         ~event:On_card_put_into_opp_gy
         ~controller_filter:(fun c -> not (Seat.equal c obj.owner))
         ~affected_seat:(Some obj.owner)
         ()
   | Exile -> owner_p.exile <- obj.id :: owner_p.exile
   | Command -> owner_p.command_zone <- obj.id :: owner_p.command_zone
   | Stack | Outside_game -> ());
  (* CR 903.9a: Commander entering graveyard or exile is eligible for return to CZ on next SBA *)
  if obj.is_commander && (Zone.equal final_to_zone Graveyard || Zone.equal final_to_zone Exile)
  then t.commanders_pending_cz_sba <- obj.id :: t.commanders_pending_cz_sba;
  (* Imotekh the Stormlord: artifact leaves your graveyard *)
  if leaving_gy_artifact
  then
    fire_triggers_for_event
      t
      ~event:On_artifact_leaves_your_gy
      ~controller_filter:(fun c -> Seat.equal c obj.owner)
      ();
  final_to_zone
;;

let create_token t ~controller (spec : Dsl.Token_spec.t) =
  let id = t.next_card_id in
  t.next_card_id <- Ids.Card_instance_id.succ id;
  let oracle : Card.Oracle_card.t =
    { name = spec.name
    ; mana_cost = Card.Mana_cost.zero
    ; types = spec.types
    ; is_legendary = false
    ; color_identity = spec.colors
    ; oracle_text = spec.name ^ " token"
    ; power = spec.power
    ; toughness = spec.toughness
    ; keywords = List.filter_map spec.keywords ~f:Cr_keyword.to_protocol_keyword
    ; effect_spec = Vanilla_creature
    }
  in
  let obj : Cr_object.t =
    { id
    ; oracle
    ; owner = controller
    ; controller
    ; zone = Battlefield
    ; timestamp = next_ts t
    ; is_commander = false
    ; is_token = true
    ; visibility = Public
    ; tapped = spec.tapped
    ; summoning_sick =
        List.mem spec.types Creature ~equal:Card.Card_type.equal
        && not (List.mem spec.keywords Haste ~equal:Cr_keyword.equal)
    ; phased_out = false
    ; face_down = false
    ; counters = Counter_kind.Map.empty
    ; damage_marked = 0
    ; deathtouch_damage_marked = false
    ; attached_to = None
    ; paired_with = None
    ; exiled_by = None
    ; exiled_playable_by = None
    ; entered_this_turn = true
    ; cast_from_hand = false
    ; mana_spent_colors = []
    ; mana_spent_total = 0
    ; chosen_label = None
    ; subtypes = spec.subtypes
    ; copy_of = None
    ; triggered_this_turn = 0
    ; activated_this_turn = 0
    ; dealt_damage_this_turn = false
    ; suspected = false
    ; goaded_by = None
    ; exile_instead_of_gy = false
    ; cant_be_blocked_this_turn = false
    ; cant_block_this_turn = false
    }
  in
  Hashtbl.set t.objects ~key:id ~data:obj;
  (* Apply ETB replacement effects (e.g., Authority of the Consuls / Blind Obedience) *)
  let rules = collect_replacement_rules t ~etb_obj_id:id () in
  let etb_ev =
    Cr_replacement.Event_kind.Enters_battlefield
      { obj_id = id; controller; types = spec.types; tapped = spec.tapped; extra_counters = [] }
  in
  (match Cr_replacement.apply ~rules etb_ev with
   | Proceed { event = Enters_battlefield { tapped; controller = c; extra_counters; _ }; _ } ->
     obj.tapped <- tapped;
     obj.controller <- c;
     List.iter extra_counters ~f:(fun (k, n) -> Cr_object.add_counters obj k n)
   | _ -> ());
  t.battlefield <- id :: t.battlefield;
  (* Fire ETB triggers for entering tokens *)
  if List.mem spec.types Creature ~equal:Card.Card_type.equal
  then (
    fire_triggers_for_event t ~event:On_etb_other_creature ();
    fire_triggers_for_event
      t
      ~event:On_etb_own_creature_or_artifact
      ~controller_filter:(fun c -> Seat.equal c obj.controller)
      ();
    fire_triggers_for_event
      t
      ~event:On_etb_opp_creature
      ~controller_filter:(fun c -> not (Seat.equal c obj.controller))
      ~affected_seat:(Some obj.controller)
      ());
  if List.mem spec.types Artifact ~equal:Card.Card_type.equal
  then (
    fire_triggers_for_event
      t
      ~event:On_etb_own_artifact
      ~controller_filter:(fun c -> Seat.equal c obj.controller)
      ();
    if not (List.mem spec.types Creature ~equal:Card.Card_type.equal)
    then
      fire_triggers_for_event
        t
        ~event:On_etb_own_creature_or_artifact
        ~controller_filter:(fun c -> Seat.equal c obj.controller)
        ());
  obj
;;

(* ========================================================================= *)
(*  Life, Damage, Draw & Payment Execution                                   *)
(* ========================================================================= *)

let gain_life t seat amount ~reason =
  let p = player t seat in
  if p.alive && amount > 0
  then (
    let rules = collect_replacement_rules t () in
    match Cr_replacement.apply ~rules (Gain_life { seat; amount }) with
    | Prevented _ -> ()
    | Proceed { event = Gain_life { amount = final_amt; _ }; _ } when final_amt > 0 ->
      let old_life = p.life in
      let new_life = old_life + final_amt in
      p.life <- new_life;
      p.life_gained_this_turn <- p.life_gained_this_turn + final_amt;
      ignore (emit t (Life_changed { seat; old_life; new_life; reason }) : Ids.Event_seq.t);
      fire_triggers_for_event
        t
        ~event:On_you_gain_life
        ~controller_filter:(fun c -> Seat.equal c seat)
        ~trigger_amount:final_amt
        ()
    | _ -> ())
;;

let lose_life t seat amount ~reason ?(is_payment = false) () =
  let p = player t seat in
  if p.alive && amount > 0
  then (
    let rules = collect_replacement_rules t () in
    match Cr_replacement.apply ~rules (Lose_life { seat; amount }) with
    | Prevented _ -> ()
    | Proceed { event = Lose_life { amount = final_amt; _ }; _ } when final_amt > 0 ->
      let old_life = p.life in
      let new_life = old_life - final_amt in
      p.life <- new_life;
      p.life_lost_this_turn <- p.life_lost_this_turn + final_amt;
      ignore (emit t (Life_changed { seat; old_life; new_life; reason }) : Ids.Event_seq.t);
      if is_payment
      then
        fire_triggers_for_event
          t
          ~event:On_you_pay_life
          ~controller_filter:(fun c -> Seat.equal c seat)
          ~trigger_amount:final_amt
          ();
      fire_triggers_for_event
        t
        ~event:On_you_lose_life
        ~controller_filter:(fun c -> Seat.equal c seat)
        ~trigger_amount:final_amt
        ();
      fire_triggers_for_event
        t
        ~event:On_opp_loses_life
        ~controller_filter:(fun c -> not (Seat.equal c seat))
        ~trigger_amount:final_amt
        ~affected_seat:(Some seat)
        ()
    | _ -> ())
;;

let rec draw_one t seat =
  let p = player t seat in
  if p.alive
  then (
    match p.library with
    | [] -> p.drew_from_empty_library <- true
    | top_id :: rest ->
      p.library <- rest;
      let obj = obj_exn t top_id in
      obj.zone <- Hand;
      obj.visibility <- Only [ seat ];
      obj.timestamp <- next_ts t;
      p.hand <- top_id :: p.hand;
      p.cards_drawn_this_turn <- p.cards_drawn_this_turn + 1;
      ignore
        (emit t (Card_drawn { seat; card_name_private = obj.oracle.name })
         : Ids.Event_seq.t);
      (* Fire draw triggers *)
      fire_triggers_for_event
        t
        ~event:On_you_draw
        ~controller_filter:(fun c -> Seat.equal c seat)
        ();
      fire_triggers_for_event
        t
        ~event:On_opp_draws
        ~controller_filter:(fun c -> not (Seat.equal c seat))
        ~affected_seat:(Some seat)
        ~default_target:(Some (Action.Target.Player seat))
        ();
      if p.cards_drawn_this_turn = 2
      then (
        fire_triggers_for_event
          t
          ~event:On_opp_draws_second_card
          ~controller_filter:(fun c -> not (Seat.equal c seat))
          ();
        if Seat.equal seat t.active_seat
        then fire_triggers_for_event t ~event:On_any_player_draws_second_card ()))

and deal_damage
  t
  ~(source_id : Ids.Card_instance_id.t option)
  ~(source_controller : Seat.t)
  ~(source_name : string)
  ~(target : Action.Target.t)
  ~amount
  ~is_combat
  ?(deathtouch = false)
  ?(lifelink = false)
  ?(is_commander = false)
  ?(commander_owner = source_controller)
  ()
  =
  if amount <= 0
  then 0
  else (
    let rules = collect_replacement_rules t () in
    let dmg_ev = Cr_replacement.Event_kind.Deal_damage { source_id; target; amount; is_combat } in
    match Cr_replacement.apply ~rules dmg_ev with
    | Prevented { side_effects; _ } ->
      List.iter side_effects ~f:(function
        | Transfer_control_to_opponent oid ->
          (match find_obj t oid with
           | Some obj ->
             (match List.find (opponents_in_game t obj.controller) ~f:(fun s -> (player t s).alive) with
              | Some new_ctrl ->
                let old_ctrl = obj.controller in
                t.active_effects
                <- { id = next_eff_id t
                   ; source_id = Some oid
                   ; source_controller = old_ctrl
                   ; timestamp = next_ts t
                   ; duration = Permanent_indefinite
                   ; filter = Specific oid
                   ; modification = Set_controller new_ctrl
                   ; from_static_ability = false
                   }
                   :: t.active_effects;
                obj.controller <- new_ctrl;
                fire_triggers_for_event
                  t
                  ~event:On_lose_control_of_self
                  ~only_source:oid
                  ~controller_filter:(fun _ -> true)
                  ()
              | None -> ())
           | None -> ())
        | Sokrates_draw { attacker_controller; defender; amount = draw_n } ->
          Fn.apply_n_times ~n:draw_n (fun () -> draw_one t attacker_controller) ();
          Fn.apply_n_times ~n:draw_n (fun () -> draw_one t defender) ()
        | _ -> ());
      0
    | Proceed { event = Deal_damage { amount = final_amt; _ }; _ } when final_amt > 0 ->
      (match target with
       | Player defender ->
         if (player t defender).alive
         then (
           lose_life t defender final_amt ~reason:source_name ();
           if is_combat && is_commander
           then (
             let def_p = player t defender in
             let idx = Seat.to_int commander_owner in
             def_p.commander_damage_from.(idx) <- def_p.commander_damage_from.(idx) + final_amt);
           if not is_combat && not (Seat.equal defender source_controller)
           then (
             let sp = player t source_controller in
             sp.noncombat_damage_dealt_to_opps_this_turn
             <- sp.noncombat_damage_dealt_to_opps_this_turn + final_amt;
             fire_triggers_for_event
               t
               ~event:On_noncombat_damage_to_opp
               ~controller_filter:(fun c -> Seat.equal c source_controller)
               ~trigger_amount:final_amt
               ());
           if lifelink
           then gain_life t source_controller final_amt ~reason:(source_name ^ " lifelink");
           (* Curiosity / Ophidian Eye / Sigil of Sleep / Psychic Frog *)
           (match source_id with
            | Some sid ->
              if is_combat
              then
                fire_triggers_for_event
                  t
                  ~event:On_self_combat_damage_to_player
                  ~only_source:sid
                  ();
              (* Check Auras attached to [sid] *)
              List.iter t.battlefield ~f:(fun aid ->
                match find_obj t aid with
                | Some aobj
                  when Option.equal Ids.Card_instance_id.equal aobj.attached_to (Some sid) ->
                  if not (Seat.equal defender aobj.controller)
                  then
                    fire_triggers_for_event
                      t
                      ~event:On_enchanted_deals_damage_to_opp
                      ~only_source:aid
                      ();
                  fire_triggers_for_event
                    t
                    ~event:On_enchanted_deals_damage_to_player
                    ~only_source:aid
                    ~affected_seat:(Some defender)
                    ()
                | _ -> ())
            | None -> ());
           (* Ghyrson Starn: whenever ANOTHER source you control deals exactly 1 damage *)
           if final_amt = 1 && not (String.equal source_name "Ghyrson Starn, Kelermorph")
           then
             fire_triggers_for_event
               t
               ~event:On_source_deals_exact_1_damage
               ~controller_filter:(fun c -> Seat.equal c source_controller)
               ~default_target:(Some target)
               ();
           final_amt)
         else 0
       | Permanent tid ->
         (match find_obj t tid with
          | Some victim when Zone.equal victim.zone Battlefield ->
            if (Dsl.lookup victim.oracle).is_planeswalker
            then ignore (Cr_object.remove_counters victim Loyalty final_amt : int)
            else victim.damage_marked <- victim.damage_marked + final_amt;
            victim.dealt_damage_this_turn <- true;
            if deathtouch then victim.deathtouch_damage_marked <- true;
            if lifelink
            then gain_life t source_controller final_amt ~reason:(source_name ^ " lifelink");
            (* Repercussion: whenever a creature is dealt damage, deal that much to its controller *)
            let victim_ctrl =
              match Map.find (evaluate_battlefield t) tid with
              | Some ev -> ev.controller
              | None -> victim.controller
            in
            fire_triggers_for_event
              t
              ~event:On_creature_dealt_damage
              ~trigger_amount:final_amt
              ~affected_seat:(Some victim_ctrl)
              ();
            if final_amt = 1 && not (String.equal source_name "Ghyrson Starn, Kelermorph")
            then
              fire_triggers_for_event
                t
                ~event:On_source_deals_exact_1_damage
                ~controller_filter:(fun c -> Seat.equal c source_controller)
                ~default_target:(Some target)
                ();
            final_amt
          | _ -> 0)
       | Stack_item _ -> 0)
    | _ -> 0)
;;

let execute_payment_plan t seat (plan : Cr_mana.Payment_plan.t) =
  let p = player t seat in
  (* 1. Spend from pool *)
  List.iter plan.pool_spent ~f:(fun sym -> ignore (Mana_pool.spend p.mana_pool sym 1 : bool));
  (* 2. Tap / sacrifice sources *)
  List.iter plan.activations ~f:(fun act ->
    match find_obj t act.source_id with
    | None -> ()
    | Some obj ->
      if act.tap_self then obj.tapped <- true;
      if String.equal obj.oracle.name "Vivi Ornitier"
      then obj.activated_this_turn <- obj.activated_this_turn + 1;
      if String.equal obj.oracle.name "Forbidden Orchard"
      then fire_triggers_for_event t ~event:On_self_tapped_for_mana ~only_source:obj.id ();
      if act.sacrifice_self
      then ignore (move_object_to_zone t obj ~to_zone:Graveyard () : Zone.t));
  (* 3. Delve exiles *)
  List.iter plan.delve_exile ~f:(fun gid ->
    match find_obj t gid with
    | Some obj -> ignore (move_object_to_zone t obj ~to_zone:Exile () : Zone.t)
    | None -> ());
  (* 4. Improvise & Convoke taps *)
  List.iter (plan.improvise_tap @ plan.convoke_tap) ~f:(fun pid ->
    match find_obj t pid with
    | Some obj -> obj.tapped <- true
    | None -> ());
  (* 5. Life paid & self-damage taken *)
  if plan.life_paid > 0
  then lose_life t seat plan.life_paid ~reason:"mana payment" ~is_payment:true ();
  if plan.self_damage_taken > 0
  then
    ignore
      (deal_damage
         t
         ~source_id:None
         ~source_controller:seat
         ~source_name:"pain land / Ancient Tomb"
         ~target:(Player seat)
         ~amount:plan.self_damage_taken
         ~is_combat:false
         ()
       : int);
  (* 6. Leftover mana goes into player's mana pool *)
  List.iter plan.leftover_to_pool ~f:(fun sym -> Mana_pool.add p.mana_pool sym 1)
;;

(* ========================================================================= *)
(*  State-Based Actions (CR 704) & APNAP Trigger Flushing (CR 603.3b)        *)
(* ========================================================================= *)

let check_game_over t =
  match t.outcome with
  | Some o -> Some o
  | None ->
    let survivors = alive_seats t in
    if List.length survivors = 1
    then (
      let winner = List.hd_exn survivors in
      let outcome = Event.Game_outcome.Winner winner in
      t.outcome <- Some outcome;
      ignore (emit t (Game_ended { outcome }) : Ids.Event_seq.t);
      Some outcome)
    else if List.is_empty survivors
    then (
      let outcome = Event.Game_outcome.Draw_turn_limit { max_turns = t.turn; surviving_seats = [] } in
      t.outcome <- Some outcome;
      ignore (emit t (Game_ended { outcome }) : Ids.Event_seq.t);
      Some outcome)
    else None
;;

let eliminate_player t seat reason =
  let p = player t seat in
  if p.alive
  then (
    p.alive <- false;
    (* CR 800.4a:
       1. ALL objects owned by the leaving player in EVERY zone leave the game (Outside_game).
       2. All control-changing effects granting control to the leaving player end immediately.
       3. Remaining permanents on the battlefield still controlled by the leaving player (i.e.
          they entered directly under their control without a control-changing effect, such as
          Pendant of Prosperity) are exiled; permanents donated via Set_controller revert to
          their previous surviving controller or owner.
       4. Goad effects created by the leaving player expire immediately. *)
    let all_owned_ids =
      Hashtbl.fold t.objects ~init:Ids.Card_instance_id.Set.empty ~f:(fun ~key:id ~data:o acc ->
        if Seat.equal o.owner seat then Set.add acc id else acc)
    in
    (* Track which battlefield permanents were controlled by [seat] via a Set_controller effect *)
    let donated_to_seat_ids =
      List.fold t.active_effects ~init:Ids.Card_instance_id.Set.empty ~f:(fun acc eff ->
        match eff.modification, eff.filter with
        | Set_controller s, Specific fid when Seat.equal s seat -> Set.add acc fid
        | _ -> acc)
    in
    (* End all continuous effects granting control to [seat], or whose source/target leaves *)
    t.active_effects
    <- List.filter t.active_effects ~f:(fun eff ->
         let grants_to_seat =
           match eff.modification with
           | Set_controller s -> Seat.equal s seat
           | _ -> false
         in
         let targets_removed =
           match eff.filter with
           | Specific fid -> Set.mem all_owned_ids fid
           | _ -> false
         in
         let from_owned_source =
           match eff.source_id with
           | Some sid -> Set.mem all_owned_ids sid
           | None -> false
         in
         (not grants_to_seat) && (not targets_removed) && not from_owned_source);
    (* Clear all of [seat]'s own zones and move every object owned by [seat] to Outside_game *)
    p.hand <- [];
    p.library <- [];
    p.graveyard <- [];
    p.exile <- [];
    p.command_zone <- [];
    t.battlefield <- List.filter t.battlefield ~f:(fun id -> not (Set.mem all_owned_ids id));
    Set.iter all_owned_ids ~f:(fun id ->
      let o = obj_exn t id in
      Cr_object.reset_for_zone_change o ~new_zone:Outside_game ~new_timestamp:(next_ts t));
    (* CR 800.4a: Handle surviving permanents owned by other players that were controlled by [seat] *)
    let eval_after = evaluate_battlefield t in
    let exiled_direct_ids = ref Ids.Card_instance_id.Set.empty in
    List.iter t.battlefield ~f:(fun id ->
      let o = obj_exn t id in
      if Seat.equal o.controller seat && not (Seat.equal o.owner seat)
      then
        if Set.mem donated_to_seat_ids id
        then (
          (* Donated via Set_controller: revert to remaining alive Layer-2 controller or owner *)
          let new_ctrl =
            match Map.find eval_after id with
            | Some ev when not (Seat.equal ev.controller seat) && (player t ev.controller).alive ->
              ev.controller
            | _ -> o.owner
          in
          o.controller <- new_ctrl)
        else (
          (* Entered directly under [seat]'s control (e.g. Pendant of Prosperity): exile it! *)
          exiled_direct_ids := Set.add !exiled_direct_ids id;
          ignore (move_object_to_zone t o ~to_zone:Exile () : Zone.t)));
    let departed_ids = Set.union all_owned_ids !exiled_direct_ids in
    (* Detach any Auras/Equipment that were attached to removed/exiled permanents *)
    List.iter t.battlefield ~f:(fun id ->
      let o = obj_exn t id in
      match o.attached_to with
      | Some tid when Set.mem departed_ids tid -> o.attached_to <- None
      | _ -> ());
    (* Expire any goad effects created by the eliminated player *)
    Hashtbl.iter t.objects ~f:(fun o ->
      match o.goaded_by with
      | Some g when Seat.equal g seat -> o.goaded_by <- None
      | _ -> ());
    t.stack
    <- List.filter t.stack ~f:(fun item ->
         (not (Seat.equal item.controller seat)) && not (Set.mem all_owned_ids item.source_card_id));
    t.pending_triggers
    <- List.filter t.pending_triggers ~f:(fun tr ->
         (not (Seat.equal tr.controller seat)) && not (Set.mem all_owned_ids tr.source_id));
    t.commanders_pending_cz_sba
    <- List.filter t.commanders_pending_cz_sba ~f:(fun cid -> not (Set.mem all_owned_ids cid));
    ignore (emit t (Player_eliminated { seat; reason }) : Ids.Event_seq.t))
;;

let destroy_permanent t (obj : Cr_object.t) ~bypass_indestructible =
  let eval = evaluate_battlefield t in
  let is_indestructible =
    match Map.find eval obj.id with
    | Some ev -> Evaluated_characteristics.has_keyword ev Indestructible
    | None -> false
  in
  if is_indestructible && not bypass_indestructible
  then false
  else (
    let dest = move_object_to_zone t obj ~to_zone:Graveyard () in
    ignore
      (emit
         t
         (Permanent_destroyed
            { card_id = obj.id
            ; card_name = obj.oracle.name
            ; owner = obj.owner
            ; returned_to_command_zone = obj.is_commander || Zone.equal dest Command
            })
       : Ids.Event_seq.t);
    true)
;;

let sba_state_snapshot t =
  let alive_bits =
    (if t.players.(0).alive then 1 else 0)
    + (if t.players.(1).alive then 2 else 0)
    + (if t.players.(2).alive then 4 else 0)
    + (if t.players.(3).alive then 8 else 0)
  in
  let damage_list =
    List.filter_map t.battlefield ~f:(fun id ->
      match find_obj t id with
      | Some o ->
        Some
          ( id
          , o.damage_marked
          , o.deathtouch_damage_marked
          , Cr_object.counter_count o Loyalty )
      | None -> None)
  in
  eval_cache_key_now t, alive_bits, t.commanders_pending_cz_sba, damage_list
;;

let equal_sba_snapshot (k1, a1, cz1, d1) (k2, a2, cz2, d2) =
  equal_eval_cache_key k1 k2
  && Int.equal a1 a2
  && List.equal Ids.Card_instance_id.equal cz1 cz2
  && List.equal
       (fun (i1, dm1, dt1, l1) (i2, dm2, dt2, l2) ->
         Ids.Card_instance_id.equal i1 i2
         && Int.equal dm1 dm2
         && Bool.equal dt1 dt2
         && Int.equal l1 l2)
       d1
       d2
;;

(** State-Based Actions (CR 704) looped to fixed point, including CR 903.9a
    commander return to command zone after death/exile triggers have queued.
    Detects genuine SBA cycles by checking for repeated states rather than an
    arbitrary low iteration cap. *)
let run_sbas t =
  let changed = ref true in
  let seen_states = ref [] in
  let iters = ref 0 in
  while !changed do
    incr iters;
    let snap = sba_state_snapshot t in
    if List.exists !seen_states ~f:(equal_sba_snapshot snap)
    then
      failwithf
        "CR 704 SBA fixed-point loop repeated an identical state after %d iterations (true cycle)"
        !iters
        ();
    seen_states := snap :: !seen_states;
    changed := false;
    (* 1. Player elimination: life <= 0, 21+ commander combat damage, empty library draw *)
    List.iter (all_seats t) ~f:(fun s ->
      let p = player t s in
      if p.alive
      then (
        if p.life <= 0
        then (
          eliminate_player t s Zero_life;
          changed := true)
        else if p.drew_from_empty_library
        then (
          eliminate_player t s Empty_library_draw;
          changed := true)
        else (
          let lethal_cmd =
            List.find (all_seats t) ~f:(fun src ->
              p.commander_damage_from.(Seat.to_int src) >= 21)
          in
          match lethal_cmd with
          | Some from_seat ->
            eliminate_player t s (Commander_damage { from_seat });
            changed := true
          | None -> ())));
    (* 2. CR 704.5d: Tokens in non-battlefield zones cease to exist *)
    List.iter (all_seats t) ~f:(fun s ->
      let p = player t s in
      let drop_tokens xs =
        List.filter xs ~f:(fun id -> not (obj_exn t id).is_token)
      in
      p.graveyard <- drop_tokens p.graveyard;
      p.exile <- drop_tokens p.exile;
      p.hand <- drop_tokens p.hand;
      p.library <- drop_tokens p.library);
    (* 3. CR 903.9a: Commanders put into graveyard or exile since last SBA return to command zone *)
    if not (List.is_empty t.commanders_pending_cz_sba)
    then (
      let pending = t.commanders_pending_cz_sba in
      t.commanders_pending_cz_sba <- [];
      List.iter pending ~f:(fun cid ->
        match find_obj t cid with
        | Some obj when Zone.equal obj.zone Graveyard || Zone.equal obj.zone Exile ->
          ignore (move_object_to_zone t obj ~to_zone:Command () : Zone.t);
          changed := true
        | _ -> ()));
    (* 4. CR 704.5q: +1/+1 and -1/-1 counters annihilate *)
    List.iter t.battlefield ~f:(fun id ->
      let obj = obj_exn t id in
      let plus = Cr_object.counter_count obj Plus_one in
      let minus = Cr_object.counter_count obj Minus_one in
      let both = Int.min plus minus in
      if both > 0
      then (
        ignore (Cr_object.remove_counters obj Plus_one both : int);
        ignore (Cr_object.remove_counters obj Minus_one both : int);
        changed := true));
    let eval = evaluate_battlefield t in
    (* 5. CR 704.5f / 704.5g / 704.5h: Creature toughness <= 0 or lethal/deathtouch damage *)
    let dying_zero_toughness = ref [] in
    let dying_lethal_damage = ref [] in
    List.iter t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval id with
      | Some obj, Some ev when (not obj.phased_out) && Evaluated_characteristics.is_creature ev ->
        let tough = Evaluated_characteristics.effective_toughness ev in
        if tough <= 0
        then dying_zero_toughness := obj :: !dying_zero_toughness
        else if (obj.damage_marked >= tough || obj.deathtouch_damage_marked)
                && not (Evaluated_characteristics.has_keyword ev Indestructible)
        then dying_lethal_damage := obj :: !dying_lethal_damage
      | _ -> ());
    List.iter !dying_zero_toughness ~f:(fun obj ->
      ignore (destroy_permanent t obj ~bypass_indestructible:true : bool);
      changed := true);
    List.iter !dying_lethal_damage ~f:(fun obj ->
      if destroy_permanent t obj ~bypass_indestructible:false then changed := true);
    (* 5b. CR 704.5i: Planeswalkers with 0 or less loyalty go to owner's graveyard *)
    let dying_pws =
      List.filter_map t.battlefield ~f:(fun id ->
        match find_obj t id with
        | Some obj
          when (not obj.phased_out)
               && (Dsl.lookup obj.oracle).is_planeswalker
               && Cr_object.counter_count obj Loyalty <= 0 -> Some obj
        | _ -> None)
    in
    List.iter dying_pws ~f:(fun obj ->
      ignore (move_object_to_zone t obj ~to_zone:Graveyard () : Zone.t);
      changed := true);
    (* 6. CR 704.5m / 704.5n / 704.5p: Unattached Auras go to GY; Equipment on non-creatures
       unattaches; objects that lose Aura/Equipment subtype or point off-battlefield unattach *)
    let eval2 = evaluate_battlefield t in
    List.iter t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval2 id with
      | Some obj, Some ev when not obj.phased_out ->
        if List.mem ev.subtypes Subtype.Aura ~equal:Subtype.equal
        then (
          let attached_valid =
            match obj.attached_to with
            | None -> false
            | Some tid ->
              (match find_obj t tid with
               | Some tobj -> Zone.equal tobj.zone Battlefield && not tobj.phased_out
               | None -> false)
          in
          if not attached_valid
          then (
            ignore (move_object_to_zone t obj ~to_zone:Graveyard () : Zone.t);
            changed := true))
        else if List.mem ev.subtypes Subtype.Equipment ~equal:Subtype.equal
        then (
          match obj.attached_to with
          | Some tid ->
            let valid =
              match find_obj t tid, Map.find eval2 tid with
              | Some tobj, Some tev ->
                Zone.equal tobj.zone Battlefield
                && (not tobj.phased_out)
                && Evaluated_characteristics.is_creature tev
              | _ -> false
            in
            if not valid
            then (
              obj.attached_to <- None;
              changed := true)
          | None -> ())
        else (
          (* CR 704.5p: Object that is neither an Aura nor an Equipment cannot remain attached *)
          match obj.attached_to with
          | Some _ ->
            obj.attached_to <- None;
            changed := true
          | None -> ())
      | Some obj, _ when obj.phased_out ->
        (* Clean any dangling attachment pointing to an object that left the battlefield entirely *)
        (match obj.attached_to with
         | Some tid ->
           let on_bf =
             match find_obj t tid with
             | Some tobj -> Zone.equal tobj.zone Battlefield
             | None -> false
           in
           if not on_bf
           then (
             obj.attached_to <- None;
             changed := true)
         | None -> ())
      | _ -> ());
    (* 7. CR 704.5j: Legend rule (keep newest timestamp per controller + name) *)
    let legend_groups = Hashtbl.create (module String) in
    List.iter t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval2 id with
      | Some obj, Some ev when (not obj.phased_out) && ev.is_legendary ->
        let key = sprintf "%d:%s" (Seat.to_int ev.controller) ev.name in
        Hashtbl.add_multi legend_groups ~key ~data:obj
      | _ -> ());
    Hashtbl.iter legend_groups ~f:(fun objs ->
      if List.length objs > 1
      then (
        let sorted =
          List.sort objs ~compare:(fun a b -> Int.descending a.timestamp b.timestamp)
        in
        List.iter (List.tl_exn sorted) ~f:(fun dup ->
          ignore (move_object_to_zone t dup ~to_zone:Graveyard () : Zone.t);
          changed := true)))
  done;
  ignore (check_game_over t : Event.Game_outcome.t option)
;;

(** CR 603.3b: Flush all pending triggers onto the stack in strict APNAP order.
    Active player's triggers go on the stack FIRST (bottom), followed by each
    non-active player in clockwise order (so the last non-active player's
    triggers sit on TOP of the LIFO stack and resolve FIRST). *)
let flush_triggers_apnap t =
  if not (List.is_empty t.pending_triggers)
  then (
    let all_trigs = List.rev t.pending_triggers in
    t.pending_triggers <- [];
    let apnap = apnap_order_in_game t ~active:t.active_seat in
    List.iter apnap ~f:(fun seat ->
      if (player t seat).alive
      then (
        let seat_trigs =
          List.filter all_trigs ~f:(fun tr -> Seat.equal tr.controller seat)
        in
        List.iter seat_trigs ~f:(fun tr ->
          let stack_id = t.next_stack_id in
          t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
          let item : stack_item =
            { stack_id
            ; controller = tr.controller
            ; card_name = tr.label
            ; oracle_text = tr.label
            ; source_card_id = tr.source_id
            ; target = tr.target
            ; kind =
                Triggered
                  { source_id = tr.source_id
                  ; label = tr.label
                  ; eff = tr.eff
                  ; trigger_amount = tr.trigger_amount
                  ; affected_seat = tr.affected_seat
                  ; optional_payment = tr.optional_payment
                  }
            }
          in
          t.stack <- item :: t.stack;
          (* Queue player target selection when a targeted trigger has 2+ legal targets *)
          if (not (Target_spec.equal tr.target_spec No_target))
             && not (Target_spec.equal tr.target_spec Target_gy_card)
             && not (Target_spec.equal tr.target_spec Target_own_gy_creature)
             && not (Target_spec.equal tr.target_spec Target_own_gy_artifact)
             && not (Target_spec.equal tr.target_spec Target_own_gy_instant_or_sorcery)
             && not (Target_spec.equal tr.target_spec Target_own_gy_enchantment)
          then (
            let eval = evaluate_battlefield t in
            let cands =
              match tr.target_spec with
              | Opponent_player ->
                List.filter_map (opponents_in_game t tr.controller) ~f:(fun opp ->
                  let op = player t opp in
                  if op.alive && not op.teferis_protection_active
                  then Some (Action.Target.Player opp)
                  else None)
              | Target_opponent_creature ->
                List.filter_map t.battlefield ~f:(fun oid ->
                  match find_obj t oid, Map.find eval oid with
                  | Some o, Some oev
                    when (not o.phased_out)
                         && (not (Seat.equal oev.controller tr.controller))
                         && Evaluated_characteristics.is_creature oev
                         && not (Evaluated_characteristics.has_keyword oev Hexproof) ->
                    Some (Action.Target.Permanent oid)
                  | _ -> None)
              | Target_opponent_artifact_or_enchantment ->
                List.filter_map t.battlefield ~f:(fun oid ->
                  match find_obj t oid, Map.find eval oid with
                  | Some o, Some oev
                    when (not o.phased_out)
                         && (not (Seat.equal oev.controller tr.controller))
                         && (Evaluated_characteristics.is_artifact oev
                             || Evaluated_characteristics.is_enchantment oev)
                         && not (Evaluated_characteristics.has_keyword oev Hexproof) ->
                    Some (Action.Target.Permanent oid)
                  | _ -> None)
              | Target_own_creature ->
                List.filter_map t.battlefield ~f:(fun oid ->
                  match find_obj t oid, Map.find eval oid with
                  | Some o, Some oev
                    when (not o.phased_out)
                         && (not (Ids.Card_instance_id.equal oid tr.source_id))
                         && Seat.equal oev.controller tr.controller
                         && Evaluated_characteristics.is_creature oev ->
                    Some (Action.Target.Permanent oid)
                  | _ -> None)
              | Target_permanent_owned_not_controlled ->
                List.filter_map t.battlefield ~f:(fun oid ->
                  match find_obj t oid, Map.find eval oid with
                  | Some o, Some oev
                    when (not o.phased_out)
                         && Seat.equal oev.owner tr.controller
                         && not (Seat.equal oev.controller tr.controller) ->
                    Some (Action.Target.Permanent oid)
                  | _ -> None)
              | _ -> []
            in
            if List.length cands >= 2
            then
              t.pending_target_choices
              <- t.pending_target_choices @ [ stack_id, tr.controller, tr.label, cands ])))))
;;

let run_sbas_and_flush t =
  run_sbas t;
  if Option.is_none t.outcome
  then (
    flush_triggers_apnap t;
    run_sbas t)
;;

(* ========================================================================= *)
(*  Cost Computation & Target Enumeration                                    *)
(* ========================================================================= *)

let base_mana_cost (obj : Cr_object.t) =
  let def = Dsl.lookup obj.oracle in
  Option.value def.mana_cost_override ~default:(Cr_mana_cost.of_protocol obj.oracle.mana_cost)
;;

let effective_spell_cost
  t
  seat
  (obj : Cr_object.t)
  ~from_command_zone
  ~use_overload
  ~use_flashback
  ~free_commander
  =
  let eval = evaluate_battlefield t in
  let def = Dsl.lookup obj.oracle in
  let is_liesa_life_tax =
    from_command_zone
    && List.mem def.statics Dsl.Static_def.Liesa_commander_life_tax ~equal:Dsl.Static_def.equal
  in
  let cmd_tax_mana =
    if from_command_zone && not is_liesa_life_tax
    then (player t seat).commander_casts * 2
    else 0
  in
  let cmd_tax_life =
    if is_liesa_life_tax then (player t seat).commander_casts * 2 else 0
  in
  let raw_cost =
    if free_commander
    then Cr_mana_cost.zero
    else if use_overload
    then (
      match def.overload with
      | Some (oc, _) -> oc
      | None -> base_mana_cost obj)
    else if use_flashback
    then Option.value def.flashback ~default:(base_mana_cost obj)
    else base_mana_cost obj
  in
  let with_tax = Cr_mana_cost.add_generic raw_cost cmd_tax_mana in
  (* Apply static cost reductions *)
  let reduction = ref 0 in
  let is_inst_or_sorc =
    List.mem obj.oracle.types Instant ~equal:Card.Card_type.equal
    || List.mem obj.oracle.types Sorcery ~equal:Card.Card_type.equal
  in
  let is_white = List.mem obj.oracle.mana_cost.colored W ~equal:Card.Color.equal in
  let is_creature = Card.Oracle_card.is_creature obj.oracle in
  let own_artifacts =
    Map.count eval ~f:(fun ev ->
      Seat.equal ev.controller seat && Evaluated_characteristics.is_artifact ev)
  in
  (* Self-cost reductions *)
  if List.mem def.extra_keywords Affinity_for_artifacts ~equal:Cr_keyword.equal
  then reduction := !reduction + own_artifacts;
  List.iter def.statics ~f:(function
    | Cost_reduction_attacking_creatures ->
      reduction := !reduction + List.length t.combat.attacks
    | Cost_reduction_opp_noncombat_damage ->
      reduction := !reduction + (player t seat).noncombat_damage_dealt_to_opps_this_turn
    | Cost_reduction_noncreature_artifacts_mv ->
      let total_mv =
        Map.fold eval ~init:0 ~f:(fun ~key:_ ~data:ev acc ->
          if Seat.equal ev.controller seat
             && Evaluated_characteristics.is_artifact ev
             && not (Evaluated_characteristics.is_creature ev)
          then acc + ev.mana_value
          else acc)
      in
      reduction := !reduction + total_mv
    | _ -> ());
  (* Battlefield static reductions controlled by [seat] *)
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some perm, Some ev
      when (not perm.phased_out)
           && (not ev.abilities_removed)
           && Seat.equal ev.controller seat ->
      List.iter (Dsl.lookup perm.oracle).statics ~f:(function
        | Cost_reduction_instants_sorceries n when is_inst_or_sorc ->
          reduction := !reduction + n
        | Cost_reduction_white n when is_white -> reduction := !reduction + n
        | Grant_affinity_to_creatures when is_creature ->
          reduction := !reduction + own_artifacts
        | _ -> ())
    | _ -> ());
  Cr_mana_cost.reduce_generic with_tax !reduction, cmd_tax_life
;;

let solve_spell_payment
  t
  seat
  (obj : Cr_object.t)
  ~cost
  ~extra_life
  ~x
  ~leave_open
  =
  let p = player t seat in
  let eval = evaluate_battlefield t in
  let def = Dsl.lookup obj.oracle in
  let krrik_active =
    has_active_static t ~controller:seat (function
      | Krrik_phyrexian_black -> true
      | _ -> false)
  in
  let delve_cards =
    if List.mem def.extra_keywords Delve ~equal:Cr_keyword.equal
    then p.graveyard
    else []
  in
  let has_improvise =
    List.mem def.extra_keywords Improvise ~equal:Cr_keyword.equal
    || ((not (List.mem obj.oracle.types Artifact ~equal:Card.Card_type.equal))
        && has_active_static t ~controller:seat (function
          | Grant_improvise_to_nonartifacts -> true
          | _ -> false))
  in
  let improvise_artifacts =
    if has_improvise
    then
      List.filter t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some o, Some ev ->
          (not o.phased_out)
          && (not o.tapped)
          && Seat.equal ev.controller seat
          && Evaluated_characteristics.is_artifact ev
        | _ -> false)
    else []
  in
  let convoke_creatures =
    if List.mem def.extra_keywords Convoke ~equal:Cr_keyword.equal
    then
      List.filter_map t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some o, Some ev
          when (not o.phased_out)
               && (not o.tapped)
               && Seat.equal ev.controller seat
               && Evaluated_characteristics.is_creature ev -> Some (id, ev.colors)
        | _ -> None)
    else []
  in
  let life_avail = p.life - extra_life in
  if extra_life > 0 && life_avail <= 0
  then None
  else
    Cr_mana.solve_payment
      ~pool:p.mana_pool
      ~sources:(untapped_mana_sources t seat)
      ~cost
      ~x
      ~leave_open
      ~life_available:life_avail
      ~krrik_active
      ~delve_cards
      ~improvise_artifacts
      ~convoke_creatures
      ()
;;

let can_target_permanent
  ~caster
  ~is_instant
  ~(ev : Evaluated_characteristics.t)
  =
  let is_opp = not (Seat.equal ev.controller caster) in
  if is_opp && Evaluated_characteristics.has_keyword ev Hexproof
  then false
  else if is_opp && is_instant && Evaluated_characteristics.has_keyword ev Hexproof_from_instants
  then false
  else true
;;

let enumerate_targets_for_spec
  t
  ~caster
  ?(is_instant = false)
  ?(exclude_id : Ids.Card_instance_id.t option)
  (spec : Target_spec.t)
  : Action.Target.t option list
  =
  let eval = evaluate_battlefield t in
  let bf_targets pred =
    List.filter_map t.battlefield ~f:(fun id ->
      let not_excluded =
        Option.value_map exclude_id ~default:true ~f:(fun ex ->
          not (Ids.Card_instance_id.equal ex id))
      in
      match find_obj t id, Map.find eval id with
      | Some obj, Some ev
        when not_excluded
             && (not obj.phased_out)
             && can_target_permanent ~caster ~is_instant ~ev
             && pred obj ev -> Some (Some (Action.Target.Permanent id))
      | _ -> None)
  in
  let opp_players =
    List.filter_map (opponents_in_game t caster) ~f:(fun opp ->
      let op = player t opp in
      if op.alive && not op.teferis_protection_active
      then Some (Some (Action.Target.Player opp))
      else None)
  in
  let all_players =
    List.filter_map (all_seats t) ~f:(fun s ->
      let sp = player t s in
      if sp.alive && ((not sp.teferis_protection_active) || Seat.equal s caster)
      then Some (Some (Action.Target.Player s))
      else None)
  in
  let stack_targets pred =
    List.filter_map t.stack ~f:(fun item ->
      match item.kind with
      | Spell { obj_id; _ } ->
        let obj = obj_exn t obj_id in
        if (not (Seat.equal item.controller caster)) && pred item obj
        then Some (Some (Action.Target.Stack_item item.stack_id))
        else None
      | Triggered _ | Activated _ -> None)
  in
  match spec with
  | No_target -> [ None ]
  | Opponent_player -> opp_players
  | Any_player -> all_players
  | Any_target ->
    (* Offer ALL legal targets: opposing creatures, opposing players, own creatures, self *)
    let opp_creatures =
      bf_targets (fun _ ev ->
        (not (Seat.equal ev.controller caster)) && Evaluated_characteristics.is_creature ev)
    in
    let own_creatures =
      bf_targets (fun _ ev ->
        Seat.equal ev.controller caster && Evaluated_characteristics.is_creature ev)
    in
    let self_player =
      if (player t caster).alive then [ Some (Action.Target.Player caster) ] else []
    in
    opp_creatures @ opp_players @ own_creatures @ self_player
  | Any_target_dealt_damage_this_turn ->
    let dmg_creatures =
      bf_targets (fun obj ev ->
        Evaluated_characteristics.is_creature ev && obj.dealt_damage_this_turn)
    in
    let dmg_players =
      List.filter_map (all_seats t) ~f:(fun s ->
        let sp = player t s in
        if sp.alive
           && ((not sp.teferis_protection_active) || Seat.equal s caster)
           && sp.life_lost_this_turn > 0
        then Some (Some (Action.Target.Player s))
        else None)
    in
    dmg_creatures @ dmg_players
  | Target_creature -> bf_targets (fun _ ev -> Evaluated_characteristics.is_creature ev)
  | Target_opponent_creature ->
    bf_targets (fun _ ev ->
      (not (Seat.equal ev.controller caster)) && Evaluated_characteristics.is_creature ev)
  | Target_own_creature ->
    bf_targets (fun _ ev ->
      Seat.equal ev.controller caster && Evaluated_characteristics.is_creature ev)
  | Target_nonartifact_creature ->
    bf_targets (fun _ ev ->
      Evaluated_characteristics.is_creature ev
      && not (Evaluated_characteristics.is_artifact ev))
  | Target_nonblack_creature ->
    bf_targets (fun _ ev ->
      Evaluated_characteristics.is_creature ev
      && not (List.mem ev.colors Card.Color.B ~equal:Card.Color.equal))
  | Target_creature_with_defender ->
    bf_targets (fun _ ev ->
      Evaluated_characteristics.is_creature ev
      && Evaluated_characteristics.has_keyword ev Defender)
  | Target_tapped_creature ->
    bf_targets (fun obj ev ->
      Evaluated_characteristics.is_creature ev && obj.tapped)
  | Target_artifact ->
    bf_targets (fun _ ev -> Evaluated_characteristics.is_artifact ev)
  | Target_artifact_or_creature ->
    bf_targets (fun _ ev ->
      Evaluated_characteristics.is_artifact ev || Evaluated_characteristics.is_creature ev)
  | Target_artifact_or_enchantment ->
    bf_targets (fun _ ev ->
      Evaluated_characteristics.is_artifact ev || Evaluated_characteristics.is_enchantment ev)
  | Target_opponent_artifact_or_enchantment ->
    bf_targets (fun _ ev ->
      (not (Seat.equal ev.controller caster))
      && (Evaluated_characteristics.is_artifact ev || Evaluated_characteristics.is_enchantment ev))
  | Target_creature_or_enchantment ->
    bf_targets (fun _ ev ->
      Evaluated_characteristics.is_creature ev || Evaluated_characteristics.is_enchantment ev)
  | Target_permanent -> bf_targets (fun _ _ -> true)
  | Target_nonland_permanent ->
    bf_targets (fun _ ev -> not (Evaluated_characteristics.is_land ev))
  | Target_opponent_nonland_permanent ->
    bf_targets (fun _ ev ->
      (not (Seat.equal ev.controller caster)) && not (Evaluated_characteristics.is_land ev))
  | Target_own_permanent ->
    bf_targets (fun _ ev -> Seat.equal ev.controller caster)
  | Target_other_own_permanent ->
    bf_targets (fun _ ev -> Seat.equal ev.controller caster)
  | Target_own_artifact_creature_or_land ->
    bf_targets (fun _ ev ->
      Seat.equal ev.controller caster
      && (Evaluated_characteristics.is_artifact ev
          || Evaluated_characteristics.is_creature ev
          || Evaluated_characteristics.is_land ev))
  | Target_monocolored_permanent ->
    bf_targets (fun _ ev -> List.length ev.colors = 1)
  | Target_permanent_mv_ge_4 ->
    bf_targets (fun _ ev -> ev.mana_value >= 4)
  | Target_permanent_owned_not_controlled ->
    bf_targets (fun _ ev ->
      Seat.equal ev.owner caster && not (Seat.equal ev.controller caster))
  | Target_creature_land_or_planeswalker ->
    bf_targets (fun _ ev ->
      Evaluated_characteristics.is_creature ev || Evaluated_characteristics.is_land ev)
  | Target_spell -> stack_targets (fun _ _ -> true)
  | Target_noncreature_spell ->
    stack_targets (fun _ obj -> not (Card.Oracle_card.is_creature obj.oracle))
  | Target_enchantment_instant_or_sorcery_spell ->
    stack_targets (fun _ obj ->
      List.mem obj.oracle.types Enchantment ~equal:Card.Card_type.equal
      || List.mem obj.oracle.types Instant ~equal:Card.Card_type.equal
      || List.mem obj.oracle.types Sorcery ~equal:Card.Card_type.equal)
  | Target_spell_or_opponent_nonland ->
    stack_targets (fun _ _ -> true)
    @ bf_targets (fun _ ev ->
        (not (Seat.equal ev.controller caster)) && not (Evaluated_characteristics.is_land ev))
  | Target_spell_mv_le_gy ->
    stack_targets (fun item obj ->
      Card.Oracle_card.mana_value obj.oracle <= List.length (player t item.controller).graveyard)
  | Target_creature_mv_le_gy ->
    bf_targets (fun _ ev ->
      (not (Seat.equal ev.controller caster))
      && Evaluated_characteristics.is_creature ev
      && ev.mana_value <= List.length (player t ev.controller).graveyard)
  | Target_gy_card ->
    let has_gy =
      List.exists (all_seats t) ~f:(fun s -> not (List.is_empty (player t s).graveyard))
    in
    if has_gy then [ None ] else []
  | Target_own_gy_creature ->
    let has_c =
      List.exists (player t caster).graveyard ~f:(fun id ->
        Card.Oracle_card.is_creature (obj_exn t id).oracle)
    in
    if has_c then [ None ] else []
  | Target_own_gy_artifact ->
    let has_a =
      List.exists (player t caster).graveyard ~f:(fun id ->
        let o = (obj_exn t id).oracle in
        List.mem o.types Artifact ~equal:Card.Card_type.equal
        && not (Dsl.lookup o).is_planeswalker)
    in
    if has_a then [ None ] else []
  | Target_own_gy_instant_or_sorcery ->
    let has_s =
      List.exists (player t caster).graveyard ~f:(fun id ->
        let types = (obj_exn t id).oracle.types in
        List.mem types Instant ~equal:Card.Card_type.equal
        || List.mem types Sorcery ~equal:Card.Card_type.equal)
    in
    if has_s then [ None ] else []
  | Target_own_gy_enchantment ->
    let has_e =
      List.exists (player t caster).graveyard ~f:(fun id ->
        List.mem (obj_exn t id).oracle.types Enchantment ~equal:Card.Card_type.equal)
    in
    if has_e then [ None ] else []
;;

let can_play_from_top_of_library t seat (obj : Cr_object.t) =
  let eval = evaluate_battlefield t in
  let has_citadel =
    has_active_static t ~controller:seat (function
      | Play_from_top_life -> true
      | _ -> false)
  in
  let has_attached_chip =
    List.exists t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval id with
      | Some o, Some ev
        when (not o.phased_out)
             && (not ev.abilities_removed)
             && Seat.equal ev.controller seat
             && Option.is_some o.attached_to ->
        List.mem (Dsl.lookup o.oracle).statics Play_from_top_when_attached ~equal:Dsl.Static_def.equal
      | _ -> false)
  in
  let has_forge =
    has_active_static t ~controller:seat (function
      | Play_artifacts_colorless_from_top -> true
      | _ -> false)
  in
  let is_artifact_or_colorless =
    List.mem obj.oracle.types Artifact ~equal:Card.Card_type.equal
    || List.is_empty obj.oracle.mana_cost.colored
  in
  if has_attached_chip
  then `Yes_normal
  else if has_citadel
  then `Yes_citadel
  else if has_forge && (not (Card.Oracle_card.is_land obj.oracle)) && is_artifact_or_colorless
  then `Yes_normal
  else `No
;;

let legal_priority_choices_with_internal t seat : (Action.Legal_choice.t * internal_action) list =
  let p = player t seat in
  let eval = evaluate_battlefield t in
  let can_sorcery =
    Seat.equal seat t.active_seat && Phase.is_main t.phase && List.is_empty t.stack
  in
  let has_liberator =
    has_active_static t ~controller:seat (function
      | Grant_flash_to_artifacts_colorless -> true
      | _ -> false)
  in
  let controls_commander =
    List.exists t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval id with
      | Some o, Some ev ->
        (not o.phased_out) && o.is_commander && Seat.equal ev.controller seat
      | _ -> false)
  in
  let out = ref [] in
  let push choice internal = out := (choice, internal) :: !out in
  (* 1. Land plays from hand, top of library (Citadel / Reality Chip), and impulse exile *)
  if can_sorcery && t.lands_played_this_turn = 0
  then (
    let consider_land from_zone id =
      let obj = obj_exn t id in
      let def = Dsl.lookup obj.oracle in
      if Card.Oracle_card.is_land obj.oracle
      then
        push
          (Action.Legal_choice.Play_land { card_id = id; card_name = obj.oracle.name })
          (Int_play_land { obj_id = id; from_zone; mdfc_land = None })
      else (
        match def.mdfc_land with
        | Some mdfc ->
          push
            (Action.Legal_choice.Play_land
               { card_id = id; card_name = sprintf "%s // %s [Land]" obj.oracle.name mdfc.name })
            (Int_play_land { obj_id = id; from_zone; mdfc_land = Some mdfc })
        | None -> ())
    in
    List.iter p.hand ~f:(consider_land Hand);
    (match p.library with
     | top_id :: _ ->
       let top = obj_exn t top_id in
       (match can_play_from_top_of_library t seat top with
        | `Yes_normal | `Yes_citadel -> consider_land Library top_id
        | `No -> ())
     | [] -> ());
    List.iter p.exile ~f:(fun id ->
      let obj = obj_exn t id in
      match obj.exiled_playable_by with
      | Some (s, exp_turn) when Seat.equal s seat && t.turn <= exp_turn ->
        consider_land Exile id
      | _ -> ()));
  (* 2. Casting spells from Command Zone, Hand, Top of Library, Graveyard (Flashback/Retrace/Emry), Impulse Exile *)
  let consider_spell ~from_zone ~pay_with_citadel_life id =
    let obj = obj_exn t id in
    if Card.Oracle_card.is_land obj.oracle
    then ()
    else (
      let def = Dsl.lookup obj.oracle in
      let has_flash =
        Card.Oracle_card.is_instant_speed obj.oracle
        || List.mem def.extra_keywords Flash ~equal:Cr_keyword.equal
        || (has_liberator
            && (List.mem obj.oracle.types Artifact ~equal:Card.Card_type.equal
                || List.is_empty obj.oracle.mana_cost.colored))
      in
      let timing_ok = can_sorcery || has_flash in
      if timing_ok
      then (
        let from_cz = Zone.equal from_zone Command in
        let is_instant = List.mem obj.oracle.types Instant ~equal:Card.Card_type.equal in
        let try_cast ~label_suffix ~use_overload ~use_flashback ~use_retrace ~free_commander ~spec =
          let cost, cmd_life =
            effective_spell_cost
              t
              seat
              obj
              ~from_command_zone:from_cz
              ~use_overload
              ~use_flashback
              ~free_commander
          in
          let extra_life =
            cmd_life + Option.value def.additional_life_or_discard ~default:0
          in
          let x_val =
            if cost.x_count > 0 && not pay_with_citadel_life
            then
              Cr_mana.max_affordable_x
                ~pool:p.mana_pool
                ~sources:(untapped_mana_sources t seat)
                ~cost
                ~life_available:(p.life - extra_life)
                ()
            else 0
          in
          let affordable =
            if pay_with_citadel_life
            then p.life > Cr_mana_cost.mana_value cost + extra_life
            else if use_retrace && not (List.exists p.hand ~f:(fun hid -> Card.Oracle_card.is_land (obj_exn t hid).oracle))
            then false
            else if cost.x_count > 0 && x_val <= 0
            then false
            else
              Option.is_some
                (solve_spell_payment t seat obj ~cost ~extra_life ~x:x_val ~leave_open:[])
          in
          if affordable
          then (
            let targets = enumerate_targets_for_spec t ~caster:seat ~is_instant spec in
            List.iter targets ~f:(fun target ->
              push
                (Action.Legal_choice.Cast_spell
                   { card_id = id
                   ; card_name = obj.oracle.name ^ label_suffix
                   ; from_command_zone = from_cz
                   ; effective_mana_value = Cr_mana_cost.mana_value ~x:x_val cost
                   ; target
                   })
                (Int_cast_spell
                   { obj_id = id
                   ; from_zone
                   ; target
                   ; use_overload
                   ; use_flashback
                   ; use_retrace
                   ; pay_with_citadel_life
                   ; free_commander
                   ; x_value = x_val
                   })))
        in
        let main_spec =
          match def.aura_target with
          | Some at -> at
          | None -> def.spell_target
        in
        let zone_tag =
          match from_zone with
          | Library when pay_with_citadel_life -> " [Citadel]"
          | Library -> " [Top]"
          | Exile -> " [Exile]"
          | Graveyard -> " [GY]"
          | _ -> ""
        in
        if def.free_if_commander && controls_commander && not pay_with_citadel_life
        then
          try_cast
            ~label_suffix:(zone_tag ^ " [Free]")
            ~use_overload:false
            ~use_flashback:false
            ~use_retrace:false
            ~free_commander:true
            ~spec:main_spec
        else
          try_cast
            ~label_suffix:zone_tag
            ~use_overload:false
            ~use_flashback:false
            ~use_retrace:false
            ~free_commander:false
            ~spec:main_spec;
        (* Overload alternative *)
        if Option.is_some def.overload && not pay_with_citadel_life
        then
          try_cast
            ~label_suffix:(zone_tag ^ " [Overload]")
            ~use_overload:true
            ~use_flashback:false
            ~use_retrace:false
            ~free_commander:false
            ~spec:No_target))
  in
  List.iter p.command_zone ~f:(consider_spell ~from_zone:Command ~pay_with_citadel_life:false);
  List.iter p.hand ~f:(consider_spell ~from_zone:Hand ~pay_with_citadel_life:false);
  (match p.library with
   | top_id :: _ ->
     let top = obj_exn t top_id in
     (match can_play_from_top_of_library t seat top with
      | `Yes_normal -> consider_spell ~from_zone:Library ~pay_with_citadel_life:false top_id
      | `Yes_citadel -> consider_spell ~from_zone:Library ~pay_with_citadel_life:true top_id
      | `No -> ())
   | [] -> ());
  List.iter p.exile ~f:(fun id ->
    let obj = obj_exn t id in
    match obj.exiled_playable_by with
    | Some (s, exp_turn) when Seat.equal s seat && t.turn <= exp_turn ->
      consider_spell ~from_zone:Exile ~pay_with_citadel_life:false id
    | _ -> ());
  (* Graveyard casts: Flashback, Retrace, Emry *)
  List.iter p.graveyard ~f:(fun id ->
    let obj = obj_exn t id in
    let def = Dsl.lookup obj.oracle in
    if Option.is_some def.flashback && can_sorcery
    then (
      let cost, _ =
        effective_spell_cost
          t
          seat
          obj
          ~from_command_zone:false
          ~use_overload:false
          ~use_flashback:true
          ~free_commander:false
      in
      if Option.is_some (solve_spell_payment t seat obj ~cost ~extra_life:0 ~x:0 ~leave_open:[])
      then
        push
          (Cast_spell
             { card_id = id
             ; card_name = obj.oracle.name ^ " [Flashback]"
             ; from_command_zone = false
             ; effective_mana_value = Cr_mana_cost.mana_value cost
             ; target = None
             })
          (Int_cast_spell
             { obj_id = id
             ; from_zone = Graveyard
             ; target = None
             ; use_overload = false
             ; use_flashback = true
             ; use_retrace = false
             ; pay_with_citadel_life = false
             ; free_commander = false
             ; x_value = 0
             }))
    else if Option.equal Ids.Card_instance_id.equal p.emry_castable_artifact (Some id)
    then consider_spell ~from_zone:Graveyard ~pay_with_citadel_life:false id);
  (* 3. Activated abilities on battlefield permanents (and Metalwork Colossus from GY) *)
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev
      when (not obj.phased_out)
           && (not ev.abilities_removed)
           && Seat.equal ev.controller seat ->
      let def = Dsl.lookup obj.oracle in
      List.iteri def.activated ~f:(fun ability_index ab ->
        if Zone.equal ab.from_zone Battlefield
           && ((not ab.once_per_turn) || obj.activated_this_turn = 0)
        then (
          let timing_ok =
            match ab.timing with
            | Instant_speed -> true
            | Sorcery_speed -> can_sorcery
            | Your_turn_only -> Seat.equal seat t.active_seat
          in
          let tap_ok =
            (not ab.cost.tap_self)
            || ((not obj.tapped)
                && ((not (Evaluated_characteristics.is_creature ev))
                    || (not obj.summoning_sick)
                    || Evaluated_characteristics.has_keyword ev Haste))
          in
          let life_cost =
            ab.cost.pay_life
            + if ab.cost.pay_commander_colors_life then List.length p.commander_colors else 0
          in
          let life_ok = life_cost = 0 || p.life > life_cost in
          let discard_ok = (not ab.cost.discard_card) || not (List.is_empty p.hand) in
          let gy_ok = List.length p.graveyard >= ab.cost.exile_gy_cards in
          let counter_ok =
            match ab.cost.remove_counters with
            | None -> true
            | Some (ck, n) -> Cr_object.counter_count obj ck >= n
          in
          let sac_art_ok =
            ab.cost.sacrifice_artifacts = 0
            || Map.count eval ~f:(fun e ->
                 Seat.equal e.controller seat && Evaluated_characteristics.is_artifact e)
               >= ab.cost.sacrifice_artifacts
          in
          let sac_nonland_ok =
            ab.cost.sacrifice_nonlands = 0
            || Map.count eval ~f:(fun e ->
                 Seat.equal e.controller seat && not (Evaluated_characteristics.is_land e))
               >= ab.cost.sacrifice_nonlands
          in
          let sac_tok_ok =
            match ab.cost.sacrifice_token_named with
            | None -> true
            | Some tname ->
              List.exists t.battlefield ~f:(fun tid ->
                match find_obj t tid, Map.find eval tid with
                | Some to_, Some tev ->
                  to_.is_token
                  && Seat.equal tev.controller seat
                  && String.equal tev.name tname
                | _ -> false)
          in
          if timing_ok
             && tap_ok
             && life_ok
             && discard_ok
             && gy_ok
             && counter_ok
             && sac_art_ok
             && sac_nonland_ok
             && sac_tok_ok
          then (
            let x_val =
              if ab.cost.mana.x_count > 0
              then
                Cr_mana.max_affordable_x
                  ~pool:p.mana_pool
                  ~sources:(untapped_mana_sources t seat)
                  ~cost:ab.cost.mana
                  ()
              else 0
            in
            let mana_ok =
              (ab.cost.mana.x_count = 0 || x_val > 0)
              &&
              let sources =
                if ab.cost.tap_self
                then
                  List.filter (untapped_mana_sources t seat) ~f:(fun s ->
                    not (Ids.Card_instance_id.equal s.source_id id))
                else untapped_mana_sources t seat
              in
              Option.is_some
                (Cr_mana.solve_payment
                   ~pool:p.mana_pool
                   ~sources
                   ~cost:ab.cost.mana
                   ~x:x_val
                   ~life_available:(p.life - life_cost)
                   ())
            in
            if mana_ok
            then (
              let targets = enumerate_targets_for_spec t ~caster:seat ~exclude_id:id ab.target in
              List.iter targets ~f:(fun target ->
                push
                  (Cast_spell
                     { card_id = id
                     ; card_name = sprintf "Activate: %s — %s" ev.name ab.label
                     ; from_command_zone = false
                     ; effective_mana_value = Cr_mana_cost.mana_value ~x:x_val ab.cost.mana
                     ; target
                     })
                  (Int_activate_ability { obj_id = id; ability_index; target; x_value = x_val }))))))
    | _ -> ());
  List.iter p.hand ~f:(fun id ->
    let obj = obj_exn t id in
    let def = Dsl.lookup obj.oracle in
    (match def.cycling with
     | Some cyc_cost ->
       if Option.is_some
            (Cr_mana.solve_payment
               ~pool:p.mana_pool
               ~sources:(untapped_mana_sources t seat)
               ~cost:cyc_cost
               ())
       then
         push
           (Cast_spell
              { card_id = id
              ; card_name = obj.oracle.name ^ " [Cycling]"
              ; from_command_zone = false
              ; effective_mana_value = Cr_mana_cost.mana_value cyc_cost
              ; target = None
              })
           (Int_cycle { obj_id = id })
     | None -> ());
    match def.channel with
    | Some (ch_cost, ch_spec, _) ->
      let reduced =
        if String.equal obj.oracle.name "Otawara, Soaring City"
        then (
          let leg_creatures =
            Map.count eval ~f:(fun ev ->
              Seat.equal ev.controller seat
              && ev.is_legendary
              && Evaluated_characteristics.is_creature ev)
          in
          Cr_mana_cost.reduce_generic ch_cost leg_creatures)
        else ch_cost
      in
      if Option.is_some
           (Cr_mana.solve_payment
              ~pool:p.mana_pool
              ~sources:(untapped_mana_sources t seat)
              ~cost:reduced
              ())
      then
        List.iter (enumerate_targets_for_spec t ~caster:seat ch_spec) ~f:(fun target ->
          push
            (Cast_spell
               { card_id = id
               ; card_name = obj.oracle.name ^ " [Channel]"
               ; from_command_zone = false
               ; effective_mana_value = Cr_mana_cost.mana_value reduced
               ; target
               })
            (Int_channel { obj_id = id; target }))
    | None -> ());
  (Action.Legal_choice.Pass, Int_pass) :: List.rev !out
;;

(* ========================================================================= *)
(*  Effect Resolution Engine                                                 *)
(* ========================================================================= *)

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

let add_eot_effect t ~source_id ~source_controller ~filter ~modification =
  t.active_effects
  <- { id = next_eff_id t
     ; source_id
     ; source_controller
     ; timestamp = next_ts t
     ; duration = Until_end_of_turn
     ; filter
     ; modification
     ; from_static_ability = false
     }
     :: t.active_effects
;;

let rec resolve_effect
  t
  ~(controller : Seat.t)
  ~(source_id : Ids.Card_instance_id.t)
  ~(source_name : string)
  ~(target : Action.Target.t option)
  ~(x_value : int)
  ~(trigger_amount : int)
  ~(affected_seat : Seat.t option)
  (eff : Dsl.Effect.t)
  : string
  =
  let eval = evaluate_battlefield t in
  let p = player t controller in
  match eff with
  | Nop -> "Resolved"
  | Sequence effs ->
    List.map effs ~f:(fun e ->
      resolve_effect t ~controller ~source_id ~source_name ~target ~x_value ~trigger_amount ~affected_seat e)
    |> String.concat ~sep:"; "
  | Draw n ->
    let count = if n < 0 then trigger_amount else n in
    Fn.apply_n_times ~n:(Int.max 0 count) (fun () -> draw_one t controller) ();
    sprintf "Drew %d card(s)" (Int.max 0 count)
  | Each_player_draws n ->
    List.iter (apnap_order_in_game t ~active:t.active_seat) ~f:(fun s ->
      if (player t s).alive then Fn.apply_n_times ~n (fun () -> draw_one t s) ());
    sprintf "Each player drew %d card(s)" n
  | Target_player_draws n ->
    let dst =
      match target with
      | Some (Player s) -> s
      | _ -> controller
    in
    Fn.apply_n_times ~n (fun () -> draw_one t dst) ();
    sprintf "%s drew %d card(s)" (Seat.to_string dst) n
  | Draw_x ->
    Fn.apply_n_times ~n:(Int.max 0 x_value) (fun () -> draw_one t controller) ();
    sprintf "Drew %d card(s)" (Int.max 0 x_value)
  | Each_player_draws_x ->
    let n = Int.max 0 x_value in
    List.iter (apnap_order_in_game t ~active:t.active_seat) ~f:(fun s ->
      if (player t s).alive then Fn.apply_n_times ~n (fun () -> draw_one t s) ());
    sprintf "Each player drew %d card(s)" n
  | Gain_life n ->
    let amt =
      if n = -1
      then p.spells_cast_this_turn (* Aetherflux Reservoir *)
      else if n = -2
      then trigger_amount (* Exquisite Blood *)
      else n
    in
    gain_life t controller amt ~reason:source_name;
    sprintf "Gained %d life" amt
  | Lose_life n ->
    let amt =
      if n = -2
      then List.length p.hand (* Castle Locthwain *)
      else if n < 0
      then trigger_amount
      else n
    in
    let victim =
      match affected_seat with
      | Some s -> s
      | None -> controller
    in
    lose_life t victim amt ~reason:source_name ();
    sprintf "%s lost %d life" (Seat.to_string victim) amt
  | Target_player_loses_life n ->
    let dst =
      match target with
      | Some (Player s) -> s
      | _ -> controller
    in
    lose_life t dst n ~reason:source_name ();
    sprintf "%s lost %d life" (Seat.to_string dst) n
  | Target_opp_loses_life n ->
    let amt = if n = -2 then trigger_amount else n in
    let victim =
      match target, affected_seat with
      | Some (Player s), _ when (player t s).alive -> Some s
      | _, Some s when (player t s).alive && not (Seat.equal s controller) -> Some s
      | _ -> List.find (opponents_in_game t controller) ~f:(fun s -> (player t s).alive)
    in
    (match victim with
     | Some opp ->
       lose_life t opp amt ~reason:source_name ();
       sprintf "%s lost %d life" (Seat.to_string opp) amt
     | None -> "No opponent")
  | Each_opp_loses_life n ->
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      lose_life t opp n ~reason:source_name ());
    sprintf "Each opponent lost %d life" n
  | Each_player_takes_damage n ->
    List.iter (all_seats t) ~f:(fun s ->
      ignore
        (deal_damage
           t
           ~source_id:(Some source_id)
           ~source_controller:controller
           ~source_name
           ~target:(Player s)
           ~amount:n
           ~is_combat:false
           ()
         : int));
    sprintf "Each player took %d damage" n
  | Drain_each_opponent n ->
    let total_lost = ref 0 in
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      if (player t opp).alive
      then (
        let before = (player t opp).life in
        lose_life t opp n ~reason:source_name ();
        total_lost := !total_lost + Int.max 0 (before - (player t opp).life)));
    if !total_lost > 0 then gain_life t controller !total_lost ~reason:source_name;
    sprintf "Drained %d total life" !total_lost
  | Drain_affected_player n ->
    (match affected_seat with
     | Some victim when (player t victim).alive && not (Seat.equal victim controller) ->
       let before = (player t victim).life in
       lose_life t victim n ~reason:source_name ();
       let lost = Int.max 0 (before - (player t victim).life) in
       if lost > 0 then gain_life t controller n ~reason:source_name;
       sprintf "Drained %s for %d" (Seat.to_string victim) n
     | _ -> "No affected opponent")
  | Deal_damage_to_target n ->
    let amt = if n < 0 then trigger_amount else n in
    let src_obj = find_obj t source_id in
    let src_ev = Map.find eval source_id in
    let deathtouch =
      Option.value_map src_ev ~default:false ~f:(fun ev ->
        Evaluated_characteristics.has_keyword ev Deathtouch)
    in
    let lifelink =
      Option.value_map src_ev ~default:false ~f:(fun ev ->
        Evaluated_characteristics.has_keyword ev Lifelink)
    in
    let is_cmd = Option.value_map src_obj ~default:false ~f:(fun o -> o.is_commander) in
    (match target with
     | Some tgt ->
       let dealt =
         deal_damage
           t
           ~source_id:(Some source_id)
           ~source_controller:controller
           ~source_name
           ~target:tgt
           ~amount:amt
           ~is_combat:false
           ~deathtouch
           ~lifelink
           ~is_commander:is_cmd
           ()
       in
       sprintf "Dealt %d damage" dealt
     | None -> "No legal target")
  | Deal_damage_each_opponent n ->
    let src_ev = Map.find eval source_id in
    let deathtouch =
      Option.value_map src_ev ~default:false ~f:(fun ev ->
        Evaluated_characteristics.has_keyword ev Deathtouch)
    in
    let lifelink =
      Option.value_map src_ev ~default:false ~f:(fun ev ->
        Evaluated_characteristics.has_keyword ev Lifelink)
    in
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      ignore
        (deal_damage
           t
           ~source_id:(Some source_id)
           ~source_controller:controller
           ~source_name
           ~target:(Player opp)
           ~amount:n
           ~is_combat:false
           ~deathtouch
           ~lifelink
           ()
         : int));
    sprintf "Dealt %d damage to each opponent" n
  | Deal_damage_each_opp_and_creatures n ->
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      ignore
        (deal_damage
           t
           ~source_id:(Some source_id)
           ~source_controller:controller
           ~source_name
           ~target:(Player opp)
           ~amount:n
           ~is_combat:false
           ()
         : int));
    List.iter t.battlefield ~f:(fun id ->
      match Map.find eval id with
      | Some ev
        when (not (Seat.equal ev.controller controller))
             && Evaluated_characteristics.is_creature ev ->
        ignore
          (deal_damage
             t
             ~source_id:(Some source_id)
             ~source_controller:controller
             ~source_name
             ~target:(Permanent id)
             ~amount:n
             ~is_combat:false
             ()
           : int)
      | _ -> ());
    sprintf "Dealt %d damage to each opponent and their creatures" n
  | Deal_damage_each_opp_creature n ->
    List.iter t.battlefield ~f:(fun id ->
      match Map.find eval id with
      | Some ev
        when (not (Seat.equal ev.controller controller))
             && Evaluated_characteristics.is_creature ev ->
        ignore
          (deal_damage
             t
             ~source_id:(Some source_id)
             ~source_controller:controller
             ~source_name
             ~target:(Permanent id)
             ~amount:n
             ~is_combat:false
             ()
           : int)
      | _ -> ());
    sprintf "Dealt %d damage to each opponent's creature" n
  | Destroy_target { cant_regenerate = _ } ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some victim when Zone.equal victim.zone Battlefield ->
          if destroy_permanent t victim ~bypass_indestructible:false
          then sprintf "Destroyed %s" victim.oracle.name
          else sprintf "%s is indestructible" victim.oracle.name
        | _ -> "Target left battlefield")
     | _ -> "No target")
  | Exile_target ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some victim when Zone.equal victim.zone Battlefield ->
          ignore (move_object_to_zone t victim ~to_zone:Exile () : Zone.t);
          sprintf "Exiled %s" victim.oracle.name
        | _ -> "Target left battlefield")
     | _ -> "No target")
  | Exile_target_and_gain_power_life ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid, Map.find eval tid with
        | Some victim, Some ev when Zone.equal victim.zone Battlefield ->
          let pow = Int.max 0 (Evaluated_characteristics.effective_power ev) in
          let victim_ctrl = ev.controller in
          ignore (move_object_to_zone t victim ~to_zone:Exile () : Zone.t);
          gain_life t victim_ctrl pow ~reason:source_name;
          sprintf "Exiled %s (%s gained %d life)" victim.oracle.name (Seat.to_string victim_ctrl) pow
        | _ -> "Target left battlefield")
     | _ -> "No target")
  | Exile_target_and_fetch_basic ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid, Map.find eval tid with
        | Some victim, Some ev when Zone.equal victim.zone Battlefield ->
          let victim_ctrl = ev.controller in
          ignore (move_object_to_zone t victim ~to_zone:Exile () : Zone.t);
          ignore
            (resolve_effect
               t
               ~controller:victim_ctrl
               ~source_id
               ~source_name
               ~target:None
               ~x_value:0
               ~trigger_amount:0
               ~affected_seat:None
               (Search_land_to_battlefield { basic_only = true; subtypes = None; tapped = true })
             : string);
          sprintf "Exiled %s (controller fetched basic)" victim.oracle.name
        | _ -> "Target left battlefield")
     | _ -> "No target")
  | Destroy_target_and_give_token tok ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid, Map.find eval tid with
        | Some victim, Some ev when Zone.equal victim.zone Battlefield ->
          let victim_ctrl = ev.controller in
          ignore (destroy_permanent t victim ~bypass_indestructible:false : bool);
          ignore (create_token t ~controller:victim_ctrl tok : Cr_object.t);
          sprintf "Destroyed %s and gave %s token" victim.oracle.name tok.name
        | _ -> "Target left battlefield")
     | _ -> "No target")
  | Exile_target_and_give_token tok ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid, Map.find eval tid with
        | Some victim, Some ev when Zone.equal victim.zone Battlefield ->
          let victim_ctrl = ev.controller in
          ignore (move_object_to_zone t victim ~to_zone:Exile () : Zone.t);
          ignore (create_token t ~controller:victim_ctrl tok : Cr_object.t);
          sprintf "Exiled %s and gave %s token" victim.oracle.name tok.name
        | _ -> "Target left battlefield")
     | _ -> "No target")
  | Bounce_target ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some victim when Zone.equal victim.zone Battlefield ->
          ignore (move_object_to_zone t victim ~to_zone:Hand () : Zone.t);
          sprintf "Returned %s to hand" victim.oracle.name
        | _ -> "Target left battlefield")
     | Some (Stack_item sid) ->
       (match List.find t.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id sid) with
        | Some item ->
          t.stack <- List.filter t.stack ~f:(fun s -> not (Ids.Stack_item_id.equal s.stack_id sid));
          (match item.kind with
           | Spell { obj_id; _ } ->
             ignore (move_object_to_zone t (obj_exn t obj_id) ~to_zone:Hand () : Zone.t)
           | _ -> ());
          sprintf "Returned %s from stack to hand" item.card_name
        | None -> "Target spell gone")
     | _ -> "No target")
  | Tuck_target_to_library ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some victim when Zone.equal victim.zone Battlefield ->
          ignore (move_object_to_zone t victim ~to_zone:Library ~to_top:false () : Zone.t);
          sprintf "Put %s on bottom of library" victim.oracle.name
        | _ -> "Target left battlefield")
     | _ -> "No target")
  | Board_wipe_creatures { gain_life_per_destroyed; nonartifact_only; exile } ->
    let victims =
      List.filter_map t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some obj, Some ev
          when (not obj.phased_out)
               && Evaluated_characteristics.is_creature ev
               && ((not nonartifact_only) || not (Evaluated_characteristics.is_artifact ev)) ->
          Some obj
        | _ -> None)
    in
    let count = ref 0 in
    List.iter victims ~f:(fun obj ->
      if exile
      then (
        ignore (move_object_to_zone t obj ~to_zone:Exile () : Zone.t);
        incr count)
      else if destroy_permanent t obj ~bypass_indestructible:false
      then incr count);
    if gain_life_per_destroyed && !count > 0
    then gain_life t controller !count ~reason:source_name;
    sprintf "%s %d creature(s)" (if exile then "Exiled" else "Destroyed") !count
  | Board_exile_by_type card_type ->
    let victims =
      List.filter_map t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some obj, Some ev
          when (not obj.phased_out)
               && List.mem ev.types card_type ~equal:Card.Card_type.equal -> Some obj
        | _ -> None)
    in
    List.iter victims ~f:(fun obj ->
      ignore (move_object_to_zone t obj ~to_zone:Exile () : Zone.t));
    sprintf "Exiled %d permanent(s)" (List.length victims)
  | Board_bounce_nonland { opp_only; nonhistoric_only } ->
    let victims =
      List.filter_map t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some obj, Some ev
          when (not obj.phased_out)
               && (not (Evaluated_characteristics.is_land ev))
               && ((not opp_only) || not (Seat.equal ev.controller controller))
               && ((not nonhistoric_only) || not (Evaluated_characteristics.is_historic ev)) ->
          Some obj
        | _ -> None)
    in
    List.iter victims ~f:(fun obj ->
      ignore (move_object_to_zone t obj ~to_zone:Hand () : Zone.t));
    sprintf "Returned %d permanent(s) to hand" (List.length victims)
  | Counter_target_spell { unless_pay; give_tokens; arcane_denial } ->
    (match target with
     | Some (Stack_item sid) ->
       (match List.find t.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id sid) with
        | None -> "Target spell already left stack"
        | Some target_item ->
          let paid_out =
            match unless_pay with
            | None -> false
            | Some tax ->
              let tc = target_item.controller in
              (match
                 Cr_mana.solve_payment
                   ~pool:(player t tc).mana_pool
                   ~sources:(untapped_mana_sources t tc)
                   ~cost:(Cr_mana_cost.make ~generic:tax [])
                   ()
               with
               | Some plan ->
                 execute_payment_plan t tc plan;
                 true
               | None -> false)
          in
          if paid_out
          then sprintf "%s paid tax to prevent counter" (Seat.to_string target_item.controller)
          else (
            t.stack
            <- List.filter t.stack ~f:(fun s -> not (Ids.Stack_item_id.equal s.stack_id sid));
            (match target_item.kind with
             | Spell { obj_id; is_copy = false; _ } ->
               ignore (move_object_to_zone t (obj_exn t obj_id) ~to_zone:Graveyard () : Zone.t)
             | _ -> ());
            ignore
              (emit
                 t
                 (Stack_countered
                    { stack_id = sid; card_name = target_item.card_name; countered_by = controller })
               : Ids.Event_seq.t);
            (match give_tokens with
             | Some (tok, cnt) ->
               Fn.apply_n_times ~n:cnt (fun () ->
                 ignore (create_token t ~controller:target_item.controller tok : Cr_object.t)) ()
             | None -> ());
            if arcane_denial
            then (
              let tp = player t target_item.controller in
              tp.arcane_denial_next_upkeep_draws <- tp.arcane_denial_next_upkeep_draws + 2;
              p.arcane_denial_next_upkeep_draws <- p.arcane_denial_next_upkeep_draws + 1);
            sprintf "Countered %s" target_item.card_name))
     | _ -> "No target spell")
  | Create_tokens { token; count; for_opponent } ->
    let dst =
      if for_opponent
      then
        List.find (opponents_in_game t controller) ~f:(fun s -> (player t s).alive)
        |> Option.value ~default:controller
      else controller
    in
    Fn.apply_n_times ~n:count (fun () -> ignore (create_token t ~controller:dst token : Cr_object.t)) ();
    sprintf "Created %d %s token(s)" count token.name
  | Create_x_tokens token ->
    let n = Int.max 0 x_value in
    Fn.apply_n_times ~n (fun () -> ignore (create_token t ~controller token : Cr_object.t)) ();
    sprintf "Created %d %s token(s)" n token.name
  | Scry n ->
    (* Heuristic deterministic scry: keep nonlands if >= 4 lands, else keep lands *)
    let own_lands =
      Map.count eval ~f:(fun ev ->
        Seat.equal ev.controller controller && Evaluated_characteristics.is_land ev)
    in
    let top_n, rest = split_n p.library n in
    let keep, bottom =
      List.partition_tf top_n ~f:(fun id ->
        let is_l = Card.Oracle_card.is_land (obj_exn t id).oracle in
        if own_lands >= 4 then not is_l else is_l)
    in
    p.library <- keep @ rest @ bottom;
    sprintf "Scried %d" n
  | Surveil n ->
    let top_n, rest = split_n p.library n in
    p.library <- rest;
    let keep = ref [] in
    List.iter top_n ~f:(fun id ->
      let obj = obj_exn t id in
      if Card.Oracle_card.is_creature obj.oracle
         && has_active_perm_named t ~controller "Golbez, Crystal Collector"
      then ignore (move_object_to_zone t obj ~to_zone:Graveyard () : Zone.t)
      else keep := id :: !keep);
    p.library <- List.rev !keep @ p.library;
    sprintf "Surveiled %d" n
  | Mill_self n ->
    let milled, rest = split_n p.library n in
    p.library <- rest;
    List.iter milled ~f:(fun id ->
      ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard () : Zone.t));
    sprintf "Milled %d card(s)" (List.length milled)
  | Mill_target_player n ->
    let dst =
      match target with
      | Some (Player s) -> s
      | _ -> controller
    in
    let dp = player t dst in
    let milled, rest = split_n dp.library n in
    dp.library <- rest;
    List.iter milled ~f:(fun id ->
      ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard () : Zone.t));
    sprintf "%s milled %d" (Seat.to_string dst) (List.length milled)
  | Each_opp_mills_hand_size ->
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      let op = player t opp in
      if op.alive
      then (
        let n = List.length op.hand in
        let milled, rest = split_n op.library n in
        op.library <- rest;
        List.iter milled ~f:(fun id ->
          ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard () : Zone.t))));
    "Each opponent milled equal to hand size"
  | Discard_self n ->
    let to_disc = List.take (List.rev p.hand) n in
    List.iter to_disc ~f:(fun id ->
      ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard () : Zone.t));
    sprintf "Discarded %d card(s)" (List.length to_disc)
  | Loot { draw; discard } ->
    Fn.apply_n_times ~n:draw (fun () -> draw_one t controller) ();
    let to_disc = List.take (List.rev p.hand) discard in
    List.iter to_disc ~f:(fun id ->
      ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard () : Zone.t));
    sprintf "Drew %d, discarded %d" draw (List.length to_disc)
  | Thirst_for_knowledge ->
    Fn.apply_n_times ~n:3 (fun () -> draw_one t controller) ();
    (match
       List.find p.hand ~f:(fun id ->
         List.mem (obj_exn t id).oracle.types Artifact ~equal:Card.Card_type.equal)
     with
     | Some aid ->
       ignore (move_object_to_zone t (obj_exn t aid) ~to_zone:Graveyard () : Zone.t);
       "Drew 3, discarded an artifact"
     | None ->
       let to_disc = List.take (List.rev p.hand) 2 in
       List.iter to_disc ~f:(fun id ->
         ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard () : Zone.t));
       "Drew 3, discarded 2 cards")
  | Untap_lands n ->
    let tapped_lands =
      List.filter t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some o, Some ev ->
          o.tapped && Seat.equal ev.controller controller && Evaluated_characteristics.is_land ev
        | _ -> false)
      |> Fn.flip List.take n
    in
    List.iter tapped_lands ~f:(fun id -> (obj_exn t id).tapped <- false);
    sprintf "Untapped %d land(s)" (List.length tapped_lands)
  | Untap_self ->
    (match find_obj t source_id with
     | Some o -> o.tapped <- false
     | None -> ());
    "Untapped " ^ source_name
  | Untap_all_own_nonlands ->
    List.iter t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval id with
      | Some o, Some ev
        when (not o.phased_out)
             && Seat.equal ev.controller controller
             && not (Evaluated_characteristics.is_land ev) -> o.tapped <- false
      | _ -> ());
    "Untapped all nonland permanents"
  | Add_mana (sym, amt) ->
    Mana_pool.add p.mana_pool sym amt;
    sprintf "Added %d mana" amt
  | Add_persistent_red amt ->
    Mana_pool.add_persistent_red p.mana_pool amt;
    sprintf "Added %d persistent {R}" amt
  | Add_counters_self (kind, n) ->
    let amt = if Counter_kind.equal kind Blood && trigger_amount > 0 then trigger_amount else n in
    (match find_obj t source_id with
     | Some o when Zone.equal o.zone Battlefield ->
       Cr_object.add_counters o kind amt;
       if Counter_kind.equal kind Plus_one
       then fire_triggers_for_event t ~event:On_counter_put_on_self ~only_source:source_id ()
     | _ -> ());
    sprintf "Added %d counter(s) to %s" amt source_name
  | Add_counters_target (kind, n) ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some o when Zone.equal o.zone Battlefield ->
          Cr_object.add_counters o kind n;
          sprintf "Put %d counter(s) on %s" n o.oracle.name
        | _ -> "Target gone")
     | _ -> "No target")
  | Pump_target_eot (dp, dt) ->
    (match target with
     | Some (Permanent tid) ->
       add_eot_effect
         t
         ~source_id:(Some source_id)
         ~source_controller:controller
         ~filter:(Specific tid)
         ~modification:(Modify_pt (dp, dt));
       sprintf "Gave target %+d/%+d until EOT" dp dt
     | _ -> "No target")
  | Pump_all_own_creatures { power; toughness; permanent_counters } ->
    if permanent_counters
    then (
      List.iter t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some o, Some ev
          when Seat.equal ev.controller controller && Evaluated_characteristics.is_creature ev ->
          Cr_object.add_counters o Plus_one power
        | _ -> ());
      sprintf "Put %d +1/+1 counters on own creatures" power)
    else (
      add_eot_effect
        t
        ~source_id:(Some source_id)
        ~source_controller:controller
        ~filter:(Own_creatures controller)
        ~modification:(Modify_pt (power, toughness));
      sprintf "Gave own creatures %+d/%+d until EOT" power toughness)
  | Grant_keywords_own_creatures_eot kws ->
    List.iter kws ~f:(fun kw ->
      add_eot_effect
        t
        ~source_id:(Some source_id)
        ~source_controller:controller
        ~filter:(Own_creatures controller)
        ~modification:(Add_keyword kw));
    "Granted keywords to own creatures until EOT"
  | Grant_self_keyword_eot kw ->
    add_eot_effect
      t
      ~source_id:(Some source_id)
      ~source_controller:controller
      ~filter:(Specific source_id)
      ~modification:(Add_keyword kw);
    "Granted keyword until EOT"
  | Target_cant_be_blocked_eot ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some o -> o.cant_be_blocked_this_turn <- true
        | None -> ());
       "Target can't be blocked this turn"
     | _ -> "No target")
  | Target_cant_block_eot ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some o -> o.cant_block_this_turn <- true
        | None -> ());
       "Target can't block this turn"
     | _ -> "No target")
  | Donate_target_to_opponent ->
    (match target with
     | Some (Permanent tid) ->
       let alive_opps =
         List.filter (opponents_in_game t controller) ~f:(fun s -> (player t s).alive)
       in
       (match find_obj t tid, alive_opps with
        | Some o, [ opp ] when Zone.equal o.zone Battlefield ->
          t.active_effects
          <- { id = next_eff_id t
             ; source_id = Some source_id
             ; source_controller = controller
             ; timestamp = next_ts t
             ; duration = Permanent_indefinite
             ; filter = Specific tid
             ; modification = Set_controller opp
             ; from_static_ability = false
             }
             :: t.active_effects;
          o.controller <- opp;
          fire_triggers_for_event t ~event:On_lose_control_of_self ~only_source:tid ();
          sprintf "%s gained control of %s" (Seat.to_string opp) o.oracle.name
        | Some o, (_ :: _ :: _ as opps) when Zone.equal o.zone Battlefield ->
          let prompt =
            Action.Prompt_kind.Choose_options
              { header = sprintf "Choose opponent to gain control of %s" o.oracle.name
              ; min_choices = 1
              ; max_choices = 1
              ; options = List.map opps ~f:Seat.to_string
              }
          in
          t.pending_prompt <- Some (controller, prompt);
          t.pending_continuation
          <- Some (Choose_donation_recipient { controller; source_id; donated_id = tid; recipients = opps });
          sprintf "Choosing opponent to receive %s" o.oracle.name
        | _ -> "No valid donation target")
     | _ -> "No target")
  | Donate_self_to_opponent ->
    let alive_opps =
      List.filter (opponents_in_game t controller) ~f:(fun s -> (player t s).alive)
    in
    (match find_obj t source_id, alive_opps with
     | Some o, [ opp ] when Zone.equal o.zone Battlefield ->
       t.active_effects
       <- { id = next_eff_id t
          ; source_id = Some source_id
          ; source_controller = controller
          ; timestamp = next_ts t
          ; duration = Permanent_indefinite
          ; filter = Specific source_id
          ; modification = Set_controller opp
          ; from_static_ability = false
          }
          :: t.active_effects;
       o.controller <- opp;
       fire_triggers_for_event t ~event:On_lose_control_of_self ~only_source:source_id ();
       sprintf "%s gained control of %s" (Seat.to_string opp) o.oracle.name
     | Some o, (_ :: _ :: _ as opps) when Zone.equal o.zone Battlefield ->
       let prompt =
         Action.Prompt_kind.Choose_options
           { header = sprintf "Choose opponent to gain control of %s" o.oracle.name
           ; min_choices = 1
           ; max_choices = 1
           ; options = List.map opps ~f:Seat.to_string
           }
       in
       t.pending_prompt <- Some (controller, prompt);
       t.pending_continuation
       <- Some (Choose_donation_recipient { controller; source_id; donated_id = source_id; recipients = opps });
       sprintf "Choosing opponent to receive %s" o.oracle.name
     | _ -> "Source gone")
  | Donate_self_to_right_and_roll_d4_treasures ->
    let roll = Splittable_random.int t.rng ~lo:1 ~hi:4 in
    Fn.apply_n_times ~n:roll (fun () ->
      ignore (create_token t ~controller Dsl.Token_spec.treasure : Cr_object.t)) ();
    (match prev_alive_seat t controller with
     | Some right_seat ->
       t.active_effects
       <- { id = next_eff_id t
          ; source_id = Some source_id
          ; source_controller = controller
          ; timestamp = next_ts t
          ; duration = Permanent_indefinite
          ; filter = Specific source_id
          ; modification = Set_controller right_seat
          ; from_static_ability = false
          }
          :: t.active_effects;
       (match find_obj t source_id with
        | Some o -> o.controller <- right_seat
        | None -> ())
     | None -> ());
    sprintf "Rolled %d for Treasures and passed right" roll
  | Exchange_control_targets ->
    (match target with
     | Some (Permanent own_id) ->
       (match
          Map.find eval own_id
        , List.find t.battlefield ~f:(fun oid ->
            match Map.find eval oid, Map.find eval own_id with
            | Some oev, Some mev ->
              (not (Seat.equal oev.controller controller))
              && List.exists mev.types ~f:(fun ty ->
                   List.mem oev.types ty ~equal:Card.Card_type.equal)
            | _ -> false)
        with
        | Some mev, Some opp_id ->
          let opp_ev = Map.find_exn eval opp_id in
          let opp_seat = opp_ev.controller in
          let ts = next_ts t in
          t.active_effects
          <- { id = next_eff_id t
             ; source_id = Some source_id
             ; source_controller = controller
             ; timestamp = ts
             ; duration = Permanent_indefinite
             ; filter = Specific own_id
             ; modification = Set_controller opp_seat
             ; from_static_ability = false
             }
             :: { id = next_eff_id t
                ; source_id = Some source_id
                ; source_controller = controller
                ; timestamp = ts
                ; duration = Permanent_indefinite
                ; filter = Specific opp_id
                ; modification = Set_controller controller
                ; from_static_ability = false
                }
             :: t.active_effects;
          (obj_exn t own_id).controller <- opp_seat;
          (obj_exn t opp_id).controller <- controller;
          sprintf "Exchanged control of %s and %s" mev.name opp_ev.name
        | _ -> "No matching permanent to exchange")
     | _ -> "No target")
  | Reclaim_owned_permanent ->
    (match target with
     | Some (Permanent tid) ->
       t.active_effects
       <- { id = next_eff_id t
          ; source_id = Some source_id
          ; source_controller = controller
          ; timestamp = next_ts t
          ; duration = Permanent_indefinite
          ; filter = Specific tid
          ; modification = Set_controller controller
          ; from_static_ability = false
          }
          :: t.active_effects;
       (match find_obj t tid with
        | Some o -> o.controller <- controller
        | None -> ());
       "Reclaimed control of owned permanent"
     | _ -> "No target")
  | Reins_of_power ->
    (match target with
     | Some (Player opp) when (player t opp).alive ->
       let own_creatures =
         List.filter t.battlefield ~f:(fun id ->
           match Map.find eval id with
           | Some ev -> Seat.equal ev.controller controller && Evaluated_characteristics.is_creature ev
           | None -> false)
       in
       let opp_creatures =
         List.filter t.battlefield ~f:(fun id ->
           match Map.find eval id with
           | Some ev -> Seat.equal ev.controller opp && Evaluated_characteristics.is_creature ev
           | None -> false)
       in
       List.iter (own_creatures @ opp_creatures) ~f:(fun id -> (obj_exn t id).tapped <- false);
       List.iter own_creatures ~f:(fun id ->
         add_eot_effect t ~source_id:(Some source_id) ~source_controller:controller ~filter:(Specific id) ~modification:(Set_controller opp);
         add_eot_effect t ~source_id:(Some source_id) ~source_controller:controller ~filter:(Specific id) ~modification:(Add_keyword Haste));
       List.iter opp_creatures ~f:(fun id ->
         add_eot_effect t ~source_id:(Some source_id) ~source_controller:controller ~filter:(Specific id) ~modification:(Set_controller controller);
         add_eot_effect t ~source_id:(Some source_id) ~source_controller:controller ~filter:(Specific id) ~modification:(Add_keyword Haste));
       sprintf "Swapped creatures with %s until EOT" (Seat.to_string opp)
     | _ -> "No opponent target")
  | Search_land_to_battlefield { basic_only; subtypes; tapped } ->
    let is_true_basic_land (o : Card.Oracle_card.t) =
      match o.name with
      | "Plains" | "Island" | "Swamp" | "Mountain" | "Forest" | "Wastes" -> true
      | _ -> false
    in
    let found =
      List.find p.library ~f:(fun id ->
        let obj = obj_exn t id in
        let def = Dsl.lookup obj.oracle in
        let blts =
          List.filter_map def.subtypes ~f:(function
            | Subtype.Basic b -> Some b
            | _ -> None)
        in
        let basic_ok = (not basic_only) || is_true_basic_land obj.oracle in
        let sub_ok =
          match subtypes with
          | None -> true
          | Some allowed -> List.exists blts ~f:(fun b -> List.mem allowed b ~equal:Basic_land_type.equal)
        in
        basic_ok && sub_ok && Card.Oracle_card.is_land obj.oracle)
    in
    (match found with
     | Some lid ->
       let obj = obj_exn t lid in
       remove_from_zone t obj;
       !enter_battlefield_hook t obj ~controller ~aura_target:None ~force_tapped:tapped ();
       p.library <- shuffle_ids t.rng p.library;
       sprintf "Searched for %s" obj.oracle.name
     | None ->
       p.library <- shuffle_ids t.rng p.library;
       "No matching land found")
  | Search_basic_to_hand (blt, count) ->
    let matches =
      List.filter p.library ~f:(fun id ->
        let def = Dsl.lookup (obj_exn t id).oracle in
        List.mem def.subtypes (Subtype.Basic blt) ~equal:Subtype.equal)
      |> Fn.flip List.take count
    in
    List.iter matches ~f:(fun id ->
      ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Hand () : Zone.t));
    p.library <- shuffle_ids t.rng p.library;
    sprintf "Searched %d %s to hand" (List.length matches) (Basic_land_type.to_string blt)
  | Search_artifact_to_hand { max_mv; exact_mv } ->
    let found =
      List.find p.library ~f:(fun id ->
        let o = (obj_exn t id).oracle in
        let mv = Card.Oracle_card.mana_value o in
        List.mem o.types Artifact ~equal:Card.Card_type.equal
        && if exact_mv then mv = max_mv else mv <= max_mv)
    in
    (match found with
     | Some aid ->
       let obj = obj_exn t aid in
       ignore (move_object_to_zone t obj ~to_zone:Hand () : Zone.t);
       p.library <- shuffle_ids t.rng p.library;
       sprintf "Tutored %s to hand" obj.oracle.name
     | None ->
       p.library <- shuffle_ids t.rng p.library;
       "No matching artifact found")
  | Search_nonlegendary_to_gy ->
    let found =
      List.find p.library ~f:(fun id ->
        let o = (obj_exn t id).oracle in
        (not o.is_legendary) && not (Card.Oracle_card.is_land o))
    in
    (match found with
     | Some gid ->
       let obj = obj_exn t gid in
       ignore (move_object_to_zone t obj ~to_zone:Graveyard () : Zone.t);
       p.library <- shuffle_ids t.rng p.library;
       sprintf "Entombed %s" obj.oracle.name
     | None -> "No nonlegendary card found")
  | Return_gy_card_to_hand spec ->
    let pred (o : Card.Oracle_card.t) =
      match spec with
      | Target_own_gy_creature -> Card.Oracle_card.is_creature o
      | Target_own_gy_artifact ->
        List.mem o.types Artifact ~equal:Card.Card_type.equal
        && not (Dsl.lookup o).is_planeswalker
      | Target_own_gy_instant_or_sorcery ->
        List.mem o.types Instant ~equal:Card.Card_type.equal
        || List.mem o.types Sorcery ~equal:Card.Card_type.equal
      | Target_own_gy_enchantment -> List.mem o.types Enchantment ~equal:Card.Card_type.equal
      | _ -> true
    in
    (match List.find p.graveyard ~f:(fun id -> pred (obj_exn t id).oracle) with
     | Some gid ->
       let obj = obj_exn t gid in
       ignore (move_object_to_zone t obj ~to_zone:Hand () : Zone.t);
       sprintf "Returned %s from graveyard to hand" obj.oracle.name
     | None -> "No matching card in graveyard")
  | Return_gy_instant_or_sorcery_to_top ->
    (match
       List.find p.graveyard ~f:(fun id ->
         let types = (obj_exn t id).oracle.types in
         List.mem types Instant ~equal:Card.Card_type.equal
         || List.mem types Sorcery ~equal:Card.Card_type.equal)
     with
     | Some gid ->
       let obj = obj_exn t gid in
       ignore (move_object_to_zone t obj ~to_zone:Library ~to_top:true () : Zone.t);
       sprintf "Put %s on top of library" obj.oracle.name
     | None -> "No instant/sorcery in graveyard")
  | Exile_target_gy ->
    let dst =
      match target with
      | Some (Player s) -> s
      | _ ->
        List.find (opponents_in_game t controller) ~f:(fun s -> (player t s).alive)
        |> Option.value ~default:controller
    in
    let gy = (player t dst).graveyard in
    List.iter gy ~f:(fun id ->
      ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Exile () : Zone.t));
    sprintf "Exiled %s's graveyard (%d cards)" (Seat.to_string dst) (List.length gy)
  | Exile_each_opp_gy ->
    let cnt = ref 0 in
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      List.iter (player t opp).graveyard ~f:(fun id ->
        ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Exile () : Zone.t);
        incr cnt));
    sprintf "Exiled %d cards from opponents' graveyards" !cnt
  | Exile_target_gy_card ->
    let found =
      List.find_map (opponents_in_game t controller @ [ controller ]) ~f:(fun s ->
        List.hd (player t s).graveyard)
    in
    (match found with
     | Some gid ->
       let obj = obj_exn t gid in
       ignore (move_object_to_zone t obj ~to_zone:Exile () : Zone.t);
       sprintf "Exiled %s from graveyard" obj.oracle.name
     | None -> "No graveyard card")
  | Impulse_exile { count; until_next_turn } ->
    let top, rest = split_n p.library count in
    p.library <- rest;
    let exp_turn = if until_next_turn then t.turn + 1 else t.turn in
    List.iter top ~f:(fun id ->
      let obj = obj_exn t id in
      ignore (move_object_to_zone t obj ~to_zone:Exile () : Zone.t);
      obj.exiled_playable_by <- Some (controller, exp_turn));
    sprintf "Impulse-exiled %d card(s)" (List.length top)
  | Expressive_iteration ->
    let top3, rest = split_n p.library 3 in
    p.library <- rest;
    (match top3 with
     | [ a; b; c ] ->
       ignore (move_object_to_zone t (obj_exn t a) ~to_zone:Hand () : Zone.t);
       let bobj = obj_exn t b in
       ignore (move_object_to_zone t bobj ~to_zone:Exile () : Zone.t);
       bobj.exiled_playable_by <- Some (controller, t.turn);
       ignore (move_object_to_zone t (obj_exn t c) ~to_zone:Library ~to_top:false () : Zone.t);
       "Expressive Iteration: 1 hand, 1 impulse-exile, 1 bottom"
     | xs ->
       List.iter xs ~f:(fun id -> ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Hand () : Zone.t));
       "Expressive Iteration")
  | Dig_through_time ->
    let top7, rest = split_n p.library 7 in
    p.library <- rest;
    let keep, bottom = split_n top7 2 in
    List.iter keep ~f:(fun id -> ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Hand () : Zone.t));
    p.library <- p.library @ bottom;
    sprintf "Dig Through Time: put %d into hand" (List.length keep)
  | Brainstorm ->
    Fn.apply_n_times ~n:3 (fun () -> draw_one t controller) ();
    let put_back = List.take (List.rev p.hand) 2 in
    List.iter put_back ~f:(fun id ->
      ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Library ~to_top:true () : Zone.t));
    "Brainstorm: drew 3, put 2 on top"
  | Ponder ->
    draw_one t controller;
    "Ponder: looked at top 3 and drew a card"
  | Valakut_awakening ->
    let n = List.length p.hand in
    let to_bottom = List.take p.hand (n / 2) in
    let k = List.length to_bottom in
    List.iter to_bottom ~f:(fun id ->
      ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Library ~to_top:false () : Zone.t));
    Fn.apply_n_times ~n:(k + 1) (fun () -> draw_one t controller) ();
    sprintf "Valakut Awakening: cycled %d and drew %d" k (k + 1)
  | Sea_gate_restoration ->
    let n = List.length p.hand + 1 in
    Fn.apply_n_times ~n (fun () -> draw_one t controller) ();
    p.no_max_hand_size_forever <- true;
    sprintf "Sea Gate Restoration: drew %d cards" n
  | Approach_of_the_second_sun ->
    let cast_from_hand =
      match find_obj t source_id with
      | Some o -> o.cast_from_hand
      | None -> true
    in
    if cast_from_hand && p.approaches_cast_this_game >= 2
    then (
      let outcome = Event.Game_outcome.Winner controller in
      t.outcome <- Some outcome;
      ignore (emit t (Game_ended { outcome }) : Ids.Event_seq.t);
      sprintf "%s won the game via Approach of the Second Sun!" (Seat.to_string controller))
    else (
      gain_life t controller 7 ~reason:"Approach of the Second Sun";
      (match find_obj t source_id with
       | Some obj ->
         remove_from_zone t obj;
         Cr_object.reset_for_zone_change obj ~new_zone:Library ~new_timestamp:(next_ts t);
         let top6, rest = split_n p.library 6 in
         p.library <- top6 @ (obj.id :: rest)
       | None -> ());
      "Gained 7 life and put Approach of the Second Sun 7th from top")
  | Teferis_protection ->
    p.teferis_protection_active <- true;
    let phased = ref 0 in
    List.iter t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval id with
      | Some o, Some ev when (not o.phased_out) && Seat.equal ev.controller controller ->
        o.phased_out <- true;
        incr phased
      | _ -> ());
    sprintf "Teferi's Protection: phased out %d permanents; life can't change until next turn" !phased
  | Clever_concealment ->
    let phased = ref 0 in
    List.iter t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval id with
      | Some o, Some ev
        when (not o.phased_out)
             && Seat.equal ev.controller controller
             && not (Evaluated_characteristics.is_land ev) ->
        o.phased_out <- true;
        incr phased
      | _ -> ());
    sprintf "Phased out %d nonland permanents" !phased
  | Dawns_truce ->
    add_eot_effect
      t
      ~source_id:(Some source_id)
      ~source_controller:controller
      ~filter:(All_permanents_controlled_by controller)
      ~modification:(Add_keyword Hexproof);
    add_eot_effect
      t
      ~source_id:(Some source_id)
      ~source_controller:controller
      ~filter:(All_permanents_controlled_by controller)
      ~modification:(Add_keyword Indestructible);
    (match List.find (opponents_in_game t controller) ~f:(fun s -> (player t s).alive) with
     | Some opp -> draw_one t opp
     | None -> ());
    "Dawn's Truce: permanents gained hexproof and indestructible until EOT"
  | Toxic_deluge ->
    let x = Int.max 0 x_value in
    if x > 0
    then
      add_eot_effect
        t
        ~source_id:(Some source_id)
        ~source_controller:controller
        ~filter:All_creatures
        ~modification:(Modify_pt (-x, -x));
    sprintf "Toxic Deluge: all creatures get -%d/-%d until EOT" x x
  | Debt_to_the_deathless ->
    let drain = Int.max 0 x_value * 2 in
    let gained = ref 0 in
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      if (player t opp).alive
      then (
        let before = (player t opp).life in
        lose_life t opp drain ~reason:"Debt to the Deathless" ();
        gained := !gained + Int.max 0 (before - (player t opp).life)));
    gain_life t controller !gained ~reason:"Debt to the Deathless";
    sprintf "Debt to the Deathless (X=%d): drained %d total life" x_value !gained
  | Batwing_brume ->
    let spent =
      match find_obj t source_id with
      | Some o -> o.mana_spent_colors
      | None -> [ Card.Color.W ]
    in
    let did_w = List.mem spent Card.Color.W ~equal:Card.Color.equal in
    let did_b = List.mem spent Card.Color.B ~equal:Card.Color.equal in
    if did_w then t.combat.prevent_all_combat_damage <- true;
    if did_b
    then (
      let atk_count = List.length t.combat.attacks in
      if atk_count > 0
      then lose_life t t.active_seat atk_count ~reason:"Batwing Brume" ());
    "Batwing Brume resolved"
  | Chaos_warp ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some victim when Zone.equal victim.zone Battlefield ->
          let owner = victim.owner in
          ignore (move_object_to_zone t victim ~to_zone:Library () : Zone.t);
          let op = player t owner in
          op.library <- shuffle_ids t.rng op.library;
          (match op.library with
           | top_id :: _ ->
             let top = obj_exn t top_id in
             if Card.Oracle_card.is_permanent top.oracle
             then (
               remove_from_zone t top;
               !enter_battlefield_hook t top ~controller:owner ~aura_target:None ();
               sprintf "Chaos Warped %s into %s" victim.oracle.name top.oracle.name)
             else sprintf "Chaos Warped %s (revealed nonpermanent %s)" victim.oracle.name top.oracle.name
           | [] -> "Chaos Warped (empty library)")
        | _ -> "Target left battlefield")
     | _ -> "No target")
  | Gifts_ungiven ->
    let picks = List.take p.library 4 in
    let to_gy, to_hand = split_n picks 2 in
    List.iter to_gy ~f:(fun id -> ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard () : Zone.t));
    List.iter to_hand ~f:(fun id -> ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Hand () : Zone.t));
    p.library <- shuffle_ids t.rng p.library;
    "Gifts Ungiven: 2 to hand, 2 to graveyard"
  | Promise_of_loyalty ->
    List.iter (all_seats t) ~f:(fun s ->
      if (player t s).alive
      then (
        let creatures =
          List.filter t.battlefield ~f:(fun id ->
            match Map.find eval id with
            | Some ev -> Seat.equal ev.controller s && Evaluated_characteristics.is_creature ev
            | None -> false)
        in
        match creatures with
        | [] -> ()
        | keep_id :: rest ->
          Cr_object.add_counters (obj_exn t keep_id) Vow 1;
          List.iter rest ~f:(fun rid ->
            ignore (move_object_to_zone t (obj_exn t rid) ~to_zone:Graveyard () : Zone.t))));
    "Promise of Loyalty: each player kept 1 creature with vow counter"
  | Minds_aglow ->
    let x = Int.max 1 x_value in
    List.iter (all_seats t) ~f:(fun s ->
      if (player t s).alive then Fn.apply_n_times ~n:x (fun () -> draw_one t s) ());
    sprintf "Minds Aglow: each player drew %d" x
  | Starfall_invocation ->
    ignore
      (resolve_effect
         t
         ~controller
         ~source_id
         ~source_name
         ~target:None
         ~x_value:0
         ~trigger_amount:0
         ~affected_seat:None
         (Board_wipe_creatures { gain_life_per_destroyed = false; nonartifact_only = false; exile = false })
       : string);
    "Starfall Invocation destroyed all creatures"
  | Gray_merchant_drain ->
    let devotion =
      Map.fold eval ~init:0 ~f:(fun ~key:id ~data:ev acc ->
        if Seat.equal ev.controller controller
        then
          acc
          + List.count (obj_exn t id).oracle.mana_cost.colored ~f:(fun c ->
              Card.Color.equal c Card.Color.B)
        else acc)
    in
    let gained = ref 0 in
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      if (player t opp).alive
      then (
        let before = (player t opp).life in
        lose_life t opp devotion ~reason:"Gray Merchant of Asphodel" ();
        gained := !gained + Int.max 0 (before - (player t opp).life)));
    gain_life t controller !gained ~reason:"Gray Merchant of Asphodel";
    sprintf "Gray Merchant drained %d per opponent (devotion=%d)" devotion devotion
  | Grasp_of_fate_etb ->
    let exiled = ref 0 in
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      match
        List.find t.battlefield ~f:(fun id ->
          match Map.find eval id with
          | Some ev ->
            Seat.equal ev.controller opp
            && (not (Evaluated_characteristics.is_land ev))
            && not (Evaluated_characteristics.has_keyword ev Hexproof)
          | None -> false)
      with
      | Some tid ->
        let victim = obj_exn t tid in
        ignore (move_object_to_zone t victim ~to_zone:Exile () : Zone.t);
        victim.exiled_by <- Some source_id;
        incr exiled
      | None -> ());
    sprintf "Grasp of Fate exiled %d permanent(s)" !exiled
  | Wedding_ring_etb ->
    (match target with
     | Some (Player opp) when (player t opp).alive ->
       ignore
         (create_token
            t
            ~controller:opp
            { name = "Wedding Ring"
            ; types = [ Artifact ]
            ; subtypes = []
            ; colors = [ W ]
            ; power = None
            ; toughness = None
            ; keywords = []
            ; tapped = false
            ; dynamic_artifact_pt = false
            }
          : Cr_object.t);
       sprintf "%s created a Wedding Ring copy" (Seat.to_string opp)
     | _ -> "Wedding Ring resolved")
  | Golbez_end_step ->
    let art_count =
      Map.count eval ~f:(fun ev ->
        Seat.equal ev.controller controller && Evaluated_characteristics.is_artifact ev)
    in
    if art_count >= 4
    then (
      let returned_pow =
        match
          List.find p.graveyard ~f:(fun id -> Card.Oracle_card.is_creature (obj_exn t id).oracle)
        with
        | Some cid ->
          let cobj = obj_exn t cid in
          ignore (move_object_to_zone t cobj ~to_zone:Hand () : Zone.t);
          Option.value cobj.oracle.power ~default:0
        | None -> 0
      in
      if art_count >= 8 && returned_pow > 0
      then
        List.iter (opponents_in_game t controller) ~f:(fun opp ->
          lose_life t opp returned_pow ~reason:"Golbez, Crystal Collector" ());
      sprintf "Golbez end step (%d artifacts; returned power %d)" art_count returned_pow)
    else sprintf "Golbez end step (%d artifacts < 4)" art_count
  | Astarion_end_step ->
    (* Feed if an opponent lost life this turn, else Friends *)
    let max_opp =
      opponents_in_game t controller
      |> List.filter ~f:(fun s -> (player t s).alive && (player t s).life_lost_this_turn > 0)
      |> List.max_elt ~compare:(fun a b ->
           Int.compare (player t a).life_lost_this_turn (player t b).life_lost_this_turn)
    in
    (match max_opp with
     | Some opp ->
       let amt = (player t opp).life_lost_this_turn in
       lose_life t opp amt ~reason:"Astarion (Feed)" ();
       sprintf "Astarion Feed: %s lost %d life" (Seat.to_string opp) amt
     | None ->
       let gained = p.life_gained_this_turn in
       if gained > 0 then gain_life t controller gained ~reason:"Astarion (Friends)";
       sprintf "Astarion Friends: gained %d life" gained)
  | Black_market_connections ->
    if p.life > 4
    then (
      ignore (create_token t ~controller Dsl.Token_spec.treasure : Cr_object.t);
      lose_life t controller 1 ~reason:"Black Market Connections (Treasure)" ();
      draw_one t controller;
      lose_life t controller 2 ~reason:"Black Market Connections (Draw)" ();
      "Black Market Connections: Treasure + Draw (-3 life)")
    else (
      ignore (create_token t ~controller Dsl.Token_spec.treasure : Cr_object.t);
      lose_life t controller 1 ~reason:"Black Market Connections (Treasure)" ();
      "Black Market Connections: Treasure (-1 life)")
  | Descent_into_avernus_upkeep ->
    (match find_obj t source_id with
     | Some o ->
       Cr_object.add_counters o Descent 2;
       let x = Cr_object.counter_count o Descent in
       List.iter (all_seats t) ~f:(fun s ->
         if (player t s).alive
         then (
           Fn.apply_n_times ~n:x (fun () ->
             ignore (create_token t ~controller:s Dsl.Token_spec.treasure : Cr_object.t)) ();
           ignore
             (deal_damage
                t
                ~source_id:(Some source_id)
                ~source_controller:controller
                ~source_name:"Descent into Avernus"
                ~target:(Player s)
                ~amount:x
                ~is_combat:false
                ()
              : int)));
       sprintf "Descent into Avernus (X=%d): Treasures & damage to all" x
     | None -> "Source gone")
  | Zedruu_upkeep ->
    let x =
      Map.count eval ~f:(fun ev ->
        Seat.equal ev.owner controller && not (Seat.equal ev.controller controller))
    in
    if x > 0
    then (
      gain_life t controller x ~reason:"Zedruu the Greathearted";
      Fn.apply_n_times ~n:x (fun () -> draw_one t controller) ());
    sprintf "Zedruu upkeep: X=%d (gained %d life, drew %d)" x x x
  | Wound_reflection_end_step ->
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      let lost = (player t opp).life_lost_this_turn in
      if lost > 0 then lose_life t opp lost ~reason:"Wound Reflection" ());
    "Wound Reflection triggered"
  | Lunar_convocation_end_step ->
    if p.life_gained_this_turn > 0
    then (
      List.iter (opponents_in_game t controller) ~f:(fun opp ->
        lose_life t opp 1 ~reason:"Lunar Convocation" ());
      if p.life_lost_this_turn > 0
      then ignore (create_token t ~controller Dsl.Token_spec.bat_1_1_flying : Cr_object.t);
      "Lunar Convocation triggered")
    else "Lunar Convocation: no life gained"
  | Witch_of_the_moors_end_step ->
    if p.life_gained_this_turn > 0
    then (
      ignore
        (resolve_effect
           t
           ~controller
           ~source_id
           ~source_name
           ~target:None
           ~x_value:0
           ~trigger_amount:0
           ~affected_seat:None
           (Each_opp_sacrifices_creature { nontoken_only = false; token_only = false })
         : string);
      ignore
        (resolve_effect
           t
           ~controller
           ~source_id
           ~source_name
           ~target:None
           ~x_value:0
           ~trigger_amount:0
           ~affected_seat:None
           (Return_gy_card_to_hand Target_own_gy_creature)
         : string);
      "Witch of the Moors end step")
    else "Witch of the Moors: no life gained"
  | Haliya_end_step ->
    if p.life_gained_this_turn >= 3
    then (
      draw_one t controller;
      "Haliya drew a card")
    else "Haliya: <3 life gained"
  | Aetherflux_beam ->
    (match target with
     | Some tgt ->
       ignore
         (deal_damage
            t
            ~source_id:(Some source_id)
            ~source_controller:controller
            ~source_name:"Aetherflux Reservoir"
            ~target:tgt
            ~amount:50
            ~is_combat:false
            ()
          : int);
       "Aetherflux Reservoir dealt 50 damage!"
     | None -> "No target")
  | Bolas_citadel_drain ->
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      lose_life t opp 10 ~reason:"Bolas's Citadel" ());
    "Bolas's Citadel drained each opponent for 10"
  | Children_of_korlis_gain ->
    let amt = p.life_lost_this_turn in
    if amt > 0 then gain_life t controller amt ~reason:"Children of Korlis";
    sprintf "Children of Korlis gained %d life" amt
  | Tainted_sigil_gain ->
    let total =
      List.sum (module Int) (all_seats t) ~f:(fun s -> (player t s).life_lost_this_turn)
    in
    if total > 0 then gain_life t controller total ~reason:"Tainted Sigil";
    sprintf "Tainted Sigil gained %d life" total
  | Each_opp_sacrifices_creature { nontoken_only; token_only } ->
    let count = ref 0 in
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      match
        List.find t.battlefield ~f:(fun id ->
          match find_obj t id, Map.find eval id with
          | Some o, Some ev ->
            Seat.equal ev.controller opp
            && Evaluated_characteristics.is_creature ev
            && ((not nontoken_only) || not o.is_token)
            && ((not token_only) || o.is_token)
          | _ -> false)
      with
      | Some cid ->
        ignore (move_object_to_zone t (obj_exn t cid) ~to_zone:Graveyard () : Zone.t);
        incr count
      | None -> ());
    sprintf "%d creature(s) sacrificed" !count
  | Make_target_artifact_eot ->
    (match target with
     | Some (Permanent tid) ->
       add_eot_effect
         t
         ~source_id:(Some source_id)
         ~source_controller:controller
         ~filter:(Specific tid)
         ~modification:(Add_type Artifact);
       "Target became an artifact until EOT"
     | _ -> "No target")
  | Equip_self_to_target | Reconfigure_toggle ->
    (match find_obj t source_id, target with
     | Some eq, Some (Permanent tid) ->
       eq.attached_to <- Some tid;
       sprintf "Attached %s" eq.oracle.name
     | Some eq, None ->
       eq.attached_to <- None;
       sprintf "Unattached %s" eq.oracle.name
     | _ -> "No target")
  | Top_reorder -> "Sensei's Divining Top reordered top 3"
  | Top_draw_and_tuck ->
    draw_one t controller;
    (match find_obj t source_id with
     | Some o when Zone.equal o.zone Battlefield ->
       ignore (move_object_to_zone t o ~to_zone:Library ~to_top:true () : Zone.t)
     | _ -> ());
    "Drew a card and put Sensei's Divining Top on top of library"
  | Mystic_forge_exile_top ->
    (match p.library with
     | top_id :: _ ->
       ignore (move_object_to_zone t (obj_exn t top_id) ~to_zone:Exile () : Zone.t);
       "Mystic Forge exiled top card"
     | [] -> "Library empty")
  | Urza_spin ->
    p.library <- shuffle_ids t.rng p.library;
    (match p.library with
     | top_id :: _ ->
       let top = obj_exn t top_id in
       ignore (move_object_to_zone t top ~to_zone:Exile () : Zone.t);
       top.exiled_playable_by <- Some (controller, t.turn);
       sprintf "Urza exiled %s (playable this turn)" top.oracle.name
     | [] -> "Library empty")
  | Reckoner_bankbuster_draw ->
    draw_one t controller;
    (match find_obj t source_id with
     | Some o when Cr_object.counter_count o Charge = 0 ->
       ignore (create_token t ~controller Dsl.Token_spec.treasure : Cr_object.t);
       ignore (create_token t ~controller Dsl.Token_spec.pilot_1_1 : Cr_object.t);
       "Bankbuster drew a card + created Treasure & Pilot"
     | _ -> "Bankbuster drew a card")
  | Tezzeret_plus_two ->
    (match find_obj t source_id with
     | Some o -> Cr_object.add_counters o Loyalty 2
     | None -> ());
    let x =
      Map.fold eval ~init:0 ~f:(fun ~key:id ~data:ev acc ->
        let is_pw = (Dsl.lookup (obj_exn t id).oracle).is_planeswalker in
        if (not is_pw)
           && Seat.equal ev.controller controller
           && Evaluated_characteristics.is_artifact ev
        then acc + 1
        else acc)
    in
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      ignore
        (deal_damage
           t
           ~source_id:(Some source_id)
           ~source_controller:controller
           ~source_name:"Tezzeret, Master of the Bridge"
           ~target:(Player opp)
           ~amount:x
           ~is_combat:false
           ()
         : int));
    gain_life t controller x ~reason:"Tezzeret, Master of the Bridge";
    sprintf "Tezzeret +2: dealt %d to each opponent and gained %d life" x x
  | Pendant_of_prosperity_activate ->
    draw_one t controller;
    (match find_obj t source_id with
     | Some o when not (Seat.equal o.owner controller) -> draw_one t o.owner
     | _ -> ());
    "Pendant of Prosperity activated"
  | Kwain_activate ->
    List.iter (all_seats t) ~f:(fun s ->
      if (player t s).alive
      then (
        draw_one t s;
        gain_life t s 1 ~reason:"Kwain, Itinerant Meddler"));
    "Kwain: each player drew and gained 1 life"
  | Loran_activate ->
    draw_one t controller;
    (match target with
     | Some (Player opp) -> draw_one t opp
     | _ -> ());
    "Loran: you and opponent each drew a card"
  | Sokrates_activate ->
    (match target with
     | Some (Permanent tid) ->
       (match Map.find eval tid with
        | Some ev ->
          t.combat.sokrates_protected <- (tid, ev.controller) :: t.combat.sokrates_protected;
          "Sokratic Dialogue applied"
        | None -> "Target gone")
     | _ -> "No target")
  | Nelly_borca_attack ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some o ->
          o.suspected <- true;
          o.goaded_by <- Some controller;
          sprintf "Suspected and goaded %s" o.oracle.name
        | None -> "Target gone")
     | _ -> "No target")
  | Niv_mizzet_pay_life_draw ->
    if trigger_amount > 0 && p.life > trigger_amount + 4
    then (
      let n = Int.min 3 trigger_amount in
      lose_life t controller n ~reason:"Niv-Mizzet, Ghost Counsel" ~is_payment:true ();
      Fn.apply_n_times ~n (fun () -> draw_one t controller) ();
      sprintf "Paid %d life to draw %d" n n)
    else "Declined Niv-Mizzet trigger"
  | Emry_allow_cast_gy_artifact ->
    (match
       List.find p.graveyard ~f:(fun id ->
         List.mem (obj_exn t id).oracle.types Artifact ~equal:Card.Card_type.equal)
     with
     | Some aid ->
       p.emry_castable_artifact <- Some aid;
       sprintf "Emry enabled casting %s from graveyard" (obj_exn t aid).oracle.name
     | None -> "No artifact in graveyard")
  | Torrential_gearhulk_etb ->
    (match
       List.find p.graveyard ~f:(fun id ->
         List.mem (obj_exn t id).oracle.types Instant ~equal:Card.Card_type.equal)
     with
     | Some iid ->
       let inst = obj_exn t iid in
       inst.exile_instead_of_gy <- true;
       let def = Dsl.lookup inst.oracle in
       let tgt =
         enumerate_targets_for_spec t ~caster:controller ~is_instant:true def.spell_target
         |> List.hd
         |> Option.join
       in
       ignore
         (resolve_effect
            t
            ~controller
            ~source_id:iid
            ~source_name:inst.oracle.name
            ~target:tgt
            ~x_value:0
            ~trigger_amount:0
            ~affected_seat:None
            def.spell_effect
          : string);
       ignore (move_object_to_zone t inst ~to_zone:Graveyard () : Zone.t);
       sprintf "Torrential Gearhulk flashbacked %s" inst.oracle.name
     | None -> "No instant in graveyard")
  | Return_self_from_gy_to_hand ->
    (match find_obj t source_id with
     | Some o when Zone.equal o.zone Graveyard ->
       ignore (move_object_to_zone t o ~to_zone:Hand () : Zone.t);
       sprintf "Returned %s to hand" o.oracle.name
     | _ -> "Card not in graveyard")
  | Revival_revenge ->
    (* Revival: return creature MV <= 3 from GY to battlefield, or Revenge: double life / halve opp life *)
    let revived =
      List.find p.graveyard ~f:(fun id ->
        let o = (obj_exn t id).oracle in
        Card.Oracle_card.is_creature o && Card.Oracle_card.mana_value o <= 3)
    in
    (match revived with
     | Some cid ->
       let cobj = obj_exn t cid in
       remove_from_zone t cobj;
       !enter_battlefield_hook t cobj ~controller ~aura_target:None ();
       sprintf "Revival returned %s to battlefield" cobj.oracle.name
     | None ->
       gain_life t controller p.life ~reason:"Revenge";
       (match List.find (opponents_in_game t controller) ~f:(fun s -> (player t s).alive) with
        | Some opp ->
          let half = ((player t opp).life + 1) / 2 in
          lose_life t opp half ~reason:"Revenge" ()
        | None -> ());
       "Revenge doubled life and halved opponent's life")
  | Modal { modes; _ } ->
    (match modes with
     | (_, _, first_eff) :: _ ->
       resolve_effect t ~controller ~source_id ~source_name ~target ~x_value ~trigger_amount ~affected_seat first_eff
     | [] -> "Resolved")
;;

(* ========================================================================= *)
(*  Stack Resolution & Exquisite Blood + Sanguine Bond Loop Detection        *)
(* ========================================================================= *)

let check_exquisite_sanguine_shortcut t controller =
  if t.in_exquisite_sanguine_shortcut
  then ()
  else (
    let has_both =
      has_active_perm_named t ~controller "Exquisite Blood"
      && has_active_perm_named t ~controller "Sanguine Bond"
    in
    if not has_both
    then t.exquisite_sanguine_ticks <- 0
    else (
      t.exquisite_sanguine_ticks <- t.exquisite_sanguine_ticks + 1;
      (* After 2 full uninterrupted stack resolution cycles, shortcut the guaranteed lethal loop *)
      if t.exquisite_sanguine_ticks >= 4
      then (
        let unprotected_opps =
          List.filter (opponents_in_game t controller) ~f:(fun opp ->
            let op = player t opp in
            op.alive && op.life > 0 && not op.teferis_protection_active)
        in
        if not (List.is_empty unprotected_opps)
        then (
          t.in_exquisite_sanguine_shortcut <- true;
          Exn.protect
            ~f:(fun () ->
              List.iter unprotected_opps ~f:(fun opp ->
                let op = player t opp in
                let to_drain = op.life in
                if to_drain > 0
                then (
                  let before = op.life in
                  lose_life
                    t
                    opp
                    to_drain
                    ~reason:"Exquisite Blood + Sanguine Bond infinite drain loop"
                    ();
                  let actual_lost = Int.max 0 (before - op.life) in
                  if actual_lost > 0
                  then
                    gain_life
                      t
                      controller
                      actual_lost
                      ~reason:"Exquisite Blood + Sanguine Bond drain"));
              (* Remove only redundant self-looping Exquisite Blood / Sanguine Bond triggers
                 from [controller]; leave all unrelated triggers intact! *)
              t.pending_triggers
              <- List.filter t.pending_triggers ~f:(fun tr ->
                   not
                     (Seat.equal tr.controller controller
                      && (String.is_substring tr.label ~substring:"Exquisite Blood"
                          || String.is_substring tr.label ~substring:"Sanguine Bond"))))
            ~finally:(fun () ->
              t.in_exquisite_sanguine_shortcut <- false;
              t.exquisite_sanguine_ticks <- 0)))))
;;

let enter_battlefield_object
  t
  (obj : Cr_object.t)
  ~controller
  ~aura_target
  ?(force_tapped = false)
  ?override_etb
  ?override_types
  ()
  =
  let def = Dsl.lookup obj.oracle in
  let eval = evaluate_battlefield t in
  let etb_cond = Option.value override_etb ~default:def.land_etb in
  let eff_types = Option.value override_types ~default:obj.oracle.types in
  let base_tapped =
    if force_tapped
    then true
    else (
      match etb_cond with
      | Always_untapped -> false
      | Always_tapped -> true
      | Shock_pay_2_life ->
        if (player t controller).life > 6
        then (
          lose_life t controller 2 ~reason:(obj.oracle.name ^ " shock") ~is_payment:true ();
          false)
        else true
      | Bolt_pay_3_life ->
        if (player t controller).life > 7
        then (
          lose_life t controller 3 ~reason:(obj.oracle.name ^ " bolt") ~is_payment:true ();
          false)
        else true
      | Untapped_if_two_or_more_opponents ->
        List.count (opponents_in_game t controller) ~f:(fun s -> (player t s).alive) < 2
      | Untapped_if_two_or_more_other_lands ->
        Map.count eval ~f:(fun ev ->
          Seat.equal ev.controller controller && Evaluated_characteristics.is_land ev)
        < 2
      | Untapped_if_two_or_fewer_other_lands ->
        Map.count eval ~f:(fun ev ->
          Seat.equal ev.controller controller && Evaluated_characteristics.is_land ev)
        > 2
      | Untapped_if_controls_basic_type reqs ->
        not
          (Map.exists eval ~f:(fun ev ->
             Seat.equal ev.controller controller
             && List.exists reqs ~f:(fun blt ->
                  Evaluated_characteristics.has_basic_land_type ev blt)))
      | Untapped_if_two_or_more_basic_lands ->
        Map.count eval ~f:(fun ev ->
          Seat.equal ev.controller controller
          && List.exists ev.subtypes ~f:(function
               | Subtype.Basic _ -> true
               | _ -> false))
        < 2
      | Untapped_if_three_or_more_other_islands ->
        Map.count eval ~f:(fun ev ->
          Seat.equal ev.controller controller
          && Evaluated_characteristics.has_basic_land_type ev Island)
        < 3)
  in
  obj.zone <- Battlefield;
  obj.controller <- controller;
  obj.visibility <- Public;
  obj.timestamp <- next_ts t;
  obj.tapped <- base_tapped;
  obj.subtypes <- def.subtypes;
  obj.entered_this_turn <- true;
  let is_creature = List.mem eff_types Card.Card_type.Creature ~equal:Card.Card_type.equal in
  let is_artifact = List.mem eff_types Card.Card_type.Artifact ~equal:Card.Card_type.equal in
  let is_land = List.mem eff_types Card.Card_type.Land ~equal:Card.Card_type.equal in
  obj.summoning_sick
  <- is_creature
     && (not (List.mem obj.oracle.keywords Haste ~equal:Card.Keyword.equal))
     && not (List.mem def.extra_keywords Haste ~equal:Cr_keyword.equal);
  (* Attach Aura if applicable *)
  (match aura_target with
   | Some (Action.Target.Permanent tid) -> obj.attached_to <- Some tid
   | _ -> ());
  (* Apply CR 614–616 ETB replacement effects *)
  let rules = collect_replacement_rules t ~etb_obj_id:obj.id () in
  let etb_ev =
    Cr_replacement.Event_kind.Enters_battlefield
      { obj_id = obj.id
      ; controller
      ; types = eff_types
      ; tapped = obj.tapped
      ; extra_counters = []
      }
  in
  (match Cr_replacement.apply ~rules etb_ev with
   | Proceed { event = Enters_battlefield { tapped; controller = final_ctrl; extra_counters; _ }; _ } ->
     obj.tapped <- tapped;
     obj.controller <- final_ctrl;
     List.iter extra_counters ~f:(fun (k, n) -> Cr_object.add_counters obj k n)
   | _ -> ());
  t.battlefield <- obj.id :: t.battlefield;
  (* Fire ETB triggers *)
  if Option.is_none override_types
  then fire_triggers_for_event t ~event:On_etb_self ~only_source:obj.id ();
  if is_creature
  then (
    fire_triggers_for_event t ~event:On_etb_other_creature ();
    fire_triggers_for_event
      t
      ~event:On_etb_own_creature_or_artifact
      ~controller_filter:(fun c -> Seat.equal c obj.controller)
      ();
    fire_triggers_for_event
      t
      ~event:On_etb_opp_creature
      ~controller_filter:(fun c -> not (Seat.equal c obj.controller))
      ~affected_seat:(Some obj.controller)
      ());
  if is_artifact
  then (
    fire_triggers_for_event
      t
      ~event:On_etb_own_artifact
      ~controller_filter:(fun c -> Seat.equal c obj.controller)
      ();
    if not is_creature
    then
      fire_triggers_for_event
        t
        ~event:On_etb_own_creature_or_artifact
        ~controller_filter:(fun c -> Seat.equal c obj.controller)
        ());
  if is_land
  then
    fire_triggers_for_event
      t
      ~event:On_etb_opp_land
      ~controller_filter:(fun c -> not (Seat.equal c obj.controller))
      ~affected_seat:(Some obj.controller)
      ()
;;

let () = enter_battlefield_hook := enter_battlefield_object

let resolve_top_of_stack t =
  match t.stack with
  | [] -> ()
  | item :: rest ->
    t.stack <- rest;
    t.pending_target_choices
    <- List.filter t.pending_target_choices ~f:(fun (sid, _, _, _) ->
         not (Ids.Stack_item_id.equal sid item.stack_id));
    let summary =
      match item.kind with
      | Spell { obj_id; use_overload; x_value; mode_indices; is_copy } ->
        let obj = obj_exn t obj_id in
        let def = Dsl.lookup obj.oracle in
        if (not is_copy) && Card.Oracle_card.is_permanent obj.oracle
        then (
          enter_battlefield_object
            t
            obj
            ~controller:item.controller
            ~aura_target:(if Option.is_some def.aura_target then item.target else None)
            ();
          "Entered battlefield")
        else (
          let eff =
            if use_overload
            then (
              match def.overload with
              | Some (_, oe) -> oe
              | None -> def.spell_effect)
            else (
              match def.spell_effect, mode_indices with
              | Modal { modes; _ }, idxs when not (List.is_empty idxs) ->
                let chosen =
                  List.filter_map idxs ~f:(fun i ->
                    Option.map (List.nth modes i) ~f:(fun (_, _, e) -> e))
                in
                Dsl.Effect.Sequence chosen
              | _ -> def.spell_effect)
          in
          let msg =
            resolve_effect
              t
              ~controller:item.controller
              ~source_id:obj_id
              ~source_name:obj.oracle.name
              ~target:item.target
              ~x_value
              ~trigger_amount:0
              ~affected_seat:None
              eff
          in
          if (not is_copy) && Zone.equal obj.zone Stack
          then ignore (move_object_to_zone t obj ~to_zone:Graveyard () : Zone.t);
          msg)
      | Triggered { source_id; label; eff; trigger_amount; affected_seat; optional_payment } ->
        let payment_cost = function
          | Dsl.Trigger_payment.Affected_player_may_pay_to_prevent tax
          | Controller_may_pay_to_resolve tax -> Cr_mana_cost.make ~generic:tax []
          | Controller_may_pay_hybrid_to_resolve (c1, c2) -> Cr_mana_cost.make ~hybrid:[ c1, c2 ] []
        in
        (match optional_payment with
         | Some (Affected_player_may_pay_to_prevent tax as payment) ->
           (match affected_seat with
            | Some payer when (player t payer).alive ->
              let pp = player t payer in
              let can_pay =
                Option.is_some
                  (Cr_mana.solve_payment
                     ~pool:pp.mana_pool
                     ~sources:(untapped_mana_sources t payer)
                     ~cost:(payment_cost payment)
                     ())
              in
              if can_pay
              then (
                let prompt =
                  Action.Prompt_kind.Choose_options
                    { header =
                        sprintf
                          "%s (%s): Pay {%d} to prevent effect?"
                          label
                          (Seat.to_string item.controller)
                          tax
                    ; min_choices = 1
                    ; max_choices = 1
                    ; options =
                        [ sprintf "Decline (%s resolves)" label
                        ; sprintf "Pay {%d}" tax
                        ]
                    }
                in
                t.pending_prompt <- Some (payer, prompt);
                t.pending_continuation
                <- Some
                     (Trigger_payment_prompt
                        { controller = item.controller
                        ; payer
                        ; source_id
                        ; label
                        ; target = item.target
                        ; eff
                        ; trigger_amount
                        ; affected_seat
                        ; payment
                        });
                "Awaiting optional tax payment choice")
              else
                resolve_effect
                  t
                  ~controller:item.controller
                  ~source_id
                  ~source_name:label
                  ~target:item.target
                  ~x_value:0
                  ~trigger_amount
                  ~affected_seat
                  eff
            | _ ->
              resolve_effect
                t
                ~controller:item.controller
                ~source_id
                ~source_name:label
                ~target:item.target
                ~x_value:0
                ~trigger_amount
                ~affected_seat
                eff)
         | Some ((Controller_may_pay_to_resolve _ | Controller_may_pay_hybrid_to_resolve _) as payment) ->
           let cp = player t item.controller in
           let cost = payment_cost payment in
           let can_pay =
             Option.is_some
               (Cr_mana.solve_payment
                  ~pool:cp.mana_pool
                  ~sources:(untapped_mana_sources t item.controller)
                  ~cost
                  ())
           in
           if can_pay
           then (
             let cost_str = Cr_mana_cost.to_string cost in
             let prompt =
               Action.Prompt_kind.Choose_options
                 { header = sprintf "%s: Pay %s to resolve?" label cost_str
                 ; min_choices = 1
                 ; max_choices = 1
                 ; options = [ sprintf "Pay %s" cost_str; "Decline" ]
                 }
             in
             t.pending_prompt <- Some (item.controller, prompt);
             t.pending_continuation
             <- Some
                  (Trigger_payment_prompt
                     { controller = item.controller
                     ; payer = item.controller
                     ; source_id
                     ; label
                     ; target = item.target
                     ; eff
                     ; trigger_amount
                     ; affected_seat
                     ; payment
                     });
             sprintf "Awaiting optional %s payment choice" cost_str)
           else sprintf "%s declined (insufficient mana)" label
         | None ->
           let msg =
             resolve_effect
               t
               ~controller:item.controller
               ~source_id
               ~source_name:label
               ~target:item.target
               ~x_value:0
               ~trigger_amount
               ~affected_seat
               eff
           in
           if String.is_substring label ~substring:"Exquisite Blood"
              || String.is_substring label ~substring:"Sanguine Bond"
           then check_exquisite_sanguine_shortcut t item.controller;
           msg)
      | Activated { source_id; label; eff; x_value } ->
        resolve_effect
          t
          ~controller:item.controller
          ~source_id
          ~source_name:label
          ~target:item.target
          ~x_value
          ~trigger_amount:0
          ~affected_seat:None
          eff
    in
    ignore
      (emit
         t
         (Stack_resolved
            { stack_id = item.stack_id
            ; card_name = item.card_name
            ; controller = item.controller
            ; effect_summary = summary
            })
       : Ids.Event_seq.t);
    run_sbas_and_flush t;
    t.consecutive_passes <- 0;
    t.priority_seat
    <- (if (player t t.active_seat).alive
        then t.active_seat
        else Option.value (next_alive_seat t t.active_seat) ~default:t.active_seat)
;;

(* ========================================================================= *)
(*  Combat Rules (Attack Taxes, Menace, Flying, First Strike, Trample, etc.) *)
(* ========================================================================= *)

let attack_tax_against t ~defender ~num_attackers =
  if num_attackers <= 0
  then 0
  else (
    let eval = evaluate_battlefield t in
    let ench_count =
      Map.count eval ~f:(fun ev ->
        Seat.equal ev.controller defender && Evaluated_characteristics.is_enchantment ev)
    in
    let per_creature_tax =
      List.fold t.battlefield ~init:0 ~f:(fun acc id ->
        match find_obj t id, Map.find eval id with
        | Some o, Some ev
          when (not o.phased_out)
               && (not ev.abilities_removed)
               && Seat.equal ev.controller defender ->
          List.fold (Dsl.lookup o.oracle).statics ~init:acc ~f:(fun a -> function
            | Attack_tax_fixed n -> a + n
            | Attack_tax_per_enchantment -> a + ench_count
            | _ -> a)
        | _ -> acc)
    in
    per_creature_tax * num_attackers)
;;

let can_block ~(blocker : Cr_object.t) ~(blocker_ev : Evaluated_characteristics.t) ~(attacker_ev : Evaluated_characteristics.t) =
  (not blocker.tapped)
  && (not blocker.phased_out)
  && Evaluated_characteristics.is_creature blocker_ev
  && (not blocker_ev.cant_block)
  && (not (Evaluated_characteristics.has_keyword attacker_ev Cant_be_blocked))
  && ((not (Evaluated_characteristics.has_keyword attacker_ev Flying))
      || Evaluated_characteristics.has_keyword blocker_ev Flying
      || Evaluated_characteristics.has_keyword blocker_ev Reach)
;;

let has_first_strike_in_combat t =
  let eval = evaluate_battlefield t in
  let has_fs id =
    match find_obj t id, Map.find eval id with
    | Some o, Some ev when Zone.equal o.zone Battlefield && not o.phased_out ->
      Evaluated_characteristics.has_keyword ev First_strike
      || Evaluated_characteristics.has_keyword ev Double_strike
    | _ -> false
  in
  List.exists t.combat.attacks ~f:(fun a -> has_fs a.attacker)
  || List.exists t.combat.blocks ~f:(fun b -> has_fs b.blocker)
;;

let resolve_combat_damage_step t ~first_strike_only =
  if not (List.is_empty t.combat.attacks)
  then (
    let cmd_events = ref [] in
    let summaries = ref [] in
    let eval = evaluate_battlefield t in
    List.iter t.combat.attacks ~f:(fun { attacker; defender } ->
        match find_obj t attacker, Map.find eval attacker with
        | Some atk_obj, Some atk_ev when Zone.equal atk_obj.zone Battlefield && not atk_obj.phased_out ->
          let atk_fs =
            Evaluated_characteristics.has_keyword atk_ev First_strike
            || Evaluated_characteristics.has_keyword atk_ev Double_strike
          in
          let atk_reg =
            (not (Evaluated_characteristics.has_keyword atk_ev First_strike))
            || Evaluated_characteristics.has_keyword atk_ev Double_strike
          in
          let atk_deals = if first_strike_only then atk_fs else atk_reg in
          let blockers =
            List.filter_map t.combat.blocks ~f:(fun b ->
              if Ids.Card_instance_id.equal b.attacker attacker
              then (
                match find_obj t b.blocker, Map.find eval b.blocker with
                | Some bo, Some bev when Zone.equal bo.zone Battlefield && not bo.phased_out ->
                  Some (bo, bev)
                | _ -> None)
              else None)
          in
          let pow = Evaluated_characteristics.effective_power atk_ev in
          let atk_dt = Evaluated_characteristics.has_keyword atk_ev Deathtouch in
          let atk_ll = Evaluated_characteristics.has_keyword atk_ev Lifelink in
          let atk_trample = Evaluated_characteristics.has_keyword atk_ev Trample in
          let was_blocked = Set.mem t.combat.blocked_attackers attacker in
          if (not was_blocked) && List.is_empty blockers
          then (
            if atk_deals && pow > 0 && (player t defender).alive
            then (
              let dealt =
                deal_damage
                  t
                  ~source_id:(Some attacker)
                  ~source_controller:atk_ev.controller
                  ~source_name:(sprintf "combat (%s)" atk_ev.name)
                  ~target:(Player defender)
                  ~amount:pow
                  ~is_combat:true
                  ~deathtouch:atk_dt
                  ~lifelink:atk_ll
                  ~is_commander:atk_obj.is_commander
                  ~commander_owner:atk_obj.owner
                  ()
              in
              if dealt > 0
              then (
                if atk_obj.is_commander
                then cmd_events := (atk_obj.owner, defender, dealt) :: !cmd_events;
                summaries
                := sprintf "%s dealt %d to %s" atk_ev.name dealt (Seat.to_string defender)
                   :: !summaries)))
          else (
            (* Blocked combat (CR 506.4d: stays blocked even if all blockers left battlefield;
               CR 510.1c: without trample, ALL remaining combat damage is assigned to the last blocker!) *)
            if atk_deals && pow > 0
            then (
              let remaining = ref pow in
              let num_blockers = List.length blockers in
              List.iteri blockers ~f:(fun idx (blk_obj, blk_ev) ->
                if !remaining > 0
                then (
                  let is_last = idx = num_blockers - 1 in
                  let lethal =
                    if atk_dt
                    then 1
                    else
                      Int.max
                        0
                        (Evaluated_characteristics.effective_toughness blk_ev - blk_obj.damage_marked)
                  in
                  let assign =
                    if is_last && not atk_trample
                    then !remaining
                    else Int.min !remaining lethal
                  in
                  if assign > 0
                  then (
                    ignore
                      (deal_damage
                         t
                         ~source_id:(Some attacker)
                         ~source_controller:atk_ev.controller
                         ~source_name:atk_ev.name
                         ~target:(Permanent blk_obj.id)
                         ~amount:assign
                         ~is_combat:true
                         ~deathtouch:atk_dt
                         ~lifelink:atk_ll
                         ()
                       : int);
                    remaining := !remaining - assign)));
              if !remaining > 0 && atk_trample && (player t defender).alive
              then (
                let dealt =
                  deal_damage
                    t
                    ~source_id:(Some attacker)
                    ~source_controller:atk_ev.controller
                    ~source_name:(sprintf "trample (%s)" atk_ev.name)
                    ~target:(Player defender)
                    ~amount:!remaining
                    ~is_combat:true
                    ~deathtouch:atk_dt
                    ~lifelink:atk_ll
                    ~is_commander:atk_obj.is_commander
                    ~commander_owner:atk_obj.owner
                    ()
                in
                if dealt > 0
                then (
                  if atk_obj.is_commander
                  then cmd_events := (atk_obj.owner, defender, dealt) :: !cmd_events;
                  summaries
                  := sprintf "%s trampled %d to %s" atk_ev.name dealt (Seat.to_string defender)
                     :: !summaries)));
            (* Blockers deal combat damage back *)
            List.iter blockers ~f:(fun (blk_obj, blk_ev) ->
              let blk_fs =
                Evaluated_characteristics.has_keyword blk_ev First_strike
                || Evaluated_characteristics.has_keyword blk_ev Double_strike
              in
              let blk_reg =
                (not (Evaluated_characteristics.has_keyword blk_ev First_strike))
                || Evaluated_characteristics.has_keyword blk_ev Double_strike
              in
              let blk_deals = if first_strike_only then blk_fs else blk_reg in
              let bpow = Evaluated_characteristics.effective_power blk_ev in
              if blk_deals && bpow > 0
              then
                ignore
                  (deal_damage
                     t
                     ~source_id:(Some blk_obj.id)
                     ~source_controller:blk_ev.controller
                     ~source_name:blk_ev.name
                     ~target:(Permanent attacker)
                     ~amount:bpow
                     ~is_combat:true
                     ~deathtouch:(Evaluated_characteristics.has_keyword blk_ev Deathtouch)
                     ~lifelink:(Evaluated_characteristics.has_keyword blk_ev Lifelink)
                     ()
                   : int)))
        | _ -> ());
    run_sbas_and_flush t;
    let summary =
      if List.is_empty !summaries
      then
        if first_strike_only then "First-strike combat resolved" else "Blocked combat resolved"
      else String.concat ~sep:"; " (List.rev !summaries)
    in
    ignore
      (emit t (Combat_damage_dealt { summary; commander_damage = !cmd_events })
       : Ids.Event_seq.t));
  if first_strike_only
  then t.combat.damage_stage <- In_first_strike_priority
  else t.combat.damage_stage <- In_regular_priority
;;

let empty_combat () =
  { attackers_declared = false
  ; attacks = []
  ; defenders_to_block = []
  ; blockers_declared = false
  ; blocks = []
  ; blocked_attackers = Ids.Card_instance_id.Set.empty
  ; damage_stage = Pending_first_strike
  ; prevent_all_combat_damage = false
  ; sokrates_protected = []
  }
;;

(* ========================================================================= *)
(*  Phase & Turn Progression                                                 *)
(* ========================================================================= *)

let empty_all_pools_between_steps t =
  Array.iter t.players ~f:(fun p -> Mana_pool.empty_between_steps p.mana_pool)
;;

let advance_phase t =
  empty_all_pools_between_steps t;
  (* CR 510.4: After first-strike combat damage priority round ends, stay in Combat_damage
     and transition to Pending_regular for the regular combat damage step and its priority round! *)
  if Phase.equal t.phase Combat_damage
     && equal_combat_damage_stage t.combat.damage_stage In_first_strike_priority
  then (
    t.combat.damage_stage <- Pending_regular;
    t.consecutive_passes <- 0;
    t.priority_seat
    <- (if (player t t.active_seat).alive
        then t.active_seat
        else Option.value (next_alive_seat t t.active_seat) ~default:t.active_seat))
  else (
  match Phase.next t.phase with
  | Some next_p ->
    t.phase <- next_p;
    t.consecutive_passes <- 0;
    t.priority_seat
    <- (if (player t t.active_seat).alive
        then t.active_seat
        else Option.value (next_alive_seat t t.active_seat) ~default:t.active_seat);
    ignore
      (emit t (Phase_changed { turn = t.turn; active = t.active_seat; phase = next_p })
       : Ids.Event_seq.t);
    (* Step-entry triggers *)
    (match next_p with
     | Upkeep ->
       (* Arcane Denial delayed draws *)
       List.iter (all_seats t) ~f:(fun s ->
         let sp = player t s in
         if sp.arcane_denial_next_upkeep_draws > 0
         then (
           let n = sp.arcane_denial_next_upkeep_draws in
           sp.arcane_denial_next_upkeep_draws <- 0;
           Fn.apply_n_times ~n (fun () -> draw_one t s) ()));
       fire_triggers_for_event
         t
         ~event:On_your_upkeep
         ~controller_filter:(fun c -> Seat.equal c t.active_seat)
         ();
       fire_triggers_for_event t ~event:On_each_upkeep ();
       run_sbas_and_flush t
     | Precombat_main ->
       fire_triggers_for_event
         t
         ~event:On_your_first_main
         ~controller_filter:(fun c -> Seat.equal c t.active_seat)
         ();
       run_sbas_and_flush t
     | Begin_combat ->
       fire_triggers_for_event
         t
         ~event:On_your_begin_combat
         ~controller_filter:(fun c -> Seat.equal c t.active_seat)
         ();
       run_sbas_and_flush t
     | End_step ->
       fire_triggers_for_event
         t
         ~event:On_your_end_step
         ~controller_filter:(fun c -> Seat.equal c t.active_seat)
         ();
       fire_triggers_for_event t ~event:On_each_end_step ();
       run_sbas_and_flush t
     | _ -> ())
  | None ->
    (* End of Cleanup -> clear EOT effects, damage, discard to max hand size, advance turn *)
    Array.iter t.players ~f:(fun p ->
      Mana_pool.empty_end_of_turn p.mana_pool;
      p.cards_drawn_this_turn <- 0;
      p.spells_cast_this_turn <- 0;
      p.life_gained_this_turn <- 0;
      p.life_lost_this_turn <- 0;
      p.noncombat_damage_dealt_to_opps_this_turn <- 0;
      p.emry_castable_artifact <- None);
    t.total_spells_cast_this_turn <- 0;
    t.active_effects
    <- List.filter t.active_effects ~f:(fun eff ->
         not (Duration.equal eff.duration Until_end_of_turn));
    Hashtbl.iter t.objects ~f:(fun o ->
      o.damage_marked <- 0;
      o.deathtouch_damage_marked <- false;
      o.entered_this_turn <- false;
      o.triggered_this_turn <- 0;
      o.activated_this_turn <- 0;
      o.dealt_damage_this_turn <- false;
      o.cant_be_blocked_this_turn <- false;
      o.cant_block_this_turn <- false);
    (* Max hand size check for active player *)
    let act = t.active_seat in
    let act_p = player t act in
    let no_max =
      act_p.no_max_hand_size_forever
      || has_active_static t ~controller:act (function
           | No_max_hand_size -> true
           | _ -> false)
      || has_active_perm_named t "Folio of Fancies"
    in
    let max_hand =
      if no_max
      then Int.max_value
      else if has_active_static t ~controller:act (function
                | Max_hand_size_twenty -> true
                | _ -> false)
      then 20
      else 7
    in
    while List.length act_p.hand > max_hand do
      match List.rev act_p.hand with
      | [] -> ()
      | dropped_id :: _ ->
        ignore (move_object_to_zone t (obj_exn t dropped_id) ~to_zone:Graveyard () : Zone.t)
    done;
    (match next_alive_seat t act with
     | None -> ignore (check_game_over t : Event.Game_outcome.t option)
     | Some next_seat ->
       if Seat.to_int next_seat <= Seat.to_int act then t.turn <- t.turn + 1;
       t.active_seat <- next_seat;
       t.priority_seat <- next_seat;
       t.phase <- Untap;
       t.consecutive_passes <- 0;
       t.lands_played_this_turn <- 0;
       t.draw_step_done <- false;
       t.turn_talk_done <- false;
       t.combat_talk_done <- false;
       t.combat <- empty_combat ();
       if t.turn > t.max_turns
       then (
         let surviving_seats =
           List.map (alive_seats t) ~f:(fun s -> s, (player t s).life)
         in
         let outcome =
           Event.Game_outcome.Draw_turn_limit { max_turns = t.max_turns; surviving_seats }
         in
         t.outcome <- Some outcome;
         ignore (emit t (Game_ended { outcome }) : Ids.Event_seq.t))
       else
         ignore
           (emit t (Turn_started { turn = t.turn; active = next_seat }) : Ids.Event_seq.t)))
;;

let perform_untap_step t =
  let act = t.active_seat in
  let act_p = player t act in
  act_p.standing_yield <- None;
  act_p.teferis_protection_active <- false;
  t.active_effects
  <- List.filter t.active_effects ~f:(fun eff ->
       not
         (Duration.equal eff.duration Until_controllers_next_turn
          && Seat.equal eff.source_controller act));
  (* CR 502.1: Phased-out permanents controlled by active player phase in BEFORE untap!
     CR 701.38a: Goad effects created by [act] expire at the start of [act]'s next turn! *)
  List.iter t.battlefield ~f:(fun id ->
    let o = obj_exn t id in
    if o.phased_out && Seat.equal o.controller act then o.phased_out <- false;
    if Option.equal Seat.equal o.goaded_by (Some act) then o.goaded_by <- None);
  let eval = evaluate_battlefield t in
  let rules = collect_replacement_rules t () in
  let seats_with_unwinding =
    List.filter (all_seats t) ~f:(fun s ->
      (not (Seat.equal s act))
      && has_active_static t ~controller:s (function
           | Unwinding_clock -> true
           | _ -> false))
  in
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev when not obj.phased_out ->
      let should_untap =
        Seat.equal ev.controller act
        || (Evaluated_characteristics.is_artifact ev
            && List.mem seats_with_unwinding ev.controller ~equal:Seat.equal)
        || ((not (Seat.equal ev.controller act))
            && List.mem (Dsl.lookup obj.oracle).statics Victory_chimes_untap ~equal:Dsl.Static_def.equal)
      in
      if Seat.equal ev.controller act then obj.summoning_sick <- false;
      if should_untap && obj.tapped
      then (
        let untap_ev =
          Cr_replacement.Event_kind.Untap_permanent
            { obj_id = id
            ; controller = ev.controller
            ; is_untap_step = true
            ; stun_counters = Cr_object.counter_count obj Stun
            }
        in
        match Cr_replacement.apply ~rules untap_ev with
        | Prevented { side_effects; _ } ->
          List.iter side_effects ~f:(function
            | Remove_stun_counter oid ->
              ignore (Cr_object.remove_counters (obj_exn t oid) Stun 1 : int)
            | _ -> ())
        | Proceed _ ->
          obj.tapped <- false;
          fire_triggers_for_event t ~event:On_self_untaps ~only_source:id ())
    | _ -> ())
;;

(* ========================================================================= *)
(*  Advance Loop, Priority Compression & Tier Classification                 *)
(* ========================================================================= *)

let is_high_leverage_card (oracle : Card.Oracle_card.t) ~from_command_zone =
  from_command_zone
  || Card.Oracle_card.mana_value oracle >= 5
  ||
  match oracle.effect_spec with
  | Board_wipe_creatures | Pump_all_own_creatures _ -> true
  | _ -> false
;;

let classify_tier t seat choices =
  let p = player t seat in
  let stack_high = List.length t.stack >= 2 in
  let low_life = p.life <= 14 in
  let has_high =
    List.exists choices ~f:(function
      | Action.Legal_choice.Cast_spell { from_command_zone; effective_mana_value; _ } ->
        from_command_zone || effective_mana_value >= 5
      | _ -> false)
  in
  if stack_high || low_life || has_high
  then Rpc_protocol.Decision_tier.Tier_2_strategic
  else Rpc_protocol.Decision_tier.Tier_1_routine
;;

let standing_yield_allows_pass t seat =
  match (player t seat).standing_yield with
  | None -> false
  | Some Until_my_turn -> not (Seat.equal seat t.active_seat)
  | Some Until_combat ->
    (not (Seat.equal seat t.active_seat))
    &&
    (match t.phase with
     | Begin_combat | Declare_attackers | Declare_blockers | Combat_damage -> false
     | _ -> true)
  | Some Wake_on_high_leverage -> List.is_empty t.stack
;;

let state_progress_hash t =
  let life_sum =
    Array.fold t.players ~init:0 ~f:(fun acc p ->
      (acc * 131) + p.life + (List.length p.hand * 7) + (List.length p.graveyard * 3))
  in
  let bf_hash =
    List.fold t.battlefield ~init:17 ~f:(fun acc id ->
      let o = obj_exn t id in
      (acc * 37) + Ids.Card_instance_id.to_int id + if o.tapped then 1 else 0)
  in
  Hashtbl.hash
    ( t.turn
    , Seat.to_int t.active_seat
    , Seat.to_int t.priority_seat
    , Phase.to_string t.phase
    , List.length t.stack
    , life_sum
    , bf_hash )
;;

let rec advance t : Engine_intf.Step_result.t =
  run_sbas_and_flush t;
  match check_game_over t with
  | Some outcome -> Finished outcome
  | None ->
    (match t.pending_talk with
     | Some (trigger, seats) ->
       t.pending_talk <- None;
       let alive = List.filter seats ~f:(fun s -> (player t s).alive) in
       if List.is_empty alive
       then advance t
       else (
         t.talk_windows_opened <- t.talk_windows_opened + 1;
         Needs_talk { trigger; seats_to_ask = alive })
     | None ->
       (match t.pending_prompt with
        | Some (seat, prompt) ->
          let tier =
            match prompt with
            | Priority choices -> classify_tier t seat choices
            | Declare_attackers _ | Declare_blockers _ | Choose_options _ -> Tier_2_strategic
          in
          Needs_decision { seat; tier; prompt }
        | None ->
          (* Dequeue any pending trigger target selection before giving priority *)
          (match t.pending_target_choices with
           | (stack_id, ctrl, label, cands) :: rest_tc ->
             t.pending_target_choices <- rest_tc;
             let still_on_stack =
               List.exists t.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id stack_id)
             in
             if (not still_on_stack) || not (player t ctrl).alive
             then advance t
             else (
               let describe_target = function
                 | Action.Target.Player s -> Seat.to_string s
                 | Permanent pid ->
                   (match find_obj t pid with
                    | Some o -> sprintf "%s (#%d)" o.oracle.name (Ids.Card_instance_id.to_int pid)
                    | None -> sprintf "Permanent #%d" (Ids.Card_instance_id.to_int pid))
                 | Stack_item sid -> sprintf "Stack #%d" (Ids.Stack_item_id.to_int sid)
               in
               let prompt =
                 Action.Prompt_kind.Choose_options
                   { header = sprintf "Choose target for %s" label
                   ; min_choices = 1
                   ; max_choices = 1
                   ; options = List.map cands ~f:describe_target
                   }
               in
               t.pending_prompt <- Some (ctrl, prompt);
               t.pending_continuation <- Some (Choose_trigger_target { stack_id; candidates = cands });
               t.decisions_requested <- t.decisions_requested + 1;
               t.tier_2_decisions <- t.tier_2_decisions + 1;
               Needs_decision { seat = ctrl; tier = Tier_2_strategic; prompt })
           | [] ->
             let h = state_progress_hash t in
             let count = Hashtbl.find t.state_hash_counts h |> Option.value ~default:0 in
             if count >= 48
             then (
               let outcome = Event.Game_outcome.Draw_loop_detected { state_hash = h } in
               t.outcome <- Some outcome;
               ignore (emit t (Game_ended { outcome }) : Ids.Event_seq.t);
               Finished outcome)
             else (
               Hashtbl.set t.state_hash_counts ~key:h ~data:(count + 1);
               match t.phase with
            | Untap ->
              perform_untap_step t;
              advance_phase t;
              advance t
            | Draw when not t.draw_step_done ->
              t.draw_step_done <- true;
              (* CR 103.8a & 103.8c: In a 2-player game, the starting player skips
                 their first draw step; in 3+ player multiplayer games, they draw. *)
              let skip_first_turn_draw =
                t.turn = 1
                && List.length t.seats = 2
                && Option.equal Seat.equal (List.hd t.seats) (Some t.active_seat)
              in
              if not skip_first_turn_draw then draw_one t t.active_seat;
              fire_triggers_for_event
                t
                ~event:On_each_draw_step
                ~default_target:(Some (Action.Target.Player t.active_seat))
                ();
              run_sbas_and_flush t;
              (match check_game_over t with
               | Some o -> Finished o
               | None ->
                 if List.is_empty t.stack
                    && not (Array.exists t.players ~f:(fun p -> p.alive && p.hold_priority))
                 then (
                   advance_phase t;
                   advance t)
                 else run_priority_step t)
            | Precombat_main
              when t.enable_talk && t.turn >= 3 && t.turn mod 2 = 1 && not t.turn_talk_done ->
              t.turn_talk_done <- true;
              t.pending_talk <- Some (Start_of_turn { active = t.active_seat }, [ t.active_seat ]);
              advance t
            | Declare_attackers when not t.combat.attackers_declared ->
              let eval = evaluate_battlefield t in
              let eligible =
                List.filter_map t.battlefield ~f:(fun id ->
                  match find_obj t id, Map.find eval id with
                  | Some o, Some ev
                    when (not o.phased_out)
                         && Seat.equal ev.controller t.active_seat
                         && Evaluated_characteristics.is_creature ev
                         && (not o.tapped)
                         && ((not o.summoning_sick)
                             || Evaluated_characteristics.has_keyword ev Haste)
                         && not (Evaluated_characteristics.has_keyword ev Defender) -> Some id
                  | _ -> None)
              in
              let defenders =
                List.filter (opponents_in_game t t.active_seat) ~f:(fun s -> (player t s).alive)
              in
              if List.is_empty eligible || List.is_empty defenders
              then (
                t.combat.attackers_declared <- true;
                t.combat.blockers_declared <- true;
                t.combat.damage_stage <- In_regular_priority;
                (* CR 508.8: If no creatures are declared as attackers, skip Declare_blockers & Combat_damage *)
                t.phase <- End_combat;
                t.consecutive_passes <- 0;
                t.priority_seat <- t.active_seat;
                ignore
                  (emit t (Phase_changed { turn = t.turn; active = t.active_seat; phase = End_combat })
                   : Ids.Event_seq.t);
                advance t)
              else (
                let total_power =
                  List.sum (module Int) eligible ~f:(fun id ->
                    Map.find eval id
                    |> Option.value_map ~default:0 ~f:Evaluated_characteristics.effective_power)
                in
                if t.enable_talk && (not t.combat_talk_done) && total_power >= 4
                then (
                  t.combat_talk_done <- true;
                  t.pending_talk
                  <- Some
                       ( Attack_bargaining { attacker = t.active_seat }
                       , apnap_order_in_game t ~active:t.active_seat );
                  advance t)
                else (
                  let prompt =
                    Action.Prompt_kind.Declare_attackers
                      { eligible_attackers = eligible; legal_defenders = defenders }
                  in
                  t.pending_prompt <- Some (t.active_seat, prompt);
                  t.attack_rejects_on_prompt <- 0;
                  t.decisions_requested <- t.decisions_requested + 1;
                  t.tier_2_decisions <- t.tier_2_decisions + 1;
                  Needs_decision { seat = t.active_seat; tier = Tier_2_strategic; prompt }))
            | Declare_blockers when not t.combat.blockers_declared ->
              (match t.combat.defenders_to_block with
               | [] ->
                 (* CR 509.2–509.4: All defenders finished declaring blockers -> priority round before Combat_damage! *)
                 t.combat.blockers_declared <- true;
                 t.consecutive_passes <- 0;
                 t.priority_seat <- t.active_seat;
                 run_sbas_and_flush t;
                 run_priority_step t
               | def_seat :: rest ->
                 let eval = evaluate_battlefield t in
                 let incoming =
                   List.filter_map t.combat.attacks ~f:(fun a ->
                     if Seat.equal a.defender def_seat then Some a.attacker else None)
                 in
                 let incoming_evs = List.filter_map incoming ~f:(Map.find eval) in
                 let eligible_blockers =
                   List.filter_map t.battlefield ~f:(fun id ->
                     match find_obj t id, Map.find eval id with
                     | Some blk, Some bev
                       when Seat.equal bev.controller def_seat
                            && List.exists incoming_evs ~f:(fun aev ->
                                 can_block ~blocker:blk ~blocker_ev:bev ~attacker_ev:aev) -> Some id
                     | _ -> None)
                 in
                 t.combat.defenders_to_block <- rest;
                 if List.is_empty eligible_blockers || not (player t def_seat).alive
                 then advance t
                 else (
                   let prompt =
                     Action.Prompt_kind.Declare_blockers
                       { incoming_attackers = incoming; eligible_blockers }
                   in
                   t.pending_prompt <- Some (def_seat, prompt);
                   t.decisions_requested <- t.decisions_requested + 1;
                   t.tier_2_decisions <- t.tier_2_decisions + 1;
                   Needs_decision { seat = def_seat; tier = Tier_2_strategic; prompt }))
            | Combat_damage
              when equal_combat_damage_stage t.combat.damage_stage Pending_first_strike
                   || equal_combat_damage_stage t.combat.damage_stage Pending_regular ->
              if equal_combat_damage_stage t.combat.damage_stage Pending_first_strike
                 && has_first_strike_in_combat t
              then resolve_combat_damage_step t ~first_strike_only:true
              else resolve_combat_damage_step t ~first_strike_only:false;
              (match check_game_over t with
               | Some o -> Finished o
               | None ->
                 (* CR 510.3–510.4: Priority round after each Combat_damage step (both first-strike
                    and regular damage steps) for triggers & instants! *)
                 t.consecutive_passes <- 0;
                 t.priority_seat
                 <- (if (player t t.active_seat).alive
                     then t.active_seat
                     else Option.value (next_alive_seat t t.active_seat) ~default:t.active_seat);
                 run_priority_step t)
            | Cleanup ->
              advance_phase t;
              advance t
            | _ -> run_priority_step t))))

and run_priority_step t =
  let seat = t.priority_seat in
  if not (player t seat).alive
  then (
    t.priority_seat <- Option.value (next_alive_seat t seat) ~default:t.active_seat;
    advance t)
  else (
    t.raw_priority_checks <- t.raw_priority_checks + 1;
    let pairs = legal_priority_choices_with_internal t seat in
    let choices = List.map pairs ~f:fst in
    let internals = List.map pairs ~f:snd in
    let auto_pass_reason =
      if (player t seat).hold_priority
      then None
      else if List.length choices <= 1
      then Some "no_legal_non_pass_actions"
      else if standing_yield_allows_pass t seat
      then Some "standing_yield_policy"
      else None
    in
    match auto_pass_reason with
    | Some reason ->
      t.auto_passes_compressed <- t.auto_passes_compressed + 1;
      ignore
        (emit t (Auto_pass_compressed { seat; phase = t.phase; reason }) : Ids.Event_seq.t);
      t.consecutive_passes <- t.consecutive_passes + 1;
      let alive_count = List.length (alive_seats t) in
      if t.consecutive_passes >= alive_count
      then
        if not (List.is_empty t.stack)
        then resolve_top_of_stack t
        else advance_phase t
      else t.priority_seat <- Option.value (next_alive_seat t seat) ~default:t.active_seat;
      advance t
    | None ->
      let tier = classify_tier t seat choices in
      let prompt = Action.Prompt_kind.Priority choices in
      t.pending_prompt <- Some (seat, prompt);
      t.pending_internal_choices <- internals;
      t.decisions_requested <- t.decisions_requested + 1;
      (match tier with
       | Tier_1_routine -> t.tier_1_decisions <- t.tier_1_decisions + 1
       | Tier_2_strategic -> t.tier_2_decisions <- t.tier_2_decisions + 1);
      Needs_decision { seat; tier; prompt })
;;

(* ========================================================================= *)
(*  Action Execution (`apply_action`)                                        *)
(* ========================================================================= *)

let reject t seat reason =
  t.illegal_actions_rejected <- t.illegal_actions_rejected + 1;
  ignore (emit t (Illegal_action_rejected { seat; reason }) : Ids.Event_seq.t);
  Error reason
;;

let fire_spell_cast_triggers t ~caster (obj : Cr_object.t) =
  let p = player t caster in
  let eval = evaluate_battlefield t in
  p.spells_cast_this_turn <- p.spells_cast_this_turn + 1;
  t.total_spells_cast_this_turn <- t.total_spells_cast_this_turn + 1;
  if String.equal obj.oracle.name "Approach of the Second Sun"
  then p.approaches_cast_this_game <- p.approaches_cast_this_game + 1;
  let is_creature = Card.Oracle_card.is_creature obj.oracle in
  let is_inst_or_sorc =
    List.mem obj.oracle.types Instant ~equal:Card.Card_type.equal
    || List.mem obj.oracle.types Sorcery ~equal:Card.Card_type.equal
  in
  let is_artifact = List.mem obj.oracle.types Artifact ~equal:Card.Card_type.equal in
  let is_black = List.mem obj.oracle.mana_cost.colored Card.Color.B ~equal:Card.Color.equal in
  fire_triggers_for_event
    t
    ~event:On_you_cast_any_spell
    ~controller_filter:(fun c -> Seat.equal c caster)
    ();
  fire_triggers_for_event
    t
    ~event:On_any_player_casts_spell
    ~affected_seat:(Some caster)
    ();
  (* CR 702.101a: Extort — whenever you cast a spell, each permanent you control with Extort triggers *)
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some o, Some ev
      when (not o.phased_out)
           && (not ev.abilities_removed)
           && Seat.equal ev.controller caster
           && Evaluated_characteristics.has_keyword ev Extort ->
      queue_trigger
        t
        ~source_id:id
        ~source_name:ev.name
        ~controller:caster
        ~label:(ev.name ^ " Extort")
        ~optional_payment:(Some (Controller_may_pay_hybrid_to_resolve (W, B)))
        (Drain_each_opponent 1)
    | _ -> ());
  if not is_creature
  then (
    fire_triggers_for_event
      t
      ~event:On_you_cast_noncreature
      ~controller_filter:(fun c -> Seat.equal c caster)
      ();
    fire_triggers_for_event
      t
      ~event:On_opp_casts_noncreature
      ~controller_filter:(fun c -> not (Seat.equal c caster))
      ~affected_seat:(Some caster)
      ();
    (* Prowess creatures controlled by caster *)
    List.iter t.battlefield ~f:(fun id ->
      match Map.find eval id with
      | Some ev
        when Seat.equal ev.controller caster
             && Evaluated_characteristics.has_keyword ev Prowess ->
        queue_trigger
          t
          ~source_id:id
          ~source_name:ev.name
          ~controller:caster
          ~label:(ev.name ^ " Prowess")
          ~target:(Some (Permanent id))
          (Pump_target_eot (1, 1))
      | _ -> ()));
  if is_inst_or_sorc
  then
    fire_triggers_for_event
      t
      ~event:On_you_cast_instant_or_sorcery
      ~controller_filter:(fun c -> Seat.equal c caster)
      ();
  if is_artifact
  then
    fire_triggers_for_event
      t
      ~event:On_you_cast_artifact
      ~controller_filter:(fun c -> Seat.equal c caster)
      ();
  if is_black
  then
    fire_triggers_for_event
      t
      ~event:On_you_cast_black_spell
      ~controller_filter:(fun c -> Seat.equal c caster)
      ();
  if p.spells_cast_this_turn = 2
  then (
    fire_triggers_for_event t ~event:On_any_player_casts_second_spell ();
    fire_triggers_for_event
      t
      ~event:On_opp_casts_second_spell
      ~controller_filter:(fun c -> not (Seat.equal c caster))
      ())
;;

let check_ward_trigger t ~caster ~target ~stack_id =
  match target with
  | Some (Action.Target.Permanent tid) ->
    let eval = evaluate_battlefield t in
    (match Map.find eval tid with
     | Some ev when not (Seat.equal ev.controller caster) ->
       List.iter ev.keywords ~f:(function
         | Ward n ->
           queue_trigger
             t
             ~source_id:tid
             ~source_name:ev.name
             ~controller:ev.controller
             ~label:(sprintf "%s Ward {%d}" ev.name n)
             ~target:(Some (Stack_item stack_id))
             (Counter_target_spell { unless_pay = Some n; give_tokens = None; arcane_denial = false })
         | _ -> ())
     | _ -> ())
  | _ -> ()
;;

let finish_cast_spell
  t
  ~seat
  ~(obj : Cr_object.t)
  ~from_zone
  ~target
  ~use_overload
  ~use_flashback
  ~use_retrace
  ~pay_with_citadel_life
  ~free_commander
  ~leave_open
  ~chosen_x
  =
  let p = player t seat in
  let from_cz = Zone.equal from_zone Command in
  let def = Dsl.lookup obj.oracle in
  let cost, cmd_life =
    effective_spell_cost
      t
      seat
      obj
      ~from_command_zone:from_cz
      ~use_overload
      ~use_flashback
      ~free_commander
  in
  let extra_life =
    cmd_life + Option.value def.additional_life_or_discard ~default:0
  in
  let payment_res =
    if pay_with_citadel_life
    then (
      let mv = Cr_mana_cost.mana_value cost in
      if p.life > mv + extra_life
      then Ok (`Citadel (mv + extra_life))
      else Error "Not enough life for Bolas's Citadel")
    else (
      match solve_spell_payment t seat obj ~cost ~extra_life ~x:chosen_x ~leave_open with
      | Some plan -> Ok (`Mana (plan, extra_life))
      | None -> Error "Cannot pay mana cost while satisfying leave_open constraint")
  in
  match payment_res with
  | Error err -> reject t seat err
  | Ok payment ->
    p.standing_yield <- None;
    t.pending_prompt <- None;
    t.pending_internal_choices <- [];
    (match payment with
     | `Citadel life_cost ->
       lose_life t seat life_cost ~reason:"Bolas's Citadel cast" ~is_payment:true ();
       obj.mana_spent_colors <- [];
       obj.mana_spent_total <- 0
     | `Mana (plan, add_life) ->
       execute_payment_plan t seat plan;
       if add_life > 0
       then
         lose_life
           t
           seat
           add_life
           ~reason:(obj.oracle.name ^ " additional cost")
           ~is_payment:true
           ();
       obj.mana_spent_colors <- plan.colors_spent;
       obj.mana_spent_total <- plan.total_mana_spent);
    if use_retrace
    then (
      match List.find p.hand ~f:(fun hid -> Card.Oracle_card.is_land (obj_exn t hid).oracle) with
      | Some lid -> ignore (move_object_to_zone t (obj_exn t lid) ~to_zone:Graveyard () : Zone.t)
      | None -> ());
    if use_flashback then obj.exile_instead_of_gy <- true;
    if from_cz then p.commander_casts <- p.commander_casts + 1;
    obj.cast_from_hand <- Zone.equal from_zone Hand;
    remove_from_zone t obj;
    obj.zone <- Stack;
    obj.visibility <- Public;
    obj.controller <- seat;
    obj.timestamp <- next_ts t;
    let stack_id = t.next_stack_id in
    t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
    let item : stack_item =
      { stack_id
      ; controller = seat
      ; card_name = obj.oracle.name
      ; oracle_text = obj.oracle.oracle_text
      ; source_card_id = obj.id
      ; target
      ; kind =
          Spell
            { obj_id = obj.id
            ; use_overload
            ; x_value = chosen_x
            ; mode_indices = []
            ; is_copy = false
            }
      }
    in
    t.stack <- item :: t.stack;
    (* Storm copies! *)
    if List.mem def.extra_keywords Storm ~equal:Cr_keyword.equal
       && t.total_spells_cast_this_turn > 0
    then
      Fn.apply_n_times ~n:t.total_spells_cast_this_turn (fun () ->
        let copy_id = t.next_stack_id in
        t.next_stack_id <- Ids.Stack_item_id.succ copy_id;
        t.stack
        <- { item with
             stack_id = copy_id
           ; card_name = obj.oracle.name ^ " (Storm copy)"
           ; kind =
               Spell
                 { obj_id = obj.id
                 ; use_overload
                 ; x_value = chosen_x
                 ; mode_indices = []
                 ; is_copy = true
                 }
           }
           :: t.stack) ();
    t.consecutive_passes <- 0;
    ignore
      (emit
         t
         (Spell_cast
            { seat
            ; stack_id
            ; card_name = obj.oracle.name
            ; from_command_zone = from_cz
            ; target
            })
       : Ids.Event_seq.t);
    (* Player-chosen X life for Toxic Deluge *)
    if def.additional_pay_x_life
    then (
      let max_safe = Int.min 20 (Int.max 0 (p.life - 1)) in
      let eval = evaluate_battlefield t in
      let max_tough =
        Map.fold eval ~init:0 ~f:(fun ~key:_ ~data:ev acc ->
          if Evaluated_characteristics.is_creature ev
          then Int.max acc (Evaluated_characteristics.effective_toughness ev)
          else acc)
      in
      let default_x =
        if max_safe <= 0
        then 0
        else Int.max 1 (Int.min max_safe (if max_tough > 0 then max_tough else 3))
      in
      let all_xs = List.init (max_safe + 1) ~f:Fn.id in
      let x_options =
        default_x :: List.filter all_xs ~f:(fun v -> v <> default_x)
      in
      let prompt =
        Action.Prompt_kind.Choose_options
          { header = sprintf "%s: Choose X life to pay" obj.oracle.name
          ; min_choices = 1
          ; max_choices = 1
          ; options = List.map x_options ~f:(fun x -> sprintf "Pay %d life (X=%d)" x x)
          }
      in
      t.pending_prompt <- Some (seat, prompt);
      t.pending_continuation <- Some (Choose_toxic_deluge_x { stack_id; x_options }))
    else (
      (* Modal spell choice sub-prompt *)
      match def.spell_effect with
      | Modal { header; min_choices; max_choices; modes } when not use_overload ->
        let prompt =
          Action.Prompt_kind.Choose_options
            { header
            ; min_choices
            ; max_choices
            ; options = List.map modes ~f:(fun (lbl, _, _) -> lbl)
            }
        in
        t.pending_prompt <- Some (seat, prompt);
        t.pending_continuation <- Some (Modal_spell_cast { stack_id; modes })
      | _ -> ());
    fire_spell_cast_triggers t ~caster:seat obj;
    check_ward_trigger t ~caster:seat ~target ~stack_id;
    run_sbas_and_flush t;
    if t.enable_talk && is_high_leverage_card obj.oracle ~from_command_zone:from_cz
    then
      t.pending_talk
      <- Some
           ( High_leverage_stack { caster = seat; spell_name = obj.oracle.name }
           , opponents_in_game t seat );
    Ok ()
;;

let finish_activate_ability t ~seat ~(obj : Cr_object.t) ~ability_index ~target ~chosen_x =
  let def = Dsl.lookup obj.oracle in
  match List.nth def.activated ability_index with
  | None -> reject t seat "Invalid ability index"
  | Some ab ->
    let p = player t seat in
    let sources =
      if ab.cost.tap_self
      then
        List.filter (untapped_mana_sources t seat) ~f:(fun s ->
          not (Ids.Card_instance_id.equal s.source_id obj.id))
      else untapped_mana_sources t seat
    in
    let life_cost =
      ab.cost.pay_life
      + if ab.cost.pay_commander_colors_life then List.length p.commander_colors else 0
    in
    (match
       Cr_mana.solve_payment
         ~pool:p.mana_pool
         ~sources
         ~cost:ab.cost.mana
         ~x:chosen_x
         ~life_available:(p.life - life_cost)
         ()
     with
     | None -> reject t seat "Cannot pay mana cost for activated ability"
     | Some plan ->
       p.standing_yield <- None;
       t.pending_prompt <- None;
       t.pending_internal_choices <- [];
       execute_payment_plan t seat plan;
       if ab.cost.tap_self then obj.tapped <- true;
       if life_cost > 0
       then
         lose_life
           t
           seat
           life_cost
           ~reason:(obj.oracle.name ^ " activation")
           ~is_payment:true
           ();
       (match ab.cost.remove_counters with
        | Some (ck, n) -> ignore (Cr_object.remove_counters obj ck n : int)
        | None -> ());
       if ab.cost.discard_card
       then (
         match List.rev p.hand with
         | did :: _ -> ignore (move_object_to_zone t (obj_exn t did) ~to_zone:Graveyard () : Zone.t)
         | [] -> ());
       if ab.cost.exile_gy_cards > 0
       then
         List.iter (List.take p.graveyard ab.cost.exile_gy_cards) ~f:(fun gid ->
           ignore (move_object_to_zone t (obj_exn t gid) ~to_zone:Exile () : Zone.t));
       if ab.cost.sacrifice_artifacts > 0
       then (
         let eval = evaluate_battlefield t in
         let arts =
           List.filter t.battlefield ~f:(fun id ->
             match Map.find eval id with
             | Some ev -> Seat.equal ev.controller seat && Evaluated_characteristics.is_artifact ev
             | None -> false)
           |> Fn.flip List.take ab.cost.sacrifice_artifacts
         in
         List.iter arts ~f:(fun aid ->
           ignore (move_object_to_zone t (obj_exn t aid) ~to_zone:Graveyard () : Zone.t)));
       if ab.cost.sacrifice_nonlands > 0
       then (
         let eval = evaluate_battlefield t in
         let nls =
           List.filter t.battlefield ~f:(fun id ->
             match Map.find eval id with
             | Some ev ->
               Seat.equal ev.controller seat
               && not (Evaluated_characteristics.is_land ev)
             | None -> false)
           |> Fn.flip List.take ab.cost.sacrifice_nonlands
         in
         List.iter nls ~f:(fun nid ->
           ignore (move_object_to_zone t (obj_exn t nid) ~to_zone:Graveyard () : Zone.t)));
       (match ab.cost.sacrifice_token_named with
        | Some tname ->
          let eval = evaluate_battlefield t in
          (match
             List.find t.battlefield ~f:(fun tid ->
               match find_obj t tid, Map.find eval tid with
               | Some to_, Some tev ->
                 to_.is_token && Seat.equal tev.controller seat && String.equal tev.name tname
               | _ -> false)
           with
           | Some tid -> ignore (move_object_to_zone t (obj_exn t tid) ~to_zone:Graveyard () : Zone.t)
           | None -> ())
        | None -> ());
       if ab.cost.sacrifice_self
       then ignore (move_object_to_zone t obj ~to_zone:Graveyard () : Zone.t);
       obj.activated_this_turn <- obj.activated_this_turn + 1;
       let stack_id = t.next_stack_id in
       t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
       let item : stack_item =
         { stack_id
         ; controller = seat
         ; card_name = sprintf "%s (%s)" obj.oracle.name ab.label
         ; oracle_text = ab.label
         ; source_card_id = obj.id
         ; target
         ; kind = Activated { source_id = obj.id; label = ab.label; eff = ab.eff; x_value = chosen_x }
         }
       in
       t.stack <- item :: t.stack;
       t.consecutive_passes <- 0;
       check_ward_trigger t ~caster:seat ~target ~stack_id;
       run_sbas_and_flush t;
       Ok ())
;;

let apply_action t seat (action : Action.t) =
  match t.pending_prompt with
  | None -> reject t seat "No pending decision expected by engine"
  | Some (expected_seat, prompt) ->
    if not (Seat.equal seat expected_seat)
    then
      reject
        t
        seat
        (sprintf
           "Out-of-turn action: expected %s, got %s"
           (Seat.to_string expected_seat)
           (Seat.to_string seat))
    else (
      match prompt, action with
      | Priority _, Pass { standing_yield } ->
        t.pending_prompt <- None;
        t.pending_internal_choices <- [];
        let p = player t seat in
        p.standing_yield <- standing_yield;
        if Option.is_some standing_yield then p.hold_priority <- false;
        t.consecutive_passes <- t.consecutive_passes + 1;
        let alive_count = List.length (alive_seats t) in
        if t.consecutive_passes >= alive_count
        then
          if not (List.is_empty t.stack)
          then resolve_top_of_stack t
          else advance_phase t
        else t.priority_seat <- Option.value (next_alive_seat t seat) ~default:t.active_seat;
        Ok ()
      | Priority _, Choose_legal_index { index; mana_constraint } ->
        (match List.nth t.pending_internal_choices index with
         | None ->
           reject
             t
             seat
             (sprintf
                "Choice index %d out of range (0..%d)"
                index
                (List.length t.pending_internal_choices - 1))
         | Some Int_pass ->
           t.pending_prompt <- None;
           t.pending_internal_choices <- [];
           t.consecutive_passes <- t.consecutive_passes + 1;
           let alive_count = List.length (alive_seats t) in
           if t.consecutive_passes >= alive_count
           then
             if not (List.is_empty t.stack)
             then resolve_top_of_stack t
             else advance_phase t
           else t.priority_seat <- Option.value (next_alive_seat t seat) ~default:t.active_seat;
           Ok ()
         | Some (Int_play_land { obj_id; from_zone = _; mdfc_land }) ->
           (match find_obj t obj_id with
            | None -> reject t seat "Land object no longer exists"
            | Some obj ->
              (player t seat).standing_yield <- None;
              t.pending_prompt <- None;
              t.pending_internal_choices <- [];
              remove_from_zone t obj;
              (match mdfc_land with
               | None ->
                 enter_battlefield_object t obj ~controller:seat ~aura_target:None ()
               | Some mdfc ->
                 (* Play back face as a land through full ETB pipeline (replacements + landfall triggers) *)
                 let land_oracle : Card.Oracle_card.t =
                   { obj.oracle with
                     name = mdfc.name
                   ; mana_cost = Card.Mana_cost.zero
                   ; types = [ Land ]
                   ; power = None
                   ; toughness = None
                   ; effect_spec = Basic_or_dual_land mdfc.colors
                   }
                 in
                 obj.copy_of <- Some land_oracle;
                 t.active_effects
                 <- { id = next_eff_id t
                    ; source_id = Some obj.id
                    ; source_controller = seat
                    ; timestamp = next_ts t
                    ; duration = While_source_on_battlefield
                    ; filter = Specific obj.id
                    ; modification = Copy_oracle land_oracle
                    ; from_static_ability = false
                    }
                    :: t.active_effects;
                 enter_battlefield_object
                   t
                   obj
                   ~controller:seat
                   ~aura_target:None
                   ~override_etb:mdfc.etb
                   ~override_types:[ Land ]
                   ());
              t.lands_played_this_turn <- t.lands_played_this_turn + 1;
              t.consecutive_passes <- 0;
              ignore
                (emit t (Land_played { seat; card_id = obj_id; card_name = obj.oracle.name })
                 : Ids.Event_seq.t);
              run_sbas_and_flush t;
              Ok ())
         | Some
             (Int_cast_spell
                { obj_id
                ; from_zone
                ; target
                ; use_overload
                ; use_flashback
                ; use_retrace
                ; pay_with_citadel_life
                ; free_commander
                ; x_value
                }) ->
           (match find_obj t obj_id with
            | None -> reject t seat "Spell object not found"
            | Some obj ->
              let from_cz = Zone.equal from_zone Command in
              let def = Dsl.lookup obj.oracle in
              let cost, cmd_life =
                effective_spell_cost
                  t
                  seat
                  obj
                  ~from_command_zone:from_cz
                  ~use_overload
                  ~use_flashback
                  ~free_commander
              in
              let leave_open =
                Option.value_map mana_constraint ~default:[] ~f:(fun m -> m.leave_open)
              in
              let extra_life =
                cmd_life + Option.value def.additional_life_or_discard ~default:0
              in
              if cost.x_count > 0 && not pay_with_citadel_life && x_value >= 2
              then (
                let payable_xs =
                  List.range ~start:`inclusive ~stop:`inclusive 1 x_value
                  |> List.rev
                  |> List.filter ~f:(fun xv ->
                       Option.is_some
                         (solve_spell_payment t seat obj ~cost ~extra_life ~x:xv ~leave_open))
                in
                match payable_xs with
                | [] -> reject t seat "Cannot pay mana cost while satisfying leave_open constraint"
                | [ single_x ] ->
                  finish_cast_spell
                    t
                    ~seat
                    ~obj
                    ~from_zone
                    ~target
                    ~use_overload
                    ~use_flashback
                    ~use_retrace
                    ~pay_with_citadel_life
                    ~free_commander
                    ~leave_open
                    ~chosen_x:single_x
                | x_options ->
                  t.pending_internal_choices <- [];
                  let prompt =
                    Action.Prompt_kind.Choose_options
                      { header = sprintf "%s: Choose value for X" obj.oracle.name
                      ; min_choices = 1
                      ; max_choices = 1
                      ; options = List.map x_options ~f:(fun x -> sprintf "X = %d" x)
                      }
                  in
                  t.pending_prompt <- Some (seat, prompt);
                  t.pending_continuation
                  <- Some
                       (Choose_x_spell_cast
                          { obj_id
                          ; from_zone
                          ; target
                          ; use_overload
                          ; use_flashback
                          ; use_retrace
                          ; free_commander
                          ; leave_open
                          ; x_options
                          });
                  Ok ())
              else
                finish_cast_spell
                  t
                  ~seat
                  ~obj
                  ~from_zone
                  ~target
                  ~use_overload
                  ~use_flashback
                  ~use_retrace
                  ~pay_with_citadel_life
                  ~free_commander
                  ~leave_open
                  ~chosen_x:(if pay_with_citadel_life then 0 else x_value))
         | Some (Int_activate_ability { obj_id; ability_index; target; x_value }) ->
           (match find_obj t obj_id with
            | None -> reject t seat "Ability source no longer exists"
            | Some obj ->
              let def = Dsl.lookup obj.oracle in
              (match List.nth def.activated ability_index with
               | None -> reject t seat "Invalid ability index"
               | Some ab ->
                 if ab.cost.mana.x_count > 0 && x_value >= 2
                 then (
                   let p = player t seat in
                   let sources =
                     if ab.cost.tap_self
                     then
                       List.filter (untapped_mana_sources t seat) ~f:(fun s ->
                         not (Ids.Card_instance_id.equal s.source_id obj_id))
                     else untapped_mana_sources t seat
                   in
                   let life_cost =
                     ab.cost.pay_life
                     + if ab.cost.pay_commander_colors_life then List.length p.commander_colors else 0
                   in
                   let payable_xs =
                     List.range ~start:`inclusive ~stop:`inclusive 1 x_value
                     |> List.rev
                     |> List.filter ~f:(fun xv ->
                          Option.is_some
                            (Cr_mana.solve_payment
                               ~pool:p.mana_pool
                               ~sources
                               ~cost:ab.cost.mana
                               ~x:xv
                               ~life_available:(p.life - life_cost)
                               ()))
                   in
                   match payable_xs with
                   | [] -> reject t seat "Cannot pay mana cost for activated ability"
                   | [ single_x ] ->
                     finish_activate_ability t ~seat ~obj ~ability_index ~target ~chosen_x:single_x
                   | x_options ->
                     t.pending_internal_choices <- [];
                     let prompt =
                       Action.Prompt_kind.Choose_options
                         { header = sprintf "%s (%s): Choose value for X" obj.oracle.name ab.label
                         ; min_choices = 1
                         ; max_choices = 1
                         ; options = List.map x_options ~f:(fun x -> sprintf "X = %d" x)
                         }
                     in
                     t.pending_prompt <- Some (seat, prompt);
                     t.pending_continuation
                     <- Some
                          (Choose_x_ability_activate
                             { obj_id; ability_index; target; x_options });
                     Ok ())
                 else
                   finish_activate_ability t ~seat ~obj ~ability_index ~target ~chosen_x:x_value))
         | Some (Int_cycle { obj_id }) ->
           (match find_obj t obj_id with
            | None -> reject t seat "Card to cycle no longer exists"
            | Some obj ->
              let def = Dsl.lookup obj.oracle in
              let cost = Option.value def.cycling ~default:(Cr_mana_cost.make ~generic:3 []) in
              (match
                 Cr_mana.solve_payment
                   ~pool:(player t seat).mana_pool
                   ~sources:(untapped_mana_sources t seat)
                   ~cost
                   ()
               with
               | None -> reject t seat "Cannot pay cycling cost"
               | Some plan ->
                 (player t seat).standing_yield <- None;
                 t.pending_prompt <- None;
                 t.pending_internal_choices <- [];
                 execute_payment_plan t seat plan;
                 ignore (move_object_to_zone t obj ~to_zone:Graveyard () : Zone.t);
                 let stack_id = t.next_stack_id in
                 t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
                 t.stack
                 <- { stack_id
                    ; controller = seat
                    ; card_name = obj.oracle.name ^ " (Cycling)"
                    ; oracle_text = "Draw a card"
                    ; source_card_id = obj_id
                    ; target = None
                    ; kind = Activated { source_id = obj_id; label = "Cycling"; eff = Draw 1; x_value = 0 }
                    }
                    :: t.stack;
                 t.consecutive_passes <- 0;
                 Ok ()))
         | Some (Int_channel { obj_id; target }) ->
           (match find_obj t obj_id with
            | None -> reject t seat "Card to channel no longer exists"
            | Some obj ->
              let def = Dsl.lookup obj.oracle in
              (match def.channel with
               | None -> reject t seat "Card has no channel ability"
               | Some (ch_cost, _, ch_eff) ->
                 let effective_ch_cost =
                   if String.equal obj.oracle.name "Otawara, Soaring City"
                   then (
                     let eval = evaluate_battlefield t in
                     let leg_creatures =
                       Map.count eval ~f:(fun ev ->
                         Seat.equal ev.controller seat
                         && ev.is_legendary
                         && Evaluated_characteristics.is_creature ev)
                     in
                     Cr_mana_cost.reduce_generic ch_cost leg_creatures)
                   else ch_cost
                 in
                 (match
                    Cr_mana.solve_payment
                      ~pool:(player t seat).mana_pool
                      ~sources:(untapped_mana_sources t seat)
                      ~cost:effective_ch_cost
                      ()
                  with
                  | None -> reject t seat "Cannot pay channel cost"
                  | Some plan ->
                    (player t seat).standing_yield <- None;
                    t.pending_prompt <- None;
                    t.pending_internal_choices <- [];
                    execute_payment_plan t seat plan;
                    ignore (move_object_to_zone t obj ~to_zone:Graveyard () : Zone.t);
                    let stack_id = t.next_stack_id in
                    t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
                    t.stack
                    <- { stack_id
                       ; controller = seat
                       ; card_name = obj.oracle.name ^ " (Channel)"
                       ; oracle_text = "Channel"
                       ; source_card_id = obj_id
                       ; target
                       ; kind = Activated { source_id = obj_id; label = "Channel"; eff = ch_eff; x_value = 0 }
                       }
                       :: t.stack;
                    t.consecutive_passes <- 0;
                    Ok ()))))
      | Declare_attackers { eligible_attackers; legal_defenders }, Declare_attackers raw_attacks ->
        let eval = evaluate_battlefield t in
        (* CR 701.38b: Goaded creatures must attack if able (without being forced to pay
           mana taxes per CR 508.1d), and must attack a player other than their goader if able.
           If Match_runner's safe_fallback_action sends [] after 3 rejections, auto-populate
           mandatory goaded attacks so external runners cannot soft-lock. *)
        let free_defenders_for ~(attacker_ev : Evaluated_characteristics.t) =
          List.filter legal_defenders ~f:(fun d ->
            (not (List.mem attacker_ev.cant_attack_seats d ~equal:Seat.equal))
            && attack_tax_against t ~defender:d ~num_attackers:1 = 0)
        in
        let attacks =
          if List.is_empty raw_attacks && t.attack_rejects_on_prompt >= 3
          then
            List.filter_map eligible_attackers ~f:(fun aid ->
              match find_obj t aid, Map.find eval aid with
              | Some o, Some ev ->
                (match o.goaded_by with
                 | None -> None
                 | Some goader ->
                   let free_defs = free_defenders_for ~attacker_ev:ev in
                   let non_goaders =
                     List.filter free_defs ~f:(fun d -> not (Seat.equal d goader))
                   in
                   let chosen_def =
                     match non_goaders, free_defs with
                     | d :: _, _ -> Some d
                     | [], d :: _ -> Some d
                     | [], [] -> None
                   in
                   Option.map chosen_def ~f:(fun defender ->
                     ({ attacker = aid; defender } : Action.Attack_assignment.t)))
              | _ -> None)
          else raw_attacks
        in
        let seen = Ids.Card_instance_id.Hash_set.create () in
        let invalid =
          List.find_map attacks ~f:(fun { attacker; defender } ->
            if Hash_set.mem seen attacker
            then Some "Duplicate attacker declared"
            else if not (List.mem eligible_attackers attacker ~equal:Ids.Card_instance_id.equal)
            then Some "Declared attacker is not eligible"
            else if not (List.mem legal_defenders defender ~equal:Seat.equal)
            then Some "Declared defender is not an alive opponent"
            else (
              match Map.find eval attacker with
              | Some ev when List.mem ev.cant_attack_seats defender ~equal:Seat.equal ->
                Some "Creature cannot attack that player (vow counter)"
              | _ ->
                Hash_set.add seen attacker;
                None))
        in
        let goad_err =
          if Option.is_some invalid
          then invalid
          else
            List.find_map eligible_attackers ~f:(fun aid ->
              match find_obj t aid, Map.find eval aid with
              | Some o, Some ev ->
                (match o.goaded_by with
                 | None -> None
                 | Some goader ->
                   let free_defs = free_defenders_for ~attacker_ev:ev in
                   if List.is_empty free_defs
                   then None
                   else (
                     let non_goaders =
                       List.filter free_defs ~f:(fun d -> not (Seat.equal d goader))
                     in
                     match
                       List.find attacks ~f:(fun a -> Ids.Card_instance_id.equal a.attacker aid)
                     with
                     | None -> Some (sprintf "Goaded creature %s must attack if able" ev.name)
                     | Some { defender; _ } ->
                       if Seat.equal defender goader && not (List.is_empty non_goaders)
                       then
                         Some
                           (sprintf
                              "Goaded creature %s must attack a player other than %s if able"
                              ev.name
                              (Seat.to_string goader))
                       else None))
              | _ -> None)
        in
        (match goad_err with
         | Some err ->
           t.attack_rejects_on_prompt <- t.attack_rejects_on_prompt + 1;
           reject t seat err
         | None ->
           (* Compute & enforce Propaganda / Ghostly Prison / Sphere of Safety attack taxes *)
           let total_attack_tax =
             List.sum (module Int) (all_seats t) ~f:(fun def_seat ->
               let n = List.count attacks ~f:(fun a -> Seat.equal a.defender def_seat) in
               attack_tax_against t ~defender:def_seat ~num_attackers:n)
           in
           let tax_payment =
             if total_attack_tax = 0
             then Some None
             else
               Cr_mana.solve_payment
                 ~pool:(player t seat).mana_pool
                 ~sources:(untapped_mana_sources t seat)
                 ~cost:(Cr_mana_cost.make ~generic:total_attack_tax [])
                 ()
               |> Option.map ~f:Option.some
           in
           (match tax_payment with
            | None ->
              t.attack_rejects_on_prompt <- t.attack_rejects_on_prompt + 1;
              reject
                t
                seat
                (sprintf
                   "Cannot pay attack tax ({%d}) required by Propaganda/Ghostly Prison/Sphere of Safety"
                   total_attack_tax)
            | Some maybe_plan ->
              t.attack_rejects_on_prompt <- 0;
              Option.iter maybe_plan ~f:(execute_payment_plan t seat);
              t.pending_prompt <- None;
              t.combat.attackers_declared <- true;
              t.combat.attacks <- attacks;
              List.iter attacks ~f:(fun { attacker; _ } ->
                match find_obj t attacker, Map.find eval attacker with
                | Some o, Some ev ->
                  if not (Evaluated_characteristics.has_keyword ev Vigilance)
                  then o.tapped <- true;
                  fire_triggers_for_event t ~event:On_self_attacks ~only_source:attacker ();
                  (* Twenty-Toed Toad win condition *)
                  if String.equal ev.name "Twenty-Toed Toad"
                     && (Cr_object.counter_count o Plus_one >= 20
                         || List.length (player t seat).hand >= 20)
                  then (
                    let outcome = Event.Game_outcome.Winner seat in
                    t.outcome <- Some outcome;
                    ignore (emit t (Game_ended { outcome }) : Ids.Event_seq.t))
                | _ -> ());
              if List.length attacks >= 2
              then
                fire_triggers_for_event
                  t
                  ~event:On_you_attack_with_two_or_more
                  ~controller_filter:(fun c -> Seat.equal c seat)
                  ();
              List.iter (all_seats t) ~f:(fun def_seat ->
                let n = List.count attacks ~f:(fun a -> Seat.equal a.defender def_seat) in
                if n >= 2
                then
                  fire_triggers_for_event
                    t
                    ~event:On_opp_attacks_you_with_two_or_more
                    ~controller_filter:(fun c -> Seat.equal c def_seat)
                    ());
              let attacked_defenders =
                apnap_order_in_game t ~active:t.active_seat
                |> List.filter ~f:(fun s ->
                     List.exists attacks ~f:(fun a -> Seat.equal a.defender s))
              in
              t.combat.defenders_to_block <- attacked_defenders;
              ignore
                (emit t (Combat_declared { attacker_seat = seat; attacks }) : Ids.Event_seq.t);
              run_sbas_and_flush t;
              (* CR 508.2–508.4: Stay in Declare_attackers for a full priority round so attack
                 triggers (e.g. Nelly Borca) and instant removal (e.g. Swords) resolve before
                 Declare_blockers! If no attackers were declared, skip Declare_blockers & Combat_damage. *)
              t.consecutive_passes <- 0;
              t.priority_seat <- t.active_seat;
              if List.is_empty attacks
              then (
                t.combat.blockers_declared <- true;
                t.combat.damage_stage <- In_regular_priority;
                t.phase <- End_combat;
                ignore
                  (emit t (Phase_changed { turn = t.turn; active = t.active_seat; phase = End_combat })
                   : Ids.Event_seq.t));
              Ok ()))
      | Declare_blockers { incoming_attackers; eligible_blockers }, Declare_blockers blocks ->
        let eval = evaluate_battlefield t in
        let seen = Ids.Card_instance_id.Hash_set.create () in
        let invalid =
          List.find_map blocks ~f:(fun { blocker; attacker } ->
            if Hash_set.mem seen blocker
            then Some "Duplicate blocker declared"
            else if not (List.mem eligible_blockers blocker ~equal:Ids.Card_instance_id.equal)
            then Some "Declared blocker is not eligible"
            else if not (List.mem incoming_attackers attacker ~equal:Ids.Card_instance_id.equal)
            then Some "Blocked attacker is not attacking this seat"
            else (
              match find_obj t blocker, Map.find eval blocker, Map.find eval attacker with
              | Some blk, Some bev, Some aev
                when can_block ~blocker:blk ~blocker_ev:bev ~attacker_ev:aev ->
                Hash_set.add seen blocker;
                None
              | _ -> Some "Illegal block (Flying / Reach / Unblockable / Cant_block)"))
        in
        (* Menace check (CR 702.111b): attacker with Menace cannot be blocked by exactly 1 creature *)
        let menace_err =
          if Option.is_some invalid
          then invalid
          else
            List.find_map incoming_attackers ~f:(fun aid ->
              match Map.find eval aid with
              | Some aev when Evaluated_characteristics.has_keyword aev Menace ->
                let n_blk =
                  List.count blocks ~f:(fun b -> Ids.Card_instance_id.equal b.attacker aid)
                in
                if n_blk = 1
                then Some "Menace creature must be blocked by two or more creatures"
                else None
              | _ -> None)
        in
        (match menace_err with
         | Some err -> reject t seat err
         | None ->
           t.pending_prompt <- None;
           t.combat.blocks <- blocks @ t.combat.blocks;
           List.iter blocks ~f:(fun b ->
             t.combat.blocked_attackers <- Set.add t.combat.blocked_attackers b.attacker);
           ignore
             (emit t (Blockers_declared { defender_seat = seat; blocks }) : Ids.Event_seq.t);
           Ok ())
      | Choose_options { min_choices; max_choices; options; _ }, Choose_option_indices indices ->
        let n = List.length indices in
        let in_range = List.for_all indices ~f:(fun i -> i >= 0 && i < List.length options) in
        let unique =
          List.length (List.dedup_and_sort indices ~compare:Int.compare) = n
        in
        if n < min_choices || n > max_choices || not in_range || not unique
        then reject t seat "Invalid option indices for Choose_options"
        else (
          t.pending_prompt <- None;
          let cont = t.pending_continuation in
          t.pending_continuation <- None;
          (match cont with
           | Some (Modal_spell_cast { stack_id; modes }) ->
             t.stack
             <- List.map t.stack ~f:(fun item ->
                  if Ids.Stack_item_id.equal item.stack_id stack_id
                  then (
                    match item.kind with
                    | Spell sp ->
                      let first_target =
                        match indices with
                        | idx :: _ ->
                          (match List.nth modes idx with
                           | Some (_, tspec, _) ->
                             enumerate_targets_for_spec t ~caster:item.controller tspec
                             |> List.hd
                             |> Option.join
                           | None -> item.target)
                        | [] -> item.target
                      in
                      { item with
                        target = Option.first_some first_target item.target
                      ; kind = Spell { sp with mode_indices = indices }
                      }
                    | _ -> item)
                  else item);
             run_sbas_and_flush t;
             Ok ()
           | Some
               (Trigger_payment_prompt
                  { controller
                  ; payer
                  ; source_id
                  ; label
                  ; target
                  ; eff
                  ; trigger_amount
                  ; affected_seat
                  ; payment
                  }) ->
             let cost =
               match payment with
               | Dsl.Trigger_payment.Affected_player_may_pay_to_prevent tax
               | Controller_may_pay_to_resolve tax -> Cr_mana_cost.make ~generic:tax []
               | Controller_may_pay_hybrid_to_resolve (c1, c2) ->
                 Cr_mana_cost.make ~hybrid:[ c1, c2 ] []
             in
             let try_pay () =
               match
                 Cr_mana.solve_payment
                   ~pool:(player t payer).mana_pool
                   ~sources:(untapped_mana_sources t payer)
                   ~cost
                   ()
               with
               | Some plan ->
                 execute_payment_plan t payer plan;
                 true
               | None -> false
             in
             (match payment with
              | Affected_player_may_pay_to_prevent _ ->
                (* Option 0 = Decline, Option 1 = Pay *)
                let paid = List.mem indices 1 ~equal:Int.equal && try_pay () in
                if not paid
                then
                  ignore
                    (resolve_effect
                       t
                       ~controller
                       ~source_id
                       ~source_name:label
                       ~target
                       ~x_value:0
                       ~trigger_amount
                       ~affected_seat
                       eff
                     : string)
              | Controller_may_pay_to_resolve _ | Controller_may_pay_hybrid_to_resolve _ ->
                (* Option 0 = Pay, Option 1 = Decline *)
                let paid = List.mem indices 0 ~equal:Int.equal && try_pay () in
                if paid
                then
                  ignore
                    (resolve_effect
                       t
                       ~controller
                       ~source_id
                       ~source_name:label
                       ~target
                       ~x_value:0
                       ~trigger_amount
                       ~affected_seat
                       eff
                     : string));
             run_sbas_and_flush t;
             Ok ()
           | Some (Choose_toxic_deluge_x { stack_id; x_options }) ->
             let chosen_x =
               match indices with
               | idx :: _ -> Option.value (List.nth x_options idx) ~default:0
               | [] -> 0
             in
             if chosen_x > 0
             then
               lose_life
                 t
                 seat
                 chosen_x
                 ~reason:"Toxic Deluge additional cost"
                 ~is_payment:true
                 ();
             t.stack
             <- List.map t.stack ~f:(fun item ->
                  if Ids.Stack_item_id.equal item.stack_id stack_id
                  then (
                    match item.kind with
                    | Spell sp -> { item with kind = Spell { sp with x_value = chosen_x } }
                    | _ -> item)
                  else item);
             run_sbas_and_flush t;
             Ok ()
           | Some
               (Choose_x_spell_cast
                  { obj_id
                  ; from_zone
                  ; target
                  ; use_overload
                  ; use_flashback
                  ; use_retrace
                  ; free_commander
                  ; leave_open
                  ; x_options
                  }) ->
             let chosen_x =
               match indices with
               | idx :: _ -> Option.value (List.nth x_options idx) ~default:1
               | [] -> 1
             in
             (match find_obj t obj_id with
              | None -> reject t seat "Spell object no longer exists"
              | Some obj ->
                finish_cast_spell
                  t
                  ~seat
                  ~obj
                  ~from_zone
                  ~target
                  ~use_overload
                  ~use_flashback
                  ~use_retrace
                  ~pay_with_citadel_life:false
                  ~free_commander
                  ~leave_open
                  ~chosen_x)
           | Some (Choose_x_ability_activate { obj_id; ability_index; target; x_options }) ->
             let chosen_x =
               match indices with
               | idx :: _ -> Option.value (List.nth x_options idx) ~default:1
               | [] -> 1
             in
             (match find_obj t obj_id with
              | None -> reject t seat "Ability source no longer exists"
              | Some obj ->
                finish_activate_ability t ~seat ~obj ~ability_index ~target ~chosen_x)
           | Some (Choose_donation_recipient { controller; source_id; donated_id; recipients }) ->
             (match indices with
              | idx :: _ ->
                (match List.nth recipients idx, find_obj t donated_id with
                 | Some opp, Some o when Zone.equal o.zone Battlefield && (player t opp).alive ->
                   t.active_effects
                   <- { id = next_eff_id t
                      ; source_id = Some source_id
                      ; source_controller = controller
                      ; timestamp = next_ts t
                      ; duration = Permanent_indefinite
                      ; filter = Specific donated_id
                      ; modification = Set_controller opp
                      ; from_static_ability = false
                      }
                      :: t.active_effects;
                   o.controller <- opp;
                   fire_triggers_for_event
                     t
                     ~event:On_lose_control_of_self
                     ~only_source:donated_id
                     ()
                 | _ -> ())
              | [] -> ());
             run_sbas_and_flush t;
             Ok ()
           | Some (Choose_trigger_target { stack_id; candidates }) ->
             let chosen_target =
               match indices with
               | idx :: _ -> List.nth candidates idx
               | [] -> None
             in
             t.stack
             <- List.map t.stack ~f:(fun item ->
                  if Ids.Stack_item_id.equal item.stack_id stack_id
                  then { item with target = chosen_target }
                  else item);
             run_sbas_and_flush t;
             Ok ()
           | None ->
             run_sbas_and_flush t;
             Ok ()))
      | _ -> reject t seat "Action variant does not match pending prompt kind")
;;

(* ========================================================================= *)
(*  Table Talk, Audit, Hidden-Info Firewall & Stats                          *)
(* ========================================================================= *)

let record_speech t seat trigger submission =
  match Table_talk.Submission.sanitize ~max_chars:180 submission with
  | Silent -> ()
  | Speak { text; private_plan } ->
    if Table_talk.Submission.is_echo ~recent:t.recent_talk_rev ~candidate:text
    then ()
    else (
      let seq = t.next_seq in
      let utterance : Table_talk.Public_utterance.t =
        { seq; turn = t.turn; speaker = seat; trigger; text }
      in
      ignore
        (emit t (Talk_spoken { utterance; private_plan_audit = private_plan })
         : Ids.Event_seq.t);
      t.recent_talk_rev <- utterance :: List.take t.recent_talk_rev 11;
      t.utterances_spoken <- t.utterances_spoken + 1)
;;

let record_audit_event t payload = ignore (emit t payload : Ids.Event_seq.t)

let reveal_card_to_seat t ~card_id ~viewer =
  match find_obj t card_id with
  | None -> ()
  | Some obj ->
    obj.visibility
    <- (match obj.visibility with
        | Public -> Public
        | Hidden_from_all -> Only [ viewer ]
        | Only seats ->
          if List.mem seats viewer ~equal:Seat.equal
          then Only seats
          else Only (viewer :: seats))
;;

let project_for_seat t for_seat : View.Seat_view.t =
  let eval = evaluate_battlefield t in
  let players =
    List.map (all_seats t) ~f:(fun s ->
      let p = player t s in
      let open_mana_sources =
        Cr_mana.total_available_mana ~pool:p.mana_pool ~sources:(untapped_mana_sources t s)
      in
      let command_zone =
        List.map p.command_zone ~f:(fun id ->
          let c = obj_exn t id in
          ({ instance_id = id; oracle = c.oracle } : View.Hand_card_view.t))
      in
      let commander_damage_taken =
        List.map (all_seats t) ~f:(fun src -> src, p.commander_damage_from.(Seat.to_int src))
      in
      ({ seat = s
       ; deck_name = p.deck_name
       ; alive = p.alive
       ; life = p.life
       ; hand_count = List.length p.hand
       ; library_count = List.length p.library
       ; graveyard_top =
           List.take p.graveyard 5 |> List.map ~f:(fun id -> (obj_exn t id).oracle.name)
       ; command_zone
       ; commander_casts = p.commander_casts
       ; commander_damage_taken
       ; open_mana_sources
       }
       : View.Public_player_summary.t))
  in
  let battlefield =
    List.filter_map t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval id with
      | Some obj, Some ev when not obj.phased_out ->
        let plus_one = Cr_object.counter_count obj Plus_one in
        (* Adjust oracle base P/T so Permanent_view.effective_power/toughness
           (= oracle.power + plus_one_counters) matches exact Layer-7 evaluated P/T! *)
        let proj_oracle =
          let o = Evaluated_characteristics.to_protocol_oracle ~base:obj.oracle ev in
          { o with
            power = Option.map o.power ~f:(fun pw -> pw - plus_one)
          ; toughness = Option.map o.toughness ~f:(fun tg -> tg - plus_one)
          }
        in
        Some
          ({ instance_id = id
           ; oracle = proj_oracle
           ; owner = obj.owner
           ; controller = ev.controller
           ; is_commander = obj.is_commander
           ; tapped = obj.tapped
           ; summoning_sick = obj.summoning_sick
           ; plus_one_counters = plus_one
           ; damage_marked = obj.damage_marked
           }
           : Card.Permanent_view.t)
      | _ -> None)
  in
  let stack =
    List.map t.stack ~f:(fun s ->
      ({ stack_id = s.stack_id
       ; source_card_id = s.source_card_id
       ; controller = s.controller
       ; card_name = s.card_name
       ; oracle_text = s.oracle_text
       ; target = s.target
       }
       : View.Stack_entry_view.t))
  in
  let my_hand =
    List.map (player t for_seat).hand ~f:(fun id ->
      let c = obj_exn t id in
      ({ instance_id = id; oracle = c.oracle } : View.Hand_card_view.t))
  in
  let privately_revealed_to_me =
    List.concat_map (opponents_in_game t for_seat) ~f:(fun opp ->
      let opp_p = player t opp in
      List.filter_map (opp_p.hand @ opp_p.library) ~f:(fun id ->
        let c = obj_exn t id in
        if Card.Visibility.is_visible_to c.visibility for_seat
        then Some (opp, ({ instance_id = id; oracle = c.oracle } : View.Hand_card_view.t))
        else None))
  in
  { game_id = t.game_id
  ; for_seat
  ; turn = t.turn
  ; active_seat = t.active_seat
  ; priority_seat = t.priority_seat
  ; phase = t.phase
  ; players
  ; battlefield
  ; stack
  ; my_hand
  ; privately_revealed_to_me
  ; recent_talk = List.rev t.recent_talk_rev
  ; recent_public_log = List.rev t.recent_log_rev
  }
;;

let events t = List.rev t.events_rev

let stats t : Engine_intf.Engine_stats.t =
  { raw_priority_checks = t.raw_priority_checks
  ; auto_passes_compressed = t.auto_passes_compressed
  ; decisions_requested = t.decisions_requested
  ; tier_1_decisions = t.tier_1_decisions
  ; tier_2_decisions = t.tier_2_decisions
  ; talk_windows_opened = t.talk_windows_opened
  ; utterances_spoken = t.utterances_spoken
  ; illegal_actions_rejected = t.illegal_actions_rejected
  ; turns_elapsed = t.turn
  }
;;

(* ========================================================================= *)
(*  Engine Construction                                                      *)
(* ========================================================================= *)

let alloc_object
  ~objects
  ~next_card_id
  ~next_timestamp
  ~owner
  ~zone
  ~is_commander
  ~visibility
  oracle
  =
  let id = !next_card_id in
  next_card_id := Ids.Card_instance_id.succ id;
  let ts = !next_timestamp in
  next_timestamp := ts + 1;
  let def = Dsl.lookup oracle in
  let obj : Cr_object.t =
    { id
    ; oracle
    ; owner
    ; controller = owner
    ; zone
    ; timestamp = ts
    ; is_commander
    ; is_token = false
    ; visibility
    ; tapped = false
    ; summoning_sick = false
    ; phased_out = false
    ; face_down = false
    ; counters = Counter_kind.Map.empty
    ; damage_marked = 0
    ; deathtouch_damage_marked = false
    ; attached_to = None
    ; paired_with = None
    ; exiled_by = None
    ; exiled_playable_by = None
    ; entered_this_turn = false
    ; cast_from_hand = false
    ; mana_spent_colors = []
    ; mana_spent_total = 0
    ; chosen_label = None
    ; subtypes = def.subtypes
    ; copy_of = None
    ; triggered_this_turn = 0
    ; activated_this_turn = 0
    ; dealt_damage_this_turn = false
    ; suspected = false
    ; goaded_by = None
    ; exile_instead_of_gy = false
    ; cant_be_blocked_this_turn = false
    ; cant_block_this_turn = false
    }
  in
  Hashtbl.set objects ~key:id ~data:obj;
  id
;;

let empty_unseated_player () : player_state =
  { deck_name = ""
  ; deck_primer = ""
  ; commander_colors = []
  ; alive = false
  ; life = 0
  ; mana_pool = Mana_pool.empty ()
  ; library = []
  ; hand = []
  ; graveyard = []
  ; exile = []
  ; command_zone = []
  ; commander_casts = 0
  ; commander_damage_from = Array.create ~len:4 0
  ; standing_yield = None
  ; hold_priority = false
  ; drew_from_empty_library = false
  ; cards_drawn_this_turn = 0
  ; spells_cast_this_turn = 0
  ; life_gained_this_turn = 0
  ; life_lost_this_turn = 0
  ; noncombat_damage_dealt_to_opps_this_turn = 0
  ; approaches_cast_this_game = 0
  ; teferis_protection_active = false
  ; no_max_hand_size_forever = false
  ; emry_castable_artifact = None
  ; arcane_denial_next_upkeep_draws = 0
  }
;;

let create ~game_id ~seed ?(max_turns = 25) ?(enable_talk = true) ~decks () =
  match Seat.Map.of_alist decks with
  | `Duplicate_key s -> Error (sprintf "Duplicate deck for %s" (Seat.to_string s))
  | `Ok map ->
    let seats = List.filter Seat.all ~f:(Map.mem map) in
    let seat_count = List.length seats in
    if seat_count < 2 || seat_count > 4
    then Error (sprintf "Commander requires 2 to 4 seats (got %d)" seat_count)
    else (
      let legality_err =
        List.find_map seats ~f:(fun s ->
          let deck = Map.find_exn map s in
          match Deck.validate_commander_legality deck with
          | Ok () -> None
          | Error e -> Some (sprintf "%s (%s): %s" (Seat.to_string s) deck.name e))
      in
      match legality_err with
      | Some e -> Error e
      | None ->
        let rng = Splittable_random.of_int seed in
        let objects = Ids.Card_instance_id.Table.create () in
        let next_card_id = ref (Ids.Card_instance_id.of_int 1) in
        let next_timestamp = ref 1 in
        let players =
          Array.init 4 ~f:(fun i ->
            let seat = Option.value_exn (Seat.of_int i) in
            match Map.find map seat with
            | None -> empty_unseated_player ()
            | Some deck ->
              let cmd_id =
                alloc_object
                  ~objects
                  ~next_card_id
                  ~next_timestamp
                  ~owner:seat
                  ~zone:Command
                  ~is_commander:true
                  ~visibility:Public
                  deck.commander
              in
              let lib_ids =
                List.map deck.mainboard ~f:(fun oracle ->
                  alloc_object
                    ~objects
                    ~next_card_id
                    ~next_timestamp
                    ~owner:seat
                    ~zone:Library
                    ~is_commander:false
                    ~visibility:Hidden_from_all
                    oracle)
                |> shuffle_ids rng
              in
              { deck_name = deck.name
              ; deck_primer = deck.primer
              ; commander_colors = deck.commander.color_identity
              ; alive = true
              ; life = 40
              ; mana_pool = Mana_pool.empty ()
              ; library = lib_ids
              ; hand = []
              ; graveyard = []
              ; exile = []
              ; command_zone = [ cmd_id ]
              ; commander_casts = 0
              ; commander_damage_from = Array.create ~len:4 0
              ; standing_yield = None
              ; hold_priority = false
              ; drew_from_empty_library = false
              ; cards_drawn_this_turn = 0
              ; spells_cast_this_turn = 0
              ; life_gained_this_turn = 0
              ; life_lost_this_turn = 0
              ; noncombat_damage_dealt_to_opps_this_turn = 0
              ; approaches_cast_this_game = 0
              ; teferis_protection_active = false
              ; no_max_hand_size_forever = false
              ; emry_castable_artifact = None
              ; arcane_denial_next_upkeep_draws = 0
              })
        in
        let first_seat = List.hd_exn seats in
        let t =
          { game_id
          ; max_turns
          ; enable_talk
          ; seats
          ; rng
          ; objects
          ; players
          ; battlefield = []
          ; stack = []
          ; pending_triggers = []
          ; active_effects = []
          ; commanders_pending_cz_sba = []
          ; turn = 1
          ; active_seat = first_seat
          ; priority_seat = first_seat
          ; phase = Untap
          ; consecutive_passes = 0
          ; lands_played_this_turn = 0
          ; draw_step_done = false
          ; total_spells_cast_this_turn = 0
          ; turn_talk_done = false
          ; combat_talk_done = false
          ; pending_talk = None
          ; pending_prompt = None
          ; pending_internal_choices = []
          ; pending_continuation = None
          ; pending_target_choices = []
          ; attack_rejects_on_prompt = 0
          ; combat = empty_combat ()
          ; next_card_id = !next_card_id
          ; next_stack_id = Ids.Stack_item_id.of_int 1
          ; next_timestamp = !next_timestamp
          ; next_effect_id = 1
          ; next_seq = Ids.Event_seq.of_int 1
          ; events_rev = []
          ; recent_talk_rev = []
          ; recent_log_rev = []
          ; state_hash_counts = Int.Table.create ()
          ; outcome = None
          ; exquisite_sanguine_ticks = 0
          ; in_exquisite_sanguine_shortcut = false
          ; eval_cache = None
          ; raw_priority_checks = 0
          ; auto_passes_compressed = 0
          ; decisions_requested = 0
          ; tier_1_decisions = 0
          ; tier_2_decisions = 0
          ; talk_windows_opened = 0
          ; utterances_spoken = 0
          ; illegal_actions_rejected = 0
          }
        in
        let deck_names = List.map seats ~f:(fun s -> s, (player t s).deck_name) in
        ignore (emit t (Game_started { game_id; seed; decks = deck_names }) : Ids.Event_seq.t);
        (* Draw opening 7 cards for each seated player (without firing in-game draw triggers!) *)
        List.iter seats ~f:(fun s ->
          let p = player t s in
          let opening, rest = split_n p.library 7 in
          p.library <- rest;
          List.iter opening ~f:(fun id ->
            let o = obj_exn t id in
            o.zone <- Hand;
            o.visibility <- Only [ s ];
            p.hand <- id :: p.hand;
            ignore (emit t (Card_drawn { seat = s; card_name_private = o.oracle.name }) : Ids.Event_seq.t)));
        ignore (emit t (Turn_started { turn = 1; active = first_seat }) : Ids.Event_seq.t);
        Ok t)
;;

(* ========================================================================= *)
(*  Rich Inspection & Deterministic Scenario Helpers                         *)
(* ========================================================================= *)

module Inspect = struct
  module Stack_item_info = struct
    type t =
      { stack_id : Ids.Stack_item_id.t
      ; source_card_id : Ids.Card_instance_id.t
      ; controller : Seat.t
      ; card_name : string
      ; oracle_text : string
      ; target : Action.Target.t option
      }
    [@@deriving sexp, compare, equal]
  end

  let in_combat_phase (phase : Phase.t) =
    match phase with
    | Begin_combat | Declare_attackers | Declare_blockers | Combat_damage | End_combat -> true
    | Untap | Upkeep | Draw | Precombat_main | Postcombat_main | End_step | Cleanup -> false
  ;;

  let seats t = t.seats
  let turn t = t.turn
  let phase t = t.phase
  let active_seat t = t.active_seat
  let priority_seat t = t.priority_seat
  let life t s = (player t s).life
  let is_alive t s = (player t s).alive
  let outcome t = t.outcome
  let mana_pool t s = (player t s).mana_pool

  let open_mana_sources t s =
    let p = player t s in
    Cr_mana.total_available_mana ~pool:p.mana_pool ~sources:(untapped_mana_sources t s)
  ;;

  let hand t s = List.map (player t s).hand ~f:(obj_exn t)
  let library t s = List.map (player t s).library ~f:(obj_exn t)
  let graveyard t s = List.map (player t s).graveyard ~f:(obj_exn t)
  let exile t s = List.map (player t s).exile ~f:(obj_exn t)
  let command_zone t s = List.map (player t s).command_zone ~f:(obj_exn t)
  let battlefield t = List.map t.battlefield ~f:(obj_exn t)
  let find_object t id = find_obj t id

  let all_objects t =
    Hashtbl.fold t.objects ~init:Ids.Card_instance_id.Map.empty ~f:(fun ~key ~data acc ->
      Map.set acc ~key ~data)
  ;;

  let stack_labels t = List.map t.stack ~f:(fun s -> s.card_name)

  let stack_entries t : Stack_item_info.t list =
    List.map t.stack ~f:(fun s ->
      ({ stack_id = s.stack_id
       ; source_card_id = s.source_card_id
       ; controller = s.controller
       ; card_name = s.card_name
       ; oracle_text = s.oracle_text
       ; target = s.target
       }
       : Stack_item_info.t))
  ;;

  let combat_attackers t =
    if not (in_combat_phase t.phase)
    then []
    else
      List.filter_map t.combat.attacks ~f:(fun a ->
        match find_obj t a.attacker with
        | Some o when Zone.equal o.zone Battlefield && not o.phased_out ->
          Some (a.attacker, a.defender)
        | _ -> None)
  ;;

  let combat_blockers t =
    if not (in_combat_phase t.phase)
    then []
    else
      List.filter_map t.combat.blocks ~f:(fun b ->
        match find_obj t b.blocker, find_obj t b.attacker with
        | Some bo, Some ao
          when Zone.equal bo.zone Battlefield
               && (not bo.phased_out)
               && Zone.equal ao.zone Battlefield
               && not ao.phased_out -> Some (b.blocker, b.attacker)
        | _ -> None)
  ;;

  let standing_yield t s = (player t s).standing_yield

  let set_standing_yield t s y =
    let p = player t s in
    p.standing_yield <- y;
    if Option.is_some y then p.hold_priority <- false
  ;;

  let hold_priority t s = (player t s).hold_priority

  let set_hold_priority t s b =
    let p = player t s in
    p.hold_priority <- b;
    if b then p.standing_yield <- None
  ;;
  let pending_prompt t = t.pending_prompt
  let evaluated_battlefield t = evaluate_battlefield t
  let evaluated_object t id = Map.find (evaluate_battlefield t) id
  let commander_damage t ~defender ~from_commander_owner =
    (player t defender).commander_damage_from.(Seat.to_int from_commander_owner)
  ;;
  let commander_casts t s = (player t s).commander_casts
  let attack_tax_against t ~defender ~num_attackers =
    attack_tax_against t ~defender ~num_attackers
  ;;

  let set_life t s v = (player t s).life <- v

  let set_phase t ?active phase =
    Option.iter active ~f:(fun a ->
      t.active_seat <- a;
      t.priority_seat <- a);
    t.phase <- phase;
    t.consecutive_passes <- 0;
    if Phase.equal phase Draw then t.draw_step_done <- false;
    if Phase.equal phase Declare_attackers then t.combat <- empty_combat ();
    t.pending_prompt <- None;
    t.pending_internal_choices <- [];
    t.pending_talk <- None
  ;;

  let alloc_fresh t ~owner ~zone ~visibility oracle =
    let id = t.next_card_id in
    t.next_card_id <- Ids.Card_instance_id.succ id;
    let ts = next_ts t in
    let def = Dsl.lookup oracle in
    let obj : Cr_object.t =
      { id
      ; oracle
      ; owner
      ; controller = owner
      ; zone
      ; timestamp = ts
      ; is_commander = false
      ; is_token = false
      ; visibility
      ; tapped = false
      ; summoning_sick = false
      ; phased_out = false
      ; face_down = false
      ; counters = Counter_kind.Map.empty
      ; damage_marked = 0
      ; deathtouch_damage_marked = false
      ; attached_to = None
      ; paired_with = None
      ; exiled_by = None
      ; exiled_playable_by = None
      ; entered_this_turn = false
      ; cast_from_hand = false
      ; mana_spent_colors = []
      ; mana_spent_total = 0
      ; chosen_label = None
      ; subtypes = def.subtypes
      ; copy_of = None
      ; triggered_this_turn = 0
      ; activated_this_turn = 0
      ; dealt_damage_this_turn = false
      ; suspected = false
      ; goaded_by = None
      ; exile_instead_of_gy = false
      ; cant_be_blocked_this_turn = false
      ; cant_block_this_turn = false
      }
    in
    Hashtbl.set t.objects ~key:id ~data:obj;
    obj
  ;;

  let put_on_battlefield t ~owner ?controller ?(tapped = false) ?(summoning_sick = false) oracle =
    let ctrl = Option.value controller ~default:owner in
    let obj = alloc_fresh t ~owner ~zone:Battlefield ~visibility:Public oracle in
    obj.controller <- ctrl;
    obj.tapped <- tapped;
    obj.summoning_sick <- summoning_sick;
    t.battlefield <- obj.id :: t.battlefield;
    obj
  ;;

  let put_in_hand t ~owner oracle =
    let obj = alloc_fresh t ~owner ~zone:Hand ~visibility:(Only [ owner ]) oracle in
    let p = player t owner in
    p.hand <- obj.id :: p.hand;
    obj
  ;;

  let put_on_top_of_library t ~owner oracle =
    let obj = alloc_fresh t ~owner ~zone:Library ~visibility:Hidden_from_all oracle in
    let p = player t owner in
    p.library <- obj.id :: p.library;
    obj
  ;;

  let put_in_graveyard t ~owner oracle =
    let obj = alloc_fresh t ~owner ~zone:Graveyard ~visibility:Public oracle in
    let p = player t owner in
    p.graveyard <- obj.id :: p.graveyard;
    obj
  ;;

  let attach_to t ~attachment_id ~target_id =
    (obj_exn t attachment_id).attached_to <- Some target_id
  ;;

  let add_continuous_effect t eff = t.active_effects <- eff :: t.active_effects

  let add_mana t seat sym n = Mana_pool.add (player t seat).mana_pool sym n

  let run_sbas_and_flush_triggers t = run_sbas_and_flush t

  let resolve_all_stack t =
    let guard = ref 0 in
    while (not (List.is_empty t.stack)) && Option.is_none t.outcome && Option.is_none t.pending_prompt && !guard < 64 do
      incr guard;
      resolve_top_of_stack t
    done
  ;;
end

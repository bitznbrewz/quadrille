open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state
open Cr_engine_eval
module Dsl = Cr_card_dsl
module Z = Zone_frame

(* ========================================================================= *)
(* Trigger Queue & Zone Movement Helpers *)
(* ========================================================================= *)

let queue_trigger
  t
  ~source_id
  ~source_name:_
  ~controller
  ~label
  ?(subject = None)
  ?linked
  ?event_spell
  ?(intervening_if = Dsl.Trigger_condition.Always)
  ?(trigger_amount = 0)
  ?(affected_seat = None)
  ?(optional_payment = None)
  ?(is_chapter = false)
  ?(triggered_by_trigger = false)
  ?ability_index
  ?delay
  ?(extra_combat = false)
  ?source_visit
  eff
  =
  (* CR 400.7, 608.2k. Capture these objects at the event, before SBAs
     or other parts of the same effect can move them. *)
  let permanent id = Event_permanent (track_source (obj_exn t id)) in
  let subject =
    match linked, event_spell with
    | Some cards, _ -> Some (Event_cards cards)
    | None, Some (item, keyword) -> Some (Event_spell (item, keyword))
    | None, None ->
      Option.map subject ~f:(function
        | Action.Target.Permanent id -> permanent id
        | Player seat -> Event_player seat
        | Stack_item id -> Event_stack_item id)
  in
  let trigger =
     { source = Option.value_or_thunk source_visit ~default:(fun () -> track_source (obj_exn t source_id))
     ; is_chapter
     ; triggered_by_trigger
     ; ability_index
     ; controller
     ; label
     ; subject
     ; intervening_if
     ; eff
     ; trigger_amount
     ; affected_seat
     ; optional_payment
     }
  in
  if extra_combat then t.extra_combats <- Some trigger :: t.extra_combats
  else match delay with
  | None -> t.pending_triggers <- trigger :: t.pending_triggers
  | Some (event, whose, source_zone) ->
    t.delayed_triggers <- { event; whose; source_zone; trigger } :: t.delayed_triggers
;;

let check_ward_trigger t ~caster ~target ~stack_id =
  match target with
  | Some (Action.Target.Permanent tid) ->
    let eval = evaluate_battlefield t in
    (match Map.find eval tid with
     | Some ev when not (Seat.equal ev.controller caster) ->
       List.iter ev.keywords ~f:(function
         | Ward_life life ->
           queue_trigger t ~source_id:tid ~source_name:ev.name ~controller:ev.controller
             ~label:(sprintf "%s Ward — pay %d life" ev.name life)
             ~subject:(Some (Stack_item stack_id)) ~affected_seat:(Some caster)
             ~optional_payment:(Some (Affected_player_may_pay_life_to_prevent life))
             (Core (Counter_spell { target = `Event_stack_item; unless_pay = None }))
         | Ward n ->
           queue_trigger
             t
             ~source_id:tid
             ~source_name:ev.name
             ~controller:ev.controller
             ~label:(sprintf "%s Ward {%d}" ev.name n)
             ~subject:(Some (Stack_item stack_id))
             (Core (Counter_spell { target = `Event_stack_item; unless_pay = Some (Const n) }))
         | _ -> ())
     | _ -> ())
  | _ -> ()
;;

(* CR 506.4. A returned attacker must not rejoin combat if the same
   physical card comes back. Removing a blocker leaves its attacker blocked. *)
let remove_from_combat t id =
  let same = Ids.Card_instance_id.equal id in
  t.combat.attacks <- List.filter t.combat.attacks ~f:(fun a -> not (same a.attacker));
  t.combat.blocks <- List.filter t.combat.blocks ~f:(fun b ->
    not (same b.attacker || same b.blocker));
  (* CR 509.1g. Losing the attacker ends this pairing, not the
     blocking creature's participation in combat. *)
  t.combat.blocking_creatures <- Set.remove t.combat.blocking_creatures id;
  t.combat.blocked_attackers <- Set.remove t.combat.blocked_attackers id;
  (* CR 506.4c. The attack continues without a destination, even if
     the planeswalker later returns to its original controller. *)
  t.combat.walker_targets <-
    Map.remove t.combat.walker_targets id
    |> Map.map ~f:(function
      | Attacked walker when same walker -> Removed_from_combat
      | target -> target)
;;

let unlink_from_zone ?(skip_library_unlink = false) t (obj : Cr_object.t) =
  let id = obj.id in
  (* CR 400.7. Casting and land entry both come through here, including
     paths which deliberately skip the ordinary zone-change reset. *)
  t.play_permissions <- List.filter t.play_permissions ~f:(fun grant ->
    match grant.scope with
    | Matching _ -> true
    | One (card, _) -> not (Ids.Card_instance_id.equal card id));
  (* A visit link ends when either object leaves its zone. An already
     queued trigger still uses the captured object identities. *)
  if Zone.equal obj.zone Exile || Zone.equal obj.zone Battlefield then
    t.delayed_triggers <- List.filter t.delayed_triggers ~f:(fun d ->
      match d.event, d.trigger.subject with
      | Visit_chosen _, Some (Event_cards links) ->
        not (Timestamp.equal d.trigger.source.source_timestamp obj.timestamp)
        && not (List.for_all links ~f:(fun link ->
          Timestamp.equal link.source_timestamp obj.timestamp || not (same_source_object t link)))
      | _ -> true);
  let owner_p = player t obj.owner in
  let drop xs = List.filter xs ~f:(fun x -> not (Ids.Card_instance_id.equal x id)) in
  match obj.zone with
  | Library ->
    if not skip_library_unlink
    then (
      match owner_p.library with
      | hd :: tl when Ids.Card_instance_id.equal hd id -> owner_p.library <- tl
      | xs -> owner_p.library <- drop xs)
  | Attraction_deck -> owner_p.attraction_deck <- drop owner_p.attraction_deck
  | Junkyard -> owner_p.junkyard <- drop owner_p.junkyard
  | Wishboard -> owner_p.wishboard <- drop owner_p.wishboard
  | Hand -> owner_p.hand <- drop owner_p.hand
  | Battlefield ->
    remove_from_combat t id;
    t.permanent_levels <- Map.remove t.permanent_levels obj.timestamp;
    t.phased_pairs <- Map.remove t.phased_pairs obj.timestamp;
    t.battlefield <- drop t.battlefield
  | Graveyard -> owner_p.graveyard <- drop owner_p.graveyard
  | Exile -> owner_p.exile <- drop owner_p.exile
  | Command -> owner_p.command_zone <- drop owner_p.command_zone
  | Stack | Outside_game -> ()
;;

(* CR 603.4 and 608.2a. Use the same predicate at the event and just
   before checking targets at resolution. Entering untapped (Mystic
   Sanctuary) describes an event, unlike Howling Mine's intervening if. *)
let check_condition t ~eval ~(obj : Cr_object.t) ~controller ~trigger_amount ~affected_seat
    ~last_known ~entrant (condition : Dsl.Trigger_condition.t) =
  let counters kind =
    match last_known with
    | Some info -> Option.value (Map.find info.counters kind) ~default:0
    | None -> Cr_object.counter_count obj kind
  in
  match condition with
  | Always -> true
  | Enabled condition | Check condition ->
    let ctx = filter_context t ~eval:(eval ()) ~controller ~source:obj ?affected:affected_seat ~trigger_amount in
    static_condition ctx ~value:(fun q -> Eval_filter.quantity ctx ~controller q) condition
  | Controllers_turn -> Seat.equal t.active_seat controller
  | Controller_attacked -> (player t controller).attacked_this_turn
  | Controller_cast_creature_and_noncreature ->
    let p = player t controller in
    p.creature_spells_cast_this_turn > 0 && p.creature_spells_cast_this_turn < p.spells_cast_this_turn
  | Controller_sacrificed (kind, n) ->
    List.count (player t controller).sacrificed_this_turn
      ~f:(fun subtypes -> List.mem subtypes kind ~equal:Subtype.equal) >= n
  | Greater_power_or_toughness ->
    let source = match last_known with
      | Some info -> info.characteristics
      | None -> Map.find (eval ()) obj.id
    in
    (match source, entrant with
     | Some source, Some entrant ->
       let greater field =
         match field entrant, field source with
         | Some a, Some b -> a > b
         | _ -> false
       in
       greater (fun ev -> ev.power) || greater (fun ev -> ev.toughness)
     | _ -> false)
  | Chosen_mode index ->
    let chosen = match last_known with Some info -> info.chosen_mode | None -> obj.chosen_mode in
    Option.equal Int.equal chosen (Some index)
  | Controller_gained_three_life -> (player t controller).life_gained_this_turn >= 3
  | Opp_lost_at_least_2_life_this_turn ->
    List.exists (opponents_in_game t controller) ~f:(fun opp ->
      (player t opp).life_lost_this_turn >= 2)
  | Self_has_at_least_counters (kind, n) -> counters kind >= n
  | Self_has_fewer_than_counters (kind, n) -> counters kind < n
  | Self_is_untapped ->
    not (Option.value_map last_known ~default:obj.tapped ~f:(fun info -> info.tapped))
  | Self_power_below_mana_spent ->
    let source = match last_known with
      | Some info -> info.characteristics
      | None -> Map.find (eval ()) obj.id
    in
    Option.exists source ~f:(fun ev -> Evaluated_characteristics.effective_power ev < trigger_amount)
  | Controller_controls_power_four_or_more ->
    Map.exists (eval ()) ~f:(fun ev ->
      Seat.equal ev.controller controller && Evaluated_characteristics.is_creature ev
      && Evaluated_characteristics.effective_power ev >= 4)
  | Controller_controls_four_or_more_artifacts ->
    Map.count (eval ()) ~f:(fun ev ->
      Seat.equal ev.controller controller && Evaluated_characteristics.is_artifact ev) >= 4
  | Controller_gained_life -> (player t controller).life_gained_this_turn > 0
  | Controller_gained_and_lost_life ->
    let p = player t controller in
    p.life_gained_this_turn > 0 && p.life_lost_this_turn > 0
  | Affected_player_controls_more_lands ->
    Option.exists affected_seat ~f:(fun opp ->
      Cr_engine_targeting.land_count t opp > Cr_engine_targeting.land_count t controller)
;;

let condition_holds t (tr : pending_trigger) =
  let entrant =
    match tr.intervening_if, tr.subject with
    | Greater_power_or_toughness, Some (Event_permanent subject) ->
      if same_source_object t subject
      then Map.find (evaluate_battlefield t) subject.source_id
      else Option.bind (last_known t subject) ~f:(fun info -> info.characteristics)
    | _ -> None
  in
  check_condition t ~entrant ~eval:(fun () -> evaluate_battlefield t)
    ~obj:(obj_exn t tr.source.source_id) ~controller:tr.controller
    ~trigger_amount:tr.trigger_amount ~affected_seat:tr.affected_seat
    ~last_known:(last_known t tr.source) tr.intervening_if
;;

let attachment t (obj : Cr_object.t) =
  Option.map obj.attached_to ~f:(fun id -> id, (obj_exn t id).timestamp)
;;

(* Keep the last known battlefield information with the abilities that
   need it. Never look up a later incarnation of the source (CR 608.2h). *)
let iter_sources t ~f:remember =
  let remember_trigger tr =
    remember tr.source;
    match tr.subject with
    | Some (Event_permanent subject) -> remember subject
    | _ -> ()
  in
  List.iter t.pending_triggers ~f:remember_trigger;
  List.iter t.extra_combats ~f:(Option.iter ~f:remember_trigger);
  List.iter t.delayed_triggers ~f:(fun delayed -> remember_trigger delayed.trigger);
  List.iter t.play_permissions ~f:(fun grant ->
    match grant.scope with
    | Matching { source; _ } -> remember source
    | One _ -> ());
  List.iter t.trigger_batches ~f:(function
    | Order_triggers group | Place_triggers group -> List.iter group ~f:remember_trigger);
  let remember_item item =
    match item.kind with
    | Triggered tr -> remember_trigger tr
    | Activated { source; _ } -> remember source
    | Spell _ -> ()
  in
  List.iter t.stack ~f:remember_item;
  (* The resolving ability is already off the stack. Later instructions may still need the
     source's last characteristics or immediate destination. *)
  Option.iter t.resolving_stack_context ~f:(fun ctx -> remember_item ctx.resolving)
;;

(* Timestamps identify visits, including different visits by one physical card. Keep one
   immutable snapshot for all uses of the same source. This also preserves last-known
   information across a serialized continuation. *)
let remember_source
  t
  (obj : Cr_object.t)
  ~characteristics
  ~was_attached_to
  ~became
  ~activating
  =
  let remember source =
    if Ids.Card_instance_id.equal obj.id source.source_id
       && same_source_object t source
       && not (Map.mem t.source_history obj.timestamp)
    then (
      let was_paired_with =
        Option.map obj.paired_with ~f:(fun id -> id, (obj_exn t id).timestamp)
      in
      let data =
        { characteristics
        ; counters = obj.counters
        ; tapped = obj.tapped
        ; was_attached_to
        ; was_paired_with
        ; dealt_damage_this_turn = obj.dealt_damage_this_turn
        ; chosen_mode = obj.chosen_mode
        ; became
        }
      in
      t.source_history <- Map.set t.source_history ~key:obj.timestamp ~data)
  in
  Option.iter activating ~f:remember;
  iter_sources t ~f:remember
;;

let prune_source_history t =
  if (not (Map.is_empty t.source_history)) && Option.is_none t.pending_continuation
  then (
    let live = ref Int.Set.empty in
    iter_sources t ~f:(fun source -> live := Set.add !live source.source_timestamp);
    t.source_history <- Map.filter_keys t.source_history ~f:(Set.mem !live))
;;

let fire_matching_triggers
  ~(eval : Evaluated_characteristics.t Ids.Card_instance_id.Map.t)
  ?world
  t
  ~matches
  ?(trigger_amount = 0)
  ?amount_for
  ?(affected_seat = None)
  ?(event_subject = None)
  ?casting
  ?spell_event
  ?(additional_triggers = 0)
  ()
  =
  let observers =
    match casting with
    | None -> t.battlefield
    | Some (obj, _) -> obj.Cr_object.id :: t.battlefield
  in
  List.iter observers ~f:(fun id ->
    let observer, on_stack =
      match casting with
      | Some (obj, ev) when Ids.Card_instance_id.equal obj.id id -> (Some obj, Some ev), true
      | _ -> (find_obj t id, Map.find eval id), false
    in
    match observer with
    | Some obj, Some ev when not obj.phased_out && not ev.abilities_removed ->
      let def = active_rules t ev in
      List.iteri def.triggers ~f:(fun index trig ->
        let ctx =
          match world with
          | Some world ->
            { Eval_filter.world
            ; controller = ev.controller
            ; source = Some obj
            ; affected = None
            ; x = 0
            ; trigger_amount
            }
          | None ->
            filter_context ~source:obj ~trigger_amount t ~eval ~controller:ev.controller
        in
        let trigger_amount =
          Option.value_map amount_for ~default:trigger_amount ~f:(fun f -> f ctx trig.event)
        in
        let evolve = Dsl.Trigger_condition.equal trig.condition Greater_power_or_toughness in
        let entrant =
          match event_subject with
          | Some (Action.Target.Permanent id) when evolve -> Map.find eval id
          | _ -> None
        in
        let affected_seat, event_subject =
          match Dsl.Trigger_event.recipients trig.event with
          | _ when evolve -> affected_seat, event_subject
          | Neither -> None, None
          | Affected_player -> affected_seat, None
          | Damageable -> None, event_subject
          | Creature_and_controller -> affected_seat, event_subject
        in
        if (not on_stack || (match trig.event with
              | Cast_spell { filter; _ } -> Eval_filter.self_only filter
              | _ -> false))
           && matches ctx trig.event
           && ((not trig.requires_untapped) || not obj.tapped)
           && ((not trig.once_per_turn) || not (Set.mem obj.triggered_this_turn index))
           && (match trig.body with
               | Core (Pair `Another) ->
                 Option.is_none obj.paired_with && Evaluated_characteristics.is_creature ev
                 && Map.existsi eval ~f:(fun ~key:other ~data:ally ->
                   not (Ids.Card_instance_id.equal other id)
                   && Seat.equal ally.controller ev.controller
                   && Evaluated_characteristics.is_creature ally
                   && Option.is_none (obj_exn t other).paired_with)
               | _ -> true)
           && check_condition t ~eval:(fun () -> eval) ~obj ~controller:ev.controller
                ~trigger_amount ~affected_seat ~last_known:None ~entrant trig.condition
        then (
          if trig.once_per_turn
          then obj.triggered_this_turn <- Set.add obj.triggered_this_turn index;
          let uses_subject = evolve || Dsl.Effect.uses_event_subject trig.body in
          let extra =
            match spell_event with
            | Some (item : stack_item)
              when not on_stack && not trig.once_per_turn
                   && Seat.equal item.controller ev.controller -> additional_triggers
            | _ -> 0
          in
          for _ = 0 to extra do
            queue_trigger
              t
              ?event_spell:(if uses_subject then Option.map spell_event ~f:(fun item -> item, None) else None)
              ~source_id:id
              ~source_name:ev.name
              ~controller:ev.controller
              ~label:trig.label
              ~ability_index:index
              ~subject:(if uses_subject then event_subject else None)
              ~intervening_if:
                (match trig.condition with
                 | Enabled _ -> Always
                 | cond -> cond)
              ~trigger_amount
              ~affected_seat
              ~optional_payment:trig.optional_payment
              ~triggered_by_trigger:(match trig.event with Final_chapter _ -> true | _ -> false)
              trig.body
          done))
    | _ -> ())
;;

(* The declaration is a predicate, not an event tag to synthesize at
   each call site. Emit each occurrence once, with its actual participants. *)
let fire_object_event t ~eval (obj : Cr_object.t) ?trigger_amount ~filter_of () =
  Option.iter (Map.find eval obj.id) ~f:(fun ev ->
    fire_matching_triggers t ~eval ?trigger_amount
      ~matches:(fun ctx event ->
        Option.exists (filter_of event) ~f:(fun filter -> Eval_filter.matches ctx filter obj ev))
      ())
;;

let fire_untap t obj =
  fire_object_event t ~eval:(evaluate_battlefield t) obj
    ~filter_of:(function Tap_change (`Untap, filter) -> Some filter | _ -> None) ()
;;

let fire_counter_added t obj counters =
  let amount = function
    | None -> List.sum (module Int) counters ~f:snd
    | Some kind -> Option.value (List.Assoc.find counters ~equal:Counter_kind.equal kind) ~default:0
  in
  let eval = evaluate_battlefield t in
  Option.iter (Map.find eval obj.Cr_object.id) ~f:(fun ev ->
    fire_matching_triggers t ~eval
      ~amount_for:(fun _ -> function Counter_added (_, kind) -> amount kind | _ -> 0)
      ~matches:(fun ctx -> function
        | Counter_added (filter, kind) -> amount kind > 0 && Eval_filter.matches ctx filter obj ev
        | _ -> false) ())
;;

(* Sacrifice is a cost or instruction, independent of where a replacement sends
   the permanent. Observe the whole group before any member leaves. *)
let fire_sacrificed t ~before (obj : Cr_object.t) =
  let ev : Evaluated_characteristics.t = Map.find_exn before obj.id in
  let p = player t ev.controller in
  p.sacrificed_this_turn <- ev.subtypes :: p.sacrificed_this_turn;
  fire_object_event t ~eval:before obj
    ~filter_of:(function Object_action (`Sacrificed, filter) -> Some filter | _ -> None) ()
;;

(* CR 603.2c. One occurrence per object, after every member of the
   simultaneous group has received its counters. *)
let add_counters t objects kind n =
  if n > 0 then (
    List.iter objects ~f:(fun obj -> Cr_object.add_counters obj kind n);
    List.iter objects ~f:(fun obj -> fire_counter_added t obj [ kind, n ]))
;;

let fire_lose_control t ~eval obj =
  fire_object_event t ~eval obj
    ~filter_of:(function Object_action (`Lose_control, filter) -> Some filter | _ -> None) ()
;;

let delayed_eligible t (delayed : Delayed_trigger.t) =
  let tr = delayed.trigger in
  still_playing t tr.controller
  && (match delayed.event, tr.subject with
      | Linked_step (_, zone, `Previous_if_present), Some (Event_cards links) ->
        List.exists links ~f:(fun link ->
          same_source_object t link && Zone.equal (obj_exn t link.source_id).zone zone)
      | Linked_step (_, _, `Previous_if_present), _ -> false
      | _ -> true)
  && Option.value_map delayed.source_zone ~default:true ~f:(fun zone ->
       same_source_object t tr.source && Zone.equal (obj_exn t tr.source.source_id).zone zone)
;;

(* CR 702.62. Both triggered abilities function in exile. Removing the final counter
   queues a separate trigger, even outside the upkeep. *)
let suspended t (obj : Cr_object.t) =
  Zone.equal obj.zone Exile
  && (not obj.face_down)
  && Cr_object.counter_count obj (Generic "time") > 0
  && List.exists (lookup_def t (off_battlefield_face obj)).alt_costs ~f:(function
    | Suspend _ -> true
    | _ -> false)
;;

let remove_counters t (obj : Cr_object.t) kind count =
  let was_suspended = suspended t obj in
  let removed = Cr_object.remove_counters obj kind count in
  if was_suspended && not (suspended t obj)
  then
    queue_trigger
      t
      ~source_id:obj.id
      ~source_name:(Cr_object.name obj)
      ~controller:obj.owner
      ~label:"Suspend — cast without paying its mana cost"
      (Core
         (Cast_now
            { from_zone = `Source_in_exile
            ; filter = Any
            ; cost = Cr_mana_cost.zero
            ; put_lands = false
            }));
  removed
;;

let fire_step t step =
  let eval = evaluate_battlefield t in
  if Dsl.Trigger_event.equal_step step Upkeep
  then
    List.iter (player t t.active_seat).exile ~f:(fun id ->
      let obj = obj_exn t id in
      if suspended t obj
      then
        queue_trigger
          t
          ~source_id:id
          ~source_name:(Cr_object.name obj)
          ~controller:obj.owner
          ~label:"Suspend — remove a time counter"
          (Core (Counters (On_source (Exile, Generic "time"), Const (-1)))));
  (* CR 603.7b. Consume the occurrence even when its source has gone.
     An explicit zone guard additionally requires the original visit.
     The abilities then join the ordinary APNAP trigger batch. *)
  let due, waiting =
    List.partition_tf t.delayed_triggers ~f:(fun delayed ->
      let tr = delayed.trigger in
      (match delayed.event with
       | Step s | Linked_step (s, _, _) -> Dsl.Trigger_event.equal_step s step
       | _ -> false)
      && Eval_filter.player
           (filter_context t ~eval ~controller:tr.controller ~source:(filter_source t tr.source))
           delayed.whose t.active_seat)
  in
  t.delayed_triggers <- waiting;
  (* Present the most recently created delayed ability first within
     one controller's batch. This fixes prompt indices, never the order
     of resolution, which that controller chooses under CR 603.3b. *)
  List.iter due ~f:(fun delayed ->
    let tr = delayed.Delayed_trigger.trigger in
    if delayed_eligible t delayed then
      t.pending_triggers <- tr :: t.pending_triggers);
  fire_matching_triggers t ~eval ~affected_seat:(Some t.active_seat)
    ~matches:(fun ctx -> function
      | Step_begins (when_, whose) ->
        Dsl.Trigger_event.equal_step step when_
        && (not (Player_rel.equal whose Active_player) || still_playing t t.active_seat)
        && Eval_filter.player ctx whose t.active_seat
      | _ -> false) ()
;;

let fire_spell t ~(item : stack_item) ~spent =
  let caster = item.controller in
  let plan, is_copy =
    match item.kind with
    | Spell { plan; origin = Cast_card | Cast_copy _ } -> plan, false
    | Spell { plan; origin = Spell_copy } -> plan, true
    | _ -> assert false
  in
  let obj, ev = spell_characteristics t ~controller:caster plan in
  let eval = evaluate_battlefield t in
  let additional_triggers = ref 0 in
  iter_statics t ~eval ~f:(fun ctx -> function
    | Additional_spell_triggers filter
      when Seat.equal ctx.controller caster && Eval_filter.matches ctx filter obj ev ->
      Int.incr additional_triggers
    | _ -> ());
  let prepared =
    match plan.face.kind with
    | Prepared_spell -> true
    | _ -> false
  in
  let p = player t caster in
  let previous = p.mana_spent_casting_this_turn in
  p.mana_spent_casting_this_turn <- previous + spent;
  if (not is_copy) && Evaluated_characteristics.is_creature ev
  then p.creature_spells_cast_this_turn <- p.creature_spells_cast_this_turn + 1;
  (* A delayed ability is independent of the permanent that made it. Only an actual cast
     consumes a next-spell trigger. *)
  if not is_copy
  then (
    let due, waiting =
      List.partition_tf t.delayed_triggers ~f:(fun d ->
        match d.event with
        | Next_cast_this_turn filter ->
          let tr = d.trigger in
          let ctx =
            filter_context
              ~source:(filter_source t tr.source)
              t
              ~eval
              ~controller:tr.controller
          in
          Eval_filter.player ctx d.whose caster && Eval_filter.matches ctx filter obj ev
        | _ -> false)
    in
    t.delayed_triggers <- waiting;
    List.iter due ~f:(fun d ->
      if delayed_eligible t d
      then
        t.pending_triggers
        <- { d.trigger with subject = Some (Event_spell (item, None)) }
           :: t.pending_triggers));
  fire_matching_triggers
    t
    ~eval
    ~spell_event:item
    ~additional_triggers:!additional_triggers
    ?casting:(Option.some_if ((not is_copy) && not prepared) (obj, ev))
    ~trigger_amount:spent
    ~affected_seat:(Some caster)
    ~amount_for:(fun _ -> function
      | Cast_spell { amount = `Mana_value; _ } -> ev.mana_value
      | Cast_spell { amount = `Earlier_instants_sorceries; _ } ->
        p.instants_sorceries_cast
        - Bool.to_int
            ((not is_copy)
             && List.exists ev.types ~f:(function
               | Instant | Sorcery -> true
               | _ -> false))
      | _ -> spent)
    ~matches:(fun ctx -> function
      | Cast_spell
          { caster = who
          ; filter
          ; nth_this_turn
          ; origin
          ; expend
          ; without_mana
          ; include_copies
          ; _
          } ->
        ((not is_copy) || include_copies)
        && (match origin with
            | `Anywhere -> true
            | `Prepared -> (not is_copy) && prepared
            | `Outside_hand -> (not is_copy) && not (Zone.equal plan.from_zone Hand)
            | `From zone -> (not is_copy) && Zone.equal plan.from_zone zone)
        && Option.value_map expend ~default:true ~f:(fun n ->
          previous < n && n <= previous + spent)
        && ((not without_mana) || spent = 0)
        && Option.value_map nth_this_turn ~default:true ~f:(fun nth ->
          (not is_copy) && (player t caster).spells_cast_this_turn = nth)
        && Eval_filter.player ctx who caster
        && Eval_filter.matches
             { ctx with x = Option.value plan.chosen_x ~default:0 }
             filter
             obj
             ev
      | _ -> false)
    ();
  !additional_triggers
;;

let fire_library_action t ~controller ~surveil =
  fire_matching_triggers
    t
    ~eval:(evaluate_battlefield t)
    ~matches:(fun ctx -> function
      | Player_action (action, who) ->
        Eval_filter.player ctx who controller
        &&
          (match action with
          | `Roll | `Roll_to_visit -> false
          | `Either -> true
          | `Scry -> not surveil
          | `Surveil -> surveil)
      | _ -> false)
    ()
;;

let fire_blocks t blocks =
  List.iter blocks ~f:(fun (b : Action.Block_assignment.t) ->
    let obj = obj_exn t b.attacker in
    if is_bearer t obj && (player t obj.controller).ring_level >= 3
    then
      queue_trigger
        t
        ~source_id:obj.id
        ~source_name:(Cr_object.name obj)
        ~controller:obj.controller
        ~linked:[ track_source (obj_exn t b.blocker) ]
        ~label:"Ring-bearer becomes blocked"
        (Core
           (Schedule_delayed_trigger
              { event = Linked_step (End_combat, Battlefield, `Event)
              ; whose = Any
              ; controller = Controller
              ; source_zone = None
              ; label = "Sacrifice the blocking creature"
              ; body = Move_object (Linked `Sacrifice)
              })))
;;

let fire_attacks t ~controller attacks =
  if not (List.is_empty attacks) then (player t controller).attacked_this_turn <- true;
  let eval = evaluate_battlefield t in
  let defending_player (attack : Action.Attack_assignment.t) =
    not (Map.mem t.combat.walker_targets attack.attacker)
  in
  let count ctx defending =
    List.count attacks ~f:(fun attack ->
      Option.value_map defending ~default:true ~f:(fun who ->
        defending_player attack && Eval_filter.player ctx who attack.defender))
  in
  List.iter attacks ~f:(fun attack ->
    let obj = obj_exn t attack.attacker in
    let ev = Map.find_exn eval obj.id in
    if is_bearer t obj && (player t controller).ring_level >= 2
    then
      queue_trigger
        t
        ~source_id:obj.id
        ~source_name:ev.name
        ~controller
        ~label:"Ring-bearer attacks — draw and discard"
        (Core
           (Sequence
              [ Draw (Controller, Const 1)
              ; Discard { who = Controller; count = Const 1; filter = Any }
              ]));
    let first = not obj.attacked_this_turn in
    obj.attacked_this_turn <- true;
    (* CR 603.7b. A duration keeps the listener installed, but each attacker
       generates a separate trigger bound to that battlefield visit. *)
    List.iter t.delayed_triggers ~f:(fun delayed ->
      match delayed.event with
      | Visit_chosen _
      | Linked_step _
      | Step _
      | Next_cast_this_turn _
      | Tapped_for_mana_this_turn _
      | Combat_damage_this_combat _ -> ()
      | Attacks_until_next_turn { include_planeswalkers } ->
        let tr = delayed.trigger in
        if (include_planeswalkers || defending_player attack)
           && delayed_eligible t delayed
           && Eval_filter.player
                (filter_context t ~eval ~controller:tr.controller ~source:(filter_source t tr.source))
                delayed.whose attack.defender
        then
          let occurrence =
            { tr with subject = Some (Event_permanent (track_source obj)); affected_seat = Some ev.controller }
          in
          t.pending_triggers <- occurrence :: t.pending_triggers);
    List.iter ev.granted_abilities ~f:(function
      | Create_on_attack which ->
        let token = Dsl.Token_spec.predefined which in
        queue_trigger t ~controller:ev.controller ~source_id:obj.id ~source_name:ev.name
          ~label:("Create " ^ token.name)
          (Core (Create_token { who = Controller; tokens = `Batch [ token ]; count = Const 1 }))
      | _ -> ());
    fire_matching_triggers t ~eval ~affected_seat:(Some attack.defender) ~matches:(fun ctx -> function
      | Attacks { attacker = Some filter; player; minimum; first_time; defending; _ } ->
        (not first_time || first)
        && Eval_filter.player ctx player controller
        && Option.value_map defending ~default:true ~f:(fun who ->
             defending_player attack && Eval_filter.player ctx who attack.defender)
        && count ctx defending >= minimum
        && Eval_filter.matches ctx filter obj ev
      | _ -> false) ());
  List.filter attacks ~f:defending_player
  |> List.map ~f:(fun attack -> attack.defender)
  |> List.stable_dedup ~compare:Seat.compare
  |> List.iter ~f:(fun defender ->
    fire_matching_triggers t ~eval ~affected_seat:(Some defender) ~matches:(fun ctx -> function
      | Attacks { attacker = None; per_player = true; player; defending; minimum; _ } ->
        Eval_filter.player ctx player controller
        && Option.value_map defending ~default:true ~f:(fun who -> Eval_filter.player ctx who defender)
        && count ctx defending >= minimum
      | _ -> false) ());
  fire_matching_triggers t ~eval ~affected_seat:(Some controller)
    ~amount_for:(fun ctx -> function
      | Attacks { attacker = None; defending; _ } -> count ctx defending
      | _ -> 0)
    ~matches:(fun ctx -> function
      | Attacks { attacker = None; per_player = false; player; minimum; defending; _ } ->
        Eval_filter.player ctx player controller && count ctx defending >= minimum
      | _ -> false) ()
;;

(* CR 603.2c, 603.10a. Look back before the entire event. A "one or
   more" graveyard departure is one occurrence per graveyard, and the
   source being reanimated cannot see its own departure. *)
let graveyard_departures t cards =
  let cards = List.filter cards ~f:(fun (obj : Cr_object.t) ->
    Zone.equal obj.zone Graveyard && not obj.is_token)
  in
  if not (List.is_empty cards) then (
    let eval = evaluate_battlefield t in
    List.iter (all_seats t) ~f:(fun owner ->
      let group = List.filter cards ~f:(fun obj -> Seat.equal obj.owner owner) in
      if not (List.is_empty group) then
        fire_matching_triggers t ~eval ~matches:(fun ctx -> function
          | Graveyard_move (`Leaving, who, filter) ->
            Eval_filter.player ctx who owner && List.exists group ~f:(fun obj ->
              Eval_filter.matches ctx filter obj (characteristics t obj))
          | _ -> false) ()))
;;

let remove_from_zone t obj =
  graveyard_departures t [ obj ];
  unlink_from_zone t obj
;;

let changes_control (eff : Cr_layers.Continuous_effect.t) =
  match eff.modification with Set_controller _ -> true | _ -> false
;;

(* The caller takes the layer snapshot before changing zones or phasing.
   Return whether removing these effects requires recomputing control. *)
let filter_effects t ~f =
  let remaining, ended = List.partition_tf t.active_effects ~f in
  t.active_effects <- remaining;
  prune_effect_provenance t;
  List.exists ended ~f:changes_control
;;

let survives_departure ~leaves (eff : Cr_layers.Continuous_effect.t) =
  let target_leaves =
    match eff.filter with Specific id -> leaves id | _ -> false
  in
  not target_leaves
  && not (Duration.equal eff.duration While_source_on_battlefield
          && Option.exists eff.source_id ~f:leaves)
;;

let mirror_ring t seat eff amount =
  if Seat.equal seat t.active_seat
     && has_active_static t ~controller:seat (Dsl.Static_def.equal (Special Mirror_turn_draw_and_life))
  then (
    let eval = evaluate_battlefield t in
    List.iter t.battlefield ~f:(fun id ->
      match Map.find eval id with
      | Some ev when has_static t ev (Special Mirror_turn_draw_and_life)
                     && not (obj_exn t id).phased_out && not (Seat.equal ev.controller seat) ->
        queue_trigger t ~source_id:id ~source_name:ev.name ~controller:ev.controller
          ~label:ev.name ~trigger_amount:amount eff
      | _ -> ()))
;;

let fire_life_change t seat kind amount =
  fire_matching_triggers t ~eval:(evaluate_battlefield t) ~trigger_amount:amount
    ~affected_seat:(Some seat) ~matches:(fun ctx -> function
      | Life_change (who, change) ->
        (Poly.equal kind change ||
         (Poly.equal change `First_gain && Poly.equal kind `Gain &&
          (player t seat).life_gained_this_turn = amount))
        && Eval_filter.player ctx who seat
      | _ -> false) ()
;;

let gain_life t seat amount ~reason =
  let p = player t seat in
  let final_amt = adjusted_life_gain t seat amount in
  if final_amt > 0 then (
    let old_life = p.life in
    let new_life = old_life + final_amt in
    p.life <- new_life;
    mirror_ring t seat (Core (Gain_life (Controller, Trigger_amount))) final_amt;
    p.life_gained_this_turn <- p.life_gained_this_turn + final_amt;
    ignore
      (emit t (Life_changed { seat; old_life; new_life; reason; cause = Life_gain })
       : Ids.Event_seq.t);
    fire_life_change t seat `Gain final_amt)
;;

let lose_life
  t
  seat
  amount
  ~reason
  ?(is_payment = false)
  ?(cause : Event.Life_change_cause.t option)
  ()
  =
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
      let resolved_cause =
        match cause with
        | Some c -> c
        | None ->
          if is_payment
          then Event.Life_change_cause.Life_payment
          else (
            match t.resolving_stack_context with
            | Some { resolving = { origin_stack_id = sid; controller = actor; card_name = sname; _ }; _ } when not (Seat.equal actor seat) ->
              Event.Life_change_cause.Effect_life_loss
                { actor; source_name = sname; stack_id = Some sid }
            | _ -> Event.Life_change_cause.Unattributed)
      in
      ignore
        (emit
           t
           (Life_changed { seat; old_life; new_life; reason; cause = resolved_cause })
         : Ids.Event_seq.t);
      if is_payment then fire_life_change t seat `Pay final_amt;
      fire_life_change t seat `Lose final_amt
    | _ -> ())
;;

let chapters t ev =
  List.find_map (active_rules t ev).statics ~f:(function
    | Saga_chapters entries -> Some entries
    | _ -> None)
;;

let check_chapters t (obj : Cr_object.t) ev entries =
  let lore = Cr_object.counter_count obj (Generic "Lore") in
  let last = List.length entries in
  for n = obj.last_lore + 1 to Int.min last lore do
    queue_trigger t ~source_id:obj.id ~source_name:ev.Evaluated_characteristics.name
      ~controller:ev.controller ~is_chapter:true
      ~label:(sprintf "%s — chapter %d" ev.name n) (Core (List.nth_exn entries (n - 1)));
    if n = last then
      fire_matching_triggers t ~eval:(evaluate_battlefield t)
        ~matches:(fun ctx -> function
          | Final_chapter who -> Eval_filter.player ctx who ev.controller
          | _ -> false) ()
  done;
  obj.last_lore <- lore
;;

let advance_saga t (obj : Cr_object.t) =
  Option.iter (Map.find (evaluate_battlefield t) obj.id) ~f:(fun ev ->
    if List.mem ev.subtypes Saga ~equal:Subtype.equal then (
      add_counters t [ obj ] (Generic "Lore") 1;
      Option.iter (chapters t ev) ~f:(check_chapters t obj ev)))
;;

let untap_permanent t (obj : Cr_object.t) =
  if obj.tapped && Zone.equal obj.zone Battlefield then
    if Cr_object.counter_count obj Stun > 0
    then ignore (Cr_object.remove_counters obj Stun 1 : int)
    else (
      obj.tapped <- false;
      fire_untap t obj)
;;

let attach_equipment ?before t (eq : Cr_object.t) target =
  if not (Option.equal Ids.Card_instance_id.equal eq.attached_to target)
  then (
    let eval = Option.value_or_thunk before ~default:(fun () -> evaluate_battlefield t) in
    (match eq.attached_to, Map.find eval eq.id with
     | Some old, Some ev when has_static t ev Sacrifice_when_unattached ->
       queue_trigger t ~source_id:eq.id ~source_name:ev.name ~controller:ev.controller
         ~label:(ev.name ^ " — sacrifice former wearer") ~subject:(Some (Permanent old))
         (Core (Move_object (Event_permanent Sacrifice)))
     | _ -> ());
    (* CR 701.3b–c. Re-equipping the same creature or detaching
       does not give the Equipment a new timestamp. *)
    if Option.is_some target then eq.refreshed_timestamp <- Some (next_ts t);
    eq.attached_to <- target)
;;

(* CR 110.2, 611.3a. Static effects can already apply on entry.
   Keep the entry controller as the base for subsequent layer evaluations. *)
let apply_entry_control t (obj : Cr_object.t) =
  if List.exists t.active_effects ~f:(fun eff -> eff.from_static_ability && changes_control eff)
  then (
    let controller = (Map.find_exn (evaluate_battlefield t) obj.id).controller in
    if not (Seat.equal obj.controller controller) then (
      obj.control_origin <- Some obj.controller;
      obj.controller <- controller))
;;

(* CR 603.6a. Tokens and cards see the same battlefield, including the
   entrant's power after continuous effects. "Another" excludes the source. *)
let entered t (obj : Cr_object.t) ~was_cast ~earlier =
  let eval = evaluate_battlefield t in
  let entrant = Map.find_exn eval obj.id in
  if has_static t entrant (Entry Prepared) then set_prepared t obj true;
  (* CR 122.6. Entering with counters is putting counters on the object.
     Wait for the whole group, including its static effects, to be present. *)
  if not (Map.is_empty obj.counters) then fire_counter_added t obj (Map.to_alist obj.counters);
  fire_matching_triggers t ~eval ~affected_seat:(Some entrant.controller) ~event_subject:(Some (Permanent obj.id))
    ~matches:(fun ctx -> function
      | Enters_battlefield { controller; filter; cast_only; once_per_batch } ->
        let matches (obj : Cr_object.t) was_cast =
          let ev = Map.find_exn eval obj.id in
          (not cast_only || was_cast) && Eval_filter.player ctx controller ev.controller
          && Eval_filter.matches ctx filter obj ev
        in
        matches obj was_cast
        && not (once_per_batch && List.exists earlier ~f:(fun (o, cast) -> matches o cast))
      | _ -> false) ();
  if Evaluated_characteristics.is_creature entrant then
  List.iter t.battlefield ~f:(fun id ->
    let source = obj_exn t id in
    match Map.find eval id with
    | Some ev when not (Ids.Card_instance_id.equal id obj.id)
                   && Seat.equal ev.controller entrant.controller
                   && not ev.abilities_removed && not source.phased_out
                   && Evaluated_characteristics.has_keyword ev Soulbond
                   && Option.is_none source.paired_with && Evaluated_characteristics.is_creature ev ->
      queue_trigger t ~source_id:id ~source_name:ev.name ~controller:ev.controller
        ~label:"Soulbond" ~subject:(Some (Permanent obj.id)) (Core (Pair `Event_subject))
    | _ -> ())
;;

let entered_together t entries =
  ignore (List.fold entries ~init:[] ~f:(fun earlier ((obj, was_cast) as pair) ->
    entered t obj ~was_cast ~earlier;
    pair :: earlier) : (Cr_object.t * bool) list)
;;

(* CR 706.6. Only an actual, nonignored result produces an occurrence. A visit and all its
   individual triggered abilities join one APNAP batch. *)
let publish_roll t (r : Z.roll) result =
  let visit =
    match r.purpose with
    | Visit -> true
    | Effect_result | Entering _ -> false
  in
  ignore
    (filter_effects t ~f:(fun eff ->
       not (Duration.equal eff.duration (Until_end_of_turn_or_roll result)))
     : bool);
  let eval = evaluate_battlefield t in
  let visited =
    if not visit
    then []
    else
      List.filter_map t.battlefield ~f:(fun id ->
        match Map.find eval id with
        | Some ev
          when Seat.equal ev.controller r.roller
               && List.mem ev.subtypes Attraction ~equal:Subtype.equal
               && List.mem (Deck.attraction_lights ev.name) result ~equal:Int.equal ->
          Some (obj_exn t id, ev)
        | _ -> None)
  in
  let p = player t r.roller in
  p.visits_this_turn <- p.visits_this_turn + List.length visited;
  let attractions =
    List.map visited ~f:(fun (_, ev) -> ev.Evaluated_characteristics.name)
  in
  if visit then p.last_visit <- Some { rolls = r.rolls; result; attractions };
  ignore
    (emit
       t
       (Dice_rolled
          { seat = r.roller
          ; sides = r.sides
          ; rolls = r.rolls
          ; result
          ; visit
          ; attractions
          })
     : Ids.Event_seq.t);
  fire_matching_triggers
    t
    ~eval
    ~trigger_amount:result
    ~affected_seat:(Some r.roller)
    ~matches:(fun ctx -> function
      | Player_action (`Roll, who) -> Eval_filter.player ctx who r.roller
      | Player_action (`Roll_to_visit, who) ->
        visit && Eval_filter.player ctx who r.roller
      | _ -> false)
    ();
  List.iter visited ~f:(fun (obj, _) ->
    fire_object_event
      t
      ~eval
      obj
      ~filter_of:(function
        | Object_action (`Visit, f) -> Some f
        | _ -> None)
      ();
    List.iter t.delayed_triggers ~f:(fun delayed ->
      match delayed.event with
      | Visit_chosen _ when delayed_eligible t delayed ->
        let tr = delayed.trigger in
        let ctx = filter_context t ~eval ~source:obj ~controller:tr.controller in
        if Ids.Card_instance_id.equal tr.source.source_id obj.id
           && Eval_filter.player ctx delayed.whose r.roller
        then t.pending_triggers <- tr :: t.pending_triggers
      | _ -> ()))
;;

(* CR 603.6a, 613.7m. Prepare replacements for every entrant, then
   collect relative timestamps. Nothing enters until the group is ready. *)
let place_entries t entries =
  let object_of (entry : Z.entry) = obj_exn t entry.request.card in
  graveyard_departures t (List.map entries ~f:object_of);
  List.iter entries ~f:(fun entry ->
    let obj = object_of entry in
    unlink_from_zone t obj;
    obj.exiled_by <- None;
    if Option.is_some entry.back_face then obj.copy_of <- entry.back_face;
    obj.chosen_mode <- entry.chosen_mode;
    obj.zone <- Battlefield;
    obj.stack_exit <- Normal;
    obj.controller <- entry.entering_controller;
    obj.visibility <- (if obj.face_down then Only [ obj.controller ] else Public);
    obj.timestamp <- next_ts t;
    refresh_public_id_timestamp t obj;
    obj.tapped <- entry.tapped;
    obj.entered_this_turn <- true;
    obj.summoning_sick <- true;
    obj.attached_to <- entry.request.attach_to;
    List.iter entry.extra_counters ~f:(fun (k, n) -> Cr_object.add_counters obj k n);
    t.battlefield <- obj.id :: t.battlefield);
  List.iter entries ~f:(fun entry -> apply_entry_control t (object_of entry));
  entered_together t (List.map entries ~f:(fun entry -> object_of entry, entry.request.was_cast))
;;

let describe_entry t ~viewer (entry : Z.entry) =
  let id = entry.request.card in
  sprintf
    "%s (#%d)"
    (Cr_object.name (obj_exn t id))
    (Ids.Card_instance_id.to_int (projected_id t ~viewer id))
;;

let rec order_entries t (order : Z.entry_order) =
  match order.groups with
  | [] -> place_entries t (List.rev order.ordered_rev)
  | (seat, group) :: groups ->
    let order = { order with groups } in
    (match group with
     | [] | [ _ ] ->
       order_entries
         t
         { order with ordered_rev = List.rev_append group order.ordered_rev }
     | _ ->
       let question = "Order your entering permanents by timestamp, oldest first." in
       choose_order
         t
         seat
         (question_with_prior order.announced question)
         group
         ~describe:(describe_entry t ~viewer:(Some seat))
         (Zone_choice (Order_entries (order, seat, group))))
;;

let rec prepare_entries t (batch : Z.batch) =
  if not (defer_if_suspended t (Zone_step (Prepare_entries batch)))
  then (
    match batch.remaining with
    | request :: remaining ->
      prepare_entry t { batch with remaining } request ~controller_chosen:false
    | [] ->
      (match List.rev batch.prepared_rev with
       | [] -> ()
       | [ _ ] as entries -> place_entries t entries
       | entries ->
         let groups =
           List.map (apnap_order_in_game t ~active:t.active_seat) ~f:(fun seat ->
             ( seat
             , List.filter entries ~f:(fun entry ->
                 Seat.equal entry.entering_controller seat) ))
         in
         order_entries t { groups; announced = []; ordered_rev = [] }))

and finish_entry t (batch : Z.batch) (entry : Z.entry) =
  (* CR 616.1. The controller may order a tap replacement before or
     after an untap replacement. A plain instruction to put the card
     onto the battlefield tapped isn't a competing replacement. *)
  if entry.untap_replacement && entry.tapped then
    choose_one ~replacement:(Entry entry.request.card) t entry.entering_controller
      ("Order entry effects for " ^ Cr_object.name (obj_exn t entry.request.card))
      [ "Enter untapped"; "Enter tapped" ]
      (Zone_choice (Entry_tap_order (batch, entry)))
  else prepare_entries t { batch with prepared_rev = entry :: batch.prepared_rev }

and rolled_entry t (r : Z.roll) result batch (entry : Z.entry) first =
  publish_roll t r result;
  match first with
  | None ->
    Option.iter
      (Cr_engine_dice.start
         t
         ~roller:r.roller
         ~sides:r.sides
         (Entering (batch, entry, Some result)))
      ~f:(fun (r, n) -> rolled_entry t r n batch entry (Some result))
  | Some power ->
    let face = Cr_object.current_face (obj_exn t entry.request.card) in
    let back_face =
      Some (Printed_characteristics.with_power_toughness face power result)
    in
    finish_entry t batch { entry with back_face }

and prepare_entry t batch (request : Z.entrant) ~controller_chosen =
  let { Z.card; controller; attach_to; force_tapped; back_land; was_cast = _ } = request in
  let obj = obj_exn t card in
  (* CR 712.9. Choose the face before applying entry replacements. The actual card still
     has its front face in the source zone. *)
  let face =
    match back_land with
    | None -> Cr_object.current_face obj
    | Some side ->
      let subtypes = List.map side.land_types ~f:(fun ty -> Subtype.Basic ty) in
      Printed_characteristics.of_oracle
        ~subtypes
        (Dsl.Face_def.land_oracle (off_battlefield_face obj) side)
  in
  let entrant =
    evaluate_entry
      t
      { obj with
        zone = Battlefield
      ; controller
      ; timestamp = t.next_timestamp
      ; attached_to = attach_to
      ; copy_of = Some face
      }
  in
  let def = active_rules t entrant in
  let etb_cond =
    match back_land with
    | None -> def.land_etb
    | Some side -> side.etb
  in
  let eff_types, removed = entrant.types, entrant.abilities_removed in
  let etb_cond = if removed then Dsl.Land_etb_condition.Always_untapped else etb_cond in
  let eval = evaluate_battlefield t in
  let untap = ref false in
  let entering = { obj with zone = Battlefield; controller } in
  let check_untap ctx (rule : Dsl.Static_def.t) =
    match rule with
    | Entry (Untapped f) when Eval_filter.matches ctx f entering entrant -> untap := true
    | _ -> ()
  in
  iter_statics t ~eval ~f:check_untap;
  List.iter def.statics ~f:(check_untap (filter_context ~source:entering t ~eval ~controller));
  let base_tapped =
    (force_tapped && not !untap)
    ||
    match etb_cond with
    | Always_untapped | Untapped_if_reveal _ | Shock_pay_2_life | Bolt_pay_3_life -> false
    | Always_tapped -> true
    | Untapped_first_turns n ->
      not (Seat.equal controller t.active_seat) || (player t controller).turns_taken > n
    | Untapped_if_two_or_more_opponents ->
      List.length (opponents_in_game t controller) < 2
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
        && Evaluated_characteristics.is_land ev
        && ev.is_basic)
      < 2
    | Untapped_if_control (filter, minimum) ->
      let ctx = filter_context ~source:obj t ~eval ~controller in
      Map.counti eval ~f:(fun ~key:id ~data:ev ->
        Seat.equal ev.controller controller && Eval_filter.matches ctx filter (obj_exn t id) ev)
      < minimum
  in
  (* A payment or reveal only avoids this land's own tap instruction. Keep any independent
     tap from the putting effect or a replacement. *)
  let rules = collect_replacement_rules t ~entrant:(obj.id, entrant) () in
  let etb_ev =
    Cr_replacement.Event_kind.Enters_battlefield
      { obj_id = obj.id
      ; controller
      ; types = eff_types
      ; tapped = base_tapped
      ; extra_counters = []
      }
  in
  let tapped_for_other_reason, final_ctrl, extra_counters =
    match Cr_replacement.apply ~rules etb_ev with
    | Proceed { event = Enters_battlefield { tapped; controller; extra_counters; _ }; _ }
      -> tapped, controller, extra_counters
    | _ -> base_tapped, controller, []
  in
  let entry : Z.entry =
    { request
    ; entering_controller = final_ctrl
    ; untap_replacement = !untap
    ; back_face = Option.some_if (Option.is_some back_land) face
    ; tapped = tapped_for_other_reason
    ; extra_counters
    ; chosen_mode = None
    }
  in
  (* CR 616.1b, 616.1f. The chosen controller determines subsequent replacements. *)
  let replacement = Entry obj.id in
  if (not controller_chosen)
     && (not removed)
     && List.mem def.statics (Entry Under_opponent_control) ~equal:Dsl.Static_def.equal
  then (
    let opponents = opponents_in_game t controller in
    choose_one
      ~replacement
      t
      controller
      "Choose the entering permanent's controller"
      (List.map opponents ~f:Seat.to_string)
      (Zone_choice (Entry_controller (batch, request, opponents))))
  else (
    match if removed then None else Dsl.Static_def.entry_choices def.statics with
    | None ->
      (match
         List.find_map def.statics ~f:(function
           | Entry (Roll_base_pt sides) when not removed -> Some sides
           | _ -> None)
       with
       | None -> land_entry t batch entry etb_cond entrant.name
       | Some sides ->
         Option.iter
           (Cr_engine_dice.start
              t
              ~roller:final_ctrl
              ~sides
              (Entering (batch, entry, None)))
           ~f:(fun (r, n) -> rolled_entry t r n batch entry None))
    | Some options ->
      choose_one
        ~replacement
        t
        final_ctrl
        entrant.name
        options
        (Zone_choice (Entry_mode (batch, entry, etb_cond, entrant.name))))

and land_entry t batch (entry : Z.entry) (cond : Dsl.Land_etb_condition.t) name =
  let obj = obj_exn t entry.request.card in
  let replacement = Entry obj.id in
  let seat = entry.entering_controller in
  let p = player t seat in
  (* CR 614.12a–b, 119.4. Check affordability just before asking. Paying does not remove
     any independent effect making this land enter tapped. *)
  match cond with
  | Shock_pay_2_life | Bolt_pay_3_life ->
    let amount =
      match cond with
      | Shock_pay_2_life -> 2
      | _ -> 3
    in
    let can_pay =
      p.alive
      && p.life >= amount
      &&
      match
        Cr_replacement.apply
          ~rules:(collect_replacement_rules t ())
          (Lose_life { seat; amount })
      with
      | Proceed _ -> true
      | Prevented _ -> false
    in
    if not can_pay
    then finish_entry t batch { entry with tapped = true }
    else (
      let pay =
        if entry.tapped
        then sprintf "Pay %d life (still enters tapped)" amount
        else sprintf "Pay %d life to enter untapped" amount
      in
      choose_one
        ~replacement
        t
        seat
        name
        [ "Enter tapped"; pay ]
        (Zone_choice (Entry_life (batch, entry, name, amount))))
  | Untapped_if_reveal types ->
    let ctx =
      filter_context t ~eval:(evaluate_battlefield t) ~controller:seat ~source:obj
    in
    let eligible =
      List.filter p.hand ~f:(fun id ->
        let card = obj_exn t id in
        (not (Ids.Card_instance_id.equal id obj.id))
        && Eval_filter.matches
             ctx
             (And
                [ Has_type Land
                ; Or (List.map types ~f:(fun ty -> Object_filter.Has_basic_land_type ty))
                ])
             card
             (characteristics t card))
    in
    let prompt =
      if entry.tapped
      then "reveal a card? (still enters tapped)"
      else "reveal a card to enter untapped?"
    in
    if List.is_empty eligible
    then finish_entry t batch { entry with tapped = true }
    else
      choose_cards
        ~replacement
        t
        seat
        (name ^ " — " ^ prompt)
        ~min:0
        ~max:1
        eligible
        (Zone_choice (Entry_reveal (batch, entry, types, eligible)))
  | _ -> finish_entry t batch entry
;;

let enter_battlefield_object t (obj : Cr_object.t) ~controller ?attach_to ?(force_tapped = false)
    ?(was_cast = Zone.equal obj.zone Stack) ?back_land () =
  let request : Z.entrant = { card = obj.id; controller; attach_to; force_tapped; was_cast; back_land } in
  prepare_entries t { prepared_rev = []; remaining = [ request ] }
;;

let enter_battlefield_batch t ?(force_tapped = false) objects =
  let remaining =
    List.map objects ~f:(fun ((obj : Cr_object.t), controller, attach_to) ->
      { Z.card = obj.id; controller; attach_to; force_tapped; was_cast = Zone.equal obj.zone Stack; back_land = None })
  in
  prepare_entries t { prepared_rev = []; remaining }
;;

let enter_battlefield_together t ?force_tapped objects =
  enter_battlefield_batch t ?force_tapped
    (List.map objects ~f:(fun (obj, controller) -> obj, controller, None))
;;

(* CR 603.6c, 603.10d. A permanent leaving the game also leaves its
   controller's control. Only a phased-in object can trigger, and the
   controller and abilities are those from immediately before the event. *)
let fire_departure_triggers t ~before (obj : Cr_object.t) =
  fire_object_event t ~eval:before obj ~trigger_amount:(Cr_object.counter_count obj Quest)
    ~filter_of:(function Leaves_battlefield filter -> Some filter | _ -> None) ();
  fire_lose_control t ~eval:before obj
;;

let leaving_battlefield t ~before (obj : Cr_object.t) =
  if is_bearer t obj then (player t obj.controller).ring_bearer <- None;
  t.phased_static_grants <- Map.remove t.phased_static_grants obj.id;
  (* CR 702.95e. A returning partner can immediately trigger soulbond again. *)
  Option.iter obj.paired_with ~f:(fun id -> (obj_exn t id).paired_with <- None);
  (* CR 701.3d, 704.5m. Detach before the zone change, even if the card will
     return or a land search suspends resolution before the next SBA check.
     Wargear remembers this wearer. *)
  attach_equipment ~before t obj None;
  List.iter t.battlefield ~f:(fun id ->
    let attachment = obj_exn t id in
    if Option.equal Ids.Card_instance_id.equal attachment.attached_to (Some obj.id)
    then attach_equipment ~before t attachment None)
;;

(* CR 303.4f. Enchant restrictions apply on entry and while attached.
   Choosing what a returning Aura enchants does not target it. *)
let rec return_auras t (returns : Z.aura_returns) =
  if not (defer_if_suspended t (Zone_step (Return_auras returns)))
  then (
    match returns.auras with
    | [] ->
      List.filter_map returns.cards ~f:(fun id ->
        let card = obj_exn t id in
        let attach_to = Map.find returns.attachments id in
        if Option.is_some attach_to
           || Option.is_none
                (Dsl.Spell.enchant (lookup_def t (off_battlefield_face card)).spell)
        then Some (card, Option.value returns.under_control ~default:card.owner, attach_to)
        else None)
      |> enter_battlefield_batch t
    | (id, spec) :: auras ->
      let card = obj_exn t id in
      let controller = Option.value returns.under_control ~default:card.owner in
      let candidates =
        Map.filteri (evaluate_battlefield t) ~f:(fun ~key:id ~data:ev ->
          matches_permanent t ~caster:controller ~source:card spec (obj_exn t id) ev)
        |> Map.keys
      in
      let returns = { returns with auras } in
      (match candidates with
       | [] -> return_auras t returns
       | _ ->
         choose_cards
           ~replacement:(Entry id)
           t
           controller
           ("Choose what " ^ Cr_object.physical_name card ^ " enchants")
           ~min:1
           ~max:1
           candidates
           (Zone_choice (Aura_attachment (returns, id, candidates)))))
;;

let put_permanent_under_control t ~controller (obj : Cr_object.t) =
  let auras = Dsl.Spell.enchant (lookup_def t (off_battlefield_face obj)).spell
    |> Option.value_map ~default:[] ~f:(fun spec -> [ obj.id, spec ]) in
  return_auras t { cards = [ obj.id ]; auras; under_control = Some controller
                 ; attachments = Ids.Card_instance_id.Map.empty }
;;

let return_exiled_cards t cards =
  (* CR 303.4f–g. Choose before any of the cards enter. *)
  let auras =
    List.concat_map (apnap_order_in_game t ~active:t.active_seat) ~f:(fun seat ->
      List.filter_map cards ~f:(fun (card : Cr_object.t) ->
        if Seat.equal seat card.owner
        then
          Option.map
            (Dsl.Spell.enchant (lookup_def t (off_battlefield_face card)).spell)
            ~f:(fun spec -> card.id, spec)
        else None))
  in
  List.iter cards ~f:(fun card -> card.exiled_by <- None);
  return_auras
    t
    { cards = List.map cards ~f:(fun card -> card.id)
    ; auras
    ; attachments = Ids.Card_instance_id.Map.empty
    ; under_control = None
    }
;;

(* CR 610.3, 111.8. Return the surviving cards together, including when Grasp leaves the
   game along with its owner (CR 800.4a). Each owner makes entry choices in APNAP order
   (CR 616.1). *)
let return_linked_exiles t sources =
  if not (List.is_empty sources) then
    apnap_order_in_game t ~active:t.active_seat
    |> List.concat_map ~f:(fun seat ->
      (player t seat).exile
      |> List.filter_map ~f:(fun id ->
        let obj = obj_exn t id in
        Option.some_if
          (not obj.is_token && Option.exists obj.exiled_by ~f:(fun source ->
             List.mem sources source ~equal:Ids.Card_instance_id.equal))
          obj)
      |> List.sort ~compare:(fun a b ->
        match Int.compare a.timestamp b.timestamp with
        | 0 -> Ids.Card_instance_id.compare a.id b.id
        | c -> c))
    |> function
    | [] -> ()
    | cards -> return_exiled_cards t cards
;;

(* CR 603.6c, 603.10a. Inspect attachments, controllers and abilities
   before the death, including sources that die in the same event. *)
let death_triggers t ~before (dying : Cr_object.t) =
  t.permanents_to_graveyard_this_turn <- t.permanents_to_graveyard_this_turn + 1;
  if Evaluated_characteristics.is_creature (Map.find_exn before dying.id)
  then t.creatures_died_this_turn <- t.creatures_died_this_turn + 1;
  fire_object_event t ~eval:before dying
    ~filter_of:(function Dies filter -> Some filter | _ -> None) ()
;;

let destination ~rules (obj : Cr_object.t) to_zone =
  if Zone.equal obj.zone Battlefield
     && (not (Zone.equal to_zone Battlefield))
     && Cr_object.is_attraction_card obj
  then Zone.Junkyard
  else
  let ev =
    Cr_replacement.Event_kind.Zone_change
      { obj_id = obj.id; owner = obj.owner; is_commander = obj.is_commander
      ; from_zone = obj.zone; to_zone }
  in
  match Cr_replacement.apply ~rules ev with
  | Proceed { event = Zone_change { to_zone = tz; _ }; _ } -> tz
  | _ -> to_zone
;;

let graveyard_arrivals t (cards : Cr_object.t list) =
  if not (List.is_empty cards)
  then (
    let eval = evaluate_battlefield t in
    let has_watcher =
      List.exists t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some obj, Some ev when (not obj.phased_out) && not ev.abilities_removed ->
          List.exists (active_rules t ev).triggers ~f:(fun trig ->
            match trig.event with
            | Graveyard_move (`Entering, _, _) -> true
            | _ -> false)
        | _ -> false)
    in
    if has_watcher
    then (
      let world = filter_world t eval in
      List.iter cards ~f:(fun card ->
        let card_ev =
          if Zone.equal card.zone Graveyard
          then (
            match world.graveyard_entry card.owner card.id with
            | Some (_, resolved_ev) -> resolved_ev
            | None -> characteristics t card)
          else characteristics t card
        in
        fire_matching_triggers
          t
          ~eval
          ~world
          ~affected_seat:(Some card.owner)
          ~matches:(fun ctx -> function
            | Graveyard_move (`Entering, who, filter) ->
              Eval_filter.player ctx who card.owner
              && Eval_filter.matches ctx filter card card_ev
            | _ -> false)
          ())))
;;

let graveyard_arrival t (card : Cr_object.t) = graveyard_arrivals t [ card ]

let move_one
  t
  ~before
  (obj : Cr_object.t)
  ~(to_zone : Zone.t)
  ?(to_top = true)
  ?(from_destroy = false)
  ?(is_cost = false)
  ?(skip_library_unlink = false)
  ?activating
  ?prepared_destination
  ?(on_departure = fun id -> return_linked_exiles t [ id ])
  ?(on_graveyard = graveyard_arrival t)
  ()
  =
  let from_zone = obj.zone in
  let final_to_zone =
    match prepared_destination with
    | Some zone -> zone
    | None -> destination ~rules:(collect_replacement_rules t ()) obj to_zone
  in
  (* Fire LTB / dies triggers while object is still leaving battlefield *)
  let leaving_bf = Zone.equal from_zone Battlefield in
  let was_attached_to = attachment t obj in
  if leaving_bf
     && (not from_destroy)
     && (not is_cost)
     && (Zone.equal final_to_zone Graveyard
         || Zone.equal final_to_zone Exile
         || Zone.equal final_to_zone Hand
         || Zone.equal final_to_zone Library
         || Zone.equal final_to_zone Junkyard
         || Zone.equal final_to_zone Command)
  then (
    match t.resolving_stack_context with
    | Some context when not (Seat.equal context.resolving.controller obj.owner) ->
      let deed = Event.Resolution_deed.Removed_permanent
          { victim = obj.owner; card_name = Cr_object.physical_name obj } in
      t.resolving_stack_context <- Some { context with deeds_rev = deed :: context.deeds_rev }
    | _ -> ());
  if leaving_bf
  then (
    (* A group has already discovered triggers for every departure. *)
    if Option.is_none prepared_destination then (
      if Zone.equal final_to_zone Graveyard then death_triggers t ~before obj;
      fire_departure_triggers t ~before obj);
    leaving_battlefield t ~before obj);
  unlink_from_zone ~skip_library_unlink t obj;
  (* CR 400.7: An object that changes zones becomes a new object with no memory of
     continuous effects targeting it (e.g., Zedruu Set_controller) or generated by it
     while on the battlefield (e.g., MDFC Copy_oracle). *)
  let control_ended =
    filter_effects t ~f:(survives_departure ~leaves:(Ids.Card_instance_id.equal obj.id))
  in
  let new_timestamp = next_ts t in
  if leaving_bf then (
    remember_source t obj ~characteristics:(Map.find before obj.id) ~was_attached_to
      ~became:new_timestamp ~activating);
  (* CR 712.6a and 708. Face-down and alternate faces revert on leaving play. *)
  retire_public_id t obj;
  Cr_object.reset_for_zone_change obj ~new_zone:final_to_zone ~new_timestamp;
  let owner_p = player t obj.owner in
  (match final_to_zone with
   | Library ->
     owner_p.library
     <- (if to_top then obj.id :: owner_p.library else owner_p.library @ [ obj.id ]);
     if obj.is_token then t.departed_tokens <- obj.id :: t.departed_tokens
   | Attraction_deck -> owner_p.attraction_deck <- obj.id :: owner_p.attraction_deck
   | Junkyard -> owner_p.junkyard <- obj.id :: owner_p.junkyard
   | Wishboard -> owner_p.wishboard <- obj.id :: owner_p.wishboard
   | Hand ->
     owner_p.hand <- obj.id :: owner_p.hand;
     if obj.is_token then t.departed_tokens <- obj.id :: t.departed_tokens
   | Battlefield -> t.battlefield <- obj.id :: t.battlefield
   | Graveyard ->
     owner_p.graveyard <- obj.id :: owner_p.graveyard;
     if obj.is_token
     then t.departed_tokens <- obj.id :: t.departed_tokens
     else on_graveyard obj
   | Exile ->
     owner_p.exile <- obj.id :: owner_p.exile;
     if obj.is_token then t.departed_tokens <- obj.id :: t.departed_tokens
   | Command ->
     owner_p.command_zone <- obj.id :: owner_p.command_zone;
     if obj.is_token then t.departed_tokens <- obj.id :: t.departed_tokens
   | Stack | Outside_game -> ());
  (* CR 610.3. The link was established at resolution. It survives a
     subsequent name change or loss of the ability that created it. *)
  if leaving_bf then on_departure obj.id;
  (* CR 903.9a: Commander entering graveyard or exile is eligible for return to CZ on next
     SBA *)
  if obj.is_commander
     && (Zone.equal final_to_zone Graveyard || Zone.equal final_to_zone Exile)
  then t.commanders_pending_cz_sba <- obj.id :: t.commanders_pending_cz_sba;
  final_to_zone, control_ended
;;

let battlefield_controller t ~eval =
  let active_effects = lazy (List.filter t.active_effects ~f:(is_effect_currently_active t)) in
  fun (obj : Cr_object.t) ->
    if obj.phased_out then
      Cr_layers.phased_controller obj ~active_effects:(Lazy.force active_effects)
        ?static_grants:(Map.find t.phased_static_grants obj.id)
    else (Map.find_exn eval obj.id : Evaluated_characteristics.t).controller
;;

(* CR 613.1b, 800.4a-c. Reconcile the stored controller with layer 2.
   Exile directly instead of briefly assigning a departed controller.
   Leave triggers use the last actual controller.
   Exiling a source can end another grant. Each pass removes at least one
   permanent, independent of the order in which the battlefield is stored. *)
let update_control t ~before =
  let rec settle before exiled =
    let after = evaluate_battlefield t in
    let controller_of = battlefield_controller t ~eval:after in
    let controllerless =
      List.filter_map t.battlefield ~f:(fun id ->
        let obj = obj_exn t id in
        let controller = controller_of obj in
        if not (player t controller).alive then Some obj
        else (
          if not (Seat.equal obj.controller controller) then (
            if (player t obj.controller).alive then
              fire_lose_control t ~eval:before obj;
            remove_from_combat t id;
            if is_bearer t obj then (player t obj.controller).ring_bearer <- None;
            if Option.is_none obj.control_origin then obj.control_origin <- Some obj.controller;
            obj.controller <- controller;
            obj.summoning_sick <- true);
          None))
    in
    match controllerless with
    | [] -> exiled
    | objects ->
      let exiled = List.fold objects ~init:exiled ~f:(fun ids obj ->
        ignore (move_one t ~before obj ~to_zone:Exile () : Zone.t * bool);
        Set.add ids obj.id)
      in
      settle after exiled
  in
  settle before Ids.Card_instance_id.Set.empty
;;

let move_object_to_zone t (obj : Cr_object.t) ~to_zone ?to_top ?from_destroy ?is_cost ?activating () =
  let before =
    if Zone.equal obj.zone Battlefield then evaluate_battlefield t
    else Ids.Card_instance_id.Map.empty
  in
  if not (Zone.equal to_zone Graveyard) then graveyard_departures t [ obj ];
  let dest, control_ended =
    move_one t ~before obj ~to_zone ?to_top ?from_destroy ?is_cost ?activating ()
  in
  if control_ended then ignore (update_control t ~before : Ids.Card_instance_id.Set.t);
  dest
;;

(* A table observer can see who is deciding. Treat hand and library as
   one hidden set so that prompt timing cannot distinguish their contents. *)
let hidden_commanders t seat =
  List.filter_map (player t seat).commanders ~f:(fun (id, _) ->
    let obj = obj_exn t id in
    match obj.zone with Hand | Library -> Some obj | _ -> None)
;;

(* CR 101.4, 903.9. Gather the decisions before a simultaneous event. A
   later player knows earlier public choices, but not cards in hidden zones.
   Both the public-zone SBA and hand/library replacement use the owner. *)
let ask_commander_destination t ~hidden ~during_sba announced (obj : Cr_object.t) zone decision =
  let name = Cr_object.physical_name obj in
  let dest = Zone.to_string zone in
  let question, alternative =
    if during_sba then
      sprintf "Move %s from %s to the command zone?" name dest, "Leave in " ^ dest
    else if hidden then
      (if List.length (player t obj.owner).commanders > 1
       then sprintf "If this move includes your commander %s, where should it go?" name
       else "If this move includes your commander, where should it go?"), "Put into " ^ dest
    else
      sprintf "Move %s to the command zone instead of your %s?" name dest, "Put into " ^ dest
  in
  choose_one ~suspend_sbas:true t obj.owner (question_with_prior announced question)
    [ "Command zone"; alternative ] (Zone_choice decision)
;;

let commander_notice (obj : Cr_object.t) zone return =
  sprintf
    "%s chose %s for %s."
    (Seat.to_string obj.owner)
    (if return then "command zone" else Zone.to_string zone)
    (Cr_object.physical_name obj)
;;

(* CR 404.3, 101.4b. Only cards arriving in the same graveyard count. Offer the former
   insertion order first. Collect all owners' choices before moving anything or creating a
   trigger for the event. *)
let graveyard_cards t moves seat =
  List.filter_map moves ~f:(fun (id, zone) ->
    let obj = obj_exn t id in
    Option.some_if
      (Zone.equal zone Graveyard && (not obj.is_token) && Seat.equal seat obj.owner)
      id)
;;

let graveyard_label t id =
  sprintf
    "%s (#%d)"
    (Cr_object.physical_name (obj_exn t id))
    (Ids.Card_instance_id.to_int id)
;;

let ask_graveyard_order t seat announced cards decision =
  let question = "Order your cards in the graveyard, top first." in
  choose_order
    t
    seat
    (question_with_prior announced question)
    (List.rev cards)
    ~describe:(graveyard_label t)
    (Zone_choice decision)
;;

let graveyard_order t seat cards indices =
  let chosen = select (List.rev cards) indices in
  (* CR 400.6, 708.9. Other players see a departing face only on the move. *)
  let public_label id =
    let obj = obj_exn t id in
    if obj.face_down
    then
      sprintf
        "Face-down creature (#%d)"
        (Ids.Card_instance_id.to_int (Option.value obj.public_id ~default:id))
    else graveyard_label t id
  in
  let notice =
    sprintf
      "%s ordered %s."
      (Seat.to_string seat)
      (String.concat ~sep:", " (List.map chosen ~f:public_label))
  in
  notice, (seat, chosen)
;;

let graveyard_groups t moves =
  match moves with
  | [] | [ _ ] -> []
  | _ ->
    List.filter_map (apnap_order_in_game t ~active:t.active_seat) ~f:(fun seat ->
      match graveyard_cards t moves seat with
      | [] | [ _ ] -> None
      | cards -> Some (seat, cards))
;;

let order_graveyards t (round : Z.graveyards) =
  match round.groups with
  | [] -> false
  | (seat, cards) :: groups ->
    ask_graveyard_order
      t
      seat
      round.announced
      cards
      (Graveyard ({ round with groups }, cards));
    true
;;

(* CR 610.3, 303.4f. An Aura returning when Grasp leaves cannot enchant another permanent
   departing in that same event. *)
let move_group t ~before ?on_departures ?(graveyard_orders = []) moves ~f =
  (* CR 603.10a. Look back before changing ANY member of the group. The
     evaluated map alone cannot restore a departed observer or an attachment. *)
  List.iter moves ~f:(fun ((obj : Cr_object.t), dest) ->
    if Zone.equal obj.zone Battlefield && Zone.equal dest Graveyard
    then death_triggers t ~before obj);
  List.iter moves ~f:(fun (obj, _) ->
    if Zone.equal obj.zone Battlefield then fire_departure_triggers t ~before obj);
  (* Bulk-unlink batched Library cards in one O(L) pass per owner so committing N milled
     cards in any order (including canonically sorted IDs after graveyard announcement)
     stays strictly O(N + L) instead of O(N * L) (Review #15 P2). *)
  let bulk_lib_unlinked =
    let by_owner = Seat.Table.create () in
    List.iter moves ~f:(fun ((obj : Cr_object.t), _) ->
      if Zone.equal obj.zone Library
      then Hashtbl.add_multi by_owner ~key:obj.owner ~data:obj.id);
    let unlinked = Ids.Card_instance_id.Hash_set.create () in
    (* @deterministic-order-ok: independent per-owner library filtering *)
    Hashtbl.iteri by_owner ~f:(fun ~key:owner ~data:ids ->
      if List.length ids > 2
      then (
        let drop_set = Ids.Card_instance_id.Hash_set.of_list ids in
        let p = player t owner in
        p.library <- List.filter p.library ~f:(fun id -> not (Hash_set.mem drop_set id));
        List.iter ids ~f:(Hash_set.add unlinked)));
    unlinked
  in
  let departures = ref [] in
  let on_departure id = departures := id :: !departures in
  let arrivals = ref [] in
  let on_graveyard card = arrivals := card :: !arrivals in
  let control_ended = List.fold moves ~init:false ~f:(fun changed ((obj, _) as move) ->
    let skip_library_unlink = Hash_set.mem bulk_lib_unlinked obj.id in
    let _, ended = f ~skip_library_unlink ~on_departure ~on_graveyard move in
    ended || changed)
  in
  (* Keep move events and trigger discovery independent of the chosen order. *)
  List.iter graveyard_orders ~f:(fun (seat, ids) ->
    let p = player t seat in
    let placed = Ids.Card_instance_id.Set.of_list ids in
    p.graveyard <- ids @ List.filter p.graveyard ~f:(fun id -> not (Set.mem placed id)));
  (* CR 603.6c, 603.10a. "From anywhere" triggers check after the
     whole move. A dying source cannot see earlier cards in the group.
     Share one battlefield evaluation and filter_world across the entire batch
     so milling N CDA cards with a graveyard watcher stays O(N) (Review #12 P2 #8). *)
  graveyard_arrivals t (List.rev !arrivals);
  match on_departures with
  | Some finish -> finish ~before ~departures:!departures
  | None ->
    if control_ended then ignore (update_control t ~before : Ids.Card_instance_id.Set.t);
    return_linked_exiles t !departures
;;

(* CR 903.9b precedes the move, unlike the graveyard/exile choice. Keep
   every object in its old zone until all owners have answered. *)
let commit_moves t (batch : Z.moves) graveyard_orders =
  let moves = List.map batch.cards ~f:(fun (id, zone) -> obj_exn t id, zone) in
  let before =
    if List.exists moves ~f:(fun (obj, _) -> Zone.equal obj.zone Battlefield)
    then evaluate_battlefield t
    else Ids.Card_instance_id.Map.empty
  in
  graveyard_departures
    t
    (List.filter_map moves ~f:(fun (obj, zone) ->
       Option.some_if (not (Zone.equal zone Graveyard)) obj));
  move_group
    t
    ~before
    ~graveyard_orders
    moves
    ~f:(fun ~skip_library_unlink ~on_departure ~on_graveyard (obj, to_zone) ->
      move_one
        t
        ~before
        obj
        ~to_zone
        ~to_top:batch.to_top
        ~is_cost:batch.is_cost
        ~skip_library_unlink
        ~prepared_destination:to_zone
        ~on_departure
        ~on_graveyard
        ())
;;

let command_zones t (round : Z.commanders) =
  match round.candidates with
  | (id, zone) :: candidates ->
    let obj = obj_exn t id in
    let hidden =
      (not round.moves.revealed)
      && (Zone.equal obj.zone Hand || Zone.equal obj.zone Library)
    in
    ask_commander_destination
      t
      ~hidden
      ~during_sba:false
      round.announced
      obj
      zone
      (Commander ({ round with candidates }, id, zone, hidden))
  | [] ->
    (* CR 404.3, 614.6. Only actual graveyard arrivals need ordering. *)
    let cards =
      List.map round.moves.cards ~f:(fun (id, zone) ->
        let return_commander =
          List.mem round.selected id ~equal:Ids.Card_instance_id.equal
        in
        let rules = collect_replacement_rules t ~return_commander () in
        id, destination ~rules (obj_exn t id) zone)
    in
    let batch = { round.moves with cards } in
    if not
         (batch.order_graveyard
          && order_graveyards
               t
               { action = Move batch
               ; announced = []
               ; orders = []
               ; groups = graveyard_groups t cards
               })
    then commit_moves t batch []
;;

let move_cards_internal t ~to_top ~is_cost ~revealed ~order_graveyard moves =
  let candidates =
    List.concat_map moves ~f:(fun ((obj : Cr_object.t), (zone : Zone.t)) ->
      match obj.zone, zone with
      | (Hand, Library | Library, Hand) when not revealed ->
        List.map (hidden_commanders t obj.owner) ~f:(fun commander -> commander.id, zone)
      | Hand, Hand | Library, Library -> []
      | _, (Hand | Library) when obj.is_commander -> [ obj.id, zone ]
      | _ -> [])
    |> List.dedup_and_sort ~compare:(fun (a, _) (b, _) ->
      Ids.Card_instance_id.compare a b)
  in
  let candidates =
    match candidates with
    | [] -> []
    | _ ->
      List.concat_map (apnap_order_in_game t ~active:t.active_seat) ~f:(fun seat ->
        List.filter candidates ~f:(fun (id, _) -> Seat.equal seat (obj_exn t id).owner))
  in
  let cards = List.map moves ~f:(fun (obj, zone) -> obj.id, zone) in
  command_zones
    t
    { moves = { cards; to_top; is_cost; revealed; order_graveyard }
    ; candidates
    ; announced = []
    ; selected = []
    }
;;

let move_cards t ?(to_top = true) ?(is_cost = false) ?(order_graveyard = false) moves =
  move_cards_internal t ~to_top ~is_cost ~revealed:false ~order_graveyard moves
;;

let move_revealed_cards t moves =
  move_cards_internal t ~to_top:true ~is_cost:false ~revealed:true ~order_graveyard:true moves
;;

let matches_filter t ~eval eff ~target_obj ~target_eval =
  let find_source id = if Map.mem eval id then find_obj t id else None in
  Cr_layers.matches_filter ~world:(filter_world t eval) ~eff ~find_source ~target_obj ~target_eval
;;

let add_effects t effects =
  let before = lazy (evaluate_battlefield t) in
  let prepare (eff : Cr_layers.Continuous_effect.t) =
    (* CR 800.4b, 702.26e, 611.2b. A resolving grant needs a present
       object and a live recipient when its duration begins. *)
    match eff.modification with
    | Set_controller seat when not (still_playing t seat) -> None
    | _ when eff.from_static_ability -> Some eff
    | _ when not (is_effect_currently_active t eff) -> None
    | Cant_attack_seat _ | Restrict _ | Cant_block -> Some eff
    | _ ->
      (* CR 611.2c. Freeze the objects affected by a resolving spell or
         ability. Static abilities and rules changes keep their filters. *)
      let eval = Lazy.force before in
      (match eff.filter with
       | Specific id -> Option.some_if (Map.mem eval id) eff
       | Resolved_group _ -> Some eff
       | _ ->
         let members = Map.filter_mapi eval ~f:(fun ~key:id ~data:target_eval ->
           let target_obj = obj_exn t id in
           Option.some_if (matches_filter t ~eval eff ~target_obj ~target_eval)
             target_obj.timestamp)
         in
         Some { eff with filter = Resolved_group members })
  in
  let effects = List.filter_map effects ~f:prepare in
  if List.exists effects ~f:changes_control then (
    let before = Lazy.force before in
    t.active_effects <- effects @ t.active_effects;
    ignore (update_control t ~before : Ids.Card_instance_id.Set.t))
  else t.active_effects <- effects @ t.active_effects
;;

let grant_control t ~source_id ~source_controller ~duration transfers =
  let timestamp = next_ts t in
  let effects =
    List.map transfers ~f:(fun (id, recipient) ->
      { Cr_layers.Continuous_effect.id = next_eff_id t
      ; source_id = Some source_id
      ; source_controller
      ; timestamp
      ; duration
      ; filter = Specific id
      ; modification = Set_controller recipient
      ; from_static_ability = false
      })
  in
  add_effects t effects
;;

let expire_effects t ~f =
  if List.exists t.active_effects ~f:(fun eff -> changes_control eff && f eff) then (
    let before = evaluate_battlefield t in
    ignore (filter_effects t ~f:(Fn.non f) : bool);
    ignore (update_control t ~before : Ids.Card_instance_id.Set.t))
  else ignore (filter_effects t ~f:(Fn.non f) : bool)
;;

let phase_out ?until_visit t ~controller ids =
  let before = evaluate_battlefield t in
  let direct = Ids.Card_instance_id.Set.of_list ids in
  (* CR 702.26h. If both an attachment and its host would phase out
     directly, only the host receives an independent return. *)
  let rec follows_host id =
    match (obj_exn t id).attached_to with
    | None -> false
    | Some host -> Set.mem direct host || follows_host host
  in
  let grants =
    List.filter t.active_effects ~f:(fun eff ->
      changes_control eff && is_effect_currently_active t eff)
  in
  let has_static = List.exists grants ~f:(fun eff -> eff.from_static_ability) in
  let rec phase id =
    let obj = obj_exn t id in
    if has_static then (
      let static = Cr_layers.static_control_grants ~ctx:(eval_context t before) obj ~active_effects:grants
          ~find_source:(fun id -> if Map.mem before id then find_obj t id else None)
      in
      if not (Set.is_empty static) then
        t.phased_static_grants <- Map.set t.phased_static_grants ~key:id ~data:static);
    remove_from_combat t id;
    obj.phased_out <- true;
    let indirect = List.filter_map t.battlefield ~f:(fun other ->
      let attachment = obj_exn t other in
      if not attachment.phased_out
         && Option.equal Ids.Card_instance_id.equal attachment.attached_to (Some id)
      then Some (phase other)
      else None)
    in
    Phase_in (id, obj.timestamp, indirect)
  in
  let p = player t controller in
  let returns = List.filter_map ids ~f:(fun id ->
    if follows_host id then None else Some (phase id))
  in
  (match until_visit with
   | None -> p.phase_in_at_untap <- returns @ p.phase_in_at_untap
   | Some (source,threshold) ->
     p.phase_in_on_visit <- (threshold,returns) :: p.phase_in_on_visit;
     t.phased_pairs <- Map.update t.phased_pairs source ~f:(fun existing ->
       List.fold returns ~init:(Option.value existing ~default:Int.Set.empty)
         ~f:(fun set (Phase_in (_,stamp,_)) -> Set.add set stamp)));
  (* A resolved “for as long as” grant expires permanently when its
     source phases out (CR 702.26f). A static ability merely stops
     applying while its source is absent (CR 611.3b). *)
  if not (List.is_empty grants) then (
    ignore (filter_effects t ~f:(fun eff ->
      not (changes_control eff && not eff.from_static_ability
           && Duration.equal eff.duration While_source_on_battlefield
           && not (is_effect_currently_active t eff))) : bool);
    ignore (update_control t ~before : Ids.Card_instance_id.Set.t))
;;

let phase_in t returns =
  if not (List.is_empty returns)
  then (
    let before = evaluate_battlefield t in
    let rec phase (Phase_in (id, timestamp, indirect)) =
      match find_obj t id with
      | Some o when o.phased_out && Timestamp.equal o.timestamp timestamp ->
        t.phased_static_grants <- Map.remove t.phased_static_grants id;
        o.phased_out <- false;
        List.iter indirect ~f:phase
      | _ -> ()
    in
    List.iter returns ~f:phase;
    ignore (update_control t ~before : Ids.Card_instance_id.Set.t))
;;

let phase_in_at_untap t seat =
  let p = player t seat in
  let returns = p.phase_in_at_untap in
  p.phase_in_at_untap <- [];
  phase_in t returns
;;

let complete_roll t ((r : Z.roll), result) =
  match r.purpose with
  | Entering (batch, entry, first) -> rolled_entry t r result batch entry first
  | Visit | Effect_result ->
    publish_roll t r result;
    (match r.purpose with
     | Visit ->
       let p = player t r.roller in
       let now, later =
         List.partition_tf p.phase_in_on_visit ~f:(fun (threshold, _) ->
           result <= threshold)
       in
       p.phase_in_on_visit <- later;
       phase_in t (List.concat_map now ~f:snd)
     | _ -> ());
    let previous : Eval_filter.result option =
      Some
        { count = result
        ; maximum = result
        ; controller = None
        ; objects = []
        ; power = 0
        ; mana_value = 0
        ; decliners = []
        ; excess_damage = false
        }
    in
    t.resolving_stack_context
    <- Option.map t.resolving_stack_context ~f:(fun ctx -> { ctx with previous })
;;

let roll_die t ~roller ~visit ~sides =
  let purpose : Z.roll_purpose = if visit then Visit else Effect_result in
  Option.iter (Cr_engine_dice.start t ~roller ~sides purpose) ~f:(complete_roll t)
;;

let allocate_token t ~zone ~controller (printed, tapped) =
  let id = t.next_card_id in
  t.next_card_id <- Ids.Card_instance_id.succ id;
  let obj : Cr_object.t =
    { id
    ; printed
    ; owner = controller
    ; controller
    ; control_origin = None
    ; zone
    ; timestamp = next_ts t
    ; refreshed_timestamp = None
    ; is_commander = false
    ; is_token = true
    ; visibility = Public
    ; tapped
    ; summoning_sick = true
    ; phased_out = false
    ; face_down = false
    ; public_id = None
    ; prepared = false
    ; prepared_from = None
    ; counters = Counter_kind.Map.empty
    ; damage_marked = 0
    ; deathtouch_damage_marked = false
    ; last_noncombat_damage_source = None
    ; attached_to = None
    ; last_lore = 0
    ; paired_with = None
    ; exiled_by = None
    ; entered_this_turn = true
    ; cast_from_hand = false
    ; mana_spent_colors = []
    ; mana_spent_total = 0
    ; chosen_mode = None
    ; copy_of = None
    ; triggered_this_turn = Int.Set.empty
    ; activated_this_turn = 0
    ; attacked_this_turn = false
    ; used_abilities = []
    ; dealt_damage_this_turn = false
    ; suspected = false
    ; goaded_by = Seat.Set.empty
    ; stack_exit = Normal
    }
  in
  Hashtbl.set t.objects ~key:id ~data:obj;
  obj
;;

(* CR 707.10f. A permanent spell copy becomes a token as it resolves.
   It bypasses token creation but uses ordinary battlefield entry. *)
let permanent_copy t ~controller oracle =
  allocate_token t ~zone:Outside_game ~controller (Printed_characteristics.of_oracle oracle, false)
;;

let prepare_token t ~controller ((_, tapped) as token) =
  let obj = allocate_token t ~zone:Battlefield ~controller token in
  let id = obj.id in
  (* Apply ETB replacement effects (e.g., Authority of the Consuls / Blind Obedience) *)
  let entrant = evaluate_entry t obj in
  let rules = collect_replacement_rules t ~entrant:(id, entrant) () in
  let etb_ev =
    Cr_replacement.Event_kind.Enters_battlefield
      { obj_id = id
      ; controller
      ; types = entrant.types
      ; tapped
      ; extra_counters = []
      }
  in
  (match Cr_replacement.apply ~rules etb_ev with
   | Proceed
       { event = Enters_battlefield { tapped; controller = c; extra_counters; _ }; _ } ->
     obj.tapped <- tapped;
     obj.controller <- c;
     List.iter extra_counters ~f:(fun (k, n) -> Cr_object.add_counters obj k n)
   | _ -> ());
  obj
;;

let enter_tokens t ~controller batch =
  let entrants = List.map batch ~f:(prepare_token t ~controller) in
  List.iter entrants ~f:(fun obj -> t.battlefield <- obj.id :: t.battlefield);
  List.iter entrants ~f:(apply_entry_control t);
  entered_together t (List.map entrants ~f:(fun obj -> obj, false));
  entrants
;;

let token_face (spec : Dsl.Token_spec.t) =
  let oracle : Card.Oracle_card.t =
    { name = spec.name
    ; mana_cost = Card.Mana_cost.zero
    ; types = spec.types
    ; is_legendary = false
    ; color_identity = spec.colors
    ; oracle_text =
        (if String.is_suffix spec.name ~suffix:" Token" then spec.name else spec.name ^ " token")
    ; power = spec.power
    ; toughness = spec.toughness
    ; keywords = List.filter_map spec.keywords ~f:Cr_keyword.to_protocol_keyword
    ; effect_spec = Vanilla_creature
    }
  in
  let face = Printed_characteristics.token ~subtypes:spec.subtypes
      ~keywords:spec.keywords ~abilities:spec.abilities oracle in
  face, spec.tapped
;;

let create_token t ~controller spec =
  List.hd_exn (enter_tokens t ~controller [ token_face spec ])
;;

(* ========================================================================= *)
(* Damage, Draw & Payment Execution *)
(* ========================================================================= *)

let complete_draw t seat ~return_commander =
  let p = player t seat in
  match p.library with
  | [] -> p.drew_from_empty_library <- true
  | top_id :: rest ->
    let obj = obj_exn t top_id in
    if return_commander && obj.is_commander
    then (
      ignore (move_object_to_zone t obj ~to_zone:Command () : Zone.t);
      report_resolution
        t
        (sprintf
           "%s put %s in the command zone instead of drawing it"
           (Seat.to_string seat)
           (Cr_object.physical_name obj)))
    else (
      p.library <- rest;
      obj.zone <- Hand;
      obj.visibility <- Only [ seat ];
      obj.timestamp <- next_ts t;
      p.hand <- top_id :: p.hand;
      p.cards_drawn_this_turn <- p.cards_drawn_this_turn + 1;
      ignore
        (emit t (Card_drawn { seat; card_name_private = Cr_object.physical_name obj })
         : Ids.Event_seq.t);
      (* Fire draw triggers *)
      mirror_ring t seat (Core (Draw (Controller, Const 1))) 1;
      fire_matching_triggers
        t
        ~eval:(evaluate_battlefield t)
        ~affected_seat:(Some seat)
        ~matches:(fun ctx -> function
          | Draw_card (who, nth) ->
            Eval_filter.player ctx who seat
            && Option.value_map nth ~default:true ~f:(Int.equal p.cards_drawn_this_turn)
          | _ -> false)
        ())
;;

let draw_one t seat =
  let p = player t seat in
  if p.alive
  then
    if (* CR 121.1, 614.6, 903.9b. Prompt timing must not reveal the commander's position
          within the hidden hand/library set. *)
       (not (List.is_empty p.library)) && not (List.is_empty (hidden_commanders t seat))
    then
      choose_one
        ~suspend_sbas:true
        t
        seat
        "If this card is your commander, where should it go?"
        [ "Draw normally"; "Command zone" ]
        (Zone_choice Draw_replacement)
    else complete_draw t seat ~return_commander:false
;;

(* CR 121.2, 121.6b. Complete each individual draw and any replacement before looking at
   the next card. *)
let rec draw_cards t seat count =
  if count > 0
     && (player t seat).alive
     && not (defer_if_suspended t (Zone_step (Draw_cards (seat, count))))
  then (
    let empty = List.is_empty (player t seat).library in
    draw_one t seat;
    if not empty then draw_cards t seat (count - 1))
;;

(* CR 615.5. Choose all recipients before changing control. *)
let transfer_damage t (round : Z.transfers) =
  if not (defer_if_suspended t (Zone_step (Transfer round)))
  then (
    match round.remaining with
    | [] ->
      List.iter (List.rev round.selected) ~f:(fun (seat, id, recipient) ->
        grant_control
          t
          ~source_id:id
          ~source_controller:seat
          ~duration:Permanent_indefinite
          [ id, recipient ])
    | (seat, id) :: remaining ->
      let opponents = opponents_in_game t seat in
      let question =
        sprintf
          "Khârn (#%d) — choose an opponent to gain control"
          (Ids.Card_instance_id.to_int id)
      in
      choose_one
        ~replacement:Damage
        t
        seat
        (question_with_prior round.announced question)
        (List.map opponents ~f:Seat.to_string)
        (Zone_choice (Transfer_damage ({ round with remaining }, id, opponents))))
;;

let damage_side_effects t (effects : Cr_replacement.Side_effect.t list) =
  let order = apnap_order_in_game t ~active:t.active_seat in
  let remaining =
    List.concat_map order ~f:(fun seat ->
      List.filter_map effects ~f:(function
        | Transfer_control_to_opponent id when Seat.equal (obj_exn t id).controller seat
          -> Some (seat, id)
        | _ -> None))
  in
  transfer_damage t { announced = []; selected = []; remaining };
  List.iter effects ~f:(function
    | Draw_for_prevented_damage { attacker_controller; defender; amount } ->
      List.iter order ~f:(fun seat ->
        if Seat.equal seat attacker_controller || Seat.equal seat defender
        then draw_cards t seat amount)
    | _ -> ())
;;

(* CR 510.2, 603.2c. "A creature is dealt damage" aggregates a simultaneous event by
   recipient. A predicate on a particular source instead observes each source's packet.
   Prevention happens before both. *)
let fire_damage t ~packet ~is_combat ~(target : Action.Target.t) amount =
  let eval = evaluate_battlefield t in
  let affected_seat =
    match target with
    | Player seat -> Some seat
    | Permanent id -> Option.map (Map.find eval id) ~f:(fun ev -> ev.controller)
    | Stack_item _ -> None
  in
  let matches_recipient ctx (recipient : Dsl.Trigger_event.damage_target) =
    match recipient, target with
    | Any_recipient, _ -> true
    | (Player who | Affected who), Player seat -> Eval_filter.player ctx who seat
    | Creature filter, Permanent id ->
      Option.exists (Map.find eval id) ~f:(fun ev ->
        Eval_filter.matches ctx (And [ Has_type Creature; filter ]) (obj_exn t id) ev)
    | _ -> false
  in
  fire_matching_triggers t ~eval ~event_subject:(Some target) ~trigger_amount:amount
    ~affected_seat ~matches:(fun ctx -> function
      | Deals_damage { pattern; kind; exact_amount } ->
        (match kind with Either -> true | Combat -> is_combat | Noncombat -> not is_combat)
        && Option.value_map exact_amount ~default:true ~f:(Int.equal amount)
        && (match pattern, packet with
            | To_creature filter, None -> matches_recipient ctx (Creature filter)
            | From_source (source, recipient), Some (obj, ev) ->
              Eval_filter.matches ctx source obj ev && matches_recipient ctx recipient
            | (To_player_from_group _ | To_one_or_more_creatures_from _), _ | To_creature _, Some _ | From_source _, None -> false)
      | _ -> false) ()
;;

(* CR 603.2c. Group actual combat damage by player, after prevention. Multiple attackers
   and distinct combat damage steps are different cases. *)
let trigger_player_damage t ~eval defender packets =
  List.iter packets ~f:(fun (id, amount) ->
    let obj = obj_exn t id in
    if amount > 0 && is_bearer t obj && (player t obj.controller).ring_level >= 4
    then
      queue_trigger
        t
        ~source_id:id
        ~source_name:(Cr_object.name obj)
        ~controller:obj.controller
        ~label:"Ring-bearer deals combat damage — each opponent loses 3 life"
        (Core (Lose_life (Each Opponent, Const 3))));
  let amount ctx filter =
    List.sum (module Int) packets ~f:(fun (id, dealt) ->
      if Eval_filter.matches ctx filter (obj_exn t id) (Map.find_exn eval id)
      then dealt
      else 0)
  in
  fire_matching_triggers
    t
    ~eval
    ~affected_seat:(Some defender)
    ~amount_for:(fun ctx -> function
      | Deals_damage { pattern = To_player_from_group f; _ } -> amount ctx f
      | _ -> 0)
    ~matches:(fun ctx -> function
      | Deals_damage
          { pattern = To_player_from_group f; kind = Combat | Either; exact_amount } ->
        let n = amount ctx f in
        n>0 && Option.value_map exact_amount ~default:true ~f:(Int.equal n)
      | _ -> false) ()
;;

let trigger_creature_damage t ~is_combat id amount =
  fire_damage t ~packet:None ~is_combat ~target:(Permanent id) amount
;;

let trigger_source_damage t ~is_combat (obj, ev) amount =
  if amount > 0 then
    fire_matching_triggers t ~eval:(evaluate_battlefield t) ~trigger_amount:amount
      ~matches:(fun ctx -> function
        | Deals_damage { pattern = To_one_or_more_creatures_from filter; kind; exact_amount } ->
          (match kind with Either -> true | Combat -> is_combat | Noncombat -> not is_combat)
          && Option.value_map exact_amount ~default:true ~f:(Int.equal amount)
          && Eval_filter.matches ctx filter obj ev
        | _ -> false) ()
;;

let deal_damage
  t
  ~(source_id : Ids.Card_instance_id.t option)
  ~(source_controller : Seat.t)
  ~(source_name : string)
  ~(target : Action.Target.t)
  ~amount
  ~is_combat
  ?(trample = false)
  ?(deathtouch = false)
  ?(on_prevented = damage_side_effects t)
  ?damage_source
  ?(on_creature_damage = trigger_creature_damage t ~is_combat)
  ?(on_source_damage = trigger_source_damage t ~is_combat)
  ()
  =
  (* CR 120.1a. An untargeted instruction such as Ghyrson can still
     refer to a permanent after it ceases to be a creature. *)
  let recipient =
    match target with
    | Permanent id -> Map.find (evaluate_battlefield t) id
    | Player _ | Stack_item _ -> None
  in
  let can_receive_damage = match target with
    | Player seat -> (player t seat).alive
    | Permanent _ -> Option.exists recipient ~f:Evaluated_characteristics.is_creature_or_planeswalker
    | Stack_item _ -> false
  in
  let protected =
    Option.exists recipient ~f:(fun ev ->
      let source =
        match damage_source with
        | Some (_, source_ev) -> Some source_ev
        | None ->
          Option.bind source_id ~f:(fun id -> Map.find (evaluate_battlefield t) id)
      in
      Option.exists source ~f:(Evaluated_characteristics.protected_from ev))
  in
  if amount <= 0 || (not can_receive_damage) || protected
  then 0
  else (
    let rules = collect_replacement_rules t () in
    let dmg_ev =
      Cr_replacement.Event_kind.Deal_damage { source_id; target; amount; is_combat }
    in
    match Cr_replacement.apply ~rules dmg_ev with
    | Prevented { side_effects; _ } ->
      on_prevented side_effects;
      0
    | Proceed { event = Deal_damage { amount = final_amt; _ }; _ } when final_amt > 0 ->
      let packet =
        match damage_source with
        | Some snapshot -> Some snapshot
        | None ->
          Option.bind source_id ~f:(fun id ->
            Option.map (Map.find (evaluate_battlefield t) id) ~f:(fun ev -> obj_exn t id, ev))
      in
      let fire_packet () =
        if Option.is_some packet then fire_damage t ~packet ~is_combat ~target final_amt
      in
      (match target with
       | Player defender ->
         if (player t defender).alive
         then (
           let cause =
             if is_combat
             then
               Event.Life_change_cause.Combat_damage
                 { attacker = source_controller; trample }
             else (
               let stack_id =
                 Option.map t.resolving_stack_context ~f:(fun ctx -> ctx.resolving.origin_stack_id)
               in
               Event.Life_change_cause.Noncombat_damage
                 { actor = source_controller; source_name; stack_id })
           in
           (player t defender).dealt_damage_this_turn <- true;
           lose_life t defender final_amt ~reason:source_name ~cause ();
           (* CR 903.10a follows the physical commander, even under changed control. *)
           if is_combat then
             Option.iter source_id ~f:(fun id ->
               List.iter t.delayed_triggers ~f:(fun d ->
                 let tr = d.trigger in
                 match d.event, tr.subject with
                 | Combat_damage_this_combat _, Some (Event_permanent witness)
                   when Ids.Card_instance_id.equal witness.source_id id && same_source_object t witness
                        && delayed_eligible t d ->
                   let ctx = filter_context t ~eval:(evaluate_battlefield t)
                       ~controller:tr.controller ~source:(filter_source t tr.source) in
                   if Eval_filter.player ctx d.whose defender then
                     t.pending_triggers <- { tr with affected_seat = Some defender; trigger_amount = final_amt }
                       :: t.pending_triggers
                 | _ -> ());
               if (obj_exn t id).is_commander then (
                 let p = player t defender in
                 p.commander_damage_from <- Map.set p.commander_damage_from ~key:id
                   ~data:(damage_from_commander p id + final_amt)));
           if (not is_combat) && not (Seat.equal defender source_controller)
           then (
             let sp = player t source_controller in
             sp.noncombat_damage_dealt_to_opps_this_turn
             <- sp.noncombat_damage_dealt_to_opps_this_turn + final_amt);
           (match packet, source_id with
            | Some (_, ev), Some sid ->
              List.iter ev.granted_abilities ~f:(function
                | Draw_on_damage_to_player { label; count } ->
                  queue_trigger t ~source_id:sid ~source_name ~controller:source_controller
                    ~label (Core (Draw (Controller, Const count)))
                | _ -> ())
            | _ -> ());
           fire_packet ();
           final_amt)
         else 0
       | Permanent tid ->
         (match find_obj t tid, recipient with
          | Some victim, Some ev when Zone.equal victim.zone Battlefield ->
            (* CR 120.3c,e. Both results apply to a planeswalker creature. *)
            if ev.is_planeswalker then
              ignore (Cr_object.remove_counters victim Loyalty final_amt : int);
            if Evaluated_characteristics.is_creature ev then
              victim.damage_marked <- victim.damage_marked + final_amt;
            victim.dealt_damage_this_turn <- true;
            if deathtouch then victim.deathtouch_damage_marked <- true;
            if not is_combat
            then
              victim.last_noncombat_damage_source
              <- Some
                   ( source_controller
                   , source_name
                   , Option.map t.resolving_stack_context ~f:(fun ctx -> ctx.resolving.origin_stack_id)
                   )
            else victim.last_noncombat_damage_source <- None;
            if Evaluated_characteristics.is_creature ev then (
              (* A hit belongs to these battlefield visits, not to a future
                 object returned with the same physical card id. *)
              Option.iter packet ~f:(fun ((source : Cr_object.t), _ as packet) ->
                t.damage_pairs_this_turn <- Map.update t.damage_pairs_this_turn source.timestamp
                  ~f:(fun old -> Set.add (Option.value old ~default:Int.Set.empty) victim.timestamp);
                on_source_damage packet final_amt);
              on_creature_damage tid final_amt);
            fire_packet ();
            final_amt
          | _ -> 0)
       | Stack_item _ -> 0)
    | _ -> 0)
;;

let execute_payment_plan t seat (plan : Cr_mana.Payment_plan.t) =
  let p = player t seat in
  List.iter plan.restricted_spent ~f:(fun mana ->
    let i, _ =
      List.findi_exn p.restricted_mana ~f:(fun _ ->
        [%equal: Mana_symbol.t * Card.Card_type.t list] mana)
    in
    p.restricted_mana <- List.filteri p.restricted_mana ~f:(fun j _ -> i <> j));
  p.restricted_mana <- plan.restricted_leftover @ p.restricted_mana;
  (* Spend from the pool. *)
  List.iter plan.pool_spent ~f:(fun sym ->
    ignore (Mana_pool.spend p.mana_pool sym 1 : bool));
  (* CR 605.3b. A payment plan budgets life and damage together, but
     each mana ability has its own cost, source and resolution. *)
  let remaining_life = ref plan.life_paid in
  List.iter plan.activations ~f:(fun act ->
    match find_obj t act.source_id with
    | None -> ()
    | Some obj ->
      let source_name = Cr_object.name obj in
      if act.life_cost > 0 then (
        remaining_life := !remaining_life - act.life_cost;
        lose_life t seat act.life_cost ~reason:source_name ~is_payment:true ());
      (match act.tap_cost with
       | Tap_without_symbol -> obj.tapped <- true
       | (Tap_symbol | Tap_and_remove _) as cost ->
         (match cost with
          | Tap_and_remove (kind, count) -> ignore (Cr_object.remove_counters obj kind count : int)
          | _ -> ());
         obj.tapped <- true;
         fire_object_event t ~eval:(evaluate_battlefield t) obj
           ~filter_of:(function Tap_change (`For_mana, filter) -> Some filter | _ -> None) ()
       | No_tap ->
         let def = active_rules t (characteristics t obj) in
         Option.iter (counter_mana_ability def) ~f:(fun (kind, count, _, _) ->
           ignore (Cr_object.remove_counters obj kind count : int));
         if List.mem def.mana_abilities Vivi_power_mana ~equal:Dsl.Mana_ability_spec.equal
         then obj.activated_this_turn <- obj.activated_this_turn + 1);
      if act.self_damage > 0 then (
        let lifelink = mana_source_has_lifelink t obj.id in
        let dealt =
          deal_damage t ~source_id:(Some obj.id) ~source_controller:seat
            ~source_name ~target:(Player seat) ~amount:act.self_damage ~is_combat:false ()
        in
        if dealt > 0 && lifelink then
          gain_life t seat dealt ~reason:(source_name ^ " lifelink"));
      if act.sacrifice_self then (
        fire_sacrificed t ~before:(evaluate_battlefield t) obj;
        ignore (move_object_to_zone t obj ~to_zone:Graveyard ~is_cost:true () : Zone.t)));
  (* Delve exiles *)
  if not (List.is_empty plan.delve_exile) then
    move_cards t ~is_cost:true (List.map plan.delve_exile ~f:(fun id -> obj_exn t id, Zone.Exile));
  (* Improvise and convoke taps *)
  List.iter (plan.improvise_tap @ plan.convoke_tap) ~f:(fun pid ->
    match find_obj t pid with
    | Some obj -> obj.tapped <- true
    | None -> ());
  (* Life paid in place of mana, including Phyrexian symbols. *)
  if !remaining_life > 0 then
    lose_life t seat !remaining_life ~reason:"mana payment" ~is_payment:true ();
  (* Leftover mana goes into the player's mana pool. *)
  List.iter plan.leftover_to_pool ~f:(fun sym -> Mana_pool.add p.mana_pool sym 1)
;;

(* ========================================================================= *)
(* State-Based Actions (CR 704) & APNAP Trigger Flushing (CR 603.3b) *)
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
      let outcome =
        Event.Game_outcome.Draw_turn_limit { max_turns = t.turn; surviving_seats = [] }
      in
      t.outcome <- Some outcome;
      ignore (emit t (Game_ended { outcome }) : Ids.Event_seq.t);
      Some outcome)
    else None
;;

let losing_players t =
  let open Event.Elimination_reason in
  List.filter_map (all_seats t) ~f:(fun seat ->
    let p = player t seat in
    if not p.alive then None
    else if p.life <= 0 then Some (seat, Zero_life)
    else if p.drew_from_empty_library then Some (seat, Empty_library_draw)
    else
      List.find_map (all_seats t) ~f:(fun from_seat ->
        if List.exists (player t from_seat).commanders ~f:(fun (id, _) ->
             damage_from_commander p id >= 21)
        then Some (seat, Commander_damage { from_seat })
        else None))
;;

(* CR 704.3, 800.4a. Clear all departing players' effects together, after
   checking the battlefield as it was when this round of SBAs began. *)
let eliminate_players t losses ~before ~departures =
  match losses with
  | [] -> ()
  | _ ->
    let leaves_game seat = List.Assoc.mem losses seat ~equal:Seat.equal in
    (* Only passes from players still in the game count (CR 117.4). *)
    let order = apnap_order_in_game t ~active:t.priority_seat in
    let passed = List.take (List.rev order) t.consecutive_passes in
    t.consecutive_passes <- t.consecutive_passes - List.count passed ~f:leaves_game;
    let clear_pending_prompt () =
      t.prompt_reported <- false;
      t.pending_prompt <- None;
      t.pending_continuation <- None;
      t.pending_steps <- [];
      t.resolving_stack_context <- None;
      t.pending_internal_choices <- []
    in
    (* Rebuild priority choices for the changed battlefield after resolving
       any choices required by the departure itself. *)
    (match t.pending_prompt with
     | Some (_, Priority _) -> clear_pending_prompt ()
     | _ -> ());
    List.iter losses ~f:(fun (seat, _) -> (player t seat).alive <- false);
    if leaves_game t.priority_seat then
      Option.iter (next_alive_seat t t.priority_seat) ~f:(fun next -> t.priority_seat <- next);
    let all_owned_ids =
      (* @deterministic-order-ok: builds Card_instance_id.Set *)
      Hashtbl.fold
        t.objects
        ~init:Ids.Card_instance_id.Set.empty
        ~f:(fun ~key:id ~data:o acc ->
          if leaves_game o.owner then Set.add acc id else acc)
    in
    (* CR 800.4a, 611.2a. Owned objects leave and grants to those players
       end together. Other resolved effects keep their stated duration. *)
    let leaves = Set.mem all_owned_ids in
    let departing, remaining = List.partition_tf t.battlefield ~f:leaves in
    let departing_attachments =
      List.fold departing ~init:Ids.Card_instance_id.Map.empty ~f:(fun acc id ->
        match attachment t (obj_exn t id) with
        | Some att -> Map.set acc ~key:id ~data:att
        | None -> acc)
    in
    List.iter departing ~f:(fun id -> fire_departure_triggers t ~before (obj_exn t id));
    List.iter departing ~f:(fun id ->
      leaving_battlefield t ~before (obj_exn t id);
      remove_from_combat t id);
    t.battlefield <- remaining;
    ignore (filter_effects t ~f:(fun eff ->
      survives_departure ~leaves eff
      && match eff.modification with
         | Set_controller s -> not (leaves_game s)
         | _ -> true) : bool);
    List.iter losses ~f:(fun (seat, _) ->
      let p = player t seat in
      p.hand <- [];
      p.library <- [];
      p.attraction_deck <- [];
      p.junkyard <- [];
      p.wishboard <- [];
      p.graveyard <- [];
      p.exile <- [];
      p.command_zone <- []);
    Set.iter all_owned_ids ~f:(fun id ->
      let o = obj_exn t id in
      let new_timestamp = next_ts t in
      if Zone.equal o.zone Battlefield then
        remember_source t o ~characteristics:(Map.find before id)
          ~was_attached_to:(Map.find departing_attachments id)
          ~became:new_timestamp ~activating:None;
      retire_public_id t o;
      Cr_object.reset_for_zone_change o ~new_zone:Outside_game ~new_timestamp);
    let departed_ids = Set.union all_owned_ids (update_control t ~before) in
    (* CR 800.4a. A spell cast from a surviving player's graveyard (The
       Great Work) is still represented by a card. Exile that card before
       dropping the stack entry. Copies and abilities are independent of
       their sources, so check the controller of the stack object itself. *)
    (* CR 603.3d. A required target still awaiting a choice was never
       announced. Do not keep the ability if its chooser leaves. *)
    let abandoned stack_id =
      List.exists t.pending_target_choices ~f:(fun (id, chooser, _, _) ->
        Ids.Stack_item_id.equal id stack_id && leaves_game chooser)
      || match t.pending_prompt, t.pending_continuation with
         | Some (chooser, _), Some (Choose_trigger_target { stack_id = id; _ }) ->
           Ids.Stack_item_id.equal id stack_id && leaves_game chooser
         | _ -> false
    in
    t.stack
    <- List.filter t.stack ~f:(fun item ->
         match item.kind with
         | Spell { plan = { obj_id; _ }; origin = Cast_card; _ } ->
           if Set.mem all_owned_ids obj_id then false
           else if leaves_game item.controller then (
             ignore (move_object_to_zone t (obj_exn t obj_id) ~to_zone:Exile () : Zone.t);
             false)
           else true
         | Triggered _ when abandoned item.stack_id -> false
         | Spell { origin = (Cast_copy _ | Spell_copy); _ } | Triggered _ | Activated _ ->
           not (leaves_game item.controller));
    t.pending_triggers
    <- List.filter t.pending_triggers ~f:(fun tr -> not (leaves_game tr.controller));
    t.delayed_triggers <-
      List.filter t.delayed_triggers ~f:(fun d -> not (leaves_game d.trigger.controller));
    t.play_permissions <- List.filter t.play_permissions ~f:(fun grant ->
      not (leaves_game grant.player)
      && match grant.scope with Matching _ -> true | One (id, _) -> not (leaves id));
    t.commanders_pending_cz_sba
    <- List.filter t.commanders_pending_cz_sba ~f:(fun cid ->
         not (Set.mem all_owned_ids cid));
    t.pending_target_choices
    <- List.filter t.pending_target_choices ~f:(fun (stack_id, ctrl, _label, _cands) ->
         (player t ctrl).alive
         && List.exists t.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id stack_id));
    let prompt_for_dead_seat =
      match t.pending_prompt with
      | Some (p_seat, _) -> not (player t p_seat).alive
      | None -> false
    in
    if prompt_for_dead_seat
    then clear_pending_prompt ()
    else (
      match t.pending_continuation with
      | None -> ()
      | Some (Choose_trigger_target { stack_id; candidates }) ->
        (* A player can concede while a target prompt is visible. Rebuild
           it using the same legality check as a queued target choice. *)
        let chooser, _ = Option.value_exn t.pending_prompt in
        clear_pending_prompt ();
        Option.iter (List.find t.stack ~f:(fun item ->
          Ids.Stack_item_id.equal item.stack_id stack_id)) ~f:(fun item ->
          t.pending_target_choices <-
            (stack_id, chooser, item.card_name, candidates) :: t.pending_target_choices)
      | Some (Choose_activation_payment
                { plan = ({ obj_id; ability; targets; _ } as plan); candidates = Choose_recipient _ :: _ }) ->
        let target = Dsl.Bound_targets.primary targets in
        let chooser, _ = Option.value_exn t.pending_prompt in
        clear_pending_prompt ();
        let obj = obj_exn t obj_id in
        if not (Set.mem departed_ids obj_id)
           && List.mem (enumerate_targets_for_spec t ~caster:chooser ~source:obj (Dsl.Effect.activation_target ability.body))
                target ~equal:(Option.equal Action.Target.equal)
        then (
          match Cr_engine_targeting.activation_options t chooser obj ability with
          | Some ((min, _, choices) as options) when List.length choices >= min ->
            Cr_engine_targeting.offer_activation_payment t chooser obj plan options
          | _ -> ())
      | Some (Trigger_payment_prompt { item = { controller; _ }; payer; _ }) ->
        if (not (player t controller).alive) || not (player t payer).alive
        then clear_pending_prompt ()
      | Some
          ( Choose_x { action = Cast ({ obj_id; _ }, _) | Activate ({ obj_id; _ }, _); _ }
          | Choose_activation_payment { plan = { obj_id; _ }; _ }
          ) ->
        let obj_removed =
          Set.mem departed_ids obj_id
          ||
          match find_obj t obj_id with
          | None -> true
          | Some o -> Zone.equal o.zone Outside_game
        in
        if obj_removed then clear_pending_prompt ()
      | Some (Await_choice _) -> ()
    );
    Option.iter t.opening ~f:(fun op ->
      (* A departing player can have a private bottom choice even when a
         different seat holds the prompt returned by [advance]. *)
      List.iter losses ~f:(fun (seat, _) -> op.stage.(Seat.to_int seat) <- Kept);
      if List.length (alive_seats t) > 1
      then refresh_opening_prompt t op
      else (
        t.opening <- None;
        clear_pending_prompt ()));
    (* CR 610.3. This second one-shot effect needs no surviving controller. *)
    if List.length (alive_seats t) > 1 then (
      return_linked_exiles t (departures @ departing));
    List.iter losses ~f:(fun (seat, reason) ->
      ignore (emit t (Player_eliminated { seat; reason }) : Ids.Event_seq.t))
;;

let graveyard_moves t ids =
  let rules = collect_replacement_rules t () in
  List.map ids ~f:(fun id -> id, destination ~rules (obj_exn t id) Graveyard)
;;

let emit_destructions t victims =
  List.iter victims ~f:(fun (id, cause) ->
    let obj = obj_exn t id in
    ignore (emit t (Permanent_destroyed
      { card_id = id; card_name = Cr_object.physical_name obj; owner = obj.owner
      (* CR 903.9a is a later action. Its outcome is not known at destruction. *)
      ; returned_to_command_zone = Zone.equal obj.zone Command
      ; cause }) : Ids.Event_seq.t))
;;

(* Queue the entire group's dies triggers before detaching Equipment or
   moving any source. A replacement such as Rest in Peace prevents death. *)
let commit_burial t (action : Z.burial) cards graveyard_orders =
  let before = evaluate_battlefield t in
  let from_destroy, is_cost, on_departures =
    match action with
    | Destroy _ -> true, false, None
    | To_graveyard -> false, false, None
    | Sacrifice_cost -> false, true, None
    | Sacrifice_effect -> false, false, None
    | State_based (actions, returns) ->
      List.iter returns ~f:(fun id ->
        ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Command () : Zone.t));
      let elimination =
        match actions.losses with
        | [] -> None
        | losses -> Some (eliminate_players t losses)
      in
      false, false, elimination
  in
  let sacrifices =
    match action with
    | Sacrifice_cost | Sacrifice_effect -> List.map cards ~f:fst
    | State_based (actions, _) -> actions.sacrifices
    | Destroy _ | To_graveyard -> []
  in
  List.iter sacrifices ~f:(fun id -> fire_sacrificed t ~before (obj_exn t id));
  let moves = List.map cards ~f:(fun (id, zone) -> obj_exn t id, zone) in
  if not (List.is_empty moves && Option.is_none on_departures)
  then
    move_group
      t
      ~before
      ?on_departures
      ~graveyard_orders
      moves
      ~f:(fun ~skip_library_unlink ~on_departure ~on_graveyard (obj, dest) ->
        move_one
          t
          ~before
          obj
          ~to_zone:Graveyard
          ~from_destroy
          ~is_cost
          ~skip_library_unlink
          ~prepared_destination:dest
          ~on_departure
          ~on_graveyard
          ());
  match action with
  | To_graveyard | Sacrifice_cost | Sacrifice_effect -> ()
  | Destroy victims -> emit_destructions t victims
  | State_based (actions, _) ->
    emit_destructions t actions.deaths;
    List.iter actions.detach ~f:(fun id ->
      let obj = obj_exn t id in
      if Zone.equal obj.zone Battlefield then attach_equipment t obj None);
    List.iter actions.counters ~f:(fun (id, both) ->
      let obj = obj_exn t id in
      if Zone.equal obj.zone Battlefield
      then (
        ignore (Cr_object.remove_counters obj Plus_one both : int);
        ignore (Cr_object.remove_counters obj Minus_one both : int)))
;;

let put_in_graveyard_together t ?graveyard_orders action ids =
  let cards = graveyard_moves t ids in
  match graveyard_orders with
  | Some orders -> commit_burial t action cards orders
  | None ->
    if not
         (order_graveyards
            t
            { action = Bury (action, cards)
            ; announced = []
            ; orders = []
            ; groups = graveyard_groups t cards
            })
    then commit_burial t action cards []
;;

(* CR 701.17. Keep the cards in their libraries until every affected owner has ordered the
   cards that will actually reach a graveyard. *)
let mill t ids = put_in_graveyard_together t To_graveyard ids
let card_ids cards = List.map cards ~f:(fun (obj : Cr_object.t) -> obj.id)

let sacrifice_together t victims =
  put_in_graveyard_together t Sacrifice_effect (card_ids victims)
;;
let pay_sacrifices t victims graveyard_orders =
  put_in_graveyard_together t ~graveyard_orders Sacrifice_cost (card_ids victims)
;;

(* CR 404.3, 601.2g–h, 602.2b. Order before spending anything. The paid sacrifices
   themselves see the battlefield after activating mana abilities. *)
let prepare_sacrifice_cost t ~source_name (cost : Zone_frame.cost) victims =
  let seat, payment =
    match cost with
    | Activation activation -> activation.seat, activation.mana
    | Spell cast -> cast.seat, cast.payment
  in
  match victims with
  | [] | [ _ ] -> false
  | _
    when List.for_all victims ~f:(fun (card : Cr_object.t) -> Seat.equal card.owner seat)
    ->
    (* The payment prompt requests bottom first, preserving historical replays. *)
    false
  | _ ->
    let spent =
      List.filter_map payment.activations ~f:(fun act ->
        Option.some_if act.sacrifice_self act.source_id)
    in
    let projected =
      if List.is_empty spent
      then t
      else (
        let leaves id = List.mem spent id ~equal:Ids.Card_instance_id.equal in
        { t with
          battlefield = List.filter t.battlefield ~f:(Fn.non leaves)
        ; active_effects = List.filter t.active_effects ~f:(survives_departure ~leaves)
        })
    in
    let groups = graveyard_groups t (graveyard_moves projected (card_ids victims)) in
    if List.is_empty groups
    then false
    else (
      (* CR 101.4b, 708.9. Announce public sacrifices, never hidden discards. *)
      let cards =
        List.map victims ~f:(fun card ->
          if card.face_down
          then Option.value card.public_id ~default:card.id, "Face-down creature"
          else card.id, Cr_object.name card)
      in
      ignore
        (emit t (Sacrifice_cost_announced { seat; source_name; cards }) : Ids.Event_seq.t);
      let notice =
        Event.sacrifice_cost_text ~actor:(Seat.to_string seat) ~source_name cards
      in
      order_graveyards
        t
        { action = Sacrifice_payment cost
        ; groups
        ; orders = []
        ; announced = [ notice ]
        })
;;

let destroy_group t victims =
  let deaths = List.map victims ~f:(fun ((obj : Cr_object.t), cause) -> obj.id, cause) in
  put_in_graveyard_together t (Destroy deaths) (List.map deaths ~f:fst)
;;

let destroy_permanents t ?(bypass_indestructible = false) ?cause objects =
  let eval = evaluate_battlefield t in
  let cause =
    match cause, t.resolving_stack_context with
    | Some cause, _ -> cause
    | None, Some { resolving = { origin_stack_id = sid; controller = actor; card_name = sname; _ }; _ } ->
      Event.Destroy_cause.Effect { actor; source_name = sname; stack_id = Some sid }
    | None, None -> Combat_or_sba
  in
  let victims = List.filter_map objects ~f:(fun (obj : Cr_object.t) ->
    Option.bind (Map.find eval obj.id) ~f:(fun ev ->
      Option.some_if (bypass_indestructible || not (Evaluated_characteristics.has_keyword ev Indestructible))
        (obj, cause)))
  in
  destroy_group t victims;
  List.length victims
;;

let destroy_permanent t obj ~bypass_indestructible ?cause () =
  destroy_permanents t ~bypass_indestructible ?cause [ obj ] > 0
;;

let sba_state_snapshot t =
  let alive_bits =
    (if t.players.(0).alive then 1 else 0)
    + (if t.players.(1).alive then 2 else 0)
    + (if t.players.(2).alive then 4 else 0)
    + if t.players.(3).alive then 8 else 0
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
  let non_bf_zone_counts =
    Array.to_list
      (Array.map t.players ~f:(fun p ->
         ( List.length p.graveyard
         , List.length p.exile
         , List.length p.library
         , List.length p.command_zone )))
  in
  ( eval_cache_key_now t
  , alive_bits
  , t.commanders_pending_cz_sba
  , damage_list
  , non_bf_zone_counts )
;;

let equal_sba_snapshot (k1, a1, cz1, d1, z1) (k2, a2, cz2, d2, z2) =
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
  && List.equal
       (fun (g1, e1, lib1, cmd1) (g2, e2, lib2, cmd2) ->
         Int.equal g1 g2 && Int.equal e1 e2 && Int.equal lib1 lib2 && Int.equal cmd1 cmd2)
       z1
       z2
;;

let event_in_progress t =
  match pending_choice_origin t with
  | Standalone -> false
  | Rule_action | During_resolution | Replacement _ -> true
;;

(* CR 704.5j uses the current name and controller. The order of options is
   deterministic even for copies created in the same event. *)
let sba_choices t eval =
  let choices = ref [] in
  (* Consume eligibility at this check, including when the owner declines.
     A flicker may have moved the same card again before the check. *)
  List.dedup_and_sort t.commanders_pending_cz_sba ~compare:Ids.Card_instance_id.compare
  |> List.iter ~f:(fun id ->
    match find_obj t id with
    | Some obj when Zone.equal obj.zone Graveyard || Zone.equal obj.zone Exile ->
      choices := (obj.owner, Z.Commander_return obj.id) :: !choices
    | _ -> ());
  t.commanders_pending_cz_sba <- [];
  let groups =
    List.filter_map t.battlefield ~f:(fun id ->
      let obj = obj_exn t id in
      match Map.find eval id with
      | Some (ev : Evaluated_characteristics.t) when ev.is_legendary && not obj.phased_out ->
        Some ((ev.controller, ev.name), obj)
      | _ -> None)
    |> List.sort_and_group ~compare:(fun (a, _) (b, _) -> [%compare: Seat.t * string] a b)
  in
  List.iter groups ~f:(function
    | (((seat, name), _) :: _ :: _ as group) ->
      let group = List.map group ~f:snd in
      let options = List.sort group ~compare:(fun a b ->
        match Int.descending a.timestamp b.timestamp with
        | 0 -> Ids.Card_instance_id.compare b.id a.id
        | c -> c)
      in
      choices := (seat, Z.Legend (name, card_ids options)) :: !choices
    | _ -> ());
  !choices
;;

(* CR 101.4b–d, 704.3. A graveyard order is independent of a
   commander return. If its membership depends on a legend choice,
   schedule it as soon as that choice is known, restarting APNAP. *)
let sba_victims (actions : Z.sba) losers =
  List.stable_dedup
    (List.map actions.deaths ~f:fst @ actions.leaving @ losers)
    ~compare:Ids.Card_instance_id.compare
;;

let add_graveyard_tasks t (round : Z.sba_round) =
  let rules = collect_replacement_rules t () in
  let dest id = destination ~rules (obj_exn t id) Graveyard in
  let moves =
    List.map (sba_victims round.actions round.losers) ~f:(fun id -> id, dest id)
  in
  let uncertain seat =
    Map.exists round.pending ~f:(fun (_, tasks) ->
      List.exists tasks ~f:(function
        | Z.Legend (_, options) ->
          List.exists options ~f:(fun id ->
            let obj = obj_exn t id in
            Seat.equal obj.owner seat
            && (not obj.is_token)
            && (not (List.Assoc.mem moves id ~equal:Ids.Card_instance_id.equal))
            && Zone.equal (dest id) Graveyard)
        | _ -> false))
  in
  let pending =
    Map.mapi round.pending ~f:(fun ~key:seat ~data:((_, tasks) as entry) ->
      if List.Assoc.mem round.orders seat ~equal:Seat.equal
         || List.exists tasks ~f:(function
           | Z.Order_graveyard _ -> true
           | _ -> false)
      then entry
      else (
        match graveyard_cards t moves seat with
        | _ :: _ :: _ as cards when not (uncertain seat) ->
          false, tasks @ [ Z.Order_graveyard cards ]
        | _ -> entry))
  in
  { round with pending }
;;

let legend_labels t ~viewer name options =
  List.map options ~f:(fun id ->
    let obj = obj_exn t id in
    sprintf
      "%s (#%d) — %s, owned by %s"
      name
      (Ids.Card_instance_id.to_int (projected_id t ~viewer id))
      (if obj.tapped then "tapped" else "untapped")
      (Seat.to_string obj.owner))
;;

let ask_state_task t (round : Z.sba_round) seat = function
  | [] -> assert false
  | task :: rest ->
    let pending = Map.set round.pending ~key:seat ~data:(true, rest) in
    let decision = Z.State_choice ({ round with pending }, task) in
    (match task with
     | Commander_return id ->
       let obj = obj_exn t id in
       ask_commander_destination
         t
         ~hidden:false
         ~during_sba:true
         round.announced
         obj
         obj.zone
         decision
     | Order_graveyard cards -> ask_graveyard_order t seat round.announced cards decision
     | Legend (name, options) ->
       let question = sprintf "Legend rule: choose one %s to keep." name in
       choose_one
         ~suspend_sbas:true
         t
         seat
         (question_with_prior round.announced question)
         (legend_labels t ~viewer:(Some seat) name options)
         (Zone_choice decision))
;;

let collect_sba_choices t (round : Z.sba_round) =
  let description = function
    | Z.Commander_return id ->
      "Command zone for " ^ Cr_object.physical_name (obj_exn t id)
    | Legend (name, _) -> "Legend rule for " ^ name
    | Order_graveyard _ -> "Order cards in your graveyard"
  in
  let seats = apnap_order_in_game t ~active:t.active_seat in
  match
    List.find seats ~f:(fun seat ->
      not (List.is_empty (snd (Map.find_exn round.pending seat))))
  with
  | None ->
    put_in_graveyard_together
      t
      ~graveyard_orders:round.orders
      (State_based (round.actions, List.rev round.returns))
      (sba_victims round.actions round.losers)
  | Some seat ->
    let arranged, tasks = Map.find_exn round.pending seat in
    if arranged || List.length tasks = 1
    then ask_state_task t round seat tasks
    else
      choose_order
        t
        seat
        (question_with_prior
           round.announced
           "Choose the order of your state-based decisions.")
        tasks
        ~describe:description
        (Zone_choice (State_order (round, tasks)))
;;

let answer_state_task t seat (round : Z.sba_round) task indices =
  let round =
    match (task : Z.sba_task) with
    | Commander_return id ->
      let obj = obj_exn t id in
      let return = List.hd_exn indices = 0 in
      { round with
        announced = commander_notice obj obj.zone return :: round.announced
      ; returns = (if return then id :: round.returns else round.returns)
      }
    | Order_graveyard cards ->
      let notice, order = graveyard_order t seat cards indices in
      { round with announced = notice :: round.announced; orders = order :: round.orders }
    | Legend (name, options) ->
      let i = List.hd_exn indices in
      let losing = List.filteri options ~f:(fun j _ -> i <> j) in
      let losers = List.rev_append losing round.losers in
      let label = List.nth_exn (legend_labels t ~viewer:None name options) i in
      let notice = sprintf "%s chose to keep %s." (Seat.to_string seat) label in
      add_graveyard_tasks t { round with announced = notice :: round.announced; losers }
  in
  collect_sba_choices t round
;;

let creature_deaths t eval =
  (* CR 704.5f / 704.5g / 704.5h: Creature toughness <= 0 or lethal/deathtouch damage *)
  let dying_zero_toughness = ref [] in
  let dying_lethal_damage = ref [] in
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev
      when (not obj.phased_out) && Evaluated_characteristics.is_creature ev ->
      let tough = Evaluated_characteristics.effective_toughness ev in
      if tough <= 0
      then dying_zero_toughness := (obj, ev) :: !dying_zero_toughness
      else if (obj.damage_marked >= tough || obj.deathtouch_damage_marked)
              && not (Evaluated_characteristics.has_keyword ev Indestructible)
      then dying_lethal_damage := obj :: !dying_lethal_damage
    | _ -> ());
  let zero_toughness_cause (obj : Cr_object.t) (ev : Evaluated_characteristics.t) =
    let effect_matches eff = matches_filter t ~eval eff ~target_obj:obj ~target_eval:ev in
    let best =
      List.fold t.active_effects ~init:None ~f:(fun acc eff ->
        match eff.modification with
        | Modify_pt (_, dt)
          when dt < 0 && is_effect_currently_active t eff && effect_matches eff ->
          (match Map.find t.effect_provenance eff.id with
           | Some (actor, source_name, stack_id) when not (Seat.equal actor obj.owner)
             ->
             let cand = (eff.timestamp, eff.id), (actor, source_name, stack_id) in
             (match acc with
              | None -> Some cand
              | Some ((best_ts, best_id), _) ->
                let cmp =
                  match Int.compare eff.timestamp best_ts with
                  | 0 -> Int.compare eff.id best_id
                  | c -> c
                in
                if cmp > 0 then Some cand else acc)
           | _ -> acc)
        | _ -> acc)
    in
    match best with
    | Some (_, (actor, source_name, stack_id)) ->
      Event.Destroy_cause.Effect { actor; source_name; stack_id }
    | None -> Event.Destroy_cause.Combat_or_sba
  in
  let dying_zero_toughness_with_causes =
    List.map !dying_zero_toughness ~f:(fun (obj, ev) ->
      obj, zero_toughness_cause obj ev)
  in
  let lethal = List.map !dying_lethal_damage ~f:(fun obj ->
    let cause =
      match obj.last_noncombat_damage_source with
      | Some (actor, source_name, stack_id) when not (Seat.equal actor obj.owner) ->
        Event.Destroy_cause.Lethal_noncombat_damage { actor; source_name; stack_id }
      | _ -> Event.Destroy_cause.Combat_or_sba
    in
    obj, cause)
  in
  dying_zero_toughness_with_causes @ lethal
;;

(* CR 704.3, 704.7–8. Decide the entire set from one snapshot. In particular
   the legend chosen to stay can still die to lethal damage. Each permanent
   leaves once, and all death triggers see the same pre-departure battlefield. *)
let apply_permanent_sbas t eval losses choices =
  let deaths = creature_deaths t eval in
  let leaving = ref [] in
  let sacrifices = ref [] in
  let detach = ref [] in
  let counters = ref [] in
  List.iter t.battlefield ~f:(fun id ->
    let obj = obj_exn t id in
    (* CR 704.5h looks back only to the previous check. An indestructible
       survivor keeps the damage, but not a deferred destruction event. *)
    obj.deathtouch_damage_marked <- false;
    match Map.find eval id with
    | Some ev when not obj.phased_out ->
      let both = Int.min (Cr_object.counter_count obj Plus_one)
          (Cr_object.counter_count obj Minus_one) in
      if both > 0 then counters := (obj, both) :: !counters;
      if ev.is_planeswalker && Cr_object.counter_count obj Loyalty <= 0
      then leaving := obj :: !leaving;
      (* A Saga remains until its last chapter ability leaves the stack. *)
      if List.mem ev.subtypes Saga ~equal:Subtype.equal then
        Option.iter (chapters t ev) ~f:(fun entries ->
          check_chapters t obj ev entries;
          let chapter tr = tr.is_chapter && Ids.Card_instance_id.equal id tr.source.source_id
                           && same_source_object t tr.source in
          if obj.last_lore >= List.length entries
             && not (List.exists t.stack ~f:(fun i ->
                  match i.kind with Triggered tr -> chapter tr | Spell _ | Activated _ -> false))
             && not (List.exists t.pending_triggers ~f:chapter)
             && not (List.exists t.trigger_batches ~f:(function
                  | Order_triggers group | Place_triggers group -> List.exists group ~f:chapter))
          then (
            sacrifices := obj.id :: !sacrifices;
            leaving := obj :: !leaving));
      if List.mem ev.subtypes Subtype.Aura ~equal:Subtype.equal
      then (
        let valid = Option.exists obj.attached_to ~f:(fun tid ->
          Option.exists (Map.find eval tid) ~f:(fun target ->
            let spell = (active_rules t ev).spell in
            Option.exists (Dsl.Spell.enchant spell) ~f:(fun spec ->
              matches_permanent t ~caster:ev.controller ~source:obj spec (obj_exn t tid) target))) in
        if not valid then leaving := obj :: !leaving)
      else Option.iter obj.attached_to ~f:(fun tid ->
        if not (List.mem ev.subtypes Subtype.Equipment ~equal:Subtype.equal && can_equip t eval obj tid)
        then detach := obj :: !detach)
    | _ ->
      Option.iter obj.attached_to ~f:(fun tid ->
        if not (Option.exists (find_obj t tid) ~f:(fun o -> Zone.equal o.zone Battlefield))
        then detach := obj :: !detach));
  if List.is_empty losses && List.is_empty choices && List.is_empty deaths
     && List.is_empty !leaving && List.is_empty !detach && List.is_empty !counters
  then false
  else (
    let by_id = List.map ~f:(fun ((obj : Cr_object.t), cause) -> obj.id, cause) in
    let actions : Z.sba =
      { losses; deaths = by_id deaths; leaving = List.rev (card_ids !leaving)
      ; sacrifices = !sacrifices
      ; detach = card_ids !detach
      ; counters = List.map !counters ~f:(fun (obj, n) -> obj.id, n) }
    in
    (match choices with
     | [] -> put_in_graveyard_together t (State_based (actions, [])) (sba_victims actions [])
     | _ ->
       let pending =
         apnap_order_in_game t ~active:t.active_seat
         |> List.map ~f:(fun seat ->
           let tasks = List.filter_map choices ~f:(fun (owner, task) ->
             Option.some_if (Seat.equal seat owner) task) in
           seat, (false, tasks))
         |> Seat.Map.of_alist_exn
       in
       collect_sba_choices t (add_graveyard_tasks t
         { actions; announced = []; returns = []; losers = []; orders = []; pending }));
    true)
;;

let permanent_sbas t losses =
  let eval = evaluate_battlefield t in
  (* CR 506.4c–d. Losing the planeswalker type stops it being attacked.
     Regaining the type cannot restore that attack. *)
  if not (Map.is_empty t.combat.walker_targets) then
    t.combat.walker_targets <-
      Map.map t.combat.walker_targets ~f:(function
        | Attacked id when not (Option.exists (Map.find eval id) ~f:(fun ev -> ev.is_planeswalker)) ->
          Removed_from_combat
        | target -> target);
  apply_permanent_sbas t eval losses (sba_choices t eval)
;;

(** State-Based Actions (CR 704) looped to fixed point, including CR 903.9a commander
    return to command zone after death/exile triggers have queued. Detects genuine SBA
    cycles by checking for repeated states rather than an arbitrary low iteration cap. *)
let run_sbas t =
  let changed = ref true in
  let any_changed = ref false in
  let seen_states = ref [] in
  let iters = ref 0 in
  while !changed && Option.is_none t.outcome && not (event_in_progress t) do
    incr iters;
    (* CR 611.2b, 702.26f. Retire an ended duration before priority.
       A later vow or phasing back in cannot revive an old Promise. *)
    let expired_vow (eff : Cr_layers.Continuous_effect.t) =
      match eff.modification, eff.duration, eff.filter with
      | Cant_attack_seat _, Permanent_indefinite, Specific _ ->
        not (is_effect_currently_active t eff)
      | _ -> false
    in
    if List.exists t.active_effects ~f:expired_vow then
      ignore (filter_effects t ~f:(Fn.non expired_vow) : bool);
    List.iter t.battlefield ~f:(fun id ->
      let obj = obj_exn t id in
      Option.iter obj.paired_with ~f:(fun partner ->
        let eval = evaluate_battlefield t in
        match Map.find eval id, Map.find eval partner with
        | Some a, Some b when Seat.equal a.controller b.controller &&
          Evaluated_characteristics.is_creature a && Evaluated_characteristics.is_creature b &&
          Option.equal Ids.Card_instance_id.equal (obj_exn t partner).paired_with (Some id) -> ()
        | _ -> obj.paired_with <- None));
    if !iters >= 2
    then (
      let snap = sba_state_snapshot t in
      if List.exists !seen_states ~f:(equal_sba_snapshot snap)
      then
        failwithf
          "CR 704 SBA fixed-point loop repeated an identical state after %d iterations \
           (true cycle)"
          !iters
          ();
      seen_states := snap :: !seen_states);
    changed := false;
    let losses = losing_players t in
    (* CR 104.2a. Do not schedule decisions after a terminal loss. *)
    if not (List.is_empty losses) && List.length (alive_seats t) - List.length losses <= 1
    then (
      eliminate_players t losses ~before:(evaluate_battlefield t) ~departures:[];
      changed := true;
      ignore (check_game_over t : Event.Game_outcome.t option));
    (* 2. CR 704.5d / CR 111.8: Tokens in non-battlefield zones cease to exist and reset
       to Outside_game so they can never be returned by LTB exile triggers.
       Only scan player zones when tokens actually departed since the last SBA pass,
       preserving physical list identity for the battlefield evaluation cache. *)
    if not (List.is_empty t.departed_tokens)
    then (
      let candidates = t.departed_tokens in
      t.departed_tokens <- [];
      let has_candidate_in seat zone =
        List.exists candidates ~f:(fun id ->
          match find_obj t id with
          | Some o ->
            o.is_token && Seat.equal o.owner seat && Zone.equal o.zone zone
          | None -> false)
      in
      let drop_tokens xs =
        let rec any_token = function
          | [] -> false
          | id :: rest -> (obj_exn t id).is_token || any_token rest
        in
        if not (any_token xs)
        then xs
        else
          List.filter xs ~f:(fun id ->
            let obj = obj_exn t id in
            if obj.is_token
            then (
              retire_public_id t obj;
              Cr_object.reset_for_zone_change
                obj
                ~new_zone:Outside_game
                ~new_timestamp:(next_ts t);
              changed := true;
              false)
            else true)
      in
      List.iter (all_seats t) ~f:(fun s ->
        let p = player t s in
        if has_candidate_in s Graveyard then p.graveyard <- drop_tokens p.graveyard;
        if has_candidate_in s Exile then p.exile <- drop_tokens p.exile;
        if has_candidate_in s Hand then p.hand <- drop_tokens p.hand;
        if has_candidate_in s Library then p.library <- drop_tokens p.library;
        if has_candidate_in s Command then p.command_zone <- drop_tokens p.command_zone));
    if Option.is_none t.outcome && permanent_sbas t losses
    then changed := true;
    if !changed then any_changed := true
  done;
  ignore (check_game_over t : Event.Game_outcome.t option);
  !any_changed
;;

(* Deathmark and Falcon have a required player target in addition to
   optional permanents. Grasp chooses each opponent's permanent separately. *)
let announce_trigger_targets t seat stack_id ~primary rule ids =
  let selected = List.map ids ~f:(fun id -> Action.Target.Permanent id) in
  t.stack
  <- List.map t.stack ~f:(fun entry ->
       if not (Ids.Stack_item_id.equal entry.stack_id stack_id)
       then entry
       else (
         let target, targets =
           if primary
           then List.hd selected, List.drop selected 1
           else entry.target, selected
         in
         let choice =
           match targets with
           | [] -> No_choice
           | _ -> Additional_targets { rule; targets }
         in
         let target_rule = if primary then rule else entry.target_rule in
         List.iter selected ~f:(fun target ->
           check_ward_trigger t ~caster:seat ~target:(Some target) ~stack_id);
         { entry with
           target
         ; target_rule
         ; choice
         ; target_versions = target_versions t target choice
         }))
;;

let rec per_opponent t seat stack_id ids opponents =
  let rule =
    `Permanent (Object_filter.And [ Controlled_by Opponent; Not (Has_type Land) ])
  in
  match opponents with
  | [] -> announce_trigger_targets t seat stack_id ~primary:true rule (List.rev ids)
  | opp :: rest ->
    let item =
      List.find_exn t.stack ~f:(fun item ->
        Ids.Stack_item_id.equal item.stack_id stack_id)
    in
    let eval = evaluate_battlefield t in
    let cards =
      Cr_engine_targeting.candidates_for_item t item rule
      |> List.filter_map ~f:(function
        | Permanent id when Seat.equal (Map.find_exn eval id).controller opp -> Some id
        | _ -> None)
    in
    if List.is_empty cards
    then per_opponent t seat stack_id ids rest
    else
      choose_cards
        ~suspend_sbas:true
        t
        seat
        ("Grasp of Fate — " ^ Seat.to_string opp)
        ~min:0
        ~max:1
        cards
        (Zone_choice (Per_opponent (stack_id, ids, rest, cards)))
;;

let choose_trigger_permanents t (item : stack_item) eff =
  let seat = item.controller in
  let ask ?(primary = false) header max rule =
    let ids =
      Cr_engine_targeting.candidates_for_item t item rule
      |> List.filter_map ~f:(function
        | Permanent id -> Some id
        | _ -> None)
    in
    if max > 0 && not (List.is_empty ids)
    then
      choose_cards
        ~suspend_sbas:true
        t
        seat
        header
        ~min:0
        ~max:(Int.min max (List.length ids))
        ids
        (Zone_choice (Trigger_permanents (item.stack_id, rule, ids, primary)))
  in
  (* The trigger batch driver stops before placing any subsequent trigger. *)
  match (eff : Dsl.Effect.t) with
  | Core (Apply_continuous { target = Up_to (spec, limit); _ }
         | Counters (On_permanents (Up_to (spec, limit), _), _)
         | Set_status { target = Up_to (spec, limit); _ }) ->
    let source, trigger_amount =
      match item.kind with
      | Triggered tr -> filter_source t tr.source, tr.trigger_amount
      | Spell _ | Activated _ -> assert false
    in
    let ctx = filter_context ~source ~trigger_amount t ~eval:(evaluate_battlefield t) ~controller:seat in
    let n = Eval_filter.quantity ctx ~controller:seat limit in
    ask ~primary:true (sprintf "Choose up to %d target creatures" n) n (spec :> Target_spec.t)
  | Special Grasp_of_fate_etb ->
    per_opponent t seat item.stack_id [] (opponents_in_game t seat)
  | Special Falcon_give ->
    ask
      "Give any number of permanents to the chosen opponent"
      (List.length t.battlefield)
      (`Permanent (Object_filter.Controlled_by You))
  | Special Deathmark ->
    ask "Necron Deathmark — destroy up to one creature" 1 (`Creature Object_filter.Any)
  | _ -> ()
;;

let group_targets (eff : Dsl.Effect.t) =
  match eff with
  | Core (Apply_continuous { target = Up_to _; _ }
         | Counters (On_permanents (Up_to _, _), _)
         | Set_status { target = Up_to _; _ }) -> true
  | _ -> false
;;

let optional_target (tr : pending_trigger) =
  match tr.eff with
  | Core (Up_to_one_target _) -> true
  | eff -> group_targets eff
;;

let trigger_item ?(announcements = []) t (tr : pending_trigger) : stack_item =
  let stack_id = t.next_stack_id in
  { stack_id
  ; origin_stack_id = stack_id
  ; announcements
  ; controller = tr.controller
  ; card_name = tr.label
  ; oracle_text = tr.label
  ; source_card_id = tr.source.source_id
  ; target = None
  ; target_rule = (Dsl.Effect.target tr.eff)
  ; choice = No_choice
  ; target_versions = []
  ; kind = Triggered tr
  }
;;

let place_trigger ?(announcements = []) t (tr : pending_trigger) =
  let item = trigger_item ~announcements t tr in
  let stack_id = item.stack_id in
  t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
  let push item =
    t.consecutive_passes <- 0;
    t.stack <- item :: t.stack;
    choose_trigger_permanents t item tr.eff
  in
  if Target_spec.equal (Dsl.Effect.target tr.eff) `No_target || group_targets tr.eff then push item
  else (
    let optional = optional_target tr in
    match Cr_engine_targeting.primary_candidates t item with
    | [] ->
      (* CR 603.3d. Check required targets before asking for optional ones. *)
      if optional then push item
    | [ target ] when not optional ->
      push (retarget t item (Some target));
      check_ward_trigger t ~caster:tr.controller ~target:(Some target) ~stack_id
    | candidates ->
      let chooser =
        match tr.eff, tr.affected_seat with
        | Special Oath_land, Some upkeep -> upkeep
        | _ -> tr.controller
      in
      (* No target is announced until the choice is actually made. *)
      push item;
      let label = String.concat ~sep:" — " (tr.label :: announcements) in
      t.pending_target_choices <- t.pending_target_choices @ [ stack_id, chooser, label, candidates ])
;;

(* CR 603.3c–d, 700.2b. Announce modes before priority, even for a
   trigger without targets. Keep printed order separate from UI order. *)
let stack_trigger t (tr : pending_trigger) =
  match tr.eff with
  | Core (Modal { header; modes; presentation; min_choices; max_choices }) ->
    let legal = List.filter modes ~f:(fun (_, body) ->
      let item = trigger_item t { tr with eff = Core body } in
      Target_spec.equal item.target_rule `No_target
      || not (List.is_empty (Cr_engine_targeting.primary_candidates t item))) in
    if List.length legal >= min_choices then (
      let indexed = List.mapi legal ~f:(fun i (label, _) -> i, label) in
      let presented = match presentation with `Printed -> indexed | `Reversed -> List.rev indexed in
      choose ~suspend_sbas:true t tr.controller header ~min:min_choices ~max:max_choices
        (List.map presented ~f:snd)
        (Zone_choice (Trigger_mode (tr, legal, List.map presented ~f:fst))))
  | Core _ | Special _ -> place_trigger t tr
;;

(* CR 603.3b. The second pass is for abilities triggered by an ability
   triggering. Ward, triggered by announcing a target, is instead part of
   the next round after BOTH passes. *)
let start_trigger_batches t =
  let pending = List.rev t.pending_triggers in
  t.pending_triggers <- [];
  let regular, dependent = List.partition_tf pending ~f:(fun tr -> not tr.triggered_by_trigger) in
  let seats = apnap_order_in_game t ~active:t.active_seat in
  let batches triggers =
    List.filter_map seats ~f:(fun seat ->
      match List.filter triggers ~f:(fun (tr : pending_trigger) -> Seat.equal tr.controller seat) with
      | [] -> None
      | [ _ ] as group -> Some (Place_triggers group)
      | group -> Some (Order_triggers group))
  in
  t.trigger_batches <- batches regular @ batches dependent
;;

let trigger_description t (tr : pending_trigger) =
  let viewer = Some tr.controller in
  let subject = match tr.subject with
    | Some (Event_cards _) -> ""
    | Some (Event_permanent obj) ->
      sprintf
        "permanent #%d"
        (Ids.Card_instance_id.to_int (projected_id t ~viewer obj.source_id))
    | Some (Event_spell ({ stack_id = id; _ }, _) | Event_stack_item id) -> sprintf "stack #%d" (Ids.Stack_item_id.to_int id)
    | Some (Event_player seat) -> Seat.to_string seat
    | None -> "" in
  (* Two abilities from the same spell can have the same label and
     controller. Make a modal draw distinguishable from a fixed draw. *)
  let modes =
    match tr.eff with
    | Core (Modal { modes; _ } | Choose_in_turn { choices = modes; _ }) ->
      String.concat ~sep:" / " (List.map modes ~f:fst)
    | _ -> ""
  in
  let details = List.filter ~f:(Fn.non String.is_empty)
      [ subject
      ; modes
      ; Option.value_map tr.affected_seat ~default:"" ~f:Seat.to_string
      ; (if tr.trigger_amount = 0 then "" else sprintf "amount %d" tr.trigger_amount)
      ] in
  sprintf
    "%s (#%d)%s"
    tr.label
    (Ids.Card_instance_id.to_int (projected_id t ~viewer tr.source.source_id))
    (if List.is_empty details then "" else " — " ^ String.concat ~sep:", " details)
;;

let order_triggers t group =
  (* CR 603.3d. Skip impossible mandatory targets rather than requiring
     a player to order an ability that will immediately be removed. *)
  let group = List.filter group ~f:(fun (tr : pending_trigger) ->
    (player t tr.controller).alive
    && (Target_spec.equal (Dsl.Effect.target tr.eff) `No_target || optional_target tr
        || not (List.is_empty (Cr_engine_targeting.primary_candidates t (trigger_item t tr))))) in
  match group with
  | [] -> ()
  | [ _ ] -> t.trigger_batches <- Place_triggers group :: t.trigger_batches
  | first :: _ ->
    choose_order t first.controller
      "Order your triggers from bottom to top. The last one chosen resolves first."
      group ~describe:(trigger_description t) (Zone_choice (Trigger_order group))
;;

let check_sbas_and_flush t =
  let rec drive performed =
    if Option.is_some t.outcome || event_in_progress t then performed
    else if Option.is_some t.pending_prompt || not (List.is_empty t.pending_target_choices)
    then (
      (* An external departure can invalidate a pending target. Otherwise
         finish announcing this ability before placing the next one. *)
      if not (List.is_empty (losing_players t)) then (
        ignore (run_sbas t : bool);
        drive true)
      else performed)
    else match t.trigger_batches with
      | Order_triggers group :: rest ->
        t.trigger_batches <- rest;
        order_triggers t group;
        drive true
      | Place_triggers [] :: rest ->
        t.trigger_batches <- rest;
        drive performed
      | Place_triggers (tr :: remaining) :: rest ->
        t.trigger_batches <- Place_triggers remaining :: rest;
        if (player t tr.controller).alive then stack_trigger t tr;
        drive true
      | [] ->
        let changed = run_sbas t in
        if Option.is_some t.outcome || event_in_progress t || List.is_empty t.pending_triggers
        then performed || changed || event_in_progress t
        else (
          start_trigger_batches t;
          drive true)
  in
  let performed = drive false in
  prune_source_history t;
  performed
;;

let run_sbas_and_flush t = ignore (check_sbas_and_flush t : bool)
;;

let resume_zone_choice t seat (choice : Z.choice) indices =
  let index () = List.hd_exn indices in
  match choice with
  | Roll_order _ | Ignore_roll _ | Reroll _ | Exchange_roll _ ->
    Option.iter
      (Cr_engine_dice.resume t ~pay:execute_payment_plan ~add_effects choice indices)
      ~f:(complete_roll t)
  | Opening_permanent cards ->
    List.iter (select cards indices) ~f:(fun id ->
      enter_battlefield_object t (obj_exn t id) ~controller:seat ())
  | Entry_tap_order (batch, entry) ->
    finish_entry t batch { entry with tapped = index () = 1; untap_replacement = false }
  | Entry_controller (batch, request, opponents) ->
    let controller = List.nth_exn opponents (index ()) in
    prepare_entry t batch { request with controller } ~controller_chosen:true
  | Entry_mode (batch, entry, condition, name) ->
    land_entry t batch { entry with chosen_mode = Some (index ()) } condition name
  | Entry_life (batch, entry, name, amount) ->
    let paid = index () = 1 in
    if paid then lose_life t seat amount ~reason:name ~is_payment:true ();
    finish_entry t batch { entry with tapped = entry.tapped || not paid }
  | Entry_reveal (batch, entry, _types, eligible) ->
    List.iter (select eligible indices) ~f:(reveal_for_decision t);
    finish_entry t batch { entry with tapped = entry.tapped || List.is_empty indices }
  | Order_entries (order, seat, group) ->
    let chosen = select group indices in
    let notice =
      sprintf
        "%s ordered %s."
        (Seat.to_string seat)
        (String.concat ~sep:", " (List.map chosen ~f:(describe_entry t ~viewer:None)))
    in
    order_entries
      t
      { order with
        announced = notice :: order.announced
      ; ordered_rev = List.rev_append chosen order.ordered_rev
      }
  | Aura_attachment (returns, id, candidates) ->
    let target = List.nth_exn candidates (index ()) in
    return_auras
      t
      { returns with attachments = Map.set returns.attachments ~key:id ~data:target }
  | Commander (round, id, zone, hidden) ->
    let return = index () = 0 in
    let announced =
      if hidden
      then round.announced
      else commander_notice (obj_exn t id) zone return :: round.announced
    in
    command_zones
      t
      { round with
        announced
      ; selected = (if return then id :: round.selected else round.selected)
      }
  | Graveyard (round, cards) ->
    let notice, order = graveyard_order t seat cards indices in
    let orders = order :: round.orders in
    if not
         (order_graveyards t { round with orders; announced = notice :: round.announced })
    then (
      match round.action with
      | Move moves -> commit_moves t moves orders
      | Bury (action, cards) -> commit_burial t action cards orders
      | Sacrifice_payment cost ->
        let step : Stack_frame.step =
          match cost with
          | Activation activation -> Pay_activation (activation, orders)
          | Spell cast -> Commit_cast (cast, orders)
        in
        t.pending_steps <- Stack_step step :: t.pending_steps)
  | State_order (round, tasks) -> ask_state_task t round seat (select tasks indices)
  | State_choice (round, task) -> answer_state_task t seat round task indices
  | Draw_replacement -> complete_draw t seat ~return_commander:(index () = 1)
  | Transfer_damage (round, id, opponents) ->
    let recipient = List.nth_exn opponents (index ()) in
    let notice =
      sprintf
        "%s chose %s for Khârn (#%d)."
        (Seat.to_string seat)
        (Seat.to_string recipient)
        (Ids.Card_instance_id.to_int id)
    in
    transfer_damage
      t
      { round with
        announced = notice :: round.announced
      ; selected = (seat, id, recipient) :: round.selected
      }
  | Trigger_mode (tr, modes, presented) ->
    let positions = select presented indices |> List.sort ~compare:Int.compare in
    let announcements, bodies = List.unzip (select modes positions) in
    let body = match bodies with [ body ] -> body | _ -> Dsl.Core_effect.Sequence bodies in
    place_trigger ~announcements t { tr with eff = Core body }
  | Trigger_permanents (stack_id, rule, ids, primary) ->
    announce_trigger_targets t seat stack_id ~primary rule (select ids indices)
  | Per_opponent (stack_id, ids, rest, cards) ->
    per_opponent t seat stack_id (select cards indices @ ids) rest
  | Trigger_order group ->
    t.trigger_batches <- Place_triggers (select group indices) :: t.trigger_batches
;;

let rec zone_step t (step : Z.step) =
  if not (defer_if_suspended t (Zone_step step))
  then (
    match step with
    | Opening_actions [] -> ()
    | Opening_actions (seat :: rest) ->
      (* CR 103.6. Only kept hands qualify. Taking an action does not
         count as casting a spell or using the first land play. *)
      let cards = List.filter (player t seat).hand ~f:(fun id ->
        let def = lookup_def t (off_battlefield_face (obj_exn t id)) in
        List.mem def.statics Opening_hand_battlefield ~equal:Dsl.Static_def.equal)
      in
      if not (List.is_empty cards) then
        choose_cards ~suspend_sbas:true t seat "Begin with permanents on the battlefield?"
          ~min:0 ~max:(List.length cards) cards (Zone_choice (Opening_permanent cards));
      zone_step t (Opening_actions rest)
    | Prepare_entries batch -> prepare_entries t batch
    | Return_auras returns -> return_auras t returns
    | Draw_cards (seat, count) -> draw_cards t seat count
    | Transfer round -> transfer_damage t round
    | Draw_step -> fire_step t Draw
    | Land_played (seat, card_id) ->
      t.lands_played_this_turn <- t.lands_played_this_turn + 1;
      t.consecutive_passes <- 0;
      let card_name = Cr_object.name (obj_exn t card_id) in
      ignore (emit t (Land_played { seat; card_id; card_name }) : Ids.Event_seq.t))
;;

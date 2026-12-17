open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state
open Cr_engine_eval
module Dsl = Cr_card_dsl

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
  ?storm_spell
  ?(target_spec = Target_spec.No_target)
  ?(intervening_if = Dsl.Trigger_condition.Always)
  ?(trigger_amount = 0)
  ?(affected_seat = None)
  ?(optional_payment = None)
  ?(triggered_by_trigger = false)
  ?(at_next_end_step = false)
  eff
  =
  (* CR 400.7, 608.2k. Capture these objects at the event, before SBAs
     or other parts of the same effect can move them. *)
  let permanent id = Event_permanent (track_source (obj_exn t id)) in
  let subject =
    match storm_spell, (eff : Dsl.Effect.t) with
    | Some item, _ -> Some (Storm_spell item)
    | None, (Sacrifice_former_wearer id | Soulbond_pair (Some id)) -> Some (permanent id)
    | _ ->
      Option.map subject ~f:(function
        | Action.Target.Permanent id -> permanent id
        | Player seat -> Event_player seat
        | Stack_item id -> Event_stack_item id)
  in
  let trigger =
     { source = track_source (obj_exn t source_id)
     ; triggered_by_trigger
     ; controller
     ; label
     ; subject
     ; target_spec
     ; intervening_if
     ; eff
     ; trigger_amount
     ; affected_seat
     ; optional_payment
     }
  in
  if at_next_end_step
  then t.next_end_step_triggers <- trigger :: t.next_end_step_triggers
  else t.pending_triggers <- trigger :: t.pending_triggers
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
             ~subject:(Some (Stack_item stack_id))
             (Counter_target_spell
                { unless_pay = Some n; give_tokens = None; arcane_denial = false })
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

let unlink_from_zone t (obj : Cr_object.t) =
  let id = obj.id in
  let owner_p = player t obj.owner in
  let drop xs = List.filter xs ~f:(fun x -> not (Ids.Card_instance_id.equal x id)) in
  match obj.zone with
  | Library -> owner_p.library <- drop owner_p.library
  | Hand -> owner_p.hand <- drop owner_p.hand
  | Battlefield ->
    remove_from_combat t id;
    t.battlefield <- drop t.battlefield
  | Graveyard ->
    (* CR 400.7. A card that returns to the graveyard is a new object, even
       though we keep its ID. Revoke permission on every exit, including exile. *)
    owner_p.emry_castable_artifacts <- Set.remove owner_p.emry_castable_artifacts id;
    owner_p.graveyard <- drop owner_p.graveyard
  | Exile ->
    (* CR 400.7. Casting a spell and playing a land both leave exile
       without going through reset_for_zone_change. *)
    obj.exiled_playable_by <- None;
    obj.chosen_label <- None;
    owner_p.exile <- drop owner_p.exile
  | Command -> owner_p.command_zone <- drop owner_p.command_zone
  | Stack | Outside_game -> ()
;;

(* CR 603.4 and 608.2a. Use the same predicate at the event and just
   before checking targets at resolution. Entering untapped (Mystic
   Sanctuary) describes an event, unlike Howling Mine's intervening if. *)
let check_condition t ~eval ~(obj : Cr_object.t) ~controller ~trigger_amount ~affected_seat
    ~last_known (condition : Dsl.Trigger_condition.t) =
  let counters kind =
    match last_known with
    | Some info -> Option.value (Map.find info.counters kind) ~default:0
    | None -> Cr_object.counter_count obj kind
  in
  match condition with
  | Always -> true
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
  check_condition t ~eval:(fun () -> evaluate_battlefield t)
    ~obj:(obj_exn t tr.source.source_id) ~controller:tr.controller
    ~trigger_amount:tr.trigger_amount ~affected_seat:tr.affected_seat
    ~last_known:tr.source.last_known tr.intervening_if
;;

let attachment t (obj : Cr_object.t) =
  Option.map obj.attached_to ~f:(fun id -> id, (obj_exn t id).timestamp)
;;

(* Keep the last known battlefield information with the abilities that
   need it. Never look up a later incarnation of the source (CR 608.2h). *)
let remember_source t (obj : Cr_object.t) ~characteristics ~was_attached_to ~became ~activating =
  let remember source =
    if Ids.Card_instance_id.equal obj.id source.source_id && same_source_object t source
    then source.last_known <- Some { characteristics; counters = obj.counters; tapped = obj.tapped; was_attached_to; became }
  in
  let remember_trigger tr =
    remember tr.source;
    match tr.subject with
    | Some (Event_permanent subject) -> remember subject
    | _ -> ()
  in
  Option.iter activating ~f:remember;
  List.iter t.pending_triggers ~f:remember_trigger;
  List.iter t.next_end_step_triggers ~f:remember_trigger;
  List.iter t.trigger_batches ~f:(function
    | Order_triggers group | Place_triggers group -> List.iter group ~f:remember_trigger);
  List.iter t.stack ~f:(fun item ->
    match item.kind with
    | Triggered tr -> remember_trigger tr
    | Activated { source; _ } -> remember source
    | Spell _ -> ())
;;

let fire_matching_triggers
  ~(eval : Evaluated_characteristics.t Ids.Card_instance_id.Map.t)
  t
  ~matches
  ?only_source
  ?(controller_filter : Seat.t -> bool = fun _ -> true)
  ?(trigger_amount = 0)
  ?(affected_seat = None)
  ?(event_subject = None)
  ()
  =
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
          let def = lookup_def t (Cr_object.current_face obj) in
          List.iter def.triggers ~f:(fun trig ->
            if matches obj ev trig.event
               && ((not trig.requires_untapped) || not obj.tapped)
               && ((not trig.once_per_turn) || obj.triggered_this_turn = 0)
               && (match trig.eff with
                   | Soulbond_pair None ->
                     Option.is_none obj.paired_with && Evaluated_characteristics.is_creature ev
                     && Map.existsi eval ~f:(fun ~key:other ~data:ally ->
                       not (Ids.Card_instance_id.equal other id)
                       && Seat.equal ally.controller ev.controller
                       && Evaluated_characteristics.is_creature ally
                       && Option.is_none (obj_exn t other).paired_with)
                   (* “Each player's end step” requires a player (CR 800.4j). *)
                   | Fevered_visions_end_step -> (player t t.active_seat).alive
                   | Brotherhood -> Option.equal String.equal obj.chosen_label (Some "Brotherhood")
                   | _ -> true)
               && check_condition t ~eval:(fun () -> eval) ~obj ~controller:ev.controller
                    ~trigger_amount ~affected_seat ~last_known:None trig.condition
            then (
              if trig.once_per_turn
              then obj.triggered_this_turn <- obj.triggered_this_turn + 1;
              (* Only Repercussion needs the damaged object. Supplying it
                 to other effects could create an unannounced target. *)
              let uses_subject =
                match trig.event with
                | On_creature_dealt_damage -> Dsl.Effect.equal trig.eff Repercussion_damage
                | _ -> true
              in
              queue_trigger
                t
                ~source_id:id
                ~source_name:ev.name
                ~controller:ev.controller
                ~label:trig.label
                ~subject:(if uses_subject && Target_spec.equal trig.target No_target then event_subject else None)
                ~target_spec:trig.target
                ~intervening_if:trig.condition
                ~trigger_amount
                ~affected_seat
                ~optional_payment:trig.optional_payment
                ~triggered_by_trigger:(Dsl.Trigger_event.equal trig.event On_own_final_chapter_triggers)
                trig.eff)))
      | _ -> ()))
;;

let fire_triggers_in t ~eval ~event =
  fire_matching_triggers ~eval t ~matches:(fun _ _ -> Dsl.Trigger_event.equal event)
;;

let fire_triggers_for_event t = fire_triggers_in ~eval:(evaluate_battlefield t) t

(* CR 603.2c, 603.10a. Look back before the entire event. Imotekh
   sees one or more artifact cards per graveyard, including moves to
   the stack and battlefield, but cannot see its own reanimation. *)
let graveyard_departures t cards =
  let owners =
    List.filter_map cards ~f:(fun (obj : Cr_object.t) ->
      Option.some_if
        (Zone.equal obj.zone Graveyard && not obj.is_token && face_has_type t obj.oracle Artifact)
        obj.owner)
  in
  if not (List.is_empty owners) then
    fire_triggers_for_event t ~event:On_artifact_leaves_your_gy
      ~controller_filter:(List.mem owners ~equal:Seat.equal) ()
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
  if Seat.equal seat t.active_seat && has_active_perm_named t ~controller:seat "Wedding Ring"
  then (
    let eval = evaluate_battlefield t in
    List.iter t.battlefield ~f:(fun id ->
      match Map.find eval id with
      | Some ev when String.equal ev.name "Wedding Ring" && not ev.abilities_removed
                     && not (obj_exn t id).phased_out && not (Seat.equal ev.controller seat) ->
        queue_trigger t ~source_id:id ~source_name:ev.name ~controller:ev.controller
          ~label:"Wedding Ring" ~trigger_amount:amount eff
      | _ -> ()))
;;

let gain_life t seat amount ~reason =
  let p = player t seat in
  let final_amt = adjusted_life_gain t seat amount in
  if final_amt > 0 then (
    let old_life = p.life in
    let new_life = old_life + final_amt in
    p.life <- new_life;
    mirror_ring t seat (Gain_life (-2)) final_amt;
    p.life_gained_this_turn <- p.life_gained_this_turn + final_amt;
    ignore
      (emit t (Life_changed { seat; old_life; new_life; reason; cause = Life_gain })
       : Ids.Event_seq.t);
    fire_triggers_for_event
      t
      ~event:On_you_gain_life
      ~controller_filter:(fun c -> Seat.equal c seat)
      ~trigger_amount:final_amt
      ())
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

let check_chapters t (obj : Cr_object.t) =
  let lore = Cr_object.counter_count obj (Generic "Lore") in
  for n = obj.last_lore + 1 to Int.min 3 lore do
    let (target_spec, eff : Target_spec.t * Dsl.Effect.t) =
      match n with
      | 1 -> Opponent_player, Great_work_damage
      | 2 -> No_target, Create_tokens { token = Dsl.Token_spec.treasure; count = 3; for_opponent = false }
      | _ -> No_target, Great_work_final
    in
    queue_trigger t ~source_id:obj.id ~source_name:"The Great Work" ~controller:obj.controller
      ~label:(sprintf "The Great Work — chapter %d" n) ~target_spec eff;
    if n = 3 then
      fire_triggers_for_event t ~event:On_own_final_chapter_triggers
        ~controller_filter:(Seat.equal obj.controller) ()
  done;
  obj.last_lore <- lore
;;

let advance_great_work t (obj : Cr_object.t) =
  Cr_object.add_counters obj (Generic "Lore") 1;
  check_chapters t obj
;;

let untap_permanent t (obj : Cr_object.t) =
  if obj.tapped && Zone.equal obj.zone Battlefield then
    if Cr_object.counter_count obj Stun > 0
    then ignore (Cr_object.remove_counters obj Stun 1 : int)
    else (
      obj.tapped <- false;
      fire_triggers_for_event t ~event:On_self_untaps ~only_source:obj.id ())
;;

let attach_equipment t (eq : Cr_object.t) target =
  if not (Option.equal Ids.Card_instance_id.equal eq.attached_to target)
  then (
    (match eq.attached_to with
     | Some old when not eq.phased_out && String.equal eq.oracle.name "Grafted Wargear" ->
       queue_trigger t ~source_id:eq.id ~source_name:eq.oracle.name ~controller:eq.controller
         ~label:"Grafted Wargear — sacrifice former wearer" (Sacrifice_former_wearer old)
     | _ -> ());
    (* CR 701.3b–c. Re-equipping the same creature or detaching
       does not give the Equipment a new timestamp. *)
    if Option.is_some target then eq.refreshed_timestamp <- Some (next_ts t);
    eq.attached_to <- target)
;;

let equipment_entered t (obj : Cr_object.t) =
  if List.mem obj.subtypes Equipment ~equal:Subtype.equal then
    fire_triggers_for_event t ~event:On_etb_own_equipment
      ~controller_filter:(Seat.equal obj.controller) ()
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
let creature_entered t (obj : Cr_object.t) =
  let eval = evaluate_battlefield t in
  let entrant = Map.find_exn eval obj.id in
  let power = Evaluated_characteristics.effective_power entrant in
  fire_matching_triggers t ~eval
    ~matches:(fun source ev event ->
      let other = not (Ids.Card_instance_id.equal obj.id source.id) in
      let own = Seat.equal ev.controller entrant.controller in
      match event with
      | On_etb_other_creature -> other
      | On_etb_own_creature -> own
      | On_etb_another_own_creature -> own && other
      | On_etb_another_own_nontoken_creature -> own && other && not obj.is_token
      | On_etb_another_own_power_two_or_less -> own && other && power <= 2
      | On_etb_another_own_power_three_or_more -> own && other && power >= 3
      | On_etb_own_power_three_or_more -> own && power >= 3
      | On_etb_own_power_four_or_more -> own && power >= 4
      | _ -> false) ();
  List.iter t.battlefield ~f:(fun id ->
    let source = obj_exn t id in
    match Map.find eval id with
    | Some ev when not (Ids.Card_instance_id.equal id obj.id)
                   && Seat.equal ev.controller entrant.controller
                   && not ev.abilities_removed && not source.phased_out
                   && Evaluated_characteristics.has_keyword ev Soulbond
                   && Option.is_none source.paired_with && Evaluated_characteristics.is_creature ev ->
      queue_trigger t ~source_id:id ~source_name:ev.name ~controller:ev.controller
        ~label:"Soulbond" (Soulbond_pair (Some obj.id))
    | _ -> ());
  fire_triggers_in t ~eval ~event:On_etb_own_creature_or_artifact
    ~controller_filter:(Seat.equal entrant.controller) ();
  fire_triggers_in t ~eval ~event:On_etb_opp_creature
    ~controller_filter:(fun c -> not (Seat.equal c entrant.controller))
    ~affected_seat:(Some entrant.controller) ()
;;

type battlefield_entry =
  { obj : Cr_object.t
  ; entering_controller : Seat.t
  ; place : unit -> unit
  ; fire : unit -> unit
  }

let rec prepare_battlefield_entry
  t
  (obj : Cr_object.t)
  ~controller
  ~aura_target
  ?(force_tapped = false)
  ?(mdfc_land : Dsl.Mdfc_land_side.t option)
  ?override_types
  ?(controller_chosen = false)
  ~ready
  ()
  =
  (* CR 712.9. Choose the face before applying entry replacements. The
     actual card still has its front face in the source zone. *)
  let face =
    match mdfc_land with
    | None -> Cr_object.current_face obj
    | Some side ->
      { obj.oracle with
        name = side.name
      ; mana_cost = Card.Mana_cost.zero
      ; types = [ Land ]
      ; keywords = []
      ; power = None
      ; toughness = None
      ; effect_spec = Basic_or_dual_land side.colors
      }
  in
  let def = lookup_def t face in
  let types = Option.value override_types ~default:face.types in
  let etb_cond = Option.value_map mdfc_land ~default:def.land_etb ~f:(fun side -> side.etb) in
  let eff_types, removed =
    if List.mem types Land ~equal:Card.Card_type.equal then (
      let entrant =
        evaluate_entry t
          { obj with
            zone = Battlefield
          ; controller
          ; timestamp = t.next_timestamp
          ; subtypes = def.subtypes
          ; copy_of = Some face
          }
      in
      entrant.types, entrant.abilities_removed)
    else types, false
  in
  let etb_cond = if removed then Dsl.Land_etb_condition.Always_untapped else etb_cond in
  let eval = evaluate_battlefield t in
  let base_tapped =
    force_tapped
    || (match etb_cond with
      | Always_untapped | Untapped_if_reveal _ | Shock_pay_2_life | Bolt_pay_3_life -> false
      | Always_tapped -> true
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
      | Untapped_if_three_or_more_other_islands ->
        Map.count eval ~f:(fun ev ->
          Seat.equal ev.controller controller
          && Evaluated_characteristics.has_basic_land_type ev Island)
        < 3)
  in
  let was_cast = Zone.equal obj.zone Stack in
  let is_land = List.mem eff_types Land ~equal:Card.Card_type.equal in
  let is_creature =
    List.mem eff_types Card.Card_type.Creature ~equal:Card.Card_type.equal
  in
  let is_artifact =
    not def.is_planeswalker && List.mem eff_types Card.Card_type.Artifact ~equal:Card.Card_type.equal
  in
  (* A payment or reveal only avoids this land's own tap instruction.
     Keep any independent tap from the putting effect or a replacement. *)
  let etb_obj_id = Option.some_if (not removed && Option.is_none mdfc_land) obj.id in
  let rules = collect_replacement_rules t ?etb_obj_id () in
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
    | Proceed { event = Enters_battlefield { tapped; controller; extra_counters; _ }; _ } ->
      tapped, controller, extra_counters
    | _ -> base_tapped, controller, []
  in
  let place ~tapped () =
    unlink_from_zone t obj;
    obj.exiled_by <- None;
    if Option.is_some mdfc_land then (
      obj.copy_of <- Some face;
      t.active_effects
      <- { Cr_layers.Continuous_effect.id = next_eff_id t
         ; source_id = Some obj.id
         ; source_controller = final_ctrl
         ; timestamp = next_ts t
         ; duration = While_source_on_battlefield
         ; filter = Specific obj.id
         ; modification = Copy_oracle face
         ; from_static_ability = false
         }
         :: t.active_effects);
    obj.zone <- Battlefield;
    obj.controller <- final_ctrl;
    obj.visibility <- (if obj.face_down then Only [ final_ctrl ] else Public);
    obj.timestamp <- next_ts t;
    obj.tapped <- tapped || tapped_for_other_reason;
    obj.subtypes <- def.subtypes;
    obj.entered_this_turn <- true;
    obj.summoning_sick <- true;
    (match aura_target with
     | Some (Action.Target.Permanent tid) -> obj.attached_to <- Some tid
     | _ -> ());
    List.iter extra_counters ~f:(fun (k, n) -> Cr_object.add_counters obj k n);
    t.battlefield <- obj.id :: t.battlefield
  in
  let finish_entry () =
    equipment_entered t obj;
    (* Fire ETB triggers *)
    if Option.is_none override_types && (was_cast || not (String.equal def.name "Wedding Ring"))
    then fire_triggers_for_event t ~event:On_etb_self ~only_source:obj.id ();
    if is_creature then creature_entered t obj;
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
    then (
      fire_triggers_for_event
        t
        ~event:On_etb_own_land
        ~controller_filter:(fun c -> Seat.equal c obj.controller)
        ();
      fire_triggers_for_event
        t
        ~event:On_etb_opp_land
        ~controller_filter:(fun c -> not (Seat.equal c obj.controller))
        ~affected_seat:(Some obj.controller)
        ())
  in
  let enter ~tapped = ready { obj; entering_controller = final_ctrl; place = place ~tapped; fire = finish_entry } in
  let replacement = Entry obj.id in
  (* CR 614.12a–b, 119.4. Pay before this land can see the loss. Check
     affordability when presenting each choice, including a batch of lands. *)
  let offer_payment amount =
    after_choice t (fun () ->
      let p = player t final_ctrl in
      let can_pay =
        p.alive && p.life >= amount
        && match Cr_replacement.apply ~rules (Lose_life { seat = final_ctrl; amount }) with
           | Proceed _ -> true
           | Prevented _ -> false
      in
      if not can_pay then enter ~tapped:true
      else (
        let pay =
          if tapped_for_other_reason then sprintf "Pay %d life (still enters tapped)" amount
          else sprintf "Pay %d life to enter untapped" amount
        in
        choose_one ~replacement t final_ctrl face.name [ "Enter tapped"; pay ] (fun i ->
          if i = 1 then lose_life t final_ctrl amount ~reason:face.name ~is_payment:true ();
          enter ~tapped:(i <> 1))))
  in
  (* CR 616.1b, 616.1f. The chosen controller determines which other
     replacements apply and who makes any subsequent entry choices. *)
  if not controller_chosen && not removed
     && List.mem def.statics Enters_under_opp_control ~equal:Dsl.Static_def.equal
  then (
    let opponents = opponents_in_game t controller in
    after_choice t (fun () ->
      choose_one ~replacement t controller "Choose the entering permanent's controller"
        (List.map opponents ~f:Seat.to_string) (fun i ->
          prepare_battlefield_entry t obj ~controller:(List.nth_exn opponents i)
            ~controller_chosen:true ~aura_target ~force_tapped ?mdfc_land ?override_types ~ready ())))
  else if String.equal def.name "Struggle for Project Purity" then
    after_choice t (fun () ->
      choose_one ~replacement t final_ctrl def.name [ "Brotherhood"; "Enclave" ] (fun i ->
        obj.chosen_label <- Some (if i = 0 then "Brotherhood" else "Enclave");
        enter ~tapped:false))
  else match etb_cond with
  | Shock_pay_2_life -> offer_payment 2
  | Bolt_pay_3_life -> offer_payment 3
  | Untapped_if_reveal types ->
    after_choice t (fun () ->
      let eligible =
        List.filter (player t final_ctrl).hand ~f:(fun id ->
          let card = obj_exn t id in
          not (Ids.Card_instance_id.equal id obj.id)
          && Card.Oracle_card.is_land card.oracle
          && List.exists card.subtypes ~f:(function
            | Basic ty -> List.mem types ty ~equal:Basic_land_type.equal
            | _ -> false))
      in
      let prompt = if tapped_for_other_reason then "reveal a card? (still enters tapped)"
                   else "reveal a card to enter untapped?" in
      choose_cards ~replacement t final_ctrl (face.name ^ " — " ^ prompt)
        ~min:0 ~max:1 eligible (fun selected ->
          List.iter selected ~f:(fun id ->
            let card = obj_exn t id in
            if not (Card.Visibility.equal card.visibility Public) then (
              t.entry_reveals <- (id, card.timestamp, card.visibility) :: t.entry_reveals;
              card.visibility <- Public));
          enter ~tapped:(List.is_empty selected)))
  | _ -> enter ~tapped:false
;;

let enter_battlefield_object t obj ~controller ~aura_target ?force_tapped ?mdfc_land ?override_types () =
  prepare_battlefield_entry t obj ~controller ~aura_target ?force_tapped ?mdfc_land ?override_types
    ~ready:(fun entry ->
      graveyard_departures t [ entry.obj ];
      entry.place ();
      apply_entry_control t entry.obj;
      entry.fire ()) ()
;;

(* CR 603.6a. No member of a simultaneous group is present to see the
   payments. Once all choices finish, each sees every entry in the group. *)
let enter_battlefield_batch t ?force_tapped objects =
  (* CR 613.7m. Entry replacements can change the controller.
     Collect each controller's relative timestamps before placing any
     object. All the entrants see the same battlefield when they trigger. *)
  let describe entry =
    sprintf "%s (#%d)" (Cr_object.current_face entry.obj).name (Ids.Card_instance_id.to_int entry.obj.id)
  in
  let rec order entries announced ordered = function
    | [] ->
      let entries = List.rev ordered in
      graveyard_departures t (List.map entries ~f:(fun entry -> entry.obj));
      List.iter entries ~f:(fun entry -> entry.place ());
      List.iter entries ~f:(fun entry -> apply_entry_control t entry.obj);
      List.iter entries ~f:(fun entry -> entry.fire ())
    | seat :: rest ->
      let group = List.filter entries ~f:(fun entry -> Seat.equal entry.entering_controller seat) in
      let question = "Order your entering permanents by timestamp, oldest first." in
      choose_order t seat (question_with_prior announced question) group ~describe (fun chosen ->
        let announced =
          match chosen with
          | [] | [ _ ] -> announced
          | _ ->
            sprintf "%s ordered %s." (Seat.to_string seat)
              (String.concat ~sep:", " (List.map chosen ~f:describe)) :: announced
        in
        order entries announced (List.rev_append chosen ordered) rest)
  in
  let rec prepare rev_entries = function
    | [] ->
      order (List.rev rev_entries) [] [] (apnap_order_in_game t ~active:t.active_seat)
    | (obj, controller, aura_target) :: rest ->
      prepare_battlefield_entry t obj ~controller ~aura_target ?force_tapped
        ~ready:(fun entry -> prepare (entry :: rev_entries) rest) ()
  in
  prepare [] objects
;;

let enter_battlefield_together t ?force_tapped objects =
  enter_battlefield_batch t ?force_tapped
    (List.map objects ~f:(fun (obj, controller) -> obj, controller, None))
;;

(* CR 603.6c, 603.10d. A permanent leaving the game also leaves its
   controller's control. Only a phased-in object can trigger, and the
   controller and abilities are those from immediately before the event. *)
let leaving_battlefield t ~before (obj : Cr_object.t) =
  t.phased_static_grants <- Map.remove t.phased_static_grants obj.id;
  let fire = fire_triggers_in t ~eval:before ~only_source:obj.id in
  fire ~event:On_ltb_self ~trigger_amount:(Cr_object.counter_count obj Quest) ();
  fire ~event:On_lose_control_of_self ();
  (* CR 702.95e. A returning partner can immediately trigger soulbond again. *)
  Option.iter obj.paired_with ~f:(fun id -> (obj_exn t id).paired_with <- None);
  (* CR 701.3d, 704.5m. Detach before the zone change, even if the card will
     return or a land search suspends resolution before the next SBA check.
     Wargear remembers this wearer. *)
  attach_equipment t obj None;
  List.iter t.battlefield ~f:(fun id ->
    let attachment = obj_exn t id in
    if Option.equal Ids.Card_instance_id.equal attachment.attached_to (Some obj.id)
    then attach_equipment t attachment None)
;;

(* CR 303.4f. Enchant restrictions apply on entry and while attached.
   Choosing what a returning Aura enchants does not target it. *)
let can_enchant ~controller (spec : Target_spec.t) ev =
  match spec with
  | Target_creature -> Evaluated_characteristics.is_creature ev
  | Target_own_creature ->
    Evaluated_characteristics.is_creature ev && Seat.equal ev.controller controller
  | Target_creature_land_or_planeswalker ->
    Evaluated_characteristics.is_creature ev
    || Evaluated_characteristics.is_land ev
    || ev.is_planeswalker
  | _ -> false
;;

let return_exiled_cards t cards =
  (* Choose in APNAP order before any of these cards enters. A returning
     Aura cannot enchant a creature returning with it (CR 303.4f-g). *)
  let auras =
    List.concat_map (apnap_order_in_game t ~active:t.active_seat) ~f:(fun seat ->
      List.filter_map cards ~f:(fun (card : Cr_object.t) ->
        if Seat.equal seat card.owner then
          Option.map (lookup_def t card.oracle).aura_target ~f:(fun spec -> card, spec)
        else None))
  in
  List.iter cards ~f:(fun card -> card.exiled_by <- None);
  let enter attachments =
    List.filter_map cards ~f:(fun card ->
      let aura_target = Map.find attachments card.id in
      if Option.is_some aura_target || Option.is_none (lookup_def t card.oracle).aura_target
      then Some (card, card.owner, aura_target)
      else None)
    |> enter_battlefield_batch t
  in
  let rec select attachments = function
    | [] -> enter attachments
    | ((card : Cr_object.t), spec) :: rest ->
      let candidates =
        Map.filter (evaluate_battlefield t) ~f:(can_enchant ~controller:card.owner spec)
        |> Map.keys
      in
      (match candidates with
       | [] -> select attachments rest
       | _ ->
         choose_cards ~replacement:(Entry card.id) t card.owner
           ("Choose what " ^ card.oracle.name ^ " enchants")
           ~min:1 ~max:1 candidates (fun ids ->
             let target = Action.Target.Permanent (List.hd_exn ids) in
             select (Map.set attachments ~key:card.id ~data:target) rest))
  in
  after_choice t (fun () -> select Ids.Card_instance_id.Map.empty auras)
;;

(* CR 610.3, 111.8. Return the surviving cards together, including
   when Grasp leaves the game along with its owner (CR 800.4a).
   Each owner makes entry choices in APNAP order (CR 616.1). *)
let return_grasp_exiles t sources =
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
    |> return_exiled_cards t
;;

(* CR 603.6c, 603.10a. Inspect attachments, controllers and abilities
   before the death, including sources that die in the same event. *)
let death_triggers t ~before (dying : Cr_object.t) =
  let creature = Option.filter (Map.find before dying.id) ~f:Evaluated_characteristics.is_creature in
  fire_matching_triggers t ~eval:before
    ~matches:(fun source ev event ->
      let self = Ids.Card_instance_id.equal source.id dying.id in
      let own = Option.exists creature ~f:(fun c -> Seat.equal c.controller ev.controller) in
      match event with
      | On_dies_self -> self
      | On_dies_any_creature -> Option.is_some creature
      | On_dies_another_creature -> not self && Option.is_some creature
      | On_dies_own_creature -> own
      | On_dies_another_own_creature -> own && not self
      | On_dies_own_nontoken_creature -> own && not dying.is_token
      | On_equipped_creature_dies ->
        Option.is_some creature && Option.equal Ids.Card_instance_id.equal source.attached_to (Some dying.id)
      | _ -> false) ()
;;

let destination ~rules (obj : Cr_object.t) to_zone =
  let ev =
    Cr_replacement.Event_kind.Zone_change
      { obj_id = obj.id; owner = obj.owner; is_commander = obj.is_commander
      ; from_zone = obj.zone; to_zone }
  in
  match Cr_replacement.apply ~rules ev with
  | Proceed { event = Zone_change { to_zone = tz; _ }; _ } -> tz
  | _ -> to_zone
;;

let graveyard_arrival t owner =
  fire_triggers_for_event t ~event:On_card_put_into_opp_gy
    ~controller_filter:(fun c -> not (Seat.equal c owner))
    ~affected_seat:(Some owner) ()
;;

let move_one
  t
  ~before
  (obj : Cr_object.t)
  ~(to_zone : Zone.t)
  ?(to_top = true)
  ?(from_destroy = false)
  ?(is_cost = false)
  ?activating
  ?prepared_destination
  ?(return_commander = false)
  ?(on_grasp_leave = fun id -> return_grasp_exiles t [ id ])
  ?(on_graveyard = graveyard_arrival t)
  ()
  =
  let from_zone = obj.zone in
  let final_to_zone =
    match prepared_destination with
    | Some zone -> zone
    | None -> destination ~rules:(collect_replacement_rules t ~return_commander ()) obj to_zone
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
         || Zone.equal final_to_zone Command)
  then (
    match t.resolving_stack_context with
    | Some context when not (Seat.equal context.resolving.controller obj.owner) ->
      context.deeds_rev
      <- Event.Resolution_deed.Removed_permanent
           { victim = obj.owner; card_name = obj.oracle.name }
         :: context.deeds_rev
    | _ -> ());
  if leaving_bf
  then (
    if Option.is_none prepared_destination && Zone.equal final_to_zone Graveyard
    then death_triggers t ~before obj;
    leaving_battlefield t ~before obj);
  unlink_from_zone t obj;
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
  if Option.is_some obj.copy_of && not obj.is_token then
    obj.subtypes <- (lookup_def t obj.oracle).subtypes;
  Cr_object.reset_for_zone_change obj ~new_zone:final_to_zone ~new_timestamp;
  let owner_p = player t obj.owner in
  (match final_to_zone with
   | Library ->
     owner_p.library
     <- (if to_top then obj.id :: owner_p.library else owner_p.library @ [ obj.id ])
   | Hand -> owner_p.hand <- obj.id :: owner_p.hand
   | Battlefield -> t.battlefield <- obj.id :: t.battlefield
   | Graveyard ->
     owner_p.graveyard <- obj.id :: owner_p.graveyard;
     if not obj.is_token then on_graveyard obj.owner
   | Exile -> owner_p.exile <- obj.id :: owner_p.exile
   | Command -> owner_p.command_zone <- obj.id :: owner_p.command_zone
   | Stack | Outside_game -> ());
  if leaving_bf && String.equal obj.oracle.name "Grasp of Fate" then
    on_grasp_leave obj.id;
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
              fire_triggers_in t ~eval:before ~event:On_lose_control_of_self ~only_source:id ();
            remove_from_combat t id;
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
let hidden_commander t seat =
  let p = player t seat in
  let find ids =
    List.find_map ids ~f:(fun id ->
      let obj = obj_exn t id in
      Option.some_if obj.is_commander obj)
  in
  if not (List.is_empty p.command_zone) then None
  else match find p.hand with Some _ as obj -> obj | None -> find p.library
;;

(* CR 101.4, 903.9. Gather the decisions before a simultaneous event. A
   later player knows earlier public choices, but not cards in hidden zones.
   Both the public-zone SBA and hand/library replacement use the owner. *)
let ask_commander_destination ?(revealed = false) t ~during_sba announced (obj : Cr_object.t) zone finish =
  let hidden = not revealed && (Zone.equal obj.zone Hand || Zone.equal obj.zone Library) in
  let name = obj.oracle.name in
  let dest = Zone.to_string zone in
  let question, alternative =
    if during_sba then
      sprintf "Move %s from %s to the command zone?" name dest, "Leave in " ^ dest
    else if hidden then
      "If this move includes your commander, where should it go?", "Put into " ^ dest
    else
      sprintf "Move %s to the command zone instead of your %s?" name dest, "Put into " ^ dest
  in
  choose_one ~suspend_sbas:true t obj.owner (question_with_prior announced question)
    [ "Command zone"; alternative ] (fun i ->
      let announced =
        if hidden then announced
        else
          sprintf "%s chose %s for %s." (Seat.to_string obj.owner)
            (if i = 0 then "command zone" else dest) name :: announced
      in
      finish announced (i = 0))
;;

let choose_command_zones t ~revealed candidates finish =
  let rec collect announced selected = function
    | [] -> finish (List.rev selected)
    | (obj, zone) :: rest ->
      ask_commander_destination ~revealed t ~during_sba:false announced obj zone (fun announced return ->
        collect announced (if return then obj :: selected else selected) rest)
  in
  match candidates with
  | [] -> finish []
  | _ ->
    let ordered = List.concat_map (apnap_order_in_game t ~active:t.active_seat) ~f:(fun seat ->
      List.filter candidates ~f:(fun ((obj : Cr_object.t), _) -> Seat.equal seat obj.owner))
    in
    collect [] [] ordered
;;

(* CR 404.3, 101.4b. Only cards arriving in the same graveyard count.
   Offer the former insertion order first. Collect all owners' choices
   before moving anything or creating a trigger for the event. *)
let graveyard_cards moves seat =
  List.filter_map moves ~f:(fun ((obj : Cr_object.t), zone) ->
    Option.some_if (Zone.equal zone Graveyard && not obj.is_token && Seat.equal seat obj.owner) obj)
;;

let ask_graveyard_order t seat announced cards finish =
  let describe (obj : Cr_object.t) =
    sprintf "%s (#%d)" obj.oracle.name (Ids.Card_instance_id.to_int obj.id)
  in
  let question = "Order your cards in the graveyard, top first." in
  choose_order t seat (question_with_prior announced question) (List.rev cards) ~describe
    (fun chosen ->
      (* CR 400.6, 708.9. The owner can inspect a departing card now.
         Other players see its face only as it changes zones. *)
      let public_label (obj : Cr_object.t) =
        if obj.face_down then sprintf "Face-down creature (#%d)" (Ids.Card_instance_id.to_int obj.id)
        else describe obj
      in
      let notice = sprintf "%s ordered %s." (Seat.to_string seat)
        (String.concat ~sep:", " (List.map chosen ~f:public_label)) in
      finish (notice :: announced) (seat, List.map chosen ~f:(fun obj -> obj.id)))
;;

let choose_graveyard_orders ?(announced = []) t moves finish =
  let rec collect announced orders = function
    | [] -> finish orders
    | seat :: rest ->
      (match graveyard_cards moves seat with
       | [] | [ _ ] -> collect announced orders rest
       | cards ->
         ask_graveyard_order t seat announced cards (fun announced order ->
           collect announced (order :: orders) rest))
  in
  match moves with
  | [] | [ _ ] -> finish []
  | _ -> collect announced [] (apnap_order_in_game t ~active:t.active_seat)
;;

(* CR 610.3, 303.4f. An Aura returning when Grasp leaves cannot
   enchant another permanent departing in that same event. *)
let move_group t ~before ?on_departures ?(graveyard_orders = []) moves ~f =
  let grasps = ref [] in
  let on_grasp_leave id = grasps := id :: !grasps in
  let arrivals = ref [] in
  let on_graveyard owner = arrivals := owner :: !arrivals in
  let control_ended = List.fold moves ~init:false ~f:(fun changed move ->
    let _, ended = f ~on_grasp_leave ~on_graveyard move in
    ended || changed)
  in
  (* Keep move events and trigger discovery independent of the chosen order. *)
  List.iter graveyard_orders ~f:(fun (seat, ids) ->
    let p = player t seat in
    let placed = Ids.Card_instance_id.Set.of_list ids in
    p.graveyard <- ids @ List.filter p.graveyard ~f:(fun id -> not (Set.mem placed id)));
  (* CR 603.6c, 603.10a. "From anywhere" triggers check after the
     whole move. A dying source cannot see earlier cards in the group. *)
  List.iter (List.rev !arrivals) ~f:(graveyard_arrival t);
  match on_departures with
  | Some finish -> finish ~before ~grasps:!grasps
  | None ->
    if control_ended then ignore (update_control t ~before : Ids.Card_instance_id.Set.t);
    return_grasp_exiles t !grasps
;;

(* CR 903.9b precedes the move, unlike the graveyard/exile choice. Keep
   every object in its old zone until all owners have answered. *)
let move_cards_internal t ~to_top ~is_cost ~revealed moves =
  let candidates =
    List.filter_map moves ~f:(fun ((obj : Cr_object.t), (zone : Zone.t)) ->
      match obj.zone, zone with
      | Hand, Library | Library, Hand when not revealed ->
        Option.map (hidden_commander t obj.owner) ~f:(fun commander -> commander, zone)
      | Hand, Hand | Library, Library -> None
      | _, (Hand | Library) when obj.is_commander -> Some (obj, zone)
      | _ -> None)
    |> List.dedup_and_sort ~compare:(fun (a, _) (b, _) -> Ids.Card_instance_id.compare a.id b.id)
  in
  choose_command_zones t ~revealed candidates (fun returns ->
    let before =
      if List.exists moves ~f:(fun ((obj : Cr_object.t), _) -> Zone.equal obj.zone Battlefield)
      then evaluate_battlefield t
      else Ids.Card_instance_id.Map.empty
    in
    let returning (obj : Cr_object.t) =
      List.exists returns ~f:(fun o -> Ids.Card_instance_id.equal o.id obj.id)
    in
    (* CR 404.3, 614.6. For a revealed library split, determine the final
       destinations once. Only actual graveyard arrivals need ordering. *)
    let moves =
      if not revealed then moves
      else List.map moves ~f:(fun (obj, zone) ->
        let rules = collect_replacement_rules t ~return_commander:(returning obj) () in
        obj, destination ~rules obj zone)
    in
    let commit graveyard_orders =
      graveyard_departures t
        (List.filter_map moves ~f:(fun (obj, zone) -> Option.some_if (not (Zone.equal zone Graveyard)) obj));
      move_group t ~before ~graveyard_orders moves
        ~f:(fun ~on_grasp_leave ~on_graveyard (obj, to_zone) ->
          let prepared_destination = Option.some_if revealed to_zone in
          move_one t ~before obj ~to_zone ~to_top ~is_cost ~return_commander:(returning obj)
            ?prepared_destination ~on_grasp_leave ~on_graveyard ())
    in
    if revealed then choose_graveyard_orders t moves commit
    else commit [])
;;

let move_cards t ?(to_top = true) ?(is_cost = false) moves =
  move_cards_internal t ~to_top ~is_cost ~revealed:false moves
;;

let move_revealed_cards t moves =
  move_cards_internal t ~to_top:true ~is_cost:false ~revealed:true moves
;;

let matches_filter t ~eval eff ~target_obj ~target_eval =
  let find_source id = if Map.mem eval id then find_obj t id else None in
  Cr_layers.matches_filter ~eff ~find_source ~target_obj ~target_eval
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
    | Cant_attack_seat _ | Cant_block -> Some eff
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

let phase_out t ~controller ids =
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
      let static = Cr_layers.static_control_grants ~extra_defs:t.extra_defs obj ~active_effects:grants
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
  p.phase_in_at_untap <- returns @ p.phase_in_at_untap;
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

let phase_in_at_untap t seat =
  let p = player t seat in
  if not (List.is_empty p.phase_in_at_untap) then (
    let before = evaluate_battlefield t in
    let rec phase (Phase_in (id, timestamp, indirect)) =
      match find_obj t id with
      | Some o when o.phased_out && Timestamp.equal o.timestamp timestamp ->
        t.phased_static_grants <- Map.remove t.phased_static_grants id;
        o.phased_out <- false;
        List.iter indirect ~f:phase
      | _ -> ()
    in
    List.iter p.phase_in_at_untap ~f:phase;
    p.phase_in_at_untap <- [];
    ignore (update_control t ~before : Ids.Card_instance_id.Set.t))
;;

let token_from_oracle t ~controller ~tapped ~subtypes ~intrinsic_keywords
    (oracle : Card.Oracle_card.t) =
  let id = t.next_card_id in
  t.next_card_id <- Ids.Card_instance_id.succ id;
  let obj : Cr_object.t =
    { id
    ; oracle
    ; owner = controller
    ; controller
    ; control_origin = None
    ; zone = Battlefield
    ; timestamp = next_ts t
    ; refreshed_timestamp = None
    ; is_commander = false
    ; is_token = true
    ; intrinsic_keywords
    ; visibility = Public
    ; tapped
    ; summoning_sick = true
    ; phased_out = false
    ; face_down = false
    ; counters = Counter_kind.Map.empty
    ; damage_marked = 0
    ; deathtouch_damage_marked = false
    ; last_noncombat_damage_source = None
    ; attached_to = None
    ; last_lore = 0
    ; paired_with = None
    ; exiled_by = None
    ; exiled_playable_by = None
    ; entered_this_turn = true
    ; cast_from_hand = false
    ; mana_spent_colors = []
    ; mana_spent_total = 0
    ; chosen_label = None
    ; subtypes
    ; copy_of = None
    ; triggered_this_turn = 0
    ; activated_this_turn = 0
    ; used_abilities = []
    ; dealt_damage_this_turn = false
    ; suspected = false
    ; goaded_by = Seat.Set.empty
    ; stack_exit = Normal
    ; cant_be_blocked_this_turn = false
    ; cant_block_this_turn = false
    }
  in
  Hashtbl.set t.objects ~key:id ~data:obj;
  (* Apply ETB replacement effects (e.g., Authority of the Consuls / Blind Obedience) *)
  let rules = collect_replacement_rules t ~etb_obj_id:id () in
  let etb_ev =
    Cr_replacement.Event_kind.Enters_battlefield
      { obj_id = id
      ; controller
      ; types = oracle.types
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
  t.battlefield <- id :: t.battlefield;
  apply_entry_control t obj;
  equipment_entered t obj;
  (* Fire ETB triggers for entering tokens *)
  if List.mem oracle.types Creature ~equal:Card.Card_type.equal then creature_entered t obj;
  if List.mem oracle.types Artifact ~equal:Card.Card_type.equal
  then (
    fire_triggers_for_event
      t
      ~event:On_etb_own_artifact
      ~controller_filter:(fun c -> Seat.equal c obj.controller)
      ();
    if not (List.mem oracle.types Creature ~equal:Card.Card_type.equal)
    then
      fire_triggers_for_event
        t
        ~event:On_etb_own_creature_or_artifact
        ~controller_filter:(fun c -> Seat.equal c obj.controller)
        ());
  if List.mem oracle.types Land ~equal:Card.Card_type.equal
  then (
    fire_triggers_for_event
      t
      ~event:On_etb_own_land
      ~controller_filter:(fun c -> Seat.equal c obj.controller)
      ();
    fire_triggers_for_event
      t
      ~event:On_etb_opp_land
      ~controller_filter:(fun c -> not (Seat.equal c obj.controller))
      ~affected_seat:(Some obj.controller)
      ());
  obj
;;

let create_token t ~controller (spec : Dsl.Token_spec.t) =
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
  let intrinsic_keywords =
    List.filter spec.keywords ~f:(fun kw -> Option.is_none (Cr_keyword.to_protocol_keyword kw))
  in
  token_from_oracle t ~controller ~tapped:spec.tapped ~subtypes:spec.subtypes
    ~intrinsic_keywords oracle
;;

(* CR 707.2, 707.9b. Copy the card's printed characteristics, including
   mana cost. An offspring's 1/1 exception is itself copiable. Neither
   of these copies was cast or paid an offspring cost. *)
let create_token_copy t ~controller (oracle : Card.Oracle_card.t) =
  let subtypes = (lookup_def t oracle).subtypes in
  token_from_oracle t ~controller ~tapped:false ~subtypes ~intrinsic_keywords:[] oracle
;;

(* ========================================================================= *)
(* Damage, Draw & Payment Execution *)
(* ========================================================================= *)

let draw_one t seat =
  let p = player t seat in
  if p.alive then
    match p.library with
    | [] -> p.drew_from_empty_library <- true
    | top_id :: rest ->
      let obj = obj_exn t top_id in
      let draw () =
        p.library <- rest;
        obj.zone <- Hand;
        obj.visibility <- Only [ seat ];
        obj.timestamp <- next_ts t;
        p.hand <- top_id :: p.hand;
        p.cards_drawn_this_turn <- p.cards_drawn_this_turn + 1;
        ignore
          (emit t (Card_drawn { seat; card_name_private = obj.oracle.name })
           : Ids.Event_seq.t);
        (* Fire draw triggers *)
        mirror_ring t seat (Draw 1) 1;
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
          ~event_subject:(Some (Action.Target.Player seat))
          ();
        if p.cards_drawn_this_turn = 2
        then (
          fire_triggers_for_event
            t
            ~event:On_opp_draws_second_card
            ~controller_filter:(fun c -> not (Seat.equal c seat))
            ();
          if Seat.equal seat t.active_seat
          then fire_triggers_for_event t ~event:On_any_player_draws_second_card ())
      in
      (* CR 121.1, 614.6, 903.9b. Even the presence of a private decision is
         observable. A normal draw must not give away the commander's position
         by making the next conditional choice disappear. *)
      if Option.is_some (hidden_commander t seat)
      then
        choose_one ~suspend_sbas:true t seat
          "If this card is your commander, where should it go?"
          [ "Draw normally"; "Command zone" ]
          (fun i ->
            if i = 1 && obj.is_commander then (
              ignore (move_object_to_zone t obj ~to_zone:Command () : Zone.t);
              Option.iter t.resolving_stack_context ~f:(fun context ->
                context.final_summary <- Some
                  (sprintf "%s put %s in the command zone instead of drawing it"
                     (Seat.to_string seat) obj.oracle.name)))
            else draw ())
      else draw ()
;;

(* CR 121.2, 121.6b. Complete each individual draw and any replacement
   before looking at the next card. *)
let rec draw_cards t seat count =
  if count > 0 && (player t seat).alive then (
    let empty = List.is_empty (player t seat).library in
    draw_one t seat;
    if count > 1 && not empty then after_choice t (fun () -> draw_cards t seat (count - 1)))
;;

(* CR 615.5. One damage event may have several additional effects. Choose
   recipients before changing control. Players can still choose an opponent
   who is about to lose when state-based actions are next checked. *)
let damage_side_effects t (effects : Cr_replacement.Side_effect.t list) =
  let order = apnap_order_in_game t ~active:t.active_seat in
  let transfers = ref [] in
  let announced = ref [] in
  List.iter order ~f:(fun seat ->
    List.iter effects ~f:(function
      | Transfer_control_to_opponent id when Seat.equal (obj_exn t id).controller seat ->
        after_choice t (fun () ->
          let opponents = opponents_in_game t seat in
          let question = sprintf "Khârn (#%d) — choose an opponent to gain control"
              (Ids.Card_instance_id.to_int id) in
          choose_one ~replacement:Damage t seat (question_with_prior !announced question)
            (List.map opponents ~f:Seat.to_string) (fun i ->
              let recipient = List.nth_exn opponents i in
              announced := sprintf "%s chose %s for Khârn (#%d)." (Seat.to_string seat)
                  (Seat.to_string recipient) (Ids.Card_instance_id.to_int id) :: !announced;
              transfers := (seat, id, recipient) :: !transfers))
      | _ -> ()));
  after_choice t (fun () ->
    List.iter (List.rev !transfers) ~f:(fun (seat, id, recipient) ->
      grant_control t ~source_id:id ~source_controller:seat
        ~duration:Permanent_indefinite [ id, recipient ]));
  List.iter effects ~f:(function
    | Sokrates_draw { attacker_controller; defender; amount } ->
      List.iter order ~f:(fun seat ->
        if Seat.equal seat attacker_controller || Seat.equal seat defender
        then after_choice t (fun () -> draw_cards t seat amount))
    | _ -> ())
;;

let trigger_creature_damage t id amount =
  let eval = evaluate_battlefield t in
  fire_triggers_in t ~eval ~event:On_creature_dealt_damage
    ~event_subject:(Some (Permanent id)) ~trigger_amount:amount
    ~affected_seat:(Some (Map.find_exn eval id).controller) ()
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
  ?(on_creature_damage = trigger_creature_damage t)
  ?(is_commander = false)
  ?(commander_owner = source_controller)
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
  if amount <= 0 || not can_receive_damage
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
      (* CR 120.7. “Another source” compares objects. Combat labels
         include the type of hit, and distinct objects can share a name. *)
      let fire_one_damage () =
        if final_amt = 1 then
          fire_matching_triggers t ~eval:(evaluate_battlefield t)
            ~matches:(fun obj _ event ->
              Dsl.Trigger_event.equal event On_source_deals_exact_1_damage
              && not (Option.exists source_id ~f:(Ids.Card_instance_id.equal obj.id)))
            ~controller_filter:(Seat.equal source_controller)
            ~event_subject:(Some target) ()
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
           if is_combat && is_commander
           then (
             let def_p = player t defender in
             let idx = Seat.to_int commander_owner in
             def_p.commander_damage_from.(idx)
             <- def_p.commander_damage_from.(idx) + final_amt);
           if (not is_combat) && not (Seat.equal defender source_controller)
           then (
             let sp = player t source_controller in
             sp.noncombat_damage_dealt_to_opps_this_turn
             <- sp.noncombat_damage_dealt_to_opps_this_turn + final_amt;
             fire_triggers_for_event
               t
               ~event:On_noncombat_damage_to_opp ~affected_seat:(Some defender)
               ~controller_filter:(fun c -> Seat.equal c source_controller)
               ~trigger_amount:final_amt
               ());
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
              (match find_obj t sid with
               | Some obj ->
                 Option.iter obj.paired_with ~f:(fun other ->
                   let eval = evaluate_battlefield t in
                   List.iter [ sid; other ] ~f:(fun lookout ->
                     match Map.find eval lookout with
                     | Some ev when not ev.abilities_removed && String.equal ev.name "Tandem Lookout" ->
                       queue_trigger t ~source_id:sid ~source_name ~controller:source_controller
                         ~label:"Tandem Lookout draw" (Draw 1)
                     | _ -> ()))
               | None -> ());
              (* Check Auras attached to [sid] *)
              List.iter t.battlefield ~f:(fun aid ->
                match find_obj t aid with
                | Some aobj
                  when Option.equal Ids.Card_instance_id.equal aobj.attached_to (Some sid)
                  ->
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
           fire_one_damage ();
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
            if Evaluated_characteristics.is_creature ev then on_creature_damage tid final_amt;
            fire_one_damage ();
            final_amt
          | _ -> 0)
       | Stack_item _ -> 0)
    | _ -> 0)
;;

let execute_payment_plan t seat (plan : Cr_mana.Payment_plan.t) =
  let p = player t seat in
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
      let source_name = (Cr_object.current_face obj).name in
      if act.life_cost > 0 then (
        remaining_life := !remaining_life - act.life_cost;
        lose_life t seat act.life_cost ~reason:source_name ~is_payment:true ());
      (match act.tap_cost with
       | Tap_without_symbol -> obj.tapped <- true
       | Tap_symbol ->
         obj.tapped <- true;
         if List.exists (lookup_def t (Cr_object.current_face obj)).triggers ~f:(fun tr ->
              Dsl.Trigger_event.equal tr.event On_self_tapped_for_mana)
         then fire_triggers_for_event t ~event:On_self_tapped_for_mana ~only_source:obj.id ()
       | No_tap ->
         let def = lookup_def t (Cr_object.current_face obj) in
         Option.iter (counter_mana_ability def) ~f:(fun (kind, count, _, _) ->
           ignore (Cr_object.remove_counters obj kind count : int));
         if String.equal source_name "Vivi Ornitier"
         then obj.activated_this_turn <- obj.activated_this_turn + 1);
      if act.self_damage > 0 then (
        let lifelink = mana_source_has_lifelink t obj.id in
        let dealt =
          deal_damage t ~source_id:(Some obj.id) ~source_controller:seat
            ~source_name ~target:(Player seat) ~amount:act.self_damage ~is_combat:false ()
        in
        if dealt > 0 && lifelink then
          gain_life t seat dealt ~reason:(source_name ^ " lifelink"));
      if act.sacrifice_self
      then ignore (move_object_to_zone t obj ~to_zone:Graveyard ~is_cost:true () : Zone.t));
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
        if p.commander_damage_from.(Seat.to_int from_seat) >= 21
        then Some (seat, Commander_damage { from_seat })
        else None))
;;

(* CR 704.3, 800.4a. Clear all departing players' effects together, after
   checking the battlefield as it was when this round of SBAs began. *)
let eliminate_players t losses ~before ~grasps =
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
      p.graveyard <- [];
      p.emry_castable_artifacts <- Ids.Card_instance_id.Set.empty;
      p.exile <- [];
      p.command_zone <- []);
    Set.iter all_owned_ids ~f:(fun id ->
      let o = obj_exn t id in
      let new_timestamp = next_ts t in
      if Zone.equal o.zone Battlefield then
        remember_source t o ~characteristics:(Map.find before id)
          ~was_attached_to:(Map.find departing_attachments id)
          ~became:new_timestamp ~activating:None;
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
         | Spell { obj_id; is_copy = false; _ } ->
           if Set.mem all_owned_ids obj_id then false
           else if leaves_game item.controller then (
             ignore (move_object_to_zone t (obj_exn t obj_id) ~to_zone:Exile () : Zone.t);
             false)
           else true
         | Triggered _ when abandoned item.stack_id -> false
         | Spell { is_copy = true; _ } | Triggered _ | Activated _ ->
           not (leaves_game item.controller));
    t.pending_triggers
    <- List.filter t.pending_triggers ~f:(fun tr -> not (leaves_game tr.controller));
    t.next_end_step_triggers
    <- List.filter t.next_end_step_triggers ~f:(fun tr -> not (leaves_game tr.controller));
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
                { obj_id; ability; target; candidates = Choose_recipient _ :: _ }) ->
        let chooser, _ = Option.value_exn t.pending_prompt in
        clear_pending_prompt ();
        let obj = obj_exn t obj_id in
        if not (Set.mem departed_ids obj_id)
           && List.mem (enumerate_targets_for_spec t ~caster:chooser ability.target)
                target ~equal:(Option.equal Action.Target.equal)
        then (
          match Cr_engine_targeting.activation_options t chooser obj ability with
          | Some ((min, _, choices) as options) when List.length choices >= min ->
            Cr_engine_targeting.offer_activation_payment t chooser obj ability ~target options
          | _ -> ())
      | Some (Trigger_payment_prompt { item = { controller; _ }; payer; _ }) ->
        if (not (player t controller).alive) || not (player t payer).alive
        then clear_pending_prompt ()
      | Some
          ( Choose_x_spell_cast { obj_id; _ }
          | Choose_x_ability_activate { obj_id; _ }
          | Choose_activation_payment { obj_id; _ }
          | Choose_vivi_mana { obj_id; _ } ) ->
        let obj_removed =
          Set.mem departed_ids obj_id
          ||
          match find_obj t obj_id with
          | None -> true
          | Some o -> Zone.equal o.zone Outside_game
        in
        if obj_removed then clear_pending_prompt ()
      | Some (Resume_choice _) -> ()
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
      let departed_grasps =
        List.filter departing ~f:(fun id -> String.equal (obj_exn t id).oracle.name "Grasp of Fate")
      in
      return_grasp_exiles t (grasps @ departed_grasps));
    List.iter losses ~f:(fun (seat, reason) ->
      ignore (emit t (Player_eliminated { seat; reason }) : Ids.Event_seq.t))
;;

let graveyard_moves t victims =
  let rules = collect_replacement_rules t () in
  List.map victims ~f:(fun obj -> obj, destination ~rules obj Graveyard)
;;

(* Queue the entire group's dies triggers before detaching Equipment or
   moving any source. A replacement such as Rest in Peace prevents death. *)
let put_in_graveyard_together t ?(returns = []) ?graveyard_orders ?on_departures ?(finish = fun () -> ())
    ~from_destroy ~is_cost victims =
  let return_commanders () =
    List.iter returns ~f:(fun obj -> ignore (move_object_to_zone t obj ~to_zone:Command () : Zone.t))
  in
  if List.is_empty victims && Option.is_none on_departures then (return_commanders (); finish ())
  else (
    let before = evaluate_battlefield t in
    let moves = graveyard_moves t victims in
    let commit graveyard_orders =
      List.iter moves ~f:(fun (obj, dest) ->
        if Zone.equal obj.zone Battlefield && Zone.equal dest Graveyard
        then death_triggers t ~before obj);
      return_commanders ();
      move_group t ~before ?on_departures ~graveyard_orders moves
        ~f:(fun ~on_grasp_leave ~on_graveyard (obj, dest) ->
          move_one t ~before obj ~to_zone:Graveyard ~from_destroy ~is_cost
            ~prepared_destination:dest ~on_grasp_leave ~on_graveyard ());
      finish ()
    in
    match graveyard_orders with
    | Some orders -> commit orders
    | None -> choose_graveyard_orders t moves commit)
;;

(* CR 701.17. Keep the cards in their libraries until every affected
   owner has ordered the cards that will actually reach a graveyard. *)
let mill t ids =
  put_in_graveyard_together t ~from_destroy:false ~is_cost:false (List.map ids ~f:(obj_exn t))
;;

let sacrifice_together t victims =
  put_in_graveyard_together t ~from_destroy:false ~is_cost:false victims
;;

(* CR 404.3, 601.2g–h, 602.2b. Gather owners' decisions before spending
   anything. Keep the sacrifice itself in payment order, after mana
   abilities, with the battlefield as it stands at that point. *)
let prepare_sacrifice_cost t ~seat ~source_name ~(plan : Cr_mana.Payment_plan.t) victims pay =
  let ready graveyard_orders =
    pay (fun () ->
      put_in_graveyard_together t ~from_destroy:false ~is_cost:true ~graveyard_orders victims)
  in
  match victims with
  | [] | [ _ ] -> ready []
  | _ when List.for_all victims ~f:(fun card -> Seat.equal card.owner seat) ->
    (* The payment prompt requests bottom first. Each arrival is
       prepended, preserving both the choice and historical replays. *)
    ready []
  | _ ->
    (* A source sacrificed for mana can supply or suppress a graveyard
       replacement. Preview its departure without executing any cost. *)
    let spent = List.filter_map plan.activations ~f:(fun act ->
      Option.some_if act.sacrifice_self act.source_id) in
    let projected =
      if List.is_empty spent then t
      else (
        let leaves id = List.mem spent id ~equal:Ids.Card_instance_id.equal in
        { t with battlefield = List.filter t.battlefield ~f:(Fn.non leaves)
        ; active_effects = List.filter t.active_effects ~f:(survives_departure ~leaves) })
    in
    let moves = graveyard_moves projected victims in
    let needs_order owner = List.length (graveyard_cards moves owner) > 1 in
    if List.exists (apnap_order_in_game t ~active:t.active_seat) ~f:needs_order
    then (
      (* CR 101.4b, 708.9. Later decision-makers see every public
         sacrifice, never a hidden discard. Also distinguish a saved
         unpaid cost from older prefixes which committed immediately. *)
      let cards = List.map victims ~f:(fun card ->
        card.id, if card.face_down then "Face-down creature" else (Cr_object.current_face card).name)
      in
      ignore (emit t (Sacrifice_cost_announced { seat; source_name; cards }) : Ids.Event_seq.t);
      let notice = Event.sacrifice_cost_text ~actor:(Seat.to_string seat) ~source_name cards in
      choose_graveyard_orders ~announced:[ notice ] t moves ready)
    else ready []
;;

let emit_destructions t victims =
  List.iter victims ~f:(fun ((obj : Cr_object.t), cause) ->
    ignore (emit t (Permanent_destroyed
      { card_id = obj.id; card_name = obj.oracle.name; owner = obj.owner
      (* CR 903.9a is a later action. Its outcome is not known at destruction. *)
      ; returned_to_command_zone = Zone.equal obj.zone Command
      ; cause }) : Ids.Event_seq.t))
;;

let destroy_group t victims =
  put_in_graveyard_together t ~from_destroy:true ~is_cost:false
    ~finish:(fun () -> emit_destructions t victims) (List.map victims ~f:fst)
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
  | Rule_action | During_resolution _ | Replacement _ -> true
;;

type sba_choice =
  | Commander_return of Cr_object.t
  | Legend of string * Cr_object.t list
  | Order_graveyard of Cr_object.t list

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
      choices := (obj.owner, Commander_return obj) :: !choices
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
      choices := (seat, Legend (name, options)) :: !choices
    | _ -> ());
  !choices
;;

(* CR 101.4b–d, 704.3. A graveyard order is independent of a
   commander return. If its membership depends on a legend choice,
   schedule it as soon as that choice is known, restarting APNAP. *)
let collect_sba_choices t choices ~victims finish =
  let description = function
    | Commander_return obj -> "Command zone for " ^ obj.oracle.name
    | Legend (name, _) -> "Legend rule for " ^ name
    | Order_graveyard _ -> "Order cards in your graveyard"
  in
  let seats = apnap_order_in_game t ~active:t.active_seat in
  let initial = List.map seats ~f:(fun seat ->
    let tasks = List.filter_map choices ~f:(fun (owner, task) ->
      Option.some_if (Seat.equal seat owner) task) in
    seat, (false, tasks)) |> Seat.Map.of_alist_exn
  in
  let rules = collect_replacement_rules t () in
  let add_orders pending losers ordered =
    let moves = List.map (victims losers) ~f:(fun obj -> obj, destination ~rules obj Graveyard) in
    let uncertain seat =
      Map.exists pending ~f:(fun (_, tasks) ->
        List.exists tasks ~f:(function
          | Legend (_, options) ->
            List.exists options ~f:(fun obj ->
              Seat.equal obj.owner seat && not obj.is_token
              && not (List.exists moves ~f:(fun (o, _) -> Ids.Card_instance_id.equal o.id obj.id))
              && Zone.equal (destination ~rules obj Graveyard) Graveyard)
          | _ -> false))
    in
    Map.mapi pending ~f:(fun ~key:seat ~data:((_, tasks) as entry) ->
      if List.Assoc.mem ordered seat ~equal:Seat.equal
         || List.exists tasks ~f:(function Order_graveyard _ -> true | _ -> false)
      then entry
      else (
        match graveyard_cards moves seat with
        | _ :: _ :: _ as cards when not (uncertain seat) -> false, tasks @ [ Order_graveyard cards ]
        | _ -> entry))
  in
  let rec collect announced returns losers orders pending =
    match List.find seats ~f:(fun seat -> not (List.is_empty (snd (Map.find_exn pending seat)))) with
    | None -> finish (List.rev returns) losers orders
    | Some seat ->
      let arranged, tasks = Map.find_exn pending seat in
      let ask = function
        | [] -> assert false
        | task :: rest ->
          let pending = Map.set pending ~key:seat ~data:(true, rest) in
          match task with
          | Commander_return obj ->
            ask_commander_destination t ~during_sba:true announced obj obj.zone
              (fun announced return ->
                collect announced (if return then obj :: returns else returns) losers orders pending)
          | Order_graveyard cards ->
            ask_graveyard_order t seat announced cards (fun announced order ->
              collect announced returns losers (order :: orders) pending)
          | Legend (name, options) ->
            let question = sprintf "Legend rule: choose one %s to keep." name in
            let labels = List.map options ~f:(fun obj ->
              sprintf "%s (#%d) — %s, owned by %s" name (Ids.Card_instance_id.to_int obj.id)
                (if obj.tapped then "tapped" else "untapped") (Seat.to_string obj.owner))
            in
            choose_one ~suspend_sbas:true t seat (question_with_prior announced question) labels (fun i ->
              let losing = List.filteri options ~f:(fun j _ -> i <> j) in
              let losers = List.rev_append losing losers in
              let notice = sprintf "%s chose to keep %s." (Seat.to_string seat) (List.nth_exn labels i) in
              collect (notice :: announced) returns losers orders (add_orders pending losers orders))
      in
      if arranged then ask tasks
      else choose_order t seat
        (question_with_prior announced "Choose the order of your state-based decisions.")
        tasks ~describe:description ask
  in
  collect [] [] [] [] (add_orders initial [] [])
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
      if Option.exists obj.copy_of ~f:(fun c -> String.equal c.name "The Great Work")
      then (
        check_chapters t obj;
        let chapter sid label = Ids.Card_instance_id.equal id sid &&
          String.is_prefix label ~prefix:"The Great Work — chapter" in
        if obj.last_lore >= 3 &&
           not (List.exists t.stack ~f:(fun i -> chapter i.source_card_id i.card_name)) &&
           not (List.exists t.pending_triggers ~f:(fun tr -> chapter tr.source.source_id tr.label)) &&
           not (List.exists t.trigger_batches ~f:(function
             | Order_triggers group | Place_triggers group ->
               List.exists group ~f:(fun tr -> chapter tr.source.source_id tr.label)))
        then leaving := obj :: !leaving);
      if List.mem ev.subtypes Subtype.Aura ~equal:Subtype.equal
      then (
        let valid = Option.exists obj.attached_to ~f:(fun tid ->
          Option.exists (Map.find eval tid) ~f:(fun target ->
            Option.value_map (lookup_def t obj.oracle).aura_target ~default:true
              ~f:(fun spec -> can_enchant ~controller:ev.controller spec target))) in
        if not valid then leaving := obj :: !leaving)
      else Option.iter obj.attached_to ~f:(fun tid ->
        if not (List.mem ev.subtypes Subtype.Equipment ~equal:Subtype.equal && can_equip t eval obj tid)
        then detach := obj :: !detach)
    | _ ->
      Option.iter obj.attached_to ~f:(fun tid ->
        if not (Option.exists (find_obj t tid) ~f:(fun o -> Zone.equal o.zone Battlefield))
        then detach := obj :: !detach));
  let victims losers =
    List.stable_dedup (List.map deaths ~f:fst @ List.rev_append !leaving losers)
      ~compare:(fun a b -> Ids.Card_instance_id.compare a.id b.id)
  in
  let on_departures =
    match losses with
    | [] -> None
    | _ -> Some (eliminate_players t losses)
  in
  let commit ?graveyard_orders returns losers =
    let victims = victims losers in
    put_in_graveyard_together t ~returns ?graveyard_orders ?on_departures ~from_destroy:false ~is_cost:false victims
      ~finish:(fun () ->
        emit_destructions t deaths;
        List.iter !detach ~f:(fun obj ->
          if Zone.equal obj.zone Battlefield then attach_equipment t obj None);
        List.iter !counters ~f:(fun (obj, both) ->
          if Zone.equal obj.zone Battlefield then (
            ignore (Cr_object.remove_counters obj Plus_one both : int);
            ignore (Cr_object.remove_counters obj Minus_one both : int))));
    not (List.is_empty losses && List.is_empty returns && List.is_empty victims
         && List.is_empty !detach && List.is_empty !counters)
  in
  match choices with
  | [] -> commit [] []
  | _ ->
    collect_sba_choices t choices ~victims (fun returns losers graveyard_orders ->
      ignore (commit ~graveyard_orders returns losers : bool));
    true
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
    let snap = sba_state_snapshot t in
    if List.exists !seen_states ~f:(equal_sba_snapshot snap)
    then
      failwithf
        "CR 704 SBA fixed-point loop repeated an identical state after %d iterations \
         (true cycle)"
        !iters
        ();
    seen_states := snap :: !seen_states;
    changed := false;
    let losses = losing_players t in
    (* CR 104.2a. Do not schedule decisions after a terminal loss. *)
    if not (List.is_empty losses) && List.length (alive_seats t) - List.length losses <= 1
    then (
      eliminate_players t losses ~before:(evaluate_battlefield t) ~grasps:[];
      changed := true;
      ignore (check_game_over t : Event.Game_outcome.t option));
    (* 2. CR 704.5d / CR 111.8: Tokens in non-battlefield zones cease to exist and reset
       to Outside_game so they can never be returned by LTB exile triggers. *)
    List.iter (all_seats t) ~f:(fun s ->
      let p = player t s in
      let drop_tokens xs =
        List.filter xs ~f:(fun id ->
          let obj = obj_exn t id in
          if obj.is_token
          then (
            Cr_object.reset_for_zone_change
              obj
              ~new_zone:Outside_game
              ~new_timestamp:(next_ts t);
            changed := true;
            false)
          else true)
      in
      p.graveyard <- drop_tokens p.graveyard;
      p.exile <- drop_tokens p.exile;
      p.hand <- drop_tokens p.hand;
      p.library <- drop_tokens p.library;
      p.command_zone <- drop_tokens p.command_zone);
    if Option.is_none t.outcome && permanent_sbas t losses
    then changed := true;
    if !changed then any_changed := true
  done;
  ignore (check_game_over t : Event.Game_outcome.t option);
  !any_changed
;;

(* Deathmark and Falcon have a required player target in addition to
   optional permanents. Grasp chooses each opponent's permanent separately. *)
let choose_trigger_permanents t (item : stack_item) eff =
  let seat = item.controller in
  let permanents spec =
    enumerate_targets_for_spec t ~caster:seat spec
    |> List.filter_map ~f:(function Some (Permanent id) -> Some id | _ -> None)
  in
  let announce ~primary rule ids =
    let selected = List.map ids ~f:(fun id -> Action.Target.Permanent id) in
    t.stack <- List.map t.stack ~f:(fun entry ->
      if not (Ids.Stack_item_id.equal entry.stack_id item.stack_id) then entry
      else (
        let target, targets =
          if primary then List.hd selected, List.drop selected 1 else entry.target, selected
        in
        let choice = match targets with [] -> No_choice | _ -> Additional_targets { rule; targets } in
        let target_rule = if primary then rule else entry.target_rule in
        List.iter selected ~f:(fun target ->
          check_ward_trigger t ~caster:seat ~target:(Some target) ~stack_id:item.stack_id);
        { entry with target; target_rule; choice; target_versions = target_versions t target choice }))
  in
  match (eff : Dsl.Effect.t) with
  | Grasp_of_fate_etb ->
    after_choice t (fun () ->
      let eval = evaluate_battlefield t in
      let options = permanents Target_opponent_nonland_permanent in
      let rec select ids = function
        | [] -> announce ~primary:true Target_opponent_nonland_permanent (List.rev ids)
        | opp :: rest ->
          let cards = List.filter options ~f:(fun id ->
            Seat.equal (Map.find_exn eval id).controller opp) in
          choose_cards ~suspend_sbas:true t seat ("Grasp of Fate — " ^ Seat.to_string opp) ~min:0 ~max:1 cards
            (fun picks -> select (picks @ ids) rest)
      in
      select [] (opponents_in_game t seat))
  | Falcon_give _ ->
    after_choice t (fun () ->
      let ids = permanents Target_own_permanent in
      choose_cards ~suspend_sbas:true t seat "Give any number of permanents to the chosen opponent"
        ~min:0 ~max:(List.length ids) ids (announce ~primary:false Target_own_permanent))
  | Deathmark _ ->
    after_choice t (fun () ->
      choose_cards ~suspend_sbas:true t seat "Necron Deathmark — destroy up to one creature" ~min:0 ~max:1
        (permanents Target_creature) (announce ~primary:false Target_creature))
  | _ -> ()
;;

let optional_target (tr : pending_trigger) =
  String.equal tr.label "Loran destroy artifact/enchantment"
  || Dsl.Effect.equal tr.eff Witch_of_the_moors_end_step
  || Dsl.Effect.equal tr.eff Astarion_end_step
;;

let trigger_item t (tr : pending_trigger) : stack_item =
  let stack_id = t.next_stack_id in
  { stack_id
  ; origin_stack_id = stack_id
  ; announcements = []
  ; controller = tr.controller
  ; card_name = tr.label
  ; oracle_text = tr.label
  ; source_card_id = tr.source.source_id
  ; target = None
  ; target_rule = tr.target_spec
  ; choice = No_choice
  ; target_versions = []
  ; kind = Triggered tr
  }
;;

let stack_trigger t (tr : pending_trigger) =
  let item = trigger_item t tr in
  let stack_id = item.stack_id in
  t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
  let push item =
    t.consecutive_passes <- 0;
    t.stack <- item :: t.stack;
    choose_trigger_permanents t item tr.eff
  in
  if Target_spec.equal tr.target_spec No_target then push item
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
        | Oath_land, Some upkeep -> upkeep
        | _ -> tr.controller
      in
      (* No target is announced until the choice is actually made. *)
      push item;
      t.pending_target_choices <- t.pending_target_choices @ [ stack_id, chooser, tr.label, candidates ])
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

let trigger_description (tr : pending_trigger) =
  let subject = match tr.subject with
    | Some (Event_permanent obj) -> sprintf "permanent #%d" (Ids.Card_instance_id.to_int obj.source_id)
    | Some (Storm_spell { stack_id = id; _ } | Event_stack_item id) -> sprintf "stack #%d" (Ids.Stack_item_id.to_int id)
    | Some (Event_player seat) -> Seat.to_string seat
    | None -> "" in
  let details = List.filter ~f:(Fn.non String.is_empty)
      [ subject
      ; Option.value_map tr.affected_seat ~default:"" ~f:Seat.to_string
      ; (if tr.trigger_amount = 0 then "" else sprintf "amount %d" tr.trigger_amount)
      ] in
  sprintf "%s (#%d)%s" tr.label (Ids.Card_instance_id.to_int tr.source.source_id)
    (if List.is_empty details then "" else " — " ^ String.concat ~sep:", " details)
;;

let order_triggers t group =
  (* CR 603.3d. Skip impossible mandatory targets rather than requiring
     a player to order an ability that will immediately be removed. *)
  let group = List.filter group ~f:(fun (tr : pending_trigger) ->
    (player t tr.controller).alive
    && (Target_spec.equal tr.target_spec No_target || optional_target tr
        || not (List.is_empty (Cr_engine_targeting.primary_candidates t (trigger_item t tr))))) in
  let place ordered = t.trigger_batches <- Place_triggers ordered :: t.trigger_batches in
  match group with
  | [] -> ()
  | first :: _ ->
    choose_order t first.controller
      "Order your triggers from bottom to top. The last one chosen resolves first."
      group ~describe:trigger_description place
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
  drive false
;;

let run_sbas_and_flush t = ignore (check_sbas_and_flush t : bool)
;;

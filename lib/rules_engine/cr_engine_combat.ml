open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state
open Cr_engine_eval
open Cr_engine_zones
module Dsl = Cr_card_dsl

(* ========================================================================= *)
(* Combat Rules (Attack Taxes, Menace, Flying, First Strike, Trample, etc.) *)
(* ========================================================================= *)

let attack_tax_against_target ~attacking_planeswalker t ~defender ~num_attackers =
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
          List.fold
            (lookup_def t (Option.value o.copy_of ~default:o.oracle)).statics
            ~init:acc
            ~f:(fun a -> function
            | Attack_tax_fixed n when not attacking_planeswalker -> a + n
            | Attack_tax_per_enchantment -> a + ench_count
            | _ -> a)
        | _ -> acc)
    in
    per_creature_tax * num_attackers)
;;

let attack_tax_against t ~defender ~num_attackers =
  attack_tax_against_target ~attacking_planeswalker:false t ~defender ~num_attackers
;;

let attack_tax_against_planeswalker t ~defender ~num_attackers =
  attack_tax_against_target ~attacking_planeswalker:true t ~defender ~num_attackers
;;

let can_block
  ~(blocker : Cr_object.t)
  ~(blocker_ev : Evaluated_characteristics.t)
  ~(attacker_ev : Evaluated_characteristics.t)
  =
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
    let damaged = ref [] in
    let summaries = ref [] in
    let eval = evaluate_battlefield t in
    List.iter t.combat.attacks ~f:(fun { attacker; defender } ->
      match find_obj t attacker, Map.find eval attacker with
      | Some atk_obj, Some atk_ev
        when Zone.equal atk_obj.zone Battlefield && not atk_obj.phased_out ->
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
              | Some bo, Some bev when Zone.equal bo.zone Battlefield && not bo.phased_out
                -> Some (bo, bev)
              | _ -> None)
            else None)
        in
        let walker = Map.find t.combat.walker_targets attacker in
        let destination = match walker with
          | None -> Action.Target.Player defender
          | Some id -> Permanent id in
        let present = Option.value_map walker ~default:true ~f:(fun id ->
          Option.exists (Map.find eval id) ~f:(fun ev -> Seat.equal ev.controller defender)) in
        let pow = Evaluated_characteristics.effective_power atk_ev in
        let atk_dt = Evaluated_characteristics.has_keyword atk_ev Deathtouch in
        let atk_ll = Evaluated_characteristics.has_keyword atk_ev Lifelink in
        let atk_trample = Evaluated_characteristics.has_keyword atk_ev Trample in
        let was_blocked = Set.mem t.combat.blocked_attackers attacker in
        if (not was_blocked) && List.is_empty blockers
        then (
          if atk_deals && pow > 0 && present && (player t defender).alive
          then (
            let dealt =
              deal_damage
                t
                ~source_id:(Some attacker)
                ~source_controller:atk_ev.controller
                ~source_name:(sprintf "combat (%s)" atk_ev.name)
                ~target:destination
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
              if Option.is_none walker then damaged := defender :: !damaged;
                if Option.is_none walker && atk_obj.is_commander
              then cmd_events := (atk_obj.owner, defender, dealt) :: !cmd_events;
              summaries
              := sprintf "%s dealt %d to %s" atk_ev.name dealt (Seat.to_string defender)
                 :: !summaries)))
        else (
          (* Blocked combat (CR 506.4d: stays blocked even if all blockers left
             battlefield; CR 510.1c: without trample, ALL remaining combat damage is
             assigned to the last blocker!) *)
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
                      (Evaluated_characteristics.effective_toughness blk_ev
                       - blk_obj.damage_marked)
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
            if !remaining > 0 && atk_trample && present && (player t defender).alive
            then (
              let dealt =
                deal_damage
                  t
                  ~source_id:(Some attacker)
                  ~source_controller:atk_ev.controller
                  ~source_name:(sprintf "trample (%s)" atk_ev.name)
                  ~target:destination
                  ~amount:!remaining
                  ~is_combat:true
                  ~trample:true
                  ~deathtouch:atk_dt
                  ~lifelink:atk_ll
                  ~is_commander:atk_obj.is_commander
                  ~commander_owner:atk_obj.owner
                  ()
              in
              if dealt > 0
              then (
                if Option.is_none walker then damaged := defender :: !damaged;
                if Option.is_none walker && atk_obj.is_commander
                then cmd_events := (atk_obj.owner, defender, dealt) :: !cmd_events;
                summaries
                := sprintf
                     "%s trampled %d to %s"
                     atk_ev.name
                     dealt
                     (Seat.to_string defender)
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
    List.iter t.battlefield ~f:(fun id ->
      match Map.find eval id with
      | Some ev when String.equal ev.name "Nelly Borca, Impulsive Accuser"
                     && not ev.abilities_removed && not (Seat.equal ev.controller t.active_seat)
                     && List.exists !damaged ~f:(fun seat -> not (Seat.equal seat ev.controller)) ->
        queue_trigger t ~source_id:id ~controller:ev.controller ~source_name:ev.name
          ~label:"Nelly Borca draw" ~subject:(Some (Player t.active_seat))
          (Sequence [ Draw 1; Target_player_draws 1 ])
      | _ -> ());
    run_sbas_and_flush t;
    let summary =
      if List.is_empty !summaries
      then
        if first_strike_only
        then "First-strike combat resolved"
        else "Blocked combat resolved"
      else String.concat ~sep:"; " (List.rev !summaries)
    in
    ignore
      (emit t (Combat_damage_dealt { summary; commander_damage = !cmd_events })
       : Ids.Event_seq.t));
  if first_strike_only
  then t.combat.damage_stage <- In_first_strike_priority
  else t.combat.damage_stage <- In_regular_priority
;;

(* ========================================================================= *)
(* Phase & Turn Progression *)
(* ========================================================================= *)

let empty_all_pools_between_steps t =
  Array.iter t.players ~f:(fun p -> Mana_pool.empty_between_steps p.mana_pool)
;;

(* CR 702.26n. Only reaching a departed player's place in the normal turn
   order moves their pending returns to the next untap. Extra turns do not
   advance this schedule. *)
let next_regular_turn t ~after =
  let next = next_alive_seat t after in
  Option.iter next ~f:(fun seat ->
    let incoming = player t seat in
    Seat.apnap_order ~active:(Seat.next after)
    |> List.take_while ~f:(fun s -> not (Seat.equal s seat))
    |> List.iter ~f:(fun s ->
      let skipped = player t s in
      incoming.phase_in_at_untap <- skipped.phase_in_at_untap @ incoming.phase_in_at_untap;
      skipped.phase_in_at_untap <- []));
  next
;;

let advance_phase t =
  empty_all_pools_between_steps t;
  (* CR 510.4: After first-strike combat damage priority round ends, stay in Combat_damage
     and transition to Pending_regular for the regular combat damage step and its priority
     round! *)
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
         List.iter (all_seats t) ~f:(fun s ->
           let sp = player t s in
           List.iter sp.bauble_draws ~f:(fun source_id ->
             queue_trigger t ~source_id ~source_name:"Mishra's Bauble" ~controller:s
               ~label:"Mishra's Bauble — delayed draw" (Draw 1));
           sp.bauble_draws <- []);
         List.iter (all_seats t) ~f:(fun s ->
           let sp = player t s in
           List.iter sp.denial_draws ~f:(fun (source_id, optional) ->
             queue_trigger t ~source_id ~source_name:"Arcane Denial" ~controller:s
               ~label:"Arcane Denial draw" (if optional then Denial_draw else Draw 1));
           sp.denial_draws <- []);
         fire_triggers_for_event
           t
           ~event:On_your_upkeep
           ~controller_filter:(fun c -> Seat.equal c t.active_seat)
           ();
         fire_triggers_for_event t ~event:On_each_upkeep ~affected_seat:(Some t.active_seat) ();
         run_sbas_and_flush t
       | Postcombat_main ->
         if (player t t.active_seat).life_gained_this_turn >= 3 then
           Map.iteri (evaluate_battlefield t) ~f:(fun ~key:id ~data:ev ->
             if Seat.equal ev.controller t.active_seat && String.equal ev.name "Sorin of House Markov"
                && not ev.abilities_removed then
               queue_trigger t ~source_id:id ~controller:t.active_seat ~source_name:ev.name
                 ~label:"Transform Sorin" Sorin_transform);
         run_sbas_and_flush t
       | Precombat_main ->
         let active = player t t.active_seat in
         if active.rad_counters > 0 then
           Option.iter (List.hd active.command_zone |> Option.first_some (List.hd t.battlefield))
             ~f:(fun source_id -> queue_trigger t ~source_id ~controller:t.active_seat
               ~source_name:"Radiation" ~label:"Radiation" (Radiation 0));
         List.iter t.battlefield ~f:(fun id ->
           let obj = obj_exn t id in
           if Seat.equal obj.controller t.active_seat && not obj.phased_out
              && Option.exists obj.copy_of ~f:(fun c -> String.equal c.name "The Great Work")
           then advance_great_work t obj);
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
         List.iter t.battlefield ~f:(fun id ->
           let obj = obj_exn t id in
           if Option.equal String.equal obj.chosen_label (Some "Warp") then
             queue_trigger t ~source_id:id ~controller:obj.owner ~source_name:obj.oracle.name
               ~label:"Warp — exile" Warp_exile);
         List.iter (all_seats t) ~f:(fun s ->
           let sp = player t s in
           List.iter sp.locust_returns ~f:(fun (source_id, timestamp) ->
             match find_obj t source_id with
             | Some obj when Zone.equal obj.zone Graveyard && obj.timestamp = timestamp ->
               queue_trigger t ~source_id ~source_name:obj.oracle.name ~controller:s
                 ~label:"The Locust God — return" Return_self_from_gy_to_hand
             | _ -> ());
           sp.locust_returns <- []);
         fire_triggers_for_event
           t
           ~event:On_your_end_step
           ~controller_filter:(fun c -> Seat.equal c t.active_seat)
           ();
         fire_triggers_for_event t ~event:On_each_end_step ();
         run_sbas_and_flush t
       | _ -> ())
    | None ->
      (* End of Cleanup -> clear EOT effects, damage, discard to max hand size, advance
         turn *)
      Array.iter t.players ~f:(fun p ->
        Mana_pool.empty_end_of_turn p.mana_pool;
        p.cards_drawn_this_turn <- 0;
        p.spells_cast_this_turn <- 0;
        p.instants_sorceries_cast <- 0;
        p.great_work_access <- false;
        p.hexproof_this_turn <- false;
        p.cant_gain_life_this_turn <- false;
        p.life_gained_this_turn <- 0;
        p.life_lost_this_turn <- 0;
        p.dealt_damage_this_turn <- false;
        p.noncombat_damage_dealt_to_opps_this_turn <- 0;
        p.emry_castable_artifacts <- Ids.Card_instance_id.Set.empty);
      t.total_spells_cast_this_turn <- 0;
      expire_effects t ~f:(fun eff -> Duration.equal eff.duration Until_end_of_turn);
      (* @deterministic-order-ok: independent in-place EOT per-object counter reset *)
      Hashtbl.iter t.objects ~f:(fun o ->
        o.damage_marked <- 0;
        o.deathtouch_damage_marked <- false;
        o.last_noncombat_damage_source <- None;
        o.entered_this_turn <- false;
        o.triggered_this_turn <- 0;
        o.activated_this_turn <- 0;
        o.used_abilities <- [];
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
          ignore
            (move_object_to_zone t (obj_exn t dropped_id) ~to_zone:Graveyard () : Zone.t)
      done;
      List.iter (all_seats t) ~f:(fun s ->
        List.iter (player t s).exile ~f:(fun id ->
          let obj = obj_exn t id in
          if Option.equal String.equal obj.chosen_label (Some "Warped") then
            obj.exiled_playable_by <- Some (s, Int.max_value)));
      let rec next_turn () =
        match t.extra_turns with
        | [] ->
          let resume = Option.value t.resume_turn ~default:act in
          t.resume_turn <- None;
          next_regular_turn t ~after:resume
        | seat :: rest ->
          t.extra_turns <- rest;
          let rules = collect_replacement_rules t () in
          match Cr_replacement.apply ~rules (Extra_turn { seat }) with
          | Proceed _ when (player t seat).alive ->
            if Option.is_none t.resume_turn then t.resume_turn <- Some act;
            Some seat
          | _ -> next_turn ()
      in
      (match next_turn () with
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
             Event.Game_outcome.Draw_turn_limit
               { max_turns = t.max_turns; surviving_seats }
           in
           t.outcome <- Some outcome;
           ignore (emit t (Game_ended { outcome }) : Ids.Event_seq.t))
         else
           ignore
             (emit t (Turn_started { turn = t.turn; active = next_seat })
              : Ids.Event_seq.t)))
;;

let perform_untap_step t =
  let act = t.active_seat in
  let act_p = player t act in
  act_p.standing_yield <- None;
  act_p.teferis_protection_active <- false;
  (* CR 502.1, 702.26g. The controller at phase-out determines the
     return time, including for attachments controlled by other players. *)
  let returning =
    List.filter_map act_p.phase_in_at_untap ~f:(fun (id, timestamp) ->
      match find_obj t id with
      | Some o when o.phased_out && Timestamp.equal o.timestamp timestamp ->
        o.phased_out <- false;
        Some id
      | _ -> None)
  in
  act_p.phase_in_at_untap <- [];
  (* CR 701.38a. Goad expires at the start of the goading player's next turn. *)
  List.iter t.battlefield ~f:(fun id ->
    let o = obj_exn t id in
    if Option.equal Seat.equal o.goaded_by (Some act) then o.goaded_by <- None);
  (* CR 702.26f. A temporary grant can expire while the permanent is
     phased out. Restore the current layer result before untapping. *)
  if not (List.is_empty returning) then (
    let eval = evaluate_battlefield t in
    List.iter returning ~f:(fun id ->
      match Map.find eval id with
      | Some ev -> (obj_exn t id).controller <- ev.controller
      | None -> ()));
  expire_effects t ~f:(fun eff ->
    Duration.equal eff.duration Until_controllers_next_turn
    && Seat.equal eff.source_controller act);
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
            && List.mem
                 (lookup_def t (Option.value obj.copy_of ~default:obj.oracle)).statics
                 Victory_chimes_untap
                 ~equal:Dsl.Static_def.equal)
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

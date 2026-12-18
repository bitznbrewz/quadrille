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

let combatant t eval id =
  match find_obj t id, Map.find eval id with
  | Some o, Some ev
    when Zone.equal o.zone Battlefield
         && not o.phased_out
         && Evaluated_characteristics.is_creature ev -> Some (o, ev)
  | _ -> None
;;

let first_strikers t eval =
  let add ids id =
    match combatant t eval id with
    | Some (_, ev)
      when Evaluated_characteristics.has_keyword ev First_strike
           || Evaluated_characteristics.has_keyword ev Double_strike -> Set.add ids id
    | _ -> ids
  in
  let ids =
    List.fold t.combat.attacks ~init:Ids.Card_instance_id.Set.empty
      ~f:(fun ids a -> add ids a.attacker)
  in
  Set.fold t.combat.blocking_creatures ~init:ids ~f:add
;;

let has_first_strike_in_combat t =
  not (Set.is_empty (first_strikers t (evaluate_battlefield t)))
;;

(* One bounded menu at a time, even for very large powers. Index zero gives
   deterministic pilots the old lethal-first assignment. Other amounts remain
   reachable via strictly smaller ranges. *)
let choose_damage t seat header ~low ~high ~preferred finish =
  let ranges lo hi =
    if lo > hi then []
    else if hi - lo >= 32 then [ lo, hi ]
    else List.init (hi - lo + 1) ~f:(fun i -> lo + i, lo + i)
  in
  let rec ask low high preferred =
    if low = high then finish low
    else (
      let amounts =
        (preferred, preferred)
        :: (ranges low (preferred - 1)
            @ if preferred = high then [] else ranges (preferred + 1) high)
      in
      let labels = List.map amounts ~f:(fun (lo, hi) ->
        if lo = hi then Int.to_string lo else sprintf "%d–%d" lo hi)
      in
      choose_one ~suspend_sbas:true t seat header labels (fun i ->
        let lo, hi = List.nth_exn amounts i in
        ask lo hi (lo + ((hi - lo) / 2))))
  in
  ask low high preferred
;;

let combatant_name ((o, ev) : Cr_object.t * Evaluated_characteristics.t) =
  sprintf "%s (#%d)" ev.name (Ids.Card_instance_id.to_int o.id)
;;

(* CR 510.1c/e, 702.19b. Determine how much reaches the defender, then
   reserve lethal for every blocker only if some damage gets through.
   A blocker can be declared against just one attacker in this engine.
   Choosing the last amount by subtraction makes every total legal. *)
let assign_blocked t attacker blockers ~power ~trample_target ~assign ~finish =
  let _, ev = attacker in
  let deathtouch = Evaluated_characteristics.has_keyword ev Deathtouch in
  let lethal ((obj, blocker) : Cr_object.t * Evaluated_characteristics.t) =
    let needed = Int.max 0 (Evaluated_characteristics.effective_toughness blocker - obj.damage_marked) in
    if deathtouch then Int.min 1 needed else needed
  in
  let choose recipient =
    choose_damage t ev.controller
      (sprintf "%s — assign combat damage to %s" (combatant_name attacker) recipient)
  in
  let excess =
    List.fold blockers ~init:power ~f:(fun n b -> Int.max 0 (n - lethal b))
  in
  let divide through =
    let rec loop free = function
      | [] -> finish through
      | b :: rest ->
        let needed = lethal b in
        let low = if through > 0 then needed else 0 in
        let high = low + free in
        let next n =
          assign b n;
          loop (high - n) rest
        in
        if List.is_empty rest then next high
        else choose (combatant_name b) ~low ~high ~preferred:(Int.min needed high) next
    in
    loop (if through > 0 then excess - through else power) blockers
  in
  match trample_target with
  | Some recipient -> choose recipient ~low:0 ~high:excess ~preferred:excess divide
  | None -> divide 0
;;

(* CR 510.2, 615.5, 616.1. Collect competing prevention decisions before
   dealing any damage. Khârn looks at all damage to it as one event, while
   Sokratic Dialogue cares about damage from a particular source (CR 700.1). *)
let resolve_assigned_damage t eval packets finish =
  let rules = collect_replacement_rules t () in
  let unprevented = ref [] in
  let choices = ref [] in
  let seen = ref Ids.Card_instance_id.Set.empty in
  List.iter packets ~f:(fun (source_id, target, amount, deal) ->
    match Cr_replacement.combat_preventions ~rules ~source_id ~target ~amount with
    | [] -> unprevented := deal :: !unprevented
    | options ->
      (match target with
       | Player seat ->
         let description = sprintf "damage from %s to %s"
             (combatant_name (obj_exn t source_id, Map.find_exn eval source_id)) (Seat.to_string seat) in
         choices := (seat, description, options) :: !choices
       | Permanent id when not (Set.mem !seen id) ->
         seen := Set.add !seen id;
         let ev = Map.find_exn eval id in
         let description = "damage to " ^ combatant_name (obj_exn t id, ev) in
         choices := (ev.controller, description, options) :: !choices
       | Permanent _ | Stack_item _ -> ()));
  let rec collect announced effects = function
    | [] ->
      List.iter (List.rev !unprevented) ~f:(fun deal -> deal ());
      finish (List.rev effects)
    | seat :: seats ->
      let rec ask announced effects = function
        | [] -> collect announced effects seats
        | (description, options) :: rest ->
          let question = "Choose which effect prevents " ^ description ^ "." in
          choose_one ~replacement:Damage t seat (question_with_prior announced question)
            (List.map options ~f:fst) (fun i ->
              let label, sfx = List.nth_exn options i in
              let notice = sprintf "%s chose %s for %s." (Seat.to_string seat) label description in
              ask (notice :: announced) (List.rev_append sfx effects) rest)
      in
      (* Single applicable effects are mandatory. Only the remaining
         decisions need a player-selected order under CR 101.4c. *)
      let effects, tasks =
        List.fold !choices ~init:(effects, []) ~f:(fun ((effects, tasks) as acc)
            (chooser, description, options) ->
          if not (Seat.equal seat chooser) then acc
          else match options with
            | [ _, sfx ] -> List.rev_append sfx effects, tasks
            | _ -> effects, (description, options) :: tasks)
      in
      choose_order t seat
        (question_with_prior announced "Choose the order of your damage prevention decisions.")
        tasks ~describe:fst (ask announced effects)
  in
  collect [] [] (apnap_order_in_game t ~active:t.active_seat)
;;

let resolve_combat_damage_step t ~first_strike_only =
  let eval = evaluate_battlefield t in
  (* CR 510.4. A keyword gained or lost between steps cannot change which
     creatures had first or double strike as the first step began. *)
  if first_strike_only then t.combat.first_strikers <- first_strikers t eval;
  let strikes ((obj, ev) : Cr_object.t * Evaluated_characteristics.t) =
    let early = Set.mem t.combat.first_strikers obj.id in
    if first_strike_only then early
    else not early || Evaluated_characteristics.has_keyword ev Double_strike
  in
  let cmd_events = ref [] in
  let damaged = ref [] in
  let summaries = ref [] in
  (* CR 510.2. Freeze every assignment before applying any damage, even
     an unblocked hit or a hit that will require a replacement choice. *)
  let packets = ref [] in
  (* CR 119.9–10, 702.15e. A source may damage several recipients at
     once. Keep separate totals even when sources share a controller
     and name. Each damage step starts a fresh event (CR 510.4). *)
  let lifelink = ref Ids.Card_instance_id.Map.empty in
  (* CR 510.2, 603.2c, 700.1. Repercussion triggers once per damaged
     creature. Ghyrson and prevention still see each individual hit. *)
  let received = ref Ids.Card_instance_id.Map.empty in
  let on_creature_damage id n =
    received := Map.update !received id ~f:(fun old -> n + Option.value old ~default:0)
  in
  let plan ?defender ?(trample = false)
      ((obj, ev) : Cr_object.t * Evaluated_characteristics.t) target amount =
    if amount > 0 then (
      let deal () =
        let source_name =
          match defender with
          | None -> ev.name
          | Some _ -> sprintf "%s (%s)" (if trample then "trample" else "combat") ev.name
        in
        let dealt =
          deal_damage t ~source_id:(Some obj.id) ~source_controller:ev.controller
            ~source_name ~target ~amount ~is_combat:true ~trample ~on_creature_damage
            ~deathtouch:(Evaluated_characteristics.has_keyword ev Deathtouch)
            ~is_commander:obj.is_commander ~commander_owner:obj.owner ()
        in
        if dealt > 0 && Evaluated_characteristics.has_keyword ev Lifelink then
          lifelink := Map.update !lifelink obj.id ~f:(function
            | None -> source_name, dealt
            | Some (name, n) -> name, n + dealt);
        if dealt > 0 then
          Option.iter defender ~f:(fun seat ->
            if Action.Target.equal target (Player seat) then (
              damaged := seat :: !damaged;
              if obj.is_commander then cmd_events := (obj.owner, seat, dealt) :: !cmd_events);
            summaries :=
              sprintf "%s %s %d to %s" ev.name (if trample then "trampled" else "dealt")
                dealt (Seat.to_string seat) :: !summaries)
      in
      packets := (obj.id, target, amount, deal) :: !packets)
  in
  let finish effects =
    Map.iteri !received ~f:(fun ~key:id ~data:n -> trigger_creature_damage t id n);
    Map.iteri !lifelink ~f:(fun ~key:id ~data:(name, amount) ->
      gain_life t (Map.find_exn eval id).controller amount ~reason:(name ^ " lifelink"));
    List.iter t.battlefield ~f:(fun id ->
      match Map.find eval id with
      | Some ev when String.equal ev.name "Nelly Borca, Impulsive Accuser"
                     && not ev.abilities_removed && not (Seat.equal ev.controller t.active_seat)
                     && List.exists !damaged ~f:(fun seat -> not (Seat.equal seat ev.controller)) ->
        queue_trigger t ~source_id:id ~controller:ev.controller ~source_name:ev.name
          ~label:"Nelly Borca draw" ~affected_seat:(Some t.active_seat)
          (* Same two-player draw instruction as Loran (CR 121.2c). *)
          Draw_with_affected_player
      | _ -> ());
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
       : Ids.Event_seq.t);
    damage_side_effects t effects;
    run_sbas_and_flush t
  in
  let rec assign = function
    | [] -> resolve_assigned_damage t eval (List.rev !packets) finish
    | ({ attacker; defender } : Action.Attack_assignment.t) :: rest ->
      (match combatant t eval attacker with
       | None -> assign rest
       | Some ((_, ev) as source) ->
         let blockers =
           List.filter_map t.combat.blocks ~f:(fun b ->
             if Ids.Card_instance_id.equal b.attacker attacker
             then combatant t eval b.blocker else None)
         in
         let next () =
           List.iter blockers ~f:(fun ((_, blocker) as b) ->
             if strikes b then plan b (Permanent attacker) (Evaluated_characteristics.effective_power blocker));
           assign rest
         in
         let power = Evaluated_characteristics.effective_power ev in
         if not (strikes source) || power <= 0 then next ()
         else (
           let destination =
             if not (player t defender).alive then None
             else
               match Map.find t.combat.walker_targets attacker with
               | None -> Some (Action.Target.Player defender, Seat.to_string defender)
               | Some (Attacked id) ->
                 Some (Permanent id, combatant_name (obj_exn t id, Map.find_exn eval id))
               | Some Removed_from_combat -> None
           in
           let through ~trample amount =
             Option.iter destination ~f:(fun (target, _) -> plan ~defender ~trample source target amount);
             next ()
           in
           let trample = Evaluated_characteristics.has_keyword ev Trample in
           match blockers with
           | [] ->
             (* CR 509.1h, 702.19d/f. Losing the last blocker does not
                unblock an attacker. Losing a walker never redirects it. *)
             let blocked = Set.mem t.combat.blocked_attackers attacker in
             if not blocked || trample then through ~trample:blocked power else next ()
           | _ ->
             let trample_target = if trample then Option.map destination ~f:snd else None in
             assign_blocked t source blockers ~power ~trample_target
               ~assign:(fun (b, _) n -> plan source (Permanent b.id) n)
               ~finish:(through ~trample:true)))
  in
  t.combat.damage_stage <-
    (if first_strike_only then In_first_strike_priority else In_regular_priority);
  if not (List.is_empty t.combat.attacks) then assign t.combat.attacks
;;

(* ========================================================================= *)
(* Phase & Turn Progression *)
(* ========================================================================= *)

let empty_all_pools_between_steps t =
  Array.iter t.players ~f:(fun p -> Mana_pool.empty_between_steps p.mana_pool)
;;

(* CR 701.15a, 800.4m. This boundary also exists for the turn a
   departed player would have taken. *)
let expire_for_turn t seat =
  List.iter t.battlefield ~f:(fun id ->
    let o = obj_exn t id in
    o.goaded_by <- Set.remove o.goaded_by seat);
  expire_effects t ~f:(fun eff ->
    Duration.equal eff.duration Until_controllers_next_turn
    && Seat.equal eff.source_controller seat)
;;

(* CR 500.7, 702.26n, 800.4k. Extra turns run newest first. A missing
   player's turn never starts, but returns due after their place in the
   queue follow the next real untap, including an extra turn. *)
let next_turn t =
  let after = Option.value t.resume_turn ~default:t.active_seat in
  let skip returns seat =
    (* Expire this seat's effects before checking replacements for the
       next extra turn, even when several skipped turns are adjacent. *)
    expire_for_turn t seat;
    let p = player t seat in
    let returns = p.phase_in_at_untap @ returns in
    p.phase_in_at_untap <- [];
    returns
  in
  let start returns seat =
    let p = player t seat in
    p.phase_in_at_untap <- returns @ p.phase_in_at_untap;
    seat
  in
  let rec choose returns =
    match t.extra_turns with
    | [] ->
      t.resume_turn <- None;
      Option.map (next_alive_seat t after) ~f:(fun seat ->
        if Seat.to_int seat <= Seat.to_int after then t.turn <- t.turn + 1;
        let returns =
          Seat.apnap_order ~active:(Seat.next after)
          |> List.take_while ~f:(fun s -> not (Seat.equal s seat))
          |> List.fold ~init:returns ~f:skip
        in
        start returns seat)
    | seat :: rest ->
      t.extra_turns <- rest;
      if not (player t seat).alive then choose (skip returns seat)
      else (
        let rules = collect_replacement_rules t () in
        match Cr_replacement.apply ~rules (Extra_turn { seat }) with
        | Proceed _ ->
          t.resume_turn <- Some after;
          Some (start returns seat)
        | Prevented _ -> choose returns)
  in
  choose []
;;

(* CR 402.2, 613.11. Setting a maximum and removing it both change
   the game rules. The most recent applicable effect wins. *)
let maximum_hand_size t seat =
  let initial =
    match (player t seat).no_max_hand_size_since with
    | None -> -1, 7
    | Some timestamp -> timestamp, Int.max_value
  in
  Map.fold (evaluate_battlefield t) ~init:initial ~f:(fun ~key:id ~data:ev ((ts, _) as prev) ->
    let obj = obj_exn t id in
    let stamp = Cr_object.layer_timestamp obj in
    if obj.phased_out || ev.abilities_removed || stamp < ts then prev
    else
      List.fold (lookup_def t (Cr_object.current_face obj)).statics ~init:prev ~f:(fun best -> function
        | No_max_hand_size when Seat.equal ev.controller seat || String.equal ev.name "Folio of Fancies" ->
          stamp, Int.max_value
        | Max_hand_size_twenty when Seat.equal ev.controller seat -> stamp, 20
        | _ -> best))
  |> snd
;;

let end_turn_effects t =
  (* CR 514.2. Damage and turn-limited effects end simultaneously. *)
  Array.iter t.players ~f:(fun p ->
    List.iter p.exile ~f:(fun id ->
      let obj = obj_exn t id in
      match obj.exiled_playable_by with
      | Some (_, This_turn) -> obj.exiled_playable_by <- None
      | _ -> ());
    p.great_work_access <- false;
    p.hexproof_this_turn <- false;
    p.cant_gain_life_this_turn <- false;
    p.emry_castable_artifacts <- Ids.Card_instance_id.Set.empty);
  List.iter t.battlefield ~f:(fun id ->
    let o = obj_exn t id in
    o.damage_marked <- 0;
    o.deathtouch_damage_marked <- false;
    o.last_noncombat_damage_source <- None;
    o.cant_be_blocked_this_turn <- false;
    o.cant_block_this_turn <- false);
  expire_effects t ~f:(fun eff -> Duration.equal eff.duration Until_end_of_turn);
  check_sbas_and_flush t
;;

let finish_turn t =
  Array.iter t.players ~f:(fun p ->
    Mana_pool.empty_end_of_turn p.mana_pool;
    p.cards_drawn_this_turn <- 0;
    p.extra_land_drops_this_turn <- 0;
    p.spells_cast_this_turn <- 0;
    p.instants_sorceries_cast <- 0;
    p.life_gained_this_turn <- 0;
    p.life_lost_this_turn <- 0;
    p.dealt_damage_this_turn <- false;
    p.noncombat_damage_dealt_to_opps_this_turn <- 0);
  t.total_spells_cast_this_turn <- 0;
  (* @deterministic-order-ok: independent in-place per-object counter reset *)
  Hashtbl.iter t.objects ~f:(fun o ->
    o.entered_this_turn <- false;
    o.triggered_this_turn <- 0;
    o.activated_this_turn <- 0;
    o.used_abilities <- [];
    o.dealt_damage_this_turn <- false);
  (match next_turn t with
   | None -> ignore (check_game_over t : Event.Game_outcome.t option)
   | Some next_seat ->
     (* CR 500.7, 611.2a. [turn] counts rounds. Advance permissions only
        for the seat whose actual turn is starting, including an extra turn. *)
     List.iter (all_seats t) ~f:(fun s ->
       List.iter (player t s).exile ~f:(fun id ->
         let obj = obj_exn t id in
         match obj.exiled_playable_by with
         | Some (seat, Through_next_turn) when Seat.equal seat next_seat ->
           obj.exiled_playable_by <- Some (seat, This_turn)
         | None when Option.equal String.equal obj.chosen_label (Some "Warped") ->
           obj.exiled_playable_by <- Some (s, Indefinite)
         | _ -> ()));
     t.active_seat <- next_seat;
     t.priority_seat <- next_seat;
     t.phase <- Untap;
     t.consecutive_passes <- 0;
     t.lands_played_this_turn <- 0;
     t.draw_step_done <- false;
     t.turn_talk_done <- false;
     t.combat_talk_done <- false;
     t.extra_combats <- 0;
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
          : Ids.Event_seq.t))
;;

(* CR 514.1–3. Discard first, before expiring effects or checking SBAs.
   If cleanup needs priority the next empty-stack pass repeats the step. *)
let cleanup t =
  let seat = t.active_seat in
  let p = player t seat in
  let excess = List.length p.hand - maximum_hand_size t seat in
  t.cleanup_priority <- false;
  if p.alive && excess > 0 then (
    let header =
      if excess = 1 then "Cleanup — choose a card to discard."
      else sprintf "Cleanup — discard %d cards in graveyard order, top first." excess
    in
    (* Oldest first preserves the deterministic pilot's prior selections.
       Every physical card remains available to the player. *)
    choose_cards ~suspend_sbas:true t seat header ~min:excess ~max:excess (List.rev p.hand)
      (fun ids ->
        (* CR 404.3. Graveyard insertion puts each card on top. *)
        move_cards t (List.rev_map ids ~f:(fun id -> obj_exn t id, Zone.Graveyard))));
  after_choice t (fun () ->
    t.cleanup_priority <- end_turn_effects t;
    if t.cleanup_priority then t.priority_seat <- first_priority_seat t
    else if Option.is_none t.outcome then finish_turn t)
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
    t.priority_seat <- first_priority_seat t)
  else (
    let next =
      (* CR 511.3, 500.8. No attacker or blocker survives the end of
         combat. Turn-long prevention also applies to any extra combat. *)
      if Phase.equal t.phase End_combat then (
        t.combat <- { (empty_combat ()) with
          prevent_all_combat_damage = t.combat.prevent_all_combat_damage };
        if t.extra_combats > 0 then (
          t.extra_combats <- t.extra_combats - 1;
          Some Phase.Begin_combat)
        else Some Phase.Postcombat_main)
      (* CR 508.8. Only skip these steps after the priority round. *)
      else if Phase.equal t.phase Declare_attackers && t.combat.blockers_declared
      then Some Phase.End_combat
      (* CR 103.8a,c. Skip the entire step in a duel. Entering Draw
         would still fire its triggers and give both players priority. *)
      else if Phase.equal t.phase Upkeep && t.turn = 1 && Option.is_none t.resume_turn
              && List.length t.seats = 2 && Seat.equal (List.hd_exn t.seats) t.active_seat
      then Some Phase.Precombat_main
      else Phase.next t.phase
    in
    match next with
    | Some next_p ->
      t.phase <- next_p;
      t.consecutive_passes <- 0;
      t.priority_seat <- first_priority_seat t;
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
         if (player t t.active_seat).alive then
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
         (* CR 603.7b–c, 702.185a. The delayed trigger is due once, even
            if its original permanent has since left or phased out. *)
         t.pending_triggers <- t.next_end_step_triggers @ t.pending_triggers;
         t.next_end_step_triggers <- [];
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
      t.consecutive_passes <- 0;
      cleanup t)
;;

let perform_untap_step t =
  let act = t.active_seat in
  let act_p = player t act in
  act_p.standing_yield <- None;
  act_p.teferis_protection_active <- false;
  expire_for_turn t act;
  List.iter t.battlefield ~f:(fun id ->
    let obj = obj_exn t id in
    if Seat.equal obj.controller act then obj.summoning_sick <- false);
  phase_in_at_untap t act;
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

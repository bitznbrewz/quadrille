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
    let tax = ref 0 in
    iter_statics ~controller:defender
      ~matches_static:is_attack_tax_static
      t ~eval ~f:(fun ctx -> function
      | Attack_tax { amount; planeswalkers }
        when Seat.equal ctx.controller defender && (planeswalkers || not attacking_planeswalker) ->
        tax := !tax + Int.max 0 (Eval_filter.quantity ctx ~controller:defender amount)
      | _ -> ());
    !tax * num_attackers)
;;

let attack_tax_against t ~defender ~num_attackers =
  attack_tax_against_target ~attacking_planeswalker:false t ~defender ~num_attackers
;;

let attack_tax_against_planeswalker t ~defender ~num_attackers =
  attack_tax_against_target ~attacking_planeswalker:true t ~defender ~num_attackers
;;

module C = Combat_frame

let defending_planeswalkers t ~eval defender =
  List.filter t.battlefield ~f:(fun id ->
    let obj = obj_exn t id in
    (not obj.phased_out)
    && Option.exists (Map.find eval id) ~f:(fun (ev : Evaluated_characteristics.t) ->
      Seat.equal ev.controller defender && ev.is_planeswalker))
;;

let attack_payment t seat taps tax =
  if tax = 0
  then Some None
  else (
    let sources = untapped_mana_sources ~assume_tapped:taps t seat in
    Cr_engine_targeting.solve_mana_cost
      ~sources
      t
      seat
      (Cr_mana_cost.make ~generic:tax [])
    |> Option.map ~f:Option.some)
;;

let assign_destinations t seat (state : C.attacks) tax plan =
  match state.destinations with
  | [] ->
    Set.iter state.taps ~f:(fun id -> (obj_exn t id).tapped <- true);
    Option.iter plan ~f:(execute_payment_plan t seat);
    (* CR 508.1k. A vigilance creature sacrificed to pay the locked tax never becomes an
       attacker. *)
    let current = evaluate_battlefield t in
    let still_attacking id =
      Option.exists (Map.find current id) ~f:(fun ev ->
        Seat.equal ev.controller seat && Evaluated_characteristics.is_creature ev)
    in
    t.combat.walker_targets
    <- Map.filter_keys state.walkers ~f:still_attacking
       |> Map.map ~f:(fun id -> Attacked id);
    let attacks =
      List.filter state.assignments ~f:(fun a -> still_attacking a.attacker)
    in
    t.combat.attackers_declared <- true;
    t.combat.attacks <- attacks;
    fire_attacks t ~controller:seat attacks;
    let attacked_defenders =
      apnap_order_in_game t ~active:t.active_seat
      |> List.filter ~f:(fun s ->
        List.exists attacks ~f:(fun a -> Seat.equal a.defender s))
    in
    t.combat.defenders_to_block <- attacked_defenders;
    ignore (emit t (Combat_declared { attacker_seat = seat; attacks }) : Ids.Event_seq.t);
    run_sbas_and_flush t;
    (* CR 508.2, 508.8. Remember an empty declaration now. Removing all attackers during
       priority isn't the same thing. *)
    t.combat.blockers_declared <- List.is_empty attacks;
    t.consecutive_passes <- 0;
    t.priority_seat <- first_priority_seat t
  | (attacker, choices) :: rest ->
    let eval = evaluate_battlefield t in
    let affordable =
      List.filter_map choices ~f:(fun (label, walker, extra) ->
        let cost = tax + extra in
        let next_plan =
          if extra = 0 then Some plan else attack_payment t seat state.taps cost
        in
        Option.map next_plan ~f:(fun plan -> label, (walker, cost, plan)))
    in
    let state = { state with destinations = rest } in
    choose_one
      ~suspend_sbas:true
      t
      seat
      ("Attack with " ^ (Map.find_exn eval attacker).name)
      (List.map affordable ~f:fst)
      (Combat_choice (Attack_destination (state, attacker, List.map affordable ~f:snd)))
;;

(* CR 508.1b–j. Reserve the cheapest legal destination for every attacker. The supported
   taxes are additive, so an option is legal exactly when its extra cost still leaves a
   payable declaration. Keep provisional choices local until every destination has been
   chosen. *)
let choose_attack_targets t seat ~eval ~requirements attacks =
  let destinations defender =
    let player_tax = attack_tax_against t ~defender ~num_attackers:1 in
    match defending_planeswalkers t ~eval defender with
    | [] -> player_tax, None
    | walkers ->
      let walker_tax = attack_tax_against_planeswalker t ~defender ~num_attackers:1 in
      let cheapest = Int.min player_tax walker_tax in
      let player = Seat.to_string defender, None, player_tax - cheapest in
      let targets =
        List.map walkers ~f:(fun id ->
          (Map.find_exn eval id).name, Some id, walker_tax - cheapest)
      in
      let choices =
        if walker_tax < player_tax then targets @ [ player ] else player :: targets
      in
      player_tax, Some (cheapest, choices)
  in
  let prices = List.map (all_seats t) ~f:(fun d -> d, lazy (destinations d)) in
  let minimum, questions =
    List.fold_right
      attacks
      ~init:(0, [])
      ~f:(fun ({ attacker; defender } : Action.Attack_assignment.t) (total, questions) ->
        let player_tax, options =
          force (List.Assoc.find_exn prices defender ~equal:Seat.equal)
        in
        match options with
        | Some (cheapest, choices) when snd (Map.find_exn requirements attacker) = 0 ->
          total + cheapest, (attacker, choices) :: questions
        | _ -> total + player_tax, questions)
  in
  (* CR 508.1f precedes mana abilities. Vigilant attackers may still tap for mana, and an
     attacker like Vivi can activate without tapping. *)
  let taps =
    List.filter_map attacks ~f:(fun { attacker; _ } ->
      Option.some_if
        (not
           (Evaluated_characteristics.has_keyword (Map.find_exn eval attacker) Vigilance))
        attacker)
    |> Ids.Card_instance_id.Set.of_list
  in
  match attack_payment t seat taps minimum with
  | None ->
    Error
      (sprintf
         "Cannot pay attack tax ({%d}) required by Propaganda/Ghostly Prison/Sphere of \
          Safety"
         minimum)
  | Some plan ->
    t.pending_prompt <- None;
    assign_destinations
      t
      seat
      { assignments = attacks
      ; destinations = questions
      ; taps
      ; walkers = Ids.Card_instance_id.Map.empty
      }
      minimum
      plan;
    Ok ()
;;

let can_block
  t
  ~attacker
  ~(blocker : Cr_object.t)
  ~(blocker_ev : Evaluated_characteristics.t)
  ~(attacker_ev : Evaluated_characteristics.t)
  =
  (not blocker.tapped)
  && (not blocker.phased_out)
  && Evaluated_characteristics.is_creature blocker_ev
  && (not blocker_ev.cant_block)
  && Evaluated_characteristics.can_be_blocked attacker_ev
  && (not (Evaluated_characteristics.protected_from attacker_ev blocker_ev))
  && ((not (is_bearer t (obj_exn t attacker)))
      || Evaluated_characteristics.effective_power blocker_ev
         <= Evaluated_characteristics.effective_power attacker_ev)
  && ((not (Evaluated_characteristics.has_keyword attacker_ev Horsemanship))
      || Evaluated_characteristics.has_keyword blocker_ev Horsemanship)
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

let combatant_name t ((o, ev) : Cr_object.t * Evaluated_characteristics.t) =
  let name = if o.face_down then "Face-down creature" else ev.name in
  format_object_for_viewer t ~viewer:None ~name o.id
;;

(* CR 510.2. All assignment and prevention decisions have finished.
   No pending frame contains a live permanent or a deferred damage callback. *)
let deal_packets t (damage : C.damage) =
  let eval = evaluate_battlefield t in
  let first_strike_only = damage.first_strike_only in
  let effects = List.rev damage.effects_rev in
  let cmd_events = ref [] in
  let damaged = ref [] in
  let summaries = ref [] in
  (* CR 119.9–10, 702.15e. A source may damage several recipients at once. Keep separate
     totals even when sources share a controller and name. Each damage step starts a fresh
     event (CR 510.4). *)
  let lifelink = ref Ids.Card_instance_id.Map.empty in
  (* CR 510.2, 603.2c, 700.1. Repercussion triggers once per damaged creature. Ghyrson and
     prevention still see each individual hit. *)
  let by_source = ref Ids.Card_instance_id.Map.empty in
  let on_source_damage ((obj : Cr_object.t), _) n =
    by_source := Map.update !by_source obj.id ~f:(fun old -> n + Option.value old ~default:0)
  in
  let received = ref Ids.Card_instance_id.Map.empty in
  let on_creature_damage id n =
    received := Map.update !received id ~f:(fun old -> n + Option.value old ~default:0)
  in
  let to_players = ref Seat.Map.empty in
  List.iter damage.unprevented ~f:(fun { source_id; target; amount; defender; trample } ->
    let obj = obj_exn t source_id in
    let ev = Map.find_exn eval source_id in
    let source_name =
      match defender with
      | None -> ev.name
      | Some _ -> sprintf "%s (%s)" (if trample then "trample" else "combat") ev.name
    in
    let dealt =
      deal_damage
        t
        ~source_id:(Some obj.id)
        ~source_controller:ev.controller
        ~source_name
        ~target
        ~amount
        ~is_combat:true
        ~trample
        ~on_source_damage ~on_creature_damage
        ~deathtouch:(Evaluated_characteristics.has_keyword ev Deathtouch)
        ()
    in
    if dealt > 0 && Evaluated_characteristics.has_keyword ev Lifelink
    then
      lifelink
      := Map.update !lifelink obj.id ~f:(function
           | None -> source_name, dealt
           | Some (name, n) -> name, n + dealt);
    if dealt > 0
    then
      Option.iter defender ~f:(fun seat ->
        if Action.Target.equal target (Player seat)
        then (
          damaged := seat :: !damaged;
          to_players := Map.add_multi !to_players ~key:seat ~data:(source_id, dealt);
          if obj.is_commander then cmd_events := (obj.owner, seat, dealt) :: !cmd_events);
        summaries
        := sprintf
             "%s %s %d to %s"
             ev.name
             (if trample then "trampled" else "dealt")
             dealt
             (Seat.to_string seat)
           :: !summaries));
  Map.iteri !by_source ~f:(fun ~key:id ~data:n ->
    trigger_source_damage t ~is_combat:true (obj_exn t id, Map.find_exn eval id) n);
  Map.iteri !to_players ~f:(fun ~key ~data -> trigger_player_damage t ~eval key data);
  Map.iteri !received ~f:(fun ~key:id ~data:n ->
    trigger_creature_damage t ~is_combat:true id n);
  Map.iteri !lifelink ~f:(fun ~key:id ~data:(name, amount) ->
    gain_life t (Map.find_exn eval id).controller amount ~reason:(name ^ " lifelink"));
  List.iter t.battlefield ~f:(fun id ->
    match Map.find eval id with
    | Some ev
      when has_static t ev (Special Opponent_combat_draw)
           && (not (Seat.equal ev.controller t.active_seat))
           && List.exists !damaged ~f:(fun seat -> not (Seat.equal seat ev.controller)) ->
      queue_trigger
        t
        ~source_id:id
        ~controller:ev.controller
        ~source_name:ev.name
        ~label:"Nelly Borca draw"
        ~affected_seat:(Some t.active_seat)
        (* Same two-player draw instruction as Loran (CR 121.2c). *)
        (Core (Draw (You_and `Affected_player, Const 1)))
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
;;

(* CR 510.2, 615.5, 616.1. A player orders only competing prevention choices. A lone
   applicable effect is mandatory. *)
let rec prevent_groups t (state : C.damage) =
  match state.groups with
  | [] -> deal_packets t state
  | (seat, choices) :: groups ->
    let effects_rev, tasks =
      List.fold
        choices
        ~init:(state.effects_rev, [])
        ~f:(fun (effects, tasks) (description, options) ->
          match options with
          | [ (_, sfx) ] -> List.rev_append sfx effects, tasks
          | _ -> effects, (description, options) :: tasks)
    in
    let state = { state with effects_rev; groups } in
    (match tasks with
     | [] | [ _ ] -> prevent_next t seat state tasks
     | _ ->
       choose_order
         t
         seat
         (question_with_prior
            state.announced
            "Choose the order of your damage prevention decisions.")
         tasks
         ~describe:fst
         (Combat_choice (Order_prevention (state, tasks))))

and prevent_next t seat (state : C.damage) = function
  | [] -> prevent_groups t state
  | ((description, options) as task) :: rest ->
    let question = "Choose which effect prevents " ^ description ^ "." in
    choose_one
      ~replacement:Damage
      t
      seat
      (question_with_prior state.announced question)
      (List.map options ~f:fst)
      (Combat_choice (Prevent (state, task, rest)))
;;

let resolve_assigned_damage t (assignment : C.assignment) =
  let eval = evaluate_battlefield t in
  let rules = collect_replacement_rules t () in
  let choices = ref [] in
  let seen = ref Ids.Card_instance_id.Set.empty in
  let unprevented =
    List.rev assignment.packets_rev
    |> List.filter ~f:(fun { source_id; target; amount; _ } ->
      match Cr_replacement.combat_preventions ~rules ~source_id ~target ~amount with
      | [] -> true
      | options ->
        (* CR 700.1. One event per damaged creature, but a separate prevention decision
           for each source damaging a player. *)
        (match target with
         | Player seat ->
           let name = combatant_name t (obj_exn t source_id, Map.find_exn eval source_id) in
           let description = sprintf "damage from %s to %s" name (Seat.to_string seat) in
           choices := (seat, (description, options)) :: !choices
         | Permanent id when not (Set.mem !seen id) ->
           seen := Set.add !seen id;
           let ev = Map.find_exn eval id in
           let description = "damage to " ^ combatant_name t (obj_exn t id, ev) in
           choices := (ev.controller, (description, options)) :: !choices
         | Permanent _ | Stack_item _ -> ());
        false)
  in
  let groups =
    List.map (apnap_order_in_game t ~active:t.active_seat) ~f:(fun seat ->
      ( seat
      , List.filter_map !choices ~f:(fun (chooser, task) ->
          Option.some_if (Seat.equal seat chooser) task) ))
  in
  prevent_groups
    t
    { first_strike_only = assignment.first_strike_only
    ; unprevented
    ; groups
    ; announced = []
    ; effects_rev = []
    }
;;

let plan ?defender ?(trample = false) (state : C.assignment) source_id target amount =
  if amount <= 0
  then state
  else (
    let packet = { C.source_id; target; amount; defender; trample } in
    { state with packets_rev = packet :: state.packets_rev })
;;

let strikes t (assignment : C.assignment) id ev =
  let early = Set.mem t.combat.first_strikers id in
  if assignment.first_strike_only
  then early
  else (not early) || Evaluated_characteristics.has_keyword ev Double_strike
;;

let destination t attacker defender =
  if not (player t defender).alive
  then None
  else (
    match Map.find t.combat.walker_targets attacker with
    | None -> Some (Action.Target.Player defender)
    | Some (Attacked id) -> Some (Permanent id)
    | Some Removed_from_combat -> None)
;;

(* CR 510.1c/e, 702.19b. Reserve lethal for each blocker only if damage tramples through.
   Assign the last amount by subtraction. *)
let rec assign t (state : C.assignment) =
  match state.attacks with
  | [] -> resolve_assigned_damage t state
  | { attacker; defender } :: attacks ->
    let assignment = { state with attacks } in
    let eval = evaluate_battlefield t in
    (match combatant t eval attacker with
     | None -> assign t assignment
     | Some (_, ev) ->
       let deathtouch = Evaluated_characteristics.has_keyword ev Deathtouch in
       let remaining =
         List.filter_map t.combat.blocks ~f:(fun b ->
           if not (Ids.Card_instance_id.equal b.attacker attacker)
           then None
           else
             Option.map (combatant t eval b.blocker) ~f:(fun (obj, blocker) ->
               let needed =
                 Int.max
                   0
                   (Evaluated_characteristics.effective_toughness blocker
                    - obj.damage_marked)
               in
               b.blocker, if deathtouch then Int.min 1 needed else needed))
       in
       let destination = destination t attacker defender in
       let division =
         { C.assignment
         ; attacker
         ; defender
         ; destination
         ; blockers = List.map remaining ~f:fst
         ; remaining
         }
       in
       let power = Evaluated_characteristics.effective_power ev in
       let trample = Evaluated_characteristics.has_keyword ev Trample in
       if (not (strikes t state attacker ev)) || power <= 0
       then finish_division t division ~trample:false 0
       else (
         match remaining with
         | [] ->
           (* CR 509.1h, 702.19d/f. Losing the last blocker does not unblock an attacker.
              Losing a walker never redirects it. *)
           let blocked = Set.mem t.combat.blocked_attackers attacker in
           let through = if (not blocked) || trample then power else 0 in
           finish_division t division ~trample:blocked through
         | _ ->
           if trample && Option.is_some destination
           then (
             let excess =
               List.fold remaining ~init:power ~f:(fun n (_, needed) ->
                 Int.max 0 (n - needed))
             in
             choose_amount
               t
               attacker
               (Option.value_exn destination)
               ~low:0
               ~high:excess
               ~preferred:excess
               (C.Trample (division, power, excess)))
           else divide t division ~through:0 ~free:power))

and finish_division t (division : C.division) ~trample through =
  let eval = evaluate_battlefield t in
  let assignment =
    match division.destination with
    | None -> division.assignment
    | Some target ->
      plan
        ~defender:division.defender
        ~trample
        division.assignment
        division.attacker
        target
        through
  in
  let assignment =
    List.fold division.blockers ~init:assignment ~f:(fun acc id ->
      let ev = Map.find_exn eval id in
      if strikes t acc id ev
      then
        plan
          acc
          id
          (Permanent division.attacker)
          (Evaluated_characteristics.effective_power ev)
      else acc)
  in
  assign t assignment

and divide t (division : C.division) ~through ~free =
  match division.remaining with
  | [] -> finish_division t division ~trample:true through
  | (blocker, needed) :: remaining ->
    let low = if through > 0 then needed else 0 in
    let high = low + free in
    let allocation = C.Blocker ({ division with remaining }, through, blocker, high) in
    if List.is_empty remaining
    then allocate t allocation high
    else
      choose_amount
        t
        division.attacker
        (Permanent blocker)
        ~low
        ~high
        ~preferred:(Int.min needed high)
        allocation

and allocate t (allocation : C.allocation) amount =
  match allocation with
  | Trample (division, power, excess) ->
    divide
      t
      division
      ~through:amount
      ~free:(if amount > 0 then excess - amount else power)
  | Blocker (division, through, blocker, high) ->
    let assignment =
      plan division.assignment division.attacker (Permanent blocker) amount
    in
    divide t { division with assignment } ~through ~free:(high - amount)

and choose_amount t attacker target ~low ~high ~preferred allocation =
  let eval = evaluate_battlefield t in
  let name id = combatant_name t (obj_exn t id, Map.find_exn eval id) in
  let recipient =
    match (target : Action.Target.t) with
    | Player seat -> Seat.to_string seat
    | Permanent id -> name id
    | Stack_item _ -> assert false
  in
  let header = sprintf "%s — assign combat damage to %s" (name attacker) recipient in
  ask_amount
    t
    (Map.find_exn eval attacker).controller
    header
    ~low
    ~high
    ~preferred
    allocation

(* One bounded menu at a time, even for very large powers. Index zero gives deterministic
   pilots the old lethal-first assignment. *)
and ask_amount t seat header ~low ~high ~preferred allocation =
  let ranges lo hi =
    if lo > hi
    then []
    else if hi - lo >= 32
    then [ lo, hi ]
    else List.init (hi - lo + 1) ~f:(fun i -> lo + i, lo + i)
  in
  if low = high
  then allocate t allocation low
  else (
    let amounts =
      (preferred, preferred)
      :: (ranges low (preferred - 1)
          @ if preferred = high then [] else ranges (preferred + 1) high)
    in
    let labels =
      List.map amounts ~f:(fun (lo, hi) ->
        if lo = hi then Int.to_string lo else sprintf "%d–%d" lo hi)
    in
    choose_one
      ~suspend_sbas:true
      t
      seat
      header
      labels
      (Combat_choice (Damage_amount (header, amounts, allocation))))
;;

let resolve_combat_damage_step t ~first_strike_only =
  (* CR 510.4. A keyword gained or lost between steps cannot change which creatures had
     first or double strike as the first step began. *)
  if first_strike_only
  then t.combat.first_strikers <- first_strikers t (evaluate_battlefield t);
  t.combat.damage_stage
  <- (if first_strike_only then In_first_strike_priority else In_regular_priority);
  if not (List.is_empty t.combat.attacks)
  then assign t { first_strike_only; packets_rev = []; attacks = t.combat.attacks }
;;

let resume_combat_choice t seat (choice : C.choice) indices =
  let one choices = List.nth_exn choices (List.hd_exn indices) in
  match choice with
  | Attack_destination (state, attacker, choices) ->
    let walker, cost, plan = one choices in
    let walkers =
      match walker with
      | None -> state.walkers
      | Some id -> Map.set state.walkers ~key:attacker ~data:id
    in
    assign_destinations t seat { state with walkers } cost plan
  | Damage_amount (header, amounts, allocation) ->
    let low, high = one amounts in
    ask_amount t seat header ~low ~high ~preferred:(low + ((high - low) / 2)) allocation
  | Order_prevention (state, tasks) -> prevent_next t seat state (select tasks indices)
  | Prevent (state, (description, options), rest) ->
    let label, sfx = one options in
    let notice = sprintf "%s chose %s for %s." (Seat.to_string seat) label description in
    prevent_next
      t
      seat
      { state with
        announced = notice :: state.announced
      ; effects_rev = List.rev_append sfx state.effects_rev
      }
      rest
  | Cleanup_discard cards ->
    (* CR 404.3. Graveyard insertion puts each card on top. *)
    move_cards
      t
      (List.rev_map (select cards indices) ~f:(fun id -> obj_exn t id, Zone.Graveyard))
;;

(* ========================================================================= *)
(* Phase & Turn Progression *)
(* ========================================================================= *)

(* Retention depends on the current controller and abilities at each
   boundary. Mana already marked "until end of turn" is never duplicated. *)
let empty_pools t ~end_of_turn =
  let keep = ref [] in
  iter_statics t ~eval:(evaluate_battlefield t) ~f:(fun ctx -> function
    | Mana_rule (`Retain symbol) ->
      let pool = (player t ctx.controller).mana_pool in
      keep := (pool, symbol, Mana_pool.get pool symbol) :: !keep
    | _ -> ());
  Array.iter t.players ~f:(fun p ->
    p.restricted_mana <- List.filter p.restricted_mana ~f:(fun (sym, _) ->
      List.exists !keep ~f:(fun (pool, retained, _) -> phys_equal p.mana_pool pool && Mana_symbol.equal sym retained));
    if end_of_turn then Mana_pool.empty_end_of_turn p.mana_pool
    else Mana_pool.empty_between_steps p.mana_pool);
  List.iter !keep ~f:(fun (pool, symbol, before) ->
    Mana_pool.add pool symbol (before - Mana_pool.get pool symbol))
;;

let empty_all_pools_between_steps t = empty_pools t ~end_of_turn:false

(* CR 701.15a, 800.4m. This boundary also exists for the turn a
   departed player would have taken. *)
let expire_for_turn t seat =
  t.delayed_triggers <- List.filter t.delayed_triggers ~f:(fun delayed ->
    match delayed.event with
    | Visit_chosen _ | Linked_step _ | Next_cast_this_turn _ | Tapped_for_mana_this_turn _ | Combat_damage_this_combat _ | Step _ -> true
    | Attacks_until_next_turn _ -> not (Seat.equal delayed.trigger.controller seat));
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
    t.turn_id <- t.turn_id + 1;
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
  let rule =
    match (player t seat).hand_size_rules with
    | [] -> ref (-1, Some 7)
    | (stamp, limit, _) :: _ -> ref (stamp, limit)
  in
  iter_statics t ~eval:(evaluate_battlefield t) ~f:(fun ctx -> function
    | Max_hand_size { applies_to; limit } when Eval_filter.player ctx applies_to seat ->
      let stamp = Cr_object.layer_timestamp (Option.value_exn ctx.source) in
      if stamp >= fst !rule then rule := stamp, limit
    | _ -> ());
  Option.value (snd !rule) ~default:Int.max_value
;;

let end_turn_effects t =
  (* CR 514.2. Damage and turn-limited effects end simultaneously. *)
  t.play_permissions <- List.filter t.play_permissions ~f:(fun grant ->
    not (Dsl.Permission_duration.equal grant.duration Until_end_of_turn));
  Array.iter t.players ~f:(fun p ->
    p.hexproof_this_turn <- false;
    p.cant_gain_life_this_turn <- false);
  List.iter t.battlefield ~f:(fun id ->
    let o = obj_exn t id in
    o.damage_marked <- 0;
    o.deathtouch_damage_marked <- false;
    o.last_noncombat_damage_source <- None);
  expire_effects t ~f:(fun eff ->
    match eff.duration with
    | Until_end_of_turn | Until_end_of_turn_or_roll _ -> true
    | _ -> false);
  check_sbas_and_flush t
;;

let finish_turn t =
  t.delayed_triggers <- List.filter t.delayed_triggers ~f:(fun d ->
    match d.event with Next_cast_this_turn _ | Tapped_for_mana_this_turn _ | Combat_damage_this_combat _ -> false | _ -> true);
  empty_pools t ~end_of_turn:true;
  Array.iter t.players ~f:(fun p ->
    p.cards_drawn_this_turn <- 0;
    p.extra_land_drops_this_turn <- 0;
    p.attacked_this_turn <- false;
    p.creature_spells_cast_this_turn <- 0;
    p.mana_spent_casting_this_turn <- 0;
    p.sacrificed_this_turn <- [];
    p.spells_cast_this_turn <- 0;
    p.next_cast_keywords <- [];
    p.instants_sorceries_cast <- 0;
    p.visits_this_turn <- 0;
    p.ignore_next_roll <- [];
    p.life_gained_this_turn <- 0;
    p.life_lost_this_turn <- 0;
    p.dealt_damage_this_turn <- false;
    p.noncombat_damage_dealt_to_opps_this_turn <- 0);
  t.damage_pairs_this_turn <- Int.Map.empty;
  t.permanents_to_graveyard_this_turn <- 0;
  t.creatures_died_this_turn <- 0;
  t.ability_resolutions <- Int.Map.empty;
  t.total_spells_cast_this_turn <- 0;
  (* @deterministic-order-ok: independent in-place per-object counter reset *)
  Hashtbl.iter t.objects ~f:(fun o ->
    o.entered_this_turn <- false;
    o.triggered_this_turn <- Int.Set.empty;
    o.activated_this_turn <- 0;
    o.attacked_this_turn <- false;
    o.used_abilities <- [];
    o.dealt_damage_this_turn <- false);
  (match next_turn t with
   | None -> ignore (check_game_over t : Event.Game_outcome.t option)
   | Some next_seat ->
     (* CR 500.7, 611.2a. [turn] counts rounds. Advance permissions only
        for the seat whose actual turn is starting, including an extra turn. *)
     t.play_permissions <- List.map t.play_permissions ~f:(fun grant ->
       match grant.duration with
       | Until_end_of_next_turn when Seat.equal grant.player next_seat ->
         { grant with duration = Until_end_of_turn }
       | Starting_next_turn -> { grant with duration = While_in_zone }
       | Until_end_of_next_turn | Until_end_of_turn | While_in_zone -> grant);
     t.active_seat <- next_seat;
     (player t next_seat).turns_taken <- (player t next_seat).turns_taken + 1;
     t.priority_seat <- next_seat;
     t.phase <- Untap;
     t.consecutive_passes <- 0;
     t.lands_played_this_turn <- 0;
     t.draw_step_done <- false;
     t.turn_talk_done <- false;
     t.combat_talk_done <- false;
     t.combats_started <- 0;
     t.extra_combats <- [];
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

let finish_cleanup t =
  if not (defer_if_suspended t Finish_cleanup)
  then (
    t.cleanup_priority <- end_turn_effects t;
    if t.cleanup_priority
    then t.priority_seat <- first_priority_seat t
    else if Option.is_none t.outcome
    then finish_turn t)
;;

(* CR 514.1–3. Discard first, before expiring effects or checking SBAs. If cleanup needs
   priority the next empty-stack pass repeats the step. *)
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
    let cards = List.rev p.hand in
    choose_cards ~suspend_sbas:true t seat header ~min:excess ~max:excess cards
      (Combat_choice (Cleanup_discard cards)));
  finish_cleanup t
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
        t.delayed_triggers <- List.filter t.delayed_triggers ~f:(fun d ->
          match d.event with Combat_damage_this_combat _ -> false | _ -> true);
        t.combat <- { (empty_combat ()) with
          prevent_all_combat_damage = t.combat.prevent_all_combat_damage };
        match t.extra_combats with
        | [] -> Some Phase.Postcombat_main
        | trigger :: rest ->
          t.extra_combats <- rest;
          Option.iter trigger ~f:(fun tr ->
            if still_playing t tr.controller then t.pending_triggers <- tr :: t.pending_triggers);
          Some Phase.Begin_combat)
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
         if (player t t.active_seat).alive then fire_step t Upkeep;
         run_sbas_and_flush t
       | Postcombat_main ->
         fire_step t Postcombat_main;
         run_sbas_and_flush t
       | Precombat_main ->
         let active = player t t.active_seat in
         if active.rad_counters > 0 then
           Option.iter (List.hd active.command_zone |> Option.first_some (List.hd t.battlefield))
             ~f:(fun source_id -> queue_trigger t ~source_id ~controller:t.active_seat
               ~source_name:"Radiation" ~label:"Radiation"
               (Core (Sequence
                  [ Mill (Controller, Rad_counters)
                  ; Counters (On_player (Controller, `Rad), Scale (-1, Previous_matching (Not (Has_type Land))))
                  ; Lose_life (Controller, Previous_count)
                  ])));
         let eval = evaluate_battlefield t in
         List.iter t.battlefield ~f:(fun id ->
           match Map.find eval id with
           | Some ev when Seat.equal ev.controller t.active_seat
                          && List.mem ev.subtypes Saga ~equal:Subtype.equal ->
             advance_saga t (obj_exn t id)
           | _ -> ());
         fire_step t First_main;
         if controls_attraction ~eval t.active_seat
         then roll_die t ~roller:t.active_seat ~visit:true ~sides:6;
         run_sbas_and_flush t
       | Begin_combat ->
         t.combats_started <- t.combats_started + 1;
         fire_step t Begin_combat;
         run_sbas_and_flush t
       | End_combat ->
         fire_step t End_combat;
         run_sbas_and_flush t
       | End_step ->
         fire_step t End_step;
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
  act_p.protected_until_next_turn <- false;
  expire_for_turn t act;
  List.iter t.battlefield ~f:(fun id ->
    let obj = obj_exn t id in
    if Seat.equal obj.controller act then obj.summoning_sick <- false);
  phase_in_at_untap t act;
  let eval = evaluate_battlefield t in
  let rules = collect_replacement_rules t () in
  let extra = ref [] in
  iter_statics ~independent_worlds:true ~matches_static:is_untap_on_others_steps_static t ~eval ~f:(fun ctx -> function
    | Untap_on_others_steps filter when not (Seat.equal ctx.controller act) ->
      extra := (ctx, filter) :: !extra
    | _ -> ());
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev when not obj.phased_out ->
      let should_untap =
        Seat.equal ev.controller act
        || List.exists !extra ~f:(fun (ctx, filter) -> Eval_filter.matches ctx filter obj ev)
      in
      (* CR 502.3. A restriction excludes a permanent before there
         is an untap event for a stun counter to replace. *)
      if should_untap && obj.tapped
         && not (Seat.equal ev.controller act && Evaluated_characteristics.restricted ev Untap_step)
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
          fire_untap t obj)
    | _ -> ())
;;

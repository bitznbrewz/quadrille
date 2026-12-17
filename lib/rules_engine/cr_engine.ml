open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state
open Cr_engine_eval
open Cr_engine_zones
open Cr_engine_targeting
open Cr_engine_effects
open Cr_engine_stack
open Cr_engine_combat
open Cr_engine_view
module Dsl = Cr_card_dsl

type t = Cr_engine_state.t

(* ========================================================================= *)
(*  Advance Loop, Priority Compression & Tier Classification                 *)
(* ========================================================================= *)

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

(* CR 104.4b, 733.4. Observe a new priority round on a trigger, not
   each pass around the table. Compare recurring sequences separately from
   progress toward a stopping condition. An unbounded gain of life or +1/+1
   counters need not terminate, but a shrinking creature or a counter
   threshold can bound an otherwise identical chain. *)
let mandatory_loop t =
  match t.stack with
  | ({ kind = Triggered _; _ } as top) :: _ when t.consecutive_passes = 0 ->
    let player_hash, remaining =
      Array.fold t.players ~init:(0, []) ~f:(fun (hash, remaining) p ->
        let hash = Hashtbl.hash (hash, p.alive, List.length p.hand, List.length p.graveyard) in
        hash, p.life :: Mana_pool.total p.mana_pool :: List.length p.library :: remaining)
    in
    let board_hash, remaining =
      Map.fold (evaluate_battlefield t) ~init:(player_hash, remaining)
        ~f:(fun ~key:id ~data:ev (hash, remaining) ->
          let obj = obj_exn t id in
          let hash = Hashtbl.hash (hash, id, ev.controller, ev.name, obj.tapped) in
          let health =
            if Evaluated_characteristics.is_creature ev then
              Evaluated_characteristics.effective_toughness ev - obj.damage_marked
            else Cr_object.counter_count obj Loyalty
          in
          let def = lookup_def t (Cr_object.current_face obj) in
          let remaining = List.fold def.triggers ~init:(health :: remaining)
            ~f:(fun acc tr ->
              match tr.condition with
              | Self_has_at_least_counters (kind, n) | Self_has_fewer_than_counters (kind, n) ->
                Int.abs (n - Cr_object.counter_count obj kind) :: acc
              | _ -> acc)
          in
          hash, remaining)
    in
    let signature = Hashtbl.hash (top.source_card_id, top.controller, top.card_name, top.target) in
    let h = Hashtbl.hash
      (t.turn, t.active_seat, t.phase, List.length t.stack, signature, board_hash)
    in
    (* Keep each low-water mark, so an oscillating total is not progress
       every other resolution. An observation with a new minimum starts
       a fresh count. The repetition bound is a safeguard, not a proof. *)
    let count, minima =
      match Hashtbl.find t.state_hash_counts h with
      | None -> 0, remaining
      | Some (count, previous) ->
        (match List.map2 previous remaining ~f:Int.min with
         | Unequal_lengths -> 0, remaining
         | Ok minima -> (if List.equal Int.equal previous minima then count else 0), minima)
    in
    Hashtbl.set t.state_hash_counts ~key:h ~data:(count + 1, minima);
    Option.some_if (count >= 48) h
  | _ -> None
;;

(* Recheck the candidates when the prompt is shown. A player may have
   left the game since this choice was queued (CR 800.4a). *)
let prompt_for_target t (stack_id, seat, label, offered) : Engine_intf.Step_result.t option =
  let matches item = Ids.Stack_item_id.equal item.stack_id stack_id in
  match List.find t.stack ~f:matches with
  | None -> None
  | Some item ->
    let legal = primary_candidates t item in
    let candidates = List.filter offered ~f:(List.mem legal ~equal:Action.Target.equal) in
    let mode =
      match item.kind with
      | Triggered { eff = Astarion_end_step; _ } -> `Feed_or_friends
      | Triggered tr when optional_target tr -> `Up_to_one
      | Spell _ | Triggered _ | Activated _ -> `Required
    in
    if List.is_empty candidates || not (player t seat).alive
    then (
      (* CR 603.3d. Optional triggers can resolve with zero targets. *)
      if Poly.equal mode `Required then t.stack <- List.filter t.stack ~f:(Fn.non matches);
      None)
    else (
      let describe = function
        | Action.Target.Player s -> Seat.to_string s
        | Permanent id ->
          sprintf "%s (#%d)" (Cr_object.current_face (obj_exn t id)).name (Ids.Card_instance_id.to_int id)
        | Stack_item id -> sprintf "Stack #%d" (Ids.Stack_item_id.to_int id)
      in
      let header, min_choices, options =
        match mode with
        | `Feed_or_friends ->
          ( "Astarion — choose Feed or Friends"
          , 1
          , List.map candidates ~f:(fun c -> "Feed — " ^ describe c) @ [ "Friends" ] )
        | `Up_to_one | `Required ->
          ( sprintf "Choose target for %s" label
          , (match mode with `Up_to_one -> 0 | _ -> 1)
          , List.map candidates ~f:describe )
      in
      let prompt = Action.Prompt_kind.Choose_options { header; min_choices; max_choices = 1; options } in
      t.pending_prompt <- Some (seat, prompt);
      t.pending_continuation <- Some (Choose_trigger_target { stack_id; candidates });
      Some (Needs_decision { seat; tier = Tier_2_strategic; prompt }))
;;

let rec advance_inner t : Engine_intf.Step_result.t =
  run_sbas_and_flush t;
  match check_game_over t with
  | Some outcome -> Finished outcome
  | None ->
    (match t.pending_talk with
     | Some (trigger, seats) ->
       t.pending_talk <- None;
       let alive = List.filter seats ~f:(fun s -> (player t s).alive) in
       if List.is_empty alive
       then advance_inner t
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
          (* The last keep clears all opening prompts immediately. Keep the
             Turn_started event at the next advance, before the first untap. *)
          if t.pending_first_turn
          then (
            t.pending_first_turn <- false;
            ignore (emit t (Turn_started { turn = 1; active = t.active_seat }) : Ids.Event_seq.t));
          (* Dequeue any pending trigger target selection before giving priority *)
          (match t.pending_target_choices with
           | choice :: rest ->
             t.pending_target_choices <- rest;
             (match prompt_for_target t choice with
              | None -> advance_inner t
              | Some decision -> decision)
           | [] ->
             (match mandatory_loop t with
              | Some h ->
               let outcome = Event.Game_outcome.Draw_loop_detected { state_hash = h } in
               t.outcome <- Some outcome;
               ignore (emit t (Game_ended { outcome }) : Ids.Event_seq.t);
               Finished outcome
              | None ->
               match t.phase with
            | Untap ->
              perform_untap_step t;
              advance_phase t;
              advance_inner t
            | Draw when not t.draw_step_done ->
              t.draw_step_done <- true;
              (* CR 800.4j. A playerless draw step has no player to
                 draw or to satisfy “each player's draw step”. *)
              if (player t t.active_seat).alive then (
                draw_one t t.active_seat;
                after_choice t (fun () ->
                  fire_triggers_for_event
                    t
                    ~event:On_each_draw_step
                    ~event_subject:(Some (Action.Target.Player t.active_seat))
                    ()));
              run_sbas_and_flush t;
              (match check_game_over t with
               | Some o -> Finished o
               | None ->
                 if Option.is_some t.pending_prompt then advance_inner t
                 else if List.is_empty t.stack
                    && not (Array.exists t.players ~f:(fun p -> p.alive && p.hold_priority))
                 then (
                   advance_phase t;
                   advance_inner t)
                 else run_priority_step t)
            | Precombat_main
              when t.enable_talk && t.turn >= 3 && t.turn mod 2 = 1 && not t.turn_talk_done ->
              t.turn_talk_done <- true;
              t.pending_talk <- Some (Start_of_turn { active = t.active_seat }, [ t.active_seat ]);
              advance_inner t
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
                         && (not (summoning_sick o ev)
                             || Evaluated_characteristics.has_keyword ev Attack_haste)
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
                (* CR 508.2. No declaration to request, but players
                   still get priority before the end of combat. *)
                t.consecutive_passes <- 0;
                t.priority_seat <- first_priority_seat t;
                advance_inner t)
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
                  advance_inner t)
                else (
                  let prompt =
                    Action.Prompt_kind.Declare_attackers
                      { eligible_attackers = eligible; legal_defenders = defenders }
                  in
                  t.pending_prompt <- Some (t.active_seat, prompt);
                  Needs_decision { seat = t.active_seat; tier = Tier_2_strategic; prompt }))
            | Declare_blockers when not t.combat.blockers_declared ->
              (match t.combat.defenders_to_block with
               | [] ->
                 (* CR 509.2–509.4: All defenders finished declaring blockers -> priority round before Combat_damage! *)
                 t.combat.blockers_declared <- true;
                 t.consecutive_passes <- 0;
                 t.priority_seat <- first_priority_seat t;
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
                 then advance_inner t
                 else (
                   let prompt =
                     Action.Prompt_kind.Declare_blockers
                       { incoming_attackers = incoming; eligible_blockers }
                   in
                   t.pending_prompt <- Some (def_seat, prompt);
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
                 t.priority_seat <- first_priority_seat t;
                 run_priority_step t)
            | Cleanup when not t.cleanup_priority ->
              advance_phase t;
              advance_inner t
            | _ -> run_priority_step t))))

and run_priority_step t =
  let seat = t.priority_seat in
  (* Turn-based actions (notably combat damage to Khârn) may themselves
     require a choice. Complete those decisions before offering priority. *)
  if Option.is_some t.pending_prompt || not (List.is_empty t.pending_target_choices)
  then advance_inner t
  else if t.consecutive_passes > 0 && t.consecutive_passes >= List.length (alive_seats t)
  then (
    (* The last player yet to pass may have left with priority. *)
    if List.is_empty t.stack then advance_phase t else resolve_top_of_stack t;
    advance_inner t)
  else if not (player t seat).alive
  then (
    t.priority_seat <- Option.value (next_alive_seat t seat) ~default:t.active_seat;
    advance_inner t)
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
      advance_inner t
    | None ->
      let tier = classify_tier t seat choices in
      let prompt = Action.Prompt_kind.Priority choices in
      t.pending_prompt <- Some (seat, prompt);
      t.pending_internal_choices <- internals;
      Needs_decision { seat; tier; prompt })
;;

let advance t =
  let res = advance_inner t in
  (* Count a decision once when delivered, including prompts created during
     resolution. Opening decisions are offered to all seats when their hands
     change, independently of how often a sequential driver calls [advance]. *)
  (match res with
   | Needs_decision { tier; _ } when Option.is_none t.opening && not t.prompt_reported ->
     t.prompt_reported <- true;
     t.decisions_requested <- t.decisions_requested + 1;
     (match tier with
      | Tier_1_routine -> t.tier_1_decisions <- t.tier_1_decisions + 1
      | Tier_2_strategic -> t.tier_2_decisions <- t.tier_2_decisions + 1)
   | _ -> ());
  if t.check_invariants then invariant t;
  res
;;


(* ========================================================================= *)
(*  Action Execution (`apply_action`)                                        *)
(* ========================================================================= *)

let kharn (ev : Evaluated_characteristics.t) =
  String.equal ev.name "Khârn the Betrayer" && not ev.abilities_removed
;;

let defending_planeswalkers t ~eval defender =
  List.filter t.battlefield ~f:(fun id ->
    let obj = obj_exn t id in
    not obj.phased_out
    && Option.exists (Map.find eval id) ~f:(fun (ev : Evaluated_characteristics.t) ->
         Seat.equal ev.controller defender && ev.is_planeswalker))
;;

(* CR 508.1d, 701.15b–d. Each distinct goader adds a requirement to
   attack a player other than that goader. A planeswalker satisfies
   the requirement to attack, but none of the player requirements. *)
let goad_score (o : Cr_object.t) defender =
  Set.length o.goaded_by - Bool.to_int (Set.mem o.goaded_by defender)
;;

(* No player is obliged to pay a tax. Find the most requirements that
   can be met for free. An attack with a voluntary payment can also
   satisfy that many or more. *)
let attack_requirements t ~eval ~legal_defenders id =
  let o = obj_exn t id in
  let ev = Map.find_exn eval id in
  let must_attack =
    not (Set.is_empty o.goaded_by) || kharn ev
    || (not ev.abilities_removed
        && List.mem (lookup_def t (Cr_object.current_face o)).statics Must_attack
             ~equal:Dsl.Static_def.equal)
  in
  if not must_attack then [], 0 else
    let free =
      List.filter_map legal_defenders ~f:(fun d ->
        if List.mem ev.cant_attack_seats d ~equal:Seat.equal then None
        else if attack_tax_against t ~defender:d ~num_attackers:1 = 0
        then Some (d, goad_score o d)
        else if not (List.is_empty (defending_planeswalkers t ~eval d))
                && attack_tax_against_planeswalker t ~defender:d ~num_attackers:1 = 0
        then Some (d, 0)
        else None)
    in
    let best = List.fold free ~init:0 ~f:(fun n (_, score) -> Int.max n score) in
    List.filter_map free ~f:(fun (d, score) -> Option.some_if (score = best) d), best
;;

let mandatory_attacks t ~eligible_attackers ~legal_defenders =
  let eval = evaluate_battlefield t in
  List.filter_map eligible_attackers ~f:(fun attacker ->
    let free, _ = attack_requirements t ~eval ~legal_defenders attacker in
    Option.map (List.hd free) ~f:(fun defender ->
      ({ attacker; defender } : Action.Attack_assignment.t)))
;;

(* CR 509.1b–c. The currently supported evasion restrictions give nested
   sets of blockers (ground, flying, unblockable). All compulsory blockers
   that can block can therefore share one attacker. Prefer a plan needing
   no optional creature, adding one legal partner only for menace. *)
let block_requirements t ~incoming_attackers ~eligible_blockers =
  let eval = evaluate_battlefield t in
  let required = List.filter eligible_blockers ~f:(fun id ->
    Option.exists (Map.find eval id) ~f:kharn)
  in
  if List.is_empty required then [], []
  else
    List.fold incoming_attackers ~init:([], []) ~f:(fun ((prev, plan) as best) attacker ->
      match Map.find eval attacker with
      | None -> best
      | Some attacker_ev ->
        let legal id =
          match find_obj t id, Map.find eval id with
          | Some blocker, Some blocker_ev -> can_block ~blocker ~blocker_ev ~attacker_ev
          | _ -> false
        in
        let must = List.filter required ~f:legal in
        let blockers =
          match must with
          | [ only ] when Evaluated_characteristics.has_keyword attacker_ev Menace ->
            (match List.find eligible_blockers ~f:(fun id ->
                     not (Ids.Card_instance_id.equal id only) && legal id) with
             | None -> []
             | Some partner -> [ only; partner ])
          | _ -> must
        in
        if List.is_empty blockers || List.length must < List.length prev
           || (List.length must = List.length prev && List.length blockers >= List.length plan)
        then best
        else
          must, List.map blockers ~f:(fun blocker ->
            ({ blocker; attacker } : Action.Block_assignment.t)))
;;

let fallback_action t (prompt : Action.Prompt_kind.t) : Action.t =
  match prompt with
  | Priority _ -> Pass { standing_yield = None }
  | Declare_attackers { eligible_attackers; legal_defenders } ->
    Declare_attackers (mandatory_attacks t ~eligible_attackers ~legal_defenders)
  | Declare_blockers { incoming_attackers; eligible_blockers } ->
    Declare_blockers (snd (block_requirements t ~incoming_attackers ~eligible_blockers))
  | Choose_options { min_choices; options; _ } ->
    Choose_option_indices (List.init (Int.min min_choices (List.length options)) ~f:Fn.id)
;;

let valid_option_indices ~min_choices ~max_choices ~option_count indices =
  let n = List.length indices in
  n >= min_choices
  && n <= max_choices
  && List.for_all indices ~f:(fun i -> i >= 0 && i < option_count)
  && List.length (List.dedup_and_sort indices ~compare:Int.compare) = n
;;

let apply_opening_action t (op : Opening.t) seat (action : Action.t) =
  let idx = Seat.to_int seat in
  let p = player t seat in
  let keep ~bottomed =
    op.stage.(idx) <- Kept;
    ignore
      (emit t (Opening_hand_kept { seat; hand_size = List.length p.hand; bottomed })
       : Ids.Event_seq.t)
  in
  let result =
    match Inspect.opening_prompt t seat, action with
    | None, _ -> reject t seat "No opening decision for this seat"
    | Some (Keep_or_mull { mulligans_taken; _ }), Choose_option_indices [ 0 ] ->
      keep ~bottomed:(Opening.bottom_count ~free_first:op.free_first mulligans_taken);
      Ok ()
    | ( Some (Keep_or_mull { can_mulligan; mulligans_taken; next_mulligan_free; _ })
      , Choose_option_indices [ 1 ] ) ->
      if not can_mulligan
      then reject t seat "Cannot mulligan further"
      else (
        let mulligans_taken = mulligans_taken + 1 in
        op.mulls.(idx) <- mulligans_taken;
        ignore
          (emit t (Mulligan_taken { seat; mulligans_taken; free = next_mulligan_free })
           : Ids.Event_seq.t);
        op.stage.(idx) <- Redraw;
        Ok ())
    | Some (Bottom { hand_card_ids; bottom_count; _ }), Choose_option_indices indices
      when valid_option_indices
             ~min_choices:bottom_count
             ~max_choices:bottom_count
             ~option_count:(List.length hand_card_ids)
             indices ->
      op.stage.(idx) <- Chosen (List.map indices ~f:(List.nth_exn hand_card_ids));
      Ok ()
    | Some _, Choose_option_indices _ ->
      reject t seat "Invalid option indices for Choose_options"
    | Some _, _ -> reject t seat "Action variant does not match pending prompt kind"
  in
  Result.map result ~f:(fun () ->
    if not (Opening.is_kept op seat)
    then (
      t.decisions_requested <- t.decisions_requested + 1;
      t.tier_2_decisions <- t.tier_2_decisions + 1);
    refresh_opening_prompt t op)
;;

(* CR 508.1b–j. Reserve the cheapest legal destination for every attacker.
   The supported taxes are additive, so an option is legal exactly when its
   extra cost still leaves a payable declaration. Keep provisional choices
   local until every destination has been chosen. *)
let choose_attack_targets t seat ~eval ~requirements attacks ~finish =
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
    List.fold_right attacks ~init:(0, [])
      ~f:(fun ({ attacker; defender } : Action.Attack_assignment.t) (total, questions) ->
        let player_tax, options = force (List.Assoc.find_exn prices defender ~equal:Seat.equal) in
        match options with
        | Some (cheapest, choices) when snd (Map.find_exn requirements attacker) = 0 ->
          total + cheapest, (attacker, choices) :: questions
        | _ -> total + player_tax, questions)
  in
  (* CR 508.1f precedes mana abilities. Vigilant attackers may still tap
     for mana, and an attacker like Vivi can activate without tapping. *)
  let taps =
    List.filter_map attacks ~f:(fun { attacker; _ } ->
      Option.some_if
        (not (Evaluated_characteristics.has_keyword (Map.find_exn eval attacker) Vigilance))
        attacker)
    |> Ids.Card_instance_id.Set.of_list
  in
  let sources = lazy (untapped_mana_sources ~assume_tapped:taps t seat) in
  let payment tax =
    if tax = 0 then Some None
    else
      solve_mana_cost ~sources:(force sources) t seat (Cr_mana_cost.make ~generic:tax [])
      |> Option.map ~f:Option.some
  in
  let rec assign targets tax plan = function
    | [] ->
      Set.iter taps ~f:(fun id -> (obj_exn t id).tapped <- true);
      Option.iter plan ~f:(execute_payment_plan t seat);
      (* CR 508.1k. A vigilance creature can be sacrificed to a mana
         ability while paying the locked cost. It never becomes an attacker. *)
      let current = evaluate_battlefield t in
      let still_attacking id =
        Option.exists (Map.find current id) ~f:(fun ev ->
          Seat.equal ev.controller seat && Evaluated_characteristics.is_creature ev)
      in
      t.combat.walker_targets <- Map.filter_keys targets ~f:still_attacking;
      finish (List.filter attacks ~f:(fun a -> still_attacking a.attacker))
    | (attacker, choices) :: rest ->
      let affordable =
        List.filter_map choices ~f:(fun (label, walker, extra) ->
          let cost = tax + extra in
          let next_plan = if extra = 0 then Some plan else payment cost in
          Option.map next_plan ~f:(fun plan -> label, (walker, cost, plan)))
      in
      choose_one ~suspend_sbas:true t seat ("Attack with " ^ (Map.find_exn eval attacker).name)
        (List.map affordable ~f:fst)
        (fun i ->
          let walker, cost, plan = snd (List.nth_exn affordable i) in
          let targets =
            match walker with
            | None -> targets
            | Some id -> Map.set targets ~key:attacker ~data:(Attacked id)
          in
          assign targets cost plan rest)
  in
  match payment minimum with
  | None ->
    reject t seat
      (sprintf
         "Cannot pay attack tax ({%d}) required by Propaganda/Ghostly Prison/Sphere of Safety"
         minimum)
  | Some plan ->
    t.pending_prompt <- None;
    assign Ids.Card_instance_id.Map.empty minimum plan questions;
    Ok ()
;;

(* CR 106.4, 107.3. X increases only the generic component. Once the
   fixed cost and reservations are met, excess mana may stay in the pool.
   If a mana activation can increase life, the solver may need that
   activation to cover a separate payment even at a smaller X. *)
let payable_x_values t seat ~upper ~can_pay =
  let descending n = List.init (n + 1) ~f:(fun i -> n - i) in
  let gain =
    Cr_mana.max_mana_life_gain
      ~damage_loss:(mana_damage_loss t seat) (untapped_mana_sources t seat)
  in
  if gain > 0 then List.filter (descending upper) ~f:can_pay
  else if can_pay upper then descending upper
  else if not (can_pay 0) then []
  else (
    let rec maximum lo hi =
      if lo + 1 >= hi then lo
      else (
        let mid = lo + ((hi - lo) / 2) in
        if can_pay mid then maximum mid hi else maximum lo mid)
    in
    descending (maximum 0 upper))
;;

let apply_action_inner t seat (action : Action.t) =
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
              enter_battlefield_object t obj ~controller:seat ~aura_target:None ?mdfc_land ();
              (* CR 305.1, 614.12a. The special action finishes only after
                 the land's entry choices, before SBAs or trigger targets. *)
              after_choice t (fun () ->
                t.lands_played_this_turn <- t.lands_played_this_turn + 1;
                t.consecutive_passes <- 0;
                let card_name = (Cr_object.current_face obj).name in
                ignore (emit t (Land_played { seat; card_id = obj_id; card_name })
                        : Ids.Event_seq.t));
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
              let def = lookup_def t obj.oracle in
              let form = spell_form t obj ~use_overload in
              let { mana; life_payments; reduction } =
                effective_spell_cost
                  t
                  seat
                  obj
                  ~from_command_zone:from_cz
                  ~form
                  ~use_flashback
                  ~free_commander
                  ~pay_with_citadel_life
              in
              let leave_open =
                Option.value_map mana_constraint ~default:[] ~f:(fun m -> m.leave_open)
              in
              let extra_life =
                List.sum (module Int) life_payments ~f:Fn.id
                + Option.value def.additional_life_or_discard ~default:0
              in
              if mana.x_count > 0 && not pay_with_citadel_life && x_value >= 1
              then (
                let payable_xs =
                  payable_x_values t seat ~upper:x_value ~can_pay:(fun x ->
                    let cost = Cr_mana_cost.payable mana ~x ~reduction in
                    Option.is_some (solve_spell_payment t seat obj ~form ~cost ~extra_life ~leave_open))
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
         | Some (Int_activate_ability { obj_id; ability; target; x_value }) ->
           (match find_obj t obj_id with
            | None -> reject t seat "Ability source no longer exists"
            | Some obj ->
              let ab = ability in
              (match activation_options t seat obj ab with
               | Some options ->
                 offer_activation_payment t seat obj ability ~target options;
                 Ok ()
               | None ->
                 (match ab.eff with
                  | Dsl.Effect.Vivi_add_mana ->
                    let eval = evaluate_battlefield t in
                    let pow =
                      Map.find eval obj_id
                      |> Option.value_map ~default:0 ~f:Evaluated_characteristics.effective_power
                    in
                    if pow <= 0 || obj.activated_this_turn > 0 || not (Seat.equal seat t.active_seat)
                    then reject t seat "Vivi Ornitier's mana ability cannot be activated right now"
                    else (
                      let splits = List.init (pow + 1) ~f:(fun i -> pow - i, i) in
                      let format_split (u, r) =
                        if r = 0
                        then sprintf "%d {U}" u
                        else if u = 0
                        then sprintf "%d {R}" r
                        else sprintf "%d {U}, %d {R}" u r
                      in
                      t.pending_internal_choices <- [];
                      let prompt =
                        Action.Prompt_kind.Choose_options
                          { header = sprintf "%s: Choose %d mana ({U}/{R})" obj.oracle.name pow
                          ; min_choices = 1
                          ; max_choices = 1
                          ; options = List.map splits ~f:format_split
                          }
                      in
                      t.pending_prompt <- Some (seat, prompt);
                      t.pending_continuation <- Some (Choose_vivi_mana { obj_id; splits });
                      Ok ())
                  | _ ->
                    if ab.cost.mana.x_count > 0 && x_value >= 1
                    then (
                      let payable_xs =
                        payable_x_values t seat ~upper:x_value ~can_pay:(fun x ->
                          Option.is_some (solve_activation t seat obj ab ~x))
                      in
                      match payable_xs with
                      | [] -> reject t seat "Cannot pay mana cost for activated ability"
                      | [ single_x ] ->
                        finish_activate_ability t ~payment:[] ~seat ~obj ~ability ~target ~chosen_x:single_x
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
                                { obj_id; ability; target; x_options });
                        Ok ())
                    else
                      finish_activate_ability t ~payment:[] ~seat ~obj ~ability ~target ~chosen_x:x_value)))
         | Some (Int_cycle { obj_id }) ->
           (match find_obj t obj_id with
            | None -> reject t seat "Card to cycle no longer exists"
            | Some obj ->
              let def = lookup_def t obj.oracle in
              let cost = Option.value def.cycling ~default:(Cr_mana_cost.make ~generic:3 []) in
              (match solve_mana_cost t seat cost with
               | None -> reject t seat "Cannot pay cycling cost"
               | Some plan ->
                 (player t seat).standing_yield <- None;
                 t.pending_prompt <- None;
                 t.pending_internal_choices <- [];
                 let source = track_source obj in
                 execute_payment_plan t seat plan;
                 ignore (move_object_to_zone t obj ~to_zone:Graveyard ~is_cost:true () : Zone.t);
                 let stack_id = t.next_stack_id in
                 t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
                 t.stack
                 <- { stack_id
                    ; origin_stack_id = stack_id
                    ; announcements = []
                    ; controller = seat
                    ; card_name = obj.oracle.name ^ " (Cycling)"
                    ; oracle_text = "Draw a card"
                    ; source_card_id = obj_id
                    ; target = None
                    ; target_rule = No_target
                    ; choice = No_choice
                    ; target_versions = []
                    ; kind = Activated { source; label = "Cycling"; eff = Draw 1; x_value = 0 }
                    }
                    :: t.stack;
                 t.consecutive_passes <- 0;
                 run_sbas_and_flush t;
                 Ok ()))
         | Some (Int_channel { obj_id; target }) ->
           (match find_obj t obj_id with
            | None -> reject t seat "Card to channel no longer exists"
            | Some obj ->
              let def = lookup_def t obj.oracle in
              (match def.channel with
               | None -> reject t seat "Card has no channel ability"
               | Some (ch_cost, ch_spec, ch_eff) ->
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
                 (match solve_mana_cost t seat effective_ch_cost with
                  | None -> reject t seat "Cannot pay channel cost"
                  | Some plan ->
                    (player t seat).standing_yield <- None;
                    t.pending_prompt <- None;
                    t.pending_internal_choices <- [];
                    let source = track_source obj in
                    let target_versions = target_versions t target No_choice in
                    execute_payment_plan t seat plan;
                    ignore (move_object_to_zone t obj ~to_zone:Graveyard ~is_cost:true () : Zone.t);
                    let stack_id = t.next_stack_id in
                    t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
                    t.stack
                    <- { stack_id
                       ; origin_stack_id = stack_id
                       ; announcements = []
                       ; controller = seat
                       ; card_name = obj.oracle.name ^ " (Channel)"
                       ; oracle_text = "Channel"
                       ; source_card_id = obj_id
                       ; target
                       ; target_rule = ch_spec
                       ; choice = No_choice
                       ; target_versions
                       ; kind = Activated { source; label = "Channel"; eff = ch_eff; x_value = 0 }
                       }
                       :: t.stack;
                    t.consecutive_passes <- 0;
                    check_ward_trigger t ~caster:seat ~target ~stack_id;
                    run_sbas_and_flush t;
                    Ok ()))))
      | Declare_attackers { eligible_attackers; legal_defenders }, Declare_attackers attacks ->
        (* CR 734.1. Reject the same invalid declaration on every retry.
           A driver can separately request and submit [fallback_action]. *)
        let eval = evaluate_battlefield t in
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
        let requirements =
          Ids.Card_instance_id.Map.of_alist_exn
            (List.map eligible_attackers ~f:(fun id ->
               id, attack_requirements t ~eval ~legal_defenders id))
        in
        let attack_error =
          match invalid with
          | Some _ -> invalid
          | None ->
            List.find_map eligible_attackers ~f:(fun aid ->
              let o = obj_exn t aid in
              let ev = Map.find_exn eval aid in
              let free, best = Map.find_exn requirements aid in
              if List.is_empty free then None else
                match List.find attacks ~f:(fun a -> Ids.Card_instance_id.equal a.attacker aid) with
                | None ->
                  let prefix = if Set.is_empty o.goaded_by then "" else "Goaded creature " in
                  Some (sprintf "%s%s must attack if able" prefix ev.name)
                | Some { defender; _ } ->
                  Option.some_if (goad_score o defender < best)
                    (sprintf "Goaded creature %s can attack a different player for free (%s)"
                       ev.name (String.concat ~sep:", " (List.map free ~f:Seat.to_string))))
        in
        (match attack_error with
         | Some err ->
           reject t seat err
         | None ->
           choose_attack_targets t seat ~eval ~requirements attacks ~finish:(fun attacks ->
              t.combat.attackers_declared <- true;
              t.combat.attacks <- attacks;
              let count = List.length attacks in
              List.iter attacks ~f:(fun { attacker; _ } ->
                match find_obj t attacker with
                | None -> ()
                | Some o ->
                  if not (List.mem o.used_abilities "Attacked" ~equal:String.equal) then (
                    o.used_abilities <- "Attacked" :: o.used_abilities;
                    fire_triggers_for_event t ~event:On_self_attacks_first_time ~only_source:attacker ());
                  if count >= 3 then fire_triggers_for_event t ~event:On_battalion ~only_source:attacker ();
                  fire_triggers_for_event t ~event:On_self_attacks ~only_source:attacker ());
              if count >= 3 then fire_triggers_for_event t ~event:On_any_player_attacks_with_three_or_more ();
              if count >= 5 then fire_triggers_for_event t ~event:On_any_player_attacks_with_five_or_more ();
              if count >= 2
              then
                fire_triggers_for_event
                  t
                  ~event:On_you_attack_with_two_or_more
                  ~controller_filter:(fun c -> Seat.equal c seat)
                  ();
              List.iter (all_seats t) ~f:(fun def_seat ->
                let n = List.count attacks ~f:(fun a -> Seat.equal a.defender def_seat && not (Map.mem t.combat.walker_targets a.attacker)) in
                if n > 0 then
                  List.iter t.battlefield ~f:(fun id ->
                    let o = obj_exn t id in
                    if Seat.equal o.controller def_seat && not o.phased_out
                       && Option.equal String.equal o.chosen_label (Some "Enclave")
                    then queue_trigger t ~source_id:id ~controller:def_seat ~source_name:o.oracle.name
                           ~affected_seat:(Some seat) ~label:"Enclave" (Radiation (2 * n)));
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
              (* CR 508.2, 508.8. Remember an empty declaration now.
                 Removing all attackers during priority isn't the same thing. *)
              t.combat.blockers_declared <- List.is_empty attacks;
              t.consecutive_passes <- 0;
              t.priority_seat <- first_priority_seat t))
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
        let invalid =
          match invalid with
          | Some _ -> invalid
          | None ->
            let required, _ = block_requirements t ~incoming_attackers ~eligible_blockers in
            Option.some_if
              (List.exists required ~f:(fun id -> not (Hash_set.mem seen id)))
              "Khârn must block if able"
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
             t.combat.blocking_creatures <- Set.add t.combat.blocking_creatures b.blocker;
             t.combat.blocked_attackers <- Set.add t.combat.blocked_attackers b.attacker);
           ignore
             (emit t (Blockers_declared { defender_seat = seat; blocks }) : Ids.Event_seq.t);
           Ok ())
      | Choose_options { min_choices; max_choices; options; _ }, Choose_option_indices indices ->
        if not
             (valid_option_indices
                ~min_choices
                ~max_choices
                ~option_count:(List.length options)
                indices)
        then reject t seat "Invalid option indices for Choose_options"
        else (
          let saved_prompt = t.pending_prompt in
          let saved_cont = t.pending_continuation in
          t.pending_prompt <- None;
          t.pending_continuation <- None;
          let res =
            match saved_cont with
           | Some (Resume_choice { origin; validate; resume }) ->
             (match validate indices with
              | Error reason -> reject t seat reason
              | Ok () ->
                resume_choice t origin resume indices;
                run_sbas_and_flush t;
                Ok ())
           | Some (Trigger_payment_prompt { item; payer; target; payment }) ->
             let controller = item.controller in
             let { source = { source_id; _ }; label; eff; trigger_amount; affected_seat; _ } =
               match item.kind with
               | Triggered tr -> tr
               | Spell _ | Activated _ -> assert false
             in
             let pay_index =
               match payment with
               | Dsl.Trigger_payment.Affected_player_may_pay_to_prevent _ -> 1
               | Controller_may_pay_to_resolve _ | Controller_may_pay_hybrid_to_resolve _ -> 0
             in
             let context = { resolving = item; deeds_rev = []; final_summary = None } in
             let run_deferred_effect () =
               let prev_ctx = t.resolving_stack_context in
               t.resolving_stack_context <- Some context;
               Exn.protect
                 ~f:(fun () ->
                   resolve_effect ~item
                     t
                     ~controller
                     ~source_id
                     ~source_name:label
                     ~target
                     ~x_value:0
                     ~trigger_amount
                     ~affected_seat
                     eff)
                 ~finally:(fun () -> t.resolving_stack_context <- prev_ctx)
             in
             let finish ~paid =
               let summary =
                 match payment with
                 | Affected_player_may_pay_to_prevent _ ->
                   if paid
                   then sprintf "%s paid tax to prevent %s" (Seat.to_string payer) label
                   else run_deferred_effect ()
                 | Controller_may_pay_to_resolve _ | Controller_may_pay_hybrid_to_resolve _ ->
                   if paid then run_deferred_effect () else sprintf "%s declined" label
               in
               finish_resolution t context summary;
               run_sbas_and_flush t;
               Ok ()
             in
             if not (List.mem indices pay_index ~equal:Int.equal)
             then finish ~paid:false
             else (
               match solve_mana_cost t payer (trigger_payment_cost payment) with
               | None -> reject t seat "Cannot pay the chosen trigger cost"
               | Some plan ->
                 execute_payment_plan t payer plan;
                 finish ~paid:true)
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
           | Some (Choose_x_ability_activate { obj_id; ability; target; x_options }) ->
             let chosen_x =
               match indices with
               | idx :: _ -> Option.value (List.nth x_options idx) ~default:1
               | [] -> 1
             in
             (match find_obj t obj_id with
              | None -> reject t seat "Ability source no longer exists"
              | Some obj ->
                finish_activate_ability t ~payment:[] ~seat ~obj ~ability ~target ~chosen_x)
           | Some (Choose_trigger_target { stack_id; candidates }) ->
             let chosen_target =
               match indices with
               | idx :: _ -> List.nth candidates idx
               | [] -> None
             in
             t.stack
             <- List.map t.stack ~f:(fun item ->
                  if Ids.Stack_item_id.equal item.stack_id stack_id
                  then (
                    check_ward_trigger t ~caster:item.controller ~target:chosen_target ~stack_id;
                    retarget t item chosen_target)
                  else item);
             run_sbas_and_flush t;
             Ok ()
           | Some (Choose_activation_payment { obj_id; ability; target; candidates }) ->
             let payment = List.map indices ~f:(List.nth_exn candidates) in
             let obj = obj_exn t obj_id in
             if activation_payment_valid t seat obj ability payment
             then finish_activate_ability t ~seat ~obj ~ability ~target ~chosen_x:0 ~payment
             else reject t seat "The chosen activation payment is no longer available"
           | Some (Choose_vivi_mana { obj_id; splits }) ->
             (match indices with
              | idx :: _ ->
                (match List.nth splits idx, find_obj t obj_id with
                 | Some (u_amt, r_amt), Some obj
                   when Zone.equal obj.zone Battlefield
                        && (not obj.phased_out)
                        && obj.activated_this_turn = 0 ->
                   let p = player t seat in
                   p.standing_yield <- None;
                   obj.activated_this_turn <- obj.activated_this_turn + 1;
                   if u_amt > 0 then Mana_pool.add p.mana_pool (Color U) u_amt;
                   if r_amt > 0 then Mana_pool.add p.mana_pool (Color R) r_amt;
                   (* CR 605.3b: Activated mana abilities resolve immediately without
                      using the stack, and the activating player retains priority. *)
                   t.consecutive_passes <- 0;
                   run_sbas_and_flush t;
                   Ok ()
                 | _ -> reject t seat "Vivi Ornitier is no longer able to activate for mana")
              | [] -> reject t seat "Must choose a mana combination for Vivi Ornitier")
           | None ->
             run_sbas_and_flush t;
             Ok ()
          in
          match res with
          | Ok () -> Ok ()
          | Error _ as err ->
            t.pending_prompt <- saved_prompt;
            t.pending_continuation <- saved_cont;
            err)
      | _ -> reject t seat "Action variant does not match pending prompt kind")
;;

(* CR 701.20a. Show the chosen hand card in the entry decision's result.
   Re-reading the decision or rejecting an input does not end that display.
   A card that moved in the meantime is a different object (CR 400.7). *)
let set_entry_reveals t reveals ~show =
  List.iter reveals ~f:(fun (id, stamp, prior) ->
    let card = obj_exn t id in
    if Zone.equal card.zone Hand && Timestamp.equal stamp card.timestamp
    then card.visibility <- (if show then Public else prior));
  t.entry_reveals <- (if show then reveals else [])
;;

let apply_action t seat action =
  let reveals = t.entry_reveals in
  if not (List.is_empty reveals) then set_entry_reveals t reveals ~show:false;
  let prompt = t.pending_prompt in
  let priority_choices = t.pending_internal_choices in
  let res =
    match t.outcome, t.opening with
    | Some _, _ -> Error "The game has ended"
    | None, Some op -> apply_opening_action t op seat action
    | None, None -> apply_action_inner t seat action
  in
  if Result.is_error res && not (List.is_empty reveals)
  then set_entry_reveals t reveals ~show:true;
  if Result.is_ok res then (
    t.prompt_reported <- false;
    (* CR 733.3–4. Voluntary plays and decisions with alternatives interrupt
       a mandatory sequence. Preserve both forms of passing and rejected input. *)
    match prompt, action with
    | Some (_, Choose_options { min_choices; options; _ }), Choose_option_indices _
      when min_choices = 0 || List.length options > 1 ->
      Hashtbl.clear t.state_hash_counts
    | _, Choose_legal_index { index; _ } ->
      (match List.nth priority_choices index with
       | None | Some Int_pass -> ()
       | Some _ -> Hashtbl.clear t.state_hash_counts)
    | _ -> ());
  if t.check_invariants
  then (
    invariant t;
    match res with
    | Ok () -> ()
    | Error _ -> if Option.is_some prompt then assert (Option.is_some t.pending_prompt));
  res
;;


(* ========================================================================= *)
(*  Public Facade Re-exports                                                 *)
(* ========================================================================= *)

let create = Cr_engine_view.create
let game_id = Cr_engine_state.game_id
let deck_name = Cr_engine_state.deck_name
let deck_primer = Cr_engine_state.deck_primer
let record_speech = Cr_engine_view.record_speech
let record_audit_event = Cr_engine_view.record_audit_event
let reveal_card_to_seat = Cr_engine_view.reveal_card_to_seat
let project_for_seat = Cr_engine_view.project_for_seat
let events = Cr_engine_view.events
let stats = Cr_engine_view.stats
let invariant = Cr_engine_view.invariant
let set_check_invariants = Cr_engine_view.set_check_invariants

module Inspect = Cr_engine_view.Inspect

(* ========================================================================= *)
(*  Deterministic Two-Stage Runtime Card_def Validator                       *)
(* ========================================================================= *)

let sandbox_oracle
  ~name
  ?(mana_cost = Card.Mana_cost.zero)
  ~types
  ?(is_legendary = false)
  ?(color_identity = [])
  ?power
  ?toughness
  ?(effect_spec = Card.Effect_spec.Vanilla_creature)
  ()
  : Card.Oracle_card.t
  =
  { name
  ; mana_cost
  ; types
  ; is_legendary
  ; color_identity
  ; oracle_text = ""
  ; power
  ; toughness
  ; keywords = []
  ; effect_spec
  }
;;

let smoke_test_card_def ~(oracle : Card.Oracle_card.t) (def : Dsl.Card_def.t)
  : (unit, string list) Result.t
  =
  try
    let commander =
      sandbox_oracle
        ~name:"Sandbox Commander"
        ~mana_cost:(Card.Mana_cost.make ~generic:1 [ W; U; B; R; G ])
        ~types:[ Creature ]
        ~is_legendary:true
        ~color_identity:Card.Color.all
        ~power:4
        ~toughness:4
        ()
    in
    let dummy_land name col =
      sandbox_oracle ~name ~types:[ Land ] ~effect_spec:(Basic_or_dual_land [ col ]) ()
    in
    let dummy_creature =
      sandbox_oracle
        ~name:"Sandbox Bear"
        ~mana_cost:(Card.Mana_cost.make ~generic:1 [ G ])
        ~types:[ Creature ]
        ~power:2
        ~toughness:2
        ()
    in
    let dummy_artifact =
      sandbox_oracle
        ~name:"Sandbox Relic"
        ~mana_cost:(Card.Mana_cost.make ~generic:1 [])
        ~types:[ Artifact ]
        ()
    in
    let dummy_enchantment =
      sandbox_oracle
        ~name:"Sandbox Leyline"
        ~mana_cost:(Card.Mana_cost.make ~generic:1 [ W ])
        ~types:[ Enchantment ]
        ()
    in
    let dummy_instant =
      sandbox_oracle
        ~name:"Sandbox Cantrip"
        ~mana_cost:(Card.Mana_cost.make [ U ])
        ~types:[ Instant ]
        ~effect_spec:(Draw_cards 1)
        ()
    in
    let mainboard =
      [ dummy_land "Plains" W
      ; dummy_land "Island" U
      ; dummy_land "Swamp" B
      ; dummy_land "Mountain" R
      ; dummy_land "Forest" G
      ; dummy_land "Plains" W
      ; dummy_land "Island" U
      ; dummy_land "Swamp" B
      ; dummy_land "Mountain" R
      ; dummy_land "Forest" G
      ; dummy_creature
      ; dummy_creature
      ; dummy_artifact
      ; dummy_enchantment
      ; dummy_instant
      ]
    in
    let deck : Deck.t =
      { name = "Sandbox"; commander; mainboard; primer = "Sandbox smoke-test deck" }
    in
    let extra_defs = String.Map.singleton oracle.name def in
    match
      create
        ~game_id:(Ids.Game_id.of_int 999999)
        ~seed:1
        ~max_turns:2
        ~enable_talk:false
        ~extra_defs
        ~decks:[ Seat_0, deck; Seat_1, deck ]
        ()
    with
    | Error err -> Error [ sprintf "Stage 2 sandbox engine create failed: %s" err ]
    | Ok engine ->
      set_check_invariants engine true;
      Inspect.set_phase engine ~active:Seat_0 Precombat_main;
      (* Seed battlefield & graveyards for both seats so targets and triggers exist *)
      List.iter [ Seat.Seat_0; Seat.Seat_1 ] ~f:(fun owner ->
        ignore (Inspect.put_on_battlefield engine ~owner dummy_creature : Cr_object.t);
        ignore (Inspect.put_on_battlefield engine ~owner dummy_artifact : Cr_object.t);
        ignore (Inspect.put_on_battlefield engine ~owner dummy_enchantment : Cr_object.t);
        ignore
          (Inspect.put_on_battlefield engine ~owner (dummy_land "Plains" W) : Cr_object.t);
        ignore (Inspect.put_in_graveyard engine ~owner dummy_creature : Cr_object.t);
        ignore (Inspect.put_in_graveyard engine ~owner dummy_artifact : Cr_object.t);
        ignore (Inspect.put_in_graveyard engine ~owner dummy_enchantment : Cr_object.t);
        ignore (Inspect.put_in_graveyard engine ~owner dummy_instant : Cr_object.t));
      List.iter
        [ Mana_symbol.Color W; Color U; Color B; Color R; Color G; Colorless ]
        ~f:(fun sym -> Inspect.add_mana engine Seat_0 sym 10);
      let card_obj = Inspect.put_in_hand engine ~owner:Seat_0 oracle in
      let card_id = card_obj.id in
      let card_played = ref false in
      let card_activations = ref 0 in
      let max_steps = 40 in
      let step_loop () =
        let rec loop step =
          if step >= max_steps || Option.is_some (Inspect.outcome engine)
          then ()
          else (
            match advance engine with
            | Finished _ -> ()
            | Needs_talk _ -> ()
            | Needs_decision { seat; prompt; _ } ->
              let action =
                match prompt with
                | Priority legal_choices ->
                  let matching_idx =
                    if Seat.equal seat Seat_0
                    then
                      List.find_mapi legal_choices ~f:(fun idx ch ->
                        match ch with
                        | Play_land { card_id = cid; _ }
                          when Ids.Card_instance_id.equal cid card_id
                               && not !card_played ->
                          card_played := true;
                          Some idx
                        | Cast_spell { card_id = cid; card_name; _ }
                          when Ids.Card_instance_id.equal cid card_id ->
                          if String.is_prefix card_name ~prefix:"Activate:"
                          then
                            if !card_activations < 2
                            then (
                              incr card_activations;
                              Some idx)
                            else None
                          else if not !card_played
                          then (
                            card_played := true;
                            Some idx)
                          else None
                        | _ -> None)
                    else None
                  in
                  (match matching_idx with
                   | Some idx ->
                     Action.Choose_legal_index { index = idx; mana_constraint = None }
                   | None -> Action.Pass { standing_yield = None })
                | Choose_options { min_choices; _ } ->
                  Action.Choose_option_indices (List.init min_choices ~f:Fn.id)
                | Declare_attackers _ -> Action.Declare_attackers []
                | Declare_blockers _ -> Action.Declare_blockers []
              in
              (match apply_action engine seat action with
               | Ok () -> loop (step + 1)
               | Error err -> failwithf "Stage 2 apply_action failed: %s" err ()))
        in
        loop 0
      in
      step_loop ();
      (* Ensure permanent cards are also evaluated on battlefield if e.g. uncastable *)
      if Card.Oracle_card.is_permanent oracle
         && not (Zone.equal card_obj.zone Battlefield)
      then (
        let bf_obj = Inspect.put_on_battlefield engine ~owner:Seat_0 oracle in
        ignore (Inspect.evaluated_object engine bf_obj.id : Evaluated_characteristics.t option);
        ignore (Inspect.open_mana_sources engine Seat_0 : int);
        Inspect.run_sbas_and_flush_triggers engine;
        Inspect.resolve_all_stack engine)
      else (
        ignore
          (Inspect.evaluated_battlefield engine
           : Evaluated_characteristics.t Ids.Card_instance_id.Map.t);
        ignore (Inspect.open_mana_sources engine Seat_0 : int);
        Inspect.run_sbas_and_flush_triggers engine;
        Inspect.resolve_all_stack engine);
      invariant engine;
      Inspect.check_hidden_info_invariant engine;
      Ok ()
  with
  | exn -> Error [ sprintf "Stage 2 engine smoke-test raised: %s" (Exn.to_string exn) ]
;;

let validate_card_def ~(oracle : Card.Oracle_card.t) (def : Dsl.Card_def.t)
  : (Dsl.Card_def.t * string list, string list) Result.t
  =
  match Cr_card_validator.lint_card_def ~oracle def with
  | Error _ as errs -> errs
  | Ok (sanitized_def, warnings) ->
    (match smoke_test_card_def ~oracle sanitized_def with
     | Ok () -> Ok (sanitized_def, warnings)
     | Error stage2_errs -> Error stage2_errs)
;;

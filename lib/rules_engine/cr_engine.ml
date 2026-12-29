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

(* A self-sacrificing mana source alone need not stop every empty
   priority window. Preserve main-phase use, responses, blocks and the
   player's explicit hold-priority override. *)
let only_idle_mana t seat actions =
  List.is_empty t.stack
  && not (Seat.equal seat t.active_seat && Phase.is_main t.phase)
  && not (Phase.equal t.phase Declare_blockers && not (List.is_empty t.combat.blocks))
  && List.for_all actions ~f:(function
    | Int_pass -> true
    | Int_activate_ability { ability; kind = (Printed _ | Granted); _ } ->
      Option.is_some (Dsl.Activated_ability_def.sacrifice_mana ability)
    | Int_activate_ability { kind = (Cycling | Channel | Turn_face_up); _ }
    | Int_play_land _ | Int_exile_from_hand _ | Int_cast_spell _ -> false)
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
      | Triggered { eff = Core (Up_to_one_target { labels = Some labels; _ }); _ } -> `Alternatives labels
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
          let shown_id = projected_id t ~viewer:(Some seat) id in
          sprintf "%s (#%d)" (Cr_object.name (obj_exn t id)) (Ids.Card_instance_id.to_int shown_id)
        | Stack_item id -> sprintf "Stack #%d" (Ids.Stack_item_id.to_int id)
      in
      let header, min_choices, options =
        match mode with
        | `Alternatives (header, chosen, declined) ->
          ( header
          , 1
          , List.map candidates ~f:(fun c -> chosen ^ " — " ^ describe c) @ [ declined ] )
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
             (match Cr_engine_loop.observe t with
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
                zone_step t Draw_step);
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
                      { eligible_attackers =
                          List.map eligible ~f:(projected_id t ~viewer:(Some t.active_seat))
                      ; legal_defenders = defenders
                      }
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
                 let incoming_evs = List.filter_map incoming ~f:(fun id -> Option.map (Map.find eval id) ~f:(fun ev -> id,ev)) in
                 let eligible_blockers =
                   List.filter_map t.battlefield ~f:(fun id ->
                     match find_obj t id, Map.find eval id with
                     | Some blk, Some bev
                       when Seat.equal bev.controller def_seat
                            && List.exists incoming_evs ~f:(fun (attacker,aev) ->
                                 can_block t ~attacker ~blocker:blk ~blocker_ev:bev ~attacker_ev:aev) -> Some id
                     | _ -> None)
                 in
                 t.combat.defenders_to_block <- rest;
                 if List.is_empty eligible_blockers || not (player t def_seat).alive
                 then advance_inner t
                 else (
                   let prompt =
                     Action.Prompt_kind.Declare_blockers
                       { incoming_attackers =
                           List.map incoming ~f:(projected_id t ~viewer:(Some def_seat))
                       ; eligible_blockers =
                           List.map
                             eligible_blockers
                             ~f:(projected_id t ~viewer:(Some def_seat))
                       }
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
      else if only_idle_mana t seat internals
      then Some "only_sacrifice_mana"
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
     resolution. Opening decisions are initialized once for the full opening
     round: declarations follow turn order, while simultaneous bottom selections
     allow each eligible seat with an [opening_prompt] to act independently of
     how often a sequential driver calls [advance]. *)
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
    not (Set.is_empty o.goaded_by) || has_static t ev (Combat_requirement `Attack)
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

(* CR 509.1b–c. A blocker required to block and an attacker required to
   be blocked each contribute one requirement, independently of how many
   creatures block the latter. Multiple assignments may tie for the best
   score. Only the timeout fallback needs a concrete witness. *)
let block_score t eval blocks =
  let required rule id =
    Option.exists (Map.find eval id) ~f:(fun ev ->
      has_static t ev (Combat_requirement rule)
      || (Poly.equal rule `Be_blocked
          && Evaluated_characteristics.has_grant ev Must_be_blocked))
  in
  let attackers =
    List.map blocks ~f:(fun (b : Action.Block_assignment.t) -> b.attacker)
    |> Ids.Card_instance_id.Set.of_list
  in
  Set.count attackers ~f:(required `Be_blocked)
  + List.count blocks ~f:(fun b -> required `Block b.blocker)
;;

let block_requirements t ~incoming_attackers ~eligible_blockers =
  let eval = evaluate_battlefield t in
  let module E = Evaluated_characteristics in
  let ev id = Map.find_exn eval id in
  let needs_block id =
    has_static t (ev id) (Combat_requirement `Be_blocked)
    || Evaluated_characteristics.has_grant (ev id) Must_be_blocked
  in
  let must_block id = has_static t (ev id) (Combat_requirement `Block) in
  let required, optional = List.partition_tf eligible_blockers ~f:must_block in
  let blockers = required @ optional in
  if List.is_empty blockers
     || (List.is_empty required && not (List.exists incoming_attackers ~f:needs_block))
  then 0, []
  else (
    (* Flying, horsemanship, protection and power limits need not give nested sets of
       blockers. Use the same edges as declaration legality. *)
    let compatible attacker =
      List.filter blockers ~f:(fun blocker ->
        can_block
          t
          ~attacker
          ~blocker:(obj_exn t blocker)
          ~blocker_ev:(ev blocker)
          ~attacker_ev:(ev attacker))
    in
    let edges =
      Ids.Card_instance_id.Map.of_alist_exn
        (List.map incoming_attackers ~f:(fun id -> id, compatible id))
    in
    let options id = Map.find_exn edges id in
    let menace, singles =
      List.partition_tf incoming_attackers ~f:(fun id -> E.has_keyword (ev id) Menace)
    in
    (* Augmenting paths preserve every slot already filled. An enabled menace attacker has
       two slots, a required ordinary one has one. Other compulsory blockers can join an
       enabled block for free. *)
    let add assignment attacker =
      let seen = Ids.Card_instance_id.Hash_set.create () in
      let rec place id =
        List.find_map (options id) ~f:(fun blocker ->
          if Hash_set.mem seen blocker
          then None
          else (
            Hash_set.add seen blocker;
            let moved =
              match Map.find assignment blocker with
              | None -> Some assignment
              | Some prior -> place prior
            in
            Option.map moved ~f:(Map.set ~key:blocker ~data:id)))
      in
      place attacker
    in
    let solution enabled assignment =
      let assignment =
        List.fold singles ~init:assignment ~f:(fun m id ->
          if needs_block id then Option.value (add m id) ~default:m else m)
      in
      let assignment =
        List.fold required ~init:assignment ~f:(fun m blocker ->
          if Map.mem m blocker
          then m
          else (
            match
              List.find (singles @ enabled) ~f:(fun id ->
                List.mem (options id) blocker ~equal:Ids.Card_instance_id.equal)
            with
            | None -> m
            | Some attacker -> Map.set m ~key:blocker ~data:attacker))
      in
      let blocks =
        Map.to_alist assignment
        |> List.map ~f:(fun (blocker, attacker) ->
          { Action.Block_assignment.blocker; attacker })
      in
      block_score t eval blocks, blocks
    in
    let compare a b =
      match Bool.compare (needs_block a) (needs_block b) with
      | 0 -> List.compare Ids.Card_instance_id.compare (options a) (options b)
      | c -> c
    in
    (* Identical attackers are interchangeable. Explore counts per compatibility class,
       not permutations of creatures or tokens. *)
    let groups =
      List.filter menace ~f:(fun id ->
        List.length (options id) >= 2
        && (needs_block id || List.exists (options id) ~f:must_block))
      |> List.stable_sort ~compare
      |> List.group ~break:(fun a b -> compare a b <> 0)
    in
    let better ((n, blocks) as a) ((m, other) as b) =
      if n > m || (n = m && List.length blocks <= List.length other) then a else b
    in
    let rec search enabled assignment = function
      | [] -> solution enabled assignment
      | group :: groups ->
        let rec prefix enabled assignment group =
          let best = search enabled assignment groups in
          match group with
          | [] -> best
          | id :: rest ->
            (match Option.bind (add assignment id) ~f:(fun m -> add m id) with
             | None -> best
             | Some m ->
               let rest = if needs_block id then rest else [] in
               better best (prefix (id :: enabled) m rest))
        in
        prefix enabled assignment group
    in
    search [] Ids.Card_instance_id.Map.empty groups)
;;

let fallback_action t (prompt : Action.Prompt_kind.t) : Action.t =
  match prompt with
  | Priority _ -> Pass { standing_yield = None }
  | Declare_attackers { eligible_attackers; legal_defenders } ->
    let viewer =
      match t.pending_prompt with
      | Some (seat, Declare_attackers _) -> Some seat
      | _ -> Some t.active_seat
    in
    let physical_eligible = List.map eligible_attackers ~f:(resolve_any_public_id t) in
    let raw_attacks =
      mandatory_attacks t ~eligible_attackers:physical_eligible ~legal_defenders
    in
    Declare_attackers
      (List.map raw_attacks ~f:(fun (a : Action.Attack_assignment.t) ->
         { a with attacker = projected_id t ~viewer a.attacker }))
  | Declare_blockers { incoming_attackers; eligible_blockers } ->
    let viewer =
      match t.pending_prompt with
      | Some (seat, Declare_blockers _) -> Some seat
      | _ -> None
    in
    let physical_incoming = List.map incoming_attackers ~f:(resolve_any_public_id t) in
    let physical_eligible = List.map eligible_blockers ~f:(resolve_any_public_id t) in
    let raw_blocks =
      snd
        (block_requirements
           t
           ~incoming_attackers:physical_incoming
           ~eligible_blockers:physical_eligible)
    in
    Declare_blockers
      (List.map raw_blocks ~f:(fun (b : Action.Block_assignment.t) ->
         { Action.Block_assignment.blocker = projected_id t ~viewer b.blocker
         ; attacker = projected_id t ~viewer b.attacker
         }))
  | Choose_options { min_choices; max_choices; options; _ } ->
    let suggested = Action.Prompt_kind.suggested_options ~min_choices ~max_choices options in
    Choose_option_indices
      (Option.value suggested ~default:(List.init (Int.min min_choices (List.length options)) ~f:Fn.id))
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
    | None, _ -> Error "No opening decision for this seat"
    | Some (Keep_or_mull { mulligans_taken; _ }), Choose_option_indices [ 0 ] ->
      keep ~bottomed:(Opening.bottom_count ~free_first:op.free_first mulligans_taken);
      Ok ()
    | ( Some (Keep_or_mull { can_mulligan; mulligans_taken; next_mulligan_free; _ })
      , Choose_option_indices [ 1 ] ) ->
      if not can_mulligan
      then Error "Cannot mulligan further"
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
      Error "Invalid option indices for Choose_options"
    | Some _, _ -> Error "Action variant does not match pending prompt kind"
  in
  Result.map result ~f:(fun () ->
    if not (Opening.is_kept op seat)
    then (
      t.decisions_requested <- t.decisions_requested + 1;
      t.tier_2_decisions <- t.tier_2_decisions + 1);
    refresh_opening_prompt t op;
    if Option.is_none t.opening then zone_step t (Opening_actions t.seats))
;;

(* Each handler sees an empty work list. Its inner steps precede the
   saved outer tail, even if it asks another question before returning. *)
let rec resume_steps t outer =
  let steps = t.pending_steps @ outer in
  match t.pending_continuation, steps with
  | Some _, _ | None, [] -> t.pending_steps <- steps
  | None, step :: rest ->
    t.pending_steps <- [];
    (match step with
     | Zone_step step -> zone_step t step
     | Stack_step step -> stack_step t step
     | Effect_step (ctx, step) -> effect_step t ctx step
     | Finish_cleanup -> finish_cleanup t
     | Finish_resolution summary -> finish_resolution t summary);
    resume_steps t rest
;;

let resume_decision t seat decision indices =
  match decision with
  | Zone_choice choice ->
    resume_zone_choice t seat choice indices;
    Ok ()
  | Combat_choice choice ->
    resume_combat_choice t seat choice indices;
    Ok ()
  | Stack_choice choice -> resume_stack_choice t seat choice indices
  | Effect_choice (ctx, choice) -> resume_effect_choice t seat ctx choice indices
;;

let answer_choice t seat indices =
  let continuation = t.pending_continuation in
  let outer = t.pending_steps in
  t.pending_prompt <- None;
  t.pending_continuation <- None;
  t.pending_steps <- [];
  let result =
    match continuation with
    | Some (Await_choice { decision; _ }) -> resume_decision t seat decision indices
    | Some (Trigger_payment_prompt { item; payer; event_subject; mana; if_paid }) ->
      let label =
        match item.kind with
        | Triggered tr -> tr.label
        | Spell _ | Activated _ -> assert false
      in
      let pay_index =
        match if_paid with
        | `Prevent -> 1
        | `Resolve -> 0
      in
      let paid = List.mem indices pay_index ~equal:Int.equal in
      let payment =
        if not paid
        then Ok ()
        else (
          match solve_mana_cost t payer mana with
          | None -> Error "Cannot pay the chosen trigger cost"
          | Some plan ->
            execute_payment_plan t payer plan;
            Ok ())
      in
      Result.map payment ~f:(fun () ->
        start_resolution t item;
        let summary =
          match if_paid, paid with
          | `Prevent, true ->
            sprintf "%s paid tax to prevent %s" (Seat.to_string payer) label
          | `Resolve, false -> sprintf "%s declined" label
          | `Prevent, false | `Resolve, true -> resolve_trigger t item event_subject
        in
        finish_resolution t summary)
    | Some (Choose_x { action; x_options }) ->
      (match indices with
       | [ i ] -> finish_x_action t ~seat action (Some (List.nth_exn x_options i))
       | _ -> Error "Choose exactly one value for X")
    | Some (Choose_trigger_target { stack_id; candidates }) ->
      let chosen_target = Option.bind (List.hd indices) ~f:(List.nth candidates) in
      t.stack
      <- List.map t.stack ~f:(fun item ->
           if Ids.Stack_item_id.equal item.stack_id stack_id
           then (
             check_ward_trigger t ~caster:item.controller ~target:chosen_target ~stack_id;
             retarget t item chosen_target)
           else item);
      Ok ()
    | Some (Choose_activation_payment { plan; candidates }) ->
      let payment = select candidates indices in
      let obj = obj_exn t plan.obj_id in
      if activation_payment_valid t seat obj plan.ability payment
      then finish_activate_ability t ~seat ~plan ~payment
      else Error "The chosen activation payment is no longer available"
    | None -> Error "No choice is pending"
  in
  Result.map result ~f:(fun () ->
    resume_steps t outer;
    run_sbas_and_flush t)
;;

let apply_action_inner t seat (action : Action.t) =
  match t.pending_prompt with
  | None -> Error "No pending decision expected by engine"
  | Some (expected_seat, prompt) ->
    if not (Seat.equal seat expected_seat)
    then
      Error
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
           Error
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
         | Some (Int_play_land { obj_id; from_zone = _; back_land }) ->
           (match find_obj t obj_id with
            | None -> Error "Land object no longer exists"
            | Some obj ->
              (player t seat).standing_yield <- None;
              t.pending_prompt <- None;
              t.pending_internal_choices <- [];
              enter_battlefield_object t obj ~controller:seat ?back_land ();
              (* CR 305.1, 614.12a. The special action finishes only after
                 the land's entry choices, before SBAs or trigger targets. *)
              zone_step t (Land_played (seat, obj_id));
              run_sbas_and_flush t;
              Ok ())
         | Some (Int_exile_from_hand { obj_id; action; cost }) ->
           let leave_open =
             Option.value_map mana_constraint ~default:[] ~f:(fun m -> m.leave_open)
           in
           let open Result.Let_syntax in
           let%map payment =
             Result.of_option
               (solve_mana_cost t seat cost ~leave_open)
               ~error:
                 "Cannot pay for the special action with the requested mana left open"
           in
           let obj = obj_exn t obj_id in
           (player t seat).standing_yield <- None;
           t.pending_prompt <- None;
           t.pending_internal_choices <- [];
           t.consecutive_passes <- 0;
           execute_payment_plan t seat payment;
           let destination = move_object_to_zone t obj ~to_zone:Exile () in
           if Zone.equal destination Exile
           then (
             match action with
             | `Suspend time ->
               add_counters t [ obj ] (Generic "time") time;
               ignore
                 (emit
                    t
                    (Card_suspended
                       { seat; card_name = Cr_object.physical_name obj; time })
                  : Ids.Event_seq.t)
             | `Foretell cost ->
               obj.face_down <- true;
               obj.visibility <- Only [ seat ];
               assign_foretell_public_id t obj;
               ignore (emit t (Card_foretold { seat }) : Ids.Event_seq.t);
               grant_card
                 ~mode:(Foretold cost)
                 t
                 ~player:seat
                 ~lands:false
                 ~zone:Exile
                 obj
                 ~duration:Starting_next_turn
                 ~free_cast:false
                 ~stack_exit:Normal);
           run_sbas_and_flush t
         | Some (Int_cast_spell plan) ->
           let leave_open =
             Option.value_map mana_constraint ~default:[] ~f:(fun m -> m.leave_open)
           in
           start_x_action t ~seat (Cast (plan, leave_open))
         | Some (Int_activate_ability ({ kind = Turn_face_up; _ } as plan)) ->
           let leave_open =
             if t.legacy_pre_track_b_rules
             then []
             else Option.value_map mana_constraint ~default:[] ~f:(fun m -> m.leave_open)
           in
           start_x_action t ~seat (Activate (plan, leave_open))
         | Some (Int_activate_ability plan) -> start_x_action t ~seat (Activate (plan, [])))
      | Declare_attackers { eligible_attackers; legal_defenders }, Declare_attackers attacks ->
        (* CR 734.1. Reject the same invalid declaration on every retry.
           A driver can separately request and submit [fallback_action]. *)
        let eval = evaluate_battlefield t in
        let viewer = Some seat in
        let resolve_id id = resolve_viewer_card_id t ~viewer id in
        let resolved_eligible =
          List.map eligible_attackers ~f:(fun id ->
            match resolve_id id with
            | Ok phys -> phys
            | Error _ -> resolve_any_public_id t id)
        in
        let seen = Ids.Card_instance_id.Hash_set.create () in
        let resolved_attacks = ref [] in
        let invalid =
          List.find_map attacks ~f:(fun { attacker; defender } ->
            if Hash_set.mem seen attacker
            then Some "Duplicate attacker declared"
            else if not (List.mem eligible_attackers attacker ~equal:Ids.Card_instance_id.equal)
            then Some "Declared attacker is not eligible"
            else if not (List.mem legal_defenders defender ~equal:Seat.equal)
            then Some "Declared defender is not an alive opponent"
            else (
              match resolve_id attacker with
              | Error _ -> Some "Declared attacker is not eligible"
              | Ok phys_attacker ->
                (match Map.find eval phys_attacker with
                 | Some ev when List.mem ev.cant_attack_seats defender ~equal:Seat.equal ->
                   Some "Creature cannot attack that player (vow counter)"
                 | _ ->
                   Hash_set.add seen attacker;
                   resolved_attacks
                   := { Action.Attack_assignment.attacker = phys_attacker; defender }
                      :: !resolved_attacks;
                   None)))
        in
        let resolved_attacks = List.rev !resolved_attacks in
        let requirements =
          Ids.Card_instance_id.Map.of_alist_exn
            (List.map resolved_eligible ~f:(fun id ->
               id, attack_requirements t ~eval ~legal_defenders id))
        in
        let attack_error =
          match invalid with
          | Some _ -> invalid
          | None ->
            List.find_map resolved_eligible ~f:(fun aid ->
              let o = obj_exn t aid in
              let ev = Map.find_exn eval aid in
              let free, best = Map.find_exn requirements aid in
              if List.is_empty free then None else
                match List.find resolved_attacks ~f:(fun a -> Ids.Card_instance_id.equal a.attacker aid) with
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
           Error err
         | None ->
           choose_attack_targets t seat ~eval ~requirements resolved_attacks)
      | Declare_blockers { incoming_attackers; eligible_blockers }, Declare_blockers blocks ->
        let eval = evaluate_battlefield t in
        let viewer = Some seat in
        let resolve_id id = resolve_viewer_card_id t ~viewer id in
        let resolved_incoming =
          List.map incoming_attackers ~f:(fun id ->
            match resolve_id id with
            | Ok phys -> phys
            | Error _ -> resolve_any_public_id t id)
        in
        let resolved_eligible_blockers =
          List.map eligible_blockers ~f:(fun id ->
            match resolve_id id with
            | Ok phys -> phys
            | Error _ -> resolve_any_public_id t id)
        in
        let seen = Ids.Card_instance_id.Hash_set.create () in
        let resolved_blocks = ref [] in
        let invalid =
          List.find_map blocks ~f:(fun { blocker; attacker } ->
            if Hash_set.mem seen blocker
            then Some "Duplicate blocker declared"
            else if not (List.mem eligible_blockers blocker ~equal:Ids.Card_instance_id.equal)
            then Some "Declared blocker is not eligible"
            else if not (List.mem incoming_attackers attacker ~equal:Ids.Card_instance_id.equal)
            then Some "Blocked attacker is not attacking this seat"
            else (
              match resolve_id blocker, resolve_id attacker with
              | Error _, _ -> Some "Declared blocker is not eligible"
              | _, Error _ -> Some "Blocked attacker is not attacking this seat"
              | Ok phys_blocker, Ok phys_attacker ->
                (match
                   ( find_obj t phys_blocker
                   , Map.find eval phys_blocker
                   , Map.find eval phys_attacker )
                 with
                 | Some blk, Some bev, Some aev
                   when can_block
                          t
                          ~attacker:phys_attacker
                          ~blocker:blk
                          ~blocker_ev:bev
                          ~attacker_ev:aev ->
                   Hash_set.add seen blocker;
                   resolved_blocks
                   := { Action.Block_assignment.blocker = phys_blocker
                      ; attacker = phys_attacker
                      }
                      :: !resolved_blocks;
                   None
                 | _ -> Some "Illegal block (Flying / Reach / Unblockable / Cant_block)")))
        in
        let resolved_blocks = List.rev !resolved_blocks in
        let invalid =
          match invalid with
          | Some _ -> invalid
          | None ->
            let required, _ =
              block_requirements
                t
                ~incoming_attackers:resolved_incoming
                ~eligible_blockers:resolved_eligible_blockers
            in
            Option.some_if
              (block_score t eval resolved_blocks < required)
              "The declaration must satisfy as many blocking requirements as possible"
        in
        (* Menace check (CR 702.111b): attacker with Menace cannot be blocked by exactly 1 creature *)
        let menace_err =
          if Option.is_some invalid
          then invalid
          else
            List.find_map resolved_incoming ~f:(fun aid ->
              match Map.find eval aid with
              | Some aev when Evaluated_characteristics.has_keyword aev Menace ->
                let n_blk =
                  List.count resolved_blocks ~f:(fun b ->
                    Ids.Card_instance_id.equal b.attacker aid)
                in
                if n_blk = 1
                then Some "Menace creature must be blocked by two or more creatures"
                else None
              | _ -> None)
        in
        (match menace_err with
         | Some err -> Error err
         | None ->
           t.pending_prompt <- None;
           t.combat.blocks <- resolved_blocks @ t.combat.blocks;
           fire_blocks t resolved_blocks;
           List.iter resolved_blocks ~f:(fun b ->
             t.combat.blocking_creatures <- Set.add t.combat.blocking_creatures b.blocker;
             t.combat.blocked_attackers <- Set.add t.combat.blocked_attackers b.attacker);
           ignore
             (emit t (Blockers_declared { defender_seat = seat; blocks = resolved_blocks })
              : Ids.Event_seq.t);
           Ok ())
      | Choose_options { min_choices; max_choices; options; _ }, Choose_option_indices indices ->
        if not
             (valid_option_indices
                ~min_choices
                ~max_choices
                ~option_count:(List.length options)
                indices)
        then Error "Invalid option indices for Choose_options"
        else answer_choice t seat indices
      | _ -> Error "Action variant does not match pending prompt kind")
;;

(* CR 701.20a. Keep a public reveal visible through the next decision.
   Re-reading the decision or rejecting an input does not end that display.
   A card that moved in the meantime is a different object (CR 400.7). *)
let clear_temporary_reveals t =
  List.iter t.temporary_reveals ~f:(fun (id, stamp, prior) ->
    let card = obj_exn t id in
    if (Zone.equal card.zone Hand || Zone.equal card.zone Library)
       && Timestamp.equal stamp card.timestamp
    then card.visibility <- prior);
  t.temporary_reveals <- []
;;

let apply_live_action t seat action =
  let before = checkpoint t in
  let prompt = t.pending_prompt in
  let priority_choices = t.pending_internal_choices in
  let prev_reveals = t.temporary_reveals in
  clear_temporary_reveals t;
  let result =
    match t.opening with
    | Some op -> apply_opening_action t op seat action
    | None -> apply_action_inner t seat action
  in
  (match result with
   | Error reason ->
     rollback t before;
     record_rejection t seat reason;
     (* Invariant checking can populate the evaluation cache. Check a shallow
        copy so even a cold cache stays identical after a rejected action. *)
     if t.check_invariants then invariant { t with eval_cache = t.eval_cache }
   | Ok () ->
     (* CR 601.2a: If a temporarily revealed library card (e.g. Jadzi's [Reveal_top])
        was just accepted for casting and suspended at a nested [Choose_x] or
        [Sacrifice_for_cost] decision while still in the library, carry its public
        reveal provenance forward until the spell leaves the library (Review #12 P1 #5). *)
     (match t.pending_continuation with
      | Some (Choose_x { action = Cast (plan, _); _ })
      | Some (Await_choice { decision = Stack_choice (Sacrifice_for_cost (plan, _, _)); _ })
        ->
        (match find_obj t plan.obj_id with
         | Some card
           when Zone.equal card.zone Library
                && List.exists prev_reveals ~f:(fun (rid, stamp, _) ->
                  Ids.Card_instance_id.equal rid plan.obj_id
                  && Timestamp.equal stamp card.timestamp) ->
           reveal_for_decision t plan.obj_id
         | _ -> ())
      | _ -> ());
     t.prompt_reported <- false;
     (* CR 733.3–4. Voluntary decisions interrupt a mandatory sequence. Both forms of
        passing and rejected inputs preserve its history. *)
     (match prompt, action with
      | Some (_, Choose_options { min_choices; options; _ }), Choose_option_indices _
        when min_choices = 0 || List.length options > 1 -> t.loop_history <- Loop.empty
      | _, Choose_legal_index { index; _ } ->
        (match List.nth priority_choices index with
         | None | Some Int_pass -> ()
         | Some _ -> t.loop_history <- Loop.empty)
      | _ -> ());
     if t.check_invariants then invariant t);
  result
;;

let apply_action t seat action =
  (* A finished journal is sealed. A late client request cannot append even an audit event
     after Game_ended (CR 104.2a). *)
  match t.outcome with
  | Some _ -> Error "The game has ended"
  | None -> apply_live_action t seat action
;;

(* ========================================================================= *)
(* Public Facade Re-exports *)
(* ========================================================================= *)

let create = Cr_engine_view.create
let game_id = Cr_engine_state.game_id
let deck_name = Cr_engine_state.deck_name
let deck_primer = Cr_engine_state.deck_primer
let record_speech = Cr_engine_view.record_speech
let record_audit_event = Cr_engine_view.record_audit_event
let reveal_card_to_seat = Cr_engine_view.reveal_card_to_seat
let project_for_seat = Cr_engine_view.project_for_seat
let determinize_for_seat = Cr_engine_view.determinize_for_seat
let events = Cr_engine_view.events
let events_since = Cr_engine_view.events_since
let stats = Cr_engine_view.stats
let invariant = Cr_engine_view.invariant
let set_check_invariants = Cr_engine_view.set_check_invariants

module Inspect = struct
  include Cr_engine_view.Inspect

  let probe_action_legal t seat action =
    match t.outcome with
    | Some _ -> false
    | None ->
      let before = checkpoint t in
      Exn.protect
        ~f:(fun () ->
          clear_temporary_reveals t;
          let result =
            match t.opening with
            | Some op -> apply_opening_action t op seat action
            | None -> apply_action_inner t seat action
          in
          match result with
          | Ok () ->
            if t.check_invariants then invariant { t with eval_cache = t.eval_cache };
            true
          | Error _ -> false)
        ~finally:(fun () -> rollback t before)
  ;;

  let can_afford_attack_tax t ~attacker (assignments : Action.Attack_assignment.t list) =
    if List.is_empty assignments
    then true
    else (
      let eval = evaluate_battlefield t in
      let assignments =
        List.map assignments ~f:(fun a ->
          { a with attacker = resolve_any_public_id t a.attacker })
      in
      let taps =
        List.fold
          assignments
          ~init:Ids.Card_instance_id.Set.empty
          ~f:(fun acc a ->
            match Map.find eval a.attacker with
            | Some ev when not (Evaluated_characteristics.has_keyword ev Vigilance) ->
              Set.add acc a.attacker
            | _ -> acc)
      in
      let legal_defenders =
        match t.pending_prompt with
        | Some (s, Declare_attackers { legal_defenders; _ }) when Seat.equal s attacker ->
          legal_defenders
        | _ -> List.filter (alive_seats t) ~f:(fun s -> not (Seat.equal s attacker))
      in
      let defender_prices =
        List.map (all_seats t) ~f:(fun def ->
          ( def
          , lazy
              (let player_tax = attack_tax_against t ~defender:def ~num_attackers:1 in
               match defending_planeswalkers t ~eval def with
               | [] -> player_tax, player_tax
               | _ ->
                 let walker_tax =
                   attack_tax_against_planeswalker t ~defender:def ~num_attackers:1
                 in
                 player_tax, Int.min player_tax walker_tax) ))
      in
      let total_min_tax =
        List.sum (module Int) assignments ~f:(fun a ->
          let player_tax, cheapest =
            force (List.Assoc.find_exn defender_prices a.defender ~equal:Seat.equal)
          in
          let best_goad =
            match find_obj t a.attacker, Map.find eval a.attacker with
            | Some o, Some _ when not (Set.is_empty o.goaded_by) ->
              snd (attack_requirements t ~eval ~legal_defenders a.attacker)
            | _ -> 0
          in
          if best_goad = 0 then cheapest else player_tax)
      in
      if total_min_tax <= 0
      then true
      else (
        let sources = untapped_mana_sources ~assume_tapped:taps t attacker in
        Option.is_some
          (Cr_engine_targeting.solve_mana_cost
             ~sources
             t
             attacker
             (Cr_mana_cost.make ~generic:total_min_tax []))))
  ;;

  let payment_kind t ~index =
    match List.nth t.pending_internal_choices index with
    | Some (Int_cast_spell _) -> Some `Spell
    | Some (Int_activate_ability { kind = Turn_face_up; _ }) -> Some `Special
    | Some (Int_activate_ability _) -> Some `Ability
    | Some (Int_exile_from_hand _) -> Some `Special
    | None | Some Int_pass | Some (Int_play_land _) -> None
  ;;

  let prepared_spell_name = Cr_engine_eval.prepared_spell_name
  module Validator = Cr_card_validator
end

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
    let dummy_land kind =
      sandbox_oracle ~name:(Basic_land_type.to_string kind) ~types:[ Land ]
        ~effect_spec:(Basic_or_dual_land [ Basic_land_type.color kind ]) ()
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
      let basics = List.map Basic_land_type.all ~f:dummy_land in
      basics @ basics @
      [ dummy_creature
      ; dummy_creature
      ; dummy_artifact
      ; dummy_enchantment
      ; dummy_instant
      ]
    in
    let deck : Deck.t =
      { name = "Sandbox"
      ; commander
      ; partner = None
      ; attractions = []
      ; wishboard = []
      ; mainboard
      ; primer = "Sandbox smoke-test deck"
      }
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
          (Inspect.put_on_battlefield engine ~owner (dummy_land Plains) : Cr_object.t);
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
                | Priority _ ->
                  let matching_idx =
                    if Seat.equal seat Seat_0
                    then
                      List.find_mapi engine.pending_internal_choices ~f:(fun idx -> function
                        | Int_exile_from_hand { obj_id; _ } | Int_play_land { obj_id; _ } | Int_cast_spell { obj_id; _ }
                          when Ids.Card_instance_id.equal obj_id card_id && not !card_played ->
                          card_played := true;
                          Some idx
                        | Int_activate_ability { obj_id; _ }
                          when Ids.Card_instance_id.equal obj_id card_id && !card_activations < 2 ->
                          incr card_activations;
                          Some idx
                        | Int_pass
                        | Int_exile_from_hand _
                        | Int_play_land _
                        | Int_cast_spell _
                        | Int_activate_ability _ -> None)
                    else None
                  in
                  (match matching_idx with
                   | Some idx ->
                     Action.Choose_legal_index { index = idx; mana_constraint = None }
                   | None -> Action.Pass { standing_yield = None })
                | Choose_options _ | Declare_attackers _ | Declare_blockers _ ->
                  (* Legal witnesses include mandatory combat and reserved payments. *)
                  fallback_action engine prompt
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

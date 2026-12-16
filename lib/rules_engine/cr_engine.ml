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
          (* CR 103.4–103.5c: Opening hand London Mulligan rounds before Turn 1 *)
          (match t.opening with
           | Some op ->
             (match op.queue with
              | seat :: rest ->
                op.queue <- rest;
                let seat_int = Seat.to_int seat in
                let m = op.mulls.(seat_int) in
                let hand_len = List.length (player t seat).hand in
                let can_mull = Opening.can_mulligan ~free_first:op.free_first ~hand_len m in
                let options = if can_mull then [ "Keep"; "Mulligan" ] else [ "Keep" ] in
                let prompt =
                  Action.Prompt_kind.Choose_options
                    { header = "Opening hand: keep or mulligan?"
                    ; min_choices = 1
                    ; max_choices = 1
                    ; options
                    }
                in
                t.pending_prompt <- Some (seat, prompt);
                t.pending_continuation <- Some (Opening_keep_or_mull { seat });
                t.decisions_requested <- t.decisions_requested + 1;
                t.tier_2_decisions <- t.tier_2_decisions + 1;
                Needs_decision { seat; tier = Tier_2_strategic; prompt }
              | [] ->
                if not (List.is_empty op.to_mull)
                then (
                  let mulling_seats = List.rev op.to_mull in
                  op.to_mull <- [];
                  List.iter mulling_seats ~f:(fun s ->
                    let p = player t s in
                    List.iter p.hand ~f:(fun id ->
                      let o = obj_exn t id in
                      o.zone <- Library;
                      o.visibility <- Hidden_from_all);
                    let combined = p.hand @ p.library in
                    p.hand <- [];
                    let shuffled = shuffle_ids t.rng combined in
                    let drawn, rest_lib = split_n shuffled 7 in
                    p.library <- rest_lib;
                    List.iter drawn ~f:(fun id ->
                      let o = obj_exn t id in
                      o.zone <- Hand;
                      o.visibility <- Only [ s ];
                      p.hand <- id :: p.hand;
                      ignore
                        (emit t (Card_drawn { seat = s; card_name_private = o.oracle.name })
                         : Ids.Event_seq.t)));
                  op.queue <- mulling_seats;
                  advance_inner t)
                else (
                  t.opening <- None;
                  ignore
                    (emit t (Turn_started { turn = 1; active = t.active_seat })
                     : Ids.Event_seq.t);
                  advance_inner t))
           | None ->
           (* Dequeue any pending trigger target selection before giving priority *)
          (match t.pending_target_choices with
           | (stack_id, ctrl, label, cands) :: rest_tc ->
             t.pending_target_choices <- rest_tc;
             let still_on_stack =
               List.exists t.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id stack_id)
             in
             if (not still_on_stack) || not (player t ctrl).alive
             then advance_inner t
             else (
               let describe_target = function
                 | Action.Target.Player s -> Seat.to_string s
                 | Permanent pid ->
                   (match find_obj t pid with
                    | Some o -> sprintf "%s (#%d)" (Cr_object.current_face o).name (Ids.Card_instance_id.to_int pid)
                    | None -> sprintf "Permanent #%d" (Ids.Card_instance_id.to_int pid))
                 | Stack_item sid -> sprintf "Stack #%d" (Ids.Stack_item_id.to_int sid)
               in
               let astarion = String.equal label "Astarion end step" in
               let prompt =
                 Action.Prompt_kind.Choose_options
                   { header = (if astarion then "Astarion — choose Feed or Friends" else sprintf "Choose target for %s" label)
                   ; min_choices = (if String.equal label "Loran destroy artifact/enchantment" || String.equal label "Witch of the Moors end step" then 0 else 1)
                   ; max_choices = 1
                   ; options = (if astarion then
                       List.map cands ~f:(fun c -> "Feed — " ^ describe_target c) @ [ "Friends" ]
                       else List.map cands ~f:describe_target)
                   }
               in
               t.pending_prompt <- Some (ctrl, prompt);
               t.pending_continuation <- Some (Choose_trigger_target { stack_id; candidates = cands });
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
              advance_inner t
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
                         && ((not o.summoning_sick)
                             || Evaluated_characteristics.has_keyword ev Haste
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
                t.combat.damage_stage <- In_regular_priority;
                (* CR 508.8: If no creatures are declared as attackers, skip Declare_blockers & Combat_damage *)
                t.phase <- End_combat;
                t.consecutive_passes <- 0;
                t.priority_seat <- t.active_seat;
                ignore
                  (emit t (Phase_changed { turn = t.turn; active = t.active_seat; phase = End_combat })
                   : Ids.Event_seq.t);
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
                  t.attack_rejects_on_prompt <- 0;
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
                 t.priority_seat
                 <- (if (player t t.active_seat).alive
                     then t.active_seat
                     else Option.value (next_alive_seat t t.active_seat) ~default:t.active_seat);
                 run_priority_step t)
            | Cleanup ->
              advance_phase t;
              advance_inner t
            | _ -> run_priority_step t)))))

and run_priority_step t =
  let seat = t.priority_seat in
  if not (player t seat).alive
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
     resolution. Viewing it again or retrying a rejected action is free. *)
  (match res with
   | Needs_decision { tier; _ } when not t.prompt_reported ->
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

let rec apply_action_inner t seat (action : Action.t) =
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
                 Cr_engine_zones.enter_battlefield_object t obj ~controller:seat ~aura_target:None ()
               | Some mdfc ->
                 (* Play back face as a land through full ETB pipeline (replacements + landfall triggers) *)
                 let land_oracle : Card.Oracle_card.t =
                   { obj.oracle with
                     name = mdfc.name
                   ; mana_cost = Card.Mana_cost.zero
                   ; types = [ Land ]
                   ; keywords = []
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
                 Cr_engine_zones.enter_battlefield_object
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
              let def = lookup_def t obj.oracle in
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
              if cost.x_count > 0 && not pay_with_citadel_life && x_value >= 1
              then (
                let payable_xs =
                  List.range ~start:`inclusive ~stop:`inclusive 0 x_value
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
         | Some (Int_activate_ability { obj_id; ability; target; x_value }) ->
           (match find_obj t obj_id with
            | None -> reject t seat "Ability source no longer exists"
            | Some obj ->
              let ab = ability in
              (match activation_options t seat obj ab with
               | Some (min_choices, max_choices, options) ->
                 t.pending_internal_choices <- [];
                 t.pending_prompt <- Some (seat, Choose_options
                     { header = obj.oracle.name ^ " — " ^ ab.label
                     ; min_choices; max_choices; options = List.map options ~f:fst });
                 t.pending_continuation <- Some (Choose_activation_payment
                     { obj_id; ability; target; candidates = List.map options ~f:snd });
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
                        List.range ~start:`inclusive ~stop:`inclusive 0 x_value
                        |> List.rev
                        |> List.filter ~f:(fun x -> Option.is_some (solve_activation t seat obj ab ~x))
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
              (match
                 Cr_mana.solve_payment
                   ~pool:(player t seat).mana_pool
                   ~sources:(untapped_mana_sources t seat)
                   ~life_available:(player t seat).life ~cost
                   ()
               with
               | None -> reject t seat "Cannot pay cycling cost"
               | Some plan ->
                 (player t seat).standing_yield <- None;
                 t.pending_prompt <- None;
                 t.pending_internal_choices <- [];
                 execute_payment_plan t seat plan;
                 ignore (move_object_to_zone t obj ~to_zone:Graveyard ~is_cost:true () : Zone.t);
                 let stack_id = t.next_stack_id in
                 t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
                 t.stack
                 <- { stack_id
                    ; origin_stack_id = stack_id
                    ; controller = seat
                    ; card_name = obj.oracle.name ^ " (Cycling)"
                    ; oracle_text = "Draw a card"
                    ; source_card_id = obj_id
                    ; target = None
                    ; target_rule = No_target
                    ; kind = Activated { source_id = obj_id; label = "Cycling"; eff = Draw 1; x_value = 0 }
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
                 (match
                    Cr_mana.solve_payment
                      ~pool:(player t seat).mana_pool
                      ~sources:(untapped_mana_sources t seat)
                      ~life_available:(player t seat).life ~cost:effective_ch_cost
                      ()
                  with
                  | None -> reject t seat "Cannot pay channel cost"
                  | Some plan ->
                    (player t seat).standing_yield <- None;
                    t.pending_prompt <- None;
                    t.pending_internal_choices <- [];
                    execute_payment_plan t seat plan;
                    ignore (move_object_to_zone t obj ~to_zone:Graveyard ~is_cost:true () : Zone.t);
                    let stack_id = t.next_stack_id in
                    t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
                    t.stack
                    <- { stack_id
                       ; origin_stack_id = stack_id
                       ; controller = seat
                       ; card_name = obj.oracle.name ^ " (Channel)"
                       ; oracle_text = "Channel"
                       ; source_card_id = obj_id
                       ; target
                       ; target_rule = ch_spec
                       ; kind = Activated { source_id = obj_id; label = "Channel"; eff = ch_eff; x_value = 0 }
                       }
                       :: t.stack;
                    t.consecutive_passes <- 0;
                    check_ward_trigger t ~caster:seat ~target ~stack_id;
                    run_sbas_and_flush t;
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
                (match (if Option.is_none o.goaded_by && String.equal ev.name "Khârn the Betrayer"
                            && not ev.abilities_removed then Some seat else o.goaded_by) with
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
                (match (if Option.is_none o.goaded_by && String.equal ev.name "Khârn the Betrayer"
                            && not ev.abilities_removed then Some seat else o.goaded_by) with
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
         | None when not t.combat.walker_choices_done &&
             List.exists attacks ~f:(fun a ->
               Map.existsi eval ~f:(fun ~key:id ~data:ev ->
                 let obj = obj_exn t id in
                 not obj.phased_out && Seat.equal ev.controller a.defender &&
                 (Dsl.lookup (Cr_object.current_face obj)).is_planeswalker)) ->
           t.pending_prompt <- None;
           let rec assign = function
             | [] ->
               t.combat.walker_choices_done <- true;
               t.pending_prompt <- Some (seat, prompt);
               (match apply_action_inner t seat action with
                | Ok () -> ()
                | Error _ ->
                  t.combat.walker_choices_done <- false;
                  t.combat.walker_targets <- Ids.Card_instance_id.Map.empty)
             | (a : Action.Attack_assignment.t) :: rest ->
               let walkers = List.filter t.battlefield ~f:(fun id ->
                 let obj = obj_exn t id in
                 not obj.phased_out && Seat.equal (Map.find_exn eval id).controller a.defender
                 && (Dsl.lookup (Cr_object.current_face obj)).is_planeswalker) in
               if List.is_empty walkers || Option.is_some (obj_exn t a.attacker).goaded_by
               then assign rest
               else choose_one t seat ("Attack with " ^ (Map.find_exn eval a.attacker).name)
                 (Seat.to_string a.defender :: List.map walkers ~f:(fun id -> (Map.find_exn eval id).name))
                 (fun i ->
                   if i > 0 then t.combat.walker_targets <- Map.set t.combat.walker_targets
                     ~key:a.attacker ~data:(List.nth_exn walkers (i - 1));
                   assign rest)
           in
           assign attacks;
           Ok ()
         | None ->
           (* Compute & enforce Propaganda / Ghostly Prison / Sphere of Safety attack taxes *)
           let total_attack_tax =
             List.sum (module Int) (all_seats t) ~f:(fun def_seat ->
               let n = List.count attacks ~f:(fun a -> Seat.equal a.defender def_seat && not (Map.mem t.combat.walker_targets a.attacker)) in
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
                  o.used_abilities <- "Attacked" :: o.used_abilities;
                  fire_triggers_for_event t ~event:On_self_attacks ~only_source:attacker ()
                | _ -> ());
              if List.length attacks >= 2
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
        let invalid =
          Option.first_some invalid
            (List.find_map eligible_blockers ~f:(fun id ->
               let ev = Map.find_exn eval id in
               if String.equal ev.name "Khârn the Betrayer" && not ev.abilities_removed
                  && not (Hash_set.mem seen id)
                  && List.exists incoming_attackers ~f:(fun attack ->
                       let a = Map.find_exn eval attack in
                       let legal blocker = can_block ~blocker:(obj_exn t blocker)
                         ~blocker_ev:(Map.find_exn eval blocker) ~attacker_ev:a in
                       legal id && (not (Evaluated_characteristics.has_keyword a Menace)
                         || List.count eligible_blockers ~f:legal >= 2))
               then Some "Khârn must block if able" else None))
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
          let saved_prompt = t.pending_prompt in
          let saved_cont = t.pending_continuation in
          t.pending_prompt <- None;
          t.pending_continuation <- None;
          let res =
            match saved_cont with
           | Some (Resume_choice resume) ->
             resume indices;
             run_sbas_and_flush t;
             Ok ()
           | Some (Modal_spell_cast { stack_id; modes }) ->
             let chosen = List.map (List.sort indices ~compare:Int.compare) ~f:(List.nth_exn modes) in
             let prepared = Dsl.Effect.Sequence (List.map chosen ~f:(fun (_, _, e) -> e)) in
             let is_instant = List.exists t.stack ~f:(fun item ->
               Ids.Stack_item_id.equal item.stack_id stack_id &&
               List.mem (Cr_object.current_face (obj_exn t item.source_card_id)).types Instant
                 ~equal:Card.Card_type.equal) in
             let candidates = List.concat_map chosen ~f:(fun (_, spec, _) ->
               enumerate_targets_for_spec t ~caster:seat ~is_instant spec |> List.filter_opt
               |> List.filter ~f:(function
                 | Stack_item id -> not (Ids.Stack_item_id.equal id stack_id)
                 | _ -> true)) in
             let target_rule =
               List.find_map chosen ~f:(fun (_, spec, _) ->
                 Option.some_if (not (Target_spec.equal spec No_target)) spec)
               |> Option.value ~default:Target_spec.No_target in
             let set_targets targets =
               t.stack <- List.map t.stack ~f:(fun item ->
                 match item.kind with
                 | Spell sp when Ids.Stack_item_id.equal item.stack_id stack_id ->
                   { item with target = List.hd targets; target_rule
                   ; kind = Spell { sp with prepared = Some prepared; selected = List.drop targets 1 } }
                 | _ -> item);
               List.iter targets ~f:(fun target ->
                 check_ward_trigger t ~caster:seat ~target:(Some target) ~stack_id)
             in
             (match chosen with
              | [ _, _, Target_cant_block_eot ] ->
                let ids = List.filter_map candidates ~f:(function Permanent id -> Some id | _ -> None) in
                choose_cards t seat "Choose one or two creatures" ~min:1 ~max:2 ids (fun picks ->
                  set_targets (List.map picks ~f:(fun id -> Action.Target.Permanent id)))
              | _ ->
                if List.length candidates > 1 then (
                  let describe = function
                    | Action.Target.Permanent id -> (Cr_object.current_face (obj_exn t id)).name
                    | Player s -> Seat.to_string s
                    | Stack_item sid ->
                      (List.find_exn t.stack ~f:(fun i -> Ids.Stack_item_id.equal sid i.stack_id)).card_name
                  in
                  choose_one t seat "Choose a target for the selected mode"
                    (List.map candidates ~f:describe) (fun i -> set_targets [ List.nth_exn candidates i ]))
                else set_targets candidates);
             run_sbas_and_flush t;
             Ok ()
           | Some
               (Trigger_payment_prompt
                  { stack_id
                  ; card_name
                  ; controller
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
                   ~life_available:(player t seat).life ~cost
                   ()
               with
               | Some plan ->
                 execute_payment_plan t payer plan;
                 true
               | None -> false
             in
             let deeds_ref = ref [] in
             let run_deferred_effect () =
               let prev_ctx = t.resolving_stack_context in
               t.resolving_stack_context <- Some (stack_id, controller, card_name, deeds_ref);
               Exn.protect
                 ~f:(fun () ->
                   resolve_effect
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
             let summary =
               match payment with
               | Affected_player_may_pay_to_prevent _ ->
                 (* Option 0 = Decline, Option 1 = Pay *)
                 let paid = List.mem indices 1 ~equal:Int.equal && try_pay () in
                 if paid
                 then sprintf "%s paid tax to prevent %s" (Seat.to_string payer) label
                 else run_deferred_effect ()
               | Controller_may_pay_to_resolve _ | Controller_may_pay_hybrid_to_resolve _ ->
                 (* Option 0 = Pay, Option 1 = Decline *)
                 let paid = List.mem indices 0 ~equal:Int.equal && try_pay () in
                 if paid
                 then run_deferred_effect ()
                 else sprintf "%s declined" label
             in
             ignore
               (emit
                  t
                  (Stack_resolved
                     { stack_id
                     ; card_name
                     ; controller
                     ; effect_summary = summary
                     ; deeds = List.rev !deeds_ref
                     })
                : Ids.Event_seq.t);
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
                    { item with target = chosen_target })
                  else item);
             run_sbas_and_flush t;
             Ok ()
           | Some (Opening_keep_or_mull { seat = op_seat }) ->
             (match t.opening, indices with
              | Some op, [ idx ] when Seat.equal op_seat seat ->
                let seat_int = Seat.to_int seat in
                let m = op.mulls.(seat_int) in
                let p = player t seat in
                let hand = p.hand in
                let hand_len = List.length hand in
                if idx = 0
                then (
                  let bottom_if_keep =
                    Int.min hand_len (Opening.bottom_count ~free_first:op.free_first m)
                  in
                  if bottom_if_keep = 0
                  then (
                    op.kept.(seat_int) <- true;
                    ignore
                      (emit
                         t
                         (Opening_hand_kept { seat; hand_size = hand_len; bottomed = 0 })
                       : Ids.Event_seq.t);
                    Ok ())
                  else (
                    let options = List.map hand ~f:(fun id -> (obj_exn t id).oracle.name) in
                    let bottom_prompt =
                      Action.Prompt_kind.Choose_options
                        { header = sprintf "Put %d card(s) on bottom of library" bottom_if_keep
                        ; min_choices = bottom_if_keep
                        ; max_choices = bottom_if_keep
                        ; options
                        }
                    in
                    t.pending_prompt <- Some (seat, bottom_prompt);
                    t.pending_continuation
                    <- Some (Opening_bottom { seat; hand; count = bottom_if_keep });
                    t.decisions_requested <- t.decisions_requested + 1;
                    t.tier_2_decisions <- t.tier_2_decisions + 1;
                    Ok ()))
                else if idx = 1
                then (
                  let can_mull =
                    Opening.can_mulligan ~free_first:op.free_first ~hand_len m
                  in
                  if not can_mull
                  then reject t seat "Cannot mulligan further"
                  else (
                    let next_m = m + 1 in
                    op.mulls.(seat_int) <- next_m;
                    op.to_mull <- seat :: op.to_mull;
                    let free = op.free_first && next_m = 1 in
                    ignore
                      (emit
                         t
                         (Mulligan_taken { seat; mulligans_taken = next_m; free })
                       : Ids.Event_seq.t);
                    Ok ()))
                else reject t seat "Invalid opening hand option index"
              | _ -> reject t seat "Opening mulligan state mismatch")
           | Some (Opening_bottom { seat = op_seat; hand; count }) ->
             (match t.opening with
              | Some op when Seat.equal op_seat seat ->
                let chosen_ids = List.map indices ~f:(fun idx -> List.nth_exn hand idx) in
                let chosen_set = Ids.Card_instance_id.Set.of_list chosen_ids in
                let p = player t seat in
                p.hand <- List.filter p.hand ~f:(fun id -> not (Set.mem chosen_set id));
                List.iter chosen_ids ~f:(fun id ->
                  let o = obj_exn t id in
                  o.zone <- Library;
                  o.visibility <- Hidden_from_all);
                p.library <- p.library @ chosen_ids;
                op.kept.(Seat.to_int seat) <- true;
                ignore
                  (emit
                     t
                     (Opening_hand_kept
                        { seat; hand_size = List.length p.hand; bottomed = count })
                   : Ids.Event_seq.t);
                Ok ()
              | _ -> reject t seat "Opening bottom state mismatch")
           | Some (Choose_activation_payment { obj_id; ability; target; candidates }) ->
             let payment = List.map indices ~f:(List.nth_exn candidates) in
             finish_activate_ability t ~seat ~obj:(obj_exn t obj_id) ~ability ~target ~chosen_x:0 ~payment
           | Some (Choose_search_land (ids, tapped)) ->
             Option.iter (List.nth ids (List.hd_exn indices)) ~f:(fun id ->
               let obj = obj_exn t id in
               remove_from_zone t obj;
               enter_battlefield_object t obj ~controller:seat ~aura_target:None ~force_tapped:tapped ());
             let p = player t seat in
             p.library <- shuffle_ids t.rng p.library;
             run_sbas_and_flush t;
             Ok ()
           | Some (Choose_for_players (choice, rest, ids)) ->
             let idx = List.hd_exn indices in
             (match choice with
              | Kwain_draw ->
                if idx = 0 then (
                  draw_one t seat;
                  gain_life t seat 1 ~reason:"Kwain, Itinerant Meddler")
              | Loot_discard { treasure } ->
                let obj = obj_exn t (List.nth_exn ids idx) in
                ignore (move_object_to_zone t obj ~to_zone:Graveyard () : Zone.t);
                if treasure then ignore (create_token t ~controller:seat Dsl.Token_spec.treasure : Cr_object.t)
              | Pendant_land ->
                Option.iter (List.nth ids idx) ~f:(fun id ->
                  let obj = obj_exn t id in
                  remove_from_zone t obj;
                  enter_battlefield_object t obj ~controller:seat ~aura_target:None ()));
             prompt_players t choice rest;
             run_sbas_and_flush t;
             Ok ()
           | Some (Choose_library_end id) ->
             let to_top = List.hd_exn indices = 0 in
             ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Library ~to_top () : Zone.t);
             run_sbas_and_flush t;
             Ok ()
           | Some (Choose_waker_card ids) ->
             List.iteri ids ~f:(fun i id ->
               let to_zone = if i = List.hd_exn indices then Zone.Hand else Graveyard in
               ignore (move_object_to_zone t (obj_exn t id) ~to_zone () : Zone.t));
             run_sbas_and_flush t;
             Ok ()
           | Some (Choose_library_order orders) ->
             let p = player t seat in
             let order = List.nth_exn orders (List.hd_exn indices) in
             p.library <- order @ List.drop p.library (List.length order);
             run_sbas_and_flush t;
             Ok ()
           | Some (Choose_equipment (choice, ids)) ->
             (match choice, indices with
              | Draw_optional, [ 0 ] -> draw_one t seat
              | Attach_to_soldier tid, [ i ] when i < List.length ids ->
                attach_equipment t (obj_exn t (List.nth_exn ids i)) (Some tid)
              | Put_equipment, [ i ] when i < List.length ids ->
                let obj = obj_exn t (List.nth_exn ids i) in
                remove_from_zone t obj;
                enter_battlefield_object t obj ~controller:seat ~aura_target:None ()
              | _ -> ());
             run_sbas_and_flush t;
             Ok ()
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

let apply_action t seat action =
  let had_prompt = Option.is_some t.pending_prompt in
  let res = apply_action_inner t seat action in
  if Result.is_ok res then t.prompt_reported <- false;
  if t.check_invariants
  then (
    invariant t;
    match res with
    | Ok () -> ()
    | Error _ -> if had_prompt then assert (Option.is_some t.pending_prompt));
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

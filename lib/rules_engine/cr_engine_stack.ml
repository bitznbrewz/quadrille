open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state
open Cr_engine_eval
open Cr_engine_zones
open Cr_engine_targeting
open Cr_engine_effects
module Dsl = Cr_card_dsl

(* ========================================================================= *)
(* Stack Resolution & Exquisite Blood + Sanguine Bond Loop Detection *)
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
      (* After 2 full uninterrupted stack resolution cycles, shortcut the guaranteed
         lethal loop *)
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
              (* Remove only redundant self-looping Exquisite Blood / Sanguine Bond
                 triggers from [controller]; leave all unrelated triggers intact! *)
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

let resolve_top_of_stack t =
  match t.stack with
  | [] -> ()
  | item :: rest ->
    t.stack <- rest;
    t.pending_target_choices
    <- List.filter t.pending_target_choices ~f:(fun (sid, _, _, _) ->
         not (Ids.Stack_item_id.equal sid item.stack_id));
    let deeds_ref = ref [] in
    let prev_ctx = t.resolving_stack_context in
    t.resolving_stack_context
    <- Some (item.origin_stack_id, item.controller, item.card_name, deeds_ref);
    let summary =
      Exn.protect
        ~f:(fun () ->
          match item.kind with
          | Spell { obj_id; use_overload; x_value; mode_indices; is_copy } ->
            let obj = obj_exn t obj_id in
            let def = Dsl.lookup obj.oracle in
            if (not is_copy) && Card.Oracle_card.is_permanent obj.oracle
            then (
              Cr_engine_zones.enter_battlefield_object
                t
                obj
                ~controller:item.controller
                ~aura_target:
                  (if Option.is_some def.aura_target then item.target else None)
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
          | Triggered
              { source_id; label; eff; trigger_amount; affected_seat; optional_payment }
            ->
            let payment_cost = function
              | Dsl.Trigger_payment.Affected_player_may_pay_to_prevent tax
              | Controller_may_pay_to_resolve tax -> Cr_mana_cost.make ~generic:tax []
              | Controller_may_pay_hybrid_to_resolve (c1, c2) ->
                Cr_mana_cost.make ~hybrid:[ c1, c2 ] []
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
                            { stack_id = item.origin_stack_id
                            ; card_name = item.card_name
                            ; controller = item.controller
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
             | Some
                 (( Controller_may_pay_to_resolve _
                  | Controller_may_pay_hybrid_to_resolve _ ) as payment) ->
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
                         { stack_id = item.origin_stack_id
                         ; card_name = item.card_name
                         ; controller = item.controller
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
              eff)
        ~finally:(fun () -> t.resolving_stack_context <- prev_ctx)
    in
    let deferred_trigger_payment =
      match t.pending_continuation with
      | Some (Trigger_payment_prompt { stack_id = psid; _ }) ->
        Ids.Stack_item_id.equal psid item.origin_stack_id
      | _ -> false
    in
    if not deferred_trigger_payment
    then
      ignore
        (emit
           t
           (Stack_resolved
              { stack_id = item.origin_stack_id
              ; card_name = item.card_name
              ; controller = item.controller
              ; effect_summary = summary
              ; deeds = List.rev !deeds_ref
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
(* Spell Casting & Ability Activation *)
(* ========================================================================= *)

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
  let is_black =
    List.mem obj.oracle.mana_cost.colored Card.Color.B ~equal:Card.Color.equal
  in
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
  (* CR 702.101a: Extort — whenever you cast a spell, each permanent you control with
     Extort triggers *)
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
             (Counter_target_spell
                { unless_pay = Some n; give_tokens = None; arcane_denial = false })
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
  let extra_life = cmd_life + Option.value def.additional_life_or_discard ~default:0 in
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
      match
        List.find p.hand ~f:(fun hid -> Card.Oracle_card.is_land (obj_exn t hid).oracle)
      with
      | Some lid ->
        ignore
          (move_object_to_zone t (obj_exn t lid) ~to_zone:Graveyard ~is_cost:true ()
           : Zone.t)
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
      ; origin_stack_id = stack_id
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
      Fn.apply_n_times
        ~n:t.total_spells_cast_this_turn
        (fun () ->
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
             :: t.stack)
        ();
    t.consecutive_passes <- 0;
    let event_target =
      match target with
      | Some (Action.Target.Stack_item tid) ->
        (match List.find t.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id tid) with
         | Some target_item -> Some (Action.Target.Stack_item target_item.origin_stack_id)
         | None -> target)
      | _ -> target
    in
    ignore
      (emit
         t
         (Spell_cast
            { seat
            ; stack_id
            ; card_name = obj.oracle.name
            ; from_command_zone = from_cz
            ; target = event_target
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
      let x_options = default_x :: List.filter all_xs ~f:(fun v -> v <> default_x) in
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
         | did :: _ ->
           ignore
             (move_object_to_zone t (obj_exn t did) ~to_zone:Graveyard ~is_cost:true ()
              : Zone.t)
         | [] -> ());
       if ab.cost.exile_gy_cards > 0
       then
         List.iter (List.take p.graveyard ab.cost.exile_gy_cards) ~f:(fun gid ->
           ignore
             (move_object_to_zone t (obj_exn t gid) ~to_zone:Exile ~is_cost:true ()
              : Zone.t));
       if ab.cost.sacrifice_artifacts > 0
       then (
         let eval = evaluate_battlefield t in
         let arts =
           List.filter t.battlefield ~f:(fun id ->
             match Map.find eval id with
             | Some ev ->
               Seat.equal ev.controller seat && Evaluated_characteristics.is_artifact ev
             | None -> false)
           |> Fn.flip List.take ab.cost.sacrifice_artifacts
         in
         List.iter arts ~f:(fun aid ->
           ignore
             (move_object_to_zone t (obj_exn t aid) ~to_zone:Graveyard ~is_cost:true ()
              : Zone.t)));
       if ab.cost.sacrifice_nonlands > 0
       then (
         let eval = evaluate_battlefield t in
         let nls =
           List.filter t.battlefield ~f:(fun id ->
             match Map.find eval id with
             | Some ev ->
               Seat.equal ev.controller seat && not (Evaluated_characteristics.is_land ev)
             | None -> false)
           |> Fn.flip List.take ab.cost.sacrifice_nonlands
         in
         List.iter nls ~f:(fun nid ->
           ignore
             (move_object_to_zone t (obj_exn t nid) ~to_zone:Graveyard ~is_cost:true ()
              : Zone.t)));
       (match ab.cost.sacrifice_token_named with
        | Some tname ->
          let eval = evaluate_battlefield t in
          (match
             List.find t.battlefield ~f:(fun tid ->
               match find_obj t tid, Map.find eval tid with
               | Some to_, Some tev ->
                 to_.is_token
                 && Seat.equal tev.controller seat
                 && String.equal tev.name tname
               | _ -> false)
           with
           | Some tid ->
             ignore
               (move_object_to_zone t (obj_exn t tid) ~to_zone:Graveyard ~is_cost:true ()
                : Zone.t)
           | None -> ())
        | None -> ());
       if ab.cost.sacrifice_self
       then
         ignore (move_object_to_zone t obj ~to_zone:Graveyard ~is_cost:true () : Zone.t);
       obj.activated_this_turn <- obj.activated_this_turn + 1;
       let stack_id = t.next_stack_id in
       t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
       let item : stack_item =
         { stack_id
         ; origin_stack_id = stack_id
         ; controller = seat
         ; card_name = sprintf "%s (%s)" obj.oracle.name ab.label
         ; oracle_text = ab.label
         ; source_card_id = obj.id
         ; target
         ; kind =
             Activated
               { source_id = obj.id; label = ab.label; eff = ab.eff; x_value = chosen_x }
         }
       in
       t.stack <- item :: t.stack;
       t.consecutive_passes <- 0;
       check_ward_trigger t ~caster:seat ~target ~stack_id;
       run_sbas_and_flush t;
       Ok ())
;;

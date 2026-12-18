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
let fire_spell_cast_triggers t ~caster (obj : Cr_object.t) ~printed =
  let p = player t caster in
  let eval = evaluate_battlefield t in
  p.spells_cast_this_turn <- p.spells_cast_this_turn + 1;
  t.total_spells_cast_this_turn <- t.total_spells_cast_this_turn + 1;
  if String.equal obj.oracle.name "Approach of the Second Sun"
  then p.approaches_cast_this_game <- p.approaches_cast_this_game + 1;
  let face = Cr_object.current_face obj in
  let is_creature = Card.Oracle_card.is_creature face in
  let is_inst_or_sorc =
    List.mem face.types Instant ~equal:Card.Card_type.equal
    || List.mem face.types Sorcery ~equal:Card.Card_type.equal
  in
  if is_inst_or_sorc then p.instants_sorceries_cast <- p.instants_sorceries_cast + 1;
  let is_artifact = face_has_type t face Artifact in
  let is_enchantment = face_has_type t face Enchantment in
  (* Spell colors follow the face on the stack, independently of what
     colors were actually spent to cast the spell. *)
  let has_color = Cr_mana_cost.has_color printed in
  fire_triggers_for_event
    t
    ~event:On_you_cast_any_spell ~trigger_amount:obj.mana_spent_total
    ~controller_filter:(fun c -> Seat.equal c caster)
    ();
  if obj.mana_spent_total = 0
  then fire_triggers_for_event t ~event:On_cast_without_spending_mana ~affected_seat:(Some caster) ();
  fire_triggers_for_event
    t
    ~event:On_any_player_casts_spell
    ~affected_seat:(Some caster)
    ();
  fire_triggers_for_event
    t
    ~event:On_opp_casts_spell
    ~controller_filter:(fun c -> not (Seat.equal c caster))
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
    fire_triggers_for_event t ~event:On_any_player_casts_noncreature ~affected_seat:(Some caster) ();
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
          ~subject:(Some (Permanent id))
          (Pump_event_subject_eot (1, 1))
      | _ -> ()));
  if is_creature
  then
    fire_triggers_for_event
      t
      ~event:On_you_cast_creature
      ~controller_filter:(fun c -> Seat.equal c caster)
      ();
  if is_enchantment
  then
    fire_triggers_for_event
      t
      ~event:On_you_cast_enchantment
      ~controller_filter:(fun c -> Seat.equal c caster)
      ();
  if is_inst_or_sorc then
    fire_triggers_for_event t ~event:On_magecraft ~controller_filter:(Seat.equal caster) ();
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
  if has_color R
  then fire_triggers_for_event t ~event:On_you_cast_red_spell ~controller_filter:(Seat.equal caster) ();
  if has_color B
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

let announce t stack_id ?modes ?(labels = []) ~target choice =
  let additional =
    match choice with
    | Additional_targets { rule; targets } -> Some (rule, targets)
    | No_choice | Promised_gift _ -> None
  in
  t.stack <- List.map t.stack ~f:(fun item ->
    match item.kind with
    | Spell sp when Ids.Stack_item_id.equal item.stack_id stack_id ->
      let plan = Dsl.Cast_plan.announce ?modes sp.plan ~target ~additional in
      { item with
        target
      ; target_rule = Dsl.Bound_targets.rule plan.targets
      ; choice
      ; target_versions = target_versions t target choice
      ; announcements = item.announcements @ labels
      ; kind = Spell { sp with plan }
      }
    | _ -> item)
;;

let announce_targets t stack_id ?modes ?labels rule targets =
  let primary = List.hd targets in
  let choice =
    match List.drop targets 1 with
    | [] -> No_choice
    | targets -> Additional_targets { rule; targets }
  in
  announce t stack_id ?modes ?labels ~target:primary choice
;;

(* CR 601.2b–c. A modal spell cannot target itself. Keep the mode and its
   targets together while the caster answers the prompts, before mana is spent. *)
let choose_modes t ~seat ~stack_id ~is_instant ~header ~min ~max modes =
  (* CR 608.2c. The definition is in printed resolution order. Preserve
     the existing indices for Jeska's Will in recorded decisions, where
     the exile option came first. Filtering can leave only that option. *)
  let presented = List.mapi modes ~f:(fun i (label, _) -> i, label) in
  let presented =
    match modes with
    | [ _, Dsl.Effect.Jeska_mana; _, Impulse_exile _ ] -> List.rev presented
    | _ -> presented
  in
  choose t seat header ~min ~max (List.map presented ~f:snd) (fun indices ->
    let chosen =
      List.map indices ~f:(fun i -> fst (List.nth_exn presented i))
      |> List.sort ~compare:Int.compare
      |> List.map ~f:(List.nth_exn modes)
    in
    let prepared = Dsl.Effect.Sequence (List.map chosen ~f:snd) in
    let target_rule = Dsl.Effect.target prepared in
    let candidates =
      enumerate_targets_for_spec t ~caster:seat ~is_instant target_rule
      |> List.filter_opt
      |> List.filter ~f:(function
        | Stack_item id -> not (Ids.Stack_item_id.equal id stack_id)
        | _ -> true)
    in
    let labels = List.map chosen ~f:(fun (label, _) -> label) in
    let set_targets = announce_targets t stack_id ~modes:chosen ~labels target_rule in
    match chosen with
    | [ _, Target_cant_block_eot _ ] ->
      let ids = List.filter_map candidates ~f:(function Permanent id -> Some id | _ -> None) in
      choose_cards t seat "Choose one or two creatures" ~min:1 ~max:2 ids (fun picks ->
        set_targets (List.map picks ~f:(fun id -> Action.Target.Permanent id)))
    | _ ->
      if List.length candidates > 1 then (
        let describe = function
          | Action.Target.Permanent id ->
            sprintf "%s (#%d)" (Cr_object.current_face (obj_exn t id)).name (Ids.Card_instance_id.to_int id)
          | Player s -> Seat.to_string s
          | Stack_item sid ->
            let item = List.find_exn t.stack ~f:(fun i -> Ids.Stack_item_id.equal sid i.stack_id) in
            if List.exists t.stack ~f:(fun other ->
              String.equal other.card_name item.card_name
              && not (Ids.Stack_item_id.equal other.stack_id sid))
            then (
              let target =
                match item.target with
                | Some (Player seat) -> " targeting " ^ Seat.to_string seat
                | Some (Permanent id) -> sprintf " targeting #%d" (Ids.Card_instance_id.to_int id)
                | Some (Stack_item id) -> sprintf " targeting stack #%d" (Ids.Stack_item_id.to_int id)
                | None -> ""
              in
              sprintf "%s (stack #%d)%s" item.card_name (Ids.Stack_item_id.to_int sid) target)
            else item.card_name
        in
        choose_one t seat "Choose a target for the selected mode"
          (List.map candidates ~f:describe) (fun i -> set_targets [ List.nth_exn candidates i ]))
      else set_targets candidates)
;;

let finish_cast_spell t ~seat ~(plan : Dsl.Cast_plan.t) ~leave_open =
  let p = player t seat in
  let obj = obj_exn t plan.obj_id in
  let from_zone = plan.from_zone in
  let from_cz = Zone.equal from_zone Command in
  let selected = plan.face in
  let face = selected.oracle in
  let def = lookup_def t face in
  let target = Dsl.Bound_targets.primary plan.targets in
  let spell = plan.spell in
  let body = Dsl.Spell.body spell in
  let { mana; life_payments; reduction } = effective_spell_cost t seat obj plan in
  let cost = mana_at mana ~chosen_x:plan.chosen_x ~reduction in
  let extra = additional_payment t seat plan in
  let x_life = if extra.pay_x_life then Option.value_exn plan.chosen_x else 0 in
  let extra_life =
    List.sum (module Int) life_payments ~f:Fn.id + extra.required_life + x_life
  in
  let payment_res =
    match solve_spell_payment t seat obj ~face:selected ~cost ~extra_life ~leave_open with
    | Some plan -> Ok plan
    | None -> Error "Cannot pay mana cost while satisfying leave_open constraint"
  in
  let is_instant = List.mem face.types Instant ~equal:Card.Card_type.equal in
  let modal =
    match body with
    | Modal { header; min_choices; max_choices; modes } ->
      Some (header, min_choices, max_choices, legal_modes t ~caster:seat ~is_instant ~obj_id:obj.id modes)
    | _ -> None
  in
  match payment_res, modal with
  | Error err, _ -> reject t seat err
  | _, Some (_, min, _, modes) when List.length modes < min ->
    reject t seat "Not enough legal modes to cast this spell"
  | Ok payment, _ ->
    p.standing_yield <- None;
    t.pending_prompt <- None;
    t.pending_internal_choices <- [];
    (* CR 702.34a. A graveyard spell can have both permissions. Record
       which one was actually used, even if it was cast for the same cost. *)
    (match plan.alt_cost with
     | Some (Flashback _) -> obj.stack_exit <- Exile_on_exit
     | _ when Zone.equal from_zone Graveyard && p.great_work_access ->
       obj.stack_exit <- Exile_instead_of_graveyard
     | _ -> ());
    if from_cz then p.commander_casts <- p.commander_casts + 1;
    obj.cast_from_hand <- Zone.equal from_zone Hand;
    remove_from_zone t obj;
    obj.zone <- Stack;
    (match selected.kind with
     | Primary when phys_equal face obj.oracle -> ()
     | Primary | Split_half | Mdfc_back -> obj.copy_of <- Some face
     | Face_down_disguise ->
       obj.face_down <- true;
       obj.copy_of <- Some face);
    if Option.is_some obj.copy_of then obj.subtypes <- (lookup_def t face).subtypes;
    obj.visibility <- (if obj.face_down then Only [ seat ] else Public);
    obj.controller <- seat;
    obj.timestamp <- next_ts t;
    let stack_id = t.next_stack_id in
    t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
    (* CR 202.3d–e, 707.10. Preserve the chosen face and X for copies,
       independently of the total payment. *)
    let printed = selected.printed in
    let announcements =
      let alternative = Option.map plan.alt_cost ~f:(function
        | Bolas_citadel_life ->
          sprintf "Bolas's Citadel, pay %d life" (Cr_mana_cost.mana_value printed)
        | Free_if_commander | Without_paying_mana_cost -> "Without paying its mana cost"
        | Flashback _ -> "Flashback"
        | Disguise _ -> "Disguise"
        | Warp _ -> "Warp"
        | Overload _ -> "Overload")
      in
      List.filter_opt [ Option.map plan.chosen_x ~f:(sprintf "X = %d"); alternative ]
      @ List.filter_map plan.additional_costs ~f:(function
          | Offspring _ -> Some "Offspring"
          | Retrace_discard_land -> Some "Retrace"
          | Pay_x_life | Pay_life_or_discard _ -> None)
    in
    let item : stack_item =
      { stack_id
      ; origin_stack_id = stack_id
      ; announcements
      ; controller = seat
      ; card_name = face.name
      ; oracle_text = face.oracle_text
      ; target_rule = Dsl.Bound_targets.rule plan.targets
      ; source_card_id = obj.id
      ; target
      ; choice = No_choice
      ; target_versions = target_versions t target No_choice
      ; kind = Spell { plan; is_copy = false }
      }
    in
    t.stack <- item :: t.stack;
    let select = announce t stack_id ~target in
    let cards header ~min ~max spec filter finish =
      let ids = enumerate_targets_for_spec t ~caster:seat ~is_instant spec
        |> List.filter_map ~f:(function Some (Permanent id) when filter id -> Some id | _ -> None)
      in
      choose_cards t seat header ~min ~max ids (fun picks ->
        finish (List.map picks ~f:(fun id -> Action.Target.Permanent id)))
    in
    let eval = evaluate_battlefield t in
    (match body, target with
     | (Dawns_truce | Starfall_invocation), _ ->
       let opps = opponents_in_game t seat in
       choose_one t seat "Promise a gift?" ("No gift" :: List.map opps ~f:Seat.to_string)
         (fun i -> if i > 0 then (
            let recipient = List.nth_exn opps (i - 1) in
            select ~labels:[ "Gift to " ^ Seat.to_string recipient ] (Promised_gift recipient)))
     | Donate_target_to_opponent, _ ->
       let opps = enumerate_targets_for_spec t ~caster:seat `Opponent_player |> List.filter_opt in
       choose_one t seat "Choose an opponent" (List.map opps ~f:(function
         | Player s -> Seat.to_string s | _ -> assert false))
         (fun i -> select (Additional_targets { rule = `Opponent_player; targets = [ List.nth_exn opps i ] }))
     | Exchange_control_targets filter, Some (Permanent first) ->
       let a = Map.find_exn eval first in
       cards "Choose a second permanent sharing a type" ~min:1 ~max:1 (filter :> Target_spec.t) (fun id ->
         not (Ids.Card_instance_id.equal id first)
         && List.exists a.types ~f:(fun ty ->
             List.mem (Map.find_exn eval id).types ty ~equal:Card.Card_type.equal))
         (fun targets -> select (Additional_targets { rule = (filter :> Target_spec.t); targets }))
     | Clever_concealment, _ ->
       cards "Choose nonland permanents to phase out" ~min:0 ~max:(List.length t.battlefield)
         `Target_own_nonland_permanent (Fn.const true)
         (announce_targets t stack_id `Target_own_nonland_permanent)
     | Deal_damage_to_target (_, 2), Some first when String.equal obj.oracle.name "Forked Bolt" ->
       let others = enumerate_targets_for_spec t ~caster:seat `Any_target |> List.filter_opt
         |> List.filter ~f:(fun c -> not (Action.Target.equal c first)) in
       let describe = function
         | Action.Target.Player s -> Seat.to_string s
         | Permanent id ->
           sprintf "%s (#%d)" (Cr_object.current_face (obj_exn t id)).name
             (Ids.Card_instance_id.to_int id)
         | Stack_item _ -> assert false
       in
       choose_one t seat "Divide damage" ("Deal 2 to the first target" ::
         List.map others ~f:(fun c -> "Split with " ^ describe c))
         (fun i ->
           if i = 0 then select ~labels:[ "2 damage" ] No_choice
           else select ~labels:[ "1 damage each" ] (Additional_targets
             { rule = `Any_target; targets = [ List.nth_exn others (i - 1) ] }))
     | _ -> ());
    Option.iter modal ~f:(fun (header, min, max, modes) ->
      let max =
        if String.equal obj.oracle.name "Jeska's Will" &&
           not (Map.existsi eval ~f:(fun ~key:id ~data:ev ->
             Seat.equal ev.controller seat && (obj_exn t id).is_commander))
        then 1 else max
      in
      choose_modes t ~seat ~stack_id ~is_instant ~header ~min ~max modes);
    (* CR 601.2b–h. Finish all cost choices before mutating mana sources,
       life totals or other zones. In particular, a spent Treasure must not
       sit in a graveyard while waiting for the player to announce X. *)
    let selected_payment = ref payment in
    let retrace_land = ref None in
    let discard = ref None in
    let additional_life = ref extra.required_life in
    (* Re-evaluate each cost alternative. The initial plan may have
       preferred a pain land over a Treasure, masking a legal life choice. *)
    let payment_with_life amount =
      if amount = 0 then Some !selected_payment
      else (
        let delve_exile = !selected_payment.delve_exile in
        let cost = Cr_mana_cost.reduce_generic cost (List.length delve_exile) in
        solve_spell_payment ~delve_options:[] t seat obj ~face:selected ~cost
          ~extra_life:(extra_life + amount) ~leave_open
        |> Option.map ~f:(fun plan -> { plan with delve_exile }))
    in
    after_choice t (fun () ->
      if List.mem def.extra_keywords Delve ~equal:Cr_keyword.equal
         && not (List.is_empty p.graveyard)
      then (
        let candidates = List.filter p.graveyard ~f:(fun id ->
          not (Ids.Card_instance_id.equal id obj.id)) in
        let max = Int.min cost.generic (List.length candidates) in
        let solve count =
          let balance = Cr_mana_cost.reduce_generic cost count in
          solve_spell_payment ~delve_options:[] t seat obj ~face:selected ~cost:balance ~extra_life ~leave_open
        in
        let min = List.find_exn (List.range 0 (max + 1)) ~f:(fun count ->
          Option.is_some (solve count)) in
        choose_cards t seat "Delve — exile cards for generic mana" ~min ~max candidates (fun ids ->
          let plan = Option.value_exn (solve (List.length ids)) in
          selected_payment := { plan with delve_exile = ids })));
    let discard_options ids =
      List.map ids ~f:(fun id ->
        sprintf "Discard %s (#%d)" (obj_exn t id).oracle.name (Ids.Card_instance_id.to_int id))
    in
    Option.iter extra.retrace_lands ~f:(fun lands ->
      after_choice t (fun () ->
        choose_one t seat "Additional casting cost" (discard_options lands) (fun i ->
          retrace_land := Some (List.nth_exn lands i))));
    Option.iter extra.life_or_discard ~f:(fun life ->
      after_choice t (fun () ->
        let candidates = List.filter extra.discardable ~f:(fun id ->
          not (Option.exists !retrace_land ~f:(Ids.Card_instance_id.equal id))) in
        if not (List.is_empty candidates) then (
          let payment = payment_with_life life in
          let options = discard_options candidates @
            Option.to_list (Option.map payment ~f:(fun _ -> sprintf "Pay %d life" life)) in
          choose_one t seat "Additional casting cost" options (fun i ->
            match List.nth candidates i with
            | Some id -> discard := Some id
            | None ->
              selected_payment := Option.value_exn payment;
              additional_life := life))));
    after_choice t (fun () ->
      let reason =
        match plan.alt_cost with
        | Some Bolas_citadel_life -> "Bolas's Citadel cast"
        | _ -> obj.oracle.name ^ " additional cost"
      in
      let plan = !selected_payment in
      execute_payment_plan t seat plan;
      List.iter life_payments ~f:(fun amount ->
        lose_life t seat amount ~reason ~is_payment:true ());
      Option.iter extra.life_or_discard ~f:(fun life ->
        let label = if Option.is_some !discard then "Discard a card" else sprintf "Pay %d life" life in
        t.stack <- List.map t.stack ~f:(fun item ->
          if Ids.Stack_item_id.equal item.stack_id stack_id
          then { item with announcements = item.announcements @ [ label ] }
          else item));
      obj.mana_spent_colors <- plan.colors_spent;
      obj.mana_spent_total <- plan.total_mana_spent;
      move_cards t ~is_cost:true
        (List.map (List.filter_opt [ !retrace_land; !discard ]) ~f:(fun id -> obj_exn t id, Zone.Graveyard));
      if x_life > 0 then
        lose_life t seat x_life ~reason:(obj.oracle.name ^ " additional cost") ~is_payment:true ();
      if !additional_life > 0 then
        lose_life t seat !additional_life ~reason:(obj.oracle.name ^ " additional cost") ~is_payment:true ());
    after_choice t (fun () ->
      let item = List.find_exn t.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id stack_id) in
      let target = item.target in
      (* CR 702.40a. Count earlier casts now, even if the resulting ability
         will have no copies to make. It stacks with other cast triggers. *)
      List.iter def.extra_keywords ~f:(function
        | Storm ->
          queue_trigger t ~source_id:obj.id ~source_name:item.card_name ~controller:seat
            ~label:(item.card_name ^ " (Storm)") ~storm_spell:item
            ~trigger_amount:t.total_spells_cast_this_turn Nop
        | _ -> ());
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
              ; card_name = face.name
              ; from_command_zone = from_cz
              ; target = event_target
              })
         : Ids.Event_seq.t);
      fire_spell_cast_triggers t ~caster:seat obj ~printed;
      check_ward_trigger t ~caster:seat ~target ~stack_id;
      List.iter (additional_targets item.choice) ~f:(fun target ->
        check_ward_trigger t ~caster:seat ~target:(Some target) ~stack_id);
      if t.enable_talk && is_high_leverage_card face ~from_command_zone:from_cz
      then
        t.pending_talk
        <- Some
             ( High_leverage_stack { caster = seat; spell_name = face.name }
             , opponents_in_game t seat ));
    if Option.is_none t.pending_prompt then run_sbas_and_flush t;
    Ok ()
;;

(* ========================================================================= *)
(* Spell Casting & Ability Activation *)
(* ========================================================================= *)

let finish_activate_ability t ~seat ~(plan : activation_plan) ~payment =
  let { obj_id; kind; ability = ab; targets; chosen_x } = plan in
  let target = Dsl.Bound_targets.primary targets in
  let obj = obj_exn t obj_id in
  let from_hand = match kind with Cycling | Channel -> true | Printed -> false in
  let cards = List.filter_map payment ~f:(function Pay_card id -> Some id | _ -> None) in
  let selected = List.map cards ~f:(obj_exn t) in
  let from zone = List.filter selected ~f:(fun card -> Zone.equal card.zone zone) in
  let permanents = from Battlefield and discards = from Hand and exiles = from Graveyard in
  let required_permanents =
    match ab.body with
    | Crew _ -> List.length cards
    | _ ->
      ab.cost.sacrifice_creatures + ab.cost.sacrifice_artifacts + ab.cost.sacrifice_nonlands
      + Bool.to_int (Option.is_some ab.cost.sacrifice_token_named)
  in
  (* CR 602.2b, 601.2c. Targets are chosen before paying costs, even
     when a targeted object or the source itself will be sacrificed. *)
  let source = track_source obj in
  let source_name = (Cr_object.current_face obj).name in
  let target_rule, target, choice =
    match ab.body, payment with
    | Activate_donation (kind, _), [ Choose_recipient recipient ] ->
      let rule = donation_rule kind in
      let player = Action.Target.Player recipient in
      (match kind with
       | `Defector | `Yes_man -> rule, Some player, No_choice
       | `Trader | `Zedruu | `Stiltzkin ->
         (Dsl.Effect.target ab.body), target, Additional_targets { rule; targets = [ player ] })
    | _ -> (Dsl.Effect.target ab.body), target, No_choice
  in
  let target_versions = target_versions t target choice in
  let eff = ab.body in
  match ab.body with
  (* CR 601.2h. An equal number of cards from the wrong zone cannot
     substitute for a cost. Validate before committing mana or life. *)
  | _ when List.length discards <> Bool.to_int ab.cost.discard_card
           || List.length exiles <> ab.cost.exile_gy_cards
           || List.length permanents <> required_permanents ->
    reject t seat "Select the required cards for each activation cost"
  | Crew required when List.sum (module Int) cards ~f:(crew_power t) < required ->
    reject t seat "Selected creatures have insufficient power to crew"
  | _ ->
    let p = player t seat in
    let life_cost = activation_life_cost p ab in
    (let commit plan sacrifice =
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
       (match ab.body with
        | Crew _ -> List.iter cards ~f:(fun id -> (obj_exn t id).tapped <- true)
        | Mantle_pump -> untap_permanent t obj
        | Tap_enchanted_to_untap ->
          Option.iter obj.attached_to ~f:(fun id -> (obj_exn t id).tapped <- true)
        | Sorin_food | Nahiri_soldier | Tezzeret_plus_two -> Cr_object.add_counters obj Loyalty 2
        | _ ->
          sacrifice ();
          move_cards t ~is_cost:true
            (List.map discards ~f:(fun card -> card, Zone.Graveyard)
             @ List.map exiles ~f:(fun card -> card, Zone.Exile)));
       if ab.cost.sacrifice_self || from_hand
       then
         ignore (move_object_to_zone t obj ~to_zone:Graveyard ~is_cost:true ~activating:source () : Zone.t);
       if Zone.equal obj.zone ab.from_zone then (
         obj.activated_this_turn <- obj.activated_this_turn + 1;
         if ab.once_per_turn || Dsl.Activated_ability_def.equal_timing ab.timing Boast then obj.used_abilities <- ab.label :: obj.used_abilities);
       match payment, eff with
       | _, Turn_face_up ->
         obj.face_down <- false;
         obj.refreshed_timestamp <- Some (next_ts t);
         obj.copy_of <- None;
         (* CR 708.8. Keep any types granted while face down. *)
         let def = lookup_def t obj.oracle in
         obj.subtypes <- def.subtypes @ obj.subtypes;
         obj.visibility <- Public;
         t.consecutive_passes <- 0;
         (match def.faces with
          | Disguisable { when_turned_up; _ } ->
            Option.iter when_turned_up ~f:(fun (label, body) ->
              queue_trigger t ~controller:seat ~source_id:obj.id ~source_name:obj.oracle.name
                ~label body)
          | Single | Split _ | Modal_spell _ | Modal_land _ ->
            failwith "Only a disguised face can turn face up");
         run_sbas_and_flush t
       | _, Add_mana (symbol, amount)
         when not from_hand && Target_spec.equal (Dsl.Effect.target ab.body) `No_target
              && not (Option.exists ab.cost.remove_counters ~f:(fun (kind, _) ->
                     Counter_kind.equal kind Loyalty)) ->
         (* CR 605.3b. Mana abilities resolve immediately, without priority. *)
         Mana_pool.add p.mana_pool symbol amount;
         t.consecutive_passes <- 0;
         run_sbas_and_flush t
       | [ Pay_mana_mode (other, recipient, symbol) ], _ ->
         Option.iter other ~f:(fun id -> (obj_exn t id).tapped <- true);
         Mana_pool.add (player t recipient).mana_pool symbol 1;
         t.consecutive_passes <- 0;
         run_sbas_and_flush t
       | _ ->
         let stack_id = t.next_stack_id in
         t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
         let item : stack_item =
           { stack_id
           ; origin_stack_id = stack_id
           ; announcements =
               Option.to_list (Option.map chosen_x ~f:(sprintf "X = %d"))
           ; controller = seat
           ; card_name = sprintf "%s (%s)" source_name ab.label
           ; oracle_text = (match kind with Cycling -> "Draw a card" | Printed | Channel -> ab.label)
           ; target_rule
           ; source_card_id = obj.id
           ; target
           ; choice
           ; target_versions
           ; kind =
               Activated
                 { source; label = ab.label; eff; chosen_x }
           }
         in
         t.stack <- item :: t.stack;
         t.consecutive_passes <- 0;
         check_ward_trigger t ~caster:seat ~target ~stack_id;
         run_sbas_and_flush t
     in
     match solve_activation ~reserved:cards t seat obj ab ~chosen_x with
     | None -> reject t seat ("Cannot pay mana cost for " ^ obj.oracle.name ^ " — " ^ ab.label)
     | Some plan ->
       let victims = match eff with Crew _ -> [] | _ -> permanents in
       prepare_sacrifice_cost t ~seat ~source_name ~plan victims (commit plan);
       Ok ())
;;

let finish_x_action t ~seat action chosen_x =
  match action with
  | Cast (plan, leave_open) ->
    let plan = Option.value_map chosen_x ~default:plan ~f:(Dsl.Cast_plan.choose_x plan) in
    finish_cast_spell t ~seat ~plan ~leave_open
  | Activate plan ->
    let obj = obj_exn t plan.obj_id in
    let plan = { plan with chosen_x } in
    (match activation_options t seat obj plan.ability with
     | Some options ->
       offer_activation_payment t seat obj plan options;
       Ok ()
     | None -> finish_activate_ability t ~seat ~plan ~payment:[])
;;

let start_x_action t ~seat action =
  let choices, header, life_only =
    match action with
    | Cast (plan, leave_open) ->
      let obj = obj_exn t plan.obj_id in
      let life_only =
        List.mem plan.additional_costs Pay_x_life ~equal:Dsl.Additional_cost.equal
        && (effective_spell_cost t seat obj plan).mana.x_count = 0
      in
      Option.map (spell_x_choices t seat plan ~leave_open) ~f:fst, plan.face.oracle.name, life_only
    | Activate plan ->
      let obj = obj_exn t plan.obj_id in
      activation_x_choices t seat obj plan.ability,
      sprintf "%s (%s)" (Cr_object.current_face obj).name plan.ability.label, false
  in
  match choices with
  | None -> reject t seat "Cannot pay mana cost while satisfying leave_open constraint"
  | Some Fixed -> finish_x_action t ~seat action None
  | Some (Variable [ x ]) -> finish_x_action t ~seat action (Some x)
  | Some (Variable values) ->
    let header, x_options, format =
      if life_only then (
        (* Recommend a nonlethal X while offering every payable amount. *)
        let toughness =
          Map.fold (evaluate_battlefield t) ~init:0 ~f:(fun ~key:_ ~data:ev acc ->
            if Evaluated_characteristics.is_creature ev
            then Int.max acc (Evaluated_characteristics.effective_toughness ev) else acc)
        in
        let recommended =
          Int.min (Int.max 0 (List.hd_exn values - 1)) (if toughness > 0 then toughness else 3)
        in
        let first, rest = List.partition_tf (List.rev values) ~f:(Int.equal recommended) in
        header ^ ": Choose X life to pay", first @ rest, (fun x -> sprintf "Pay %d life (X=%d)" x x))
      else header ^ ": Choose value for X", values, sprintf "X = %d"
    in
    t.pending_internal_choices <- [];
    t.pending_prompt <- Some (seat, Choose_options
      { header; min_choices = 1; max_choices = 1; options = List.map x_options ~f:format });
    t.pending_continuation <- Some (Choose_x { action; x_options });
    Ok ()
;;

(* Stack resolution *)

type target_check =
  | Intervening_if_failed
  | All_targets_illegal
  | Resolve of stack_item

(* CR 608.2b. Check every announced target once before applying any effects.
   Never promote a surviving target into a different role. *)
let check_targets t (item : stack_item) =
  match item.kind with
  | Triggered tr when not (condition_holds t tr) -> Intervening_if_failed
  | _ ->
    let legal candidates target =
      same_target_object t item target && List.mem candidates target ~equal:Action.Target.equal
    in
    let target = Option.filter item.target ~f:(fun target ->
      legal (primary_candidates t item) target) in
    let choice =
      match item.choice with
      | Additional_targets { rule; targets } ->
        let is_instant = match item.kind with
          | Spell sp ->
            List.mem sp.plan.face.oracle.types Instant ~equal:Card.Card_type.equal
          | _ -> false
        in
        let candidates = enumerate_targets_for_spec t ~caster:item.controller ~is_instant rule
          |> List.filter_opt in
        let targets = List.filter targets ~f:(fun target ->
          legal candidates target
          && match item.kind, target with
             | Triggered { eff = Grasp_of_fate_etb; _ }, Permanent id ->
               let version = List.Assoc.find_exn item.target_versions id ~equal:Ids.Card_instance_id.equal in
               Seat.equal (obj_exn t id).controller version.controller_at_choice
             | _ -> true)
        in
        Additional_targets { rule; targets }
      | (No_choice | Promised_gift _) as choice -> choice
    in
    let has_targets primary choice =
      Option.is_some primary || not (List.is_empty (additional_targets choice))
    in
    if has_targets item.target item.choice && not (has_targets target choice)
    then All_targets_illegal
    else Resolve { item with target; choice }
;;

(* Event references bypass targeting restrictions and do not count for
   CR 608.2b, but a phased-out or returned permanent cannot be affected. *)
let trigger_argument t subject =
  match subject with
  | None -> None
  | Some (Storm_spell _) -> None
  | Some (Event_player seat) -> Some (Action.Target.Player seat)
  | Some (Event_stack_item id) -> Some (Stack_item id)
  | Some (Event_permanent subject) ->
    let obj = obj_exn t subject.source_id in
    Option.some_if
      (same_source_object t subject && Zone.equal obj.zone Battlefield && not obj.phased_out)
      (Action.Target.Permanent obj.id)
;;

(* CR 707.10, 707.10c. A copy is placed only after its new target is
   chosen. Keeping an illegal target preserves the original object version.
   No cast event or cast count is generated for a copy. *)
let resolve_storm t (original : stack_item) count =
  let controller = original.controller in
  let label = original.card_name ^ " (Storm copy)" in
  let kind =
    match original.kind with
    | Spell sp -> Spell { sp with is_copy = true }
    | Triggered _ | Activated _ -> assert false
  in
  let describe = function
    | Action.Target.Player s -> Seat.to_string s
    | Permanent id ->
      sprintf "%s (#%d)" (Cr_object.current_face (obj_exn t id)).name (Ids.Card_instance_id.to_int id)
    | Stack_item id -> sprintf "Stack #%d" (Ids.Stack_item_id.to_int id)
  in
  let rec create remaining =
    if remaining > 0 then (
      let put item =
        let stack_id = t.next_stack_id in
        t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
        let copy = { item with stack_id; card_name = label; kind } in
        t.stack <- copy :: t.stack;
        List.iter (Option.to_list copy.target @ additional_targets copy.choice) ~f:(fun target ->
          if same_target_object t copy target then
            check_ward_trigger t ~caster:controller ~target:(Some target) ~stack_id);
        fire_triggers_for_event t ~event:On_magecraft ~controller_filter:(Seat.equal controller) ();
        create (remaining - 1)
      in
      match original.target with
      | None -> put original
      | Some previous ->
        let candidates = primary_candidates t { original with stack_id = t.next_stack_id } in
        let choices =
          List.map candidates ~f:(fun target ->
            let keep = Action.Target.equal target previous && same_target_object t original target in
            describe target, Option.some_if (not keep) target)
        in
        let choices =
          if List.exists choices ~f:(fun (_, target) -> Option.is_none target)
          then choices
          else ("Keep the original target", None) :: choices
        in
        if List.length choices = 1 then put original
        else
          choose_one t controller ("Choose target for " ^ label) (List.map choices ~f:fst)
            (fun i ->
              match snd (List.nth_exn choices i) with
              | None -> put original
              | Some _ as target -> put (retarget t original target)))
  in
  create count;
  sprintf "Storm — %d %s" count (if count = 1 then "copy" else "copies")
;;

let resolve_top_of_stack t =
  match t.stack with
  | [] -> ()
  | item :: rest ->
    t.stack <- rest;
    t.pending_target_choices
    <- List.filter t.pending_target_choices ~f:(fun (sid, _, _, _) ->
         not (Ids.Stack_item_id.equal sid item.stack_id));
    let targets = check_targets t item in
    let context = { resolving = item; deeds_rev = []; final_summary = None } in
    let prev_ctx = t.resolving_stack_context in
    t.resolving_stack_context <- Some context;
    let summary =
      Exn.protect
        ~f:(fun () ->
          match targets with
          | Intervening_if_failed -> "Intervening condition no longer met"
          | All_targets_illegal ->
            (match item.kind with
             | Spell { plan = { obj_id; _ }; is_copy = false; _ } ->
               ignore (move_object_to_zone t (obj_exn t obj_id) ~to_zone:Graveyard () : Zone.t)
             | _ -> ());
            "No legal targets remain"
          | Resolve item ->
          match item.kind with
          | Spell { plan; is_copy } ->
            let obj_id = plan.obj_id in
            let obj = obj_exn t obj_id in
            let spell = plan.spell in
            if (not is_copy) && Card.Oracle_card.is_permanent plan.face.oracle
            then (
              let attach_to =
                match spell, item.target with
                | Permanent_aura _, Some (Permanent id) -> Some id
                | Permanent_aura _, (None | Some (Player _ | Stack_item _)) ->
                  failwith "An Aura resolved without its bound permanent"
                | Resolve _, _ -> None
              in
              Cr_engine_zones.enter_battlefield_object t obj ~controller:item.controller ?attach_to ();
              (* CR 603.6a, 702.175a. Offspring is an additional cost,
                 independent of the alternative used to cast the spell. *)
              if List.exists plan.additional_costs ~f:(function Offspring _ -> true | _ -> false)
              then (
                match Map.find (evaluate_battlefield t) obj.id with
                | Some ev when not ev.abilities_removed && not obj.phased_out ->
                  queue_trigger t ~source_id:obj.id ~source_name:ev.name ~controller:ev.controller
                    ~label:"Offspring" Offspring_token
                | _ -> ());
              (match plan.alt_cost with
               | Some (Warp _) ->
                 queue_trigger t ~source_id:obj.id ~source_name:obj.oracle.name
                   ~controller:item.controller ~label:"Warp — exile" ~at_next_end_step:true Warp_exile
               | _ -> ());
              "Entered battlefield")
            else (
              let eff = Dsl.Spell.body spell in
              let msg =
                resolve_effect ~item
                  t
                  ~controller:item.controller
                  ~source_id:obj_id
                  ~source_name:plan.face.oracle.name
                  ~target:item.target
                  ~chosen_x:plan.chosen_x
                  ~trigger_amount:0
                  ~affected_seat:None
                  eff
              in
              (* CR 608.2. The spell remains on the stack through its last
                 instruction, including any nested replacement choices. *)
              if not is_copy then after_choice t (fun () ->
                if Zone.equal obj.zone Stack then
                  ignore (move_object_to_zone t obj ~to_zone:Graveyard () : Zone.t));
              msg)
          | Triggered { subject = Some (Storm_spell original); trigger_amount; _ } ->
            resolve_storm t original trigger_amount
          | Triggered { eff = Torrential_gearhulk_etb; _ } ->
            (match item.target with
             | Some (Permanent id) when List.mem (player t item.controller).graveyard id
                 ~equal:Ids.Card_instance_id.equal ->
               let inst = obj_exn t id in
               let def = lookup_def t inst.oracle in
               let alt_cost = Some Dsl.Alt_cost.Without_paying_mana_cost in
               let choices =
                 List.concat_map (Dsl.Card_def.cast_faces def inst.oracle) ~f:(fun (face, required) ->
                   if Option.is_some required ||
                      not (List.mem face.oracle.types Instant ~equal:Card.Card_type.equal)
                   then []
                   else (
                     let targets = spell_targets t ~caster:item.controller ~obj_id:id face alt_cost in
                     let costs = (lookup_def t face.oracle).additional_costs in
                     List.concat_map (additional_options costs) ~f:(fun (additional_costs, tag) ->
                       List.filter_map targets ~f:(fun target ->
                         let plan = Dsl.Cast_plan.create ~obj_id:id ~from_zone:Graveyard
                           ~face ~alt_cost ~additional_costs ~target in
                         let label =
                           match target with
                           | None -> "Cast " ^ face.oracle.name
                           | Some (Permanent id) -> (obj_exn t id).oracle.name
                           | Some (Player s) -> Seat.to_string s
                           | Some (Stack_item id) -> "Stack #" ^ Ids.Stack_item_id.to_string id
                         in
                         Option.map (spell_x_choices t item.controller plan ~leave_open:[])
                           ~f:(fun _ -> label ^ tag, plan)))))
               in
               choose_one t item.controller "Cast the instant without paying its mana cost?"
                 ("Decline" :: List.map choices ~f:fst) (fun i ->
                   if i > 0 then (
                     inst.stack_exit <- Exile_instead_of_graveyard;
                     let plan = snd (List.nth_exn choices (i - 1)) in
                     match start_x_action t ~seat:item.controller (Cast (plan, [])) with
                     | Ok () -> ()
                     | Error _ -> inst.stack_exit <- Normal))
             | _ -> ());
            "Torrential Gearhulk"
          | Triggered { source = { source_id; _ }; label; eff; trigger_amount; affected_seat; optional_payment; subject; _ } ->
            let event_subject = trigger_argument t subject in
            (* CR 608.2h. The damaged creature is fixed by the event.
               Its controller is determined when Repercussion resolves. *)
            let affected_seat =
              match eff, subject with
              | Repercussion_damage, Some (Event_permanent victim) ->
                if same_source_object t victim then Some (obj_exn t victim.source_id).controller
                else Option.bind victim.last_known ~f:(fun info ->
                  Option.map info.characteristics ~f:(fun ev -> ev.controller))
              | _ -> affected_seat
            in
            let resolve () =
              resolve_effect ~item t ~controller:item.controller ~source_id ~source_name:label
                ~target:item.target ?event_subject ~chosen_x:None ~trigger_amount ~affected_seat eff
            in
            (match optional_payment with
             | Some (Affected_player_may_pay_to_prevent tax as payment) ->
               (match affected_seat with
                | Some payer when (player t payer).alive ->
                  if Option.is_some (solve_mana_cost t payer (trigger_payment_cost payment))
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
                         (Trigger_payment_prompt { item; payer; event_subject; payment });
                    "Awaiting optional tax payment choice")
                  else resolve ()
                | _ -> resolve ())
             | Some
                 (( Controller_may_pay_to_resolve _
                  | Controller_may_pay_hybrid_to_resolve _ ) as payment) ->
               let cost = trigger_payment_cost payment in
               if Option.is_some (solve_mana_cost t item.controller cost)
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
                      (Trigger_payment_prompt { item; payer = item.controller; event_subject; payment });
                 sprintf "Awaiting optional %s payment choice" cost_str)
               else sprintf "%s declined (insufficient mana)" label
             | None -> resolve ())
          | Activated { source = { source_id; _ }; label; eff; chosen_x; _ } ->
            resolve_effect ~item
              t
              ~controller:item.controller
              ~source_id
              ~source_name:label
              ~target:item.target
              ~chosen_x
              ~trigger_amount:0
              ~affected_seat:None
              eff)
        ~finally:(fun () -> t.resolving_stack_context <- prev_ctx)
    in
    let deferred_trigger_payment =
      match t.pending_continuation with
      | Some (Trigger_payment_prompt { item = { origin_stack_id = psid; _ }; _ }) ->
        Ids.Stack_item_id.equal psid item.origin_stack_id
      | _ -> false
    in
    if not deferred_trigger_payment then finish_resolution t context summary;
    run_sbas_and_flush t;
    t.consecutive_passes <- 0;
    t.priority_seat
    <- (if (player t t.active_seat).alive
        then t.active_seat
        else Option.value (next_alive_seat t t.active_seat) ~default:t.active_seat)
;;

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
let fire_spell_cast_triggers t ~caster (obj : Cr_object.t) =
  let p = player t caster in
  let eval = evaluate_battlefield t in
  p.spells_cast_this_turn <- p.spells_cast_this_turn + 1;
  t.total_spells_cast_this_turn <- t.total_spells_cast_this_turn + 1;
  if String.equal obj.oracle.name "Approach of the Second Sun"
  then p.approaches_cast_this_game <- p.approaches_cast_this_game + 1;
  let face = Cr_object.current_face obj in
  let is_creature = Card.Oracle_card.is_creature face in
  let is_inst_or_sorc =
    List.mem obj.oracle.types Instant ~equal:Card.Card_type.equal
    || List.mem obj.oracle.types Sorcery ~equal:Card.Card_type.equal
  in
  if is_inst_or_sorc then p.instants_sorceries_cast <- p.instants_sorceries_cast + 1;
  let is_artifact = not (lookup_def t face).is_planeswalker && List.mem face.types Artifact ~equal:Card.Card_type.equal in
  let is_enchantment =
    List.mem face.types Enchantment ~equal:Card.Card_type.equal
  in
  (* Spell colors follow the face on the stack, independently of what
     colors were actually spent to cast the spell. *)
  let has_color color =
    let matches = Card.Color.equal color in
    match (lookup_def t face).mana_cost_override with
    | None -> List.exists face.mana_cost.colored ~f:matches
    | Some cost ->
      List.exists cost.colored ~f:matches || List.exists cost.phyrexian ~f:matches
      || List.exists cost.hybrid ~f:(fun (a, b) -> matches a || matches b)
  in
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

let announce t stack_id ?prepared ~target ~target_rule choice =
  let target_versions = target_versions t target choice in
  t.stack <- List.map t.stack ~f:(fun item ->
    match item.kind with
    | Spell sp when Ids.Stack_item_id.equal item.stack_id stack_id ->
      { item with target; target_rule
      ; kind = Spell { sp with choice; target_versions; prepared } }
    | _ -> item)
;;

let announce_targets t stack_id ?prepared rule targets =
  let primary = List.hd targets in
  let choice =
    match List.drop targets 1 with
    | [] -> No_choice
    | targets -> Additional_targets { rule; targets }
  in
  announce t stack_id ?prepared ~target:primary ~target_rule:rule choice
;;

(* CR 601.2b–c. A modal spell cannot target itself. Keep the mode and its
   targets together while the caster answers the prompts, before mana is spent. *)
let choose_modes t ~seat ~stack_id ~is_instant ~header ~min ~max modes =
  let labels = List.map modes ~f:(fun (label, _, _) -> label) in
  choose t seat header ~min ~max labels (fun indices ->
    let chosen = List.map (List.sort indices ~compare:Int.compare) ~f:(List.nth_exn modes) in
    let prepared = Dsl.Effect.Sequence (List.map chosen ~f:(fun (_, _, e) -> e)) in
    let candidates =
      List.concat_map chosen ~f:(fun (_, spec, _) ->
        enumerate_targets_for_spec t ~caster:seat ~is_instant spec
        |> List.filter_opt
        |> List.filter ~f:(function
          | Stack_item id -> not (Ids.Stack_item_id.equal id stack_id)
          | _ -> true))
    in
    let target_rule =
      List.find_map chosen ~f:(fun (_, spec, _) ->
        Option.some_if (not (Target_spec.equal spec No_target)) spec)
      |> Option.value ~default:Target_spec.No_target
    in
    let set_targets = announce_targets t stack_id ~prepared target_rule in
    match chosen with
    | [ _, _, Target_cant_block_eot ] ->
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
            (List.find_exn t.stack ~f:(fun i -> Ids.Stack_item_id.equal sid i.stack_id)).card_name
        in
        choose_one t seat "Choose a target for the selected mode"
          (List.map candidates ~f:describe) (fun i -> set_targets [ List.nth_exn candidates i ]))
      else set_targets candidates)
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
  let discardable = List.filter p.hand ~f:(fun id ->
    not (Ids.Card_instance_id.equal id obj.id)
    && (not use_retrace || Card.Oracle_card.is_land (obj_exn t id).oracle)) in
  let extra_life = cmd_life + (if List.is_empty discardable
    then Option.value def.additional_life_or_discard ~default:0 else 0) in
  let payment_res =
    if pay_with_citadel_life
    then (
      let mv = Cr_mana_cost.mana_value (base_mana_cost t obj) in
      if p.life >= mv + extra_life
      then Ok (`Citadel (mv + extra_life))
      else Error "Not enough life for Bolas's Citadel")
    else (
      match solve_spell_payment t seat obj ~cost ~extra_life ~x:chosen_x ~leave_open with
      | Some plan -> Ok (`Mana (plan, extra_life))
      | None -> Error "Cannot pay mana cost while satisfying leave_open constraint")
  in
  let is_instant = List.mem obj.oracle.types Instant ~equal:Card.Card_type.equal in
  let modal =
    match def.spell_effect with
    | Modal { header; min_choices; max_choices; modes } when not use_overload ->
      Some (header, min_choices, max_choices, legal_modes t ~caster:seat ~is_instant modes)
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
    if use_flashback || (Zone.equal from_zone Graveyard && p.great_work_access)
    then obj.exile_instead_of_gy <- true;
    if from_cz then p.commander_casts <- p.commander_casts + 1;
    obj.cast_from_hand <- Zone.equal from_zone Hand;
    remove_from_zone t obj;
    obj.zone <- Stack;
    if use_overload && String.equal obj.oracle.name "Birgi, God of Storytelling" then
      obj.copy_of <- Some { obj.oracle with name = "Harnfel, Horn of Bounty"; types = [ Artifact ]
        ; mana_cost = Card.Mana_cost.make ~generic:4 [ R ]; power = None; toughness = None; keywords = [] };
    if use_overload && String.equal obj.oracle.name "Coveted Falcon" then (
      obj.face_down <- true;
      obj.copy_of <- Some { obj.oracle with name = "Face-down creature"; oracle_text = "Ward {2}"
        ; mana_cost = Card.Mana_cost.zero; types = [ Creature ]; keywords = []; color_identity = []
        ; power = Some 2; toughness = Some 2 });
    let face = Cr_object.current_face obj in
    obj.visibility <- (if obj.face_down then Only [ seat ] else Public);
    obj.controller <- seat;
    obj.timestamp <- next_ts t;
    let stack_id = t.next_stack_id in
    t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
    let item : stack_item =
      { stack_id
      ; origin_stack_id = stack_id
      ; controller = seat
      ; card_name = face.name
      ; oracle_text = face.oracle_text
      ; target_rule = (if use_overload then
                         (match def.spell_effect with Revival_revenge -> Opponent_player | _ -> No_target)
                       else Option.value def.aura_target ~default:def.spell_target)
      ; source_card_id = obj.id
      ; target
      ; kind =
          Spell
            { obj_id = obj.id
            ; use_overload
            ; x_value = chosen_x
            ; prepared = None
            ; choice = No_choice
            ; target_versions = target_versions t target No_choice
            ; is_copy = false
            }
      }
    in
    t.stack <- item :: t.stack;
    let select = announce t stack_id ~target ~target_rule:item.target_rule in
    let cards header ~min ~max spec filter finish =
      let ids = enumerate_targets_for_spec t ~caster:seat ~is_instant spec
        |> List.filter_map ~f:(function Some (Permanent id) when filter id -> Some id | _ -> None)
      in
      choose_cards t seat header ~min ~max ids (fun picks ->
        finish (List.map picks ~f:(fun id -> Action.Target.Permanent id)))
    in
    let eval = evaluate_battlefield t in
    (match def.spell_effect, target with
     | (Dawns_truce | Starfall_invocation), _ ->
       let opps = opponents_in_game t seat in
       choose_one t seat "Promise a gift?" ("No gift" :: List.map opps ~f:Seat.to_string)
         (fun i -> if i > 0 then select (Promised_gift (List.nth_exn opps (i - 1))))
     | Donate_target_to_opponent, _ ->
       let opps = enumerate_targets_for_spec t ~caster:seat Opponent_player |> List.filter_opt in
       choose_one t seat "Choose an opponent" (List.map opps ~f:(function
         | Player s -> Seat.to_string s | _ -> assert false))
         (fun i -> select (Additional_targets { rule = Opponent_player; targets = [ List.nth_exn opps i ] }))
     | Exchange_control_targets, Some (Permanent first) ->
       let a = Map.find_exn eval first in
       cards "Choose a second permanent sharing a type" ~min:1 ~max:1 Target_permanent (fun id ->
         not (Ids.Card_instance_id.equal id first)
         && List.exists a.types ~f:(fun ty ->
             List.mem (Map.find_exn eval id).types ty ~equal:Card.Card_type.equal))
         (fun targets -> select (Additional_targets { rule = Target_permanent; targets }))
     | Clever_concealment, _ ->
       cards "Choose nonland permanents to phase out" ~min:0 ~max:(List.length t.battlefield)
         Target_own_nonland_permanent (Fn.const true)
         (announce_targets t stack_id Target_own_nonland_permanent)
     | Deal_damage_to_target 2, Some first when String.equal obj.oracle.name "Forked Bolt" ->
       let others = enumerate_targets_for_spec t ~caster:seat Any_target |> List.filter_opt
         |> List.filter ~f:(fun c -> not (Action.Target.equal c first)) in
       let describe = function
         | Action.Target.Player s -> Seat.to_string s
         | Permanent id -> (Cr_object.current_face (obj_exn t id)).name
         | Stack_item _ -> assert false
       in
       choose_one t seat "Divide damage" ("Deal 2 to the first target" ::
         List.map others ~f:(fun c -> "Split with " ^ describe c))
         (fun i -> if i > 0 then select (Additional_targets
           { rule = Any_target; targets = [ List.nth_exn others (i - 1) ] }))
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
    let discard = ref None in
    let additional_life = ref 0 in
    let available_life () =
      let reserved =
        match !selected_payment with
        | `Citadel life -> life
        | `Mana (plan, life) -> life + plan.life_paid + plan.self_damage_taken
      in
      if p.teferis_protection_active then 0 else Int.max 0 (p.life - reserved)
    in
    after_choice t (fun () ->
      match payment with
      | `Mana (_, life) when List.mem def.extra_keywords Delve ~equal:Cr_keyword.equal
                            && not (List.is_empty p.graveyard) ->
        let candidates = List.filter p.graveyard ~f:(fun id ->
          not (Ids.Card_instance_id.equal id obj.id)) in
        let max = Int.min cost.generic (List.length candidates) in
        let solve count =
          let balance = Cr_mana_cost.reduce_generic cost count in
          solve_spell_payment ~delve_options:[] t seat obj ~cost:balance ~extra_life
            ~x:chosen_x ~leave_open
        in
        let min = List.find_exn (List.range 0 (max + 1)) ~f:(fun count ->
          Option.is_some (solve count)) in
        choose_cards t seat "Delve — exile cards for generic mana" ~min ~max candidates (fun ids ->
          let plan = Option.value_exn (solve (List.length ids)) in
          selected_payment := `Mana ({ plan with delve_exile = ids }, life))
      | _ -> ());
    after_choice t (fun () ->
      if use_retrace || (Option.is_some def.additional_life_or_discard && not (List.is_empty discardable))
      then (
        let life = Option.value def.additional_life_or_discard ~default:0 in
        let options = List.map discardable ~f:(fun id -> "Discard " ^ (obj_exn t id).oracle.name) in
        let options = if use_retrace || available_life () < life then options
                      else options @ [ sprintf "Pay %d life" life ] in
        choose_one t seat "Additional casting cost" options (fun i ->
          match List.nth discardable i with
          | Some id -> discard := Some id
          | None -> additional_life := life)));
    after_choice t (fun () ->
      if def.additional_pay_x_life
      then (
        let max_x = available_life () in
        let max_tough =
          Map.fold eval ~init:0 ~f:(fun ~key:_ ~data:ev acc ->
            if Evaluated_characteristics.is_creature ev
            then Int.max acc (Evaluated_characteristics.effective_toughness ev)
            else acc)
        in
        (* Recommend a nonlethal X first, while offering the full legal range. *)
        let default_x = Int.min (Int.max 0 (max_x - 1)) (if max_tough > 0 then max_tough else 3) in
        let x_options = default_x :: List.filter (List.range 0 (max_x + 1)) ~f:(fun v -> v <> default_x) in
        choose_one t seat (sprintf "%s: Choose X life to pay" obj.oracle.name)
          (List.map x_options ~f:(fun x -> sprintf "Pay %d life (X=%d)" x x))
          (fun i ->
            let x = List.nth_exn x_options i in
            additional_life := x;
            t.stack <- List.map t.stack ~f:(fun item ->
              match item.kind with
              | Spell sp when Ids.Stack_item_id.equal item.stack_id stack_id ->
                { item with kind = Spell { sp with x_value = x } }
              | _ -> item))));
    after_choice t (fun () ->
      (match !selected_payment with
       | `Citadel life_cost ->
         lose_life t seat life_cost ~reason:"Bolas's Citadel cast" ~is_payment:true ();
         obj.mana_spent_colors <- [];
         obj.mana_spent_total <- 0
       | `Mana (plan, life) ->
         execute_payment_plan t seat plan;
         additional_life := !additional_life + life;
         obj.mana_spent_colors <- plan.colors_spent;
         obj.mana_spent_total <- plan.total_mana_spent);
      Option.iter !discard ~f:(fun id ->
        ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard ~is_cost:true () : Zone.t));
      if !additional_life > 0 then
        lose_life t seat !additional_life ~reason:(obj.oracle.name ^ " additional cost") ~is_payment:true ());
    after_choice t (fun () ->
      let item = List.find_exn t.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id stack_id) in
      let target = item.target in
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
               ; kind = (match item.kind with
                   | Spell sp -> Spell { sp with is_copy = true }
                   | _ -> assert false)
               }
               :: t.stack;
            let candidates =
              enumerate_targets_for_spec t ~caster:seat ~is_instant item.target_rule
              |> List.filter_opt
            in
            if List.length candidates > 1 then
              t.pending_target_choices <- t.pending_target_choices
                @ [ copy_id, seat, obj.oracle.name ^ " (Storm copy)", candidates ];
            fire_triggers_for_event t ~event:On_magecraft ~controller_filter:(Seat.equal seat) ())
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
              ; card_name = face.name
              ; from_command_zone = from_cz
              ; target = event_target
              })
         : Ids.Event_seq.t);
      fire_spell_cast_triggers t ~caster:seat obj;
      check_ward_trigger t ~caster:seat ~target ~stack_id;
      (match item.kind with
       | Spell { choice; _ } ->
         List.iter (additional_targets choice) ~f:(fun target ->
           check_ward_trigger t ~caster:seat ~target:(Some target) ~stack_id)
       | _ -> ());
      if t.enable_talk && is_high_leverage_card face ~from_command_zone:from_cz
      then
        t.pending_talk
        <- Some
             ( High_leverage_stack { caster = seat; spell_name = face.name }
             , opponents_in_game t seat ));
    if Option.is_none t.pending_prompt then run_sbas_and_flush t;
    Ok ()
;;

(* Stack resolution *)

type target_check =
  | All_targets_illegal
  | Resolve of stack_item

(* CR 608.2b. Check the announced targets once before applying any effects.
   Never promote the second target into a missing first target's role. *)
let check_targets t (item : stack_item) =
  let is_legal ?(is_instant = false) spec target =
    Target_spec.equal spec No_target
    || List.mem (enumerate_targets_for_spec t ~caster:item.controller ~is_instant spec)
         (Some target) ~equal:(Option.equal Action.Target.equal)
  in
  match item.kind with
  | Spell sp ->
    let face = Cr_object.current_face (obj_exn t sp.obj_id) in
    let is_instant = List.mem face.types Instant ~equal:Card.Card_type.equal in
    let same_object = function
      | Action.Target.Permanent id ->
        Option.exists (List.Assoc.find sp.target_versions id ~equal:Ids.Card_instance_id.equal)
          ~f:(fun stamp -> Timestamp.equal stamp (obj_exn t id).timestamp)
      | Player _ | Stack_item _ -> true
    in
    let legal spec target = same_object target && is_legal ~is_instant spec target in
    let target = Option.filter item.target ~f:(legal item.target_rule) in
    let choice =
      match sp.choice with
      | Additional_targets { rule; targets } ->
        Additional_targets { rule; targets = List.filter targets ~f:(legal rule) }
      | (No_choice | Promised_gift _) as choice -> choice
    in
    let has_targets primary choice =
      Option.is_some primary || not (List.is_empty (additional_targets choice))
    in
    if has_targets item.target sp.choice && not (has_targets target choice)
    then All_targets_illegal
    else Resolve { item with target; kind = Spell { sp with choice } }
  | Triggered _ | Activated _ ->
    let legal =
      match item.target, item.kind with
      | None, _ | _, Triggered { eff = Deathmark (Some _); _ } -> true
      | Some target, Triggered { eff = Oath_land; affected_seat; _ } ->
        Option.exists affected_seat ~f:(fun upkeep ->
          List.mem (oath_targets t ~controller:item.controller ~upkeep) target
            ~equal:Action.Target.equal)
      | Some target, _ -> is_legal item.target_rule target
    in
    if legal then Resolve item else All_targets_illegal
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
    let deeds_ref = ref [] in
    let prev_ctx = t.resolving_stack_context in
    t.resolving_stack_context
    <- Some (item.origin_stack_id, item.controller, item.card_name, deeds_ref);
    let summary =
      Exn.protect
        ~f:(fun () ->
          match targets with
          | All_targets_illegal ->
            (match item.kind with
             | Spell { obj_id; is_copy = false; _ } ->
               ignore (move_object_to_zone t (obj_exn t obj_id) ~to_zone:Graveyard () : Zone.t)
             | _ -> ());
            "No legal targets remain"
          | Resolve item ->
          match item.kind with
          | Spell { obj_id; use_overload; x_value; prepared; choice; is_copy; _ } ->
            let obj = obj_exn t obj_id in
            let def = lookup_def t obj.oracle in
            if (not is_copy) && Card.Oracle_card.is_permanent obj.oracle
            then (
              Cr_engine_zones.enter_battlefield_object
                t
                obj
                ~controller:item.controller
                ~aura_target:
                  (if Option.is_some def.aura_target then item.target else None)
                ();
              (match def.overload with
               | Some (_, Offspring_token) when use_overload ->
                 queue_trigger t ~source_id:obj.id ~source_name:obj.oracle.name ~controller:item.controller
                   ~label:"Offspring" Offspring_token
               | Some (_, Warp_exile) when use_overload -> obj.chosen_label <- Some "Warp"
               | _ -> ());
              "Entered battlefield")
            else (
              let eff =
                if use_overload
                then (
                  match def.overload with
                  | Some (_, oe) -> oe
                  | None -> def.spell_effect)
                else Option.value prepared ~default:def.spell_effect
              in
              let msg =
                resolve_effect ~choice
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
          | Triggered { eff = Torrential_gearhulk_etb; _ } ->
            (match item.target with
             | Some (Permanent id) when List.mem (player t item.controller).graveyard id
                 ~equal:Ids.Card_instance_id.equal ->
               let inst = obj_exn t id in
               let def = lookup_def t inst.oracle in
               let targets =
                 match def.spell_effect with
                 | Modal { modes; min_choices; _ } when
                     List.length (legal_modes t ~caster:item.controller ~is_instant:true modes) < min_choices -> []
                 | _ -> enumerate_targets_for_spec t ~caster:item.controller ~is_instant:true def.spell_target
               in
               let describe = function
                 | None -> "Cast " ^ inst.oracle.name
                 | Some (Action.Target.Permanent id) -> (obj_exn t id).oracle.name
                 | Some (Player s) -> Seat.to_string s
                 | Some (Stack_item id) -> "Stack #" ^ Ids.Stack_item_id.to_string id
               in
               choose_one t item.controller "Cast the instant without paying its mana cost?"
                 ("Decline" :: List.map targets ~f:describe) (fun i ->
                   if i > 0 then (
                     inst.exile_instead_of_gy <- true;
                     match finish_cast_spell t ~seat:item.controller ~obj:inst ~from_zone:Graveyard
                             ~target:(List.nth_exn targets (i - 1)) ~use_overload:false ~use_flashback:false
                             ~use_retrace:false ~pay_with_citadel_life:false ~free_commander:true
                             ~leave_open:[] ~chosen_x:0 with
                     | Ok () -> ()
                     | Error _ -> inst.exile_instead_of_gy <- false))
             | _ -> ());
            "Torrential Gearhulk"
          (* CR 603.4. Recheck an intervening "if" before resolving. A
             creature that left and returned is a new object. *)
          | Triggered { source_id; intervening_if = Some (timestamp, condition); _ }
            when not (match find_obj t source_id with
              | Some obj when Timestamp.equal obj.timestamp timestamp ->
                check_trigger_condition t ~obj ~controller:item.controller condition
              | _ ->
                (* A trigger acting on its own source cannot affect a new
                   incarnation. Other effects can outlive the source. *)
                (match condition with Self_has_fewer_than_counters _ -> false | _ -> true)) ->
            "Intervening condition no longer met"
          | Triggered
              { source_id; label; eff; trigger_amount; affected_seat; optional_payment; _ }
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
    then after_choice t (fun () ->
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
         : Ids.Event_seq.t));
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

let finish_activate_ability t ~seat ~(obj : Cr_object.t)
    ~ability:(ab : Dsl.Activated_ability_def.t) ~payment ~target ~chosen_x =
  let cards = List.filter_map payment ~f:(function Pay_card id -> Some id | _ -> None) in
  let eff =
    match ab.eff, payment with
    | Activate_donation (kind, _), [ Choose_recipient seat ] ->
      Dsl.Effect.Activate_donation (kind, Some seat)
    | _ -> ab.eff
  in
  match ab.eff with
  | Crew required when List.sum (module Int) cards ~f:(crew_power t) < required ->
    reject t seat "Selected creatures have insufficient power to crew"
  | _ ->
    let p = player t seat in
    let life_cost = activation_life_cost p ab in
    (match solve_activation ~reserved:cards t seat obj ab ~x:chosen_x with
     | None -> reject t seat ("Cannot pay mana cost for " ^ obj.oracle.name ^ " — " ^ ab.label)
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
       (match ab.eff with
        | Crew _ -> List.iter cards ~f:(fun id -> (obj_exn t id).tapped <- true)
        | Mantle_pump -> untap_permanent t obj
        | Tap_enchanted_to_untap ->
          Option.iter obj.attached_to ~f:(fun id -> (obj_exn t id).tapped <- true)
        | Sorin_food | Nahiri_soldier | Tezzeret_plus_two -> Cr_object.add_counters obj Loyalty 2
        | _ ->
          let to_zone = if ab.cost.exile_gy_cards > 0 then Zone.Exile else Graveyard in
          List.iter cards ~f:(fun id ->
            ignore (move_object_to_zone t (obj_exn t id) ~to_zone ~is_cost:true () : Zone.t)));
       if ab.cost.sacrifice_self
       then
         ignore (move_object_to_zone t obj ~to_zone:Graveyard ~is_cost:true () : Zone.t);
       if Zone.equal obj.zone ab.from_zone then (
         obj.activated_this_turn <- obj.activated_this_turn + 1;
         if ab.once_per_turn || Dsl.Activated_ability_def.equal_timing ab.timing Boast then obj.used_abilities <- ab.label :: obj.used_abilities);
       match payment, eff with
       | _, Turn_face_up ->
         obj.face_down <- false;
         obj.copy_of <- None;
         obj.visibility <- Public;
         t.consecutive_passes <- 0;
         queue_trigger t ~controller:seat ~source_id:obj.id ~source_name:obj.oracle.name
           ~label:"Coveted Falcon — donate" ~target_spec:Opponent_player (Falcon_give []);
         run_sbas_and_flush t;
         Ok ()
       | _, Add_mana (symbol, amount)
         when Target_spec.equal ab.target No_target
              && not (Option.exists ab.cost.remove_counters ~f:(fun (kind, _) ->
                     Counter_kind.equal kind Loyalty)) ->
         (* CR 605.3b. Mana abilities resolve immediately, without priority. *)
         Mana_pool.add p.mana_pool symbol amount;
         t.consecutive_passes <- 0;
         run_sbas_and_flush t;
         Ok ()
       | [ Pay_mana_mode (other, recipient, symbol) ], _ ->
         Option.iter other ~f:(fun id -> (obj_exn t id).tapped <- true);
         Mana_pool.add (player t recipient).mana_pool symbol 1;
         t.consecutive_passes <- 0;
         run_sbas_and_flush t;
         Ok ()
       | _ ->
         let stack_id = t.next_stack_id in
         t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
         let item : stack_item =
           { stack_id
           ; origin_stack_id = stack_id
           ; controller = seat
           ; card_name = sprintf "%s (%s)" obj.oracle.name ab.label
           ; oracle_text = ab.label
           ; target_rule = ab.target
           ; source_card_id = obj.id
           ; target
           ; kind =
               Activated
                 { source_id = obj.id; label = ab.label; eff; x_value = chosen_x }
           }
         in
         t.stack <- item :: t.stack;
         t.consecutive_passes <- 0;
         check_ward_trigger t ~caster:seat ~target ~stack_id;
         run_sbas_and_flush t;
         Ok ())
;;

open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state
open Cr_engine_eval
open Cr_engine_zones
open Cr_engine_targeting
open Cr_engine_effects
module Dsl = Cr_card_dsl
module S = Stack_frame

(* ========================================================================= *)
let fire_spell_cast_triggers t ~caster ~item ~spent (plan : Dsl.Cast_plan.t) =
  let p = player t caster in
  let eval = evaluate_battlefield t in
  p.next_cast_keywords <- [];
  p.spells_cast_this_turn <- p.spells_cast_this_turn + 1;
  t.total_spells_cast_this_turn <- t.total_spells_cast_this_turn + 1;
  let face = plan.face.oracle in
  p.spells_cast_by_name <- Map.update p.spells_cast_by_name face.name ~f:(fun count ->
    1 + Option.value count ~default:0);
  let is_creature = Card.Oracle_card.is_creature face in
  if List.mem face.types Instant ~equal:Card.Card_type.equal
     || List.mem face.types Sorcery ~equal:Card.Card_type.equal
  then p.instants_sorceries_cast <- p.instants_sorceries_cast + 1;
  let extra = fire_spell t ~item ~spent in
  let repeat f = for _ = 0 to extra do f () done in
  (* CR 702.101a: Extort — whenever you cast a spell, each permanent you control with
     Extort triggers *)
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some o, Some ev
      when (not o.phased_out)
           && (not ev.abilities_removed)
           && Seat.equal ev.controller caster
           && Evaluated_characteristics.has_keyword ev Extort ->
      repeat (fun () -> queue_trigger
        t
        ~source_id:id
        ~source_name:ev.name
        ~controller:caster
        ~label:(ev.name ^ " Extort")
        ~optional_payment:(Some (Controller_may_pay_mana_to_resolve (Cr_mana_cost.make ~hybrid:[ W, B ] [])))
        (Core (Sequence [ Lose_life (Each Opponent, Const 1); Gain_life (Controller, Previous_count) ])))
    | _ -> ());
  if not is_creature
  then (
    (* Prowess creatures controlled by caster *)
    List.iter t.battlefield ~f:(fun id ->
      match Map.find eval id with
      | Some ev
        when Seat.equal ev.controller caster
             && Evaluated_characteristics.has_keyword ev Prowess ->
        repeat (fun () -> queue_trigger
          t
          ~source_id:id
          ~source_name:ev.name
          ~controller:caster
          ~label:(ev.name ^ " Prowess")
          ~subject:(Some (Permanent id))
          (Core (Apply_continuous
             { target = Event_permanent; mods = [ Modify_pt (Const 1, Const 1) ]
             ; duration = Until_end_of_turn })))
      | _ -> ()))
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
let choose_modes t (item : stack_item) ~header ~min ~max ~presentation modes =
  let seat = item.controller in
  (* CR 608.2c. A presentation choice can preserve recorded prompt indices without
     changing the printed order of resolution. *)
  let presented = List.mapi modes ~f:(fun i (label, _) -> i, label) in
  let presented =
    match presentation with
    | `Printed -> presented
    | `Reversed -> List.rev presented
  in
  choose
    t
    seat
    header
    ~min
    ~max
    (List.map presented ~f:snd)
    (Stack_choice (Modes (item, modes, List.map presented ~f:fst)))
;;

let rec choose_independent_target t (item : stack_item) (modes : S.modes) first =
  let label, body = List.nth_exn modes (Bool.to_int (Option.is_some first)) in
  let rule = Dsl.Effect.target (Core body) in
  let candidates = candidates_for_item t item rule in
  match candidates with
  | [] -> invalid_arg "No remaining legal targets for a chosen mode"
  | [ target ] -> bind_independent_target t item modes first target
  | _ ->
    choose_one t item.controller ("Choose a target — " ^ label)
      (List.map candidates ~f:(Cr_engine_copies.describe t ~viewer:(Some item.controller)))
      (Stack_choice (Independent_target (item, modes, first, candidates)))

and bind_independent_target t item modes first target =
  match first with
  | None -> choose_independent_target t item modes (Some target)
  | Some primary ->
    let rule = Dsl.Effect.target (Core (snd (List.nth_exn modes 1))) in
    announce
      t
      item.stack_id
      ~modes
      ~labels:(List.map modes ~f:fst)
      ~target:(Some primary)
      (Additional_targets { rule; targets = [ target ] })
;;

let choose_mode_targets t (item : stack_item) (modes : S.modes) presented indices =
  let seat = item.controller
  and stack_id = item.stack_id in
  let chosen =
    select presented indices
    |> List.sort ~compare:Int.compare
    |> List.map ~f:(List.nth_exn modes)
  in
  if List.length chosen = 2
     && List.for_all chosen ~f:(fun (_, body) -> Dsl.Effect.has_chosen_target (Core body))
  then choose_independent_target t item chosen None
  else
  let prepared = Dsl.Effect.Core (Sequence (List.map chosen ~f:snd)) in
  let target_rule = Dsl.Effect.target prepared in
  let candidates = candidates_for_item t item target_rule in
  let decision candidates =
    Stack_choice (Mode_targets (stack_id, chosen, target_rule, candidates))
  in
  match chosen with
  | [ ( _
      , ( Apply_continuous { target = One_or_two _; _ }
        | Counters (On_permanents (One_or_two _, _), _)
        | Set_status { target = One_or_two _; _ } ) )
    ] ->
    let ids =
      List.filter_map candidates ~f:(function
        | Permanent id -> Some id
        | _ -> None)
    in
    choose_cards
      t
      seat
      "Choose one or two creatures"
      ~min:1
      ~max:2
      ids
      (decision (List.map ids ~f:(fun id -> Action.Target.Permanent id)))
  | _ ->
    if List.length candidates > 1
    then (
      let describe = function
        | Action.Target.Permanent id ->
          format_object_for_viewer t ~viewer:(Some seat) id
        | Player s -> Seat.to_string s
        | Stack_item sid ->
          let item =
            List.find_exn t.stack ~f:(fun i -> Ids.Stack_item_id.equal sid i.stack_id)
          in
          if List.exists t.stack ~f:(fun other ->
               String.equal other.card_name item.card_name
               && not (Ids.Stack_item_id.equal other.stack_id sid))
          then (
            let target =
              match item.target with
              | Some (Player seat) -> " targeting " ^ Seat.to_string seat
              | Some (Permanent id) ->
                sprintf
                  " targeting #%d"
                  (Ids.Card_instance_id.to_int (projected_id t ~viewer:(Some seat) id))
              | Some (Stack_item id) ->
                sprintf " targeting stack #%d" (Ids.Stack_item_id.to_int id)
              | None -> ""
            in
            sprintf
              "%s (stack #%d)%s"
              item.card_name
              (Ids.Stack_item_id.to_int sid)
              target)
          else item.card_name
      in
      choose_one
        t
        seat
        "Choose a target for the selected mode"
        (List.map candidates ~f:describe)
        (decision candidates))
    else
      announce_targets
        t
        stack_id
        ~modes:chosen
        ~labels:(List.map chosen ~f:fst)
        target_rule
        candidates
;;

let announce_cast t (cast : S.cast) =
  let { S.seat; stack_id; plan; _ } = cast in
  let obj = obj_exn t plan.obj_id in
  let face = plan.face.oracle in
  let from_cz = Zone.equal plan.from_zone Command in
  let item =
    List.find_exn t.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id stack_id)
  in
  let target = item.target in
  (* CR 702.40a. Count earlier casts now, even if the resulting ability will have no
     copies to make. It stacks with other cast triggers. *)
  List.iter (cast_keywords t seat plan) ~f:(function
    | Cascade ->
      (* CR 702.85. Each trigger uses the original mana value even if the
         spell has left the stack. The spell cast here resolves before the
         next cascade trigger, and it was cast from exile. *)
      let filter = Object_filter.And [ Not (Has_type Land); Mana_value (Lt, Trigger_amount) ] in
      queue_trigger t ~source_id:obj.id ~source_name:item.card_name ~controller:seat
        ~label:(item.card_name ^ " (Cascade)") ~trigger_amount:(Dsl.Cast_plan.mana_value plan)
        (Core (Sequence
          [ Move_object (Exile_top (Controller, `Until filter))
          ; Cast_now { from_zone = `Last_exiled_bottom_rest; filter
                     ; cost = Cr_mana_cost.zero; put_lands = false }
          ]))
    | (Storm | Gravestorm) as keyword ->
      let label, count =
        if Cr_keyword.equal keyword Gravestorm
        then "Gravestorm", t.permanents_to_graveyard_this_turn
        else "Storm", t.total_spells_cast_this_turn
      in
      queue_trigger
        t
        ~source_id:obj.id
        ~source_name:item.card_name
        ~controller:seat
        ~label:(sprintf "%s (%s)" item.card_name label)
        ~event_spell:(item, Some keyword)
        ~trigger_amount:count
        (Core (Copy_spell { spell = `Event_spell; count = Trigger_amount }))
    | _ -> ());
  (* CR 702.153. A paid casualty trigger survives sacrificing the
     permanent that granted the ability, and keeps the announced spell. *)
  for _ = 1 to cast.casualty_paid do
    queue_trigger t ~source_id:obj.id ~source_name:item.card_name ~controller:seat
      ~label:(item.card_name ^ " (Casualty)") ~event_spell:(item, None)
      (Core (Copy_spell { spell = `Event_spell; count = Const 1 }))
  done;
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
  fire_spell_cast_triggers t ~caster:seat ~item ~spent:cast.payment.total_mana_spent plan;
  List.stable_dedup (Option.to_list target @ additional_targets item.choice) ~compare:Action.Target.compare
  |> List.iter ~f:(fun target ->
    check_ward_trigger t ~caster:seat ~target:(Some target) ~stack_id);
  if t.enable_talk && is_high_leverage_card face ~from_command_zone:from_cz
  then
    t.pending_talk
    <- Some
         ( High_leverage_stack { caster = seat; spell_name = face.name }
         , opponents_in_game t seat )
;;

let shares_commander_type t seat (plan : Dsl.Cast_plan.t) =
  let module E = Evaluated_characteristics in
  let _, spell = proposed_spell t ~controller:seat (obj_exn t plan.obj_id) plan.face in
  let overlap (a : E.t) b =
    List.exists a.subtypes ~f:(function
      | Creature_type s | Artifact_creature_type s -> E.has_creature_type b s
      | _ -> false)
  in
  E.is_creature spell
  && List.exists (player t seat).commanders ~f:(fun (id, _) ->
    let commander = characteristics t (obj_exn t id) in
    (spell.all_creature_types && commander.all_creature_types)
    || overlap spell commander
    || overlap commander spell)
;;

let commit_cast t (cast : S.cast) orders =
  let { S.seat
      ; stack_id
      ; plan
      ; payment
      ; life_payments
      ; extra
      ; x_life
      ; retrace_land
      ; discard
      ; additional_life
      ; _
      }
    =
    cast
  in
  let obj = obj_exn t plan.obj_id in
  let additional = Cr_object.physical_name obj ^ " additional cost" in
  let reason =
    match plan.alt_cost with
    | Some Bolas_citadel_life -> "Bolas's Citadel cast"
    | _ -> additional
  in
  List.iter payment.activations ~f:(fun activation ->
    let n = activation.scry_on_spend in
    if n > 0 && shares_commander_type t seat plan then (
      let source = obj_exn t activation.source_id in
      queue_trigger t ~source_id:source.id ~source_name:(characteristics t source).name
        ~controller:seat ~label:(sprintf "Scry %d" n) (Core (Look_at (Scry n)))));
  execute_payment_plan t seat payment;
  if not (List.is_empty cast.sacrifices) then
    pay_sacrifices t (List.map cast.sacrifices ~f:(obj_exn t)) orders;
  List.iter life_payments ~f:(fun amount ->
    lose_life t seat amount ~reason ~is_payment:true ());
  Option.iter extra.life_or_discard ~f:(fun life ->
    let label =
      if Option.is_some discard then "Discard a card" else sprintf "Pay %d life" life
    in
    t.stack
    <- List.map t.stack ~f:(fun item ->
         if Ids.Stack_item_id.equal item.stack_id stack_id
         then { item with announcements = item.announcements @ [ label ] }
         else item));
  (match plan.face.kind, plan.copy_card with
   | Prepared_spell, _ | _, true ->
     t.stack <- List.map t.stack ~f:(fun item ->
       match item.kind with
       | Spell { plan; _ } when Ids.Stack_item_id.equal item.stack_id stack_id ->
         { item with kind = Spell { plan; origin = Cast_copy payment.colors_spent } }
       | _ -> item)
   | _ ->
     obj.mana_spent_colors <- payment.colors_spent;
     obj.mana_spent_total <- payment.total_mana_spent);
  let validate_hand_discard ~require_land id =
    match find_obj t id with
    | Some card when Zone.equal card.zone Hand && Seat.equal card.owner seat ->
      if require_land && not (Evaluated_characteristics.is_land (characteristics t card))
      then failwith "Retrace payment card is not a land";
      card, Zone.Graveyard
    | Some _ | None -> failwith "Cast discard payment card is not in caster's hand"
  in
  if Option.is_some extra.retrace_lands && Option.is_none retrace_land
  then failwith "Missing required Retrace land payment";
  if extra.discard_required
     && Option.is_none extra.life_or_discard
     && Option.is_none discard
  then failwith "Missing required discard casting payment";
  let hand_discards =
    List.filter_opt
      [ Option.map retrace_land ~f:(validate_hand_discard ~require_land:true)
      ; Option.map discard ~f:(validate_hand_discard ~require_land:false)
      ]
  in
  move_cards t ~is_cost:true hand_discards;
  if x_life > 0 then lose_life t seat x_life ~reason:additional ~is_payment:true ();
  if additional_life > 0
  then lose_life t seat additional_life ~reason:additional ~is_payment:true ();
  if not (defer_if_suspended t (Stack_step (Announce_cast cast)))
  then announce_cast t cast
;;

let discard_options t ids =
  List.map ids ~f:(fun id ->
    sprintf
      "Discard %s (#%d)"
      (Cr_object.physical_name (obj_exn t id))
      (Ids.Card_instance_id.to_int id))
;;

(* Re-solve each optional payment. A pain land in the initial plan need not prevent
   choosing to pay life if a Treasure could be spent instead. *)
let solve_cast ?improvise ?improvise_bound t (cast : S.cast) ~delve ~life =
  let cost = Cr_mana_cost.reduce_generic cast.cost delve in
  let extra_life =
    List.sum (module Int) cast.life_payments ~f:Fn.id
    + cast.extra.required_life
    + cast.x_life
    + life
  in
  solve_spell_payment
    ~reserved:cast.sacrifices ?improvise ?improvise_bound ~delve_options:[]
    t
    cast.seat
    (obj_exn t cast.plan.obj_id)
    ~face:cast.plan.face
    ~cost
    ~extra_life
    ~leave_open:cast.leave_open
;;

let finish_cost_choices t (cast : S.cast) =
  let victims = List.map cast.sacrifices ~f:(obj_exn t) in
  if not (prepare_sacrifice_cost t ~source_name:cast.plan.face.oracle.name (Spell cast) victims)
  then commit_cast t cast []
;;

let pay_life_or_discard t (cast : S.cast) =
  let candidates =
    List.filter cast.extra.discardable ~f:(fun id ->
      not (Option.exists cast.retrace_land ~f:(Ids.Card_instance_id.equal id)))
  in
  match cast.extra.life_or_discard, candidates with
  | None, [] when cast.extra.discard_required ->
    failwith "Additional discard casting cost has no eligible card in hand"
  | None, _ :: _ when cast.extra.discard_required ->
    choose_one t cast.seat "Additional casting cost" (discard_options t candidates)
      (Stack_choice (Life_or_discard (cast, candidates, None)))
  | Some life, _ :: _ ->
    let delve_exile = cast.payment.delve_exile in
    let payment =
      solve_cast ~improvise:cast.payment.improvise_tap t cast ~delve:(List.length delve_exile) ~life
      |> Option.map ~f:(fun plan -> { plan with delve_exile })
    in
    let options =
      discard_options t candidates
      @ Option.to_list (Option.map payment ~f:(fun _ -> sprintf "Pay %d life" life))
    in
    choose_one
      t
      cast.seat
      "Additional casting cost"
      options
      (Stack_choice (Life_or_discard (cast, candidates, payment)))
  | _ -> finish_cost_choices t cast
;;

let pay_retrace t (cast : S.cast) =
  match cast.extra.retrace_lands with
  | None -> pay_life_or_discard t cast
  | Some [] -> failwith "Retrace requires a land in hand to discard"
  | Some lands ->
    choose_one
      t
      cast.seat
      "Additional casting cost"
      (discard_options t lands)
      (Stack_choice (Retrace (cast, lands)))
;;

let pay_improvise t (cast : S.cast) =
  let delve = List.length cast.payment.delve_exile in
  let generic = cast.cost.generic - delve in
  let candidates =
    if generic <= 0 then []
    else improvise_candidates t cast.seat (obj_exn t cast.plan.obj_id) ~face:cast.plan.face
  in
  let suggested = cast.payment.improvise_tap in
  (* The solver supplies one feasible payment. Probe each side of that
     witness with monotone bounds, never enumerating artifact subsets. *)
  let rec first lo hi feasible =
    if lo >= hi then lo else (
      let mid = lo + ((hi - lo) / 2) in
      if feasible mid then first lo mid feasible else first (mid + 1) hi feasible)
  in
  let possible improvise_bound =
    Option.is_some (solve_cast ~improvise_bound t cast ~delve ~life:0)
  in
  let n = List.length suggested in
  let upper = Int.min generic (List.length candidates) in
  let min = first 0 n (fun i -> possible (`At_most i)) in
  let max = upper - first 0 (upper - n) (fun i -> possible (`At_least (upper - i))) in
  if max = 0 || min = List.length candidates then pay_retrace t cast
  else
    choose_cards ~suggested t cast.seat "Improvise — tap artifacts for generic mana"
      ~min ~max candidates (Stack_choice (Improvise (cast, candidates)))
;;

let pay_delve t (cast : S.cast) =
    let def = lookup_def t cast.plan.face.oracle in
    let candidates = (player t cast.seat).graveyard in
    if List.mem def.extra_keywords Delve ~equal:Cr_keyword.equal
       && (not (List.is_empty candidates))
       && cast.cost.generic > 0
    then (
      let max = Int.min cast.cost.generic (List.length candidates) in
      let min =
        List.find_exn
          (List.range 0 (max + 1))
          ~f:(fun delve -> Option.is_some (solve_cast t cast ~delve ~life:0))
      in
      choose_cards
        t
        cast.seat
        "Delve — exile cards for generic mana"
        ~min
        ~max
        candidates
        (Stack_choice (Delve (cast, candidates))))
    else pay_improvise t cast
;;

(* The creature is reserved for this additional cost. It can tap to pay
   mana first but cannot be sacrificed again, including for mana. *)
let casualty_payment t (cast : S.cast) id =
  let extra_life =
    List.sum (module Int) cast.life_payments ~f:Fn.id + cast.extra.required_life + cast.x_life
  in
  solve_spell_payment ~reserved:(id :: cast.sacrifices) t cast.seat (obj_exn t cast.plan.obj_id)
    ~face:cast.plan.face ~cost:cast.cost ~extra_life ~leave_open:cast.leave_open
;;

let rec offer_casualty t (cast : S.cast) = function
  | [] -> pay_delve t cast
  | power :: rest ->
    let eval = evaluate_battlefield t in
    let candidates =
      List.filter t.battlefield ~f:(fun id ->
        let obj = obj_exn t id in
        let ev = Map.find_exn eval id in
        not obj.phased_out
        && Seat.equal ev.controller cast.seat
        && Evaluated_characteristics.is_creature ev
        && Evaluated_characteristics.effective_power ev >= power
        && not (List.mem cast.sacrifices id ~equal:Ids.Card_instance_id.equal)
        && Option.is_some (casualty_payment t cast id))
    in
    if List.is_empty candidates then offer_casualty t cast rest
    else
      choose_cards t cast.seat
        (sprintf "Casualty %d — sacrifice a creature to copy %s, or choose none"
           power cast.plan.face.oracle.name)
        ~min:0 ~max:1 candidates (Stack_choice (Pay_casualty (cast, rest, candidates)))
;;

let pay_cast t (cast : S.cast) =
  if not (defer_if_suspended t (Stack_step (Pay_cast cast)))
  then
    let instances = List.filter_map (cast_keywords t cast.seat cast.plan) ~f:(function
      | Casualty power -> Some power
      | _ -> None)
    in
    offer_casualty t cast instances
;;

let finish_cast_spell t ~seat ~(plan : Dsl.Cast_plan.t) ~leave_open ~sacrifices =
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
  let cost = match extra.sacrifice_reduction with
    | None -> cost
    | Some (generic, _) -> Cr_mana_cost.reduce_generic cost (generic * List.length sacrifices)
  in
  let payment_res =
    match solve_spell_payment ~reserved:sacrifices t seat obj ~face:selected ~cost ~extra_life ~leave_open with
    | Some plan -> Ok plan
    | None -> Error "Cannot pay mana cost while satisfying leave_open constraint"
  in
  let is_instant = List.mem face.types Instant ~equal:Card.Card_type.equal in
  let modal =
    match body with
    | Core (Modal { header; presentation; min_choices; max_choices; modes }) ->
      Some
        ( header, presentation
        , min_choices
        , max_choices
        , legal_modes t ~caster:seat ~is_instant ~obj_id:obj.id ?x:plan.chosen_x modes )
    | _ -> None
  in
  match payment_res, modal with
  | Error err, _ -> Error err
  | _, Some (_, _, min, _, modes) when List.length modes < min ->
    Error "Not enough legal modes to cast this spell"
  | Ok payment, _ ->
    p.standing_yield <- None;
    t.pending_prompt <- None;
    t.pending_internal_choices <- [];
    let prepared = match selected.kind with Prepared_spell -> true | _ -> false in
    if prepared then set_prepared t obj false
    else if not plan.copy_card then (
      (* CR 702.34a. A graveyard spell can have both permissions. Record
         which one was actually used, even if it was cast for the same cost. *)
      (match plan.alt_cost with
       | Some (Flashback _) -> obj.stack_exit <- Exile_on_exit
       | _ -> obj.stack_exit <- plan.stack_exit);
      if from_cz then
        p.commander_casts <- Map.set p.commander_casts ~key:obj.id
          ~data:(casts_from_command p obj.id + 1);
      obj.cast_from_hand <- Zone.equal from_zone Hand;
      remove_from_zone t obj;
      retire_public_id t obj;
      obj.zone <- Stack;
      obj.face_down <- false;
      obj.counters <- Counter_kind.Map.empty;
      (* A decoded primary face need not share storage with the original.
         Split front faces still supply their own characteristics. *)
      (match selected.kind with
       | Primary when Card.Oracle_card.equal face (off_battlefield_face obj) -> ()
       | Prepared_spell -> assert false
       | Primary | Split_half | Adventure_spell | Mdfc_back -> obj.copy_of <- Some (Printed_characteristics.of_oracle face)
       | Face_down_disguise ->
         obj.face_down <- true;
         obj.copy_of <- Some (Printed_characteristics.of_oracle face));
      obj.visibility <- (if obj.face_down then Only [ seat ] else Public);
      obj.controller <- seat;
      obj.timestamp <- next_ts t;
      if obj.face_down then assign_public_id t obj);
    let stack_id = t.next_stack_id in
    t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
    (* CR 202.3d–e, 707.10. Preserve the chosen face and X for copies,
       independently of the total payment. *)
    let printed = selected.printed in
    let announcements =
      let alternative = Option.map plan.alt_cost ~f:(function
        | Bolas_citadel_life ->
          sprintf "Bolas's Citadel, pay %d life" (Cr_mana_cost.mana_value printed)
        | For_mana cost -> "For " ^ Cr_mana_cost.to_string cost
        | Free_if_commander | Without_paying_mana_cost -> "Without paying its mana cost"
        | Suspend _ -> "Suspend"
        | Foretell _ -> "Foretell"
        | Flashback _ -> "Flashback"
        | Disguise _ -> "Disguise"
        | Warp _ -> "Warp"
        | Overload _ -> "Overload")
      in
      List.filter_opt [ Option.some_if plan.copy_card "Card copy"; Option.some_if prepared "Prepared"; Option.map plan.chosen_x ~f:(sprintf "X = %d"); alternative ]
      @ List.filter_map plan.additional_costs ~f:(function
          | Offspring _ -> Some "Offspring"
          | Kicker _ -> Some "Kicked"
          | Discard_card -> Some "Discard a card"
          | Retrace_discard_land -> Some "Retrace"
          | Sacrifice_for_reduction _ -> Some (sprintf "Sacrificed %d" (List.length sacrifices))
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
      ; kind = Spell { plan; origin = (if prepared || plan.copy_card then Cast_copy [] else Cast_card) }
      }
    in
    t.stack <- item :: t.stack;
    let cards header ~min ~max ~primary spec filter =
      let ids = candidates_for_item t item spec
        |> List.filter_map ~f:(function Permanent id when filter id -> Some id | _ -> None)
      in
      let targets = List.map ids ~f:(fun id -> Action.Target.Permanent id) in
      let decision =
        if primary then S.All_targets (stack_id, spec, targets) else Other_targets (item, spec, targets)
      in
      if List.is_empty ids then (if primary then announce_targets t stack_id spec [])
      else choose_cards t seat header ~min ~max ids (Stack_choice decision)
    in
    let eval = evaluate_battlefield t in
    (match body, target with
     | Special (Dawns_truce | Starfall_invocation), _ ->
       let opps = opponents_in_game t seat in
       choose_one t seat "Promise a gift?" ("No gift" :: List.map opps ~f:Seat.to_string)
         (Stack_choice (Gift (item, opps)))
     | Core (Change_control { control = Give (#Target_spec.permanent, who); _ }), _ ->
       let rule = (who :> Target_spec.t) in
       let opps = enumerate_targets_for_spec t ~caster:seat rule |> List.filter_opt in
       let header = if Target_spec.equal rule (`Player Opponent) then "Choose an opponent" else "Choose a player" in
       choose_one t seat header (List.map opps ~f:(function
         | Player s -> Seat.to_string s | _ -> assert false))
         (Stack_choice (Other_targets (item, rule, opps)))
     | _, Some (Permanent first) when Option.is_some (Dsl.Effect.secondary_target body) ->
       let rule = Option.value_exn (Dsl.Effect.secondary_target body) in
       cards "Choose the second target" ~primary:false ~min:1 ~max:1 rule
         (fun id -> not (Ids.Card_instance_id.equal id first))
     | Core (Change_control { control = Exchange filter; _ }), Some (Permanent first) ->
       let a = Map.find_exn eval first in
       cards "Choose a second permanent sharing a type" ~primary:false ~min:1 ~max:1 (filter :> Target_spec.t) (fun id ->
         not (Ids.Card_instance_id.equal id first)
         && List.exists a.types ~f:(fun ty ->
             List.mem (Map.find_exn eval id).types ty ~equal:Card.Card_type.equal))
     | Core (Move_object (From_graveyard_up_to (spec, max))), _ ->
       cards (sprintf "Return up to %d cards from your graveyard" max)
         ~primary:true ~min:0 ~max (spec :> Target_spec.t) (Fn.const true)
     | Core (Apply_continuous { target = One_or_two spec; _ }
            | Counters (On_permanents (One_or_two spec, _), _)
            | Set_status { target = One_or_two spec; _ }), Some (Permanent first) ->
       cards "Choose a second creature, or keep just the first" ~primary:false ~min:0 ~max:1
         (spec :> Target_spec.t) (fun id -> not (Ids.Card_instance_id.equal id first))
     | Special Clever_concealment, _ ->
       cards "Choose nonland permanents to phase out" ~primary:true ~min:0 ~max:(List.length t.battlefield)
         (`Permanent (Object_filter.And [ Controlled_by You; Not (Has_type Land) ])) (Fn.const true)
     | Core (Deal_damage (Divide_between_two spec, Const 2)), Some first ->
       let rule = (spec :> Target_spec.t) in
       let others = candidates_for_item t item rule
         |> List.filter ~f:(fun c -> not (Action.Target.equal c first)) in
       let describe = function
         | Action.Target.Player s -> Seat.to_string s
         | Permanent id -> format_object_for_viewer t ~viewer:(Some seat) id
         | Stack_item _ -> assert false
       in
       choose_one t seat "Divide damage" ("Deal 2 to the first target" ::
         List.map others ~f:(fun c -> "Split with " ^ describe c))
         (Stack_choice (Divide (item, rule, others)))
     | _ -> ());
    Option.iter modal ~f:(fun (header, presentation, min, max, modes) ->
      let max =
        if List.mem def.statics Extra_modes_with_commander ~equal:Dsl.Static_def.equal &&
           not (Map.existsi eval ~f:(fun ~key:id ~data:ev ->
             Seat.equal ev.controller seat && (obj_exn t id).is_commander))
        then 1 else max
      in
      choose_modes t item ~header ~min ~max ~presentation modes);
    (* CR 601.2b–h. Finish all cost choices before mutating mana sources,
       life totals or other zones. In particular, a spent Treasure must not
       sit in a graveyard while waiting for the player to announce X. *)
    pay_cast t { seat; stack_id; plan; cost; sacrifices; casualty_paid = 0; leave_open; payment; life_payments; extra; x_life
               ; retrace_land = None; discard = None; additional_life = extra.required_life };
    if Option.is_none t.pending_prompt then run_sbas_and_flush t;
    Ok ()
;;

(* ========================================================================= *)
(* Spell Casting & Ability Activation *)
(* ========================================================================= *)

let activation_cards t payment =
  let cards =
    List.filter_map payment ~f:(function
      | Pay_card id -> Some id
      | _ -> None)
  in
  let selected = List.map cards ~f:(obj_exn t) in
  let from zone = List.filter selected ~f:(fun card -> Zone.equal card.zone zone) in
  let permanents = from Battlefield
  and discards = from Hand
  and exiles = from Graveyard in
  cards, permanents, discards, exiles
;;

let commit_activation t (activation : S.activation) orders =
  let { S.seat; plan; mana; payment } = activation in
  let { obj_id; kind; ability = ab; targets; chosen_x } = plan in
  let target = Dsl.Bound_targets.primary targets in
  let obj = obj_exn t obj_id in
  let from_hand =
    match kind with
    | Cycling | Channel -> true
    | Printed _ | Granted | Turn_face_up -> false
  in
  let cards, permanents, discards, exiles = activation_cards t payment in
  (* CR 602.2b, 601.2c. Targets are chosen before paying costs, even when a targeted
     object or the source itself will be sacrificed. *)
  let source = track_source obj in
  let source_name = Cr_object.name obj in
  let target_rule, target, choice =
    match Dsl.Effect.recipient_choice ab.body, payment with
    | Some (source, who), [ Choose_recipient recipient ] ->
      let rule = (who :> Target_spec.t) in
      let player = Action.Target.Player recipient in
      (match source with
       | `Self -> rule, Some player, No_choice
       | #Target_spec.permanent ->
         ( Dsl.Effect.target ab.body
         , target
         , Additional_targets { rule; targets = [ player ] } ))
    | _ ->
      let choice =
        match Dsl.Effect.secondary_target ab.body with
        | None -> No_choice
        | Some rule -> Additional_targets { rule; targets = Dsl.Bound_targets.additional targets }
      in
      Dsl.Effect.target ab.body, target, choice
  in
  let target_versions = target_versions t target choice in
  let eff = ab.body in
  let p = player t seat in
  let life_cost = activation_life_cost p ab in
  p.standing_yield <- None;
  t.pending_prompt <- None;
  t.pending_internal_choices <- [];
  execute_payment_plan t seat mana;
  if ab.cost.tap_self then (
    obj.tapped <- true;
    match ab.body with
    | Core (Add_mana _) ->
      let eval = evaluate_battlefield t in
      List.iter (mana_on_tap t ~eval obj (Map.find_exn eval obj.id))
        ~f:(fun symbol -> Mana_pool.add p.mana_pool symbol 1)
    | _ -> ());
  if life_cost > 0
  then
    lose_life
      t
      seat
      life_cost
      ~reason:(Cr_object.physical_name obj ^ " activation")
      ~is_payment:true
      ();
  (match ab.cost.remove_counters with
   | Some (ck, n) -> ignore (Cr_object.remove_counters obj ck n : int)
   | None -> ());
  let taps = Option.is_some ab.cost.crew || Option.is_some ab.cost.tap_matching in
  if taps then List.iter cards ~f:(fun id -> (obj_exn t id).tapped <- true);
  if ab.cost.untap_self then untap_permanent t obj;
  if Option.is_some ab.cost.tap_attached
  then Option.iter obj.attached_to ~f:(fun id -> (obj_exn t id).tapped <- true);
  if ab.cost.add_loyalty > 0 then add_counters t [ obj ] Loyalty ab.cost.add_loyalty;
  (* A sacrifice used to pay an activation is the first previous result
     for its body. Freeze characteristics before moving any member. *)
  let paid =
    if taps || Option.is_none ab.cost.sacrifice_matching then None
    else
      let before = evaluate_battlefield t in
      let objects = List.map permanents ~f:(fun card ->
        { card with id = card.id }, Map.find_exn before card.id)
      in
      Some { Eval_filter.objects; decliners = []; maximum = 0; excess_damage = false; count = List.length objects; controller = None; mana_value = 0; power = 0 }
  in
  if not taps then pay_sacrifices t permanents orders;
  move_cards
    t
    ~is_cost:true
    (List.map discards ~f:(fun card -> card, Zone.Graveyard)
     @ List.map exiles ~f:(fun card -> card, Zone.Exile));
  if ab.cost.sacrifice_self then fire_sacrificed t ~before:(evaluate_battlefield t) obj;
  if ab.cost.sacrifice_self || from_hand
  then
    ignore
      (move_object_to_zone t obj ~to_zone:Graveyard ~is_cost:true ~activating:source ()
       : Zone.t);
  if Zone.equal obj.zone ab.from_zone
  then (
    obj.activated_this_turn <- obj.activated_this_turn + 1;
    match kind with
    | Printed i
      when ab.once_per_turn || Dsl.Activated_ability_def.equal_timing ab.timing Boast ->
      obj.used_abilities <- i :: obj.used_abilities
    | Printed _ | Granted | Cycling | Channel | Turn_face_up -> ());
  match kind, payment, eff with
  | Turn_face_up, _, _ ->
    let faces = turn_up_rules t obj in
    obj.face_down <- false;
    obj.refreshed_timestamp <- Some (next_ts t);
    obj.copy_of <- None;
    (* Continuous subtype grants survive the face change (CR 708.8). *)
    obj.visibility <- Public;
    t.consecutive_passes <- 0;
    (match faces with
     | Disguisable { when_turned_up; _ } ->
       Option.iter when_turned_up ~f:(fun (label, body) ->
         queue_trigger
           t
           ~controller:seat
           ~source_id:obj.id
           ~source_name:(Cr_object.physical_name obj)
           ~label
           body)
     | Single | Transforming _ | Split _ | Modal_spell _ | Adventure _ | Prepare _ | Modal_land _ ->
       failwith "Only a disguised face can turn face up");
    run_sbas_and_flush t
  | ( _
    , [ Pay_mana_mode (other, recipient, symbol) ]
    , Core (Add_mana { amount; retention; _ }) ) ->
    Option.iter other ~f:(fun id -> (obj_exn t id).tapped <- true);
    let ctx =
      filter_context
        ~source:(filter_source t source)
        ?x:chosen_x
        t
        ~eval:(evaluate_battlefield t)
        ~controller:seat
    in
    Mana_pool.add
      ~retention
      (player t recipient).mana_pool
      symbol
      (Eval_filter.quantity ctx ~controller:seat amount);
    t.consecutive_passes <- 0;
    run_sbas_and_flush t
  | _, _, Core (Add_mana _)
    when (not from_hand)
         && Target_spec.equal target_rule `No_target
         && ab.cost.add_loyalty = 0
         && not
              (Option.exists ab.cost.remove_counters ~f:(fun (kind, _) ->
                 Counter_kind.equal kind Loyalty)) ->
    (* CR 605.3b. Mana abilities resolve immediately. This includes choosing how to divide
       the output among several colors. *)
    ignore
      (resolve_effect
         t
         ~controller:seat
         ~source_id:obj.id
         ~source_name
         ~target:None
         ~chosen_x
         ~trigger_amount:0
         ~affected_seat:None
         eff
       : string);
    t.consecutive_passes <- 0;
    run_sbas_and_flush t
  | _ ->
    let stack_id = t.next_stack_id in
    t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
    let item : stack_item =
      { stack_id
      ; origin_stack_id = stack_id
      ; announcements = Option.to_list (Option.map chosen_x ~f:(sprintf "X = %d"))
      ; controller = seat
      ; card_name = sprintf "%s (%s)" source_name ab.label
      ; oracle_text =
          (match kind with
           | Cycling -> "Draw a card"
           | Printed _ | Granted | Channel | Turn_face_up -> ab.label)
      ; target_rule
      ; source_card_id = obj.id
      ; target
      ; choice
      ; target_versions
      ; kind =
          Activated
            { source
            ; label = ab.label
            ; resolution_text = ab.resolution_text
            ; paid
            ; eff
            ; chosen_x
            }
      }
    in
    t.stack <- item :: t.stack;
    t.consecutive_passes <- 0;
    check_ward_trigger t ~caster:seat ~target ~stack_id;
    List.iter (additional_targets choice) ~f:(fun target ->
      check_ward_trigger t ~caster:seat ~target:(Some target) ~stack_id);
    run_sbas_and_flush t
;;

let finish_activate_ability ?(leave_open = []) t ~seat ~(plan : activation_plan) ~payment =
  let obj = obj_exn t plan.obj_id in
  let ab = plan.ability in
  let cards, permanents, discards, exiles = activation_cards t payment in
  let plan, matching =
    match ab.cost.sacrifice_matching with
    | None -> plan, 0
    | Some { count = `Fixed n; _ } -> plan, n
    | Some { count = `X; _ } ->
      let n = List.length permanents in
      { plan with chosen_x = Some n }, n
  in
  let required_permanents =
    match ab.cost.crew with
    | None when Option.is_some ab.cost.tap_matching -> List.length cards
    | Some _ -> List.length cards
    | None ->
      ab.cost.sacrifice_creatures
      + ab.cost.sacrifice_artifacts
      + ab.cost.sacrifice_nonlands
      + Bool.to_int (Option.is_some ab.cost.sacrifice_token_named)
      + matching
  in
  match ab.cost.crew with
  (* CR 601.2h. An equal number of cards from the wrong zone cannot substitute for a cost.
     Validate before committing mana or life. *)
  | _
    when List.length discards <> Bool.to_int ab.cost.discard_card
         || List.length exiles <> ab.cost.exile_gy_cards
         || List.length permanents <> required_permanents ->
    Error "Select the required cards for each activation cost"
  | _ when Option.exists ab.cost.sacrifice_matching ~f:(fun s -> s.different_names)
           && List.length permanents <> Set.length (String.Set.of_list
                (List.map permanents ~f:(fun c -> (characteristics t c).name))) ->
    Error "The sacrificed permanents must have different names"
  | Some required when List.sum (module Int) cards ~f:(crew_power t) < required ->
    Error "Selected creatures have insufficient power to crew"
  | _ ->
    (match solve_activation ~reserved:cards ~leave_open t seat obj ab ~chosen_x:plan.chosen_x with
     | None ->
       if not (List.is_empty leave_open)
       then Error "Cannot pay mana cost while satisfying leave_open constraint"
       else Error ("Cannot pay mana cost for " ^ Cr_object.physical_name obj ^ " — " ^ ab.label)
     | Some mana ->
       let activation : S.activation = { seat; plan; payment; mana } in
       let victims =
         if Option.is_some ab.cost.crew || Option.is_some ab.cost.tap_matching then [] else permanents
       in
       if not
            (prepare_sacrifice_cost
               t
               ~source_name:(Cr_object.name obj)
               (Activation activation)
               victims)
       then commit_activation t activation [];
       Ok ())
;;

let prepare_activation_payment ?(leave_open = []) t seat (plan : activation_plan) =
  let obj = obj_exn t plan.obj_id in
  match activation_options t seat obj plan.ability with
  | Some options ->
    offer_activation_payment t seat obj plan options;
    Ok ()
  | None -> finish_activate_ability ~leave_open t ~seat ~plan ~payment:[]
;;

let finish_x_action t ~seat action chosen_x =
  match action with
  | Cast (plan, leave_open) ->
    let plan = Option.value_map chosen_x ~default:plan ~f:(Dsl.Cast_plan.choose_x plan) in
    (match (additional_payment t seat plan).sacrifice_reduction with
     | None | Some (_, []) -> finish_cast_spell t ~seat ~plan ~leave_open ~sacrifices:[]
     | Some (generic, cards) ->
       let obj = obj_exn t plan.obj_id in
       let { mana; life_payments; reduction } = effective_spell_cost t seat obj plan in
       let extra = additional_payment t seat plan in
       let extra_life = List.sum (module Int) life_payments ~f:Fn.id + extra.required_life
         + (if extra.pay_x_life then Option.value_exn chosen_x else 0) in
       let cost = mana_at mana ~chosen_x ~reduction in
       let min, max, cards =
         spell_sacrifice_range t seat obj ~face:plan.face ~cost ~extra_life ~leave_open ~generic ~cards
         |> Option.value_exn
       in
       t.pending_prompt <- None;
       t.pending_internal_choices <- [];
       choose_cards t seat (sprintf "Sacrifice permanents to reduce the cost by {%d} each. If you own all of them, choose in graveyard order, bottom first." generic)
         ~min ~max cards (Stack_choice (Sacrifice_for_cost (plan, leave_open, cards)));
       Ok ())
  | Activate (plan, leave_open) ->
    let obj = obj_exn t plan.obj_id in
    let plan = { plan with chosen_x } in
    (match Dsl.Effect.secondary_target plan.ability.body with
     | None -> prepare_activation_payment ~leave_open t seat plan
     | Some rule ->
       let primary = Dsl.Bound_targets.primary plan.targets in
       let ids =
         enumerate_targets_for_spec t ~caster:seat ~source:obj ?x:chosen_x rule
         |> List.filter_map ~f:(function
           | Some (Permanent id as target) when not (Option.exists primary ~f:(Action.Target.equal target)) ->
             Some id
           | _ -> None)
       in
       if List.is_empty ids then Error "No legal second target"
       else (
         t.pending_prompt <- None;
         t.pending_internal_choices <- [];
         choose_cards t seat "Choose the second target" ~min:1 ~max:1 ids
           (Stack_choice (Activation_target (plan, rule, ids)));
         Ok ()))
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
    | Activate (plan, _) ->
      let obj = obj_exn t plan.obj_id in
      activation_x_choices t seat plan,
      sprintf "%s (%s)" (Cr_object.name obj) plan.ability.label, false
  in
  match choices with
  | None -> Error "Cannot pay mana cost while satisfying leave_open constraint"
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
        let candidates = candidates_for_item t item rule in
        let targets = List.filter targets ~f:(fun target ->
          legal candidates target
          && match item.kind, target with
             | Triggered { eff = Special Grasp_of_fate_etb; _ }, Permanent id ->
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
  | Some (Event_cards _ | Event_spell _) -> None
  | Some (Event_player seat) -> Some (Action.Target.Player seat)
  | Some (Event_stack_item id) -> Some (Stack_item id)
  | Some (Event_permanent subject) ->
    let obj = obj_exn t subject.source_id in
    Option.some_if
      (same_source_object t subject && Zone.equal obj.zone Battlefield && not obj.phased_out)
      (Action.Target.Permanent obj.id)
;;

let permanent_entered t controller id (plan : Dsl.Cast_plan.t) =
  let obj = obj_exn t id in
  (* CR 603.6a, 702.175a. Offspring is independent of the alternative cost used to cast
     the spell. *)
  if List.exists plan.additional_costs ~f:(function
       | Kicker _ -> false
       | Offspring _ -> true
       | _ -> false)
  then (
    match Map.find (evaluate_battlefield t) obj.id with
    | Some ev when (not ev.abilities_removed) && not obj.phased_out ->
      queue_trigger
        t
        ~source_id:obj.id
        ~source_name:ev.name
        ~controller:ev.controller
        ~label:"Offspring"
        (Core (Create_copy { who = Controller; copy = `Source; tapped = false; nonlegendary = false; base_pt = Some (1, 1) }))
    | _ -> ());
  match plan.alt_cost with
  | Some (Warp _) ->
    queue_trigger
      t
      ~source_id:obj.id
      ~source_name:(Cr_object.physical_name obj)
      ~controller
      ~label:"Warp — exile"
      ~delay:(Step End_step, Any, None)
      (Core
         (Sequence
            [ Move_object (Source (`Battlefield, `Exile))
            ; Grant_play_permission
                { cards = Exiled_source
                ; lands = false
                ; duration = Starting_next_turn
                ; free_cast = false
                ; stack_exit = Normal
                }
            ]))
  | _ -> ()
;;

let stack_step t (step : S.step) =
  if not (defer_if_suspended t (Stack_step step))
  then (
    match step with
    | Pay_cast cast -> pay_cast t cast
    | Commit_cast (cast, orders) -> commit_cast t cast orders
    | Announce_cast cast -> announce_cast t cast
    | Pay_activation (activation, orders) -> commit_activation t activation orders
    | Permanent_entered (controller, id, plan) -> permanent_entered t controller id plan
    | Copy_group (phase, items, count) -> Cr_engine_copies.copy_group t phase items count
    | Offer_copies (player,links) -> Cr_engine_copies.offer_copies t player links
    | Leave_stack (id, adventurer) ->
      let obj = obj_exn t id in
      if Zone.equal obj.zone Stack then
        match adventurer with
        | None -> ignore (move_object_to_zone t obj ~to_zone:Graveyard () : Zone.t)
        | Some player ->
          (* Only a resolving Adventure takes this path, never a countered
             spell or a copy. The permission belongs to the spell controller. *)
          ignore (move_object_to_zone t obj ~to_zone:Exile () : Zone.t);
          grant_card ~mode:On_adventure t ~player ~lands:true ~zone:Exile obj
            ~duration:While_in_zone ~free_cast:false ~stack_exit:Normal)
;;

(* CR 608.3. The exit replacement is for this visit to the stack. Do not run entry
   replacements, or create entry triggers, if it exiles the spell. Entry itself can
   suspend for a choice before the new visit exists. *)
let resolve_permanent t (item : stack_item) (plan : Dsl.Cast_plan.t) origin =
  let obj, was_cast =
    match origin with
    | Cast_card -> obj_exn t plan.obj_id, true
    | Cast_copy colors ->
      let token = permanent_copy t ~controller:item.controller plan.face.oracle in
      token.mana_spent_colors <- colors;
      token, true
    | Spell_copy -> permanent_copy t ~controller:item.controller plan.face.oracle, false
  in
  match obj.stack_exit with
  | Exile_on_exit ->
    ignore (move_object_to_zone t obj ~to_zone:Battlefield () : Zone.t);
    "Exiled instead of entering the battlefield"
  | Normal | Exile_instead_of_graveyard ->
    let attach_to =
      match plan.spell, item.target with
      | Permanent_aura _, Some (Permanent id) -> Some id
      | Permanent_aura _, (None | Some (Player _ | Stack_item _)) ->
        failwith "An Aura resolved without its bound permanent"
      | Resolve _, _ -> None
    in
    enter_battlefield_object t obj ~controller:item.controller ?attach_to ~was_cast ();
    stack_step t (Permanent_entered (item.controller, obj.id, plan));
    "Entered battlefield"
;;

(* A countered ability never gets here. Use the original source visit
   and printed slot so extra triggers count and a returned source starts over. *)
let record_trigger_resolution t (item : stack_item) =
  match item.kind with
  | Triggered { ability_index = Some index; source; _ } ->
    t.ability_resolutions <- Map.update t.ability_resolutions source.source_timestamp
      ~f:(fun slots -> Map.update (Option.value slots ~default:Int.Map.empty) index
        ~f:(fun n -> 1 + Option.value n ~default:0))
  | _ -> ()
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
    start_resolution t item;
    let summary =
      match targets with
      | Intervening_if_failed -> "Intervening condition no longer met"
      | All_targets_illegal ->
        (match item.kind with
         | Spell { plan = { obj_id; _ }; origin = Cast_card; _ } ->
           ignore (move_object_to_zone t (obj_exn t obj_id) ~to_zone:Graveyard () : Zone.t)
         | _ -> ());
        "No legal targets remain"
      | Resolve item ->
        (match item.kind with
         | Spell { plan; origin } ->
           let is_copy = match origin with Cast_card -> false | Cast_copy _ | Spell_copy -> true in
           let obj_id = plan.obj_id in
           let obj = obj_exn t obj_id in
           let spell = plan.spell in
           if Card.Oracle_card.is_permanent plan.face.oracle
           then resolve_permanent t item plan origin
           else (
             let eff = Dsl.Spell.body spell in
             let msg =
               resolve_effect
                 ~item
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
             (* CR 608.2. The spell remains on the stack through its last instruction, including any
                nested replacement choices. *)
             if not is_copy then (
               let adventurer =
                 match plan.face.kind with Adventure_spell -> Some item.controller | _ -> None
               in
               stack_step t (Leave_stack (obj_id, adventurer)));
             (* CR 709.3b. Keep the announced half visible in the journal even after the physical card
                has left the stack. *)
             if is_copy then msg else match (lookup_def t (off_battlefield_face obj)).faces with
             | Split _ -> plan.face.oracle.name
             | _ -> msg)
         | Triggered { eff = Special Torrential_gearhulk_etb; _ } ->
           (match item.target with
            | Some (Permanent id)
              when List.mem (player t item.controller).graveyard id ~equal:Ids.Card_instance_id.equal
              ->
              let inst = obj_exn t id in
              let def = lookup_def t (off_battlefield_face inst) in
              let alt_cost = Some Dsl.Alt_cost.Without_paying_mana_cost in
              let choices =
                List.concat_map
                  (Dsl.Card_def.cast_faces def (off_battlefield_face inst))
                  ~f:(fun (face, required) ->
                    if Option.is_some required
                       || not (List.mem face.oracle.types Instant ~equal:Card.Card_type.equal)
                    then []
                    else (
                      let targets =
                        spell_targets t ~caster:item.controller ~obj_id:id face alt_cost
                      in
                      List.concat_map (additional_options face.additional_costs) ~f:(fun (additional_costs, tag) ->
                        List.filter_map targets ~f:(fun target ->
                          let plan =
                            Dsl.Cast_plan.create
                              ~obj_id:id
                              ~from_zone:Graveyard
                              ~face
                              ~alt_cost
                              ~additional_costs
                              ~target
                          in
                          let label =
                            match target with
                            | None -> "Cast " ^ face.oracle.name
                            | Some (Permanent id) ->
                              let obj = obj_exn t id in
                              if obj.face_down
                              then format_object_for_viewer t ~viewer:(Some item.controller) id
                              else Cr_object.physical_name obj
                            | Some (Player s) -> Seat.to_string s
                            | Some (Stack_item id) -> "Stack #" ^ Ids.Stack_item_id.to_string id
                          in
                          Option.map
                            (spell_x_choices t item.controller plan ~leave_open:[])
                            ~f:(fun _ -> label ^ tag, plan)))))
              in
              choose_one
                t
                item.controller
                "Cast the instant without paying its mana cost?"
                ("Decline" :: List.map choices ~f:fst)
                (Stack_choice (Cast_during_resolution
                  (List.map choices ~f:(fun (_, plan) ->
                     Dsl.Cast_plan.with_stack_exit plan Exile_instead_of_graveyard))))
            | _ -> ());
           item.card_name
         | Triggered
             { source = { source_id; _ } as source
             ; label
             ; eff
             ; trigger_amount
             ; affected_seat
             ; optional_payment
             ; subject
             ; _
             } ->
           let event_subject = trigger_argument t subject in
           let resolve () =
             record_trigger_resolution t item;
             resolve_effect
               ~item
               t
               ~controller:item.controller
               ~source_id
               ~source_name:label
               ~target:item.target
               ?event_subject
               ~chosen_x:None
               ~trigger_amount
               ~affected_seat
               eff
           in
           let offer_mana ~payer ~if_paid ~mana ~header options =
             if Option.is_some (solve_mana_cost t payer mana)
             then (
               let prompt =
                 Action.Prompt_kind.Choose_options
                   { header; min_choices = 1; max_choices = 1; options }
               in
               t.pending_prompt <- Some (payer, prompt);
               t.pending_continuation
               <- Some (Trigger_payment_prompt { item; payer; event_subject; mana; if_paid });
               "Awaiting payment choice")
             else (
               match if_paid with
               | `Prevent -> resolve ()
               | `Resolve -> sprintf "%s declined (insufficient mana)" label)
           in
           let pay_to_resolve mana =
             let cost = Cr_mana_cost.to_string mana in
             offer_mana
               ~payer:item.controller
               ~if_paid:`Resolve
               ~mana
               ~header:(sprintf "%s: Pay %s to resolve?" label cost)
               [ sprintf "Pay %s" cost; "Decline" ]
           in
           let live_event =
             match event_subject with
             | Some (Stack_item sid) ->
               List.exists t.stack ~f:(fun s -> Ids.Stack_item_id.equal sid s.stack_id)
             | _ -> true
           in
           (match optional_payment with
            | Some (Affected_player_may_pay_life_to_prevent life) ->
              (match affected_seat with
               | Some payer when live_event && still_playing t payer && life <= payable_life (player t payer) ->
                 choose_one t payer label [ "Decline"; sprintf "Pay %d life" life ]
                   (Stack_choice (Pay_trigger_life (item, life, `Prevent)));
                 label
               | _ -> resolve ())
            | Some (Affected_player_may_pay_to_prevent tax) ->
              (match affected_seat with
               | Some payer when live_event && still_playing t payer ->
                 offer_mana
                   ~payer
                   ~if_paid:`Prevent
                   ~mana:(Cr_mana_cost.make ~generic:tax [])
                   ~header:
                     (sprintf
                        "%s (%s): Pay {%d} to prevent effect?"
                        label
                        (Seat.to_string item.controller)
                        tax)
                   [ sprintf "Decline (%s resolves)" label; sprintf "Pay {%d}" tax ]
               | _ -> resolve ())
            | Some (Controller_may_pay_mana_to_resolve cost) -> pay_to_resolve cost
            | Some (Controller_may_pay_life_to_resolve quantity) ->
              let controller = item.controller in
              let ctx =
                filter_context
                  ~source:(filter_source t source)
                  ?affected:affected_seat
                  ~trigger_amount
                  t
                  ~eval:(evaluate_battlefield t)
                  ~controller
              in
              let amount = Int.max 0 (Eval_filter.quantity ctx ~controller quantity) in
              if amount <= payable_life (player t controller)
              then (
                let price = sprintf "Pay %d life" amount in
                let option =
                  match eff with
                  | Core (Draw (Controller, q)) when Quantity.equal q quantity ->
                    sprintf "%s and draw %d" price amount
                  | _ -> price
                in
                choose_one t controller label [ "Decline"; option ]
                  (Stack_choice (Pay_trigger_life (item, amount, `Resolve))));
              label
            | None -> resolve ())
         | Activated { source = { source_id; _ }; label; resolution_text; eff; chosen_x; _ } ->
           let summary =
             resolve_effect
               ~item
               t
               ~controller:item.controller
               ~source_id
               ~source_name:label
               ~target:item.target
               ~chosen_x
               ~trigger_amount:0
               ~affected_seat:None
               eff
           in
           (match resolution_text with
            | Some text ->
              set_returned_legacy_summary t None;
              text
            | None -> summary))
    in
    let deferred_trigger_payment =
      match t.pending_continuation with
      | Some (Trigger_payment_prompt { item = { origin_stack_id = psid; _ }; _ }) ->
        Ids.Stack_item_id.equal psid item.origin_stack_id
      | _ -> false
    in
    if deferred_trigger_payment then t.resolving_stack_context <- None
    else finish_resolution t summary;
    run_sbas_and_flush t;
    t.consecutive_passes <- 0;
    t.priority_seat
    <- (if (player t t.active_seat).alive
        then t.active_seat
        else Option.value (next_alive_seat t t.active_seat) ~default:t.active_seat)
;;

let resolve_trigger t (item : stack_item) event_subject =
  record_trigger_resolution t item;
  match item.kind with
  | Triggered tr ->
    resolve_effect
      ~item
      t
      ~controller:item.controller
      ~source_id:tr.source.source_id
      ~source_name:tr.label
      ~target:item.target
      ?event_subject
      ~chosen_x:None
      ~trigger_amount:tr.trigger_amount
      ~affected_seat:tr.affected_seat
      tr.eff
  | Spell _ | Activated _ -> assert false
;;

let resume_stack_choice t seat (choice : S.choice) indices =
  let index () = List.hd_exn indices in
  match choice with
  | Modes (item, modes, presented) ->
    choose_mode_targets t item modes presented indices;
    Ok ()
  | Independent_target (item, modes, first, candidates) ->
    bind_independent_target t item modes first (List.nth_exn candidates (index ()));
    Ok ()
  | Mode_targets (id, modes, rule, candidates) ->
    announce_targets
      t
      id
      ~modes
      ~labels:(List.map modes ~f:fst)
      rule
      (select candidates indices);
    Ok ()
  | Gift (item, opponents) ->
    if index () > 0
    then (
      let recipient = List.nth_exn opponents (index () - 1) in
      announce
        t
        item.stack_id
        ~target:item.target
        ~labels:[ "Gift to " ^ Seat.to_string recipient ]
        (Promised_gift recipient));
    Ok ()
  | Activation_target (plan, rule, ids) ->
    let target = Action.Target.Permanent (List.nth_exn ids (index ())) in
    let targets = Dsl.Bound_targets.with_secondary plan.targets rule target in
    prepare_activation_payment t seat { plan with targets }
  | Other_targets (item, rule, candidates) ->
    announce
      t
      item.stack_id
      ~target:item.target
      (Additional_targets { rule; targets = select candidates indices });
    Ok ()
  | All_targets (id, rule, candidates) ->
    announce_targets t id rule (select candidates indices);
    Ok ()
  | Divide (item, rule, others) ->
    let split = index () > 0 in
    let labels, choice =
      if split
      then
        ( [ "1 damage each" ]
        , Additional_targets { rule; targets = [ List.nth_exn others (index () - 1) ] } )
      else [ "2 damage" ], No_choice
    in
    announce t item.stack_id ~target:item.target ~labels choice;
    Ok ()
  | Sacrifice_for_cost (plan, leave_open, cards) ->
    finish_cast_spell t ~seat ~plan ~leave_open ~sacrifices:(select cards indices)
  | Pay_casualty (cast, rest, candidates) ->
    (match select candidates indices with
     | [] -> offer_casualty t cast rest; Ok ()
     | [ id ] ->
       (match casualty_payment t cast id with
        | None -> Error "Cannot pay mana and sacrifice this creature for casualty"
        | Some payment ->
          let cast = { cast with payment; sacrifices = cast.sacrifices @ [id]
                               ; casualty_paid = cast.casualty_paid + 1 } in
          t.stack <- List.map t.stack ~f:(fun item ->
            if Ids.Stack_item_id.equal item.stack_id cast.stack_id
            then { item with announcements = item.announcements @ [ "Casualty" ] }
            else item);
          offer_casualty t cast rest;
          Ok ())
     | _ -> Error "Choose at most one creature for casualty")
  | Delve (cast, candidates) ->
    let delve_exile = select candidates indices in
    (match solve_cast t cast ~delve:(List.length delve_exile) ~life:0 with
     | None -> Error "Cannot pay the chosen delve cost"
     | Some plan ->
       pay_improvise t { cast with payment = { plan with delve_exile } };
       Ok ())
  | Improvise (cast, candidates) ->
    let improvise = select candidates indices in
    let delve_exile = cast.payment.delve_exile in
    let payment =
      if Set.equal (Ids.Card_instance_id.Set.of_list improvise)
           (Ids.Card_instance_id.Set.of_list cast.payment.improvise_tap)
      then Some cast.payment
      else solve_cast ~improvise t cast ~delve:(List.length delve_exile) ~life:0
    in
    (match payment with
     | None -> Error "Cannot pay the remaining cost with those artifacts tapped"
     | Some plan ->
       pay_retrace t { cast with payment = { plan with delve_exile } };
       Ok ())
  | Retrace (cast, lands) ->
    pay_life_or_discard t { cast with retrace_land = List.nth lands (index ()) };
    Ok ()
  | Life_or_discard (cast, candidates, payment) ->
    let cast =
      match List.nth candidates (index ()) with
      | Some id -> { cast with discard = Some id }
      | None ->
        { cast with
          payment = Option.value_exn payment
        ; additional_life = Option.value_exn cast.extra.life_or_discard
        }
    in
    finish_cost_choices t cast;
    Ok ()
  | Order_copies (items, count) ->
    Cr_engine_copies.copy_group t `Copy (select items indices) count;
    Ok ()
  | Copy_target (state, choices) ->
    Cr_engine_copies.resume t state (List.nth_exn choices (index ()));
    Ok ()
  | Choose_copy_to_cast (choices, links) ->
    if index () = 0
    then Ok ()
    else (
      let plan = List.nth_exn choices (index () - 1) in
      let rest = List.filter links ~f:(fun link -> not (Ids.Card_instance_id.equal link.source_id plan.obj_id)) in
      Cr_engine_effects.record_cast t;
      let%map.Result () = start_x_action t ~seat (Cast (plan, [])) in
      if not (List.is_empty rest) then stack_step t (Offer_copies (seat,rest)))
  | Cast_during_resolution choices ->
    if index () = 0
    then Ok ()
    else (
      let plan = List.nth_exn choices (index () - 1) in
      Cr_engine_effects.record_cast t;
      start_x_action t ~seat (Cast (plan, [])))
  | Pay_trigger_life (item, amount, if_paid) ->
    let paid = index () <> 0 in
    if paid && amount > payable_life (player t seat)
    then Error "Cannot pay the chosen trigger cost"
    else (
      match item.kind with
      | Triggered tr ->
        if paid then lose_life t seat amount ~reason:tr.label ~is_payment:true ();
        if Bool.equal paid (Poly.equal if_paid `Resolve)
        then (
          let saved_legacy = returned_legacy_summary t in
          ignore (resolve_trigger t item (trigger_argument t tr.subject) : string);
          set_returned_legacy_summary t saved_legacy);
        Ok ()
      | Spell _ | Activated _ -> assert false)
;;

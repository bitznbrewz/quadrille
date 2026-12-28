open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state
open Cr_engine_eval
open Cr_engine_targeting
open Cr_engine_zones
module S = Stack_frame

(* CR 707.10c. A copy keeps the announced modes, X and number of targets. Each target may
   be left unchanged even if it is now illegal. An unchanged target retains the original
   visit; a newly chosen target gets a fresh stamp. *)
let targets (item : stack_item) =
  Option.to_list item.target @ additional_targets item.choice
;;

let describe t ~viewer = function
  | Action.Target.Player s -> Seat.to_string s
  | Permanent id -> format_object_for_viewer t ~viewer id
  | Stack_item id -> sprintf "Stack #%d" (Ids.Stack_item_id.to_int id)
;;

let selected_targets original choices =
  List.map2_exn
    (List.take (targets original) (List.length choices))
    choices
    ~f:(fun previous choice -> Option.value choice ~default:previous)
;;

let put t (state : S.copying) =
  let original = state.original in
  let changes = List.rev state.chosen_rev in
  let selected = selected_targets original changes in
  let target = List.hd selected in
  let choice, additional =
    match original.choice with
    | Additional_targets { rule; _ } ->
      let targets = List.drop selected 1 in
      Additional_targets { rule; targets }, Some (rule, targets)
    | (No_choice | Promised_gift _) as choice -> choice, None
  in
  let versions =
    List.filter_map (List.zip_exn selected changes) ~f:(function
      | Permanent id, None ->
        Some
          ( id
          , List.Assoc.find_exn
              original.target_versions
              id
              ~equal:Ids.Card_instance_id.equal )
      | (Permanent _ as target), Some _ ->
        List.hd (target_versions t (Some target) No_choice)
      | (Player _ | Stack_item _), _ -> None)
  in
  let replacing = Option.is_some state.retarget_by in
  let kind =
    match original.kind with
    | Spell { plan; origin } ->
      let plan = Dsl.Cast_plan.announce plan ~target ~additional in
      Spell { plan; origin = (if replacing then origin else Spell_copy) }
    | (Activated _ | Triggered _) as kind -> kind
  in
  let stack_id = if replacing then original.stack_id else t.next_stack_id in
  if not replacing then t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
  let copy =
    { original with
      stack_id
    ; card_name = state.label
    ; kind
    ; target
    ; choice
    ; target_versions = versions
    }
  in
  if replacing
  then
    t.stack
    <- List.map t.stack ~f:(fun current ->
         if Ids.Stack_item_id.equal stack_id current.stack_id
         then copy
         else (
           match current.kind with
           | Triggered ({ subject = Some (Event_spell (spell, kw)); _ } as tr)
             when Ids.Stack_item_id.equal stack_id spell.stack_id ->
             { current with
               kind = Triggered { tr with subject = Some (Event_spell (copy, kw)) }
             }
           | _ -> current))
  else t.stack <- copy :: t.stack;
  List.stable_dedup selected ~compare:Action.Target.compare
  |> List.iter ~f:(fun target ->
    if same_target_object t copy target
       && not
            (replacing
             && same_target_object t original target
             && List.mem (targets original) target ~equal:Action.Target.equal)
    then check_ward_trigger t ~caster:copy.controller ~target:(Some target) ~stack_id);
  if not replacing then
    match copy.kind with
    | Spell _ -> ignore (fire_spell t ~item:copy ~spent:0 : int)
    | Triggered _ | Activated _ -> ()
;;

let rec advance t (state : S.copying) =
  if state.remaining > 0
  then (
    let original = state.original in
    let index = List.length state.chosen_rev in
    match List.nth (targets original) index with
    | None ->
      put t state;
      advance t { state with remaining = state.remaining - 1; chosen_rev = [] }
    | Some previous ->
      let item, during =
        match state.retarget_by, t.resolving_stack_context with
        | None, _ -> { original with stack_id = t.next_stack_id }, t
        | Some _, Some ctx -> original, { t with stack = ctx.resolving :: t.stack }
        | Some _, None -> original, t
      in
      let independent =
        match original.kind with
        | Spell { plan; _ } -> Option.is_some (Dsl.Cast_plan.independent_modes plan)
        | _ -> false
      in
      let remaining = List.drop (targets original) (index + 1) in
      let additional =
        lazy
          (match original.choice with
           | Additional_targets { rule; _ } -> candidates_for_item during item rule
           | _ -> assert false)
      in
      let candidates =
        if index = 0 then primary_candidates during item else Lazy.force additional
      in
      let selected = selected_targets original (List.rev state.chosen_rev) in
      let mem xs x = List.mem xs x ~equal:Action.Target.equal in
      (* All additional slots have the same rule. Reserve their old targets (even illegal
         ones) and make sure any displaced slots can be filled by distinct legal
         alternatives before offering this choice. *)
      let available target =
        let taken = target :: selected in
        let displaced = List.count remaining ~f:(mem taken) in
        independent || ((not (mem selected target))
        && (displaced = 0
            || List.count (Lazy.force additional) ~f:(fun other ->
                 not (mem taken other || mem remaining other))
               >= displaced))
      in
      let chooser = Option.value state.retarget_by ~default:original.controller in
      let choices =
        List.filter_map candidates ~f:(fun target ->
          let keep =
            Action.Target.equal target previous && same_target_object t original target
          in
          Option.some_if
            (available target)
            (describe t ~viewer:(Some chooser) target, Option.some_if (not keep) target))
      in
      let choices =
        if (not (available previous))
           || List.exists choices ~f:(fun (_, choice) -> Option.is_none choice)
        then choices
        else ("Keep the original target", None) :: choices
      in
      (match choices with
       | [] -> invalid_arg "No valid target assignment for spell copy"
       | [ (_, choice) ] -> resume t state choice
       | _ ->
         let header =
           if List.length (targets original) = 1
           then "Choose target for " ^ state.label
           else sprintf "Choose target %d for %s" (index + 1) state.label
         in
         choose_one
           t
           (Option.value state.retarget_by ~default:original.controller)
           header
           (List.map choices ~f:fst)
           (Stack_choice (Copy_target (state, List.map choices ~f:snd)))))

and resume t (state : S.copying) choice =
  advance t { state with chosen_rev = choice :: state.chosen_rev }
;;

let start t ~controller ~storm (original : stack_item) count =
  (* Replacement effects apply to the entire copying event once, and cannot change an
     event that would make zero copies. *)
  if count <= 0
  then 0
  else (
    let total = ref count in
    (match original.kind with
     | Activated _ | Triggered _ -> ()
     | Spell _ ->
       iter_statics t ~eval:(evaluate_battlefield t) ~f:(fun ctx -> function
         | Replace (`Additional_copies n) when Seat.equal ctx.controller controller ->
           total := !total + n
         | _ -> ()));
    let label = original.card_name ^ if storm then " (Storm copy)" else " (copy)" in
    advance
      t
      { original = { original with controller }
      ; retarget_by = None
      ; remaining = !total
      ; label
      ; chosen_rev = []
      };
    !total)
;;

(* The player places each group bottom first. A target or order decision
   can suspend it, including between the spell and ability groups. *)
let rec copy_group t phase items count =
  match items with
  | [] -> ()
  | (head : stack_item) :: rest ->
    if not (defer_if_suspended t (Stack_step (Copy_group (phase, items, count)))) then
      match phase, rest with
      | `Order, _ :: _ ->
        let kind = match head.kind with Spell _ -> "spell" | Activated _ | Triggered _ -> "ability" in
        choose_order t head.controller
          (sprintf "Order the %s copies from bottom to top. The last resolves first." kind)
          items
          ~describe:(fun (item : stack_item) ->
            sprintf "%s (stack #%d)" item.card_name (Ids.Stack_item_id.to_int item.stack_id))
          (Stack_choice (Order_copies (items, count)))
      | `Order, [] | `Copy, _ ->
        ignore (start t ~controller:head.controller ~storm:false head count : int);
        copy_group t `Copy rest count
;;

let copy_controlled_stack t ~controller count =
  (* Freeze both lists before creating copies. The currently resolving
     ability has already left the stack. Other players' items are untouched. *)
  if count > 0 then (
    let spells, abilities =
      List.rev_filter t.stack ~f:(fun item -> Seat.equal item.controller controller)
      |> List.partition_tf ~f:(fun item ->
           match item.kind with Spell _ -> true | Activated _ | Triggered _ -> false)
    in
    copy_group t `Order spells count;
    copy_group t `Order abilities count)
;;

let choose_new_targets t ~controller (original : stack_item) =
  advance
    t
    { original
    ; remaining = 1
    ; retarget_by = Some controller
    ; label = original.card_name
    ; chosen_rev = []
    }
;;

(* CR 707.12. Copying a card is not copying a spell. The player still announces a new
   spell, including modes, X, targets and additional costs. The physical card never leaves
   its zone. *)
let cast_options t ~controller ~cost ~copy ~matches (card : Cr_object.t) =
  let id = card.id in
  let oracle = off_battlefield_face card in
  let def = lookup_def t oracle in
  let alt_cost =
    Some
      (if Cr_mana_cost.equal cost Cr_mana_cost.zero
       then Dsl.Alt_cost.Without_paying_mana_cost
       else For_mana cost)
  in
  List.concat_map (Dsl.Card_def.cast_faces def oracle) ~f:(fun (face, required) ->
    let spell, ev = proposed_spell t ~controller card face in
    if Option.is_some required
       || Card.Oracle_card.is_land face.oracle
       || not (matches spell ev)
    then []
    else
      List.concat_map
        (additional_options face.additional_costs)
        ~f:(fun (additional_costs, tag) ->
          List.filter_map
            (spell_targets t ~caster:controller ~obj_id:id face alt_cost)
            ~f:(fun target ->
              let plan =
                Dsl.Cast_plan.create
                  ~obj_id:id
                  ~from_zone:card.zone
                  ~face
                  ~alt_cost
                  ~additional_costs
                  ~target
              in
              let plan = if copy then Dsl.Cast_plan.as_card_copy plan else plan in
              let suffix =
                match target with
                | None -> ""
                | Some (Stack_item sid) ->
                  " targeting stack #" ^ Ids.Stack_item_id.to_string sid
                | Some target -> " targeting " ^ describe t ~viewer:(Some controller) target
              in
              let label =
                let shown_id = projected_id t ~viewer:(Some controller) id in
                sprintf
                  "Cast %s%s (#%d)%s%s"
                  (if copy then "a copy of " else "")
                  face.oracle.name
                  (Ids.Card_instance_id.to_int shown_id)
                  tag
                  suffix
              in
              Option.map (spell_x_choices t controller plan ~leave_open:[]) ~f:(fun _ ->
                label, plan))))
;;

let offer_copies t controller links =
  let choices =
    List.concat_map links ~f:(fun link ->
      let card = obj_exn t link.source_id in
      if same_source_object t link && Zone.equal card.zone Exile
      then
        cast_options
          t
          ~controller
          ~cost:Cr_mana_cost.zero
          ~copy:true
          card
          ~matches:(fun _ ev ->
            List.exists ev.types ~f:(function
              | Instant | Sorcery -> true
              | _ -> false))
      else [])
  in
  if not (List.is_empty choices)
  then
    choose_one
      t
      controller
      "Cast a copy without paying its mana cost?"
      ("Decline" :: List.map choices ~f:fst)
      (Stack_choice (Choose_copy_to_cast (List.map choices ~f:snd, links)))
;;

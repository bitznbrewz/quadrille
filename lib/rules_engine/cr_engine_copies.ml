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

let describe t = function
  | Action.Target.Player s -> Seat.to_string s
  | Permanent id ->
    sprintf "%s (#%d)" (Cr_object.name (obj_exn t id)) (Ids.Card_instance_id.to_int id)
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
  let kind =
    match original.kind with
    | Spell { plan; _ } ->
      let plan = Dsl.Cast_plan.announce plan ~target ~additional in
      Spell { plan; origin = Spell_copy }
    | Activated _ | Triggered _ -> assert false
  in
  let stack_id = t.next_stack_id in
  t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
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
  t.stack <- copy :: t.stack;
  List.iter selected ~f:(fun target ->
    if same_target_object t copy target
    then check_ward_trigger t ~caster:copy.controller ~target:(Some target) ~stack_id);
  ignore (fire_spell t ~item:copy ~spent:0 : int)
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
      let item = { original with stack_id = t.next_stack_id } in
      let remaining = List.drop (targets original) (index + 1) in
      let additional =
        lazy
          (match original.choice with
           | Additional_targets { rule; _ } -> candidates_for_item t item rule
           | _ -> assert false)
      in
      let candidates =
        if index = 0 then primary_candidates t item else Lazy.force additional
      in
      let selected = selected_targets original (List.rev state.chosen_rev) in
      let mem xs x = List.mem xs x ~equal:Action.Target.equal in
      (* All additional slots have the same rule. Reserve their old targets (even illegal
         ones) and make sure any displaced slots can be filled by distinct legal
         alternatives before offering this choice. *)
      let available target =
        let taken = target :: selected in
        let displaced = List.count remaining ~f:(mem taken) in
        (not (mem selected target))
        && (displaced = 0
            || List.count (Lazy.force additional) ~f:(fun other ->
                 not (mem taken other || mem remaining other))
               >= displaced)
      in
      let choices =
        List.filter_map candidates ~f:(fun target ->
          let keep =
            Action.Target.equal target previous && same_target_object t original target
          in
          Option.some_if
            (available target)
            (describe t target, Option.some_if (not keep) target))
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
           original.controller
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
    iter_statics t ~eval:(evaluate_battlefield t) ~f:(fun ctx -> function
      | Replace (`Additional_copies n) when Seat.equal ctx.controller controller ->
        total := !total + n
      | _ -> ());
    let label = original.card_name ^ if storm then " (Storm copy)" else " (copy)" in
    advance
      t
      { original = { original with controller }
      ; remaining = !total
      ; label
      ; chosen_rev = []
      };
    !total)
;;

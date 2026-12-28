open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state
open Cr_engine_eval
open Cr_engine_zones
open Cr_engine_targeting
module Dsl = Cr_card_dsl
module F = Effect_frame

(* ========================================================================= *)
(* Effect Resolution Engine *)
(* ========================================================================= *)

let add_continuous t ~source_id ~source_controller ~duration ~filter ~modification =
  let id = next_eff_id t in
  add_effects t
    [ { id
      ; source_id
      ; source_controller
      ; timestamp = next_ts t
      ; duration
      ; filter
      ; modification
      ; from_static_ability = false
      }
    ];
  match modification with
  | Cr_layers.Modification.Modify_pt (_, dt) when dt < 0 ->
    (match t.resolving_stack_context with
     | Some { resolving = { origin_stack_id = sid; controller = actor; card_name = sname; _ }; _ } ->
       t.effect_provenance
       <- Map.set t.effect_provenance ~key:id ~data:(actor, sname, Some sid)
     | None -> ())
  | _ -> ()
;;

(* CR 101.4a, 404.3, 701.9b. Collect private choices in turn order
   without moving any cards until everyone has decided. *)
let rec discard_together ?(filter = Object_filter.Any) t ctx chosen requests =
  match requests with
  | [] ->
    let moves =
      List.concat_map (List.rev chosen) ~f:(fun (_, _, ids) ->
        List.rev_map ids ~f:(fun id -> obj_exn t id, Zone.Graveyard))
    in
    move_cards t moves
  | (seat, n, ids) :: rest ->
    let count = Int.min (List.length ids) n in
    if count <= 0
    then discard_together ~filter t ctx ((seat, n, []) :: chosen) rest
    else if List.length ids = 1
    then discard_together ~filter t ctx ((seat, n, ids) :: chosen) rest
    else (
      let header =
        if count = 1
        then "Choose a card to discard"
        else sprintf "Discard %d cards in graveyard order, top first" count
      in
      choose_cards
        t
        seat
        header
        ~min:count
        ~max:count
        ids
        (Effect_choice
           (ctx, Discard { filter; requested = n; candidates = ids; chosen; rest })))
;;

(* An uncounterable spell is still a legal target. Check protection at resolution and
   continue with any other instructions on the counterspell. *)
let cant_be_countered t (item : stack_item) =
  match item.kind with
  | Triggered _ | Activated _ -> false
  | Spell { plan; _ } ->
    let spell, ev = spell_characteristics t ~controller:item.controller plan in
    let eval = evaluate_battlefield t in
    let ctx = filter_context t ~eval ~controller:item.controller ~source:spell in
    let protected =
      ref
        (List.exists (active_rules t ev).statics ~f:(function
           | Cant_be_countered filter ->
             Eval_filter.self_only filter && Eval_filter.matches ctx filter spell ev
           | _ -> false))
    in
    iter_statics t ~eval ~f:(fun ctx -> function
      | Cant_be_countered filter when Eval_filter.matches ctx filter spell ev -> protected := true
      | _ -> ());
    !protected
;;

let add_eot_effect t = add_continuous t ~duration:Until_end_of_turn

(* Summaries supply their own noun, including for explicitly named tokens. *)
let token_label (token : Dsl.Token_spec.t) =
  String.chop_suffix_if_exists token.name ~suffix:" Token"
;;

let remaining ids selected =
  List.filter ids ~f:(fun id ->
    not (List.mem selected id ~equal:Ids.Card_instance_id.equal))
;;

let public_permanent t id =
  let obj = obj_exn t id in
  let name =
    if obj.face_down
    then if Zone.equal obj.zone Exile then "Face-down card" else "Face-down creature"
    else (
      match Map.find (evaluate_battlefield t) id with
      | Some ev -> ev.name
      | None -> Cr_object.name obj)
  in
  format_object_for_viewer t ~viewer:None ~name id
;;

(* Preserve exact historical resolution text for face-up permanents while redacting
   face-down permanents behind their public alias (#09 / Review #4-8 P1 #1). When
   [t.record_legacy_summaries] is enabled during historical digest verification, return
   the exact historical counterpart alongside the live label so the final resolution
   summary associates directly with its single historical string without substring
   re-folding. *)
let summary_object_label ?(ba0d59a_used_public_permanent = false) t (obj : Cr_object.t) =
  let live =
    if obj.face_down then public_permanent t obj.id else Cr_object.physical_name obj
  in
  let legacy =
    match t.record_legacy_summaries with
    | None -> None
    | Some `Pre_redacted ->
      Option.some_if obj.face_down (Cr_object.physical_name obj)
    | Some `Ba0d59a ->
      if ba0d59a_used_public_permanent
      then Option.some_if (not obj.face_down) (public_permanent t obj.id)
      else Option.some_if obj.face_down (Cr_object.physical_name obj)
  in
  live, legacy
;;

let summary_object_name t (obj : Cr_object.t) =
  let live = if obj.face_down then public_permanent t obj.id else Cr_object.name obj in
  let legacy =
    match t.record_legacy_summaries with
    | None -> None
    | Some `Pre_redacted -> Option.some_if obj.face_down (Cr_object.name obj)
    | Some `Ba0d59a -> Option.some_if (not obj.face_down) (public_permanent t obj.id)
  in
  live, legacy
;;

let with_legacy_summary t (live, legacy_opt) ~f =
  set_returned_legacy_summary t (Option.map legacy_opt ~f);
  f live
;;

let moves t ?(top = true) zone ids =
  move_cards t ~to_top:top (List.map ids ~f:(fun id -> obj_exn t id, zone))
;;

let previous_result t =
  Option.bind t.resolving_stack_context ~f:(fun ctx -> ctx.previous)
;;

let set_result t previous =
  t.resolving_stack_context
  <- Option.map t.resolving_stack_context ~f:(fun ctx -> { ctx with previous })
;;

(* CR 608.2h. Freeze the inputs to previous-result predicates. A zone change, or
   round-tripping a decision, cannot change what was measured. *)
let record
  t
  ?maximum
  ?(decliners = [])
  ?(excess_damage = false)
  ?(objects = [])
  ?controller
  ?(power = 0)
  ?(mana_value = 0)
  count
  =
  let objects =
    List.map objects ~f:(fun ((obj : Cr_object.t), ev) -> { obj with id = obj.id }, ev)
  in
  let maximum = Option.value maximum ~default:count in
  set_result
    t
    (Some
       { Eval_filter.count
       ; maximum
       ; excess_damage
       ; controller
       ; power
       ; mana_value
       ; objects
       ; decliners
       })
;;

let record_cast t = record t 1

(* CR 614.5, 616.1. Replace a whole event at once. The affected player
   chooses among applicable rules, then we recompute which rules apply.
   A tapped instruction applies to all tokens in the modified event. *)
let replaces t (rule : F.token_rule) (face, _) =
  let subtypes = (Dsl.rules_for_face ~extra_defs:t.extra_defs face).subtypes in
  List.exists subtypes ~f:(List.mem rule.subtypes ~equal:Subtype.equal)
;;

let rec create_events t ctx created = function
  | [] ->
    let objects =
      List.rev_map created ~f:(fun id ->
        let o = obj_exn t id in
        o, characteristics t o)
    in
    record t ~objects (List.length created)
  | (seat, batch) :: remaining_events ->
    let eval = evaluate_battlefield t in
    let rules = ref [] in
    iter_statics t ~eval ~f:(fun selector -> function
      | Replace_tokens { subtypes; instead } when Seat.equal selector.controller seat ->
        let source = Option.value_exn selector.source in
        let label = (Map.find_exn eval source.id).name in
        rules := { F.label; subtypes; instead } :: !rules
      | _ -> ());
    replace_tokens
      t
      ctx
      { F.seat; batch; rules = List.rev !rules; remaining_events; created }

and replace_tokens t ctx (event : F.creation) =
  let eligible =
    List.filter_mapi event.rules ~f:(fun i rule ->
      Option.some_if (List.exists event.batch ~f:(replaces t rule)) i)
  in
  match eligible with
  | [] ->
    let tokens = enter_tokens t ~controller:event.seat event.batch in
    create_events
      t
      ctx
      (List.rev_append (List.map tokens ~f:(fun o -> o.id)) event.created)
      event.remaining_events
  | [ i ] -> apply_token_rule t ctx event i
  | indices ->
    let labels = List.map indices ~f:(fun i -> (List.nth_exn event.rules i).label) in
    choose_one
      t
      event.seat
      "Which token replacement applies next?"
      labels
      (Effect_choice (ctx, Replace_tokens (event, indices)))

and apply_token_rule t ctx (event : F.creation) i =
  let rule = List.nth_exn event.rules i in
  let batch =
    List.concat_map event.batch ~f:(fun ((_, tapped) as token) ->
      if not (replaces t rule token)
      then [ token ]
      else
        List.map rule.instead ~f:(fun spec ->
          let face, enters_tapped = token_face spec in
          face, tapped || enters_tapped))
  in
  let rules = List.filteri event.rules ~f:(fun j _ -> i <> j) in
  replace_tokens t ctx { event with batch; rules }
;;

(* CR 702.116. Choose all defenders before the tokens enter together. They enter
   attacking, so they don't trigger attack declarations again. The delayed exile is one
   trigger, tracking just these battlefield visits. *)
let attacking_copies t (ctx : F.context) (state : F.attacking_copies) =
  let controller = ctx.controller in
  match state.defenders with
  | defender :: _ ->
    let eval = evaluate_battlefield t in
    let walkers =
      List.filter_map t.battlefield ~f:(fun id ->
        Option.bind (Map.find eval id) ~f:(fun ev ->
          Option.some_if
            (Seat.equal ev.controller defender && ev.is_planeswalker)
            ("Attack " ^ public_permanent t id, Some id)))
    in
    let choices = ("Attack " ^ Seat.to_string defender, None) :: walkers in
    choose_one
      t
      controller
      ("Create an attacking copy for " ^ Seat.to_string defender ^ "?")
      ("Decline" :: List.map choices ~f:fst)
      (Effect_choice (ctx, Attack_copy (state, List.map choices ~f:snd)))
  | [] ->
    let assignments = List.rev state.assignments in
    let tokens =
      enter_tokens
        t
        ~controller
        (List.map assignments ~f:(fun _ -> state.face, state.tapped))
    in
    let group =
      List.fold2_exn
        tokens
        assignments
        ~init:Ids.Card_instance_id.Map.empty
        ~f:(fun group token (defender, walker) ->
          let id = token.id in
          t.combat.attacks
          <- { Action.Attack_assignment.attacker = id; defender } :: t.combat.attacks;
          Option.iter walker ~f:(fun target ->
            t.combat.walker_targets
            <- Map.set t.combat.walker_targets ~key:id ~data:(Attacked target));
          Map.set group ~key:id ~data:token.timestamp)
    in
    if not (Map.is_empty group)
    then (
      t.combat.defenders_to_block
      <- List.filter (apnap_order_in_game t ~active:t.active_seat) ~f:(fun seat ->
           List.exists t.combat.attacks ~f:(fun a -> Seat.equal a.defender seat));
      queue_trigger
        t
        ~source_id:ctx.source_id
        ~source_name:ctx.source_name
        ~controller
        ?source_visit:(Option.bind ctx.item ~f:ability_source)
        ~delay:(Step End_combat, Any, None)
        ~label:"Exile the attacking tokens"
        (Core
           (Move_matching
              { from_zone = `Battlefield
              ; filter = Resolved_group group
              ; destination = Exile
              })))
;;

let selector_for t (ctx : F.context) eval =
  let source =
    match Option.bind ctx.item ~f:ability_source with
    | Some ability -> Some (filter_source t ability)
    | None -> find_obj t ctx.source_id
  in
  filter_context
    t
    ~eval
    ~controller:ctx.controller
    ?source
    ?affected:ctx.affected_seat
    ?x:ctx.chosen_x
    ~trigger_amount:ctx.trigger_amount
;;

let matches_in t selector filter id =
  let obj = obj_exn t id in
  let ev =
    if Zone.equal obj.zone Graveyard
    then (
      match selector.Eval_filter.world.graveyard_entry obj.owner id with
      | Some (_, gy_ev) -> gy_ev
      | None -> characteristics t obj)
    else characteristics t obj
  in
  Eval_filter.matches selector filter obj ev
;;

let matching_in t eval selector filter =
  List.filter_map t.battlefield ~f:(fun id ->
    let obj = obj_exn t id in
    Option.bind (Map.find eval id) ~f:(fun ev ->
      Option.some_if (Eval_filter.matches selector filter obj ev) obj))
;;

let tap_cards t action ids =
  List.iter ids ~f:(fun id ->
    let obj = obj_exn t id in
    match (action : F.tap_action) with
    | `Prepare -> set_prepared t obj true
    | `Unprepare -> set_prepared t obj false
    | `Tap -> obj.tapped <- true
    | `Untap -> untap_permanent t obj
    | `Remove_from_combat_and_untap ->
      remove_from_combat t id;
      untap_permanent t obj)
;;

let counter t controller (target_item : stack_item) =
  if cant_be_countered t target_item
  then target_item.card_name ^ " cannot be countered"
  else (
    record t ~controller:target_item.controller 1;
    t.stack
    <- List.filter t.stack ~f:(fun s ->
         not (Ids.Stack_item_id.equal s.stack_id target_item.stack_id));
    (match target_item.kind with
     | Spell { plan = { obj_id; _ }; origin = Cast_card; _ } -> moves t Graveyard [ obj_id ]
     | _ -> ());
    let counter_spell_id =
      match t.resolving_stack_context with
      | Some { resolving = { kind = Spell _; origin_stack_id; _ }; _ } ->
        Some origin_stack_id
      | _ -> None
    in
    ignore
      (emit
         t
         (Stack_countered_with_source
            { stack_id = target_item.origin_stack_id
            ; card_name = target_item.card_name
            ; countered_by = controller
            ; counter_spell_id
            })
       : Ids.Event_seq.t);
    sprintf "Countered %s" target_item.card_name)
;;

(* CR 101.4b. Choices of permanents are public, but the sacrifices themselves wait until
   every controller has chosen. *)
let rec collect_sacrifices t ctx (state : F.sacrifice) =
  match state.remaining with
  | [] ->
    record t (List.length state.victims);
    sacrifice_together t (List.rev_map state.victims ~f:(obj_exn t))
  | (seat, n) :: rest ->
    let eval = evaluate_battlefield t in
    let ids =
      let selector = selector_for t ctx eval in
      matching_in t eval { selector with affected = Some seat } state.filter
      |> List.filter_map ~f:(fun obj ->
        Option.some_if (Seat.equal (Map.find_exn eval obj.id).controller seat) obj.id)
    in
    let state = { state with remaining = rest } in
    if List.is_empty ids || n <= 0
    then collect_sacrifices t ctx state
    else
      choose_cards
        t
        seat
        (question_with_prior state.announced "Choose a permanent to sacrifice")
        ~min:n
        ~max:n
        ids
        (Effect_choice (ctx, Sacrifice (state, ids)))
;;

let rec collect_keepers t (ctx : F.context) (state : F.keepers) =
  match state.remaining with
  | [] ->
    List.iter state.choices ~f:(fun (keep, _) ->
      add_counters t [ obj_exn t keep ] Vow 1;
      add_continuous
        t
        ~source_id:(Some ctx.source_id)
        ~source_controller:ctx.controller
        ~duration:Permanent_indefinite
        ~filter:(Specific keep)
        ~modification:(Cant_attack_seat ctx.controller));
    sacrifice_together
      t
      (List.concat_map (List.rev state.choices) ~f:(fun (_, rest) ->
         List.map rest ~f:(obj_exn t)))
  | seat :: rest ->
    let eval = evaluate_battlefield t in
    let ids =
      List.filter t.battlefield ~f:(fun id ->
        Option.exists (Map.find eval id) ~f:(fun ev ->
          Seat.equal ev.controller seat && Evaluated_characteristics.is_creature ev))
    in
    let state = { state with remaining = rest } in
    if List.is_empty ids
    then collect_keepers t ctx state
    else
      choose_cards
        t
        seat
        (question_with_prior state.announced "Choose a creature to keep")
        ~min:1
        ~max:1
        ids
        (Effect_choice (ctx, Keep_creature (state, ids)))
;;

let join_forces t ctx total = function
  | [] ->
    List.iter (apnap_order_in_game t ~active:t.active_seat) ~f:(fun seat ->
      draw_cards t seat total)
  | seat :: rest ->
    let sp = player t seat in
    (* CR 106.4, 605.3a. Solve just the selected contribution on resumption. *)
    let max =
      Cr_mana.max_affordable_x
        ~pool:sp.mana_pool
        ~sources:(untapped_mana_sources t seat)
        ~life_available:(payable_life sp)
        ~damage_loss:(mana_damage_loss t seat)
        ~cost:(Cr_mana_cost.make ~x_count:1 [])
        ()
    in
    choose_one
      t
      seat
      (sprintf "Join forces — %d contributed" total)
      (List.init (max + 1) ~f:(fun n -> sprintf "Pay {%d}" n))
      (Effect_choice (ctx, Join_forces (total, rest)))
;;

let order_top t (ctx : F.context) ids rest may_shuffle =
  if List.length ids > 1 then conceal_reordered_cards t ids;
  (player t ctx.controller).library <- ids @ rest;
  if may_shuffle
  then
    choose_one
      t
      ctx.controller
      ctx.source_name
      [ "Keep order"; "Shuffle" ]
      (Effect_choice (ctx, Shuffle))
;;

let order_bottom t controller ids rest =
  conceal_reordered_cards t ids;
  (player t controller).library <- rest @ ids
;;

let order_kept t controller surveil picks keep rest =
  if surveil then moves t Graveyard (List.rev picks) else conceal_reordered_cards t picks;
  if List.length keep > 1 then conceal_reordered_cards t keep;
  (player t controller).library <- (keep @ rest @ if surveil then [] else picks)
;;

let gifts_split t (ctx : F.context) opp chosen =
  (* CR 701.20a. Reveal the completed search to every player through the opponent's choice
     and the move. Zone changes reset visibility. *)
  let found = List.rev chosen in
  if List.is_empty found
  then (
    let p = player t ctx.controller in
    p.library <- shuffled_library t p.library)
  else (
    List.iter found ~f:(fun id -> (obj_exn t id).visibility <- Public);
    let names = List.map found ~f:(fun id -> Cr_object.physical_name (obj_exn t id)) in
    report_resolution t ("Revealed " ^ String.concat ~sep:", " names);
    choose_cards
      t
      opp
      "Gifts Ungiven — choose two for the graveyard"
      ~min:2
      ~max:2
      found
      (Effect_choice (ctx, Gifts_split found)))
;;

let gifts_pick t (ctx : F.context) opp chosen =
  let ids =
    List.filter (player t ctx.controller).library ~f:(fun id ->
      not
        (List.exists chosen ~f:(fun other ->
           String.equal
             (Cr_object.physical_name (obj_exn t id))
             (Cr_object.physical_name (obj_exn t other)))))
  in
  if List.length chosen = 4 || List.is_empty ids
  then gifts_split t ctx opp chosen
  else
    choose_cards
      t
      ctx.controller
      "Gifts Ungiven — select another card or finish"
      ~min:0
      ~max:1
      ids
      (Effect_choice (ctx, Gifts_pick (opp, chosen, ids)))
;;

let redirect t sid target =
  let item =
    List.find_exn t.stack ~f:(fun item -> Ids.Stack_item_id.equal sid item.stack_id)
  in
  let changed = retarget t item target in
  check_ward_trigger t ~caster:item.controller ~target:changed.target ~stack_id:sid;
  t.stack
  <- List.map t.stack ~f:(fun current ->
       if Ids.Stack_item_id.equal current.stack_id sid
       then changed
       else (
         (* CR 608.2h, 707.10. A pending Storm ability needs the last target even if the
            spell is countered after redirection. *)
         match current.kind with
         | Triggered ({ subject = Some (Event_spell (spell, keyword)); _ } as tr)
           when Ids.Stack_item_id.equal spell.stack_id sid ->
           { current with
             kind = Triggered { tr with subject = Some (Event_spell (changed, keyword)) }
           }
         | _ -> current))
;;

let warp t ctx tid =
  let victim = obj_exn t tid in
  let owner = victim.owner in
  let op = player t owner in
  op.library <- shuffled_library t op.library;
  match op.library with
  | top_id :: _ ->
    let top = obj_exn t top_id in
    let selector = selector_for t ctx (evaluate_battlefield t) in
    if matches_in t selector Permanent top_id
    then (
      report_resolution
        t
        (sprintf
           "Chaos Warped %s into %s"
           (Cr_object.physical_name victim)
           (Cr_object.physical_name top));
      enter_battlefield_object t top ~controller:owner ())
    else
      report_resolution
        t
        (sprintf
           "Chaos Warped %s (revealed nonpermanent %s)"
           (Cr_object.physical_name victim)
           (Cr_object.physical_name top))
  | [] -> report_resolution t "Chaos Warped (empty library)"
;;

let rec resolve t (ctx : F.context) (eff : Dsl.Effect.t) : string =
  let { F.controller; source_id; source_name; target; chosen_x; trigger_amount
      ; affected_seat; event_subject; item } = ctx in
  let next (step : F.step) = effect_step t ctx step in
  let ask choice = Effect_choice (ctx, choice) in
  let eval = evaluate_battlefield t in
  let p = player t controller in
  let choice = Option.value_map item ~default:No_choice ~f:(fun item -> item.choice) in
  let selected = additional_targets choice in
  (* CR 113.7a: abilities survive their sources. Only instructions acting on the original source require
     that object still to be present. *)
  let source = Option.bind item ~f:ability_source in
  let selector = lazy (selector_for t ctx eval) in
  let matches_card filter id = matches_in t (Lazy.force selector) filter id in
  let known = Option.bind source ~f:(last_known t) in
  let same_source () = Option.value_map source ~default:true ~f:(same_source_object t) in
  (* CR 400.7e. A leaves trigger can refer to the immediate destination object, but never
     to a card that has left that zone and returned. An activation has no such exception. *)
  let same_source_or_destination (obj : Cr_object.t) =
    same_source ()
    || match item, known with
       | Some { kind = Triggered _; _ }, Some info -> Timestamp.equal info.became obj.timestamp
       | _ -> false
  in
  let source_present ?(include_phased = false) () =
    let obj = obj_exn t source_id in
    same_source () && Zone.equal obj.zone Battlefield && (include_phased || not obj.phased_out)
  in
  let source_characteristics () =
    match source, known, item with
    | Some ability, Some info, _ ->
      Option.map info.characteristics ~f:(fun ev -> filter_source t ability, ev)
    | _, _, Some { kind = Spell { plan; _ }; _ } -> Some (spell_characteristics t ~controller plan)
    | _, _, _ -> Option.map (Map.find eval source_id) ~f:(fun ev -> obj_exn t source_id, ev)
  in
  let copiable_face () =
    match source_characteristics () with
    | Some (_, ev) -> ev.face
    | None -> Cr_object.current_face (obj_exn t source_id)
  in
  let source_card_name () =
    match source_characteristics () with
    | Some (_, ev) -> ev.name
    | None -> Cr_object.name (obj_exn t source_id)
  in
  (* CR 119.9–10, 120.3f. One instruction dealing damage simultaneously gives one lifelink gain, even
     across players and permanents. A new instruction (including another resolution) starts a fresh total. *)
  let damage_many ?(name = source_name) ?by targets amount =
    (* CR 702.2e, 702.15c–d. Use the departed source's characteristics, or the spell's own keywords when
       the source is on the stack. *)
    let damage_source = match by with Some _ -> by | None -> source_characteristics () in
    let ev = Option.map damage_source ~f:snd in
    let has kw = Option.exists ev ~f:(fun ev -> Evaluated_characteristics.has_keyword ev kw) in
    let source_controller = Option.value_map ev ~default:controller ~f:(fun ev -> ev.controller) in
    let deathtouch = has Deathtouch in
    let lifelink = has Lifelink in
    let packet_source =
      match by with
      | Some (obj, _) -> Some obj.id
      | None -> Option.some_if (same_source ()) source_id
    in
    let effects = ref [] in
    let on_prevented sfx = effects := List.rev_append sfx !effects in
    let to_creatures = ref 0 in
    let on_source_damage _ n = to_creatures := !to_creatures + n in
    let dealt =
      List.sum (module Int) targets ~f:(fun target ->
        deal_damage
          t
          ?damage_source
          ~source_id:packet_source
          ~source_controller
          ~source_name:name
          ~target
          ~amount
          ~is_combat:false
          ~deathtouch
          ~on_source_damage ~on_prevented
          ())
    in
    Option.iter damage_source ~f:(fun source ->
      trigger_source_damage t ~is_combat:false source !to_creatures);
    if dealt > 0 && lifelink then gain_life t source_controller dealt ~reason:(name ^ " lifelink");
    if not (List.is_empty !effects) then damage_side_effects t (List.rev !effects);
    dealt
  in
  let gift =
    match choice with
    | Promised_gift s -> Some s
    | _ -> None
  in
  let transfer changes =
    grant_control t ~source_id ~source_controller:controller ~duration:Permanent_indefinite changes
  in
  let moves = moves t in
  let move zone id = moves zone [ id ] in
  let return_to_hand (obj : Cr_object.t) =
    move Hand obj.id;
    if obj.is_commander then next (Report_return obj.id)
  in
  let draw = draw_cards t controller in
  let previous = previous_result t in
  let previous_cards zone =
    Option.value_map previous ~default:[] ~f:(fun res ->
      List.filter_map res.objects ~f:(fun (saved, _) ->
        let current = obj_exn t saved.id in
        Option.some_if
          (Zone.equal current.zone zone
           && Timestamp.equal current.timestamp saved.timestamp)
          (track_source current)))
  in
  let linked_cards zone =
    match item with
    | Some { kind = Triggered { subject = Some (Event_cards links); _ }; _ } ->
      List.filter links ~f:(fun link ->
        same_source_object t link && Zone.equal (obj_exn t link.source_id).zone zone)
    | _ -> []
  in
  let run body = resolve t ctx (Core body) in
  let record = record t in
  let record_object (obj : Cr_object.t) =
    let ev = characteristics t obj in
    record
      ~objects:[ obj, ev ]
      ~controller:ev.controller
      ~power:(Evaluated_characteristics.effective_power ev)
      ~mana_value:ev.mana_value
      1
  in
  let target_player =
    match target with
    | Some (Player s) -> Some s
    | _ -> None
  in
  let value_for recipient expr =
    Eval_filter.quantity ?previous ?target_player ?recipient (Lazy.force selector) ~controller expr
  in
  let value q = value_for None q in
  let number q = Int.max 0 (value q) in
  let seats () = apnap_order_in_game t ~active:t.active_seat in
  let recipients (who : Dsl.Recipient.player) =
    let one seat = List.filter (Option.to_list seat) ~f:(still_playing t) in
    match who with
    | Controller -> one (Some controller)
    | Previous_controller -> one (Option.bind previous ~f:(fun r -> r.controller))
    | Previous_decliners -> Option.value_map previous ~default:[] ~f:(fun r -> r.decliners)
    | Target _ -> one target_player
    | Each relation -> List.filter (seats ()) ~f:(Eval_filter.player (Lazy.force selector) relation)
    | You_and other ->
      let other =
        match other with
        | `Affected_player -> affected_seat
        | `Player _ -> target_player
      in
      List.filter (seats ()) ~f:(fun s ->
        Seat.equal s controller || Option.exists other ~f:(Seat.equal s))
  in
  let amounts who q = List.map (recipients who) ~f:(fun s -> s, Int.max 0 (value_for (Some s) q)) in
  let targets = Option.to_list target @ selected in
  let current = function
    | Action.Target.Permanent id as tgt
      when Map.mem eval id && Option.value_map item ~default:true ~f:(fun i -> same_target_object t i tgt)
      -> Some (obj_exn t id)
    | _ -> None
  in
  let matching ?affected filter =
    let ctx = Lazy.force selector in
    let ctx =
      match affected with
      | Some _ -> { ctx with affected }
      | None -> ctx
    in
    matching_in t eval ctx filter
  in
  let permanents (who : Dsl.Recipient.objects) =
    match who with
    | Matching filter -> matching filter
    | Previous_permanents ->
      List.filter_map (previous_cards Battlefield) ~f:(fun link ->
        Option.some_if (Map.mem eval link.source_id) (obj_exn t link.source_id))
    | Target _ -> List.filter_map (Option.to_list target) ~f:current
    | One_or_two _ | Up_to _ -> List.filter_map targets ~f:current
    | Event_permanent ->
      (match event_subject with
       | Some (Permanent id) when Map.mem eval id -> [ obj_exn t id ]
       | _ -> [])
  in
  let event_controller () =
    (* CR 608.2h. The victim is fixed by the event, but its controller is read now or from the last known
       characteristics of that visit. *)
    match item with
    | Some { kind = Triggered { subject = Some (Event_permanent victim); _ }; _ } ->
      if same_source_object t victim
      then Some (obj_exn t victim.source_id).controller
      else
        Option.bind (last_known t victim) ~f:(fun info ->
          Option.map info.characteristics ~f:(fun ev -> ev.controller))
    | _ -> None
  in
  let graveyard_target () =
    match target with
    | Some (Permanent id as tgt)
      when Zone.equal (obj_exn t id).zone Graveyard
           && Option.value_map item ~default:true ~f:(fun i -> same_target_object t i tgt) ->
      Some (obj_exn t id)
    | _ -> None
  in
  let test (cond : Dsl.Core_effect.condition) =
    match cond with
    | Check (Compare (a, op, b) as cond) ->
      let left = value a and right = value b in
      Cr_engine_loop.observe_condition t ~source_id cond ~left ~right;
      Eval_filter.compare_int left op right
    | Check cond -> static_condition (Lazy.force selector) ~value cond
    | Paid_with color ->
      let spent =
        match item with
        | Some { kind = Spell { origin = Cast_copy colors; _ }; _ } -> colors
        | Some { kind = Spell { origin = Spell_copy; _ }; _ } -> []
        | _ -> (obj_exn t source_id).mana_spent_colors
      in
      List.mem spent color ~equal:Card.Color.equal
    | Graveyard_target_matches (_, filter) ->
      Option.exists (graveyard_target ()) ~f:(fun obj -> matches_card filter obj.id)
    | Hand_contains filter -> List.exists p.hand ~f:(matches_card filter)
    | Dealt_excess_damage -> Option.exists previous ~f:(fun r -> r.excess_damage)
    | Graveyard_contains filter -> List.exists p.graveyard ~f:(matches_card filter)
    | Cast_outside_hand ->
      Option.exists item ~f:(fun i ->
        match i.kind with
        | Spell { plan; origin = Cast_card | Cast_copy _ } ->
          not (Zone.equal plan.from_zone Hand)
        | _ -> false)
    | Cast_from zone ->
      Option.exists item ~f:(fun i ->
        match i.kind with
        | Spell { plan; origin = (Cast_card | Cast_copy _) } -> Zone.equal plan.from_zone zone
        | _ -> false)
    | Kicked ->
      Option.exists item ~f:(fun i ->
        match i.kind with
        | Spell { plan; _ } ->
          List.exists plan.additional_costs ~f:(function Kicker _ -> true | _ -> false)
        | _ -> false)
    | Resolution_number n ->
      (match item with
       | Some { kind = Triggered { ability_index = Some index; source; _ }; _ } ->
         Option.bind (Map.find t.ability_resolutions source.source_timestamp) ~f:(fun by_slot ->
           Map.find by_slot index) |> Option.exists ~f:(Int.equal n)
       | _ -> false)
    | Active_opponent_with_cards minimum ->
      (not (Seat.equal controller t.active_seat)) && List.length (player t t.active_seat).hand >= minimum
  in
  let resolve_core (body : Dsl.Core_effect.t) =
    match body with
    | Nop | Require_target _ -> "Resolved"
    | Up_to_one_target { chosen; declined; _ } -> run (if Option.is_some target then chosen else declined)
    | Sequence [] -> "Resolved"
    | Sequence (first :: rest) ->
      let first_summary = run first in
      let first_legacy = returned_legacy_summary t in
      let first_result = previous_result t in
      next (Resolve_sequence rest);
      (* Resolution text is part of the event digest. Retain the principal action when later instructions
         compensate the affected controller. *)
      (match first, rest with
       | ( Move_object (Permanent (_, (Destroy _ | Exile)))
         , [ Create_token { who = Previous_controller; tokens = `Batch [ token ]; count = Const 1 } ] ) ->
         let suffix = token_label token in
         set_returned_legacy_summary
           t
           (Option.map first_legacy ~f:(fun s -> sprintf "%s and gave %s token" s suffix));
         sprintf "%s and gave %s token" first_summary suffix
       | Move_object (Permanent (_, Exile)), [ Gain_life (Previous_controller, Previous_power) ] ->
         (match first_result with
          | Some { controller = Some seat; power; _ } ->
            let fmt s =
              sprintf "%s (%s gained %d life)" s (Seat.to_string seat) (Int.max 0 power)
            in
            set_returned_legacy_summary t (Option.map first_legacy ~f:fmt);
            fmt first_summary
          | _ ->
            set_returned_legacy_summary t first_legacy;
            first_summary)
       | Move_matching _, [ Gain_life (Controller, Previous_count) ] | Counter_spell _, _ ->
         set_returned_legacy_summary t first_legacy;
         first_summary
       | Lose_life (Each Opponent, quantity), [ Gain_life (Controller, Previous_count) ] ->
         set_returned_legacy_summary t None;
         let lost = Option.value_map first_result ~default:0 ~f:(fun r -> r.count) in
         (match quantity, chosen_x with
          | Scale (_, X), Some x -> sprintf "%s (X=%d): drained %d total life" source_name x lost
          | _ -> sprintf "Drained %d total life" lost)
       | ( Lose_life (Each Affected_player, Const n)
         , [ Gain_life (Controller, Previous_count) ] ) ->
         set_returned_legacy_summary t None;
         Option.value_map affected_seat ~default:source_name ~f:(fun seat ->
           sprintf "Drained %s for %d" (Seat.to_string seat) n)
       | Gain_life (Controller, (Count_objects _ as quantity)), [ Draw (Controller, q) ]
         when Quantity.equal quantity q ->
         set_returned_legacy_summary t None;
         let n = number quantity in
         sprintf "%s: X=%d (gained %d life, drew %d)" source_name n n n
       | _ ->
         set_returned_legacy_summary t None;
         source_name)
    | If { cond; then_; else_ } -> run (if test cond then then_ else else_)
    | May (Reflexive_sacrifice { count = `Fixed n; filter; _ })
      when List.length (matching (And [ Controlled_by You; filter ])) < n -> source_name
    | Reflexive_sacrifice { filter; count; label; body } ->
      let candidates = matching (And [ Controlled_by You; filter ]) |> List.map ~f:(fun o -> o.id) in
      let min, max = match count with `X -> 0, List.length candidates | `Fixed n -> n, n in
      if max = 0 then next (Queue_reflexive (0, label, body))
      else if List.length candidates >= min then
        choose_cards t controller "Choose permanents to sacrifice" ~min ~max candidates
          (ask (Sacrifice_for_trigger (candidates, label, body)));
      source_name
    | May body ->
      choose_one t controller source_name [ "Accept"; "Decline" ] (ask (May body));
      source_name
    | Choose_in_turn { who; header; choices } ->
      next (Next_chooser (recipients who, header, choices));
      source_name
    | Modal { header; presentation; min_choices; max_choices; modes } ->
      (* Spell modes have already been announced. Only choices without chosen targets can be made in the
         middle of resolution. *)
      assert (not (Dsl.Effect.has_chosen_target eff));
      let presented = List.mapi modes ~f:(fun i (label, _) -> i, label) in
      let presented =
        match presentation with
        | `Printed -> presented
        | `Reversed -> List.rev presented
      in
      choose
        t
        controller
        header
        ~min:min_choices
        ~max:max_choices
        (List.map presented ~f:snd)
        (ask (Modal (List.map modes ~f:snd, List.map presented ~f:fst)));
      source_name
    | Draw (who, count) ->
      let requests = amounts who count in
      let seats = List.map requests ~f:fst in
      let total () = List.sum (module Int) seats ~f:(fun s -> (player t s).cards_drawn_this_turn) in
      let before = total () in
      List.iter requests ~f:(fun (s, n) -> draw_cards t s n);
      next (Record_draws (seats, before));
      (match who, requests with
       | Controller, [ (_, n) ] -> sprintf "Drew %d card(s)" n
       | Each Any, (_, n) :: _ -> sprintf "Each player drew %d card(s)" n
       | You_and _, _ -> "You and the other player each draw a card"
       | _, [ (s, n) ] -> sprintf "%s drew %d card(s)" (Seat.to_string s) n
       | _ -> source_name)
    | Discard { who; count; filter } ->
      let requests =
        List.map (amounts who count) ~f:(fun (s, n) ->
          s, n, List.filter (player t s).hand ~f:(matches_card filter))
      in
      let counts =
        List.map requests ~f:(fun (_, n, ids) -> Int.min n (List.length ids))
      in
      record
        ~maximum:(List.fold counts ~init:0 ~f:Int.max)
        (List.sum (module Int) counts ~f:Fn.id);
      discard_together ~filter t ctx [] requests;
      source_name
    | Mill (who, count) ->
      let ids = List.concat_map (amounts who count) ~f:(fun (s, n) -> List.take (player t s).library n) in
      mill t ids;
      next (Record_cards ids);
      sprintf "Milled %d card(s)" (List.length ids)
    | Gain_life (who, amount) ->
      let requests = amounts who amount in
      let gained =
        List.sum (module Int) requests ~f:(fun (s, n) ->
          let before = (player t s).life in
          let reason =
            match amount with
            | Count_objects _ | Life_lost_this_turn _ -> source_card_name ()
            | _ -> source_name
          in
          gain_life t s n ~reason;
          Int.max 0 ((player t s).life - before))
      in
      record gained;
      (match requests with
       | [ (_, n) ] ->
         (match amount with
          | Life_lost_this_turn _ -> sprintf "%s gained %d life" (source_card_name ()) n
          | _ -> sprintf "Gained %d life" n)
       | _ -> source_name)
    | Lose_life (who, amount) ->
      let requests =
        match who with
        | Each Opponent ->
          List.map (opponents_in_game t controller) ~f:(fun seat ->
            seat, Int.max 0 (value_for (Some seat) amount))
        | _ -> amounts who amount
      in
      let reason =
        match who, amount, item with
        | Each Opponent, Devotion _, _ | Each Opponent, _, Some { kind = Activated _; _ } ->
          source_card_name ()
        | _ -> source_name
      in
      let lost =
        List.sum (module Int) requests ~f:(fun (s, n) ->
          let before = (player t s).life in
          lose_life t s n ~reason ();
          Int.max 0 (before - (player t s).life))
      in
      record lost;
      (match who, requests with
       | Each Opponent, (_, n) :: _ -> sprintf "Each opponent lost %d life" n
       | _, [ (s, n) ] -> sprintf "%s lost %d life" (Seat.to_string s) n
       | _ -> source_name)
    | Deal_damage (recipient, amount) ->
      (* A creature instructed to deal damage is the source, so use its
         power, deathtouch, lifelink, controller and damage triggers. *)
      let by = match recipient, target with
        | From_creature _, Some (Permanent id) -> Option.map (Map.find eval id) ~f:(fun ev -> obj_exn t id, ev)
        | _ -> None
      in
      let n = match by with
        | None -> number amount
        | Some (source, _) ->
          let ctx = { (Lazy.force selector) with source = Some source } in
          Int.max 0 (Eval_filter.quantity ?previous ctx ~controller amount)
      in
      let player_target seat =
        Option.bind seat ~f:(fun s -> Option.some_if (still_playing t s) (Action.Target.Player s))
      in
      let victims, amount =
        match recipient with
        | Target _ -> Option.to_list target, n
        | From_creature _ -> (if Option.is_some by then selected else []), n
        | Random_player who ->
          let players = recipients (Each who) in
          (match players with
           | [] -> [], n
           | _ ->
             let index = Splittable_random.int t.rng ~lo:0 ~hi:(List.length players - 1) in
             [ Player (List.nth_exn players index) ], n)
        | Divide_between_two _ ->
          ( targets
          , (match choice with
             | Additional_targets _ -> n / 2
             | _ -> n) )
        | Event_subject -> Option.to_list event_subject, n
        | Event_controller -> Option.to_list (player_target (event_controller ())), n
        | Affected_player -> Option.to_list (player_target affected_seat), n
      in
      (* CR 120.10. Measure lethal damage before the event, and compare
         against the damage actually dealt after prevention. *)
      let lethal =
        match victims with
        | [ Permanent id ] ->
          Option.bind (Map.find eval id) ~f:(fun ev ->
            if not (Evaluated_characteristics.is_creature ev) then None
            else
              let remaining = Evaluated_characteristics.effective_toughness ev - (obj_exn t id).damage_marked in
              let source = match by with Some _ -> by | None -> source_characteristics () in
              let deathtouch = Option.exists source ~f:(fun (_, e) ->
                Evaluated_characteristics.has_keyword e Deathtouch) in
              Some (Int.max 0 (if deathtouch then Int.min 1 remaining else remaining)))
        | _ -> None
      in
      let name = Option.map by ~f:(fun (_, ev) -> ev.name) in
      let dealt = damage_many ?name ?by victims amount in
      record ~excess_damage:(Option.exists lethal ~f:(fun n -> dealt > n)) dealt;
      sprintf "Dealt %d damage" dealt
    | Deal_damage_each { players; objects; amount } ->
      let n = number amount in
      (* Damage to each opponent uses order around the table from the controller. Simultaneous player
         choices use APNAP instead. *)
      let victims =
        (match players with
         | Some (Each Opponent) -> opponents_in_game t controller
         | _ -> Option.value_map players ~default:[] ~f:recipients)
        |> List.map ~f:(fun s -> Action.Target.Player s)
      in
      let affected =
        match players with
        | Some (Target _) -> target_player
        | _ -> None
      in
      let objects =
        Option.value_map objects ~default:[] ~f:(fun filter ->
          matching ?affected (And [ filter; Or [ Has_type Creature; Planeswalker ] ]))
      in
      let creatures = List.map objects ~f:(fun o -> Action.Target.Permanent o.id) in
      record (damage_many (victims @ creatures) n);
      (match players, objects, body with
       | Some (Each Opponent), _, Deal_damage_each { objects = None; _ } ->
         sprintf "Dealt %d damage to each opponent" n
       | Some (Each Opponent), _, _ ->
         if List.exists objects ~f:(fun o -> (Map.find_exn eval o.id).is_planeswalker)
         then sprintf "Dealt %d damage to each opponent and their creatures and planeswalkers" n
         else sprintf "Dealt %d damage to each opponent and their creatures" n
       | Some (Each Any), _, _ -> sprintf "Each player took %d damage" n
       | ( None
         , _
         , Deal_damage_each { objects = Some (And [ Controlled_by Opponent; Has_type Creature ]); _ } ) ->
         sprintf "Dealt %d damage to each opponent's creature" n
       | None, _, Deal_damage_each { objects = Some (Has_type Creature); _ } ->
         sprintf "Dealt %d damage to each creature" n
       | _ -> source_name)
    | Move_object movement ->
      (* An unavailable object produces an empty result. A later instruction must never see an older
         object's power or controller instead. *)
      record 0;
      let permanent destination victim =
        match victim with
        | None -> "Target left battlefield"
        | Some (obj : Cr_object.t) ->
          record_object obj;
          let label = summary_object_label t obj in
          (match (destination : Dsl.Movement.destination) with
           | Destroy _ ->
             if destroy_permanent t obj ~bypass_indestructible:false ()
             then with_legacy_summary t label ~f:(sprintf "Destroyed %s")
             else (
               set_result t (Option.map (previous_result t) ~f:(fun r -> { r with count = 0 }));
               with_legacy_summary t label ~f:(sprintf "%s is indestructible"))
           | Exile ->
             move Exile obj.id;
             with_legacy_summary t label ~f:(sprintf "Exiled %s")
           | Hand ->
             return_to_hand obj;
             with_legacy_summary t label ~f:(sprintf "Returned %s to hand")
           | Sacrifice ->
             if Seat.equal (Map.find_exn eval obj.id).controller controller
             then sacrifice_together t [ obj ]
             else record 0;
             set_returned_legacy_summary t None;
             source_name)
      in
      let graveyard f =
        match graveyard_target () with
        | Some obj ->
          record_object obj;
          f obj
        | None -> "No matching card in graveyard"
      in
      (match movement with
       | Linked action ->
         let zone =
           match action with
           | `Exile | `Sacrifice -> Zone.Battlefield
           | `Bottom | `Return -> Exile
         in
         let cards =
           linked_cards zone
           |> List.filter_map ~f:(fun link ->
             let obj = obj_exn t link.source_id in
             Option.some_if (not obj.phased_out) obj)
         in
         let ids = List.map cards ~f:(fun o -> o.id) in
         (match action with
          | `Sacrifice -> sacrifice_together t cards
          | `Exile -> moves Exile ids
          | `Return ->
            enter_battlefield_together t (List.map cards ~f:(fun o -> o, o.owner))
          | `Bottom when List.length ids < 2 -> moves ~top:false Library ids
          | `Bottom ->
            let n = List.length ids in
            choose_cards
              t
              controller
              "Order exiled cards on the bottom of the library"
              ~min:n
              ~max:n
              ids
              (ask (Bottom_linked ids)));
         source_name
       | Exile_top (who, limit) ->
         let ids =
           List.concat_map (recipients who) ~f:(fun seat ->
             let library = (player t seat).library in
             match limit with
             | `Count q -> List.take library (number q)
             | `Until filter ->
               (match List.findi library ~f:(fun _ id -> matches_card filter id) with
                | None -> library
                | Some (index, _) -> List.take library (index + 1)))
         in
         moves Exile ids;
         next (Record_cards ids);
         source_name
       | Open_attraction ->
         (match List.hd p.attraction_deck with
          | None -> "Attraction deck is empty"
          | Some id ->
            let card = obj_exn t id in
            enter_battlefield_object t card ~controller ();
            record_object card;
            "Opened " ^ Cr_object.physical_name card)
       | Random_card direction ->
         let ids, destination =
           match direction with
           | `Discard -> p.hand, Zone.Graveyard
           | `Graveyard_to_hand -> p.graveyard, Zone.Hand
         in
         (match ids with
          | [] -> "No cards to move"
          | _ ->
            let index = Splittable_random.int t.rng ~lo:0 ~hi:(List.length ids - 1) in
            let obj = obj_exn t (List.nth_exn ids index) in
            record_object obj;
            move destination obj.id;
            sprintf
              "Moved %s to %s at random"
              (Cr_object.physical_name obj)
              (Zone.to_string destination))
       | Permanent (_, dest) -> permanent dest (Option.bind target ~f:current)
       | Event_permanent dest -> permanent dest (List.hd (permanents Event_permanent))
       | Source (zone, destination) ->
         let obj = obj_exn t source_id in
         let present =
           match zone with
           | `Battlefield -> source_present ()
           | `Graveyard -> same_source_or_destination obj && Zone.equal obj.zone Graveyard
           | `Stack ->
             Zone.equal obj.zone Stack
             && (match item with Some {kind=Spell {origin=Cast_card; _}; _} -> true | _ -> false)
         in
         if present
         then (
           record_object obj;
           match destination with
           | `Exile -> move Exile source_id
           | `Hand -> move Hand source_id
           | `Library_top -> move Library source_id
           | `Library_bottom -> moves ~top:false Library [ source_id ]
           | `Sacrifice -> ignore (permanent Sacrifice (Some obj) : string))
         else record 0;
         source_name
       | From_graveyard_up_to _ ->
         let ids = List.filter_map targets ~f:(function
           | Permanent id when Zone.equal (obj_exn t id).zone Graveyard -> Some id
           | _ -> None)
         in
         record (List.length ids);
         moves Hand ids;
         source_name
       | From_graveyard (_, destination) ->
         graveyard (fun obj ->
           match destination with
           | `Hand ->
             return_to_hand obj;
             sprintf "Returned %s from graveyard to hand" (Cr_object.physical_name obj)
           | `Library_top ->
             move Library obj.id;
             source_name)
       | Reanimate { tapped; _ } ->
         graveyard (fun obj ->
           enter_battlefield_object t obj ~controller ~force_tapped:tapped ();
           next (Refresh_card obj.id);
           sprintf "Reanimated %s" (Cr_object.physical_name obj))
       | Exile_card _ ->
         graveyard (fun obj ->
           move Exile obj.id;
           next (Refresh_card obj.id);
           source_name)
       | Bounce _ ->
         (match target with
          | Some (Stack_item sid) ->
            (match List.find t.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id sid) with
             | Some item ->
               (match item.kind with
                | Spell { plan; origin } ->
                  let _, ev = spell_characteristics t ~controller:item.controller plan in
                  record
                    ~controller:item.controller
                    ~mana_value:ev.mana_value
                    ~power:(Evaluated_characteristics.effective_power ev)
                    1;
                  (match origin with Cast_card -> move Hand plan.obj_id | Cast_copy _ | Spell_copy -> ())
                | _ -> ());
               next (Remove_spell sid);
               sprintf "Returned %s from the stack" item.card_name
             | None -> "Target spell gone")
          | _ -> permanent Hand (Option.bind target ~f:current))
       | Tuck _ ->
         (match Option.bind target ~f:current with
          | Some obj ->
            record_object obj;
            choose_one
              t
              obj.owner
              ("Put "
               ^ (if obj.face_down
                  then format_object_for_viewer t ~viewer:(Some obj.owner) obj.id
                  else Cr_object.physical_name obj)
               ^ " on top or bottom of your library?")
              [ "Top"; "Bottom" ]
              (ask (Tuck obj.id));
            "Owner chooses top or bottom"
          | None -> "Target left battlefield")
       | Flicker _ ->
         (match Option.bind target ~f:current with
          | Some obj ->
            record_object obj;
            move Exile obj.id;
            if (not obj.is_token) && Zone.equal obj.zone Exile && still_playing t obj.owner
            then (
              enter_battlefield_object t obj ~controller:obj.owner ();
              with_legacy_summary
                t
                (summary_object_label ~ba0d59a_used_public_permanent:true t obj)
                ~f:(sprintf "Flickered %s"))
            else
              with_legacy_summary
                t
                (summary_object_label ~ba0d59a_used_public_permanent:true t obj)
                ~f:(sprintf "Exiled %s")
          | None -> "Target left battlefield"))
    | Move_matching { from_zone; filter; destination } ->
      let victims =
        match from_zone with
        | `Battlefield -> matching filter
        | `Previous_cards ->
          Option.value_map previous ~default:[] ~f:(fun result ->
            List.filter_map result.objects ~f:(fun (saved, _) ->
              let current = obj_exn t saved.id in
              Option.some_if
                (saved.timestamp = current.timestamp && Zone.equal current.zone Graveyard
                 && matches_card filter current.id)
                current))
        | `Graveyards who ->
          List.concat_map (recipients who) ~f:(fun s ->
            List.filter_map (player t s).graveyard ~f:(fun id ->
              Option.some_if (matches_card filter id) (obj_exn t id)))
      in
      let ids = List.map victims ~f:(fun obj -> obj.id) in
      let action, count =
        match destination with
        | Exile ->
          moves Exile ids;
          "Exiled", List.length ids
        | Destroy _ -> "Destroyed", destroy_permanents t victims
        | Hand ->
          moves Hand ids;
          "Returned", List.length ids
        | Sacrifice ->
          let owned = List.filter victims ~f:(fun obj -> Seat.equal obj.controller controller) in
          sacrifice_together t owned;
          "Sacrificed", List.length owned
      in
      if Dsl.Movement.equal_destination destination Exile
      then next (Record_cards ids)
      else record count;
      let noun =
        match from_zone, filter with
        | (`Previous_cards | `Graveyards _), _ -> "card"
        | `Battlefield, Has_type Creature -> "creature"
        | `Battlefield, _ -> "permanent"
      in
      sprintf "%s %d %s(s)" action count noun
    | Choose_cards { who; from_zone; filter; min; max; destination; prompt; decline } ->
      let filter =
        match destination with
        | `Battlefield -> Object_filter.And [ Permanent; filter ]
        | `Discard | `Sacrifice | `Hand | `Library_top | `Library_bottom -> filter
      in
      let task = F.Select { from_zone; filter; min; max; destination; prompt; decline } in
      next (Collect_players { task; remaining = recipients who; count = 0; picks = [] });
      source_name
    | Sacrifice_choice { who; filter; count } ->
      collect_sacrifices t ctx
        { filter; announced = []; victims = []; remaining = amounts who count };
      source_name
    | Counter_spell { target = spec; unless_pay } ->
      record 0;
      let recipient =
        match spec with
        | `Event_stack_item -> event_subject
        | `Spell _ -> target
      in
      (match recipient with
       | Some (Stack_item sid) ->
         (match List.find t.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id sid) with
          | None -> "Target spell already left stack"
          | Some target_item ->
            let caster = target_item.controller in
            record ~controller:caster 0;
            let payment =
              Option.bind unless_pay ~f:(fun amount ->
                let tax = number amount in
                Option.map
                  (solve_mana_cost t caster (Cr_mana_cost.make ~generic:tax []))
                  ~f:(fun plan -> tax, plan))
            in
            (match payment with
             | None -> counter t controller target_item
             | Some (tax, plan) ->
               choose_one
                 t
                 caster
                 source_name
                 [ sprintf "Pay {%d}" tax; "Decline" ]
                 (ask (Counter_unless_paid (target_item, plan)));
               "Awaiting payment choice"))
       | _ -> "No target spell")
    | Create_token { who; tokens; count } ->
      let requests = amounts who count in
      let specs =
        match tokens with
        | `Batch ts -> ts
        | `Legendary token -> [ token ]
        | `Investigate -> [ Dsl.Token_spec.clue ]
      in
      let faces =
        List.map specs ~f:(fun spec ->
          let face, tapped = token_face spec in
          match tokens with
          | `Legendary _ -> Printed_characteristics.legendary face, tapped
          | _ -> face, tapped)
      in
      let events =
        List.concat_map requests ~f:(fun (seat, n) ->
          let groups = List.init n ~f:(fun _ -> faces) in
          match tokens with
          | `Investigate -> List.map groups ~f:(fun batch -> seat, batch)
          | `Legendary _ | `Batch _ -> if n > 0 then [ seat, List.concat groups ] else [])
      in
      create_events t ctx [] events;
      let total = List.sum (module Int) requests ~f:snd in
      sprintf "Created %d %s token(s)" total (String.concat ~sep:", " (List.map specs ~f:token_label))
    | Cast_now { from_zone = (`Copies_of_previous | `Copies_of_linked as mode); filter; _ } ->
      let links = match mode with
        | `Copies_of_previous -> previous_cards Exile
        | `Copies_of_linked -> linked_cards Exile
      in
      record 0;
      Cr_engine_copies.offer_copies
        t
        controller
        (List.filter links ~f:(fun link -> matches_card filter link.source_id));
      source_name
    | Cast_now { from_zone; filter; cost; put_lands } ->
      record 0;
      let ids =
        match from_zone with
        | `Hand | `Hand_sharing_type -> p.hand
        | `Copies_of_previous | `Copies_of_linked -> assert false
        | `Last_exiled | `Last_exiled_bottom_rest ->
          (* Check the card as it existed in exile as well as the spell face
             below. A failed search must not offer a cheap back face. *)
          (match List.last (previous_cards Exile) with
           | Some link when matches_card filter link.source_id -> [ link.source_id ]
           | Some _ | None -> [])
        | `Source_in_exile ->
          if same_source () && Zone.equal (obj_exn t source_id).zone Exile
          then [ source_id ]
          else []
        | `Reveal_top ->
          let top = List.take p.library 1 in
          List.iter top ~f:(fun id ->
            let card = obj_exn t id in
            report_resolution t ("Revealed " ^ Cr_object.physical_name card));
          top
      in
      (* CR 608.2g. This permission is used right now. The announcement
         still checks the chosen face, alternative cost and legal targets. *)
      let matches spell (ev : Evaluated_characteristics.t) =
        Eval_filter.matches (Lazy.force selector) filter spell ev
        && ((not (Poly.equal from_zone `Hand_sharing_type))
            ||
            match item with
            | Some
                { kind =
                    Triggered
                      { subject = Some (Event_spell ({ kind = Spell { plan; _ }; _ }, _))
                      ; _
                      }
                ; _
                } ->
              List.exists
                ev.types
                ~f:(List.mem plan.face.oracle.types ~equal:Card.Card_type.equal)
            | _ -> false)
      in
      let choices =
        List.concat_map ids ~f:(fun id ->
          let card = obj_exn t id in
          if put_lands && Card.Oracle_card.is_land (off_battlefield_face card)
          then (
            enter_battlefield_object t card ~controller ();
            [])
          else Cr_engine_copies.cast_options t ~controller ~cost ~copy:false ~matches card)
      in
      if not (List.is_empty choices) then (
        if Poly.equal from_zone `Reveal_top then List.iter ids ~f:(reveal_for_decision t);
        let header = if Cr_mana_cost.equal cost Cr_mana_cost.zero
          then "Cast without paying its mana cost?"
          else "Cast for " ^ Cr_mana_cost.to_string cost ^ "?"
        in
        choose_one t controller header ("Decline" :: List.map choices ~f:fst)
          (Stack_choice (Cast_during_resolution (List.map choices ~f:snd))));
      if Poly.equal from_zone `Last_exiled_bottom_rest
      then (
        let batch = previous_cards Exile in
        (* This batch was public, but its new order in the library is hidden. *)
        let names =
          List.map batch ~f:(fun link -> Cr_object.physical_name (obj_exn t link.source_id))
        in
        report_resolution
          t
          (if List.is_empty names then "No cards to exile" else "Exiled " ^ String.concat ~sep:", " names);
        next (Bottom_exiled_randomly batch));
      source_name
    | Copy_spell { spell = `Controlled_stack; count } ->
      Cr_engine_copies.copy_controlled_stack t ~controller (number count);
      "Copied controlled spells, then activated and triggered abilities"
    | Copy_spell { spell = (`Event_spell | `Spell _) as spell; count } ->
      let original, storm =
        match spell with
        | `Event_spell ->
          (match item with
           | Some { kind = Triggered { subject = Some (Event_spell (original, keyword)); _ }; _ } ->
             Some original, Option.is_some keyword
           | _ -> None, false)
        | `Spell _ ->
          (match target with
           | Some (Stack_item sid) ->
             List.find t.stack ~f:(fun item -> Ids.Stack_item_id.equal item.stack_id sid), false
           | _ -> None, false)
      in
      let copies = Option.value_map original ~default:0 ~f:(fun original ->
        Cr_engine_copies.start t ~controller ~storm original (number count))
      in
      if storm then sprintf "Storm — %d %s" copies (if copies = 1 then "copy" else "copies")
      else sprintf "Made %d spell copies" copies
    | Create_copy { who; copy; base_pt; tapped; nonlegendary } ->
      let face =
        match copy, target with
        | (`Source | `Attacking_other_opponents), _ -> Some (copiable_face ())
        | (#Target_spec.permanent | `Onto_others _), Some (Permanent id) ->
          Option.map (Map.find eval id) ~f:(fun ev -> ev.face)
        | _ -> None
      in
      Option.iter face ~f:(fun face ->
        let face = if nonlegendary then Printed_characteristics.without_legendary face else face in
        let face =
          Option.value_map base_pt ~default:face ~f:(fun (p, t) ->
            Printed_characteristics.with_power_toughness face p t)
        in
        match copy with
        | `Onto_others (_, filter, duration) ->
          let group =
            List.fold
              (matching filter)
              ~init:Ids.Card_instance_id.Map.empty
              ~f:(fun group obj ->
                if Option.equal Action.Target.equal target (Some (Permanent obj.id))
                then group
                else Map.set group ~key:obj.id ~data:obj.timestamp)
          in
          add_continuous
            t
            ~source_id:(Some source_id)
            ~source_controller:controller
            ~duration
            ~filter:(Resolved_group group)
            ~modification:(Copy_face face)
        | `Attacking_other_opponents ->
          let defenders = List.filter (opponents_in_game t controller)
              ~f:(fun s -> not (Option.exists affected_seat ~f:(Seat.equal s))) in
          attacking_copies t ctx { face; tapped; defenders; assignments = [] }
        | _ ->
          create_events
            t
            ctx
            []
            (List.map (recipients who) ~f:(fun seat -> seat, [ face, tapped ])));
      source_name
    | Search_library
        { who
        ; filter
        ; to_zone
        ; to_top
        ; tapped
        ; count
        ; reveal
        ; optional
        ; shuffle
        ; by_controller
        } ->
      let task =
        F.Search
          { filter
          ; to_zone
          ; to_top
          ; tapped
          ; count
          ; reveal
          ; optional
          ; shuffle
          ; by_controller
          }
      in
      next (Collect_players { task; remaining = recipients who; count = 0; picks = [] });
      source_name
    | Exile_impulse { count; duration; free_cast } ->
      let top = List.take p.library (number count) in
      moves Exile top;
      next (Grant_exile (top, duration, free_cast));
      sprintf "Impulse-exiled %d card(s)" (List.length top)
    | Grant_play_permission { cards; lands; duration; free_cast; stack_exit } ->
      (match cards with
       | Flashback_card (_, cost) ->
         Option.iter (graveyard_target ()) ~f:(fun obj ->
           grant_card ~mode:(Flashback cost) t ~player:controller ~lands:false ~zone:Graveyard obj
             ~duration ~free_cast:false ~stack_exit:Exile_on_exit)
       | Graveyard_card _ ->
         Option.iter (graveyard_target ()) ~f:(fun obj ->
           grant_card t ~player:controller ~lands ~zone:Graveyard obj ~duration ~free_cast ~stack_exit)
       | From_graveyards filter ->
         let source =
           Option.value_or_thunk source ~default:(fun () -> track_source (obj_exn t source_id))
         in
         let scope =
           Play_permission.Matching
             { filter; source; affected = affected_seat; x = chosen_x; trigger_amount }
         in
         grant_play t ~player:controller ~lands ~zone:Graveyard ~scope ~duration ~free_cast ~stack_exit
       | Exiled_source ->
         Option.iter previous ~f:(fun r ->
           List.iter r.objects ~f:(fun (obj, _) ->
             if Ids.Card_instance_id.equal obj.id source_id
             then grant_card t ~player:obj.owner ~lands ~zone:Exile (obj_exn t obj.id) ~duration ~free_cast ~stack_exit)));
      source_name
    | Schedule_delayed_trigger
        { event = Visit_chosen (filter, counter) as event
        ; whose
        ; controller = who
        ; label
        ; body
        ; _
        } ->
      let links = previous_cards Exile in
      let candidates = List.map (matching filter) ~f:(fun o -> o.id) in
      List.iter (recipients who) ~f:(fun chooser ->
        if not (List.is_empty candidates)
        then
          choose_cards
            t
            chooser
            "Choose an Attraction for the exiled card"
            ~min:1
            ~max:1
            candidates
            (ask
               (Link_permanent { candidates; links; event; whose; counter; label; body })));
      source_name
    | Schedule_delayed_trigger { event; whose; controller = who; source_zone; label; body } ->
      let obj = obj_exn t source_id in
      let eligible =
        Option.value_map source_zone ~default:true ~f:(fun zone ->
          Zone.equal obj.zone zone && same_source_or_destination obj)
      in
      let subject = match event with
        | Combat_damage_this_combat _ -> target
        | _ -> None
      in
      let linked =
        match event with
        | Linked_step (_, zone, (`Previous | `Previous_if_present)) ->
          Some (previous_cards zone)
        | Linked_step (_, zone, `Event) -> Some (linked_cards zone)
        | _ -> None
      in
      if eligible
      then (
        let source_visit = if Option.is_some source_zone then None else source in
        List.iter (recipients who) ~f:(fun controller ->
          queue_trigger
            t
            ~source_id
            ~source_name
            ~controller
            ~label
            ?source_visit
            ?linked
            ~subject
            ~delay:(event, whose, source_zone)
            (Core body)));
      source_name
    | Counters (On_source (zone, kind), count) ->
      let obj = obj_exn t source_id in
      let n = value count in
      let changed =
        if not (same_source () && Zone.equal obj.zone zone)
        then 0
        else if n < 0
        then remove_counters t obj kind (-n)
        else (
          add_counters t [ obj ] kind n;
          n)
      in
      record changed;
      source_name
    | Counters (On_permanents (who, kind), count) ->
      let n = number count in
      let objects = permanents who in
      add_counters t objects kind n;
      record (n * List.length objects);
      (match who, objects with
       | Matching Self, _ -> sprintf "Added %d counter(s) to %s" n source_name
       | Target _, [ obj ] ->
         with_legacy_summary
           t
           (summary_object_label ~ba0d59a_used_public_permanent:true t obj)
           ~f:(sprintf "Added %d counter(s) to %s" n)
       | _ -> source_name)
    | Counters (On_player (who, kind), count) ->
      let changed =
        List.sum (module Int) (recipients who) ~f:(fun seat ->
          let player = player t seat in
          let n = value_for (Some seat) count in
          let before =
            match kind with
            | `Ticket -> player.tickets
            | `Rad -> player.rad_counters
            | `Experience -> player.experience_counters
          in
          let after = Int.max 0 (before + n) in
          (match kind with
           | `Ticket -> player.tickets <- after
           | `Rad -> player.rad_counters <- after
           | `Experience -> player.experience_counters <- after);
          Int.abs (after - before))
      in
      record changed;
      source_name
    | Set_status { target = who; action; up_to } ->
      let ids = List.map (permanents who) ~f:(fun obj -> obj.id) in
      (match action, up_to with
       | `Gain_level, _ ->
         List.iter ids ~f:(fun id ->
           let obj = obj_exn t id in
           t.permanent_levels
           <- Map.update t.permanent_levels obj.timestamp ~f:(fun n ->
                1 + Option.value n ~default:1))
       | `Phase_until_visit threshold, _ ->
         let stamp = (Option.value_exn (Lazy.force selector).source).timestamp in
         phase_out t ~controller ~until_visit:(stamp, threshold) ids
       | `Choose_tap_state, _ ->
         choose_one t controller "Change tap state?" [ "Leave as is"; "Tap"; "Untap" ]
           (ask (Choose_tap_state ids))
       | (#F.tap_action as action), None -> tap_cards t action ids
       | (#F.tap_action as action), Some max when max > 0 && not (List.is_empty ids) ->
         let label = match action with `Tap -> "Tap" | _ -> "Untap" in
         choose_cards t controller (sprintf "%s up to %d permanents" label max) ~min:0 ~max ids
           (ask (Tap_cards (action, ids)))
       | _, Some _ -> ());
      (match who, action with
       | Matching Self, `Untap -> "Untapped " ^ source_name
       | _ -> source_name)
    | Apply_continuous { target = who; mods; duration } ->
      let group =
        List.fold (permanents who) ~init:Ids.Card_instance_id.Map.empty ~f:(fun members obj ->
          Map.set members ~key:obj.id ~data:obj.timestamp)
      in
      let modifications = List.map mods ~f:(concrete_mod ~value) in
      let members = Map.keys group in
      List.iter modifications ~f:(fun modification ->
        add_continuous
          t
          ~source_id:(Some source_id)
          ~source_controller:controller
          ~duration
          ~filter:(Resolved_group group)
          ~modification);
      next (Record_cards members);
      (match duration, who, modifications with
       | Until_end_of_turn, Target _, [ Add_keyword Cant_be_blocked ] ->
         "Target can't be blocked this turn"
       | Until_end_of_turn, Matching (Has_type Creature), [ Modify_pt (p, t) ] ->
         sprintf "%s: all creatures get %+d/%+d until EOT" source_name p t
       | Until_end_of_turn, Matching (And [ Has_type Creature; Controlled_by You ]), Add_keyword _ :: _ ->
         "Granted keywords to own creatures until EOT"
       | Until_end_of_turn, _, _ -> "Updated characteristics until end of turn"
       | _ -> source_name)
    | Change_control { control; duration; on_change } ->
      let transfer = grant_control t ~source_id ~source_controller:controller ~duration in
      let give obj recipient =
        let previous = obj.Cr_object.controller in
        transfer [ obj.id, recipient ];
        if (not (Seat.equal previous recipient)) && Seat.equal obj.controller recipient
        then (
          match on_change with
          | None -> ()
          | Some (`Resolve body) -> ignore (run body : string)
          | Some (`Trigger (label, body)) ->
            queue_trigger t ~source_id:obj.id ~source_name ~controller ~label (Core body))
      in
      let summary = ref "Resolved donation" in
      (match control, target, selected with
       | Give (`Self, _), Some (Player recipient), _ when source_present () ->
         give (obj_exn t source_id) recipient
       | Give (#Target_spec.permanent, _), Some tgt, [ Player recipient ] ->
         Option.iter (current tgt) ~f:(fun obj -> give obj recipient)
       | Take _, Some tgt, _ -> Option.iter (current tgt) ~f:(fun obj -> give obj controller)
       | Pass_right, _, _ when source_present () ->
         Option.iter (prev_alive_seat t controller) ~f:(give (obj_exn t source_id))
       | (Exchange _ | Exchange_between _), Some (Permanent left), [ Permanent right ] ->
         let a = Map.find_exn eval left
         and b = Map.find_exn eval right in
         if (not (Seat.equal a.controller b.controller))
            && (match control with
                | Exchange_between _ -> true
                | _ -> List.exists a.types ~f:(List.mem b.types ~equal:Card.Card_type.equal))
         then (
           transfer [ left, b.controller; right, a.controller ];
           summary := sprintf "Exchanged control of %s and %s" a.name b.name)
         else summary := "No matching permanent to exchange"
       | (Exchange _ | Exchange_between _), _, _ -> summary := "No matching permanent to exchange"
       | _ -> ());
      !summary
    | Attach_self _ ->
      (match find_obj t source_id, target with
       | Some eq, Some (Permanent tid) when source_present () && can_equip t eval eq tid ->
         attach_equipment t eq (Some tid);
         sprintf "Attached %s" (Cr_object.physical_name eq)
       | Some eq, None when source_present () ->
         attach_equipment t eq None;
         sprintf "Unattached %s" (Cr_object.physical_name eq)
       | _ -> "No target")
    | Add_mana { mana; amount; retention } ->
      let n = number amount in
      let ask_mana header options (payments : (Seat.t * (Mana_symbol.t * int) list) list) =
        choose_one ~suspend_sbas:true t controller header options (ask (Mana (retention, payments)))
      in
      (match mana with
       | Fixed symbol -> Mana_pool.add ~retention p.mana_pool symbol n
       | Any_color ->
         ask_mana source_name
           (List.map Card.Color.all ~f:Card.Color.to_symbol)
           (List.map Card.Color.all ~f:(fun c -> controller, [ Mana_symbol.Color c, n ]))
       | Chosen_player symbol ->
         let seats = alive_seats t in
         ask_mana source_name
           (List.map seats ~f:Seat.to_string)
           (List.map seats ~f:(fun s -> s, [ symbol, n ]))
       | Split (a, b) ->
         let label color amount = sprintf "%d {%s}" amount (Card.Color.to_symbol color) in
         if n > 0 then
           ask_mana
             (sprintf "%s: Choose %d mana ({%s}/{%s})"
                source_name n (Card.Color.to_symbol a) (Card.Color.to_symbol b))
             (List.init (n + 1) ~f:(fun i ->
                if i = 0 then label a n else if i = n then label b n
                else label a (n - i) ^ ", " ^ label b i))
             (List.init (n + 1) ~f:(fun i ->
                controller, [ Mana_symbol.Color a, n - i; Mana_symbol.Color b, i ])));
      sprintf "Added %d mana" n
    | Extra (`Land_plays n) ->
      p.extra_land_drops_this_turn <- p.extra_land_drops_this_turn + Int.max 0 n;
      sprintf "Granted %d additional land play%s this turn" n (if n = 1 then "" else "s")
    | Prevent `All_combat ->
      t.combat.prevent_all_combat_damage <- true;
      "Prevent combat damage this turn"
    | Prevent (`Life_gain who) ->
      List.iter (recipients (Each who)) ~f:(fun s -> (player t s).cant_gain_life_this_turn <- true);
      source_name
    | Grant_next_cast_keyword keyword ->
      p.next_cast_keywords <- keyword :: p.next_cast_keywords;
      source_name
    | Extra (`Turn who) ->
      List.iter (recipients who) ~f:(fun s -> t.extra_turns <- s :: t.extra_turns);
      source_name
    | Extra `Combat ->
      t.extra_combats <- None :: t.extra_combats;
      source_name
    | Extra (`After_first_combat (label, body)) ->
      if t.combats_started < 2
         &&
         match t.phase with
         | Postcombat_main | End_step | Cleanup -> false
         | _ -> true
      then
        queue_trigger
          t
          ~source_id
          ~source_name
          ~controller
          ~label
          ?source_visit:source
          ~extra_combat:true
          (Core body);
      source_name
    | Win_game who ->
      (match recipients who with
       | [] -> ()
       | [ winner ] ->
         let outcome = Event.Game_outcome.Winner winner in
         t.outcome <- Some outcome;
         ignore (emit t (Game_ended { outcome }) : Ids.Event_seq.t)
       | _ -> invalid_arg "Win_game requires a single winner");
      source_name
    | Randomize `Coin ->
      choose_one t controller "Call the coin flip" [ "Heads"; "Tails" ] (ask Call_coin);
      source_name
    | Randomize (`Die sides) ->
      roll_die t ~roller:controller ~visit:false ~sides;
      source_name
    | Randomize `Visit ->
      roll_die t ~roller:controller ~visit:true ~sides:6;
      source_name
    | Randomize (`Next_ignore who) ->
      List.iter (recipients who) ~f:(fun seat ->
        let p = player t seat in
        p.ignore_next_roll <- p.ignore_next_roll @ [ controller ]);
      source_name
    | Player_rule `Ring_tempts ->
      p.ring_level <- Int.min 4 (p.ring_level + 1);
      let ids =
        matching (And [ Controlled_by You; Has_type Creature ])
        |> List.map ~f:(fun o -> o.id)
      in
      if not (List.is_empty ids)
      then
        choose_cards
          t
          controller
          "Choose your Ring-bearer"
          ~min:1
          ~max:1
          ids
          (ask (Designate_bearer ids));
      source_name
    | Player_rule (`Max_hand_size (limit, emblem)) ->
      let name = Option.some_if emblem (source_card_name ()) in
      p.hand_size_rules <- (next_ts t, limit, name) :: p.hand_size_rules;
      source_name
    | Randomize `Shuffle ->
      p.library <- shuffled_library t p.library;
      source_name
    | Look_at look ->
      (match look with
       | Hand _ ->
         Option.iter target_player ~f:(fun s ->
           let names = List.map (player t s).hand ~f:(fun id -> Cr_object.physical_name (obj_exn t id)) in
           choose_one
             t
             controller
             ("Hand of " ^ Seat.to_string s)
             [ "Done — " ^ String.concat ~sep:", " names ]
             (ask Acknowledge))
       | Top_card _ ->
         Option.iter target_player ~f:(fun s ->
           Option.iter (List.hd (player t s).library) ~f:(fun id ->
             choose_one
               t
               controller
               (source_card_name () ^ " — top card")
               [ Cr_object.physical_name (obj_exn t id) ]
               (ask (Acknowledge_top id))))
       | Reveal_for_battlefield { count; filter; _ } ->
         Option.iter target_player ~f:(fun owner ->
           let revealed = List.take (player t owner).library (number count) in
           if not (List.is_empty revealed) then (
             List.iter revealed ~f:(fun id -> (obj_exn t id).visibility <- Public);
             let names = List.map revealed ~f:(fun id -> Cr_object.physical_name (obj_exn t id)) in
             report_resolution t ("Revealed " ^ String.concat ~sep:", " names);
             let eligible = List.filter revealed ~f:(matches_card (And [ Permanent; filter ])) in
             if List.is_empty eligible then next (Bottom_random (owner, revealed))
             else choose_cards t controller "Choose a permanent to put onto the battlefield, or decline"
                    ~min:0 ~max:1 eligible (ask (Take_revealed (owner, revealed, eligible)))))
       | Scry n | Surveil n ->
         let top, rest = split_n p.library n in
         let surveil =
           match look with
           | Surveil _ -> true
           | _ -> false
         in
         if n > 0 then fire_library_action t ~controller ~surveil;
         let header =
           if surveil
           then "Surveil — select cards for the graveyard, top first"
           else "Scry — select cards for the bottom in order"
         in
         if n > 0 && not (List.is_empty top) then
           choose_cards t controller header ~min:0 ~max:n top (ask (Scry (surveil, top, rest)))
       | Choose_from_top { look; take; rest = destination } ->
         let top, rest = split_n p.library look in
         let decision = ask (Take_cards (top, rest, destination)) in
         if List.is_empty top || take <= 0 then take_cards t ctx top rest destination []
         else if take >= List.length top then take_cards t ctx top rest destination top
         else if take = 1 then
           choose_one t controller
             (source_card_name () ^ " — put one card into your hand")
             (List.map top ~f:(fun id -> Cr_object.physical_name (obj_exn t id))) decision
         else
           choose_cards t controller (sprintf "Put %d cards into your hand" take)
             ~min:take ~max:take top decision
       | Reorder_top { count; may_shuffle } ->
         let top, rest = split_n p.library count in
         (* Small rearrangements use the established one-click order choices. Larger counts use an ordered
            selection, never n!. *)
         if (not may_shuffle) && count <= 3
         then (
           let orders =
             match top with
             | [ a; b; c ] ->
               [ [ a; b; c ]; [ a; c; b ]; [ b; a; c ]; [ b; c; a ]; [ c; a; b ]; [ c; b; a ] ]
             | [ a; b ] -> [ [ a; b ]; [ b; a ] ]
             | [ a ] -> [ [ a ] ]
             | _ -> []
           in
           let options =
             List.map orders ~f:(fun ids ->
               List.map ids ~f:(fun id -> Cr_object.physical_name (obj_exn t id))
               |> String.concat ~sep:" → ")
           in
           choose_one
             t
             controller
             (source_card_name () ^ " — choose order, top first")
             options
             (ask (Top_permutation (orders, rest))))
         else if List.length top <= 1 then order_top t ctx top rest may_shuffle
         else
           let n = List.length top in
           choose_cards t controller "Order the top cards, top first" ~min:n ~max:n top
             (ask (Order_top (top, rest, may_shuffle))));
      source_name
    | Transform method_ ->
      let obj = obj_exn t source_id in
      (* CR 701.28. Concurrent transform instructions from the same
         face cannot transform it back when a later one resolves. *)
      if source_present () &&
         (not (Poly.equal method_ `In_place) ||
          Option.value_map source ~default:true ~f:(fun source ->
            Option.equal Timestamp.equal source.source_refresh obj.refreshed_timestamp))
      then (
        let def = Dsl.rules_for_face ~extra_defs:t.extra_defs obj.printed in
        match method_, def.faces, obj.copy_of with
        | `In_place, Transforming back, None ->
          obj.refreshed_timestamp <- Some (next_ts t);
          obj.copy_of <- Some (Dsl.Face_def.transform back obj.printed)
        | `In_place, Transforming _, Some _ ->
          obj.refreshed_timestamp <- Some (next_ts t);
          obj.copy_of <- None
        | `Exile_return, Transforming _, None | `Return_front, Transforming _, Some _ ->
          move Exile source_id;
          if Zone.equal obj.zone Exile
          then (
            (match method_, def.faces with
             | `Exile_return, Transforming back ->
               obj.copy_of <- Some (Dsl.Face_def.transform back obj.printed)
             | _ -> ());
            enter_battlefield_object t obj ~controller:obj.owner ())
        | _ -> ());
      source_name
    | Pair who ->
      let eligible id =
        let obj = obj_exn t id in
        Option.is_none obj.paired_with
        && (not obj.phased_out)
        && (not (Ids.Card_instance_id.equal source_id id))
        && Option.exists (Map.find eval id) ~f:(fun ev ->
          Seat.equal ev.controller controller && Evaluated_characteristics.is_creature ev)
      in
      let source = obj_exn t source_id in
      if source_present ()
         && Option.is_none source.paired_with
         && Evaluated_characteristics.is_creature (Map.find_exn eval source_id)
      then (
        let candidates =
          match who, event_subject with
          | `Another, _ -> t.battlefield
          | `Event_subject, Some (Permanent id) -> [ id ]
          | `Event_subject, _ -> []
        in
        let ids = List.filter candidates ~f:eligible in
        if not (List.is_empty ids) then
          choose_cards t controller ("Pair with " ^ source_card_name () ^ "?")
            ~min:0 ~max:1 ids (ask (Pair ids)));
      source_name
    | Redirect `Any ->
      (match target with
       | Some (Stack_item id) ->
         Option.iter
           (List.find t.stack ~f:(fun item -> Ids.Stack_item_id.equal id item.stack_id))
           ~f:(Cr_engine_copies.choose_new_targets t ~controller)
       | _ -> ());
      source_name
    | Redirect `Single ->
      (match target with
       | Some (Stack_item sid) ->
         (* CR 608.2n. The resolving spell is still available as a new target for a counterspell until
            this instruction finishes. *)
         let during_resolution =
           match item with
           | Some resolving -> { t with stack = resolving :: t.stack }
           | None -> t
         in
         Option.iter
           (List.find t.stack ~f:(fun item -> Ids.Stack_item_id.equal sid item.stack_id))
           ~f:(fun item ->
             let candidates =
               primary_candidates during_resolution item
               |> List.filter ~f:(fun c ->
                 not (Option.equal Action.Target.equal (Some c) item.target && same_target_object t item c))
             in
             let name id =
               let obj = obj_exn t id in
               if obj.face_down then "Face-down creature" else Cr_object.name obj
             in
             let repeated =
               List.filter_map candidates ~f:(function
                 | Action.Target.Permanent id -> Some (name id)
                 | _ -> None)
               |> List.find_all_dups ~compare:String.compare
               |> String.Set.of_list
             in
             let label = function
               | Action.Target.Player s -> Seat.to_string s
               | Permanent id ->
                 let obj = obj_exn t id in
                 if obj.face_down || Set.mem repeated (name id)
                 then format_object_for_viewer t ~viewer:(Some controller) id
                 else name id
               | Stack_item id -> "Stack #" ^ Ids.Stack_item_id.to_string id
             in
             choose_one t controller "Choose a new target" (List.map candidates ~f:label)
               (ask (Redirect (sid, candidates))))
       | _ -> ());
      source_name
  in
  let resolve_special (special : Dsl.Special_effect.t) =
    match special with
    | Oath_land ->
      (match affected_seat, target with
       | Some active, Some (Player s)
         when (player t active).alive && (player t s).alive && land_count t s > land_count t active ->
         ignore
           (resolve
              t
              { ctx with controller = active; item = None; event_subject = None; target = None }
              (Core
                 (May
                    (Search_library
                       { who = Controller
                       ; filter = And [ Has_type Land; Basic ]
                       ; to_zone = Battlefield
                       ; to_top = false
                       ; tapped = false
                       ; count = 1
                       ; reveal = true
                       ; optional = false
                       ; shuffle = true
                       ; by_controller = false
                       })))
            : string)
       | _ -> ());
      source_name
    | Nahiri_soldier ->
      let soldier =
        create_token
          t
          ~controller
          { Dsl.Token_spec.soldier_1_1_tapped with
            name = "Kor Soldier Token"
          ; tapped = false
          ; subtypes = [ Creature_type "Kor"; Creature_type "Soldier" ]
          }
      in
      let ids =
        List.filter t.battlefield ~f:(fun id ->
          Option.exists (Map.find eval id) ~f:(fun ev ->
            Seat.equal ev.controller controller && List.mem ev.subtypes Equipment ~equal:Subtype.equal))
      in
      let options =
        List.map ids ~f:(fun id ->
          let obj = obj_exn t id in
          let shown_id = projected_id t ~viewer:(Some controller) id in
          let name =
            if obj.face_down && not (Card.Visibility.is_visible_to obj.visibility controller)
            then Cr_object.name obj
            else Cr_object.physical_name obj
          in
          sprintf
            "%s (#%d, %s)"
            name
            (Ids.Card_instance_id.to_int shown_id)
            (Sexp.to_string (Zone.sexp_of_t obj.zone)))
      in
      if not (List.is_empty ids)
      then
        choose_one
          t
          controller
          "Nahiri — attach Equipment to the soldier?"
          (options @ [ "Decline" ])
          (ask (Equip_token (soldier.id, ids)));
      source_name
    | Tezzeret_ultimate ->
      let ids = List.take p.library 10 in
      List.iter ids ~f:(fun id ->
        ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Exile () : Zone.t));
      List.iter ids ~f:(fun id ->
        let o = obj_exn t id in
        if Zone.equal o.zone Exile && matches_card (Has_type Artifact) o.id
        then enter_battlefield_object t o ~controller ());
      "Exiled ten and put artifacts onto the battlefield"
    | Falcon_give ->
      (match target with
       | Some (Player recipient) ->
         let transfers =
           List.filter_map selected ~f:(function
             | Action.Target.Permanent id -> Some (id, recipient)
             | _ -> None)
         in
         transfer transfers;
         draw (List.length transfers)
       | _ -> ());
      source_name
    | Reins_of_power ->
      (match target with
       | Some (Player opp) when (player t opp).alive ->
         let creatures_of seat recipient =
           List.filter_map t.battlefield ~f:(fun id ->
             match Map.find eval id with
             | Some ev when Seat.equal ev.controller seat && Evaluated_characteristics.is_creature ev ->
               Some (id, recipient)
             | _ -> None)
         in
         let transfers = creatures_of controller opp @ creatures_of opp controller in
         List.iter transfers ~f:(fun (id, _) -> untap_permanent t (obj_exn t id));
         grant_control t ~source_id ~source_controller:controller ~duration:Until_end_of_turn transfers;
         List.iter transfers ~f:(fun (id, _) ->
           add_eot_effect
             t
             ~source_id:(Some source_id)
             ~source_controller:controller
             ~filter:(Specific id)
             ~modification:(Add_keyword Haste));
         sprintf "Swapped creatures with %s until EOT" (Seat.to_string opp)
       | _ -> "No valid opponent")
    | Expressive_iteration ->
      let top = List.take p.library 3 in
      if not (List.is_empty top) then
        choose_cards t controller "Put one card into your hand" ~min:1 ~max:1 top
          (ask (Iteration_hand top));
      source_name
    | Approach_of_the_second_sun ->
      (* CR 707.10. A spell copy shares the original's ID here, but was never cast and has no physical
         card to put into a library. *)
      let card =
        match item with
        | Some { kind = Spell { plan = { obj_id; _ }; origin = Cast_card; _ }; _ } -> Some (obj_exn t obj_id)
        | _ -> None
      in
      if Option.value (Map.find p.spells_cast_by_name (source_card_name ())) ~default:0 >= 2
         && Option.exists card ~f:(fun o -> o.cast_from_hand)
      then (
        let outcome = Event.Game_outcome.Winner controller in
        t.outcome <- Some outcome;
        ignore (emit t (Game_ended { outcome }) : Ids.Event_seq.t);
        sprintf "%s won the game via Approach of the Second Sun!" (Seat.to_string controller))
      else (
        (* CR 400.3, 401.7, 608.2c. Finish the owner's move, including any replacement, before the spell's
           controller gains life. *)
        Option.iter card ~f:(fun obj -> move Library obj.id);
        next (Approach (Option.map card ~f:(fun obj -> obj.id)));
        source_name)
    | Tunnel_of_love ->
      let seats = opponents_in_game t controller in
      choose_one
        t
        controller
        "Choose an opponent"
        (List.map seats ~f:Seat.to_string)
        (ask (Choose_opponent seats));
      source_name
    | Teferis_protection | Clever_concealment ->
      let protect = Dsl.Special_effect.equal special Teferis_protection in
      if protect
      then (
        p.protected_until_next_turn <- true;
        if Zone.equal (obj_exn t source_id).zone Stack then move Exile source_id);
      let ids =
        List.filter t.battlefield ~f:(fun id ->
          Option.exists (Map.find eval id) ~f:(fun ev ->
            Seat.equal ev.controller controller
            && (protect
                || ((not (Evaluated_characteristics.is_land ev))
                    && List.mem
                         (Option.to_list target @ selected)
                         (Permanent id)
                         ~equal:Action.Target.equal))))
      in
      phase_out t ~controller ids;
      source_name
    | Dawns_truce ->
      Option.iter gift ~f:(draw_one t);
      next (Truce (Option.is_some gift));
      source_name
    | Chaos_warp ->
      (match target with
       | Some (Permanent tid) ->
         (match find_obj t tid with
          | Some victim when Zone.equal victim.zone Battlefield ->
            move Library tid;
            next (Warp tid);
            source_name
          | _ -> "Target left battlefield")
       | _ -> "No target")
    | Gifts_ungiven ->
      (match target with
       | Some (Player opp) ->
         gifts_pick t ctx opp []
       | _ -> ());
      source_name
    | Promise_of_loyalty ->
      collect_keepers t ctx
        { announced = []; choices = []; remaining = apnap_order_in_game t ~active:t.active_seat };
      source_name
    | Minds_aglow ->
      join_forces t ctx 0 (apnap_order_in_game t ~active:controller);
      source_name
    | Starfall_invocation ->
      Option.iter gift ~f:(draw_one t);
      next (Sweep (Option.is_some gift));
      source_name
    | Deathmark ->
      List.iter selected ~f:(function
        | Action.Target.Permanent id ->
          ignore (destroy_permanent t (obj_exn t id) ~bypass_indestructible:false () : bool)
        | _ -> ());
      (match target with
       | Some (Player _) -> run (Mill (Target (`Player Any), Const 3))
       | _ -> source_name)
    | Grasp_of_fate_etb ->
      (* CR 610.3b,d, 702.26d. Phasing never causes the leaves event. Exiling several Grasps also returns
         their captives together. *)
      if source_present ~include_phased:true ()
      then (
        let ids =
          List.filter_map
            (Option.to_list target @ selected)
            ~f:(function
              | Action.Target.Permanent id -> Some id
              | _ -> None)
        in
        moves Exile ids;
        List.iter ids ~f:(fun id -> (obj_exn t id).exiled_by <- Some source_id));
      source_name
    | Kwain_activate ->
      (* The choices precede the draws (CR 101.4). Only players who actually drew this way gain life, and
         the gains follow all draws. *)
      collect_draws t ctx
        { F.reason = source_card_name (); announced = []; selected = []
        ; remaining = apnap_order_in_game t ~active:t.active_seat };
      "Each player may draw and gain 1 life"
    | Nelly_borca_attack ->
      (match target with
       | Some (Permanent tid) ->
         (match find_obj t tid with
          | Some o ->
            o.suspected <- true;
            List.iter t.battlefield ~f:(fun id ->
              let suspected = obj_exn t id in
              if suspected.suspected
                 && (not suspected.phased_out)
                 && Option.exists (Map.find eval id) ~f:Evaluated_characteristics.is_creature
              then suspected.goaded_by <- Set.add suspected.goaded_by controller);
            with_legacy_summary
              t
              (summary_object_label ~ba0d59a_used_public_permanent:true t o)
              ~f:(sprintf "Suspected and goaded %s")
          | None -> "Target gone")
       | _ -> "No target")
    | Torrential_gearhulk_etb -> failwith "Gearhulk casts through the stack"
    | Sorin_steal ->
      (match target with
       | Some (Permanent id) when Map.mem eval id ->
         let obj = obj_exn t id in
         transfer [ id, controller ];
         let apply modification =
           t.active_effects
           <- { id = next_eff_id t
              ; source_id = Some source_id
              ; source_controller = controller
              ; timestamp = next_ts t
              ; duration = Permanent_indefinite
              ; filter = Specific id
              ; modification
              ; from_static_ability = false
              }
              :: t.active_effects
         in
         apply (Add_subtype (Creature_type "Vampire"));
         if Map.existsi eval ~f:(fun ~key ~data:ev ->
              Seat.equal ev.controller controller
              && (not (Ids.Card_instance_id.equal key source_id))
              && (not (Ids.Card_instance_id.equal key id))
              && List.mem ev.colors W ~equal:Card.Color.equal)
         then (
           add_counters t [ obj ] (Generic "Lifelink") 1;
           apply (Add_keyword Lifelink))
       | _ -> ());
      source_name
  in
  match eff with
  | Core body -> resolve_core body
  | Special special -> resolve_special special

and effect_step t (ctx : F.context) (step : F.step) =
  let controller = ctx.controller in
  let p = player t controller in
  let next (step : F.step) = effect_step t ctx step in
  if not (defer_if_suspended t (Effect_step (ctx, step)))
  then (
    match step with
    | Bottom_random (owner, revealed) ->
      (* Entry can itself require choices. Move only cards that remain
         after it finishes and conceal the randomized group together. *)
      let owner = player t owner in
      let ids = Ids.Card_instance_id.Set.of_list revealed in
      let bottom, rest = List.partition_tf owner.library ~f:(Set.mem ids) in
      owner.library <- rest @ shuffled_library t bottom
    | Queue_reflexive (trigger_amount, label, body) ->
      let source_visit = Option.bind ctx.item ~f:ability_source in
      queue_trigger t ~source_id:ctx.source_id ~source_name:ctx.source_name ~controller
        ?source_visit ~trigger_amount ~label (Core body)
    | Next_chooser ([], _, _) -> ()
    | Next_chooser (seat :: rest, header, choices) ->
      if not (still_playing t seat)
      then next (Next_chooser (rest, header, choices))
      else
        choose_one
          t
          seat
          header
          (List.map choices ~f:fst)
          (Effect_choice (ctx, Choose_branch (rest, header, choices)))
    | Resolve_sequence [] -> ()
    | Resolve_sequence (body :: rest) ->
      let saved_legacy = returned_legacy_summary t in
      ignore (resolve t ctx (Core body) : string);
      set_returned_legacy_summary t saved_legacy;
      if not (List.is_empty rest) then next (Resolve_sequence rest)
    | Report_return id ->
      let obj = obj_exn t id in
      let live, legacy_opt = summary_object_label ~ba0d59a_used_public_permanent:true t obj in
      let fmt s = sprintf "Returned %s to %s" s (Zone.to_string obj.zone) in
      report_resolution t ?legacy:(Option.map legacy_opt ~f:fmt) (fmt live)
    | Record_draws (seats, before) ->
      let total =
        List.sum (module Int) seats ~f:(fun s -> (player t s).cards_drawn_this_turn)
      in
      record t (total - before)
    | Return_at_end_step ids ->
      let linked =
        List.filter_map ids ~f:(fun id ->
          let obj = obj_exn t id in
          Option.some_if
            (Zone.equal obj.zone Exile && not obj.is_token)
            (track_source obj))
      in
      if not (List.is_empty linked)
      then
        queue_trigger
          t
          ~source_id:ctx.source_id
          ~source_name:ctx.source_name
          ~controller
          ?source_visit:(Option.bind ctx.item ~f:ability_source)
          ~linked
          ~label:"Return the exiled creatures"
          ~delay:(Step End_step, Any, None)
          (Core (Move_object (Linked `Return)))
    | Refresh_card id ->
      (* Follow the object into its new zone without losing the characteristics used by
         subsequent instructions (for example, lose life equal to MV). *)
      let obj = obj_exn t id in
      let objects = [ { obj with id = obj.id }, characteristics t obj ] in
      set_result t (Option.map (previous_result t) ~f:(fun r -> { r with objects }))
    | Bottom_exiled_randomly links ->
      (* Capture this exile batch before suspending and exclude cards which
         left exile during casting, even if the card has since returned. *)
      let remaining = List.filter_map links ~f:(fun link ->
        Option.some_if
          (same_source_object t link && Zone.equal (obj_exn t link.source_id).zone Exile)
          link.source_id)
      in
      moves t ~top:false Library (shuffle_ids t.rng remaining)
    | Record_cards ids ->
      let gy_world = lazy (filter_world t (evaluate_battlefield t)) in
      let eval_obj (obj : Cr_object.t) =
        if Zone.equal obj.zone Graveyard
        then (
          let raw_ev = Cr_layers.outside_battlefield ~extra_defs:t.extra_defs obj in
          match Dsl.Static_def.self_cda_pt (active_rules t raw_ev).statics with
          | None -> raw_ev
          | Some _ ->
            (match (Lazy.force gy_world).graveyard_entry obj.owner obj.id with
             | Some (_, resolved_ev) -> resolved_ev
             | None -> raw_ev))
        else characteristics t obj
      in
      let objects =
        List.map ids ~f:(fun id ->
          let obj = obj_exn t id in
          obj, eval_obj obj)
      in
      let mana_value = List.sum (module Int) objects ~f:(fun (_, ev) -> ev.mana_value) in
      record t ~objects ~mana_value (List.length ids)
    | Remove_spell sid ->
      t.stack
      <- List.filter t.stack ~f:(fun s -> not (Ids.Stack_item_id.equal s.stack_id sid))
    | Collect_players { remaining = []; count; task = Search _; _ } -> record t count
    | Collect_players { remaining = []; picks; count; task = Select task } ->
      let decliners = List.filter_map (List.rev picks) ~f:(fun (s, ids) ->
        Option.some_if (List.is_empty ids) s) in
      let gy_world = lazy (filter_world t (evaluate_battlefield t)) in
      let eval_obj (obj : Cr_object.t) =
        if Zone.equal obj.zone Graveyard
        then (
          let raw_ev = Cr_layers.outside_battlefield ~extra_defs:t.extra_defs obj in
          match Dsl.Static_def.self_cda_pt (active_rules t raw_ev).statics with
          | None -> raw_ev
          | Some _ ->
            (match (Lazy.force gy_world).graveyard_entry obj.owner obj.id with
             | Some (_, resolved_ev) -> resolved_ev
             | None -> raw_ev))
        else characteristics t obj
      in
      let objects = List.concat_map (List.rev picks) ~f:(fun (_, ids) ->
        List.map ids ~f:(fun id -> let obj = obj_exn t id in obj, eval_obj obj)) in
      record t ~decliners ~objects count;
      (* CR 101.4. Don't expose a private discard until every player
         has decided. Sacrifices are simultaneous too. *)
      (match task.destination with
       | `Discard ->
         discard_together
           t
           ctx
           (List.map picks ~f:(fun (s, ids) -> s, List.length ids, ids))
           []
       | `Sacrifice -> sacrifice_together t (List.map objects ~f:fst)
       | _ -> ())
    | Collect_players { remaining = seat :: remaining; count; task; picks } ->
      let owner = player t seat in
      let eval = evaluate_battlefield t in
      let selector = selector_for t ctx eval in
      let matches_card = matches_in t selector in
      let ask choice = Effect_choice (ctx, choice) in
      (match task with
       | Select task ->
         let ids =
           match task.from_zone with
           | `Battlefield ->
             List.filter_map (matching_in t eval selector task.filter) ~f:(fun obj ->
               Option.some_if (not (Poly.equal task.destination `Sacrifice)
                 || Seat.equal (Map.find_exn eval obj.id).controller seat) obj.id)
           | `Hand -> List.filter owner.hand ~f:(matches_card task.filter)
           | `Wishboard -> List.filter owner.wishboard ~f:(matches_card task.filter)
           | `Hand_or_graveyard ->
             List.filter (owner.hand @ owner.graveyard) ~f:(matches_card task.filter)
         in
         let max = Option.value task.max ~default:(List.length ids) in
         let decision = ask (Select_cards ({ task; remaining; count; picks }, ids)) in
         if List.is_empty ids || max <= 0
         then next (Collect_players { task = Select task; remaining; count; picks = (seat, []) :: picks })
         else (
           match task.decline with
           | Some label ->
             let options =
               List.map ids ~f:(fun id ->
                 let obj = obj_exn t id in
                 match task.from_zone with
                 | `Hand | `Wishboard -> Cr_object.physical_name obj
                 | `Battlefield | `Hand_or_graveyard ->
                   let shown_id = projected_id t ~viewer:(Some seat) id in
                   let name =
                     if obj.face_down && not (Card.Visibility.is_visible_to obj.visibility seat)
                     then Cr_object.name obj
                     else Cr_object.physical_name obj
                   in
                   sprintf
                     "%s (#%d, %s)"
                     name
                     (Ids.Card_instance_id.to_int shown_id)
                     (Sexp.to_string (Zone.sexp_of_t obj.zone)))
             in
             choose_one t seat task.prompt (options @ [ label ]) decision
           | None -> choose_cards t seat task.prompt ~min:task.min ~max ids decision)
       | Search task ->
         let state = { F.task; remaining; count; picks } in
         (* CR 701.19. A player decides to search before seeing either
            the contents of the library or whether a match exists. *)
         if task.optional
         then choose_one t seat ctx.source_name [ "Search"; "Decline" ] (ask (Offer_search state))
         else search_cards t ctx seat state)
    | Shuffle_search (seat, picks, placement) ->
      let owner = player t seat in
      let shuffled = shuffled_library t owner.library in
      owner.library
      <- (match placement with
          | `Top -> picks @ shuffled
          | `Bottom -> shuffled @ picks
          | `None -> shuffled)
    | Grant_exile (top, duration, free_cast) ->
      next (Record_cards top);
      Option.iter duration ~f:(fun duration ->
        List.iter top ~f:(fun id ->
          grant_card
            t
            ~player:controller
            ~lands:true
            ~zone:Exile
            (obj_exn t id)
            ~duration
            ~free_cast
            ~stack_exit:Normal))
    | Bottom (left, rest) ->
      let n = List.length left in
      if n <= 1
      then order_bottom t controller left rest
      else
        choose_cards
          t
          controller
          "Order remaining cards on the bottom"
          ~min:n
          ~max:n
          left
          (Effect_choice (ctx, Order_bottom (left, rest)))
    | Iteration rest ->
      if not (List.is_empty rest)
      then
        choose_cards
          t
          controller
          "Put one card on the bottom"
          ~min:1
          ~max:1
          rest
          (Effect_choice (ctx, Iteration_bottom rest))
    | Approach card ->
      Option.iter card ~f:(fun id ->
        let obj = obj_exn t id in
        if Zone.equal obj.zone Library
        then (
          let owner = player t obj.owner in
          let top, rest = split_n (remaining owner.library [ obj.id ]) 6 in
          owner.library <- top @ (obj.id :: rest)));
      gain_life t controller 7 ~reason:ctx.source_name
    | Truce gifted ->
      p.hexproof_this_turn <- true;
      let grant kw =
        add_eot_effect
          t
          ~source_id:(Some ctx.source_id)
          ~source_controller:controller
          ~filter:(Controlled_by You)
          ~modification:(Add_keyword kw)
      in
      grant Hexproof;
      if gifted then grant Indestructible
    | Warp tid -> warp t ctx tid
    | Sweep gifted ->
      let eval = evaluate_battlefield t in
      let victims =
        List.filter_map t.battlefield ~f:(fun id ->
          Option.some_if
            (Option.exists (Map.find eval id) ~f:Evaluated_characteristics.is_creature)
            (obj_exn t id))
      in
      ignore (destroy_permanents t victims : int);
      if gifted then next (Return_after_sweep (List.map victims ~f:(fun obj -> obj.id)))
    | Return_after_sweep victims ->
      let selector = selector_for t ctx (evaluate_battlefield t) in
      let ids =
        List.filter victims ~f:(fun id ->
          (not (obj_exn t id).is_token)
          && matches_in t selector (Has_type Creature) id
          && List.mem p.graveyard id ~equal:Ids.Card_instance_id.equal)
      in
      if not (List.is_empty ids)
      then
        choose_cards
          t
          controller
          "Return a creature destroyed this way"
          ~min:1
          ~max:1
          ids
          (Effect_choice (ctx, Return_destroyed ids))
    | Draw_then_gain (reason, requests) ->
      List.iter requests ~f:(fun (seat, before) ->
        if (player t seat).cards_drawn_this_turn > before then gain_life t seat 1 ~reason))

and search_cards t ctx seat (state : F.search F.collection) =
  let { F.filter; count; to_zone; _ } = state.task in
  let selector = selector_for t ctx (evaluate_battlefield t) in
  let matches_card = matches_in t selector in
  let ids =
    List.filter (player t seat).library ~f:(fun id ->
      matches_card filter id
      && (not (Zone.equal to_zone Battlefield) || matches_card Permanent id))
  in
  let land_search =
    match filter with
    | Has_type Land -> true
    | And fs -> List.mem fs (Has_type Land) ~equal:Object_filter.equal
    | _ -> false
  in
  let chooser = if state.task.by_controller then ctx.controller else seat in
  let decision = Effect_choice (ctx, Search_cards (seat, state, ids)) in
  if List.is_empty ids || count <= 0
  then finish_search t ctx seat state []
  else if count = 1 && (land_search || Zone.equal to_zone Battlefield)
  then (
    let header =
      if land_search && Zone.equal to_zone Battlefield
      then "Search for a land"
      else if state.task.by_controller
      then "Search " ^ Seat.to_string seat ^ "'s library"
      else "Search your library"
    in
    let options = List.map ids ~f:(fun id -> Cr_object.physical_name (obj_exn t id)) in
    (* CR 701.19b. Failing to find still shuffles. Declining did not. *)
    let options = if Object_filter.equal filter Any then options else options @ [ "Fail to find" ] in
    choose_one t chooser header options decision)
  else (
    let min = if Object_filter.equal filter Any then count else 0 in
    let header =
      if count = 1 || Zone.equal to_zone Hand || Zone.equal to_zone Graveyard
      then "Search your library"
      else Action.Prompt_kind.multi_card_search_header
    in
    choose_cards t chooser header ~min ~max:count ids decision)

and finish_search t ctx seat (state : F.search F.collection) picks =
  let { F.to_zone; to_top; tapped; reveal; _ } = state.task in
  let owner = player t seat in
  if reveal
  then
    List.iter picks ~f:(fun id ->
      let obj = obj_exn t id in
      obj.visibility <- Public;
      report_resolution t ("Revealed " ^ Cr_object.physical_name obj));
  (match to_zone with
   | Library ->
     conceal_reordered_cards t picks;
     owner.library <- remaining owner.library picks
   | Battlefield ->
     enter_battlefield_together
       t
       ~force_tapped:tapped
       (List.map picks ~f:(fun id ->
          obj_exn t id, if state.task.by_controller then ctx.controller else seat))
   | (Hand | Graveyard | Exile) when reveal ->
     move_revealed_cards t (List.map picks ~f:(fun id -> obj_exn t id, to_zone))
   | Hand | Graveyard | Exile -> moves t to_zone picks
   | Command | Stack | Outside_game | Attraction_deck | Junkyard | Wishboard ->
     invalid_arg "Invalid search destination");
  (* Entry replacements may suspend again. Shuffle exactly once before the next player
     searches or another instruction starts. *)
  let placement =
    if not (Zone.equal to_zone Library) then `None else if to_top then `Top else `Bottom
  in
  if state.task.shuffle then effect_step t ctx (Shuffle_search (seat, picks, placement))
  else if Zone.equal to_zone Library then
    owner.library <- (if to_top then picks @ owner.library else owner.library @ picks);
  effect_step
    t
    ctx
    (Collect_players
       { state with task = Search state.task; count = state.count + List.length picks })

and take_cards t (ctx : F.context) top rest destination picks =
  record t (List.length picks);
  match destination with
  | `Graveyard ->
    move_cards
      t
      ~order_graveyard:true
      (List.map top ~f:(fun id ->
         ( obj_exn t id
         , if List.mem picks id ~equal:Ids.Card_instance_id.equal
           then Zone.Hand
           else Graveyard )))
  | `Bottom ->
    moves t Hand picks;
    effect_step t ctx (Bottom (remaining top picks, rest))

and collect_draws t ctx (state : F.draws) =
  match state.remaining with
  | [] ->
    let requests =
      List.rev_map state.selected ~f:(fun seat ->
        seat, (player t seat).cards_drawn_this_turn)
    in
    List.iter requests ~f:(fun (seat, _) -> draw_cards t seat 1);
    effect_step t ctx (Draw_then_gain (state.reason, requests))
  | seat :: rest ->
    let header =
      question_with_prior state.announced "Kwain — draw a card and gain 1 life?"
    in
    choose_one
      t
      seat
      header
      [ "Draw"; "Decline" ]
      (Effect_choice (ctx, Optional_draw { state with remaining = rest }))
;;

(* CR 701.12. Neither creature is a target. Freeze both powers before dealing either
   packet, then apply any additional prevention effects. *)
let fight t a b =
  let eval = evaluate_battlefield t in
  let effects = ref [] in
  let strike id other =
    let source = obj_exn t id in
    let ev = Map.find_exn eval id in
    let amount = Int.max 0 (Evaluated_characteristics.effective_power ev) in
    let dealt =
      deal_damage
        t
        ~source_id:(Some id)
        ~source_controller:ev.controller
        ~source_name:ev.name
        ~target:(Permanent other)
        ~amount
        ~is_combat:false
        ~damage_source:(source, ev)
        ~deathtouch:(Evaluated_characteristics.has_keyword ev Deathtouch)
        ~on_prevented:(fun pending -> effects := List.rev_append pending !effects)
        ()
    in
    if dealt > 0 && Evaluated_characteristics.has_keyword ev Lifelink
    then gain_life t ev.controller dealt ~reason:(ev.name ^ " lifelink")
  in
  strike a b;
  strike b a;
  if not (List.is_empty !effects) then damage_side_effects t (List.rev !effects)
;;

let resume_effect_choice t seat (ctx : F.context) (choice : F.choice) indices =
  let controller = ctx.controller in
  let next (step : F.step) = effect_step t ctx step in
  let one () = List.hd_exn indices in
  let creatures seat =
    let eval = evaluate_battlefield t in
    List.filter t.battlefield ~f:(fun id ->
      Option.exists (Map.find eval id) ~f:(fun ev ->
        Seat.equal ev.controller seat && Evaluated_characteristics.is_creature ev))
  in
  let blink_or_fight cards =
    if not (List.is_empty cards)
    then
      choose_one
        t
        controller
        "Exile the chosen creatures?"
        [ "Exile and return at the next end step"; "Leave on the battlefield and fight" ]
        (Effect_choice (ctx, Exile_or_fight cards))
  in
  let choose_yours opponent =
    match creatures controller with
    | [] -> blink_or_fight (Option.to_list opponent)
    | ids ->
      choose_cards
        t
        controller
        "Choose a creature you control"
        ~min:1
        ~max:1
        ids
        (Effect_choice (ctx, Your_creature (opponent, ids)))
  in
  let skip (state : F.search F.collection) =
    next (Collect_players { state with task = Search state.task })
  in
  (* Only a contribution needs a new payment plan. Recheck affordability before resuming
     work or committing the announced contribution. *)
  let%map.Result () =
    match choice with
    | Join_forces _ ->
      (match solve_mana_cost t seat (Cr_mana_cost.make ~generic:(one ()) []) with
       | None -> Error "Cannot pay the chosen contribution"
       | Some plan ->
         execute_payment_plan t seat plan;
         Ok ())
    | _ -> Ok ()
  in
  match choice with
  | Join_forces (total, rest) -> join_forces t ctx (total + one ()) rest
  | Replace_tokens (event, options) -> apply_token_rule t ctx event (List.nth_exn options (one ()))
  | Acknowledge | Acknowledge_top _ -> ()
  | Call_coin ->
    let heads = Splittable_random.bool t.rng in
    let won = Bool.equal (one () = 0) heads in
    record t (Bool.to_int won);
    report_resolution t (sprintf "%s — %s the flip"
      (if heads then "Heads" else "Tails") (if won then "won" else "lost"))
  | Take_revealed (owner, revealed, eligible) ->
    let chosen = select eligible indices in
    record t (List.length chosen);
    List.iter chosen ~f:(fun id -> put_permanent_under_control t ~controller (obj_exn t id));
    next (Bottom_random (owner, revealed))
  | Sacrifice_for_trigger (candidates, label, body) ->
    let selected = select candidates indices in
    sacrifice_together t (List.map selected ~f:(obj_exn t));
    next (Queue_reflexive (List.length selected, label, body))
  | May body ->
    if one () = 0
    then (
      let saved_legacy = returned_legacy_summary t in
      ignore (resolve t ctx (Core body) : string);
      set_returned_legacy_summary t saved_legacy)
  | Designate_bearer ids ->
    let obj = obj_exn t (List.nth_exn ids (one ())) in
    (player t controller).ring_bearer <- Some (obj.id, obj.timestamp);
    let live, legacy_opt = summary_object_name t obj in
    let fmt s = "Chose " ^ s ^ " as Ring-bearer" in
    report_resolution t ?legacy:(Option.map legacy_opt ~f:fmt) (fmt live)
  | Choose_branch (rest, header, choices) ->
    (* Each option finishes, including nested cast decisions, before the next player
       chooses. Only this branch binds the affected player. *)
    let _, body = List.nth_exn choices (one ()) in
    let saved_legacy = returned_legacy_summary t in
    ignore (resolve t { ctx with affected_seat = Some seat } (Core body) : string);
    set_returned_legacy_summary t saved_legacy;
    next (Next_chooser (rest, header, choices))
  | Modal (modes, presented) ->
    let positions = List.sort (select presented indices) ~compare:Int.compare in
    next (Resolve_sequence (select modes positions))
  | Discard { filter; requested; candidates; chosen; rest } ->
    discard_together
      ~filter
      t
      ctx
      ((seat, requested, select candidates indices) :: chosen)
      rest
  | Tuck id -> moves t ~top:(one () = 0) Library [ id ]
  | Select_cards (state, ids) ->
    let picks =
      if Option.is_some state.task.decline
      then Option.to_list (List.nth ids (one ()))
      else select ids indices
    in
    (match state.task.destination with
     | `Battlefield ->
       enter_battlefield_together t (List.map picks ~f:(fun id -> obj_exn t id, seat))
     | `Sacrifice | `Discard -> ()
     | `Hand when Poly.equal state.task.from_zone `Wishboard ->
       List.iter picks ~f:(fun id ->
         let obj = obj_exn t id in
         obj.visibility <- Public;
         report_resolution
           t
           (sprintf "Revealed %s from outside the game" (Cr_object.physical_name obj)));
       move_revealed_cards t (List.map picks ~f:(fun id -> obj_exn t id, Zone.Hand))
     | `Hand -> moves t Hand picks
     | `Library_top -> moves t Library (List.rev picks)
     | `Library_bottom -> moves t ~top:false Library picks);
    next
      (Collect_players
         { state with task = Select state.task; picks = (seat, picks) :: state.picks; count = state.count + List.length picks })
  | Sacrifice (state, ids) ->
    let picks = select ids indices in
    let names = String.concat ~sep:", " (List.map picks ~f:(public_permanent t)) in
    let notice = sprintf "%s chose %s to sacrifice." (Seat.to_string seat) names in
    collect_sacrifices
      t
      ctx
      { state with
        announced = notice :: state.announced
      ; victims = List.rev_append picks state.victims
      }
  | Counter_unless_paid (item, plan) ->
    if one () = 0
    then execute_payment_plan t seat plan
    else ignore (counter t controller item : string)
  | Offer_search state ->
    if one () = 0 then search_cards t ctx seat state else skip state
  | Search_cards (owner, state, ids) ->
    finish_search t ctx owner state (List.filter_map indices ~f:(List.nth ids))
  | Attack_copy (state, choices) ->
    let defender = List.hd_exn state.defenders in
    let assignments = match one () with
      | 0 -> state.assignments
      | n -> (defender, List.nth_exn choices (n - 1)) :: state.assignments
    in
    attacking_copies t ctx { state with defenders = List.tl_exn state.defenders; assignments }
  | Choose_tap_state ids ->
    (match one () with 0 -> () | 1 -> tap_cards t `Tap ids | _ -> tap_cards t `Untap ids)
  | Tap_cards (action, ids) -> tap_cards t action (select ids indices)
  | Mana (retention, payments) ->
    let seat, amounts = List.nth_exn payments (one ()) in
    List.iter amounts ~f:(fun (symbol, n) ->
      Mana_pool.add ~retention (player t seat).mana_pool symbol n)
  | Scry (surveil, top, rest) ->
    let picks = select top indices in
    let keep = remaining top picks in
    let n = List.length keep in
    if n <= 1
    then order_kept t controller surveil picks keep rest
    else
      choose_cards
        t
        controller
        "Order remaining cards, top first"
        ~min:n
        ~max:n
        keep
        (Effect_choice (ctx, Order_kept (surveil, picks, keep, rest)))
  | Order_kept (surveil, picks, keep, rest) ->
    order_kept t controller surveil picks (select keep indices) rest
  | Take_cards (top, rest, destination) ->
    take_cards t ctx top rest destination (select top indices)
  | Choose_opponent seats ->
    let opponent = List.nth_exn seats (one ()) in
    (match creatures opponent with
     | [] -> choose_yours None
     | ids ->
       choose_cards
         t
         opponent
         "Choose a creature you control"
         ~min:1
         ~max:1
         ids
         (Effect_choice (ctx, Opposing_creature ids)))
  | Opposing_creature ids -> choose_yours (Some (List.nth_exn ids (one ())))
  | Your_creature (opposing, ids) ->
    blink_or_fight (List.nth_exn ids (one ()) :: Option.to_list opposing)
  | Exile_or_fight ids ->
    (match one (), ids with
     | 0, _ ->
       moves t Exile ids;
       next (Return_at_end_step ids)
     | _, [ a; b ] -> fight t a b
     | _ -> ())
  | Bottom_linked ids -> moves t ~top:false Library (select ids indices)
  | Link_permanent { candidates; links; event; whose; counter; label; body } ->
    let obj = obj_exn t (List.nth_exn candidates (one ())) in
    add_counters t [ obj ] counter 1;
    let names =
      List.map links ~f:(fun link -> Cr_object.physical_name (obj_exn t link.source_id))
    in
    queue_trigger
      t
      ~source_id:obj.id
      ~source_name:(Cr_object.name obj)
      ~controller:seat
      ~linked:links
      ~label:(String.concat ~sep:" — " (label :: names))
      ~delay:(event, whose, Some Battlefield)
      (Core body)
  | Order_bottom (left, rest) -> order_bottom t controller (select left indices) rest
  | Order_top (top, rest, shuffle) -> order_top t ctx (select top indices) rest shuffle
  | Top_permutation (orders, rest) ->
    order_top t ctx (List.nth_exn orders (one ())) rest false
  | Shuffle ->
    let p = player t controller in
    if one () = 1 then p.library <- shuffled_library t p.library
  | Pair ids ->
    List.iter (select ids indices) ~f:(fun id ->
      (obj_exn t ctx.source_id).paired_with <- Some id;
      (obj_exn t id).paired_with <- Some ctx.source_id)
  | Redirect (sid, candidates) -> redirect t sid (List.nth candidates (one ()))
  | Equip_token (soldier, ids) ->
    Option.iter
      (List.nth ids (one ()))
      ~f:(fun id -> attach_equipment t (obj_exn t id) (Some soldier))
  | Iteration_hand top ->
    let hand = select top indices in
    moves t Hand hand;
    next (Iteration (remaining top hand))
  | Iteration_bottom rest ->
    let bottom = select rest indices in
    moves t ~top:false Library bottom;
    List.iter (remaining rest bottom) ~f:(fun id ->
      moves t Exile [ id ];
      grant_card
        t
        ~player:controller
        ~lands:true
        ~zone:Exile
        (obj_exn t id)
        ~duration:Until_end_of_turn
        ~free_cast:false
        ~stack_exit:Normal)
  | Gifts_pick (opp, chosen, ids) ->
    (match select ids indices with
     | id :: _ -> gifts_pick t ctx opp (id :: chosen)
     | [] -> gifts_split t ctx opp chosen)
  | Gifts_split found ->
    let grave = select found indices in
    move_revealed_cards
      t
      (List.rev_map found ~f:(fun id ->
         ( obj_exn t id
         , if List.mem grave id ~equal:Ids.Card_instance_id.equal
           then Zone.Graveyard
           else Hand )));
    next (Shuffle_search (controller, [], `None))
  | Keep_creature (state, ids) ->
    let keep = List.nth_exn ids (one ()) in
    let notice = sprintf "%s kept %s." (Seat.to_string seat) (public_permanent t keep) in
    collect_keepers
      t
      ctx
      { state with
        announced = notice :: state.announced
      ; choices = (keep, remaining ids [ keep ]) :: state.choices
      }
  | Return_destroyed ids ->
    enter_battlefield_object t (obj_exn t (List.nth_exn ids (one ()))) ~controller ()
  | Optional_draw state ->
    let draw = one () = 0 in
    let notice =
      sprintf
        "%s %s"
        (Seat.to_string seat)
        (if draw then "chose to draw." else "declined.")
    in
    collect_draws
      t
      ctx
      { state with
        announced = notice :: state.announced
      ; selected = (if draw then seat :: state.selected else state.selected)
      }
;;

let resolve_effect
  ?item
  ?event_subject
  t
  ~controller
  ~source_id
  ~source_name
  ~target
  ~chosen_x
  ~trigger_amount
  ~affected_seat
  eff
  =
  let ctx : F.context =
    { item
    ; event_subject
    ; controller
    ; source_id
    ; source_name
    ; target
    ; chosen_x
    ; trigger_amount
    ; affected_seat
    }
  in
  match item with
  | Some { kind = Spell { plan; _ }; choice; _ }
    when Option.is_some (Dsl.Cast_plan.independent_modes plan) ->
    let first, second = Option.value_exn (Dsl.Cast_plan.independent_modes plan) in
    (* Each slot is checked once, before either effect. Preserve the second target even if
       the first effect opens a player decision. *)
    Option.iter target ~f:(fun _ ->
      let saved_legacy = returned_legacy_summary t in
      ignore (resolve t ctx (Core first) : string);
      set_returned_legacy_summary t saved_legacy);
    Option.iter
      (List.hd (additional_targets choice))
      ~f:(fun target ->
        effect_step t { ctx with target = Some target } (Resolve_sequence [ second ]));
    source_name
  | _ -> resolve t ctx eff
;;

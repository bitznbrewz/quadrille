open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state
open Cr_engine_eval
open Cr_engine_zones
open Cr_engine_stack
open Cr_engine_combat
module Dsl = Cr_card_dsl

(* ========================================================================= *)
(* State Invariants *)
(* ========================================================================= *)

let set_check_invariants t b = t.check_invariants <- b

(* The resolution context owns the item removed by resolve_top_of_stack.
   Spells and abilities stay visible through the last instruction (CR 608.2n). *)
let visible_stack t =
  match t.resolving_stack_context with
  | Some { resolving = item; _ } ->
    (match item.kind with
     | Spell { plan = { obj_id; _ }; origin = Cast_card; _ } when not (Zone.equal (obj_exn t obj_id).zone Stack) ->
       t.stack
     | Spell _ | Triggered _ | Activated _ ->
       (* CR 405.2, 608.2n. New items, such as earlier Storm copies,
          already sit above the resolving ability. Stack IDs are assigned
          in placement order and survive retargeting. *)
       let above, below =
         List.split_while t.stack ~f:(fun other ->
           Ids.Stack_item_id.(other.stack_id > item.stack_id))
       in
       above @ (item :: below))
  | _ -> t.stack
;;

(* Keep seat prompts, observers and the live table on the same public
   projection. Do not reconstruct a choice from a possibly hidden source. *)
let stack_entry_view ?(viewer = None) t (s : stack_item) : View.Stack_entry_view.t =
  let owner, is_copy, is_commander =
    match s.kind with
    | Spell { plan; origin = Cast_card } ->
      (match find_obj t plan.obj_id with
       | Some obj -> Some obj.owner, obj.is_token, obj.is_commander
       | None -> None, false, false)
    | Spell { origin = Cast_copy _ | Spell_copy; _ } -> None, true, false
    | Activated _ | Triggered _ -> None, true, false
  in
  let project_stack_target (target : Action.Target.t) : Action.Target.t =
    match target with
    | (Player _ | Stack_item _) as other -> other
    | Permanent id ->
      let pid =
        match find_obj t id with
        | Some obj when Option.exists viewer ~f:(Seat.equal obj.owner) -> id
        | Some { public_id = Some pid; _ } -> pid
        | _ ->
          (match
             List.Assoc.find s.target_versions id ~equal:Ids.Card_instance_id.equal
           with
           | Some { public_id_at_choice = Some pid; _ } -> pid
           | _ -> id)
      in
      Permanent pid
  in
  { stack_id = s.stack_id
  ; source_card_id = projected_id t ~viewer s.source_card_id
  ; controller = s.controller
  ; owner
  ; is_copy
  ; is_commander
  ; card_name = s.card_name
  ; oracle_text = s.oracle_text
  ; target = Option.map s.target ~f:project_stack_target
  ; additional_targets = List.map (additional_targets s.choice) ~f:project_stack_target
  ; announcements = s.announcements
  }
;;

let invariant (t : t) : unit =
  Invariant.invariant
    t
    (fun t ->
      [%sexp
        { turn = (t.turn : int)
        ; phase = (t.phase : Phase.t)
        ; active_seat = (t.active_seat : Seat.t)
        ; priority_seat = (t.priority_seat : Seat.t)
        }])
    (fun () ->
      assert (t.combats_started >= 0);
      let active_ids = ref Ids.Card_instance_id.Set.empty in
      let record_active ~where id =
        if Set.mem !active_ids id
        then
          failwithf
            "Duplicate Card_instance_id %d across active containers (%s)"
            (Ids.Card_instance_id.to_int id)
            where
            ();
        active_ids := Set.add !active_ids id
      in
      let check_player_zone ~seat ~zone ?(require_commander = false) ids =
        let zone_name = Zone.to_string zone in
        List.iter ids ~f:(fun id ->
          let o =
            match find_obj t id with
            | Some o -> o
            | None ->
              failwithf
                "Missing object %d in %s %s"
                (Ids.Card_instance_id.to_int id)
                (Seat.to_string seat)
                zone_name
                ()
          in
          assert (Seat.equal o.owner seat);
          assert (Zone.equal o.zone zone);
          if o.is_token
             &&
             match zone with
             | Library | Hand | Graveyard | Exile | Command -> true
             | Battlefield | Stack | Outside_game | Attraction_deck | Junkyard | Wishboard ->
               false
          then
            assert (List.mem t.departed_tokens id ~equal:Ids.Card_instance_id.equal);
          if require_commander then assert o.is_commander;
          record_active ~where:(sprintf "%s.%s" (Seat.to_string seat) zone_name) id)
      in
      (* a) Zone partition & bijection *)
      List.iter t.seats ~f:(fun s ->
        let p = player t s in
        assert (p.experience_counters >= 0);
        assert (p.tickets >= 0 && p.visits_this_turn >= 0);
        assert (List.length p.commanders >= 1 && List.length p.commanders <= 2);
        List.iter p.commanders ~f:(fun (id, _) ->
          let commander = obj_exn t id in
          assert (commander.is_commander && Seat.equal commander.owner s));
        Map.iteri p.commander_casts ~f:(fun ~key ~data ->
          assert (data > 0 && List.Assoc.mem p.commanders key ~equal:Ids.Card_instance_id.equal));
        Map.iteri p.commander_damage_from ~f:(fun ~key ~data ->
          assert (data > 0 && (obj_exn t key).is_commander));
        if not p.alive
        then (
          assert (List.is_empty p.library);
          assert (List.is_empty p.attraction_deck);
          assert (List.is_empty p.junkyard);
          assert (List.is_empty p.wishboard);
          assert (List.is_empty p.hand);
          assert (List.is_empty p.graveyard);
          assert (List.is_empty p.exile);
          assert (List.is_empty p.command_zone))
        else (
          check_player_zone ~seat:s ~zone:Library p.library;
          check_player_zone ~seat:s ~zone:Attraction_deck p.attraction_deck;
          check_player_zone ~seat:s ~zone:Junkyard p.junkyard;
          check_player_zone ~seat:s ~zone:Wishboard p.wishboard;
          List.iter (p.attraction_deck @ p.junkyard) ~f:(fun id ->
            assert (Cr_object.is_attraction_card (obj_exn t id)));
          check_player_zone ~seat:s ~zone:Hand p.hand;
          check_player_zone ~seat:s ~zone:Graveyard p.graveyard;
          check_player_zone ~seat:s ~zone:Exile p.exile;
          check_player_zone
            ~seat:s
            ~zone:Command
            ~require_commander:true
            p.command_zone));
      for idx = 0 to 3 do
        let s = Option.value_exn (Seat.of_int idx) in
        if not (List.mem t.seats s ~equal:Seat.equal)
        then (
          let p = t.players.(idx) in
          assert (List.is_empty p.library);
          assert (List.is_empty p.attraction_deck);
          assert (List.is_empty p.junkyard);
          assert (List.is_empty p.wishboard);
          assert (List.is_empty p.hand);
          assert (List.is_empty p.graveyard);
          assert (List.is_empty p.exile);
          assert (List.is_empty p.command_zone))
      done;
      let eval = evaluate_battlefield t in
      (* Bidirectional invariant between [t.public_id_aliases] and [obj.public_id]. *)
      Map.iteri t.public_id_aliases ~f:(fun ~key:pid ~data:(phys_id, ts) ->
        let obj = obj_exn t phys_id in
        assert (Option.equal Ids.Card_instance_id.equal obj.public_id (Some pid));
        assert (Timestamp.equal obj.timestamp ts));
      (* @deterministic-order-ok: pure invariant check over every object. *)
      Hashtbl.iter t.objects ~f:(fun obj ->
        Option.iter obj.public_id ~f:(fun pid ->
          match Map.find t.public_id_aliases pid with
          | Some (phys_id, ts) ->
            assert (Ids.Card_instance_id.equal phys_id obj.id);
            assert (Timestamp.equal ts obj.timestamp)
          | None -> assert false));
      let controller_of = battlefield_controller t ~eval in
      List.iter t.play_permissions ~f:(fun permission ->
        assert (still_playing t permission.player);
        match permission.scope with
        | Matching _ -> ()
        | One (id, stamp) ->
          let obj = obj_exn t id in
          assert (Zone.equal obj.zone permission.zone);
          assert (Timestamp.equal obj.timestamp stamp));
      List.iter t.delayed_triggers ~f:(fun delayed ->
        assert (still_playing t delayed.trigger.controller);
        assert (Option.is_some (find_obj t delayed.trigger.source.source_id)));
      Map.iter_keys t.phased_static_grants ~f:(fun id -> assert (obj_exn t id).phased_out);
      List.iter t.battlefield ~f:(fun id ->
        let o =
          match find_obj t id with
          | Some o -> o
          | None ->
            failwithf
              "Missing object %d on battlefield"
              (Ids.Card_instance_id.to_int id)
              ()
        in
        assert (Zone.equal o.zone Battlefield);
        assert (player t o.owner).alive;
        if not (player t o.controller).alive then
          failwithf "Eliminated player %s still controls permanent #%d"
            (Seat.to_string o.controller) (Ids.Card_instance_id.to_int o.id) ();
        let expected = controller_of o in
        if not (Seat.equal o.controller expected) then
          failwithf "Permanent #%d has controller %s but layer 2 gives %s"
            (Ids.Card_instance_id.to_int id) (Seat.to_string o.controller)
            (Seat.to_string expected) ();
        record_active ~where:"battlefield" id);
      (* CR 506.4. Do not let a deterministic replay silently assign damage
         with an attacker or blocker that changed controllers. *)
      (match t.phase with
       | Declare_attackers | Declare_blockers | Combat_damage | End_combat
         when not (List.is_empty t.combat.attacks && List.is_empty t.combat.blocks) ->
         let check id expected =
           let ev = Map.find_exn eval id in
           if not (Seat.equal ev.controller expected) then
             failwithf "%s remained in combat after changing controllers" ev.name ()
         in
         List.iter t.combat.attacks ~f:(fun a -> check a.attacker t.active_seat);
         List.iter t.combat.blocks ~f:(fun b ->
           let attack = List.find_exn t.combat.attacks ~f:(fun a ->
             Ids.Card_instance_id.equal a.attacker b.attacker) in
           check b.blocker attack.defender)
       | _ -> ());
      let seen_stack_ids = ref Ids.Stack_item_id.Set.empty in
      List.iter (visible_stack t) ~f:(fun item ->
        assert (not (Set.mem !seen_stack_ids item.stack_id));
        seen_stack_ids := Set.add !seen_stack_ids item.stack_id;
        assert (Ids.Stack_item_id.(item.stack_id < t.next_stack_id));
        (* A target may have become illegal since announcement. Its original
           object version must still be present until the resolution check. *)
        let cards =
          List.filter_map (Option.to_list item.target @ additional_targets item.choice)
            ~f:(function Action.Target.Permanent id -> Some id | Player _ | Stack_item _ -> None)
        in
        assert (List.equal Ids.Card_instance_id.equal cards (List.map item.target_versions ~f:fst));
        assert (Option.is_none item.target || not (Target_spec.equal item.target_rule `No_target));
        (match item.kind with
         | Spell { plan; _ } ->
           assert (Bool.equal (Dsl.Cast_plan.requires_x plan) (Option.is_some plan.chosen_x));
           (* A redirect may replace the primary recipient but never its
              domain, target count or the other announced recipients. *)
           assert (Target_spec.equal item.target_rule (Dsl.Bound_targets.rule plan.targets));
           assert (Bool.equal (Option.is_some item.target)
                     (Option.is_some (Dsl.Bound_targets.primary plan.targets)));
           assert (List.equal Action.Target.equal (additional_targets item.choice)
                     (Dsl.Bound_targets.additional plan.targets))
         | Triggered _ | Activated _ -> ());
        match item.kind with
        | Spell { plan = { obj_id; _ }; origin = Cast_card; _ } ->
          let o =
            match find_obj t obj_id with
            | Some o -> o
            | None ->
              failwithf
                "Missing spell object %d on stack"
                (Ids.Card_instance_id.to_int obj_id)
                ()
          in
          assert (Zone.equal o.zone Stack);
          record_active ~where:"stack" obj_id
        | Spell { origin = (Cast_copy _ | Spell_copy); _ } | Triggered _ | Activated _ -> ());
      (match pending_choice_origin t with
       | Replacement (Entry id) -> assert (not (Zone.equal (obj_exn t id).zone Battlefield))
       | _ -> ());
      (* @deterministic-order-ok: order-independent invariant assertion *)
      Hashtbl.iteri t.objects ~f:(fun ~key ~data:o ->
        assert (Ids.Card_instance_id.equal key o.id);
        assert (Ids.Card_instance_id.(o.id < t.next_card_id));
        assert (Bool.equal o.prepared (Option.is_some o.prepared_from));
        if not (Zone.equal o.zone Battlefield) then (
          assert (not o.prepared);
          assert (Option.is_none o.control_origin));
        if Zone.equal o.zone Outside_game
        then (
          assert (not (Set.mem !active_ids o.id));
          assert (o.is_token || not (player t o.owner).alive))
        else if not (Set.mem !active_ids o.id) then
          failwithf "Untracked object #%d in %s owned by %s controlled by %s"
            (Ids.Card_instance_id.to_int o.id) (Sexp.to_string (Zone.sexp_of_t o.zone))
            (Seat.to_string o.owner) (Seat.to_string o.controller) ());
      (* b) Referential integrity *)
      List.iter t.battlefield ~f:(fun id ->
        match (obj_exn t id).attached_to with
        | Some target_id ->
          assert (not (Ids.Card_instance_id.equal id target_id));
          assert (List.mem t.battlefield target_id ~equal:Ids.Card_instance_id.equal)
        | None -> ());
      Option.iter t.opening ~f:(fun op ->
        assert (Option.is_none t.pending_continuation);
        assert (not t.pending_first_turn);
        assert (Option.is_some t.pending_prompt);
        assert (
          [%equal: (Seat.t * Action.Prompt_kind.t) option]
            t.pending_prompt
            (first_opening_prompt t op));
        List.iter t.seats ~f:(fun seat ->
          let idx = Seat.to_int seat in
          match op.stage.(idx) with
          | Kept -> ()
          | Decide | Redraw -> assert (player t seat).alive
          | Chosen ids ->
            assert (player t seat).alive;
            assert (List.length ids = Opening.bottom_count ~free_first:op.free_first op.mulls.(idx));
            assert (not (List.contains_dup ids ~compare:Ids.Card_instance_id.compare));
            List.iter ids ~f:(fun id ->
              assert (List.mem (player t seat).hand id ~equal:Ids.Card_instance_id.equal))
          | Bottom { hand; count } ->
            assert (player t seat).alive;
            assert (count > 0 && count <= List.length hand);
            assert (count = Opening.bottom_count ~free_first:op.free_first op.mulls.(idx));
            assert (List.equal Ids.Card_instance_id.equal hand (player t seat).hand)));
      (match t.pending_continuation with
       | Some (Choose_trigger_target { stack_id; _ }) ->
         assert (
           List.exists t.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id stack_id))
       | Some
           ( Trigger_payment_prompt _
           | Choose_x _
           | Choose_activation_payment _
           | Await_choice _ )
       | None -> ());
      if Option.is_none t.pending_continuation then (
        assert (List.is_empty t.pending_steps);
        assert (Option.is_none t.resolving_stack_context));
      if Option.is_some t.pending_continuation && Option.is_none t.pending_prompt
      then failwith "A suspended choice has no pending prompt";
      (* c) Decision-boundary quiescence *)
      if Option.is_none t.outcome && Option.is_some t.pending_prompt
      then (
        let prompt_seat, prompt = Option.value_exn t.pending_prompt in
        assert (List.mem t.seats prompt_seat ~equal:Seat.equal);
        if not (player t prompt_seat).alive then (
          let kind =
            match prompt with
            | Priority _ -> "priority"
            | Declare_attackers _ -> "attackers"
            | Declare_blockers _ -> "blockers"
            | Choose_options { header; _ } -> header
          in
          failwithf "Eliminated player %s was asked for %s" (Seat.to_string prompt_seat) kind ());
        assert (List.mem t.seats t.active_seat ~equal:Seat.equal);
        assert (List.mem t.seats t.priority_seat ~equal:Seat.equal);
        (match pending_choice_origin t, prompt with
         | Standalone, _ ->
           (match t.pending_continuation with
            | Some (Choose_trigger_target _) -> ()
            | _ ->
              assert (List.is_empty t.pending_triggers);
              assert (List.is_empty t.trigger_batches));
           (* CR 704.4, 704.5d. A token exiled by Path to Exile can still
              be in exile while its controller chooses a land. *)
           List.iter t.seats ~f:(fun s ->
             let p = player t s in
             let assert_no_tokens ids =
               List.iter ids ~f:(fun id -> assert (not (obj_exn t id).is_token))
             in
             assert_no_tokens p.hand;
             assert_no_tokens p.library;
             assert_no_tokens p.graveyard;
             assert_no_tokens p.exile;
             assert_no_tokens p.command_zone)
         | Replacement Damage, Choose_options { min_choices = 1; max_choices = 1; _ }
         | Replacement (Entry _), Choose_options { max_choices = 0 | 1; _ }
         | (Rule_action | During_resolution), Choose_options _ ->
           List.iter t.pending_triggers ~f:(fun tr ->
             assert (player t tr.controller).alive;
             assert (Option.is_some (find_obj t tr.source.source_id)))
         | (Rule_action | Replacement _ | During_resolution), _ ->
           failwith "Expected a suspended effect or replacement choice")))
;;

(* ========================================================================= *)
(* Table Talk, Audit, Hidden-Info Firewall & Stats *)
(* ========================================================================= *)

let record_speech t seat trigger submission =
  match Table_talk.Submission.sanitize ~max_chars:180 submission with
  | Silent -> ()
  | Speak { text; private_plan } ->
    if Table_talk.Submission.is_echo ~recent:t.recent_talk_rev ~candidate:text
    then ()
    else (
      let seq = t.next_seq in
      let utterance : Table_talk.Public_utterance.t =
        { seq; turn = t.turn; speaker = seat; trigger; text }
      in
      ignore
        (emit t (Talk_spoken { utterance; private_plan_audit = private_plan })
         : Ids.Event_seq.t);
      t.recent_talk_rev <- utterance :: List.take t.recent_talk_rev 11;
      t.utterances_spoken <- t.utterances_spoken + 1)
;;

let record_audit_event t payload = ignore (emit t payload : Ids.Event_seq.t)

let reveal_card_to_seat t ~card_id ~viewer =
  match find_obj t card_id with
  | None -> ()
  | Some obj ->
    let reveal : Card.Visibility.t -> Card.Visibility.t = function
      | Public -> Public
      | Hidden_from_all -> Only [ viewer ]
      | Only seats ->
        if List.mem seats viewer ~equal:Seat.equal then Only seats else Only (viewer :: seats)
    in
    obj.visibility <- reveal obj.visibility;
    (* A separate private grant can outlast a brief public reveal. *)
    t.temporary_reveals <- List.map t.temporary_reveals ~f:(fun (id, stamp, prior) ->
      if Ids.Card_instance_id.equal id card_id && Timestamp.equal stamp obj.timestamp
      then id, stamp, reveal prior
      else id, stamp, prior)
;;

(* CR 401.5–6. A spell leaves the library before modes, targets and costs
   are finished. Keep the next card hidden until the cast is complete. *)
let casting_from_library t seat =
  let during (cast : Stack_frame.cast) =
    Seat.equal seat cast.seat && Zone.equal cast.plan.from_zone Library
  in
  match t.pending_continuation with
  | Some (Await_choice { decision = Stack_choice
           (Pay_casualty (cast, _, _) | Delve (cast, _) | Improvise (cast, _)
           | Retrace (cast, _) | Life_or_discard (cast, _, _)); _ }) ->
    during cast
  | _ ->
    List.exists t.pending_steps ~f:(function
      | Stack_step (Pay_cast cast | Announce_cast cast) -> during cast
      | _ -> false)
;;

(* One-shot looks last only for the private choice. Check the actual card
   to avoid exposing a successor after a draw or a look at another library. *)
let looking_at_top t seat id =
  let contains cards = List.mem cards id ~equal:Ids.Card_instance_id.equal in
  match t.pending_continuation with
  | Some (Await_choice { decision = Effect_choice (ctx, choice); _ })
    when Seat.equal seat ctx.controller ->
    (match choice with
     | Acknowledge_top seen -> Ids.Card_instance_id.equal id seen
     | Scry (_, cards, _) | Take_cards (cards, _, _) | Order_top (cards, _, _)
     | Order_bottom (cards, _) | Iteration_hand cards | Iteration_bottom cards -> contains cards
     | Order_kept (_, picks, keep, _) -> contains picks || contains keep
     | Top_permutation (order :: _, _) -> contains order
     | _ -> false)
  | _ -> false
;;

(* Derive visibility at projection time. Never mark a library object Public
   just because it currently occupies the top position. *)
let library_top t ~eval ~public_only seat =
  Option.bind (List.hd (player t seat).library) ~f:(fun id ->
    if casting_from_library t seat then None
    else
      match Cr_engine_targeting.library_top_visibility t ~eval seat with
      | `Public -> Some (obj_exn t id)
      | `Private | `Hidden when public_only -> None
      | `Private -> Some (obj_exn t id)
      | `Hidden -> if looking_at_top t seat id then Some (obj_exn t id) else None)
;;

(* CR 119.4, 119.8. Mana abilities may cost life. Unless the available
   life could bind, avoid running a solver on each view. Taking damage
   alone never prevents activating a mana ability. *)
let open_mana_sources_with_eval t ~eval seat =
  let p = player t seat in
  let pool = p.mana_pool in
  let sources = untapped_mana_sources ~eval t seat in
  let life_available = Cr_engine_targeting.payable_life p in
  let life_cost_bound =
    List.sum (module Int) sources ~f:(fun src ->
      List.fold src.modes ~init:0 ~f:(fun cost -> function
        | Produce_choice { life_cost; _ } | Produce_bundle { life_cost; _ } -> Int.max cost life_cost
        | _ -> cost))
  in
  if life_cost_bound <= life_available
  then Cr_mana.total_available_mana ~pool ~sources
  else
    Cr_mana.max_affordable_x
      ~pool ~sources ~life_available ~damage_loss:(mana_damage_loss ~eval t seat)
      ~cost:(Cr_mana_cost.make ~x_count:1 []) ()
;;

let open_mana_sources t seat = open_mana_sources_with_eval t ~eval:(evaluate_battlefield t) seat

let emblems t seat =
  let level = (player t seat).ring_level in
  let ring = if level = 0 then [] else [ sprintf "The Ring — level %d" level ] in
  ring
  @ List.filter_map (player t seat).hand_size_rules ~f:(fun (_, limit, name) ->
    Option.map name ~f:(fun name ->
      let rule = Option.value_map limit ~default:"No maximum hand size"
          ~f:(sprintf "Maximum hand size of %d") in
      name ^ " — " ^ rule))
;;

let level t (obj : Cr_object.t) =
  Option.value (Map.find t.permanent_levels obj.timestamp) ~default:1
;;

let visit_links t (obj : Cr_object.t) =
  List.concat_map t.delayed_triggers ~f:(fun d ->
    match d.event, d.trigger.subject with
    | Visit_chosen _, Some (Event_cards links)
      when Ids.Card_instance_id.equal d.trigger.source.source_id obj.id
           && Timestamp.equal d.trigger.source.source_timestamp obj.timestamp ->
      List.filter_map links ~f:(fun link ->
        Option.some_if (same_source_object t link) (obj_exn t link.source_id))
    | _ -> [])
;;

let object_status_with_eval
  t
  ~(eval : Evaluated_characteristics.t Ids.Card_instance_id.Map.t)
  (obj : Cr_object.t)
  : Quadrille_core.Rules_view.object_status option
  =
  let on_field = Zone.equal obj.zone Battlefield in
  let in_exile = Zone.equal obj.zone Exile in
  let ev = if on_field then Map.find eval obj.id else None in
  let has ty =
    Option.exists ev ~f:(fun card -> List.mem card.subtypes ty ~equal:Subtype.equal)
  in
  let attraction_lights =
    match ev with
    | Some c when has Attraction -> Deck.attraction_lights c.name
    | _ -> []
  in
  let midway =
    if (not on_field) || obj.face_down
    then []
    else List.map (visit_links t obj) ~f:Cr_object.physical_name
  in
  let ring_bearer = on_field && is_bearer t obj in
  let class_level = Option.some_if (has Class) (level t obj) in
  let foretold =
    in_exile
    && obj.face_down
    && List.exists t.play_permissions ~f:(fun grant ->
      match grant.mode, grant.scope with
      | Foretold _, One (id, stamp) ->
        Ids.Card_instance_id.equal id obj.id && Timestamp.equal stamp obj.timestamp
      | _ -> false)
  in
  let suspended =
    Option.some_if (suspended t obj) (Cr_object.counter_count obj (Generic "time"))
  in
  if List.is_empty attraction_lights
     && List.is_empty midway
     && (not ring_bearer)
     && Option.is_none class_level
     && (not foretold)
     && Option.is_none suspended
  then None
  else Some { attraction_lights; midway; ring_bearer; class_level; foretold; suspended }
;;

let object_status t (obj : Cr_object.t) =
  let eval =
    if Zone.equal obj.zone Battlefield
    then evaluate_battlefield t
    else Ids.Card_instance_id.Map.empty
  in
  object_status_with_eval t ~eval obj
;;

let player_status_with_eval t ~eval seat : Quadrille_core.Rules_view.player_status option =
  let p = player t seat in
  let attraction_deck_count = List.length p.attraction_deck in
  let wishboard_count = List.length p.wishboard in
  if attraction_deck_count = 0
     && List.is_empty p.junkyard
     && wishboard_count = 0
     && Option.is_none p.last_visit
     && p.tickets = 0
     && p.ring_level = 0
     && List.is_empty p.restricted_mana
     && not (controls_attraction ~eval seat)
  then None
  else (
    let restricted_mana =
      List.map p.restricted_mana ~f:(fun (symbol, types) ->
        let color =
          match symbol with
          | Color c -> Card.Color.to_symbol c
          | Colorless -> "C"
        in
        color, List.map types ~f:(fun ty -> Sexp.to_string (Card.Card_type.sexp_of_t ty)))
    in
    Some
      { attraction_deck_count
      ; wishboard_count
      ; restricted_mana
      ; tickets = p.tickets
      ; ring_level = p.ring_level
      ; last_visit = p.last_visit
      ; visits_this_turn = p.visits_this_turn
      ; junkyard =
          List.map p.junkyard ~f:(fun id -> Cr_object.physical_name (obj_exn t id))
      })
;;

let player_status t seat = player_status_with_eval t ~eval:(evaluate_battlefield t) seat

let project_for_seat t for_seat : View.Seat_view.t =
  let eval = evaluate_battlefield t in
  let players =
    List.map (all_seats t) ~f:(fun s ->
      let p = player t s in
      let open_mana_sources = open_mana_sources_with_eval t ~eval s in
      let command_zone =
        List.map p.command_zone ~f:(fun id ->
          let c = obj_exn t id in
          ({ instance_id = id; oracle = Cr_object.For_view.oracle c } : View.Hand_card_view.t))
      in
      let commander_casts =
        List.map p.commanders ~f:(fun (id, printed) ->
          Printed_characteristics.name printed, casts_from_command p id)
      in
      let commander_damage_taken =
        List.concat_map (all_seats t) ~f:(fun src ->
          List.map (player t src).commanders ~f:(fun (id, printed) ->
            src, Printed_characteristics.name printed, damage_from_commander p id))
      in
      let graveyard_top_objs = List.take p.graveyard 5 |> List.map ~f:(obj_exn t) in
      let floating_mana =
        let colored =
          List.filter_map Card.Color.all ~f:(fun c ->
            let n = Mana_pool.get p.mana_pool (Mana_symbol.Color c) in
            Option.some_if (n > 0) (Some c, n))
        in
        let colorless =
          let n = Mana_pool.get p.mana_pool Mana_symbol.Colorless in
          if n > 0 then [ None, n ] else []
        in
        colored @ colorless
      in
      ({ seat = s
       ; deck_name = p.deck_name
       ; alive = p.alive
       ; life = p.life
       ; hand_count = List.length p.hand
       ; library_count = List.length p.library
       ; graveyard_top = List.map graveyard_top_objs ~f:Cr_object.physical_name
       ; graveyard_top_cards =
           List.filter_map graveyard_top_objs ~f:(fun o ->
             Option.some_if (not o.is_token) (Cr_object.For_view.oracle o))
       ; command_zone
       ; commander_color_identity = p.commander_colors
       ; has_commander_identity = true
       ; commander_casts
       ; emblems = emblems t s
       ; rules_status = player_status_with_eval t ~eval s
       ; commander_damage_taken
       ; open_mana_sources
       ; floating_mana
       }
       : View.Public_player_summary.t))
  in
  let mana_capabilities_of_modes (modes : Cr_mana.Mana_mode.t list)
    : Card.Mana_capability.t list
    =
    let split_syms syms =
      List.fold syms ~init:([], 0) ~f:(fun (cols, c_cnt) -> function
        | Mana_symbol.Color c -> c :: cols, c_cnt
        | Colorless -> cols, c_cnt + 1)
      |> fun (cols, c_cnt) -> List.rev cols, c_cnt
    in
    List.filter_map modes ~f:(function
      | Produce_choice { options; amount; life_cost; sacrifice_self; _ } ->
        let cols, c_cnt = split_syms options in
        Some
          (Card.Mana_capability.Choice
             { colors = cols
             ; colorless = c_cnt > 0
             ; amount
             ; activation_generic = 0
             ; life_cost
             ; sacrifice_self
             })
      | Produce_pair { first; second; activation_generic; _ } ->
        Some (Pair { first; second; activation_generic })
      | Filter_pair { color_a; color_b; _ } -> Some (Filter { color_a; color_b })
      | Produce_bundle { symbols; _ } ->
        let cols, c_cnt = split_syms symbols in
        Some (Bundle { colors = cols; colorless_count = c_cnt; activation_generic = 0 })
      | Convert { activation_generic; output = `All syms } ->
        let cols, c_cnt = split_syms syms in
        Some (Bundle { colors = cols; colorless_count = c_cnt; activation_generic })
      | Convert { activation_generic; output = `One syms } ->
        let cols, c_cnt = split_syms syms in
        Some
          (Choice
             { colors = cols
             ; colorless = c_cnt > 0
             ; amount = 1
             ; activation_generic
             ; life_cost = 0
             ; sacrifice_self = false
             })
      | Tap_without_symbol sym ->
        let cols, c_cnt = split_syms [ sym ] in
        Some
          (Choice
             { colors = cols
             ; colorless = c_cnt > 0
             ; amount = 1
             ; activation_generic = 0
             ; life_cost = 0
             ; sacrifice_self = false
             })
      | Nontapping { options; amount; uses } ->
        let cols, c_cnt = split_syms options in
        Some
          (Choice
             { colors = cols
             ; colorless = c_cnt > 0
             ; amount = amount * uses
             ; activation_generic = 0
             ; life_cost = 0
             ; sacrifice_self = false
             })
      | Conditional { options; spend = `Scry _; _ } ->
        let cols, c_cnt = split_syms options in
        Some
          (Choice
             { colors = cols
             ; colorless = c_cnt > 0
             ; amount = 1
             ; activation_generic = 0
             ; life_cost = 0
             ; sacrifice_self = false
             })
      | Conditional _ -> None)
  in
  let eval_mana_by_id =
    List.fold (all_seats t) ~init:Ids.Card_instance_id.Map.empty ~f:(fun acc s ->
      if not (player t s).alive
      then acc
      else
        List.fold
          (untapped_mana_sources ~eval ~ignore_tapped_and_sick:true t s)
          ~init:acc
          ~f:(fun m src ->
            Map.set m ~key:src.source_id ~data:(mana_capabilities_of_modes src.modes)))
  in
  let battlefield =
    List.filter_map t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval id with
      | Some obj, Some ev when not obj.phased_out ->
        let plus_one = Cr_object.counter_count obj Plus_one in
        (* Adjust oracle base P/T so Permanent_view.effective_power/toughness (=
           oracle.power + plus_one_counters) matches exact Layer-7 evaluated P/T! *)
        let proj_oracle =
          let o = Evaluated_characteristics.to_protocol_oracle ev in
          { o with
            power = Option.map o.power ~f:(fun pw -> pw - plus_one)
          ; toughness = Option.map o.toughness ~f:(fun tg -> tg - plus_one)
          }
        in
        Some
          ({ instance_id = Cr_object.public_id_for_viewer ~viewer:(Some for_seat) obj
           ; oracle = proj_oracle
           ; owner = obj.owner
           ; controller = ev.controller
           ; is_commander = obj.is_commander
           ; is_token = obj.is_token
           ; tapped = obj.tapped
           ; prepared_spell = prepared_spell_name t obj
           ; rules_status = object_status_with_eval t ~eval obj
           ; evaluated_mana = Some (Map.find eval_mana_by_id id |> Option.value ~default:[])
           ; summoning_sick = summoning_sick obj ev
           ; plus_one_counters = plus_one
           ; damage_marked = obj.damage_marked
           }
           : Card.Permanent_view.t)
      | _ -> None)
  in
  let stack =
    List.map (visible_stack t) ~f:(stack_entry_view ~viewer:(Some for_seat) t)
  in
  let my_hand =
    List.map (player t for_seat).hand ~f:(fun id ->
      let c = obj_exn t id in
      ({ instance_id = id; oracle = Cr_object.For_view.oracle c } : View.Hand_card_view.t))
  in
  let privately_revealed_entries =
    let show owner zone (obj : Cr_object.t) =
      ( owner
      , ({ instance_id = obj.id; oracle = Cr_object.For_view.oracle obj } : View.Hand_card_view.t)
      , (obj.id, zone) )
    in
    let library owner =
      let top = library_top t ~eval ~public_only:(not (Seat.equal owner for_seat)) owner in
      (* CR 401.2, 701.20. Reveal other known cards in ID order, never
         library order, without duplicating a separately revealed top. *)
      let others =
        List.filter (player t owner).library ~f:(fun id ->
          Card.Visibility.is_visible_to (obj_exn t id).visibility for_seat
          && not (Option.exists top ~f:(fun obj -> Ids.Card_instance_id.equal id obj.id)))
        |> List.sort ~compare:Ids.Card_instance_id.compare
        |> List.map ~f:(fun id -> show owner View.Revealed_zone.Library_other (obj_exn t id))
      in
      List.map (Option.to_list top) ~f:(show owner View.Revealed_zone.Library_top) @ others
    in
    library for_seat @
    List.concat_map (opponents_in_game t for_seat) ~f:(fun opp ->
      List.filter_map (player t opp).hand ~f:(fun id ->
        let c = obj_exn t id in
        Option.some_if
          (Card.Visibility.is_visible_to c.visibility for_seat)
          (show opp View.Revealed_zone.Hand c))
      @ library opp)
  in
  let privately_revealed_to_me =
    List.map privately_revealed_entries ~f:(fun (owner, card, _) -> owner, card)
  in
  let revealed_card_zones =
    List.map privately_revealed_entries ~f:(fun (_, _, z) -> z)
  in
  { game_id = t.game_id
  ; for_seat
  ; turn = t.turn
  ; active_seat = t.active_seat
  ; priority_seat = t.priority_seat
  ; phase = t.phase
  ; players
  ; battlefield
  ; stack
  ; my_hand
  ; privately_revealed_to_me
  ; revealed_card_zones
  ; recent_talk = List.rev t.recent_talk_rev
  ; recent_public_log = List.rev t.recent_log_rev
  }
;;

let events t = List.rev t.events_rev

let events_since t ~after_seq =
  let rec collect acc = function
    | (ev : Event.t) :: rest when Ids.Event_seq.(ev.seq > after_seq) ->
      collect (ev :: acc) rest
    | _ -> acc
  in
  collect [] t.events_rev
;;

let neutral_hidden_oracle : Card.Oracle_card.t =
  { name = "Hidden Card"
  ; mana_cost = Card.Mana_cost.make ~generic:3 []
  ; types = [ Card.Card_type.Creature ]
  ; is_legendary = false
  ; color_identity = []
  ; oracle_text = ""
  ; power = Some 2
  ; toughness = Some 2
  ; keywords = []
  ; effect_spec = Card.Effect_spec.Vanilla_creature
  }
;;

let neutral_attraction_oracle () : Card.Oracle_card.t =
  { name = Deck.canonical_attraction_name ()
  ; mana_cost = Card.Mana_cost.zero
  ; types = [ Card.Card_type.Artifact ]
  ; is_legendary = false
  ; color_identity = []
  ; oracle_text = ""
  ; power = None
  ; toughness = None
  ; keywords = []
  ; effect_spec = Card.Effect_spec.Vanilla_creature
  }
;;

let clone_detached t ~seed =
  let players =
    Array.map t.players ~f:(fun p ->
      { p with mana_pool = Mana_pool.copy p.mana_pool })
  in
  let opening =
    Option.map t.opening ~f:(fun op ->
      { op with stage = Array.copy op.stage; mulls = Array.copy op.mulls })
  in
  let objects = Ids.Card_instance_id.Table.create ~size:(Hashtbl.length t.objects) () in
  (* @deterministic-order-ok: independent table copy indexed by unique immutable Card_instance_id. *)
  Hashtbl.iteri t.objects ~f:(fun ~key ~data:card ->
    Hashtbl.set objects ~key ~data:{ card with id = card.id });
  { t with
    rng = Splittable_random.of_int seed
  ; players
  ; objects
  ; opening
  ; combat = { t.combat with attacks = t.combat.attacks }
  ; events_rev = []
  ; recent_log_rev = []
  ; eval_cache = None
  ; check_invariants = false
  (* Zero diagnostic telemetry counters on determinized clones so private multi-step
     prompts such as Gifts Ungiven cannot leak decision counts through snapshots
     (Review #17 P2 #7). *)
  ; raw_priority_checks = 0
  ; auto_passes_compressed = 0
  ; decisions_requested = 0
  ; tier_1_decisions = 0
  ; tier_2_decisions = 0
  ; talk_windows_opened = 0
  ; utterances_spoken = 0
  ; illegal_actions_rejected = 0
  }
;;

(* Collect every card ID actively entering the battlefield under an entry-replacement,
   entry-ordering, or dice-roll-during-entry choice, plus queued [Prepare_entries] batches,
   so determinization never overwrites entering permanents and singleton exclusions include
   every member of an entering batch (Review #10 P1 #3, Review #11 P1 #5, P2 #2). *)
let entering_card_ids_of_state (t : t) : Ids.Card_instance_id.t list =
  let batch_ids (b : Zone_frame.batch) =
    List.map b.prepared_rev ~f:(fun e -> e.request.card)
    @ List.map b.remaining ~f:(fun r -> r.card)
  in
  let roll_ids (r : Zone_frame.roll) =
    match r.purpose with
    | Entering (b, e, _) -> e.request.card :: batch_ids b
    | Effect_result | Visit -> []
  in
  let from_cont =
    match t.pending_continuation with
    | Some (Await_choice { decision = Zone_choice zc; _ }) ->
      (match zc with
       | Entry_reveal (b, e, _, _)
       | Entry_life (b, e, _, _)
       | Entry_mode (b, e, _, _)
       | Entry_tap_order (b, e) -> e.request.card :: batch_ids b
       | Entry_controller (b, r, _) -> r.card :: batch_ids b
       | Order_entries (eo, _, es) ->
         List.map (es @ eo.ordered_rev) ~f:(fun e -> e.request.card)
         @ List.concat_map eo.groups ~f:(fun (_, gs) ->
           List.map gs ~f:(fun e -> e.request.card))
       | Roll_order r | Ignore_roll r | Reroll (r, _) | Exchange_roll (r, _) -> roll_ids r
       | Opening_permanent _
       | Aura_attachment _
       | Commander _
       | Graveyard _
       | State_order _
       | State_choice _
       | Draw_replacement
       | Transfer_damage _
       | Trigger_permanents _
       | Trigger_mode _
       | Per_opponent _
       | Trigger_order _ -> [])
    | _ -> []
  in
  let from_steps =
    List.concat_map t.pending_steps ~f:(function
      | Zone_step (Prepare_entries b) -> batch_ids b
      | _ -> [])
  in
  from_cont @ from_steps
;;

let determinize_for_seat
  t
  ~observer
  ~seed
  ~sample_opponent_cards
  : t
  =
  let det_rng = Splittable_random.of_int seed in
  let det = clone_detached t ~seed in
  det.rng <- Splittable_random.split det_rng;
  let eval = evaluate_battlefield det in
  let replace_with_oracle
    ?(preserve_face_down = false)
    ?zone
    ?visibility
    ?timestamp
    id
    (oracle : Card.Oracle_card.t)
    =
    let orig = obj_exn det id in
    let def = lookup_def det oracle in
    let printed = Printed_characteristics.of_oracle ~subtypes:def.subtypes oracle in
    Hashtbl.set
      det.objects
      ~key:id
      ~data:
        { orig with
          printed
        ; zone = Option.value zone ~default:orig.zone
        ; visibility = Option.value visibility ~default:orig.visibility
        ; timestamp = Option.value timestamp ~default:orig.timestamp
        ; refreshed_timestamp =
            (if Option.is_some timestamp then None else orig.refreshed_timestamp)
        ; copy_of = (if preserve_face_down then orig.copy_of else None)
        ; face_down = (if preserve_face_down then orig.face_down else false)
        ; prepared = false
        ; prepared_from = None
        ; chosen_mode = None
        ; entered_this_turn =
            (if Option.is_some zone then false else orig.entered_this_turn)
        ; cast_from_hand = (if Option.is_some zone then false else orig.cast_from_hand)
        }
  in
  let shuffle_with_rng rng xs =
    let arr = Array.of_list xs in
    let n = Array.length arr in
    for i = n - 1 downto 1 do
      let j = Splittable_random.int rng ~lo:0 ~hi:i in
      let tmp = arr.(i) in
      arr.(i) <- arr.(j);
      arr.(j) <- tmp
    done;
    Array.to_list arr
  in
  let compare_by_oracle_and_id a b =
    let c =
      Card.Oracle_card.compare
        (Cr_object.For_view.oracle (obj_exn det a))
        (Cr_object.For_view.oracle (obj_exn det b))
    in
    if c <> 0 then c else Ids.Card_instance_id.compare a b
  in
  let canonical_shuffle ids =
    List.sort ids ~compare:compare_by_oracle_and_id
    |> shuffle_with_rng (Splittable_random.split det_rng)
  in
  let split_list xs n = List.take xs n, List.drop xs n in
  let scrubbed_exile_ids = ref Ids.Card_instance_id.Set.empty in
  let scrub_unrevealed_zone ~record_exile ids =
    List.iter ids ~f:(fun id ->
      let o = obj_exn det id in
      if (not o.is_commander)
         && (not (Cr_object.is_attraction_card o))
         && not (Card.Visibility.is_visible_to o.visibility observer)
      then (
        if record_exile then scrubbed_exile_ids := Set.add !scrubbed_exile_ids id;
        replace_with_oracle ~preserve_face_down:true id neutral_hidden_oracle))
  in
  (* CR 708.5: A face-down permanent's current evaluated controller is also authorized to
     view its face (e.g. after a control change) and turn it face up. *)
  let can_view_face_down (o : Cr_object.t) =
    Card.Visibility.is_visible_to o.visibility observer
    ||
    match Map.find eval o.id with
    | Some ev -> Seat.equal ev.controller observer
    | None -> Zone.equal o.zone Stack && Seat.equal o.controller observer
  in
  (* Scrub unrevealed face-down permanents on the battlefield AND face-down spells on the
     stack so their real printed face and morph/disguise/manifest turn-up eligibility never
     leak before or after resolution. *)
  let neutral_printed = Printed_characteristics.of_oracle ~subtypes:[] neutral_hidden_oracle in
  let scrubbed_fd_timestamps = ref Int.Set.empty in
  let scrub_face_down_obj id =
    let o = obj_exn det id in
    if o.face_down && (not o.is_commander) && not (can_view_face_down o)
    then (
      scrubbed_fd_timestamps := Set.add !scrubbed_fd_timestamps o.timestamp;
      replace_with_oracle ~preserve_face_down:true id neutral_hidden_oracle)
  in
  let scrub_eval_result ~f (r : Eval_filter.result) : Eval_filter.result =
    { r with
      objects =
        List.map r.objects ~f:(fun (o, ev) ->
          let new_id = f o.id in
          if o.face_down && (not o.is_commander) && not (can_view_face_down o)
          then (
            let scrubbed_obj =
              match find_obj det new_id with
              | Some cur when cur.face_down -> { cur with id = new_id }
              | _ -> { o with id = new_id; printed = neutral_printed }
            in
            let scrubbed_ev = { ev with face = neutral_printed } in
            scrubbed_obj, scrubbed_ev)
          else { o with id = new_id }, ev)
    }
  in
  let scrub_loop_ev id (ev : Evaluated_characteristics.t) =
    match find_obj det id with
    | Some o when o.face_down && (not o.is_commander) && not (can_view_face_down o) ->
      { ev with face = neutral_printed }
    | _ -> ev
  in
  List.iter det.battlefield ~f:scrub_face_down_obj;
  List.iter (visible_stack det) ~f:(fun item ->
    match item.kind with
    | Spell { plan = { obj_id; _ }; origin = Cast_card } -> scrub_face_down_obj obj_id
    | Spell { origin = Cast_copy _ | Spell_copy; _ } | Triggered _ | Activated _ -> ());
  (* Also scrub frozen Eval_filter.result snapshots, source_history, and loop_history
     immediately so unrevealed face-down printed names never leak even when no ID remap
     occurs (#09 / Review #4 P1 #2). *)
  det.resolving_stack_context
  <- Option.map det.resolving_stack_context ~f:(fun rc ->
       { rc with previous = Option.map rc.previous ~f:(scrub_eval_result ~f:Fn.id) });
  det.stack
  <- List.map det.stack ~f:(fun item ->
       match item.kind with
       | Activated ({ paid = Some r; _ } as ac) ->
         { item with
           kind = Activated { ac with paid = Some (scrub_eval_result ~f:Fn.id r) }
         }
       | Spell _ | Triggered _ | Activated { paid = None; _ } -> item);
  det.loop_history
  <- { det.loop_history with
       positions =
         List.map det.loop_history.positions ~f:(fun (k, prog) ->
           let permanents =
             List.map k.permanents ~f:(fun (id, ev, tapped, c1, c2) ->
               id, scrub_loop_ev id ev, tapped, c1, c2)
           in
           { k with permanents }, prog)
     };
  if not (Set.is_empty !scrubbed_fd_timestamps)
  then
    det.source_history
    <- Map.mapi det.source_history ~f:(fun ~key:ts ~data:snap ->
         if Set.mem !scrubbed_fd_timestamps ts
         then
           { snap with
             characteristics =
               Option.map snap.characteristics ~f:(fun ev ->
                 { ev with face = neutral_printed })
           }
         else snap);
  (* Identify cards temporarily revealed on top of a library for an active decision (e.g.
     Jadzi's [Reveal_top]), distinct from cards whose identity was revealed earlier without
     fixing their hidden library position (Review #11 P1 #2, P1 #7). *)
  let cast_during_res_visible_lib_ids =
    match det.pending_continuation with
    | Some
        (Await_choice
           { decision =
               Stack_choice
                 (Cast_during_resolution plans | Choose_copy_to_cast (plans, _))
           ; _
           }) ->
      List.filter_map plans ~f:(fun (p : Dsl.Cast_plan.t) ->
        match find_obj det p.obj_id with
        | Some o
          when Zone.equal o.zone Library
               && Card.Visibility.is_visible_to o.visibility observer -> Some p.obj_id
        | _ -> None)
      |> Ids.Card_instance_id.Set.of_list
    | _ -> Ids.Card_instance_id.Set.empty
  in
  let is_temporarily_revealed id =
    let o = obj_exn det id in
    List.exists det.temporary_reveals ~f:(fun (rid, ts, _) ->
      Ids.Card_instance_id.equal rid id && Timestamp.equal ts o.timestamp)
    || Set.mem cast_during_res_visible_lib_ids id
  in
  let is_publicly_revealed_top_with ~eval seat id =
    match library_top det ~eval ~public_only:true seat with
    | Some top -> Ids.Card_instance_id.equal top.id id
    | None -> false
  in
  (* Collect any library/hand cards that [observer] is actively inspecting in a suspended
     continuation so those exact cards stay intact in [det]. For opponent hidden zones
     where [observer]'s prompt exposes only card names (Bauble, Probe, Inevitable Betrayal),
     capture only the multiset of oracles — never raw physical IDs — so swapping physical
     allocation order still produces bit-identical determinized snapshots (#09 / Review #10
     P1 #8, P2 #1, Review #11 P2 #1). *)
  let ( observer_pinned_lib_ids
      , observer_pinned_opp_top_oracle
      , observer_pinned_opp_hand_oracles
      , observer_pinned_opp_search
      , orig_search_oracle_order )
    =
    match det.pending_prompt, det.pending_continuation with
    | Some (prompt_seat, _), Some (Await_choice { decision; _ })
      when Seat.equal prompt_seat observer ->
      (match decision with
       | Effect_choice (_, Scry (_, top, _))
       | Effect_choice (_, Take_cards (top, _, _))
       | Effect_choice (_, Order_top (top, _, _))
       | Effect_choice (_, Order_bottom (top, _))
       | Effect_choice (_, Iteration_hand top)
       | Effect_choice (_, Iteration_bottom top) -> top, None, None, None, None
       | Effect_choice (_, Order_kept (_, picks, keep, _)) ->
         keep @ picks, None, None, None, None
       | Effect_choice (_, Top_permutation (orders, _)) ->
         List.hd orders |> Option.value ~default:[], None, None, None, None
       | Zone_choice (Graveyard ({ action = Move moves; _ }, cur_cards)) ->
         (* When the observer is the choosing seat for a [Move] graveyard choice (e.g.
            Professor Onyx +1 or Gifts Ungiven), the observer already knows all of their
            own library cards in [moves.cards] as well as [cur_cards] (Review #14 P1 #3). *)
         let ids =
           List.map moves.cards ~f:fst @ cur_cards
           |> List.dedup_and_sort ~compare:Ids.Card_instance_id.compare
         in
         let obs_lib_cards =
           List.filter ids ~f:(fun id ->
             match find_obj det id with
             | Some o -> Seat.equal o.owner observer && Zone.equal o.zone Library
             | None -> false)
         in
         obs_lib_cards, None, None, None, None
       | Zone_choice (Commander (round, _, _, _)) ->
         let deferred_step_ids =
           List.concat_map det.pending_steps ~f:(function
             | Effect_step (ctx, Bottom (left, _)) when Seat.equal ctx.controller observer
               -> left
             | Effect_step (ctx, Iteration rest) when Seat.equal ctx.controller observer ->
               rest
             | _ -> [])
         in
         let obs_lib_cards =
           (List.map round.moves.cards ~f:fst @ deferred_step_ids)
           |> List.filter ~f:(fun id ->
             match find_obj det id with
             | Some o -> Seat.equal o.owner observer && Zone.equal o.zone Library
             | None -> false)
           |> List.dedup_and_sort ~compare:Ids.Card_instance_id.compare
         in
         obs_lib_cards, None, None, None, None
       | Zone_choice (Graveyard (_, cur_cards)) ->
         let obs_lib_cards =
           List.filter cur_cards ~f:(fun id ->
             match find_obj det id with
             | Some o -> Seat.equal o.owner observer && Zone.equal o.zone Library
             | None -> false)
         in
         obs_lib_cards, None, None, None, None
       | Effect_choice (_, Acknowledge_top id) ->
         let o = obj_exn det id in
         if Seat.equal o.owner observer
         then [ id ], None, None, None, None
         else if o.is_commander || Card.Visibility.is_visible_to o.visibility observer
         then [], Some (o.owner, `Known_id id), None, None, None
         else [], Some (o.owner, `Oracle (Cr_object.For_view.oracle o)), None, None, None
       | Effect_choice (ctx, Acknowledge) ->
         let opp_hand =
           match ctx.target with
           | Some (Player target_seat) when not (Seat.equal target_seat observer) ->
             let oracles =
               List.filter_map (player det target_seat).hand ~f:(fun id ->
                 let o = obj_exn det id in
                 Option.some_if
                   ((not o.is_commander)
                    && not (Card.Visibility.is_visible_to o.visibility observer))
                   (Cr_object.For_view.oracle o))
               |> List.sort ~compare:Card.Oracle_card.compare
             in
             Some (target_seat, oracles)
           | _ -> None
         in
         [], None, opp_hand, None, None
       | Effect_choice (ctx, Search_cards (searched_seat, coll, cands))
         when not (Seat.equal searched_seat observer) ->
         let orig_order =
           List.map cands ~f:(fun id -> Cr_object.For_view.oracle (obj_exn det id))
         in
         let oracles =
           List.filter_map cands ~f:(fun id ->
             let o = obj_exn det id in
             let is_known_top =
               is_publicly_revealed_top_with ~eval searched_seat id
               || is_temporarily_revealed id
             in
             Option.some_if
               ((not o.is_commander)
                && (not is_known_top)
                && not (Card.Visibility.is_visible_to o.visibility observer))
               (Cr_object.For_view.oracle o))
           |> List.sort ~compare:Card.Oracle_card.compare
         in
         [], None, None, Some (searched_seat, ctx, coll.task.filter, oracles), Some orig_order
       | _ -> [], None, None, None, None)
    | _ -> [], None, None, None, None
  in
  let entering_card_ids =
    entering_card_ids_of_state det |> Ids.Card_instance_id.Set.of_list
  in
  let rebuilt_obs_top_id = ref None in
  let fallback_land : Card.Oracle_card.t =
    { name = "Hidden Land"
    ; mana_cost = Card.Mana_cost.zero
    ; types = [ Land ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text = "{T}: Add {C}."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Basic_or_dual_land []
    }
  in
  let sanitize_search_fillers : Card.Oracle_card.t list =
    let mk_filler ?(generic = 0) ?(colored = []) name types : Card.Oracle_card.t =
      { neutral_hidden_oracle with
        name
      ; mana_cost = Card.Mana_cost.make ~generic colored
      ; color_identity = colored
      ; types
      ; power = None
      ; toughness = None
      }
    in
    [ mk_filler "Hidden Sorcery" [ Sorcery ]
    ; mk_filler ~generic:9 ~colored:[ U ] "Hidden Blue Sorcery" [ Sorcery ]
    ; mk_filler "Hidden Instant" [ Instant ]
    ; mk_filler ~generic:9 ~colored:[ R ] "Hidden Red Instant" [ Instant ]
    ; mk_filler "Hidden Enchantment" [ Enchantment ]
    ; mk_filler ~generic:9 ~colored:[ W ] "Hidden White Enchantment" [ Enchantment ]
    ; mk_filler ~generic:9 "Hidden Artifact" [ Artifact ]
    ; fallback_land
    ; neutral_hidden_oracle
    ]
  in
  let sanitize_search_slot ~fctx ~search_filter ~id ~ts =
    let obj = obj_exn det id in
    if (not obj.is_commander)
       && Eval_filter.matches fctx search_filter obj (characteristics det obj)
    then (
      let rec try_fillers = function
        | [] -> ()
        | filler :: rest ->
          replace_with_oracle
            ~zone:Library
            ~visibility:Hidden_from_all
            ~timestamp:ts
            id
            filler;
          let obj2 = obj_exn det id in
          if Eval_filter.matches fctx search_filter obj2 (characteristics det obj2)
          then try_fillers rest
      in
      try_fillers sanitize_search_fillers)
  in
  (* Record any suspended cast/activation plan IDs pointing to an unrevealed opponent
     hand/library/face-down-exile card BEFORE sampling. For library cards, require
     authorized top-position provenance (static public top or active temporary reveal),
     never mere identity visibility (e.g. [reveal_card_to_seat] + Bolas's Citadel).
     For exile cards, treat face-down unrevealed cards (e.g. Foretell) as hidden
     (Review #9 P1 #5, Review #11 P1 #7, Review #13 P1 #6, Review #17 P1 #4). *)
  let orig_hidden_cast_plan_ids =
    let is_unrevealed_hidden id =
      match find_obj det id with
      | Some o ->
        if Zone.equal o.zone Hand
        then not (Card.Visibility.is_visible_to o.visibility observer)
        else if Zone.equal o.zone Library
        then
          not
            (is_publicly_revealed_top_with ~eval o.owner id
             || is_temporarily_revealed id)
        else if Zone.equal o.zone Exile
        then o.face_down && not (Card.Visibility.is_visible_to o.visibility observer)
        else false
      | None -> false
    in
    ref
      (match det.pending_prompt, det.pending_continuation with
       | Some (prompt_seat, _), Some cont when not (Seat.equal prompt_seat observer) ->
         let ids =
           match cont with
           | Choose_x { action = Cast (plan, _); _ } -> [ plan.obj_id ]
           | Choose_x { action = Activate (plan, _); _ } -> [ plan.obj_id ]
           | Await_choice { decision = Stack_choice (Sacrifice_for_cost (plan, _, _)); _ }
             -> [ plan.obj_id ]
           | Await_choice { decision = Stack_choice (Cast_during_resolution plans); _ } ->
             List.map plans ~f:(fun (p : Dsl.Cast_plan.t) -> p.obj_id)
           | Await_choice { decision = Stack_choice (Choose_copy_to_cast (plans, _)); _ } ->
             List.map plans ~f:(fun (p : Dsl.Cast_plan.t) -> p.obj_id)
           | _ -> []
         in
         List.filter ids ~f:is_unrevealed_hidden |> Ids.Card_instance_id.Set.of_list
       | _ -> Ids.Card_instance_id.Set.empty)
  in
  (* Cards in already-announced graveyard orders ([round.orders]) are publicly known to
     all players and must stay intact during opponent sampling (Review #13 P2 #1). *)
  let announced_gy_order_ids =
    match det.pending_continuation with
    | Some (Await_choice { decision = Zone_choice (Graveyard (round, _)); _ }) ->
      List.concat_map round.orders ~f:snd |> Ids.Card_instance_id.Set.of_list
    | _ -> Ids.Card_instance_id.Set.empty
  in
  (* Record undisclosed library/hand cards referenced by a suspended [Graveyard] or
     [Commander] choice ([Move] when [not moves.revealed], or [Bury]) BEFORE sampling:
     - Preserves publicly revealed [Move] batches such as Gifts Ungiven (Review #13 P1 #5).
     - Preserves already-announced [round.orders] and the observer's own currently
       displayed graveyard prompt (Review #13 P1 #3, P2 #1).
     - Preserves observer's own and revealed/battlefield [Command] destinations while
       normalizing unannounced opponent [Command] destinations in unrevealed [Move]
       batches back to their underlying [Hand]/[Library] destination (Review #14 P1 #4).
     - Includes undisclosed observer-owned library cards in multiplayer Mill (where the
       observer's own library was reshuffled before their prompt appears, Review #13 P1 #3)
       and opponent library/hand cards whose destination is private (Professor Onyx +1
       with Future Sight or Commander replacement, Review #12 P1 #4, Review #13 P1 #4). *)
  let orig_gy_move_hidden : (Seat.t * Zone.t) Ids.Card_instance_id.Map.t =
    let disclosed_gy_ids =
      let obs_cur =
        match det.pending_prompt, det.pending_continuation with
        | ( Some (prompt_seat, _)
          , Some (Await_choice { decision = Zone_choice (Graveyard ({ action = Move moves; _ }, cur)); _ }) )
          when Seat.equal prompt_seat observer ->
          let obs_move_ids =
            List.filter_map moves.cards ~f:(fun (id, _) ->
              match find_obj det id with
              | Some o when Seat.equal o.owner observer -> Some id
              | _ -> None)
          in
          cur @ obs_move_ids
        | ( Some (prompt_seat, _)
          , Some (Await_choice { decision = Zone_choice (Commander (round, _, _, _)); _ }) )
          when Seat.equal prompt_seat observer ->
          List.filter_map round.moves.cards ~f:(fun (id, _) ->
            match find_obj det id with
            | Some o when Seat.equal o.owner observer -> Some id
            | _ -> None)
        | Some (prompt_seat, _), Some (Await_choice { decision = Zone_choice (Graveyard (_, cur)); _ })
          when Seat.equal prompt_seat observer -> cur
        | _ -> []
      in
      List.fold obs_cur ~init:announced_gy_order_ids ~f:Set.add
    in
    let move_entries =
      match det.pending_continuation with
      | Some
          (Await_choice
             { decision = Zone_choice (Graveyard ({ action = Move moves; _ }, _)); _ }) ->
        if moves.revealed then [] else moves.cards
      | Some
          (Await_choice
             { decision = Zone_choice (Graveyard ({ action = Bury (_, cards); _ }, _)); _ })
        -> cards
      | Some
          (Await_choice { decision = Zone_choice (Commander (round, _, _, _)); _ }) ->
        if round.moves.revealed then [] else round.moves.cards
      | _ -> []
    in
    List.fold move_entries ~init:Ids.Card_instance_id.Map.empty ~f:(fun acc (id, dest) ->
      if Set.mem disclosed_gy_ids id
      then acc
      else (
        match find_obj det id with
        | Some o
          when (Zone.equal o.zone Library
                || ((not (Seat.equal o.owner observer)) && Zone.equal o.zone Hand))
               && not (Seat.equal o.owner observer && Zone.equal dest Command) ->
          Map.set acc ~key:id ~data:(o.owner, o.zone)
        | _ -> acc))
  in
  (* Helper to remap canonicalized unrevealed opponent face-down physical IDs across
     all engine state structures so swapping opening deck slots (e.g. slot 4 vs slot 62)
     produces bit-identical determinizations and snapshots (#09 / P1 #3, P1 #4, P2 #6). *)
  let remap_det_ids (remap : Ids.Card_instance_id.t Ids.Card_instance_id.Map.t) =
    if not (Map.is_empty remap)
    then (
      let f id = Map.find remap id |> Option.value ~default:id in
      let f_opt = Option.map ~f in
      let f_list = List.map ~f in
      let f_set = Ids.Card_instance_id.Set.map ~f in
      let f_map m ~data_f =
        Map.fold
          m
          ~init:Ids.Card_instance_id.Map.empty
          ~f:(fun ~key ~data acc -> Map.set acc ~key:(f key) ~data:(data_f data))
      in
      let f_target = function
        | Action.Target.Permanent id -> Action.Target.Permanent (f id)
        | (Player _ | Stack_item _) as other -> other
      in
      let f_target_opt = Option.map ~f:f_target in
      let f_target_list = List.map ~f:f_target in
      let f_src (s : ability_source) : ability_source =
        { s with source_id = f s.source_id }
      in
      let f_act_plan (plan : activation_plan) : activation_plan =
        { plan with
          obj_id = f plan.obj_id
        ; targets = Dsl.Bound_targets.remap_ids plan.targets ~f
        }
      in
      let f_cast_plan (plan : Dsl.Cast_plan.t) : Dsl.Cast_plan.t =
        Dsl.Cast_plan.remap_ids plan ~f
      in
      let f_pay_opt = function
        | Choose_recipient s -> Choose_recipient s
        | Pay_card id -> Pay_card (f id)
        | Pay_mana_mode (id_opt, s, sym) -> Pay_mana_mode (f_opt id_opt, s, sym)
      in
      let f_payment_plan (pp : Cr_mana.Payment_plan.t) : Cr_mana.Payment_plan.t =
        { pp with
          activations =
            List.map pp.activations ~f:(fun act ->
              { act with source_id = f act.source_id })
        ; delve_exile = f_list pp.delve_exile
        ; improvise_tap = f_list pp.improvise_tap
        ; convoke_tap = f_list pp.convoke_tap
        }
      in
      let f_extra_pay (e : additional_payment) : additional_payment =
        { e with
          retrace_lands = Option.map e.retrace_lands ~f:f_list
        ; discardable = f_list e.discardable
        ; sacrifice_reduction =
            Option.map e.sacrifice_reduction ~f:(fun (n, ids) -> n, f_list ids)
        }
      in
      let f_gy_orders (orders : graveyard_orders) : graveyard_orders =
        List.map orders ~f:(fun (s, ids) -> s, f_list ids)
      in
      let rec f_filter (flt : Object_filter.t) : Object_filter.t =
        match flt with
        | Specific id -> Specific (f id)
        | Resolved_group grp -> Resolved_group (f_map grp ~data_f:Fn.id)
        | And xs -> And (List.map xs ~f:f_filter)
        | Or xs -> Or (List.map xs ~f:f_filter)
        | Not x -> Not (f_filter x)
        | Power (cmp, q) -> Power (cmp, f_quantity q)
        | Toughness (cmp, q) -> Toughness (cmp, f_quantity q)
        | Mana_value (cmp, q) -> Mana_value (cmp, f_quantity q)
        | ( Any
          | Self
          | Attached_to_source
          | Paired_with_source
          | Named _
          | In_zone _
          | Has_type _
          | Has_subtype _
          | Has_basic_land_type _
          | Has_color _
          | Colorless
          | Monocolored
          | Legendary
          | Basic
          | Token
          | Historic
          | Planeswalker
          | Permanent
          | Controlled_by _
          | Owned_by _
          | Tapped
          | Attacking
          | Attacked_this_turn
          | Prepared
          | Damaged_by_source_this_turn
          | Phased_by_source
          | Dealt_damage_this_turn
          | Suspected
          | Has_counter _
          | Has_keyword _ ) as leaf -> leaf
      and f_quantity (q : Object_filter.quantity) : Object_filter.quantity =
        match q with
        | Count_objects flt -> Count_objects (f_filter flt)
        | Count_colors flt -> Count_colors (f_filter flt)
        | Count_basic_land_types flt -> Count_basic_land_types (f_filter flt)
        | Count_distinct_names flt -> Count_distinct_names (f_filter flt)
        | Count_graveyard flt -> Count_graveyard (f_filter flt)
        | Sum_power flt -> Sum_power (f_filter flt)
        | Greatest_power flt -> Greatest_power (f_filter flt)
        | Least_toughness flt -> Least_toughness (f_filter flt)
        | Total_mana_value flt -> Total_mana_value (f_filter flt)
        | Previous_matching flt -> Previous_matching (f_filter flt)
        | Half_rounded_up q1 -> Half_rounded_up (f_quantity q1)
        | Scale (n, q1) -> Scale (n, f_quantity q1)
        | Add (q1, q2) -> Add (f_quantity q1, f_quantity q2)
        | Max (q1, q2) -> Max (f_quantity q1, f_quantity q2)
        | ( Const _
          | X
          | Trigger_amount
          | Commander_casts
          | Creatures_died_this_turn
          | Smallest_hand_size
          | Controller_life
          | Controller_hand_size
          | Source_level
          | Visits_this_turn
          | Controller_library_size
          | Controller_graveyard_size
          | Source_counters _
          | Opponent_noncombat_damage_this_turn
          | Devotion _
          | Source_counter_total
          | Spells_cast_this_turn
          | Instants_sorceries_cast_this_turn
          | Life_gained_this_turn
          | Life_lost_this_turn _
          | Cards_drawn_this_turn _
          | Experience_counters
          | Rad_counters
          | Recipient_hand_size
          | Recipient_life_lost_this_turn
          | Half_recipient_life_rounded_up
          | Target_hand_size _
          | Previous_max_count
          | Previous_count
          | Previous_power
          | Previous_mana_value
          | Attacking_creature_count ) as leaf -> leaf
      in
      let rec f_stack_item (item : stack_item) : stack_item =
        let choice =
          match item.choice with
          | No_choice | Promised_gift _ -> item.choice
          | Additional_targets { rule; targets } ->
            Additional_targets { rule; targets = f_target_list targets }
        in
        let kind =
          match item.kind with
          | Spell ({ plan; _ } as sp) ->
            Spell { sp with plan = f_cast_plan plan }
          | Activated ({ source; paid; _ } as ac) ->
            Activated
              { ac with
                source = f_src source
              ; paid = Option.map paid ~f:(scrub_eval_result ~f)
              }
          | Triggered tr -> Triggered (f_trigger tr)
        in
        { item with
          source_card_id = f item.source_card_id
        ; target = f_target_opt item.target
        ; choice
        ; target_versions = List.map item.target_versions ~f:(fun (id, v) -> f id, v)
        ; kind
        }
      and f_trigger_subject = function
        | Event_permanent src -> Event_permanent (f_src src)
        | Event_cards srcs -> Event_cards (List.map srcs ~f:f_src)
        | Event_player s -> Event_player s
        | Event_stack_item sid -> Event_stack_item sid
        | Event_spell (item, kw) -> Event_spell (f_stack_item item, kw)
      and f_trigger (tr : pending_trigger) : pending_trigger =
        { tr with
          source = f_src tr.source
        ; subject = Option.map tr.subject ~f:f_trigger_subject
        }
      in
      let f_cast_frame (c : Stack_frame.cast) : Stack_frame.cast =
        { c with
          plan = f_cast_plan c.plan
        ; payment = f_payment_plan c.payment
        ; extra = f_extra_pay c.extra
        ; retrace_land = f_opt c.retrace_land
        ; discard = f_opt c.discard
        ; sacrifices = f_list c.sacrifices
        }
      in
      let f_act_frame (a : Stack_frame.activation) : Stack_frame.activation =
        { a with
          plan = f_act_plan a.plan
        ; payment = List.map a.payment ~f:f_pay_opt
        ; mana = f_payment_plan a.mana
        }
      in
      let f_copying (c : Stack_frame.copying) : Stack_frame.copying =
        { c with
          original = f_stack_item c.original
        ; chosen_rev = List.map c.chosen_rev ~f:f_target_opt
        }
      in
      let f_stack_choice (sc : Stack_frame.choice) : Stack_frame.choice =
        match sc with
        | Modes (item, modes, idxs) -> Modes (f_stack_item item, modes, idxs)
        | Independent_target (item, modes, first, cands) ->
          Independent_target
            (f_stack_item item, modes, f_target_opt first, f_target_list cands)
        | Mode_targets (sid, modes, rule, cands) ->
          Mode_targets (sid, modes, rule, f_target_list cands)
        | Gift (item, seats) -> Gift (f_stack_item item, seats)
        | Other_targets (item, rule, cands) ->
          Other_targets (f_stack_item item, rule, f_target_list cands)
        | All_targets (sid, rule, cands) -> All_targets (sid, rule, f_target_list cands)
        | Activation_target (plan, rule, ids) ->
          Activation_target (f_act_plan plan, rule, f_list ids)
        | Divide (item, rule, cands) ->
          Divide (f_stack_item item, rule, f_target_list cands)
        | Sacrifice_for_cost (plan, leave, ids) ->
          Sacrifice_for_cost (f_cast_plan plan, leave, f_list ids)
        | Pay_casualty (c, counts, ids) -> Pay_casualty (f_cast_frame c, counts, f_list ids)
        | Delve (c, ids) -> Delve (f_cast_frame c, f_list ids)
        | Improvise (c, ids) -> Improvise (f_cast_frame c, f_list ids)
        | Retrace (c, ids) -> Retrace (f_cast_frame c, f_list ids)
        | Life_or_discard (c, ids, pp) ->
          Life_or_discard (f_cast_frame c, f_list ids, Option.map pp ~f:f_payment_plan)
        | Copy_target (cp, opts) ->
          Copy_target (f_copying cp, List.map opts ~f:f_target_opt)
        | Order_copies (items, n) -> Order_copies (List.map items ~f:f_stack_item, n)
        | Cast_during_resolution plans ->
          Cast_during_resolution (List.map plans ~f:f_cast_plan)
        | Choose_copy_to_cast (plans, srcs) ->
          Choose_copy_to_cast (List.map plans ~f:f_cast_plan, List.map srcs ~f:f_src)
        | Pay_trigger_life (item, n, mode) ->
          Pay_trigger_life (f_stack_item item, n, mode)
      in
      let f_stack_step (st : Stack_frame.step) : Stack_frame.step =
        match st with
        | Pay_cast c -> Pay_cast (f_cast_frame c)
        | Commit_cast (c, ord) -> Commit_cast (f_cast_frame c, f_gy_orders ord)
        | Announce_cast c -> Announce_cast (f_cast_frame c)
        | Pay_activation (a, ord) -> Pay_activation (f_act_frame a, f_gy_orders ord)
        | Permanent_entered (s, id, plan) -> Permanent_entered (s, f id, f_cast_plan plan)
        | Copy_group (ph, items, n) -> Copy_group (ph, List.map items ~f:f_stack_item, n)
        | Offer_copies (s, srcs) -> Offer_copies (s, List.map srcs ~f:f_src)
        | Leave_stack (id, s_opt) -> Leave_stack (f id, s_opt)
      in
      let f_entrant (e : Zone_frame.entrant) : Zone_frame.entrant =
        { e with card = f e.card; attach_to = f_opt e.attach_to }
      in
      let f_entry (e : Zone_frame.entry) : Zone_frame.entry =
        { e with request = f_entrant e.request }
      in
      let f_batch (b : Zone_frame.batch) : Zone_frame.batch =
        { prepared_rev = List.map b.prepared_rev ~f:f_entry
        ; remaining = List.map b.remaining ~f:f_entrant
        }
      in
      let f_roll (r : Zone_frame.roll) : Zone_frame.roll =
        let purpose =
          match r.purpose with
          | Effect_result | Visit -> r.purpose
          | Entering (b, e, n) -> Entering (f_batch b, f_entry e, n)
        in
        { r with
          purpose
        ; rerolls = List.map r.rerolls ~f:(fun (id, c) -> f id, c)
        ; exchanges = f_list r.exchanges
        }
      in
      let f_entry_order (eo : Zone_frame.entry_order) : Zone_frame.entry_order =
        { eo with
          groups = List.map eo.groups ~f:(fun (s, es) -> s, List.map es ~f:f_entry)
        ; ordered_rev = List.map eo.ordered_rev ~f:f_entry
        }
      in
      let f_moves (m : Zone_frame.moves) : Zone_frame.moves =
        { m with cards = List.map m.cards ~f:(fun (id, z) -> f id, z) }
      in
      let f_sba (s : Zone_frame.sba) : Zone_frame.sba =
        { s with
          deaths = List.map s.deaths ~f:(fun (id, c) -> f id, c)
        ; sacrifices = f_list s.sacrifices
        ; leaving = f_list s.leaving
        ; detach = f_list s.detach
        ; counters = List.map s.counters ~f:(fun (id, n) -> f id, n)
        }
      in
      let f_sba_task = function
        | Zone_frame.Commander_return id -> Zone_frame.Commander_return (f id)
        | Legend (nm, ids) -> Legend (nm, f_list ids)
        | Order_graveyard ids -> Order_graveyard (f_list ids)
      in
      let f_sba_round (r : Zone_frame.sba_round) : Zone_frame.sba_round =
        { r with
          actions = f_sba r.actions
        ; returns = f_list r.returns
        ; losers = f_list r.losers
        ; orders = f_gy_orders r.orders
        ; pending = Map.map r.pending ~f:(fun (b, ts) -> b, List.map ts ~f:f_sba_task)
        }
      in
      let f_graveyards (g : Zone_frame.graveyards) : Zone_frame.graveyards =
        let action =
          match g.action with
          | Move m -> Zone_frame.Move (f_moves m)
          | Bury (bur, pairs) ->
            let bur =
              match bur with
              | To_graveyard | Sacrifice_cost | Sacrifice_effect -> bur
              | Destroy ds -> Destroy (List.map ds ~f:(fun (id, c) -> f id, c))
              | State_based (sba, ids) -> State_based (f_sba sba, f_list ids)
            in
            Bury (bur, List.map pairs ~f:(fun (id, z) -> f id, z))
          | Sacrifice_payment (Activation a) -> Sacrifice_payment (Activation (f_act_frame a))
          | Sacrifice_payment (Spell c) -> Sacrifice_payment (Spell (f_cast_frame c))
        in
        { g with
          action
        ; orders = f_gy_orders g.orders
        ; groups = List.map g.groups ~f:(fun (s, ids) -> s, f_list ids)
        }
      in
      let f_commanders (c : Zone_frame.commanders) : Zone_frame.commanders =
        { c with
          moves = f_moves c.moves
        ; selected = f_list c.selected
        ; candidates = List.map c.candidates ~f:(fun (id, z) -> f id, z)
        }
      in
      let f_transfers (tr : Zone_frame.transfers) : Zone_frame.transfers =
        { tr with
          selected = List.map tr.selected ~f:(fun (a, id, b) -> a, f id, b)
        ; remaining = List.map tr.remaining ~f:(fun (a, id) -> a, f id)
        }
      in
      let f_aura_returns (ar : Zone_frame.aura_returns) : Zone_frame.aura_returns =
        { ar with
          cards = f_list ar.cards
        ; auras = List.map ar.auras ~f:(fun (id, p) -> f id, p)
        ; attachments = f_map ar.attachments ~data_f:f
        }
      in
      let f_zone_choice (zc : Zone_frame.choice) : Zone_frame.choice =
        match zc with
        | Roll_order r -> Roll_order (f_roll r)
        | Ignore_roll r -> Ignore_roll (f_roll r)
        | Reroll (r, xs) ->
          Reroll (f_roll r, List.map xs ~f:(fun (id, pp) -> f id, f_payment_plan pp))
        | Exchange_roll (r, xs) ->
          Exchange_roll (f_roll r, List.map xs ~f:(fun (id, k) -> f id, k))
        | Opening_permanent ids -> Opening_permanent (f_list ids)
        | Entry_tap_order (b, e) -> Entry_tap_order (f_batch b, f_entry e)
        | Entry_controller (b, e, ss) -> Entry_controller (f_batch b, f_entrant e, ss)
        | Entry_mode (b, e, c, s) -> Entry_mode (f_batch b, f_entry e, c, s)
        | Entry_life (b, e, s, n) -> Entry_life (f_batch b, f_entry e, s, n)
        | Entry_reveal (b, e, types, ids) ->
          Entry_reveal (f_batch b, f_entry e, types, f_list ids)
        | Order_entries (eo, s, es) ->
          Order_entries (f_entry_order eo, s, List.map es ~f:f_entry)
        | Aura_attachment (ar, id, ids) ->
          Aura_attachment (f_aura_returns ar, f id, f_list ids)
        | Commander (cm, id, z, b) -> Commander (f_commanders cm, f id, z, b)
        | Graveyard (g, ids) -> Graveyard (f_graveyards g, f_list ids)
        | State_order (sr, ts) -> State_order (f_sba_round sr, List.map ts ~f:f_sba_task)
        | State_choice (sr, tk) -> State_choice (f_sba_round sr, f_sba_task tk)
        | Draw_replacement -> Draw_replacement
        | Transfer_damage (tr, id, ss) -> Transfer_damage (f_transfers tr, f id, ss)
        | Trigger_permanents (sid, rule, ids, b) ->
          Trigger_permanents (sid, rule, f_list ids, b)
        | Trigger_mode (tr, ms, ns) -> Trigger_mode (f_trigger tr, ms, ns)
        | Per_opponent (sid, a, ss, b) -> Per_opponent (sid, f_list a, ss, f_list b)
        | Trigger_order trs -> Trigger_order (List.map trs ~f:f_trigger)
      in
      let f_zone_step (zs : Zone_frame.step) : Zone_frame.step =
        match zs with
        | Opening_actions ss -> Opening_actions ss
        | Prepare_entries b -> Prepare_entries (f_batch b)
        | Return_auras ar -> Return_auras (f_aura_returns ar)
        | Draw_cards (s, n) -> Draw_cards (s, n)
        | Transfer tr -> Transfer (f_transfers tr)
        | Draw_step -> Draw_step
        | Land_played (s, id) -> Land_played (s, f id)
      in
      let f_eff_ctx (ctx : Effect_frame.context) : Effect_frame.context =
        { ctx with
          item = Option.map ctx.item ~f:f_stack_item
        ; event_subject = f_target_opt ctx.event_subject
        ; source_id = f ctx.source_id
        ; target = f_target_opt ctx.target
        }
      in
      let f_collection : 'a. 'a Effect_frame.collection -> task_f:('a -> 'a) -> 'a Effect_frame.collection =
        fun c ~task_f ->
          { c with
            task = task_f c.task
          ; picks = List.map c.picks ~f:(fun (s, ids) -> s, f_list ids)
          }
      in
      let f_sel (s : Effect_frame.selection) : Effect_frame.selection =
        { s with filter = f_filter s.filter }
      in
      let f_srch (s : Effect_frame.search) : Effect_frame.search =
        { s with filter = f_filter s.filter }
      in
      let f_eff_choice (ec : Effect_frame.choice) : Effect_frame.choice =
        match ec with
        | Replace_tokens (cr, idxs) ->
          Replace_tokens ({ cr with created = f_list cr.created }, idxs)
        | Acknowledge | Call_coin | May _ | Choose_branch _ | Modal _ | Choose_opponent _
        | Shuffle | Mana _ | Join_forces _ | Optional_draw _ -> ec
        | Acknowledge_top id -> Acknowledge_top (f id)
        | Take_revealed (s, a, b) -> Take_revealed (s, f_list a, f_list b)
        | Designate_bearer ids -> Designate_bearer (f_list ids)
        | Discard { filter; requested; candidates; chosen; rest } ->
          Discard
            { filter = f_filter filter
            ; requested
            ; candidates = f_list candidates
            ; chosen = List.map chosen ~f:(fun (s, n, ids) -> s, n, f_list ids)
            ; rest = List.map rest ~f:(fun (s, n, ids) -> s, n, f_list ids)
            }
        | Tuck id -> Tuck (f id)
        | Select_cards (coll, ids) ->
          Select_cards (f_collection coll ~task_f:f_sel, f_list ids)
        | Sacrifice (sac, ids) ->
          Sacrifice
            ( { sac with filter = f_filter sac.filter; victims = f_list sac.victims }
            , f_list ids )
        | Sacrifice_for_trigger (ids, lbl, ce) ->
          Sacrifice_for_trigger (f_list ids, lbl, ce)
        | Counter_unless_paid (item, pp) ->
          Counter_unless_paid (f_stack_item item, f_payment_plan pp)
        | Offer_search coll -> Offer_search (f_collection coll ~task_f:f_srch)
        | Search_cards (s, coll, ids) ->
          Search_cards (s, f_collection coll ~task_f:f_srch, f_list ids)
        | Choose_tap_state ids -> Choose_tap_state (f_list ids)
        | Attack_copy (ac, opts) ->
          Attack_copy
            ( { ac with
                assignments = List.map ac.assignments ~f:(fun (s, id_opt) -> s, f_opt id_opt)
              }
            , List.map opts ~f:f_opt )
        | Tap_cards (ta, ids) -> Tap_cards (ta, f_list ids)
        | Scry (b, a, r) -> Scry (b, f_list a, f_list r)
        | Order_kept (b, a, k, r) -> Order_kept (b, f_list a, f_list k, f_list r)
        | Take_cards (a, r, d) -> Take_cards (f_list a, f_list r, d)
        | Opposing_creature ids -> Opposing_creature (f_list ids)
        | Your_creature (id_opt, ids) -> Your_creature (f_opt id_opt, f_list ids)
        | Exile_or_fight ids -> Exile_or_fight (f_list ids)
        | Bottom_linked ids -> Bottom_linked (f_list ids)
        | Link_permanent lp ->
          Link_permanent
            { lp with
              candidates = f_list lp.candidates
            ; links = List.map lp.links ~f:f_src
            }
        | Order_bottom (a, r) -> Order_bottom (f_list a, f_list r)
        | Order_top (a, r, b) -> Order_top (f_list a, f_list r, b)
        | Top_permutation (os, r) -> Top_permutation (List.map os ~f:f_list, f_list r)
        | Pair ids -> Pair (f_list ids)
        | Redirect (sid, ts) -> Redirect (sid, f_target_list ts)
        | Equip_token (id, ids) -> Equip_token (f id, f_list ids)
        | Iteration_hand ids -> Iteration_hand (f_list ids)
        | Iteration_bottom ids -> Iteration_bottom (f_list ids)
        | Gifts_pick (s, a, b) -> Gifts_pick (s, f_list a, f_list b)
        | Gifts_split ids -> Gifts_split (f_list ids)
        | Keep_creature (kp, ids) ->
          Keep_creature
            ( { kp with
                choices = List.map kp.choices ~f:(fun (id, cs) -> f id, f_list cs)
              }
            , f_list ids )
        | Return_destroyed ids -> Return_destroyed (f_list ids)
      in
      let f_eff_step (es : Effect_frame.step) : Effect_frame.step =
        match es with
        | Next_chooser _ | Resolve_sequence _ | Queue_reflexive _ | Record_draws _
        | Remove_spell _ | Truce _ | Sweep _ | Draw_then_gain _ -> es
        | Bottom_random (s, ids) -> Bottom_random (s, f_list ids)
        | Report_return id -> Report_return (f id)
        | Return_at_end_step ids -> Return_at_end_step (f_list ids)
        | Refresh_card id -> Refresh_card (f id)
        | Record_cards ids -> Record_cards (f_list ids)
        | Bottom_exiled_randomly srcs -> Bottom_exiled_randomly (List.map srcs ~f:f_src)
        | Collect_players coll ->
          Collect_players
            (f_collection coll ~task_f:(function
               | Effect_frame.Select sel -> Effect_frame.Select (f_sel sel)
               | Search srch -> Search (f_srch srch)))
        | Shuffle_search (s, ids, pos) -> Shuffle_search (s, f_list ids, pos)
        | Grant_exile (ids, dur, b) -> Grant_exile (f_list ids, dur, b)
        | Bottom (a, b) -> Bottom (f_list a, f_list b)
        | Iteration ids -> Iteration (f_list ids)
        | Approach id_opt -> Approach (f_opt id_opt)
        | Warp id -> Warp (f id)
        | Return_after_sweep ids -> Return_after_sweep (f_list ids)
      in
      let f_combat_attacks (a : Combat_frame.attacks) : Combat_frame.attacks =
        { assignments =
            List.map a.assignments ~f:(fun x -> { x with attacker = f x.attacker })
        ; destinations =
            List.map a.destinations ~f:(fun (id, ds) ->
              f id, List.map ds ~f:(fun (lbl, w_opt, n) -> lbl, f_opt w_opt, n))
        ; taps = f_set a.taps
        ; walkers = f_map a.walkers ~data_f:f
        }
      in
      let f_packet (pk : Combat_frame.packet) : Combat_frame.packet =
        { pk with source_id = f pk.source_id; target = f_target pk.target }
      in
      let f_assignment (asgn : Combat_frame.assignment) : Combat_frame.assignment =
        { asgn with
          packets_rev = List.map asgn.packets_rev ~f:f_packet
        ; attacks = List.map asgn.attacks ~f:(fun x -> { x with attacker = f x.attacker })
        }
      in
      let f_division (d : Combat_frame.division) : Combat_frame.division =
        { d with
          assignment = f_assignment d.assignment
        ; attacker = f d.attacker
        ; destination = f_target_opt d.destination
        ; blockers = f_list d.blockers
        ; remaining = List.map d.remaining ~f:(fun (id, n) -> f id, n)
        }
      in
      let f_combat_choice (cc : Combat_frame.choice) : Combat_frame.choice =
        match cc with
        | Attack_destination (a, id, opts) ->
          Attack_destination
            ( f_combat_attacks a
            , f id
            , List.map opts ~f:(fun (w_opt, n, pp_opt) ->
                f_opt w_opt, n, Option.map pp_opt ~f:f_payment_plan) )
        | Damage_amount (lbl, pairs, alloc) ->
          let alloc =
            match alloc with
            | Combat_frame.Trample (d, a, b) -> Combat_frame.Trample (f_division d, a, b)
            | Blocker (d, a, id, b) -> Blocker (f_division d, a, f id, b)
          in
          Damage_amount (lbl, pairs, alloc)
        | Order_prevention (dmg, prevs) ->
          Order_prevention
            ({ dmg with unprevented = List.map dmg.unprevented ~f:f_packet }, prevs)
        | Prevent (dmg, p1, rest) ->
          Prevent
            ({ dmg with unprevented = List.map dmg.unprevented ~f:f_packet }, p1, rest)
        | Cleanup_discard ids -> Cleanup_discard (f_list ids)
      in
      let rec f_phase_return (Phase_in (id, ts, children)) =
        Phase_in (f id, ts, List.map children ~f:f_phase_return)
      in
      det.battlefield <- f_list det.battlefield;
      det.commanders_pending_cz_sba <- f_list det.commanders_pending_cz_sba;
      det.departed_tokens <- f_list det.departed_tokens;
      Array.iter det.players ~f:(fun p ->
        p.exile <- f_list p.exile;
        p.graveyard <- f_list p.graveyard;
        p.command_zone <- f_list p.command_zone;
        p.ring_bearer <- Option.map p.ring_bearer ~f:(fun (id, ts) -> f id, ts);
        p.phase_in_at_untap <- List.map p.phase_in_at_untap ~f:f_phase_return;
        p.phase_in_on_visit
        <- List.map p.phase_in_on_visit ~f:(fun (n, rs) -> n, List.map rs ~f:f_phase_return));
      scrubbed_exile_ids := f_set !scrubbed_exile_ids;
      det.public_id_aliases
      <- Map.map det.public_id_aliases ~f:(fun (phys_id, ts) -> f phys_id, ts);
      det.active_effects
      <- List.map det.active_effects ~f:(fun eff ->
           { eff with
             source_id = f_opt eff.source_id
           ; filter = f_filter eff.filter
           });
      det.phased_static_grants <- f_map det.phased_static_grants ~data_f:Fn.id;
      det.combat.attacks
      <- List.map det.combat.attacks ~f:(fun a -> { a with attacker = f a.attacker });
      det.combat.blocks
      <- List.map det.combat.blocks ~f:(fun (b : Action.Block_assignment.t) ->
           { Action.Block_assignment.blocker = f b.blocker; attacker = f b.attacker });
      det.combat.blocked_attackers <- f_set det.combat.blocked_attackers;
      det.combat.blocking_creatures <- f_set det.combat.blocking_creatures;
      det.combat.first_strikers <- f_set det.combat.first_strikers;
      det.combat.walker_targets
      <- f_map det.combat.walker_targets ~data_f:(function
           | Attacked id -> Attacked (f id)
           | Removed_from_combat -> Removed_from_combat);
      det.stack <- List.map det.stack ~f:f_stack_item;
      det.pending_triggers <- List.map det.pending_triggers ~f:f_trigger;
      det.delayed_triggers
      <- List.map det.delayed_triggers ~f:(fun d ->
           { d with trigger = f_trigger d.trigger });
      det.trigger_batches
      <- List.map det.trigger_batches ~f:(function
           | Order_triggers trs -> Order_triggers (List.map trs ~f:f_trigger)
           | Place_triggers trs -> Place_triggers (List.map trs ~f:f_trigger));
      det.play_permissions
      <- List.map det.play_permissions ~f:(fun perm ->
           let scope =
             match perm.scope with
             | One (id, ts) -> Play_permission.One (f id, ts)
             | Matching m ->
               Matching
                 { m with filter = f_filter m.filter; source = f_src m.source }
           in
           { perm with scope });
      det.pending_continuation
      <- Option.map det.pending_continuation ~f:(function
           | Await_choice { origin; decision } ->
             let origin =
               match origin with
               | Replacement (Entry id) -> Replacement (Entry (f id))
               | (Standalone | Rule_action | During_resolution | Replacement Damage) as o -> o
             in
             let decision =
               match decision with
               | Zone_choice zc -> Zone_choice (f_zone_choice zc)
               | Effect_choice (ctx, ec) -> Effect_choice (f_eff_ctx ctx, f_eff_choice ec)
               | Stack_choice sc -> Stack_choice (f_stack_choice sc)
               | Combat_choice cc -> Combat_choice (f_combat_choice cc)
             in
             Await_choice { origin; decision }
           | Choose_activation_payment { plan; candidates } ->
             Choose_activation_payment
               { plan = f_act_plan plan
               ; candidates = List.map candidates ~f:f_pay_opt
               }
           | Trigger_payment_prompt { item; payer; event_subject; mana; if_paid } ->
             Trigger_payment_prompt
               { item = f_stack_item item
               ; payer
               ; event_subject = f_target_opt event_subject
               ; mana
               ; if_paid
               }
           | Choose_x { action; x_options } ->
             let action =
               match action with
               | Cast (plan, cols) -> Cast (f_cast_plan plan, cols)
               | Activate (plan, cols) -> Activate (f_act_plan plan, cols)
             in
             Choose_x { action; x_options }
           | Choose_trigger_target { stack_id; candidates } ->
             Choose_trigger_target { stack_id; candidates = f_target_list candidates });
      det.pending_steps
      <- List.map det.pending_steps ~f:(function
           | Zone_step zs -> Zone_step (f_zone_step zs)
           | Effect_step (ctx, es) -> Effect_step (f_eff_ctx ctx, f_eff_step es)
           | Stack_step ss -> Stack_step (f_stack_step ss)
           | (Finish_cleanup | Finish_resolution _) as leaf -> leaf);
      det.resolving_stack_context
      <- Option.map det.resolving_stack_context ~f:(fun rc ->
           { rc with
             resolving = f_stack_item rc.resolving
           ; previous = Option.map rc.previous ~f:(scrub_eval_result ~f)
           });
      det.extra_combats <- List.map det.extra_combats ~f:(Option.map ~f:f_trigger);
      det.loop_history
      <- { positions =
             List.map det.loop_history.positions ~f:(fun (k, prog) ->
               let cmp_desc a b = Ids.Card_instance_id.compare b a in
               let permanents =
                 List.map k.permanents ~f:(fun (id, ev, tapped, c1, c2) ->
                   f id, ev, tapped, c1, c2)
                 |> List.sort ~compare:(fun (id1, _, _, _, _) (id2, _, _, _, _) ->
                   cmp_desc id1 id2)
               in
               let permanent_minima =
                 List.map prog.permanent_minima ~f:(fun (id, mins) -> f id, mins)
                 |> List.sort ~compare:(fun (id1, _) (id2, _) -> cmp_desc id1 id2)
               in
               ( { k with
                   source = f k.source
                 ; target = f_target_opt k.target
                 ; permanents
                 }
               , { prog with permanent_minima } ))
         ; closest =
             List.map det.loop_history.closest ~f:(fun ((id, cond), n) ->
               (f id, cond), n)
             |> List.sort ~compare:(fun ((id1, c1), _) ((id2, c2), _) ->
               match Ids.Card_instance_id.compare id1 id2 with
               | 0 -> Static_condition.compare c1 c2
               | cmp -> cmp)
         };
      det.source_history
      <- Map.map det.source_history ~f:(fun snap ->
           { snap with
             was_attached_to =
               Option.map snap.was_attached_to ~f:(fun (id, ts) -> f id, ts)
           ; was_paired_with =
               Option.map snap.was_paired_with ~f:(fun (id, ts) -> f id, ts)
           });
      det.pending_target_choices
      <- List.map det.pending_target_choices ~f:(fun (sid, s, lbl, ts) ->
           sid, s, lbl, f_target_list ts);
      det.temporary_reveals
      <- List.map det.temporary_reveals ~f:(fun (id, ts, vis) -> f id, ts, vis);
      det.pending_internal_choices
      <- List.map det.pending_internal_choices ~f:(function
           | Int_cast_spell plan -> Int_cast_spell (f_cast_plan plan)
           | Int_activate_ability plan -> Int_activate_ability (f_act_plan plan)
           | Int_play_land p -> Int_play_land { p with obj_id = f p.obj_id }
           | Int_exile_from_hand p -> Int_exile_from_hand { p with obj_id = f p.obj_id }
           | Int_pass -> Int_pass);
      (* @deterministic-order-ok: pure per-object reference update *)
      Hashtbl.iter det.objects ~f:(fun o ->
        o.attached_to <- f_opt o.attached_to;
        o.paired_with <- f_opt o.paired_with;
        o.exiled_by <- f_opt o.exiled_by);
      orig_hidden_cast_plan_ids := f_set !orig_hidden_cast_plan_ids)
  in
  let sorted_seats = List.sort det.seats ~compare:Seat.compare in
  List.iter sorted_seats ~f:(fun s ->
    let p = player det s in
    if not p.alive
    then (
      (* Scrub unrevealed cards of eliminated players in [Outside_game] so eliminated
         decks cannot leak printed identities (Review #10 pre-existing gap). *)
      let outside_targets =
        (* @deterministic-order-ok: sorted by Card_instance_id before mutation *)
        Hashtbl.fold det.objects ~init:[] ~f:(fun ~key:id ~data:o acc ->
          if Seat.equal o.owner s
             && Zone.equal o.zone Outside_game
             && (not o.is_commander)
             && not (Card.Visibility.is_visible_to o.visibility observer)
          then (id, Cr_object.is_attraction_card o) :: acc
          else acc)
        |> List.sort ~compare:(fun (a, _) (b, _) -> Ids.Card_instance_id.compare a b)
      in
      List.iter outside_targets ~f:(fun (id, is_attr) ->
        let oracle =
          if is_attr then neutral_attraction_oracle () else neutral_hidden_oracle
        in
        replace_with_oracle ~preserve_face_down:true id oracle))
    else (
      scrub_unrevealed_zone ~record_exile:true p.exile;
      scrub_unrevealed_zone ~record_exile:false p.wishboard;
      if Seat.equal s observer
      then (
        (* Observer knows their own attraction deck contents, only order is hidden. *)
        if not (List.is_empty p.attraction_deck)
        then p.attraction_deck <- canonical_shuffle p.attraction_deck;
        (* Preserve BOTH the explicitly known library top slot (e.g. Future Sight /
           temporary reveal, always at index 0) AND any cards actively pinned by
           [observer]'s own suspended library/move choice in their existing library order
           (Review #14 P1 #3). *)
        let top_opt = library_top det ~eval ~public_only:false observer in
        let known_top =
          match p.library, top_opt with
          | hd :: _, Some top when Ids.Card_instance_id.equal hd top.id -> [ hd ]
          | hd :: _, _ when is_temporarily_revealed hd -> [ hd ]
          | _, _ -> []
        in
        let known_top_set = Ids.Card_instance_id.Set.of_list known_top in
        let pinned_set =
          List.fold observer_pinned_lib_ids ~init:known_top_set ~f:Set.add
        in
        let pinned_after_top =
          List.filter p.library ~f:(fun id ->
            Set.mem pinned_set id && not (Set.mem known_top_set id))
        in
        let rest_ids =
          List.filter p.library ~f:(fun id -> not (Set.mem pinned_set id))
        in
        p.library <- known_top @ pinned_after_top @ canonical_shuffle rest_ids)
      else (
        (* Opponent attraction deck: scrub unrevealed identities to a canonical neutral
           Attraction so different opponent attraction decks with identical counts yield
           bit-identical determinizations while satisfying [Cr_object.is_attraction_card]. *)
        if not (List.is_empty p.attraction_deck)
        then (
          let sorted_attr_ids =
            List.sort p.attraction_deck ~compare:Ids.Card_instance_id.compare
          in
          let sorted_attr_ts =
            List.map sorted_attr_ids ~f:(fun id -> (obj_exn det id).timestamp)
            |> List.sort ~compare:Int.compare
          in
          List.iter2_exn sorted_attr_ids sorted_attr_ts ~f:(fun id ts ->
            let o = obj_exn det id in
            if not (Card.Visibility.is_visible_to o.visibility observer)
            then
              replace_with_oracle
                ~visibility:Hidden_from_all
                ~timestamp:ts
                id
                (neutral_attraction_oracle ()));
          p.attraction_deck <- canonical_shuffle sorted_attr_ids);
        (* Opponent hidden hand + library: canonicalize the COMBINED unknown ID pool and
           normalize hidden-zone timestamps before partitioning into hand and library.
           This erases private mulligan bottom choices and guarantees bit-identical IDs
           and snapshots whenever [Seat_view] matches. Preserve top-of-library cards
           revealed either by static effects (Future Sight) OR temporary reveal (Jadzi). *)
        let top_opt = library_top det ~eval ~public_only:true s in
        let known_top, rest_lib_ids =
          match p.library, top_opt, observer_pinned_opp_top_oracle with
          | hd :: tl, Some top, _ when Ids.Card_instance_id.equal hd top.id -> [ hd ], tl
          | hd :: tl, _, Some (ps, `Known_id cid)
            when Seat.equal ps s && Ids.Card_instance_id.equal hd cid -> [ hd ], tl
          | hd :: tl, _, _ when is_temporarily_revealed hd -> [ hd ], tl
          | xs, _, _ -> [], xs
        in
        let has_obs_pinned_hand =
          match observer_pinned_opp_hand_oracles with
          | Some (ps, _) when Seat.equal ps s -> true
          | _ -> false
        in
        (* During an observer-active filtered opponent search (e.g. Inevitable Betrayal),
           a hidden commander's Hand-vs-Library location is observable ONLY if the
           commander would match [search_filter] in the hypothetical searched zone
           ([Zone.Library]), so its presence/absence in the search prompt reveals its
           zone. Evaluate with [{ o with zone = Zone.Library }] so zone-sensitive filters
           ([In_zone Hand] / [In_zone Library]) never leak real hidden zones
           (Review #16 P1 #4, Review #17 P1 #3). *)
        let search_cmd_location_known (o : Cr_object.t) =
          match observer_pinned_opp_search with
          | Some (ps, search_ctx, search_filter, _) when Seat.equal ps s ->
            let source =
              match Option.bind search_ctx.item ~f:ability_source with
              | Some ability -> Some (filter_source det ability)
              | None -> find_obj det search_ctx.source_id
            in
            let fctx =
              filter_context
                det
                ~eval
                ~controller:search_ctx.controller
                ?source
                ?affected:search_ctx.affected_seat
                ?x:search_ctx.chosen_x
                ~trigger_amount:search_ctx.trigger_amount
            in
            let in_lib_obj = { o with zone = Zone.Library } in
            Eval_filter.matches
              fctx
              search_filter
              in_lib_obj
              (characteristics det in_lib_obj)
          | _ -> false
        in
        let is_location_known id =
          let o = obj_exn det id in
          (o.is_commander && (has_obs_pinned_hand || search_cmd_location_known o))
          || Card.Visibility.is_visible_to o.visibility observer
          || Set.mem entering_card_ids id
          || Set.mem announced_gy_order_ids id
        in
        let revealed_hand_ids, unrevealed_hand_ids =
          List.partition_tf p.hand ~f:is_location_known
        in
        let revealed_rest_lib_ids, unrevealed_lib_ids =
          List.partition_tf rest_lib_ids ~f:is_location_known
        in
        let hidden_cmd_hand, hidden_hand_ids =
          List.partition_tf unrevealed_hand_ids ~f:(fun id -> (obj_exn det id).is_commander)
        in
        let hidden_cmd_lib, hidden_lib_ids =
          List.partition_tf unrevealed_lib_ids ~f:(fun id -> (obj_exn det id).is_commander)
        in
        let hidden_cmd_ids =
          List.sort
            (hidden_cmd_hand @ hidden_cmd_lib)
            ~compare:Ids.Card_instance_id.compare
        in
        let hidden_hand_count = List.length hidden_hand_ids in
        let hidden_lib_count = List.length hidden_lib_ids in
        let total_hidden_hand_count = List.length unrevealed_hand_ids in
        let total_hidden_lib_count = List.length unrevealed_lib_ids in
        (* Include unrevealed face-down objects owned by [s] (on battlefield, stack, or
           face-down exile such as Foretell) in the canonical ID pool so swapping opening
           deck slots yields identical IDs across all zones (#09 / P1 #2, P2 #6). *)
        let unrevealed_fd_objs =
          let is_unrevealed_fd (o : Cr_object.t) =
            o.face_down
            && Seat.equal o.owner s
            && (not o.is_commander)
            && Option.is_some o.public_id
            && not (can_view_face_down o)
          in
          let on_bf =
            List.filter_map det.battlefield ~f:(fun id ->
              let o = obj_exn det id in
              Option.some_if (is_unrevealed_fd o) o)
          in
          let on_stack =
            List.filter_map (visible_stack det) ~f:(fun item ->
              match item.kind with
              | Spell { plan = { obj_id; _ }; origin = Cast_card } ->
                let o = obj_exn det obj_id in
                Option.some_if (is_unrevealed_fd o) o
              | Spell { origin = Cast_copy _ | Spell_copy; _ }
              | Triggered _
              | Activated _ -> None)
          in
          let in_exile =
            List.filter_map p.exile ~f:(fun id ->
              let o = obj_exn det id in
              Option.some_if (is_unrevealed_fd o) o)
          in
          (on_bf @ on_stack @ in_exile)
          |> List.stable_dedup ~compare:(fun a b -> Ids.Card_instance_id.compare a.id b.id)
          |> List.sort ~compare:(fun a b ->
               Ids.Card_instance_id.compare
                 (Option.value_exn a.public_id)
                 (Option.value_exn b.public_id))
        in
        let fd_old_ids = List.map unrevealed_fd_objs ~f:(fun o -> o.id) in
        let combined_pool =
          List.sort
            (fd_old_ids @ hidden_hand_ids @ hidden_lib_ids)
            ~compare:Ids.Card_instance_id.compare
        in
        let canon_fd_ids, all_hidden_ids =
          split_list combined_pool (List.length unrevealed_fd_objs)
        in
        if not (List.is_empty unrevealed_fd_objs)
        then (
          let saved_fd =
            List.map unrevealed_fd_objs ~f:(fun o -> o.id, { o with id = o.id })
          in
          let fd_template = snd (List.hd_exn saved_fd) in
          let remap =
            List.fold2_exn
              saved_fd
              canon_fd_ids
              ~init:Ids.Card_instance_id.Map.empty
              ~f:(fun acc (old_id, _) new_id ->
                if Ids.Card_instance_id.equal old_id new_id
                then acc
                else Map.set acc ~key:old_id ~data:new_id)
          in
          (* Move each face-down object to its canonical ID, and reset every [all_hidden_ids]
             slot to a fresh hidden-zone object before sample assignment so no battlefield
             fields (e.g. summoning_sick, timestamps) leak from a swapped deck slot. *)
          List.iter2_exn saved_fd canon_fd_ids ~f:(fun (_, saved_obj) new_id ->
            Hashtbl.set det.objects ~key:new_id ~data:{ saved_obj with id = new_id });
          List.iter all_hidden_ids ~f:(fun hid ->
            let base =
              { fd_template with
                id = hid
              ; owner = s
              ; is_commander = false
              ; is_token = false
              ; cast_from_hand = false
              }
            in
            Cr_object.reset_for_zone_change
              base
              ~new_zone:Library
              ~new_timestamp:(Ids.Card_instance_id.to_int hid);
            Hashtbl.set det.objects ~key:hid ~data:base);
          remap_det_ids remap);
        if not (List.is_empty hidden_cmd_ids)
        then (
          (* Tucked/hidden opponent commanders retain their true identity & [is_commander]
             flag, while being shuffled across the combined hidden [Hand ∪ Library] pool
             so their real hidden zone never leaks to [observer] (Review #15 pre-existing
             P1). *)
          let n_cmd = List.length hidden_cmd_ids in
          let req_lib = Int.max 0 (total_hidden_lib_count - n_cmd) in
          let rem_cmd = Int.max 0 (n_cmd - total_hidden_lib_count) in
          let req_hand = Int.max 0 (total_hidden_hand_count - rem_cmd) in
          let sampled_hand, sampled_lib =
            sample_opponent_cards
              ~seat:s
              ~unknown_hand_count:req_hand
              ~unknown_library_count:req_lib
              ~rng:(Splittable_random.split det_rng)
          in
          let pinned_top_ids, non_cmd_after_top =
            match observer_pinned_opp_top_oracle, known_top, all_hidden_ids with
            | Some (pinned_seat, `Oracle top_oracle), [], top_id :: rest_non_cmd
              when Seat.equal pinned_seat s ->
              replace_with_oracle
                ~zone:Library
                ~visibility:Hidden_from_all
                ~timestamp:(Ids.Card_instance_id.to_int top_id)
                top_id
                top_oracle;
              rebuilt_obs_top_id := Some top_id;
              [ top_id ], rest_non_cmd
            | _ -> [], all_hidden_ids
          in
          let pinned_search_ids, non_cmd_for_mix =
            match observer_pinned_opp_search with
            | Some (pinned_seat, _, _, pinned_oracles) when Seat.equal pinned_seat s ->
              let pinned_slots, rest_slots =
                split_list non_cmd_after_top (List.length pinned_oracles)
              in
              let rem_p = ref pinned_oracles in
              List.iter pinned_slots ~f:(fun id ->
                let oracle =
                  match !rem_p with
                  | o :: tl ->
                    rem_p := tl;
                    o
                  | [] -> neutral_hidden_oracle
                in
                replace_with_oracle
                  ~zone:Library
                  ~visibility:Hidden_from_all
                  ~timestamp:(Ids.Card_instance_id.to_int id)
                  id
                  oracle);
              pinned_slots, rest_slots
            | _ -> [], non_cmd_after_top
          in
          let all_samples = ref (sampled_hand @ sampled_lib) in
          List.iter non_cmd_for_mix ~f:(fun id ->
            let oracle =
              match !all_samples with
              | o :: rest ->
                all_samples := rest;
                o
              | [] -> neutral_hidden_oracle
            in
            replace_with_oracle
              ~zone:Library
              ~visibility:Hidden_from_all
              ~timestamp:(Ids.Card_instance_id.to_int id)
              id
              oracle);
          let mixed_pool = canonical_shuffle (hidden_cmd_ids @ non_cmd_for_mix) in
          let new_hand_ids, new_rest_lib_ids =
            split_list mixed_pool total_hidden_hand_count
          in
          let place_hidden ~zone ~visibility ids =
            List.iter ids ~f:(fun id ->
              let o = obj_exn det id in
              Cr_object.reset_for_zone_change
                o
                ~new_zone:zone
                ~new_timestamp:(Ids.Card_instance_id.to_int id);
              o.visibility <- visibility)
          in
          place_hidden ~zone:Hand ~visibility:(Only [ s ]) new_hand_ids;
          place_hidden ~zone:Library ~visibility:Hidden_from_all new_rest_lib_ids;
          (match observer_pinned_opp_search with
           | Some (pinned_seat, search_ctx, search_filter, _)
             when Seat.equal pinned_seat s ->
             let det_eval = evaluate_battlefield det in
             let source =
               match Option.bind search_ctx.item ~f:ability_source with
               | Some ability -> Some (filter_source det ability)
               | None -> find_obj det search_ctx.source_id
             in
             let fctx =
               filter_context
                 det
                 ~eval:det_eval
                 ~controller:search_ctx.controller
                 ?source
                 ?affected:search_ctx.affected_seat
                 ?x:search_ctx.chosen_x
                 ~trigger_amount:search_ctx.trigger_amount
             in
             List.iter new_rest_lib_ids ~f:(fun id ->
               sanitize_search_slot
                 ~fctx
                 ~search_filter
                 ~id
                 ~ts:(Ids.Card_instance_id.to_int id))
           | _ -> ());
          let new_lib_ids = pinned_search_ids @ new_rest_lib_ids in
          p.hand
          <- List.sort
               (revealed_hand_ids @ new_hand_ids)
               ~compare:Ids.Card_instance_id.compare;
          p.library
          <- known_top
             @ pinned_top_ids
             @ canonical_shuffle (revealed_rest_lib_ids @ new_lib_ids))
        else (
          let hidden_with_ts =
            List.map all_hidden_ids ~f:(fun id -> id, Ids.Card_instance_id.to_int id)
          in
          let canon_hand_with_ts, canon_lib_with_ts =
            split_list hidden_with_ts hidden_hand_count
          in
          let sampled_hand, sampled_lib =
            sample_opponent_cards
              ~seat:s
              ~unknown_hand_count:hidden_hand_count
              ~unknown_library_count:hidden_lib_count
              ~rng:(Splittable_random.split det_rng)
          in
          let assign_samples ~zone ~visibility id_ts_list samples =
            let rem = ref samples in
            List.iter id_ts_list ~f:(fun (id, ts) ->
              let oracle =
                match !rem with
                | o :: rest ->
                  rem := rest;
                  o
                | [] -> neutral_hidden_oracle
              in
              replace_with_oracle ~zone ~visibility ~timestamp:ts id oracle)
          in
          let hand_samples =
            match observer_pinned_opp_hand_oracles with
            | Some (pinned_seat, oracles) when Seat.equal pinned_seat s -> oracles
            | _ -> sampled_hand
          in
          assign_samples ~zone:Hand ~visibility:(Only [ s ]) canon_hand_with_ts hand_samples;
          let pinned_top_ids, rest_canon_lib_ids =
            match observer_pinned_opp_top_oracle, known_top, canon_lib_with_ts with
            | Some (pinned_seat, `Oracle top_oracle), [], (top_id, top_ts) :: rest_lib
              when Seat.equal pinned_seat s ->
              replace_with_oracle
                ~zone:Library
                ~visibility:Hidden_from_all
                ~timestamp:top_ts
                top_id
                top_oracle;
              assign_samples ~zone:Library ~visibility:Hidden_from_all rest_lib sampled_lib;
              rebuilt_obs_top_id := Some top_id;
              [ top_id ], List.map rest_lib ~f:fst
            | _ ->
              (match observer_pinned_opp_search with
               | Some (pinned_seat, search_ctx, search_filter, pinned_oracles)
                 when Seat.equal pinned_seat s ->
                 let pinned_slots, rest_slots =
                   split_list canon_lib_with_ts (List.length pinned_oracles)
                 in
                 assign_samples
                   ~zone:Library
                   ~visibility:Hidden_from_all
                   pinned_slots
                   pinned_oracles;
                 assign_samples
                   ~zone:Library
                   ~visibility:Hidden_from_all
                   rest_slots
                   sampled_lib;
                 (* Ensure non-pinned sampled library slots do not introduce phantom extra
                    matches beyond the observer's active search prompt (Review #10 P2 #1). *)
                 let det_eval = evaluate_battlefield det in
                 let source =
                   match Option.bind search_ctx.item ~f:ability_source with
                   | Some ability -> Some (filter_source det ability)
                   | None -> find_obj det search_ctx.source_id
                 in
                 let fctx =
                   filter_context
                     det
                     ~eval:det_eval
                     ~controller:search_ctx.controller
                     ?source
                     ?affected:search_ctx.affected_seat
                     ?x:search_ctx.chosen_x
                     ~trigger_amount:search_ctx.trigger_amount
                 in
                 List.iter rest_slots ~f:(fun (id, ts) ->
                   sanitize_search_slot ~fctx ~search_filter ~id ~ts);
                 [], List.map canon_lib_with_ts ~f:fst
               | _ ->
                 assign_samples
                   ~zone:Library
                   ~visibility:Hidden_from_all
                   canon_lib_with_ts
                   sampled_lib;
                 [], List.map canon_lib_with_ts ~f:fst)
          in
          let canon_hand_hidden = List.map canon_hand_with_ts ~f:fst in
          p.hand
          <- List.sort
               (revealed_hand_ids @ canon_hand_hidden)
               ~compare:Ids.Card_instance_id.compare;
          p.library
          <- known_top
             @ pinned_top_ids
             @ canonical_shuffle (revealed_rest_lib_ids @ rest_canon_lib_ids));
        (* Synchronize any active opening-hand stage references with the determinized hand
           so [invariant] holds and opponent simultaneous bottom picks cannot leak. *)
        Option.iter det.opening ~f:(fun op ->
          let sidx = Seat.to_int s in
          match op.stage.(sidx) with
          | Bottom { count; _ } -> op.stage.(sidx) <- Bottom { hand = p.hand; count }
          | Chosen ids ->
            op.stage.(sidx) <- Chosen (List.take p.hand (List.length ids))
          | Decide | Redraw | Kept -> ())));
  );
  (* Remove per-card play permissions (e.g. Foretell costs) attached to scrubbed unrevealed
     exiled cards so hidden cast costs cannot leak and foretold state stays consistent. *)
  if not (Set.is_empty !scrubbed_exile_ids)
  then
    det.play_permissions
    <- List.filter det.play_permissions ~f:(fun perm ->
         match perm.scope with
         | One (id, _) -> not (Set.mem !scrubbed_exile_ids id)
         | Matching _ -> true);
  (* Unconditionally canonicalize [det.loop_history] ordering (even when no ID remap was
     needed) so hidden deck-slot insertion order can never leak through [permanents],
     [permanent_minima], or [closest] (#09 / Review #6 P1 #5). *)
  let cmp_id_desc a b = Ids.Card_instance_id.compare b a in
  det.loop_history
  <- { positions =
         List.map det.loop_history.positions ~f:(fun (k, prog) ->
           let permanents =
             List.sort k.permanents ~compare:(fun (id1, _, _, _, _) (id2, _, _, _, _) ->
               cmp_id_desc id1 id2)
           in
           let permanent_minima =
             List.sort prog.permanent_minima ~compare:(fun (id1, _) (id2, _) ->
               cmp_id_desc id1 id2)
           in
           { k with permanents }, { prog with permanent_minima })
     ; closest =
         List.sort det.loop_history.closest ~compare:(fun ((id1, c1), _) ((id2, c2), _) ->
           match Ids.Card_instance_id.compare id1 id2 with
           | 0 -> Static_condition.compare c1 c2
           | cmp -> cmp)
     };
  (* Rebuild suspended continuations and prompts cleanly against the determinized zones
     for BOTH observer (updating hidden library tails so resolving Preordain never
     restores the unshuffled library!) and opponents (scrubbing secret card names and
     preserving exact Search_cards / Select_cards predicates and "Fail to find"). *)
  let card_option_label id =
    sprintf
      "%s (#%d)"
      (Cr_object.name (obj_exn det id))
      (Ids.Card_instance_id.to_int id)
  in
  let update_choose_options seat ~header ~min ~max options =
    let max_choices = Int.min max (List.length options) in
    let min_choices = Int.min min max_choices in
    det.pending_prompt
    <- Some (seat, Choose_options { header; min_choices; max_choices; options })
  in
  let matches_for_ctx (ctx : Effect_frame.context) =
    let det_eval = evaluate_battlefield det in
    let source =
      match Option.bind ctx.item ~f:ability_source with
      | Some ability -> Some (filter_source det ability)
      | None -> find_obj det ctx.source_id
    in
    let fctx =
      filter_context
        det
        ~eval:det_eval
        ~controller:ctx.controller
        ?source
        ?affected:ctx.affected_seat
        ?x:ctx.chosen_x
        ~trigger_amount:ctx.trigger_amount
    in
    fun filter id ->
      let obj = obj_exn det id in
      let ev =
        if Zone.equal obj.zone Graveyard
        then (
          match fctx.world.graveyard_entry obj.owner id with
          | Some (_, gy_ev) -> gy_ev
          | None -> characteristics det obj)
        else characteristics det obj
      in
      Eval_filter.matches fctx filter obj ev
  in
  let is_publicly_revealed_top seat id =
    match library_top det ~eval:(evaluate_battlefield det) ~public_only:true seat with
    | Some top -> Ids.Card_instance_id.equal top.id id
    | None -> false
  in
  let fallback_oracle_for_filter (flt : Object_filter.t) : Card.Oracle_card.t option =
    match flt with
    | Has_type Land -> Some fallback_land
    | Has_type Artifact ->
      Some
        { name = "Hidden Artifact"
        ; mana_cost = Card.Mana_cost.zero
        ; types = [ Artifact ]
        ; is_legendary = false
        ; color_identity = []
        ; oracle_text = ""
        ; power = None
        ; toughness = None
        ; keywords = []
        ; effect_spec = Card.Effect_spec.Vanilla_creature
        }
    | Has_type Creature ->
      Some
        { name = "Hidden Creature"
        ; mana_cost = Card.Mana_cost.zero
        ; types = [ Creature ]
        ; is_legendary = false
        ; color_identity = []
        ; oracle_text = ""
        ; power = Some 1
        ; toughness = Some 1
        ; keywords = []
        ; effect_spec = Card.Effect_spec.Vanilla_creature
        }
    | Has_type ty ->
      Some
        { name = "Hidden Card"
        ; mana_cost = Card.Mana_cost.zero
        ; types = [ ty ]
        ; is_legendary = false
        ; color_identity = []
        ; oracle_text = ""
        ; power = None
        ; toughness = None
        ; keywords = []
        ; effect_spec = Card.Effect_spec.Vanilla_creature
        }
    | _ -> None
  in
  let ensure_matching_in_hand seat ?exclude_id ?fallback_oracle ~min_needed ~matches () =
    if Seat.equal seat observer || min_needed <= 0
    then ()
    else (
      let p = player det seat in
      let not_excluded id =
        not (Option.exists exclude_id ~f:(Ids.Card_instance_id.equal id))
      in
      let rec repair remaining_attempts =
        if remaining_attempts <= 0
        then ()
        else (
          let matching_count =
            List.count p.hand ~f:(fun id -> not_excluded id && matches id)
          in
          if matching_count < min_needed
          then (
            let non_cmd_non_match_in_hand =
              List.find p.hand ~f:(fun id ->
                let o = obj_exn det id in
                not_excluded id
                && (not o.is_commander)
                && (not (matches id))
                && not (Card.Visibility.is_visible_to o.visibility observer))
            in
            let non_match_in_hand =
              match non_cmd_non_match_in_hand with
              | Some _ as hit -> hit
              | None ->
                List.find p.hand ~f:(fun id ->
                  not_excluded id
                  && (not (matches id))
                  && not (Card.Visibility.is_visible_to (obj_exn det id).visibility observer))
            in
            let match_in_lib =
              List.find p.library ~f:(fun id ->
                matches id
                && (not (is_publicly_revealed_top seat id))
                && not (Card.Visibility.is_visible_to (obj_exn det id).visibility observer))
            in
            match non_match_in_hand, match_in_lib with
            | Some hid, Some lid ->
              let h_obj = obj_exn det hid in
              let l_obj = obj_exn det lid in
              h_obj.zone <- Library;
              h_obj.visibility <- Hidden_from_all;
              l_obj.zone <- Hand;
              l_obj.visibility <- Only [ seat ];
              p.hand
              <- List.sort
                   (lid
                    :: List.filter p.hand ~f:(fun id ->
                         not (Ids.Card_instance_id.equal id hid)))
                   ~compare:Ids.Card_instance_id.compare;
              p.library
              <- List.map p.library ~f:(fun id ->
                   if Ids.Card_instance_id.equal id lid then hid else id);
              det.eval_cache <- None;
              repair (remaining_attempts - 1)
            | Some cmd_hid, None ->
              (* Never overwrite a commander's printed characteristics with a synthetic
                 fallback oracle (Review #16 P1 #2). If the hand only holds a commander
                 and no matching card exists in the library (e.g. Flame Jab Retrace with
                 1-card hand + tucked commander), swap the commander into the library for
                 a hidden non-commander card and stamp [fallback_oracle] onto that
                 non-commander card (Review #17 P1 #2). *)
              (match non_cmd_non_match_in_hand, fallback_oracle with
               | Some hid, Some oracle ->
                 let h_obj = obj_exn det hid in
                 Hashtbl.set
                   det.objects
                   ~key:hid
                   ~data:{ h_obj with printed = Printed_characteristics.of_oracle oracle };
                 det.eval_cache <- None;
                 repair (remaining_attempts - 1)
               | None, Some oracle ->
                 let lib_non_cmd =
                   List.find p.library ~f:(fun id ->
                     let o = obj_exn det id in
                     (not o.is_commander)
                     && (not (is_publicly_revealed_top seat id))
                     && not (Card.Visibility.is_visible_to o.visibility observer))
                 in
                 (match lib_non_cmd with
                  | Some lid ->
                    let h_obj = obj_exn det cmd_hid in
                    let l_obj = obj_exn det lid in
                    h_obj.zone <- Library;
                    h_obj.visibility <- Hidden_from_all;
                    l_obj.zone <- Hand;
                    l_obj.visibility <- Only [ seat ];
                    p.hand
                    <- List.sort
                         (lid
                          :: List.filter p.hand ~f:(fun id ->
                               not (Ids.Card_instance_id.equal id cmd_hid)))
                         ~compare:Ids.Card_instance_id.compare;
                    p.library
                    <- List.map p.library ~f:(fun id ->
                         if Ids.Card_instance_id.equal id lid then cmd_hid else id);
                    Hashtbl.set
                      det.objects
                      ~key:lid
                      ~data:
                        { l_obj with
                          printed = Printed_characteristics.of_oracle oracle
                        };
                    det.eval_cache <- None;
                    repair (remaining_attempts - 1)
                  | None -> ())
               | _ -> ())
            | None, _ -> ()))
      in
      repair min_needed)
  in
  let is_land_id id =
    Evaluated_characteristics.is_land (characteristics det (obj_exn det id))
  in
  let refresh_cast_frame (cast : Stack_frame.cast) : Stack_frame.cast =
    if Seat.equal cast.seat observer
    then cast
    else (
      det.eval_cache <- None;
      let p = player det cast.seat in
      let needs_retrace =
        Option.is_some cast.extra.retrace_lands || Option.is_some cast.retrace_land
      in
      if needs_retrace
      then
        ensure_matching_in_hand
          cast.seat
          ~exclude_id:cast.plan.obj_id
          ~fallback_oracle:fallback_land
          ~min_needed:1
          ~matches:is_land_id
          ();
      let in_hand_non_self id = not (Ids.Card_instance_id.equal id cast.plan.obj_id) in
      let new_lands =
        Option.map cast.extra.retrace_lands ~f:(fun _ ->
          List.filter p.hand ~f:(fun id -> in_hand_non_self id && is_land_id id))
      in
      let new_retrace_land =
        Option.bind cast.retrace_land ~f:(fun _ ->
          List.find p.hand ~f:(fun id -> in_hand_non_self id && is_land_id id))
      in
      let new_discardable =
        List.filter p.hand ~f:(fun id ->
          in_hand_non_self id
          && not (Option.exists new_retrace_land ~f:(Ids.Card_instance_id.equal id)))
      in
      (* Canonicalize private Life_or_discard choice (discard vs pay life) when already
         committed on a suspended frame (e.g. Sacrifice_payment graveyard order) so
         neither [cast.discard], [cast.additional_life], nor [cast.payment] leaks
         (Review #10 P1 #6). *)
      let new_discard, new_additional_life, new_payment =
        if Option.is_some cast.extra.life_or_discard
           && (Option.is_some cast.discard || cast.additional_life > 0)
        then (
          match List.hd new_discardable with
          | Some d ->
            let delve_exile = cast.payment.delve_exile in
            let solved =
              let cost = Cr_mana_cost.reduce_generic cast.cost (List.length delve_exile) in
              let extra_life =
                List.sum (module Int) cast.life_payments ~f:Fn.id
                + cast.extra.required_life
                + cast.x_life
              in
              Cr_engine_targeting.solve_spell_payment
                ~reserved:cast.sacrifices
                ~improvise:cast.payment.improvise_tap
                ~delve_options:[]
                det
                cast.seat
                (obj_exn det cast.plan.obj_id)
                ~face:cast.plan.face
                ~cost
                ~extra_life
                ~leave_open:cast.leave_open
              |> Option.map ~f:(fun plan -> { plan with delve_exile })
              |> Option.value ~default:cast.payment
            in
            Some d, 0, solved
          | None -> None, cast.additional_life, cast.payment)
        else
          ( Option.bind cast.discard ~f:(fun _ -> List.hd new_discardable)
          , cast.additional_life
          , cast.payment )
      in
      { cast with
        retrace_land = new_retrace_land
      ; discard = new_discard
      ; additional_life = new_additional_life
      ; payment = new_payment
      ; extra =
          { cast.extra with retrace_lands = new_lands; discardable = new_discardable }
      })
  in
  let rebuild_discard_participants ctx ~filter ~chosen ~rest =
    let matches_now = matches_for_ctx ctx filter in
    let new_chosen =
      List.map chosen ~f:(fun (s, n, old_picks) ->
        if Seat.equal s observer
        then s, n, old_picks
        else (
          let elig = List.filter (player det s).hand ~f:matches_now in
          s, n, List.take elig (Int.min n (List.length elig))))
    in
    let new_rest =
      List.map rest ~f:(fun (s, n, old_ids) ->
        if Seat.equal s observer
        then s, n, old_ids
        else (
          let elig = List.filter (player det s).hand ~f:matches_now in
          s, n, elig))
    in
    new_chosen, new_rest
  in
  let update_discard_previous ~chosen ~prompt_count ~rest =
    let counts =
      List.map chosen ~f:(fun (_, _, ids) -> List.length ids)
      @ Option.to_list prompt_count
      @ List.map rest ~f:(fun (_, n, ids) -> Int.min n (List.length ids))
    in
    let total = List.sum (module Int) counts ~f:Fn.id in
    let maximum = List.fold counts ~init:0 ~f:Int.max in
    det.resolving_stack_context
    <- Option.map det.resolving_stack_context ~f:(fun rc ->
         { rc with
           previous =
             Option.map rc.previous ~f:(fun prev -> { prev with count = total; maximum })
         })
  in
  let rebuild_select_picks ctx (coll : Effect_frame.selection Effect_frame.collection) =
    match coll.task.from_zone, coll.task.destination with
    | `Hand, (`Discard | `Library_top | `Library_bottom) ->
      (* Never inspect private [List.length old_picks] for non-observer seats (CR 101.4,
         e.g. Professor Onyx's ultimate, Brainstorm, Valakut Awakening): derive canonical
         count strictly from public [coll.task.min] (Review #10 P1 #5, Review #16 P1 #3). *)
      let new_picks =
        List.map coll.picks ~f:(fun (s, old_picks) ->
          if Seat.equal s observer
          then s, old_picks
          else (
            let need = coll.task.min in
            if need <= 0
            then s, []
            else (
              ensure_matching_in_hand
                s
                ?fallback_oracle:(fallback_oracle_for_filter coll.task.filter)
                ~min_needed:need
                ~matches:(matches_for_ctx ctx coll.task.filter)
                ();
              let elig =
                List.filter (player det s).hand ~f:(matches_for_ctx ctx coll.task.filter)
              in
              s, List.take elig need)))
      in
      let count =
        List.sum (module Int) new_picks ~f:(fun (_, ids) -> List.length ids)
      in
      { coll with picks = new_picks; count }
    | _ -> coll
  in
  (* Refresh suspended [Graveyard] and [Commander] ordering choices ([Sacrifice_payment],
     [Move] when unrevealed, [Bury] such as Mill, and [Commander] replacement) BEFORE
     updating [det.pending_steps] so paired [Record_cards] steps receive the exact
     canonical remapped IDs. Consume each per-(seat, zone) pool incrementally in O(N)
     (Review #11 P1 #4, Review #12 P1 #3, P1 #4, Review #13 P1 #3, P1 #4, P2 #1, P2 #3). *)
  let gy_move_id_map = ref Ids.Card_instance_id.Map.empty in
  let gy_move_new_ids = ref Ids.Card_instance_id.Set.empty in
  let remap_move_entries (move_entries : (Ids.Card_instance_id.t * Zone.t) list) =
    let public_moves_raw, hidden_moves =
      List.partition_map move_entries ~f:(fun (id, dest) ->
        match Map.find orig_gy_move_hidden id with
        | Some (owner, orig_zone) ->
          (* Unannounced opponent commander replacement to [Command] in an unrevealed
             [Move] batch cannot be distinguished by [observer] from the underlying
             [Library -> Hand] / [Hand -> Library] move; normalize [Command] back to the
             underlying destination so private answers never leak and non-commanders
             never target [Command] (Review #14 P1 #4). *)
          let canon_dest =
            if Zone.equal dest Command
            then if Zone.equal orig_zone Library then Zone.Hand else Zone.Library
            else dest
          in
          Second (id, canon_dest, owner, orig_zone)
        | None -> First (id, dest))
    in
    (* Canonically sort public move entries so pre-announcement library order (e.g. after
       Serum Visions + Folio graveyard announcement) never leaks (Review #14 P2 #7). *)
    let public_moves =
      List.sort public_moves_raw ~compare:(fun (id1, d1) (id2, d2) ->
        match Ids.Card_instance_id.compare id1 id2 with
        | 0 -> Zone.compare d1 d2
        | c -> c)
    in
    let public_set = List.map public_moves ~f:fst |> Ids.Card_instance_id.Set.of_list in
    let sorted_hidden =
      List.sort hidden_moves ~compare:(fun (_, d1, s1, z1) (_, d2, s2, z2) ->
        match Seat.compare s1 s2 with
        | 0 ->
          (match Zone.compare z1 z2 with
           | 0 -> Zone.compare d1 d2
           | c -> c)
        | c -> c)
    in
    let pools : ((Seat.t * Zone.t) * Ids.Card_instance_id.t list ref) list ref = ref [] in
    let pool_for owner orig_zone =
      match
        List.find !pools ~f:(fun ((s, z), _) ->
          Seat.equal s owner && Zone.equal z orig_zone)
      with
      | Some (_, r) -> r
      | None ->
        let p_owner = player det owner in
        let raw_pool =
          match orig_zone with
          | Library -> p_owner.library
          | Hand -> p_owner.hand
          | Battlefield
          | Graveyard
          | Exile
          | Stack
          | Command
          | Outside_game
          | Attraction_deck
          | Junkyard
          | Wishboard -> []
        in
        let r =
          ref (List.filter raw_pool ~f:(fun cid -> not (Set.mem public_set cid)))
        in
        pools := ((owner, orig_zone), r) :: !pools;
        r
    in
    let id_map, new_hidden_rev =
      List.fold
        sorted_hidden
        ~init:(Ids.Card_instance_id.Map.empty, [])
        ~f:(fun (acc_map, acc_moves) (old_id, dest, owner, orig_zone) ->
          let r = pool_for owner orig_zone in
          match !r with
          | new_id :: rest ->
            r := rest;
            Map.set acc_map ~key:old_id ~data:new_id, (new_id, dest) :: acc_moves
          | [] -> acc_map, (old_id, dest) :: acc_moves)
    in
    gy_move_id_map := id_map;
    let combined = public_moves @ List.rev new_hidden_rev in
    gy_move_new_ids := List.map combined ~f:fst |> Ids.Card_instance_id.Set.of_list;
    id_map, combined
  in
  let refresh_gy_move_batch
        ~(round : Zone_frame.graveyards)
        ~cards
        ~(move_entries : (Ids.Card_instance_id.t * Zone.t) list)
        ~wrap_action
    =
    let id_map, new_entries = remap_move_entries move_entries in
    let remap_gy_ids ids =
      let pub_ids, hid_ids =
        List.partition_tf ids ~f:(fun id -> not (Map.mem orig_gy_move_hidden id))
      in
      let remapped_hid =
        List.map hid_ids ~f:(fun id -> Map.find id_map id |> Option.value ~default:id)
        |> List.sort ~compare:Ids.Card_instance_id.compare
      in
      pub_ids @ remapped_hid
    in
    let new_cards = remap_gy_ids cards in
    let new_groups = List.map round.groups ~f:(fun (s, ids) -> s, remap_gy_ids ids) in
    let new_orders = List.map round.orders ~f:(fun (s, ids) -> s, remap_gy_ids ids) in
    ( { Zone_frame.action = wrap_action new_entries
      ; announced = round.announced
      ; orders = new_orders
      ; groups = new_groups
      }
    , new_cards )
  in
  let need_gy_batch_refresh =
    (not (Map.is_empty orig_gy_move_hidden)) || not (Set.is_empty announced_gy_order_ids)
  in
  det.pending_continuation
  <- Option.map det.pending_continuation ~f:(function
       | Await_choice
           { origin
           ; decision =
               Zone_choice
                 (Graveyard
                    (({ action = Sacrifice_payment (Spell cast); _ } as round), cards))
           } ->
         Await_choice
           { origin
           ; decision =
               Zone_choice
                 (Graveyard
                    ( { round with
                        action = Sacrifice_payment (Spell (refresh_cast_frame cast))
                      }
                    , cards ))
           }
       | Await_choice
           { origin
           ; decision =
               Zone_choice (Graveyard (({ action = Move moves; _ } as round), cards))
           }
         when need_gy_batch_refresh ->
         let new_round, new_cards =
           refresh_gy_move_batch
             ~round
             ~cards
             ~move_entries:moves.cards
             ~wrap_action:(fun cards -> Move { moves with cards })
         in
         Await_choice
           { origin; decision = Zone_choice (Graveyard (new_round, new_cards)) }
       | Await_choice
           { origin
           ; decision =
               Zone_choice
                 (Graveyard (({ action = Bury (bury_act, bury_cards); _ } as round), cards))
           }
         when need_gy_batch_refresh ->
         let new_round, new_cards =
           refresh_gy_move_batch
             ~round
             ~cards
             ~move_entries:bury_cards
             ~wrap_action:(fun cards -> Bury (bury_act, cards))
         in
         Await_choice
           { origin; decision = Zone_choice (Graveyard (new_round, new_cards)) }
       | Await_choice
           { origin
           ; decision = Zone_choice (Commander (round, cid, dest_zone, hidden))
           }
         when not (Map.is_empty orig_gy_move_hidden) ->
         (* If this Commander move came from a deferred Hand -> Library_top/Library_bottom
            [Collect_players (Select ...)] (e.g. Brainstorm, Valakut Awakening), derive
            [new_cards] from the exact canonical [rebuild_select_picks] selection so move
            batch and deferred collection share one consistent count and IDs
            (Review #16 P1 #3). *)
         let new_cards =
           match det.pending_steps with
           | Effect_step
               ( ctx
               , Collect_players
                   ({ task =
                        Select
                          ({ from_zone = `Hand
                           ; destination = (`Library_top | `Library_bottom) as dest_kind
                           ; _
                           } as task)
                    ; picks = (mover_seat, _) :: _
                    ; _
                    } as coll) )
             :: _
             when not (Seat.equal mover_seat observer) ->
             let rebuilt = rebuild_select_picks ctx { coll with task } in
             let chosen =
               List.Assoc.find rebuilt.picks mover_seat ~equal:Seat.equal
               |> Option.value ~default:[]
             in
             let ordered =
               match dest_kind with
               | `Library_top -> List.rev chosen
               | `Library_bottom -> chosen
             in
             gy_move_new_ids := Ids.Card_instance_id.Set.of_list ordered;
             List.map ordered ~f:(fun id -> id, Zone.Library)
           | _ ->
             let _id_map, cards = remap_move_entries round.moves.cards in
             cards
         in
         (* When the commander choice is unannounced ([hidden = true]) for a non-observer,
            also clear [round.selected] so private earlier partner-commander answers do
            not leak into opponent samples (Review #15 P1 #3). *)
         let clear_selected =
           hidden
           &&
           match det.pending_prompt with
           | Some (prompt_seat, _) -> not (Seat.equal prompt_seat observer)
           | None -> true
         in
         Await_choice
           { origin
           ; decision =
               Zone_choice
                 (Commander
                    ( { round with
                        moves = { round.moves with cards = new_cards }
                      ; selected = (if clear_selected then [] else round.selected)
                      }
                    , cid
                    , dest_zone
                    , hidden ))
           }
       | other -> other);
  (* Always rebuild opponent-facing [Zone_choice (Graveyard ...)] AND mixed-SBA
     [Zone_choice (State_choice (_, Order_graveyard ...))] prompt labels from the
     scrubbed/remapped determinized objects, including battlefield-only burial batches
     containing face-down permanents (Review #14 P1 #5, Review #15 P1 #4). *)
  (match det.pending_prompt, det.pending_continuation with
   | ( Some (prompt_seat, Choose_options { header; _ })
     , Some
         (Await_choice
            { decision =
                Zone_choice
                  (Graveyard (_, cards) | State_choice (_, Order_graveyard cards))
            ; _
            }) )
     when not (Seat.equal prompt_seat observer) ->
     let opts =
       List.map (List.rev cards) ~f:(fun id ->
         sprintf
           "%s (#%d)"
           (Cr_object.physical_name (obj_exn det id))
           (Ids.Card_instance_id.to_int id))
     in
     let n_cards = List.length cards in
     update_choose_options prompt_seat ~header ~min:n_cards ~max:n_cards opts
   | _ -> ());
  (* Refresh deferred cast frames, simultaneous hand-discard collections, and paired
     move/search/bottom steps stored in [det.pending_steps] (#09 / Review #8 P1 #4, P1 #5,
     Review #9 P1 #2, Review #12 P1 #3, Review #14 P2 #7, Review #15 P1 #2). *)
  let obs_pending_move_ids =
    match det.pending_continuation with
    | Some (Await_choice { decision = Zone_choice (Commander (round, _, _, _)); _ }) ->
      List.map round.moves.cards ~f:fst |> Ids.Card_instance_id.Set.of_list
    | Some
        (Await_choice
           { decision = Zone_choice (Graveyard ({ action = Move moves; _ }, _)); _ }) ->
      List.map moves.cards ~f:fst |> Ids.Card_instance_id.Set.of_list
    | _ -> Ids.Card_instance_id.Set.empty
  in
  let remap_step_ids ids =
    let pub_ids, hid_ids =
      List.partition_tf ids ~f:(fun id -> not (Map.mem orig_gy_move_hidden id))
    in
    let pub_sorted = List.sort pub_ids ~compare:Ids.Card_instance_id.compare in
    let remapped_hid =
      List.map hid_ids ~f:(fun id ->
        Map.find !gy_move_id_map id |> Option.value ~default:id)
      |> List.sort ~compare:Ids.Card_instance_id.compare
    in
    pub_sorted @ remapped_hid
  in
  det.pending_steps
  <- List.map det.pending_steps ~f:(function
       | Stack_step (Pay_cast c) -> Stack_step (Pay_cast (refresh_cast_frame c))
       | Stack_step (Commit_cast (c, ord)) ->
         Stack_step (Commit_cast (refresh_cast_frame c, ord))
       | Stack_step (Announce_cast c) -> Stack_step (Announce_cast (refresh_cast_frame c))
       | Effect_step (ctx, Collect_players ({ task = Select task; _ } as coll)) ->
         let coll' = rebuild_select_picks ctx { coll with task } in
         Effect_step (ctx, Collect_players { coll' with task = Select task })
       | Effect_step (ctx, Record_cards rec_ids)
         when (not (Map.is_empty !gy_move_id_map))
              || not (Set.is_empty announced_gy_order_ids) ->
         Effect_step (ctx, Record_cards (remap_step_ids rec_ids))
       | Effect_step (ctx, Bottom (left, _)) ->
         if Seat.equal ctx.controller observer
         then (
           let excl = List.fold left ~init:obs_pending_move_ids ~f:Set.add in
           let new_rest =
             List.filter (player det observer).library ~f:(fun id -> not (Set.mem excl id))
           in
           Effect_step (ctx, Bottom (left, new_rest)))
         else (
           let rem_lib =
             List.filter (player det ctx.controller).library ~f:(fun id ->
               not (Set.mem !gy_move_new_ids id))
           in
           let new_left, new_rest = split_list rem_lib (List.length left) in
           Effect_step (ctx, Bottom (new_left, new_rest)))
       | Effect_step (ctx, Iteration rest) when not (Seat.equal ctx.controller observer) ->
         let rem_lib =
           List.filter (player det ctx.controller).library ~f:(fun id ->
             not (Set.mem !gy_move_new_ids id))
         in
         Effect_step (ctx, Iteration (List.take rem_lib (List.length rest)))
       | Effect_step (ctx, Shuffle_search (seat, picks, placement))
         when not (Seat.equal seat observer) ->
         let new_picks =
           match placement with
           | `None -> []
           | `Top | `Bottom ->
             if Map.is_empty !gy_move_id_map then picks else remap_step_ids picks
         in
         Effect_step (ctx, Shuffle_search (seat, new_picks, placement))
       | Effect_step (ctx, Bottom_random (seat, ids))
         when (not (Seat.equal seat observer)) && not (Map.is_empty !gy_move_id_map) ->
         Effect_step (ctx, Bottom_random (seat, remap_step_ids ids))
       | Effect_step (ctx, Grant_exile (top, dur, free_cast))
         when (not (Seat.equal ctx.controller observer))
              && not (Map.is_empty !gy_move_id_map) ->
         Effect_step (ctx, Grant_exile (remap_step_ids top, dur, free_cast))
       | other -> other);
  (match det.opening, det.pending_prompt with
   | Some op, _ -> det.pending_prompt <- first_opening_prompt det op
   | None, Some (prompt_seat, _prompt) when Seat.equal prompt_seat observer ->
     (* Observer's own suspended library choices keep their visible top cards intact, but
        MUST update stored hidden library tails to the newly shuffled [p.library] tail,
        and multiplayer simultaneous discards MUST update other seats' sampled hands! *)
     let p_obs = player det observer in
     let tail_excluding ids =
       let s = Ids.Card_instance_id.Set.of_list ids in
       List.filter p_obs.library ~f:(fun id -> not (Set.mem s id))
     in
     (match det.pending_continuation with
      | Some (Await_choice { origin; decision = Effect_choice (ctx, eff) }) ->
        let updated : Effect_frame.choice option =
          match eff with
          | Scry (surveil, top, _) -> Some (Scry (surveil, top, tail_excluding top))
          | Order_kept (surveil, picks, keep, _) ->
            Some (Order_kept (surveil, picks, keep, tail_excluding (picks @ keep)))
          | Take_cards (top, _, dest) ->
            Some (Take_cards (top, tail_excluding top, dest))
          | Order_top (top, _, may_shuffle) ->
            Some (Order_top (top, tail_excluding top, may_shuffle))
          | Order_bottom (top, _) -> Some (Order_bottom (top, tail_excluding top))
          | Top_permutation (orders, _) ->
            let top = List.hd orders |> Option.value ~default:[] in
            Some (Top_permutation (orders, tail_excluding top))
          | Discard { filter; requested; candidates; chosen; rest } ->
            let new_chosen, new_rest =
              rebuild_discard_participants ctx ~filter ~chosen ~rest
            in
            update_discard_previous
              ~chosen:new_chosen
              ~prompt_count:(Some (Int.min requested (List.length candidates)))
              ~rest:new_rest;
            Some
              (Discard
                 { filter
                 ; requested
                 ; candidates
                 ; chosen = new_chosen
                 ; rest = new_rest
                 })
          | Select_cards (coll, cands) ->
            let coll' = rebuild_select_picks ctx coll in
            Some (Select_cards (coll', cands))
          | Acknowledge_top id ->
            (match !rebuilt_obs_top_id with
             | Some new_id -> Some (Acknowledge_top new_id)
             | None -> Some (Acknowledge_top id))
          | Search_cards (searched_seat, coll, _cands)
            when not (Seat.equal searched_seat observer) ->
            let { Effect_frame.filter; count; to_zone; _ } = coll.task in
            let matches_card = matches_for_ctx ctx in
            let matching_ids =
              List.filter (player det searched_seat).library ~f:(fun id ->
                matches_card filter id
                && (not (Zone.equal to_zone Battlefield) || matches_card Permanent id))
              |> List.sort ~compare:Ids.Card_instance_id.compare
            in
            let new_cands =
              match orig_search_oracle_order with
              | Some target_oracles ->
                let remaining = ref matching_ids in
                let take_matching target =
                  let rec loop prev = function
                    | [] -> None
                    | id :: rest ->
                      if Card.Oracle_card.equal
                           (Cr_object.For_view.oracle (obj_exn det id))
                           target
                      then (
                        remaining := List.rev_append prev rest;
                        Some id)
                      else loop (id :: prev) rest
                  in
                  loop [] !remaining
                in
                let ordered = List.filter_map target_oracles ~f:take_matching in
                let extras = List.sort !remaining ~compare:compare_by_oracle_and_id in
                ordered @ extras
              | None -> List.sort matching_ids ~compare:compare_by_oracle_and_id
            in
            let land_search =
              match filter with
              | Has_type Land -> true
              | And fs -> List.mem fs (Has_type Land) ~equal:Object_filter.equal
              | _ -> false
            in
            let header =
              match _prompt with
              | Choose_options { header; _ } -> header
              | _ -> ""
            in
            if count = 1 && (land_search || Zone.equal to_zone Battlefield)
            then (
              let base_opts =
                List.map new_cands ~f:(fun id -> Cr_object.physical_name (obj_exn det id))
              in
              let opts =
                if Object_filter.equal filter Any
                then base_opts
                else base_opts @ [ "Fail to find" ]
              in
              update_choose_options observer ~header ~min:1 ~max:1 opts)
            else (
              let min_s = if Object_filter.equal filter Any then count else 0 in
              let opts = List.map new_cands ~f:card_option_label in
              let opts =
                if List.is_empty opts && not (Object_filter.equal filter Any)
                then [ "Fail to find" ]
                else opts
              in
              update_choose_options observer ~header ~min:min_s ~max:count opts);
            Some (Search_cards (searched_seat, coll, new_cands))
          | _ -> None
        in
        Option.iter updated ~f:(fun eff' ->
          det.pending_continuation
          <- Some (Await_choice { origin; decision = Effect_choice (ctx, eff') }))
      | _ -> ())
   | None, Some (prompt_seat, prompt) when not (Seat.equal prompt_seat observer) ->
     (match det.pending_continuation with
      | None ->
        det.pending_prompt <- None;
        det.pending_internal_choices <- [];
        det.prompt_reported <- false
      | Some (Await_choice { origin; decision }) ->
        let header, min_c, max_c =
          match prompt with
          | Choose_options { header; min_choices; max_choices; _ } ->
            header, min_choices, max_choices
          | _ -> "", 0, 0
        in
        let p_prompt = player det prompt_seat in
        (match decision with
         | Effect_choice (ctx, Scry (surveil, top, _rest)) ->
           let new_top, new_rest = split_list p_prompt.library (List.length top) in
           det.pending_continuation
           <- Some
                (Await_choice
                   { origin
                   ; decision = Effect_choice (ctx, Scry (surveil, new_top, new_rest))
                   });
           update_choose_options
             prompt_seat
             ~header
             ~min:min_c
             ~max:max_c
             (List.map new_top ~f:card_option_label)
         | Effect_choice (ctx, Order_kept (surveil, picks, keep, _rest)) ->
           (* Erase private scry bottom/keep split count: offer all [n_picks + n_keep]
              sampled top cards to order so paired worlds agree identically. *)
           let total = List.length picks + List.length keep in
           let new_keep, new_rest = split_list p_prompt.library total in
           det.pending_continuation
           <- Some
                (Await_choice
                   { origin
                   ; decision = Effect_choice (ctx, Order_kept (surveil, [], new_keep, new_rest))
                   });
           update_choose_options
             prompt_seat
             ~header
             ~min:total
             ~max:total
             (List.map new_keep ~f:card_option_label)
         | Effect_choice (ctx, Iteration_hand top) ->
           let new_top = List.take p_prompt.library (List.length top) in
           det.pending_continuation
           <- Some
                (Await_choice
                   { origin; decision = Effect_choice (ctx, Iteration_hand new_top) });
           update_choose_options
             prompt_seat
             ~header
             ~min:min_c
             ~max:max_c
             (List.map new_top ~f:card_option_label)
         | Effect_choice (ctx, Iteration_bottom rest) ->
           let new_rest = List.take p_prompt.library (List.length rest) in
           det.pending_continuation
           <- Some
                (Await_choice
                   { origin; decision = Effect_choice (ctx, Iteration_bottom new_rest) });
           update_choose_options
             prompt_seat
             ~header
             ~min:min_c
             ~max:max_c
             (List.map new_rest ~f:card_option_label)
         | Effect_choice (ctx, Take_cards (top, _rest, dest)) ->
           let new_top, new_rest = split_list p_prompt.library (List.length top) in
           det.pending_continuation
           <- Some
                (Await_choice
                   { origin
                   ; decision = Effect_choice (ctx, Take_cards (new_top, new_rest, dest))
                   });
           let opts =
             if min_c = 1 && max_c = 1
             then
               List.map new_top ~f:(fun id -> Cr_object.physical_name (obj_exn det id))
             else List.map new_top ~f:card_option_label
           in
           update_choose_options prompt_seat ~header ~min:min_c ~max:max_c opts
         | Effect_choice (ctx, Order_top (top, _rest, may_shuffle)) ->
           let new_top, new_rest = split_list p_prompt.library (List.length top) in
           det.pending_continuation
           <- Some
                (Await_choice
                   { origin
                   ; decision =
                       Effect_choice (ctx, Order_top (new_top, new_rest, may_shuffle))
                   });
           update_choose_options
             prompt_seat
             ~header
             ~min:min_c
             ~max:max_c
             (List.map new_top ~f:card_option_label)
         | Effect_choice (ctx, Order_bottom (top, _rest)) ->
           let new_top, new_rest = split_list p_prompt.library (List.length top) in
           det.pending_continuation
           <- Some
                (Await_choice
                   { origin
                   ; decision = Effect_choice (ctx, Order_bottom (new_top, new_rest))
                   });
           update_choose_options
             prompt_seat
             ~header
             ~min:min_c
             ~max:max_c
             (List.map new_top ~f:card_option_label)
         | Effect_choice (ctx, Top_permutation (orders, _rest)) ->
           let count =
             List.hd orders |> Option.value_map ~default:0 ~f:List.length
           in
           let new_top, new_rest = split_list p_prompt.library count in
           let new_orders =
             match new_top with
             | [ a; b; c ] ->
               [ [ a; b; c ]; [ a; c; b ]; [ b; a; c ]; [ b; c; a ]; [ c; a; b ]; [ c; b; a ] ]
             | [ a; b ] -> [ [ a; b ]; [ b; a ] ]
             | [ a ] -> [ [ a ] ]
             | _ -> []
           in
           det.pending_continuation
           <- Some
                (Await_choice
                   { origin
                   ; decision = Effect_choice (ctx, Top_permutation (new_orders, new_rest))
                   });
           let opts =
             List.map new_orders ~f:(fun ids ->
               List.map ids ~f:(fun id -> Cr_object.physical_name (obj_exn det id))
               |> String.concat ~sep:" → ")
           in
           update_choose_options prompt_seat ~header ~min:min_c ~max:max_c opts
         | Combat_choice (Cleanup_discard _cards) ->
           let new_hand = p_prompt.hand in
           det.pending_continuation
           <- Some (Await_choice { origin; decision = Combat_choice (Cleanup_discard new_hand) });
           update_choose_options
             prompt_seat
             ~header
             ~min:min_c
             ~max:max_c
             (List.map new_hand ~f:card_option_label)
         | Effect_choice (_, Acknowledge) ->
           update_choose_options prompt_seat ~header ~min:1 ~max:1 [ "Done" ]
         | Effect_choice (ctx, Acknowledge_top id) ->
           let owner = (obj_exn det id).owner in
           let new_id = List.hd (player det owner).library |> Option.value ~default:id in
           det.pending_continuation
           <- Some (Await_choice { origin; decision = Effect_choice (ctx, Acknowledge_top new_id) });
           update_choose_options
             prompt_seat
             ~header
             ~min:1
             ~max:1
             [ Cr_object.physical_name (obj_exn det new_id) ]
         | Effect_choice (ctx, Discard { filter; requested; candidates = _; chosen; rest }) ->
           let matches_initial = matches_for_ctx ctx filter in
           let initial_cands = List.filter p_prompt.hand ~f:matches_initial in
           if List.is_empty initial_cands && requested > 0
           then
             ensure_matching_in_hand
               prompt_seat
               ?fallback_oracle:(fallback_oracle_for_filter filter)
               ~min_needed:1
               ~matches:matches_initial
               ();
           let new_chosen, new_rest =
             rebuild_discard_participants ctx ~filter ~chosen ~rest
           in
           let new_cands =
             List.filter p_prompt.hand ~f:(matches_for_ctx ctx filter)
           in
           let new_count = Int.min requested (List.length new_cands) in
           let new_header =
             if new_count = 1
             then "Choose a card to discard"
             else sprintf "Discard %d cards in graveyard order, top first" new_count
           in
           update_discard_previous
             ~chosen:new_chosen
             ~prompt_count:(Some new_count)
             ~rest:new_rest;
           det.pending_continuation
           <- Some
                (Await_choice
                   { origin
                   ; decision =
                       Effect_choice
                         ( ctx
                         , Discard
                             { filter
                             ; requested
                             ; candidates = new_cands
                             ; chosen = new_chosen
                             ; rest = new_rest
                             } )
                   });
           update_choose_options
             prompt_seat
             ~header:new_header
             ~min:new_count
             ~max:new_count
             (List.map new_cands ~f:card_option_label)
         | Effect_choice (ctx, Select_cards (coll, cands)) ->
           let coll = rebuild_select_picks ctx coll in
           (match coll.task.from_zone, coll.task.decline with
            | (`Hand | `Hand_or_graveyard), None when coll.task.min > 0 ->
              let gy_matches =
                match coll.task.from_zone with
                | `Hand_or_graveyard ->
                  List.count p_prompt.graveyard ~f:(matches_for_ctx ctx coll.task.filter)
                | `Hand | `Battlefield | `Wishboard -> 0
              in
              let need_in_hand = Int.max 0 (coll.task.min - gy_matches) in
              ensure_matching_in_hand
                prompt_seat
                ?fallback_oracle:(fallback_oracle_for_filter coll.task.filter)
                ~min_needed:need_in_hand
                ~matches:(matches_for_ctx ctx coll.task.filter)
                ()
            | _ -> ());
           let matches_card = matches_for_ctx ctx in
           let new_cands =
             match coll.task.from_zone with
             | `Hand -> List.filter p_prompt.hand ~f:(matches_card coll.task.filter)
             | `Hand_or_graveyard ->
               List.filter
                 (p_prompt.hand @ p_prompt.graveyard)
                 ~f:(matches_card coll.task.filter)
             | `Wishboard ->
               List.filter p_prompt.wishboard ~f:(matches_card coll.task.filter)
             | `Battlefield -> cands
           in
           det.pending_continuation
           <- Some
                (Await_choice
                   { origin; decision = Effect_choice (ctx, Select_cards (coll, new_cands)) });
           (match coll.task.decline with
            | Some label ->
              let opts =
                List.map new_cands ~f:(fun id ->
                  let obj = obj_exn det id in
                  match coll.task.from_zone with
                  | `Hand | `Wishboard -> Cr_object.physical_name obj
                  | `Battlefield | `Hand_or_graveyard ->
                    let shown_id = projected_id det ~viewer:(Some prompt_seat) id in
                    let name =
                      if obj.face_down
                         && not (Card.Visibility.is_visible_to obj.visibility prompt_seat)
                      then Cr_object.name obj
                      else Cr_object.physical_name obj
                    in
                    sprintf
                      "%s (#%d, %s)"
                      name
                      (Ids.Card_instance_id.to_int shown_id)
                      (Sexp.to_string (Zone.sexp_of_t obj.zone)))
                @ [ label ]
              in
              update_choose_options prompt_seat ~header ~min:1 ~max:1 opts
            | None ->
              let opts = List.map new_cands ~f:card_option_label in
              let new_max = Option.value coll.task.max ~default:(List.length new_cands) in
              update_choose_options
                prompt_seat
                ~header
                ~min:coll.task.min
                ~max:new_max
                opts)
         | Effect_choice (ctx, Gifts_pick (opp, _chosen, _ids)) ->
           (* Gifts Ungiven picks stay private until all cards are revealed (CR 701.20),
              so never inspect private [List.length chosen] when rebuilding an opponent's
              suspended search prompt (Review #16 P2). *)
           let new_chosen = [] in
           let new_ids = p_prompt.library in
           det.pending_continuation
           <- Some
                (Await_choice
                   { origin
                   ; decision = Effect_choice (ctx, Gifts_pick (opp, new_chosen, new_ids))
                   });
           update_choose_options
             prompt_seat
             ~header
             ~min:0
             ~max:1
             (List.map new_ids ~f:card_option_label)
         | Effect_choice (ctx, Search_cards (seat, coll, _cands)) ->
           let { Effect_frame.filter; count; to_zone; _ } = coll.task in
           let matches_card = matches_for_ctx ctx in
           let new_cands =
             List.filter (player det seat).library ~f:(fun id ->
               matches_card filter id
               && (not (Zone.equal to_zone Battlefield) || matches_card Permanent id))
           in
           let land_search =
             match filter with
             | Has_type Land -> true
             | And fs -> List.mem fs (Has_type Land) ~equal:Object_filter.equal
             | _ -> false
           in
           det.pending_continuation
           <- Some
                (Await_choice
                   { origin
                   ; decision = Effect_choice (ctx, Search_cards (seat, coll, new_cands))
                   });
           if count = 1 && (land_search || Zone.equal to_zone Battlefield)
           then (
             let base_opts =
               List.map new_cands ~f:(fun id -> Cr_object.physical_name (obj_exn det id))
             in
             let opts =
               if Object_filter.equal filter Any
               then base_opts
               else base_opts @ [ "Fail to find" ]
             in
             update_choose_options prompt_seat ~header ~min:1 ~max:1 opts)
           else (
             let min_s = if Object_filter.equal filter Any then count else 0 in
             let opts = List.map new_cands ~f:card_option_label in
             let opts =
               if List.is_empty opts && not (Object_filter.equal filter Any)
               then [ "Fail to find" ]
               else opts
             in
             update_choose_options prompt_seat ~header ~min:min_s ~max:count opts)
         | Stack_choice (Retrace (cast, _ids)) ->
           let cast' = refresh_cast_frame { cast with retrace_land = None; discard = None } in
           let new_lands = Option.value cast'.extra.retrace_lands ~default:[] in
           let opts =
             List.map new_lands ~f:(fun id ->
               sprintf
                 "Discard %s (#%d)"
                 (Cr_object.physical_name (obj_exn det id))
                 (Ids.Card_instance_id.to_int id))
           in
           det.pending_continuation
           <- Some
                (Await_choice
                   { origin; decision = Stack_choice (Retrace (cast', new_lands)) });
           update_choose_options prompt_seat ~header ~min:min_c ~max:max_c opts
         | Stack_choice (Life_or_discard (cast, _ids, pay_opt)) ->
           let cast' = refresh_cast_frame { cast with discard = None } in
           let new_ids = cast'.extra.discardable in
           let discard_opts =
             List.map new_ids ~f:(fun id ->
               sprintf
                 "Discard %s (#%d)"
                 (Cr_object.physical_name (obj_exn det id))
                 (Ids.Card_instance_id.to_int id))
           in
           let opts =
             match cast'.extra.life_or_discard, pay_opt with
             | Some life, Some _ -> discard_opts @ [ sprintf "Pay %d life" life ]
             | _ -> discard_opts
           in
           det.pending_continuation
           <- Some
                (Await_choice
                   { origin
                   ; decision = Stack_choice (Life_or_discard (cast', new_ids, pay_opt))
                   });
           update_choose_options prompt_seat ~header ~min:min_c ~max:max_c opts
         | Stack_choice
             ((Improvise (cast, _) | Delve (cast, _) | Pay_casualty (cast, _, _)) as sc) ->
           let cast' = refresh_cast_frame cast in
           let sc' =
             match sc with
             | Improvise (_, ids) -> Stack_frame.Improvise (cast', ids)
             | Delve (_, ids) -> Delve (cast', ids)
             | Pay_casualty (_, counts, ids) -> Pay_casualty (cast', counts, ids)
             | other -> other
           in
           det.pending_continuation
           <- Some (Await_choice { origin; decision = Stack_choice sc' })
         | Stack_choice (Sacrifice_for_cost (plan, _, _)) ->
           if Set.mem !orig_hidden_cast_plan_ids plan.obj_id
           then (
             if List.is_empty det.pending_steps && Option.is_none det.resolving_stack_context
             then (
               det.pending_prompt <- None;
               det.pending_continuation <- None;
               det.pending_internal_choices <- [];
               det.prompt_reported <- false)
             else (
               (* Nested inside a resolving spell/trigger (e.g. Baral and Kari Zev):
                  preserve invariant and restore the no-cast [Previous_count = 0] result
                  before replacing with a clean Decline choice (Review #10 P1 #1,
                  Review #11 P1 #6). *)
               det.resolving_stack_context
               <- Option.map det.resolving_stack_context ~f:(fun rctx ->
                    { rctx with
                      previous =
                        Option.map rctx.previous ~f:(fun prev ->
                          { prev with count = 0; maximum = 0 })
                    });
               det.pending_continuation
               <- Some
                    (Await_choice
                       { origin = During_resolution
                       ; decision = Stack_choice (Cast_during_resolution [])
                       });
               update_choose_options
                 prompt_seat
                 ~header:"Cast without paying its mana cost?"
                 ~min:1
                 ~max:1
                 [ "Decline" ]))
           else if Zone.equal (obj_exn det plan.obj_id).zone Graveyard
                   && List.mem
                        (lookup_def det plan.face.oracle).extra_keywords
                        Retrace
                        ~equal:Cr_keyword.equal
           then
             ensure_matching_in_hand
               prompt_seat
               ~exclude_id:plan.obj_id
               ~fallback_oracle:fallback_land
               ~min_needed:1
               ~matches:is_land_id
               ()
         | Stack_choice (Cast_during_resolution plans) ->
           let orig_opts =
             match prompt with
             | Choose_options { options; _ } -> options
             | _ -> [ "Decline" ]
           in
           let decline_label, plan_opts =
             match orig_opts with
             | hd :: tl -> hd, tl
             | [] -> "Decline", []
           in
           let face_matches_object (o : Cr_object.t) (face : Dsl.Face_def.selected) =
             let front = Cr_object.For_view.oracle o in
             let def = lookup_def det front in
             List.exists (Dsl.Card_def.cast_faces def front) ~f:(fun (sel, _) ->
               Poly.equal sel.kind face.kind
               && Card.Oracle_card.equal sel.oracle face.oracle)
             ||
             match def.faces, face.kind with
             | Prepare other, Prepared_spell ->
               Card.Oracle_card.equal
                 (Dsl.Face_def.alternate front Prepared_spell other).oracle
                 face.oracle
             | _ -> false
           in
           let plan_is_valid (plan : Dsl.Cast_plan.t) =
             (not (Set.mem !orig_hidden_cast_plan_ids plan.obj_id))
             &&
             match find_obj det plan.obj_id with
             | Some o ->
               ((not (Zone.equal o.zone Library))
                || is_publicly_revealed_top o.owner o.id
                || is_temporarily_revealed o.id)
               && (Zone.equal o.zone Graveyard
                   || (Zone.equal o.zone Exile
                       && ((not o.face_down)
                           || Card.Visibility.is_visible_to o.visibility observer))
                   || Zone.equal o.zone Command
                   || face_matches_object o plan.face)
             | None -> false
           in
           let paired =
             List.zip_with_remainder plans plan_opts |> fst
             |> List.filter ~f:(fun (plan, _) -> plan_is_valid plan)
           in
           let new_plans = List.map paired ~f:fst in
           let new_opts = decline_label :: List.map paired ~f:snd in
           det.pending_continuation
           <- Some
                (Await_choice
                   { origin; decision = Stack_choice (Cast_during_resolution new_plans) });
           update_choose_options prompt_seat ~header ~min:1 ~max:1 new_opts
         | Stack_choice (Choose_copy_to_cast (plans, links)) ->
           let orig_opts =
             match prompt with
             | Choose_options { options; _ } -> options
             | _ -> [ "Decline" ]
           in
           let decline_label, plan_opts =
             match orig_opts with
             | hd :: tl -> hd, tl
             | [] -> "Decline", []
           in
           let face_matches_object (o : Cr_object.t) (face : Dsl.Face_def.selected) =
             let front = Cr_object.For_view.oracle o in
             let def = lookup_def det front in
             List.exists (Dsl.Card_def.cast_faces def front) ~f:(fun (sel, _) ->
               Poly.equal sel.kind face.kind
               && Card.Oracle_card.equal sel.oracle face.oracle)
             ||
             match def.faces, face.kind with
             | Prepare other, Prepared_spell ->
               Card.Oracle_card.equal
                 (Dsl.Face_def.alternate front Prepared_spell other).oracle
                 face.oracle
             | _ -> false
           in
           let plan_is_valid (plan : Dsl.Cast_plan.t) =
             (not (Set.mem !orig_hidden_cast_plan_ids plan.obj_id))
             &&
             match find_obj det plan.obj_id with
             | Some o ->
               ((not (Zone.equal o.zone Library))
                || is_publicly_revealed_top o.owner o.id
                || is_temporarily_revealed o.id)
               && (Zone.equal o.zone Graveyard
                   || (Zone.equal o.zone Exile
                       && ((not o.face_down)
                           || Card.Visibility.is_visible_to o.visibility observer))
                   || Zone.equal o.zone Command
                   || face_matches_object o plan.face)
             | None -> false
           in
           let paired =
             List.zip_with_remainder plans plan_opts |> fst
             |> List.filter ~f:(fun (plan, _) -> plan_is_valid plan)
           in
           let new_plans = List.map paired ~f:fst in
           let new_opts = decline_label :: List.map paired ~f:snd in
           det.pending_continuation
           <- Some
                (Await_choice
                   { origin
                   ; decision = Stack_choice (Choose_copy_to_cast (new_plans, links))
                   });
           update_choose_options prompt_seat ~header ~min:1 ~max:1 new_opts
         | Zone_choice (Opening_permanent _cards) ->
           let new_cards =
             List.filter p_prompt.hand ~f:(fun id ->
               let def = lookup_def det (off_battlefield_face (obj_exn det id)) in
               List.mem def.statics Opening_hand_battlefield ~equal:Dsl.Static_def.equal)
           in
           det.pending_continuation
           <- Some
                (Await_choice
                   { origin; decision = Zone_choice (Opening_permanent new_cards) });
           update_choose_options
             prompt_seat
             ~header
             ~min:0
             ~max:(List.length new_cards)
             (List.map new_cards ~f:card_option_label)
         | Zone_choice (Entry_reveal (batch, entry, types, _eligible)) ->
           let det_eval = evaluate_battlefield det in
           let fctx =
             filter_context
               det
               ~eval:det_eval
               ~controller:prompt_seat
               ?source:(find_obj det entry.request.card)
           in
           let reveal_filter =
             Object_filter.And
               [ Has_type Land
               ; Or (List.map types ~f:(fun ty -> Object_filter.Has_basic_land_type ty))
               ]
           in
           let new_eligible =
             List.filter p_prompt.hand ~f:(fun id ->
               (not (Ids.Card_instance_id.equal id entry.request.card))
               &&
               let card = obj_exn det id in
               Eval_filter.matches fctx reveal_filter card (characteristics det card))
           in
           det.pending_continuation
           <- Some
                (Await_choice
                   { origin
                   ; decision = Zone_choice (Entry_reveal (batch, entry, types, new_eligible))
                   });
           update_choose_options
             prompt_seat
             ~header
             ~min:0
             ~max:(Int.min 1 (List.length new_eligible))
             (List.map new_eligible ~f:card_option_label)
         | _ -> ())
      | Some (Choose_activation_payment { plan; candidates = _ }) ->
        let header =
          match prompt with
          | Choose_options { header; _ } -> header
          | _ -> ""
        in
        (match find_obj det plan.obj_id with
         | Some obj ->
           det.eval_cache <- None;
           (match Cr_engine_targeting.activation_options det prompt_seat obj plan.ability with
            | Some (min_c, max_c, options) ->
              det.pending_continuation
              <- Some
                   (Choose_activation_payment
                      { plan; candidates = List.map options ~f:snd });
              update_choose_options
                prompt_seat
                ~header
                ~min:min_c
                ~max:max_c
                (List.map options ~f:fst)
            | None -> ())
         | None -> ())
      | Some (Choose_x { action = Cast (plan, _); _ }) ->
        if Set.mem !orig_hidden_cast_plan_ids plan.obj_id
        then (
          if List.is_empty det.pending_steps && Option.is_none det.resolving_stack_context
          then (
            det.pending_prompt <- None;
            det.pending_continuation <- None;
            det.pending_internal_choices <- [];
            det.prompt_reported <- false)
          else (
            det.resolving_stack_context
            <- Option.map det.resolving_stack_context ~f:(fun rctx ->
                 { rctx with
                   previous =
                     Option.map rctx.previous ~f:(fun prev ->
                       { prev with count = 0; maximum = 0 })
                 });
            det.pending_continuation
            <- Some
                 (Await_choice
                    { origin = During_resolution
                    ; decision = Stack_choice (Cast_during_resolution [])
                    });
            update_choose_options
              prompt_seat
              ~header:"Cast without paying its mana cost?"
              ~min:1
              ~max:1
              [ "Decline" ]))
        else if Zone.equal (obj_exn det plan.obj_id).zone Graveyard
                && List.mem
                     (lookup_def det plan.face.oracle).extra_keywords
                     Retrace
                     ~equal:Cr_keyword.equal
        then
          ensure_matching_in_hand
            prompt_seat
            ~exclude_id:plan.obj_id
            ~fallback_oracle:fallback_land
            ~min_needed:1
            ~matches:is_land_id
            ()
      | Some (Choose_x { action = Activate (plan, _); _ })
        when Set.mem !orig_hidden_cast_plan_ids plan.obj_id ->
        if List.is_empty det.pending_steps && Option.is_none det.resolving_stack_context
        then (
          det.pending_prompt <- None;
          det.pending_continuation <- None;
          det.pending_internal_choices <- [];
          det.prompt_reported <- false)
        else (
          det.pending_continuation
          <- Some
               (Await_choice
                  { origin = During_resolution
                  ; decision = Stack_choice (Cast_during_resolution [])
                  });
          update_choose_options
            prompt_seat
            ~header:"Cast without paying its mana cost?"
            ~min:1
            ~max:1
            [ "Decline" ])
      | Some
          ( Trigger_payment_prompt _
          | Choose_x _
          | Choose_trigger_target _ ) -> ())
   | _ -> ());
  (* Prune any retained Turn_face_up choice whose underlying object was scrubbed to a
     non-disguisable face so every retained pending choice stays executable (#09 / P1 #1). *)
  (match det.pending_prompt with
   | Some (prompt_seat, Priority choices) ->
     let is_executable_internal = function
       | Int_activate_ability { obj_id; kind = Turn_face_up; _ } ->
         (match find_obj det obj_id with
          | Some o ->
            (match turn_up_rules det o with
             | Disguisable _ -> true
             | Single | Split _ | Modal_spell _ | Adventure _ | Prepare _ | Modal_land _
             | Transforming _ -> false)
          | None -> false)
       | _ -> true
     in
     if List.exists det.pending_internal_choices ~f:(fun x -> not (is_executable_internal x))
     then (
       let paired =
         List.zip_with_remainder choices det.pending_internal_choices |> fst
         |> List.filter ~f:(fun (_, internal) -> is_executable_internal internal)
       in
       det.pending_prompt <- Some (prompt_seat, Priority (List.map paired ~f:fst));
       det.pending_internal_choices <- List.map paired ~f:snd)
   | _ -> ());
  det.eval_cache <- None;
  det
;;

let stats t : Engine_intf.Engine_stats.t =
  { raw_priority_checks = t.raw_priority_checks
  ; auto_passes_compressed = t.auto_passes_compressed
  ; decisions_requested = t.decisions_requested
  ; tier_1_decisions = t.tier_1_decisions
  ; tier_2_decisions = t.tier_2_decisions
  ; talk_windows_opened = t.talk_windows_opened
  ; utterances_spoken = t.utterances_spoken
  ; illegal_actions_rejected = t.illegal_actions_rejected
  ; turns_elapsed =
      (* Cleanup probes the next turn before checking the configured limit.
         That turn has no Turn_started event and must not inflate averages. *)
      (match t.outcome with
       | Some (Draw_turn_limit { max_turns; _ }) -> Int.min t.turn max_turns
       | _ -> t.turn)
  }
;;

(* ========================================================================= *)
(* Engine Construction *)
(* ========================================================================= *)

let alloc_object
  ~extra_defs
  ~objects
  ~next_card_id
  ~next_timestamp
  ~owner
  ~zone
  ~is_commander
  ~visibility
  oracle
  =
  let id = !next_card_id in
  next_card_id := Ids.Card_instance_id.succ id;
  let ts = !next_timestamp in
  next_timestamp := ts + 1;
  let def = Dsl.lookup ~extra_defs oracle in
  let obj : Cr_object.t =
    { id
    ; printed = Printed_characteristics.of_oracle ~subtypes:def.subtypes oracle
    ; owner
    ; controller = owner
    ; control_origin = None
    ; zone
    ; timestamp = ts
    ; refreshed_timestamp = None
    ; is_commander
    ; is_token = false

    ; visibility
    ; tapped = false
    ; summoning_sick = false
    ; phased_out = false
    ; face_down = false
    ; public_id = None
    ; prepared = false
    ; prepared_from = None
    ; counters = Counter_kind.Map.empty
    ; damage_marked = 0
    ; deathtouch_damage_marked = false
    ; last_noncombat_damage_source = None
    ; attached_to = None
    ; last_lore = 0
    ; paired_with = None
    ; exiled_by = None
    ; entered_this_turn = false
    ; cast_from_hand = false
    ; mana_spent_colors = []
    ; mana_spent_total = 0
    ; chosen_mode = None

    ; copy_of = None
    ; triggered_this_turn = Int.Set.empty
    ; activated_this_turn = 0
    ; attacked_this_turn = false
    ; used_abilities = []
    ; dealt_damage_this_turn = false
    ; suspected = false
    ; goaded_by = Seat.Set.empty
    ; stack_exit = Normal
    }
  in
  Hashtbl.set objects ~key:id ~data:obj;
  id
;;

let empty_unseated_player () : player_state =
  { deck_name = ""
  ; deck_primer = ""
  ; commander_colors = []
  ; alive = false
  ; life = 0
  ; mana_pool = Mana_pool.empty ()
  ; restricted_mana = []
  ; library = []
  ; attraction_deck = []
  ; junkyard = []
  ; wishboard = []
  ; visits_this_turn = 0
  ; last_visit = None
  ; tickets = 0
  ; ring_level = 0
  ; ring_bearer = None
  ; hand = []
  ; graveyard = []
  ; exile = []
  ; command_zone = []
  ; commanders = []
  ; commander_casts = Ids.Card_instance_id.Map.empty
  ; commander_damage_from = Ids.Card_instance_id.Map.empty
  ; standing_yield = None
  ; hold_priority = false
  ; drew_from_empty_library = false
  ; turns_taken = 0
  ; cards_drawn_this_turn = 0
  ; extra_land_drops_this_turn = 0
  ; attacked_this_turn = false
  ; creature_spells_cast_this_turn = 0
  ; mana_spent_casting_this_turn = 0
  ; sacrificed_this_turn = []
  ; next_cast_keywords = []
  ; spells_cast_this_turn = 0
  ; instants_sorceries_cast = 0
  ; cant_gain_life_this_turn = false; life_gained_this_turn = 0
  ; life_lost_this_turn = 0
  ; dealt_damage_this_turn = false
  ; noncombat_damage_dealt_to_opps_this_turn = 0
  ; spells_cast_by_name = String.Map.empty
  ; protected_until_next_turn = false
  ; hand_size_rules = []
  ; hexproof_this_turn = false; rad_counters = 0
  ; experience_counters = 0
  ; phase_in_on_visit = []
  ; ignore_next_roll = []
  ; phase_in_at_untap = []
  }
;;

let create
  ~game_id
  ~seed
  ?(max_turns = 25)
  ?(enable_talk = true)
  ?(opening_mulligans = false)
  ?(extra_defs = String.Map.empty)
  ~decks
  ()
  =
  let extra_defs = Dsl.normalize_extra_defs extra_defs in
  (* Session restore and pod replay can materialize a deck without going
     through lobby admission. Recheck cross-field contracts against the
     actual Oracle card before allocating any game objects. *)
  let overlay_error (deck : Deck.t) =
    if Map.is_empty extra_defs then None
    else
      List.find_map (Deck.cards deck) ~f:(fun oracle ->
        if Dsl.has_builtin oracle.name then None
        else
          Option.bind (Dsl.lookup_by_name ~extra_defs oracle.name) ~f:(fun def ->
            match Cr_card_validator.validate_bindings ~oracle def with
            | Ok () -> None
            | Error errors ->
              Some
                (sprintf
                   "Invalid overlay for %s: %s"
                   oracle.name
                   (String.concat ~sep:", " errors))))
  in
  match Seat.Map.of_alist decks with
  | `Duplicate_key s -> Error (sprintf "Duplicate deck for %s" (Seat.to_string s))
  | `Ok map ->
    let seats = List.filter Seat.all ~f:(Map.mem map) in
    let seat_count = List.length seats in
    if seat_count < 2 || seat_count > 4
    then Error (sprintf "Commander requires 2 to 4 seats (got %d)" seat_count)
    else (
      let legality_err =
        List.find_map seats ~f:(fun s ->
          let deck = Map.find_exn map s in
          match Deck.validate_commander_legality deck with
          | Ok () -> overlay_error deck
          | Error e -> Some (sprintf "%s (%s): %s" (Seat.to_string s) deck.name e))
      in
      match legality_err with
      | Some e -> Error e
      | None ->
        let rng = Splittable_random.of_int seed in
        let objects = Ids.Card_instance_id.Table.create () in
        let next_card_id = ref (Ids.Card_instance_id.of_int 1) in
        let next_timestamp = ref 1 in
        let players =
          Array.init 4 ~f:(fun i ->
            let seat = Option.value_exn (Seat.of_int i) in
            match Map.find map seat with
            | None -> empty_unseated_player ()
            | Some deck ->
              let commander_ids =
                List.map (Deck.commanders deck) ~f:(fun oracle ->
                  alloc_object
                  ~extra_defs
                  ~objects
                  ~next_card_id
                  ~next_timestamp
                  ~owner:seat
                  ~zone:Command
                  ~is_commander:true
                  ~visibility:Public
                  oracle)
              in
              let lib_ids =
                List.map deck.mainboard ~f:(fun oracle ->
                  alloc_object
                    ~extra_defs
                    ~objects
                    ~next_card_id
                    ~next_timestamp
                    ~owner:seat
                    ~zone:Library
                    ~is_commander:false
                    ~visibility:Hidden_from_all
                    oracle)
                |> shuffle_ids rng
              in
              let auxiliary zone visibility cards =
                List.map cards ~f:(fun oracle ->
                  alloc_object
                    ~extra_defs
                    ~objects
                    ~next_card_id
                    ~next_timestamp
                    ~owner:seat
                    ~zone
                    ~is_commander:false
                    ~visibility
                    oracle)
              in
              let attraction_deck =
                auxiliary Attraction_deck Hidden_from_all deck.attractions
                |> shuffle_ids rng
              in
              let wishboard = auxiliary Wishboard (Only [ seat ]) deck.wishboard in
              { deck_name = deck.name
              ; deck_primer = deck.primer
              ; commander_colors = Deck.color_identity deck
              ; alive = true
              ; life = 40
              ; mana_pool = Mana_pool.empty ()
              ; restricted_mana = []
              ; library = lib_ids
              ; attraction_deck
              ; junkyard = []
              ; wishboard
              ; visits_this_turn = 0
              ; last_visit = None
              ; tickets = 0
              ; ring_level = 0
              ; ring_bearer = None
              ; hand = []
              ; graveyard = []
              ; exile = []
              ; command_zone = commander_ids
              ; commanders = List.map commander_ids ~f:(fun id -> id, (Hashtbl.find_exn objects id).printed)
              ; commander_casts = Ids.Card_instance_id.Map.empty
              ; commander_damage_from = Ids.Card_instance_id.Map.empty
              ; standing_yield = None
              ; hold_priority = false
              ; drew_from_empty_library = false
              ; turns_taken = (if Seat.equal seat (List.hd_exn seats) then 1 else 0)
              ; cards_drawn_this_turn = 0
              ; extra_land_drops_this_turn = 0
              ; attacked_this_turn = false
              ; creature_spells_cast_this_turn = 0
              ; mana_spent_casting_this_turn = 0
              ; sacrificed_this_turn = []
              ; next_cast_keywords = []
              ; spells_cast_this_turn = 0
              ; instants_sorceries_cast = 0
              ; cant_gain_life_this_turn = false; life_gained_this_turn = 0
              ; life_lost_this_turn = 0
              ; dealt_damage_this_turn = false
              ; noncombat_damage_dealt_to_opps_this_turn = 0
              ; spells_cast_by_name = String.Map.empty
              ; protected_until_next_turn = false
              ; hand_size_rules = []
              ; hexproof_this_turn = false; rad_counters = 0
              ; experience_counters = 0
              ; phase_in_on_visit = []
              ; ignore_next_roll = []
              ; phase_in_at_untap = []
              })
        in
        let first_seat = List.hd_exn seats in
        let opening_decisions = if opening_mulligans then seat_count else 0 in
        let t =
          { game_id
          ; max_turns
          ; enable_talk
          ; seats
          ; extra_defs
          ; rng
          ; objects
          ; players
          ; battlefield = []
          ; stack = []
          ; pending_triggers = []
          ; delayed_triggers = []
          ; play_permissions = []
          ; trigger_batches = []
          ; active_effects = []
          ; phased_static_grants = Ids.Card_instance_id.Map.empty
          ; effect_provenance = Int.Map.empty
          ; commanders_pending_cz_sba = []
          ; departed_tokens = []
          ; public_id_aliases = Ids.Card_instance_id.Map.empty
          ; next_public_id = 1_000_000
          ; next_foretell_public_id = 2_000_000
          ; public_id_allocator = `Disjoint_all
          ; record_legacy_summaries = None
          ; legacy_summary_overrides = Ids.Event_seq.Map.empty
          ; legacy_pre_track_b_rules = false
          ; extra_turns = []
          ; combats_started = 0
          ; extra_combats = []
          ; resume_turn = None
          ; turn = 1
          ; turn_id = 1
          ; active_seat = first_seat
          ; priority_seat = first_seat
          ; phase = Untap
          ; consecutive_passes = 0
          ; lands_played_this_turn = 0
          ; draw_step_done = false
          ; cleanup_priority = false
          ; permanent_levels = Int.Map.empty
          ; phased_pairs = Int.Map.empty
          ; damage_pairs_this_turn = Int.Map.empty
          ; permanents_to_graveyard_this_turn = 0
          ; creatures_died_this_turn = 0
          ; ability_resolutions = Int.Map.empty
          ; total_spells_cast_this_turn = 0
          ; turn_talk_done = false
          ; combat_talk_done = false
          ; pending_talk = None
          ; pending_prompt = None
          ; pending_internal_choices = []
          ; pending_continuation = None
          ; pending_steps = []
          ; source_history = Int.Map.empty
          ; opening =
              (if opening_mulligans
               then
                 Some
                   { Opening.stage =
                       Array.map players ~f:(fun p -> if p.alive then Opening.Decide else Kept)
                   ; mulls = Array.create ~len:4 0
                   ; free_first = List.length seats >= 3
                   }
               else None)
          ; pending_first_turn = false
          ; pending_target_choices = []
          ; combat = empty_combat ()
          ; next_card_id = !next_card_id
          ; next_stack_id = Ids.Stack_item_id.of_int 1
          ; next_timestamp = !next_timestamp
          ; next_effect_id = 1
          ; next_seq = Ids.Event_seq.of_int 1
          ; events_rev = []
          ; recent_talk_rev = []
          ; recent_log_rev = []
          ; temporary_reveals = []
          ; loop_history = Loop.empty
          ; outcome = None
          ; eval_cache = None
          ; raw_priority_checks = 0
          ; auto_passes_compressed = 0
          ; prompt_reported = false
          ; decisions_requested = opening_decisions
          ; tier_1_decisions = 0
          ; tier_2_decisions = opening_decisions
          ; talk_windows_opened = 0
          ; utterances_spoken = 0
          ; illegal_actions_rejected = 0
          ; check_invariants = false
          ; resolving_stack_context = None
          }
        in
        let deck_names = List.map seats ~f:(fun s -> s, (player t s).deck_name) in
        ignore
          (emit t (Game_started { game_id; seed; decks = deck_names }) : Ids.Event_seq.t);
        List.iter seats ~f:(draw_opening_hand t);
        (match t.opening with
         | Some op -> refresh_opening_prompt t op
         | None ->
           zone_step t (Opening_actions seats);
           if Option.is_some t.pending_prompt then t.pending_first_turn <- true
           else ignore (emit t (Turn_started { turn = 1; active = first_seat }) : Ids.Event_seq.t));
        Ok t)
;;

(* ========================================================================= *)
(* Rich Inspection & Deterministic Scenario Helpers *)
(* ========================================================================= *)

module Inspect = struct
  module Stack_item_info = View.Stack_entry_view

  module Opening_prompt = struct
    type t =
      | Keep_or_mull of
          { mulligans_taken : int
          ; next_mulligan_free : bool
          ; bottom_if_keep : int
          ; can_mulligan : bool
          ; hand_card_ids : Ids.Card_instance_id.t list
          }
      | Bottom of
          { mulligans_taken : int
          ; bottom_count : int
          ; hand_card_ids : Ids.Card_instance_id.t list
          }
    [@@deriving sexp, compare, equal]
  end

  let in_combat_phase (phase : Phase.t) =
    match phase with
    | Begin_combat | Declare_attackers | Declare_blockers | Combat_damage | End_combat ->
      true
    | Untap | Upkeep | Draw | Precombat_main | Postcombat_main | End_step | Cleanup ->
      false
  ;;

  let seats t = t.seats
  let turn t = t.turn
  let turn_id t = t.turn_id
  let phase t = t.phase
  let active_seat t = t.active_seat
  let priority_seat t = t.priority_seat
  let life t s = (player t s).life
  let is_alive t s = (player t s).alive
  let outcome t = t.outcome
  let mana_pool t s = (player t s).mana_pool

  let open_mana_sources = open_mana_sources

  let hand t s = List.map (player t s).hand ~f:(obj_exn t)
  let visible_library_top t = library_top t ~eval:(evaluate_battlefield t) ~public_only:false
  let revealed_library_top ?eval t s =
    let eval = Option.value_or_thunk eval ~default:(fun () -> evaluate_battlefield t) in
    library_top t ~eval ~public_only:true s
  ;;
  let library t s = List.map (player t s).library ~f:(obj_exn t)
  let attraction_deck t s = List.map (player t s).attraction_deck ~f:(obj_exn t)
  let junkyard t s = List.map (player t s).junkyard ~f:(obj_exn t)
  let wishboard t s = List.map (player t s).wishboard ~f:(obj_exn t)
  let level = level
  let visit_links = visit_links
  let object_status = object_status
  let player_status = player_status
  let visits_this_turn t s = (player t s).visits_this_turn
  let ring_level t seat = (player t seat).ring_level

  let ring_bearer t seat =
    Option.bind (player t seat).ring_bearer ~f:(fun (id, _) ->
      let obj = obj_exn t id in
      Option.some_if
        (is_bearer t obj
         && Seat.equal obj.controller seat
         && Zone.equal obj.zone Battlefield)
        obj)
  ;;

  let tickets t s = (player t s).tickets
  let graveyard t s = List.map (player t s).graveyard ~f:(obj_exn t)
  let exile t s = List.map (player t s).exile ~f:(obj_exn t)
  let command_zone t s = List.map (player t s).command_zone ~f:(obj_exn t)
  let battlefield t = List.map t.battlefield ~f:(obj_exn t)
  let public_id_for_viewer t ~viewer id = projected_id t ~viewer id

  let public_seen_card_names t ~observer =
    List.fold t.seats ~init:Seat.Map.empty ~f:(fun acc seat ->
      let p = player t seat in
      let gy_names =
        List.filter_map p.graveyard ~f:(fun id ->
          let o = obj_exn t id in
          Option.some_if (not o.is_token) (Cr_object.physical_name o))
      in
      let exile_names =
        List.filter_map p.exile ~f:(fun id ->
          let o = obj_exn t id in
          Option.some_if
            ((not o.is_token)
             && (not o.face_down)
             && Card.Visibility.is_visible_to o.visibility observer)
            (Cr_object.physical_name o))
      in
      let viewed_names =
        let from_observer_prompt =
          match t.pending_prompt, t.pending_continuation with
          | Some (prompt_seat, _), Some (Await_choice { decision; _ })
            when Seat.equal prompt_seat observer ->
            (match decision with
             | Effect_choice (_, Acknowledge_top id) ->
               let o = obj_exn t id in
               if Seat.equal o.owner seat && not o.is_token
               then [ Cr_object.physical_name o ]
               else []
             | Effect_choice (ctx, Acknowledge) ->
               (match ctx.target with
                | Some (Player target_seat) when Seat.equal target_seat seat ->
                  List.filter_map p.hand ~f:(fun id ->
                    let o = obj_exn t id in
                    Option.some_if (not o.is_token) (Cr_object.physical_name o))
                | _ -> [])
             | Effect_choice (_, Search_cards (searched_seat, _, cands))
               when Seat.equal searched_seat seat ->
               List.filter_map cands ~f:(fun id ->
                 let o = obj_exn t id in
                 Option.some_if (not o.is_token) (Cr_object.physical_name o))
             | Zone_choice (Graveyard (_, cur_cards)) ->
               List.filter_map cur_cards ~f:(fun id ->
                 let o = obj_exn t id in
                 Option.some_if
                   (Seat.equal o.owner seat && (not o.is_token) && not o.face_down)
                   (Cr_object.physical_name o))
             | _ -> [])
          | _ -> []
        in
        let from_announced_gy =
          match t.pending_continuation with
          | Some (Await_choice { decision = Zone_choice (Graveyard (round, _)); _ }) ->
            List.concat_map round.orders ~f:(fun (s, ids) ->
              if Seat.equal s seat
              then
                List.filter_map ids ~f:(fun id ->
                  let o = obj_exn t id in
                  Option.some_if
                    ((not o.is_token) && not o.face_down)
                    (Cr_object.physical_name o))
              else [])
          | _ -> []
        in
        let from_entering =
          List.filter_map (entering_card_ids_of_state t) ~f:(fun id ->
            match find_obj t id with
            | Some o when Seat.equal o.owner seat && (not o.is_token) && not o.face_down
              -> Some (Cr_object.physical_name o)
            | _ -> None)
        in
        from_observer_prompt @ from_announced_gy @ from_entering
      in
      Map.set acc ~key:seat ~data:(String.Set.of_list (gy_names @ exile_names @ viewed_names)))
  ;;
  let find_object t id = find_obj t id

  let all_objects t =
    (* @deterministic-order-ok: builds ordered Card_instance_id.Map *)
    Hashtbl.fold t.objects ~init:Ids.Card_instance_id.Map.empty ~f:(fun ~key ~data acc ->
      Map.set acc ~key ~data)
  ;;

  let stack_labels t = List.map (visible_stack t) ~f:(fun s -> s.card_name)

  let stack_entries ?(viewer = None) t =
    List.map (visible_stack t) ~f:(stack_entry_view ~viewer t)
  ;;

  let stack_cast_plan t id =
    List.find_map (visible_stack t) ~f:(fun item ->
      match item.kind with
      | Spell { plan; _ } when Ids.Stack_item_id.equal id item.stack_id -> Some plan
      | Spell _ | Activated _ | Triggered _ -> None)
  ;;

  let map_stack_entries ?(viewer = None) t ~f =
    List.map (visible_stack t) ~f:(fun item ->
      let kind, face =
        match item.kind with
        | Spell { plan = { face; _ }; _ } ->
          let public =
            match face.kind with
            | Face_down_disguise -> None
            | Primary | Mdfc_back | Split_half | Adventure_spell | Prepared_spell -> Some face.oracle
          in
          `Spell, public
        | Activated { source; _ } | Triggered { source; _ } ->
          `Ability, Option.map source.public_face ~f:Printed_characteristics.For_layers_and_view.to_oracle
      in
      f (stack_entry_view ~viewer t item) ~kind ~face)
  ;;

  let stack_entries_with_faces t =
    map_stack_entries t ~f:(fun item ~kind:_ ~face -> item, face)
  ;;

  let event_revision t = Ids.Event_seq.to_int t.next_seq

  let set_public_id_allocator t allocator = t.public_id_allocator <- allocator

  let set_record_legacy_summaries t mode =
    t.record_legacy_summaries <- mode;
    if Option.is_none mode then t.legacy_summary_overrides <- Ids.Event_seq.Map.empty
  ;;

  let set_legacy_pre_track_b_rules t enabled =
    let changed = Bool.(t.legacy_pre_track_b_rules <> enabled) in
    t.legacy_pre_track_b_rules <- enabled;
    t.eval_cache <- None;
    (* Invalidate any cached Priority legal choices computed under the previous ruleset
       so transitioning across [legacy_pre_track_b_until_step] or resuming live play
       recomputes priority legality under the active rules (Review #14 P1 #1). *)
    if changed
    then (
      match t.pending_prompt with
      | Some (_, Priority _) ->
        t.pending_prompt <- None;
        t.pending_internal_choices <- []
      | _ -> ())
  ;;

  let legacy_summary_overrides t = t.legacy_summary_overrides

  let combat_attackers t =
    if not (in_combat_phase t.phase)
    then []
    else
      List.filter_map t.combat.attacks ~f:(fun a ->
        match find_obj t a.attacker with
        | Some o when Zone.equal o.zone Battlefield && not o.phased_out ->
          Some (a.attacker, a.defender)
        | _ -> None)
  ;;

  let combat_blockers t =
    if not (in_combat_phase t.phase)
    then []
    else
      List.filter_map t.combat.blocks ~f:(fun b ->
        match find_obj t b.blocker, find_obj t b.attacker with
        | Some bo, Some ao
          when Zone.equal bo.zone Battlefield
               && (not bo.phased_out)
               && Zone.equal ao.zone Battlefield
               && not ao.phased_out -> Some (b.blocker, b.attacker)
        | _ -> None)
  ;;

  let standing_yield t s = (player t s).standing_yield

  let set_standing_yield t s y =
    let p = player t s in
    p.standing_yield <- y;
    if Option.is_some y then p.hold_priority <- false
  ;;

  let hold_priority t s = (player t s).hold_priority

  let set_hold_priority t s b =
    let p = player t s in
    p.hold_priority <- b;
    if b then p.standing_yield <- None
  ;;

  let gameplay_snapshot = Cr_engine_state.gameplay_snapshot

  let with_saved_state t ~f =
    let saved = checkpoint t in
    Exn.protect ~f:(fun () -> f t) ~finally:(fun () -> rollback t saved)
  ;;

  type suspension =
    { prompt : (Seat.t * Action.Prompt_kind.t) option
    ; actions : internal_action list
    ; mulligans : Opening.t option
    ; continuation : choice_continuation option
    ; steps : step_frame list
    ; resolution : resolution_context option
    ; items : stack_item list
    ; known_sources : source_snapshot Int.Map.t
    }
  [@@deriving sexp]

  let round_trip_suspension t =
    let saved =
      { prompt = t.pending_prompt
      ; actions = t.pending_internal_choices
      ; mulligans = t.opening
      ; continuation = t.pending_continuation
      ; steps = t.pending_steps
      ; resolution = t.resolving_stack_context
      ; items = t.stack
      ; known_sources = t.source_history
      }
      |> sexp_of_suspension
      |> suspension_of_sexp
    in
    t.pending_prompt <- saved.prompt;
    t.pending_internal_choices <- saved.actions;
    t.opening <- saved.mulligans;
    t.pending_continuation <- saved.continuation;
    t.pending_steps <- saved.steps;
    t.resolving_stack_context <- saved.resolution;
    t.stack <- saved.items;
    t.source_history <- saved.known_sources
  ;;

  let pending_prompt t = t.pending_prompt

  let opening_prompt t seat : Opening_prompt.t option =
    Option.bind t.opening ~f:(fun op ->
      let idx = Seat.to_int seat in
      let mulligans_taken = op.mulls.(idx) in
      match op.stage.(idx) with
      | Kept | Redraw | Chosen _ -> None
      | Decide when not (Option.exists t.pending_prompt ~f:(fun (s, _) -> Seat.equal s seat)) ->
        None
      | Bottom { hand; count } ->
        Some (Opening_prompt.Bottom { mulligans_taken; bottom_count = count; hand_card_ids = hand })
      | Decide ->
        let hand_card_ids = (player t seat).hand in
        (* All previous mulligans, including bottoming, are complete.
           A one-card hand may still mulligan to zero. *)
        let can_mulligan = not (List.is_empty hand_card_ids) in
        Some
          (Opening_prompt.Keep_or_mull
             { mulligans_taken
             ; next_mulligan_free = op.free_first && mulligans_taken = 0 && can_mulligan
             ; bottom_if_keep = 0
             ; can_mulligan
             ; hand_card_ids
             }))
  ;;

  let mulligan_status t =
    match t.opening with
    | None -> []
    | Some op ->
      List.map t.seats ~f:(fun s -> s, op.mulls.(Seat.to_int s), Opening.is_kept op s)
  ;;
  let evaluated_battlefield t = evaluate_battlefield t
  let evaluated_object t id = Map.find (evaluate_battlefield t) id
  let evaluated_rules t id = Option.map (evaluated_object t id) ~f:(active_rules t)

  let matches_filter t ~controller ?source filter id =
    let eval = evaluate_battlefield t in
    let source = Option.bind source ~f:(find_obj t) in
    let ctx = filter_context t ~eval ~controller ?source in
    Option.exists (find_obj t id) ~f:(fun obj ->
      not obj.phased_out && Eval_filter.matches ctx filter obj (characteristics t obj))
  ;;



  let emblems = emblems
  let commanders t seat = List.map (player t seat).commanders ~f:(fun (id, _) -> obj_exn t id)
  let commander_damage_by_id t ~defender id = damage_from_commander (player t defender) id
  let commander_casts_by_id t id = casts_from_command (player t (obj_exn t id).owner) id

  let commander_damage t ~defender ~from_commander_owner =
    List.fold (player t from_commander_owner).commanders ~init:0 ~f:(fun n (id, _) ->
      Int.max n (commander_damage_by_id t ~defender id))
  ;;

  let commander_casts t s =
    List.sum (module Int) (player t s).commanders ~f:(fun (id, _) -> commander_casts_by_id t id)
  ;;
  let experience_counters t s = (player t s).experience_counters

  let attack_tax_against t ~defender ~num_attackers =
    attack_tax_against t ~defender ~num_attackers
  ;;

  let set_life t s v = (player t s).life <- v

  let set_phase t ?active phase =
    Option.iter active ~f:(fun a ->
      t.active_seat <- a;
      t.priority_seat <- a);
    t.phase <- phase;
    t.consecutive_passes <- 0;
    t.cleanup_priority <- false;
    if Phase.equal phase Draw then t.draw_step_done <- false;
    if Phase.equal phase Declare_attackers then t.combat <- empty_combat ();
    t.pending_prompt <- None;
    t.prompt_reported <- false;
    t.pending_continuation <- None;
    t.pending_steps <- [];
    t.resolving_stack_context <- None;
    t.pending_internal_choices <- [];
    t.pending_talk <- None;
    t.pending_first_turn <- false;
    t.opening <- None
  ;;

  let alloc_fresh t ~owner ~zone ~visibility oracle =
    let id = t.next_card_id in
    t.next_card_id <- Ids.Card_instance_id.succ id;
    let ts = next_ts t in
    let def = lookup_def t oracle in
    let obj : Cr_object.t =
      { id
      ; printed = Printed_characteristics.of_oracle ~subtypes:def.subtypes oracle
      ; owner
      ; controller = owner
      ; control_origin = None
      ; zone
      ; timestamp = ts
      ; refreshed_timestamp = None
      ; is_commander = false
      ; is_token = false

      ; visibility
      ; tapped = false
      ; summoning_sick = false
      ; phased_out = false
      ; face_down = false
      ; public_id = None
      ; prepared = false
      ; prepared_from = None
      ; counters = Counter_kind.Map.empty
      ; damage_marked = 0
      ; deathtouch_damage_marked = false
      ; last_noncombat_damage_source = None
      ; attached_to = None
      ; last_lore = 0
    ; paired_with = None
      ; exiled_by = None
      ; entered_this_turn = false
      ; cast_from_hand = false
      ; mana_spent_colors = []
      ; mana_spent_total = 0
      ; chosen_mode = None

      ; copy_of = None
      ; triggered_this_turn = Int.Set.empty
      ; activated_this_turn = 0
      ; attacked_this_turn = false
      ; used_abilities = []
      ; dealt_damage_this_turn = false
      ; suspected = false
      ; goaded_by = Seat.Set.empty
      ; stack_exit = Normal
      }
    in
    Hashtbl.set t.objects ~key:id ~data:obj;
    obj
  ;;

  let put_on_battlefield
    t
    ~owner
    ?controller
    ?(tapped = false)
    ?(summoning_sick = false)
    oracle
    =
    let ctrl = Option.value controller ~default:owner in
    let obj = alloc_fresh t ~owner ~zone:Battlefield ~visibility:Public oracle in
    obj.controller <- ctrl;
    obj.tapped <- tapped;
    obj.summoning_sick <- summoning_sick;
    t.battlefield <- obj.id :: t.battlefield;
    apply_entry_control t obj;
    obj
  ;;

  let put_in_hand t ~owner oracle =
    let obj = alloc_fresh t ~owner ~zone:Hand ~visibility:(Only [ owner ]) oracle in
    let p = player t owner in
    p.hand <- obj.id :: p.hand;
    obj
  ;;

  let put_on_top_of_library t ~owner oracle =
    let obj = alloc_fresh t ~owner ~zone:Library ~visibility:Hidden_from_all oracle in
    let p = player t owner in
    p.library <- obj.id :: p.library;
    obj
  ;;

  let put_in_graveyard t ~owner oracle =
    let obj = alloc_fresh t ~owner ~zone:Graveyard ~visibility:Public oracle in
    let p = player t owner in
    p.graveyard <- obj.id :: p.graveyard;
    obj
  ;;

  let replace_in_graveyard t ~owner ~remove oracle =
    let p = player t owner in
    let removed = obj_exn t remove in
    removed.zone <- Exile;
    p.exile <- remove :: p.exile;
    if removed.is_token then t.departed_tokens <- remove :: t.departed_tokens;
    let obj = alloc_fresh t ~owner ~zone:Graveyard ~visibility:Public oracle in
    p.graveyard <-
      List.map p.graveyard ~f:(fun id ->
        if Ids.Card_instance_id.equal id remove then obj.id else id);
    obj
  ;;

  let set_commander_casts t seat cmd_id count =
    let p = player t seat in
    p.commander_casts <- Map.set p.commander_casts ~key:cmd_id ~data:count
  ;;

  let attach_to t ~attachment_id ~target_id =
    attach_equipment t (obj_exn t attachment_id) (Some target_id)
  ;;

  let add_continuous_effect t eff = add_effects t [ eff ]
  let grant_extra_turn t seat = t.extra_turns <- seat :: t.extra_turns
  let has_play_permission = Cr_engine_eval.has_play_permission
  let delayed_trigger_count t = List.length t.delayed_triggers
  let play_permission_count t = List.length t.play_permissions
  let add_mana t seat sym n = Mana_pool.add (player t seat).mana_pool sym n
  let run_sbas_and_flush_triggers t = run_sbas_and_flush t

  let resolve_all_stack t =
    let guard = ref 0 in
    while
      (not (List.is_empty t.stack))
      && Option.is_none t.outcome
      && Option.is_none t.pending_prompt
      && List.is_empty t.pending_target_choices
      && !guard < 64
    do
      incr guard;
      resolve_top_of_stack t
    done
  ;;

  let hidden_sentinel_oracle : Card.Oracle_card.t =
    { name = "__HIDDEN_SENTINEL__"
    ; mana_cost = Card.Mana_cost.zero
    ; types = [ Card.Card_type.Sorcery ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text = "__HIDDEN__"
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Card.Effect_spec.External
    }
  ;;

  let check_hidden_info_invariant t =
    List.iter t.seats ~f:(fun viewer ->
      if (player t viewer).alive
      then (
        let baseline = project_for_seat t viewer in
        assert (List.length baseline.my_hand = List.length (player t viewer).hand);
        let scramble_unrevealed_zone ~top ~get_zone ~set_zone =
          let orig_ids = get_zone () in
          let is_hidden id =
            not (Card.Visibility.is_visible_to (obj_exn t id).visibility viewer)
            && not (Option.exists top ~f:(fun (card : Cr_object.t) ->
              Ids.Card_instance_id.equal id card.id))
          in
          let hidden_ids = List.filter orig_ids ~f:is_hidden in
          if not (List.is_empty hidden_ids)
          then (
            let rev_hidden = ref (List.rev hidden_ids) in
            let scrambled_ids =
              List.map orig_ids ~f:(fun id ->
                if is_hidden id
                then (
                  match !rev_hidden with
                  | next_id :: rest ->
                    rev_hidden := rest;
                    next_id
                  | [] -> id)
                else id)
            in
            let saved_objs = List.map hidden_ids ~f:(fun id -> id, obj_exn t id) in
            Exn.protect
              ~f:(fun () ->
                set_zone scrambled_ids;
                List.iter saved_objs ~f:(fun (id, orig_obj) ->
                  Hashtbl.set
                    t.objects
                    ~key:id
                    ~data:{ orig_obj with printed = Printed_characteristics.of_oracle hidden_sentinel_oracle });
                assert (View.Seat_view.equal baseline (project_for_seat t viewer)))
              ~finally:(fun () ->
                set_zone orig_ids;
                List.iter saved_objs ~f:(fun (id, orig_obj) ->
                  Hashtbl.set t.objects ~key:id ~data:orig_obj)))
        in
        List.iter t.seats ~f:(fun seat ->
          let p = player t seat in
          scramble_unrevealed_zone
            ~top:None
            ~get_zone:(fun () -> p.exile)
            ~set_zone:(fun ids -> p.exile <- ids);
          scramble_unrevealed_zone
            ~top:None
            ~get_zone:(fun () -> p.attraction_deck)
            ~set_zone:(fun ids -> p.attraction_deck <- ids);
          scramble_unrevealed_zone
            ~top:None
            ~get_zone:(fun () -> p.wishboard)
            ~set_zone:(fun ids -> p.wishboard <- ids));
        let viewer_p = player t viewer in
        scramble_unrevealed_zone
          ~top:(visible_library_top t viewer)
          ~get_zone:(fun () -> viewer_p.library)
          ~set_zone:(fun ids -> viewer_p.library <- ids);
        List.iter t.seats ~f:(fun opp ->
          if (not (Seat.equal opp viewer)) && (player t opp).alive
          then (
            let opp_p = player t opp in
            scramble_unrevealed_zone
              ~top:(revealed_library_top t opp)
              ~get_zone:(fun () -> opp_p.library)
              ~set_zone:(fun ids -> opp_p.library <- ids);
            scramble_unrevealed_zone
              ~top:None
              ~get_zone:(fun () -> opp_p.hand)
              ~set_zone:(fun ids -> opp_p.hand <- ids)))))
  ;;
end

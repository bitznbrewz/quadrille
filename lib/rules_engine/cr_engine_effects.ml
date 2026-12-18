open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state
open Cr_engine_eval
open Cr_engine_zones
open Cr_engine_targeting
module Dsl = Cr_card_dsl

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

(* A land can require another choice before the next player even draws.
   Use the same continuation as Sequence so no prompt can be overwritten. *)
let rec for_players t seats ~f =
  match seats with
  | [] -> ()
  | seat :: rest ->
    if (player t seat).alive then f seat;
    after_choice t (fun () -> for_players t rest ~f)
;;

(* CR 101.4a, 404.3, 701.9b. Collect private choices in turn order
   without moving any cards until everyone has decided. Within each hand
   the player specifies graveyard order, top first. *)
let discard_together t requests =
  let rec collect chosen = function
    | [] ->
      let moves = List.concat_map (List.rev chosen) ~f:(fun ids ->
        List.rev_map ids ~f:(fun id -> obj_exn t id, Zone.Graveyard))
      in
      move_cards t moves
    | (seat, n, ids) :: rest ->
      let count = Int.min (List.length ids) n in
      let next picks = collect (picks :: chosen) rest in
      if count <= 0 then collect chosen rest
      else if List.length ids = 1 then next ids
      else
        let header =
          if count = 1 then "Choose a card to discard"
          else sprintf "Discard %d cards in graveyard order, top first" count
        in
        choose_cards t seat header ~min:count ~max:count ids next
  in
  collect [] requests
;;

(* An uncounterable spell is still a legal target. Check protection at
   resolution and continue with any other instructions on the counterspell. *)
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

let rec resolve
  ~result
  ?item
  ?(event_subject : Action.Target.t option)
  t
  ~(controller : Seat.t)
  ~(source_id : Ids.Card_instance_id.t)
  ~(source_name : string)
  ~(target : Action.Target.t option)
  ~(chosen_x : int option)
  ~(trigger_amount : int)
  ~(affected_seat : Seat.t option)
  (eff : Dsl.Effect.t)
  : string
  =
  let eval = evaluate_battlefield t in
  let p = player t controller in
  let choice = Option.value_map item ~default:No_choice ~f:(fun item -> item.choice) in
  let selected = additional_targets choice in
  (* CR 113.7a: abilities survive their sources. Only instructions acting on the original source require
     that object still to be present. *)
  let source = Option.bind item ~f:ability_source in
  let selector =
    lazy
      (let source =
         match source with
         | Some ability -> Some (filter_source t ability)
         | None -> find_obj t source_id
       in
       filter_context t ~eval ~controller ?source ?affected:affected_seat ?x:chosen_x ~trigger_amount)
  in
  let matches_card filter id =
    let obj = obj_exn t id in
    Eval_filter.matches (Lazy.force selector) filter obj (characteristics t obj)
  in
  let last_known = Option.bind source ~f:(fun s -> s.last_known) in
  let same_source () = Option.value_map source ~default:true ~f:(same_source_object t) in
  let source_present ?(include_phased = false) () =
    let obj = obj_exn t source_id in
    same_source () && Zone.equal obj.zone Battlefield && (include_phased || not obj.phased_out)
  in
  let source_characteristics () =
    match source, item with
    | Some ({ last_known = Some info; _ } as ability), _ ->
      Option.map info.characteristics ~f:(fun ev -> filter_source t ability, ev)
    | _, Some { kind = Spell { plan; _ }; _ } -> Some (spell_characteristics t ~controller plan)
    | _, _ -> Option.map (Map.find eval source_id) ~f:(fun ev -> obj_exn t source_id, ev)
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
  let damage_many ?(name = source_name) targets amount =
    (* CR 702.2e, 702.15c–d. Use the departed source's characteristics, or the spell's own keywords when
       the source is on the stack. *)
    let damage_source = source_characteristics () in
    let ev = Option.map damage_source ~f:snd in
    let has kw = Option.exists ev ~f:(fun ev -> Evaluated_characteristics.has_keyword ev kw) in
    let source_controller = Option.value_map ev ~default:controller ~f:(fun ev -> ev.controller) in
    let deathtouch = has Deathtouch in
    let lifelink = has Lifelink in
    let packet_source = Option.some_if (same_source ()) source_id in
    let effects = ref [] in
    let on_prevented sfx = effects := List.rev_append sfx !effects in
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
          ~on_prevented
          ())
    in
    if dealt > 0 && lifelink then gain_life t source_controller dealt ~reason:(name ^ " lifelink");
    if not (List.is_empty !effects) then damage_side_effects t (List.rev !effects);
    dealt
  in
  let report text =
    Option.iter t.resolving_stack_context ~f:(fun context -> context.final_summary <- Some text)
  in
  let gift =
    match choice with
    | Promised_gift s -> Some s
    | _ -> None
  in
  let transfer changes =
    grant_control t ~source_id ~source_controller:controller ~duration:Permanent_indefinite changes
  in
  let moves ?(top = true) zone ids =
    move_cards t ~to_top:top (List.map ids ~f:(fun id -> obj_exn t id, zone))
  in
  let move zone id = moves zone [ id ] in
  let return_to_hand (obj : Cr_object.t) =
    move Hand obj.id;
    if obj.is_commander
    then
      after_choice t (fun () ->
        report (sprintf "Returned %s to %s" (Cr_object.physical_name obj) (Zone.to_string obj.zone)))
  in
  let remaining ids selected =
    List.filter ids ~f:(fun id -> not (List.mem selected id ~equal:Ids.Card_instance_id.equal))
  in
  let public_permanent id =
    let name = if (obj_exn t id).face_down then "Face-down creature" else (Map.find_exn eval id).name in
    sprintf "%s (#%d)" name (Ids.Card_instance_id.to_int id)
  in
  let order header ids f =
    let n = List.length ids in
    if n <= 1 then f ids else choose_cards t controller header ~min:n ~max:n ids f
  in
  let draw = draw_cards t controller in
  (* An instruction captures its inputs before it changes any game state. A sequence shares only the
     result of the preceding instruction. The reference belongs to this resolution and survives suspended
     choices. *)
  let previous = !result in
  let run body =
    resolve
      ?item
      ?event_subject
      ~result
      t
      ~controller
      ~source_id
      ~source_name
      ~target
      ~chosen_x
      ~trigger_amount
      ~affected_seat
      (Dsl.Effect.Core body)
  in
  let record ?(objects = []) ?controller ?(power = 0) ?(mana_value = 0) count =
    result := Some { Eval_filter.count; controller; power; mana_value; objects }
  in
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
    List.filter_map t.battlefield ~f:(fun id ->
      let obj = obj_exn t id in
      Option.bind (Map.find eval id) ~f:(fun ev ->
        Option.some_if (Eval_filter.matches ctx filter obj ev) obj))
  in
  let permanents (who : Dsl.Recipient.objects) =
    match who with
    | Matching filter -> matching filter
    | Target _ -> List.filter_map (Option.to_list target) ~f:current
    | One_or_two _ -> List.filter_map targets ~f:current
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
        Option.bind victim.last_known ~f:(fun info ->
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
    | Check cond -> static_condition (Lazy.force selector) ~value cond
    | Paid_with color -> List.mem (obj_exn t source_id).mana_spent_colors color ~equal:Card.Color.equal
    | Graveyard_target_matches (_, filter) ->
      Option.exists (graveyard_target ()) ~f:(fun obj -> matches_card filter obj.id)
    | Hand_contains filter -> List.exists p.hand ~f:(matches_card filter)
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
      let first_result = !result in
      let rec continue = function
        | [] -> ()
        | body :: rest ->
          after_choice t (fun () ->
            ignore (run body : string);
            continue rest)
      in
      continue rest;
      (* Resolution text is part of the event digest. Retain the principal action when later instructions
         compensate the affected controller. *)
      (match first, rest with
       | ( Move_object (Permanent (_, (Destroy _ | Exile)))
         , [ Create_token { who = Previous_controller; token; count = Const 1 } ] ) ->
         sprintf "%s and gave %s token" first_summary (token_label token)
       | Move_object (Permanent (_, Exile)), [ Gain_life (Previous_controller, Previous_power) ] ->
         (match first_result with
          | Some { controller = Some seat; power; _ } ->
            sprintf "%s (%s gained %d life)" first_summary (Seat.to_string seat) (Int.max 0 power)
          | _ -> first_summary)
       | Move_matching _, [ Gain_life (Controller, Previous_count) ] | Counter_spell _, _ -> first_summary
       | Lose_life (Each Opponent, quantity), [ Gain_life (Controller, Previous_count) ] ->
         let lost = Option.value_map first_result ~default:0 ~f:(fun r -> r.count) in
         (match quantity, chosen_x with
          | Scale (_, X), Some x -> sprintf "%s (X=%d): drained %d total life" source_name x lost
          | _ -> sprintf "Drained %d total life" lost)
       | Lose_life (Each Affected_player, Const n), [ Gain_life (Controller, Previous_count) ] ->
         Option.value_map affected_seat ~default:source_name ~f:(fun seat ->
           sprintf "Drained %s for %d" (Seat.to_string seat) n)
       | Gain_life (Controller, (Count_objects _ as quantity)), [ Draw (Controller, q) ]
         when Quantity.equal quantity q ->
         let n = number quantity in
         sprintf "%s: X=%d (gained %d life, drew %d)" source_name n n n
       | _ -> source_name)
    | If { cond; then_; else_ } -> run (if test cond then then_ else else_)
    | May body ->
      choose_one t controller source_name [ "Accept"; "Decline" ] (fun i ->
        if i = 0 then ignore (run body : string));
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
        (fun indices ->
           let bodies =
             List.map indices ~f:(fun i -> fst (List.nth_exn presented i))
             |> List.sort ~compare:Int.compare
             |> List.map ~f:(fun i -> snd (List.nth_exn modes i))
           in
           ignore (run (Sequence bodies) : string));
      source_name
    | Draw (who, count) ->
      let requests = amounts who count in
      let seats = List.map requests ~f:fst in
      let total () = List.sum (module Int) seats ~f:(fun s -> (player t s).cards_drawn_this_turn) in
      let before = total () in
      for_players t seats ~f:(fun s -> draw_cards t s (List.Assoc.find_exn requests s ~equal:Seat.equal));
      after_choice t (fun () -> record (total () - before));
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
      record (List.sum (module Int) requests ~f:(fun (_, n, ids) -> Int.min n (List.length ids)));
      discard_together t requests;
      source_name
    | Mill (who, count) ->
      let ids = List.concat_map (amounts who count) ~f:(fun (s, n) -> List.take (player t s).library n) in
      mill t ids;
      after_choice t (fun () ->
        let objects =
          List.map ids ~f:(fun id ->
            let obj = obj_exn t id in
            obj, characteristics t obj)
        in
        record ~objects (List.length ids));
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
      let n = number amount in
      let player_target seat =
        Option.bind seat ~f:(fun s -> Option.some_if (still_playing t s) (Action.Target.Player s))
      in
      let victims, amount =
        match recipient with
        | Target _ -> Option.to_list target, n
        | Divide_between_two _ ->
          ( targets
          , (match choice with
             | Additional_targets _ -> n / 2
             | _ -> n) )
        | Event_subject -> Option.to_list event_subject, n
        | Event_controller -> Option.to_list (player_target (event_controller ())), n
        | Affected_player -> Option.to_list (player_target affected_seat), n
      in
      let dealt = damage_many victims amount in
      record dealt;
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
          let name = Cr_object.physical_name obj in
          (match (destination : Dsl.Movement.destination) with
           | Destroy _ ->
             if destroy_permanent t obj ~bypass_indestructible:false ()
             then sprintf "Destroyed %s" name
             else (
               result := Option.map !result ~f:(fun r -> { r with count = 0 });
               sprintf "%s is indestructible" name)
           | Exile ->
             move Exile obj.id;
             sprintf "Exiled %s" name
           | Hand ->
             return_to_hand obj;
             sprintf "Returned %s to hand" name
           | Sacrifice ->
             if Seat.equal (Map.find_exn eval obj.id).controller controller
             then sacrifice_together t [ obj ]
             else record 0;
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
       | Permanent (_, dest) -> permanent dest (Option.bind target ~f:current)
       | Event_permanent dest -> permanent dest (List.hd (permanents Event_permanent))
       | Source (zone, destination) ->
         let obj = obj_exn t source_id in
         let present =
           match zone with
           | `Battlefield -> source_present ()
           | `Graveyard -> same_source () && Zone.equal obj.zone Graveyard
         in
         if present
         then (
           record_object obj;
           match destination with
           | `Exile -> move Exile source_id
           | `Hand -> move Hand source_id
           | `Library_top -> move Library source_id
           | `Sacrifice -> ignore (permanent Sacrifice (Some obj) : string))
         else record 0;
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
           sprintf "Reanimated %s" (Cr_object.physical_name obj))
       | Exile_card _ ->
         graveyard (fun obj ->
           move Exile obj.id;
           source_name)
       | Bounce _ ->
         (match target with
          | Some (Stack_item sid) ->
            (match List.find t.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id sid) with
             | Some item ->
               (match item.kind with
                | Spell { plan; is_copy; _ } ->
                  let _, ev = spell_characteristics t ~controller:item.controller plan in
                  record
                    ~controller:item.controller
                    ~mana_value:ev.mana_value
                    ~power:(Evaluated_characteristics.effective_power ev)
                    1;
                  if not is_copy then move Hand plan.obj_id
                | _ -> ());
               after_choice t (fun () ->
                 t.stack <- List.filter t.stack ~f:(fun s -> not (Ids.Stack_item_id.equal s.stack_id sid)));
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
              ("Put " ^ Cr_object.physical_name obj ^ " on top or bottom of your library?")
              [ "Top"; "Bottom" ]
              (fun i -> moves ~top:(i = 0) Library [ obj.id ]);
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
              sprintf "Flickered %s" (Cr_object.physical_name obj))
            else sprintf "Exiled %s" (Cr_object.physical_name obj)
          | None -> "Target left battlefield"))
    | Move_matching { from_zone; filter; destination } ->
      let victims =
        match from_zone with
        | `Battlefield -> matching filter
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
      record count;
      let noun =
        match from_zone, filter with
        | `Graveyards _, _ -> "card"
        | `Battlefield, Has_type Creature -> "creature"
        | `Battlefield, _ -> "permanent"
      in
      sprintf "%s %d %s(s)" action count noun
    | Choose_cards { who; from_zone; filter; min; max; destination; prompt; decline } ->
      let filter =
        match destination with
        | `Battlefield -> Object_filter.And [ Permanent; filter ]
        | `Hand | `Library_top | `Library_bottom -> filter
      in
      let count = ref 0 in
      let choose_for seat =
        let owner = player t seat in
        let ids =
          match from_zone with
          | `Battlefield -> List.map (matching filter) ~f:(fun obj -> obj.id)
          | `Hand -> List.filter owner.hand ~f:(matches_card filter)
          | `Hand_or_graveyard -> List.filter (owner.hand @ owner.graveyard) ~f:(matches_card filter)
        in
        let finish picks =
          count := !count + List.length picks;
          match destination with
          | `Battlefield ->
            enter_battlefield_together t (List.map picks ~f:(fun id -> obj_exn t id, seat))
          | `Hand -> moves Hand picks
          | `Library_top -> moves Library (List.rev picks)
          | `Library_bottom -> moves ~top:false Library picks
        in
        let max = Option.value max ~default:(List.length ids) in
        match decline, ids with
        | Some label, _ :: _ ->
          let options =
            List.map ids ~f:(fun id ->
              let obj = obj_exn t id in
              match from_zone with
              | `Hand -> Cr_object.physical_name obj
              | `Battlefield | `Hand_or_graveyard ->
                sprintf
                  "%s (#%d, %s)"
                  (Cr_object.physical_name obj)
                  (Ids.Card_instance_id.to_int id)
                  (Sexp.to_string (Zone.sexp_of_t obj.zone)))
          in
          choose_one t seat prompt (options @ [ label ]) (fun i ->
            finish (Option.to_list (List.nth ids i)))
        | None, _ | Some _, [] -> choose_cards t seat prompt ~min ~max ids finish
      in
      for_players t (recipients who) ~f:choose_for;
      after_choice t (fun () -> record !count);
      source_name
    | Sacrifice_choice { who; filter; count } ->
      (* CR 101.4b. Unlike cards discarded from a hand, these choices are public.
         Each player sees earlier choices before any of the permanents leave. *)
      let rec collect announced victims = function
        | [] ->
          record (List.length victims);
          sacrifice_together t (List.rev_map victims ~f:(obj_exn t))
        | (seat, n) :: rest ->
          let ids =
            List.filter_map (matching filter) ~f:(fun obj ->
              Option.some_if (Seat.equal (Map.find_exn eval obj.id).controller seat) obj.id)
          in
          let question = question_with_prior announced "Choose a permanent to sacrifice" in
          choose_cards t seat question ~min:n ~max:n ids (function
            | [] -> collect announced victims rest
            | picks ->
              let names = String.concat ~sep:", " (List.map picks ~f:public_permanent) in
              let notice = sprintf "%s chose %s to sacrifice." (Seat.to_string seat) names in
              collect (notice :: announced) (List.rev_append picks victims) rest)
      in
      collect [] [] (amounts who count);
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
            let counter () =
              if cant_be_countered t target_item
              then target_item.card_name ^ " cannot be countered"
              else (
                record ~controller:caster 1;
                t.stack <- List.filter t.stack ~f:(fun s -> not (Ids.Stack_item_id.equal s.stack_id sid));
                (match target_item.kind with
                 | Spell { plan = { obj_id; _ }; is_copy = false; _ } -> move Graveyard obj_id
                 | _ -> ());
                let counter_spell_id =
                  match t.resolving_stack_context with
                  | Some { resolving = { kind = Spell _; origin_stack_id; _ }; _ } -> Some origin_stack_id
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
            in
            let payment =
              Option.bind unless_pay ~f:(fun amount ->
                let tax = number amount in
                Option.map
                  (solve_mana_cost t caster (Cr_mana_cost.make ~generic:tax []))
                  ~f:(fun plan -> tax, plan))
            in
            (match payment with
             | None -> counter ()
             | Some (tax, plan) ->
               choose_one
                 t
                 caster
                 source_name
                 [ sprintf "Pay {%d}" tax; "Decline" ]
                 (fun i ->
                   if i = 0 then execute_payment_plan t caster plan else ignore (counter () : string));
               "Awaiting payment choice"))
       | _ -> "No target spell")
    | Create_token { who; token; count } ->
      let total =
        List.sum (module Int) (amounts who count) ~f:(fun (controller, n) ->
          Fn.apply_n_times ~n (fun () -> ignore (create_token t ~controller token : Cr_object.t)) ();
          n)
      in
      record total;
      sprintf "Created %d %s token(s)" total (token_label token)
    | Create_copy { who; base_pt } ->
      let face = copiable_face () in
      let face =
        Option.value_map base_pt ~default:face ~f:(fun (p, t) ->
          Printed_characteristics.with_power_toughness face p t)
      in
      List.iter (recipients who) ~f:(fun controller ->
        ignore (create_token_copy t ~controller face : Cr_object.t));
      source_name
    | Search_library { who; filter; to_zone; to_top; tapped; count; reveal; optional } ->
      let found = ref 0 in
      let search seat =
        let library = player t seat in
        let eligible id =
          matches_card filter id && ((not (Zone.equal to_zone Battlefield)) || matches_card Permanent id)
        in
        let matches = List.filter library.library ~f:eligible in
        let finish picks =
          found := !found + List.length picks;
          if reveal then List.iter picks ~f:(fun id -> (obj_exn t id).visibility <- Public);
          (match to_zone with
           | Library ->
             conceal_reordered_cards t picks;
             library.library <- remaining library.library picks
           | Battlefield ->
             enter_battlefield_together
               t
               ~force_tapped:tapped
               (List.map picks ~f:(fun id -> obj_exn t id, seat))
           | (Hand | Graveyard | Exile) when reveal ->
             (* The identity of a revealed card is known for commander replacements.
                Its owner also orders simultaneous graveyard arrivals. *)
             move_revealed_cards t (List.map picks ~f:(fun id -> obj_exn t id, to_zone))
           | Hand | Graveyard | Exile -> moves to_zone picks
           | Command | Stack | Outside_game -> invalid_arg "Invalid search destination");
          (* Entry replacements can suspend the search again. Shuffle exactly once, after every entry and
             before the next effect. *)
          after_choice t (fun () ->
            let shuffled = shuffled_library t library.library in
            library.library
            <- (if not (Zone.equal to_zone Library)
                then shuffled
                else if to_top
                then picks @ shuffled
                else shuffled @ picks))
        in
        let land_search =
          match filter with
          | Object_filter.Has_type Land -> true
          | And fs -> List.mem fs (Has_type Land) ~equal:Object_filter.equal
          | _ -> false
        in
        let single =
          count = 1 && (not (List.is_empty matches)) && (land_search || Zone.equal to_zone Battlefield)
        in
        let search () =
          if single
          then (
            let header =
              if land_search && Zone.equal to_zone Battlefield
              then "Search for a land"
              else "Search your library"
            in
            let options = List.map matches ~f:(fun id -> Cr_object.physical_name (obj_exn t id)) in
            (* CR 701.19b. Declining to search differs from searching, failing to find, and shuffling. *)
            let choices = options @ if Object_filter.equal filter Any then [] else [ "Fail to find" ] in
            choose_one
              t
              seat
              header
              (if optional then choices @ [ "Decline" ] else choices)
              (fun i -> if i < List.length choices then finish (Option.to_list (List.nth matches i))))
          else (
            let min = if Object_filter.equal filter Any then count else 0 in
            let header =
              if count = 1 || Zone.equal to_zone Hand || Zone.equal to_zone Graveyard
              then "Search your library"
              else Action.Prompt_kind.multi_card_search_header
            in
            choose_cards t seat header ~min ~max:count matches finish)
        in
        if optional && not single
        then choose_one t seat source_name [ "Search"; "Decline" ] (fun i -> if i = 0 then search ())
        else search ()
      in
      for_players t (recipients who) ~f:search;
      after_choice t (fun () -> record !found);
      source_name
    | Exile_impulse { count; duration; free_cast } ->
      let top = List.take p.library count in
      moves Exile top;
      after_choice t (fun () ->
        record (List.length top);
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
              ~stack_exit:Normal)));
      sprintf "Impulse-exiled %d card(s)" (List.length top)
    | Grant_play_permission { cards; lands; duration; free_cast; stack_exit } ->
      (match cards with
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
             then grant_card t ~player:obj.owner ~lands ~zone:Exile obj ~duration ~free_cast ~stack_exit)));
      source_name
    | Schedule_delayed_trigger { step; whose; controller = who; source_zone; label; body } ->
      let obj = obj_exn t source_id in
      (* CR 400.7e. A leaves trigger can refer to the immediate destination object, but never to a card
         that has left that zone and returned. *)
      let eligible =
        Option.value_map source_zone ~default:true ~f:(fun zone ->
          Zone.equal obj.zone zone
          && (same_source ()
              || Option.exists last_known ~f:(fun info -> Timestamp.equal info.became obj.timestamp)))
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
            ~delay:(step, whose, source_zone)
            (Core body)));
      source_name
    | Add_counters { target = who; kind; count } ->
      let n = number count in
      let objects = permanents who in
      add_counters t objects kind n;
      record (n * List.length objects);
      (match who, objects with
       | Matching Self, _ -> sprintf "Added %d counter(s) to %s" n source_name
       | Target _, [ obj ] -> sprintf "Added %d counter(s) to %s" n (Cr_object.physical_name obj)
       | _ -> source_name)
    | Add_player_counters (who, kind, count) ->
      let changed =
        List.sum (module Int) (recipients who) ~f:(fun seat ->
          let player = player t seat in
          let n = value_for (Some seat) count in
          let before =
            match kind with
            | `Rad -> player.rad_counters
            | `Experience -> player.experience_counters
          in
          let after = Int.max 0 (before + n) in
          (match kind with
           | `Rad -> player.rad_counters <- after
           | `Experience -> player.experience_counters <- after);
          Int.abs (after - before))
      in
      record changed;
      source_name
    | Tap_or_untap { target = who; action; up_to } ->
      let ids = List.map (permanents who) ~f:(fun obj -> obj.id) in
      let apply picks =
        List.iter picks ~f:(fun id ->
          let obj = obj_exn t id in
          match action with
          | `Tap -> obj.tapped <- true
          | `Untap -> untap_permanent t obj
          | `Remove_from_combat_and_untap ->
            remove_from_combat t id;
            untap_permanent t obj)
      in
      (match up_to with
       | None -> apply ids
       | Some max ->
         let action =
           match action with
           | `Tap -> "Tap"
           | _ -> "Untap"
         in
         choose_cards t controller (sprintf "%s up to %d permanents" action max) ~min:0 ~max ids apply);
      (match who, action with
       | Matching Self, `Untap -> "Untapped " ^ source_name
       | _ -> source_name)
    | Apply_continuous { target = who; mods; duration } ->
      let group =
        List.fold (permanents who) ~init:Ids.Card_instance_id.Map.empty ~f:(fun members obj ->
          Map.set members ~key:obj.id ~data:obj.timestamp)
      in
      let modifications = List.map mods ~f:(concrete_mod ~value) in
      List.iter modifications ~f:(fun modification ->
        add_continuous
          t
          ~source_id:(Some source_id)
          ~source_controller:controller
          ~duration
          ~filter:(Resolved_group group)
          ~modification);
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
       | Exchange _, Some (Permanent left), [ Permanent right ] ->
         let a = Map.find_exn eval left
         and b = Map.find_exn eval right in
         if (not (Seat.equal a.controller b.controller))
            && List.exists a.types ~f:(List.mem b.types ~equal:Card.Card_type.equal)
         then (
           transfer [ left, b.controller; right, a.controller ];
           summary := sprintf "Exchanged control of %s and %s" a.name b.name)
         else summary := "No matching permanent to exchange"
       | Exchange _, _, _ -> summary := "No matching permanent to exchange"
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
      let add player symbol n = Mana_pool.add ~retention player.mana_pool symbol n in
      (match mana with
       | Fixed symbol -> add p symbol n
       | Any_color ->
         choose_one t controller source_name (List.map Card.Color.all ~f:Card.Color.to_symbol) (fun i ->
           add p (Color (List.nth_exn Card.Color.all i)) n)
       | Chosen_player symbol ->
         let seats = alive_seats t in
         choose_one t controller source_name (List.map seats ~f:Seat.to_string) (fun i ->
           add (player t (List.nth_exn seats i)) symbol n)
       | Split (a, b) ->
         let label color amount = sprintf "%d {%s}" amount (Card.Color.to_symbol color) in
         let options =
           List.init (n + 1) ~f:(fun i ->
             if i = 0 then label a n else if i = n then label b n else label a (n - i) ^ ", " ^ label b i)
         in
         if n > 0
         then
           choose_one
             t
             controller
             (sprintf
                "%s: Choose %d mana ({%s}/{%s})"
                source_name
                n
                (Card.Color.to_symbol a)
                (Card.Color.to_symbol b))
             options
             (fun i ->
               add p (Color a) (n - i);
               add p (Color b) i));
      sprintf "Added %d mana" n
    | Additional_land_drops n ->
      p.extra_land_drops_this_turn <- p.extra_land_drops_this_turn + Int.max 0 n;
      sprintf "Granted %d additional land play%s this turn" n (if n = 1 then "" else "s")
    | Prevent_damage `All_combat ->
      t.combat.prevent_all_combat_damage <- true;
      "Prevent combat damage this turn"
    | Prevent_life_gain who ->
      List.iter (recipients (Each who)) ~f:(fun s -> (player t s).cant_gain_life_this_turn <- true);
      source_name
    | Extra_turn who ->
      List.iter (recipients who) ~f:(fun s -> t.extra_turns <- s :: t.extra_turns);
      source_name
    | Extra_combat ->
      t.extra_combats <- t.extra_combats + 1;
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
    | Roll_die sides ->
      record (Splittable_random.int t.rng ~lo:1 ~hi:sides);
      source_name
    | Set_max_hand_size limit ->
      p.hand_size_rule <- Some (next_ts t, limit);
      source_name
    | Shuffle ->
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
             ignore)
       | Top_card _ ->
         Option.iter target_player ~f:(fun s ->
           Option.iter (List.hd (player t s).library) ~f:(fun id ->
             choose_one
               t
               controller
               (source_card_name () ^ " — top card")
               [ Cr_object.physical_name (obj_exn t id) ]
               ignore))
       | Scry n | Surveil n ->
         let top, rest = split_n p.library n in
         let surveil =
           match look with
           | Surveil _ -> true
           | _ -> false
         in
         let header =
           if surveil
           then "Surveil — select cards for the graveyard, top first"
           else "Scry — select cards for the bottom in order"
         in
         choose_cards t controller header ~min:0 ~max:n top (fun picks ->
           order "Order remaining cards, top first" (remaining top picks) (fun keep ->
             if surveil then moves Graveyard (List.rev picks) else conceal_reordered_cards t picks;
             if List.length keep > 1 then conceal_reordered_cards t keep;
             p.library <- (keep @ rest @ if surveil then [] else picks)))
       | Choose_from_top { look; take; rest = destination } ->
         let top, rest = split_n p.library look in
         let finish picks =
           record (List.length picks);
           let left = remaining top picks in
           match destination with
           | `Graveyard ->
             move_cards
               t
               (List.map top ~f:(fun id ->
                  ( obj_exn t id
                  , if List.mem picks id ~equal:Ids.Card_instance_id.equal then Zone.Hand else Graveyard )))
           | `Bottom ->
             moves Hand picks;
             after_choice t (fun () ->
               order "Order remaining cards on the bottom" left (fun bottom ->
                 conceal_reordered_cards t bottom;
                 p.library <- rest @ bottom))
         in
         if List.is_empty top
         then finish []
         else if take = 1
         then (
           let options = List.map top ~f:(fun id -> Cr_object.physical_name (obj_exn t id)) in
           choose_one
             t
             controller
             (source_card_name () ^ " — put one card into your hand")
             options
             (fun i -> finish [ List.nth_exn top i ]))
         else
           choose_cards
             t
             controller
             (sprintf "Put %d cards into your hand" take)
             ~min:take
             ~max:take
             top
             finish
       | Reorder_top { count; may_shuffle } ->
         let top, rest = split_n p.library count in
         let finish ids =
           if List.length ids > 1 then conceal_reordered_cards t ids;
           p.library <- ids @ rest;
           if may_shuffle
           then
             choose_one t controller source_name [ "Keep order"; "Shuffle" ] (fun i ->
               if i = 1 then p.library <- shuffled_library t p.library)
         in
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
             (fun i -> finish (List.nth_exn orders i)))
         else order "Order the top cards, top first" top finish);
      source_name
    | Transform method_ ->
      let obj = obj_exn t source_id in
      if source_present ()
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
            enter_battlefield_object t obj ~controller:obj.owner ();
            after_choice t (fun () -> advance_saga t obj))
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
        choose_cards
          t
          controller
          ("Pair with " ^ source_card_name () ^ "?")
          ~min:0
          ~max:1
          (List.filter candidates ~f:eligible)
          (List.iter ~f:(fun id ->
             source.paired_with <- Some id;
             (obj_exn t id).paired_with <- Some source_id)));
      source_name
    | Redirect ->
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
             let name id = Cr_object.name (obj_exn t id) in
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
                 if Set.mem repeated (name id)
                 then sprintf "%s (#%d)" (name id) (Ids.Card_instance_id.to_int id)
                 else name id
               | Stack_item id -> "Stack #" ^ Ids.Stack_item_id.to_string id
             in
             choose_one t controller "Choose a new target" (List.map candidates ~f:label) (fun i ->
               let changed = retarget t item (List.nth candidates i) in
               check_ward_trigger t ~caster:item.controller ~target:changed.target ~stack_id:sid;
               t.stack
               <- List.map t.stack ~f:(fun current ->
                    if Ids.Stack_item_id.equal current.stack_id sid
                    then changed
                    else (
                      (* CR 608.2h, 707.10. A pending Storm ability needs the last target even if the
                         spell is countered after redirection. *)
                      match current.kind with
                      | Triggered ({ subject = Some (Storm_spell spell); _ } as tr)
                        when Ids.Stack_item_id.equal spell.stack_id sid ->
                        { current with kind = Triggered { tr with subject = Some (Storm_spell changed) } }
                      | _ -> current))))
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
              ~result
              ~controller:active
              ~source_id
              ~source_name
              ~target:None
              ~chosen_x
              ~trigger_amount
              ~affected_seat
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
          sprintf
            "%s (#%d, %s)"
            (Cr_object.physical_name obj)
            (Ids.Card_instance_id.to_int id)
            (Sexp.to_string (Zone.sexp_of_t obj.zone)))
      in
      if not (List.is_empty ids)
      then
        choose_one
          t
          controller
          "Nahiri — attach Equipment to the soldier?"
          (options @ [ "Decline" ])
          (fun i ->
             Option.iter (List.nth ids i) ~f:(fun id ->
               attach_equipment t (obj_exn t id) (Some soldier.id)));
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
      choose_cards t controller "Put one card into your hand" ~min:1 ~max:1 top (fun hand ->
        moves Hand hand;
        after_choice t (fun () ->
          let rest = remaining top hand in
          choose_cards t controller "Put one card on the bottom" ~min:1 ~max:1 rest (fun bottom ->
            moves ~top:false Library bottom;
            List.iter (remaining rest bottom) ~f:(fun id ->
              move Exile id;
              grant_card
                t
                ~player:controller
                ~lands:true
                ~zone:Exile
                (obj_exn t id)
                ~duration:Until_end_of_turn
                ~free_cast:false
                ~stack_exit:Normal))));
      source_name
    | Approach_of_the_second_sun ->
      (* CR 707.10. A spell copy shares the original's ID here, but was never cast and has no physical
         card to put into a library. *)
      let card =
        match item with
        | Some { kind = Spell { plan = { obj_id; _ }; is_copy = false; _ }; _ } -> Some (obj_exn t obj_id)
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
        after_choice t (fun () ->
          Option.iter card ~f:(fun obj ->
            if Zone.equal obj.zone Library
            then (
              let owner = player t obj.owner in
              let top, rest = split_n (remaining owner.library [ obj.id ]) 6 in
              owner.library <- top @ (obj.id :: rest)));
          gain_life t controller 7 ~reason:source_name);
        source_name)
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
      after_choice t (fun () ->
        p.hexproof_this_turn <- true;
        let grant kw =
          add_eot_effect
            t
            ~source_id:(Some source_id)
            ~source_controller:controller
            ~filter:(Controlled_by You)
            ~modification:(Add_keyword kw)
        in
        grant Hexproof;
        if Option.is_some gift then grant Indestructible);
      source_name
    | Chaos_warp ->
      (match target with
       | Some (Permanent tid) ->
         (match find_obj t tid with
          | Some victim when Zone.equal victim.zone Battlefield ->
            let owner = victim.owner in
            move Library tid;
            after_choice t (fun () ->
              let op = player t owner in
              op.library <- shuffled_library t op.library;
              match op.library with
              | top_id :: _ ->
                let top = obj_exn t top_id in
                if matches_card Permanent top.id
                then (
                  report
                    (sprintf
                       "Chaos Warped %s into %s"
                       (Cr_object.physical_name victim)
                       (Cr_object.physical_name top));
                  enter_battlefield_object t top ~controller:owner ())
                else
                  report
                    (sprintf
                       "Chaos Warped %s (revealed nonpermanent %s)"
                       (Cr_object.physical_name victim)
                       (Cr_object.physical_name top))
              | [] -> report "Chaos Warped (empty library)");
            source_name
          | _ -> "Target left battlefield")
       | _ -> "No target")
    | Gifts_ungiven ->
      (match target with
       | Some (Player opp) ->
         let rec pick chosen =
           let ids =
             List.filter p.library ~f:(fun id ->
               not
                 (List.exists chosen ~f:(fun other ->
                    String.equal
                      (Cr_object.physical_name (obj_exn t id))
                      (Cr_object.physical_name (obj_exn t other)))))
           in
           let finish () =
             (* CR 701.20a. Reveal the completed search to every player through the opponent's choice and
                the move. Zone changes reset visibility. *)
             let found = List.rev chosen in
             List.iter found ~f:(fun id -> (obj_exn t id).visibility <- Public);
             let names = List.map found ~f:(fun id -> Cr_object.physical_name (obj_exn t id)) in
             if not (List.is_empty names) then report ("Revealed " ^ String.concat ~sep:", " names);
             choose_cards
               t
               opp
               "Gifts Ungiven — choose two for the graveyard"
               ~min:2
               ~max:2
               found
               (fun grave ->
                  move_revealed_cards
                    t
                    (List.map chosen ~f:(fun id ->
                       ( obj_exn t id
                       , if List.mem grave id ~equal:Ids.Card_instance_id.equal
                         then Zone.Graveyard
                         else Hand )));
                  after_choice t (fun () -> p.library <- shuffled_library t p.library))
           in
           if List.length chosen = 4
           then finish ()
           else
             choose_cards
               t
               controller
               "Gifts Ungiven — select another card or finish"
               ~min:0
               ~max:1
               ids
               (function
               | id :: _ -> pick (id :: chosen)
               | [] -> finish ())
         in
         pick []
       | _ -> ());
      source_name
    | Promise_of_loyalty ->
      (* CR 101.4b, 701.21a. Controllers announce their keepers in turn order. All other creatures are
         sacrificed in one event. *)
      let rec collect announced choices = function
        | [] ->
          List.iter choices ~f:(fun (keep, _) ->
            add_counters t [ obj_exn t keep ] Vow 1;
            t.active_effects
            <- { id = next_eff_id t
               ; source_id = Some source_id
               ; source_controller = controller
               ; timestamp = next_ts t
               ; duration = Permanent_indefinite
               ; filter = Specific keep
               ; modification = Cant_attack_seat controller
               ; from_static_ability = false
               }
               :: t.active_effects);
          sacrifice_together
            t
            (List.concat_map (List.rev choices) ~f:(fun (_, rest) -> List.map rest ~f:(obj_exn t)))
        | seat :: rest ->
          let ids =
            List.filter t.battlefield ~f:(fun id ->
              Option.exists (Map.find eval id) ~f:(fun ev ->
                Seat.equal ev.controller seat && Evaluated_characteristics.is_creature ev))
          in
          let question = question_with_prior announced "Choose a creature to keep" in
          choose_cards t seat question ~min:1 ~max:1 ids (function
            | [] -> collect announced choices rest
            | keep :: _ ->
              let notice = sprintf "%s kept %s." (Seat.to_string seat) (public_permanent keep) in
              collect (notice :: announced) ((keep, remaining ids [ keep ]) :: choices) rest)
      in
      collect [] [] (apnap_order_in_game t ~active:t.active_seat);
      source_name
    | Minds_aglow ->
      let rec join total = function
        | [] ->
          for_players t (apnap_order_in_game t ~active:t.active_seat) ~f:(fun s -> draw_cards t s total)
        | seat :: rest ->
          let sp = player t seat in
          let sources = untapped_mana_sources t seat in
          (* CR 106.4, 605.3a. Every smaller generic contribution is possible by leaving mana unspent.
             Retain only the selected plan. *)
          let max =
            Cr_mana.max_affordable_x
              ~pool:sp.mana_pool
              ~sources
              ~life_available:(payable_life sp)
              ~damage_loss:(mana_damage_loss t seat)
              ~cost:(Cr_mana_cost.make ~x_count:1 [])
              ()
          in
          let selected = ref None in
          let validate n =
            match solve_mana_cost t seat (Cr_mana_cost.make ~generic:n []) with
            | None -> Error "Cannot pay the chosen contribution"
            | Some plan ->
              selected := Some plan;
              Ok ()
          in
          choose_one
            ~validate
            t
            seat
            (sprintf "Join forces — %d contributed" total)
            (List.init (max + 1) ~f:(fun n -> sprintf "Pay {%d}" n))
            (fun n ->
              execute_payment_plan t seat (Option.value_exn !selected);
              join (total + n) rest)
      in
      join 0 (apnap_order_in_game t ~active:controller);
      source_name
    | Starfall_invocation ->
      Option.iter gift ~f:(draw_one t);
      after_choice t (fun () ->
        let victims =
          List.filter_map t.battlefield ~f:(fun id ->
            Option.some_if
              (Option.exists (Map.find eval id) ~f:Evaluated_characteristics.is_creature)
              (obj_exn t id))
        in
        ignore (destroy_permanents t victims : int);
        if Option.is_some gift
        then
          after_choice t (fun () ->
            let ids =
              List.filter_map victims ~f:(fun obj ->
                Option.some_if
                  ((not obj.is_token)
                   && matches_card (Has_type Creature) obj.id
                   && List.mem p.graveyard obj.id ~equal:Ids.Card_instance_id.equal)
                  obj.id)
            in
            choose_cards
              t
              controller
              "Return a creature destroyed this way"
              ~min:1
              ~max:1
              ids
              (List.iter ~f:(fun id ->
                 let obj = obj_exn t id in
                 enter_battlefield_object t obj ~controller ()))));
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
      let selected = ref [] in
      let announced = ref [] in
      for_players t (apnap_order_in_game t ~active:t.active_seat) ~f:(fun seat ->
        let header =
          String.concat ~sep:"\n" (List.rev ("Kwain — draw a card and gain 1 life?" :: !announced))
        in
        choose_one t seat header [ "Draw"; "Decline" ] (fun i ->
          announced
          := sprintf "%s %s" (Seat.to_string seat) (if i = 0 then "chose to draw." else "declined.")
             :: !announced;
          if i = 0 then selected := seat :: !selected));
      after_choice t (fun () ->
        let recipients = ref [] in
        for_players t (List.rev !selected) ~f:(fun seat ->
          let before = (player t seat).cards_drawn_this_turn in
          draw_one t seat;
          after_choice t (fun () ->
            if (player t seat).cards_drawn_this_turn > before then recipients := seat :: !recipients));
        after_choice t (fun () ->
          List.iter (List.rev !recipients) ~f:(fun seat ->
            gain_life t seat 1 ~reason:(source_card_name ()))));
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
            sprintf "Suspected and goaded %s" (Cr_object.physical_name o)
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
  resolve
    ~result:(ref None)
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
;;

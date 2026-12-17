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

let is_true_basic_land (o : Card.Oracle_card.t) =
  match String.lowercase (String.strip o.name) with
  | "plains"
  | "island"
  | "swamp"
  | "mountain"
  | "forest"
  | "wastes"
  | "snow-covered plains"
  | "snow-covered island"
  | "snow-covered swamp"
  | "snow-covered mountain"
  | "snow-covered forest"
  | "snow-covered wastes" -> true
  | _ -> false
;;

let add_eot_effect t ~source_id ~source_controller ~filter ~modification =
  let id = next_eff_id t in
  add_effects t
    [ { id
      ; source_id
      ; source_controller
      ; timestamp = next_ts t
      ; duration = Until_end_of_turn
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

let discard_from_hands t seats n =
  discard_together t (List.map seats ~f:(fun s -> s, n, (player t s).hand))
;;

let pendant_land t seat =
  draw_one t seat;
  after_choice t (fun () ->
    let lands = List.filter_map (player t seat).hand ~f:(fun id ->
      let obj = obj_exn t id in
      Option.some_if (Card.Oracle_card.is_land obj.oracle) obj) in
    if not (List.is_empty lands) then (
      let options = List.map lands ~f:(fun obj -> obj.oracle.name) @ [ "Decline" ] in
      choose_one t seat "Pendant of Prosperity — put a land onto the battlefield?" options (fun i ->
        Option.iter (List.nth lands i) ~f:(fun obj ->
          enter_battlefield_object t obj ~controller:seat ~aura_target:None ()))))
;;

(* An uncounterable spell is still a legal target. Check protection at
   resolution and continue with any other instructions on the counterspell. *)
let cant_be_countered t (item : stack_item) =
  match item.kind with
  | Triggered _ | Activated _ -> false
  | Spell { obj_id; _ } ->
    let face = Cr_object.current_face (obj_exn t obj_id) in
    List.mem (lookup_def t face).statics Cant_be_countered ~equal:Dsl.Static_def.equal
    || (Card.Oracle_card.is_creature face &&
        has_active_static t ~controller:item.controller (function
          | Uncounterable_creatures None -> true
          | Uncounterable_creatures (Some n) ->
            power_outside_battlefield t ~controller:item.controller face >= n
          | _ -> false))
;;

(* Summaries supply their own noun, including for explicitly named tokens. *)
let token_label (token : Dsl.Token_spec.t) =
  String.chop_suffix_if_exists token.name ~suffix:" Token"
;;

let rec resolve_effect
  ?item
  t
  ~(controller : Seat.t)
  ~(source_id : Ids.Card_instance_id.t)
  ~(source_name : string)
  ~(target : Action.Target.t option)
  ~(x_value : int)
  ~(trigger_amount : int)
  ~(affected_seat : Seat.t option)
  (eff : Dsl.Effect.t)
  : string
  =
  let eval = evaluate_battlefield t in
  let p = player t controller in
  let choice = Option.value_map item ~default:No_choice ~f:(fun item -> item.choice) in
  let selected = additional_targets choice in
  (* CR 113.7a: abilities survive their sources. Only instructions acting
     on the original source require that object still to be present. *)
  let source = Option.bind item ~f:ability_source in
  let last_known = Option.bind source ~f:(fun s -> s.last_known) in
  let same_source () = Option.value_map source ~default:true ~f:(same_source_object t) in
  let source_present ?(include_phased = false) () =
    let obj = obj_exn t source_id in
    same_source () && Zone.equal obj.zone Battlefield && (include_phased || not obj.phased_out)
  in
  let source_counter_map () =
    match last_known with
    | Some info -> info.counters
    | None -> (obj_exn t source_id).counters
  in
  let source_counters kind =
    Option.value (Map.find (source_counter_map ()) kind) ~default:0
  in
  (* CR 119.9–10, 120.3f. One instruction dealing damage simultaneously
     gives one lifelink gain, even across players and permanents. A new
     instruction (including another resolution) starts a fresh total. *)
  let damage_many ?(name = source_name) targets amount =
    (* CR 702.2e, 702.15c–d. Use the departed source's characteristics,
       or the spell's own keywords when the source is on the stack. *)
    let ev = match last_known with
      | Some info -> info.characteristics
      | None -> Map.find eval source_id
    in
    let has kw =
      match ev, item with
      | Some ev, _ -> Evaluated_characteristics.has_keyword ev kw
      | None, Some { kind = Spell _; _ } ->
        let face = Cr_object.current_face (obj_exn t source_id) in
        List.exists face.keywords ~f:(fun k ->
          Cr_keyword.equal kw (Cr_keyword.of_protocol_keyword k))
        || List.mem (lookup_def t face).extra_keywords kw ~equal:Cr_keyword.equal
      | _ -> false
    in
    let source_controller = Option.value_map ev ~default:controller ~f:(fun ev -> ev.controller) in
    let deathtouch = has Deathtouch in
    let lifelink = has Lifelink in
    let packet_source = Option.some_if (same_source ()) source_id in
    let effects = ref [] in
    let on_prevented sfx = effects := List.rev_append sfx !effects in
    let dealt = List.sum (module Int) targets ~f:(fun target ->
      deal_damage t ~source_id:packet_source ~source_controller ~source_name:name ~target ~amount
        ~is_combat:false ~deathtouch ~on_prevented ())
    in
    if dealt > 0 && lifelink then
      gain_life t source_controller dealt ~reason:(name ^ " lifelink");
    if not (List.is_empty !effects) then damage_side_effects t (List.rev !effects);
    dealt
  in
  let damage ?name target amount = damage_many ?name [ target ] amount in
  let damage_players ?name seats n =
    ignore (damage_many ?name (List.map seats ~f:(fun seat -> Action.Target.Player seat)) n : int)
  in
  let creature_targets ~include_controller =
    Map.fold_right eval ~init:[] ~f:(fun ~key:id ~data:ev acc ->
      if Evaluated_characteristics.is_creature ev && include_controller ev.controller
      then Action.Target.Permanent id :: acc
      else acc)
  in
  let report text =
    Option.iter t.resolving_stack_context ~f:(fun context -> context.final_summary <- Some text)
  in
  let gift = match choice with Promised_gift s -> Some s | _ -> None in
  let transfer changes =
    grant_control t ~source_id ~source_controller:controller ~duration:Permanent_indefinite changes
  in
  let moves ?(top = true) zone ids =
    move_cards t ~to_top:top (List.map ids ~f:(fun id -> obj_exn t id, zone))
  in
  let move zone id = moves zone [ id ] in
  let return_to_hand (obj : Cr_object.t) =
    move Hand obj.id;
    if obj.is_commander then after_choice t (fun () ->
      report (sprintf "Returned %s to %s" obj.oracle.name (Zone.to_string obj.zone)))
  in
  let wipe ~exile victims =
    if exile then (
      moves Exile (List.map victims ~f:(fun (obj : Cr_object.t) -> obj.id));
      List.length victims)
    else destroy_permanents t victims
  in
  let remaining ids selected =
    List.filter ids ~f:(fun id -> not (List.mem selected id ~equal:Ids.Card_instance_id.equal))
  in
  let order header ids f =
    let n = List.length ids in
    if n <= 1 then f ids else choose_cards t controller header ~min:n ~max:n ids f
  in
  let draw = draw_cards t controller in
  let discard n ids = discard_together t [ controller, n, ids ] in
  let search zone max ids =
    choose_cards t controller "Search your library" ~min:0 ~max ids (fun picks ->
      moves zone picks;
      after_choice t (fun () -> p.library <- shuffled_library t p.library))
  in
  match eff with
  | Nop -> "Resolved"
  | Sequence effs ->
    let rec run = function
      | [] -> ()
      | e :: rest ->
        ignore (resolve_effect ?item t ~controller ~source_id ~source_name ~target ~x_value
                  ~trigger_amount ~affected_seat e : string);
        if not (List.is_empty rest) then after_choice t (fun () -> run rest)
    in
    run effs;
    source_name
  | May optional_eff ->
    choose_one t controller source_name [ "Accept"; "Decline" ] (fun i ->
      if i = 0 then
        ignore (resolve_effect ?item t ~controller ~source_id ~source_name ~target ~x_value
                  ~trigger_amount ~affected_seat optional_eff : string));
    source_name
  | Look_at_hand ->
    (match target with
     | Some (Player s) ->
       let names = List.map (player t s).hand ~f:(fun id -> (obj_exn t id).oracle.name) in
       choose_one t controller ("Hand of " ^ Seat.to_string s)
         [ "Done — " ^ String.concat ~sep:", " names ] ignore
     | _ -> ());
    "Looked at hand"
  | Exile_all_gy ->
    moves Exile (List.concat_map (all_seats t) ~f:(fun seat -> (player t seat).graveyard));
    "Exiled all graveyards"
  | Toad_win ->
    (* CR 608.2h. Check the attacking object, even if the card has returned
       as a new permanent. The controller's hand is checked at resolution. *)
    let total = Map.fold (source_counter_map ()) ~init:0 ~f:(fun ~key:_ ~data n -> n + data) in
    if total >= 20 || List.length p.hand >= 20
    then (
      let outcome = Event.Game_outcome.Winner controller in
      t.outcome <- Some outcome;
      ignore (emit t (Game_ended { outcome }) : Ids.Event_seq.t));
    source_name
  | Map_land ->
    if Option.exists affected_seat ~f:(fun s -> land_count t s > land_count t controller)
    then (
      let ids = List.filter p.hand ~f:(fun id -> Card.Oracle_card.is_land (obj_exn t id).oracle) in
      choose_cards t controller "Put a land onto the battlefield?" ~min:0 ~max:1 ids
        (List.iter ~f:(fun id ->
           let obj = obj_exn t id in
           enter_battlefield_object t obj ~controller ~aura_target:None ())));
    source_name
  | Oath_land ->
    (match affected_seat, target with
     | Some active, Some (Player s)
       when (player t active).alive && (player t s).alive && land_count t s > land_count t active ->
       ignore (resolve_effect t ~controller:active ~source_id ~source_name ~target:None
         ~x_value ~trigger_amount ~affected_seat (May (Search_land_to_battlefield
          { basic_only = true; subtypes = None; tapped = false })) : string)
     | _ -> ());
    source_name
  | Yes_man_reward ->
    draw 2;
    after_choice t (fun () ->
      if source_present () then Cr_object.add_counters (obj_exn t source_id) Quest 1);
    source_name
  | Yes_man_soldiers ->
    let owner = (obj_exn t source_id).owner in
    if still_playing t owner then
      Fn.apply_n_times ~n:trigger_amount (fun () ->
        ignore (create_token t ~controller:owner Dsl.Token_spec.soldier_1_1_tapped : Cr_object.t)) ();
    source_name
  | Jeska_mana ->
    (match target with
     | Some (Player s) -> Mana_pool.add p.mana_pool (Color R) (List.length (player t s).hand)
     | _ -> ());
    source_name
  | Schedule_locust ->
    let obj = obj_exn t source_id in
    if Zone.equal obj.zone Graveyard
       && Option.exists last_known ~f:(fun info -> Timestamp.equal info.became obj.timestamp)
    then p.locust_returns <- (source_id, obj.timestamp) :: p.locust_returns;
    source_name
  | Denial_draw ->
    choose_one t controller source_name [ "Draw two"; "Draw one"; "Decline" ]
      (fun i -> draw (2 - i));
    source_name
  | Prevent_opponents_life_gain ->
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      (player t opp).cant_gain_life_this_turn <- true);
    "Opponents can't gain life this turn"
  | Repercussion_damage ->
    resolve_effect ?item t ~controller ~source_id ~source_name ~target ~x_value ~trigger_amount
      ~affected_seat (Deal_damage_to_affected_player trigger_amount)
  | Deal_damage_to_affected_player n ->
    (* The player is determined by the event. No targeting or ward check. *)
    (match affected_seat with
     | Some seat when (player t seat).alive ->
       resolve_effect ?item t ~controller ~source_id ~source_name ~target:(Some (Player seat))
         ~x_value ~trigger_amount ~affected_seat (Deal_damage_to_target n)
     | _ -> "No affected player")
  | Grant_menace ->
    (match target with
     | Some (Permanent id) ->
       add_eot_effect t ~source_id:(Some source_id) ~source_controller:controller
         ~filter:(Specific id) ~modification:(Add_keyword Menace)
     | _ -> ());
    source_name
  | Draw n ->
    let count = if n < 0 then trigger_amount else n in
    draw count;
    sprintf "Drew %d card(s)" (Int.max 0 count)
  | Additional_land_drops_this_turn n ->
    let count = Int.max 0 n in
    p.extra_land_drops_this_turn <- p.extra_land_drops_this_turn + count;
    sprintf "Granted %d additional land play%s this turn" count (if count = 1 then "" else "s")
  | Each_player_draws n ->
    for_players t (apnap_order_in_game t ~active:t.active_seat) ~f:(fun s -> draw_cards t s n);
    sprintf "Each player drew %d card(s)" n
  | Target_player_draws n ->
    let dst =
      match target with
      | Some (Player s) -> s
      | _ -> controller
    in
    draw_cards t dst n;
    sprintf "%s drew %d card(s)" (Seat.to_string dst) n
  | Gain_life_x ->
    gain_life t controller x_value ~reason:source_name;
    sprintf "Gained %d life" x_value
  | Draw_x ->
    draw x_value;
    sprintf "Drew %d card(s)" (Int.max 0 x_value)
  | Each_player_draws_x ->
    let n = Int.max 0 x_value in
    for_players t (apnap_order_in_game t ~active:t.active_seat) ~f:(fun s -> draw_cards t s n);
    sprintf "Each player drew %d card(s)" n
  | Gain_life n ->
    let amt =
      if n = -1
      then p.spells_cast_this_turn (* Aetherflux Reservoir *)
      else if n = -2
      then trigger_amount (* Exquisite Blood *)
      else n
    in
    gain_life t controller amt ~reason:source_name;
    sprintf "Gained %d life" amt
  | Lose_life n ->
    let amt =
      if n = -2
      then List.length p.hand (* Castle Locthwain *)
      else if n < 0
      then trigger_amount
      else n
    in
    let victim =
      match affected_seat with
      | Some s -> s
      | None -> controller
    in
    lose_life t victim amt ~reason:source_name ();
    sprintf "%s lost %d life" (Seat.to_string victim) amt
  | Target_player_loses_life n ->
    let dst =
      match target with
      | Some (Player s) -> s
      | _ -> controller
    in
    lose_life t dst n ~reason:source_name ();
    sprintf "%s lost %d life" (Seat.to_string dst) n
  | Target_opp_loses_life n ->
    let amt = if n = -2 then trigger_amount else n in
    let victim =
      match target, affected_seat with
      | Some (Player s), _ -> Option.some_if (player t s).alive s
      | _, Some s -> Option.some_if ((player t s).alive && not (Seat.equal s controller)) s
      | _ -> None
    in
    (match victim with
     | Some opp ->
       lose_life t opp amt ~reason:source_name ();
       sprintf "%s lost %d life" (Seat.to_string opp) amt
     | None -> "No opponent")
  | Each_opp_loses_life n ->
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      lose_life t opp n ~reason:source_name ());
    sprintf "Each opponent lost %d life" n
  | Each_player_takes_damage n ->
    damage_players (apnap_order_in_game t ~active:t.active_seat) n;
    sprintf "Each player took %d damage" n
  | Drain_each_opponent n ->
    let total_lost = ref 0 in
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      if (player t opp).alive
      then (
        let before = (player t opp).life in
        lose_life t opp n ~reason:source_name ();
        total_lost := !total_lost + Int.max 0 (before - (player t opp).life)));
    if !total_lost > 0 then gain_life t controller !total_lost ~reason:source_name;
    sprintf "Drained %d total life" !total_lost
  | Drain_affected_player n ->
    (match affected_seat with
     | Some victim when (player t victim).alive && not (Seat.equal victim controller) ->
       let before = (player t victim).life in
       lose_life t victim n ~reason:source_name ();
       let lost = Int.max 0 (before - (player t victim).life) in
       if lost > 0 then gain_life t controller n ~reason:source_name;
       sprintf "Drained %s for %d" (Seat.to_string victim) n
     | _ -> "No affected opponent")
  | Deal_damage_to_target 2 when String.equal source_name "Forked Bolt"
                                 && (match choice with Additional_targets _ -> true | _ -> false) ->
    ignore (damage_many (Option.to_list target @ selected) 1 : int);
    source_name
  | Deal_damage_to_target n ->
    let amt = if n < 0 then trigger_amount else n in
    (match target with
     | Some tgt -> sprintf "Dealt %d damage" (damage tgt amt)
     | None -> "No legal target")
  | Deal_damage_each_opponent n ->
    damage_players (opponents_in_game t controller) n;
    sprintf "Dealt %d damage to each opponent" n
  | Deal_damage_each_opp_and_creatures n
  | Deal_damage_each_opp_creatures_and_planeswalkers n
  | Deal_damage_each_opp_creature n ->
    let include_players, include_planeswalkers =
      match eff with
      | Deal_damage_each_opp_creature _ -> false, false
      | Deal_damage_each_opp_creatures_and_planeswalkers _ -> true, true
      | _ -> true, false
    in
    let players =
      if include_players
      then List.map (opponents_in_game t controller) ~f:(fun s -> Action.Target.Player s)
      else []
    in
    let permanents = List.filter_map t.battlefield ~f:(fun id ->
      match Map.find eval id with
      | Some ev
        when not (Seat.equal ev.controller controller)
             && (Evaluated_characteristics.is_creature ev
                 || (include_planeswalkers && ev.is_planeswalker)) ->
        Some (Action.Target.Permanent id)
      | _ -> None)
    in
    ignore (damage_many (players @ permanents) n : int);
    (* Keep the prior event text when there was no opposing walker. The
       summary is part of the persisted replay's event digest. *)
    if include_planeswalkers
       && List.exists permanents ~f:(function
         | Permanent id -> (Map.find_exn eval id).is_planeswalker
         | Player _ | Stack_item _ -> false)
    then sprintf "Dealt %d damage to each opponent and their creatures and planeswalkers" n
    else if include_players then sprintf "Dealt %d damage to each opponent and their creatures" n
    else sprintf "Dealt %d damage to each opponent's creature" n
  | Deal_damage_each_creature n ->
    let targets = creature_targets ~include_controller:(fun _ -> true) in
    ignore (damage_many targets n : int);
    sprintf "Dealt %d damage to each creature" n
  | Destroy_target { cant_regenerate = _ } ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some victim when Zone.equal victim.zone Battlefield ->
          if destroy_permanent t victim ~bypass_indestructible:false ()
          then sprintf "Destroyed %s" victim.oracle.name
          else sprintf "%s is indestructible" victim.oracle.name
        | _ -> "Target left battlefield")
     | _ -> "No target")
  | Exile_target ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some victim when Zone.equal victim.zone Battlefield ->
          ignore (move_object_to_zone t victim ~to_zone:Exile () : Zone.t);
          sprintf "Exiled %s" victim.oracle.name
        | _ -> "Target left battlefield")
     | _ -> "No target")
  | Exile_target_and_gain_power_life ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid, Map.find eval tid with
        | Some victim, Some ev when Zone.equal victim.zone Battlefield ->
          let pow = Int.max 0 (Evaluated_characteristics.effective_power ev) in
          let victim_ctrl = ev.controller in
          ignore (move_object_to_zone t victim ~to_zone:Exile () : Zone.t);
          gain_life t victim_ctrl pow ~reason:source_name;
          sprintf
            "Exiled %s (%s gained %d life)"
            victim.oracle.name
            (Seat.to_string victim_ctrl)
            pow
        | _ -> "Target left battlefield")
     | _ -> "No target")
  | Exile_target_and_fetch_basic ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid, Map.find eval tid with
        | Some victim, Some ev when Zone.equal victim.zone Battlefield ->
          let victim_ctrl = ev.controller in
          ignore (move_object_to_zone t victim ~to_zone:Exile () : Zone.t);
          ignore
            (resolve_effect
               t
               ~controller:victim_ctrl
               ~source_id
               ~source_name
               ~target:None
               ~x_value:0
               ~trigger_amount:0
               ~affected_seat:None
               (Search_land_to_battlefield
                  { basic_only = true; subtypes = None; tapped = true })
             : string);
          sprintf "Exiled %s (controller fetched basic)" victim.oracle.name
        | _ -> "Target left battlefield")
     | _ -> "No target")
  | Destroy_target_and_give_token tok ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid, Map.find eval tid with
        | Some victim, Some ev when Zone.equal victim.zone Battlefield ->
          let victim_ctrl = ev.controller in
          ignore (destroy_permanent t victim ~bypass_indestructible:false () : bool);
          after_choice t (fun () -> ignore (create_token t ~controller:victim_ctrl tok : Cr_object.t));
          sprintf "Destroyed %s and gave %s token" victim.oracle.name (token_label tok)
        | _ -> "Target left battlefield")
     | _ -> "No target")
  | Exile_target_and_give_token tok ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid, Map.find eval tid with
        | Some victim, Some ev when Zone.equal victim.zone Battlefield ->
          let victim_ctrl = ev.controller in
          ignore (move_object_to_zone t victim ~to_zone:Exile () : Zone.t);
          after_choice t (fun () -> ignore (create_token t ~controller:victim_ctrl tok : Cr_object.t));
          sprintf "Exiled %s and gave %s token" victim.oracle.name (token_label tok)
        | _ -> "Target left battlefield")
     | _ -> "No target")
  | Bounce_target ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some victim when Zone.equal victim.zone Battlefield ->
          return_to_hand victim;
          sprintf "Returned %s to hand" victim.oracle.name
        | _ -> "Target left battlefield")
     | Some (Stack_item sid) ->
       (match List.find t.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id sid) with
        | Some item ->
          (match item.kind with
           | Spell { obj_id; is_copy = false; _ } -> move Hand obj_id
           | _ -> ());
          after_choice t (fun () ->
            t.stack <- List.filter t.stack ~f:(fun s -> not (Ids.Stack_item_id.equal s.stack_id sid)));
          sprintf "Returned %s from the stack" item.card_name
        | None -> "Target spell gone")
     | _ -> "No target")
  | Waker_choose_card ->
    let ids = List.take p.library 2 in
    let options = List.map ids ~f:(fun id -> (obj_exn t id).oracle.name) in
    choose_one t controller "Waker of Waves — put one card into your hand" options (fun chosen ->
      move_cards t (List.mapi ids ~f:(fun i id ->
        obj_exn t id, if i = chosen then Zone.Hand else Graveyard)));
    "Looked at the top two cards"
  | Tuck_target_to_library ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some victim when Zone.equal victim.zone Battlefield ->
          choose_one t victim.owner ("Put " ^ victim.oracle.name ^ " on top or bottom of your library?")
            [ "Top"; "Bottom" ] (fun i -> moves ~top:(i = 0) Library [ tid ]);
          "Owner chooses top or bottom"
        | _ -> "Target left battlefield")
     | _ -> "No target")
  | Hour_of_reckoning ->
    let victims = List.filter_map t.battlefield ~f:(fun id ->
      let obj = obj_exn t id in
      Option.some_if (not obj.is_token &&
        Option.exists (Map.find eval id) ~f:Evaluated_characteristics.is_creature) obj)
    in
    sprintf "Destroyed %d nontoken creatures" (destroy_permanents t victims)
  | Board_wipe_creatures { gain_life_per_destroyed; nonartifact_only; exile } ->
    let victims =
      List.filter_map t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some obj, Some ev
          when (not obj.phased_out)
               && Evaluated_characteristics.is_creature ev
               && ((not nonartifact_only)
                   || not (Evaluated_characteristics.is_artifact ev)) -> Some obj
        | _ -> None)
    in
    let count = wipe ~exile victims in
    if gain_life_per_destroyed && count > 0
    then after_choice t (fun () -> gain_life t controller count ~reason:source_name);
    sprintf "%s %d creature(s)" (if exile then "Exiled" else "Destroyed") count
  | Board_exile_by_type card_type ->
    let victims =
      List.filter_map t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some obj, Some ev
          when (not obj.phased_out)
               && List.mem ev.types card_type ~equal:Card.Card_type.equal -> Some obj
        | _ -> None)
    in
    moves Exile (List.map victims ~f:(fun obj -> obj.id));
    sprintf "Exiled %d permanent(s)" (List.length victims)
  | Bounce_attackers ->
    let attackers =
      List.filter t.battlefield ~f:(fun id ->
        attacking t id && not (obj_exn t id).phased_out
        && Option.exists (Map.find eval id) ~f:Evaluated_characteristics.is_creature)
    in
    moves Hand attackers;
    sprintf "Returned %d attacker(s)" (List.length attackers)
  | Mana_geyser ->
    let amount = Map.counti eval ~f:(fun ~key:id ~data:ev ->
      not (Seat.equal ev.controller controller)
      && Evaluated_characteristics.is_land ev
      && (obj_exn t id).tapped && not (obj_exn t id).phased_out)
    in
    Mana_pool.add p.mana_pool (Color R) amount;
    sprintf "Added %d red mana" amount
  | Board_bounce_nonland { opp_only; nonhistoric_only } ->
    let victims =
      List.filter_map t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some obj, Some ev
          when (not obj.phased_out)
               && (not (Evaluated_characteristics.is_land ev))
               && ((not opp_only) || not (Seat.equal ev.controller controller))
               && ((not nonhistoric_only)
                   || not (Evaluated_characteristics.is_historic ev)) -> Some obj
        | _ -> None)
    in
    move_cards t (List.map victims ~f:(fun obj -> obj, Zone.Hand));
    sprintf "Returned %d permanent(s)" (List.length victims)
  | Counter_target_spell { unless_pay; give_tokens; arcane_denial } ->
    (match target with
     | Some (Stack_item sid) ->
       (match List.find t.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id sid) with
        | None -> "Target spell already left stack"
        | Some target_item ->
          let paid_out =
            match unless_pay with
            | None -> false
            | Some tax ->
              let tc = target_item.controller in
              (match solve_mana_cost t tc (Cr_mana_cost.make ~generic:tax []) with
               | Some plan ->
                 choose_one t tc source_name [ sprintf "Pay {%d}" tax; "Decline" ] (fun i ->
                   if i = 0 then execute_payment_plan t tc plan
                   else ignore (resolve_effect t ~controller ~source_id ~source_name ~target
                     ~x_value ~trigger_amount ~affected_seat
                     (Counter_target_spell { unless_pay = None; give_tokens; arcane_denial }) : string));
                 true
               | None -> false)
          in
          if paid_out
          then
            "Awaiting payment choice"
          else (
            let protected = cant_be_countered t target_item in
            if not protected then (
              t.stack <- List.filter t.stack ~f:(fun s ->
                not (Ids.Stack_item_id.equal s.stack_id sid));
              (match target_item.kind with
               | Spell { obj_id; is_copy = false; _ } -> move Graveyard obj_id
               | _ -> ());
              let counter_spell_id =
                match t.resolving_stack_context with
                | Some { resolving = { kind = Spell _; origin_stack_id; _ }; _ } ->
                  Some origin_stack_id
                | _ -> None
              in
              ignore (emit t (Stack_countered_with_source
                { stack_id = target_item.origin_stack_id
                ; card_name = target_item.card_name
                ; countered_by = controller
                ; counter_spell_id }) : Ids.Event_seq.t));
            (match give_tokens with
             | Some (tok, cnt) ->
               Fn.apply_n_times
                 ~n:cnt
                 (fun () ->
                   ignore
                     (create_token t ~controller:target_item.controller tok : Cr_object.t))
                 ()
             | None -> ());
            if arcane_denial
            then (
              let tp = player t target_item.controller in
              tp.denial_draws <- (source_id, true) :: tp.denial_draws;
              p.denial_draws <- (source_id, false) :: p.denial_draws);
            if protected then target_item.card_name ^ " cannot be countered"
            else sprintf "Countered %s" target_item.card_name))
     | _ -> "No target spell")
  | Create_tokens { token; count; for_opponent } ->
    let dst =
      if for_opponent then
        (match target with Some (Player s) -> s | _ -> controller)
      else controller
    in
    Fn.apply_n_times
      ~n:count
      (fun () -> ignore (create_token t ~controller:dst token : Cr_object.t))
      ();
    sprintf "Created %d %s token(s)" count (token_label token)
  | Create_x_tokens token ->
    let n = Int.max 0 x_value in
    Fn.apply_n_times
      ~n
      (fun () -> ignore (create_token t ~controller token : Cr_object.t))
      ();
    sprintf "Created %d %s token(s)" n (token_label token)
  | Scry n | Surveil n ->
    let top, rest = split_n p.library n in
    let surveil = match eff with Surveil _ -> true | _ -> false in
    let header = if surveil then "Surveil — select cards for the graveyard, top first"
                 else "Scry — select cards for the bottom in order" in
    choose_cards t controller header ~min:0 ~max:n top (fun picks ->
      order "Order remaining cards, top first" (remaining top picks) (fun keep ->
        if surveil then moves Graveyard (List.rev picks)
        else conceal_reordered_cards t picks;
        if List.length keep > 1 then conceal_reordered_cards t keep;
        p.library <- keep @ rest @ (if surveil then [] else picks)));
    source_name
  | Mill_self n | Mill_target_player n ->
    let dst = match eff, target with
      | Mill_target_player _, Some (Player s) -> s
      | _ -> controller
    in
    let milled = List.take (player t dst).library n in
    mill t milled;
    (match eff with
     | Mill_self _ -> sprintf "Milled %d card(s)" (List.length milled)
     | _ -> sprintf "%s milled %d" (Seat.to_string dst) (List.length milled))
  | Each_opp_mills_hand_size ->
    let milled = List.concat_map (opponents_in_game t controller) ~f:(fun opp ->
      let op = player t opp in
      if op.alive then List.take op.library (List.length op.hand) else [])
    in
    mill t milled;
    "Each opponent milled equal to hand size"
  | Discard_self n ->
    discard n p.hand;
    source_name
  | Each_player_loots ->
    let seats = apnap_order_in_game t ~active:t.active_seat in
    for_players t seats ~f:(draw_one t);
    after_choice t (fun () -> discard_from_hands t seats 1);
    "Each player draws and discards"
  | Choose_loot { treasure } ->
    draw_one t controller;
    after_choice t (fun () -> discard 1 p.hand);
    if treasure then
      after_choice t (fun () ->
        ignore (create_token t ~controller Dsl.Token_spec.treasure : Cr_object.t));
    "Draw and discard"
  | Loot { draw = count; discard = n } ->
    draw count;
    after_choice t (fun () -> discard n p.hand);
    source_name
  | Thirst_for_knowledge ->
    draw 3;
    after_choice t (fun () ->
      let artifacts = List.filter p.hand ~f:(fun id ->
        let o = (obj_exn t id).oracle in
        face_has_type t o Artifact)
      in
      if List.is_empty artifacts then discard 2 p.hand
      else choose_one t controller source_name [ "Discard an artifact"; "Discard two cards" ]
        (fun i -> if i = 0 then discard 1 artifacts else discard 2 p.hand));
    source_name
  | Untap_lands n ->
    let ids = List.filter t.battlefield ~f:(fun id ->
      not (obj_exn t id).phased_out
      && Option.value_map (Map.find eval id) ~default:false ~f:Evaluated_characteristics.is_land)
    in
    choose_cards t controller "Untap up to three lands" ~min:0 ~max:n ids
      (List.iter ~f:(fun id -> untap_permanent t (obj_exn t id)));
    source_name
  | Tap_artifact_for_blue | Tap_other_for_colorless | Tap_creature_for_color | Give_colorless ->
    failwith "Mana activations must resolve during payment"
  | Crew _ | Animate_fumarole | Switch_power_toughness | Mantle_pump ->
    let apply modification =
      if source_present () then
        add_eot_effect t ~source_id:(Some source_id) ~source_controller:controller
          ~filter:(Specific source_id) ~modification
    in
    (match eff with
     | Crew _ -> apply (Add_type Creature); apply (Set_base_pt (4, 4))
     | Animate_fumarole ->
       apply (Set_types_and_subtypes { types = [ Land; Creature ]; subtypes = [ Creature_type "Elemental" ] });
       apply (Set_colors [ U; R ]);
       apply (Set_base_pt (1, 4))
     | Switch_power_toughness -> apply Switch_pt
     | _ -> apply (Modify_pt (2, 2)));
    "Updated characteristics until end of turn"
  | Return_controlled_land ->
    let lands =
      List.filter t.battlefield ~f:(fun id ->
        Option.exists (Map.find eval id) ~f:(fun ev ->
          Seat.equal ev.controller controller && Evaluated_characteristics.is_land ev
          && not (obj_exn t id).phased_out))
    in
    choose_cards t controller "Return a land you control to its owner's hand"
      ~min:1 ~max:1 lands (moves Hand);
    source_name
  | Return_land_to_hand ->
    if source_present () then move Hand source_id;
    "Returned land to hand"
  | Untap_enchanted ->
    let enchanted =
      match last_known with
      | None -> (obj_exn t source_id).attached_to
      | Some info ->
        Option.bind info.was_attached_to ~f:(fun (id, stamp) ->
          Option.some_if (Timestamp.equal stamp (obj_exn t id).timestamp) id)
    in
    Option.iter enchanted ~f:(fun id ->
      if Map.mem eval id then untap_permanent t (obj_exn t id));
    "Untapped enchanted creature"
  | Withdraw_attacker | Tap_enchanted_to_untap ->
    (match target with
     | Some (Permanent id) when Map.mem eval id ->
       let withdraw = Dsl.Effect.equal eff Withdraw_attacker in
       if not withdraw || attacking t id then (
         if withdraw then remove_from_combat t id;
         untap_permanent t (obj_exn t id))
     | _ -> ());
    "Untapped permanent"
  | Sacrifice_self ->
    (* CR 400.7, 701.21a. A returned permanent is a new object, and the
       ability's controller cannot sacrifice a permanent they no longer control. *)
    if source_present ()
       && Option.exists (Map.find eval source_id) ~f:(fun ev -> Seat.equal ev.controller controller)
    then sacrifice_together t [ obj_exn t source_id ];
    source_name
  | Sacrifice_former_wearer id ->
    (match target, Map.find eval id with
     | Some (Permanent _), Some ev when Seat.equal ev.controller controller ->
       ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard () : Zone.t)
     | _ -> ());
    "Grafted Wargear unattached"
  | Optional_equipment_draw | Nahiri_soldier | Nahiri_equipment ->
    let choice, ids, header =
      match eff with
      | Optional_equipment_draw -> Draw_optional, [], "Puresteel Paladin — draw a card?"
      | Nahiri_soldier ->
        let soldier = create_token t ~controller
            { Dsl.Token_spec.soldier_1_1_tapped with name = "Kor Soldier Token"; tapped = false
            ; subtypes = [ Creature_type "Kor"; Creature_type "Soldier" ] } in
        let ids = List.filter t.battlefield ~f:(fun id ->
          Option.exists (Map.find eval id) ~f:(fun ev ->
            Seat.equal ev.controller controller && List.mem ev.subtypes Equipment ~equal:Subtype.equal))
        in
        Attach_to_soldier soldier.id, ids, "Nahiri — attach Equipment to the soldier?"
      | _ ->
        let ids = List.filter (p.hand @ p.graveyard) ~f:(fun id ->
          List.mem (Dsl.lookup (obj_exn t id).oracle).subtypes Equipment ~equal:Subtype.equal)
        in
        Put_equipment, ids, "Nahiri — put Equipment onto the battlefield?"
    in
    let options =
      match choice with
      | Draw_optional -> [ "Draw a card"; "Decline" ]
      | _ -> List.map ids ~f:(fun id ->
          let o = obj_exn t id in
          sprintf "%s (#%d, %s)" o.oracle.name (Ids.Card_instance_id.to_int id)
            (Sexp.to_string (Zone.sexp_of_t o.zone))) @ [ "Decline" ]
    in
    if List.length options > 1 then
      choose_one t controller header options (fun i ->
        match choice, List.nth ids i with
        | Draw_optional, _ when i = 0 -> draw_one t controller
        | Attach_to_soldier tid, Some id -> attach_equipment t (obj_exn t id) (Some tid)
        | Put_equipment, Some id ->
          enter_battlefield_object t (obj_exn t id) ~controller ~aura_target:None ()
        | _ -> ());
    header
  | Nahiri_blade ->
    ignore (create_token t ~controller
      { Dsl.Token_spec.treasure with name = "Stoneforged Blade"; subtypes = [ Equipment ]
      ; keywords = [ Indestructible ] } : Cr_object.t);
    "Created Stoneforged Blade"
  | Transform_heliod ->
    let obj = obj_exn t source_id in
    if source_present () && Option.is_none obj.copy_of then (
      obj.refreshed_timestamp <- Some (next_ts t);
      obj.subtypes <- Creature_type "Phyrexian" :: obj.subtypes;
      obj.copy_of <- Some { obj.oracle with name = "Heliod, the Warped Eclipse"
        ; power = Some 4; toughness = Some 6; types = [ Enchantment; Creature ]
        ; mana_cost = Card.Mana_cost.make ~generic:2 [ W; U ] });
    "Transformed Heliod"
  | Transform_urabrask | Great_work_final ->
    let obj = obj_exn t source_id in
    let final = Dsl.Effect.equal eff Great_work_final in
    if final then p.great_work_access <- true;
    if source_present () && Bool.equal final (Option.is_some obj.copy_of) then (
      ignore (move_object_to_zone t obj ~to_zone:Exile () : Zone.t);
      if final then enter_battlefield_object t obj ~controller:obj.owner ~aura_target:None ()
      else (
        obj.copy_of <- Some { obj.oracle with name = "The Great Work"
          ; types = [ Enchantment ]; power = None; toughness = None; keywords = [] };
        enter_battlefield_object t obj ~controller:obj.owner ~override_types:[ Enchantment ] ~aura_target:None ();
        advance_great_work t obj));
    "Exiled and returned transformed"
  | Great_work_damage ->
    (match target with
     | Some (Player opp) ->
       let creatures = creature_targets ~include_controller:(Seat.equal opp) in
       ignore (damage_many ~name:"The Great Work" (Player opp :: creatures) 3 : int)
     | _ -> ());
    "Dealt 3 damage to opponent and their creatures"
  | Tezzeret_ultimate ->
    let ids = List.take p.library 10 in
    List.iter ids ~f:(fun id -> ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Exile () : Zone.t));
    List.iter ids ~f:(fun id ->
      let o = obj_exn t id in
      if Zone.equal o.zone Exile && face_has_type t o.oracle Artifact then (
        enter_battlefield_object t o ~controller ~aura_target:None ()));
    "Exiled ten and put artifacts onto the battlefield"
  | Untap_self ->
    if source_present () then untap_permanent t (obj_exn t source_id);
    "Untapped " ^ source_name
  | Aurelia_attack ->
    Map.iteri eval ~f:(fun ~key:id ~data:ev ->
      if Seat.equal ev.controller controller && Evaluated_characteristics.is_creature ev
      then untap_permanent t (obj_exn t id));
    t.extra_combats <- t.extra_combats + 1;
    "Untapped your creatures and added a combat phase"
  | Prevent_combat_damage_this_turn ->
    t.combat.prevent_all_combat_damage <- true;
    "Prevent combat damage this turn"
  | Assemble_the_legion ->
    let muster = Counter_kind.Generic "Muster" in
    if source_present () then Cr_object.add_counters (obj_exn t source_id) muster 1;
    let token =
      { Dsl.Token_spec.soldier_1_1_tapped with tapped = false; colors = [ R; W ]; keywords = [ Haste ] }
    in
    Fn.apply_n_times ~n:(source_counters muster) (fun () ->
      ignore (create_token t ~controller token : Cr_object.t)) ();
    source_name
  | Gain_experience ->
    p.experience_counters <- p.experience_counters + 1;
    sprintf "%s has %d experience counters" (Seat.to_string controller) p.experience_counters
  | Meren_end_step ->
    (* The target was announced when this ability went on the stack.
       Use its mana value and the player's experience at resolution. *)
    (match target with
     | Some (Permanent id) ->
       let obj = obj_exn t id in
       if Card.Oracle_card.mana_value obj.oracle <= p.experience_counters
       then enter_battlefield_object t obj ~controller ~aura_target:None ()
       else move Hand id
     | _ -> ());
    source_name
  | Put_creatures_from_hand ->
    let creatures = List.filter p.hand ~f:(fun id -> Card.Oracle_card.is_creature (obj_exn t id).oracle) in
    choose_cards t controller "Put any number of creatures onto the battlefield"
      ~min:0 ~max:(List.length creatures) creatures (fun ids ->
        enter_battlefield_together t (List.map ids ~f:(fun id -> obj_exn t id, controller)));
    source_name
  | Untap_all_own_nonlands ->
    List.iter t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval id with
      | Some o, Some ev
        when (not o.phased_out)
             && Seat.equal ev.controller controller
             && not (Evaluated_characteristics.is_land ev) -> untap_permanent t o
      | _ -> ());
    "Untapped all nonland permanents"
  | Add_mana (sym, amt) ->
    Mana_pool.add p.mana_pool sym amt;
    sprintf "Added %d mana" amt
  | Add_persistent_red amt ->
    Mana_pool.add_persistent_red p.mana_pool amt;
    sprintf "Added %d persistent {R}" amt
  | Vivi_add_mana ->
    let eval = evaluate_battlefield t in
    let pow =
      Map.find eval source_id
      |> Option.value_map ~default:0 ~f:(fun ev ->
        Int.max 0 (Evaluated_characteristics.effective_power ev))
    in
    if pow > 0 then Mana_pool.add p.mana_pool (Color U) pow;
    sprintf "Added %d {U} from %s" pow source_name
  | Add_counters_self (kind, n) ->
    let amt =
      if Counter_kind.equal kind Blood && trigger_amount > 0 then trigger_amount else n
    in
    (match find_obj t source_id with
     | Some o when source_present () ->
       Cr_object.add_counters o kind amt;
       if Counter_kind.equal kind Plus_one
       then
         fire_triggers_for_event t ~event:On_counter_put_on_self ~only_source:source_id ()
     | _ -> ());
    sprintf "Added %d counter(s) to %s" amt source_name
  | Add_counters_target (kind, n) ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some o when Zone.equal o.zone Battlefield ->
          Cr_object.add_counters o kind n;
          sprintf "Put %d counter(s) on %s" n o.oracle.name
        | _ -> "Target gone")
     | _ -> "No target")
  | Pump_self_eot (dp, dt) ->
    if source_present () then
      add_eot_effect t ~source_id:(Some source_id) ~source_controller:controller
        ~filter:(Specific source_id) ~modification:(Modify_pt (dp, dt));
    source_name
  | Heroic_intervention ->
    List.iter [ Cr_keyword.Hexproof; Indestructible ] ~f:(fun kw ->
      add_eot_effect t ~source_id:(Some source_id) ~source_controller:controller
        ~filter:(All_permanents_controlled_by controller) ~modification:(Add_keyword kw));
    source_name
  | Battle_cry | Overwhelming_stampede | Craterhoof_etb | End_raze_etb | Goreclaw_attack ->
    (* CR 611.2c. Resolve the power calculation and freeze membership
       once, before granting any of these bonuses. *)
    let own = Map.filter eval ~f:(fun ev ->
      Seat.equal ev.controller controller && Evaluated_characteristics.is_creature ev) in
    let power = Evaluated_characteristics.effective_power in
    let other id _ = not (Ids.Card_instance_id.equal id source_id && same_source ()) in
    let all _ _ = true in
    let members, dp, dt, keywords =
      match eff with
      | Battle_cry -> (fun id ev -> other id ev && attacking t id), 1, 0, []
      | End_raze_etb -> other, 2, 2, [ Cr_keyword.Vigilance; Trample ]
      | Goreclaw_attack -> (fun _ ev -> power ev >= 4), 1, 1, [ Trample ]
      | Craterhoof_etb -> all, Map.length own, Map.length own, [ Trample ]
      | _ ->
        let n = Map.fold own ~init:0 ~f:(fun ~key:_ ~data:ev n -> Int.max n (power ev)) in
        all, n, n, [ Trample ]
    in
    let affected = Map.filter_mapi own ~f:(fun ~key:id ~data:ev ->
      Option.some_if (members id ev) (obj_exn t id).timestamp) in
    let grant modification =
      add_eot_effect t ~source_id:(Some source_id) ~source_controller:controller
        ~filter:(Resolved_group affected) ~modification
    in
    grant (Modify_pt (dp, dt));
    List.iter keywords ~f:(fun kw -> grant (Add_keyword kw));
    source_name
  | Pump_target_eot (dp, dt) ->
    (match target with
     | Some (Permanent tid) ->
       add_eot_effect
         t
         ~source_id:(Some source_id)
         ~source_controller:controller
         ~filter:(Specific tid)
         ~modification:(Modify_pt (dp, dt));
       sprintf "Gave target %+d/%+d until EOT" dp dt
     | _ -> "No target")
  | Pump_all_own_creatures { power; toughness; permanent_counters } ->
    if permanent_counters
    then (
      List.iter t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some o, Some ev
          when Seat.equal ev.controller controller
               && Evaluated_characteristics.is_creature ev ->
          Cr_object.add_counters o Plus_one power
        | _ -> ());
      sprintf "Put %d +1/+1 counters on own creatures" power)
    else (
      add_eot_effect
        t
        ~source_id:(Some source_id)
        ~source_controller:controller
        ~filter:(Own_creatures controller)
        ~modification:(Modify_pt (power, toughness));
      sprintf "Gave own creatures %+d/%+d until EOT" power toughness)
  | Grant_keywords_own_creatures_eot kws ->
    List.iter kws ~f:(fun kw ->
      add_eot_effect
        t
        ~source_id:(Some source_id)
        ~source_controller:controller
        ~filter:(Own_creatures controller)
        ~modification:(Add_keyword kw));
    "Granted keywords to own creatures until EOT"
  | Grant_self_keyword_eot kw ->
    if source_present () then
      add_eot_effect t ~source_id:(Some source_id) ~source_controller:controller
        ~filter:(Specific source_id) ~modification:(Add_keyword kw);
    "Granted keyword until EOT"
  | Target_cant_be_blocked_eot ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some o -> o.cant_be_blocked_this_turn <- true
        | None -> ());
       "Target can't be blocked this turn"
     | _ -> "No target")
  | Target_cant_block_eot ->
    List.iter (Option.to_list target @ selected) ~f:(function
      | Action.Target.Permanent id ->
        (obj_exn t id).cant_block_this_turn <- true
      | _ -> ());
    source_name
  | Turn_face_up -> failwith "Turning face up is a special action"
  | Falcon_give _ ->
    (match target with
     | Some (Player recipient) ->
       let transfers = List.filter_map selected ~f:(function
         | Action.Target.Permanent id -> Some (id, recipient)
         | _ -> None) in
       transfer transfers;
       draw (List.length transfers)
     | _ -> ());
    source_name
  | Redirect ->
    (match target with
     | Some (Stack_item sid) ->
       (* CR 608.2n. The resolving spell is still available as a new
          target for a counterspell until this instruction finishes. *)
       let during_resolution = match item with
         | Some resolving -> { t with stack = resolving :: t.stack }
         | None -> t
       in
       Option.iter (List.find t.stack ~f:(fun item -> Ids.Stack_item_id.equal sid item.stack_id))
         ~f:(fun item ->
           let candidates = primary_candidates during_resolution item
             |> List.filter ~f:(fun c ->
               not (Option.equal Action.Target.equal (Some c) item.target
                    && same_target_object t item c)) in
           let name id = (Cr_object.current_face (obj_exn t id)).name in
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
             t.stack <- List.map t.stack ~f:(fun current ->
               if Ids.Stack_item_id.equal current.stack_id sid
               then changed
               else
                 (* CR 608.2h, 707.10. A pending Storm ability needs the last
                    target even if the spell is countered after redirection. *)
                 match current.kind with
                 | Triggered ({ subject = Some (Storm_spell spell); _ } as tr)
                   when Ids.Stack_item_id.equal spell.stack_id sid ->
                   { current with kind = Triggered { tr with subject = Some (Storm_spell changed) } }
                 | _ -> current)))
     | _ -> ());
    source_name
  | Donate_target_to_opponent ->
    (match target, selected with
     | Some (Permanent id), [ Player opp ] ->
       transfer [ id, opp ];
       sprintf "%s gained control of %s" (Seat.to_string opp) (obj_exn t id).oracle.name
     | _ -> "No valid donation target")
  | Activate_donation (kind, _) ->
    let transfer_to id recipient =
      let previous = (obj_exn t id).controller in
      transfer [ id, recipient ];
      if not (Seat.equal previous recipient) && Seat.equal (obj_exn t id).controller recipient then (
        match kind with
        | `Stiltzkin -> draw_one t controller
        | `Yes_man ->
          queue_trigger t ~source_id:id ~source_name ~controller
            ~label:"Yes Man — draw and add a quest counter" Yes_man_reward
        | _ -> ())
    in
    (match kind, target, selected with
     | `Defector, Some (Player recipient), _ ->
       draw 2;
       after_choice t (fun () -> if source_present () then transfer_to source_id recipient)
     | `Yes_man, Some (Player recipient), _ ->
       if source_present () then transfer_to source_id recipient
     | (`Trader | `Zedruu | `Stiltzkin), Some (Permanent id), [ Player recipient ] ->
       transfer_to id recipient
     | _ -> ());
    "Resolved donation"
  | Donate_self_to_right_and_roll_d4_treasures ->
    let roll = Splittable_random.int t.rng ~lo:1 ~hi:4 in
    Fn.apply_n_times ~n:roll (fun () ->
      ignore (create_token t ~controller Dsl.Token_spec.treasure : Cr_object.t)) ();
    Option.iter (prev_alive_seat t controller) ~f:(fun recipient ->
      if source_present () then transfer [ source_id, recipient ]);
    sprintf "Rolled %d for Treasures and passed right" roll
  | Exchange_control_targets ->
    (match target, selected with
     | Some (Permanent left), [ Permanent right ] ->
       let a = Map.find_exn eval left and b = Map.find_exn eval right in
       if Seat.equal a.controller b.controller
          || not (List.exists a.types ~f:(List.mem b.types ~equal:Card.Card_type.equal))
       then "No matching permanent to exchange"
       else (
         transfer [ left, b.controller; right, a.controller ];
         sprintf "Exchanged control of %s and %s" a.name b.name)
     | _ -> "No matching permanent to exchange")
  | Reclaim_owned_permanent ->
    (match target with
     | Some (Permanent id) when Map.mem eval id ->
       transfer [ id, controller ];
       "Reclaimed control of owned permanent"
     | _ -> "No target")
  | Reins_of_power ->
    (match target with
     | Some (Player opp) when (player t opp).alive ->
       let creatures_of seat recipient =
         List.filter_map t.battlefield ~f:(fun id ->
           match Map.find eval id with
           | Some ev when Seat.equal ev.controller seat
                          && Evaluated_characteristics.is_creature ev -> Some (id, recipient)
           | _ -> None)
       in
       let transfers = creatures_of controller opp @ creatures_of opp controller in
       List.iter transfers ~f:(fun (id, _) -> untap_permanent t (obj_exn t id));
       grant_control t ~source_id ~source_controller:controller ~duration:Until_end_of_turn transfers;
       List.iter transfers ~f:(fun (id, _) ->
         add_eot_effect t ~source_id:(Some source_id) ~source_controller:controller
           ~filter:(Specific id) ~modification:(Add_keyword Haste));
       sprintf "Swapped creatures with %s until EOT" (Seat.to_string opp)
     | _ -> "No valid opponent")
  | Search_land_to_battlefield { basic_only; subtypes; tapped } ->
    resolve_effect ?item t ~controller ~source_id ~source_name ~target ~x_value
      ~trigger_amount ~affected_seat
      (Search_library
         { card_types = [ Land ]
         ; basic_only
         ; land_subtypes = subtypes
         ; to_zone = Battlefield
         ; to_top = false
         ; tapped
         ; count = 1
         })
  | Search_basic_to_hand (blt, count) ->
    search Hand count (List.filter p.library ~f:(fun id ->
      let def = lookup_def t (obj_exn t id).oracle in
      List.mem def.subtypes (Subtype.Basic blt) ~equal:Subtype.equal
      && String.equal (obj_exn t id).oracle.name (Basic_land_type.to_string blt)));
    source_name
  | Search_artifact_to_hand { max_mv; exact_mv } ->
    search Hand 1 (List.filter p.library ~f:(fun id ->
      let o = (obj_exn t id).oracle in
      let mv = Card.Oracle_card.mana_value o in
      face_has_type t o Artifact
      && if exact_mv then mv = max_mv else mv <= max_mv));
    source_name
  | Search_nonlegendary_to_gy ->
    search Graveyard 1 (List.filter p.library ~f:(fun id -> not (obj_exn t id).oracle.is_legendary));
    source_name
  | Return_gy_card_to_hand spec ->
    let pred (o : Card.Oracle_card.t) =
      match spec with
      | Target_own_gy_creature -> Card.Oracle_card.is_creature o
      | Target_own_gy_artifact ->
        face_has_type t o Artifact
      | Target_own_gy_instant_or_sorcery ->
        List.mem o.types Instant ~equal:Card.Card_type.equal
        || List.mem o.types Sorcery ~equal:Card.Card_type.equal
      | Target_own_gy_enchantment ->
        face_has_type t o Enchantment
      | _ -> true
    in
    (match List.find p.graveyard ~f:(fun id ->
       (match target with Some (Permanent tid) -> Ids.Card_instance_id.equal tid id | _ -> true)
       && pred (obj_exn t id).oracle) with
     | Some gid ->
       let obj = obj_exn t gid in
       return_to_hand obj;
       sprintf "Returned %s from graveyard to hand" obj.oracle.name
     | None -> "No matching card in graveyard")
  | Return_gy_instant_or_sorcery_to_top ->
    (match target with
     | Some (Permanent gid) when List.mem p.graveyard gid ~equal:Ids.Card_instance_id.equal ->
       move Library gid
     | _ -> ());
    source_name
  | Exile_target_gy ->
    let dst =
      match target with
      | Some (Player s) -> s
      | _ ->
        List.find (opponents_in_game t controller) ~f:(fun s -> (player t s).alive)
        |> Option.value ~default:controller
    in
    let gy = (player t dst).graveyard in
    moves Exile gy;
    sprintf "Exiled %s's graveyard (%d cards)" (Seat.to_string dst) (List.length gy)
  | Exile_each_opp_gy ->
    let cards = List.concat_map (opponents_in_game t controller) ~f:(fun opp ->
      (player t opp).graveyard)
    in
    moves Exile cards;
    sprintf "Exiled %d cards from opponents' graveyards" (List.length cards)
  | Exile_target_gy_card ->
    (match target with
     | Some (Permanent id) when Zone.equal (obj_exn t id).zone Graveyard ->
       ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Exile () : Zone.t)
     | _ -> ());
    source_name
  | Impulse_exile { count; until_next_turn } ->
    let top, rest = split_n p.library count in
    p.library <- rest;
    let duration = if until_next_turn then Cr_object.Through_next_turn else This_turn in
    List.iter top ~f:(fun id ->
      let obj = obj_exn t id in
      ignore (move_object_to_zone t obj ~to_zone:Exile () : Zone.t);
      obj.exiled_playable_by <- Some (controller, duration));
    sprintf "Impulse-exiled %d card(s)" (List.length top)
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
            (obj_exn t id).exiled_playable_by <- Some (controller, This_turn)))));
    source_name
  | Dig_through_time ->
    let top, rest = split_n p.library 7 in
    choose_cards t controller "Put two cards into your hand" ~min:2 ~max:2 top (fun picks ->
      moves Hand picks;
      after_choice t (fun () ->
        order "Order remaining cards on the bottom" (remaining top picks)
          (fun bottom ->
            conceal_reordered_cards t bottom;
            p.library <- rest @ bottom)));
    source_name
  | Brainstorm ->
    draw 3;
    after_choice t (fun () ->
      choose_cards t controller "Return two cards, top first" ~min:2 ~max:2 p.hand
        (fun ids -> moves Library (List.rev ids)));
    source_name
  | Ponder ->
    let top, rest = split_n p.library 3 in
    order "Order the top three cards, top first" top (fun ids ->
      if List.length ids > 1 then conceal_reordered_cards t ids;
      p.library <- ids @ rest;
      choose_one t controller "Ponder" [ "Keep order"; "Shuffle" ] (fun i ->
        if i = 1 then p.library <- shuffled_library t p.library;
        draw 1));
    source_name
  | Valakut_awakening ->
    choose_cards t controller "Select cards for the bottom in order" ~min:0 ~max:(List.length p.hand)
      p.hand (fun ids ->
        moves ~top:false Library ids;
        after_choice t (fun () -> draw (List.length ids + 1)));
    source_name
  | Sea_gate_restoration ->
    let n = List.length p.hand + 1 in
    draw n;
    after_choice t (fun () -> p.no_max_hand_size_since <- Some (next_ts t));
    sprintf "Sea Gate Restoration: drew %d cards" n
  | Approach_of_the_second_sun ->
    (* CR 707.10. A spell copy shares the original's ID here, but was
       never cast and has no physical card to put into a library. *)
    let card =
      match item with
      | Some { kind = Spell { obj_id; is_copy = false; _ }; _ } -> Some (obj_exn t obj_id)
      | _ -> None
    in
    if p.approaches_cast_this_game >= 2 && Option.exists card ~f:(fun o -> o.cast_from_hand)
    then (
      let outcome = Event.Game_outcome.Winner controller in
      t.outcome <- Some outcome;
      ignore (emit t (Game_ended { outcome }) : Ids.Event_seq.t);
      sprintf
        "%s won the game via Approach of the Second Sun!"
        (Seat.to_string controller))
    else (
      (* CR 400.3, 401.7, 608.2c. Finish the owner's move, including any
         replacement, before the spell's controller gains life. *)
      Option.iter card ~f:(fun obj -> move Library obj.id);
      after_choice t (fun () ->
        Option.iter card ~f:(fun obj ->
          if Zone.equal obj.zone Library then (
            let owner = player t obj.owner in
            let top, rest = split_n (remaining owner.library [ obj.id ]) 6 in
            owner.library <- top @ (obj.id :: rest)));
        gain_life t controller 7 ~reason:source_name);
      source_name)
  | Teferis_protection | Clever_concealment ->
    let protect = Dsl.Effect.equal eff Teferis_protection in
    if protect then (
      p.teferis_protection_active <- true;
      if Zone.equal (obj_exn t source_id).zone Stack then move Exile source_id);
    let ids = List.filter t.battlefield ~f:(fun id ->
      Option.exists (Map.find eval id) ~f:(fun ev ->
        Seat.equal ev.controller controller
        && (protect || (not (Evaluated_characteristics.is_land ev)
            && List.mem (Option.to_list target @ selected) (Permanent id) ~equal:Action.Target.equal))))
    in
    phase_out t ~controller ids;
    source_name
  | Dawns_truce ->
    Option.iter gift ~f:(draw_one t);
    after_choice t (fun () ->
      p.hexproof_this_turn <- true;
      let grant kw = add_eot_effect t ~source_id:(Some source_id) ~source_controller:controller
        ~filter:(All_permanents_controlled_by controller) ~modification:(Add_keyword kw)
      in
      grant Hexproof;
      if Option.is_some gift then grant Indestructible);
    source_name
  | Toxic_deluge ->
    let x = Int.max 0 x_value in
    if x > 0
    then
      add_eot_effect
        t
        ~source_id:(Some source_id)
        ~source_controller:controller
        ~filter:All_creatures
        ~modification:(Modify_pt (-x, -x));
    sprintf "Toxic Deluge: all creatures get -%d/-%d until EOT" x x
  | Exsanguinate ->
    resolve_effect t ~controller ~source_id ~source_name ~target ~x_value ~trigger_amount
      ~affected_seat (Drain_each_opponent (Int.max 0 x_value))
  | Fevered_visions_end_step ->
    let active = t.active_seat in
    draw_one t active;
    after_choice t (fun () ->
      if not (Seat.equal controller active) && List.length (player t active).hand >= 4
      then
        ignore (damage (Player active) 2 : int));
    source_name
  | Debt_to_the_deathless ->
    let drain = Int.max 0 x_value * 2 in
    let gained = ref 0 in
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      if (player t opp).alive
      then (
        let before = (player t opp).life in
        lose_life t opp drain ~reason:"Debt to the Deathless" ();
        gained := !gained + Int.max 0 (before - (player t opp).life)));
    gain_life t controller !gained ~reason:"Debt to the Deathless";
    sprintf "Debt to the Deathless (X=%d): drained %d total life" x_value !gained
  | Batwing_brume ->
    let spent =
      match find_obj t source_id with
      | Some o -> o.mana_spent_colors
      | None -> [ Card.Color.W ]
    in
    let did_w = List.mem spent Card.Color.W ~equal:Card.Color.equal in
    let did_b = List.mem spent Card.Color.B ~equal:Card.Color.equal in
    if did_w then t.combat.prevent_all_combat_damage <- true;
    if did_b
    then (
      let atk_count = List.length t.combat.attacks in
      if atk_count > 0 then lose_life t t.active_seat atk_count ~reason:"Batwing Brume" ());
    "Batwing Brume resolved"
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
              if Card.Oracle_card.is_permanent top.oracle then (
                report (sprintf "Chaos Warped %s into %s" victim.oracle.name top.oracle.name);
                enter_battlefield_object t top ~controller:owner ~aura_target:None ())
              else
                report (sprintf "Chaos Warped %s (revealed nonpermanent %s)"
                          victim.oracle.name top.oracle.name)
            | [] -> report "Chaos Warped (empty library)");
          source_name
        | _ -> "Target left battlefield")
     | _ -> "No target")
  | Gifts_ungiven ->
    (match target with
     | Some (Player opp) ->
       let rec pick chosen =
         let ids = List.filter p.library ~f:(fun id ->
           not (List.exists chosen ~f:(fun other ->
             String.equal (obj_exn t id).oracle.name (obj_exn t other).oracle.name)))
         in
         let finish () =
           (* CR 701.20a. Reveal the completed search to every player through
              the opponent's choice and the move. Zone changes reset visibility. *)
           let found = List.rev chosen in
           List.iter found ~f:(fun id -> (obj_exn t id).visibility <- Public);
           let names = List.map found ~f:(fun id -> (obj_exn t id).oracle.name) in
           if not (List.is_empty names) then report ("Revealed " ^ String.concat ~sep:", " names);
           choose_cards t opp "Gifts Ungiven — choose two for the graveyard" ~min:2 ~max:2
             found (fun grave ->
               move_revealed_cards t (List.map chosen ~f:(fun id ->
                 obj_exn t id,
                 if List.mem grave id ~equal:Ids.Card_instance_id.equal then Zone.Graveyard else Hand));
               after_choice t (fun () -> p.library <- shuffled_library t p.library))
         in
         if List.length chosen = 4 then finish ()
         else choose_cards t controller "Gifts Ungiven — select another card or finish"
           ~min:0 ~max:1 ids (function id :: _ -> pick (id :: chosen) | [] -> finish ())
       in
       pick []
     | _ -> ());
    source_name
  | Promise_of_loyalty ->
    (* CR 101.4b, 701.21a. Controllers announce their keepers in turn
       order. All other creatures are sacrificed in one event. *)
    let rec collect announced choices = function
      | [] ->
        List.iter choices ~f:(fun (keep, _) ->
          Cr_object.add_counters (obj_exn t keep) Vow 1;
          t.active_effects <-
            { id = next_eff_id t; source_id = Some source_id; source_controller = controller
            ; timestamp = next_ts t; duration = Permanent_indefinite; filter = Specific keep
            ; modification = Cant_attack_seat controller; from_static_ability = false } :: t.active_effects);
        sacrifice_together t
          (List.concat_map (List.rev choices) ~f:(fun (_, rest) -> List.map rest ~f:(obj_exn t)))
      | seat :: rest ->
        let ids = List.filter t.battlefield ~f:(fun id ->
          Option.exists (Map.find eval id) ~f:(fun ev ->
            Seat.equal ev.controller seat && Evaluated_characteristics.is_creature ev)) in
        let question = question_with_prior announced "Choose a creature to keep" in
        choose_cards t seat question ~min:1 ~max:1 ids (function
          | [] -> collect announced choices rest
          | keep :: _ ->
            let notice = sprintf "%s kept %s (#%d)." (Seat.to_string seat)
              (Cr_object.current_face (obj_exn t keep)).name (Ids.Card_instance_id.to_int keep)
            in
            collect (notice :: announced) ((keep, remaining ids [ keep ]) :: choices) rest)
    in
    collect [] [] (apnap_order_in_game t ~active:t.active_seat);
    source_name
  | Minds_aglow ->
    let rec join total = function
      | [] ->
        for_players t (apnap_order_in_game t ~active:t.active_seat)
          ~f:(fun s -> draw_cards t s total)
      | seat :: rest ->
        let sp = player t seat in
        let sources = untapped_mana_sources t seat in
        (* CR 106.4, 605.3a. Every smaller generic contribution is possible
           by leaving mana unspent. Retain only the selected plan. *)
        let max =
          Cr_mana.max_affordable_x ~pool:sp.mana_pool ~sources
            ~life_available:(payable_life sp) ~damage_loss:(mana_damage_loss t seat)
            ~cost:(Cr_mana_cost.make ~x_count:1 []) ()
        in
        let selected = ref None in
        let validate n =
          match solve_mana_cost t seat (Cr_mana_cost.make ~generic:n []) with
          | None -> Error "Cannot pay the chosen contribution"
          | Some plan -> selected := Some plan; Ok ()
        in
        choose_one ~validate t seat (sprintf "Join forces — %d contributed" total)
          (List.init (max + 1) ~f:(fun n -> sprintf "Pay {%d}" n)) (fun n ->
            execute_payment_plan t seat (Option.value_exn !selected);
            join (total + n) rest)
    in
    join 0 (apnap_order_in_game t ~active:controller);
    source_name
  | Starfall_invocation ->
    Option.iter gift ~f:(draw_one t);
    after_choice t (fun () ->
      let victims = List.filter_map t.battlefield ~f:(fun id ->
        Option.some_if (Option.exists (Map.find eval id) ~f:Evaluated_characteristics.is_creature)
          (obj_exn t id)) in
      ignore (destroy_permanents t victims : int);
      if Option.is_some gift then after_choice t (fun () ->
        let ids = List.filter_map victims ~f:(fun obj ->
          Option.some_if (not obj.is_token && Card.Oracle_card.is_creature obj.oracle
            && List.mem p.graveyard obj.id ~equal:Ids.Card_instance_id.equal) obj.id) in
        choose_cards t controller "Return a creature destroyed this way" ~min:1 ~max:1 ids
          (List.iter ~f:(fun id ->
            let obj = obj_exn t id in
            enter_battlefield_object t obj ~controller ~aura_target:None ()))));
    source_name
  | Gray_merchant_drain ->
    let devotion =
      Map.fold eval ~init:0 ~f:(fun ~key:id ~data:ev acc ->
        if Seat.equal ev.controller controller
        then
          acc
          + List.count (obj_exn t id).oracle.mana_cost.colored ~f:(fun c ->
            Card.Color.equal c Card.Color.B)
        else acc)
    in
    let gained = ref 0 in
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      if (player t opp).alive
      then (
        let before = (player t opp).life in
        lose_life t opp devotion ~reason:"Gray Merchant of Asphodel" ();
        gained := !gained + Int.max 0 (before - (player t opp).life)));
    gain_life t controller !gained ~reason:"Gray Merchant of Asphodel";
    sprintf "Gray Merchant drained %d per opponent (devotion=%d)" devotion devotion
  | Soulbond_pair other ->
    let eligible id =
      let obj = obj_exn t id in
      Option.is_none obj.paired_with && not obj.phased_out
      && Option.exists (Map.find eval id) ~f:(fun ev ->
        Seat.equal ev.controller controller && Evaluated_characteristics.is_creature ev)
    in
    if source_present () && eligible source_id
       && (Option.is_none other || Option.is_some target) then (
      let candidates = List.filter (Option.value_map other ~default:t.battlefield ~f:List.return)
          ~f:(fun id -> not (Ids.Card_instance_id.equal source_id id) && eligible id) in
      choose_cards t controller "Pair with Tandem Lookout?" ~min:0 ~max:1 candidates
        (List.iter ~f:(fun id ->
          (obj_exn t source_id).paired_with <- Some id;
          (obj_exn t id).paired_with <- Some source_id)));
    source_name
  | Deathmark _ ->
    List.iter selected ~f:(function
      | Action.Target.Permanent id ->
        ignore (destroy_permanent t (obj_exn t id) ~bypass_indestructible:false () : bool)
      | _ -> ());
    (match target with
     | Some (Player _) ->
       resolve_effect t ~controller ~source_id ~source_name ~target ~x_value ~trigger_amount
         ~affected_seat (Mill_target_player 3)
     | _ -> source_name)
  | Grasp_of_fate_etb | Grasp_selected _ ->
    (* CR 610.3b,d, 702.26d. Phasing never causes the leaves event.
       Exiling several Grasps also returns their captives together. *)
    if source_present ~include_phased:true () then (
      let ids = List.filter_map (Option.to_list target @ selected) ~f:(function
        | Action.Target.Permanent id -> Some id
        | _ -> None)
      in
      moves Exile ids;
      List.iter ids ~f:(fun id -> (obj_exn t id).exiled_by <- Some source_id));
    source_name
  | Wedding_ring_etb ->
    (match target with
     | Some (Player opp) when (player t opp).alive ->
       ignore
         (create_token
            t
            ~controller:opp
            { name = "Wedding Ring"
            ; types = [ Artifact ]
            ; subtypes = []
            ; colors = [ W ]
            ; power = None
            ; toughness = None
            ; keywords = []
            ; tapped = false
            ; dynamic_artifact_pt = false
            }
          : Cr_object.t);
       sprintf "%s created a Wedding Ring copy" (Seat.to_string opp)
     | _ -> "Wedding Ring resolved")
  | Golbez_end_step ->
    let art_count =
      Map.count eval ~f:(fun ev ->
        Seat.equal ev.controller controller && Evaluated_characteristics.is_artifact ev)
    in
    if art_count >= 4
    then (
      let returned_pow =
        match
          List.find p.graveyard ~f:(fun id ->
            Option.equal Action.Target.equal target (Some (Permanent id))
            && Card.Oracle_card.is_creature (obj_exn t id).oracle)
        with
        | Some cid ->
          let cobj = obj_exn t cid in
          (* CR 608.2h. Remember the last public value before the
             return can change hand size or prompt a commander owner. *)
          let power = power_outside_battlefield t ~controller:cobj.owner cobj.oracle in
          move Hand cid;
          power
        | None -> 0
      in
      if art_count >= 8 && returned_pow > 0
      then
        after_choice t (fun () ->
          List.iter (opponents_in_game t controller) ~f:(fun opp ->
            lose_life t opp returned_pow ~reason:"Golbez, Crystal Collector" ()));
      sprintf "Golbez end step (%d artifacts; returned power %d)" art_count returned_pow)
    else sprintf "Golbez end step (%d artifacts < 4)" art_count
  | Astarion_end_step ->
    (match target with
     | Some (Player opp) ->
       lose_life t opp (player t opp).life_lost_this_turn ~reason:"Astarion (Feed)" ()
     | _ -> gain_life t controller p.life_gained_this_turn ~reason:"Astarion (Friends)");
    source_name
  | Black_market_connections ->
    choose t controller source_name ~min:1 ~max:3
      [ "Sell Contraband — Treasure"; "Buy Information — draw"; "Hire a Mercenary — 3/2 Shapeshifter" ]
      (fun indices ->
        List.iter (List.sort indices ~compare:Int.compare) ~f:(fun i ->
          after_choice t (fun () ->
            (match i with
             | 0 -> ignore (create_token t ~controller Dsl.Token_spec.treasure : Cr_object.t)
             | 1 -> draw 1
             | _ -> ignore (create_token t ~controller Dsl.Token_spec.shapeshifter_3_2 : Cr_object.t));
            after_choice t (fun () ->
              lose_life t controller (i + 1) ~reason:source_name ()))));
    source_name
  | Descent_into_avernus_upkeep ->
    (match find_obj t source_id with
     | Some o ->
       if source_present () then Cr_object.add_counters o Descent 2;
       let x = source_counters Descent in
       let seats = alive_seats t in
       List.iter seats ~f:(fun s ->
         Fn.apply_n_times ~n:x (fun () ->
           ignore (create_token t ~controller:s Dsl.Token_spec.treasure : Cr_object.t)) ());
       damage_players ~name:"Descent into Avernus" seats x;
       sprintf "Descent into Avernus (X=%d): Treasures & damage to all" x
     | None -> "Source gone")
  | Zedruu_upkeep ->
    let x =
      Map.count eval ~f:(fun ev ->
        Seat.equal ev.owner controller && not (Seat.equal ev.controller controller))
    in
    if x > 0
    then (
      gain_life t controller x ~reason:"Zedruu the Greathearted";
      draw x);
    sprintf "Zedruu upkeep: X=%d (gained %d life, drew %d)" x x x
  | Wound_reflection_end_step ->
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      let lost = (player t opp).life_lost_this_turn in
      if lost > 0 then lose_life t opp lost ~reason:"Wound Reflection" ());
    "Wound Reflection triggered"
  | Lunar_convocation_end_step ->
    if p.life_gained_this_turn > 0
    then (
      List.iter (opponents_in_game t controller) ~f:(fun opp ->
        lose_life t opp 1 ~reason:"Lunar Convocation" ());
      if p.life_lost_this_turn > 0
      then ignore (create_token t ~controller Dsl.Token_spec.bat_1_1_flying : Cr_object.t);
      "Lunar Convocation triggered")
    else "Lunar Convocation: no life gained"
  | Witch_of_the_moors_end_step ->
    if p.life_gained_this_turn > 0 then (
      ignore (resolve_effect t ~controller ~source_id ~source_name ~target:None ~x_value
        ~trigger_amount ~affected_seat
        (Each_opp_sacrifices_creature { nontoken_only = false; token_only = false }) : string);
      after_choice t (fun () ->
        match target with
        | Some (Permanent id) when List.mem p.graveyard id ~equal:Ids.Card_instance_id.equal ->
          move Hand id
        | _ -> ()));
    source_name
  | Haliya_end_step ->
    if p.life_gained_this_turn >= 3
    then (
      draw_one t controller;
      "Haliya drew a card")
    else "Haliya: <3 life gained"
  | Aetherflux_beam ->
    (match target with
     | Some tgt ->
       ignore (damage ~name:"Aetherflux Reservoir" tgt 50 : int);
       "Aetherflux Reservoir dealt 50 damage!"
     | None -> "No target")
  | Bolas_citadel_drain ->
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      lose_life t opp 10 ~reason:"Bolas's Citadel" ());
    "Bolas's Citadel drained each opponent for 10"
  | Children_of_korlis_gain ->
    let amt = p.life_lost_this_turn in
    if amt > 0 then gain_life t controller amt ~reason:"Children of Korlis";
    sprintf "Children of Korlis gained %d life" amt
  | Tainted_sigil_gain ->
    let total =
      List.sum (module Int) (all_seats t) ~f:(fun s -> (player t s).life_lost_this_turn)
    in
    if total > 0 then gain_life t controller total ~reason:"Tainted Sigil";
    sprintf "Tainted Sigil gained %d life" total
  | Each_player_sacrifices_creature | Each_opp_sacrifices_creature _ | Sacrifice_planeswalker ->
    let rec collect victims = function
      | [] -> sacrifice_together t (List.rev_map victims ~f:(obj_exn t))
      | seat :: rest ->
        let options = List.filter t.battlefield ~f:(fun id ->
          let o = obj_exn t id in
          Option.value_map (Map.find eval id) ~default:false ~f:(fun ev ->
            Seat.equal ev.controller seat && not o.phased_out &&
            match eff with
            | Each_player_sacrifices_creature -> Evaluated_characteristics.is_creature ev
            | Each_opp_sacrifices_creature { nontoken_only; token_only } ->
              Evaluated_characteristics.is_creature ev && (not nontoken_only || not o.is_token)
              && (not token_only || o.is_token)
            | _ -> ev.is_planeswalker))
        in
        choose_cards t seat "Choose a permanent to sacrifice" ~min:1 ~max:1 options
          (fun ids -> collect (ids @ victims) rest)
    in
    collect [] (List.filter (apnap_order_in_game t ~active:t.active_seat)
                  ~f:(fun s -> Dsl.Effect.equal eff Each_player_sacrifices_creature
                               || not (Seat.equal s controller)));
    source_name
  | Make_target_artifact_eot ->
    (match target with
     | Some (Permanent tid) ->
       add_eot_effect
         t
         ~source_id:(Some source_id)
         ~source_controller:controller
         ~filter:(Specific tid)
         ~modification:(Add_type Artifact);
       "Target became an artifact until EOT"
     | _ -> "No target")
  | Equip_self_to_target | Reconfigure_toggle ->
    (match find_obj t source_id, target with
     | Some eq, Some (Permanent tid) when source_present () && can_equip t eval eq tid ->
       attach_equipment t eq (Some tid);
       sprintf "Attached %s" eq.oracle.name
     | Some eq, None when source_present () ->
       attach_equipment t eq None;
       sprintf "Unattached %s" eq.oracle.name
     | _ -> "No target")
  | Bauble_peek ->
    (match target with
     | Some (Player s) when (player t s).alive ->
       p.bauble_draws <- source_id :: p.bauble_draws;
       (match (player t s).library with
        | id :: _ ->
          choose_one t controller "Mishra's Bauble — top card"
            [ (obj_exn t id).oracle.name ] ignore
        | [] -> ())
     | _ -> ());
    "Looked at the top card"
  | Top_reorder ->
    let orders =
      match List.take p.library 3 with
      | [ a; b; c ] -> [ [a;b;c]; [a;c;b]; [b;a;c]; [b;c;a]; [c;a;b]; [c;b;a] ]
      | [ a; b ] -> [ [a;b]; [b;a] ]
      | [ a ] -> [ [a] ]
      | _ -> []
    in
    if not (List.is_empty orders) then (
      let options = List.map orders ~f:(fun ids ->
        List.map ids ~f:(fun id -> (obj_exn t id).oracle.name) |> String.concat ~sep:" → ") in
      choose_one t controller "Sensei's Divining Top — choose order, top first" options (fun i ->
        let order = List.nth_exn orders i in
        if List.length order > 1 then conceal_reordered_cards t order;
        p.library <- order @ List.drop p.library (List.length order)));
    "Looked at the top three cards"
  | Top_draw_and_tuck ->
    draw_one t controller;
    after_choice t (fun () -> if source_present () then move Library source_id);
    "Drew a card and put Sensei's Divining Top on top of library"
  | Mystic_forge_exile_top ->
    (match p.library with
     | top_id :: _ ->
       ignore (move_object_to_zone t (obj_exn t top_id) ~to_zone:Exile () : Zone.t);
       "Mystic Forge exiled top card"
     | [] -> "Library empty")
  | Urza_spin ->
    p.library <- shuffled_library t p.library;
    (match p.library with
     | top_id :: _ ->
       let top = obj_exn t top_id in
       ignore (move_object_to_zone t top ~to_zone:Exile () : Zone.t);
       top.exiled_playable_by <- Some (controller, This_turn);
       top.chosen_label <- Some "Urza";
       sprintf "Urza exiled %s (playable this turn)" top.oracle.name
     | [] -> "Library empty")
  | Reckoner_bankbuster_draw ->
    draw_one t controller;
    if source_counters Charge = 0 then (
      after_choice t (fun () ->
        ignore (create_token t ~controller Dsl.Token_spec.treasure : Cr_object.t);
        ignore (create_token t ~controller Dsl.Token_spec.pilot_1_1 : Cr_object.t));
      "Bankbuster drew a card + created Treasure & Pilot")
    else "Bankbuster drew a card"
  | Tezzeret_plus_two ->
    let x =
      Map.count eval ~f:(fun ev ->
        Seat.equal ev.controller controller && Evaluated_characteristics.is_artifact ev)
    in
    damage_players ~name:"Tezzeret, Master of the Bridge" (opponents_in_game t controller) x;
    gain_life t controller x ~reason:"Tezzeret, Master of the Bridge";
    sprintf "Tezzeret +2: dealt %d to each opponent and gained %d life" x x
  | Pendant_of_prosperity_activate ->
    for_players t [ controller; (obj_exn t source_id).owner ] ~f:(pendant_land t);
    "Pendant of Prosperity activated"
  | Kwain_activate ->
    (* The choices precede the draws (CR 101.4). Only players who actually
       drew this way gain life, and the gains follow all draws. *)
    let selected = ref [] in
    let announced = ref [] in
    for_players t (apnap_order_in_game t ~active:t.active_seat) ~f:(fun seat ->
      let header = String.concat ~sep:"\n"
          (List.rev ("Kwain — draw a card and gain 1 life?" :: !announced)) in
      choose_one t seat header [ "Draw"; "Decline" ] (fun i ->
        announced := sprintf "%s %s" (Seat.to_string seat)
          (if i = 0 then "chose to draw." else "declined.") :: !announced;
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
          gain_life t seat 1 ~reason:"Kwain, Itinerant Meddler")));
    "Each player may draw and gain 1 life"
  | Loran_activate ->
    let draws = match target with Some (Player opp) -> [ controller; opp ] | _ -> [ controller ] in
    for_players t (apnap_order_in_game t ~active:t.active_seat) ~f:(fun seat ->
      if List.mem draws seat ~equal:Seat.equal then draw_one t seat);
    "You and the other player each draw a card"
  | Sokrates_activate ->
    (match target with
     | Some (Permanent tid) ->
       (match Map.find eval tid with
        | Some _ ->
          add_eot_effect t ~source_id:(Some source_id) ~source_controller:controller
            ~filter:(Specific tid) ~modification:Grant_sokratic_dialogue;
          "Sokratic Dialogue applied"
        | None -> "Target gone")
     | _ -> "No target")
  | Nelly_borca_attack ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some o ->
          o.suspected <- true;
          List.iter t.battlefield ~f:(fun id ->
            let suspected = obj_exn t id in
            if suspected.suspected && not suspected.phased_out
               && Option.exists (Map.find eval id) ~f:Evaluated_characteristics.is_creature
            then suspected.goaded_by <- Set.add suspected.goaded_by controller);
          sprintf "Suspected and goaded %s" o.oracle.name
        | None -> "Target gone")
     | _ -> "No target")
  | Niv_mizzet_pay_life_draw ->
    if trigger_amount > 0 && p.life >= trigger_amount && not p.teferis_protection_active then
      choose_one t controller source_name
        [ "Decline"; sprintf "Pay %d life and draw %d" trigger_amount trigger_amount ]
        (fun i -> if i = 1 then (
          lose_life t controller trigger_amount ~reason:source_name ~is_payment:true ();
          draw trigger_amount));
    source_name
  | Emry_allow_cast_gy_artifact ->
    (match target with
     | Some (Permanent id) ->
       p.emry_castable_artifacts <- Set.add p.emry_castable_artifacts id;
       sprintf "Emry enabled casting %s from graveyard" (obj_exn t id).oracle.name
     | _ -> "No artifact in graveyard")
  | Torrential_gearhulk_etb -> failwith "Gearhulk casts through the stack"
  | Return_self_from_gy_to_hand ->
    (match find_obj t source_id with
     | Some o when same_source () && Zone.equal o.zone Graveyard ->
       return_to_hand o;
       sprintf "Returned %s to hand" o.oracle.name
     | _ -> "Card not in graveyard")
  | Revival_revenge ->
    (match target with
     | Some (Permanent cid) when List.mem p.graveyard cid ~equal:Ids.Card_instance_id.equal ->
       let obj = obj_exn t cid in
       enter_battlefield_object t obj ~controller ~aura_target:None ()
     | _ -> ());
    source_name
  | Revenge ->
    gain_life t controller p.life ~reason:"Revenge";
    (match target with
     | Some (Player opp) -> lose_life t opp (((player t opp).life + 1) / 2) ~reason:"Revenge" ()
     | _ -> ());
    source_name
  | Offspring_token ->
    ignore (create_token t ~controller
      { Dsl.Token_spec.soldier_1_1_tapped with name = "Coruscation Mage"; tapped = false
      ; colors = [ R ]; subtypes = [ Creature_type "Otter"; Creature_type "Wizard" ] } : Cr_object.t);
    source_name
  | Warp_exile ->
    let obj = obj_exn t source_id in
    if source_present () then (
      move Exile source_id;
      obj.chosen_label <- Some "Warped");
    source_name
  | Sorin_transform ->
    let obj = obj_exn t source_id in
    if p.life_gained_this_turn >= 3 && source_present () && Option.is_none obj.copy_of then (
      move Exile source_id;
      obj.copy_of <- Some { obj.oracle with name = "Sorin, Ravenous Neonate"; types = []
        ; power = None; toughness = None; keywords = [] };
      enter_battlefield_object t obj ~controller:obj.owner ~aura_target:None ());
    source_name
  | Sorin_food ->
    ignore (create_token t ~controller Dsl.Token_spec.food : Cr_object.t);
    source_name
  | Sorin_damage ->
    resolve_effect ?item t ~controller ~source_id ~source_name ~target ~x_value ~trigger_amount
      ~affected_seat (Deal_damage_to_target p.life_gained_this_turn)
  | Sorin_steal ->
    (match target with
     | Some (Permanent id) when Map.mem eval id ->
       let obj = obj_exn t id in
       transfer [ id, controller ];
       obj.subtypes <- Creature_type "Vampire" :: obj.subtypes;
       let apply modification =
         t.active_effects <- { id = next_eff_id t; source_id = Some source_id; source_controller = controller
           ; timestamp = next_ts t; duration = Permanent_indefinite; filter = Specific id
           ; modification; from_static_ability = false } :: t.active_effects
       in
       if Map.existsi eval ~f:(fun ~key ~data:ev ->
            Seat.equal ev.controller controller && not (Ids.Card_instance_id.equal key source_id)
            && not (Ids.Card_instance_id.equal key id) && List.mem ev.colors W ~equal:Card.Color.equal)
       then (Cr_object.add_counters obj (Generic "Lifelink") 1; apply (Add_keyword Lifelink))
     | _ -> ());
    source_name
  | Brotherhood ->
    let opponents = List.filter (apnap_order_in_game t ~active:t.active_seat)
        ~f:(fun seat -> not (Seat.equal seat controller)) in
    let total () = List.sum (module Int) opponents ~f:(fun s -> (player t s).cards_drawn_this_turn) in
    let before = total () in
    for_players t opponents ~f:(draw_one t);
    after_choice t (fun () -> draw (total () - before));
    source_name
  | Radiation n ->
    (match affected_seat with
     | Some s -> let sp = player t s in sp.rad_counters <- sp.rad_counters + n
     | None ->
       let milled = List.take p.library p.rad_counters in
       mill t milled;
       after_choice t (fun () ->
         let lost = List.count milled ~f:(fun id -> not (Card.Oracle_card.is_land (obj_exn t id).oracle)) in
         p.rad_counters <- p.rad_counters - lost;
         lose_life t controller lost ~reason:"Radiation" ()));
    source_name
  | Reanimate_gy_card { spec; any_gy; tapped; lose_mv_life } ->
    let pred (o : Card.Oracle_card.t) =
      match spec with
      | Target_gy_creature
      | Target_own_gy_creature
      | Target_creature
      | Target_opponent_creature
      | Target_own_creature -> Card.Oracle_card.is_creature o
      | Target_own_gy_artifact | Target_artifact ->
        face_has_type t o Artifact
      | Target_own_gy_enchantment | Target_enchantment ->
        face_has_type t o Enchantment
      | Target_land -> Card.Oracle_card.is_land o
      | Target_planeswalker -> (lookup_def t o).is_planeswalker
      | Target_nonland_permanent | Target_opponent_nonland_permanent ->
        Card.Oracle_card.is_permanent o && not (Card.Oracle_card.is_land o)
      | Target_artifact_or_creature ->
        face_has_type t o Artifact
        || Card.Oracle_card.is_creature o
      | Target_artifact_or_enchantment | Target_opponent_artifact_or_enchantment ->
        face_has_type t o Artifact || face_has_type t o Enchantment
      | _ -> Card.Oracle_card.is_permanent o
    in
    let search_seats =
      if any_gy then controller :: opponents_in_game t controller else [ controller ]
    in
    let found =
      List.find_map search_seats ~f:(fun s ->
        List.find (player t s).graveyard ~f:(fun id ->
          (match target with Some (Permanent chosen) -> Ids.Card_instance_id.equal id chosen | _ -> true)
          && pred (obj_exn t id).oracle))
    in
    (match found with
     | Some cid ->
       let obj = obj_exn t cid in
       let mv = Card.Oracle_card.mana_value obj.oracle in
       Cr_engine_zones.enter_battlefield_object
         t
         obj
         ~controller
         ~aura_target:None
         ~force_tapped:tapped
         ();
       if lose_mv_life && mv > 0 then
         after_choice t (fun () -> lose_life t controller mv ~reason:source_name ());
       sprintf "Reanimated %s" obj.oracle.name
     | None -> "No matching card in graveyard")
  | Board_wipe_by_types { types; exile; opp_only; exclude_self; max_mv } ->
    let victims =
      List.filter_map t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some obj, Some ev
          when (not obj.phased_out)
               && List.exists types ~f:(List.mem ev.types ~equal:Card.Card_type.equal)
               && ((not opp_only) || not (Seat.equal ev.controller controller))
               && ((not exclude_self) || not (Ids.Card_instance_id.equal obj.id source_id))
               && Option.value_map max_mv ~default:true ~f:(fun cap -> ev.mana_value <= cap)
          -> Some obj
        | _ -> None)
    in
    let count = wipe ~exile victims in
    sprintf "%s %d permanent(s)" (if exile then "Exiled" else "Destroyed") count
  | Search_library { card_types; basic_only; land_subtypes; to_zone; to_top; tapped; count }
    ->
    let matches =
      List.filter p.library ~f:(fun id ->
        let obj = obj_exn t id in
        let zone_ok =
          (not (Zone.equal to_zone Battlefield))
          || Card.Oracle_card.is_permanent obj.oracle
        in
        let type_ok =
          List.is_empty card_types
          || List.exists card_types ~f:(fun ct ->
               List.mem obj.oracle.types ct ~equal:Card.Card_type.equal)
        in
        let basic_ok = (not basic_only) || is_true_basic_land obj.oracle in
        let sub_ok =
          match land_subtypes with
          | None -> true
          | Some allowed ->
            let def = lookup_def t obj.oracle in
            let blts =
              List.filter_map def.subtypes ~f:(function
                | Subtype.Basic b -> Some b
                | _ -> None)
            in
            List.exists blts ~f:(fun b -> List.mem allowed b ~equal:Basic_land_type.equal)
        in
        zone_ok && type_ok && basic_ok && sub_ok)
    in
    let finish picks =
      (match to_zone with
       | Library ->
         conceal_reordered_cards t picks;
         p.library <- remaining p.library picks
       | Battlefield ->
         enter_battlefield_together t ~force_tapped:tapped
           (List.map picks ~f:(fun id -> obj_exn t id, controller))
       | Hand | Graveyard | Exile -> moves ~top:to_top to_zone picks
       | Command | Stack | Outside_game -> ());
      (* Entry replacements can suspend the search again. Shuffle only once all
         entries finish, before the next instruction or Stack_resolved. *)
      after_choice t (fun () ->
        let shuffled = shuffled_library t p.library in
        p.library <-
          (match to_zone with
           | Library -> if to_top then picks @ shuffled else shuffled @ picks
           | _ -> shuffled))
    in
    (match count, matches with
     | 1, _ :: _ ->
       let header =
         match card_types, to_zone with
         | [ Land ], Battlefield -> "Search for a land"
         | _ -> "Search your library"
       in
       let options = List.map matches ~f:(fun id -> (obj_exn t id).oracle.name) in
       choose_one t controller header (options @ [ "Fail to find" ]) (fun i ->
         finish (Option.to_list (List.nth matches i)))
     | _ ->
       choose_cards t controller Action.Prompt_kind.multi_card_search_header
         ~min:0 ~max:(Int.max 0 count) matches finish);
    source_name
  | Each_opp_discards n ->
    let seats = List.filter (apnap_order_in_game t ~active:t.active_seat)
      ~f:(fun s -> not (Seat.equal s controller)) in
    discard_from_hands t seats n;
    source_name
  | Target_player_discards n ->
    (match target with
     | Some (Player s) -> discard_from_hands t [ s ] n
     | _ -> ());
    source_name
  | Wheel { each_player; draw } ->
    let seats_to_wheel =
      if each_player
      then apnap_order_in_game t ~active:t.active_seat
      else if (player t controller).alive
      then [ controller ]
      else []
    in
    let hands = List.map seats_to_wheel ~f:(fun s ->
      let ids = (player t s).hand in
      s, List.length ids, ids) in
    discard_together t hands;
    let draw_n = Int.max 0 draw in
    after_choice t (fun () ->
      for_players t seats_to_wheel ~f:(fun s -> draw_cards t s draw_n));
    sprintf
      "Wheeled %d player(s) (discard hand, draw %d)"
      (List.length seats_to_wheel)
      draw_n
  | Deal_damage_x_to_target ->
    let amt = Int.max 0 x_value in
    (match target with
     | Some tgt when amt > 0 -> sprintf "Dealt %d damage (X=%d)" (damage tgt amt) amt
     | _ -> "Dealt 0 damage")
  | Flicker_target ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some victim when Zone.equal victim.zone Battlefield ->
          let owner = victim.owner in
          let is_tok = victim.is_token in
          ignore (move_object_to_zone t victim ~to_zone:Exile () : Zone.t);
          if (not is_tok) && Zone.equal victim.zone Exile && (player t owner).alive
          then (
            Cr_engine_zones.enter_battlefield_object
              t
              victim
              ~controller:owner
              ~aura_target:None
              ();
            sprintf "Flickered %s" victim.oracle.name)
          else sprintf "Exiled %s" victim.oracle.name
        | _ -> "Target left battlefield")
     | _ -> "No target")
  | Modal { modes; _ } ->
    (match modes with
     | (_, _, first_eff) :: _ ->
       resolve_effect
         t
         ~controller
         ~source_id
         ~source_name
         ~target
         ~x_value
         ~trigger_amount
         ~affected_seat
         first_eff
     | [] -> "Resolved")
;;

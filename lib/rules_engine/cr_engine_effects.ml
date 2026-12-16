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
  t.active_effects
  <- { id
     ; source_id
     ; source_controller
     ; timestamp = next_ts t
     ; duration = Until_end_of_turn
     ; filter
     ; modification
     ; from_static_ability = false
     }
     :: t.active_effects;
  match modification with
  | Cr_layers.Modification.Modify_pt (_, dt) when dt < 0 ->
    (match t.resolving_stack_context with
     | Some (sid, actor, sname, _) ->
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

let loot_discard t ~treasure seat =
  let hand = (player t seat).hand in
  let options = List.map hand ~f:(fun id -> (obj_exn t id).oracle.name) in
  choose_one t seat "Choose a card to discard" options (fun i ->
    let obj = obj_exn t (List.nth_exn hand i) in
    ignore (move_object_to_zone t obj ~to_zone:Graveyard () : Zone.t);
    if treasure then ignore (create_token t ~controller:seat Dsl.Token_spec.treasure : Cr_object.t))
;;

let pendant_land t seat =
  draw_one t seat;
  let lands = List.filter_map (player t seat).hand ~f:(fun id ->
    let obj = obj_exn t id in
    Option.some_if (Card.Oracle_card.is_land obj.oracle) obj) in
  if not (List.is_empty lands) then (
    let options = List.map lands ~f:(fun obj -> obj.oracle.name) @ [ "Decline" ] in
    choose_one t seat "Pendant of Prosperity — put a land onto the battlefield?" options (fun i ->
      Option.iter (List.nth lands i) ~f:(fun obj ->
        remove_from_zone t obj;
        enter_battlefield_object t obj ~controller:seat ~aura_target:None ())))
;;

let rec resolve_effect
  ?(selected : Action.Target.t list = [])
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
  let still_legal spec target =
    List.mem (enumerate_targets_for_spec t ~caster:controller spec) (Some target)
      ~equal:(Option.equal Action.Target.equal)
  in
  let move ?(top = true) zone id =
    ignore (move_object_to_zone t (obj_exn t id) ~to_zone:zone ~to_top:top () : Zone.t)
  in
  let remaining ids selected =
    List.filter ids ~f:(fun id -> not (List.mem selected id ~equal:Ids.Card_instance_id.equal))
  in
  let order header ids f =
    let n = List.length ids in
    if n <= 1 then f ids else choose_cards t controller header ~min:n ~max:n ids f
  in
  let draw n = Fn.apply_n_times ~n (fun () -> draw_one t controller) () in
  let discard n ids =
    choose_cards t controller "Choose cards to discard" ~min:n ~max:n ids
      (List.iter ~f:(move Graveyard))
  in
  let search zone max ids =
    choose_cards t controller "Search your library" ~min:0 ~max ids (fun picks ->
      List.iter picks ~f:(move zone);
      p.library <- shuffle_ids t.rng p.library)
  in
  match eff with
  | Nop -> "Resolved"
  | Sequence effs ->
    let rec run = function
      | [] -> ()
      | e :: rest ->
        ignore (resolve_effect ~selected t ~controller ~source_id ~source_name ~target ~x_value
                  ~trigger_amount ~affected_seat e : string);
        if not (List.is_empty rest) then after_choice t (fun () -> run rest)
    in
    run effs;
    source_name
  | May optional_eff ->
    choose_one t controller source_name [ "Accept"; "Decline" ] (fun i ->
      if i = 0 then
        ignore (resolve_effect ~selected t ~controller ~source_id ~source_name ~target ~x_value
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
    List.iter (all_seats t) ~f:(fun s ->
      List.iter (player t s).graveyard ~f:(fun id ->
        ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Exile () : Zone.t)));
    "Exiled all graveyards"
  | Toad_win ->
    let obj = obj_exn t source_id in
    if Map.fold obj.counters ~init:0 ~f:(fun ~key:_ ~data n -> n + data) >= 20 || List.length p.hand >= 20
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
           remove_from_zone t obj;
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
    let obj = obj_exn t source_id in
    if Zone.equal obj.zone Battlefield then Cr_object.add_counters obj Quest 1;
    source_name
  | Yes_man_soldiers ->
    let owner = (obj_exn t source_id).owner in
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
    if Zone.equal obj.zone Graveyard then
      p.locust_returns <- (source_id, obj.timestamp) :: p.locust_returns;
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
    resolve_effect t ~controller ~source_id ~source_name ~target ~x_value ~trigger_amount
      ~affected_seat (Deal_damage_to_affected_player trigger_amount)
  | Deal_damage_to_affected_player n ->
    (* The player is determined by the event. No targeting or ward check. *)
    (match affected_seat with
     | Some seat when (player t seat).alive ->
       resolve_effect t ~controller ~source_id ~source_name ~target:(Some (Player seat))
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
    Fn.apply_n_times ~n:(Int.max 0 count) (fun () -> draw_one t controller) ();
    sprintf "Drew %d card(s)" (Int.max 0 count)
  | Each_player_draws n ->
    List.iter (apnap_order_in_game t ~active:t.active_seat) ~f:(fun s ->
      if (player t s).alive then Fn.apply_n_times ~n (fun () -> draw_one t s) ());
    sprintf "Each player drew %d card(s)" n
  | Target_player_draws n ->
    let dst =
      match target with
      | Some (Player s) -> s
      | _ -> controller
    in
    Fn.apply_n_times ~n (fun () -> draw_one t dst) ();
    sprintf "%s drew %d card(s)" (Seat.to_string dst) n
  | Draw_x ->
    Fn.apply_n_times ~n:(Int.max 0 x_value) (fun () -> draw_one t controller) ();
    sprintf "Drew %d card(s)" (Int.max 0 x_value)
  | Each_player_draws_x ->
    let n = Int.max 0 x_value in
    List.iter (apnap_order_in_game t ~active:t.active_seat) ~f:(fun s ->
      if (player t s).alive then Fn.apply_n_times ~n (fun () -> draw_one t s) ());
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
      | Some (Player s), _ when (player t s).alive -> Some s
      | _, Some s when (player t s).alive && not (Seat.equal s controller) -> Some s
      | _ -> List.find (opponents_in_game t controller) ~f:(fun s -> (player t s).alive)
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
    List.iter (all_seats t) ~f:(fun s ->
      ignore
        (deal_damage
           t
           ~source_id:(Some source_id)
           ~source_controller:controller
           ~source_name
           ~target:(Player s)
           ~amount:n
           ~is_combat:false
           ()
         : int));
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
  | Deal_damage_to_target 2 when String.equal source_name "Forked Bolt" && not (List.is_empty selected) ->
    List.iter (Option.to_list target @ selected) ~f:(fun chosen ->
      if still_legal Any_target chosen then
      ignore (resolve_effect t ~controller ~source_id ~source_name ~target:(Some chosen)
                ~x_value ~trigger_amount ~affected_seat (Deal_damage_to_target 1) : string));
    source_name
  | Deal_damage_to_target n ->
    let amt = if n < 0 then trigger_amount else n in
    let src_obj = find_obj t source_id in
    let src_ev = Map.find eval source_id in
    let deathtouch =
      Option.value_map src_ev ~default:false ~f:(fun ev ->
        Evaluated_characteristics.has_keyword ev Deathtouch)
    in
    let lifelink =
      Option.value_map src_ev ~default:false ~f:(fun ev ->
        Evaluated_characteristics.has_keyword ev Lifelink)
    in
    let is_cmd = Option.value_map src_obj ~default:false ~f:(fun o -> o.is_commander) in
    (match target with
     | Some tgt ->
       let dealt =
         deal_damage
           t
           ~source_id:(Some source_id)
           ~source_controller:controller
           ~source_name
           ~target:tgt
           ~amount:amt
           ~is_combat:false
           ~deathtouch
           ~lifelink
           ~is_commander:is_cmd
           ()
       in
       sprintf "Dealt %d damage" dealt
     | None -> "No legal target")
  | Deal_damage_each_opponent n ->
    let src_ev = Map.find eval source_id in
    let deathtouch =
      Option.value_map src_ev ~default:false ~f:(fun ev ->
        Evaluated_characteristics.has_keyword ev Deathtouch)
    in
    let lifelink =
      Option.value_map src_ev ~default:false ~f:(fun ev ->
        Evaluated_characteristics.has_keyword ev Lifelink)
    in
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      ignore
        (deal_damage
           t
           ~source_id:(Some source_id)
           ~source_controller:controller
           ~source_name
           ~target:(Player opp)
           ~amount:n
           ~is_combat:false
           ~deathtouch
           ~lifelink
           ()
         : int));
    sprintf "Dealt %d damage to each opponent" n
  | Deal_damage_each_opp_and_creatures n ->
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      ignore
        (deal_damage
           t
           ~source_id:(Some source_id)
           ~source_controller:controller
           ~source_name
           ~target:(Player opp)
           ~amount:n
           ~is_combat:false
           ()
         : int));
    List.iter t.battlefield ~f:(fun id ->
      match Map.find eval id with
      | Some ev
        when (not (Seat.equal ev.controller controller))
             && (Evaluated_characteristics.is_creature ev || (Dsl.lookup (Cr_object.current_face (obj_exn t id))).is_planeswalker) ->
        ignore
          (deal_damage
             t
             ~source_id:(Some source_id)
             ~source_controller:controller
             ~source_name
             ~target:(Permanent id)
             ~amount:n
             ~is_combat:false
             ()
           : int)
      | _ -> ());
    sprintf "Dealt %d damage to each opponent and their creatures" n
  | Deal_damage_each_opp_creature n ->
    List.iter t.battlefield ~f:(fun id ->
      match Map.find eval id with
      | Some ev
        when (not (Seat.equal ev.controller controller))
             && Evaluated_characteristics.is_creature ev ->
        ignore
          (deal_damage
             t
             ~source_id:(Some source_id)
             ~source_controller:controller
             ~source_name
             ~target:(Permanent id)
             ~amount:n
             ~is_combat:false
             ()
           : int)
      | _ -> ());
    sprintf "Dealt %d damage to each opponent's creature" n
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
          ignore (create_token t ~controller:victim_ctrl tok : Cr_object.t);
          sprintf "Destroyed %s and gave %s token" victim.oracle.name tok.name
        | _ -> "Target left battlefield")
     | _ -> "No target")
  | Exile_target_and_give_token tok ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid, Map.find eval tid with
        | Some victim, Some ev when Zone.equal victim.zone Battlefield ->
          let victim_ctrl = ev.controller in
          ignore (move_object_to_zone t victim ~to_zone:Exile () : Zone.t);
          ignore (create_token t ~controller:victim_ctrl tok : Cr_object.t);
          sprintf "Exiled %s and gave %s token" victim.oracle.name tok.name
        | _ -> "Target left battlefield")
     | _ -> "No target")
  | Bounce_target ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some victim when Zone.equal victim.zone Battlefield ->
          ignore (move_object_to_zone t victim ~to_zone:Hand () : Zone.t);
          sprintf "Returned %s to hand" victim.oracle.name
        | _ -> "Target left battlefield")
     | Some (Stack_item sid) ->
       (match List.find t.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id sid) with
        | Some item ->
          t.stack
          <- List.filter t.stack ~f:(fun s ->
               not (Ids.Stack_item_id.equal s.stack_id sid));
          (match item.kind with
           | Spell { obj_id; is_copy = false; _ } ->
             ignore (move_object_to_zone t (obj_exn t obj_id) ~to_zone:Hand () : Zone.t)
           | _ -> ());
          sprintf "Returned %s from stack to hand" item.card_name
        | None -> "Target spell gone")
     | _ -> "No target")
  | Waker_choose_card ->
    let ids = List.take p.library 2 in
    if not (List.is_empty ids) then (
      let options = List.map ids ~f:(fun id -> (obj_exn t id).oracle.name) in
      t.pending_prompt <- Some (controller, Choose_options
        { header = "Waker of Waves — put one card into your hand"; min_choices = 1; max_choices = 1; options });
      t.pending_continuation <- Some (Choose_waker_card ids));
    "Looked at the top two cards"
  | Tuck_target_to_library ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some victim when Zone.equal victim.zone Battlefield ->
          t.pending_prompt <- Some (victim.owner, Choose_options
            { header = "Put " ^ victim.oracle.name ^ " on top or bottom of your library?"
            ; min_choices = 1; max_choices = 1; options = [ "Top"; "Bottom" ] });
          t.pending_continuation <- Some (Choose_library_end tid);
          "Owner chooses top or bottom"
        | _ -> "Target left battlefield")
     | _ -> "No target")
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
    let count = ref 0 in
    List.iter victims ~f:(fun obj ->
      if exile
      then (
        ignore (move_object_to_zone t obj ~to_zone:Exile () : Zone.t);
        incr count)
      else if destroy_permanent t obj ~bypass_indestructible:false ()
      then incr count);
    if gain_life_per_destroyed && !count > 0
    then gain_life t controller !count ~reason:source_name;
    sprintf "%s %d creature(s)" (if exile then "Exiled" else "Destroyed") !count
  | Board_exile_by_type card_type ->
    let victims =
      List.filter_map t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some obj, Some ev
          when (not obj.phased_out)
               && List.mem ev.types card_type ~equal:Card.Card_type.equal -> Some obj
        | _ -> None)
    in
    List.iter victims ~f:(fun obj ->
      ignore (move_object_to_zone t obj ~to_zone:Exile () : Zone.t));
    sprintf "Exiled %d permanent(s)" (List.length victims)
  | Bounce_attackers ->
    let attackers =
      List.filter t.battlefield ~f:(fun id ->
        attacking t id && not (obj_exn t id).phased_out
        && Option.exists (Map.find eval id) ~f:Evaluated_characteristics.is_creature)
    in
    List.iter attackers ~f:(move Hand);
    sprintf "Returned %d attackers to hand" (List.length attackers)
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
    List.iter victims ~f:(fun obj ->
      ignore (move_object_to_zone t obj ~to_zone:Hand () : Zone.t));
    sprintf "Returned %d permanent(s) to hand" (List.length victims)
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
              (match
                 Cr_mana.solve_payment
                   ~pool:(player t tc).mana_pool
                   ~sources:(untapped_mana_sources t tc)
                   ~cost:(Cr_mana_cost.make ~generic:tax [])
                   ()
               with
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
            t.stack
            <- List.filter t.stack ~f:(fun s ->
                 not (Ids.Stack_item_id.equal s.stack_id sid));
            (match target_item.kind with
             | Spell { obj_id; is_copy = false; _ } ->
               ignore
                 (move_object_to_zone t (obj_exn t obj_id) ~to_zone:Graveyard () : Zone.t)
             | _ -> ());
            ignore
              (emit
                 t
                 (Stack_countered
                    { stack_id = target_item.origin_stack_id
                    ; card_name = target_item.card_name
                    ; countered_by = controller
                    })
               : Ids.Event_seq.t);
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
            sprintf "Countered %s" target_item.card_name))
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
    sprintf "Created %d %s token(s)" count token.name
  | Create_x_tokens token ->
    let n = Int.max 0 x_value in
    Fn.apply_n_times
      ~n
      (fun () -> ignore (create_token t ~controller token : Cr_object.t))
      ();
    sprintf "Created %d %s token(s)" n token.name
  | Scry n | Surveil n ->
    let top, rest = split_n p.library n in
    let surveil = match eff with Surveil _ -> true | _ -> false in
    let header = if surveil then "Surveil — select cards for the graveyard"
                 else "Scry — select cards for the bottom in order" in
    choose_cards t controller header ~min:0 ~max:n top (fun picks ->
      if surveil then List.iter picks ~f:(move Graveyard);
      order "Order remaining cards, top first" (remaining top picks) (fun keep ->
        p.library <- keep @ rest @ (if surveil then [] else picks)));
    source_name
  | Mill_self n ->
    let milled, rest = split_n p.library n in
    p.library <- rest;
    List.iter milled ~f:(fun id ->
      ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard () : Zone.t));
    sprintf "Milled %d card(s)" (List.length milled)
  | Mill_target_player n ->
    let dst =
      match target with
      | Some (Player s) -> s
      | _ -> controller
    in
    let dp = player t dst in
    let milled, rest = split_n dp.library n in
    dp.library <- rest;
    List.iter milled ~f:(fun id ->
      ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard () : Zone.t));
    sprintf "%s milled %d" (Seat.to_string dst) (List.length milled)
  | Each_opp_mills_hand_size ->
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      let op = player t opp in
      if op.alive
      then (
        let n = List.length op.hand in
        let milled, rest = split_n op.library n in
        op.library <- rest;
        List.iter milled ~f:(fun id ->
          ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard () : Zone.t))));
    "Each opponent milled equal to hand size"
  | Discard_self n ->
    let to_disc = List.take (List.rev p.hand) n in
    List.iter to_disc ~f:(fun id ->
      ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard () : Zone.t));
    sprintf "Discarded %d card(s)" (List.length to_disc)
  | Each_player_loots ->
    let seats = apnap_order_in_game t ~active:t.active_seat in
    List.iter seats ~f:(draw_one t);
    for_players t seats ~f:(loot_discard t ~treasure:false);
    "Each player draws and discards"
  | Choose_loot { treasure } ->
    draw_one t controller;
    loot_discard t ~treasure controller;
    "Draw and discard"
  | Loot { draw = count; discard = n } ->
    draw count;
    discard n p.hand;
    source_name
  | Thirst_for_knowledge ->
    draw 3;
    let artifacts = List.filter p.hand ~f:(fun id ->
      let o = (obj_exn t id).oracle in
      List.mem o.types Artifact ~equal:Card.Card_type.equal && not (Dsl.lookup o).is_planeswalker)
    in
    if List.is_empty artifacts then discard 2 p.hand
    else choose_one t controller source_name [ "Discard an artifact"; "Discard two cards" ]
      (fun i -> if i = 0 then discard 1 artifacts else discard 2 p.hand);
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
      if Map.mem eval source_id then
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
      ~min:1 ~max:1 lands (List.iter ~f:(move Hand));
    source_name
  | Return_land_to_hand ->
    if Map.mem eval source_id then
      ignore (move_object_to_zone t (obj_exn t source_id) ~to_zone:Hand () : Zone.t);
    "Returned land to hand"
  | Untap_enchanted ->
    Option.iter (obj_exn t source_id).attached_to ~f:(fun id -> untap_permanent t (obj_exn t id));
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
  | Sacrifice_former_wearer id ->
    (match Map.find eval id with
     | Some ev when Seat.equal ev.controller controller ->
       ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard () : Zone.t)
     | _ -> ());
    "Grafted Wargear unattached"
  | Optional_equipment_draw | Nahiri_soldier | Nahiri_equipment ->
    let choice, ids, header =
      match eff with
      | Optional_equipment_draw -> Draw_optional, [], "Puresteel Paladin — draw a card?"
      | Nahiri_soldier ->
        let soldier = create_token t ~controller
            { Dsl.Token_spec.soldier_1_1_tapped with tapped = false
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
    if List.length options > 1 then (
      t.pending_prompt <- Some (controller, Choose_options { header; min_choices = 1; max_choices = 1; options });
      t.pending_continuation <- Some (Choose_equipment (choice, ids)));
    header
  | Nahiri_blade ->
    ignore (create_token t ~controller
      { Dsl.Token_spec.treasure with name = "Stoneforged Blade"; subtypes = [ Equipment ]
      ; keywords = [ Indestructible ] } : Cr_object.t);
    "Created Stoneforged Blade"
  | Transform_heliod ->
    let obj = obj_exn t source_id in
    if Map.mem eval source_id && Option.is_none obj.copy_of then (
      obj.copy_of <- Some { obj.oracle with name = "Heliod, the Warped Eclipse"
        ; power = Some 4; toughness = Some 6; types = [ Enchantment; Creature ]
        ; mana_cost = Card.Mana_cost.make ~generic:2 [ W; U ] });
    "Transformed Heliod"
  | Transform_urabrask | Great_work_final ->
    let obj = obj_exn t source_id in
    let final = Dsl.Effect.equal eff Great_work_final in
    if final then p.great_work_access <- true;
    if Map.mem eval source_id && Bool.equal final (Option.is_some obj.copy_of) then (
      ignore (move_object_to_zone t obj ~to_zone:Exile () : Zone.t);
      remove_from_zone t obj;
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
       let burn target =
         ignore (deal_damage t ~source_id:(Some source_id) ~source_controller:controller
           ~source_name:"The Great Work" ~target ~amount:3 ~is_combat:false () : int)
       in
       burn (Player opp);
       Map.iteri eval ~f:(fun ~key:id ~data:ev ->
         if Seat.equal ev.controller opp && Evaluated_characteristics.is_creature ev
         then burn (Permanent id))
     | _ -> ());
    "Dealt 3 damage to opponent and their creatures"
  | Tezzeret_ultimate ->
    let ids = List.take p.library 10 in
    List.iter ids ~f:(fun id -> ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Exile () : Zone.t));
    List.iter ids ~f:(fun id ->
      let o = obj_exn t id in
      if Zone.equal o.zone Exile && List.mem o.oracle.types Artifact ~equal:Card.Card_type.equal
         && not (Dsl.lookup (Cr_object.current_face o)).is_planeswalker then (
        remove_from_zone t o;
        enter_battlefield_object t o ~controller ~aura_target:None ()));
    "Exiled ten and put artifacts onto the battlefield"
  | Untap_self ->
    (match find_obj t source_id with
     | Some o -> o.tapped <- false
     | None -> ());
    "Untapped " ^ source_name
  | Untap_all_own_nonlands ->
    List.iter t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval id with
      | Some o, Some ev
        when (not o.phased_out)
             && Seat.equal ev.controller controller
             && not (Evaluated_characteristics.is_land ev) -> o.tapped <- false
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
     | Some o when Zone.equal o.zone Battlefield ->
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
    add_eot_effect
      t
      ~source_id:(Some source_id)
      ~source_controller:controller
      ~filter:(Specific source_id)
      ~modification:(Add_keyword kw);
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
      | Action.Target.Permanent id when still_legal Target_creature (Permanent id) ->
        (obj_exn t id).cant_block_this_turn <- true
      | _ -> ());
    source_name
  | Turn_face_up -> failwith "Turning face up is a special action"
  | Falcon_give ids ->
    (match target with
     | Some (Player recipient) when (player t recipient).alive ->
       let count = List.count ids ~f:(fun id ->
         match Map.find eval id with
         | Some ev when Seat.equal ev.controller controller ->
           let obj = obj_exn t id in
           fire_triggers_for_event t ~event:On_lose_control_of_self ~only_source:id ();
           t.active_effects <- { id = next_eff_id t; source_id = Some source_id
             ; source_controller = controller; timestamp = next_ts t; duration = Permanent_indefinite
             ; filter = Specific id; modification = Set_controller recipient
             ; from_static_ability = false } :: t.active_effects;
           obj.controller <- recipient;
           obj.summoning_sick <- true;
           true
         | _ -> false) in
       draw count
     | _ -> ());
    source_name
  | Redirect ->
    (match target with
     | Some (Stack_item sid) ->
       Option.iter (List.find t.stack ~f:(fun item -> Ids.Stack_item_id.equal sid item.stack_id))
         ~f:(fun item ->
           let candidates = enumerate_targets_for_spec t ~caster:item.controller item.target_rule
             |> List.filter_opt |> List.filter ~f:(fun c ->
               not (Option.equal Action.Target.equal (Some c) item.target)
               && not (Action.Target.equal c (Stack_item sid))) in
           let label = function
             | Action.Target.Player s -> Seat.to_string s
             | Permanent id -> (Cr_object.current_face (obj_exn t id)).name
             | Stack_item id -> "Stack #" ^ Ids.Stack_item_id.to_string id
           in
           choose_one t controller "Choose a new target" (List.map candidates ~f:label) (fun i ->
             check_ward_trigger t ~caster:item.controller ~target:(List.nth candidates i) ~stack_id:sid;
             t.stack <- List.map t.stack ~f:(fun current ->
               if Ids.Stack_item_id.equal current.stack_id sid
               then { current with target = List.nth candidates i }
               else current)))
     | _ -> ());
    source_name
  | Donate_target_to_opponent ->
    (match target with
     | Some (Permanent tid) ->
       let alive_opps = List.filter_map selected ~f:(function
         | Player s when (player t s).alive -> Some s
         | _ -> None) in
       (match find_obj t tid, alive_opps with
        | Some o, [ opp ] when still_legal Opponent_player (Player opp)
                            && still_legal Target_own_permanent (Permanent tid) ->
          fire_triggers_for_event t ~event:On_lose_control_of_self ~only_source:tid ();
          t.active_effects
          <- { id = next_eff_id t
             ; source_id = Some source_id
             ; source_controller = controller
             ; timestamp = next_ts t
             ; duration = Permanent_indefinite
             ; filter = Specific tid
             ; modification = Set_controller opp
             ; from_static_ability = false
             }
             :: t.active_effects;
          o.controller <- opp;
          o.summoning_sick <- true;
          sprintf "%s gained control of %s" (Seat.to_string opp) o.oracle.name
        | _ -> "No valid donation target")
     | _ -> "No target")
  | Activate_donation (_, None) -> failwith "Missing activation recipient"
  | Activate_donation (kind, Some recipient) ->
    let id = match target with Some (Permanent id) -> id | _ -> source_id in
    let valid = (player t recipient).alive && not (player t recipient).teferis_protection_active in
    if valid && (match kind with `Defector -> true | _ -> false) then (
      draw_one t controller;
      draw_one t controller);
    (match Map.find eval id with
     | Some ev when valid && Seat.equal ev.controller controller ->
       let obj = obj_exn t id in
       if not (Seat.equal recipient controller) then
         fire_triggers_for_event t ~event:On_lose_control_of_self ~only_source:id ();
       t.active_effects <-
         { id = next_eff_id t; source_id = Some source_id; source_controller = controller
         ; timestamp = next_ts t; duration = Permanent_indefinite; filter = Specific id
         ; modification = Set_controller recipient; from_static_ability = false } :: t.active_effects;
       obj.controller <- recipient;
       if not (Seat.equal recipient controller) then (
         obj.summoning_sick <- true;
         match kind with
         | `Stiltzkin -> draw_one t controller
         | `Yes_man ->
           queue_trigger t ~source_id:id ~source_name ~controller
             ~label:"Yes Man — draw and add a quest counter" Yes_man_reward
         | _ -> ())
     | _ -> ());
    "Resolved donation"
  | Donate_self_to_right_and_roll_d4_treasures ->
    let roll = Splittable_random.int t.rng ~lo:1 ~hi:4 in
    Fn.apply_n_times
      ~n:roll
      (fun () ->
        ignore (create_token t ~controller Dsl.Token_spec.treasure : Cr_object.t))
      ();
    (match prev_alive_seat t controller with
     | Some right_seat ->
       t.active_effects
       <- { id = next_eff_id t
          ; source_id = Some source_id
          ; source_controller = controller
          ; timestamp = next_ts t
          ; duration = Permanent_indefinite
          ; filter = Specific source_id
          ; modification = Set_controller right_seat
          ; from_static_ability = false
          }
          :: t.active_effects;
       (match find_obj t source_id with
        | Some o -> o.controller <- right_seat
        | None -> ())
     | None -> ());
    sprintf "Rolled %d for Treasures and passed right" roll
  | Exchange_control_targets ->
    (match target with
     | Some (Permanent own_id) ->
       (match
          ( Map.find eval own_id
          , List.find_map selected ~f:(function
              | Permanent id ->
                (match Map.find eval id, Map.find eval own_id with
                 | Some a, Some b when List.exists a.types ~f:(fun ty ->
                     List.mem b.types ty ~equal:Card.Card_type.equal) -> Some id
                 | _ -> None)
              | _ -> None) )
        with
        | Some mev, Some opp_id when still_legal Target_permanent (Permanent own_id)
                                  && still_legal Target_permanent (Permanent opp_id) ->
          let opp_ev = Map.find_exn eval opp_id in
          let opp_seat = opp_ev.controller in
          if not (Seat.equal mev.controller opp_seat) then
            List.iter [ own_id; opp_id ] ~f:(fun id ->
              fire_triggers_for_event t ~event:On_lose_control_of_self ~only_source:id ();
              (obj_exn t id).summoning_sick <- true);
          let ts = next_ts t in
          t.active_effects
          <- { id = next_eff_id t
             ; source_id = Some source_id
             ; source_controller = controller
             ; timestamp = ts
             ; duration = Permanent_indefinite
             ; filter = Specific own_id
             ; modification = Set_controller opp_seat
             ; from_static_ability = false
             }
             :: { id = next_eff_id t
                ; source_id = Some source_id
                ; source_controller = controller
                ; timestamp = ts
                ; duration = Permanent_indefinite
                ; filter = Specific opp_id
                ; modification = Set_controller mev.controller
                ; from_static_ability = false
                }
             :: t.active_effects;
          (obj_exn t own_id).controller <- opp_seat;
          (obj_exn t opp_id).controller <- mev.controller;
          sprintf "Exchanged control of %s and %s" mev.name opp_ev.name
        | _ -> "No matching permanent to exchange")
     | _ -> "No target")
  | Reclaim_owned_permanent ->
    (match target with
     | Some (Permanent tid) ->
       fire_triggers_for_event t ~event:On_lose_control_of_self ~only_source:tid ();
       (obj_exn t tid).summoning_sick <- true;
       t.active_effects
       <- { id = next_eff_id t
          ; source_id = Some source_id
          ; source_controller = controller
          ; timestamp = next_ts t
          ; duration = Permanent_indefinite
          ; filter = Specific tid
          ; modification = Set_controller controller
          ; from_static_ability = false
          }
          :: t.active_effects;
       (match find_obj t tid with
        | Some o -> o.controller <- controller
        | None -> ());
       "Reclaimed control of owned permanent"
     | _ -> "No target")
  | Reins_of_power ->
    (match target with
     | Some (Player opp) when (player t opp).alive ->
       let own_creatures =
         List.filter t.battlefield ~f:(fun id ->
           match Map.find eval id with
           | Some ev ->
             Seat.equal ev.controller controller
             && Evaluated_characteristics.is_creature ev
           | None -> false)
       in
       let opp_creatures =
         List.filter t.battlefield ~f:(fun id ->
           match Map.find eval id with
           | Some ev ->
             Seat.equal ev.controller opp && Evaluated_characteristics.is_creature ev
           | None -> false)
       in
       List.iter (own_creatures @ opp_creatures) ~f:(fun id ->
         fire_triggers_for_event t ~event:On_lose_control_of_self ~only_source:id ();
         (obj_exn t id).tapped <- false);
       List.iter own_creatures ~f:(fun id ->
         add_eot_effect
           t
           ~source_id:(Some source_id)
           ~source_controller:controller
           ~filter:(Specific id)
           ~modification:(Set_controller opp);
         add_eot_effect
           t
           ~source_id:(Some source_id)
           ~source_controller:controller
           ~filter:(Specific id)
           ~modification:(Add_keyword Haste));
       List.iter opp_creatures ~f:(fun id ->
         add_eot_effect
           t
           ~source_id:(Some source_id)
           ~source_controller:controller
           ~filter:(Specific id)
           ~modification:(Set_controller controller);
         add_eot_effect
           t
           ~source_id:(Some source_id)
           ~source_controller:controller
           ~filter:(Specific id)
           ~modification:(Add_keyword Haste));
       sprintf "Swapped creatures with %s until EOT" (Seat.to_string opp)
     | _ -> "No opponent target")
  | Search_land_to_battlefield { basic_only; subtypes; tapped } ->
    let found =
      List.filter p.library ~f:(fun id ->
        let obj = obj_exn t id in
        let def = lookup_def t obj.oracle in
        let blts =
          List.filter_map def.subtypes ~f:(function
            | Subtype.Basic b -> Some b
            | _ -> None)
        in
        let basic_ok = (not basic_only) || is_true_basic_land obj.oracle in
        let sub_ok =
          match subtypes with
          | None -> true
          | Some allowed ->
            List.exists blts ~f:(fun b -> List.mem allowed b ~equal:Basic_land_type.equal)
        in
        basic_ok && sub_ok && Card.Oracle_card.is_land obj.oracle)
    in
    if List.is_empty found then p.library <- shuffle_ids t.rng p.library
    else (
      let options = List.map found ~f:(fun id -> (obj_exn t id).oracle.name) @ [ "Fail to find" ] in
      t.pending_prompt <- Some (controller, Choose_options
        { header = "Search for a land"; min_choices = 1; max_choices = 1; options });
      t.pending_continuation <- Some (Choose_search_land (found, tapped)));
    source_name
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
      List.mem o.types Artifact ~equal:Card.Card_type.equal && not (Dsl.lookup o).is_planeswalker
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
        List.mem o.types Artifact ~equal:Card.Card_type.equal
        && not (lookup_def t o).is_planeswalker
      | Target_own_gy_instant_or_sorcery ->
        List.mem o.types Instant ~equal:Card.Card_type.equal
        || List.mem o.types Sorcery ~equal:Card.Card_type.equal
      | Target_own_gy_enchantment ->
        List.mem o.types Enchantment ~equal:Card.Card_type.equal
        && not (lookup_def t o).is_planeswalker
      | _ -> true
    in
    (match List.find p.graveyard ~f:(fun id ->
       (match target with Some (Permanent tid) -> Ids.Card_instance_id.equal tid id | _ -> true)
       && pred (obj_exn t id).oracle) with
     | Some gid ->
       let obj = obj_exn t gid in
       ignore (move_object_to_zone t obj ~to_zone:Hand () : Zone.t);
       sprintf "Returned %s from graveyard to hand" obj.oracle.name
     | None -> "No matching card in graveyard")
  | Return_gy_instant_or_sorcery_to_top ->
    (match target with
     | Some (Permanent gid) when List.mem p.graveyard gid ~equal:Ids.Card_instance_id.equal ->
       ignore (move_object_to_zone t (obj_exn t gid) ~to_zone:Library ~to_top:true () : Zone.t)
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
    List.iter gy ~f:(fun id ->
      ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Exile () : Zone.t));
    sprintf "Exiled %s's graveyard (%d cards)" (Seat.to_string dst) (List.length gy)
  | Exile_each_opp_gy ->
    let cnt = ref 0 in
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      List.iter (player t opp).graveyard ~f:(fun id ->
        ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Exile () : Zone.t);
        incr cnt));
    sprintf "Exiled %d cards from opponents' graveyards" !cnt
  | Exile_target_gy_card ->
    (match target with
     | Some (Permanent id) when Zone.equal (obj_exn t id).zone Graveyard ->
       ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Exile () : Zone.t)
     | _ -> ());
    source_name
  | Impulse_exile { count; until_next_turn } ->
    let top, rest = split_n p.library count in
    p.library <- rest;
    let exp_turn = if until_next_turn then t.turn + 1 else t.turn in
    List.iter top ~f:(fun id ->
      let obj = obj_exn t id in
      ignore (move_object_to_zone t obj ~to_zone:Exile () : Zone.t);
      obj.exiled_playable_by <- Some (controller, exp_turn));
    sprintf "Impulse-exiled %d card(s)" (List.length top)
  | Expressive_iteration ->
    let top = List.take p.library 3 in
    choose_cards t controller "Put one card into your hand" ~min:1 ~max:1 top (fun hand ->
      List.iter hand ~f:(move Hand);
      let rest = remaining top hand in
      choose_cards t controller "Put one card on the bottom" ~min:1 ~max:1 rest (fun bottom ->
        List.iter bottom ~f:(move ~top:false Library);
        List.iter (remaining rest bottom) ~f:(fun id ->
          move Exile id;
          (obj_exn t id).exiled_playable_by <- Some (controller, t.turn))));
    source_name
  | Dig_through_time ->
    let top, rest = split_n p.library 7 in
    choose_cards t controller "Put two cards into your hand" ~min:2 ~max:2 top (fun picks ->
      List.iter picks ~f:(move Hand);
      order "Order remaining cards on the bottom" (remaining top picks)
        (fun bottom -> p.library <- rest @ bottom));
    source_name
  | Brainstorm ->
    draw 3;
    choose_cards t controller "Return two cards, top first" ~min:2 ~max:2 p.hand
      (fun ids -> List.iter (List.rev ids) ~f:(move Library));
    source_name
  | Ponder ->
    let top, rest = split_n p.library 3 in
    order "Order the top three cards, top first" top (fun ids ->
      p.library <- ids @ rest;
      choose_one t controller "Ponder" [ "Keep order"; "Shuffle" ] (fun i ->
        if i = 1 then p.library <- shuffle_ids t.rng p.library;
        draw 1));
    source_name
  | Valakut_awakening ->
    choose_cards t controller "Select cards for the bottom in order" ~min:0 ~max:(List.length p.hand)
      p.hand (fun ids ->
        List.iter ids ~f:(move ~top:false Library);
        draw (List.length ids + 1));
    source_name
  | Sea_gate_restoration ->
    let n = List.length p.hand + 1 in
    Fn.apply_n_times ~n (fun () -> draw_one t controller) ();
    p.no_max_hand_size_forever <- true;
    sprintf "Sea Gate Restoration: drew %d cards" n
  | Approach_of_the_second_sun ->
    let cast_from_hand =
      match find_obj t source_id with
      | Some o -> o.cast_from_hand
      | None -> true
    in
    if cast_from_hand && p.approaches_cast_this_game >= 2
    then (
      let outcome = Event.Game_outcome.Winner controller in
      t.outcome <- Some outcome;
      ignore (emit t (Game_ended { outcome }) : Ids.Event_seq.t);
      sprintf
        "%s won the game via Approach of the Second Sun!"
        (Seat.to_string controller))
    else (
      gain_life t controller 7 ~reason:"Approach of the Second Sun";
      (match find_obj t source_id with
       | Some obj ->
         remove_from_zone t obj;
         Cr_object.reset_for_zone_change obj ~new_zone:Library ~new_timestamp:(next_ts t);
         let top6, rest = split_n p.library 6 in
         p.library <- top6 @ (obj.id :: rest)
       | None -> ());
      "Gained 7 life and put Approach of the Second Sun 7th from top")
  | Teferis_protection | Clever_concealment ->
    let protect = Dsl.Effect.equal eff Teferis_protection in
    if protect then (
      p.teferis_protection_active <- true;
      if Zone.equal (obj_exn t source_id).zone Stack then move Exile source_id);
    let rec phase id =
      let o = obj_exn t id in
      if not o.phased_out then (
        o.phased_out <- true;
        p.phased_attachments <- id :: p.phased_attachments;
        List.iter t.battlefield ~f:(fun other ->
          if Option.equal Ids.Card_instance_id.equal (obj_exn t other).attached_to (Some id)
          then phase other))
    in
    List.iter t.battlefield ~f:(fun id ->
      match Map.find eval id with
      | Some ev when Seat.equal ev.controller controller &&
          (protect || (not (Evaluated_characteristics.is_land ev)
            && List.mem selected (Permanent id) ~equal:Action.Target.equal)) -> phase id
      | _ -> ());
    source_name
  | Dawns_truce ->
    let gift = match selected with Player s :: _ -> Some s | _ -> None in
    Option.iter gift ~f:(draw_one t);
    p.hexproof_this_turn <- true;
    let grant kw = add_eot_effect t ~source_id:(Some source_id) ~source_controller:controller
      ~filter:(All_permanents_controlled_by controller) ~modification:(Add_keyword kw)
    in
    grant Hexproof;
    if Option.is_some gift then grant Indestructible;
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
    if not (Seat.equal controller active) && List.length (player t active).hand >= 4
    then
      ignore
        (deal_damage
           t
           ~source_id:(Some source_id)
           ~source_controller:controller
           ~source_name
           ~target:(Player active)
           ~amount:2
           ~is_combat:false
           ()
         : int);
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
          ignore (move_object_to_zone t victim ~to_zone:Library () : Zone.t);
          let op = player t owner in
          op.library <- shuffle_ids t.rng op.library;
          (match op.library with
           | top_id :: _ ->
             let top = obj_exn t top_id in
             if Card.Oracle_card.is_permanent top.oracle
             then (
               remove_from_zone t top;
               Cr_engine_zones.enter_battlefield_object
                 t
                 top
                 ~controller:owner
                 ~aura_target:None
                 ();
               sprintf "Chaos Warped %s into %s" victim.oracle.name top.oracle.name)
             else
               sprintf
                 "Chaos Warped %s (revealed nonpermanent %s)"
                 victim.oracle.name
                 top.oracle.name
           | [] -> "Chaos Warped (empty library)")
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
           choose_cards t opp "Gifts Ungiven — choose two for the graveyard" ~min:2 ~max:2
             (List.rev chosen) (fun grave ->
               List.iter grave ~f:(move Graveyard);
               List.iter (remaining chosen grave) ~f:(move Hand);
               p.library <- shuffle_ids t.rng p.library)
         in
         if List.length chosen = 4 then finish ()
         else choose_cards t controller "Gifts Ungiven — select another card or finish"
           ~min:0 ~max:1 ids (function id :: _ -> pick (id :: chosen) | [] -> finish ())
       in
       pick []
     | _ -> ());
    source_name
  | Promise_of_loyalty ->
    let rec collect choices = function
      | [] ->
        List.iter choices ~f:(fun (keep, _) ->
          Cr_object.add_counters (obj_exn t keep) Vow 1;
          t.active_effects <-
            { id = next_eff_id t; source_id = Some source_id; source_controller = controller
            ; timestamp = next_ts t; duration = Permanent_indefinite; filter = Specific keep
            ; modification = Cant_attack_seat controller; from_static_ability = false } :: t.active_effects);
        List.iter (List.rev choices) ~f:(fun (_, rest) -> List.iter rest ~f:(move Graveyard))
      | seat :: rest ->
        let ids = List.filter t.battlefield ~f:(fun id ->
          Option.exists (Map.find eval id) ~f:(fun ev ->
            Seat.equal ev.controller seat && Evaluated_characteristics.is_creature ev)) in
        choose_cards t seat "Choose a creature to keep" ~min:1 ~max:1 ids (function
          | [] -> collect choices rest
          | keep :: _ -> collect ((keep, remaining ids [ keep ]) :: choices) rest)
    in
    collect [] (apnap_order_in_game t ~active:t.active_seat);
    source_name
  | Minds_aglow ->
    let rec join total = function
      | [] ->
        List.iter (all_seats t) ~f:(fun s ->
          if (player t s).alive then Fn.apply_n_times ~n:total (fun () -> draw_one t s) ())
      | seat :: rest ->
        let sp = player t seat in
        let sources = untapped_mana_sources t seat in
        let max = Cr_mana.total_available_mana ~pool:sp.mana_pool ~sources in
        let plans = List.filter_map (List.range 0 (max + 1)) ~f:(fun n ->
          Option.map (Cr_mana.solve_payment ~pool:sp.mana_pool ~sources ~life_available:sp.life
            ~cost:(Cr_mana_cost.make ~generic:n []) ()) ~f:(fun plan -> n, plan)) in
        choose_one t seat (sprintf "Join forces — %d contributed" total)
          (List.map plans ~f:(fun (n, _) -> sprintf "Pay {%d}" n)) (fun i ->
            let n, plan = List.nth_exn plans i in
            execute_payment_plan t seat plan;
            join (total + n) rest)
    in
    join 0 (apnap_order_in_game t ~active:controller);
    source_name
  | Starfall_invocation ->
    let gift = match selected with Player s :: _ -> Some s | _ -> None in
    Option.iter gift ~f:(draw_one t);
    let victims = List.filter t.battlefield ~f:(fun id ->
      Option.exists (Map.find eval id) ~f:Evaluated_characteristics.is_creature) in
    List.iter victims ~f:(fun id ->
      ignore (destroy_permanent t (obj_exn t id) ~bypass_indestructible:false () : bool));
    if Option.is_some gift then (
      let ids = List.filter victims ~f:(fun id ->
        let obj = obj_exn t id in
        not obj.is_token && Card.Oracle_card.is_creature obj.oracle
        && List.mem p.graveyard id ~equal:Ids.Card_instance_id.equal) in
      choose_cards t controller "Return a creature destroyed this way" ~min:1 ~max:1 ids
        (List.iter ~f:(fun id ->
          let obj = obj_exn t id in
          remove_from_zone t obj;
          enter_battlefield_object t obj ~controller ~aura_target:None ())));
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
    if eligible source_id then (
      let candidates = List.filter (Option.value_map other ~default:t.battlefield ~f:List.return)
          ~f:(fun id -> not (Ids.Card_instance_id.equal source_id id) && eligible id) in
      choose_cards t controller "Pair with Tandem Lookout?" ~min:0 ~max:1 candidates
        (List.iter ~f:(fun id ->
          (obj_exn t source_id).paired_with <- Some id;
          (obj_exn t id).paired_with <- Some source_id)));
    source_name
  | Deathmark victim ->
    Option.iter victim ~f:(fun id ->
      if still_legal Target_creature (Permanent id) then
        ignore (destroy_permanent t (obj_exn t id) ~bypass_indestructible:false () : bool));
    resolve_effect t ~controller ~source_id ~source_name ~target ~x_value ~trigger_amount
      ~affected_seat (Mill_target_player 3)
  | Grasp_of_fate_etb -> source_name
  | Grasp_selected ids ->
    if Zone.equal (obj_exn t source_id).zone Battlefield then
      List.iter ids ~f:(fun id ->
        match Map.find eval id with
        | Some _ when still_legal Target_opponent_nonland_permanent (Permanent id) ->
          move Exile id;
          (obj_exn t id).exiled_by <- Some source_id
        | _ -> ());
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
          ignore (move_object_to_zone t cobj ~to_zone:Hand () : Zone.t);
          Option.value cobj.oracle.power ~default:0
        | None -> 0
      in
      if art_count >= 8 && returned_pow > 0
      then
        List.iter (opponents_in_game t controller) ~f:(fun opp ->
          lose_life t opp returned_pow ~reason:"Golbez, Crystal Collector" ());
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
          (match i with
           | 0 -> ignore (create_token t ~controller Dsl.Token_spec.treasure : Cr_object.t)
           | 1 -> draw 1
           | _ -> ignore (create_token t ~controller Dsl.Token_spec.shapeshifter_3_2 : Cr_object.t));
          lose_life t controller (i + 1) ~reason:source_name ()));
    source_name
  | Descent_into_avernus_upkeep ->
    (match find_obj t source_id with
     | Some o ->
       Cr_object.add_counters o Descent 2;
       let x = Cr_object.counter_count o Descent in
       List.iter (all_seats t) ~f:(fun s ->
         if (player t s).alive
         then (
           Fn.apply_n_times
             ~n:x
             (fun () ->
               ignore (create_token t ~controller:s Dsl.Token_spec.treasure : Cr_object.t))
             ();
           ignore
             (deal_damage
                t
                ~source_id:(Some source_id)
                ~source_controller:controller
                ~source_name:"Descent into Avernus"
                ~target:(Player s)
                ~amount:x
                ~is_combat:false
                ()
              : int)));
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
      Fn.apply_n_times ~n:x (fun () -> draw_one t controller) ());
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
       ignore
         (deal_damage
            t
            ~source_id:(Some source_id)
            ~source_controller:controller
            ~source_name:"Aetherflux Reservoir"
            ~target:tgt
            ~amount:50
            ~is_combat:false
            ()
          : int);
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
  | Each_opp_sacrifices_creature _ | Sacrifice_planeswalker ->
    let rec collect victims = function
      | [] -> List.iter (List.rev victims) ~f:(move Graveyard)
      | seat :: rest ->
        let options = List.filter t.battlefield ~f:(fun id ->
          let o = obj_exn t id in
          Option.value_map (Map.find eval id) ~default:false ~f:(fun ev ->
            Seat.equal ev.controller seat && not o.phased_out &&
            match eff with
            | Each_opp_sacrifices_creature { nontoken_only; token_only } ->
              Evaluated_characteristics.is_creature ev && (not nontoken_only || not o.is_token)
              && (not token_only || o.is_token)
            | _ -> (Dsl.lookup (Cr_object.current_face o)).is_planeswalker))
        in
        choose_cards t seat "Choose a permanent to sacrifice" ~min:1 ~max:1 options
          (fun ids -> collect (ids @ victims) rest)
    in
    collect [] (List.filter (apnap_order_in_game t ~active:t.active_seat)
                  ~f:(fun s -> not (Seat.equal s controller)));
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
     | Some eq, Some (Permanent tid) ->
       attach_equipment t eq (Some tid);
       sprintf "Attached %s" eq.oracle.name
     | Some eq, None ->
       attach_equipment t eq None;
       sprintf "Unattached %s" eq.oracle.name
     | _ -> "No target")
  | Bauble_peek ->
    (match target with
     | Some (Player s) when (player t s).alive ->
       p.bauble_draws <- source_id :: p.bauble_draws;
       (match (player t s).library with
        | id :: _ ->
          t.pending_prompt <- Some (controller, Choose_options
            { header = "Mishra's Bauble — top card"; min_choices = 1; max_choices = 1
            ; options = [ (obj_exn t id).oracle.name ] })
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
      t.pending_prompt <- Some (controller, Choose_options
        { header = "Sensei's Divining Top — choose order, top first"; min_choices = 1; max_choices = 1; options });
      t.pending_continuation <- Some (Choose_library_order orders));
    "Looked at the top three cards"
  | Top_draw_and_tuck ->
    draw_one t controller;
    (match find_obj t source_id with
     | Some o when Zone.equal o.zone Battlefield ->
       ignore (move_object_to_zone t o ~to_zone:Library ~to_top:true () : Zone.t)
     | _ -> ());
    "Drew a card and put Sensei's Divining Top on top of library"
  | Mystic_forge_exile_top ->
    (match p.library with
     | top_id :: _ ->
       ignore (move_object_to_zone t (obj_exn t top_id) ~to_zone:Exile () : Zone.t);
       "Mystic Forge exiled top card"
     | [] -> "Library empty")
  | Urza_spin ->
    p.library <- shuffle_ids t.rng p.library;
    (match p.library with
     | top_id :: _ ->
       let top = obj_exn t top_id in
       ignore (move_object_to_zone t top ~to_zone:Exile () : Zone.t);
       top.exiled_playable_by <- Some (controller, t.turn);
       top.chosen_label <- Some "Urza";
       sprintf "Urza exiled %s (playable this turn)" top.oracle.name
     | [] -> "Library empty")
  | Reckoner_bankbuster_draw ->
    draw_one t controller;
    (match find_obj t source_id with
     | Some o when Cr_object.counter_count o Charge = 0 ->
       ignore (create_token t ~controller Dsl.Token_spec.treasure : Cr_object.t);
       ignore (create_token t ~controller Dsl.Token_spec.pilot_1_1 : Cr_object.t);
       "Bankbuster drew a card + created Treasure & Pilot"
     | _ -> "Bankbuster drew a card")
  | Tezzeret_plus_two ->
    let x =
      Map.fold eval ~init:0 ~f:(fun ~key:id ~data:ev acc ->
        let is_pw = (lookup_def t (Cr_object.current_face (obj_exn t id))).is_planeswalker in
        if (not is_pw)
           && Seat.equal ev.controller controller
           && Evaluated_characteristics.is_artifact ev
        then acc + 1
        else acc)
    in
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      ignore
        (deal_damage
           t
           ~source_id:(Some source_id)
           ~source_controller:controller
           ~source_name:"Tezzeret, Master of the Bridge"
           ~target:(Player opp)
           ~amount:x
           ~is_combat:false
           ()
         : int));
    gain_life t controller x ~reason:"Tezzeret, Master of the Bridge";
    sprintf "Tezzeret +2: dealt %d to each opponent and gained %d life" x x
  | Pendant_of_prosperity_activate ->
    for_players t [ controller; (obj_exn t source_id).owner ] ~f:(pendant_land t);
    "Pendant of Prosperity activated"
  | Kwain_activate ->
    for_players t (apnap_order_in_game t ~active:t.active_seat) ~f:(fun seat ->
      choose_one t seat "Kwain — draw a card and gain 1 life?" [ "Draw"; "Decline" ] (fun i ->
        if i = 0 then (
          draw_one t seat;
          gain_life t seat 1 ~reason:"Kwain, Itinerant Meddler")));
    "Each player may draw and gain 1 life"
  | Loran_activate ->
    draw_one t controller;
    (match target with
     | Some (Player opp) -> draw_one t opp
     | _ -> ());
    "Loran: you and opponent each drew a card"
  | Sokrates_activate ->
    (match target with
     | Some (Permanent tid) ->
       (match Map.find eval tid with
        | Some ev ->
          t.combat.sokrates_protected
          <- (tid, ev.controller) :: t.combat.sokrates_protected;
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
            if suspected.suspected && not suspected.phased_out then suspected.goaded_by <- Some controller);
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
    (match
       List.find p.graveyard ~f:(fun id ->
         (match target with Some (Permanent tid) -> Ids.Card_instance_id.equal tid id | _ -> true)
         && List.mem (obj_exn t id).oracle.types Artifact ~equal:Card.Card_type.equal)
     with
     | Some aid ->
       p.emry_castable_artifacts <- Set.add p.emry_castable_artifacts aid;
       sprintf "Emry enabled casting %s from graveyard" (obj_exn t aid).oracle.name
     | None -> "No artifact in graveyard")
  | Torrential_gearhulk_etb -> failwith "Gearhulk casts through the stack"
  | Return_self_from_gy_to_hand ->
    (match find_obj t source_id with
     | Some o when Zone.equal o.zone Graveyard ->
       ignore (move_object_to_zone t o ~to_zone:Hand () : Zone.t);
       sprintf "Returned %s to hand" o.oracle.name
     | _ -> "Card not in graveyard")
  | Revival_revenge ->
    (match target with
     | Some (Permanent cid) when List.mem p.graveyard cid ~equal:Ids.Card_instance_id.equal ->
       let obj = obj_exn t cid in
       remove_from_zone t obj;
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
    if Zone.equal obj.zone Battlefield && Option.equal String.equal obj.chosen_label (Some "Warp") then (
      move Exile source_id;
      obj.chosen_label <- Some "Warped");
    source_name
  | Sorin_transform ->
    let obj = obj_exn t source_id in
    if p.life_gained_this_turn >= 3 && Map.mem eval source_id && Option.is_none obj.copy_of then (
      move Exile source_id;
      remove_from_zone t obj;
      obj.copy_of <- Some { obj.oracle with name = "Sorin, Ravenous Neonate"; types = []
        ; power = None; toughness = None; keywords = [] };
      enter_battlefield_object t obj ~controller:obj.owner ~aura_target:None ());
    source_name
  | Sorin_food ->
    ignore (create_token t ~controller { Dsl.Token_spec.treasure with name = "Food"; subtypes = [] }
            : Cr_object.t);
    source_name
  | Sorin_damage ->
    resolve_effect t ~controller ~source_id ~source_name ~target ~x_value ~trigger_amount
      ~affected_seat (Deal_damage_to_target p.life_gained_this_turn)
  | Sorin_steal ->
    (match target with
     | Some (Permanent id) when Map.mem eval id ->
       let obj = obj_exn t id in
       if not (Seat.equal obj.controller controller) then (
         fire_triggers_for_event t ~event:On_lose_control_of_self ~only_source:id ();
         obj.summoning_sick <- true);
       obj.controller <- controller;
       obj.subtypes <- Creature_type "Vampire" :: obj.subtypes;
       let apply modification =
         t.active_effects <- { id = next_eff_id t; source_id = Some source_id; source_controller = controller
           ; timestamp = next_ts t; duration = Permanent_indefinite; filter = Specific id
           ; modification; from_static_ability = false } :: t.active_effects
       in
       apply (Set_controller controller);
       if Map.existsi eval ~f:(fun ~key ~data:ev ->
            Seat.equal ev.controller controller && not (Ids.Card_instance_id.equal key source_id)
            && not (Ids.Card_instance_id.equal key id) && List.mem ev.colors W ~equal:Card.Color.equal)
       then (Cr_object.add_counters obj (Generic "Lifelink") 1; apply (Add_keyword Lifelink))
     | _ -> ());
    source_name
  | Brotherhood ->
    let count = List.sum (module Int) (opponents_in_game t controller) ~f:(fun s ->
      let before = (player t s).cards_drawn_this_turn in
      draw_one t s;
      (player t s).cards_drawn_this_turn - before) in
    draw count;
    source_name
  | Radiation n ->
    (match affected_seat with
     | Some s -> let sp = player t s in sp.rad_counters <- sp.rad_counters + n
     | None ->
       let milled = List.take p.library p.rad_counters in
       List.iter milled ~f:(move Graveyard);
       let lost = List.count milled ~f:(fun id -> not (Card.Oracle_card.is_land (obj_exn t id).oracle)) in
       p.rad_counters <- p.rad_counters - lost;
       lose_life t controller lost ~reason:"Radiation" ());
    source_name
  | Reanimate_gy_card { spec; any_gy; tapped; lose_mv_life } ->
    let pred (o : Card.Oracle_card.t) =
      match spec with
      | Target_own_gy_creature
      | Target_creature
      | Target_opponent_creature
      | Target_own_creature -> Card.Oracle_card.is_creature o
      | Target_own_gy_artifact | Target_artifact ->
        List.mem o.types Artifact ~equal:Card.Card_type.equal
        && not (lookup_def t o).is_planeswalker
      | Target_own_gy_enchantment | Target_enchantment ->
        List.mem o.types Enchantment ~equal:Card.Card_type.equal
        && not (lookup_def t o).is_planeswalker
      | Target_land -> Card.Oracle_card.is_land o
      | Target_planeswalker -> (lookup_def t o).is_planeswalker
      | Target_nonland_permanent | Target_opponent_nonland_permanent ->
        Card.Oracle_card.is_permanent o && not (Card.Oracle_card.is_land o)
      | Target_artifact_or_creature ->
        (List.mem o.types Artifact ~equal:Card.Card_type.equal
         && not (lookup_def t o).is_planeswalker)
        || Card.Oracle_card.is_creature o
      | Target_artifact_or_enchantment | Target_opponent_artifact_or_enchantment ->
        (not (lookup_def t o).is_planeswalker)
        && (List.mem o.types Artifact ~equal:Card.Card_type.equal
            || List.mem o.types Enchantment ~equal:Card.Card_type.equal)
      | _ -> Card.Oracle_card.is_permanent o
    in
    let search_seats =
      if any_gy then controller :: opponents_in_game t controller else [ controller ]
    in
    let found =
      List.find_map search_seats ~f:(fun s ->
        List.find (player t s).graveyard ~f:(fun id -> pred (obj_exn t id).oracle))
    in
    (match found with
     | Some cid ->
       let obj = obj_exn t cid in
       let mv = Card.Oracle_card.mana_value obj.oracle in
       remove_from_zone t obj;
       Cr_engine_zones.enter_battlefield_object
         t
         obj
         ~controller
         ~aura_target:None
         ~force_tapped:tapped
         ();
       if lose_mv_life && mv > 0 then lose_life t controller mv ~reason:source_name ();
       sprintf "Reanimated %s" obj.oracle.name
     | None -> "No matching card in graveyard")
  | Board_wipe_by_types { types; exile; opp_only; exclude_self; max_mv } ->
    let victims =
      List.filter_map t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some obj, Some ev
          when (not obj.phased_out)
               && List.exists types ~f:(fun ct -> permanent_has_card_type t obj ev ct)
               && ((not opp_only) || not (Seat.equal ev.controller controller))
               && ((not exclude_self) || not (Ids.Card_instance_id.equal obj.id source_id))
               && Option.value_map max_mv ~default:true ~f:(fun cap -> ev.mana_value <= cap)
          -> Some obj
        | _ -> None)
    in
    let count = ref 0 in
    List.iter victims ~f:(fun obj ->
      if exile
      then (
        ignore (move_object_to_zone t obj ~to_zone:Exile () : Zone.t);
        incr count)
      else if destroy_permanent t obj ~bypass_indestructible:false ()
      then incr count);
    sprintf "%s %d permanent(s)" (if exile then "Exiled" else "Destroyed") !count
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
      |> Fn.flip List.take (Int.max 0 count)
    in
    let moved =
      match to_zone with
      | Library ->
        let match_set = Ids.Card_instance_id.Set.of_list matches in
        p.library
        <- List.filter p.library ~f:(fun id -> not (Set.mem match_set id))
           |> shuffle_ids t.rng;
        p.library <- (if to_top then matches @ p.library else p.library @ matches);
        List.length matches
      | Battlefield ->
        List.iter matches ~f:(fun id ->
          let obj = obj_exn t id in
          remove_from_zone t obj;
          Cr_engine_zones.enter_battlefield_object
            t
            obj
            ~controller
            ~aura_target:None
            ~force_tapped:tapped
            ());
        p.library <- shuffle_ids t.rng p.library;
        List.length matches
      | Hand | Graveyard | Exile ->
        List.iter matches ~f:(fun id ->
          ignore (move_object_to_zone t (obj_exn t id) ~to_zone ~to_top () : Zone.t));
        p.library <- shuffle_ids t.rng p.library;
        List.length matches
      | Command | Stack | Outside_game ->
        p.library <- shuffle_ids t.rng p.library;
        0
    in
    sprintf "Searched %d card(s) to %s" moved (Zone.to_string to_zone)
  | Each_opp_discards n ->
    let total = ref 0 in
    let k = Int.max 0 n in
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      let op = player t opp in
      if op.alive
      then (
        let to_disc = List.take (List.rev op.hand) k in
        List.iter to_disc ~f:(fun id ->
          ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard () : Zone.t);
          incr total)));
    sprintf "Opponents discarded %d card(s) total" !total
  | Target_player_discards n ->
    let dst =
      match target with
      | Some (Player s) -> s
      | _ ->
        List.find (opponents_in_game t controller) ~f:(fun s -> (player t s).alive)
        |> Option.value ~default:controller
    in
    let dp = player t dst in
    let to_disc = List.take (List.rev dp.hand) (Int.max 0 n) in
    List.iter to_disc ~f:(fun id ->
      ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard () : Zone.t));
    sprintf "%s discarded %d card(s)" (Seat.to_string dst) (List.length to_disc)
  | Wheel { each_player; draw } ->
    let seats_to_wheel =
      if each_player
      then List.filter (all_seats t) ~f:(fun s -> (player t s).alive)
      else if (player t controller).alive
      then [ controller ]
      else []
    in
    List.iter seats_to_wheel ~f:(fun s ->
      let hand_snapshot = (player t s).hand in
      List.iter hand_snapshot ~f:(fun id ->
        ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard () : Zone.t)));
    let draw_n = Int.max 0 draw in
    List.iter seats_to_wheel ~f:(fun s ->
      Fn.apply_n_times ~n:draw_n (fun () -> draw_one t s) ());
    sprintf
      "Wheeled %d player(s) (discard hand, draw %d)"
      (List.length seats_to_wheel)
      draw_n
  | Deal_damage_x_to_target ->
    let amt = Int.max 0 x_value in
    (match target with
     | Some tgt when amt > 0 ->
       let dealt =
         deal_damage
           t
           ~source_id:(Some source_id)
           ~source_controller:controller
           ~source_name
           ~target:tgt
           ~amount:amt
           ~is_combat:false
           ()
       in
       sprintf "Dealt %d damage (X=%d)" dealt amt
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
            remove_from_zone t victim;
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

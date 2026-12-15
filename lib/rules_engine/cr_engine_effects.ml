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

let rec resolve_effect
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
  match eff with
  | Nop -> "Resolved"
  | Sequence effs ->
    List.map effs ~f:(fun e ->
      resolve_effect
        t
        ~controller
        ~source_id
        ~source_name
        ~target
        ~x_value
        ~trigger_amount
        ~affected_seat
        e)
    |> String.concat ~sep:"; "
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
  | Tuck_target_to_library ->
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some victim when Zone.equal victim.zone Battlefield ->
          ignore (move_object_to_zone t victim ~to_zone:Library ~to_top:false () : Zone.t);
          sprintf "Put %s on bottom of library" victim.oracle.name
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
                 execute_payment_plan t tc plan;
                 true
               | None -> false)
          in
          if paid_out
          then
            sprintf
              "%s paid tax to prevent counter"
              (Seat.to_string target_item.controller)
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
              tp.arcane_denial_next_upkeep_draws <- tp.arcane_denial_next_upkeep_draws + 2;
              p.arcane_denial_next_upkeep_draws <- p.arcane_denial_next_upkeep_draws + 1);
            sprintf "Countered %s" target_item.card_name))
     | _ -> "No target spell")
  | Create_tokens { token; count; for_opponent } ->
    let dst =
      if for_opponent
      then
        List.find (opponents_in_game t controller) ~f:(fun s -> (player t s).alive)
        |> Option.value ~default:controller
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
  | Scry n ->
    (* Heuristic deterministic scry: keep nonlands if >= 4 lands, else keep lands *)
    let own_lands =
      Map.count eval ~f:(fun ev ->
        Seat.equal ev.controller controller && Evaluated_characteristics.is_land ev)
    in
    let top_n, rest = split_n p.library n in
    let keep, bottom =
      List.partition_tf top_n ~f:(fun id ->
        let is_l = Card.Oracle_card.is_land (obj_exn t id).oracle in
        if own_lands >= 4 then not is_l else is_l)
    in
    p.library <- keep @ rest @ bottom;
    sprintf "Scried %d" n
  | Surveil n ->
    let top_n, rest = split_n p.library n in
    p.library <- rest;
    let keep = ref [] in
    List.iter top_n ~f:(fun id ->
      let obj = obj_exn t id in
      if Card.Oracle_card.is_creature obj.oracle
         && has_active_perm_named t ~controller "Golbez, Crystal Collector"
      then ignore (move_object_to_zone t obj ~to_zone:Graveyard () : Zone.t)
      else keep := id :: !keep);
    p.library <- List.rev !keep @ p.library;
    sprintf "Surveiled %d" n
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
  | Loot { draw; discard } ->
    Fn.apply_n_times ~n:draw (fun () -> draw_one t controller) ();
    let to_disc = List.take (List.rev p.hand) discard in
    List.iter to_disc ~f:(fun id ->
      ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard () : Zone.t));
    sprintf "Drew %d, discarded %d" draw (List.length to_disc)
  | Thirst_for_knowledge ->
    Fn.apply_n_times ~n:3 (fun () -> draw_one t controller) ();
    (match
       List.find p.hand ~f:(fun id ->
         List.mem (obj_exn t id).oracle.types Artifact ~equal:Card.Card_type.equal)
     with
     | Some aid ->
       ignore (move_object_to_zone t (obj_exn t aid) ~to_zone:Graveyard () : Zone.t);
       "Drew 3, discarded an artifact"
     | None ->
       let to_disc = List.take (List.rev p.hand) 2 in
       List.iter to_disc ~f:(fun id ->
         ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard () : Zone.t));
       "Drew 3, discarded 2 cards")
  | Untap_lands n ->
    let tapped_lands =
      List.filter t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some o, Some ev ->
          o.tapped
          && Seat.equal ev.controller controller
          && Evaluated_characteristics.is_land ev
        | _ -> false)
      |> Fn.flip List.take n
    in
    List.iter tapped_lands ~f:(fun id -> (obj_exn t id).tapped <- false);
    sprintf "Untapped %d land(s)" (List.length tapped_lands)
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
    (match target with
     | Some (Permanent tid) ->
       (match find_obj t tid with
        | Some o -> o.cant_block_this_turn <- true
        | None -> ());
       "Target can't block this turn"
     | _ -> "No target")
  | Donate_target_to_opponent ->
    (match target with
     | Some (Permanent tid) ->
       let alive_opps =
         List.filter (opponents_in_game t controller) ~f:(fun s -> (player t s).alive)
       in
       (match find_obj t tid, alive_opps with
        | Some o, [ opp ] when Zone.equal o.zone Battlefield ->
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
          fire_triggers_for_event t ~event:On_lose_control_of_self ~only_source:tid ();
          sprintf "%s gained control of %s" (Seat.to_string opp) o.oracle.name
        | Some o, (_ :: _ :: _ as opps) when Zone.equal o.zone Battlefield ->
          let prompt =
            Action.Prompt_kind.Choose_options
              { header = sprintf "Choose opponent to gain control of %s" o.oracle.name
              ; min_choices = 1
              ; max_choices = 1
              ; options = List.map opps ~f:Seat.to_string
              }
          in
          t.pending_prompt <- Some (controller, prompt);
          t.pending_continuation
          <- Some
               (Choose_donation_recipient
                  { controller; source_id; donated_id = tid; recipients = opps });
          sprintf "Choosing opponent to receive %s" o.oracle.name
        | _ -> "No valid donation target")
     | _ -> "No target")
  | Donate_self_to_opponent ->
    let alive_opps =
      List.filter (opponents_in_game t controller) ~f:(fun s -> (player t s).alive)
    in
    (match find_obj t source_id, alive_opps with
     | Some o, [ opp ] when Zone.equal o.zone Battlefield ->
       t.active_effects
       <- { id = next_eff_id t
          ; source_id = Some source_id
          ; source_controller = controller
          ; timestamp = next_ts t
          ; duration = Permanent_indefinite
          ; filter = Specific source_id
          ; modification = Set_controller opp
          ; from_static_ability = false
          }
          :: t.active_effects;
       o.controller <- opp;
       fire_triggers_for_event t ~event:On_lose_control_of_self ~only_source:source_id ();
       sprintf "%s gained control of %s" (Seat.to_string opp) o.oracle.name
     | Some o, (_ :: _ :: _ as opps) when Zone.equal o.zone Battlefield ->
       let prompt =
         Action.Prompt_kind.Choose_options
           { header = sprintf "Choose opponent to gain control of %s" o.oracle.name
           ; min_choices = 1
           ; max_choices = 1
           ; options = List.map opps ~f:Seat.to_string
           }
       in
       t.pending_prompt <- Some (controller, prompt);
       t.pending_continuation
       <- Some
            (Choose_donation_recipient
               { controller; source_id; donated_id = source_id; recipients = opps });
       sprintf "Choosing opponent to receive %s" o.oracle.name
     | _ -> "Source gone")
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
          , List.find t.battlefield ~f:(fun oid ->
              match Map.find eval oid, Map.find eval own_id with
              | Some oev, Some mev ->
                (not (Seat.equal oev.controller controller))
                && List.exists mev.types ~f:(fun ty ->
                  List.mem oev.types ty ~equal:Card.Card_type.equal)
              | _ -> false) )
        with
        | Some mev, Some opp_id ->
          let opp_ev = Map.find_exn eval opp_id in
          let opp_seat = opp_ev.controller in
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
                ; modification = Set_controller controller
                ; from_static_ability = false
                }
             :: t.active_effects;
          (obj_exn t own_id).controller <- opp_seat;
          (obj_exn t opp_id).controller <- controller;
          sprintf "Exchanged control of %s and %s" mev.name opp_ev.name
        | _ -> "No matching permanent to exchange")
     | _ -> "No target")
  | Reclaim_owned_permanent ->
    (match target with
     | Some (Permanent tid) ->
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
      List.find p.library ~f:(fun id ->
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
    (match found with
     | Some lid ->
       let obj = obj_exn t lid in
       remove_from_zone t obj;
       Cr_engine_zones.enter_battlefield_object
         t
         obj
         ~controller
         ~aura_target:None
         ~force_tapped:tapped
         ();
       p.library <- shuffle_ids t.rng p.library;
       sprintf "Searched for %s" obj.oracle.name
     | None ->
       p.library <- shuffle_ids t.rng p.library;
       "No matching land found")
  | Search_basic_to_hand (blt, count) ->
    let matches =
      List.filter p.library ~f:(fun id ->
        let def = lookup_def t (obj_exn t id).oracle in
        List.mem def.subtypes (Subtype.Basic blt) ~equal:Subtype.equal)
      |> Fn.flip List.take count
    in
    List.iter matches ~f:(fun id ->
      ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Hand () : Zone.t));
    p.library <- shuffle_ids t.rng p.library;
    sprintf "Searched %d %s to hand" (List.length matches) (Basic_land_type.to_string blt)
  | Search_artifact_to_hand { max_mv; exact_mv } ->
    let found =
      List.find p.library ~f:(fun id ->
        let o = (obj_exn t id).oracle in
        let mv = Card.Oracle_card.mana_value o in
        List.mem o.types Artifact ~equal:Card.Card_type.equal
        && if exact_mv then mv = max_mv else mv <= max_mv)
    in
    (match found with
     | Some aid ->
       let obj = obj_exn t aid in
       ignore (move_object_to_zone t obj ~to_zone:Hand () : Zone.t);
       p.library <- shuffle_ids t.rng p.library;
       sprintf "Tutored %s to hand" obj.oracle.name
     | None ->
       p.library <- shuffle_ids t.rng p.library;
       "No matching artifact found")
  | Search_nonlegendary_to_gy ->
    let found =
      List.find p.library ~f:(fun id ->
        let o = (obj_exn t id).oracle in
        (not o.is_legendary) && not (Card.Oracle_card.is_land o))
    in
    (match found with
     | Some gid ->
       let obj = obj_exn t gid in
       ignore (move_object_to_zone t obj ~to_zone:Graveyard () : Zone.t);
       p.library <- shuffle_ids t.rng p.library;
       sprintf "Entombed %s" obj.oracle.name
     | None -> "No nonlegendary card found")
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
    (match List.find p.graveyard ~f:(fun id -> pred (obj_exn t id).oracle) with
     | Some gid ->
       let obj = obj_exn t gid in
       ignore (move_object_to_zone t obj ~to_zone:Hand () : Zone.t);
       sprintf "Returned %s from graveyard to hand" obj.oracle.name
     | None -> "No matching card in graveyard")
  | Return_gy_instant_or_sorcery_to_top ->
    (match
       List.find p.graveyard ~f:(fun id ->
         let types = (obj_exn t id).oracle.types in
         List.mem types Instant ~equal:Card.Card_type.equal
         || List.mem types Sorcery ~equal:Card.Card_type.equal)
     with
     | Some gid ->
       let obj = obj_exn t gid in
       ignore (move_object_to_zone t obj ~to_zone:Library ~to_top:true () : Zone.t);
       sprintf "Put %s on top of library" obj.oracle.name
     | None -> "No instant/sorcery in graveyard")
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
    let found =
      List.find_map
        (opponents_in_game t controller @ [ controller ])
        ~f:(fun s -> List.hd (player t s).graveyard)
    in
    (match found with
     | Some gid ->
       let obj = obj_exn t gid in
       ignore (move_object_to_zone t obj ~to_zone:Exile () : Zone.t);
       sprintf "Exiled %s from graveyard" obj.oracle.name
     | None -> "No graveyard card")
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
    let top3, rest = split_n p.library 3 in
    p.library <- rest;
    (match top3 with
     | [ a; b; c ] ->
       ignore (move_object_to_zone t (obj_exn t a) ~to_zone:Hand () : Zone.t);
       let bobj = obj_exn t b in
       ignore (move_object_to_zone t bobj ~to_zone:Exile () : Zone.t);
       bobj.exiled_playable_by <- Some (controller, t.turn);
       ignore
         (move_object_to_zone t (obj_exn t c) ~to_zone:Library ~to_top:false () : Zone.t);
       "Expressive Iteration: 1 hand, 1 impulse-exile, 1 bottom"
     | xs ->
       List.iter xs ~f:(fun id ->
         ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Hand () : Zone.t));
       "Expressive Iteration")
  | Dig_through_time ->
    let top7, rest = split_n p.library 7 in
    p.library <- rest;
    let keep, bottom = split_n top7 2 in
    List.iter keep ~f:(fun id ->
      ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Hand () : Zone.t));
    p.library <- p.library @ bottom;
    sprintf "Dig Through Time: put %d into hand" (List.length keep)
  | Brainstorm ->
    Fn.apply_n_times ~n:3 (fun () -> draw_one t controller) ();
    let put_back = List.take (List.rev p.hand) 2 in
    List.iter put_back ~f:(fun id ->
      ignore
        (move_object_to_zone t (obj_exn t id) ~to_zone:Library ~to_top:true () : Zone.t));
    "Brainstorm: drew 3, put 2 on top"
  | Ponder ->
    draw_one t controller;
    "Ponder: looked at top 3 and drew a card"
  | Valakut_awakening ->
    let n = List.length p.hand in
    let to_bottom = List.take p.hand (n / 2) in
    let k = List.length to_bottom in
    List.iter to_bottom ~f:(fun id ->
      ignore
        (move_object_to_zone t (obj_exn t id) ~to_zone:Library ~to_top:false () : Zone.t));
    Fn.apply_n_times ~n:(k + 1) (fun () -> draw_one t controller) ();
    sprintf "Valakut Awakening: cycled %d and drew %d" k (k + 1)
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
  | Teferis_protection ->
    p.teferis_protection_active <- true;
    let phased = ref 0 in
    List.iter t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval id with
      | Some o, Some ev when (not o.phased_out) && Seat.equal ev.controller controller ->
        o.phased_out <- true;
        incr phased
      | _ -> ());
    sprintf
      "Teferi's Protection: phased out %d permanents; life can't change until next turn"
      !phased
  | Clever_concealment ->
    let phased = ref 0 in
    List.iter t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval id with
      | Some o, Some ev
        when (not o.phased_out)
             && Seat.equal ev.controller controller
             && not (Evaluated_characteristics.is_land ev) ->
        o.phased_out <- true;
        incr phased
      | _ -> ());
    sprintf "Phased out %d nonland permanents" !phased
  | Dawns_truce ->
    add_eot_effect
      t
      ~source_id:(Some source_id)
      ~source_controller:controller
      ~filter:(All_permanents_controlled_by controller)
      ~modification:(Add_keyword Hexproof);
    add_eot_effect
      t
      ~source_id:(Some source_id)
      ~source_controller:controller
      ~filter:(All_permanents_controlled_by controller)
      ~modification:(Add_keyword Indestructible);
    (match
       List.find (opponents_in_game t controller) ~f:(fun s -> (player t s).alive)
     with
     | Some opp -> draw_one t opp
     | None -> ());
    "Dawn's Truce: permanents gained hexproof and indestructible until EOT"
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
    let picks = List.take p.library 4 in
    let to_gy, to_hand = split_n picks 2 in
    List.iter to_gy ~f:(fun id ->
      ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Graveyard () : Zone.t));
    List.iter to_hand ~f:(fun id ->
      ignore (move_object_to_zone t (obj_exn t id) ~to_zone:Hand () : Zone.t));
    p.library <- shuffle_ids t.rng p.library;
    "Gifts Ungiven: 2 to hand, 2 to graveyard"
  | Promise_of_loyalty ->
    List.iter (all_seats t) ~f:(fun s ->
      if (player t s).alive
      then (
        let creatures =
          List.filter t.battlefield ~f:(fun id ->
            match Map.find eval id with
            | Some ev ->
              Seat.equal ev.controller s && Evaluated_characteristics.is_creature ev
            | None -> false)
        in
        match creatures with
        | [] -> ()
        | keep_id :: rest ->
          Cr_object.add_counters (obj_exn t keep_id) Vow 1;
          List.iter rest ~f:(fun rid ->
            ignore (move_object_to_zone t (obj_exn t rid) ~to_zone:Graveyard () : Zone.t))));
    "Promise of Loyalty: each player kept 1 creature with vow counter"
  | Minds_aglow ->
    let x = Int.max 1 x_value in
    List.iter (all_seats t) ~f:(fun s ->
      if (player t s).alive then Fn.apply_n_times ~n:x (fun () -> draw_one t s) ());
    sprintf "Minds Aglow: each player drew %d" x
  | Starfall_invocation ->
    ignore
      (resolve_effect
         t
         ~controller
         ~source_id
         ~source_name
         ~target:None
         ~x_value:0
         ~trigger_amount:0
         ~affected_seat:None
         (Board_wipe_creatures
            { gain_life_per_destroyed = false; nonartifact_only = false; exile = false })
       : string);
    "Starfall Invocation destroyed all creatures"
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
  | Grasp_of_fate_etb ->
    let exiled = ref 0 in
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      match
        List.find t.battlefield ~f:(fun id ->
          match Map.find eval id with
          | Some ev ->
            Seat.equal ev.controller opp
            && (not (Evaluated_characteristics.is_land ev))
            && not (Evaluated_characteristics.has_keyword ev Hexproof)
          | None -> false)
      with
      | Some tid ->
        let victim = obj_exn t tid in
        ignore (move_object_to_zone t victim ~to_zone:Exile () : Zone.t);
        victim.exiled_by <- Some source_id;
        incr exiled
      | None -> ());
    sprintf "Grasp of Fate exiled %d permanent(s)" !exiled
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
            Card.Oracle_card.is_creature (obj_exn t id).oracle)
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
    (* Feed if an opponent lost life this turn, else Friends *)
    let max_opp =
      opponents_in_game t controller
      |> List.filter ~f:(fun s ->
        (player t s).alive && (player t s).life_lost_this_turn > 0)
      |> List.max_elt ~compare:(fun a b ->
        Int.compare (player t a).life_lost_this_turn (player t b).life_lost_this_turn)
    in
    (match max_opp with
     | Some opp ->
       let amt = (player t opp).life_lost_this_turn in
       lose_life t opp amt ~reason:"Astarion (Feed)" ();
       sprintf "Astarion Feed: %s lost %d life" (Seat.to_string opp) amt
     | None ->
       let gained = p.life_gained_this_turn in
       if gained > 0 then gain_life t controller gained ~reason:"Astarion (Friends)";
       sprintf "Astarion Friends: gained %d life" gained)
  | Black_market_connections ->
    if p.life > 4
    then (
      ignore (create_token t ~controller Dsl.Token_spec.treasure : Cr_object.t);
      lose_life t controller 1 ~reason:"Black Market Connections (Treasure)" ();
      draw_one t controller;
      lose_life t controller 2 ~reason:"Black Market Connections (Draw)" ();
      "Black Market Connections: Treasure + Draw (-3 life)")
    else (
      ignore (create_token t ~controller Dsl.Token_spec.treasure : Cr_object.t);
      lose_life t controller 1 ~reason:"Black Market Connections (Treasure)" ();
      "Black Market Connections: Treasure (-1 life)")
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
    if p.life_gained_this_turn > 0
    then (
      ignore
        (resolve_effect
           t
           ~controller
           ~source_id
           ~source_name
           ~target:None
           ~x_value:0
           ~trigger_amount:0
           ~affected_seat:None
           (Each_opp_sacrifices_creature { nontoken_only = false; token_only = false })
         : string);
      ignore
        (resolve_effect
           t
           ~controller
           ~source_id
           ~source_name
           ~target:None
           ~x_value:0
           ~trigger_amount:0
           ~affected_seat:None
           (Return_gy_card_to_hand Target_own_gy_creature)
         : string);
      "Witch of the Moors end step")
    else "Witch of the Moors: no life gained"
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
  | Each_opp_sacrifices_creature { nontoken_only; token_only } ->
    let count = ref 0 in
    List.iter (opponents_in_game t controller) ~f:(fun opp ->
      match
        List.find t.battlefield ~f:(fun id ->
          match find_obj t id, Map.find eval id with
          | Some o, Some ev ->
            Seat.equal ev.controller opp
            && Evaluated_characteristics.is_creature ev
            && ((not nontoken_only) || not o.is_token)
            && ((not token_only) || o.is_token)
          | _ -> false)
      with
      | Some cid ->
        ignore (move_object_to_zone t (obj_exn t cid) ~to_zone:Graveyard () : Zone.t);
        incr count
      | None -> ());
    sprintf "%d creature(s) sacrificed" !count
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
       eq.attached_to <- Some tid;
       sprintf "Attached %s" eq.oracle.name
     | Some eq, None ->
       eq.attached_to <- None;
       sprintf "Unattached %s" eq.oracle.name
     | _ -> "No target")
  | Top_reorder -> "Sensei's Divining Top reordered top 3"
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
    (match find_obj t source_id with
     | Some o -> Cr_object.add_counters o Loyalty 2
     | None -> ());
    let x =
      Map.fold eval ~init:0 ~f:(fun ~key:id ~data:ev acc ->
        let is_pw = (lookup_def t (obj_exn t id).oracle).is_planeswalker in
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
    draw_one t controller;
    (match find_obj t source_id with
     | Some o when not (Seat.equal o.owner controller) -> draw_one t o.owner
     | _ -> ());
    "Pendant of Prosperity activated"
  | Kwain_activate ->
    List.iter (all_seats t) ~f:(fun s ->
      if (player t s).alive
      then (
        draw_one t s;
        gain_life t s 1 ~reason:"Kwain, Itinerant Meddler"));
    "Kwain: each player drew and gained 1 life"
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
          o.goaded_by <- Some controller;
          sprintf "Suspected and goaded %s" o.oracle.name
        | None -> "Target gone")
     | _ -> "No target")
  | Niv_mizzet_pay_life_draw ->
    if trigger_amount > 0 && p.life > trigger_amount + 4
    then (
      let n = Int.min 3 trigger_amount in
      lose_life t controller n ~reason:"Niv-Mizzet, Ghost Counsel" ~is_payment:true ();
      Fn.apply_n_times ~n (fun () -> draw_one t controller) ();
      sprintf "Paid %d life to draw %d" n n)
    else "Declined Niv-Mizzet trigger"
  | Emry_allow_cast_gy_artifact ->
    (match
       List.find p.graveyard ~f:(fun id ->
         List.mem (obj_exn t id).oracle.types Artifact ~equal:Card.Card_type.equal)
     with
     | Some aid ->
       p.emry_castable_artifact <- Some aid;
       sprintf "Emry enabled casting %s from graveyard" (obj_exn t aid).oracle.name
     | None -> "No artifact in graveyard")
  | Torrential_gearhulk_etb ->
    (match
       List.find p.graveyard ~f:(fun id ->
         List.mem (obj_exn t id).oracle.types Instant ~equal:Card.Card_type.equal)
     with
     | Some iid ->
       let inst = obj_exn t iid in
       inst.exile_instead_of_gy <- true;
       let def = lookup_def t inst.oracle in
       let tgt =
         enumerate_targets_for_spec t ~caster:controller ~is_instant:true def.spell_target
         |> List.hd
         |> Option.join
       in
       ignore
         (resolve_effect
            t
            ~controller
            ~source_id:iid
            ~source_name:inst.oracle.name
            ~target:tgt
            ~x_value:0
            ~trigger_amount:0
            ~affected_seat:None
            def.spell_effect
          : string);
       ignore (move_object_to_zone t inst ~to_zone:Graveyard () : Zone.t);
       sprintf "Torrential Gearhulk flashbacked %s" inst.oracle.name
     | None -> "No instant in graveyard")
  | Return_self_from_gy_to_hand ->
    (match find_obj t source_id with
     | Some o when Zone.equal o.zone Graveyard ->
       ignore (move_object_to_zone t o ~to_zone:Hand () : Zone.t);
       sprintf "Returned %s to hand" o.oracle.name
     | _ -> "Card not in graveyard")
  | Revival_revenge ->
    (* Revival: return creature MV <= 3 from GY to battlefield, or Revenge: double life /
       halve opp life *)
    let revived =
      List.find p.graveyard ~f:(fun id ->
        let o = (obj_exn t id).oracle in
        Card.Oracle_card.is_creature o && Card.Oracle_card.mana_value o <= 3)
    in
    (match revived with
     | Some cid ->
       let cobj = obj_exn t cid in
       remove_from_zone t cobj;
       Cr_engine_zones.enter_battlefield_object t cobj ~controller ~aura_target:None ();
       sprintf "Revival returned %s to battlefield" cobj.oracle.name
     | None ->
       gain_life t controller p.life ~reason:"Revenge";
       (match
          List.find (opponents_in_game t controller) ~f:(fun s -> (player t s).alive)
        with
        | Some opp ->
          let half = ((player t opp).life + 1) / 2 in
          lose_life t opp half ~reason:"Revenge" ()
        | None -> ());
       "Revenge doubled life and halved opponent's life")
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

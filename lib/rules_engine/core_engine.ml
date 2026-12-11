open! Core
open Quadrille_protocol

type card_inst =
  { id : Ids.Card_instance_id.t
  ; oracle : Card.Oracle_card.t
  ; owner : Seat.t
  ; is_commander : bool
  ; mutable visibility : Card.Visibility.t
  }

type permanent =
  { card : card_inst
  ; controller : Seat.t
  ; mutable tapped : bool
  ; mutable summoning_sick : bool
  ; mutable plus_one_counters : int
  ; mutable damage_marked : int
  }

type stack_item =
  { stack_id : Ids.Stack_item_id.t
  ; card : card_inst
  ; controller : Seat.t
  ; target : Action.Target.t option
  }

type player_state =
  { deck_name : string
  ; deck_primer : string
  ; mutable alive : bool
  ; mutable life : int
  ; mutable library : card_inst list
  ; mutable hand : card_inst list
  ; mutable graveyard : card_inst list
  ; mutable command_zone : card_inst list
  ; mutable commander_casts : int
  ; commander_damage_from : int Array.t
  ; mutable standing_yield : Action.Standing_yield.t option
  }

type combat_state =
  { mutable attackers_declared : bool
  ; mutable attacks : Action.Attack_assignment.t list
  ; mutable defenders_to_block : Seat.t list
  ; mutable blocks : Action.Block_assignment.t list
  ; mutable damage_resolved : bool
  }

type t =
  { game_id : Ids.Game_id.t
  ; max_turns : int
  ; enable_talk : bool
  ; players : player_state Array.t
  ; mutable battlefield : permanent list
  ; mutable stack : stack_item list
  ; mutable turn : int
  ; mutable active_seat : Seat.t
  ; mutable priority_seat : Seat.t
  ; mutable phase : Phase.t
  ; mutable consecutive_passes : int
  ; mutable lands_played_this_turn : int
  ; mutable turn_talk_done : bool
  ; mutable combat_talk_done : bool
  ; mutable pending_talk : (Table_talk.Trigger.t * Seat.t list) option
  ; mutable pending_prompt : (Seat.t * Action.Prompt_kind.t) option
  ; mutable combat : combat_state
  ; mutable next_stack_id : Ids.Stack_item_id.t
  ; mutable next_seq : Ids.Event_seq.t
  ; mutable events_rev : Event.t list
  ; mutable recent_talk_rev : Table_talk.Public_utterance.t list
  ; mutable recent_log_rev : string list
  ; state_hash_counts : int Int.Table.t
  ; mutable outcome : Event.Game_outcome.t option
  ; mutable raw_priority_checks : int
  ; mutable auto_passes_compressed : int
  ; mutable decisions_requested : int
  ; mutable tier_1_decisions : int
  ; mutable tier_2_decisions : int
  ; mutable talk_windows_opened : int
  ; mutable utterances_spoken : int
  ; mutable illegal_actions_rejected : int
  }

let player t seat = t.players.(Seat.to_int seat)
let game_id t = t.game_id
let deck_name t seat = (player t seat).deck_name
let deck_primer t seat = (player t seat).deck_primer

let emit t payload =
  let seq = t.next_seq in
  t.next_seq <- Ids.Event_seq.succ seq;
  let ev : Event.t = { seq; turn = t.turn; payload } in
  t.events_rev <- ev :: t.events_rev;
  (match Event.to_transcript_line ~reveal_private:false ev with
   | Some line -> t.recent_log_rev <- line :: List.take t.recent_log_rev 19
   | None -> ());
  seq
;;

let alive_seats t =
  List.filter Seat.all ~f:(fun s -> (player t s).alive)
;;

let next_alive_seat t from =
  let rec loop s steps =
    if steps > 4
    then None
    else if (player t s).alive
    then Some s
    else loop (Seat.next s) (steps + 1)
  in
  loop (Seat.next from) 1
;;

let perm_power (p : permanent) =
  Option.value p.card.oracle.power ~default:0 + p.plus_one_counters
;;

let perm_toughness (p : permanent) =
  Option.value p.card.oracle.toughness ~default:0 + p.plus_one_counters
;;

let has_kw (oracle : Card.Oracle_card.t) kw =
  List.mem oracle.keywords kw ~equal:Card.Keyword.equal
;;

let mana_source_info (p : permanent) =
  if p.tapped
  then None
  else (
    match p.card.oracle.effect_spec with
    | Basic_or_dual_land colors -> Some (p.card.id, colors, 1)
    | Mana_rock { produces; amount } -> Some (p.card.id, produces, amount)
    | _ -> None)
;;

let untapped_mana_sources t seat =
  List.filter_map t.battlefield ~f:(fun p ->
    if Seat.equal p.controller seat then mana_source_info p else None)
;;

(** Exact backtracking matcher over untapped mana sources so multi-color dual
    lands never fail greedily (e.g. paying {W}{U} with a W/U land + W/B land). *)
let rec match_colors_exact avail used = function
  | [] -> Some (avail, used)
  | col :: rest ->
    let candidates =
      List.filter avail ~f:(fun (_, cols, amt) ->
        amt > 0 && List.mem cols col ~equal:Card.Color.equal)
      |> List.sort ~compare:(fun (_, c1, _) (_, c2, _) ->
        Int.compare (List.length c1) (List.length c2))
    in
    List.find_map candidates ~f:(fun ((chosen_id, _, _) as src) ->
      let next_avail =
        List.filter avail ~f:(fun (id, _, _) ->
          not (Ids.Card_instance_id.equal id chosen_id))
      in
      match_colors_exact next_avail (src :: used) rest)
;;

let find_mana_taps t seat ~(cost : Card.Mana_cost.t) ~(leave_open : Card.Color.t list) =
  let all_sources = untapped_mana_sources t seat in
  (* Match both reserved leave_open colors and spell colored pips simultaneously *)
  match match_colors_exact all_sources [] leave_open with
  | None -> None
  | Some (after_reserved, _) ->
    (match match_colors_exact after_reserved [] cost.colored with
     | None -> None
     | Some (rem_avail, colored_used) ->
       let leftover_mana =
         List.sum (module Int) colored_used ~f:(fun (_, _, amt) -> Int.max 0 (amt - 1))
       in
       let generic_needed = Int.max 0 (cost.generic - leftover_mana) in
       let sorted_rem =
         List.sort rem_avail ~compare:(fun (_, c1, a1) (_, c2, a2) ->
           match Int.compare (List.length c1) (List.length c2) with
           | 0 -> Int.descending a1 a2
           | c -> c)
       in
       let rec take_generic acc needed = function
         | _ when needed <= 0 -> Some acc
         | [] -> None
         | (id, _, amt) :: tl -> take_generic (id :: acc) (needed - amt) tl
       in
       let colored_ids = List.map colored_used ~f:(fun (id, _, _) -> id) in
       take_generic colored_ids generic_needed sorted_rem)
;;

let effective_cost t seat (card : card_inst) ~from_command_zone =
  if from_command_zone
  then (
    let tax = (player t seat).commander_casts * 2 in
    Card.Mana_cost.add_generic card.oracle.mana_cost tax)
  else card.oracle.mana_cost
;;

let is_high_leverage_card (oracle : Card.Oracle_card.t) ~from_command_zone =
  from_command_zone
  || Card.Oracle_card.mana_value oracle >= 5
  ||
  match oracle.effect_spec with
  | Board_wipe_creatures | Pump_all_own_creatures _ -> true
  | _ -> false
;;

let enumerate_targets t seat (oracle : Card.Oracle_card.t) : Action.Target.t option list =
  match oracle.effect_spec with
  | Counter_target_spell { noncreature_only } ->
    List.filter_map t.stack ~f:(fun item ->
      if (not (Seat.equal item.controller seat))
         && ((not noncreature_only) || not (Card.Oracle_card.is_creature item.card.oracle))
      then Some (Some (Action.Target.Stack_item item.stack_id))
      else None)
  | Destroy_target_permanent { nonland_only; creatures_only } ->
    let perms =
      List.filter t.battlefield ~f:(fun p ->
        (not (Seat.equal p.controller seat))
        && ((not nonland_only) || not (Card.Oracle_card.is_land p.card.oracle))
        && ((not creatures_only) || Card.Oracle_card.is_creature p.card.oracle))
    in
    List.map perms ~f:(fun p -> Some (Action.Target.Permanent p.card.id))
  | Etb_destroy_target_creature ->
    let opp_creatures =
      List.filter t.battlefield ~f:(fun p ->
        (not (Seat.equal p.controller seat))
        && Card.Oracle_card.is_creature p.card.oracle)
    in
    if List.is_empty opp_creatures
    then [ None ]
    else List.map opp_creatures ~f:(fun p -> Some (Action.Target.Permanent p.card.id))
  | Direct_damage { can_target_player; _ } ->
    let creature_targets =
      List.filter_map t.battlefield ~f:(fun p ->
        if (not (Seat.equal p.controller seat))
           && Card.Oracle_card.is_creature p.card.oracle
        then Some (Some (Action.Target.Permanent p.card.id))
        else None)
    in
    let player_targets =
      if can_target_player
      then
        List.filter_map (Seat.opponents seat) ~f:(fun opp ->
          if (player t opp).alive
          then Some (Some (Action.Target.Player opp))
          else None)
      else []
    in
    creature_targets @ player_targets
  | _ -> [ None ]
;;

let legal_priority_choices t seat : Action.Legal_choice.t list =
  let p = player t seat in
  let can_sorcery =
    Seat.equal seat t.active_seat
    && Phase.is_main t.phase
    && List.is_empty t.stack
  in
  let land_choices =
    if can_sorcery && t.lands_played_this_turn = 0
    then
      List.filter_map p.hand ~f:(fun c ->
        if Card.Oracle_card.is_land c.oracle
        then Some (Action.Legal_choice.Play_land { card_id = c.id; card_name = c.oracle.name })
        else None)
    else []
  in
  let cast_choices_for ~from_command_zone cards =
    List.concat_map cards ~f:(fun (c : card_inst) ->
      if Card.Oracle_card.is_land c.oracle
      then []
      else (
        let timing_ok = can_sorcery || Card.Oracle_card.is_instant_speed c.oracle in
        if not timing_ok
        then []
        else (
          let cost = effective_cost t seat c ~from_command_zone in
          match find_mana_taps t seat ~cost ~leave_open:[] with
          | None -> []
          | Some _ ->
            let targets = enumerate_targets t seat c.oracle in
            List.map targets ~f:(fun target ->
              Action.Legal_choice.Cast_spell
                { card_id = c.id
                ; card_name = c.oracle.name
                ; from_command_zone
                ; effective_mana_value = Card.Mana_cost.mana_value cost
                ; target
                }))))
  in
  let hand_casts = cast_choices_for ~from_command_zone:false p.hand in
  let cmd_casts = cast_choices_for ~from_command_zone:true p.command_zone in
  Action.Legal_choice.Pass :: (land_choices @ cmd_casts @ hand_casts)
;;

let check_game_over t =
  match t.outcome with
  | Some o -> Some o
  | None ->
    let survivors = alive_seats t in
    if List.length survivors = 1
    then (
      let winner = List.hd_exn survivors in
      let outcome = Event.Game_outcome.Winner winner in
      t.outcome <- Some outcome;
      ignore (emit t (Game_ended { outcome }) : Ids.Event_seq.t);
      Some outcome)
    else if List.is_empty survivors
    then (
      let outcome = Event.Game_outcome.Draw_turn_limit { max_turns = t.turn; surviving_seats = [] } in
      t.outcome <- Some outcome;
      ignore (emit t (Game_ended { outcome }) : Ids.Event_seq.t);
      Some outcome)
    else None
;;

let eliminate_player t seat reason =
  let p = player t seat in
  if p.alive
  then (
    p.alive <- false;
    (* Remove all permanents owned/controlled by eliminated player & their stack items *)
    t.battlefield
    <- List.filter t.battlefield ~f:(fun perm ->
         (not (Seat.equal perm.card.owner seat)) && not (Seat.equal perm.controller seat));
    t.stack <- List.filter t.stack ~f:(fun item -> not (Seat.equal item.controller seat));
    ignore (emit t (Player_eliminated { seat; reason }) : Ids.Event_seq.t))
;;

let destroy_permanent t (perm : permanent) =
  t.battlefield
  <- List.filter t.battlefield ~f:(fun p ->
       not (Ids.Card_instance_id.equal p.card.id perm.card.id));
  let owner_p = player t perm.card.owner in
  let returned_to_cz = perm.card.is_commander in
  if returned_to_cz
  then (
    perm.card.visibility <- Public;
    owner_p.command_zone <- perm.card :: owner_p.command_zone)
  else (
    perm.card.visibility <- Public;
    owner_p.graveyard <- perm.card :: owner_p.graveyard);
  ignore
    (emit
       t
       (Permanent_destroyed
          { card_id = perm.card.id
          ; card_name = perm.card.oracle.name
          ; owner = perm.card.owner
          ; returned_to_command_zone = returned_to_cz
          })
     : Ids.Event_seq.t)
;;

(** State-Based Actions (CR 704). Loops until fixed point. *)
let run_sbas t =
  let changed = ref true in
  while !changed do
    changed := false;
    (* 1. Player life <= 0 or commander damage >= 21 *)
    List.iter Seat.all ~f:(fun s ->
      let p = player t s in
      if p.alive
      then (
        if p.life <= 0
        then (
          eliminate_player t s Zero_life;
          changed := true)
        else (
          let lethal_cmd =
            List.find Seat.all ~f:(fun src ->
              p.commander_damage_from.(Seat.to_int src) >= 21)
          in
          match lethal_cmd with
          | Some from_seat ->
            eliminate_player t s (Commander_damage { from_seat });
            changed := true
          | None -> ())));
    (* 2. Creatures with toughness <= 0 or lethal damage *)
    let dying =
      List.filter t.battlefield ~f:(fun perm ->
        Card.Oracle_card.is_creature perm.card.oracle
        && (perm_toughness perm <= 0
            || (perm.damage_marked >= perm_toughness perm
                && not (has_kw perm.card.oracle Indestructible))))
    in
    List.iter dying ~f:(fun perm ->
      destroy_permanent t perm;
      changed := true)
  done;
  ignore (check_game_over t : Event.Game_outcome.t option)
;;

let draw_one t seat =
  let p = player t seat in
  if p.alive
  then (
    match p.library with
    | [] ->
      eliminate_player t seat Empty_library_draw;
      ignore (check_game_over t : Event.Game_outcome.t option)
    | top :: rest ->
      p.library <- rest;
      top.visibility <- Only [ seat ];
      p.hand <- top :: p.hand;
      ignore
        (emit t (Card_drawn { seat; card_name_private = top.oracle.name })
         : Ids.Event_seq.t))
;;

let has_perm_named t ?controller name =
  List.exists t.battlefield ~f:(fun p ->
    String.equal p.card.oracle.name name
    && Option.value_map controller ~default:true ~f:(fun c -> Seat.equal p.controller c))
;;

let change_life_depth = ref 0

let rec change_life t seat delta ~reason =
  let p = player t seat in
  if p.alive && delta <> 0
  then (
    let old_life = p.life in
    let new_life = old_life + delta in
    p.life <- new_life;
    ignore (emit t (Life_changed { seat; old_life; new_life; reason }) : Ids.Event_seq.t);
    (* Signature Orzhov triggers: Exquisite Blood & Sanguine Bond *)
    if !change_life_depth < 4
    then (
      incr change_life_depth;
      let resolve_exquisite_sanguine_combo winner =
        (* Both Exquisite Blood and Sanguine Bond are on board: lethal infinite drain loop! *)
        List.iter (Seat.opponents winner) ~f:(fun opp ->
          let op = player t opp in
          if op.alive && op.life > 0
          then (
            let drained = op.life in
            op.life <- 0;
            ignore
              (emit
                 t
                 (Life_changed
                    { seat = opp
                    ; old_life = drained
                    ; new_life = 0
                    ; reason = "Exquisite Blood + Sanguine Bond infinite drain"
                    })
               : Ids.Event_seq.t);
            let wp = player t winner in
            let w_old = wp.life in
            wp.life <- w_old + drained;
            ignore
              (emit
                 t
                 (Life_changed
                    { seat = winner
                    ; old_life = w_old
                    ; new_life = wp.life
                    ; reason = "Exquisite Blood + Sanguine Bond drain"
                    })
               : Ids.Event_seq.t)))
      in
      (if delta < 0
       then
         List.iter (Seat.opponents seat) ~f:(fun opp ->
           if (player t opp).alive && has_perm_named t ~controller:opp "Exquisite Blood"
           then
             if has_perm_named t ~controller:opp "Sanguine Bond"
             then resolve_exquisite_sanguine_combo opp
             else change_life t opp (-delta) ~reason:"Exquisite Blood")
       else if has_perm_named t ~controller:seat "Sanguine Bond"
       then
         if has_perm_named t ~controller:seat "Exquisite Blood"
         then resolve_exquisite_sanguine_combo seat
         else (
           match
             List.find (Seat.opponents seat) ~f:(fun opp -> (player t opp).alive)
           with
           | Some victim -> change_life t victim (-delta) ~reason:"Sanguine Bond"
           | None -> ()));
      decr change_life_depth))
;;

let is_izzet_pinger name =
  String.equal name "Firebrand Archer"
  || String.equal name "Kessig Flamebreather"
  || String.equal name "Electrostatic Field"
  || String.equal name "Erebor Flamesmith"
  || String.equal name "Coruscation Mage"
  || String.equal name "Urabrask"
  || String.equal name "Vivi Ornitier"
;;

let fire_cast_triggers t ~caster (card : card_inst) =
  (* Liesa, Shroud of Dusk: whenever a player casts a spell, they lose 2 life *)
  if has_perm_named t "Liesa, Shroud of Dusk"
  then change_life t caster (-2) ~reason:"Liesa, Shroud of Dusk spell tax";
  (* Kambal, Consul of Allocation: opponent casts noncreature spell -> drain 2 *)
  let is_noncreature = not (Card.Oracle_card.is_creature card.oracle) in
  if is_noncreature
  then (
    List.iter (Seat.opponents caster) ~f:(fun opp ->
      if (player t opp).alive
         && has_perm_named t ~controller:opp "Kambal, Consul of Allocation"
      then (
        change_life t caster (-2) ~reason:"Kambal tax";
        change_life t opp 2 ~reason:"Kambal drain"));
    (* Ghyrson Starn + Izzet spell-pingers *)
    let pingers =
      List.filter t.battlefield ~f:(fun p ->
        Seat.equal p.controller caster && is_izzet_pinger p.card.oracle.name)
    in
    if not (List.is_empty pingers)
    then (
      let has_ghyrson = has_perm_named t ~controller:caster "Ghyrson Starn, Kelermorph" in
      let dmg_each = if has_ghyrson then 3 else 1 in
      List.iter pingers ~f:(fun p ->
        let reason =
          if has_ghyrson
          then sprintf "%s + Ghyrson Starn" p.card.oracle.name
          else p.card.oracle.name
        in
        List.iter (Seat.opponents caster) ~f:(fun opp ->
          change_life t opp (-dmg_each) ~reason))))
;;

let fire_draw_step_hug_triggers t ~active =
  let hug_draws =
    List.count t.battlefield ~f:(fun p ->
      let n = p.card.oracle.name in
      String.equal n "Howling Mine"
      || String.equal n "Dictate of Kruphix"
      || String.equal n "Kami of the Crescent Moon")
    + (List.count t.battlefield ~f:(fun p ->
         String.equal p.card.oracle.name "Font of Mythos")
       * 2)
  in
  Fn.apply_n_times ~n:hug_draws (fun () -> draw_one t active) ();
  if has_perm_named t ~controller:active "Zedruu the Greathearted"
  then (
    draw_one t active;
    change_life t active 1 ~reason:"Zedruu upkeep");
  if List.exists t.battlefield ~f:(fun p ->
       (not (Seat.equal p.controller active))
       && String.equal p.card.oracle.name "Scrawling Crawler")
  then change_life t active (-1) ~reason:"Scrawling Crawler"
;;

let fire_end_step_triggers t ~active =
  if has_perm_named t ~controller:active "Golbez, Crystal Collector"
  then (
    let artifact_count =
      List.count t.battlefield ~f:(fun p ->
        Seat.equal p.controller active
        && List.mem p.card.oracle.types Artifact ~equal:Card.Card_type.equal)
    in
    if artifact_count >= 3
    then (
      let drain = if artifact_count >= 5 then 4 else 2 in
      List.iter (Seat.opponents active) ~f:(fun opp ->
        change_life t opp (-drain) ~reason:"Golbez artifact drain");
      draw_one t active))
;;

let resolve_top_of_stack t =
  match t.stack with
  | [] -> ()
  | item :: rest ->
    t.stack <- rest;
    let card = item.card in
    let ctrl = item.controller in
    let send_to_gy () =
      card.visibility <- Public;
      if card.is_commander
      then (player t card.owner).command_zone <- card :: (player t card.owner).command_zone
      else (player t card.owner).graveyard <- card :: (player t card.owner).graveyard
    in
    let summary =
      if Card.Oracle_card.is_permanent card.oracle
      then (
        card.visibility <- Public;
        let sick =
          Card.Oracle_card.is_creature card.oracle && not (has_kw card.oracle Haste)
        in
        let perm =
          { card
          ; controller = ctrl
          ; tapped = false
          ; summoning_sick = sick
          ; plus_one_counters = 0
          ; damage_marked = 0
          }
        in
        t.battlefield <- perm :: t.battlefield;
        match card.oracle.effect_spec with
        | Etb_draw n ->
          Fn.apply_n_times ~n (fun () -> draw_one t ctrl) ();
          sprintf "Entered battlefield and drew %d card(s)" n
        | Etb_damage_each_opponent dmg ->
          List.iter (Seat.opponents ctrl) ~f:(fun opp ->
            change_life t opp (-dmg) ~reason:card.oracle.name);
          if has_kw card.oracle Lifelink
          then (
            let opp_count =
              List.count (Seat.opponents ctrl) ~f:(fun opp -> (player t opp).alive)
            in
            change_life t ctrl (dmg * opp_count) ~reason:(card.oracle.name ^ " lifelink"));
          sprintf "Entered battlefield and dealt %d to each opponent" dmg
        | Etb_destroy_target_creature ->
          (match item.target with
           | Some (Permanent tid) ->
             (match
                List.find t.battlefield ~f:(fun p ->
                  Ids.Card_instance_id.equal p.card.id tid)
              with
              | Some victim when not (has_kw victim.card.oracle Indestructible) ->
                destroy_permanent t victim;
                sprintf "Entered battlefield and destroyed %s" victim.card.oracle.name
              | _ -> "Entered battlefield (ETB target gone or indestructible)")
           | _ -> "Entered battlefield")
        | _ -> "Entered battlefield")
      else (
        let msg =
          match card.oracle.effect_spec with
          | Counter_target_spell _ ->
            (match item.target with
             | Some (Stack_item sid) ->
               (match
                  List.find t.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id sid)
                with
                | Some countered ->
                  t.stack
                  <- List.filter t.stack ~f:(fun s ->
                       not (Ids.Stack_item_id.equal s.stack_id sid));
                  let owner_p = player t countered.card.owner in
                  countered.card.visibility <- Public;
                  if countered.card.is_commander
                  then owner_p.command_zone <- countered.card :: owner_p.command_zone
                  else owner_p.graveyard <- countered.card :: owner_p.graveyard;
                  ignore
                    (emit
                       t
                       (Stack_countered
                          { stack_id = sid
                          ; card_name = countered.card.oracle.name
                          ; countered_by = ctrl
                          })
                     : Ids.Event_seq.t);
                  sprintf "Countered %s" countered.card.oracle.name
                | None -> "Target spell already left stack (fizzled)")
             | _ -> "No legal target")
          | Draw_cards n ->
            Fn.apply_n_times ~n (fun () -> draw_one t ctrl) ();
            sprintf "Drew %d card(s)" n
          | Gain_life n ->
            change_life t ctrl n ~reason:card.oracle.name;
            sprintf "Gained %d life" n
          | Direct_damage { amount; _ } ->
            (match item.target with
             | Some (Player target_seat) ->
               change_life t target_seat (-amount) ~reason:card.oracle.name;
               sprintf "Dealt %d damage to %s" amount (Seat.to_string target_seat)
             | Some (Permanent tid) ->
               (match
                  List.find t.battlefield ~f:(fun p ->
                    Ids.Card_instance_id.equal p.card.id tid)
                with
                | Some victim ->
                  victim.damage_marked <- victim.damage_marked + amount;
                  sprintf "Dealt %d damage to %s" amount victim.card.oracle.name
                | None -> "Target permanent gone (fizzled)")
             | _ -> "Fizzled")
          | Destroy_target_permanent _ ->
            (match item.target with
             | Some (Permanent tid) ->
               (match
                  List.find t.battlefield ~f:(fun p ->
                    Ids.Card_instance_id.equal p.card.id tid)
                with
                | Some victim when not (has_kw victim.card.oracle Indestructible) ->
                  destroy_permanent t victim;
                  sprintf "Destroyed %s" victim.card.oracle.name
                | _ -> "Target gone or indestructible")
             | _ -> "Fizzled")
          | Board_wipe_creatures ->
            let creatures =
              List.filter t.battlefield ~f:(fun p ->
                Card.Oracle_card.is_creature p.card.oracle
                && not (has_kw p.card.oracle Indestructible))
            in
            List.iter creatures ~f:(destroy_permanent t);
            sprintf "Destroyed %d creature(s)" (List.length creatures)
          | Pump_all_own_creatures { power; toughness = _ } ->
            let own =
              List.filter t.battlefield ~f:(fun p ->
                Seat.equal p.controller ctrl && Card.Oracle_card.is_creature p.card.oracle)
            in
            List.iter own ~f:(fun p -> p.plus_one_counters <- p.plus_one_counters + power);
            sprintf "Pumped %d own creature(s) by +%d/+%d" (List.length own) power power
          | _ -> "Resolved"
        in
        send_to_gy ();
        msg)
    in
    ignore
      (emit
         t
         (Stack_resolved
            { stack_id = item.stack_id
            ; card_name = card.oracle.name
            ; controller = ctrl
            ; effect_summary = summary
            })
       : Ids.Event_seq.t);
    run_sbas t;
    t.consecutive_passes <- 0;
    t.priority_seat
    <- (if (player t t.active_seat).alive
        then t.active_seat
        else Option.value (next_alive_seat t t.active_seat) ~default:t.active_seat)
;;

let can_block ~(blocker : permanent) ~(attacker : permanent) =
  (not blocker.tapped)
  && Card.Oracle_card.is_creature blocker.card.oracle
  && ((not (has_kw attacker.card.oracle Flying))
      || has_kw blocker.card.oracle Flying
      || has_kw blocker.card.oracle Reach)
;;

let resolve_combat_damage t =
  if not (List.is_empty t.combat.attacks)
  then (
    let cmd_events = ref [] in
    let summaries = ref [] in
    let deal_step ~first_strike_only =
      List.iter t.combat.attacks ~f:(fun { attacker; defender } ->
        match
          List.find t.battlefield ~f:(fun p ->
            Ids.Card_instance_id.equal p.card.id attacker)
        with
        | None -> ()
        | Some atk ->
          let atk_fs = has_kw atk.card.oracle First_strike in
          let atk_deals = if first_strike_only then atk_fs else not atk_fs in
          let blockers =
            List.filter_map t.combat.blocks ~f:(fun b ->
              if Ids.Card_instance_id.equal b.attacker attacker
              then
                List.find t.battlefield ~f:(fun p ->
                  Ids.Card_instance_id.equal p.card.id b.blocker)
              else None)
          in
          let pow = perm_power atk in
          if List.is_empty blockers
          then (
            if atk_deals && pow > 0 && (player t defender).alive
            then (
              change_life
                t
                defender
                (-pow)
                ~reason:(sprintf "combat (%s)" atk.card.oracle.name);
              if atk.card.is_commander
              then (
                let def_p = player t defender in
                let idx = Seat.to_int atk.card.owner in
                def_p.commander_damage_from.(idx)
                <- def_p.commander_damage_from.(idx) + pow;
                cmd_events := (atk.card.owner, defender, pow) :: !cmd_events);
              if has_kw atk.card.oracle Lifelink
              then
                change_life
                  t
                  atk.controller
                  pow
                  ~reason:(sprintf "%s lifelink" atk.card.oracle.name);
              summaries
              := sprintf
                   "%s dealt %d to %s"
                   atk.card.oracle.name
                   pow
                   (Seat.to_string defender)
                 :: !summaries))
          else (
            (* Blocked combat *)
            if atk_deals && pow > 0
            then (
              let remaining = ref pow in
              List.iter blockers ~f:(fun blk ->
                if !remaining > 0
                then (
                  let lethal =
                    if has_kw atk.card.oracle Deathtouch
                    then 1
                    else Int.max 0 (perm_toughness blk - blk.damage_marked)
                  in
                  let assign = Int.min !remaining lethal in
                  blk.damage_marked <- blk.damage_marked + assign;
                  if has_kw atk.card.oracle Deathtouch && assign > 0
                  then blk.damage_marked <- Int.max blk.damage_marked (perm_toughness blk);
                  remaining := !remaining - assign));
              if !remaining > 0 && has_kw atk.card.oracle Trample && (player t defender).alive
              then (
                let trample_dmg = !remaining in
                change_life
                  t
                  defender
                  (-trample_dmg)
                  ~reason:(sprintf "trample (%s)" atk.card.oracle.name);
                if atk.card.is_commander
                then (
                  let def_p = player t defender in
                  let idx = Seat.to_int atk.card.owner in
                  def_p.commander_damage_from.(idx)
                  <- def_p.commander_damage_from.(idx) + trample_dmg;
                  cmd_events := (atk.card.owner, defender, trample_dmg) :: !cmd_events));
              if has_kw atk.card.oracle Lifelink
              then
                change_life
                  t
                  atk.controller
                  pow
                  ~reason:(sprintf "%s lifelink" atk.card.oracle.name));
            List.iter blockers ~f:(fun blk ->
              let blk_fs = has_kw blk.card.oracle First_strike in
              let blk_deals = if first_strike_only then blk_fs else not blk_fs in
              let bpow = perm_power blk in
              if blk_deals && bpow > 0
              then (
                atk.damage_marked <- atk.damage_marked + bpow;
                if has_kw blk.card.oracle Deathtouch
                then atk.damage_marked <- Int.max atk.damage_marked (perm_toughness atk);
                if has_kw blk.card.oracle Lifelink
                then
                  change_life
                    t
                    blk.controller
                    bpow
                    ~reason:(sprintf "%s lifelink" blk.card.oracle.name)))));
      run_sbas t
    in
    deal_step ~first_strike_only:true;
    if Option.is_none t.outcome then deal_step ~first_strike_only:false;
    let summary =
      if List.is_empty !summaries
      then "Blocked combat resolved"
      else String.concat ~sep:"; " (List.rev !summaries)
    in
    ignore
      (emit t (Combat_damage_dealt { summary; commander_damage = !cmd_events })
       : Ids.Event_seq.t));
  t.combat.damage_resolved <- true
;;

let empty_combat () =
  { attackers_declared = false
  ; attacks = []
  ; defenders_to_block = []
  ; blocks = []
  ; damage_resolved = false
  }
;;

let advance_phase t =
  match Phase.next t.phase with
  | Some next_p ->
    t.phase <- next_p;
    t.consecutive_passes <- 0;
    t.priority_seat
    <- (if (player t t.active_seat).alive
        then t.active_seat
        else Option.value (next_alive_seat t t.active_seat) ~default:t.active_seat);
    ignore (emit t (Phase_changed { turn = t.turn; active = t.active_seat; phase = next_p }) : Ids.Event_seq.t)
  | None ->
    (* End of Cleanup -> next alive player's turn *)
    List.iter t.battlefield ~f:(fun p -> p.damage_marked <- 0);
    let act_p = player t t.active_seat in
    while List.length act_p.hand > 7 do
      match List.rev act_p.hand with
      | [] -> ()
      | dropped :: rest_rev ->
        act_p.hand <- List.rev rest_rev;
        dropped.visibility <- Public;
        act_p.graveyard <- dropped :: act_p.graveyard
    done;
    (match next_alive_seat t t.active_seat with
     | None -> ignore (check_game_over t : Event.Game_outcome.t option)
     | Some next_seat ->
       if Seat.to_int next_seat <= Seat.to_int t.active_seat then t.turn <- t.turn + 1;
       t.active_seat <- next_seat;
       t.priority_seat <- next_seat;
       t.phase <- Untap;
       t.consecutive_passes <- 0;
       t.lands_played_this_turn <- 0;
       t.turn_talk_done <- false;
       t.combat_talk_done <- false;
       t.combat <- empty_combat ();
       if t.turn > t.max_turns
       then (
         let surviving_seats =
           List.map (alive_seats t) ~f:(fun s -> s, (player t s).life)
         in
         let outcome =
           Event.Game_outcome.Draw_turn_limit
             { max_turns = t.max_turns; surviving_seats }
         in
         t.outcome <- Some outcome;
         ignore (emit t (Game_ended { outcome }) : Ids.Event_seq.t))
       else
         ignore
           (emit t (Turn_started { turn = t.turn; active = next_seat }) : Ids.Event_seq.t))
;;

let state_progress_hash t =
  let life_sum =
    Array.fold t.players ~init:0 ~f:(fun acc p -> (acc * 131) + p.life + (List.length p.hand * 7))
  in
  let bf_hash =
    List.fold t.battlefield ~init:17 ~f:(fun acc p ->
      (acc * 37) + Ids.Card_instance_id.to_int p.card.id + if p.tapped then 1 else 0)
  in
  Hashtbl.hash
    ( t.turn
    , Seat.to_int t.active_seat
    , Seat.to_int t.priority_seat
    , Phase.to_string t.phase
    , List.length t.stack
    , life_sum
    , bf_hash )
;;

let classify_tier t seat choices =
  let p = player t seat in
  let stack_high =
    List.length t.stack >= 2
    || List.exists t.stack ~f:(fun item ->
         is_high_leverage_card item.card.oracle ~from_command_zone:item.card.is_commander)
  in
  let low_life = p.life <= 14 in
  let has_counter_or_wipe =
    List.exists choices ~f:(function
      | Action.Legal_choice.Cast_spell { card_name; from_command_zone; _ } ->
        from_command_zone
        || String.equal card_name "Counterspell"
        || String.equal card_name "Supreme Verdict"
        || String.equal card_name "Damnation"
      | _ -> false)
  in
  if stack_high || low_life || has_counter_or_wipe
  then Rpc_protocol.Decision_tier.Tier_2_strategic
  else Rpc_protocol.Decision_tier.Tier_1_routine
;;

let standing_yield_allows_pass t seat =
  match (player t seat).standing_yield with
  | None -> false
  | Some Until_my_turn -> not (Seat.equal seat t.active_seat)
  | Some Until_combat ->
    (not (Seat.equal seat t.active_seat))
    &&
    (match t.phase with
     | Begin_combat | Declare_attackers | Declare_blockers | Combat_damage -> false
     | _ -> true)
  | Some Wake_on_high_leverage ->
    not
      (List.exists t.stack ~f:(fun item ->
         is_high_leverage_card item.card.oracle ~from_command_zone:item.card.is_commander))
;;

let rec advance t : Engine_intf.Step_result.t =
  match check_game_over t with
  | Some outcome -> Finished outcome
  | None ->
    (match t.pending_talk with
     | Some (trigger, seats) ->
       t.pending_talk <- None;
       let alive = List.filter seats ~f:(fun s -> (player t s).alive) in
       if List.is_empty alive
       then advance t
       else (
         t.talk_windows_opened <- t.talk_windows_opened + 1;
         Needs_talk { trigger; seats_to_ask = alive })
     | None ->
       (match t.pending_prompt with
        | Some (seat, prompt) ->
          let tier =
            match prompt with
            | Priority choices -> classify_tier t seat choices
            | Declare_attackers _ | Declare_blockers _ | Choose_options _ -> Tier_2_strategic
          in
          Needs_decision { seat; tier; prompt }
        | None ->
          (* CR 729 loop hash guard *)
          let h = state_progress_hash t in
          let count = Hashtbl.find t.state_hash_counts h |> Option.value ~default:0 in
          if count >= 24
          then (
            let outcome = Event.Game_outcome.Draw_loop_detected { state_hash = h } in
            t.outcome <- Some outcome;
            ignore (emit t (Game_ended { outcome }) : Ids.Event_seq.t);
            Finished outcome)
          else (
            Hashtbl.set t.state_hash_counts ~key:h ~data:(count + 1);
            match t.phase with
            | Untap ->
              let act = t.active_seat in
              (player t act).standing_yield <- None;
              List.iter t.battlefield ~f:(fun perm ->
                if Seat.equal perm.controller act
                then (
                  perm.tapped <- false;
                  perm.summoning_sick <- false));
              advance_phase t;
              advance t
            | Draw ->
              draw_one t t.active_seat;
              fire_draw_step_hug_triggers t ~active:t.active_seat;
              run_sbas t;
              (match check_game_over t with
               | Some o -> Finished o
               | None ->
                 advance_phase t;
                 advance t)
            | Precombat_main
              when t.enable_talk && t.turn >= 3 && t.turn mod 2 = 1 && not t.turn_talk_done ->
              t.turn_talk_done <- true;
              t.pending_talk <- Some (Start_of_turn { active = t.active_seat }, [ t.active_seat ]);
              advance t
            | Declare_attackers when not t.combat.attackers_declared ->
              let eligible =
                List.filter_map t.battlefield ~f:(fun p ->
                  if Seat.equal p.controller t.active_seat
                     && Card.Oracle_card.is_creature p.card.oracle
                     && (not p.tapped)
                     && not p.summoning_sick
                  then Some p.card.id
                  else None)
              in
              let total_eligible_power =
                List.sum (module Int) t.battlefield ~f:(fun p ->
                  if List.mem eligible p.card.id ~equal:Ids.Card_instance_id.equal
                  then perm_power p
                  else 0)
              in
              let defenders =
                List.filter (Seat.opponents t.active_seat) ~f:(fun s -> (player t s).alive)
              in
              if List.is_empty eligible || List.is_empty defenders
              then (
                t.combat.attackers_declared <- true;
                advance_phase t;
                advance t)
              else if t.enable_talk && not t.combat_talk_done && total_eligible_power >= 4
              then (
                t.combat_talk_done <- true;
                (* Active attacker pitches first, then opponents can reply/accept *)
                let seats = Seat.apnap_order ~active:t.active_seat in
                t.pending_talk
                <- Some (Attack_bargaining { attacker = t.active_seat }, seats);
                advance t)
              else (
                let prompt =
                  Action.Prompt_kind.Declare_attackers
                    { eligible_attackers = eligible; legal_defenders = defenders }
                in
                t.pending_prompt <- Some (t.active_seat, prompt);
                t.decisions_requested <- t.decisions_requested + 1;
                t.tier_2_decisions <- t.tier_2_decisions + 1;
                Needs_decision { seat = t.active_seat; tier = Tier_2_strategic; prompt })
            | Declare_blockers ->
              (match t.combat.defenders_to_block with
               | [] ->
                 advance_phase t;
                 advance t
               | def_seat :: rest ->
                 let incoming =
                   List.filter_map t.combat.attacks ~f:(fun a ->
                     if Seat.equal a.defender def_seat then Some a.attacker else None)
                 in
                 let incoming_perms =
                   List.filter_map incoming ~f:(fun aid ->
                     List.find t.battlefield ~f:(fun p ->
                       Ids.Card_instance_id.equal p.card.id aid))
                 in
                 let eligible_blockers =
                   List.filter_map t.battlefield ~f:(fun blk ->
                     if Seat.equal blk.controller def_seat
                        && List.exists incoming_perms ~f:(fun atk ->
                             can_block ~blocker:blk ~attacker:atk)
                     then Some blk.card.id
                     else None)
                 in
                 t.combat.defenders_to_block <- rest;
                 if List.is_empty eligible_blockers || not (player t def_seat).alive
                 then advance t
                 else (
                   let prompt =
                     Action.Prompt_kind.Declare_blockers
                       { incoming_attackers = incoming; eligible_blockers }
                   in
                   t.pending_prompt <- Some (def_seat, prompt);
                   t.decisions_requested <- t.decisions_requested + 1;
                   t.tier_2_decisions <- t.tier_2_decisions + 1;
                   Needs_decision { seat = def_seat; tier = Tier_2_strategic; prompt }))
            | Combat_damage when not t.combat.damage_resolved ->
              resolve_combat_damage t;
              (match check_game_over t with
               | Some o -> Finished o
               | None ->
                 advance_phase t;
                 advance t)
            | Cleanup ->
              fire_end_step_triggers t ~active:t.active_seat;
              run_sbas t;
              (match check_game_over t with
               | Some o -> Finished o
               | None ->
                 advance_phase t;
                 advance t)
            | _ ->
              (* Priority loop for Upkeep, Mains, Begin_combat, End_combat, End_step, or post-combat priority *)
              let seat = t.priority_seat in
              if not (player t seat).alive
              then (
                t.priority_seat
                <- Option.value (next_alive_seat t seat) ~default:t.active_seat;
                advance t)
              else (
                t.raw_priority_checks <- t.raw_priority_checks + 1;
                let choices = legal_priority_choices t seat in
                let auto_pass_reason =
                  if List.length choices <= 1
                  then Some "no_legal_non_pass_actions"
                  else if standing_yield_allows_pass t seat
                  then Some "standing_yield_policy"
                  else None
                in
                match auto_pass_reason with
                | Some reason ->
                  t.auto_passes_compressed <- t.auto_passes_compressed + 1;
                  ignore
                    (emit t (Auto_pass_compressed { seat; phase = t.phase; reason })
                     : Ids.Event_seq.t);
                  t.consecutive_passes <- t.consecutive_passes + 1;
                  let alive_count = List.length (alive_seats t) in
                  if t.consecutive_passes >= alive_count
                  then
                    if not (List.is_empty t.stack)
                    then resolve_top_of_stack t
                    else advance_phase t
                  else
                    t.priority_seat
                    <- Option.value (next_alive_seat t seat) ~default:t.active_seat;
                  advance t
                | None ->
                  let tier = classify_tier t seat choices in
                  let prompt = Action.Prompt_kind.Priority choices in
                  t.pending_prompt <- Some (seat, prompt);
                  t.decisions_requested <- t.decisions_requested + 1;
                  (match tier with
                   | Tier_1_routine -> t.tier_1_decisions <- t.tier_1_decisions + 1
                   | Tier_2_strategic -> t.tier_2_decisions <- t.tier_2_decisions + 1);
                  Needs_decision { seat; tier; prompt }))))
;;

let reject t seat reason =
  t.illegal_actions_rejected <- t.illegal_actions_rejected + 1;
  ignore (emit t (Illegal_action_rejected { seat; reason }) : Ids.Event_seq.t);
  Error reason
;;

let apply_action t seat (action : Action.t) =
  match t.pending_prompt with
  | None -> reject t seat "No pending decision expected by engine"
  | Some (expected_seat, prompt) ->
    if not (Seat.equal seat expected_seat)
    then
      reject
        t
        seat
        (sprintf
           "Out-of-turn action: expected %s, got %s"
           (Seat.to_string expected_seat)
           (Seat.to_string seat))
    else (
      match prompt, action with
      | Priority _, Pass { standing_yield } ->
        t.pending_prompt <- None;
        (player t seat).standing_yield <- standing_yield;
        t.consecutive_passes <- t.consecutive_passes + 1;
        let alive_count = List.length (alive_seats t) in
        if t.consecutive_passes >= alive_count
        then
          if not (List.is_empty t.stack)
          then resolve_top_of_stack t
          else advance_phase t
        else
          t.priority_seat
          <- Option.value (next_alive_seat t seat) ~default:t.active_seat;
        Ok ()
      | Priority choices, Choose_legal_index { index; mana_constraint } ->
        (match List.nth choices index with
         | None ->
           reject
             t
             seat
             (sprintf
                "Choice index %d out of range (0..%d)"
                index
                (List.length choices - 1))
         | Some Pass ->
           t.pending_prompt <- None;
           t.consecutive_passes <- t.consecutive_passes + 1;
           let alive_count = List.length (alive_seats t) in
           if t.consecutive_passes >= alive_count
           then
             if not (List.is_empty t.stack)
             then resolve_top_of_stack t
             else advance_phase t
           else
             t.priority_seat
             <- Option.value (next_alive_seat t seat) ~default:t.active_seat;
           Ok ()
         | Some (Play_land { card_id; _ }) ->
           let p = player t seat in
           (match
              List.find p.hand ~f:(fun c -> Ids.Card_instance_id.equal c.id card_id)
            with
            | None -> reject t seat "Selected land is no longer in hand"
            | Some card ->
              t.pending_prompt <- None;
              p.hand
              <- List.filter p.hand ~f:(fun c ->
                   not (Ids.Card_instance_id.equal c.id card_id));
              card.visibility <- Public;
              let perm =
                { card
                ; controller = seat
                ; tapped = false
                ; summoning_sick = false
                ; plus_one_counters = 0
                ; damage_marked = 0
                }
              in
              t.battlefield <- perm :: t.battlefield;
              t.lands_played_this_turn <- t.lands_played_this_turn + 1;
              t.consecutive_passes <- 0;
              ignore
                (emit t (Land_played { seat; card_id; card_name = card.oracle.name })
                 : Ids.Event_seq.t);
              Ok ())
         | Some (Cast_spell { card_id; from_command_zone; target; _ }) ->
           let p = player t seat in
           let zone = if from_command_zone then p.command_zone else p.hand in
           (match
              List.find zone ~f:(fun c -> Ids.Card_instance_id.equal c.id card_id)
            with
            | None -> reject t seat "Selected spell is not in expected zone"
            | Some card ->
              let cost = effective_cost t seat card ~from_command_zone in
              let leave_open =
                Option.value_map mana_constraint ~default:[] ~f:(fun m -> m.leave_open)
              in
              (match find_mana_taps t seat ~cost ~leave_open with
               | None ->
                 reject
                   t
                   seat
                   "Cannot pay mana cost while satisfying leave_open mana constraint"
               | Some tap_ids ->
                 t.pending_prompt <- None;
                 List.iter t.battlefield ~f:(fun perm ->
                   if List.mem tap_ids perm.card.id ~equal:Ids.Card_instance_id.equal
                   then perm.tapped <- true);
                 if from_command_zone
                 then (
                   p.command_zone
                   <- List.filter p.command_zone ~f:(fun c ->
                        not (Ids.Card_instance_id.equal c.id card_id));
                   p.commander_casts <- p.commander_casts + 1)
                 else
                   p.hand
                   <- List.filter p.hand ~f:(fun c ->
                        not (Ids.Card_instance_id.equal c.id card_id));
                 card.visibility <- Public;
                 let stack_id = t.next_stack_id in
                 t.next_stack_id <- Ids.Stack_item_id.succ stack_id;
                 t.stack <- { stack_id; card; controller = seat; target } :: t.stack;
                 t.consecutive_passes <- 0;
                 ignore
                   (emit
                      t
                      (Spell_cast
                         { seat
                         ; stack_id
                         ; card_name = card.oracle.name
                         ; from_command_zone
                         ; target
                         })
                    : Ids.Event_seq.t);
                 fire_cast_triggers t ~caster:seat card;
                 run_sbas t;
                 if t.enable_talk && is_high_leverage_card card.oracle ~from_command_zone
                 then
                   t.pending_talk
                   <- Some
                        ( High_leverage_stack { caster = seat; spell_name = card.oracle.name }
                        , Seat.opponents seat );
                 Ok ())))
      | Declare_attackers { eligible_attackers; legal_defenders }, Declare_attackers attacks ->
        let seen = Ids.Card_instance_id.Hash_set.create () in
        let invalid =
          List.find_map attacks ~f:(fun { attacker; defender } ->
            if Hash_set.mem seen attacker
            then Some "Duplicate attacker declared"
            else if not (List.mem eligible_attackers attacker ~equal:Ids.Card_instance_id.equal)
            then Some "Declared attacker is not eligible"
            else if not (List.mem legal_defenders defender ~equal:Seat.equal)
            then Some "Declared defender is not an alive opponent"
            else (
              Hash_set.add seen attacker;
              None))
        in
        (match invalid with
         | Some err -> reject t seat err
         | None ->
           t.pending_prompt <- None;
           t.combat.attackers_declared <- true;
           t.combat.attacks <- attacks;
           List.iter attacks ~f:(fun { attacker; _ } ->
             List.iter t.battlefield ~f:(fun perm ->
               if Ids.Card_instance_id.equal perm.card.id attacker
                  && not (has_kw perm.card.oracle Vigilance)
               then perm.tapped <- true));
           let attacked_defenders =
             Seat.apnap_order ~active:t.active_seat
             |> List.filter ~f:(fun s ->
                  List.exists attacks ~f:(fun a -> Seat.equal a.defender s))
           in
           t.combat.defenders_to_block <- attacked_defenders;
           ignore
             (emit t (Combat_declared { attacker_seat = seat; attacks })
              : Ids.Event_seq.t);
           advance_phase t;
           Ok ())
      | Declare_blockers { incoming_attackers; eligible_blockers }, Declare_blockers blocks ->
        let seen = Ids.Card_instance_id.Hash_set.create () in
        let invalid =
          List.find_map blocks ~f:(fun { blocker; attacker } ->
            if Hash_set.mem seen blocker
            then Some "Duplicate blocker declared"
            else if not (List.mem eligible_blockers blocker ~equal:Ids.Card_instance_id.equal)
            then Some "Declared blocker is not eligible"
            else if not (List.mem incoming_attackers attacker ~equal:Ids.Card_instance_id.equal)
            then Some "Blocked attacker is not attacking this seat"
            else (
              match
                ( List.find t.battlefield ~f:(fun p ->
                    Ids.Card_instance_id.equal p.card.id blocker)
                , List.find t.battlefield ~f:(fun p ->
                    Ids.Card_instance_id.equal p.card.id attacker) )
              with
              | Some blk, Some atk when can_block ~blocker:blk ~attacker:atk ->
                Hash_set.add seen blocker;
                None
              | _ -> Some "Illegal block (e.g. Flying requires Flying or Reach)"))
        in
        (match invalid with
         | Some err -> reject t seat err
         | None ->
           t.pending_prompt <- None;
           t.combat.blocks <- blocks @ t.combat.blocks;
           ignore
             (emit t (Blockers_declared { defender_seat = seat; blocks })
              : Ids.Event_seq.t);
           Ok ())
      | _ -> reject t seat "Action variant does not match pending prompt kind")
;;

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

let record_audit_event t payload =
  ignore (emit t payload : Ids.Event_seq.t)
;;

let reveal_card_to_seat t ~card_id ~viewer =
  let update_list cards =
    List.iter cards ~f:(fun (c : card_inst) ->
      if Ids.Card_instance_id.equal c.id card_id
      then (
        c.visibility
        <- (match c.visibility with
            | Public -> Public
            | Hidden_from_all -> Only [ viewer ]
            | Only seats ->
              if List.mem seats viewer ~equal:Seat.equal
              then Only seats
              else Only (viewer :: seats))))
  in
  Array.iter t.players ~f:(fun p ->
    update_list p.hand;
    update_list p.library)
;;

(** Single audited hidden-information firewall projecting state for [for_seat]. *)
let project_for_seat t for_seat : View.Seat_view.t =
  let players =
    List.map Seat.all ~f:(fun s ->
      let p = player t s in
      let open_mana_sources =
        List.sum (module Int) (untapped_mana_sources t s) ~f:(fun (_, _, amt) -> amt)
      in
      let command_zone =
        List.map p.command_zone ~f:(fun c ->
          ({ instance_id = c.id; oracle = c.oracle } : View.Hand_card_view.t))
      in
      let commander_damage_taken =
        List.map Seat.all ~f:(fun src -> src, p.commander_damage_from.(Seat.to_int src))
      in
      ({ seat = s
       ; deck_name = p.deck_name
       ; alive = p.alive
       ; life = p.life
       ; hand_count = List.length p.hand
       ; library_count = List.length p.library
       ; graveyard_top =
           List.take p.graveyard 5 |> List.map ~f:(fun c -> c.oracle.name)
       ; command_zone
       ; commander_casts = p.commander_casts
       ; commander_damage_taken
       ; open_mana_sources
       }
       : View.Public_player_summary.t))
  in
  let battlefield =
    List.map t.battlefield ~f:(fun p ->
      ({ instance_id = p.card.id
       ; oracle = p.card.oracle
       ; owner = p.card.owner
       ; controller = p.controller
       ; is_commander = p.card.is_commander
       ; tapped = p.tapped
       ; summoning_sick = p.summoning_sick
       ; plus_one_counters = p.plus_one_counters
       ; damage_marked = p.damage_marked
       }
       : Card.Permanent_view.t))
  in
  let stack =
    List.map t.stack ~f:(fun s ->
      ({ stack_id = s.stack_id
       ; source_card_id = s.card.id
       ; controller = s.controller
       ; card_name = s.card.oracle.name
       ; oracle_text = s.card.oracle.oracle_text
       ; target = s.target
       }
       : View.Stack_entry_view.t))
  in
  let my_hand =
    List.map (player t for_seat).hand ~f:(fun c ->
      ({ instance_id = c.id; oracle = c.oracle } : View.Hand_card_view.t))
  in
  let privately_revealed_to_me =
    List.concat_map (Seat.opponents for_seat) ~f:(fun opp ->
      let opp_p = player t opp in
      List.filter_map (opp_p.hand @ opp_p.library) ~f:(fun c ->
        if Card.Visibility.is_visible_to c.visibility for_seat
        then Some (opp, ({ instance_id = c.id; oracle = c.oracle } : View.Hand_card_view.t))
        else None))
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
  ; recent_talk = List.rev t.recent_talk_rev
  ; recent_public_log = List.rev t.recent_log_rev
  }
;;

let events t = List.rev t.events_rev

let stats t : Engine_intf.Engine_stats.t =
  { raw_priority_checks = t.raw_priority_checks
  ; auto_passes_compressed = t.auto_passes_compressed
  ; decisions_requested = t.decisions_requested
  ; tier_1_decisions = t.tier_1_decisions
  ; tier_2_decisions = t.tier_2_decisions
  ; talk_windows_opened = t.talk_windows_opened
  ; utterances_spoken = t.utterances_spoken
  ; illegal_actions_rejected = t.illegal_actions_rejected
  ; turns_elapsed = t.turn
  }
;;

let shuffle rng xs =
  let arr = Array.of_list xs in
  let n = Array.length arr in
  for i = n - 1 downto 1 do
    let j = Splittable_random.int rng ~lo:0 ~hi:i in
    let tmp = arr.(i) in
    arr.(i) <- arr.(j);
    arr.(j) <- tmp
  done;
  Array.to_list arr
;;

let create ~game_id ~seed ?(max_turns = 25) ?(enable_talk = true) ~decks () =
  let deck_map = Seat.Map.of_alist decks in
  match deck_map with
  | `Duplicate_key s -> Error (sprintf "Duplicate deck for %s" (Seat.to_string s))
  | `Ok map ->
    let missing = List.filter Seat.all ~f:(fun s -> not (Map.mem map s)) in
    if not (List.is_empty missing)
    then Error "Exactly 4 seats (Seat_0..Seat_3) must be provided"
    else (
      let legality_err =
        List.find_map Seat.all ~f:(fun s ->
          let deck = Map.find_exn map s in
          match Deck.validate_commander_legality deck with
          | Ok () -> None
          | Error e -> Some (sprintf "%s (%s): %s" (Seat.to_string s) deck.name e))
      in
      match legality_err with
      | Some e -> Error e
      | None ->
        let rng = Splittable_random.of_int seed in
        let next_card_id = ref (Ids.Card_instance_id.of_int 1) in
        let alloc_card ~owner ~is_commander ~visibility oracle =
          let id = !next_card_id in
          next_card_id := Ids.Card_instance_id.succ id;
          { id; oracle; owner; is_commander; visibility }
        in
        let players =
          Array.init 4 ~f:(fun i ->
            let seat = Option.value_exn (Seat.of_int i) in
            let deck = Map.find_exn map seat in
            let cmd =
              alloc_card
                ~owner:seat
                ~is_commander:true
                ~visibility:Public
                deck.commander
            in
            let lib =
              List.map deck.mainboard ~f:(fun oracle ->
                alloc_card ~owner:seat ~is_commander:false ~visibility:Hidden_from_all oracle)
              |> shuffle rng
            in
            { deck_name = deck.name
            ; deck_primer = deck.primer
            ; alive = true
            ; life = 40
            ; library = lib
            ; hand = []
            ; graveyard = []
            ; command_zone = [ cmd ]
            ; commander_casts = 0
            ; commander_damage_from = Array.create ~len:4 0
            ; standing_yield = None
            })
        in
        let t =
          { game_id
          ; max_turns
          ; enable_talk
          ; players
          ; battlefield = []
          ; stack = []
          ; turn = 1
          ; active_seat = Seat_0
          ; priority_seat = Seat_0
          ; phase = Untap
          ; consecutive_passes = 0
          ; lands_played_this_turn = 0
          ; turn_talk_done = false
          ; combat_talk_done = false
          ; pending_talk = None
          ; pending_prompt = None
          ; combat = empty_combat ()
          ; next_stack_id = Ids.Stack_item_id.of_int 1
          ; next_seq = Ids.Event_seq.of_int 1
          ; events_rev = []
          ; recent_talk_rev = []
          ; recent_log_rev = []
          ; state_hash_counts = Int.Table.create ()
          ; outcome = None
          ; raw_priority_checks = 0
          ; auto_passes_compressed = 0
          ; decisions_requested = 0
          ; tier_1_decisions = 0
          ; tier_2_decisions = 0
          ; talk_windows_opened = 0
          ; utterances_spoken = 0
          ; illegal_actions_rejected = 0
          }
        in
        let deck_names =
          List.map Seat.all ~f:(fun s -> s, (Map.find_exn map s).name)
        in
        ignore (emit t (Game_started { game_id; seed; decks = deck_names }) : Ids.Event_seq.t);
        (* Draw 7-card opening hands *)
        List.iter Seat.all ~f:(fun s ->
          Fn.apply_n_times ~n:7 (fun () -> draw_one t s) ());
        ignore (emit t (Turn_started { turn = 1; active = Seat_0 }) : Ids.Event_seq.t);
        Ok t)
;;

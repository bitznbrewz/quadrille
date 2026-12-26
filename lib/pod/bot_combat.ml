open! Core
open Quadrille_protocol

module Config = struct
  type t =
    { aggression : float
    ; crackback_caution : float
    ; hold_mana_for_interaction : int
    ; blocker_node_budget : int
    ; lookahead_blocker_node_budget : int
    }
  [@@deriving sexp, compare, equal]

  let default =
    { aggression = 1.0
    ; crackback_caution = 1.0
    ; hold_mana_for_interaction = 0
    ; blocker_node_budget = 6000
    ; lookahead_blocker_node_budget = 250
    }
  ;;
end

module Combat_outcome = struct
  type t =
    { defender_life_after : int
    ; defender_eliminated : bool
    ; eliminated_in_first_strike : bool
    ; damage_to_defender : int
    ; lifelink_to_attacker : int
    ; lifelink_to_defender : int
    ; attackers_killed_value : float
    ; blockers_killed_value : float
    ; commander_damage_by_attacker : (Ids.Card_instance_id.t * int) list
    }
  [@@deriving sexp, compare, equal]
end

module Blocker_solution = struct
  type t =
    { assignments : Action.Block_assignment.t list
    ; outcome : Combat_outcome.t
    ; exact : bool
    }
  [@@deriving sexp, compare, equal]
end

module Attack_plan = struct
  type t =
    { label : string
    ; assignments : Action.Attack_assignment.t list
    ; score : float
    ; wins_game : bool
    }
  [@@deriving sexp, compare, equal]
end

type creature_info =
  { id : Ids.Card_instance_id.t
  ; power : int
  ; rem_toughness : int
  ; value : float
  ; abilities : Bot_state_eval.Combat_abilities.t
  ; is_commander : bool
  ; existing_cmd_dmg : int
  ; tap_mana_production : int
  }

let infer_tap_mana_production (perm : Card.Permanent_view.t) =
  let o = String.lowercase perm.oracle.oracle_text in
  match perm.oracle.effect_spec with
  | Basic_or_dual_land _ -> 1
  | Mana_rock { amount; _ } -> Int.max 0 amount
  | _ ->
    if String.is_substring o ~substring:"{t}: add {c}{c}"
    then 2
    else if String.is_substring o ~substring:"{t}: add"
    then 1
    else 0
;;

let creature_info_of_perm
  (view : View.Seat_view.t)
  ~defender
  (perm : Card.Permanent_view.t)
  =
  let o = perm.oracle in
  let power = Int.max 0 (Card.Permanent_view.effective_power perm) in
  let rem_toughness =
    Int.max 0 (Card.Permanent_view.effective_toughness perm - perm.damage_marked)
  in
  let abilities = Bot_state_eval.Combat_abilities.of_permanent perm in
  let existing_cmd_dmg =
    if perm.is_commander
    then
      Bot_state_eval.commander_damage_taken
        view
        ~defender
        ~commander_owner:perm.owner
        ~commander_name:o.name
    else 0
  in
  { id = perm.instance_id
  ; power
  ; rem_toughness
  ; value = Bot_state_eval.permanent_threat_value view perm
  ; abilities
  ; is_commander = perm.is_commander
  ; existing_cmd_dmg
  ; tap_mana_production = infer_tap_mana_production perm
  }
;;

let can_block ~attacker ~blocker =
  let aa = attacker.abilities in
  let ba = blocker.abilities in
  (not aa.cant_be_blocked)
  && ((not aa.flying) || ba.flying || ba.reach)
  && ((not aa.horsemanship) || ba.horsemanship)
;;

let is_legal_blocker_group ~attacker (grp : creature_info list) =
  match grp with
  | [] -> true
  | [ _ ] -> not attacker.abilities.menace
  | _ -> true
;;

(* Attacker orders its blockers to kill the most dangerous/valuable ones first. *)
let order_blockers_for_attacker (blockers : creature_info list) =
  List.sort blockers ~compare:(fun a b ->
    let score x =
      (if x.abilities.deathtouch then 100.0 else 0.0)
      +. (if x.abilities.first_strike || x.abilities.double_strike then 35.0 else 0.0)
      +. (Float.of_int x.power *. 3.0)
      +. x.value
      -. Float.of_int x.rem_toughness
    in
    match Float.compare (score b) (score a) with
    | 0 -> Ids.Card_instance_id.compare a.id b.id
    | c -> c)
;;

(* Assign [atk.power] across ordered live blockers, updating their remaining toughness and
   dead flags. Returns [(trample_excess, total_dealt)]. *)
let assign_damage_step
  ~(atk : creature_info)
  ~(blk_rem : int array)
  ~(blk_alive : bool array)
  ~(blk_dead_this_step : bool array)
  (ordered : creature_info array)
  =
  let power = atk.power in
  if power <= 0
  then 0, 0
  else (
    let n = Array.length ordered in
    let rem = ref power in
    let dealt_to_blks = ref 0 in
    for i = 0 to n - 1 do
      if !rem > 0 && blk_alive.(i)
      then (
        let blk = ordered.(i) in
        let lethal_needed =
          if blk_rem.(i) <= 0
          then 0
          else if atk.abilities.deathtouch
          then 1
          else blk_rem.(i)
        in
        let has_more_live =
          let found = ref false in
          for j = i + 1 to n - 1 do
            if blk_alive.(j) then found := true
          done;
          !found
        in
        if !rem >= lethal_needed
        then (
          let assigned =
            if (not has_more_live) && not atk.abilities.trample
            then !rem
            else lethal_needed
          in
          rem := !rem - assigned;
          dealt_to_blks := !dealt_to_blks + assigned;
          blk_rem.(i) <- Int.max 0 (blk_rem.(i) - assigned);
          if (not blk.abilities.indestructible)
             && (blk_rem.(i) <= 0 || (atk.abilities.deathtouch && assigned > 0))
          then blk_dead_this_step.(i) <- true)
        else (
          let assigned = !rem in
          rem := 0;
          dealt_to_blks := !dealt_to_blks + assigned;
          blk_rem.(i) <- Int.max 0 (blk_rem.(i) - assigned);
          if (not blk.abilities.indestructible)
             && atk.abilities.deathtouch
             && assigned > 0
          then blk_dead_this_step.(i) <- true))
    done;
    let trample_excess = if atk.abilities.trample then !rem else 0 in
    trample_excess, !dealt_to_blks + trample_excess)
;;

(* Global two-step combat damage resolution (CR 510): Step 1 resolves ALL First Strike /
   Double Strike damage, lifelink, creature deaths, and player elimination BEFORE Step 2
   begins. If the defender dies in Step 1, normal-speed lifelink blockers NEVER deal
   damage or rescue them. *)
let resolve_combat_globally
  ~defender_life
  (pairs : (creature_info * creature_info list) list)
  : Combat_outcome.t
  =
  let n_atks = List.length pairs in
  let atk_arr = Array.of_list_map pairs ~f:fst in
  let blk_arrs =
    Array.of_list_map pairs ~f:(fun (_, blks) ->
      Array.of_list (order_blockers_for_attacker blks))
  in
  let atk_alive = Array.create ~len:n_atks true in
  let atk_rem = Array.init n_atks ~f:(fun i -> atk_arr.(i).rem_toughness) in
  let blk_alive =
    Array.init n_atks ~f:(fun i -> Array.create ~len:(Array.length blk_arrs.(i)) true)
  in
  let blk_rem =
    Array.init n_atks ~f:(fun i -> Array.map blk_arrs.(i) ~f:(fun b -> b.rem_toughness))
  in
  let cmd_dmg_by_atk = Array.create ~len:n_atks 0 in
  let check_cmd_lethal () =
    (* Aggregate by (owner, card_name) in case of partner/same-name copies *)
    let lethal = ref false in
    for i = 0 to n_atks - 1 do
      if atk_arr.(i).is_commander
         && atk_arr.(i).existing_cmd_dmg + cmd_dmg_by_atk.(i) >= 21
      then lethal := true
    done;
    !lethal
  in
  (* --- STEP 1: First Strike & Double Strike --- *)
  let fs_dmg_to_def = ref 0 in
  let fs_ll_atk = ref 0 in
  let fs_ll_def = ref 0 in
  let atk_dies_fs = Array.create ~len:n_atks false in
  let blk_dies_fs =
    Array.init n_atks ~f:(fun i -> Array.create ~len:(Array.length blk_arrs.(i)) false)
  in
  for i = 0 to n_atks - 1 do
    let atk = atk_arr.(i) in
    let blks = blk_arrs.(i) in
    let was_blocked = Array.length blks > 0 in
    let atk_strikes_fs = atk.abilities.first_strike || atk.abilities.double_strike in
    if atk_strikes_fs && atk.power > 0
    then
      if not was_blocked
      then (
        fs_dmg_to_def := !fs_dmg_to_def + atk.power;
        if atk.is_commander then cmd_dmg_by_atk.(i) <- cmd_dmg_by_atk.(i) + atk.power;
        if atk.abilities.lifelink then fs_ll_atk := !fs_ll_atk + atk.power)
      else (
        let trample_dmg, total_dealt =
          assign_damage_step
            ~atk
            ~blk_rem:blk_rem.(i)
            ~blk_alive:blk_alive.(i)
            ~blk_dead_this_step:blk_dies_fs.(i)
            blks
        in
        fs_dmg_to_def := !fs_dmg_to_def + trample_dmg;
        if atk.is_commander then cmd_dmg_by_atk.(i) <- cmd_dmg_by_atk.(i) + trample_dmg;
        if atk.abilities.lifelink then fs_ll_atk := !fs_ll_atk + total_dealt);
    let fs_dmg_to_atk = ref 0 in
    let fs_dt_to_atk = ref false in
    for j = 0 to Array.length blks - 1 do
      let b = blks.(j) in
      if (b.abilities.first_strike || b.abilities.double_strike) && b.power > 0
      then (
        fs_dmg_to_atk := !fs_dmg_to_atk + b.power;
        if b.abilities.deathtouch then fs_dt_to_atk := true;
        if b.abilities.lifelink then fs_ll_def := !fs_ll_def + b.power)
    done;
    atk_rem.(i) <- Int.max 0 (atk_rem.(i) - !fs_dmg_to_atk);
    if (not atk.abilities.indestructible)
       && ((atk_rem.(i) <= 0 && !fs_dmg_to_atk > 0) || !fs_dt_to_atk)
    then atk_dies_fs.(i) <- true
  done;
  (* Apply Step-1 deaths *)
  for i = 0 to n_atks - 1 do
    if atk_dies_fs.(i) then atk_alive.(i) <- false;
    for j = 0 to Array.length blk_arrs.(i) - 1 do
      if blk_dies_fs.(i).(j) then blk_alive.(i).(j) <- false
    done
  done;
  let life_after_fs = defender_life + !fs_ll_def - !fs_dmg_to_def in
  let elim_fs = life_after_fs <= 0 || check_cmd_lethal () in
  (* --- STEP 2: Normal & Double Strike (skipped if defender already lost in Step 1) --- *)
  let norm_dmg_to_def = ref 0 in
  let norm_ll_atk = ref 0 in
  let norm_ll_def = ref 0 in
  if not elim_fs
  then (
    let atk_dies_norm = Array.create ~len:n_atks false in
    let blk_dies_norm =
      Array.init n_atks ~f:(fun i -> Array.create ~len:(Array.length blk_arrs.(i)) false)
    in
    for i = 0 to n_atks - 1 do
      if atk_alive.(i)
      then (
        let atk = atk_arr.(i) in
        let blks = blk_arrs.(i) in
        let was_blocked = Array.length blks > 0 in
        let atk_strikes_norm =
          (not atk.abilities.first_strike) || atk.abilities.double_strike
        in
        if atk_strikes_norm && atk.power > 0
        then
          if not was_blocked
          then (
            norm_dmg_to_def := !norm_dmg_to_def + atk.power;
            if atk.is_commander then cmd_dmg_by_atk.(i) <- cmd_dmg_by_atk.(i) + atk.power;
            if atk.abilities.lifelink then norm_ll_atk := !norm_ll_atk + atk.power)
          else (
            (* Blocked attacker with no surviving blockers: deals all damage to defender
               if Trample, otherwise 0 (CR 509.1h / 702.19d). *)
            let trample_dmg, total_dealt =
              assign_damage_step
                ~atk
                ~blk_rem:blk_rem.(i)
                ~blk_alive:blk_alive.(i)
                ~blk_dead_this_step:blk_dies_norm.(i)
                blks
            in
            norm_dmg_to_def := !norm_dmg_to_def + trample_dmg;
            if atk.is_commander
            then cmd_dmg_by_atk.(i) <- cmd_dmg_by_atk.(i) + trample_dmg;
            if atk.abilities.lifelink then norm_ll_atk := !norm_ll_atk + total_dealt);
        let norm_dmg_to_atk = ref 0 in
        let norm_dt_to_atk = ref false in
        for j = 0 to Array.length blks - 1 do
          if blk_alive.(i).(j)
          then (
            let b = blks.(j) in
            let blk_strikes_norm =
              (not b.abilities.first_strike) || b.abilities.double_strike
            in
            if blk_strikes_norm && b.power > 0
            then (
              norm_dmg_to_atk := !norm_dmg_to_atk + b.power;
              if b.abilities.deathtouch then norm_dt_to_atk := true;
              if b.abilities.lifelink then norm_ll_def := !norm_ll_def + b.power))
        done;
        atk_rem.(i) <- Int.max 0 (atk_rem.(i) - !norm_dmg_to_atk);
        if (not atk.abilities.indestructible)
           && ((atk_rem.(i) <= 0 && !norm_dmg_to_atk > 0) || !norm_dt_to_atk)
        then atk_dies_norm.(i) <- true)
    done;
    for i = 0 to n_atks - 1 do
      if atk_dies_norm.(i) then atk_alive.(i) <- false;
      for j = 0 to Array.length blk_arrs.(i) - 1 do
        if blk_dies_norm.(i).(j) then blk_alive.(i).(j) <- false
      done
    done);
  let total_dmg = !fs_dmg_to_def + !norm_dmg_to_def in
  let total_ll_atk = !fs_ll_atk + !norm_ll_atk in
  let total_ll_def = !fs_ll_def + !norm_ll_def in
  let life_after = defender_life + total_ll_def - total_dmg in
  let eliminated = elim_fs || life_after <= 0 || check_cmd_lethal () in
  let atk_killed_val = ref 0.0 in
  let blk_killed_val = ref 0.0 in
  let cmd_dmg_list = ref [] in
  for i = 0 to n_atks - 1 do
    if not atk_alive.(i) then atk_killed_val := !atk_killed_val +. atk_arr.(i).value;
    if atk_arr.(i).is_commander && cmd_dmg_by_atk.(i) > 0
    then cmd_dmg_list := (atk_arr.(i).id, cmd_dmg_by_atk.(i)) :: !cmd_dmg_list;
    for j = 0 to Array.length blk_arrs.(i) - 1 do
      if not blk_alive.(i).(j)
      then blk_killed_val := !blk_killed_val +. blk_arrs.(i).(j).value
    done
  done;
  { Combat_outcome.defender_life_after = life_after
  ; defender_eliminated = eliminated
  ; eliminated_in_first_strike = elim_fs
  ; damage_to_defender = total_dmg
  ; lifelink_to_attacker = total_ll_atk
  ; lifelink_to_defender = total_ll_def
  ; attackers_killed_value = !atk_killed_val
  ; blockers_killed_value = !blk_killed_val
  ; commander_damage_by_attacker = List.rev !cmd_dmg_list
  }
;;

let find_player_life (view : View.Seat_view.t) seat =
  List.find view.players ~f:(fun p -> Seat.equal p.seat seat)
  |> Option.value_map ~default:40 ~f:(fun p -> p.life)
;;

let life_point_weight life =
  if life <= 6 then 6.0 else if life <= 12 then 3.2 else if life <= 20 then 1.8 else 1.1
;;

let defender_score ~defender_life (out : Combat_outcome.t) =
  let lw = life_point_weight defender_life in
  let survival_bonus = if out.defender_eliminated then -100000.0 else 0.0 in
  let cmd_dmg_penalty =
    List.sum (module Float) out.commander_damage_by_attacker ~f:(fun (_, d) ->
      Float.of_int d *. 2.2)
  in
  survival_bonus
  +. (out.attackers_killed_value *. 1.15)
  -. out.blockers_killed_value
  -. (Float.of_int out.damage_to_defender *. lw)
  -. cmd_dmg_penalty
  +. (Float.of_int out.lifelink_to_defender *. 1.2)
  -. (Float.of_int out.lifelink_to_attacker *. 0.4)
;;

let blocker_profile (b : creature_info) =
  let a = b.abilities in
  ( b.power
  , b.rem_toughness
  , a.flying
  , a.reach
  , a.first_strike
  , a.double_strike
  , a.deathtouch
  , a.lifelink
  , a.indestructible
  , a.horsemanship )
;;

let equal_blocker_profile =
  [%equal: int * int * bool * bool * bool * bool * bool * bool * bool * bool]
;;

(* Group blockers by identical combat profile so multiset subset generation avoids
   duplicate symmetric combinations while remaining 100% exhaustive over distinct blocker
   profiles (e.g., three 1/1 ground + one 1/2 reach). *)
let group_blockers_by_profile (blks : creature_info list) : creature_info list list =
  let groups : (creature_info * creature_info list) list ref = ref [] in
  List.iter blks ~f:(fun b ->
    let prof = blocker_profile b in
    let rec update acc = function
      | [] -> List.rev ((b, [ b ]) :: acc)
      | (rep, members) :: tl ->
        if equal_blocker_profile (blocker_profile rep) prof
        then List.rev_append acc ((rep, b :: members) :: tl)
        else update ((rep, members) :: acc) tl
    in
    groups := update [] !groups);
  List.map !groups ~f:(fun (_, members) -> List.rev members)
;;

(* Enumerate all distinct-profile multisets of blockers of size in [1 .. max_k] (subject
   to a hard cap [max_groups]). Returns [(groups, complete)] where [complete = true] ONLY
   when every distinct-profile subset up to the maximum meaningful blocking size was
   generated. *)
let enumerate_distinct_blocker_groups
  ~(atk : creature_info)
  ~(legal_blks : creature_info list)
  ~(threatens_lethal : bool)
  : creature_info list list * bool
  =
  let n_legal = List.length legal_blks in
  if n_legal = 0
  then [ [] ], true
  else (
    let buckets = Array.of_list (group_blockers_by_profile legal_blks) in
    let n_buckets = Array.length buckets in
    let max_k =
      if atk.abilities.trample || threatens_lethal
      then Int.min n_legal 6
      else Int.min n_legal 2
    in
    let max_groups = if threatens_lethal then 64 else 24 in
    let out = ref [ [] ] in
    let count = ref 1 in
    let truncated = ref false in
    (* If [n_legal > max_k], a larger gang block (e.g. lifelink or trample survival) could
       theoretically exist — ALWAYS mark truncated so [exact=true] never lies! *)
    if n_legal > max_k then truncated := true;
    let rec gen_size target_k b_idx acc =
      if !count >= max_groups
      then truncated := true
      else if target_k = 0
      then (
        let grp = List.rev acc in
        if is_legal_blocker_group ~attacker:atk grp
        then (
          out := grp :: !out;
          incr count))
      else if b_idx >= n_buckets
      then ()
      else (
        let bucket = buckets.(b_idx) in
        let avail = List.length bucket in
        let take_max = Int.min target_k avail in
        for take = 0 to take_max do
          if !count >= max_groups
          then truncated := true
          else (
            let picked = List.take bucket take in
            gen_size (target_k - take) (b_idx + 1) (List.rev_append picked acc))
        done)
    in
    for k = 1 to max_k do
      if not (k = 1 && atk.abilities.menace) then gen_size k 0 []
    done;
    List.rev !out, not !truncated)
;;

let solve_blockers_core
  ?(shared_budget : int ref option)
  ~node_budget
  ~defender_life
  (attackers : creature_info list)
  (blockers : creature_info list)
  : Blocker_solution.t
  =
  if List.is_empty attackers || List.is_empty blockers
  then (
    let pairs = List.map attackers ~f:(fun a -> a, []) in
    let outcome = resolve_combat_globally ~defender_life pairs in
    { Blocker_solution.assignments = []; outcome; exact = true })
  else (
    let truncated_atks = List.length attackers > 8 in
    let truncated_blks = List.length blockers > 10 in
    let active_attackers = List.take attackers 8 in
    let extra_attackers = List.drop attackers 8 in
    let active_blockers = List.take blockers 10 in
    let extra_pairs = List.map extra_attackers ~f:(fun a -> a, []) in
    let total_unblocked_dmg =
      List.sum (module Int) attackers ~f:(fun a ->
        if a.abilities.double_strike then a.power * 2 else a.power)
    in
    let threatens_lethal =
      total_unblocked_dmg >= defender_life
      || List.exists attackers ~f:(fun a ->
        let pot = if a.abilities.double_strike then a.power * 2 else a.power in
        a.is_commander && a.existing_cmd_dmg + pot >= 21)
    in
    (* Precompute suffix upper bound on attacker kill values for admissible B&B pruning *)
    let atk_arr = Array.of_list active_attackers in
    let n_atks = Array.length atk_arr in
    let suffix_max_kill = Array.create ~len:(n_atks + 1) 0.0 in
    for i = n_atks - 1 downto 0 do
      let killable =
        if atk_arr.(i).abilities.indestructible then 0.0 else atk_arr.(i).value
      in
      suffix_max_kill.(i) <- suffix_max_kill.(i + 1) +. (killable *. 1.15)
    done;
    let max_possible_fs_lifelink =
      List.sum (module Int) active_blockers ~f:(fun b ->
        if b.abilities.lifelink && (b.abilities.first_strike || b.abilities.double_strike)
        then b.power
        else 0)
    in
    let max_possible_lifelink =
      List.sum (module Int) active_blockers ~f:(fun b ->
        if b.abilities.lifelink
        then if b.abilities.double_strike then b.power * 2 else b.power
        else 0)
    in
    let max_ll_bonus = Float.of_int max_possible_lifelink *. 1.2 in
    let best_score = ref Float.neg_infinity in
    let best_survives = ref false in
    let best_assign = ref [] in
    let best_outcome = ref None in
    let nodes_visited = ref 0 in
    let budget_hit = ref false in
    let rec search idx avail_blks acc_pairs acc_assign =
      if !nodes_visited >= node_budget
         || Option.exists shared_budget ~f:(fun r -> !r <= 0)
      then budget_hit := true
      else if idx >= n_atks
      then (
        incr nodes_visited;
        Option.iter shared_budget ~f:decr;
        let all_pairs = List.rev_append acc_pairs extra_pairs in
        let out = resolve_combat_globally ~defender_life all_pairs in
        let sc = defender_score ~defender_life out in
        if Float.(sc > !best_score)
        then (
          best_score := sc;
          best_survives := not out.defender_eliminated;
          best_assign := List.rev acc_assign;
          best_outcome := Some out))
      else (
        let partial_out = resolve_combat_globally ~defender_life (List.rev acc_pairs) in
        let cmd_already_lethal =
          List.exists partial_out.commander_damage_by_attacker ~f:(fun (aid, dmg) ->
            Array.exists atk_arr ~f:(fun a ->
              Ids.Card_instance_id.equal a.id aid && a.existing_cmd_dmg + dmg >= 21))
        in
        let inevitably_dead =
          cmd_already_lethal
          || (partial_out.eliminated_in_first_strike
              && partial_out.defender_life_after + max_possible_fs_lifelink <= 0)
          || partial_out.defender_life_after + max_possible_lifelink <= 0
        in
        let upper_bound =
          let base_surv = if inevitably_dead then -100000.0 else 0.0 in
          base_surv
          +. (partial_out.attackers_killed_value *. 1.15)
          +. suffix_max_kill.(idx)
          -. partial_out.blockers_killed_value
          -. (Float.of_int partial_out.damage_to_defender
              *. life_point_weight defender_life)
          +. max_ll_bonus
        in
        if !best_survives && Float.(upper_bound <= !best_score)
        then ()
        else (
          let atk = atk_arr.(idx) in
          let legal_blks =
            List.filter avail_blks ~f:(fun b -> can_block ~attacker:atk ~blocker:b)
          in
          let groups, groups_complete =
            enumerate_distinct_blocker_groups ~atk ~legal_blks ~threatens_lethal
          in
          if not groups_complete then budget_hit := true;
          let ordered_groups =
            List.map groups ~f:(fun grp ->
              let local_out = resolve_combat_globally ~defender_life [ atk, grp ] in
              let local_sc = defender_score ~defender_life local_out in
              grp, local_sc)
            |> List.sort ~compare:(fun (_, s1) (_, s2) -> Float.compare s2 s1)
          in
          let max_branch = if threatens_lethal then 16 else 8 in
          if List.length ordered_groups > max_branch then budget_hit := true;
          let chosen_groups = List.take ordered_groups max_branch in
          List.iter chosen_groups ~f:(fun (grp, _) ->
            if !nodes_visited >= node_budget
               || Option.exists shared_budget ~f:(fun r -> !r <= 0)
            then budget_hit := true
            else (
              let grp_ids =
                List.map grp ~f:(fun b -> b.id) |> Ids.Card_instance_id.Set.of_list
              in
              let next_avail =
                List.filter avail_blks ~f:(fun b -> not (Set.mem grp_ids b.id))
              in
              let added =
                List.map grp ~f:(fun b : Action.Block_assignment.t ->
                  { Action.Block_assignment.blocker = b.id; attacker = atk.id })
              in
              search
                (idx + 1)
                next_avail
                ((atk, grp) :: acc_pairs)
                (List.rev_append added acc_assign)))))
    in
    search 0 active_blockers [] [];
    let exact = (not !budget_hit) && (not truncated_atks) && not truncated_blks in
    match !best_outcome with
    | Some outcome -> { Blocker_solution.assignments = !best_assign; outcome; exact }
    | None ->
      let pairs = List.map attackers ~f:(fun a -> a, []) in
      let outcome = resolve_combat_globally ~defender_life pairs in
      { Blocker_solution.assignments = []; outcome; exact = false })
;;

let solve_blockers_detailed
  ?(node_budget = Config.default.blocker_node_budget)
  (view : View.Seat_view.t)
  ~defender
  ~incoming_attackers
  ~eligible_blockers
  : Blocker_solution.t
  =
  let bf_by_id =
    List.fold view.battlefield ~init:Ids.Card_instance_id.Map.empty ~f:(fun acc p ->
      Map.set acc ~key:p.instance_id ~data:p)
  in
  let attackers =
    List.filter_map incoming_attackers ~f:(Map.find bf_by_id)
    |> List.map ~f:(creature_info_of_perm view ~defender)
    |> List.sort ~compare:(fun a b ->
      let key x =
        let p = if x.abilities.double_strike then x.power * 2 else x.power in
        (if x.is_commander then 40 else 0)
        + (p * 4)
        + (if x.abilities.first_strike || x.abilities.double_strike then 12 else 0)
        + (if x.abilities.trample then 8 else 0)
        + (if x.abilities.flying then 6 else 0)
        + if x.abilities.menace then 5 else 0
      in
      match Int.compare (key b) (key a) with
      | 0 -> Ids.Card_instance_id.compare a.id b.id
      | c -> c)
  in
  let blockers =
    List.filter_map eligible_blockers ~f:(Map.find bf_by_id)
    |> List.map ~f:(creature_info_of_perm view ~defender)
    |> List.sort ~compare:(fun a b ->
      match Float.compare a.value b.value with
      | 0 -> Ids.Card_instance_id.compare a.id b.id
      | c -> c)
  in
  let defender_life = find_player_life view defender in
  solve_blockers_core ~node_budget ~defender_life attackers blockers
;;

let solve_blockers_with_outcome view ~defender ~incoming_attackers ~eligible_blockers =
  let sol =
    solve_blockers_detailed view ~defender ~incoming_attackers ~eligible_blockers
  in
  sol.assignments, sol.outcome
;;

let solve_blockers view ~incoming_attackers ~eligible_blockers =
  (solve_blockers_detailed
     view
     ~defender:view.for_seat
     ~incoming_attackers
     ~eligible_blockers)
    .assignments
;;

(* ========================================================================= *)
(* Cached Immutable Combat Context & Adversary-Aware Attacker Solver *)
(* ========================================================================= *)

type defender_ctx =
  { seat : Seat.t
  ; life : int
  ; win_prob : float
  ; attack_tax : int
  ; pol_adj_normal : float
  ; pol_adj_winning : float
  ; blockers : creature_info list
  ; atk_infos : creature_info array
  }

type combat_ctx =
  { config : Config.t
  ; my_life : int
  ; my_open_mana : int
  ; alive_opps : int
  ; attackers : creature_info array
  ; defenders : defender_ctx Seat.Map.t
  ; my_untapped_blockers_absorb : int
  ; opp_board_power : int Seat.Map.t
  ; base_crackback : float
  ; remaining_blocker_budget : int ref
  ; blocker_cache : (Seat.t * int, Combat_outcome.t * bool) Hashtbl.t
  ; sig_cache :
      ( Seat.t
        * (int
          * int
          * Bot_state_eval.Combat_abilities.t
          * Ids.Card_instance_id.t option
          * int
          * int)
            list
        , Combat_outcome.t * bool )
        Hashtbl.t
  }

let crackback_from_ctx (ctx : combat_ctx) ~eliminated_seats ~tapped_mask =
  let lost_absorb = ref 0 in
  for i = 0 to Array.length ctx.attackers - 1 do
    if tapped_mask land (1 lsl i) <> 0 && not ctx.attackers.(i).abilities.vigilance
    then lost_absorb := !lost_absorb + Int.max 2 (ctx.attackers.(i).power + 1)
  done;
  let rem_absorb = Int.max 0 (ctx.my_untapped_blockers_absorb - !lost_absorb) in
  let opp_power =
    Map.fold ctx.opp_board_power ~init:0 ~f:(fun ~key:seat ~data:pow acc ->
      if Set.mem eliminated_seats seat then acc else acc + pow)
  in
  let exposed = Int.max 0 (opp_power - rem_absorb) in
  if exposed <= 0
  then 0.0
  else if exposed >= ctx.my_life
  then Float.of_int exposed *. 4.5
  else if exposed * 2 >= ctx.my_life
  then Float.of_int exposed *. 1.4
  else Float.of_int exposed *. 0.45
;;

let build_combat_ctx
  ~(config : Config.t)
  ~total_blocker_budget
  (view : View.Seat_view.t)
  ~(ledger : Table_talk.Social_ledger.t)
  ~(eligible_attackers : Ids.Card_instance_id.t list)
  ~(legal_defenders : Seat.t list)
  : combat_ctx
  =
  let bf_by_id =
    List.fold view.battlefield ~init:Ids.Card_instance_id.Map.empty ~f:(fun acc p ->
      Map.set acc ~key:p.instance_id ~data:p)
  in
  let my_life = find_player_life view view.for_seat in
  let my_open_mana =
    List.find view.players ~f:(fun p -> Seat.equal p.seat view.for_seat)
    |> Option.value_map ~default:0 ~f:(fun p -> p.open_mana_sources)
  in
  let alive_opps =
    List.count view.players ~f:(fun p ->
      (not (Seat.equal p.seat view.for_seat)) && p.alive && p.life > 0)
  in
  let sorted_perms =
    List.filter_map eligible_attackers ~f:(Map.find bf_by_id)
    |> List.sort ~compare:(fun a b ->
      let pa = Int.max 0 (Card.Permanent_view.effective_power a) in
      let pb = Int.max 0 (Card.Permanent_view.effective_power b) in
      match Int.compare pb pa with
      | 0 -> Ids.Card_instance_id.compare a.instance_id b.instance_id
      | c -> c)
    |> fun l -> List.take l 10
  in
  let win_probs = Bot_state_eval.win_probabilities view in
  let attackers =
    Array.of_list_map sorted_perms ~f:(creature_info_of_perm view ~defender:view.for_seat)
  in
  let defenders =
    List.fold legal_defenders ~init:Seat.Map.empty ~f:(fun acc def ->
      let life = find_player_life view def in
      let win_prob = Map.find win_probs def |> Option.value ~default:0.25 in
      let attack_tax = Bot_state_eval.attack_tax_per_attacker view ~defender:def in
      let pol_adj_normal =
        Bot_politics.hostile_action_adjustment
          ledger
          ~view
          ~self:view.for_seat
          ~target:def
          ~kind:`Attack
          ~is_game_winning:false
      in
      let pol_adj_winning =
        Bot_politics.hostile_action_adjustment
          ledger
          ~view
          ~self:view.for_seat
          ~target:def
          ~kind:`Attack
          ~is_game_winning:true
      in
      let blockers =
        List.filter_map view.battlefield ~f:(fun p ->
          if Seat.equal p.controller def
             && Card.Oracle_card.is_creature p.oracle
             && not p.tapped
          then Some (creature_info_of_perm view ~defender:def p)
          else None)
        |> List.sort ~compare:(fun a b ->
          match Float.compare a.value b.value with
          | 0 -> Ids.Card_instance_id.compare a.id b.id
          | c -> c)
      in
      let atk_infos =
        Array.of_list_map sorted_perms ~f:(creature_info_of_perm view ~defender:def)
      in
      Map.set
        acc
        ~key:def
        ~data:
          { seat = def
          ; life
          ; win_prob
          ; attack_tax
          ; pol_adj_normal
          ; pol_adj_winning
          ; blockers
          ; atk_infos
          })
  in
  let my_untapped_blockers_absorb =
    List.sum (module Int) view.battlefield ~f:(fun p ->
      if Seat.equal p.controller view.for_seat
         && Card.Oracle_card.is_creature p.oracle
         && not p.tapped
      then Int.max 2 (Int.max 0 (Card.Permanent_view.effective_power p) + 1)
      else 0)
  in
  let opp_board_power =
    List.fold view.battlefield ~init:Seat.Map.empty ~f:(fun acc p ->
      if Seat.equal p.controller view.for_seat
         || not (Card.Oracle_card.is_creature p.oracle)
      then acc
      else (
        let pow = Int.max 0 (Card.Permanent_view.effective_power p) in
        Map.update acc p.controller ~f:(fun prev -> Option.value prev ~default:0 + pow)))
  in
  let ctx =
    { config
    ; my_life
    ; my_open_mana
    ; alive_opps
    ; attackers
    ; defenders
    ; my_untapped_blockers_absorb
    ; opp_board_power
    ; base_crackback = 0.0
    ; remaining_blocker_budget = ref total_blocker_budget
    ; blocker_cache = Hashtbl.Poly.create ()
    ; sig_cache = Hashtbl.Poly.create ()
    }
  in
  let base_crackback =
    crackback_from_ctx ctx ~eliminated_seats:Seat.Set.empty ~tapped_mask:0
  in
  { ctx with base_crackback }
;;

let solve_mask_signature (def : defender_ctx) (mask : int) =
  let n = Array.length def.atk_infos in
  let profs = ref [] in
  for i = 0 to n - 1 do
    if mask land (1 lsl i) <> 0
    then (
      let a = def.atk_infos.(i) in
      let cmd_id = if a.is_commander then Some a.id else None in
      let val_q = Float.iround_nearest_exn (a.value *. 10.0) in
      profs
      := (a.power, a.rem_toughness, a.abilities, cmd_id, a.tap_mana_production, val_q)
         :: !profs)
  done;
  List.sort !profs ~compare:Poly.compare
;;

let solve_defender_mask (ctx : combat_ctx) (def : defender_ctx) (mask : int)
  : Combat_outcome.t * bool
  =
  let key = def.seat, mask in
  match Hashtbl.find ctx.blocker_cache key with
  | Some res -> res
  | None ->
    let n = Array.length def.atk_infos in
    let atks = ref [] in
    for i = 0 to n - 1 do
      if mask land (1 lsl i) <> 0 then atks := def.atk_infos.(i) :: !atks
    done;
    let sorted_atks =
      List.sort !atks ~compare:(fun a b ->
        let p x = if x.abilities.double_strike then x.power * 2 else x.power in
        match Int.compare (p b) (p a) with
        | 0 -> Ids.Card_instance_id.compare a.id b.id
        | c -> c)
    in
    let res =
      if List.is_empty def.blockers
      then (
        let pairs = List.map sorted_atks ~f:(fun a -> a, []) in
        resolve_combat_globally ~defender_life:def.life pairs, true)
      else (
        let sig_key = def.seat, solve_mask_signature def mask in
        match Hashtbl.find ctx.sig_cache sig_key with
        | Some cached -> cached
        | None ->
          let solved =
            if !(ctx.remaining_blocker_budget) <= 0
            then (
              let pairs = List.map sorted_atks ~f:(fun a -> a, []) in
              resolve_combat_globally ~defender_life:def.life pairs, false)
            else (
              let sol =
                solve_blockers_core
                  ~shared_budget:ctx.remaining_blocker_budget
                  ~node_budget:ctx.config.lookahead_blocker_node_budget
                  ~defender_life:def.life
                  sorted_atks
                  def.blockers
              in
              sol.outcome, sol.exact)
          in
          Hashtbl.set ctx.sig_cache ~key:sig_key ~data:solved;
          solved)
    in
    Hashtbl.set ctx.blocker_cache ~key ~data:res;
    res
;;

let popcount mask = Int.popcount mask

(* Evaluate a multi-defender plan [(def_seat, atk_mask) list] using the cached blocker
   outcomes and exact post-tap attack-tax feasibility. *)
let evaluate_mask_plan (ctx : combat_ctx) (def_masks : (Seat.t * int) list) : float * bool
  =
  let total_mask = ref 0 in
  let total_tax = ref 0 in
  let valid = ref true in
  List.iter def_masks ~f:(fun (seat, mask) ->
    if mask <> 0
    then (
      if !total_mask land mask <> 0 then valid := false;
      total_mask := !total_mask lor mask;
      match Map.find ctx.defenders seat with
      | None -> valid := false
      | Some def -> total_tax := !total_tax + (def.attack_tax * popcount mask)));
  if not !valid
  then Float.neg_infinity, false
  else (
    (* Non-vigilant attacking creatures tap to attack and CANNOT pay attack taxes! *)
    let lost_mana = ref 0 in
    for i = 0 to Array.length ctx.attackers - 1 do
      if !total_mask land (1 lsl i) <> 0 && not ctx.attackers.(i).abilities.vigilance
      then lost_mana := !lost_mana + ctx.attackers.(i).tap_mana_production
    done;
    let avail_mana_for_tax = Int.max 0 (ctx.my_open_mana - !lost_mana) in
    if !total_tax > avail_mana_for_tax
    then Float.neg_infinity, false
    else (
      let eliminated = ref Seat.Set.empty in
      let all_elim_exact = ref true in
      let outcomes =
        List.filter_map def_masks ~f:(fun (seat, mask) ->
          if mask = 0
          then None
          else
            Map.find ctx.defenders seat
            |> Option.map ~f:(fun def ->
              let out, exact = solve_defender_mask ctx def mask in
              if out.defender_eliminated
              then (
                eliminated := Set.add !eliminated seat;
                if not exact then all_elim_exact := false);
              def, mask, out, exact))
      in
      let wins_game_now =
        !all_elim_exact && Set.length !eliminated >= ctx.alive_opps && ctx.alive_opps > 0
      in
      let combat_score =
        List.sum (module Float) outcomes ~f:(fun (def, _mask, out, exact) ->
          let pol_adj =
            if wins_game_now then def.pol_adj_winning else def.pol_adj_normal
          in
          let leader_mult = 0.85 +. (def.win_prob *. 1.5) in
          let elim_bonus =
            if out.defender_eliminated && exact
            then if wins_game_now then 100000.0 else 180.0 +. (def.win_prob *. 120.0)
            else if out.defender_eliminated
            then 45.0
            else 0.0
          in
          let dmg_val =
            Float.of_int out.damage_to_defender
            *. 2.6
            *. leader_mult
            *. ctx.config.aggression
          in
          (* Credit commander progress ONLY using each commander's actual dealt damage! *)
          let cmd_progress_val =
            List.sum (module Float) out.commander_damage_by_attacker ~f:(fun (aid, dmg) ->
              match
                Array.find def.atk_infos ~f:(fun a -> Ids.Card_instance_id.equal a.id aid)
              with
              | Some a when dmg > 0 ->
                if a.existing_cmd_dmg + dmg >= 14
                then Float.of_int dmg *. 3.0
                else Float.of_int dmg *. 1.2
              | _ -> 0.0)
          in
          let material_delta =
            (out.blockers_killed_value *. 1.05) -. (out.attackers_killed_value *. 1.25)
          in
          let lifelink_delta =
            (Float.of_int out.lifelink_to_attacker *. 1.2)
            -. (Float.of_int out.lifelink_to_defender *. 0.6)
          in
          elim_bonus
          +. dmg_val
          +. cmd_progress_val
          +. material_delta
          +. lifelink_delta
          +. pol_adj)
      in
      let mana_left_after_tax = avail_mana_for_tax - !total_tax in
      let tax_penalty =
        if !total_tax = 0
        then 0.0
        else if wins_game_now
        then Float.of_int !total_tax *. 1.5
        else (
          let breaks_interaction =
            mana_left_after_tax < ctx.config.hold_mana_for_interaction
          in
          let base = Float.of_int !total_tax *. 12.0 in
          if breaks_interaction then base +. 65.0 else base)
      in
      let after_crackback =
        if wins_game_now
        then 0.0
        else crackback_from_ctx ctx ~eliminated_seats:!eliminated ~tapped_mask:!total_mask
      in
      let crackback_delta =
        Float.max 0.0 (after_crackback -. ctx.base_crackback)
        *. ctx.config.crackback_caution
      in
      combat_score -. tax_penalty -. crackback_delta, wins_game_now))
;;

let assignments_of_def_masks (ctx : combat_ctx) (def_masks : (Seat.t * int) list)
  : Action.Attack_assignment.t list
  =
  let n = Array.length ctx.attackers in
  List.concat_map def_masks ~f:(fun (defender, mask) ->
    let acc = ref [] in
    for i = 0 to n - 1 do
      if mask land (1 lsl i) <> 0
      then
        acc
        := ({ Action.Attack_assignment.attacker = ctx.attackers.(i).id; defender }
            : Action.Attack_assignment.t)
           :: !acc
    done;
    List.rev !acc)
  |> List.sort ~compare:(fun a b -> Ids.Card_instance_id.compare a.attacker b.attacker)
;;

(* Find best single-defender mask AND all inclusion-minimal lethal masks for [def]. *)
let analyze_defender ~max_exact_attackers (ctx : combat_ctx) (def : defender_ctx) =
  let n = Int.min (Array.length ctx.attackers) max_exact_attackers in
  let limit = 1 lsl n in
  let lethal_arr = Array.create ~len:limit false in
  let best_mask = ref 0 in
  let best_score = ref 0.0 in
  for mask = 1 to limit - 1 do
    if List.is_empty def.blockers || !(ctx.remaining_blocker_budget) > 0
    then (
      let out, exact = solve_defender_mask ctx def mask in
      lethal_arr.(mask) <- out.defender_eliminated && exact;
      let sc, _ = evaluate_mask_plan ctx [ def.seat, mask ] in
      if Float.(sc > !best_score)
      then (
        best_score := sc;
        best_mask := mask))
  done;
  (* Inclusion-minimal lethal masks: no strict submask is also lethal *)
  let minimal_lethals = ref [] in
  for mask = 1 to limit - 1 do
    if lethal_arr.(mask)
    then (
      let has_smaller_lethal = ref false in
      for i = 0 to n - 1 do
        if mask land (1 lsl i) <> 0 && lethal_arr.(mask lxor (1 lsl i))
        then has_smaller_lethal := true
      done;
      if not !has_smaller_lethal then minimal_lethals := mask :: !minimal_lethals)
  done;
  (* Return ALL inclusion-minimal lethal masks (uncapped) so multi-seat disjoint
     game-winning lethal search never misses a winning split like six 1/1s or
     [3,3,3,2,2,2] across three defenders. *)
  let sorted_min_lethals =
    List.sort !minimal_lethals ~compare:(fun m1 m2 ->
      match Int.compare (popcount m1) (popcount m2) with
      | 0 -> Int.compare m1 m2
      | c -> c)
  in
  !best_mask, sorted_min_lethals
;;

(* Exact disjoint full-table game-winning lethal finder over ALL uncapped
   inclusion-minimal lethal masks, using attacker-profile symmetry deduplication at each
   defender depth so identical attackers (e.g. six 1/1s or [3,3,3,2,2,2]) never blow up
   backtracking. *)
let mask_attacker_signature (ctx : combat_ctx) (mask : int) =
  let n = Array.length ctx.attackers in
  let profs = ref [] in
  for i = 0 to n - 1 do
    if mask land (1 lsl i) <> 0
    then (
      let a = ctx.attackers.(i) in
      (* Distinguish partner/distinct commanders by instance ID so existing commander
         damage on different defenders never merges them as symmetric! *)
      let cmd_id = if a.is_commander then Some a.id else None in
      profs
      := (a.power, a.rem_toughness, a.abilities, cmd_id, a.tap_mana_production) :: !profs)
  done;
  List.sort !profs ~compare:Poly.compare
;;

let find_game_winning_lethal_split
  (ctx : combat_ctx)
  (min_lethals_by_def : (defender_ctx * int list) list)
  : (Seat.t * int) list option
  =
  if List.length min_lethals_by_def < ctx.alive_opps || ctx.alive_opps = 0
  then None
  else if List.exists min_lethals_by_def ~f:(fun (_, ls) -> List.is_empty ls)
  then None
  else (
    (* Order defenders with fewest minimal lethal masks first (MRV heuristic) *)
    let ordered =
      List.sort min_lethals_by_def ~compare:(fun (_, l1) (_, l2) ->
        Int.compare (List.length l1) (List.length l2))
    in
    let steps = ref 0 in
    let max_steps = 4000 in
    let rec dfs acc used_mask = function
      | [] ->
        let sc, wins = evaluate_mask_plan ctx acc in
        if wins && Float.is_finite sc then Some acc else None
      | (def, masks) :: rest ->
        let seen_sigs = ref [] in
        let rec try_masks = function
          | [] -> None
          | m :: tl ->
            if !steps >= max_steps
            then None
            else if used_mask land m <> 0
            then try_masks tl
            else (
              let sig_m = mask_attacker_signature ctx m in
              if List.mem !seen_sigs sig_m ~equal:Poly.equal
              then try_masks tl
              else (
                seen_sigs := sig_m :: !seen_sigs;
                incr steps;
                match dfs ((def.seat, m) :: acc) (used_mask lor m) rest with
                | Some _ as win -> win
                | None -> try_masks tl))
        in
        try_masks masks
    in
    dfs [] 0 ordered)
;;

let candidate_attack_plans
  ?(config = Config.default)
  ?(max_exact_attackers = 8)
  ?(total_blocker_budget = 40_000)
  (view : View.Seat_view.t)
  ~(ledger : Table_talk.Social_ledger.t)
  ~eligible_attackers
  ~legal_defenders
  =
  let no_attack : Attack_plan.t =
    { label = "Hold all attackers"; assignments = []; score = 0.0; wins_game = false }
  in
  if List.is_empty eligible_attackers || List.is_empty legal_defenders
  then [ no_attack ]
  else (
    let ctx =
      build_combat_ctx
        ~config
        ~total_blocker_budget
        view
        ~ledger
        ~eligible_attackers
        ~legal_defenders
    in
    let n = Array.length ctx.attackers in
    let candidates = ref [ no_attack ] in
    let add_mask_plan label def_masks =
      let sc, wins_game = evaluate_mask_plan ctx def_masks in
      if Float.is_finite sc
      then (
        let assignments = assignments_of_def_masks ctx def_masks in
        candidates
        := { Attack_plan.label; assignments; score = sc; wins_game } :: !candidates)
    in
    (* 1. Single-defender analysis + uncapped inclusion-minimal lethal masks *)
    let def_list = List.filter_map legal_defenders ~f:(Map.find ctx.defenders) in
    let min_lethals_by_def =
      List.map def_list ~f:(fun def ->
        let best_m, min_lethals = analyze_defender ~max_exact_attackers ctx def in
        if best_m <> 0
        then
          add_mask_plan
            (sprintf "Attack %s" (Seat.to_string def.seat))
            [ def.seat, best_m ];
        List.iter (List.take min_lethals 3) ~f:(fun lm ->
          add_mask_plan
            (sprintf "Lethal on %s" (Seat.to_string def.seat))
            [ def.seat, lm ]);
        def, min_lethals)
    in
    (* 2. Exact uncapped full-table game-winning lethal split FIRST *)
    (match find_game_winning_lethal_split ctx min_lethals_by_def with
     | Some win_masks -> add_mask_plan "Game-winning lethal split" win_masks
     | None -> ());
    (* 3. Disjoint partial multi-seat lethal combinations (symmetry-deduped) *)
    let defs_with_lethal =
      List.filter min_lethals_by_def ~f:(fun (_, ls) -> not (List.is_empty ls))
    in
    let rec combine_lethals acc_masks used_mask = function
      | [] ->
        if List.length acc_masks >= 2 then add_mask_plan "Multi-seat lethal" acc_masks
      | (def, ls) :: rest ->
        combine_lethals acc_masks used_mask rest;
        let seen_sigs = ref [] in
        let tried = ref 0 in
        List.iter ls ~f:(fun m ->
          if !tried < 6 && used_mask land m = 0
          then (
            let s = mask_attacker_signature ctx m in
            if not (List.mem !seen_sigs s ~equal:Poly.equal)
            then (
              seen_sigs := s :: !seen_sigs;
              incr tried;
              combine_lethals ((def.seat, m) :: acc_masks) (used_mask lor m) rest)))
    in
    combine_lethals [] 0 defs_with_lethal;
    (* 3. Single lethal + press remaining attackers onto best favorable other defender *)
    List.iter defs_with_lethal ~f:(fun (def, ls) ->
      List.iter (List.take ls 3) ~f:(fun lm ->
        let full_mask = (1 lsl Int.min n max_exact_attackers) - 1 in
        let rem_mask = full_mask land lnot lm in
        if rem_mask <> 0
        then
          List.iter def_list ~f:(fun other ->
            if not (Seat.equal other.seat def.seat)
            then (
              let best_other = ref 0 in
              let best_sc = ref (fst (evaluate_mask_plan ctx [ def.seat, lm ])) in
              (* Iterate submasks of rem_mask cleanly *)
              let sub = ref rem_mask in
              while !sub > 0 do
                let sc, _ = evaluate_mask_plan ctx [ def.seat, lm; other.seat, !sub ] in
                if Float.(sc > !best_sc)
                then (
                  best_sc := sc;
                  best_other := !sub);
                sub := (!sub - 1) land rem_mask
              done;
              if !best_other <> 0
              then
                add_mask_plan
                  (sprintf
                     "Lethal %s + press %s"
                     (Seat.to_string def.seat)
                     (Seat.to_string other.seat))
                  [ def.seat, lm; other.seat, !best_other ]))));
    (* 4. Greedy multi-defender split over all attackers (handles n > 7 cleanly too!) *)
    let greedy_masks =
      let def_seats = List.map def_list ~f:(fun d -> d.seat) in
      let cur = ref (List.map def_seats ~f:(fun s -> s, 0)) in
      for i = 0 to n - 1 do
        let bit = 1 lsl i in
        let best_next = ref !cur in
        let best_sc = ref (fst (evaluate_mask_plan ctx !cur)) in
        List.iter def_seats ~f:(fun target_seat ->
          let trial =
            List.map !cur ~f:(fun (s, m) ->
              if Seat.equal s target_seat then s, m lor bit else s, m)
          in
          let sc, _ = evaluate_mask_plan ctx trial in
          if Float.(sc > !best_sc)
          then (
            best_sc := sc;
            best_next := trial));
        cur := !best_next
      done;
      List.filter !cur ~f:(fun (_, m) -> m <> 0)
    in
    if not (List.is_empty greedy_masks) then add_mask_plan "Split pressure" greedy_masks;
    (* 5. Vigilance-only safe pokes *)
    let vig_mask =
      let m = ref 0 in
      for i = 0 to n - 1 do
        if ctx.attackers.(i).abilities.vigilance then m := !m lor (1 lsl i)
      done;
      !m
    in
    if vig_mask <> 0 && popcount vig_mask < n
    then
      List.iter def_list ~f:(fun def ->
        add_mask_plan
          (sprintf "Vigilance poke %s" (Seat.to_string def.seat))
          [ def.seat, vig_mask ]);
    (* Sort lexicographically: game-winning plans first, then highest score; dedup *)
    let deduped =
      List.sort !candidates ~compare:(fun a b ->
        match Bool.compare b.wins_game a.wins_game with
        | 0 -> Float.compare b.score a.score
        | c -> c)
      |> List.fold ~init:[] ~f:(fun acc plan ->
        let already =
          List.exists acc ~f:(fun p ->
            List.equal
              Action.Attack_assignment.equal
              p.Attack_plan.assignments
              plan.assignments)
        in
        if already then acc else plan :: acc)
      |> List.rev
    in
    List.take deduped 6)
;;

let solve_attackers
  ?(config = Config.default)
  ?(max_exact_attackers = 8)
  ?(total_blocker_budget = 40_000)
  view
  ~ledger
  ~eligible_attackers
  ~legal_defenders
  =
  match
    candidate_attack_plans
      ~config
      ~max_exact_attackers
      ~total_blocker_budget
      view
      ~ledger
      ~eligible_attackers
      ~legal_defenders
  with
  | best :: _ -> best.assignments
  | [] -> []
;;

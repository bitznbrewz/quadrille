open! Core
open Quadrille_protocol

module Policy_params = struct
  type t =
    { counterspell_threshold : float
    ; hold_interaction_weight : float
    ; commander_priority_bonus : float
    ; ramp_priority_bonus : float
    ; aggression : float
    ; crackback_caution : float
    ; use_analytical_risk : bool
    }
  [@@deriving sexp, compare, equal]

  let default =
    { counterspell_threshold = 30.0
    ; hold_interaction_weight = 1.0
    ; commander_priority_bonus = 22.0
    ; ramp_priority_bonus = 10.0
    ; aggression = 1.0
    ; crackback_caution = 1.0
    ; use_analytical_risk = true
    }
  ;;
end

let is_combat_phase (phase : Phase.t) =
  match phase with
  | Begin_combat | Declare_attackers | Declare_blockers | Combat_damage | End_combat ->
    true
  | Untap | Upkeep | Draw | Precombat_main | Postcombat_main | End_step | Cleanup -> false
;;

let contains_sub ~sub text = String.is_substring text ~substring:sub

let find_player (view : View.Seat_view.t) seat =
  List.find view.players ~f:(fun p -> Seat.equal p.seat seat)
;;

let my_open_mana (view : View.Seat_view.t) =
  find_player view view.for_seat
  |> Option.value_map ~default:0 ~f:(fun p -> p.open_mana_sources)
;;

let my_life (view : View.Seat_view.t) =
  find_player view view.for_seat |> Option.value_map ~default:40 ~f:(fun p -> p.life)
;;

let is_voluntary_mana_activation card_name =
  String.is_prefix card_name ~prefix:"Activate:"
  && List.exists
       [ "Vivi Ornitier"
       ; "Tap an artifact: Add"
       ; "Choose a player to add"
       ; "Sacrifice: Add "
       ; "Equip {0}"
       ; "Switch power and toughness"
       ; "Remove from combat"
       ; "Ghost Town"
       ; "Tap another artifact or creature"
       ; "Tap a creature: Add"
       ]
       ~f:(fun substring -> String.is_substring card_name ~substring)
;;

let oracle_for_choice (view : View.Seat_view.t) card_id =
  let from_hand =
    List.find_map view.my_hand ~f:(fun c ->
      if Ids.Card_instance_id.equal c.instance_id card_id then Some c.oracle else None)
  in
  match from_hand with
  | Some _ as hit -> hit
  | None ->
    let from_cmd =
      match find_player view view.for_seat with
      | None -> None
      | Some me ->
        List.find_map me.command_zone ~f:(fun c ->
          if Ids.Card_instance_id.equal c.instance_id card_id then Some c.oracle else None)
    in
    (match from_cmd with
     | Some _ as hit -> hit
     | None ->
       List.find_map view.battlefield ~f:(fun p ->
         if Ids.Card_instance_id.equal p.instance_id card_id then Some p.oracle else None))
;;

let reactive_mana_reservation (view : View.Seat_view.t) =
  let reactive_cards =
    List.filter_map view.my_hand ~f:(fun c ->
      let o = c.oracle in
      if not (Card.Oracle_card.is_instant_speed o)
      then None
      else (
        let role = Bot_state_eval.Card_role.classify_oracle o in
        let prio =
          match role with
          | Counterspell -> 3
          | Spot_removal -> 2
          | Direct_burn | Card_draw -> 1
          | Land
          | Mana_ramp
          | Board_wipe
          | Combat_pump
          | Creature_threat
          | Noncreature_engine
          | Utility -> 0
        in
        if prio = 0
        then None
        else Some (prio, Card.Oracle_card.mana_value o, o.mana_cost.colored)))
  in
  match
    List.max_elt reactive_cards ~compare:(fun (p1, mv1, _) (p2, mv2, _) ->
      match Int.compare p1 p2 with
      | 0 -> Int.compare mv2 mv1
      | c -> c)
  with
  | None -> 0, []
  | Some (_, mv, colored) -> mv, colored
;;

(* ========================================================================= *)
(* Polynomial Bipartite Mana Matching (Kuhn's Algorithm) *)
(* Strictly conservative: matches Cr_mana.can_reserve_color semantics so we *)
(* never reserve unpowered Signets/Filter lands, restricted mana, or split a *)
(* single multi-mana rock across spell payment and leave_open reservation. *)
(* ========================================================================= *)

type simple_mana_source =
  { colors : Card.Color.t list
  ; amount : int
  ; reservable_standalone : bool
  }

let is_restricted_or_paid_activation (oracle : Card.Oracle_card.t) =
  let o = String.lowercase oracle.oracle_text in
  contains_sub o ~sub:", {t}:"
  || contains_sub o ~sub:"spend this mana only"
  || contains_sub o ~sub:"sacrifice"
  || contains_sub o ~sub:"pay 1 life"
  || contains_sub o ~sub:"remove a"
;;

let enters_tapped (oracle : Card.Oracle_card.t) =
  let o = String.lowercase oracle.oracle_text in
  contains_sub o ~sub:"enters tapped"
  || contains_sub o ~sub:"enters the battlefield tapped"
;;

let simple_untapped_mana_sources (view : View.Seat_view.t) : simple_mana_source list =
  List.filter_map view.battlefield ~f:(fun p ->
    if (not (Seat.equal p.controller view.for_seat))
       || p.tapped
       || (Card.Oracle_card.is_creature p.oracle
           && p.summoning_sick
           && not (List.mem p.oracle.keywords Haste ~equal:Card.Keyword.equal))
    then None
    else (
      match p.evaluated_mana with
      | Some caps ->
        (* Prefer authoritative Layer 4/6 engine-evaluated mana capabilities so
           conditional lands (Tainted Field without a Swamp, Exotic Orchard, Riverpyre
           Verge, Spire of Industry, Blood Moon) never overestimate available colored
           mana! Keep [colors] restricted to modes producing [max_free_amt] so a permanent
           with both [{C}{C}] and [{W}] is never treated as yielding 2 colored mana
           simultaneously. *)
        let free_modes =
          List.filter_map caps ~f:(function
            | Card.Mana_capability.Choice
                { colors
                ; amount
                ; activation_generic = 0
                ; life_cost = 0
                ; sacrifice_self = false
                ; _
                }
              when amount > 0 -> Some (colors, amount)
            | _ -> None)
        in
        let max_free_amt =
          List.fold free_modes ~init:0 ~f:(fun acc (_, amt) -> Int.max acc amt)
        in
        let free_colors =
          List.fold free_modes ~init:[] ~f:(fun acc (colors, amt) ->
            if amt = max_free_amt
            then
              List.fold colors ~init:acc ~f:(fun cols c ->
                if List.mem cols c ~equal:Card.Color.equal then cols else c :: cols)
            else acc)
        in
        if max_free_amt <= 0
        then None
        else
          Some
            { colors = free_colors
            ; amount = max_free_amt
            ; reservable_standalone = max_free_amt = 1 && not (List.is_empty free_colors)
            }
      | None ->
        if is_restricted_or_paid_activation p.oracle
        then None
        else (
          match p.oracle.effect_spec with
          | Basic_or_dual_land cols ->
            Some
              { colors = cols
              ; amount = 1
              ; reservable_standalone = not (List.is_empty cols)
              }
          | Mana_rock { produces; amount } when amount > 0 ->
            Some
              { colors = produces
              ; amount
              ; reservable_standalone = amount = 1 && not (List.is_empty produces)
              }
          | _ -> None)))
;;

(* Polynomial O(|pips| * |sources|) augmenting-path bipartite matching (Kuhn). Checks
   whether distinct physical sources can cover every colored pip in [pips], with the
   remaining untapped mana capacity covering [total_mana_needed]. *)
let can_match_pips_to_sources
  (sources : simple_mana_source array)
  (pips : (Card.Color.t * bool) array)
  ~total_mana_needed
  =
  let n_src = Array.length sources in
  let total_avail = Array.fold sources ~init:0 ~f:(fun acc s -> acc + s.amount) in
  let n_pips = Array.length pips in
  if total_avail < total_mana_needed || n_src < n_pips
  then false
  else (
    let match_src = Array.create ~len:n_src (-1) in
    let rec dfs pip_idx visited =
      let want_col, need_reservable = pips.(pip_idx) in
      let rec try_src s =
        if s >= n_src
        then false
        else if visited.(s)
        then try_src (s + 1)
        else (
          let src = sources.(s) in
          let ok_color = List.mem src.colors want_col ~equal:Card.Color.equal in
          let ok_res = (not need_reservable) || src.reservable_standalone in
          if ok_color && ok_res
          then (
            visited.(s) <- true;
            if match_src.(s) = -1 || dfs match_src.(s) visited
            then (
              match_src.(s) <- pip_idx;
              true)
            else try_src (s + 1))
          else try_src (s + 1))
      in
      try_src 0
    in
    let all_matched = ref true in
    let i = ref 0 in
    while !i < n_pips && !all_matched do
      let visited = Array.create ~len:n_src false in
      if not (dfs !i visited) then all_matched := false;
      incr i
    done;
    !all_matched)
;;

let colored_pips_of_cr_cost (cost : Quadrille_rules.Cr_types.Cr_mana_cost.t)
  : Card.Color.t list
  =
  cost.colored @ List.map cost.hybrid ~f:fst
;;

(* Resolve the colored mana pips for the ACTUAL selected casting mode/face indicated by
   [card_name] (e.g. "Damn [Overload]" needs {W}{W}, not printed {B}{B}; "[Disguise]"
   needs zero colored pips; "[Turn face up]" needs the disguise turn-up cost; "[Kicked]"
   adds kicker pips; split/adventure/MDFC faces use their alternate face's cost).
   Returns [None] when the actual cost cannot be determined (for example, a projected
   face-down permanent's "Activate: Face-down creature — Turn face up" choice whose
   hidden turn-up colored pips are not exposed in [Seat_view.t]) so callers never attach
   an unsatisfiable [leave_open] constraint. *)
let casting_colored_pips ~(oracle : Card.Oracle_card.t) ~(card_name : string)
  : Card.Color.t list option
  =
  let nl = String.lowercase card_name in
  if contains_sub nl ~sub:"[disguise]"
  then Some []
  else if contains_sub nl ~sub:"turn face up"
  then (
    match Quadrille_rules.Cr_card_dsl.lookup_by_name oracle.name with
    | Some { faces = Disguisable { turn_up_cost; _ }; _ } ->
      Some (colored_pips_of_cr_cost turn_up_cost)
    | _ -> None)
  else if String.is_prefix nl ~prefix:"activate:"
  then None
  else (
    match Quadrille_rules.Cr_card_dsl.lookup_by_name oracle.name with
    | None -> Some oracle.mana_cost.colored
    | Some def ->
      let base_pips =
        if contains_sub nl ~sub:"[overload]"
        then
          List.find_map def.alt_costs ~f:(function
            | Quadrille_rules.Cr_card_dsl.Alt_cost.Overload { cost; _ } ->
              Some (colored_pips_of_cr_cost cost)
            | Flashback _ | Suspend _ | Foretell _ | Warp _ | Disguise _
            | Free_if_commander | Without_paying_mana_cost | For_mana _
            | Bolas_citadel_life -> None)
          |> Option.value ~default:oracle.mana_cost.colored
        else if contains_sub nl ~sub:"[flashback]"
        then
          List.find_map def.alt_costs ~f:(function
            | Quadrille_rules.Cr_card_dsl.Alt_cost.Flashback cost ->
              Some (colored_pips_of_cr_cost cost)
            | Overload _ | Suspend _ | Foretell _ | Warp _ | Disguise _
            | Free_if_commander | Without_paying_mana_cost | For_mana _
            | Bolas_citadel_life -> None)
          |> Option.value ~default:oracle.mana_cost.colored
        else if contains_sub nl ~sub:"[foretold]"
        then
          List.find_map def.alt_costs ~f:(function
            | Quadrille_rules.Cr_card_dsl.Alt_cost.Foretell cost ->
              Some (colored_pips_of_cr_cost cost)
            | Overload _ | Flashback _ | Suspend _ | Warp _ | Disguise _
            | Free_if_commander | Without_paying_mana_cost | For_mana _
            | Bolas_citadel_life -> None)
          |> Option.value ~default:oracle.mana_cost.colored
        else if contains_sub nl ~sub:"[warp]"
        then
          List.find_map def.alt_costs ~f:(function
            | Quadrille_rules.Cr_card_dsl.Alt_cost.Warp cost ->
              Some (colored_pips_of_cr_cost cost)
            | Overload _ | Flashback _ | Suspend _ | Foretell _ | Disguise _
            | Free_if_commander | Without_paying_mana_cost | For_mana _
            | Bolas_citadel_life -> None)
          |> Option.value ~default:oracle.mana_cost.colored
        else (
          match Quadrille_rules.Cr_card_dsl.Face_def.back_spell def.faces with
          | Some sp ->
            let sp_l = String.lowercase sp.name in
            let is_back_face =
              contains_sub nl ~sub:("[" ^ sp_l ^ "]")
              || String.equal nl sp_l
              ||
              match def.faces with
              | Prepare _ -> contains_sub nl ~sub:"[prepared]"
              | Single | Transforming _ | Split _ | Modal_spell _ | Adventure _
              | Modal_land _ | Disguisable _ -> false
            in
            if is_back_face
            then colored_pips_of_cr_cost sp.mana_cost
            else oracle.mana_cost.colored
          | None -> oracle.mana_cost.colored)
      in
      let extra_pips =
        if contains_sub nl ~sub:"[kicked]"
        then
          List.concat_map def.additional_costs ~f:(function
            | Quadrille_rules.Cr_card_dsl.Additional_cost.Kicker cost ->
              colored_pips_of_cr_cost cost
            | Offspring _ | Pay_life_or_discard _ | Discard_card | Pay_x_life
            | Retrace_discard_land | Sacrifice_for_reduction _ -> [])
        else if contains_sub nl ~sub:"[offspring]"
        then
          List.concat_map def.additional_costs ~f:(function
            | Quadrille_rules.Cr_card_dsl.Additional_cost.Offspring cost ->
              colored_pips_of_cr_cost cost
            | Kicker _ | Pay_life_or_discard _ | Discard_card | Pay_x_life
            | Retrace_discard_land | Sacrifice_for_reduction _ -> [])
        else []
      in
      Some (base_pips @ extra_pips))
;;

let can_afford_with_reservation
  (view : View.Seat_view.t)
  ~(spell_oracle : Card.Oracle_card.t)
  ~(card_name : string)
  ~effective_mana_value
  ~(reserve_colors : Card.Color.t list)
  ~reserve_mv
  =
  if List.is_empty reserve_colors
  then false
  else (
    match casting_colored_pips ~oracle:spell_oracle ~card_name with
    | None -> false
    | Some pips_list ->
      let sources = Array.of_list (simple_untapped_mana_sources view) in
      let spell_pips = List.map pips_list ~f:(fun c -> c, false) in
      let res_pips = List.map reserve_colors ~f:(fun c -> c, true) in
      let pips = Array.of_list (spell_pips @ res_pips) in
      let total_needed =
        effective_mana_value + Int.max reserve_mv (List.length reserve_colors)
      in
      (* Each physical source matched to a pip is wholly assigned to either the spell or
         the reservation (never split across both). *)
      can_match_pips_to_sources sources pips ~total_mana_needed:total_needed)
;;

let is_dominated_priority_choice
  (view : View.Seat_view.t)
  (choice : Action.Legal_choice.t)
  : bool
  =
  match choice with
  | Pass | Play_land _ | Special_action _ -> false
  | Cast_spell { card_id; card_name; effective_mana_value; target; _ } ->
    if is_voluntary_mana_activation card_name
    then true
    else (
      let oracle_opt = oracle_for_choice view card_id in
      let role =
        Bot_state_eval.Card_role.classify_cast_choice ~oracle:oracle_opt ~card_name
      in
      let is_self_stack_counter =
        match target with
        | Some (Stack_item sid) ->
          (match
             List.find view.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id sid)
           with
           | Some item when Seat.equal item.controller view.for_seat ->
             let is_copy_spell =
               Option.exists oracle_opt ~f:(fun o ->
                 let txt = String.lowercase o.oracle_text in
                 contains_sub txt ~sub:"copy target"
                 && not (contains_sub txt ~sub:"counter target"))
             in
             not is_copy_spell
           | _ -> false)
        | Some (Permanent _) | Some (Player _) | None -> false
      in
      let is_self_removal =
        match role, target with
        | (Spot_removal | Direct_burn), Some (Permanent pid) ->
          List.exists view.battlefield ~f:(fun p ->
            Ids.Card_instance_id.equal p.instance_id pid
            && Seat.equal p.controller view.for_seat)
        | Direct_burn, Some (Player p) -> Seat.equal p view.for_seat
        | _ -> false
      in
      let is_zero_x_activation =
        let on_battlefield =
          List.exists view.battlefield ~f:(fun p ->
            Ids.Card_instance_id.equal p.instance_id card_id)
        in
        if (not on_battlefield) || effective_mana_value > 0
        then false
        else (
          let open_mana = my_open_mana view in
          let nm = String.lowercase card_name in
          let txt =
            Option.value_map oracle_opt ~default:"" ~f:(fun o ->
              String.lowercase o.oracle_text)
          in
          let needs_xx =
            contains_sub nm ~sub:"draws x"
            || (contains_sub txt ~sub:"{x}{x}" && contains_sub nm ~sub:" x")
          in
          let needs_x =
            contains_sub nm ~sub:" x"
            && (contains_sub txt ~sub:"{x}"
                || contains_sub nm ~sub:"draws x"
                || contains_sub nm ~sub:"mills x")
          in
          (needs_xx && open_mana < 2) || (needs_x && open_mana < 1))
      in
      is_self_stack_counter || is_self_removal || is_zero_x_activation)
;;

(* Precomputed per-decision context hoisted outside [score_single_choice] so scoring 50+
   legal choices on late-game boards does O(1) lookups instead of re-scanning the
   battlefield and recomputing [win_probabilities] per choice. *)
type choice_eval_ctx =
  { bf_by_id : Card.Permanent_view.t Ids.Card_instance_id.Map.t
  ; stack_by_id : View.Stack_entry_view.t Ids.Stack_item_id.Map.t
  ; my_creatures : Card.Permanent_view.t list
  ; opp_creatures : Card.Permanent_view.t list
  ; my_creature_val : float
  ; opp_creature_val : float
  ; win_probs : float Seat.Map.t
  ; pol_wipe : float
  ; alive_opps : int
  }

let build_choice_eval_ctx (view : View.Seat_view.t) ~(ledger : Table_talk.Social_ledger.t)
  : choice_eval_ctx
  =
  let bf_by_id =
    List.fold view.battlefield ~init:Ids.Card_instance_id.Map.empty ~f:(fun acc p ->
      Map.set acc ~key:p.instance_id ~data:p)
  in
  let stack_by_id =
    List.fold view.stack ~init:Ids.Stack_item_id.Map.empty ~f:(fun acc s ->
      Map.set acc ~key:s.stack_id ~data:s)
  in
  let my_creatures, opp_creatures =
    List.fold view.battlefield ~init:([], []) ~f:(fun (mine, opps) p ->
      if not (Card.Oracle_card.is_creature p.oracle)
      then mine, opps
      else if Seat.equal p.controller view.for_seat
      then p :: mine, opps
      else mine, p :: opps)
  in
  let my_creature_val =
    List.sum (module Float) my_creatures ~f:(Bot_state_eval.permanent_threat_value view)
  in
  let opp_creature_val =
    List.sum (module Float) opp_creatures ~f:(Bot_state_eval.permanent_threat_value view)
  in
  let win_probs = Bot_state_eval.win_probabilities view in
  let pol_wipe = Bot_politics.board_wipe_adjustment ledger ~view ~self:view.for_seat in
  let alive_opps =
    List.count view.players ~f:(fun p ->
      (not (Seat.equal p.seat view.for_seat)) && p.alive && p.life > 0)
  in
  { bf_by_id
  ; stack_by_id
  ; my_creatures
  ; opp_creatures
  ; my_creature_val
  ; opp_creature_val
  ; win_probs
  ; pol_wipe
  ; alive_opps
  }
;;

let score_single_choice
  ~(params : Policy_params.t)
  ~(ctx : choice_eval_ctx)
  (view : View.Seat_view.t)
  ~(ledger : Table_talk.Social_ledger.t)
  (choice : Action.Legal_choice.t)
  : float
  =
  match choice with
  | Pass -> 0.0
  | Play_land _ -> 105.0
  | Special_action { action = `Suspend _; _ } -> 52.0
  | Special_action { action = `Foretell; _ } -> 30.0
  | Cast_spell { card_id; card_name; from_command_zone; effective_mana_value; target } ->
    if is_dominated_priority_choice view choice
    then -100.0
    else if contains_sub (String.lowercase card_name) ~sub:"each player draws x"
            && List.length view.my_hand >= 4
    then -15.0
    else (
      let oracle_opt = oracle_for_choice view card_id in
      let role =
        Bot_state_eval.Card_role.classify_cast_choice ~oracle:oracle_opt ~card_name
      in
      let seat_leader_mult s =
        let wp = Map.find ctx.win_probs s |> Option.value ~default:0.25 in
        0.85 +. (wp *. 1.4)
      in
      match role with
      | Counterspell ->
        (match target with
         | Some (Stack_item sid) ->
           (match Map.find ctx.stack_by_id sid with
            | None -> -20.0
            | Some item ->
              if Seat.equal item.controller view.for_seat
              then -80.0
              else (
                let threat = Bot_state_eval.stack_item_threat_value view item in
                let pol =
                  Bot_politics.hostile_action_adjustment
                    ledger
                    ~view
                    ~self:view.for_seat
                    ~target:item.controller
                    ~kind:`Harm_stack
                    ~is_game_winning:Float.(threat >= 100.0)
                in
                let effective = threat +. (pol *. 0.35) in
                if Float.(effective < params.counterspell_threshold)
                then -15.0
                else effective))
         | Some (Permanent _) | Some (Player _) | None -> -20.0)
      | Board_wipe ->
        let net_gain = ctx.opp_creature_val -. (ctx.my_creature_val *. 1.25) in
        let count_advantage =
          List.length ctx.opp_creatures - List.length ctx.my_creatures
        in
        if Float.(net_gain > 12.0) || count_advantage >= 2
        then 72.0 +. Float.min 40.0 (net_gain *. 0.6) +. ctx.pol_wipe
        else -25.0
      | Combat_pump ->
        let attackable_count =
          List.count ctx.my_creatures ~f:(fun p -> (not p.tapped) && not p.summoning_sick)
        in
        if attackable_count >= 2 && Phase.equal view.phase Precombat_main
        then 78.0 +. (Float.of_int attackable_count *. 6.0 *. params.aggression)
        else -15.0
      | Mana_ramp ->
        let early_bonus = if view.turn <= 4 then 38.0 else 16.0 in
        let multi_mana_bonus =
          match oracle_opt with
          | Some { effect_spec = Mana_rock { amount; _ }; _ } when amount >= 2 -> 25.0
          | _ -> 0.0
        in
        let net_mana_efficiency =
          Float.max 0.0 (4.0 -. Float.of_int effective_mana_value) *. 8.0
        in
        40.0
        +. early_bonus
        +. multi_mana_bonus
        +. net_mana_efficiency
        +. params.ramp_priority_bonus
      | Spot_removal | Direct_burn ->
        let is_burn = Bot_state_eval.Card_role.equal role Direct_burn in
        let burn_dmg =
          match oracle_opt with
          | Some { effect_spec = Direct_damage { amount; _ }; _ } -> amount
          | _ -> 3
        in
        (match target with
         | Some (Permanent pid) ->
           (match Map.find ctx.bf_by_id pid with
            | None -> -10.0
            | Some perm ->
              if Seat.equal perm.controller view.for_seat
              then -90.0
              else (
                let rem_t =
                  Int.max
                    0
                    (Card.Permanent_view.effective_toughness perm - perm.damage_marked)
                in
                let ab = Bot_state_eval.Combat_abilities.of_permanent perm in
                let burn_fails_to_kill =
                  is_burn
                  && Card.Oracle_card.is_creature perm.oracle
                  && (ab.indestructible || burn_dmg < rem_t)
                in
                if burn_fails_to_kill
                then -15.0
                else (
                  let threat = Bot_state_eval.permanent_threat_value view perm in
                  let mult = seat_leader_mult perm.controller in
                  let pol =
                    Bot_politics.hostile_action_adjustment
                      ledger
                      ~view
                      ~self:view.for_seat
                      ~target:perm.controller
                      ~kind:`Remove_permanent
                      ~is_game_winning:false
                  in
                  let combat_bonus =
                    if is_combat_phase view.phase
                       && Card.Oracle_card.is_creature perm.oracle
                    then 25.0
                    else 0.0
                  in
                  let raw = (threat *. mult) +. combat_bonus +. pol in
                  if Float.(raw < 12.0) then -8.0 else 15.0 +. raw)))
         | Some (Player opp) ->
           if Seat.equal opp view.for_seat
           then -90.0
           else (
             let opp_life =
               find_player view opp |> Option.value_map ~default:40 ~f:(fun p -> p.life)
             in
             let lethal = opp_life <= burn_dmg in
             let wins_game = lethal && ctx.alive_opps <= 1 in
             let pol =
               Bot_politics.hostile_action_adjustment
                 ledger
                 ~view
                 ~self:view.for_seat
                 ~target:opp
                 ~kind:`Remove_permanent
                 ~is_game_winning:wins_game
             in
             if wins_game
             then 10000.0 +. pol
             else if lethal
             then 240.0 +. pol
             else if opp_life <= 8
             then 55.0 +. pol
             else 14.0 +. pol)
         | Some (Stack_item _) | None -> -10.0)
      | Card_draw ->
        let hand_need =
          let n = List.length view.my_hand in
          if n <= 2 then 28.0 else if n <= 4 then 16.0 else 6.0
        in
        let info_bonus =
          if Phase.is_main view.phase && List.is_empty view.stack then 12.0 else 4.0
        in
        32.0 +. hand_need +. info_bonus +. (Float.of_int effective_mana_value *. 2.5)
      | Creature_threat | Noncreature_engine | Utility | Land ->
        let target_bonus =
          match target with
          | Some (Permanent pid) ->
            (match Map.find ctx.bf_by_id pid with
             | Some perm when not (Seat.equal perm.controller view.for_seat) ->
               let threat = Bot_state_eval.permanent_threat_value view perm in
               let pol =
                 Bot_politics.hostile_action_adjustment
                   ledger
                   ~view
                   ~self:view.for_seat
                   ~target:perm.controller
                   ~kind:`Remove_permanent
                   ~is_game_winning:false
               in
               (threat *. seat_leader_mult perm.controller) +. pol
             | Some _ -> -25.0
             | None -> 0.0)
          | Some (Player opp) ->
            if Seat.equal opp view.for_seat
            then 0.0
            else (
              let pol =
                Bot_politics.hostile_action_adjustment
                  ledger
                  ~view
                  ~self:view.for_seat
                  ~target:opp
                  ~kind:`Remove_permanent
                  ~is_game_winning:false
              in
              let opp_life =
                find_player view opp |> Option.value_map ~default:40 ~f:(fun p -> p.life)
              in
              (if opp_life <= 8 then 55.0 else 15.0) +. pol)
          | Some (Stack_item sid) ->
            (match Map.find ctx.stack_by_id sid with
             | Some item when not (Seat.equal item.controller view.for_seat) ->
               Bot_state_eval.stack_item_threat_value view item
             | _ -> -20.0)
          | None -> 0.0
        in
        let cmd_bonus =
          if from_command_zone then params.commander_priority_bonus else 0.0
        in
        let permanent_quality =
          match oracle_opt with
          | Some o when Card.Oracle_card.is_creature o ->
            let p = Int.max 0 (Option.value o.power ~default:0) in
            let t = Int.max 0 (Option.value o.toughness ~default:0) in
            let haste_bonus =
              if List.mem o.keywords Haste ~equal:Card.Keyword.equal
                 && Phase.equal view.phase Precombat_main
              then 14.0
              else 0.0
            in
            (Float.of_int (p + t) *. 2.2) +. haste_bonus
          | Some _ -> 10.0
          | None -> 0.0
        in
        let mv_val = Float.of_int effective_mana_value *. 4.5 in
        20.0 +. mv_val +. cmd_bonus +. permanent_quality +. target_bonus)
;;

(* DAG execution priority within a feasible main-phase spell subset: Lower rank executes
   FIRST: 0 = Play_land, 1 = Card_draw, 2 = Untapped Mana_ramp, 3 = Combat_pump/Haste, 4 =
   Other *)
let execution_order_rank (view : View.Seat_view.t) (choice : Action.Legal_choice.t) =
  match choice with
  | Play_land _ -> 0
  | Cast_spell { card_id; _ } ->
    (match oracle_for_choice view card_id with
     | None -> 4
     | Some o ->
       (match Bot_state_eval.Card_role.classify_oracle o with
        | Card_draw -> 1
        | Mana_ramp -> if enters_tapped o then 4 else 2
        | Combat_pump -> if Phase.equal view.phase Precombat_main then 3 else 5
        | Creature_threat ->
          if List.mem o.keywords Haste ~equal:Card.Keyword.equal
             && Phase.equal view.phase Precombat_main
          then 3
          else 4
        | Land
        | Board_wipe
        | Spot_removal
        | Counterspell
        | Direct_burn
        | Noncreature_engine
        | Utility -> 4))
  | Special_action _ -> 4
  | Pass -> 9
;;

type plan_item =
  { choice_idx : int
  ; choice : Action.Legal_choice.t
  ; mv : int
  ; colored_pips : Card.Color.t list
  ; immediate_ramp : (Card.Color.t list * int) option
  ; score : float
  ; rank : int
  }

(* Exact step-by-step prefix mana feasibility: consumes physical mana sources at EACH
   spell step before adding any newly cast untapped ramp rock for LATER steps, so later
   rocks can NEVER retroactively satisfy earlier colored pips. *)
let source_profile (s : simple_mana_source) = s.colors, s.amount
let equal_source_profile = [%equal: Card.Color.t list * int]

(* Given available [sources], enumerate distinct remaining source lists after paying
   [(mv, colored_pips)] using a minimal subset of [sources]. *)
let remaining_sources_after_payment
  (sources : simple_mana_source list)
  ~mv
  ~(colored_pips : Card.Color.t list)
  : simple_mana_source list list
  =
  let indexed = List.mapi sources ~f:(fun i s -> i, s) in
  let results = ref [] in
  let max_results = 8 in
  let seen_rem = ref [] in
  let add_remaining used_ids =
    let rem =
      List.filter_map indexed ~f:(fun (i, s) ->
        if Set.mem used_ids i then None else Some s)
    in
    let sig_rem = List.map rem ~f:source_profile |> List.sort ~compare:Poly.compare in
    if not (List.mem !seen_rem sig_rem ~equal:[%equal: (Card.Color.t list * int) list])
    then (
      seen_rem := sig_rem :: !seen_rem;
      results := rem :: !results)
  in
  (* Step A: assign each colored pip to a distinct matching source, then Step B: cover any
     remaining generic mana with additional sources. *)
  let rec assign_generic ~need ~used_ids ~rem_indexed =
    if List.length !results >= max_results
    then ()
    else if need <= 0
    then add_remaining used_ids
    else (
      let rec loop seen_profs = function
        | [] -> ()
        | (i, s) :: tl ->
          if List.length !results >= max_results
          then ()
          else if Set.mem used_ids i
          then loop seen_profs tl
          else (
            let prof = source_profile s in
            if List.mem seen_profs prof ~equal:equal_source_profile
            then loop seen_profs tl
            else (
              assign_generic
                ~need:(need - s.amount)
                ~used_ids:(Set.add used_ids i)
                ~rem_indexed:tl;
              loop (prof :: seen_profs) tl))
      in
      loop [] rem_indexed)
  in
  let rec assign_pips ~used_ids ~mana_covered = function
    | [] -> assign_generic ~need:(mv - mana_covered) ~used_ids ~rem_indexed:indexed
    | col :: rest_pips ->
      if List.length !results >= max_results
      then ()
      else (
        let seen_profs = ref [] in
        List.iter indexed ~f:(fun (i, s) ->
          if List.length !results < max_results
             && (not (Set.mem used_ids i))
             && List.mem s.colors col ~equal:Card.Color.equal
          then (
            let prof = source_profile s in
            if not (List.mem !seen_profs prof ~equal:equal_source_profile)
            then (
              seen_profs := prof :: !seen_profs;
              assign_pips
                ~used_ids:(Set.add used_ids i)
                ~mana_covered:(mana_covered + s.amount)
                rest_pips))))
  in
  assign_pips ~used_ids:Int.Set.empty ~mana_covered:0 colored_pips;
  List.rev !results
;;

let is_sequence_feasible
  ~(initial_sources : simple_mana_source list)
  ~(fallback_open_mana : int)
  (seq : plan_item list)
  =
  let has_explicit_sources = not (List.is_empty initial_sources) in
  if not has_explicit_sources
  then (
    let rec loop avail = function
      | [] -> true
      | item :: rest ->
        if item.mv > avail
        then false
        else (
          let added = Option.value_map item.immediate_ramp ~default:0 ~f:snd in
          loop (avail - item.mv + added) rest)
    in
    loop fallback_open_mana seq)
  else (
    let rec dfs sources = function
      | [] -> true
      | item :: rest ->
        let next_states =
          remaining_sources_after_payment
            sources
            ~mv:item.mv
            ~colored_pips:item.colored_pips
        in
        List.exists next_states ~f:(fun rem ->
          let after_ramp =
            match item.immediate_ramp with
            | None -> rem
            | Some (cols, amt) ->
              { colors = cols; amount = amt; reservable_standalone = false } :: rem
          in
          dfs after_ramp rest)
    in
    dfs initial_sources seq)
;;

(* Find the highest-value feasible ordered main-phase spell sequence and return its FIRST
   executable choice index (plus total sequence score). Directly determines the first
   action when a multi-spell plan strictly beats any single spell! *)
let best_main_phase_plan_first_action
  (view : View.Seat_view.t)
  ~(scored_choices : (int * Action.Legal_choice.t * float) list)
  : (int * Action.Legal_choice.t * float) option
  =
  if not
       (Seat.equal view.active_seat view.for_seat
        && Phase.is_main view.phase
        && List.is_empty view.stack)
  then None
  else (
    (* Defer multi-spell sequence planning while a land play remains so single-action
       scoring decides between playing a land and casting a higher-priority spell (e.g.
       turn-1/2 Sol Ring). *)
    let has_land =
      List.exists scored_choices ~f:(fun (_, c, s) ->
        match c with
        | Play_land _ -> Float.(s > 0.0)
        | _ -> false)
    in
    if has_land
    then None
    else (
      let open_mana = my_open_mana view in
      let initial_sources = simple_untapped_mana_sources view in
      (* Pick best-scoring option per distinct card_id *)
      let by_card =
        List.fold
          scored_choices
          ~init:Ids.Card_instance_id.Map.empty
          ~f:(fun acc (idx, choice, sc) ->
            match choice with
            | Cast_spell { card_id; card_name; effective_mana_value; _ }
              when Float.(sc > 0.0) && effective_mana_value <= open_mana + 2 ->
              let oracle_opt = oracle_for_choice view card_id in
              let colored_pips =
                Option.bind oracle_opt ~f:(fun o ->
                  casting_colored_pips ~oracle:o ~card_name)
                |> Option.value ~default:[]
              in
              let immediate_ramp =
                match oracle_opt with
                | Some ({ effect_spec = Mana_rock { produces; amount }; _ } as o)
                  when amount > 0
                       && (not (enters_tapped o))
                       && not (is_restricted_or_paid_activation o) ->
                  Some (produces, amount)
                | _ -> None
              in
              let item =
                { choice_idx = idx
                ; choice
                ; mv = effective_mana_value
                ; colored_pips
                ; immediate_ramp
                ; score = sc
                ; rank = execution_order_rank view choice
                }
              in
              Map.update acc card_id ~f:(function
                | None -> item
                | Some prev -> if Float.(sc > prev.score) then item else prev)
            | _ -> acc)
        |> Map.data
        |> List.sort ~compare:(fun a b -> Float.compare b.score a.score)
        |> fun l -> List.take l 6
      in
      let n = List.length by_card in
      if n <= 1
      then None
      else (
        let items = Array.of_list by_card in
        let best_total = ref Float.neg_infinity in
        let best_seq = ref [] in
        let limit = 1 lsl n in
        for mask = 1 to limit - 1 do
          let subset = ref [] in
          let total_sc = ref 0.0 in
          let total_mv = ref 0 in
          for i = 0 to n - 1 do
            if mask land (1 lsl i) <> 0
            then (
              subset := items.(i) :: !subset;
              total_sc := !total_sc +. items.(i).score;
              total_mv := !total_mv + items.(i).mv)
          done;
          let cand_total =
            !total_sc +. (Float.of_int (Int.min !total_mv open_mana) *. 1.5)
          in
          if !total_mv <= open_mana + 4 && Float.(cand_total > !best_total)
          then (
            (* Order subset by DAG dependency rank, tie-breaking by score desc *)
            let ordered =
              List.sort !subset ~compare:(fun a b ->
                match Int.compare a.rank b.rank with
                | 0 ->
                  (match Float.compare b.score a.score with
                   | 0 -> Int.compare a.choice_idx b.choice_idx
                   | c -> c)
                | c -> c)
            in
            if is_sequence_feasible ~initial_sources ~fallback_open_mana:open_mana ordered
            then (
              best_total := cand_total;
              best_seq := ordered))
        done;
        match !best_seq with
        | first :: _ :: _ -> Some (first.choice_idx, first.choice, !best_total)
        | _ -> None)))
;;

let choose_priority_action
  ?(params = Policy_params.default)
  (view : View.Seat_view.t)
  ~(ledger : Table_talk.Social_ledger.t)
  ~(choices : Action.Legal_choice.t list)
  : Action.t
  =
  let open_mana = my_open_mana view in
  let reserve_mv, reserve_colors = reactive_mana_reservation view in
  let should_consider_reservation =
    reserve_mv > 0
    && open_mana >= reserve_mv
    && Float.(params.hold_interaction_weight > 0.0)
    && Seat.equal view.active_seat view.for_seat
    && List.is_empty view.stack
  in
  let table_belief_opt =
    if params.use_analytical_risk then Some (Bot_belief.infer view) else None
  in
  let eval_ctx = build_choice_eval_ctx view ~ledger in
  let scored =
    List.mapi choices ~f:(fun i choice ->
      let base = score_single_choice ~params ~ctx:eval_ctx view ~ledger choice in
      let belief_adj =
        match table_belief_opt with
        | None -> 0.0
        | Some belief -> Bot_belief.play_around_adjustment belief view ~choices choice
      in
      let reserve_penalty =
        if not should_consider_reservation
        then 0.0
        else (
          match choice with
          | Cast_spell { card_id; card_name; effective_mana_value; _ } ->
            let is_reactive_itself =
              match
                Bot_state_eval.Card_role.classify_cast_choice
                  ~oracle:(oracle_for_choice view card_id)
                  ~card_name
              with
              | Counterspell | Spot_removal -> true
              | _ -> false
            in
            if is_reactive_itself || open_mana - effective_mana_value >= reserve_mv
            then 0.0
            else 18.0 *. params.hold_interaction_weight
          | Play_land _ | Special_action _ | Pass -> 0.0)
      in
      i, choice, base +. belief_adj -. reserve_penalty)
  in
  (* Strict [>] comparison pins first-in-menu order as a stable tie-breaker among
     equal-score choices (notably equal-score land drops). *)
  let best_single_idx, best_single_choice, best_single_score =
    List.fold
      scored
      ~init:(0, Action.Legal_choice.Pass, 0.0)
      ~f:(fun acc ((_, _, s) as cur) ->
        let _, _, acc_s = acc in
        if Float.(s > acc_s) then cur else acc)
  in
  (* If a feasible multi-spell main-phase plan beats the best single choice, execute its
     DAG-ordered first step directly! *)
  let best_idx, best_choice, best_score =
    match best_main_phase_plan_first_action view ~scored_choices:scored with
    | Some (plan_idx, plan_choice, plan_total)
      when Float.(plan_total > best_single_score +. 2.0) ->
      plan_idx, plan_choice, plan_total
    | _ -> best_single_idx, best_single_choice, best_single_score
  in
  match best_choice with
  | Pass when Float.(best_score <= 0.0) ->
    let has_instant_in_hand =
      List.exists view.my_hand ~f:(fun c -> Card.Oracle_card.is_instant_speed c.oracle)
    in
    let standing_yield =
      if (not (Seat.equal view.active_seat view.for_seat)) && not has_instant_in_hand
      then Some Action.Standing_yield.Until_my_turn
      else if not (Seat.equal view.active_seat view.for_seat)
      then Some Action.Standing_yield.Wake_on_high_leverage
      else None
    in
    Action.Pass { standing_yield }
  | _ ->
    let mana_constraint =
      if should_consider_reservation && not (List.is_empty reserve_colors)
      then (
        match best_choice with
        | Cast_spell { card_id; card_name; effective_mana_value; _ } ->
          (match oracle_for_choice view card_id with
           | Some o ->
             let is_reactive =
               match
                 Bot_state_eval.Card_role.classify_cast_choice ~oracle:(Some o) ~card_name
               with
               | Counterspell | Spot_removal -> true
               | _ -> false
             in
             if (not is_reactive)
                && can_afford_with_reservation
                     view
                     ~spell_oracle:o
                     ~card_name
                     ~effective_mana_value
                     ~reserve_colors
                     ~reserve_mv
             then
               Some
                 ({ Action.Mana_constraint.leave_open = reserve_colors }
                  : Action.Mana_constraint.t)
             else None
           | None -> None)
        | Play_land _ | Special_action _ | Pass -> None)
      else None
    in
    Action.Choose_legal_index { index = best_idx; mana_constraint }
;;

(* ========================================================================= *)
(* Structured Choose_options Evaluator *)
(* ========================================================================= *)

let parse_mana_cost_mv (text : string) : int option =
  let len = String.length text in
  let total = ref 0 in
  let found = ref false in
  let i = ref 0 in
  while !i < len do
    if Char.equal text.[!i] '{'
    then (
      match String.index_from text (!i + 1) '}' with
      | None -> i := len
      | Some close ->
        let sym = String.sub text ~pos:(!i + 1) ~len:(close - !i - 1) |> String.strip in
        (match Int.of_string_opt sym with
         | Some n ->
           total := !total + n;
           found := true
         | None ->
           if List.mem
                [ "W"; "U"; "B"; "R"; "G"; "C"; "S" ]
                (String.uppercase sym)
                ~equal:String.equal
           then (
             total := !total + 1;
             found := true));
        i := close + 1)
    else incr i
  done;
  if !found then Some !total else None
;;

(* Parse "Pay <N> life" explicitly, returning [Some n] only for life payments. *)
let parse_life_payment (text : string) : int option =
  let lower = String.lowercase (String.strip text) in
  match String.chop_prefix lower ~prefix:"pay " with
  | None -> None
  | Some rest ->
    (match String.lsplit2 (String.strip rest) ~on:' ' with
     | Some (num_str, tail) when String.is_prefix (String.strip tail) ~prefix:"life" ->
       Int.of_string_opt (String.strip num_str)
     | _ -> None)
;;

let strip_instance_suffix (label : string) =
  match String.substr_index label ~pattern:" (#" with
  | Some idx -> String.strip (String.prefix label idx)
  | None -> String.strip label
;;

let looks_like_land_label (label : string) =
  let name = String.lowercase (strip_instance_suffix label) in
  List.mem
    [ "plains"
    ; "island"
    ; "swamp"
    ; "mountain"
    ; "forest"
    ; "wastes"
    ; "command tower"
    ; "exotic orchard"
    ; "evolving wilds"
    ; "terramorphic expanse"
    ]
    name
    ~equal:String.equal
  || contains_sub name ~sub:" land"
  || contains_sub name ~sub:"gate"
  || contains_sub name ~sub:"temple of "
  || contains_sub name ~sub:"guildgate"
  || contains_sub name ~sub:"fountain"
  || contains_sub name ~sub:"tomb"
  || contains_sub name ~sub:"crypt"
  || contains_sub name ~sub:"sanctum"
  || contains_sub name ~sub:"triome"
;;

let hand_card_matching_option (view : View.Seat_view.t) (opt : string) =
  let opt_l = String.lowercase (strip_instance_suffix opt) in
  List.find view.my_hand ~f:(fun c ->
    let cname = String.lowercase c.oracle.name in
    String.equal opt_l cname || contains_sub opt_l ~sub:cname)
;;

let my_perm_matching_option (view : View.Seat_view.t) (opt : string) =
  let opt_l = String.lowercase (strip_instance_suffix opt) in
  List.find view.battlefield ~f:(fun p ->
    Seat.equal p.controller view.for_seat
    &&
    let pname = String.lowercase p.oracle.name in
    String.equal opt_l pname || contains_sub opt_l ~sub:pname)
;;

let score_card_keep_value (view : View.Seat_view.t) (o : Card.Oracle_card.t) =
  let open_mana = my_open_mana view in
  let land_count_in_hand =
    List.count view.my_hand ~f:(fun c -> Card.Oracle_card.is_land c.oracle)
  in
  let mv = Card.Oracle_card.mana_value o in
  if Card.Oracle_card.is_land o
  then
    if open_mana <= 3 && land_count_in_hand <= 2
    then 75.0
    else if open_mana <= 5
    then 40.0
    else 10.0
  else (
    let role_val =
      match Bot_state_eval.Card_role.classify_oracle o with
      | Mana_ramp -> if open_mana <= 4 then 80.0 else 25.0
      | Counterspell | Spot_removal -> 65.0
      | Board_wipe -> 68.0
      | Card_draw -> 62.0
      | Combat_pump -> 52.0
      | Creature_threat | Noncreature_engine ->
        45.0 +. (Float.of_int (Int.min mv 6) *. 4.0)
      | Direct_burn -> 48.0
      | Utility -> 30.0
      | Land -> 20.0
    in
    let curve_penalty = Float.of_int (Int.max 0 (mv - open_mana - 2)) *. 12.0 in
    role_val -. curve_penalty)
;;

let dawns_truce_needs_indestructible (view : View.Seat_view.t) : bool =
  let my_vulnerable =
    List.filter view.battlefield ~f:(fun p ->
      Seat.equal p.controller view.for_seat
      && not (Bot_state_eval.Combat_abilities.of_permanent p).indestructible)
  in
  if List.is_empty my_vulnerable
  then false
  else (
    let rec perm_matches_filter
      ~spell_controller
      (p : Card.Permanent_view.t)
      (f : Quadrille_rules.Cr_types.Object_filter.t)
      : bool
      =
      match f with
      | Any | Permanent -> true
      | Has_type typ -> List.mem p.oracle.types typ ~equal:Card.Card_type.equal
      | Legendary -> p.oracle.is_legendary
      | Token -> p.is_token
      | Tapped -> p.tapped
      | Planeswalker ->
        Option.exists
          (Quadrille_rules.Cr_card_dsl.lookup_by_name p.oracle.name)
          ~f:(fun d -> d.is_planeswalker)
      | Colorless -> List.is_empty p.oracle.color_identity
      | Has_color c -> List.mem p.oracle.color_identity c ~equal:Card.Color.equal
      | Controlled_by You -> Seat.equal spell_controller view.for_seat
      | Controlled_by Opponent -> not (Seat.equal spell_controller view.for_seat)
      | Controlled_by (Seat s) -> Seat.equal s view.for_seat
      | Controlled_by Active_player -> Seat.equal view.active_seat view.for_seat
      | Controlled_by (Any | Owner | Affected_player | Dealt_damage_this_turn) -> true
      | Owned_by You -> Seat.equal p.owner spell_controller
      | Owned_by Opponent -> not (Seat.equal p.owner spell_controller)
      | Owned_by (Seat s) -> Seat.equal p.owner s
      | Owned_by (Any | Owner | Active_player | Affected_player | Dealt_damage_this_turn) ->
        true
      | Named n -> String.equal p.oracle.name n
      | Power (cmp, Const n) ->
        let pw = Card.Permanent_view.effective_power p in
        (match cmp with
         | Eq -> pw = n
         | Ne -> pw <> n
         | Lt -> pw < n
         | Le -> pw <= n
         | Gt -> pw > n
         | Ge -> pw >= n)
      | Toughness (cmp, Const n) ->
        let tg = Card.Permanent_view.effective_toughness p in
        (match cmp with
         | Eq -> tg = n
         | Ne -> tg <> n
         | Lt -> tg < n
         | Le -> tg <= n
         | Gt -> tg > n
         | Ge -> tg >= n)
      | Mana_value (cmp, Const n) ->
        let mv = Card.Oracle_card.mana_value p.oracle in
        (match cmp with
         | Eq -> mv = n
         | Ne -> mv <> n
         | Lt -> mv < n
         | Le -> mv <= n
         | Gt -> mv > n
         | Ge -> mv >= n)
      | And fs -> List.for_all fs ~f:(perm_matches_filter ~spell_controller p)
      | Or fs -> List.exists fs ~f:(perm_matches_filter ~spell_controller p)
      | Not inner -> not (perm_matches_filter ~spell_controller p inner)
      | Specific id -> Ids.Card_instance_id.equal p.instance_id id
      | Resolved_group grp -> Map.mem grp p.instance_id
      | Self | Attached_to_source | Paired_with_source | In_zone _ | Has_subtype _
      | Has_basic_land_type _ | Monocolored | Basic | Historic | Attacking
      | Attacked_this_turn | Prepared | Damaged_by_source_this_turn
      | Phased_by_source | Dealt_damage_this_turn | Suspected | Has_counter _
      | Has_keyword _ | Power _ | Toughness _ | Mana_value _ -> true
    in
    let filter_hits_my_board ~spell_controller filter =
      List.exists my_vulnerable ~f:(fun p ->
        perm_matches_filter ~spell_controller p filter)
    in
    let damage_hits_my_board ~spell_controller filter amount =
      List.exists my_vulnerable ~f:(fun p ->
        Card.Oracle_card.is_creature p.oracle
        && perm_matches_filter ~spell_controller p filter
        &&
        match (amount : Quadrille_rules.Cr_types.Object_filter.quantity) with
        | Const dmg ->
          dmg >= Int.max 1 (Card.Permanent_view.effective_toughness p - p.damage_marked)
        | X | Trigger_amount | Count_objects _ | Count_colors _
        | Count_basic_land_types _ | Count_distinct_names _ | Count_graveyard _
        | Commander_casts | Creatures_died_this_turn | Smallest_hand_size
        | Controller_life | Controller_hand_size | Source_level | Visits_this_turn
        | Controller_library_size | Controller_graveyard_size | Source_counters _
        | Opponent_noncombat_damage_this_turn | Half_rounded_up _ | Scale _ | Add _
        | Max _ | Sum_power _ | Greatest_power _ | Least_toughness _
        | Total_mana_value _ | Devotion _ | Source_counter_total
        | Spells_cast_this_turn | Instants_sorceries_cast_this_turn
        | Life_gained_this_turn | Life_lost_this_turn _ | Cards_drawn_this_turn _
        | Experience_counters | Rad_counters | Recipient_hand_size
        | Recipient_life_lost_this_turn | Half_recipient_life_rounded_up
        | Target_hand_size _ | Previous_max_count | Previous_count
        | Previous_matching _ | Previous_power | Previous_mana_value
        | Attacking_creature_count -> true)
    in
    let rec core_saved_by_indestructible
      ~spell_controller
      ~announcements
      (ce : Quadrille_rules.Cr_card_dsl.Core_effect.t)
      =
      match ce with
      | Move_matching { from_zone = `Battlefield; destination = Destroy _; filter } ->
        filter_hits_my_board ~spell_controller filter
      | Deal_damage_each { objects = Some filter; amount; _ } ->
        damage_hits_my_board ~spell_controller filter amount
      | Sequence xs ->
        List.exists xs ~f:(core_saved_by_indestructible ~spell_controller ~announcements)
      | May e -> core_saved_by_indestructible ~spell_controller ~announcements e
      | Up_to_one_target { chosen; declined; _ } ->
        core_saved_by_indestructible ~spell_controller ~announcements chosen
        || core_saved_by_indestructible ~spell_controller ~announcements declined
      | If { then_; else_; _ } ->
        core_saved_by_indestructible ~spell_controller ~announcements then_
        || core_saved_by_indestructible ~spell_controller ~announcements else_
      | Modal { modes; _ } ->
        let chosen_modes =
          if List.is_empty announcements
          then modes
          else (
            let matching =
              List.filter modes ~f:(fun (lbl, _) ->
                List.exists announcements ~f:(fun ann ->
                  contains_sub (String.lowercase ann) ~sub:(String.lowercase lbl)))
            in
            if List.is_empty matching then modes else matching)
        in
        List.exists chosen_modes ~f:(fun (_, e) ->
          core_saved_by_indestructible ~spell_controller ~announcements e)
      | Choose_in_turn { choices; _ } ->
        List.exists choices ~f:(fun (_, e) ->
          core_saved_by_indestructible ~spell_controller ~announcements e)
      | Nop | Require_target _ | Draw _ | Discard _ | Mill _ | Gain_life _ | Lose_life _
      | Deal_damage _ | Deal_damage_each { objects = None; _ } | Move_object _
      | Move_matching _ | Choose_cards _ | Sacrifice_choice _ | Counter_spell _
      | Create_token _ | Create_copy _ | Search_library _ | Exile_impulse _
      | Grant_play_permission _ | Schedule_delayed_trigger _ | Counters _ | Set_status _
      | Apply_continuous _ | Change_control _ | Attach_self _ | Add_mana _
      | Copy_spell _ | Prevent _ | Reflexive_sacrifice _ | Extra _
      | Grant_next_cast_keyword _ | Win_game _ | Randomize _ | Player_rule _ | Look_at _
      | Cast_now _ | Redirect _ | Transform _ | Pair _ -> false
    in
    let effect_saved_by_indestructible
      ~spell_controller
      ~announcements
      (eff : Quadrille_rules.Cr_card_dsl.Effect.t)
      =
      match eff with
      | Core ce -> core_saved_by_indestructible ~spell_controller ~announcements ce
      | Special Starfall_invocation ->
        List.exists my_vulnerable ~f:(fun p -> Card.Oracle_card.is_creature p.oracle)
      | Special
          ( Approach_of_the_second_sun
          | Gifts_ungiven
          | Chaos_warp
          | Tunnel_of_love
          | Reins_of_power
          | Promise_of_loyalty
          | Teferis_protection
          | Minds_aglow
          | Grasp_of_fate_etb
          | Falcon_give
          | Deathmark
          | Oath_land
          | Expressive_iteration
          | Kwain_activate
          | Nahiri_soldier
          | Sorin_steal
          | Clever_concealment
          | Dawns_truce
          | Torrential_gearhulk_etb
          | Tezzeret_ultimate
          | Nelly_borca_attack ) -> false
    in
    let underneath =
      match view.stack with
      | top :: rest when String.equal top.card_name "Dawn's Truce" -> rest
      | items -> items
    in
    List.exists underneath ~f:(fun (item : View.Stack_entry_view.t) ->
      let spell_controller = item.controller in
      let announcements = item.announcements in
      let overloaded =
        contains_sub
          (String.lowercase (View.Stack_entry_view.label item))
          ~sub:"overload"
      in
      match Quadrille_rules.Cr_card_dsl.lookup_by_name item.card_name with
      | Some def ->
        if overloaded
        then
          List.exists def.alt_costs ~f:(function
            | Quadrille_rules.Cr_card_dsl.Alt_cost.Overload { body; _ } ->
              effect_saved_by_indestructible
                ~spell_controller
                ~announcements
                (Quadrille_rules.Cr_card_dsl.Untargeted_effect.body body)
            | Flashback _ | Suspend _ | Foretell _ | Warp _ | Disguise _
            | Free_if_commander | Without_paying_mana_cost | For_mana _
            | Bolas_citadel_life -> false)
        else (
          match def.spell with
          | Resolve eff ->
            effect_saved_by_indestructible ~spell_controller ~announcements eff
          | Permanent_aura _ -> false)
      | None ->
        let txt = String.lowercase item.oracle_text in
        contains_sub txt ~sub:"destroy all"))
;;

let parse_seat_from_option (ol : string) : Seat.t option =
  List.find Seat.all ~f:(fun s ->
    let s_str = String.lowercase (Seat.to_string s) in
    let idx = Seat.to_int s in
    contains_sub ol ~sub:s_str
    || contains_sub ol ~sub:(sprintf "seat %d" idx)
    || contains_sub ol ~sub:(sprintf "player %d" (idx + 1)))
;;

let entering_land_source_from_header (header : string) : simple_mana_source =
  let candidate_name =
    match String.substr_index header ~pattern:"—" with
    | Some idx -> String.strip (String.prefix header idx)
    | None -> String.strip header
  in
  let colors_of_def (def : Quadrille_rules.Cr_card_dsl.Card_def.t) =
    let from_subtypes =
      List.filter_map def.subtypes ~f:(function
        | Quadrille_rules.Cr_types.Subtype.Basic blt ->
          Some (Quadrille_rules.Cr_types.Basic_land_type.color blt)
        | _ -> None)
    in
    let from_abilities =
      List.concat_map def.mana_abilities ~f:(function
        | Quadrille_rules.Cr_card_dsl.Mana_ability_spec.Simple_colors cs -> cs
        | Pain cs | Horizon cs | Produce_colors { colors = cs; _ } | Tainted { colors = cs; _ }
        | Colored_amount { colors = cs; _ } -> cs
        | Signet (a, b) | Fixed_pair (a, b) | Filter (a, b) -> [ a; b ]
        | Verge { always; conditional; _ } -> [ always; conditional ]
        | Any_color | Chosen_color | Command_tower | Commander_color_scry _ | Exotic_orchard
        | Forbidden_orchard | River_of_tears | Spire_of_industry | Treasure_sac
        | Colors_among _ | Vivi_power_mana -> Card.Color.all
        | Counted (Color c, _) | Restricted (Color c, _) -> [ c ]
        | Colorless _ | Counted (Colorless, _) | Restricted (Colorless, _) -> [])
    in
    List.dedup_and_sort (from_subtypes @ from_abilities) ~compare:Card.Color.compare
  in
  match Quadrille_rules.Cr_card_dsl.lookup_by_name candidate_name with
  | Some def ->
    let colors = colors_of_def def in
    { colors; amount = 1; reservable_standalone = not (List.is_empty colors) }
  | None ->
    (match Quadrille_rules.Cr_card_dsl.lookup_modal_land_face candidate_name with
     | Some lf ->
       let from_types =
         List.map lf.land_types ~f:Quadrille_rules.Cr_types.Basic_land_type.color
       in
       let colors =
         List.dedup_and_sort (lf.colors @ from_types) ~compare:Card.Color.compare
       in
       { colors; amount = 1; reservable_standalone = not (List.is_empty colors) }
     | None -> { colors = Card.Color.all; amount = 1; reservable_standalone = true })
;;

let has_immediate_play_for_extra_mana ~header (view : View.Seat_view.t) : bool =
  let base_sources = simple_untapped_mana_sources view in
  let extra_source = entering_land_source_from_header header in
  let without_extra = Array.of_list base_sources in
  let with_extra = Array.of_list (extra_source :: base_sources) in
  let is_my_main =
    Seat.equal view.active_seat view.for_seat && Phase.is_main view.phase
  in
  let hand_plays =
    List.filter_map view.my_hand ~f:(fun c ->
      let o = c.oracle in
      if Card.Oracle_card.is_land o
      then None
      else if is_my_main || Card.Oracle_card.is_instant_speed o
      then Some (Card.Oracle_card.mana_value o, o.mana_cost.colored)
      else None)
  in
  let cmd_plays =
    if not is_my_main
    then []
    else (
      match find_player view view.for_seat with
      | None -> []
      | Some me ->
        List.map me.command_zone ~f:(fun c ->
          let casts =
            List.Assoc.find me.commander_casts c.oracle.name ~equal:String.equal
            |> Option.value ~default:0
          in
          Card.Oracle_card.mana_value c.oracle + (casts * 2), c.oracle.mana_cost.colored))
  in
  let all_plays = hand_plays @ cmd_plays in
  let can_cast sources mv colored =
    let pips = Array.of_list (List.map colored ~f:(fun col -> col, false)) in
    can_match_pips_to_sources sources pips ~total_mana_needed:mv
  in
  let newly_enabled mv colored =
    mv > 0
    && can_cast with_extra mv colored
    && not (can_cast without_extra mv colored)
  in
  let single_hit =
    List.exists all_plays ~f:(fun (mv, cols) -> newly_enabled mv cols)
  in
  let pair_hit =
    let rec check_pairs = function
      | [] -> false
      | (mv_a, cols_a) :: rest ->
        List.exists rest ~f:(fun (mv_b, cols_b) ->
          newly_enabled (mv_a + mv_b) (cols_a @ cols_b))
        || check_pairs rest
    in
    check_pairs all_plays
  in
  single_hit || pair_hit
;;

let choose_options (view : View.Seat_view.t) ~header ~min_choices ~max_choices ~options
  : int list
  =
  let n_opts = List.length options in
  if n_opts = 0
  then []
  else (
    match Action.Prompt_kind.suggested_options ~min_choices ~max_choices options with
    | Some suggested -> suggested
    | None ->
      let h = String.lowercase header in
      let indexed = List.mapi options ~f:(fun i opt -> i, opt, String.lowercase opt) in
      (* 0. Gift prompts for Dawn's Truce (#20): promise gift to least-threatening
         opponent iff indestructibility saves our permanents from a threat underneath
         on the stack, independent of option order or button labels. *)
      let is_dawns_truce_gift =
        min_choices = 1
        && max_choices = 1
        && contains_sub h ~sub:"gift"
        &&
        match view.stack with
        | top :: _ -> String.equal top.card_name "Dawn's Truce"
        | [] -> false
      in
      let dawns_truce_choice =
        if not is_dawns_truce_gift
        then None
        else (
          let seat_opts, non_seat_opts =
            List.partition_map indexed ~f:(fun (i, _, ol) ->
              if contains_sub ol ~sub:"no gift" || contains_sub ol ~sub:"decline"
              then Second i
              else (
                match parse_seat_from_option ol with
                | Some s -> First (i, s)
                | None -> Second i))
          in
          match non_seat_opts, seat_opts with
          | no_gift_i :: _, _ :: _ ->
            if dawns_truce_needs_indestructible view
            then (
              let wps = Bot_state_eval.win_probabilities view in
              let best_recipient =
                List.min_elt seat_opts ~compare:(fun (_, s1) (_, s2) ->
                  let w1 = Map.find wps s1 |> Option.value ~default:0.25 in
                  let w2 = Map.find wps s2 |> Option.value ~default:0.25 in
                  match Float.compare w1 w2 with
                  | 0 -> Seat.compare s1 s2
                  | c -> c)
                |> Option.value_exn
                |> fst
              in
              Some [ best_recipient ])
            else Some [ no_gift_i ]
          | _ -> None)
      in
      match dawns_truce_choice with
      | Some chosen -> chosen
      | None ->
        (* 1. Optional payment prompts (#25): explicitly separate LIFE payments from MANA
           taxes, handling both "Decline"/"Don't pay" and "Enter tapped" labels
           regardless of option ordering. *)
        let pay_cand =
          List.find indexed ~f:(fun (_, _, ol) -> String.is_prefix ol ~prefix:"pay ")
        in
        let decline_cand =
          List.find indexed ~f:(fun (i, _, ol) ->
            (match pay_cand with
             | Some (pi, _, _) when pi = i -> false
             | _ -> true)
            && (String.is_prefix ol ~prefix:"decline"
                || contains_sub ol ~sub:"don't pay"
                || contains_sub ol ~sub:"do not pay"
                || contains_sub ol ~sub:"enter tapped"
                || contains_sub ol ~sub:"enters tapped"))
        in
        (match min_choices, max_choices, pay_cand, decline_cand with
         | 1, 1, Some (pay_i, pay_text, pay_l), Some (dec_i, dec_text, dec_l) ->
           (match parse_life_payment pay_text, parse_mana_cost_mv pay_text with
            | Some life_cost, _ ->
              (* Life payment (shockland / boltland / Ward): NEVER pay when forced tapped
                 or at suicidal life; for land-entry life payments only pay when healthy
                 AND an immediately castable play benefits from +1 mana this turn. *)
              let life = my_life view in
              let remaining = life - life_cost in
              let forced_tapped = contains_sub pay_l ~sub:"still enters tapped" in
              let is_land_entry =
                forced_tapped
                || contains_sub pay_l ~sub:"untapped"
                || contains_sub dec_l ~sub:"tapped"
              in
              if forced_tapped
              then [ dec_i ]
              else if life_cost <= 0
              then [ pay_i ]
              else if remaining <= 3 || life_cost >= life
              then [ dec_i ]
              else if is_land_entry
              then
                if life_cost <= 3
                   && remaining >= 12
                   && has_immediate_play_for_extra_mana ~header view
                then [ pay_i ]
                else [ dec_i ]
              else if life_cost <= 3 && remaining >= 12
              then [ pay_i ]
              else [ dec_i ]
            | None, Some tax_mv ->
              let open_mana = my_open_mana view in
              let high_value_denial =
                contains_sub h ~sub:"tithe"
                || contains_sub h ~sub:"rhystic"
                || contains_sub h ~sub:"treasure"
                || contains_sub h ~sub:"draw"
                || contains_sub dec_text ~sub:"tithe"
                || contains_sub dec_text ~sub:"rhystic"
                || contains_sub dec_text ~sub:"treasure"
                || contains_sub dec_text ~sub:"draw"
                || tax_mv <= 2
              in
              let reserve_mv, _ = reactive_mana_reservation view in
              let can_comfortably_pay =
                open_mana >= tax_mv
                && (open_mana - tax_mv >= reserve_mv
                    || (high_value_denial && open_mana >= tax_mv + 1))
              in
              if can_comfortably_pay && high_value_denial then [ pay_i ] else [ dec_i ]
            | None, None ->
              (* Unrecognized optional payment cost: default conservatively to Decline *)
              [ dec_i ])
         | _ ->
         (* 2. Discard prompts: drop lowest keep-value cards *)
         if contains_sub h ~sub:"discard"
         then (
           let scored =
             List.map indexed ~f:(fun (i, opt, _) ->
               let keep_v =
                 match hand_card_matching_option view opt with
                 | Some c -> score_card_keep_value view c.oracle
                 | None -> if looks_like_land_label opt then 35.0 else 50.0
               in
               i, keep_v)
             |> List.sort ~compare:(fun (i1, v1) (i2, v2) ->
               match Float.compare v1 v2 with
               | 0 -> Int.compare i1 i2
               | c -> c)
           in
           let k = Int.clamp_exn min_choices ~min:0 ~max:n_opts in
           List.take scored k |> List.map ~f:fst |> List.sort ~compare:Int.compare
           (* 3. Sacrifice prompts: sacrifice lowest threat-value own permanent *))
         else if contains_sub h ~sub:"sacrifice"
         then (
           let scored =
             List.map indexed ~f:(fun (i, opt, _) ->
               let v =
                 match my_perm_matching_option view opt with
                 | Some perm -> Bot_state_eval.permanent_threat_value view perm
                 | None -> 50.0
               in
               i, v)
             |> List.sort ~compare:(fun (i1, v1) (i2, v2) ->
               match Float.compare v1 v2 with
               | 0 -> Int.compare i1 i2
               | c -> c)
           in
           let k = Int.clamp_exn min_choices ~min:0 ~max:n_opts in
           List.take scored k |> List.map ~f:fst |> List.sort ~compare:Int.compare
           (* 4. Real Cr_engine Scry / Surveil prompts:
              - Engine sends min_choices = 0, max_choices = n, options = card labels
                ("Island (#42)")
              - Selected indices are the cards to send to BOTTOM (scry) or GRAVEYARD
                (surveil)! *))
         else if contains_sub h ~sub:"scry" || contains_sub h ~sub:"surveil"
         then (
           let open_mana = my_open_mana view in
           let lands_in_hand =
             List.count view.my_hand ~f:(fun c -> Card.Oracle_card.is_land c.oracle)
           in
           let want_more_lands =
             open_mana <= 3 || (open_mana <= 4 && lands_in_hand = 0)
           in
           let excess_lands = open_mana >= 5 || (open_mana >= 4 && lands_in_hand >= 2) in
           let is_select_to_remove =
             min_choices = 0
             && (contains_sub h ~sub:"bottom"
                 || contains_sub h ~sub:"graveyard"
                 || not
                      (List.exists indexed ~f:(fun (_, _, ol) ->
                         contains_sub ol ~sub:"keep" || contains_sub ol ~sub:"top")))
           in
           if is_select_to_remove
           then (
             (* Score each revealed card by how much we want to REMOVE it (higher =
                bottom/surveil) *)
             let scored =
               List.map indexed ~f:(fun (i, opt, _) ->
                 let is_land = looks_like_land_label opt in
                 let remove_score =
                   if is_land
                   then
                     if excess_lands then 80.0 else if want_more_lands then -40.0 else 5.0
                   else if want_more_lands && open_mana <= 2
                   then 15.0
                   else -25.0
                 in
                 i, remove_score)
             in
             let to_remove =
               List.filter scored ~f:(fun (_, s) -> Float.(s > 0.0))
               |> List.sort ~compare:(fun (i1, s1) (i2, s2) ->
                 match Float.compare s2 s1 with
                 | 0 -> Int.compare i1 i2
                 | c -> c)
               |> fun l -> List.take l (Int.min max_choices n_opts)
             in
             List.map to_remove ~f:fst)
           else (
             (* Binary/forced scry prompt fallback (min_choices >= 1) *)
             let score_opt ol =
               let mentions_land =
                 looks_like_land_label ol || contains_sub ol ~sub:"land"
               in
               let is_bottom_or_gy =
                 contains_sub ol ~sub:"bottom" || contains_sub ol ~sub:"graveyard"
               in
               let is_top_or_keep =
                 contains_sub ol ~sub:"top" || contains_sub ol ~sub:"keep"
               in
               if is_top_or_keep
               then if mentions_land then if want_more_lands then 80.0 else 20.0 else 65.0
               else if is_bottom_or_gy
               then if mentions_land then if want_more_lands then 15.0 else 75.0 else 30.0
               else 40.0
             in
             let scored =
               List.map indexed ~f:(fun (i, _, ol) -> i, score_opt ol)
               |> List.sort ~compare:(fun (i1, v1) (i2, v2) ->
                 match Float.compare v2 v1 with
                 | 0 -> Int.compare i1 i2
                 | c -> c)
             in
             let k = Int.clamp_exn min_choices ~min:0 ~max:n_opts in
             List.take scored k |> List.map ~f:fst |> List.sort ~compare:Int.compare)
           (* 5. Choose value for X prompts (mana X spells/abilities and life X costs) *))
         else if contains_sub h ~sub:"choose value for x"
                 || contains_sub h ~sub:"choose x life"
         then (
           let parse_x_value ol =
             let try_prefix pat =
               match String.substr_index ol ~pattern:pat with
               | None -> None
               | Some idx ->
                 let start = idx + String.length pat in
                 let rest = String.sub ol ~pos:start ~len:(String.length ol - start) in
                 let digits =
                   String.take_while rest ~f:(fun c ->
                     Char.is_digit c || Char.equal c '-')
                 in
                 Int.of_string_opt digits
             in
             match try_prefix "x = " with
             | Some _ as v -> v
             | None -> try_prefix "x="
           in
           let is_life_x = contains_sub h ~sub:"life" in
           let my_life =
             find_player view view.for_seat
             |> Option.value_map ~default:40 ~f:(fun p -> p.life)
           in
           let max_opp_toughness =
             List.fold view.battlefield ~init:0 ~f:(fun acc p ->
               if (not (Seat.equal p.controller view.for_seat))
                  && Card.Oracle_card.is_creature p.oracle
               then Int.max acc (Card.Permanent_view.effective_toughness p)
               else acc)
           in
           let score_x ol =
             match parse_x_value ol with
             | None -> 0.0
             | Some x ->
               if is_life_x
               then
                 if x >= my_life
                 then -500.0
                 else if x <= 0
                 then -10.0
                 else if max_opp_toughness > 0
                 then (
                   let safe_cap = Int.max 1 (my_life - 5) in
                   let ideal = Int.min max_opp_toughness safe_cap in
                   100.0 -. (Float.of_int (Int.abs (x - ideal)) *. 10.0))
                 else 10.0 -. Float.of_int x
               else if x <= 0
               then -50.0
               else 10.0 +. (Float.of_int x *. 15.0)
           in
           let scored =
             List.map indexed ~f:(fun (i, _, ol) -> i, score_x ol)
             |> List.sort ~compare:(fun (i1, v1) (i2, v2) ->
               match Float.compare v2 v1 with
               | 0 -> Int.compare i1 i2
               | c -> c)
           in
           let k = Int.clamp_exn min_choices ~min:0 ~max:n_opts in
           List.take scored k |> List.map ~f:fst |> List.sort ~compare:Int.compare
           (* 6. Library search / multi-card search / general modal or positive options *))
         else (
           let is_multi_search =
             min_choices = 0
             && (String.equal header Action.Prompt_kind.multi_card_search_header
                 || contains_sub h ~sub:"search")
           in
           let target_count =
             if is_multi_search
             then Int.min max_choices n_opts
             else Int.min min_choices n_opts
           in
           let score_general ol =
             let s = ref 10.0 in
             if contains_sub ol ~sub:"draw" then s := !s +. 25.0;
             if contains_sub ol ~sub:"destroy" || contains_sub ol ~sub:"exile"
             then s := !s +. 22.0;
             if contains_sub ol ~sub:"counter" then s := !s +. 20.0;
             if contains_sub ol ~sub:"treasure" || contains_sub ol ~sub:"add {"
             then s := !s +. 18.0;
             if contains_sub ol ~sub:"token" || contains_sub ol ~sub:"get +"
             then s := !s +. 14.0;
             if contains_sub ol ~sub:"decline" || contains_sub ol ~sub:"none"
             then s := !s -. 15.0;
             !s
           in
           let scored =
             List.map indexed ~f:(fun (i, _, ol) -> i, score_general ol)
             |> List.sort ~compare:(fun (i1, v1) (i2, v2) ->
               match Float.compare v2 v1 with
               | 0 -> Int.compare i1 i2
               | c -> c)
           in
           List.take scored target_count
           |> List.map ~f:fst
           |> List.sort ~compare:Int.compare)))
;;

open! Core
open Quadrille_protocol
open Quadrille_rules

module Config = struct
  type t =
    { iterations : int
    ; max_tree_depth : int
    ; max_rollout_plies : int
    ; exploration_c : float
    ; max_root_actions : int
    ; max_internal_actions : int
    }
  [@@deriving sexp, compare, equal]

  let default =
    { iterations = 32
    ; max_tree_depth = 6
    ; max_rollout_plies = 16
    ; exploration_c = 0.7
    ; max_root_actions = 8
    ; max_internal_actions = 6
    }
  ;;

  let vtt_default =
    { iterations = 12
    ; max_tree_depth = 3
    ; max_rollout_plies = 5
    ; exploration_c = 0.7
    ; max_root_actions = 6
    ; max_internal_actions = 4
    }
  ;;
end

module Search_result = struct
  type t =
    { action : Action.t
    ; used_search : bool
    ; iterations_run : int
    ; root_stats : (string * int * float) list
    }
  [@@deriving sexp, compare, equal]
end

(* Canonical, determinization-independent action identity for SO-ISMCTS tree edges. Keyed
   by semantic choice identity (never raw Priority index, which could shift across
   determinizations!) and preserving any [Action.Mana_constraint.t]. *)
module Action_key = struct
  module T = struct
    type t =
      | Pass
      | Play_land of
          { card_id : Ids.Card_instance_id.t option
          ; card_name : string
          }
      | Cast_spell of
          { card_id : Ids.Card_instance_id.t option
          ; card_name : string
          ; from_command_zone : bool
          ; target : Action.Target.t option
          ; mana_constraint : Action.Mana_constraint.t option
          }
      | Special_action of
          { card_id : Ids.Card_instance_id.t option
          ; description : string
          }
      | Declare_attackers of (Ids.Card_instance_id.t * Seat.t) list
      | Declare_blockers of (Ids.Card_instance_id.t * Ids.Card_instance_id.t) list
      | Choose_options of int list
    [@@deriving sexp, compare, equal]
  end

  include T
  include Comparable.Make (T)
end

type candidate_move =
  { key : Action_key.t
  ; action : Action.t
  ; label : string
  ; prior_score : float
  ; policy_bias : float
  }

type node = { mutable edges : edge Action_key.Map.t }

and edge =
  { key : Action_key.t
  ; label : string
  ; prior_score : float
  ; policy_bias : float
  ; mutable visits : int
  ; mutable avail_visits : int
  ; mutable terminal_wins : int Seat.Map.t
  ; mutable value_sum : float Seat.Map.t
  ; mutable children_by_seat : node Seat.Map.t
  }

let zero_value_vec : float Seat.Map.t =
  List.fold Seat.all ~init:Seat.Map.empty ~f:(fun acc s -> Map.set acc ~key:s ~data:0.0)
;;

let zero_win_counts : int Seat.Map.t =
  List.fold Seat.all ~init:Seat.Map.empty ~f:(fun acc s -> Map.set acc ~key:s ~data:0)
;;

let add_terminal_win (counts : int Seat.Map.t) (winner : Seat.t option) : int Seat.Map.t =
  match winner with
  | None -> counts
  | Some w -> Map.update counts w ~f:(fun prev -> Option.value prev ~default:0 + 1)
;;

let terminal_wins_for_seat (e : edge) (s : Seat.t) =
  Map.find e.terminal_wins s |> Option.value ~default:0
;;

let is_proven_terminal_win ~(acting_seat : Seat.t) (e : edge) =
  e.visits > 0 && terminal_wins_for_seat e acting_seat = e.visits
;;

let add_value_vec (a : float Seat.Map.t) (b : float Seat.Map.t) : float Seat.Map.t =
  List.fold Seat.all ~init:Seat.Map.empty ~f:(fun acc s ->
    let va = Map.find a s |> Option.value ~default:0.0 in
    let vb = Map.find b s |> Option.value ~default:0.0 in
    Map.set acc ~key:s ~data:(va +. vb))
;;

let value_for_seat (v : float Seat.Map.t) (s : Seat.t) =
  Map.find v s |> Option.value ~default:0.0
;;

let outcome_value_vec (outcome : Event.Game_outcome.t) : float Seat.Map.t =
  match outcome with
  | Winner winner ->
    List.fold Seat.all ~init:Seat.Map.empty ~f:(fun acc s ->
      Map.set acc ~key:s ~data:(if Seat.equal s winner then 1.0 else 0.0))
  | Draw_loop_detected _ ->
    List.fold Seat.all ~init:Seat.Map.empty ~f:(fun acc s ->
      Map.set acc ~key:s ~data:0.25)
  | Draw_turn_limit { surviving_seats; _ } ->
    let survivors = List.map surviving_seats ~f:fst in
    let n = List.length survivors in
    let share = if n > 0 then 1.0 /. Float.of_int n else 0.25 in
    List.fold Seat.all ~init:Seat.Map.empty ~f:(fun acc s ->
      let v = if List.mem survivors s ~equal:Seat.equal then share else 0.0 in
      Map.set acc ~key:s ~data:v)
;;

let outcome_value_and_winner
  ~start_turn_id
  (det : Cr_engine.t)
  (outcome : Event.Game_outcome.t)
  : float Seat.Map.t * Seat.t option
  =
  (* Only count a terminal victory achieved on the exact same real turn ([start_turn_id])
     as an immediate game-winning exemption so breaking a truce today isn't excused by
     winning on the next player's turn within the same round or on an extra turn. *)
  let winner =
    match outcome with
    | Winner w when Cr_engine.Inspect.turn_id det = start_turn_id -> Some w
    | Winner _ | Draw_loop_detected _ | Draw_turn_limit _ -> None
  in
  outcome_value_vec outcome, winner
;;

(* Raw 4-seat Max^n leaf evaluator — uses ONLY [Bot_state_eval.win_probabilities] on
   non-terminal states (zero double-counting of combat or political scores!). Explicitly
   tags immediate same-turn terminal winners ([Some w]) so nonterminal softmax scores near
   1.0 and later-turn wins never excuse breaking an active truce today. *)
let evaluate_leaf (det : Cr_engine.t) ~(observer : Seat.t) ~start_turn_id
  : float Seat.Map.t * Seat.t option
  =
  match Cr_engine.Inspect.outcome det with
  | Some outcome -> outcome_value_and_winner ~start_turn_id det outcome
  | None ->
    let leaf_view = Cr_engine.project_for_seat det observer in
    Bot_state_eval.win_probabilities leaf_view, None
;;

let canonical_attacks (xs : Action.Attack_assignment.t list) =
  List.map xs ~f:(fun a -> a.attacker, a.defender)
  |> List.sort ~compare:(fun (a1, s1) (a2, s2) ->
    let c = Ids.Card_instance_id.compare a1 a2 in
    if c <> 0 then c else Seat.compare s1 s2)
;;

let canonical_blocks (xs : Action.Block_assignment.t list) =
  List.map xs ~f:(fun b -> b.blocker, b.attacker)
  |> List.sort ~compare:(fun (b1, a1) (b2, a2) ->
    let c = Ids.Card_instance_id.compare b1 b2 in
    if c <> 0 then c else Ids.Card_instance_id.compare a1 a2)
;;

let attack_assignments_of_canon xs =
  List.map xs ~f:(fun (attacker, defender) : Action.Attack_assignment.t ->
    { attacker; defender })
;;

let block_assignments_of_canon xs =
  List.map xs ~f:(fun (blocker, attacker) : Action.Block_assignment.t ->
    { blocker; attacker })
;;

let key_and_label_of_priority_choice
  ~is_observer
  ~mana_constraint
  (choice : Action.Legal_choice.t)
  =
  let id_opt id = if is_observer then Some id else None in
  match choice with
  | Pass -> Action_key.Pass, "Pass"
  | Play_land { card_id; card_name } ->
    ( Action_key.Play_land { card_id = id_opt card_id; card_name }
    , sprintf "Play %s" card_name )
  | Cast_spell { card_id; card_name; from_command_zone; target; _ } ->
    let lbl =
      match target with
      | None -> sprintf "Cast %s" card_name
      | Some (Player s) -> sprintf "Cast %s -> %s" card_name (Seat.to_string s)
      | Some (Permanent id) ->
        sprintf "Cast %s -> #%d" card_name (Ids.Card_instance_id.to_int id)
      | Some (Stack_item id) ->
        sprintf "Cast %s -> stack#%d" card_name (Ids.Stack_item_id.to_int id)
    in
    ( Action_key.Cast_spell
        { card_id = id_opt card_id
        ; card_name
        ; from_command_zone
        ; target
        ; mana_constraint
        }
    , lbl )
  | Special_action { card_id; card_name; action; _ } ->
    let action_tag =
      match action with
      | `Foretell -> "Foretell"
      | `Suspend n -> sprintf "Suspend %d" n
    in
    let description = sprintf "%s %s" action_tag card_name in
    Action_key.Special_action { card_id = id_opt card_id; description }, description
;;

let find_observer_spell_oracle
  (view : View.Seat_view.t)
  ~card_id
  ~card_name
  ~from_command_zone
  : Card.Oracle_card.t option
  =
  match
    List.find_map view.my_hand ~f:(fun c ->
      Option.some_if (Ids.Card_instance_id.equal c.instance_id card_id) c.oracle)
  with
  | Some o -> Some o
  | None ->
    if from_command_zone
    then
      List.find_map view.players ~f:(fun p ->
        if Seat.equal p.seat view.for_seat
        then
          List.find_map p.command_zone ~f:(fun c ->
            Option.some_if (String.equal c.oracle.name card_name) c.oracle)
        else None)
    else None
;;

let is_immediate_game_winning_burn
  ~(view : View.Seat_view.t)
  ~(seat : Seat.t)
  ~(target_opp : Seat.t)
  (oracle_opt : Card.Oracle_card.t option)
  : bool
  =
  let alive_opps =
    List.filter view.players ~f:(fun p ->
      p.alive && p.life > 0 && not (Seat.equal p.seat seat))
  in
  match alive_opps, oracle_opt with
  | [ sole ], Some oracle when Seat.equal sole.seat target_opp ->
    (match oracle.effect_spec with
     | Direct_damage { amount; can_target_player = true } -> sole.life <= amount
     | _ -> false)
  | _ -> false
;;

(* Pact compliance policy bias for observer actions so SO-ISMCTS honors active table
   agreements without suppressing immediate game-winning plays or applying attack-only
   restrictions ([Dont_attack_me]) to unrelated spells. *)
let pact_policy_bias_for_priority
  ~(ledger : Table_talk.Social_ledger.t)
  ~(view : View.Seat_view.t)
  ~(seat : Seat.t)
  (choice : Action.Legal_choice.t)
  : float
  =
  if not (Seat.equal seat view.for_seat)
  then 0.0
  else (
    match choice with
    | Pass | Play_land _ | Special_action _ -> 0.0
    | Cast_spell { target; card_id; card_name; from_command_zone; _ } ->
      let oracle_opt =
        find_observer_spell_oracle view ~card_id ~card_name ~from_command_zone
      in
      let coalitions = Bot_politics.coalition_targets ledger ~view ~self:seat in
      (match target with
       | Some (Player opp) ->
         if Seat.equal opp seat
            || is_immediate_game_winning_burn ~view ~seat ~target_opp:opp oracle_opt
         then 0.0
         else if Bot_politics.is_board_protected ledger ~view ~self:seat ~target:opp
         then -0.45
         else 0.0
       | Some (Permanent pid) ->
         (match
            List.find view.battlefield ~f:(fun p ->
              Ids.Card_instance_id.equal p.instance_id pid)
          with
          | Some p
            when (not (Seat.equal p.controller seat))
                 && Bot_politics.is_board_protected
                      ledger
                      ~view
                      ~self:seat
                      ~target:p.controller -> -0.45
          | _ -> 0.0)
       | Some (Stack_item sid) ->
         (match
            List.find view.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id sid)
          with
          | Some s
            when (not (Seat.equal s.controller seat))
                 && Bot_politics.is_board_protected
                      ledger
                      ~view
                      ~self:seat
                      ~target:s.controller
                 && not (Set.mem coalitions s.controller) -> -0.45
          | _ -> 0.0)
       | None ->
         (* Check board-wipe impact on protected allies, including overloaded wipes. *)
         let is_wipe =
           Bot_state_eval.Card_role.equal
             (Bot_state_eval.Card_role.classify_cast_choice ~oracle:oracle_opt ~card_name)
             Board_wipe
         in
         if is_wipe
         then (
           let adj = Bot_politics.board_wipe_adjustment ledger ~view ~self:seat in
           if Float.(adj < -5.0) then -0.30 else 0.0)
         else 0.0))
;;

let pact_policy_bias_for_attack
  ~(ledger : Table_talk.Social_ledger.t)
  ~(view : View.Seat_view.t)
  ~(seat : Seat.t)
  (assignments : (Ids.Card_instance_id.t * Seat.t) list)
  : float
  =
  let violates =
    List.exists assignments ~f:(fun (_, defender) ->
      Bot_politics.is_attack_restricted ledger ~view ~self:seat ~target:defender)
  in
  if violates then -0.45 else 0.0
;;

(* Build a compact, deduplicated candidate move list for a decision node. *)
let candidate_moves_for_prompt
  ~is_root
  ~max_actions
  ~persona
  ~(ledger : Table_talk.Social_ledger.t)
  ~(observer : Seat.t)
  ~(seat : Seat.t)
  ~(view : View.Seat_view.t)
  (prompt : Action.Prompt_kind.t)
  : candidate_move list
  =
  let params =
    { (Heuristic_agent.policy_params_of_persona persona) with
      use_analytical_risk = false
    }
  in
  let active_ledger =
    if Seat.equal seat observer then ledger else Table_talk.Social_ledger.empty ~self:seat
  in
  match prompt with
  | Priority choices ->
    let indexed = List.mapi choices ~f:(fun i c -> i, c) in
    (* Always preserve heuristic best pick (including its mana_constraint!), Pass, and
       first land drop, then fill top distinct semantic actions up to [max_actions]. *)
    let heuristic_action =
      Bot_planner.choose_priority_action ~params view ~ledger:active_ledger ~choices
    in
    let heuristic_choice =
      match heuristic_action with
      | Action.Choose_legal_index { index; mana_constraint } ->
        Some (index, mana_constraint)
      | _ -> None
    in
    let is_observer = Seat.equal seat observer in
    let scored =
      List.filter_map indexed ~f:(fun (idx, c) ->
        let is_heur, mana_constraint =
          match heuristic_choice with
          | Some (h_idx, mc) when Int.equal h_idx idx -> true, mc
          | _ -> false, None
        in
        if (not is_heur) && Bot_planner.is_dominated_priority_choice view c
        then None
        else (
          let key, label =
            key_and_label_of_priority_choice ~is_observer ~mana_constraint c
          in
          let base_prior =
            match c with
            | Pass -> if is_heur then 100.0 else 5.0
            | Play_land _ -> if is_heur then 105.0 else 90.0
            | Cast_spell { effective_mana_value; from_command_zone; _ } ->
              let b =
                (Float.of_int effective_mana_value *. 4.0)
                +. if from_command_zone then 12.0 else 0.0
              in
              if is_heur then b +. 100.0 else b
            | Special_action _ -> if is_heur then 85.0 else 15.0
          in
          let action =
            match c with
            | Pass -> Action.Pass { standing_yield = None }
            | _ -> Action.Choose_legal_index { index = idx; mana_constraint }
          in
          let policy_bias =
            if Seat.equal seat observer
            then pact_policy_bias_for_priority ~ledger:active_ledger ~view ~seat c
            else 0.0
          in
          Some { key; action; label; prior_score = base_prior; policy_bias }))
    in
    (* Deduplicate by canonical Action_key, keeping highest prior *)
    let deduped =
      List.fold scored ~init:Action_key.Map.empty ~f:(fun acc m ->
        Map.update acc m.key ~f:(function
          | None -> m
          | Some prev -> if Float.(m.prior_score > prev.prior_score) then m else prev))
      |> Map.data
      |> List.sort ~compare:(fun a b ->
        let c = Float.compare b.prior_score a.prior_score in
        if c <> 0 then c else Action_key.compare a.key b.key)
    in
    let kept = List.take deduped max_actions in
    (* Guarantee Pass is always available when legal *)
    let has_pass =
      List.exists kept ~f:(fun m -> Action_key.equal m.key Action_key.Pass)
    in
    if has_pass
    then kept
    else (
      match List.find deduped ~f:(fun m -> Action_key.equal m.key Action_key.Pass) with
      | Some pass_m ->
        (match List.rev kept with
         | [] -> [ pass_m ]
         | _ :: init_rev -> List.rev (pass_m :: init_rev))
      | None -> kept)
  | Declare_attackers { eligible_attackers; legal_defenders } ->
    let hold_mana, _ = Bot_planner.reactive_mana_reservation view in
    let combat_cfg : Bot_combat.Config.t =
      { Bot_combat.Config.default with
        aggression = params.aggression
      ; crackback_caution = params.crackback_caution
      ; hold_mana_for_interaction = hold_mana
      ; lookahead_blocker_node_budget = 80
      }
    in
    let plans =
      Bot_combat.candidate_attack_plans
        ~config:combat_cfg
        ~max_exact_attackers:(if is_root then 6 else 5)
        ~total_blocker_budget:(if is_root then 2_500 else 1_000)
        view
        ~ledger:active_ledger
        ~eligible_attackers
        ~legal_defenders
    in
    let deduped =
      List.fold
        plans
        ~init:Action_key.Map.empty
        ~f:(fun acc (plan : Bot_combat.Attack_plan.t) ->
          let canon = canonical_attacks plan.assignments in
          let key = Action_key.Declare_attackers canon in
          let label =
            if List.is_empty canon
            then "Attack: none"
            else sprintf "Attack (%d): %s" (List.length canon) plan.label
          in
          let policy_bias =
            if Seat.equal seat observer
            then pact_policy_bias_for_attack ~ledger:active_ledger ~view ~seat canon
            else 0.0
          in
          let m =
            { key
            ; action = Action.Declare_attackers (attack_assignments_of_canon canon)
            ; label
            ; prior_score = (plan.score +. if plan.wins_game then 5000.0 else 0.0)
            ; policy_bias
            }
          in
          Map.update acc key ~f:(function
            | None -> m
            | Some prev -> if Float.(m.prior_score > prev.prior_score) then m else prev))
      |> Map.data
      |> List.sort ~compare:(fun a b ->
        let c = Float.compare b.prior_score a.prior_score in
        if c <> 0 then c else Action_key.compare a.key b.key)
    in
    List.take deduped max_actions
  | Declare_blockers { incoming_attackers; eligible_blockers } ->
    let optimal =
      canonical_blocks
        (Bot_combat.solve_blockers view ~incoming_attackers ~eligible_blockers)
    in
    [ { key = Action_key.Declare_blockers optimal
      ; action = Action.Declare_blockers (block_assignments_of_canon optimal)
      ; label = sprintf "Block (%d)" (List.length optimal)
      ; prior_score = 100.0
      ; policy_bias = 0.0
      }
    ]
  | Choose_options { header; min_choices; max_choices; options } ->
    let idxs =
      Bot_planner.choose_options view ~header ~min_choices ~max_choices ~options
    in
    [ { key = Action_key.Choose_options idxs
      ; action = Action.Choose_option_indices idxs
      ; label = "Choose options"
      ; prior_score = 100.0
      ; policy_bias = 0.0
      }
    ]
;;

let candidate_move_of_fallback
  ~(ledger : Table_talk.Social_ledger.t)
  ~(view : View.Seat_view.t)
  ~(observer : Seat.t)
  (action : Action.t)
  : candidate_move
  =
  match action with
  | Declare_attackers xs ->
    let canon = canonical_attacks xs in
    { key = Action_key.Declare_attackers canon
    ; action = Action.Declare_attackers (attack_assignments_of_canon canon)
    ; label =
        (if List.is_empty canon
         then "Attack: mandatory none"
         else sprintf "Attack (%d): mandatory" (List.length canon))
    ; prior_score = 1.0
    ; policy_bias = pact_policy_bias_for_attack ~ledger ~view ~seat:observer canon
    }
  | Declare_blockers xs ->
    let canon = canonical_blocks xs in
    { key = Action_key.Declare_blockers canon
    ; action = Action.Declare_blockers (block_assignments_of_canon canon)
    ; label = sprintf "Block (%d): mandatory" (List.length canon)
    ; prior_score = 1.0
    ; policy_bias = 0.0
    }
  | Choose_option_indices idxs ->
    { key = Action_key.Choose_options idxs
    ; action
    ; label = "Fallback options"
    ; prior_score = 1.0
    ; policy_bias = 0.0
    }
  | Pass _ | Choose_legal_index _ ->
    { key = Action_key.Pass
    ; action = Action.Pass { standing_yield = None }
    ; label = "Pass"
    ; prior_score = 1.0
    ; policy_bias = 0.0
    }
;;

(* Validate root candidate moves strictly on a detached determinized clone so illegal
   actions (e.g. goad violations, unaffordable attack taxes, illegal targets) are
   eliminated BEFORE tree search without mutating [engine] or peeking at hidden zones. *)
let validate_root_moves
  ~(det_check : Cr_engine.t)
  ~(observer : Seat.t)
  ~(ledger : Table_talk.Social_ledger.t)
  ~(view : View.Seat_view.t)
  ~(prompt : Action.Prompt_kind.t)
  ~(max_legal : int)
  (moves : candidate_move list)
  : candidate_move list
  =
  if max_legal <= 0
  then []
  else (
    let is_legal (action : Action.t) =
      Cr_engine.Inspect.probe_action_legal det_check observer action
    in
    let extra_moves =
      match prompt with
      | Declare_attackers { eligible_attackers; legal_defenders } ->
        let fb =
          candidate_move_of_fallback
            ~ledger
            ~view
            ~observer
            (Cr_engine.fallback_action det_check prompt)
        in
        let single_def_moves =
          List.filter_map legal_defenders ~f:(fun def ->
            let canon =
              List.map eligible_attackers ~f:(fun id -> id, def)
              |> List.sort ~compare:(fun (a1, s1) (a2, s2) ->
                let c = Ids.Card_instance_id.compare a1 a2 in
                if c <> 0 then c else Seat.compare s1 s2)
            in
            let assignments = attack_assignments_of_canon canon in
            if not
                 (Cr_engine.Inspect.can_afford_attack_tax
                    det_check
                    ~attacker:observer
                    assignments)
            then None
            else
              Some
                { key = Action_key.Declare_attackers canon
                ; action = Action.Declare_attackers assignments
                ; label =
                    sprintf "Attack (%d) -> %s" (List.length canon) (Seat.to_string def)
                ; prior_score = 2.0
                ; policy_bias =
                    pact_policy_bias_for_attack ~ledger ~view ~seat:observer canon
                })
        in
        fb :: single_def_moves
      | Priority _ | Declare_blockers _ | Choose_options _ -> []
    in
    let combined =
      List.fold (moves @ extra_moves) ~init:Action_key.Map.empty ~f:(fun acc m ->
        Map.update acc m.key ~f:(function
          | None -> m
          | Some prev -> prev))
      |> Map.data
      |> List.sort ~compare:(fun a b ->
        let c = Float.compare b.prior_score a.prior_score in
        if c <> 0 then c else Action_key.compare a.key b.key)
    in
    let rec take_legal acc count = function
      | [] -> List.rev acc
      | _ when count >= max_legal -> List.rev acc
      | m :: rest ->
        if is_legal m.action
        then take_legal (m :: acc) (count + 1) rest
        else take_legal acc count rest
    in
    let legal = take_legal [] 0 combined in
    if not (List.is_empty legal)
    then legal
    else
      [ candidate_move_of_fallback
          ~ledger
          ~view
          ~observer
          (Cr_engine.fallback_action det_check prompt)
      ])
;;

(* Apply a rollout action on a determinized clone; fall back to
   [Cr_engine.fallback_action] (which obeys goad and mandatory combat rules) if the
   heuristic action is rejected. *)
let apply_rollout_action
  (det : Cr_engine.t)
  ~seat
  ~(prompt : Action.Prompt_kind.t)
  (action : Action.t)
  : bool
  =
  match Cr_engine.apply_action det seat action with
  | Ok () -> true
  | Error _ ->
    (match Cr_engine.apply_action det seat (Cr_engine.fallback_action det prompt) with
     | Ok () -> true
     | Error _ -> false)
;;

(* Advance [det] past silent table-talk windows until the next decision or terminal state. *)
let rec advance_past_talk (det : Cr_engine.t) ~guard =
  if guard <= 0
  then `Halted
  else (
    match Cr_engine.advance det with
    | Finished outcome -> `Finished outcome
    | Needs_talk { trigger; seats_to_ask } ->
      List.iter seats_to_ask ~f:(fun s -> Cr_engine.record_speech det s trigger Silent);
      advance_past_talk det ~guard:(guard - 1)
    | Needs_decision { seat; prompt; _ } -> `Decision (seat, prompt))
;;

(* Fast synchronous depth-limited rollout using Phase 1+2 heuristic with
   [~use_analytical_risk:false] to prevent double-counting opponent interaction risk. *)
let run_rollout
  (det : Cr_engine.t)
  ~(observer : Seat.t)
  ~(persona : Heuristic_agent.Persona.t)
  ~(ledger : Table_talk.Social_ledger.t)
  ~start_turn
  ~start_turn_id
  ~max_plies
  : float Seat.Map.t * Seat.t option
  =
  let rec loop plies =
    if plies >= max_plies || Cr_engine.Inspect.turn det >= start_turn + 2
    then evaluate_leaf det ~observer ~start_turn_id
    else (
      match advance_past_talk det ~guard:32 with
      | `Finished outcome -> outcome_value_and_winner ~start_turn_id det outcome
      | `Halted -> evaluate_leaf det ~observer ~start_turn_id
      | `Decision (seat, prompt) ->
        let view = Cr_engine.project_for_seat det seat in
        let seat_ledger =
          if Seat.equal seat observer
          then ledger
          else Table_talk.Social_ledger.empty ~self:seat
        in
        let act =
          Heuristic_agent.decide_sync
            ~use_analytical_risk:false
            ~fast_combat:true
            ~persona
            ~ledger:seat_ledger
            ~view
            ~prompt
            ~retry_error:None
            ()
        in
        if apply_rollout_action det ~seat ~prompt act
        then loop (plies + 1)
        else evaluate_leaf det ~observer ~start_turn_id)
  in
  loop 0
;;

let deterministic_root_seed (view : View.Seat_view.t) (prompt : Action.Prompt_kind.t) =
  let h = ref (Ids.Game_id.to_int view.game_id * 1000003) in
  let mix x = h := !h * 31 lxor x in
  mix (Seat.to_int view.for_seat);
  mix (Seat.to_int view.active_seat);
  mix (Seat.to_int view.priority_seat);
  mix view.turn;
  mix (List.length view.battlefield);
  mix (List.length view.stack);
  mix (List.length view.my_hand);
  List.iter view.players ~f:(fun p ->
    mix p.life;
    mix p.hand_count;
    mix p.open_mana_sources);
  (match prompt with
   | Priority choices -> mix (1000 + List.length choices)
   | Declare_attackers { eligible_attackers; _ } ->
     mix (2000 + List.length eligible_attackers)
   | Declare_blockers { incoming_attackers; _ } ->
     mix (3000 + List.length incoming_attackers)
   | Choose_options { options; _ } -> mix (4000 + List.length options));
  !h
;;

let effective_policy_bias ~(acting_seat : Seat.t) (e : edge) =
  if is_proven_terminal_win ~acting_seat e then 0.0 else e.policy_bias
;;

let select_ucb_edge
  ~(exploration_c : float)
  ~(acting_seat : Seat.t)
  (avail_edges : (edge * candidate_move) list)
  : (edge * candidate_move) option
  =
  List.max_elt avail_edges ~compare:(fun (e1, _) (e2, _) ->
    let ucb (e : edge) =
      let mean = value_for_seat e.value_sum acting_seat /. Float.of_int e.visits in
      let avail_f = Float.of_int (Int.max 1 e.avail_visits) in
      let visits_f = Float.of_int e.visits in
      let explore =
        exploration_c *. Float.sqrt (Float.max 0.0 (Float.log avail_f) /. visits_f)
      in
      mean +. explore +. effective_policy_bias ~acting_seat e
    in
    let c = Float.compare (ucb e1) (ucb e2) in
    if c <> 0
    then c
    else (
      let c2 = Float.compare e1.prior_score e2.prior_score in
      if c2 <> 0 then c2 else Action_key.compare e1.key e2.key))
;;

module Session = struct
  type running =
    { config : Config.t
    ; engine : Cr_engine.t
    ; observer : Seat.t
    ; persona : Heuristic_agent.Persona.t
    ; ledger : Table_talk.Social_ledger.t
    ; prompt : Action.Prompt_kind.t
    ; root_view : View.Seat_view.t
    ; root_belief : Bot_belief.Table_belief.t
    ; root_public_seen_names : String.Set.t Seat.Map.t
    ; root_rng : Splittable_random.t
    ; start_turn : int
    ; start_turn_id : int
    ; root_moves : candidate_move list
    ; root_node : node
    ; mutable iters_done : int
    }

  type state =
    | Immediate of Search_result.t
    | Running of running

  type t = { state : state }

  let fallback_decision
    ~(validator_engine : Cr_engine.t)
    ~(root_view : View.Seat_view.t)
    ~(observer : Seat.t)
    ~(persona : Heuristic_agent.Persona.t)
    ~(ledger : Table_talk.Social_ledger.t)
    ~(prompt : Action.Prompt_kind.t)
    ()
    =
    let raw_action =
      Heuristic_agent.decide_sync
        ~use_analytical_risk:true
        ~persona
        ~ledger
        ~view:root_view
        ~prompt
        ~retry_error:None
        ()
    in
    let ok = Cr_engine.Inspect.probe_action_legal validator_engine observer raw_action in
    let action =
      if ok then raw_action else Cr_engine.fallback_action validator_engine prompt
    in
    { Search_result.action; used_search = false; iterations_run = 0; root_stats = [] }
  ;;

  let create
    ?(config = Config.default)
    ?observer_view
    ~(engine : Cr_engine.t)
    ~(observer : Seat.t)
    ~(persona : Heuristic_agent.Persona.t)
    ~(ledger : Table_talk.Social_ledger.t)
    ~(prompt : Action.Prompt_kind.t)
    ()
    : t
    =
    let root_view =
      match observer_view with
      | Some view ->
        if not (Ids.Game_id.equal view.View.Seat_view.game_id (Cr_engine.game_id engine))
        then
          invalid_argf
            "Bot_ismcts.Session.create: observer_view game_id (%s) does not match engine \
             (%s)"
            (Ids.Game_id.to_string view.game_id)
            (Ids.Game_id.to_string (Cr_engine.game_id engine))
            ();
        if not (Seat.equal view.for_seat observer)
        then
          invalid_argf
            "Bot_ismcts.Session.create: observer_view belongs to %s, expected %s"
            (Seat.to_string view.for_seat)
            (Seat.to_string observer)
            ();
        let eng_turn = Cr_engine.Inspect.turn engine in
        let eng_phase = Cr_engine.Inspect.phase engine in
        let eng_active = Cr_engine.Inspect.active_seat engine in
        if view.turn <> eng_turn
           || (not (Phase.equal view.phase eng_phase))
           || not (Seat.equal view.active_seat eng_active)
        then
          invalid_argf
            "Bot_ismcts.Session.create: stale observer_view (turn=%d phase=%s \
             active=%s) for engine state (turn=%d phase=%s active=%s)"
            view.turn
            (Sexp.to_string (Phase.sexp_of_t view.phase))
            (Seat.to_string view.active_seat)
            eng_turn
            (Sexp.to_string (Phase.sexp_of_t eng_phase))
            (Seat.to_string eng_active)
            ();
        view
      | None -> Cr_engine.project_for_seat engine observer
    in
    if config.iterations <= 0
    then
      { state =
          Immediate
            (fallback_decision
               ~validator_engine:engine
               ~root_view
               ~observer
               ~persona
               ~ledger
               ~prompt
               ())
      }
    else (
      let raw_moves_opt =
        match prompt with
        | Declare_blockers _ | Choose_options _ -> None
        | Priority choices ->
          if List.length choices <= 1
          then None
          else
            Some
              (candidate_moves_for_prompt
                 ~is_root:true
                 ~max_actions:config.max_root_actions
                 ~persona
                 ~ledger
                 ~observer
                 ~seat:observer
                 ~view:root_view
                 prompt)
        | Declare_attackers { eligible_attackers; legal_defenders } ->
          if List.is_empty eligible_attackers || List.is_empty legal_defenders
          then None
          else
            Some
              (candidate_moves_for_prompt
                 ~is_root:true
                 ~max_actions:config.max_root_actions
                 ~persona
                 ~ledger
                 ~observer
                 ~seat:observer
                 ~view:root_view
                 prompt)
      in
      match raw_moves_opt with
      | None ->
        { state =
            Immediate
              (fallback_decision
                 ~validator_engine:engine
                 ~root_view
                 ~observer
                 ~persona
                 ~ledger
                 ~prompt
                 ())
        }
      | Some raw_moves ->
        let root_belief = Bot_belief.infer root_view in
        let root_public_seen_names =
          Cr_engine.Inspect.public_seen_card_names engine ~observer
        in
        let base_seed = deterministic_root_seed root_view prompt in
        let root_rng = Splittable_random.of_int base_seed in
        let check_seed = Splittable_random.int root_rng ~lo:1 ~hi:1_000_000_000 in
        let det_check =
          Bot_determinizer.determinize
            ~engine
            ~observer
            ~seed:check_seed
            ~view:root_view
            ~belief:root_belief
            ~public_seen_names:root_public_seen_names
            ()
        in
        let validated_moves =
          validate_root_moves
            ~det_check
            ~observer
            ~ledger
            ~view:root_view
            ~prompt
            ~max_legal:config.max_root_actions
            raw_moves
        in
        (* Only take the zero-iteration lethal shortcut for pact-compliant attacks; any
           pact-restricted attack must prove an actual engine-confirmed terminal victory
           inside SO-ISMCTS (e.g. Teferi's Protection prevents damage despite low life). *)
        let certain_lethal_opt =
          match prompt with
          | Declare_attackers _ ->
            List.find validated_moves ~f:(fun m ->
              Float.(m.prior_score >= 4500.0 && m.policy_bias >= 0.0))
          | Priority _ | Declare_blockers _ | Choose_options _ -> None
        in
        (match certain_lethal_opt, validated_moves with
         | Some winning_move, _ ->
           { state =
               Immediate
                 { Search_result.action = winning_move.action
                 ; used_search = false
                 ; iterations_run = 0
                 ; root_stats = []
                 }
           }
         | None, [] ->
           { state =
               Immediate
                 (fallback_decision
                    ~validator_engine:det_check
                    ~root_view
                    ~observer
                    ~persona
                    ~ledger
                    ~prompt
                    ())
           }
         | None, [ sole ] ->
           { state =
               Immediate
                 { Search_result.action = sole.action
                 ; used_search = false
                 ; iterations_run = 0
                 ; root_stats = []
                 }
           }
         | None, root_moves ->
           let root_node : node =
             { edges =
                 List.fold root_moves ~init:Action_key.Map.empty ~f:(fun acc m ->
                   Map.set
                     acc
                     ~key:m.key
                     ~data:
                       { key = m.key
                       ; label = m.label
                       ; prior_score = m.prior_score
                       ; policy_bias = m.policy_bias
                       ; visits = 0
                       ; avail_visits = 0
                       ; terminal_wins = zero_win_counts
                       ; value_sum = zero_value_vec
                       ; children_by_seat = Seat.Map.empty
                       })
             }
           in
           { state =
               Running
                 { config
                 ; engine
                 ; observer
                 ; persona
                 ; ledger
                 ; prompt
                 ; root_view
                 ; root_belief
                 ; root_public_seen_names
                 ; root_rng
                 ; start_turn = root_view.turn
                 ; start_turn_id = Cr_engine.Inspect.turn_id engine
                 ; root_moves
                 ; root_node
                 ; iters_done = 0
                 }
           }))
  ;;

  let is_done t =
    match t.state with
    | Immediate _ -> true
    | Running r -> r.iters_done >= r.config.iterations
  ;;

  let run_one_iteration r =
    let ensure_edges_and_bump_avail (n : node) (moves : candidate_move list) =
      List.map moves ~f:(fun m ->
        let e =
          match Map.find n.edges m.key with
          | Some existing ->
            existing.avail_visits <- existing.avail_visits + 1;
            existing
          | None ->
            let fresh =
              { key = m.key
              ; label = m.label
              ; prior_score = m.prior_score
              ; policy_bias = m.policy_bias
              ; visits = 0
              ; avail_visits = 1
              ; terminal_wins = zero_win_counts
              ; value_sum = zero_value_vec
              ; children_by_seat = Seat.Map.empty
              }
            in
            n.edges <- Map.set n.edges ~key:m.key ~data:fresh;
            fresh
        in
        e, m)
    in
    let rec descend
      (det : Cr_engine.t)
      (cur_node : node)
      ~(cur_seat : Seat.t)
      ~(cur_prompt : Action.Prompt_kind.t)
      ~(moves_opt : candidate_move list option)
      ~depth
      ~path_edges
      : float Seat.Map.t * Seat.t option * edge list
      =
      let moves =
        match moves_opt with
        | Some ms -> ms
        | None ->
          let view = Cr_engine.project_for_seat det cur_seat in
          candidate_moves_for_prompt
            ~is_root:false
            ~max_actions:r.config.max_internal_actions
            ~persona:r.persona
            ~ledger:r.ledger
            ~observer:r.observer
            ~seat:cur_seat
            ~view
            cur_prompt
      in
      let avail = ensure_edges_and_bump_avail cur_node moves in
      (* Never credit an illegal/rejected edge: try unvisited edges first, then UCB1
         edges, skipping any edge rejected by [Cr_engine.apply_action]. *)
      let rec try_unvisited = function
        | [] -> `None_legal
        | (chosen_edge, chosen_move) :: rest ->
          (match Cr_engine.apply_action det cur_seat chosen_move.action with
           | Ok () -> `Expanded chosen_edge
           | Error _ -> try_unvisited rest)
      in
      let unvisited = List.filter avail ~f:(fun (e, _) -> e.visits = 0) in
      match try_unvisited unvisited with
      | `Expanded chosen_edge ->
        let leaf_vec, winner =
          run_rollout
            det
            ~observer:r.observer
            ~persona:r.persona
            ~ledger:r.ledger
            ~start_turn:r.start_turn
            ~start_turn_id:r.start_turn_id
            ~max_plies:r.config.max_rollout_plies
        in
        leaf_vec, winner, chosen_edge :: path_edges
      | `None_legal ->
        let visited_avail = List.filter avail ~f:(fun (e, _) -> e.visits > 0) in
        let rec try_ucb remaining =
          match
            select_ucb_edge
              ~exploration_c:r.config.exploration_c
              ~acting_seat:cur_seat
              remaining
          with
          | None -> `None_legal
          | Some (chosen_edge, chosen_move) ->
            (match Cr_engine.apply_action det cur_seat chosen_move.action with
             | Ok () -> `Selected chosen_edge
             | Error _ ->
               let rest =
                 List.filter remaining ~f:(fun (e, _) ->
                   not (Action_key.equal e.key chosen_edge.key))
               in
               try_ucb rest)
        in
        (match try_ucb visited_avail with
         | `None_legal ->
           (* Every candidate edge was illegal in this determinization: recover via
              [Cr_engine.fallback_action] without crediting any rejected edge. *)
           let ok =
             Result.is_ok
               (Cr_engine.apply_action
                  det
                  cur_seat
                  (Cr_engine.fallback_action det cur_prompt))
           in
           let leaf_vec, winner =
             if not ok
             then evaluate_leaf det ~observer:r.observer ~start_turn_id:r.start_turn_id
             else
               run_rollout
                 det
                 ~observer:r.observer
                 ~persona:r.persona
                 ~ledger:r.ledger
                 ~start_turn:r.start_turn
                 ~start_turn_id:r.start_turn_id
                 ~max_plies:r.config.max_rollout_plies
           in
           leaf_vec, winner, path_edges
         | `Selected chosen_edge ->
           let path' = chosen_edge :: path_edges in
           if depth + 1 >= r.config.max_tree_depth
           then (
             let leaf_vec, winner =
               run_rollout
                 det
                 ~observer:r.observer
                 ~persona:r.persona
                 ~ledger:r.ledger
                 ~start_turn:r.start_turn
                 ~start_turn_id:r.start_turn_id
                 ~max_plies:r.config.max_rollout_plies
             in
             leaf_vec, winner, path')
           else (
             match advance_past_talk det ~guard:32 with
             | `Finished outcome ->
               let v, w =
                 outcome_value_and_winner ~start_turn_id:r.start_turn_id det outcome
               in
               v, w, path'
             | `Halted ->
               let v, w =
                 evaluate_leaf det ~observer:r.observer ~start_turn_id:r.start_turn_id
               in
               v, w, path'
             | `Decision (next_seat, next_prompt) ->
               let next_node =
                 match Map.find chosen_edge.children_by_seat next_seat with
                 | Some cn -> cn
                 | None ->
                   let cn = { edges = Action_key.Map.empty } in
                   chosen_edge.children_by_seat
                   <- Map.set chosen_edge.children_by_seat ~key:next_seat ~data:cn;
                   cn
               in
               descend
                 det
                 next_node
                 ~cur_seat:next_seat
                 ~cur_prompt:next_prompt
                 ~moves_opt:None
                 ~depth:(depth + 1)
                 ~path_edges:path'))
    in
    let det_seed = Splittable_random.int r.root_rng ~lo:1 ~hi:1_000_000_000 in
    let det =
      Bot_determinizer.determinize
        ~engine:r.engine
        ~observer:r.observer
        ~seed:det_seed
        ~view:r.root_view
        ~belief:r.root_belief
        ~public_seen_names:r.root_public_seen_names
        ()
    in
    let leaf_vec, winner, visited_edges =
      descend
        det
        r.root_node
        ~cur_seat:r.observer
        ~cur_prompt:r.prompt
        ~moves_opt:(Some r.root_moves)
        ~depth:0
        ~path_edges:[]
    in
    List.iter visited_edges ~f:(fun e ->
      e.visits <- e.visits + 1;
      e.terminal_wins <- add_terminal_win e.terminal_wins winner;
      e.value_sum <- add_value_vec e.value_sum leaf_vec);
    r.iters_done <- r.iters_done + 1
  ;;

  let step_batch t ~max_iters =
    match t.state with
    | Immediate _ -> ()
    | Running r ->
      let to_run = Int.min (Int.max 0 max_iters) (r.config.iterations - r.iters_done) in
      for _ = 1 to to_run do
        run_one_iteration r
      done
  ;;

  let finish t : Search_result.t =
    match t.state with
    | Immediate res -> res
    | Running r ->
      let move_by_key =
        List.fold r.root_moves ~init:Action_key.Map.empty ~f:(fun acc m ->
          Map.set acc ~key:m.key ~data:m)
      in
      let root_edge_list =
        Map.data r.root_node.edges
        |> List.filter_map ~f:(fun e ->
          Option.map (Map.find move_by_key e.key) ~f:(fun m -> e, m))
      in
      let mean_for_observer e =
        if e.visits = 0
        then Float.neg_infinity
        else value_for_seat e.value_sum r.observer /. Float.of_int e.visits
      in
      let best =
        List.max_elt root_edge_list ~compare:(fun (e1, _) (e2, _) ->
          let win1 = is_proven_terminal_win ~acting_seat:r.observer e1 in
          let win2 = is_proven_terminal_win ~acting_seat:r.observer e2 in
          let cw = Bool.compare win1 win2 in
          if cw <> 0
          then cw
          else if win1 && win2
          then (
            (* When multiple moves win immediately, prefer pact-compliant moves first,
               then highest heuristic prior (so immediate lethal beats extra land drops). *)
            let cp = Float.compare e1.policy_bias e2.policy_bias in
            if cp <> 0
            then cp
            else (
              let c_pr = Float.compare e1.prior_score e2.prior_score in
              if c_pr <> 0 then c_pr else Int.compare e1.visits e2.visits))
          else (
            let score_mean e =
              if e.visits = 0
              then Float.neg_infinity
              else mean_for_observer e +. effective_policy_bias ~acting_seat:r.observer e
            in
            let c1 = Int.compare e1.visits e2.visits in
            if c1 <> 0
            then c1
            else (
              let c2 = Float.compare (score_mean e1) (score_mean e2) in
              if c2 <> 0
              then c2
              else (
                let c3 = Float.compare e1.prior_score e2.prior_score in
                if c3 <> 0 then c3 else Action_key.compare e1.key e2.key))))
      in
      let stats =
        root_edge_list
        |> List.sort ~compare:(fun (e1, _) (e2, _) ->
          let c = Int.compare e2.visits e1.visits in
          if c <> 0 then c else Action_key.compare e1.key e2.key)
        |> List.map ~f:(fun (e, _) ->
          let mean =
            if e.visits = 0
            then 0.0
            else value_for_seat e.value_sum r.observer /. Float.of_int e.visits
          in
          e.label, e.visits, mean)
      in
      (match best with
       | Some (_, chosen_move) ->
         { Search_result.action = chosen_move.action
         ; used_search = true
         ; iterations_run = r.iters_done
         ; root_stats = stats
         }
       | None ->
         fallback_decision
           ~validator_engine:r.engine
           ~root_view:r.root_view
           ~observer:r.observer
           ~persona:r.persona
           ~ledger:r.ledger
           ~prompt:r.prompt
           ())
  ;;
end

let search
  ?(config = Config.default)
  ?observer_view
  ~(engine : Cr_engine.t)
  ~(observer : Seat.t)
  ~(persona : Heuristic_agent.Persona.t)
  ~(ledger : Table_talk.Social_ledger.t)
  ~(prompt : Action.Prompt_kind.t)
  ()
  : Search_result.t
  =
  let session =
    Session.create ~config ?observer_view ~engine ~observer ~persona ~ledger ~prompt ()
  in
  Session.step_batch session ~max_iters:config.iterations;
  Session.finish session
;;

module For_testing = struct
  let outcome_value_and_winner = outcome_value_and_winner
end

open! Core
open Async
open Quadrille_protocol

module Persona = struct
  type t =
    | Politician
    | Aggro_police
    | Stack_watcher
    | Ramp_value
  [@@deriving sexp, compare, equal, enumerate]

  let to_string = function
    | Politician -> "politician"
    | Aggro_police -> "aggro_police"
    | Stack_watcher -> "stack_watcher"
    | Ramp_value -> "ramp_value"
  ;;

  let of_string s =
    match String.lowercase (String.strip s) with
    | "politician" -> Some Politician
    | "aggro" | "aggro_police" -> Some Aggro_police
    | "control" | "stack_watcher" -> Some Stack_watcher
    | "ramp" | "ramp_value" -> Some Ramp_value
    | _ -> None
  ;;

  let system_prompt_blurb = function
    | Politician ->
      "Voice: smooth deal-maker. Trade favors, pitch concrete bargains, and stay friendly \
       until the moment you pivot for the win."
    | Aggro_police ->
      "Voice: blunt brawler. Call out whoever is ramping unchecked, reward players who \
       remove blockers, and press combat pressure."
    | Stack_watcher ->
      "Voice: quiet, calculating control mage. Speak rarely and concisely; make opponents \
       guess what your untapped mana represents."
    | Ramp_value ->
      "Voice: understated builder. Keep a low profile, calmly point out scary permanents \
       on other boards, and deploy big threats cleanly."
  ;;
end

let policy_params_of_persona (persona : Persona.t) : Bot_planner.Policy_params.t =
  match persona with
  | Politician ->
    { counterspell_threshold = 34.0
    ; hold_interaction_weight = 0.85
    ; commander_priority_bonus = 22.0
    ; ramp_priority_bonus = 10.0
    ; aggression = 0.95
    ; crackback_caution = 1.15
    ; use_analytical_risk = true
    }
  | Aggro_police ->
    { counterspell_threshold = 38.0
    ; hold_interaction_weight = 0.5
    ; commander_priority_bonus = 28.0
    ; ramp_priority_bonus = 8.0
    ; aggression = 1.25
    ; crackback_caution = 0.85
    ; use_analytical_risk = true
    }
  | Stack_watcher ->
    { counterspell_threshold = 28.0
    ; hold_interaction_weight = 1.45
    ; commander_priority_bonus = 20.0
    ; ramp_priority_bonus = 10.0
    ; aggression = 0.85
    ; crackback_caution = 1.3
    ; use_analytical_risk = true
    }
  | Ramp_value ->
    { counterspell_threshold = 35.0
    ; hold_interaction_weight = 0.8
    ; commander_priority_bonus = 24.0
    ; ramp_priority_bonus = 18.0
    ; aggression = 0.95
    ; crackback_caution = 1.1
    ; use_analytical_risk = true
    }
;;

let highest_threat_opponent (view : View.Seat_view.t) =
  Bot_state_eval.leader_opponent view
;;

let decide_sync
  ?(use_analytical_risk = true)
  ?(fast_combat = false)
  ~persona
  ~(ledger : Table_talk.Social_ledger.t)
  ~(view : View.Seat_view.t)
  ~(prompt : Action.Prompt_kind.t)
  ~retry_error
  ()
  : Action.t
  =
  let params =
    { (policy_params_of_persona persona) with use_analytical_risk }
  in
  match prompt with
  | Priority choices ->
    let chosen = Bot_planner.choose_priority_action ~params view ~ledger ~choices in
    (* If a previous attempt failed due to leave_open mana constraint, retry cleanly without it *)
    (match retry_error, chosen with
     | Some _, Choose_legal_index { index; mana_constraint = Some _ } ->
       Action.Choose_legal_index { index; mana_constraint = None }
     | Some _, _ -> Action.Pass { standing_yield = None }
     | None, _ -> chosen)
  | Declare_attackers { eligible_attackers; legal_defenders } ->
    if Option.is_some retry_error
    then Action.Declare_attackers []
    else (
      let hold_mana, _ = Bot_planner.reactive_mana_reservation view in
      let config : Bot_combat.Config.t =
        { Bot_combat.Config.default with
          aggression = params.aggression
        ; crackback_caution = params.crackback_caution
        ; hold_mana_for_interaction = hold_mana
        ; lookahead_blocker_node_budget =
            (if fast_combat
             then 60
             else Bot_combat.Config.default.lookahead_blocker_node_budget)
        }
      in
      let max_exact_attackers = if fast_combat then 5 else 8 in
      let total_blocker_budget = if fast_combat then 1_000 else 40_000 in
      Action.Declare_attackers
        (Bot_combat.solve_attackers
           ~config
           ~max_exact_attackers
           ~total_blocker_budget
           view
           ~ledger
           ~eligible_attackers
           ~legal_defenders))
  | Declare_blockers { incoming_attackers; eligible_blockers } ->
    if Option.is_some retry_error
    then Action.Declare_blockers []
    else if fast_combat
    then
      Action.Declare_blockers
        (Bot_combat.solve_blockers_detailed
           ~node_budget:250
           view
           ~defender:view.for_seat
           ~incoming_attackers
           ~eligible_blockers)
          .assignments
    else
      Action.Declare_blockers
        (Bot_combat.solve_blockers view ~incoming_attackers ~eligible_blockers)
  | Choose_options { header; min_choices; max_choices; options } ->
    if Option.is_some retry_error
    then (
      let n = Int.min min_choices (List.length options) in
      Action.Choose_option_indices (List.init n ~f:Fn.id))
    else
      Action.Choose_option_indices
        (Bot_planner.choose_options view ~header ~min_choices ~max_choices ~options)
;;

let normalize_ledger_for_seat (l : Table_talk.Social_ledger.t) ~seat =
  let opponents = Seat.opponents seat in
  let normalize_scores scores ~default =
    let without_self =
      List.filter scores ~f:(fun (s, _) -> not (Seat.equal s seat))
    in
    let missing =
      List.filter_map opponents ~f:(fun opp ->
        if List.Assoc.mem without_self opp ~equal:Seat.equal
        then None
        else Some (opp, default))
    in
    without_self @ missing
  in
  { l with
    trust_scores = normalize_scores l.trust_scores ~default:0.5
  ; threat_scores = normalize_scores l.threat_scores ~default:0.25
  ; grudges = List.filter l.grudges ~f:(fun (s, _) -> not (Seat.equal s seat))
  }
;;

let create_with_ledger_inspector ?name ?initial_ledger ~persona ()
  : Seat_agent.t * (unit -> Table_talk.Social_ledger.t option)
  =
  let agent_name =
    Option.value name ~default:(sprintf "heuristic:%s" (Persona.to_string persona))
  in
  let ledger_ref = ref initial_ledger in
  let my_seat_ref = ref Seat.Seat_0 in
  let on_seat_assigned ~game_id:_ ~seat ~deck_name:_ ~deck_primer:_ =
    my_seat_ref := seat;
    ledger_ref
    := Some
         (match initial_ledger with
          | Some l -> normalize_ledger_for_seat l ~seat
          | None -> Table_talk.Social_ledger.empty ~self:seat);
    return ()
  in
  let on_deal_agreed ~deal =
    ledger_ref
    := Option.map !ledger_ref ~f:(fun l -> Table_talk.Social_ledger.record_deal l deal)
  in
  let on_deal_status_changed ~deal ~culprit ~reason =
    ledger_ref
    := Option.map !ledger_ref ~f:(fun l ->
         Table_talk.Social_ledger.apply_deal_verdict
           l
           ~self:!my_seat_ref
           ~deal
           ~culprit
           ~reason)
  in
  let decide
    ~decision_id:_
    ~tier:_
    ~(view : View.Seat_view.t)
    ~(prompt : Action.Prompt_kind.t)
    ~retry_error
    =
    let ledger =
      match !ledger_ref with
      | Some l -> l
      | None -> Table_talk.Social_ledger.empty ~self:view.for_seat
    in
    let action = decide_sync ~persona ~ledger ~view ~prompt ~retry_error () in
    return (action, Seat_agent.Decision_meta.heuristic ())
  in
  let speak ~window_id:_ ~(trigger : Table_talk.Trigger.t) ~(view : View.Seat_view.t) ~max_chars =
    let submission, intent =
      match trigger with
      | Deal_reply { proposer; allow_counter = _; offer_text = _ } ->
        let trust =
          Option.value_map !ledger_ref ~default:0.5 ~f:(fun l ->
            Table_talk.Social_ledger.trust_of l proposer)
        in
        let top_threat = highest_threat_opponent view in
        let is_top_threat =
          Option.value_map top_threat ~default:false ~f:(Seat.equal proposer)
        in
        if Float.(trust >= 0.35) && not is_top_threat
        then (
          let p_str = Seat.to_string proposer in
          let text =
            match (view.turn + Seat.to_int proposer + Seat.to_int view.for_seat) mod 4 with
            | 0 -> sprintf "Agreed, %s—I'll honor this pact through T%d." p_str (view.turn + 1)
            | 1 -> sprintf "You've got a T%d deal, %s." view.turn p_str
            | 2 -> sprintf "Count me in, %s; truce stands until T%d." p_str (view.turn + 1)
            | _ -> sprintf "Accepted, %s—hands off for turn %d." p_str view.turn
          in
          ( Table_talk.Submission.Speak
              { text
              ; private_plan = Some "Accepting non-binding truce while focusing on table leader."
              }
          , Some (Table_talk.Deal_intent.Accept { proposer }) ))
        else
          ( Table_talk.Submission.Speak
              { text =
                  sprintf
                    "No deal on T%d, %s—your board and track record look too risky."
                    view.turn
                    (Seat.to_string proposer)
              ; private_plan = Some "Declining deal due to threat/low trust."
              }
          , Some (Table_talk.Deal_intent.Decline { proposer }) )
      | Start_of_turn { active } when Seat.equal active view.for_seat && view.turn mod 3 = 0 ->
        (match highest_threat_opponent view with
         | Some threat ->
           ( Table_talk.Submission.Speak
               { text =
                   sprintf
                     "%s is pulling ahead on board—anyone want to help keep them in check?"
                     (Seat.to_string threat)
               ; private_plan =
                   Some
                     (sprintf
                        "Deflect table aggro onto %s while building my own board."
                        (Seat.to_string threat))
               }
           , Some Table_talk.Deal_intent.Banter )
         | None -> Silent, None)
      | Attack_bargaining { attacker }
        when (not (Seat.equal attacker view.for_seat))
             && Persona.equal persona Politician
             && view.turn >= 3 ->
        (match highest_threat_opponent view with
         | Some threat when not (Seat.equal threat attacker) ->
           let text =
             sprintf
               "Swing at %s instead of me this turn and I'll leave your board alone next cycle."
               (Seat.to_string threat)
           in
           ( Table_talk.Submission.Speak
               { text
               ; private_plan =
                   Some "Non-binding truce pitch; will still wipe if they overextend."
               }
           , Some
               (Table_talk.Deal_intent.Propose
                  { to_seat = Some attacker
                  ; kind = Dont_attack_me
                  ; summary = sprintf "Don't attack %s this turn" (Seat.to_string view.for_seat)
                  ; duration_turns = 1
                  }) )
         | _ -> Silent, None)
      | High_leverage_stack { caster; spell_name } when not (Seat.equal caster view.for_seat) ->
        let my_summary =
          List.find view.players ~f:(fun p -> Seat.equal p.seat view.for_seat)
        in
        let open_mana =
          Option.value_map my_summary ~default:0 ~f:(fun p -> p.open_mana_sources)
        in
        let has_counter =
          List.exists view.my_hand ~f:(fun c ->
            Bot_state_eval.Card_role.equal
              (Bot_state_eval.Card_role.classify_oracle c.oracle)
              Counterspell)
        in
        if Persona.equal persona Stack_watcher && open_mana >= 2 && not has_counter
        then
          ( Table_talk.Submission.Speak
              { text =
                  sprintf
                    "Bold move casting %s into my open mana—does anyone else have an answer first?"
                    spell_name
              ; private_plan =
                  Some "BLUFF: I do not hold Counterspell; baiting another seat to spend removal."
              }
          , Some Table_talk.Deal_intent.Banter )
        else if has_counter
        then
          ( Table_talk.Submission.Speak
              { text =
                  sprintf
                    "I can stop %s if the table agrees not to swing at me next turn."
                    spell_name
              ; private_plan = Some "Holding real Counterspell; fishing for a free turn."
              }
          , Some
              (Table_talk.Deal_intent.Propose
                 { to_seat = None
                 ; kind = Dont_attack_me
                 ; summary = sprintf "Spare %s next turn if %s is countered" (Seat.to_string view.for_seat) spell_name
                 ; duration_turns = 1
                 }) )
        else Silent, None
      | _ -> Silent, None
    in
    let submission = Table_talk.Submission.sanitize ~max_chars submission in
    return ({ Seat_agent.Speak_result.submission; intent } : Seat_agent.Speak_result.t)
  in
  let on_game_over ~game_id:_ ~outcome:_ = return () in
  let agent : Seat_agent.t =
    { name = agent_name
    ; on_seat_assigned
    ; decide
    ; speak
    ; on_deal_agreed
    ; on_deal_status_changed
    ; on_game_over
    }
  in
  agent, fun () -> !ledger_ref
;;

let create ?name ?initial_ledger ~persona () : Seat_agent.t =
  fst (create_with_ledger_inspector ?name ?initial_ledger ~persona ())
;;

let decide_opening_hand
  ?known_deck
  ?bottomed_cards
  ?next_mulligan_free
  (view : View.Seat_view.t)
  ~mulligans_taken
  ~bottom_if_keep
  ~can_mulligan
  ~hand_card_ids
  stage
  : Action.t
  =
  Bot_mulligan.decide_opening_hand
    ?known_deck
    ?bottomed_cards
    ?next_mulligan_free
    view
    ~mulligans_taken
    ~bottom_if_keep
    ~can_mulligan
    ~hand_card_ids
    stage
;;

module For_testing = struct
  let create_with_ledger_inspector = create_with_ledger_inspector
end

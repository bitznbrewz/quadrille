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

let threat_score (view : View.Seat_view.t) seat =
  match List.find view.players ~f:(fun p -> Seat.equal p.seat seat) with
  | None -> -1000
  | Some p ->
    if not p.alive
    then -1000
    else (
      let board_power =
        List.sum (module Int) view.battlefield ~f:(fun perm ->
          if Seat.equal perm.controller seat && Card.Oracle_card.is_creature perm.oracle
          then Card.Permanent_view.effective_power perm * 2
          else if Seat.equal perm.controller seat
          then 1
          else 0)
      in
      board_power + (p.hand_count * 2) + (p.life / 4))
;;

let highest_threat_opponent (view : View.Seat_view.t) =
  Seat.opponents view.for_seat
  |> List.filter ~f:(fun s ->
       List.exists view.players ~f:(fun p -> Seat.equal p.seat s && p.alive))
  |> List.max_elt ~compare:(fun a b ->
       Int.compare (threat_score view a) (threat_score view b))
;;

let score_choice (view : View.Seat_view.t) (persona : Persona.t) (choice : Action.Legal_choice.t) =
  match choice with
  | Pass -> 0
  | Play_land _ -> 100
  | Special_action { action = `Suspend _; _ } -> 55
  | Special_action { action = `Foretell; _ } -> 30
  | Cast_spell { card_name; from_command_zone; effective_mana_value; target; _ } ->
    let my_creatures =
      List.count view.battlefield ~f:(fun p ->
        Seat.equal p.controller view.for_seat && Card.Oracle_card.is_creature p.oracle)
    in
    let opp_creatures =
      List.count view.battlefield ~f:(fun p ->
        (not (Seat.equal p.controller view.for_seat))
        && Card.Oracle_card.is_creature p.oracle)
    in
    if String.equal card_name "Sol Ring"
       || String.equal card_name "Arcane Signet"
       || String.equal card_name "Mind Stone"
       || String.equal card_name "Gruul Signet"
    then 95
    else if String.equal card_name "Counterspell"
    then (
      match target with
      | Some (Stack_item sid) ->
        (match
           List.find view.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id sid)
         with
         | Some s
           when String.equal s.card_name "Supreme Verdict"
                || String.equal s.card_name "Damnation"
                || String.equal s.card_name "Overrun" -> 92
         | Some _ -> if Persona.equal persona Stack_watcher then 65 else 45
         | None -> -10)
      | _ -> -10)
    else if String.equal card_name "Supreme Verdict" || String.equal card_name "Damnation"
    then if opp_creatures >= my_creatures + 2 then 88 else -20
    else if String.is_prefix card_name ~prefix:"Activate:"
            && List.exists
                 [ "Vivi Ornitier"; "Tap an artifact: Add"; "Choose a player to add"
                 ; "Sacrifice: Add "; "Equip {0}"; "Switch power and toughness"; "Remove from combat"
                 ; "Ghost Town"; "Tap another artifact or creature"; "Tap a creature: Add"
                 ]
                 ~f:(fun substring -> String.is_substring card_name ~substring)
    then -10
    else if String.equal card_name "Overrun" || String.equal card_name "Heroic Charge"
    then if my_creatures >= 2 && Phase.is_main view.phase then 84 else -10
    else (
      let target_bonus =
        match target with
        | Some (Permanent pid) ->
          (match
             List.find view.battlefield ~f:(fun p ->
               Ids.Card_instance_id.equal p.instance_id pid)
           with
           | Some p ->
             let cmd_bonus = if p.is_commander then 18 else 0 in
             let pt = Card.Permanent_view.effective_power p * 3 in
             if Card.Oracle_card.is_creature p.oracle then 25 + pt + cmd_bonus else 12
           | None -> 0)
        | Some (Player opp) ->
          (match List.find view.players ~f:(fun p -> Seat.equal p.seat opp) with
           | Some p when p.life <= 8 -> 70
           | _ -> 18)
        | _ -> 0
      in
      let cmd_bonus = if from_command_zone then 22 else 0 in
      let persona_bonus =
        match persona with
        | Aggro_police -> if from_command_zone then 10 else 4
        | Ramp_value -> effective_mana_value * 2
        | Stack_watcher -> if List.is_empty view.stack then 0 else 8
        | Politician -> 3
      in
      20 + (effective_mana_value * 5) + cmd_bonus + target_bonus + persona_bonus)
;;

let choose_priority_action (view : View.Seat_view.t) persona choices =
  let indexed = List.mapi choices ~f:(fun i c -> i, c, score_choice view persona c) in
  let best_idx, best_choice, best_score =
    List.fold indexed ~init:(0, Action.Legal_choice.Pass, 0) ~f:(fun acc ((_, _, s) as cur) ->
      let _, _, acc_s = acc in
      if s > acc_s then cur else acc)
  in
  match best_choice with
  | Pass when best_score <= 0 ->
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
      if Persona.equal persona Stack_watcher
         && List.exists view.my_hand ~f:(fun c -> String.equal c.oracle.name "Counterspell")
         && not (match best_choice with
                 | Cast_spell { card_name; _ } -> String.equal card_name "Counterspell"
                 | _ -> false)
      then Some ({ leave_open = [ Card.Color.U; Card.Color.U ] } : Action.Mana_constraint.t)
      else None
    in
    let _ = best_idx in
    (* Only apply leave_open if we actually have enough mana; if engine rejects, retry drops it *)
    Action.Choose_legal_index { index = best_idx; mana_constraint }
;;

let choose_attackers (view : View.Seat_view.t) eligible_attackers legal_defenders =
  let best_def =
    List.max_elt legal_defenders ~compare:(fun a b ->
      Int.compare (threat_score view a) (threat_score view b))
  in
  match best_def with
  | None -> Action.Declare_attackers []
  | Some defender ->
    let def_blockers =
      List.filter view.battlefield ~f:(fun p ->
        Seat.equal p.controller defender
        && Card.Oracle_card.is_creature p.oracle
        && not p.tapped)
    in
    let max_ground_blocker_pow =
      List.fold def_blockers ~init:0 ~f:(fun acc b ->
        Int.max acc (Card.Permanent_view.effective_power b))
    in
    let attacks =
      List.filter_map eligible_attackers ~f:(fun aid ->
        match
          List.find view.battlefield ~f:(fun p ->
            Ids.Card_instance_id.equal p.instance_id aid)
        with
        | None -> None
        | Some atk ->
          let is_evasive =
            List.mem atk.oracle.keywords Flying ~equal:Card.Keyword.equal
            && not
                 (List.exists def_blockers ~f:(fun b ->
                    List.mem b.oracle.keywords Flying ~equal:Card.Keyword.equal
                    || List.mem b.oracle.keywords Reach ~equal:Card.Keyword.equal))
          in
          let is_favorable =
            is_evasive
            || List.is_empty def_blockers
            || Card.Permanent_view.effective_toughness atk > max_ground_blocker_pow
            || List.mem atk.oracle.keywords First_strike ~equal:Card.Keyword.equal
            || List.mem atk.oracle.keywords Trample ~equal:Card.Keyword.equal
            || List.length eligible_attackers >= List.length def_blockers + 1
          in
          if is_favorable
          then Some ({ attacker = aid; defender } : Action.Attack_assignment.t)
          else None)
    in
    Action.Declare_attackers attacks
;;

let choose_blockers (view : View.Seat_view.t) incoming_attackers eligible_blockers =
  let attackers =
    List.filter_map incoming_attackers ~f:(fun aid ->
      List.find view.battlefield ~f:(fun p ->
        Ids.Card_instance_id.equal p.instance_id aid))
    |> List.sort ~compare:(fun a b ->
         Int.descending
           (Card.Permanent_view.effective_power a + if a.is_commander then 4 else 0)
           (Card.Permanent_view.effective_power b + if b.is_commander then 4 else 0))
  in
  let avail = ref eligible_blockers in
  let blocks =
    List.filter_map attackers ~f:(fun atk ->
      let atk_flying = List.mem atk.oracle.keywords Flying ~equal:Card.Keyword.equal in
      let candidate =
        List.find !avail ~f:(fun bid ->
          match
            List.find view.battlefield ~f:(fun p ->
              Ids.Card_instance_id.equal p.instance_id bid)
          with
          | None -> false
          | Some blk ->
            let can_reach =
              (not atk_flying)
              || List.mem blk.oracle.keywords Flying ~equal:Card.Keyword.equal
              || List.mem blk.oracle.keywords Reach ~equal:Card.Keyword.equal
            in
            let good_block =
              Card.Permanent_view.effective_power blk
              >= Card.Permanent_view.effective_toughness atk
              || List.mem blk.oracle.keywords Deathtouch ~equal:Card.Keyword.equal
              || atk.is_commander
              || Card.Permanent_view.effective_power atk >= 5
            in
            can_reach && good_block)
      in
      match candidate with
      | None -> None
      | Some bid ->
        avail
        := List.filter !avail ~f:(fun id -> not (Ids.Card_instance_id.equal id bid));
        Some ({ blocker = bid; attacker = atk.instance_id } : Action.Block_assignment.t))
  in
  Action.Declare_blockers blocks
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
  let decide ~decision_id:_ ~tier:_ ~view ~(prompt : Action.Prompt_kind.t) ~retry_error =
    let action =
      match prompt with
      | Priority choices ->
        let chosen = choose_priority_action view persona choices in
        (* If a previous attempt failed due to leave_open mana constraint, retry cleanly without it *)
        (match retry_error, chosen with
         | Some _, Choose_legal_index { index; mana_constraint = Some _ } ->
           Action.Choose_legal_index { index; mana_constraint = None }
         | Some _, _ -> Action.Pass { standing_yield = None }
         | None, _ -> chosen)
      | Declare_attackers { eligible_attackers; legal_defenders } ->
        if Option.is_some retry_error
        then Action.Declare_attackers []
        else choose_attackers view eligible_attackers legal_defenders
      | Declare_blockers { incoming_attackers; eligible_blockers } ->
        if Option.is_some retry_error
        then Action.Declare_blockers []
        else choose_blockers view incoming_attackers eligible_blockers
      | Choose_options { header; min_choices; max_choices; options } ->
        (* Take the first available matches even though failing to find is legal. *)
        let count =
          if min_choices = 0 && String.equal header Action.Prompt_kind.multi_card_search_header
          then max_choices
          else min_choices
        in
        let n = Int.min count (List.length options) in
        let suggested = Action.Prompt_kind.suggested_options ~min_choices ~max_choices options in
        Action.Choose_option_indices (Option.value suggested ~default:(List.init n ~f:Fn.id))
    in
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
          List.exists view.my_hand ~f:(fun c -> String.equal c.oracle.name "Counterspell")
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
  (view : View.Seat_view.t)
  ~mulligans_taken
  ~bottom_if_keep:_
  ~can_mulligan
  ~hand_card_ids
  stage
  : Action.t
  =
  let oracle_by_id =
    List.fold
      view.my_hand
      ~init:Ids.Card_instance_id.Map.empty
      ~f:(fun acc (c : View.Hand_card_view.t) ->
        Map.set acc ~key:c.instance_id ~data:c.oracle)
  in
  let indexed =
    List.mapi hand_card_ids ~f:(fun idx card_id ->
      idx, card_id, Map.find oracle_by_id card_id)
  in
  match stage with
  | `Keep_or_mull ->
    let land_count =
      List.count indexed ~f:(fun (_, _, oracle_opt) ->
        Option.value_map oracle_opt ~default:false ~f:Card.Oracle_card.is_land)
    in
    let has_early_play =
      List.exists indexed ~f:(fun (_, _, oracle_opt) ->
        match oracle_opt with
        | None -> false
        | Some o -> (not (Card.Oracle_card.is_land o)) && Card.Oracle_card.mana_value o <= 3)
    in
    let should_keep =
      (land_count >= 2 && land_count <= 5 && has_early_play)
      || mulligans_taken >= 2
      || not can_mulligan
    in
    Action.Choose_option_indices [ (if should_keep then 0 else 1) ]
  | `Bottom n ->
    let lands, nonlands =
      List.partition_map indexed ~f:(fun (idx, card_id, oracle_opt) ->
        match oracle_opt with
        | Some o when Card.Oracle_card.is_land o -> First (idx, card_id)
        | Some o -> Second (idx, card_id, Card.Oracle_card.mana_value o)
        | None -> Second (idx, card_id, 0))
    in
    let sorted_lands =
      List.sort lands ~compare:(fun (_, a) (_, b) -> Ids.Card_instance_id.compare a b)
    in
    let excess_land_count = Int.max 0 (List.length sorted_lands - 3) in
    let excess_lands = List.take sorted_lands excess_land_count in
    let kept_lands = List.drop sorted_lands excess_land_count in
    let sorted_nonlands =
      List.sort nonlands ~compare:(fun (_, id_a, mv_a) (_, id_b, mv_b) ->
        match Int.descending mv_a mv_b with
        | 0 -> Ids.Card_instance_id.compare id_a id_b
        | cmp -> cmp)
    in
    let candidates =
      List.map excess_lands ~f:fst
      @ List.map sorted_nonlands ~f:(fun (idx, _, _) -> idx)
      @ List.map kept_lands ~f:fst
    in
    let chosen = List.take candidates (Int.min n (List.length candidates)) in
    Action.Choose_option_indices chosen
;;

module For_testing = struct
  let create_with_ledger_inspector = create_with_ledger_inspector
end

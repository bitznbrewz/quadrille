open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Async
open Quadrille_protocol
open Quadrille_rules

module Match_result = struct
  type t =
    { game_id : Ids.Game_id.t
    ; seed : int
    ; decks : (Seat.t * string) list
    ; outcome : Event.Game_outcome.t
    ; stats : Engine_intf.Engine_stats.t
    ; events : Event.t list
    ; wall_clock_ms : float
    ; replay_journal : Replay_journal.t
    }
  [@@deriving sexp, yojson]

  (* The journal predates simultaneous elimination. An empty survivor
     list distinguishes it from actually reaching the turn limit. *)
  type draw_reason = Turn_limit | No_survivors | Loop [@@deriving equal, sexp_of]

  let draw_reason game =
    match game.outcome with
    | Winner _ -> None
    | Draw_turn_limit { surviving_seats = []; _ } -> Some No_survivors
    | Draw_turn_limit _ -> Some Turn_limit
    | Draw_loop_detected _ -> Some Loop
  ;;

  let count_draws matches reason =
    List.count matches ~f:(fun game ->
      Option.exists (draw_reason game) ~f:(equal_draw_reason reason))
  ;;

  let describe_games matches ~label reason =
    let ids =
      List.filter_map matches ~f:(fun game ->
        if Option.exists (draw_reason game) ~f:(equal_draw_reason reason)
        then Some (sprintf "game %d (seed %d)" (Ids.Game_id.to_int game.game_id) game.seed)
        else None)
    in
    match ids with
    | [] -> None
    | _ -> Some (label ^ " " ^ String.concat ~sep:", " ids)
  ;;

  let loop_diagnostic matches =
    describe_games matches ~label:"Loop detector stopped" Loop
  ;;

  let no_survivors_diagnostic matches =
    describe_games matches ~label:"No players survived in" No_survivors
  ;;
end

module Batch_summary = struct
  type t =
    { games_played : int
    ; failed_games : int
    ; total_wall_clock_ms : float
    ; wins_by_deck : (string * int) list
    ; wins_by_seat : (Seat.t * int) list
    ; draws : int
    ; avg_turns : float
    ; avg_compression_ratio : float
    ; avg_decisions_per_game : float
    ; avg_planned_steps_per_game : float
    ; avg_utterances_per_game : float
    ; total_deals_agreed : int
    ; total_deals_honored : int
    ; total_deals_broken : int
    }
  [@@deriving sexp, yojson]

  let to_pretty_string t =
    let buf = Buffer.create 512 in
    let add fmt = ksprintf (Buffer.add_string buf) fmt in
    let games_per_sec =
      if Float.(t.total_wall_clock_ms > 0.0)
      then Float.of_int t.games_played /. (t.total_wall_clock_ms /. 1000.0)
      else 0.0
    in
    let games_per_hr = games_per_sec *. 3600.0 in
    add
      "=== COMMANDER POD BATCH SUMMARY (%d games%s in %.1f ms | %.2f games/sec | %.1f games/hr) ===\n"
      t.games_played
      (if t.failed_games > 0 then sprintf ", %d failed" t.failed_games else "")
      t.total_wall_clock_ms
      games_per_sec
      games_per_hr;
    add "Wins by Deck:\n";
    List.iter t.wins_by_deck ~f:(fun (name, wins) ->
      let pct =
        if t.games_played = 0
        then 0.0
        else 100.0 *. Float.of_int wins /. Float.of_int t.games_played
      in
      add "  %-30s %3d (%.1f%%)\n" name wins pct);
    add "Wins by Seat Order:\n";
    List.iter t.wins_by_seat ~f:(fun (seat, wins) ->
      let pct =
        if t.games_played = 0
        then 0.0
        else 100.0 *. Float.of_int wins /. Float.of_int t.games_played
      in
      add "  %-8s %3d (%.1f%%)\n" (Seat.to_string seat) wins pct);
    add "Draws (turn limit / no survivors / loop): %d\n" t.draws;
    add
      "Averages: %.2f turns/game | %.1f%% Tier-0 priority auto-pass compression | %.1f \
       agent decisions/game (%.1f batched from turn plans) | %.1f talk utterances/game\n"
      t.avg_turns
      (t.avg_compression_ratio *. 100.0)
      t.avg_decisions_per_game
      t.avg_planned_steps_per_game
      t.avg_utterances_per_game;
    add
      "Deals: %d agreed (honored=%d, broken=%d)\n"
      t.total_deals_agreed
      t.total_deals_honored
      t.total_deals_broken;
    Buffer.contents buf
  ;;
end

type active_turn_plan =
  { seat : Seat.t
  ; turn : int
  ; phase : Phase.t
  ; mutable remaining_steps : Action.Turn_plan_step.t list
  ; mutable awaiting_own_spell : Ids.Card_instance_id.t option
  ; mutable last_event_count : int
  }

let prompt_choice_count (prompt : Action.Prompt_kind.t) =
  match prompt with
  | Priority choices -> List.length choices
  | Declare_attackers { eligible_attackers; _ } -> List.length eligible_attackers
  | Declare_blockers { eligible_blockers; _ } -> List.length eligible_blockers
  | Choose_options { options; _ } -> List.length options
;;

let action_is_pass ~(prompt : Action.Prompt_kind.t) (action : Action.t) =
  match prompt, action with
  | Priority _, Pass _ -> true
  | Priority choices, Choose_legal_index { index; _ } ->
    (match List.nth choices index with
     | Some Action.Legal_choice.Pass -> true
     | _ -> false)
  | _ -> false
;;

let cast_card_id_of_action ~(prompt : Action.Prompt_kind.t) (action : Action.t) =
  match prompt, action with
  | Priority choices, Choose_legal_index { index; _ } ->
    (match List.nth choices index with
     | Some (Action.Legal_choice.Cast_spell { card_id; _ }) -> Some card_id
     | _ -> None)
  | _ -> None
;;

let event_interrupts_plan ~(plan_seat : Seat.t) (ev : Event.t) =
  match ev.payload with
  | Spell_cast { seat; _ } -> not (Seat.equal seat plan_seat)
  | Stack_countered _ | Stack_countered_with_source _ -> true
  | Permanent_destroyed { owner; _ } -> Seat.equal owner plan_seat
  | Player_eliminated _ -> true
  | Talk_spoken { utterance; _ } -> not (Seat.equal utterance.speaker plan_seat)
  | Card_drawn { seat; _ } -> Seat.equal seat plan_seat
  | Phase_changed _ | Turn_started _ -> true
  | _ -> false
;;

let rotate_alist ~offset alist =
  let arr = Array.of_list Seat.all in
  List.map alist ~f:(fun (seat, v) ->
    let rotated = arr.((Seat.to_int seat + offset) mod 4) in
    rotated, v)
;;

module Engine_kind = struct
  type t =
    | Cr_engine
  [@@deriving sexp_of, compare, equal, enumerate, yojson_of]

  let to_string = function
    | Cr_engine -> "cr"
  ;;

  let of_string_opt s =
    match String.lowercase (String.strip s) with
    | "cr" | "cr_engine" -> Some Cr_engine
    | _ -> None
  ;;

  let of_persisted_tag_opt s =
    match String.lowercase (String.strip s) with
    | "cr" | "cr_engine" | "core" | "core_engine" -> Some Cr_engine
    | _ -> None
  ;;

  let t_of_sexp sexp =
    match sexp with
    | Sexp.Atom s ->
      (match of_persisted_tag_opt s with
       | Some t -> t
       | None -> of_sexp_error "Engine_kind.t_of_sexp: unknown engine kind" sexp)
    | Sexp.List _ -> of_sexp_error "Engine_kind.t_of_sexp: atom expected" sexp
  ;;

  let t_of_yojson json =
    match json with
    | `List [ `String s ] | `String s ->
      (match of_persisted_tag_opt s with
       | Some t -> t
       | None ->
         Ppx_yojson_conv_lib.Yojson_conv.of_yojson_error
           "Engine_kind.t_of_yojson: unknown engine kind"
           json)
    | _ ->
      Ppx_yojson_conv_lib.Yojson_conv.of_yojson_error
        "Engine_kind.t_of_yojson: expected [\"Cr_engine\"] or string"
        json
  ;;
end

module Make (E : Engine_intf.S) = struct
  let run_game
        ~game_id
        ~seed
        ?(max_turns = 25)
        ?(enable_talk = true)
        ?(extra_defs = String.Map.empty)
        ?(decision_timeout = Time_ns.Span.of_sec 30.0)
        ?(max_retries = 2)
        ?(live_log = false)
        ~decks
        ~agents
        ()
    =
    let fail reason = return (Error (sprintf "Game seed %d failed: %s" seed reason)) in
    match Seat.Map.of_alist agents with
    | `Duplicate_key s ->
      fail (sprintf "Duplicate agent for %s" (Seat.to_string s))
    | `Ok agent_map ->
      if List.exists Seat.all ~f:(fun s -> not (Map.mem agent_map s))
      then fail "Exactly 4 seat agents (Seat_0..Seat_3) must be provided"
      else (
        match E.create ~game_id ~seed ~max_turns ~enable_talk ~extra_defs ~decks () with
        | Error e -> fail e
        | Ok engine ->
          let start_time = Time_ns.now () in
          let recorder =
            Replay_journal.Recorder.create
              ~game_id
              ~seed
              ~max_turns
              ~enable_talk
              ~decks
              ()
          in
          if not (Map.is_empty extra_defs)
          then (
            let deduped =
              Map.data extra_defs
              |> List.fold
                   ~init:String.Map.empty
                   ~f:(fun acc (def : Cr_card_dsl.Card_def.t) ->
                     let key = Cr_card_dsl.normalize_name def.name in
                     if String.is_empty key then acc else Map.set acc ~key ~data:def)
              |> Map.to_alist ~key_order:`Increasing
            in
            Replay_journal.Recorder.set_extra_defs recorder deduped);
          let%bind () =
            Deferred.List.iter ~how:`Parallel Seat.all ~f:(fun seat ->
              let (agent : Seat_agent.t) = Map.find_exn agent_map seat in
              agent.on_seat_assigned
                ~game_id
                ~seat
                ~deck_name:(E.deck_name engine seat)
                ~deck_primer:(E.deck_primer engine seat))
          in
          let next_decision_id = ref (Ids.Decision_id.of_int 1) in
          let next_talk_id = ref (Ids.Talk_window_id.of_int 1) in
          let last_logged_ev = ref 0 in
          let active_plan : active_turn_plan option ref = ref None in
          let table_deal_ledger = ref (Table_talk.Social_ledger.empty ~self:Seat_0) in
          let deed_tracker = Event.Deed_tracker.create () in
          let flush_live_log () =
            if live_log
            then (
              let all = E.events engine in
              let newly = List.drop all !last_logged_ev in
              last_logged_ev := List.length all;
              List.iter newly ~f:(fun ev ->
                Option.iter
                  (Event.to_transcript_line ~reveal_private:true ev)
                  ~f:(fun line -> printf "%s\n%!" line)))
          in
          let notify_deal_status_changed ~deal ~culprit ~reason =
            E.record_audit_event
              engine
              (Deal_status_changed { deal; culprit; reason });
            List.iter Seat.all ~f:(fun s ->
              let (agent : Seat_agent.t) = Map.find_exn agent_map s in
              agent.on_deal_status_changed ~deal ~culprit ~reason)
          in
          let reconcile_table_deals () =
            if not (List.is_empty !table_deal_ledger.active_deals)
            then (
              let all_events = E.events engine in
              let max_seq, deeds = Event.Deed_tracker.advance deed_tracker all_events in
              let current_turn = (E.stats engine).turns_elapsed in
              let updated, changes =
                Table_talk.Social_ledger.reconcile_with_deeds
                  !table_deal_ledger
                  ~self:Seat_0
                  ~current_turn
                  ~max_seq
                  ~deeds
              in
              table_deal_ledger := updated;
              List.iter changes ~f:(fun (deal, culprit, reason) ->
                notify_deal_status_changed ~deal ~culprit ~reason))
          in
          let broadcast_deal ~proposer ~counterparty ~kind ~summary ~duration_turns ~turn =
            (* Reconcile existing active deals before adding the new one so any
               already-violated deal is judged promptly before new commitments land. *)
            reconcile_table_deals ();
            let already_active =
              List.exists !table_deal_ledger.active_deals ~f:(fun d ->
                Table_talk.Deal_status.equal d.status Active
                && Table_talk.Deal_kind.equal d.kind kind
                && ((Seat.equal d.proposer proposer
                     && Seat.equal d.counterparty counterparty)
                    || (Seat.equal d.proposer counterparty
                        && Seat.equal d.counterparty proposer)))
            in
            if not already_active
            then (
              (* Advance incremental deed cursor once so stack_casters and max_seq are
                 up to date, then stamp [created_seq] once on the new deal. *)
              let created_seq, _ = Event.Deed_tracker.advance deed_tracker (E.events engine) in
              let dur = Int.clamp_exn duration_turns ~min:1 ~max:3 in
              let stamped_deal : Table_talk.Deal_entry.t =
                { proposer
                ; counterparty
                ; kind
                ; summary
                ; turn_made = turn
                ; expires_turn = turn + dur
                ; status = Active
                ; created_seq
                }
              in
              let updated_ledger, evicted =
                Table_talk.Social_ledger.record_deal_with_evicted
                  !table_deal_ledger
                  stamped_deal
              in
              table_deal_ledger := updated_ledger;
              List.iter evicted ~f:(fun ev_deal ->
                notify_deal_status_changed
                  ~deal:ev_deal
                  ~culprit:None
                  ~reason:"Evicted by active-deal cap");
              E.record_audit_event engine (Deal_agreed { deal = stamped_deal });
              List.iter Seat.all ~f:(fun s ->
                let (agent : Seat_agent.t) = Map.find_exn agent_map s in
                agent.on_deal_agreed ~deal:stamped_deal))
          in
          let is_seat_alive view seat =
            List.exists view.View.Seat_view.players ~f:(fun p ->
              Seat.equal p.seat seat && p.alive)
          in
          let ask_one_speaker trigger seat =
            let (agent : Seat_agent.t) = Map.find_exn agent_map seat in
            let window_id = !next_talk_id in
            next_talk_id := Ids.Talk_window_id.succ window_id;
            let view = E.project_for_seat engine seat in
            let%map res =
              match%map
                Clock_ns.with_timeout
                  decision_timeout
                  (agent.speak ~window_id ~trigger ~view ~max_chars:180)
              with
              | `Result s -> s
              | `Timeout -> Seat_agent.Speak_result.silent
            in
            view.turn, res
          in
          let canonical_move_text ~seat (intent : Table_talk.Deal_intent.t) =
            (* Keep canonical move lines to <= 4 words (< 3 trigrams) so
               [Table_talk.Submission.is_echo] never drops repeated turn-over-turn
               proposals or acceptances. *)
            match intent with
            | Propose { to_seat; kind; _ } ->
              sprintf
                "%s offers %s %s."
                (Seat.to_string seat)
                (Option.value_map to_seat ~default:"table" ~f:Seat.to_string)
                (Table_talk.Deal_kind.to_short_string kind)
            | Accept { proposer } ->
              sprintf "%s accepts %s's deal." (Seat.to_string seat) (Seat.to_string proposer)
            | Decline { proposer } ->
              sprintf "%s declines %s's deal." (Seat.to_string seat) (Seat.to_string proposer)
            | Counteroffer { to_seat; kind; _ } ->
              sprintf
                "%s counters %s %s."
                (Seat.to_string seat)
                (Seat.to_string to_seat)
                (Table_talk.Deal_kind.to_short_string kind)
            | Banter -> ""
          in
          let record_speaker_and_intent
                ~seat
                ~trigger
                (res : Seat_agent.Speak_result.t)
            =
            let sanitized = Table_talk.Submission.sanitize ~max_chars:180 res.submission in
            (* Measure ground-truth engine publication count instead of checking a stale
               pre-reply view snapshot (eliminates parallel-responder echo race). *)
            let utterances_before = (E.stats engine).utterances_spoken in
            E.record_speech engine seat trigger sanitized;
            Replay_journal.Recorder.record_talk
              recorder
              ~seat
              ~trigger
              ~submission:sanitized
              ?intent:res.intent
              ();
            let published = (E.stats engine).utterances_spoken > utterances_before in
            match sanitized with
            | Silent -> None
            | Speak { text; private_plan } ->
              (match res.intent with
               | Some ((Accept _ | Decline _ | Propose _ | Counteroffer _) as structured) ->
                 if published
                 then Some (text, structured)
                 else (
                   (* Echo-filtered prose: publish a short canonical line so every
                      structured proposal/acceptance has a visible public utterance. *)
                   let canonical = canonical_move_text ~seat structured in
                   let canonical_sub =
                     Table_talk.Submission.Speak { text = canonical; private_plan }
                   in
                   let before2 = (E.stats engine).utterances_spoken in
                   E.record_speech engine seat trigger canonical_sub;
                   Replay_journal.Recorder.record_talk
                     recorder
                     ~seat
                     ~trigger
                     ~submission:canonical_sub
                     ~intent:structured
                     ();
                   if (E.stats engine).utterances_spoken > before2
                   then Some (canonical, structured)
                   else None)
               | Some Banter -> if published then Some (text, Banter) else None
               | None ->
                 if published
                 then Some (text, Table_talk.Deal_intent.infer_from_text ~trigger ~text)
                 else None)
          in
          let run_targeted_bargain
                ~proposer
                ~target
                ~kind
                ~summary
                ~duration_turns
                ~offer_text
                ~turn
            =
            let check_view = E.project_for_seat engine proposer in
            if Seat.equal proposer target || not (is_seat_alive check_view target)
            then return ()
            else (
              let reply_trigger =
                Table_talk.Trigger.Deal_reply { proposer; offer_text; allow_counter = true }
              in
              let%bind _r_turn, r_res = ask_one_speaker reply_trigger target in
              match
                record_speaker_and_intent ~seat:target ~trigger:reply_trigger r_res
              with
              | Some (_, Accept _) ->
                broadcast_deal
                  ~proposer
                  ~counterparty:target
                  ~kind
                  ~summary
                  ~duration_turns
                  ~turn;
                return ()
              | Some
                  ( counter_text
                  , ( Counteroffer
                        { kind = c_kind
                        ; summary = c_summary
                        ; duration_turns = c_dur
                        ; _
                        }
                    | Propose
                        { kind = c_kind
                        ; summary = c_summary
                        ; duration_turns = c_dur
                        ; _
                        } ) ) ->
                (* One closing round: proposer may accept or decline the counteroffer. *)
                let close_trigger =
                  Table_talk.Trigger.Deal_reply
                    { proposer = target; offer_text = counter_text; allow_counter = false }
                in
                let%bind _p_turn, p_res = ask_one_speaker close_trigger proposer in
                (match
                   record_speaker_and_intent ~seat:proposer ~trigger:close_trigger p_res
                 with
                 | Some (_, Accept _) ->
                   broadcast_deal
                     ~proposer:target
                     ~counterparty:proposer
                     ~kind:c_kind
                     ~summary:c_summary
                     ~duration_turns:c_dur
                     ~turn;
                   return ()
                 | _ -> return ())
              | _ -> return ())
          in
          let record_decision_audit
                ~seat
                ~decision_id
                ~tier_label
                ~prompt
                ~action
                ~(meta : Seat_agent.Decision_meta.t)
            =
            E.record_audit_event
              engine
              (Decision_recorded
                 { seat
                 ; decision_id
                 ; tier_label
                 ; num_choices = prompt_choice_count prompt
                 ; action_summary = Sexp.to_string (Action.sexp_of_t action)
                 ; source = meta.source
                 ; finish_reason = meta.finish_reason
                 ; latency_ms = meta.latency_ms
                 ; prompt_tokens = meta.prompt_tokens
                 ; cached_tokens = meta.cached_tokens
                 ; completion_tokens = meta.completion_tokens
                 ; reasoning_tokens = meta.reasoning_tokens
                 })
          in
          let try_execute_planned_step ~seat ~tier_label ~(view : View.Seat_view.t) ~(prompt : Action.Prompt_kind.t) =
            match !active_plan, prompt with
            | None, _ -> `Fallback_to_agent
            | Some plan, Priority choices ->
              let all_events = E.events engine in
              let new_events = List.drop all_events plan.last_event_count in
              let interrupted =
                (not (Seat.equal seat plan.seat))
                || view.turn <> plan.turn
                || (not (Phase.equal view.phase plan.phase))
                || List.exists new_events ~f:(event_interrupts_plan ~plan_seat:plan.seat)
              in
              if interrupted
              then (
                if Seat.equal seat plan.seat then active_plan := None;
                `Fallback_to_agent)
              else if not (List.is_empty view.stack)
              then (
                (* If the stack holds ONLY our own just-cast planned spell, pass priority so
                   it resolves cleanly without burning an LLM call. *)
                match view.stack, plan.awaiting_own_spell with
                | [ top ], Some cid
                  when Seat.equal top.controller plan.seat
                       && Ids.Card_instance_id.equal top.source_card_id cid ->
                  let pass_action = Action.Pass { standing_yield = None } in
                  let decision_id = !next_decision_id in
                  next_decision_id := Ids.Decision_id.succ decision_id;
                  let res = E.apply_action engine seat pass_action in
                  Replay_journal.Recorder.record_action
                    recorder
                    ~seat
                    ~action:pass_action
                    ~expected_ok:(Result.is_ok res);
                  (match res with
                   | Ok () ->
                     record_decision_audit
                       ~seat
                       ~decision_id
                       ~tier_label
                       ~prompt
                       ~action:pass_action
                       ~meta:(Seat_agent.Decision_meta.planned_batch ());
                     plan.last_event_count <- List.length (E.events engine);
                     `Executed
                   | Error _ ->
                     active_plan := None;
                     `Fallback_to_agent)
                | _ ->
                  active_plan := None;
                  `Fallback_to_agent)
              else (
                plan.awaiting_own_spell <- None;
                match plan.remaining_steps with
                | [] ->
                  active_plan := None;
                  `Fallback_to_agent
                | step :: rest ->
                  (match Action.Turn_plan_step.resolve_in_choices step choices with
                   | None ->
                     active_plan := None;
                     `Fallback_to_agent
                   | Some action ->
                     let decision_id = !next_decision_id in
                     next_decision_id := Ids.Decision_id.succ decision_id;
                     let res = E.apply_action engine seat action in
                     Replay_journal.Recorder.record_action
                       recorder
                       ~seat
                       ~action
                       ~expected_ok:(Result.is_ok res);
                     (match res with
                      | Ok () ->
                        record_decision_audit
                          ~seat
                          ~decision_id
                          ~tier_label
                          ~prompt
                          ~action
                          ~meta:(Seat_agent.Decision_meta.planned_batch ());
                        if action_is_pass ~prompt action || List.is_empty rest
                        then active_plan := None
                        else (
                          plan.remaining_steps <- rest;
                          plan.awaiting_own_spell <- cast_card_id_of_action ~prompt action;
                          plan.last_event_count <- List.length (E.events engine));
                        `Executed
                      | Error _ ->
                        active_plan := None;
                        `Fallback_to_agent)))
            | Some plan, _ ->
              if Seat.equal seat plan.seat then active_plan := None;
              `Fallback_to_agent
          in
          let rec loop () =
            reconcile_table_deals ();
            flush_live_log ();
            match E.advance engine with
            | Finished outcome ->
              reconcile_table_deals ();
              flush_live_log ();
              return (Ok outcome)
            | Needs_talk { trigger; seats_to_ask } ->
              Replay_journal.Recorder.record_advance_talk recorder ~trigger;
              (* Sequential Offer -> Reply bargaining (bounded to <= 1 counteroffer round) *)
              let%bind () =
                match seats_to_ask with
                | [] -> return ()
                | [ only_seat ] ->
                  let%bind turn, res = ask_one_speaker trigger only_seat in
                  (match record_speaker_and_intent ~seat:only_seat ~trigger res with
                   | Some
                       ( offer_text
                       , Propose { to_seat = Some target; kind; summary; duration_turns } )
                     ->
                     run_targeted_bargain
                       ~proposer:only_seat
                       ~target
                       ~kind
                       ~summary
                       ~duration_turns
                       ~offer_text
                       ~turn
                   | _ -> return ())
                | proposer :: responders ->
                  let%bind p_turn, p_res = ask_one_speaker trigger proposer in
                  let p_outcome =
                    record_speaker_and_intent ~seat:proposer ~trigger p_res
                  in
                  (match p_outcome with
                   | Some
                       ( offer_text
                       , Propose { to_seat = Some target; kind; summary; duration_turns } )
                     when List.mem responders target ~equal:Seat.equal ->
                     (* Focused sequential 1-on-1 deal negotiation with the target seat *)
                     run_targeted_bargain
                       ~proposer
                       ~target
                       ~kind
                       ~summary
                       ~duration_turns
                       ~offer_text
                       ~turn:p_turn
                   | Some
                       ( offer_text
                       , Propose { to_seat = None; kind; summary; duration_turns } ) ->
                     (* Open table pitch: query responders in parallel with Deal_reply *)
                     let reply_trigger =
                       Table_talk.Trigger.Deal_reply
                         { proposer; offer_text; allow_counter = true }
                     in
                     let%bind replies =
                       Deferred.List.map ~how:`Parallel responders ~f:(fun seat ->
                         let%map _turn, r = ask_one_speaker reply_trigger seat in
                         seat, r)
                     in
                     let parsed_replies =
                       List.map replies ~f:(fun (seat, r) ->
                         seat, record_speaker_and_intent ~seat ~trigger:reply_trigger r)
                     in
                     let accepted =
                       List.find_map parsed_replies ~f:(fun (seat, opt) ->
                         match opt with
                         | Some (_, Accept _) -> Some seat
                         | _ -> None)
                     in
                     (match accepted with
                      | Some counterparty ->
                        broadcast_deal
                          ~proposer
                          ~counterparty
                          ~kind
                          ~summary
                          ~duration_turns
                          ~turn:p_turn;
                        return ()
                      | None ->
                        let counter =
                          List.find_map parsed_replies ~f:(fun (seat, opt) ->
                            match opt with
                            | Some
                                ( c_text
                                , Counteroffer
                                    { kind = ck
                                    ; summary = cs
                                    ; duration_turns = cd
                                    ; _
                                    } ) -> Some (seat, c_text, ck, cs, cd)
                            | _ -> None)
                        in
                        (match counter with
                         | None -> return ()
                         | Some (counter_seat, c_text, ck, cs, cd) ->
                           let close_trigger =
                             Table_talk.Trigger.Deal_reply
                               { proposer = counter_seat
                               ; offer_text = c_text
                               ; allow_counter = false
                               }
                           in
                           let%bind _c_turn, cr = ask_one_speaker close_trigger proposer in
                           (match
                              record_speaker_and_intent
                                ~seat:proposer
                                ~trigger:close_trigger
                                cr
                            with
                            | Some (_, Accept _) ->
                              broadcast_deal
                                ~proposer:counter_seat
                                ~counterparty:proposer
                                ~kind:ck
                                ~summary:cs
                                ~duration_turns:cd
                                ~turn:p_turn;
                              return ()
                            | _ -> return ())))
                   | None ->
                     let should_query_responders =
                       match trigger with
                       | Attack_bargaining _ -> false
                       | _ -> true
                     in
                     if not should_query_responders
                     then return ()
                     else (
                       let%bind replies =
                         Deferred.List.map ~how:`Parallel responders ~f:(fun seat ->
                           let%map turn, r = ask_one_speaker trigger seat in
                           seat, turn, r)
                       in
                       let parsed =
                         List.map replies ~f:(fun (seat, turn, r) ->
                           seat, turn, record_speaker_and_intent ~seat ~trigger r)
                       in
                       (* If a responder proposed a concrete deal to another seat, let that seat reply *)
                       let proposal =
                         List.find_map parsed ~f:(fun (seat, turn, opt) ->
                           match opt with
                           | Some
                               ( offer_text
                               , Propose
                                   { to_seat = Some target; kind; summary; duration_turns } )
                             when not (Seat.equal seat target) ->
                             Some (seat, target, kind, summary, duration_turns, offer_text, turn)
                           | _ -> None)
                       in
                       match proposal with
                       | Some (prop_s, tgt_s, kind, summary, duration_turns, offer_text, turn) ->
                         run_targeted_bargain
                           ~proposer:prop_s
                           ~target:tgt_s
                           ~kind
                           ~summary
                           ~duration_turns
                           ~offer_text
                           ~turn
                       | None -> return ())
                   | Some _ ->
                     (* Proposer spoke banter; let responders chime in and optionally pitch a deal back *)
                     let%bind replies =
                       Deferred.List.map ~how:`Parallel responders ~f:(fun seat ->
                         let%map turn, r = ask_one_speaker trigger seat in
                         seat, turn, r)
                     in
                     let parsed =
                       List.map replies ~f:(fun (seat, turn, r) ->
                         seat, turn, record_speaker_and_intent ~seat ~trigger r)
                     in
                     let pitch_to_proposer =
                       List.find_map parsed ~f:(fun (seat, turn, opt) ->
                         match opt with
                         | Some
                             ( offer_text
                             , Propose { to_seat; kind; summary; duration_turns } ) ->
                           let tgt = Option.value to_seat ~default:proposer in
                           if Seat.equal tgt seat
                           then None
                           else Some (seat, tgt, kind, summary, duration_turns, offer_text, turn)
                         | _ -> None)
                     in
                     (match pitch_to_proposer with
                      | Some (prop_s, tgt_s, kind, summary, duration_turns, offer_text, turn) ->
                        let close_trigger =
                          Table_talk.Trigger.Deal_reply
                            { proposer = prop_s; offer_text; allow_counter = false }
                        in
                        let%bind _t_turn, tr = ask_one_speaker close_trigger tgt_s in
                        (match
                           record_speaker_and_intent ~seat:tgt_s ~trigger:close_trigger tr
                         with
                         | Some (_, Accept _) ->
                           broadcast_deal
                             ~proposer:prop_s
                             ~counterparty:tgt_s
                             ~kind
                             ~summary
                             ~duration_turns
                             ~turn;
                           return ()
                         | _ -> return ())
                      | None -> return ()))
              in
              loop ()
            | Needs_decision { seat; tier; prompt } ->
              let (agent : Seat_agent.t) = Map.find_exn agent_map seat in
              let view = E.project_for_seat engine seat in
              let tier_label =
                match tier with
                | Tier_1_routine -> "tier1"
                | Tier_2_strategic -> "tier2"
              in
              (match try_execute_planned_step ~seat ~tier_label ~view ~prompt with
               | `Executed -> loop ()
               | `Fallback_to_agent ->
                 let rec attempt retries_left retry_error =
                   let decision_id = !next_decision_id in
                   next_decision_id := Ids.Decision_id.succ decision_id;
                   let t0 = Time_ns.now () in
                   let%bind action, (meta : Seat_agent.Decision_meta.t) =
                     match%map
                       Clock_ns.with_timeout
                         decision_timeout
                         (agent.decide ~decision_id ~tier ~view ~prompt ~retry_error)
                     with
                     | `Result res -> res
                     | `Timeout ->
                       let dt = Time_ns.diff (Time_ns.now ()) t0 |> Time_ns.Span.to_ms in
                       E.fallback_action engine prompt, Seat_agent.Decision_meta.timeout ~latency_ms:dt
                   in
                   record_decision_audit ~seat ~decision_id ~tier_label ~prompt ~action ~meta;
                   let action_res = E.apply_action engine seat action in
                   Replay_journal.Recorder.record_action
                     recorder
                     ~seat
                     ~action
                     ~expected_ok:(Result.is_ok action_res);
                   match action_res with
                   | Ok () ->
                     (* If another seat took a non-pass action, cancel any active turn plan *)
                     (match !active_plan with
                      | Some plan
                        when (not (Seat.equal seat plan.seat))
                             && not (action_is_pass ~prompt action) ->
                        active_plan := None
                      | _ -> ());
                     (* Install new main-phase turn plan if the active seat returned follow-up steps *)
                     if (not (List.is_empty meta.queued_plan))
                        && Seat.equal seat view.active_seat
                        && Phase.is_main view.phase
                        && List.is_empty view.stack
                        && not (action_is_pass ~prompt action)
                     then
                       active_plan
                       := Some
                            { seat
                            ; turn = view.turn
                            ; phase = view.phase
                            ; remaining_steps = List.take meta.queued_plan 5
                            ; awaiting_own_spell = cast_card_id_of_action ~prompt action
                            ; last_event_count = List.length (E.events engine)
                            };
                     return (Ok ())
                   | Error err ->
                     if retries_left > 0
                     then attempt (retries_left - 1) (Some err)
                     else (
                       let fallback = E.fallback_action engine prompt in
                       let fb_res = E.apply_action engine seat fallback in
                       Replay_journal.Recorder.record_action
                         recorder
                         ~seat
                         ~action:fallback
                         ~expected_ok:(Result.is_ok fb_res);
                       return fb_res)
                 in
                 match%bind attempt max_retries None with
                 | Ok () -> loop ()
                 | Error err ->
                   fail (sprintf "fallback for %s rejected: %s" (Seat.to_string seat) err))
          in
          match%bind loop () with
          | Error _ as err -> return err
          | Ok outcome ->
            let%bind () =
              Deferred.List.iter ~how:`Parallel Seat.all ~f:(fun seat ->
                let (agent : Seat_agent.t) = Map.find_exn agent_map seat in
                agent.on_game_over ~game_id ~outcome)
            in
            let elapsed_ms =
              Time_ns.diff (Time_ns.now ()) start_time |> Time_ns.Span.to_ms
            in
            let deck_names =
              List.map Seat.all ~f:(fun s -> s, E.deck_name engine s)
            in
            let events = E.events engine in
            let replay_journal =
              Replay_journal.Recorder.finalize ~expected_outcome:outcome ~events recorder
            in
            return
              (Ok
                 ({ game_id
                  ; seed
                  ; decks = deck_names
                  ; outcome
                  ; stats = E.stats engine
                  ; events
                  ; wall_clock_ms = elapsed_ms
                  ; replay_journal
                  }
                  : Match_result.t)))
  ;;

  let run_batch
        ~num_games
        ?(verify_replays = false)
        ?(base_seed = 1000)
        ?(max_concurrency = 8)
        ?(max_turns = 25)
        ?(enable_talk = true)
        ?(extra_defs = String.Map.empty)
        ?(rotate_seats = true)
        ?(decision_timeout = Time_ns.Span.of_sec 30.0)
        ?(live_log = false)
        ~decks
        ~make_agents
        ()
    =
    if num_games < 0
    then return (Error (sprintf "num_games must be >= 0 (got %d)" num_games))
    else (
    let start_time = Time_ns.now () in
    let indices = List.init num_games ~f:Fn.id in
    let%map results =
      Deferred.List.map
        ~how:(`Max_concurrent_jobs (Int.max 1 max_concurrency))
        indices
        ~f:(fun i ->
          let offset = if rotate_seats then i mod 4 else 0 in
          let game_decks = rotate_alist ~offset decks in
          let game_agents = rotate_alist ~offset (make_agents ()) in
          let seed = base_seed + i in
          let%map result =
            run_game
              ~game_id:(Ids.Game_id.of_int (i + 1))
              ~seed
              ~max_turns
              ~enable_talk
              ~extra_defs
              ~decision_timeout
              ~live_log:(live_log && i = 0)
              ~decks:game_decks
              ~agents:game_agents
              ()
          in
          if not verify_replays then result
          else (
            match result with
            | Error _ as error -> error
            | Ok game ->
              match Replay_journal.verify ~check_invariants:true game.replay_journal with
              | Ok _ -> Ok game
              | Error err -> Error (sprintf "Replay verification failed at seed %d: %s" seed err)))
    in
    let matches, errors = List.partition_result results in
    if (verify_replays || List.is_empty matches) && not (List.is_empty errors)
    then Error (String.concat ~sep:"; " errors)
    else (
      let total_wall_clock_ms =
        Time_ns.diff (Time_ns.now ()) start_time |> Time_ns.Span.to_ms
      in
      let deck_wins = String.Table.create () in
      List.iter decks ~f:(fun (_, d) -> Hashtbl.set deck_wins ~key:d.name ~data:0);
      let seat_wins = Seat.Table.create () in
      List.iter Seat.all ~f:(fun s -> Hashtbl.set seat_wins ~key:s ~data:0);
      let draws = ref 0 in
      let total_planned = ref 0 in
      let total_deals_agreed = ref 0 in
      let total_deals_honored = ref 0 in
      let total_deals_broken = ref 0 in
      List.iter matches ~f:(fun m ->
        (match m.outcome with
         | Winner w ->
           Hashtbl.incr seat_wins w;
           (match List.Assoc.find m.decks w ~equal:Seat.equal with
            | Some dname -> Hashtbl.incr deck_wins dname
            | None -> ())
         | Draw_loop_detected _ | Draw_turn_limit _ -> incr draws);
        List.iter m.events ~f:(fun ev ->
          match ev.payload with
          | Decision_recorded { source = Planned_batch; _ } -> incr total_planned
          | Deal_agreed _ -> incr total_deals_agreed
          | Deal_status_changed { deal = { status = Honored; _ }; _ } ->
            incr total_deals_honored
          | Deal_status_changed { deal = { status = Broken; _ }; _ } ->
            incr total_deals_broken
          | _ -> ()));
      let n = Float.of_int (Int.max 1 (List.length matches)) in
      let avg_turns =
        Float.of_int (List.sum (module Int) matches ~f:(fun m -> m.stats.turns_elapsed)) /. n
      in
      let avg_compression_ratio =
        List.sum (module Float) matches ~f:(fun m ->
          Engine_intf.Engine_stats.compression_ratio m.stats)
        /. n
      in
      let avg_decisions_per_game =
        Float.of_int (List.sum (module Int) matches ~f:(fun m -> m.stats.decisions_requested))
        /. n
      in
      let avg_planned_steps_per_game = Float.of_int !total_planned /. n in
      let avg_utterances_per_game =
        Float.of_int (List.sum (module Int) matches ~f:(fun m -> m.stats.utterances_spoken))
        /. n
      in
      let summary : Batch_summary.t =
        { games_played = List.length matches
        ; failed_games = List.length errors
        ; total_wall_clock_ms
        ; wins_by_deck =
            Hashtbl.to_alist deck_wins
            |> List.sort ~compare:(fun (_, a) (_, b) -> Int.descending a b)
        ; wins_by_seat =
            List.map Seat.all ~f:(fun s -> s, Hashtbl.find_exn seat_wins s)
        ; draws = !draws
        ; avg_turns
        ; avg_compression_ratio
        ; avg_decisions_per_game
        ; avg_planned_steps_per_game
        ; avg_utterances_per_game
        ; total_deals_agreed = !total_deals_agreed
        ; total_deals_honored = !total_deals_honored
        ; total_deals_broken = !total_deals_broken
        }
      in
      Ok (summary, matches)))
  ;;
end

module Cr = Make (Cr_engine)
include Cr

let run_game_with_engine
      ~engine
      ~game_id
      ~seed
      ?max_turns
      ?enable_talk
      ?extra_defs
      ?decision_timeout
      ?max_retries
      ?live_log
      ~decks
      ~agents
      ()
  =
  match engine with
  | Engine_kind.Cr_engine ->
    Cr.run_game
      ~game_id
      ~seed
      ?max_turns
      ?enable_talk
      ?extra_defs
      ?decision_timeout
      ?max_retries
      ?live_log
      ~decks
      ~agents
      ()
;;

let run_batch_with_engine
      ~engine
      ~num_games
      ?verify_replays
      ?base_seed
      ?max_concurrency
      ?max_turns
      ?enable_talk
      ?extra_defs
      ?rotate_seats
      ?decision_timeout
      ?live_log
      ~decks
      ~make_agents
      ()
  =
  match engine with
  | Engine_kind.Cr_engine ->
    Cr.run_batch
      ~num_games
      ?verify_replays
      ?base_seed
      ?max_concurrency
      ?max_turns
      ?enable_talk
      ?extra_defs
      ?rotate_seats
      ?decision_timeout
      ?live_log
      ~decks
      ~make_agents
      ()
;;

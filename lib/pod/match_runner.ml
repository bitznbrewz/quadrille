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
    }
  [@@deriving sexp, yojson]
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
    ; avg_utterances_per_game : float
    }
  [@@deriving sexp, yojson]

  let to_pretty_string t =
    let buf = Buffer.create 512 in
    let add fmt = ksprintf (Buffer.add_string buf) fmt in
    add
      "=== COMMANDER POD BATCH SUMMARY (%d games%s in %.1f ms | %.1f games/sec) ===\n"
      t.games_played
      (if t.failed_games > 0 then sprintf ", %d failed" t.failed_games else "")
      t.total_wall_clock_ms
      (if Float.(t.total_wall_clock_ms > 0.0)
       then Float.of_int t.games_played /. (t.total_wall_clock_ms /. 1000.0)
       else 0.0);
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
    add "Draws (turn limit / loop): %d\n" t.draws;
    add
      "Averages: %.2f turns/game | %.1f%% Tier-0 priority auto-pass compression | %.1f \
       agent decisions/game | %.1f talk utterances/game\n"
      t.avg_turns
      (t.avg_compression_ratio *. 100.0)
      t.avg_decisions_per_game
      t.avg_utterances_per_game;
    Buffer.contents buf
  ;;
end

let safe_fallback_action (prompt : Action.Prompt_kind.t) : Action.t =
  match prompt with
  | Priority _ -> Pass { standing_yield = None }
  | Declare_attackers _ -> Declare_attackers []
  | Declare_blockers _ -> Declare_blockers []
  | Choose_options { min_choices; options; _ } ->
    Choose_option_indices (List.init (Int.min min_choices (List.length options)) ~f:Fn.id)
;;

let prompt_choice_count (prompt : Action.Prompt_kind.t) =
  match prompt with
  | Priority choices -> List.length choices
  | Declare_attackers { eligible_attackers; _ } -> List.length eligible_attackers
  | Declare_blockers { eligible_blockers; _ } -> List.length eligible_blockers
  | Choose_options { options; _ } -> List.length options
;;

let rotate_alist ~offset alist =
  let arr = Array.of_list Seat.all in
  List.map alist ~f:(fun (seat, v) ->
    let rotated = arr.((Seat.to_int seat + offset) mod 4) in
    rotated, v)
;;

module Make (E : Engine_intf.S) = struct
  let run_game
        ~game_id
        ~seed
        ?(max_turns = 25)
        ?(enable_talk = true)
        ?(decision_timeout = Time_ns.Span.of_sec 30.0)
        ?(max_retries = 2)
        ?(live_log = false)
        ~decks
        ~agents
        ()
    =
    match Seat.Map.of_alist agents with
    | `Duplicate_key s ->
      return (Error (sprintf "Duplicate agent for %s" (Seat.to_string s)))
    | `Ok agent_map ->
      if List.exists Seat.all ~f:(fun s -> not (Map.mem agent_map s))
      then return (Error "Exactly 4 seat agents (Seat_0..Seat_3) must be provided")
      else (
        match E.create ~game_id ~seed ~max_turns ~enable_talk ~decks () with
        | Error e -> return (Error e)
        | Ok engine ->
          let start_time = Time_ns.now () in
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
          let ask_one_speaker trigger seat =
            let (agent : Seat_agent.t) = Map.find_exn agent_map seat in
            let window_id = !next_talk_id in
            next_talk_id := Ids.Talk_window_id.succ window_id;
            let view = E.project_for_seat engine seat in
            match%map
              Clock_ns.with_timeout
                decision_timeout
                (agent.speak ~window_id ~trigger ~view ~max_chars:180)
            with
            | `Result s -> s
            | `Timeout -> Table_talk.Submission.Silent
          in
          let rec loop () =
            flush_live_log ();
            match E.advance engine with
            | Finished outcome ->
              flush_live_log ();
              return outcome
            | Needs_talk { trigger; seats_to_ask } ->
              (* Sequential offer -> parallel reply so deals can be proposed AND accepted. *)
              let%bind () =
                match seats_to_ask with
                | [] -> return ()
                | [ only_seat ] ->
                  let%map sub = ask_one_speaker trigger only_seat in
                  E.record_speech engine only_seat trigger sub
                | proposer :: responders ->
                  let%bind offer = ask_one_speaker trigger proposer in
                  E.record_speech engine proposer trigger offer;
                  let should_query_responders =
                    match trigger, offer with
                    | Attack_bargaining _, Silent -> false
                    | _ -> true
                  in
                  if not should_query_responders
                  then return ()
                  else (
                    let%map replies =
                      Deferred.List.map ~how:`Parallel responders ~f:(fun seat ->
                        let%map sub = ask_one_speaker trigger seat in
                        seat, sub)
                    in
                    List.iter replies ~f:(fun (seat, sub) ->
                      E.record_speech engine seat trigger sub))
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
                    safe_fallback_action prompt, Seat_agent.Decision_meta.timeout ~latency_ms:dt
                in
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
                     });
                match E.apply_action engine seat action with
                | Ok () -> return ()
                | Error err ->
                  if retries_left > 0
                  then attempt (retries_left - 1) (Some err)
                  else (
                    ignore
                      (E.apply_action engine seat (safe_fallback_action prompt)
                       : (unit, string) Result.t);
                    return ())
              in
              let%bind () = attempt max_retries None in
              loop ()
          in
          let%bind outcome = loop () in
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
          return
            (Ok
               ({ game_id
                ; seed
                ; decks = deck_names
                ; outcome
                ; stats = E.stats engine
                ; events = E.events engine
                ; wall_clock_ms = elapsed_ms
                }
                : Match_result.t)))
  ;;

  let run_batch
        ~num_games
        ?(base_seed = 1000)
        ?(max_concurrency = 8)
        ?(max_turns = 25)
        ?(enable_talk = true)
        ?(rotate_seats = true)
        ?(decision_timeout = Time_ns.Span.of_sec 30.0)
        ?(live_log = false)
        ~decks
        ~make_agents
        ()
    =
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
          run_game
            ~game_id:(Ids.Game_id.of_int (i + 1))
            ~seed:(base_seed + i)
            ~max_turns
            ~enable_talk
            ~decision_timeout
            ~live_log:(live_log && i = 0)
            ~decks:game_decks
            ~agents:game_agents
            ())
    in
    let matches, errors = List.partition_result results in
    if List.is_empty matches && not (List.is_empty errors)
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
      List.iter matches ~f:(fun m ->
        match m.outcome with
        | Winner w ->
          Hashtbl.incr seat_wins w;
          (match List.Assoc.find m.decks w ~equal:Seat.equal with
           | Some dname -> Hashtbl.incr deck_wins dname
           | None -> ())
        | Draw_loop_detected _ | Draw_turn_limit _ -> incr draws);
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
        ; avg_utterances_per_game
        }
      in
      Ok (summary, matches))
  ;;
end

include Make (Core_engine)

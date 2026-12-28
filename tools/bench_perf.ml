open! Core
open Quadrille_protocol
open Quadrille_rules
open Quadrille_pod
module E = Cr_engine
module I = E.Inspect
module Opening = Bot_mulligan.Session
module Search = Bot_ismcts.Session
module Step = Engine_intf.Step_result

let now_ns =
  let read = Or_error.ok_exn Core_unix.Clock.gettime in
  fun () -> Int63.to_int_exn (read Monotonic)
;;

let deckfile = "data/playgroup_pod.json"
let decks = Deck.load_pod_json deckfile |> Result.ok_or_failwith

let personas =
  Heuristic_agent.Persona.[| Politician; Aggro_police; Stack_watcher; Ramp_value |]
;;

let si = Seat.to_int

let create seed fixed =
  let game =
    E.create
      ~game_id:(Ids.Game_id.of_int 1)
      ~seed
      ~max_turns:(if fixed then 1 else 50)
      ~enable_talk:false
      ~opening_mulligans:true
      ~decks
      ()
    |> Result.ok_or_failwith
  in
  E.set_check_invariants game false;
  game
;;

type counts =
  { mutable decisions : int
  ; mutable opening : int
  ; mutable searches : int
  ; mutable iterations : int
  }

let empty () = { decisions = 0; opening = 0; searches = 0; iterations = 0 }

let opening_action bottomed seat (view : View.Seat_view.t) (info : I.Opening_prompt.t) =
  let ( mode
      , mulligans_taken
      , next_mulligan_free
      , bottom_if_keep
      , can_mulligan
      , hand_card_ids )
    =
    match info with
    | Keep_or_mull
        { mulligans_taken
        ; next_mulligan_free
        ; bottom_if_keep
        ; can_mulligan
        ; hand_card_ids
        } ->
      ( `Keep_or_mull
      , mulligans_taken
      , next_mulligan_free
      , bottom_if_keep
      , can_mulligan
      , hand_card_ids )
    | Bottom { mulligans_taken; bottom_count; hand_card_ids } ->
      `Bottom bottom_count, mulligans_taken, false, bottom_count, false, hand_card_ids
  in
  let i = si seat in
  let deck = List.Assoc.find_exn decks seat ~equal:Seat.equal in
  let job =
    Opening.create
      ~known_deck:deck.mainboard
      ~bottomed_cards:bottomed.(i)
      ~next_mulligan_free
      view
      ~mulligans_taken
      ~bottom_if_keep
      ~can_mulligan
      ~hand_card_ids
  in
  while not (Opening.is_done job) do
    Opening.step_batch job ~max_samples:2
  done;
  let action = Opening.finish_action job mode in
  bottomed.(i)
  <- (match mode, action with
      | `Bottom _, Choose_option_indices indices ->
        let ids =
          List.filter_map indices ~f:(List.nth hand_card_ids)
          |> Ids.Card_instance_id.Set.of_list
        in
        List.filter_map view.my_hand ~f:(fun c ->
          Option.some_if (Set.mem ids c.instance_id) c.oracle)
      | _ -> []);
  action
;;

let select game bottomed ledger counts seat (tier : Rpc_protocol.Decision_tier.t) prompt =
  let persona = personas.(si seat)
  and social = ledger.(si seat) in
  match I.opening_prompt game seat with
  | Some info ->
    counts.opening <- counts.opening + 1;
    let view = E.project_for_seat game seat in
    opening_action bottomed seat view info, false
  | None ->
    (match tier with
     | Tier_2_strategic ->
       let session =
         Search.create
           ~config:Bot_ismcts.Config.vtt_default
           ~engine:game
           ~observer:seat
           ~persona
           ~ledger:social
           ~prompt
           ()
       in
       while not (Search.is_done session) do
         Search.step_batch session ~max_iters:1
       done;
       let result = Search.finish session in
       if result.used_search then counts.searches <- counts.searches + 1;
       counts.iterations <- counts.iterations + result.iterations_run;
       result.action, result.used_search
     | Tier_1_routine ->
       let view = E.project_for_seat game seat in
       ( Heuristic_agent.decide_sync
           ~persona
           ~ledger:social
           ~view
           ~prompt
           ~retry_error:None
           ()
       , false ))
;;

let outcome = function
  | Event.Game_outcome.Winner seat -> sprintf "win%d" (si seat)
  | Draw_loop_detected _ -> "loop"
  | Draw_turn_limit { surviving_seats = []; _ } -> "draw"
  | Draw_turn_limit _ -> "limit"
;;

let digest f xs =
  Stdlib.Digest.to_hex (Stdlib.Digest.string (Sexp.to_string_mach (List.sexp_of_t f xs)))
;;

let next game =
  let step = E.advance game in
  E.invariant game;
  step
;;

let apply game seat action =
  match E.apply_action game seat action with
  | Ok () -> ()
  | Error message ->
    failwithf
      "seat %d refused %s (%s)"
      (si seat)
      (Sexp.to_string_mach (Action.sexp_of_t action))
      message
      ()
;;

let verify game seed fixed result actions search_actions =
  let replay = create seed fixed in
  List.iter actions ~f:(fun (expected, action) ->
    match next replay with
    | Step.Needs_decision { seat; _ } when Seat.equal seat expected ->
      apply replay seat action
    | _ -> failwith "prompt/seat mismatch on replay");
  (match next replay with
   | Step.Finished finish when Event.Game_outcome.equal finish result -> ()
   | _ -> failwith "outcome mismatch on replay");
  let events = E.events game in
  if not (List.equal Event.equal events (E.events replay))
  then failwith "event mismatch on replay";
  let snap = I.gameplay_snapshot game in
  if not (Sexp.equal snap (I.gameplay_snapshot replay))
  then failwith "snapshot mismatch on replay";
  let input (seat, a) = Sexp.List [ Seat.sexp_of_t seat; Action.sexp_of_t a ] in
  printf
    "DIGEST\t%s\t%s\t%s\t%s\n"
    (digest input actions)
    (digest Event.sexp_of_t events)
    (digest Fn.id [ snap ])
    (digest input search_actions)
;;

let scripted n (p : Action.Prompt_kind.t) =
  let choose i = Action.Choose_legal_index { index = i; mana_constraint = None } in
  let pass = Action.Pass { standing_yield = None } in
  match n, p with
  | (0 | 2 | 3 | 5 | 8 | 14 | 16), Choose_options _ -> Action.Choose_option_indices [ 0 ]
  | (1 | 4 | 6), Choose_options _ -> Choose_option_indices [ 1 ]
  | 7, Choose_options _ -> Choose_option_indices [ 1; 2 ]
  | (9 | 10 | 11), Priority _ -> choose 1
  | (12 | 13), Priority _ -> pass
  | 15, Priority _ -> choose 4
  | _ ->
    failwithf
      "script step %d: %s"
      n
      (Sexp.to_string_hum (Action.Prompt_kind.sexp_of_t p))
      ()
;;

let run seed trace mode =
  let fixed = not (String.equal mode "match") in
  let stress = String.equal mode "search" in
  let alloc_before = Stdlib.Gc.allocated_bytes () in
  let start = now_ns () in
  let game = create seed fixed in
  let bottomed = Array.create ~len:4 [] in
  let ledger =
    Array.of_list_map Seat.all ~f:(fun self -> Table_talk.Social_ledger.empty ~self)
  in
  let counts = empty () in
  let rec loop actions search_actions =
    match next game with
    | Step.Finished result ->
      let elapsed_ns = now_ns () - start in
      let alloc_bytes = Int.of_float (Stdlib.Gc.allocated_bytes () -. alloc_before) in
      printf
        "RESULT\t%d\t%d\t%d\t%d\t%d\t%s\t%d\t%d\n"
        elapsed_ns
        counts.decisions
        counts.opening
        counts.searches
        counts.iterations
        (outcome result)
        (List.length (E.events game))
        alloc_bytes;
      if trace
      then (
        let rev_search = List.rev search_actions in
        if List.length rev_search <> counts.searches
        then
          failwithf
            "search digest count mismatch: recorded=%d searches=%d"
            (List.length rev_search)
            counts.searches
            ();
        verify game seed fixed result (List.rev actions) rev_search)
    | Needs_talk _ -> failwith "table talk was disabled"
    | Needs_decision { seat; tier; prompt } ->
      if counts.decisions >= 30000 then failwith "decision watchdog";
      let action, search_actions =
        if not fixed
        then (
          let chosen, used_search = select game bottomed ledger counts seat tier prompt in
          let search_actions =
            if used_search then (seat, chosen) :: search_actions else search_actions
          in
          chosen, search_actions)
        else (
          let a = scripted counts.decisions prompt in
          let search_actions =
            if stress
            then (
              let tier =
                match prompt with
                | Priority _ -> Rpc_protocol.Decision_tier.Tier_2_strategic
                | Declare_attackers _ | Declare_blockers _ | Choose_options _ -> tier
              in
              let chosen, used_search =
                select game bottomed ledger counts seat tier prompt
              in
              if Option.is_some (I.opening_prompt game seat)
                 && not (Action.equal chosen a)
              then failwith "fixed opening changed";
              if used_search then (seat, chosen) :: search_actions else search_actions)
            else search_actions
          in
          a, search_actions)
      in
      apply game seat action;
      counts.decisions <- counts.decisions + 1;
      loop ((seat, action) :: actions) search_actions
  in
  loop [] []
;;

let env name fallback = Option.value (Stdlib.Sys.getenv_opt name) ~default:fallback

let () =
  let seed = Int.of_string (env "MEASURE_SEED" "79000") in
  let mode = env "MEASURE_MODE" "match" in
  let trace = String.equal (env "MEASURE_VERIFY" "0") "1" in
  for _ = 1 to Int.of_string (env "MEASURE_COUNT" "1") do
    run seed trace mode
  done
;;

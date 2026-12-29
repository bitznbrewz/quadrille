open! Core
open Quadrille_goldfish.Stats

let game : Game_record.t =
  { seed = 42
  ; mulligans_taken = 0
  ; opening_hand_size = 7
  ; kept_opening_seven = true
  ; kept_at_seven_cards = true
  ; commander_cast_turn = None
  ; turns = [||]
  ; goals_reached = []
  }
;;

let snapshot x : Turn_snapshot.t =
  { turn = 99
  ; lands = x
  ; mana_available = x + 10
  ; mana_spent = x * 2
  ; mana_held_interaction = x - 2
  ; cards_in_hand = 7 - x
  ; permanents = 0
  ; commander_in_play = x >= 2
  }
;;

let summary ~turn_limit ~goal_names records =
  summarize
    ~deck_name:"deck"
    ~commander_name:"commander"
    ~strategy_name:"strategy"
    ~base_seed:5
    ~turn_limit
    ~goal_names
    records
;;

let%test_unit "integer distributions reproduce the sorted float reductions exactly" =
  let check values =
    let sorted = Array.of_list_map values ~f:Float.of_int in
    Array.sort sorted ~compare:Float.compare;
    let n = Float.of_int (Array.length sorted) in
    let mean = Array.sum (module Float) sorted ~f:Fn.id /. n in
    let squared =
      Array.sum (module Float) sorted ~f:(fun x ->
        let d = x -. mean in
        d *. d)
    in
    let expected = Distribution.of_ints values in
    [%test_eq: float] mean expected.mean;
    [%test_eq: float] (Float.sqrt (squared /. n)) expected.std_dev;
    let records =
      Array.of_list_map values ~f:(fun x -> { game with mulligans_taken = x })
    in
    let actual = summary ~turn_limit:0 ~goal_names:[] records in
    [%test_eq: Distribution.t] expected actual.mulligans
  in
  List.iter
    [ [ 7 ]
      (* Squaring before the addition, fusing it, and weighting each distinct value by its
         frequency all give different roundings on this input. *)
    ; [ 7; 0; 6; 3; 7; 0 ]
    ; [ 63; 64; -1; 0; 65; -1; 64; 1 ]
    ; [ Int.max_value; 0; 1; Int.min_value; 9_007_199_254_740_993; 9_007_199_254_740_994 ]
    ; List.init 1_001 ~f:(fun i -> i * 7 % 11)
    ]
    ~f:check
;;

let%test_unit "snapshot positions and first goal matches determine the summary" =
  let record x commander_cast_turn goals_reached =
    { game with
      mulligans_taken = x
    ; opening_hand_size = 7 - x
    ; kept_opening_seven = x = 0
    ; kept_at_seven_cards = x <= 1
    ; commander_cast_turn
    ; turns = [| snapshot x; snapshot (x + 1) |]
    ; goals_reached
    }
  in
  let records =
    [| record 0 None [ "a", None; "a", Some 1; "b", Some 2 ]
     ; record 1 (Some 2) [ "b", Some 0; "a", Some 2; "a", Some 1 ]
     ; record 2 None [ "a", Some 1; "b", Some 65 ]
     ; record 3 (Some 1) [ "ignored", Some 1; "b", Some (-1) ]
    |]
  in
  let s = summary ~turn_limit:2 ~goal_names:[ "a"; "b"; "A"; "a" ] records in
  let dist = Distribution.of_ints in
  let goal goal_name hits reached_by_turn : Goal_summary.t =
    let reached_count = List.length hits in
    { goal_name
    ; reached_count
    ; reached_rate = Float.of_int reached_count /. 4.
    ; turn_reached = dist hits
    ; reached_by_turn
    }
  in
  let a = goal "a" [ 2; 1 ] [| 0.25; 0.5 |] in
  let turn turn xs commander_out_rate interaction_held_rate : Turn_summary.t =
    { turn
    ; lands = dist xs
    ; mana_available = dist (List.map xs ~f:(fun x -> x + 10))
    ; mana_spent = dist (List.map xs ~f:(fun x -> x * 2))
    ; cards_in_hand = dist (List.map xs ~f:(fun x -> 7 - x))
    ; commander_out_rate
    ; interaction_held_rate
    }
  in
  [%test_eq: Simulation_summary.t]
    { deck_name = "deck"
    ; commander_name = "commander"
    ; strategy_name = "strategy"
    ; num_games = 4
    ; turn_limit = 2
    ; base_seed = 5
    ; keep_opening_seven_rate = 0.25
    ; keep_seven_cards_rate = 0.5
    ; mulligans = dist [ 0; 1; 2; 3 ]
    ; opening_hand_size = dist [ 7; 6; 5; 4 ]
    ; commander_cast_count = 2
    ; commander_cast_rate = 0.5
    ; commander_cast_turn = dist [ 2; 1 ]
    ; by_turn = [| turn 1 [ 0; 1; 2; 3 ] 0.5 0.25; turn 2 [ 1; 2; 3; 4 ] 0.75 0.5 |]
    ; goals = [ a; goal "b" [ 2; 0; 65; -1 ] [| 0.; 0.25 |]; goal "A" [] [| 0.; 0. |]; a ]
    }
    s;
  let first = List.hd_exn s.goals in
  let last = List.last_exn s.goals in
  assert (not (phys_equal first.reached_by_turn last.reached_by_turn))
;;

let%test_unit "no games or turns produce empty distributions and zero rates" =
  let s = summary ~turn_limit:2 ~goal_names:[ "absent" ] [||] in
  [%test_eq: Distribution.t] Distribution.empty (Distribution.of_ints []);
  [%test_eq: Distribution.t] Distribution.empty s.mulligans;
  [%test_eq: Distribution.t] Distribution.empty s.by_turn.(1).lands;
  [%test_eq: float] 0. s.by_turn.(0).commander_out_rate;
  [%test_eq: float array] [| 0.; 0. |] (List.hd_exn s.goals).reached_by_turn;
  let s = summary ~turn_limit:0 ~goal_names:[] [| game |] in
  [%test_eq: Turn_summary.t array] [||] s.by_turn;
  [%test_eq: Distribution.t] Distribution.empty s.commander_cast_turn;
  [%test_eq: float] 0. s.commander_cast_rate
;;

let%test_unit "long games preserve earlier turns and late cumulative rates" =
  List.iter [ 2; 32 ] ~f:(fun n ->
    let records =
      Array.init n ~f:(fun i ->
        { game with
          turns = Array.init 65 ~f:(fun j -> snapshot (i + j))
        ; goals_reached = (if i % 2 = 0 then [ "late", Some 64 ] else [])
        })
    in
    let run turn_limit = summary ~turn_limit ~goal_names:[ "late" ] records in
    let short = run 64 in
    let long = run 65 in
    [%test_eq: Turn_summary.t array] short.by_turn (Array.sub long.by_turn ~pos:0 ~len:64);
    [%test_eq: Distribution.t]
      (Distribution.of_ints (List.init n ~f:(fun i -> 7 - (i + 64))))
      long.by_turn.(64).cards_in_hand;
    [%test_eq: float array]
      (Array.init 65 ~f:(fun i -> if i < 63 then 0. else 0.5))
      (List.hd_exn long.goals).reached_by_turn)
;;

let%test_unit "snapshot index zero is accessed before allocating an oversized array" =
  let check turn_limit records expected =
    match summary ~turn_limit ~goal_names:[ "x" ] records with
    | exception Invalid_argument msg -> [%test_eq: string] expected msg
    | _ -> failwith "expected an invalid turn limit or a missing snapshot"
  in
  let one = { game with turns = [| snapshot 1 |] } in
  check (-1) [| game |] "Array.init";
  check 1 [| game |] "index out of bounds";
  check 2 (Array.create ~len:32 one) "index out of bounds";
  List.iter
    [ Stdlib.Sys.max_array_length + 1; Int.max_value ]
    ~f:(fun limit ->
      check limit [| game |] "index out of bounds";
      check limit [| one; game |] "index out of bounds";
      check limit [| one |] "Array.make";
      check limit [||] "Array.make")
;;

let%test_unit "long empty summaries allocate the result without per-turn histograms" =
  let turn_limit = 4096 in
  let before = Gc.allocated_bytes () in
  let s = summary ~turn_limit ~goal_names:[ "a"; "b"; "c" ] [||] in
  let bytes = Gc.allocated_bytes () -. before in
  [%test_eq: int] turn_limit (Array.last_exn s.by_turn).turn;
  (* Allow ample headroom over the output, but less than four 64-bin arrays per turn. *)
  assert (Float.(bytes < of_int turn_limit * 512.))
;;

let%test_unit "dense outliers reuse scratch across columns and turns" =
  let n = 4096 in
  let turn_limit = 16 in
  let turn =
    { (snapshot 0) with
      lands = -1
    ; mana_available = Int.max_value
    ; mana_spent = 64
    ; cards_in_hand = 512
    }
  in
  let records =
    Array.create ~len:n { game with turns = Array.create ~len:turn_limit turn }
  in
  (* Large arrays go directly to the major heap. Allow room for 32 columns of storage,
     well below one array per field per turn, or retained outlier lists. *)
  Gc.minor ();
  let before = Gc.major_words () in
  let s = summary ~turn_limit ~goal_names:[] records in
  let words = Gc.major_words () - before in
  assert (words < 32 * n);
  [%test_eq: float] (-1.) (Array.last_exn s.by_turn).lands.mean
;;

let%test_unit "goal lookup stops at the first match for every distinct name" =
  let check n tail =
    let r =
      { game with
        turns = [| snapshot 0 |]
      ; goals_reached = ("x", None) :: ("x", Some 1) :: ("y", Some 1) :: tail
      }
    in
    let s = summary ~turn_limit:1 ~goal_names:[ "x"; "y"; "x" ] (Array.create ~len:n r) in
    [%test_eq: int list] [ 0; n; 0 ] (List.map s.goals ~f:(fun g -> g.reached_count));
    let first = List.hd_exn s.goals in
    let last = List.last_exn s.goals in
    assert (not (phys_equal first.reached_by_turn last.reached_by_turn))
  in
  check 32 (List.init 10_000 ~f:(fun i -> "other", Some i));
  (* Following the tail past the first y would never return. *)
  let rec cycle = ("other", None) :: cycle in
  check 1 cycle;
  check 32 cycle
;;

let%test_unit "sparse requests do not allocate a histogram per missing goal" =
  let count = 8192 in
  let goal_names = List.init count ~f:Int.to_string in
  let last_name = List.last_exn goal_names in
  let check n turn_limit =
    let record =
      { game with
        turns = Array.create ~len:turn_limit (snapshot 0)
      ; goals_reached = [ "0", None; "0", Some 1; last_name, Some turn_limit ]
      }
    in
    let records = Array.create ~len:n record in
    let before = Gc.allocated_bytes () in
    let s = summary ~turn_limit ~goal_names records in
    let bytes = Gc.allocated_bytes () -. before in
    (* Allow twice the cumulative output payload, including the bounded goal index. *)
    let budget = count * turn_limit * 16 in
    assert (Float.(bytes < of_int budget));
    List.iter2_exn goal_names s.goals ~f:(fun name goal ->
      assert (String.equal name goal.goal_name);
      let hits = if String.equal name last_name then n else 0 in
      [%test_eq: int] hits goal.reached_count);
    let first = List.hd_exn s.goals in
    let second = List.nth_exn s.goals 1 in
    assert (not (phys_equal first.reached_by_turn second.reached_by_turn));
    [%test_eq: float] 1. (Array.last_exn (List.last_exn s.goals).reached_by_turn)
  in
  check 16 64;
  check 15 64;
  check 16 65
;;

let%test_unit "single-label lookup and later requests preserve first matches" =
  let rec tail = ("unused", None) :: tail in
  let records =
    Array.init 16 ~f:(fun i ->
      let hit = if i < 8 then None else if i < 12 then Some 1 else Some 3 in
      { game with
        turns = Array.create ~len:2 (snapshot 0)
      ; goals_reached = ("x", hit) :: ("x", Some 2) :: ("y", Some 2) :: tail
      })
  in
  let check goal_names =
    let s = summary ~turn_limit:2 ~goal_names records in
    let first = List.hd_exn s.goals in
    [%test_eq: int] 8 first.reached_count;
    [%test_eq: float] 2. first.turn_reached.median;
    [%test_eq: float array] [| 0.25; 0.25 |] first.reached_by_turn;
    s.goals
  in
  let single = List.hd_exn (check [ "x" ]) in
  let prefix = List.init 1024 ~f:(fun _ -> "x") in
  let goals = check (prefix @ [ "y"; "x" ]) in
  let last = List.last_exn goals in
  [%test_eq: Goal_summary.t] single last;
  assert (not (phys_equal (List.hd_exn goals).reached_by_turn last.reached_by_turn));
  [%test_eq: float array] [| 0.; 1. |] (List.nth_exn goals 1024).reached_by_turn
;;

let%test_unit "fractional ranks and dense large values survive both aggregation paths" =
  let n = 32 in
  let records =
    Array.init n ~f:(fun i ->
      let x = Int.max_value - i in
      let turn =
        { (snapshot 0) with
          lands = i
        ; mana_available = x
        ; mana_spent = 64
        ; cards_in_hand = i - 16
        }
      in
      { game with
        turns = [| turn |]
      ; commander_cast_turn = Some x
      ; goals_reached = [ "a", Some x; "a", Some 1 ]
      })
  in
  let s = summary ~turn_limit:1 ~goal_names:[ "a"; "a" ] records in
  let turn = s.by_turn.(0) in
  let d = turn.lands in
  [%test_eq: float list]
    [ 3.1; 7.75; 15.5; 23.25; 27.900000000000002 ]
    [ d.p10; d.p25; d.median; d.p75; d.p90 ];
  let large = Distribution.of_ints (List.init n ~f:(fun i -> Int.max_value - i)) in
  [%test_eq: Distribution.t] large turn.mana_available;
  [%test_eq: Distribution.t] large s.commander_cast_turn;
  [%test_eq: float] 64. turn.mana_spent.mean;
  [%test_eq: float] (-0.5) turn.cards_in_hand.median;
  List.iter s.goals ~f:(fun g ->
    [%test_eq: Distribution.t] large g.turn_reached;
    [%test_eq: float array] [| 0. |] g.reached_by_turn)
;;

(** Summary statistics, percentile calculations, sexp serialization, and report formatting. *)

open! Core

module Distribution = struct
  type t = {
    count : int;
    mean : float;
    std_dev : float;
    min : float;
    p10 : float;
    p25 : float;
    median : float;
    p75 : float;
    p90 : float;
    max : float;
  }
  [@@deriving sexp, compare, equal]

  let empty =
    {
      count = 0;
      mean = 0.0;
      std_dev = 0.0;
      min = 0.0;
      p10 = 0.0;
      p25 = 0.0;
      median = 0.0;
      p75 = 0.0;
      p90 = 0.0;
      max = 0.0;
    }

  let singleton x =
    {
      count = 1;
      mean = x;
      std_dev = 0.0;
      min = x;
      p10 = x;
      p25 = x;
      median = x;
      p75 = x;
      p90 = x;
      max = x;
    }

  (* Specialize the reduction at each call site so the histogram and the
     sorted array use the same floating-point operations. *)
  let[@inline always] of_sorted ~count ~get ~total ~sum =
    if count = 0 then empty
    else if count = 1 then singleton (get 0)
    else
      let percentile p =
        let pos = p *. Float.of_int (count - 1) in
        let lo = Float.to_int (Float.round_down pos) in
        let hi = Int.min (count - 1) (lo + 1) in
        let frac = pos -. Float.of_int lo in
        let lower = get lo in
        lower +. (frac *. (get hi -. lower))
      in
      let mean = total /. Float.of_int count in
      let sq_diff =
        sum (fun x ->
            let d = x -. mean in
            d *. d)
      in
      {
        count;
        mean;
        std_dev = Float.sqrt (sq_diff /. Float.of_int count);
        min = get 0;
        p10 = percentile 0.10;
        p25 = percentile 0.25;
        median = percentile 0.50;
        p75 = percentile 0.75;
        p90 = percentile 0.90;
        max = get (count - 1);
      }

  let[@inline always] sum values ~f =
    let acc = ref 0.0 in
    for i = 0 to Array.length values - 1 do
      acc := !acc +. f (Float.of_int values.(i))
    done;
    !acc

  (* Every integer from -2^53 to 2^53 is exactly representable in binary64. *)
  let exact_int_limit = 1 lsl 53

  let of_array_inplace values =
    (* Outside the exact range, compare the converted values so the sorter
       can still recognize large runs that round to the same float. *)
    let by_float x y = Float.compare (Float.of_int x) (Float.of_int y) in
    let exact x = x >= -exact_int_limit && x <= exact_int_limit in
    if not (Array.is_sorted values ~compare:by_float) then (
      let compare = if Array.for_all values ~f:exact then Int.compare else by_float in
      Array.sort values ~compare);
    of_sorted ~count:(Array.length values) ~get:(fun i -> Float.of_int values.(i))
      ~total:(sum values ~f:Fn.id) ~sum:(fun f -> sum values ~f)

  let of_ints xs = of_array_inplace (Array.of_list xs)

  let of_column scratch records ~f =
    match Array.length records with
    | 0 -> empty
    | 1 -> singleton (Float.of_int (f records.(0)))
    | _ ->
        let values = Lazy.force scratch in
        Array.iteri records ~f:(fun i r -> values.(i) <- f r);
        of_array_inplace values

  let of_hits records ~f = of_array_inplace (Array.filter_map records ~f)

  let to_string t =
    if t.count = 0 then "n/a"
    else
      sprintf
        "mean %.2f | med %.1f | p25 %.1f | p75 %.1f | p90 %.1f (min %.0f, max %.0f)"
        t.mean t.median t.p25 t.p75 t.p90 t.min t.max
end

module Turn_snapshot = struct
  type t = {
    turn : int;
    lands : int;
    mana_available : int;
    mana_spent : int;
    mana_held_interaction : int;
    cards_in_hand : int;
    permanents : int;
    commander_in_play : bool;
  }
  [@@deriving sexp, compare, equal]
end

module Game_record = struct
  type t = {
    seed : int;
    mulligans_taken : int;
    opening_hand_size : int;
    kept_opening_seven : bool;
    kept_at_seven_cards : bool;
    commander_cast_turn : int option;
    turns : Turn_snapshot.t array;
    goals_reached : (string * int option) list;
  }
  [@@deriving sexp, compare, equal]
end

module Turn_summary = struct
  type t = {
    turn : int;
    lands : Distribution.t;
    mana_available : Distribution.t;
    mana_spent : Distribution.t;
    cards_in_hand : Distribution.t;
    commander_out_rate : float;
    interaction_held_rate : float;
  }
  [@@deriving sexp, compare, equal]
end

module Goal_summary = struct
  type t = {
    goal_name : string;
    reached_count : int;
    reached_rate : float;
    turn_reached : Distribution.t;
    reached_by_turn : float array;
  }
  [@@deriving sexp, compare, equal]
end

module Simulation_summary = struct
  type t = {
    deck_name : string;
    commander_name : string;
    strategy_name : string;
    num_games : int;
    turn_limit : int;
    base_seed : int;
    keep_opening_seven_rate : float;
    keep_seven_cards_rate : float;
    mulligans : Distribution.t;
    opening_hand_size : Distribution.t;
    commander_cast_count : int;
    commander_cast_rate : float;
    commander_cast_turn : Distribution.t;
    by_turn : Turn_summary.t array;
    goals : Goal_summary.t list;
  }
  [@@deriving sexp, compare, equal]
end

let rate num denom =
  if denom = 0 then 0.0 else Float.of_int num /. Float.of_int denom

(* Count common values in one pass. Outliers mark the column for a rescan.
   No per-observation storage survives the scan. *)
module Histogram = struct
  type t = { bins : int array; mutable needs_sort : bool }

  let create ?(len = 64) () = { bins = Array.create ~len 0; needs_sort = false }

  let[@inline always] add t x =
    if x >= 0 && x < Array.length t.bins then t.bins.(x) <- t.bins.(x) + 1
    else t.needs_sort <- true

  (* Keep the variance reduction in sorted order. Multiplying a squared
     difference by a frequency or precomputing it would change rounding. *)
  let sum bins ~f =
    Array.foldi bins ~init:0.0 ~f:(fun x acc n ->
        let x = Float.of_int x in
        let acc = ref acc in
        for _ = 1 to n do
          acc := !acc +. f x
        done;
        !acc)

  let distribution { bins; needs_sort } ~fallback =
    let count = Array.sum (module Int) bins ~f:Fn.id in
    (* All nonnegative integer partial sums up to 2^53 are exact doubles.
       Use the original sorted float reductions above that bound. *)
    if needs_sort || count > Distribution.exact_int_limit / Array.length bins then
      fallback ()
    else
      let rec select rank x =
        let n = bins.(x) in
        if rank < n then Float.of_int x else select (rank - n) (x + 1)
      in
      let total = Array.foldi bins ~init:0 ~f:(fun i acc n -> acc + (i * n)) in
      Distribution.of_sorted ~count ~get:(fun i -> select i 0) ~total:(Float.of_int total)
        ~sum:(fun f -> sum bins ~f)
end

module Turn_counts = struct
  type t = {
    lands : Histogram.t;
    mana_available : Histogram.t;
    mana_spent : Histogram.t;
    cards_in_hand : Histogram.t;
    mutable commander_out : int;
    mutable interaction_held : int;
  }

  let create () =
    {
      lands = Histogram.create ();
      mana_available = Histogram.create ();
      mana_spent = Histogram.create ();
      cards_in_hand = Histogram.create ();
      commander_out = 0;
      interaction_held = 0;
    }

  let[@inline always] add t (s : Turn_snapshot.t) =
    Histogram.add t.lands s.lands;
    Histogram.add t.mana_available s.mana_available;
    Histogram.add t.mana_spent s.mana_spent;
    Histogram.add t.cards_in_hand s.cards_in_hand;
    if s.commander_in_play then t.commander_out <- t.commander_out + 1;
    if s.mana_held_interaction > 0 then t.interaction_held <- t.interaction_held + 1

  let summary ~n ~scratch ~snapshots idx counts : Turn_summary.t =
    let dist get_bins (get_value : Turn_snapshot.t -> int) =
      let fallback () = Distribution.of_column scratch (Lazy.force snapshots) ~f:get_value in
      match counts with
      | None -> fallback ()
      | Some t -> Histogram.distribution (get_bins t) ~fallback
    in
    let fraction get_count test =
      let count =
        match counts with
        | Some t -> get_count t
        | None -> Array.count (Lazy.force snapshots) ~f:test
      in
      rate count n
    in
    {
      turn = idx + 1;
      lands = dist (fun t -> t.lands) (fun s -> s.lands);
      mana_available = dist (fun t -> t.mana_available) (fun s -> s.mana_available);
      mana_spent = dist (fun t -> t.mana_spent) (fun s -> s.mana_spent);
      cards_in_hand = dist (fun t -> t.cards_in_hand) (fun s -> s.cards_in_hand);
      commander_out_rate =
        fraction (fun t -> t.commander_out) (fun s -> s.commander_in_play);
      interaction_held_rate =
        fraction (fun t -> t.interaction_held) (fun s -> s.mana_held_interaction > 0);
    }

  let empty idx : Turn_summary.t =
    {
      turn = idx + 1;
      lands = Distribution.empty;
      mana_available = Distribution.empty;
      mana_spent = Distribution.empty;
      cards_in_hand = Distribution.empty;
      commander_out_rate = 0.0;
      interaction_held_rate = 0.0;
    }

  (* For fewer games sorting small columns costs less than filling histograms.
     Cap the number of simultaneous turns independently of the requested limit. *)
  let min_games = 16
  let max_buffered_turns = 64

  let summarize (records : Game_record.t array) ~scratch ~turn_limit turns =
    let n = Array.length records in
    if n = 0 then Array.init turn_limit ~f:empty
    else
      (* Only materialize snapshots for a turn that needs sorting. All such
         turns share one buffer, used only until their summary has been built. *)
      let buffer = lazy (Array.create ~len:n records.(0).turns.(0)) in
      let snapshots idx =
        let snaps = Lazy.force buffer in
        Array.iteri records ~f:(fun i r -> snaps.(i) <- r.turns.(idx));
        snaps
      in
      (* Array.init evaluates index zero before allocating the result. Keep
         this order for short records and impossible array lengths. *)
      Array.init turn_limit ~f:(fun idx ->
          let counts =
            if n < min_games then None
            else if not (Array.is_empty turns) then Some turns.(idx)
            else (
              let turn = create () in
              Array.iter records ~f:(fun r -> add turn r.turns.(idx));
              Some turn)
          in
          summary ~n ~scratch ~snapshots:(lazy (snapshots idx)) idx counts)
end

module Goal_counts = struct
  type t = { turns : Histogram.t; mutable last_record : int }

  (* Only index a bounded prefix. Later names can reuse an indexed histogram
     or be summarized individually, without buffering every requested goal. *)
  let max_indexed_goals = 1024

  let first_hit entries name =
    match List.Assoc.find_or_null entries ~equal:String.equal name with
    | Null -> None
    | This hit -> hit

  let index goal_names ~turn_limit =
    let by_name = String.Table.create () in
    List.iter (List.take goal_names max_indexed_goals) ~f:(fun name ->
        ignore
          (Hashtbl.find_or_add by_name name ~default:(fun () ->
               { turns = Histogram.create ~len:(turn_limit + 1) (); last_record = -1 })
           : t));
    let distinct = Hashtbl.length by_name in
    let rec add i remaining entries =
      match entries with
      | [] -> ()
      | (name, hit) :: rest ->
          (match Hashtbl.find_or_null by_name name with
          | This goal when goal.last_record <> i ->
              (* The first match wins even if it records a miss. *)
              goal.last_record <- i;
              Option.iter hit ~f:(Histogram.add goal.turns);
              if remaining > 1 then add i (remaining - 1) rest
          | This _ | Null -> add i remaining rest)
    in
    let add_record =
      match goal_names with
      | name :: _ when distinct = 1 ->
          (* Compare directly instead of hashing every entry for one label. *)
          let goal = Hashtbl.find_exn by_name name in
          fun _ entries ->
            Option.iter (first_hit entries name) ~f:(Histogram.add goal.turns)
      | _ -> fun i entries -> if distinct > 0 then add i distinct entries
    in
    by_name, add_record

  let summary (records : Game_record.t array) ~turn_limit by_name goal_name
      : Goal_summary.t =
    let n = Array.length records in
    let hit (r : Game_record.t) = first_hit r.goals_reached goal_name in
    let cumulative_rates bins =
      let cumulative = ref 0 in
      Array.init turn_limit ~f:(fun i ->
          cumulative := !cumulative + bins.(i + 1);
          rate !cumulative n)
    in
    (* Out-of-range hits still count towards the distribution and overall rate. *)
    let turn_reached, reached_by_turn =
      match Hashtbl.find by_name goal_name with
      | Some t ->
          let fallback () = Distribution.of_hits records ~f:hit in
          Histogram.distribution t.turns ~fallback, cumulative_rates t.turns.bins
      | None ->
          let hits = Array.filter_map records ~f:hit in
          if Array.is_empty hits then Distribution.empty, Array.create ~len:turn_limit 0.
          else
            let bins = Array.create ~len:(turn_limit + 1) 0 in
            Array.iter hits ~f:(fun x ->
                if x >= 1 && x <= turn_limit then bins.(x) <- bins.(x) + 1);
            Distribution.of_array_inplace hits, cumulative_rates bins
    in
    {
      goal_name;
      reached_count = turn_reached.count;
      reached_rate = rate turn_reached.count n;
      turn_reached;
      reached_by_turn;
    }
end

let summarize ~deck_name ~commander_name ~strategy_name ~turn_limit ~base_seed
    ~goal_names (records : Game_record.t array) : Simulation_summary.t =
  let n = Array.length records in
  (* Validate the shape before building the goal index or reading goal lists.
     Ragged inputs take the same turn-by-turn path as long games. *)
  let batch =
    n >= Turn_counts.min_games && turn_limit >= 0
    && turn_limit <= Turn_counts.max_buffered_turns
    && Array.for_all records ~f:(fun r -> Array.length r.turns >= turn_limit)
  in
  (* Each fallback finishes sorting its column before the next one starts. *)
  let scratch = lazy (Array.create ~len:n 0) in
  let turns =
    if batch then Array.init turn_limit ~f:(fun _ -> Turn_counts.create ()) else [||]
  in
  let kept_opening_seven = ref 0 in
  let kept_at_seven_cards = ref 0 in
  let mulligans = Histogram.create () in
  let opening_hand_size = Histogram.create () in
  let cmd_turns = Histogram.create () in
  let by_name, add_goals =
    Goal_counts.index (if batch then goal_names else []) ~turn_limit
  in
  Array.iteri records ~f:(fun i r ->
      if r.kept_opening_seven then Int.incr kept_opening_seven;
      if r.kept_at_seven_cards then Int.incr kept_at_seven_cards;
      Histogram.add mulligans r.mulligans_taken;
      Histogram.add opening_hand_size r.opening_hand_size;
      Option.iter r.commander_cast_turn ~f:(Histogram.add cmd_turns);
      for idx = 0 to Array.length turns - 1 do
        Turn_counts.add turns.(idx) r.turns.(idx)
      done;
      add_goals i r.goals_reached);
  let by_turn = Turn_counts.summarize records ~scratch ~turn_limit turns in
  let commander_cast_turn =
    Histogram.distribution cmd_turns ~fallback:(fun () ->
        Distribution.of_hits records ~f:(fun r -> r.commander_cast_turn))
  in
  let commander_cast_count = commander_cast_turn.count in
  let goals = List.map goal_names ~f:(Goal_counts.summary records ~turn_limit by_name) in
  {
    deck_name;
    commander_name;
    strategy_name;
    num_games = n;
    turn_limit;
    base_seed;
    keep_opening_seven_rate = rate !kept_opening_seven n;
    keep_seven_cards_rate = rate !kept_at_seven_cards n;
    mulligans =
      Histogram.distribution mulligans ~fallback:(fun () ->
          Distribution.of_column scratch records ~f:(fun r -> r.mulligans_taken));
    opening_hand_size =
      Histogram.distribution opening_hand_size ~fallback:(fun () ->
          Distribution.of_column scratch records ~f:(fun r -> r.opening_hand_size));
    commander_cast_count;
    commander_cast_rate = rate commander_cast_count n;
    commander_cast_turn;
    by_turn;
    goals;
  }

(* === Pretty-printing === *)

let pct r = sprintf "%5.1f%%" (r *. 100.0)

let format_summary (s : Simulation_summary.t) =
  let buf = Buffer.create 2048 in
  let p fmt = bprintf buf fmt in
  p "==============================================================================\n";
  p " Deck:      %s (Commander: %s)\n" s.deck_name s.commander_name;
  p " Strategy:  %s\n" s.strategy_name;
  p " Config:    %d games | %d turns | seed %d\n" s.num_games s.turn_limit s.base_seed;
  p "==============================================================================\n\n";
  p "Mulligan & Opening Hand\n";
  p "  Kept opening 7 (0 mulls):   %s\n" (pct s.keep_opening_seven_rate);
  p "  Kept at 7 cards (<=1 mull): %s\n" (pct s.keep_seven_cards_rate);
  p "  Mulligans taken:            mean %.2f (med %.1f, p90 %.1f, max %.0f)\n"
    s.mulligans.mean s.mulligans.median s.mulligans.p90 s.mulligans.max;
  p "  Opening hand size kept:     mean %.2f (med %.1f, p10 %.1f)\n\n"
    s.opening_hand_size.mean s.opening_hand_size.median s.opening_hand_size.p10;
  p "Commander Cast Timing\n";
  p "  Cast within %d turns:        %s (%d/%d games)\n"
    s.turn_limit (pct s.commander_cast_rate) s.commander_cast_count s.num_games;
  p "  Cast turn (when cast):      %s\n\n" (Distribution.to_string s.commander_cast_turn);
  p "Turn-by-Turn Progression\n";
  p "  Turn | Lands (mean/med) | Mana Avail (mean/med/p90) | Mana Spent | Hand (mean/med) | Cmdr Out | Inter Up\n";
  p "  -----+------------------+---------------------------+------------+-----------------+----------+---------\n";
  Array.iter s.by_turn ~f:(fun (ts : Turn_summary.t) ->
      p
        "   T%-2d | %5.2f / %4.1f     | %5.2f / %4.1f / %4.1f       | %5.2f      | %5.2f / %4.1f    | %s   | %s\n"
        ts.turn ts.lands.mean ts.lands.median ts.mana_available.mean
        ts.mana_available.median ts.mana_available.p90 ts.mana_spent.mean
        ts.cards_in_hand.mean ts.cards_in_hand.median
        (pct ts.commander_out_rate) (pct ts.interaction_held_rate));
  if not (List.is_empty s.goals) then (
    let name_w =
      List.fold s.goals ~init:24 ~f:(fun acc (g : Goal_summary.t) ->
          Int.max acc (String.length g.goal_name))
    in
    p "\nCustom Goal Predicates\n";
    List.iter s.goals ~f:(fun (g : Goal_summary.t) ->
        p "  %-*s %s (%d/%d) | %s\n" name_w g.goal_name (pct g.reached_rate)
          g.reached_count s.num_games (Distribution.to_string g.turn_reached));
    let num_turns =
      List.fold s.goals ~init:0 ~f:(fun acc (g : Goal_summary.t) ->
          Int.max acc (Array.length g.reached_by_turn))
    in
    if num_turns > 0 then (
      p "\nTurn-by-Turn Goal / Combo Assembly Rate (Cumulative %%)\n";
      p "  %-*s" name_w "Goal";
      for t = 1 to num_turns do
        p " | %6s" (sprintf "T%d" t)
      done;
      p "\n";
      p "  %s" (String.make (name_w + 1) '-');
      for t = 1 to num_turns do
        if t = 1 then p "+-%s" (String.make 6 '-')
        else p "-+-%s" (String.make 6 '-')
      done;
      p "\n";
      List.iter s.goals ~f:(fun (g : Goal_summary.t) ->
          p "  %-*s" name_w g.goal_name;
          for idx = 0 to num_turns - 1 do
            let r =
              if idx < Array.length g.reached_by_turn then g.reached_by_turn.(idx)
              else g.reached_rate
            in
            p " | %s" (pct r)
          done;
          p "\n")));
  Buffer.contents buf

let format_comparison (a : Simulation_summary.t) (b : Simulation_summary.t) =
  let buf = Buffer.create 2048 in
  let p fmt = bprintf buf fmt in
  let delta_f x y = sprintf "%+.2f" (y -. x) in
  let delta_pct x y = sprintf "%+.1fpp" ((y -. x) *. 100.0) in
  p "==============================================================================\n";
  p " HEAD-TO-HEAD COMPARISON (%d games | %d turns | seed %d)\n"
    a.num_games a.turn_limit a.base_seed;
  p "   [A] %s (%s) — strategy: %s\n" a.deck_name a.commander_name a.strategy_name;
  p "   [B] %s (%s) — strategy: %s\n" b.deck_name b.commander_name b.strategy_name;
  p "==============================================================================\n\n";
  p "  %-30s | %-14s | %-14s | %-12s\n" "Metric" "Run A" "Run B" "Delta (B-A)";
  p "  -------------------------------+----------------+----------------+-------------\n";
  p "  %-30s | %-14s | %-14s | %-12s\n" "Keep opening 7 (0 mulls)"
    (pct a.keep_opening_seven_rate) (pct b.keep_opening_seven_rate)
    (delta_pct a.keep_opening_seven_rate b.keep_opening_seven_rate);
  p "  %-30s | %-14s | %-14s | %-12s\n" "Keep at 7 cards (<=1 mull)"
    (pct a.keep_seven_cards_rate) (pct b.keep_seven_cards_rate)
    (delta_pct a.keep_seven_cards_rate b.keep_seven_cards_rate);
  p "  %-30s | %-14.2f | %-14.2f | %-12s\n" "Avg mulligans taken"
    a.mulligans.mean b.mulligans.mean
    (delta_f a.mulligans.mean b.mulligans.mean);
  p "  %-30s | %-14s | %-14s | %-12s\n" "Commander cast rate"
    (pct a.commander_cast_rate) (pct b.commander_cast_rate)
    (delta_pct a.commander_cast_rate b.commander_cast_rate);
  let cmd_a =
    if a.commander_cast_count = 0 then "n/a"
    else sprintf "%.2f (med %.1f)" a.commander_cast_turn.mean a.commander_cast_turn.median
  in
  let cmd_b =
    if b.commander_cast_count = 0 then "n/a"
    else sprintf "%.2f (med %.1f)" b.commander_cast_turn.mean b.commander_cast_turn.median
  in
  let cmd_d =
    if a.commander_cast_count = 0 || b.commander_cast_count = 0 then "n/a"
    else delta_f a.commander_cast_turn.mean b.commander_cast_turn.mean
  in
  p "  %-30s | %-14s | %-14s | %-12s\n" "Commander cast turn (mean)" cmd_a cmd_b cmd_d;
  let max_turn = Int.min (Array.length a.by_turn) (Array.length b.by_turn) in
  let key_turns =
    [ 3; 5; a.turn_limit ]
    |> List.filter ~f:(fun t -> t >= 1 && t <= max_turn)
    |> List.dedup_and_sort ~compare:Int.compare
  in
  List.iter key_turns ~f:(fun t ->
      let ta = a.by_turn.(t - 1) in
      let tb = b.by_turn.(t - 1) in
      p "  %-30s | %-14.2f | %-14.2f | %-12s\n" (sprintf "T%d mean lands" t)
        ta.lands.mean tb.lands.mean (delta_f ta.lands.mean tb.lands.mean);
      p "  %-30s | %-14.2f | %-14.2f | %-12s\n" (sprintf "T%d mean mana available" t)
        ta.mana_available.mean tb.mana_available.mean
        (delta_f ta.mana_available.mean tb.mana_available.mean);
      p "  %-30s | %-14.2f | %-14.2f | %-12s\n" (sprintf "T%d mean cards in hand" t)
        ta.cards_in_hand.mean tb.cards_in_hand.mean
        (delta_f ta.cards_in_hand.mean tb.cards_in_hand.mean);
      p "  %-30s | %-14s | %-14s | %-12s\n" (sprintf "T%d interaction held up" t)
        (pct ta.interaction_held_rate) (pct tb.interaction_held_rate)
        (delta_pct ta.interaction_held_rate tb.interaction_held_rate));
  (match List.zip a.goals b.goals with
  | Ok pairs when not (List.is_empty pairs) ->
      let name_w =
        List.fold pairs ~init:30 ~f:(fun acc ((ga : Goal_summary.t), _) ->
            Int.max acc (String.length ga.goal_name))
      in
      let fmt_goal_cell (g : Goal_summary.t) =
        if g.reached_count = 0 then sprintf "%s (n/a)" (pct g.reached_rate)
        else sprintf "%s (T%.1f)" (pct g.reached_rate) g.turn_reached.median
      in
      let fmt_goal_delta (ga : Goal_summary.t) (gb : Goal_summary.t) =
        let rate_d = delta_pct ga.reached_rate gb.reached_rate in
        if ga.reached_count = 0 || gb.reached_count = 0 then
          sprintf "%s (n/a)" rate_d
        else
          let turn_d = gb.turn_reached.median -. ga.turn_reached.median in
          sprintf "%s (%+.1fT)" rate_d turn_d
      in
      p "\n  %-*s | %-14s | %-14s | %s\n" name_w "Goal Predicates" "Run A (med)"
        "Run B (med)" "Delta (B-A)";
      p "  %s+----------------+----------------+---------------\n"
        (String.make (name_w + 1) '-');
      List.iter pairs ~f:(fun ((ga : Goal_summary.t), (gb : Goal_summary.t)) ->
          p "  %-*s | %-14s | %-14s | %s\n" name_w ga.goal_name
            (fmt_goal_cell ga) (fmt_goal_cell gb) (fmt_goal_delta ga gb))
  | _ -> ());
  Buffer.contents buf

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

  let percentile_sorted sorted p =
    let n = Array.length sorted in
    if n = 0 then 0.0
    else if n = 1 then sorted.(0)
    else
      let pos = p *. Float.of_int (n - 1) in
      let lo = Float.to_int (Float.round_down pos) in
      let hi = Int.min (n - 1) (lo + 1) in
      let frac = pos -. Float.of_int lo in
      sorted.(lo) +. (frac *. (sorted.(hi) -. sorted.(lo)))

  let of_floats xs =
    let arr = Array.of_list xs in
    let n = Array.length arr in
    if n = 0 then empty
    else (
      Array.sort arr ~compare:Float.compare;
      let sum = Array.sum (module Float) arr ~f:Fn.id in
      let mean = sum /. Float.of_int n in
      let sq_diff =
        Array.sum (module Float) arr ~f:(fun x ->
            let d = x -. mean in
            d *. d)
      in
      let std_dev = Float.sqrt (sq_diff /. Float.of_int n) in
      {
        count = n;
        mean;
        std_dev;
        min = arr.(0);
        p10 = percentile_sorted arr 0.10;
        p25 = percentile_sorted arr 0.25;
        median = percentile_sorted arr 0.50;
        p75 = percentile_sorted arr 0.75;
        p90 = percentile_sorted arr 0.90;
        max = arr.(n - 1);
      })

  let of_ints xs = of_floats (List.map xs ~f:Float.of_int)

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

let summarize ~deck_name ~commander_name ~strategy_name ~turn_limit ~base_seed
    ~goal_names (records : Game_record.t array) : Simulation_summary.t =
  let n = Array.length records in
  let rec_list = Array.to_list records in
  let kept_seven = List.count rec_list ~f:(fun r -> r.kept_opening_seven) in
  let kept_at_7 = List.count rec_list ~f:(fun r -> r.kept_at_seven_cards) in
  let mulligans =
    Distribution.of_ints (List.map rec_list ~f:(fun r -> r.mulligans_taken))
  in
  let opening_hand_size =
    Distribution.of_ints (List.map rec_list ~f:(fun r -> r.opening_hand_size))
  in
  let cmd_turns = List.filter_map rec_list ~f:(fun r -> r.commander_cast_turn) in
  let commander_cast_count = List.length cmd_turns in
  let by_turn =
    Array.init turn_limit ~f:(fun idx ->
        let turn = idx + 1 in
        let snaps =
          List.filter_map rec_list ~f:(fun r ->
              Option.some_if (idx < Array.length r.turns) r.turns.(idx))
        in
        let total = List.length snaps in
        let cmd_out = List.count snaps ~f:(fun s -> s.commander_in_play) in
        let inter_held = List.count snaps ~f:(fun s -> s.mana_held_interaction > 0) in
        {
          Turn_summary.turn;
          lands = Distribution.of_ints (List.map snaps ~f:(fun s -> s.lands));
          mana_available =
            Distribution.of_ints (List.map snaps ~f:(fun s -> s.mana_available));
          mana_spent =
            Distribution.of_ints (List.map snaps ~f:(fun s -> s.mana_spent));
          cards_in_hand =
            Distribution.of_ints (List.map snaps ~f:(fun s -> s.cards_in_hand));
          commander_out_rate = rate cmd_out total;
          interaction_held_rate = rate inter_held total;
        })
  in
  let goals =
    let len = Int.max 0 turn_limit in
    List.map goal_names ~f:(fun goal_name ->
        let turns =
          List.filter_map rec_list ~f:(fun r ->
              match List.Assoc.find r.goals_reached ~equal:String.equal goal_name with
              | Some (Some t) -> Some t
              | _ -> None)
        in
        let reached_count = List.length turns in
        let on_turn = Array.create ~len 0 in
        List.iter turns ~f:(fun t ->
            if t >= 1 && t <= len then on_turn.(t - 1) <- on_turn.(t - 1) + 1);
        let cum = ref 0 in
        let reached_by_turn =
          Array.init len ~f:(fun idx ->
              cum := !cum + on_turn.(idx);
              rate !cum n)
        in
        {
          Goal_summary.goal_name;
          reached_count;
          reached_rate = rate reached_count n;
          turn_reached = Distribution.of_ints turns;
          reached_by_turn;
        })
  in
  {
    deck_name;
    commander_name;
    strategy_name;
    num_games = n;
    turn_limit;
    base_seed;
    keep_opening_seven_rate = rate kept_seven n;
    keep_seven_cards_rate = rate kept_at_7 n;
    mulligans;
    opening_hand_size;
    commander_cast_count;
    commander_cast_rate = rate commander_cast_count n;
    commander_cast_turn = Distribution.of_ints cmd_turns;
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

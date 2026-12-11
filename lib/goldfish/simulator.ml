(** Monte Carlo simulation engine with reproducible per-game seeding,
    custom goal predicates, and optional OCaml 5 Domain parallelism. *)

open! Core

module Combo_zone = struct
  type t =
    | In_hand_or_play
    | On_battlefield
  [@@deriving sexp, compare, equal]

  let of_poly = function
    | `In_hand_or_play -> In_hand_or_play
    | `On_battlefield -> On_battlefield
end

type goal_predicate = {
  name : string;
  check : Game_state.t -> bool;
}

let combo_registry_mutex = Stdlib.Mutex.create ()

let combo_registry :
    (Game_state.t -> bool, string list list) Stdlib.Ephemeron.K1.Bucket.t =
  Stdlib.Ephemeron.K1.Bucket.make ()

let register_combo_slots ~check ~slots =
  if not (List.is_empty slots) then
    Stdlib.Mutex.protect combo_registry_mutex (fun () ->
        Stdlib.Ephemeron.K1.Bucket.add combo_registry check slots)

let combo_slots_of_goal (g : goal_predicate) : string list list =
  Stdlib.Mutex.protect combo_registry_mutex (fun () ->
      Stdlib.Ephemeron.K1.Bucket.find combo_registry g.check
      |> Option.value ~default:[])

let normalize_slot_key slot =
  List.map slot ~f:(fun s -> String.lowercase (Card.front_face_name s))

let priority_tutor_targets_of_goals (goals : goal_predicate list) :
    string list list =
  let seen = ref [] in
  List.concat_map goals ~f:combo_slots_of_goal
  |> List.filter ~f:(fun slot ->
         let key = normalize_slot_key slot in
         if List.mem !seen key ~equal:[%equal: string list] then false
         else (
           seen := key :: !seen;
           true))

type config = {
  num_games : int;
  turn_limit : int;
  base_seed : int;
  starting_life : int;
  free_first_mulligan : bool;
  max_mulligans : int;
  draw_on_turn_one : bool;
  domains : int;
  goals : goal_predicate list;
}

let default_config =
  {
    num_games = 1000;
    turn_limit = 8;
    base_seed = 42;
    starting_life = 40;
    free_first_mulligan = true;
    max_mulligans = 4;
    draw_on_turn_one = true;
    domains = 1;
    goals = [];
  }

(* === Built-in goal predicates === *)

let goal_commander_cast : goal_predicate =
  {
    name = "commander-cast";
    check =
      (fun st ->
        let pid = st.Game_state.active_player in
        Game_state.commander_on_battlefield st pid
        || (Game_state.player st pid).commander_casts > 0);
  }

let goal_mana_threshold n : goal_predicate =
  {
    name = sprintf "mana>=%d" n;
    check =
      (fun st ->
        Game_state.total_mana_capacity st st.Game_state.active_player >= n);
  }

let goal_lands_threshold n : goal_predicate =
  {
    name = sprintf "lands>=%d" n;
    check =
      (fun st ->
        List.length (Game_state.player_lands st st.Game_state.active_player) >= n);
  }

let goal_hand_size n : goal_predicate =
  {
    name = sprintf "hand>=%d" n;
    check =
      (fun st ->
        List.length (Game_state.active_player_state st).hand >= n);
  }

let goal_permanents n : goal_predicate =
  {
    name = sprintf "permanents>=%d" n;
    check =
      (fun st ->
        List.length (Game_state.player_permanents st st.Game_state.active_player) >= n);
  }

let rec combo_slots_satisfied available = function
  | [] -> true
  | slot :: rest ->
      let rec try_pick prefix = function
        | [] -> false
        | card :: suffix ->
            if
              List.exists slot ~f:(fun target -> Card.name_matches ~target card)
              && combo_slots_satisfied (List.rev_append prefix suffix) rest
            then true
            else try_pick (card :: prefix) suffix
      in
      try_pick [] available

let format_combo_slots slots =
  List.map slots ~f:(String.concat ~sep:"|") |> String.concat ~sep:"+"

let goal_combo ?name ~(zone : [ `In_hand_or_play | `On_battlefield ])
    (slots : string list list) : goal_predicate =
  let clean_slots =
    List.map slots ~f:(fun alts ->
        List.map alts ~f:String.strip |> List.filter ~f:(Fn.non String.is_empty))
    |> List.filter ~f:(Fn.non List.is_empty)
  in
  let combo_zone = Combo_zone.of_poly zone in
  let default_name =
    let prefix =
      match combo_zone with
      | Combo_zone.In_hand_or_play -> "combo"
      | Combo_zone.On_battlefield -> "combo-in-play"
    in
    sprintf "%s:%s" prefix (format_combo_slots clean_slots)
  in
  let goal_name = Option.value name ~default:default_name in
  let check st =
    let pid = st.Game_state.active_player in
    let bf_cards =
      List.map (Game_state.player_permanents st pid) ~f:(fun perm -> perm.card)
    in
    let available =
      match combo_zone with
      | Combo_zone.On_battlefield -> bf_cards
      | Combo_zone.In_hand_or_play -> (Game_state.player st pid).hand @ bf_cards
    in
    (not (List.is_empty clean_slots)) && combo_slots_satisfied available clean_slots
  in
  register_combo_slots ~check ~slots:clean_slots;
  { name = goal_name; check }

let parse_combo_prefix lhs_raw =
  let s = String.strip lhs_raw in
  let lower = String.lowercase s in
  if String.equal lower "combo" then Some (Ok (`In_hand_or_play, None))
  else if String.equal lower "combo-in-play" then Some (Ok (`On_battlefield, None))
  else if String.is_prefix lower ~prefix:"combo[" && String.is_suffix s ~suffix:"]"
  then
    let label = String.strip (String.slice s 6 (String.length s - 1)) in
    if String.is_empty label then
      Some (Or_error.error_s [%message "Empty combo label" (lhs_raw : string)])
    else Some (Ok (`In_hand_or_play, Some label))
  else if
    String.is_prefix lower ~prefix:"combo-in-play["
    && String.is_suffix s ~suffix:"]"
  then
    let label = String.strip (String.slice s 14 (String.length s - 1)) in
    if String.is_empty label then
      Some (Or_error.error_s [%message "Empty combo label" (lhs_raw : string)])
    else Some (Ok (`On_battlefield, Some label))
  else None

let parse_combo_slots ~spec rhs =
  let rhs = String.strip rhs in
  if String.is_empty rhs then
    Or_error.error_s
      [%message "Combo goal requires at least one card slot" (spec : string)]
  else
    String.split rhs ~on:'+'
    |> List.map ~f:(fun slot_raw ->
           let slot_s = String.strip slot_raw in
           if String.is_empty slot_s then
             Or_error.error_s [%message "Empty slot in combo goal" (spec : string)]
           else
             let alts = String.split slot_s ~on:'|' |> List.map ~f:String.strip in
             if List.exists alts ~f:String.is_empty then
               Or_error.error_s
                 [%message "Empty alternative in combo goal" (spec : string)]
             else Ok alts)
    |> Or_error.combine_errors

let parse_goal_spec spec =
  let raw = String.strip spec in
  let lower = String.lowercase raw in
  if String.equal lower "commander" || String.equal lower "commander-cast" then
    Ok goal_commander_cast
  else
    match String.lsplit2 raw ~on:':' with
    | None ->
        Or_error.error_s
          [%message
            "Unknown goal spec (supported: commander, mana:N, lands:N, hand:N, permanents:N, combo:A+B, combo-in-play:A+B)"
              (spec : string)]
    | Some (lhs_raw, rhs_raw) -> (
        let lhs = String.lowercase (String.strip lhs_raw) in
        let rhs = String.strip rhs_raw in
        match parse_combo_prefix lhs_raw with
        | Some (Error _ as err) -> err
        | Some (Ok (zone, label)) ->
            let open Or_error.Let_syntax in
            let%map slots = parse_combo_slots ~spec rhs in
            goal_combo ?name:label ~zone slots
        | None -> (
            match lhs with
            | "mana" -> (
                match Int.of_string_opt rhs with
                | Some n when n > 0 -> Ok (goal_mana_threshold n)
                | _ ->
                    Or_error.error_s
                      [%message "Invalid mana goal threshold" (spec : string)])
            | "lands" -> (
                match Int.of_string_opt rhs with
                | Some n when n > 0 -> Ok (goal_lands_threshold n)
                | _ ->
                    Or_error.error_s
                      [%message "Invalid lands goal threshold" (spec : string)])
            | "hand" -> (
                match Int.of_string_opt rhs with
                | Some n when n > 0 -> Ok (goal_hand_size n)
                | _ ->
                    Or_error.error_s
                      [%message "Invalid hand goal threshold" (spec : string)])
            | "permanents" | "board" -> (
                match Int.of_string_opt rhs with
                | Some n when n > 0 -> Ok (goal_permanents n)
                | _ ->
                    Or_error.error_s
                      [%message "Invalid permanents goal threshold" (spec : string)])
            | _ ->
                Or_error.error_s
                  [%message
                    "Unknown goal spec (supported: commander, mana:N, lands:N, hand:N, permanents:N, combo:A+B, combo-in-play:A+B)"
                      (spec : string)]))

(* === Deterministic per-game seed derivation (SplitMix64 mixing) === *)

let derive_seed base_seed game_index =
  let open Int64 in
  let x = of_int base_seed + (of_int (Int.succ game_index) * 0x9e3779b97f4a7c15L) in
  let x = (x lxor shift_right_logical x 30) * 0xbf58476d1ce4e5b9L in
  let x = (x lxor shift_right_logical x 27) * 0x94d049bb133111ebL in
  let x = x lxor shift_right_logical x 31 in
  Int.(to_int_trunc x land max_value)

(* === Single-game execution === *)

let run_mulligans (module S : Strategy.STRATEGY) config (deck : Deck.t) state =
  let pid = state.Game_state.active_player in
  let rec loop st mulls =
    let st = Game_state.draw_cards st pid 7 in
    let hand = (Game_state.player st pid).hand in
    let keep =
      mulls >= config.max_mulligans
      || S.decide_mulligan ~mulligans_taken:mulls ~hand ~commander:deck.commander
    in
    if keep then
      let to_bottom =
        if config.free_first_mulligan then Int.max 0 (mulls - 1) else mulls
      in
      let st =
        if to_bottom <= 0 then st
        else
          let indices =
            S.choose_bottom_cards ~count:to_bottom ~hand ~commander:deck.commander
          in
          Game_state.put_hand_indices_on_bottom st pid indices
      in
      Game_state.update_player st pid ~f:(fun pl -> { pl with mulligans_taken = mulls })
    else
      let st = Game_state.return_hand_to_library_and_shuffle st pid in
      loop st (mulls + 1)
  in
  loop state 0

let playable_options state pid =
  let p = Game_state.player state pid in
  let avail = Game_state.potential_mana_pool state pid in
  let playable_hand =
    List.filter_mapi p.hand ~f:(fun i (c : Card.t) ->
        Option.some_if ((not (Card.is_land c)) && Mana.Pool.can_pay avail c.mana_cost) (i, c))
  in
  let playable_cmd =
    List.filter_mapi p.command_zone ~f:(fun i c ->
        let cost = Card.effective_cost_with_tax ~commander_tax:p.commander_tax c in
        Option.some_if (Mana.Pool.can_pay avail cost) (i, c))
  in
  (avail, playable_hand, playable_cmd)

let play_lands_phase (module S : Strategy.STRATEGY) state =
  let pid = state.Game_state.active_player in
  let rec loop st =
    if not (Game_state.can_play_land st pid) then st
    else
      match S.choose_land_drop st with
      | None -> st
      | Some idx -> (
          match Game_state.play_land_from_hand st pid idx with
          | None -> st
          | Some next_st -> loop next_st)
  in
  loop state

let play_main_phase (module S : Strategy.STRATEGY) state =
  let pid = state.Game_state.active_player in
  let mana_spent = ref 0 in
  let mana_held = ref 0 in
  let rec loop st steps =
    if steps > 40 then st
    else
      let st = play_lands_phase (module S) st in
      let avail, playable_hand, playable_cmd = playable_options st pid in
      if List.is_empty playable_hand && List.is_empty playable_cmd then st
      else
        match
          S.choose_cast st ~available_mana:avail ~playable_hand
            ~playable_command_zone:playable_cmd
        with
        | Strategy.Pass -> st
        | Strategy.Hold_mana reserved ->
            mana_held := Int.max !mana_held reserved;
            st
        | Strategy.Cast (Strategy.From_hand idx) -> (
            let p = Game_state.player st pid in
            let cmc =
              Option.value_map (List.nth p.hand idx) ~default:0 ~f:(fun c -> c.Card.cmc)
            in
            match Game_state.cast_from_hand st pid idx with
            | None -> st
            | Some next_st ->
                mana_spent := !mana_spent + cmc;
                loop next_st (steps + 1))
        | Strategy.Cast (Strategy.From_command_zone idx) -> (
            let p = Game_state.player st pid in
            let eff_cmc =
              Option.value_map (List.nth p.command_zone idx) ~default:0 ~f:(fun c ->
                  Mana.Cost.cmc
                    (Card.effective_cost_with_tax ~commander_tax:p.commander_tax c))
            in
            match Game_state.cast_from_command_zone st pid idx with
            | None -> st
            | Some next_st ->
                mana_spent := !mana_spent + eff_cmc;
                loop next_st (steps + 1))
  in
  let final_st = loop { state with phase = Main1 } 0 in
  let p_end = Game_state.player final_st pid in
  let open_mana = Game_state.potential_mana_pool final_st pid in
  let has_payable_inter =
    List.exists p_end.hand ~f:(fun (c : Card.t) ->
        Card.is_instant_interaction c && Mana.Pool.can_pay open_mana c.mana_cost)
  in
  let held =
    if has_payable_inter then Int.max !mana_held (Mana.Pool.total open_mana)
    else !mana_held
  in
  (final_st, !mana_spent, held)

let run_single_game_with_targets ~priority_tutor_targets
    (module S : Strategy.STRATEGY) config (deck : Deck.t) ~seed :
    Stats.Game_record.t =
  let st =
    Game_state.init_solitaire ~seed ~starting_life:config.starting_life
      ~priority_tutor_targets deck
    |> run_mulligans (module S) config deck
  in
  let pid = st.active_player in
  let p0 = Game_state.player st pid in
  let mulligans_taken = p0.mulligans_taken in
  let opening_hand_size = List.length p0.hand in
  let kept_opening_seven = mulligans_taken = 0 in
  let kept_at_seven_cards = opening_hand_size = 7 in
  let commander_cast_turn = ref None in
  let goals_arr = Array.of_list config.goals in
  let goal_first_turns = Array.create ~len:(Array.length goals_arr) None in
  let snapshots =
    Array.create ~len:config.turn_limit
      {
        Stats.Turn_snapshot.turn = 0;
        lands = 0;
        mana_available = 0;
        mana_spent = 0;
        mana_held_interaction = 0;
        cards_in_hand = 0;
        permanents = 0;
        commander_in_play = false;
      }
  in
  let st_ref = ref st in
  for turn_idx = 0 to config.turn_limit - 1 do
    let turn = turn_idx + 1 in
    let st = Game_state.start_turn !st_ref in
    let st =
      if turn > 1 || config.draw_on_turn_one then
        Game_state.draw_one { st with phase = Draw } pid
      else st
    in
    let st, mana_spent, mana_held = play_main_phase (module S) st in
    let p = Game_state.player st pid in
    if Option.is_none !commander_cast_turn && p.commander_casts > 0 then
      commander_cast_turn := Some turn;
    for gi = 0 to Array.length goals_arr - 1 do
      if Option.is_none goal_first_turns.(gi) && goals_arr.(gi).check st then
        goal_first_turns.(gi) <- Some turn
    done;
    let mana_available = Game_state.total_mana_capacity st pid in
    let lands = List.length (Game_state.player_lands st pid) in
    let permanents = List.length (Game_state.player_permanents st pid) in
    let commander_in_play = Game_state.commander_on_battlefield st pid in
    let st = Game_state.cleanup_step st in
    let cards_in_hand = List.length (Game_state.player st pid).hand in
    snapshots.(turn_idx) <-
      {
        Stats.Turn_snapshot.turn;
        lands;
        mana_available;
        mana_spent;
        mana_held_interaction = mana_held;
        cards_in_hand;
        permanents;
        commander_in_play;
      };
    st_ref := st
  done;
  let goals_reached =
    Array.mapi goals_arr ~f:(fun gi g -> (g.name, goal_first_turns.(gi)))
    |> Array.to_list
  in
  {
    Stats.Game_record.seed;
    mulligans_taken;
    opening_hand_size;
    kept_opening_seven;
    kept_at_seven_cards;
    commander_cast_turn = !commander_cast_turn;
    turns = snapshots;
    goals_reached;
  }

let run_single_game (module S : Strategy.STRATEGY) config (deck : Deck.t) ~seed :
    Stats.Game_record.t =
  let priority_tutor_targets = priority_tutor_targets_of_goals config.goals in
  run_single_game_with_targets ~priority_tutor_targets (module S) config deck ~seed

(* === Batch Monte Carlo runner (with OCaml 5 Domain parallelism) === *)

let run_games ~strategy:(module S : Strategy.STRATEGY) ~config (deck : Deck.t) :
    Stats.Game_record.t array =
  let n = Int.max 0 config.num_games in
  if n = 0 then [||]
  else
    let priority_tutor_targets = priority_tutor_targets_of_goals config.goals in
    let max_d = Int.max 1 (Stdlib.Domain.recommended_domain_count ()) in
    let num_domains = Int.max 1 (Int.min (Int.min config.domains max_d) n) in
    if num_domains = 1 then
      Array.init n ~f:(fun i ->
          let seed = derive_seed config.base_seed i in
          run_single_game_with_targets ~priority_tutor_targets (module S) config
            deck ~seed)
    else
      let chunk_size = (n + num_domains - 1) / num_domains in
      let spawn_chunk d =
        let start_idx = d * chunk_size in
        let end_idx = Int.min n (start_idx + chunk_size) in
        Option.some_if (start_idx < end_idx)
          ((Stdlib.Domain.spawn [@alert "-do_not_spawn_domains-unsafe_multidomain"])
             (fun () ->
               Array.init (end_idx - start_idx) ~f:(fun offset ->
                   let i = start_idx + offset in
                   let seed = derive_seed config.base_seed i in
                   run_single_game_with_targets ~priority_tutor_targets (module S)
                     config deck ~seed)))
      in
      let handles = List.init num_domains ~f:spawn_chunk |> List.filter_opt in
      let chunks = List.map handles ~f:Stdlib.Domain.join in
      Array.concat chunks

let simulate ~strategy:(module S : Strategy.STRATEGY) ?(config = default_config)
    (deck : Deck.t) : Stats.Simulation_summary.t =
  let records = run_games ~strategy:(module S) ~config deck in
  let goal_names = List.map config.goals ~f:(fun g -> g.name) in
  Stats.summarize ~deck_name:deck.name ~commander_name:deck.commander.name
    ~strategy_name:S.name ~turn_limit:config.turn_limit
    ~base_seed:config.base_seed ~goal_names records

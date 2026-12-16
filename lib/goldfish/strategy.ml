(** Pluggable goldfishing strategies via the [STRATEGY] module signature. *)

open! Core

type cast_target =
  | From_hand of int
  | From_command_zone of int
[@@deriving sexp, compare, equal]

type action =
  | Cast of cast_target
  | Hold_mana of int
  | Pass
[@@deriving sexp, compare, equal]

module type STRATEGY = sig @@ portable
  val name : string
  val description : string

  val decide_mulligan :
    mulligans_taken:int ->
    hand:Card.t list ->
    commander:Card.t ->
    bool

  val choose_bottom_cards :
    count:int ->
    hand:Card.t list ->
    commander:Card.t ->
    int list

  val choose_land_drop : Game_state.t -> int option

  val choose_cast :
    Game_state.t ->
    available_mana:Mana.Pool.t ->
    playable_hand:(int * Card.t) list ->
    playable_command_zone:(int * Card.t) list ->
    action
end

(* === Shared strategy helpers === *)

let count_lands hand = List.count hand ~f:Card.is_land

let has_fast_mana hand =
  List.exists hand ~f:(fun (c : Card.t) ->
      (not (Card.is_land c)) && Card.is_mana_producer c && c.cmc <= 1)

let has_early_ramp hand =
  List.exists hand ~f:(fun (c : Card.t) -> Card.is_ramp c && c.cmc <= 3)

let has_early_play hand =
  List.exists hand ~f:(fun (c : Card.t) -> (not (Card.is_land c)) && c.cmc <= 2)

let is_goldfish_proactive (c : Card.t) =
  if Card.is_permanent c then true
  else if Card.is_ramp c || Card.is_card_draw c || Card.is_tutor c then true
  else not (Card.is_interaction c)

let color_bit = function
  | Mana.Color.White -> 1 lsl 0
  | Blue -> 1 lsl 1
  | Black -> 1 lsl 2
  | Red -> 1 lsl 3
  | Green -> 1 lsl 4

let card_cost_color_mask (c : Card.t) =
  let cost = c.mana_cost in
  let m =
    (if cost.white > 0 then 1 lsl 0 else 0)
    lor (if cost.blue > 0 then 1 lsl 1 else 0)
    lor (if cost.black > 0 then 1 lsl 2 else 0)
    lor (if cost.red > 0 then 1 lsl 3 else 0)
    lor (if cost.green > 0 then 1 lsl 4 else 0)
  in
  let rec add_special acc = function
    | [] -> acc
    | Mana.Special_pip.Hybrid (a, b) :: tl
    | Hybrid_phyrexian (a, b) :: tl ->
        add_special (acc lor color_bit a lor color_bit b) tl
    | (Two_brid c | Colorless_hybrid c | Phyrexian c) :: tl ->
        add_special (acc lor color_bit c) tl
  in
  add_special m cost.special_pips

let colors_on_battlefield_mask state pid =
  let rec add_abilities acc = function
    | [] -> acc
    | Card.Ability.Mana_producer { produces; _ } :: tl ->
        let acc =
          match produces with
          | Mana.Production.Fixed c -> acc lor color_bit c
          | Choice cs ->
              List.fold cs ~init:acc ~f:(fun a c -> a lor color_bit c)
          | Any_color -> acc lor 0b11111
          | Colorless -> acc
        in
        add_abilities acc tl
    | _ :: tl -> add_abilities acc tl
  in
  let rec loop acc = function
    | [] -> acc
    | (perm : Game_state.Permanent.t) :: tl ->
        if Game_state.Player_id.equal perm.controller pid then
          loop (add_abilities acc perm.card.abilities) tl
        else loop acc tl
  in
  loop 0 state.Game_state.battlefield

let needed_colors_mask state pid =
  let p = Game_state.player state pid in
  let existing = colors_on_battlefield_mask state pid in
  let hand_mask =
    List.fold p.hand ~init:0 ~f:(fun acc c ->
        if Card.is_land c then acc else acc lor card_cost_color_mask c)
  in
  let cmd_mask =
    List.fold p.command_zone ~init:0 ~f:(fun acc c ->
        acc lor card_cost_color_mask c)
  in
  (hand_mask lor cmd_mask) land lnot existing

let count_land_color_hits ~mask (c : Card.t) =
  let rec count_list acc = function
    | [] -> acc
    | col :: tl ->
        count_list (if mask land color_bit col <> 0 then acc + 1 else acc) tl
  in
  let rec loop acc = function
    | [] -> acc
    | Card.Ability.Mana_producer { produces; _ } :: tl ->
        let delta =
          match produces with
          | Mana.Production.Fixed col ->
              if mask land color_bit col <> 0 then 1 else 0
          | Choice cs -> count_list 0 cs
          | Any_color ->
              (if mask land (1 lsl 0) <> 0 then 1 else 0)
              + (if mask land (1 lsl 1) <> 0 then 1 else 0)
              + (if mask land (1 lsl 2) <> 0 then 1 else 0)
              + (if mask land (1 lsl 3) <> 0 then 1 else 0)
              + (if mask land (1 lsl 4) <> 0 then 1 else 0)
          | Colorless -> 0
        in
        loop (acc + delta) tl
    | _ :: tl -> loop acc tl
  in
  loop 0 c.abilities

let has_playable_spell_with_pool state pid pool =
  let p = Game_state.player state pid in
  let hand_ok =
    List.exists p.hand ~f:(fun (c : Card.t) ->
        (not (Card.is_land c))
        && is_goldfish_proactive c
        && Mana.Pool.can_pay pool c.mana_cost)
  in
  if hand_ok then true
  else
    List.exists p.command_zone ~f:(fun (c : Card.t) ->
        let cost = Card.effective_cost_with_tax ~commander_tax:p.commander_tax c in
        Mana.Pool.can_pay pool cost)

let pick_best_land ?(prefer_mask = 0) state =
  let pid = state.Game_state.active_player in
  let p = Game_state.player state pid in
  let has_any_land = List.exists p.hand ~f:Card.is_land in
  if not has_any_land then None
  else
    let missing_mask = needed_colors_mask state pid in
    let base_pool = Game_state.potential_mana_pool state pid in
    let base_has_play = has_playable_spell_with_pool state pid base_pool in
    let score_land (c : Card.t) =
      let untapped = not (Game_state.enters_tapped state pid c) in
      let covers_missing =
        if missing_mask = 0 then 0 else count_land_color_hits ~mask:missing_mask c
      in
      let covers_pref =
        if prefer_mask = 0 then 0 else count_land_color_hits ~mask:prefer_mask c
      in
      let enables_play =
        if (not untapped) || base_has_play then false
        else
          let hyp_pool =
            List.fold c.abilities ~init:base_pool ~f:(fun pool -> function
                | Card.Ability.Mana_producer { produces; amount } ->
                    Mana.Pool.add ~amount produces pool
                | _ -> pool)
          in
          has_playable_spell_with_pool state pid hyp_pool
      in
      let mana_amt = Card.max_mana_produced c in
      let tapped_score =
        if enables_play then 50
        else if untapped then 10
        else if not base_has_play then 18
        else 0
      in
      if Card.returns_land_on_entry c
         && List.is_empty (Game_state.player_lands state pid)
      then -1
      else tapped_score + (covers_missing * 8) + (covers_pref * 5) + (mana_amt * 4)
    in
    let rec scan idx best_idx best_score = function
      | [] -> if best_idx < 0 then None else Some best_idx
      | c :: tl ->
          if Card.is_land c then
            let sc = score_land c in
            if best_idx < 0 || sc > best_score then scan (idx + 1) idx sc tl
            else scan (idx + 1) best_idx best_score tl
          else scan (idx + 1) best_idx best_score tl
    in
    scan 0 (-1) 0 p.hand

let choose_bottom_generic ~count ~hand ~score_keep =
  if count <= 0 then []
  else
    let local_ land_seen = ref 0 in
    List.mapi hand ~f:(fun i c ->
        let base_score = score_keep c in
        if Card.is_land c then (
          land_seen := !land_seen + 1;
          let adj = if !land_seen <= 3 then base_score else base_score - 80 in
          (i, adj))
        else (i, base_score))
    |> List.sort ~compare:(fun (_, a) (_, b) -> Int.compare a b)
    |> Fn.flip List.take count
    |> List.map ~f:fst

(* === Strategy 1: Greedy Curve === *)

module Greedy_curve : STRATEGY = struct
  let name = "greedy-curve"

  let description =
    "Plays on curve: keeps balanced 2-5 land hands and casts the highest-CMC playable spell each turn."

  let decide_mulligan ~mulligans_taken ~hand ~commander:_ =
    let lands = count_lands hand in
    if mulligans_taken >= 4 then true
    else if mulligans_taken = 3 then lands >= 1 && lands <= 5
    else if lands >= 2 && lands <= 5 then true
    else lands = 1 && has_fast_mana hand && has_early_play hand

  let choose_bottom_cards ~count ~hand ~commander:_ =
    choose_bottom_generic ~count ~hand ~score_keep:(fun c ->
        if Card.is_land c then 100
        else if Card.is_ramp c && c.cmc <= 2 then 95
        else if Card.is_card_draw c && c.cmc <= 3 then 85
        else 70 - (c.cmc * 10))

  let choose_land_drop state = pick_best_land state

  let choose_cast state ~available_mana:_ ~playable_hand ~playable_command_zone =
    let p = Game_state.active_player_state state in
    let local_ best_score = ref Int.min_value in
    let local_ best_kind = ref 0 in
    let local_ best_idx = ref (-1) in
    List.iter playable_hand ~f:(fun (idx, c) ->
        if is_goldfish_proactive c then
          let ramp_bonus =
            if state.turn_number <= 3 && Card.is_ramp c then 4 else 0
          in
          let draw_bonus = if Card.is_card_draw c then 2 else 0 in
          let sc = (c.Card.cmc * 10) + ramp_bonus + draw_bonus in
          if !best_kind = 0 || sc > !best_score then (
            best_score := sc;
            best_kind := 1;
            best_idx := idx));
    List.iter playable_command_zone ~f:(fun (idx, c) ->
        let eff_cmc =
          Mana.Cost.cmc (Card.effective_cost_with_tax ~commander_tax:p.commander_tax c)
        in
        let sc = (eff_cmc * 10) + 6 in
        if !best_kind = 0 || sc > !best_score then (
          best_score := sc;
          best_kind := 2;
          best_idx := idx));
    match !best_kind with
    | 1 -> Cast (From_hand !best_idx)
    | 2 -> Cast (From_command_zone !best_idx)
    | _ -> Pass
end

(* === Strategy 2: Ramp First === *)

module Ramp_first : STRATEGY = struct
  let name = "ramp-first"

  let description =
    "Prioritizes mana acceleration: uses the free mulligan to hunt for ramp, then deploys rocks/dorks/land-ramp before threats."

  let decide_mulligan ~mulligans_taken ~hand ~commander:_ =
    let lands = count_lands hand in
    if mulligans_taken >= 4 then true
    else if mulligans_taken = 0 then
      (lands >= 2 && lands <= 4 && has_early_ramp hand)
      || (lands = 1 && has_fast_mana hand && has_early_ramp hand)
      || (lands >= 3 && lands <= 4
         && List.exists hand ~f:(fun c -> Card.is_card_draw c && c.cmc <= 2))
    else if mulligans_taken = 1 then
      (lands >= 2 && lands <= 5) || (lands = 1 && has_fast_mana hand)
    else if mulligans_taken = 2 then lands >= 2 && lands <= 5
    else lands >= 1 && lands <= 5

  let choose_bottom_cards ~count ~hand ~commander:_ =
    choose_bottom_generic ~count ~hand ~score_keep:(fun c ->
        if Card.is_land c then 100
        else if Card.is_ramp c then 120 - (c.cmc * 8)
        else if Card.is_card_draw c then 85 - (c.cmc * 6)
        else if Card.is_tutor c then 80 - (c.cmc * 5)
        else 50 - (c.cmc * 8))

  let choose_land_drop state =
    let p = Game_state.active_player_state state in
    let ramp_mask =
      List.fold p.hand ~init:0 ~f:(fun acc c ->
          if Card.is_ramp c then acc lor card_cost_color_mask c else acc)
    in
    pick_best_land ~prefer_mask:ramp_mask state

  let choose_cast state ~available_mana:_ ~playable_hand ~playable_command_zone =
    let p = Game_state.active_player_state state in
    let local_ best_score = ref Int.min_value in
    let local_ best_kind = ref 0 in
    let local_ best_idx = ref (-1) in
    List.iter playable_hand ~f:(fun (idx, c) ->
        if is_goldfish_proactive c then
          let sc =
            if Card.is_ramp c then
              300 - (c.cmc * 15) + (Card.max_mana_produced c * 10)
            else if Card.is_tutor c then 210 - (c.cmc * 5)
            else if Card.is_card_draw c then 190 + (c.cmc * 4)
            else 100 + (c.cmc * 10)
          in
          if !best_kind = 0 || sc > !best_score then (
            best_score := sc;
            best_kind := 1;
            best_idx := idx));
    List.iter playable_command_zone ~f:(fun (idx, c) ->
        let eff_cmc =
          Mana.Cost.cmc (Card.effective_cost_with_tax ~commander_tax:p.commander_tax c)
        in
        let base = if Card.is_ramp c then 280 else 175 in
        let sc = base + (eff_cmc * 5) in
        if !best_kind = 0 || sc > !best_score then (
          best_score := sc;
          best_kind := 2;
          best_idx := idx));
    match !best_kind with
    | 1 -> Cast (From_hand !best_idx)
    | 2 -> Cast (From_command_zone !best_idx)
    | _ -> Pass
end

(* === Strategy 3: Hold Interaction === *)

module Hold_interaction : STRATEGY = struct
  let name = "hold-interaction"

  let description =
    "Tempo/control style: reserves mana for instant-speed interaction (counterspells/removal/protection) from turn 2 onward."

  let decide_mulligan ~mulligans_taken ~hand ~commander:_ =
    let lands = count_lands hand in
    let has_inter = List.exists hand ~f:Card.is_instant_interaction in
    let has_draw_or_ramp =
      List.exists hand ~f:(fun c ->
          (Card.is_card_draw c || Card.is_ramp c) && c.cmc <= 3)
    in
    if mulligans_taken >= 4 then true
    else if mulligans_taken = 0 then
      (lands >= 3 && lands <= 4)
      || (lands = 2 && (has_draw_or_ramp || has_inter))
      || (lands = 5 && has_draw_or_ramp)
    else if mulligans_taken <= 2 then lands >= 2 && lands <= 5
    else lands >= 1 && lands <= 5

  let choose_bottom_cards ~count ~hand ~commander:_ =
    choose_bottom_generic ~count ~hand ~score_keep:(fun c ->
        if Card.is_land c then 105
        else if Card.is_instant_interaction c && c.cmc <= 2 then 100 - (c.cmc * 5)
        else if Card.is_ramp c && c.cmc <= 2 then 95
        else if Card.is_card_draw c && c.cmc <= 3 then 90
        else 55 - (c.cmc * 8))

  let choose_land_drop state =
    let p = Game_state.active_player_state state in
    let inter_mask =
      List.fold p.hand ~init:0 ~f:(fun acc c ->
          if Card.is_instant_interaction c then acc lor card_cost_color_mask c
          else acc)
    in
    pick_best_land ~prefer_mask:inter_mask state

  let cheapest_interaction_in_hand hand =
    let rec loop best = function
      | [] -> best
      | (c : Card.t) :: tl ->
          if Card.is_instant_interaction c then
            let next_best =
              match best with
              | None -> Some c
              | Some (b : Card.t) -> if c.cmc < b.cmc then Some c else best
            in
            loop next_best tl
          else loop best tl
    in
    loop None hand

  let can_cast_while_holding ~available_mana ~spell_cost ~reserve_cost =
    match Mana.Pool.pay available_mana spell_cost with
    | None -> false
    | Some remaining -> Mana.Pool.can_pay remaining reserve_cost

  let choose_cast state ~available_mana ~playable_hand ~playable_command_zone =
    let p = Game_state.active_player_state state in
    let reserved_opt =
      if state.turn_number < 2 then None
      else
        match cheapest_interaction_in_hand p.hand with
        | Some inter when Mana.Pool.can_pay available_mana inter.mana_cost ->
            Some inter
        | _ -> None
    in
    let allowed cost (c : Card.t) =
      match reserved_opt with
      | None -> true
      | Some inter ->
          if Card.is_mana_rock c && Card.max_mana_produced c > c.cmc then true
          else
            can_cast_while_holding ~available_mana ~spell_cost:cost
              ~reserve_cost:inter.mana_cost
    in
    let local_ best_score = ref Int.min_value in
    let local_ best_kind = ref 0 in
    let local_ best_idx = ref (-1) in
    List.iter playable_hand ~f:(fun (idx, c) ->
        if is_goldfish_proactive c && allowed c.Card.mana_cost c then
          let sc =
            if Card.is_card_draw c then 220 - (c.cmc * 5)
            else if Card.is_ramp c then 200 - (c.cmc * 5)
            else 120 + (c.cmc * 8)
          in
          if !best_kind = 0 || sc > !best_score then (
            best_score := sc;
            best_kind := 1;
            best_idx := idx));
    List.iter playable_command_zone ~f:(fun (idx, c) ->
        let cost =
          Card.effective_cost_with_tax ~commander_tax:p.commander_tax c
        in
        if allowed cost c then
          let sc = 180 + (Mana.Cost.cmc cost * 6) in
          if !best_kind = 0 || sc > !best_score then (
            best_score := sc;
            best_kind := 2;
            best_idx := idx));
    match !best_kind with
    | 1 -> Cast (From_hand !best_idx)
    | 2 -> Cast (From_command_zone !best_idx)
    | _ -> (
        match reserved_opt with
        | Some inter -> Hold_mana inter.cmc
        | None -> Pass)
end

(* === Strategy registry === *)

let all : (module STRATEGY) list =
  [ (module Greedy_curve); (module Ramp_first); (module Hold_interaction) ]

let find_by_name name =
  let needle = String.strip name in
  List.find all ~f:(fun (module S : STRATEGY) -> String.Caseless.equal S.name needle)

let available_names () =
  List.map all ~f:(fun (module S : STRATEGY) -> S.name)

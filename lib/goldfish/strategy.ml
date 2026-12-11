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

module type STRATEGY = sig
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

let colors_on_battlefield state pid =
  List.fold (Game_state.player_permanents state pid) ~init:Mana.Color.Set.empty
    ~f:(fun acc (perm : Game_state.Permanent.t) ->
      List.fold (Card.mana_productions perm.card) ~init:acc ~f:(fun acc (prod, _) ->
          match prod with
          | Mana.Production.Fixed c -> Set.add acc c
          | Choice cs -> List.fold cs ~init:acc ~f:Set.add
          | Any_color -> List.fold Mana.Color.all ~init:acc ~f:Set.add
          | Colorless -> acc))

let land_colors (c : Card.t) =
  List.concat_map (Card.mana_productions c) ~f:(fun (prod, _) ->
      match prod with
      | Mana.Production.Fixed col -> [ col ]
      | Choice cs -> cs
      | Any_color -> Mana.Color.all
      | Colorless -> [])

let needed_colors_in_hand state pid =
  let p = Game_state.player state pid in
  let existing = colors_on_battlefield state pid in
  let from_hand =
    List.filter p.hand ~f:(Fn.non Card.is_land) |> List.concat_map ~f:Card.colors
  in
  let from_cmd = List.concat_map p.command_zone ~f:Card.colors in
  List.filter (from_hand @ from_cmd) ~f:(fun c -> not (Set.mem existing c))

let has_playable_spell_with_pool state pid pool =
  let p = Game_state.player state pid in
  let hand_ok =
    List.exists p.hand ~f:(fun (c : Card.t) ->
        (not (Card.is_land c))
        && is_goldfish_proactive c
        && Mana.Pool.can_pay pool c.mana_cost)
  in
  let cmd_ok =
    List.exists p.command_zone ~f:(fun (c : Card.t) ->
        let cost = Card.effective_cost_with_tax ~commander_tax:p.commander_tax c in
        Mana.Pool.can_pay pool cost)
  in
  hand_ok || cmd_ok

let pick_best_land ?(prefer_colors = []) state =
  let pid = state.Game_state.active_player in
  let p = Game_state.player state pid in
  let lands =
    List.filter_mapi p.hand ~f:(fun i c -> Option.some_if (Card.is_land c) (i, c))
  in
  let missing = needed_colors_in_hand state pid in
  let base_pool = Game_state.potential_mana_pool state pid in
  let score_land (c : Card.t) =
    let untapped = not (Card.enters_tapped c) in
    let lcols = land_colors c in
    let covers_missing =
      List.count lcols ~f:(fun col -> List.mem missing col ~equal:Mana.Color.equal)
    in
    let covers_pref =
      List.count lcols ~f:(fun col -> List.mem prefer_colors col ~equal:Mana.Color.equal)
    in
    let enables_play =
      if not untapped then false
      else
        let hyp_pool =
          List.fold (Card.mana_productions c) ~init:base_pool
            ~f:(fun pool (prod, amount) -> Mana.Pool.add ~amount prod pool)
        in
        has_playable_spell_with_pool state pid hyp_pool
        && not (has_playable_spell_with_pool state pid base_pool)
    in
    let mana_amt = Card.max_mana_produced c in
    let tapped_score =
      if enables_play then 50
      else if untapped then 10
      else if not (has_playable_spell_with_pool state pid base_pool) then 18
      else 0
    in
    tapped_score + (covers_missing * 8) + (covers_pref * 5) + (mana_amt * 4)
  in
  List.max_elt lands ~compare:(fun (_, a) (_, b) ->
      Int.compare (score_land a) (score_land b))
  |> Option.map ~f:fst

let choose_bottom_generic ~count ~hand ~score_keep =
  if count <= 0 then []
  else
    let land_seen = ref 0 in
    List.mapi hand ~f:(fun i c ->
        let base_score = score_keep c in
        if Card.is_land c then (
          Int.incr land_seen;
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
    let hand_candidates =
      List.filter_map playable_hand ~f:(fun (idx, c) ->
          Option.some_if (is_goldfish_proactive c)
            (let ramp_bonus =
               if state.turn_number <= 3 && Card.is_ramp c then 4 else 0
             in
             let draw_bonus = if Card.is_card_draw c then 2 else 0 in
             ((c.Card.cmc * 10) + ramp_bonus + draw_bonus, From_hand idx)))
    in
    let cmd_candidates =
      List.map playable_command_zone ~f:(fun (idx, c) ->
          let eff_cmc =
            Mana.Cost.cmc (Card.effective_cost_with_tax ~commander_tax:p.commander_tax c)
          in
          ((eff_cmc * 10) + 6, From_command_zone idx))
    in
    match
      List.max_elt (hand_candidates @ cmd_candidates) ~compare:(fun (a, _) (b, _) ->
          Int.compare a b)
    with
    | None -> Pass
    | Some (_, target) -> Cast target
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
    let ramp_colors =
      List.filter p.hand ~f:Card.is_ramp |> List.concat_map ~f:Card.colors
    in
    pick_best_land ~prefer_colors:ramp_colors state

  let choose_cast state ~available_mana:_ ~playable_hand ~playable_command_zone =
    let p = Game_state.active_player_state state in
    let score_hand_card (c : Card.t) =
      if Card.is_ramp c then
        300 - (c.cmc * 15) + (Card.max_mana_produced c * 10)
      else if Card.is_tutor c then 210 - (c.cmc * 5)
      else if Card.is_card_draw c then 190 + (c.cmc * 4)
      else 100 + (c.cmc * 10)
    in
    let hand_candidates =
      List.filter_map playable_hand ~f:(fun (idx, c) ->
          Option.some_if (is_goldfish_proactive c) (score_hand_card c, From_hand idx))
    in
    let cmd_candidates =
      List.map playable_command_zone ~f:(fun (idx, c) ->
          let eff_cmc =
            Mana.Cost.cmc (Card.effective_cost_with_tax ~commander_tax:p.commander_tax c)
          in
          let base = if Card.is_ramp c then 280 else 175 in
          (base + (eff_cmc * 5), From_command_zone idx))
    in
    match
      List.max_elt (hand_candidates @ cmd_candidates) ~compare:(fun (a, _) (b, _) ->
          Int.compare a b)
    with
    | None -> Pass
    | Some (_, target) -> Cast target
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
    let inter_colors =
      List.filter p.hand ~f:Card.is_instant_interaction
      |> List.concat_map ~f:Card.colors
    in
    pick_best_land ~prefer_colors:inter_colors state

  let cheapest_interaction_in_hand hand =
    List.filter hand ~f:Card.is_instant_interaction
    |> List.min_elt ~compare:(fun (a : Card.t) (b : Card.t) -> Int.compare a.cmc b.cmc)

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
    let allowed_hand =
      List.filter_map playable_hand ~f:(fun (idx, c) ->
          Option.some_if
            (is_goldfish_proactive c && allowed c.Card.mana_cost c)
            (let score =
               if Card.is_card_draw c then 220 - (c.cmc * 5)
               else if Card.is_ramp c then 200 - (c.cmc * 5)
               else 120 + (c.cmc * 8)
             in
             (score, From_hand idx)))
    in
    let allowed_cmd =
      List.filter_map playable_command_zone ~f:(fun (idx, c) ->
          let cost =
            Card.effective_cost_with_tax ~commander_tax:p.commander_tax c
          in
          Option.some_if (allowed cost c)
            (180 + (Mana.Cost.cmc cost * 6), From_command_zone idx))
    in
    match
      List.max_elt (allowed_hand @ allowed_cmd) ~compare:(fun (a, _) (b, _) ->
          Int.compare a b)
    with
    | Some (_, target) -> Cast target
    | None -> (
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

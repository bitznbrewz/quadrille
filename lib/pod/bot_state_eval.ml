open! Core
open Quadrille_protocol

let contains_sub ~sub text = String.is_substring text ~substring:sub

let has_keyword (oracle : Card.Oracle_card.t) kw =
  List.mem oracle.keywords kw ~equal:Card.Keyword.equal
;;

let lower_oracle (oracle : Card.Oracle_card.t) = String.lowercase oracle.oracle_text

module Combat_abilities = struct
  type t =
    { flying : bool
    ; reach : bool
    ; first_strike : bool
    ; double_strike : bool
    ; deathtouch : bool
    ; trample : bool
    ; lifelink : bool
    ; vigilance : bool
    ; indestructible : bool
    ; menace : bool
    ; horsemanship : bool
    ; cant_be_blocked : bool
    }
  [@@deriving sexp, compare, equal]

  (* Read ALL combat capabilities strictly from Layer-6 evaluated [perm.oracle.keywords]
     projected by Cr_engine (or extracted by Bot_bridge in Sandbox VTT). This ensures
     conditional grants like Elenda's >40 life Menace and ability-loss effects like Dress
     Down are reflected accurately without printed-text false positives/negatives. *)
  let of_permanent (perm : Card.Permanent_view.t) : t =
    let o = perm.oracle in
    { flying = has_keyword o Flying
    ; reach = has_keyword o Reach
    ; first_strike = has_keyword o First_strike
    ; double_strike = has_keyword o Double_strike
    ; deathtouch = has_keyword o Deathtouch
    ; trample = has_keyword o Trample
    ; lifelink = has_keyword o Lifelink
    ; vigilance = has_keyword o Vigilance
    ; indestructible = has_keyword o Indestructible
    ; menace = has_keyword o Menace
    ; horsemanship = has_keyword o Horsemanship
    ; cant_be_blocked = has_keyword o Cant_be_blocked
    }
  ;;
end

module Card_role = struct
  type t =
    | Land
    | Mana_ramp
    | Card_draw
    | Board_wipe
    | Spot_removal
    | Counterspell
    | Direct_burn
    | Combat_pump
    | Creature_threat
    | Noncreature_engine
    | Utility
  [@@deriving sexp, compare, equal]

  let classify_oracle (oracle : Card.Oracle_card.t) : t =
    if Card.Oracle_card.is_land oracle
    then Land
    else (
      match oracle.effect_spec with
      | Basic_or_dual_land _ -> Land
      | Mana_rock _ -> Mana_ramp
      | Counter_target_spell _ -> Counterspell
      | Board_wipe_creatures -> Board_wipe
      | Destroy_target_permanent _ -> Spot_removal
      | Direct_damage _ -> Direct_burn
      | Pump_all_own_creatures _ -> Combat_pump
      | Draw_cards _ -> Card_draw
      | Etb_draw _
      | Etb_damage_each_opponent _
      | Etb_destroy_target_creature
      | Vanilla_creature -> Creature_threat
      | Gain_life _ -> Utility
      | External ->
        let o = lower_oracle oracle in
        if contains_sub o ~sub:"counter target"
        then Counterspell
        else if contains_sub o ~sub:"destroy all creatures"
                || contains_sub o ~sub:"exile all creatures"
                || contains_sub o ~sub:"all creatures get -"
        then Board_wipe
        else if contains_sub o ~sub:"destroy target" || contains_sub o ~sub:"exile target"
        then Spot_removal
        else if contains_sub o ~sub:"creatures you control get +"
        then Combat_pump
        else if (contains_sub o ~sub:"{t}: add"
                 || contains_sub o ~sub:"search your library for a basic land")
                && not (Card.Oracle_card.is_creature oracle)
        then Mana_ramp
        else if contains_sub o ~sub:"draw two"
                || contains_sub o ~sub:"draw three"
                || contains_sub o ~sub:"draw 2"
                || contains_sub o ~sub:"draw 3"
                || contains_sub o ~sub:"draw x"
        then Card_draw
        else if Card.Oracle_card.is_creature oracle
        then Creature_threat
        else if Card.Oracle_card.is_permanent oracle
        then Noncreature_engine
        else Utility)
  ;;
end

let find_player (view : View.Seat_view.t) seat =
  List.find view.players ~f:(fun p -> Seat.equal p.seat seat)
;;

let commander_damage_taken
  (view : View.Seat_view.t)
  ~defender
  ~commander_owner
  ~commander_name
  =
  match find_player view defender with
  | None -> 0
  | Some p ->
    List.fold p.commander_damage_taken ~init:0 ~f:(fun acc (src, name, dmg) ->
      if Seat.equal src commander_owner && String.equal name commander_name
      then Int.max acc dmg
      else acc)
;;

let max_commander_damage_on (view : View.Seat_view.t) seat =
  match find_player view seat with
  | None -> 0
  | Some p ->
    List.fold p.commander_damage_taken ~init:0 ~f:(fun acc (_, _, dmg) -> Int.max acc dmg)
;;

let is_life_loss_to_gain_trigger text =
  (contains_sub text ~sub:"opponent loses life"
   || contains_sub text ~sub:"opponents lose life")
  && contains_sub text ~sub:"gain"
  && contains_sub text ~sub:"life"
;;

let is_life_gain_to_loss_trigger text =
  contains_sub text ~sub:"you gain life"
  && (contains_sub text ~sub:"loses that much life"
      || contains_sub text ~sub:"loses life"
      || contains_sub text ~sub:"deals that much damage")
;;

let has_life_cannon_activation text =
  (contains_sub text ~sub:"pay 50 life" || contains_sub text ~sub:"50 damage")
  && contains_sub text ~sub:"damage"
;;

let has_win_game_text text =
  contains_sub text ~sub:"you win the game"
  || contains_sub text ~sub:"loses the game"
  || contains_sub text ~sub:"take an extra turn"
;;

let parse_braced_token_after text ~marker =
  match String.substr_index text ~pattern:marker with
  | None -> None
  | Some idx ->
    let start = idx + String.length marker in
    let rest = String.sub text ~pos:start ~len:(String.length text - start) in
    (match String.lsplit2 rest ~on:'{' with
     | None -> None
     | Some (_, after_open) ->
       (match String.lsplit2 after_open ~on:'}' with
        | None -> None
        | Some (inside, _) -> Some (String.strip inside)))
;;

let is_enchantment (oracle : Card.Oracle_card.t) =
  List.mem oracle.types Card.Card_type.Enchantment ~equal:Card.Card_type.equal
;;

let attack_tax_of_permanent (view : View.Seat_view.t) (perm : Card.Permanent_view.t) =
  let o = lower_oracle perm.oracle in
  if (contains_sub o ~sub:"can't attack you" || contains_sub o ~sub:"cannot attack you")
     && contains_sub o ~sub:"unless their controller pays "
  then (
    match parse_braced_token_after o ~marker:"pays " with
    | Some tok ->
      (match Int.of_string_opt tok with
       | Some n -> Int.max 0 n
       | None when String.equal (String.lowercase tok) "x" ->
         if contains_sub o ~sub:"number of enchantments you control"
         then
           List.count view.battlefield ~f:(fun p ->
             Seat.equal p.controller perm.controller && is_enchantment p.oracle)
         else 2
       | None -> 2)
    | None -> 2)
  else 0
;;

let attack_tax_per_attacker (view : View.Seat_view.t) ~defender =
  List.sum (module Int) view.battlefield ~f:(fun perm ->
    if Seat.equal perm.controller defender then attack_tax_of_permanent view perm else 0)
;;

let controller_has_drain_loop (view : View.Seat_view.t) controller =
  let has_loss_to_gain = ref false in
  let has_gain_to_loss = ref false in
  List.iter view.battlefield ~f:(fun perm ->
    if Seat.equal perm.controller controller
    then (
      let o = lower_oracle perm.oracle in
      if is_life_loss_to_gain_trigger o then has_loss_to_gain := true;
      if is_life_gain_to_loss_trigger o then has_gain_to_loss := true));
  !has_loss_to_gain && !has_gain_to_loss
;;

let engine_text_bonus (view : View.Seat_view.t) (perm : Card.Permanent_view.t) =
  let o = lower_oracle perm.oracle in
  let controller_life =
    find_player view perm.controller |> Option.value_map ~default:40 ~f:(fun p -> p.life)
  in
  let win_bonus = if has_win_game_text o then 85.0 else 0.0 in
  let life_cannon_bonus =
    if has_life_cannon_activation o
    then
      if controller_life >= 50
      then 110.0
      else if controller_life >= 42
      then 65.0
      else 28.0
    else 0.0
  in
  let drain_piece = is_life_loss_to_gain_trigger o || is_life_gain_to_loss_trigger o in
  let drain_bonus =
    if drain_piece
    then (
      let loop_bonus =
        if controller_has_drain_loop view perm.controller then 70.0 else 0.0
      in
      32.0 +. loop_bonus)
    else 0.0
  in
  let tax_or_draw_engine =
    let s = ref 0.0 in
    if contains_sub o ~sub:"whenever an opponent draws"
       || contains_sub o ~sub:"whenever an opponent casts"
    then s := !s +. 30.0;
    if contains_sub o ~sub:"treasure token" then s := !s +. 14.0;
    if contains_sub o ~sub:"draw a card"
       || contains_sub o ~sub:"draw two"
       || contains_sub o ~sub:"draw cards"
    then s := !s +. 16.0;
    if contains_sub o ~sub:"without paying its mana cost"
       || contains_sub o ~sub:"double"
       || contains_sub o ~sub:"copy"
    then s := !s +. 20.0;
    if attack_tax_of_permanent view perm > 0 then s := !s +. 16.0;
    if contains_sub o ~sub:"creatures you control get +"
       || contains_sub o ~sub:"other creatures you control get +"
    then s := !s +. 18.0;
    !s
  in
  win_bonus +. life_cannon_bonus +. drain_bonus +. tax_or_draw_engine
;;

let permanent_threat_value (view : View.Seat_view.t) (perm : Card.Permanent_view.t) =
  let oracle = perm.oracle in
  let mv = Card.Oracle_card.mana_value oracle in
  let cmd_bonus =
    if not perm.is_commander
    then 0.0
    else (
      let max_cmd_dealt =
        List.fold view.players ~init:0 ~f:(fun acc p ->
          if Seat.equal p.seat perm.controller || not p.alive
          then acc
          else
            Int.max
              acc
              (commander_damage_taken
                 view
                 ~defender:p.seat
                 ~commander_owner:perm.owner
                 ~commander_name:oracle.name))
      in
      18.0 +. (Float.of_int max_cmd_dealt *. 1.2))
  in
  let engine_bonus = engine_text_bonus view perm in
  if Card.Oracle_card.is_creature oracle
  then (
    let p = Int.max 0 (Card.Permanent_view.effective_power perm) in
    let t = Int.max 0 (Card.Permanent_view.effective_toughness perm) in
    let ab = Combat_abilities.of_permanent perm in
    let eff_power = if ab.double_strike then p * 2 else p in
    let base_pt =
      Float.max
        4.0
        ((Float.of_int eff_power *. 3.8) +. (Float.of_int (Int.min t 10) *. 1.1))
    in
    let kw_bonus =
      (if ab.flying then 4.5 else 0.0)
      +. (if ab.deathtouch then 5.5 else 0.0)
      +. (if ab.first_strike then 4.0 else 0.0)
      +. (if ab.double_strike then 6.5 else 0.0)
      +. (if ab.trample then 3.5 else 0.0)
      +. (if ab.lifelink then 3.5 else 0.0)
      +. (if ab.vigilance then 2.0 else 0.0)
      +. (if ab.indestructible then 9.0 else 0.0)
      +. (if ab.menace then 3.5 else 0.0)
      +. (if ab.horsemanship || ab.cant_be_blocked then 6.0 else 0.0)
      +. (if has_keyword oracle Haste then 1.5 else 0.0)
      +. if ab.reach then 1.0 else 0.0
    in
    let dork_bonus =
      if contains_sub (lower_oracle oracle) ~sub:"{t}: add" then 4.5 else 0.0
    in
    base_pt +. kw_bonus +. cmd_bonus +. dork_bonus +. engine_bonus)
  else if Card.Oracle_card.is_land oracle
  then 2.0 +. (engine_bonus *. 0.6)
  else (
    let rock_bonus =
      match oracle.effect_spec with
      | Mana_rock { amount; _ } -> (Float.of_int amount *. 7.5) +. 4.0
      | _ -> if contains_sub (lower_oracle oracle) ~sub:"{t}: add" then 10.0 else 0.0
    in
    let noncreature_base =
      let mv_term = Float.of_int (Int.min mv 8) *. 2.5 in
      let text_term = if String.length oracle.oracle_text >= 25 then 10.0 else 4.0 in
      mv_term +. text_term
    in
    noncreature_base +. rock_bonus +. cmd_bonus +. engine_bonus)
;;

let stack_item_threat_value (view : View.Seat_view.t) (item : View.Stack_entry_view.t) =
  let o = String.lowercase item.oracle_text in
  let my_creatures =
    List.filter view.battlefield ~f:(fun p ->
      Seat.equal p.controller view.for_seat && Card.Oracle_card.is_creature p.oracle)
  in
  let opp_creatures =
    List.filter view.battlefield ~f:(fun p ->
      (not (Seat.equal p.controller view.for_seat))
      && Card.Oracle_card.is_creature p.oracle)
  in
  let my_creature_val =
    List.sum (module Float) my_creatures ~f:(permanent_threat_value view)
  in
  let opp_creature_val =
    List.sum (module Float) opp_creatures ~f:(permanent_threat_value view)
  in
  if has_win_game_text o
  then 120.0
  else if (contains_sub o ~sub:"exile the top" && contains_sub o ~sub:"reveal")
          || (contains_sub o ~sub:"choose a card name" && contains_sub o ~sub:"exile")
          || contains_sub o ~sub:"exile your library"
  then 105.0
  else if contains_sub o ~sub:"destroy all creatures"
          || contains_sub o ~sub:"exile all creatures"
          || contains_sub o ~sub:"all creatures get -"
  then (
    let net = my_creature_val -. (opp_creature_val *. 0.45) in
    if Float.(net > 10.0) || List.length my_creatures >= 2
    then Float.clamp_exn (60.0 +. (net *. 0.9)) ~min:55.0 ~max:110.0
    else 18.0)
  else if contains_sub o ~sub:"creatures you control get +"
          || contains_sub o ~sub:"additional combat phase"
  then (
    let caster_creatures =
      List.count view.battlefield ~f:(fun p ->
        Seat.equal p.controller item.controller && Card.Oracle_card.is_creature p.oracle)
    in
    if caster_creatures >= 2 then 85.0 else 28.0)
  else (
    let targets = View.Stack_entry_view.targets item in
    let target_threat =
      List.fold targets ~init:0.0 ~f:(fun acc tgt ->
        match tgt with
        | Action.Target.Permanent pid ->
          (match
             List.find view.battlefield ~f:(fun p ->
               Ids.Card_instance_id.equal p.instance_id pid)
           with
           | Some perm when Seat.equal perm.controller view.for_seat ->
             Float.max acc (permanent_threat_value view perm *. 1.35)
           | _ -> acc)
        | Action.Target.Stack_item sid ->
          (match
             List.find view.stack ~f:(fun s -> Ids.Stack_item_id.equal s.stack_id sid)
           with
           | Some s when Seat.equal s.controller view.for_seat -> Float.max acc 55.0
           | _ -> acc)
        | Action.Target.Player seat when Seat.equal seat view.for_seat ->
          let my_life =
            find_player view view.for_seat
            |> Option.value_map ~default:40 ~f:(fun p -> p.life)
          in
          let base = if my_life <= 10 then 75.0 else 32.0 in
          Float.max acc base
        | Action.Target.Player _ -> acc)
    in
    let is_minor_lifegain_or_cantrip =
      let pure_lifegain =
        contains_sub o ~sub:"gain"
        && contains_sub o ~sub:"life"
        && (not (contains_sub o ~sub:"lose"))
        && (not (contains_sub o ~sub:"damage"))
        && (not (contains_sub o ~sub:"destroy"))
        && (not (contains_sub o ~sub:"exile"))
        && (not (contains_sub o ~sub:"search your library"))
        && (not (contains_sub o ~sub:"draw two"))
        && (not (contains_sub o ~sub:"draw three"))
        && (not (contains_sub o ~sub:"draw 2"))
        && (not (contains_sub o ~sub:"draw 3"))
        && (not (contains_sub o ~sub:"draw x"))
        && not (has_win_game_text o)
      in
      let tiny_cantrip =
        contains_sub o ~sub:"draw a card"
        && String.length o <= 45
        && (not (contains_sub o ~sub:"destroy"))
        && (not (contains_sub o ~sub:"exile"))
        && not (contains_sub o ~sub:"counter")
      in
      pure_lifegain || tiny_cantrip
    in
    if is_minor_lifegain_or_cantrip && Float.(target_threat <= 0.0)
    then 12.0
    else (
      let engine_or_tutor_threat =
        let s = ref 22.0 in
        if contains_sub o ~sub:"search your library" then s := !s +. 38.0;
        if contains_sub o ~sub:"draw three"
           || contains_sub o ~sub:"draw 3"
           || contains_sub o ~sub:"draw x"
           || contains_sub o ~sub:"draw cards equal"
        then s := !s +. 38.0
        else if contains_sub o ~sub:"draw two" || contains_sub o ~sub:"draw 2"
        then s := !s +. 24.0;
        if contains_sub o ~sub:"without paying its mana cost" then s := !s +. 45.0;
        if is_life_loss_to_gain_trigger o || is_life_gain_to_loss_trigger o
        then s := !s +. 45.0;
        if has_life_cannon_activation o then s := !s +. 50.0;
        if contains_sub o ~sub:"whenever an opponent draws"
           || contains_sub o ~sub:"whenever an opponent casts"
        then s := !s +. 42.0;
        if contains_sub o ~sub:"destroy" || contains_sub o ~sub:"exile"
        then s := !s +. 14.0;
        !s
      in
      Float.max target_threat engine_or_tutor_threat))
;;

let seat_strength (view : View.Seat_view.t) seat =
  match find_player view seat with
  | None -> Float.neg_infinity
  | Some p ->
    if (not p.alive) || p.life <= 0
    then Float.neg_infinity
    else (
      let board_val =
        List.sum (module Float) view.battlefield ~f:(fun perm ->
          if Seat.equal perm.controller seat
          then permanent_threat_value view perm
          else 0.0)
      in
      let hand_val = Float.of_int p.hand_count *. 3.5 in
      let mana_val = Float.of_int p.open_mana_sources *. 1.5 in
      let life_val = Float.sqrt (Float.of_int (Int.max 0 p.life)) *. 5.0 in
      let cmd_dmg = max_commander_damage_on view seat in
      let cmd_danger_penalty =
        if cmd_dmg >= 15
        then Float.of_int cmd_dmg *. 1.4
        else Float.of_int cmd_dmg *. 0.45
      in
      let emblem_val = Float.of_int (List.length p.emblems) *. 12.0 in
      board_val +. hand_val +. mana_val +. life_val +. emblem_val -. cmd_danger_penalty)
;;

let win_probabilities ?(temperature = 35.0) (view : View.Seat_view.t) =
  let temp = Float.max 1.0 temperature in
  let strengths = List.map Seat.all ~f:(fun s -> s, seat_strength view s) in
  let alive_strengths = List.filter strengths ~f:(fun (_, v) -> Float.is_finite v) in
  match alive_strengths with
  | [] ->
    List.fold Seat.all ~init:Seat.Map.empty ~f:(fun acc s -> Map.set acc ~key:s ~data:0.0)
  | _ ->
    let max_v =
      List.fold alive_strengths ~init:Float.neg_infinity ~f:(fun acc (_, v) ->
        Float.max acc v)
    in
    let weights =
      List.map strengths ~f:(fun (s, v) ->
        let w = if Float.is_finite v then Float.exp ((v -. max_v) /. temp) else 0.0 in
        s, w)
    in
    let total = List.sum (module Float) weights ~f:snd in
    List.fold weights ~init:Seat.Map.empty ~f:(fun acc (s, w) ->
      let p = if Float.(total > 0.0) then w /. total else 0.0 in
      Map.set acc ~key:s ~data:p)
;;

let leader_opponent (view : View.Seat_view.t) =
  Seat.opponents view.for_seat
  |> List.filter ~f:(fun s -> Float.is_finite (seat_strength view s))
  |> List.max_elt ~compare:(fun a b ->
    Float.compare (seat_strength view a) (seat_strength view b))
;;

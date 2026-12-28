open! Core
open Quadrille_protocol
open Quadrille_rules

let pat s = String.Search_pattern.create s
let has_pat p text = String.Search_pattern.matches p text

let p_counter_target = pat "counter target"
let p_destroy_all_creatures = pat "destroy all creatures"
let p_exile_all_creatures = pat "exile all creatures"
let p_all_creatures_get_minus = pat "all creatures get -"
let p_destroy_target = pat "destroy target"
let p_exile_target = pat "exile target"
let p_creatures_you_control_get_plus = pat "creatures you control get +"
let p_other_creatures_you_control_get_plus = pat "other creatures you control get +"
let p_tap_add = pat "{t}: add"
let p_search_basic_land = pat "search your library for a basic land"
let p_draw_two = pat "draw two"
let p_draw_three = pat "draw three"
let p_draw_2 = pat "draw 2"
let p_draw_3 = pat "draw 3"
let p_draw_x = pat "draw x"
let p_draw_a_card = pat "draw a card"
let p_draw_cards = pat "draw cards"
let p_draw_cards_equal = pat "draw cards equal"
let p_opp_loses_life = pat "opponent loses life"
let p_opps_lose_life = pat "opponents lose life"
let p_gain = pat "gain"
let p_life = pat "life"
let p_you_gain_life = pat "you gain life"
let p_loses_that_much_life = pat "loses that much life"
let p_loses_life = pat "loses life"
let p_deals_that_much_damage = pat "deals that much damage"
let p_pay_50_life = pat "pay 50 life"
let p_50_damage = pat "50 damage"
let p_damage = pat "damage"
let p_you_win_the_game = pat "you win the game"
let p_loses_the_game = pat "loses the game"
let p_take_an_extra_turn = pat "take an extra turn"
let p_cant_attack_you = pat "can't attack you"
let p_cannot_attack_you = pat "cannot attack you"
let p_unless_controller_pays = pat "unless their controller pays "
let p_pays_space = pat "pays "
let p_num_enchantments = pat "number of enchantments you control"
let p_whenever_opp_draws = pat "whenever an opponent draws"
let p_whenever_opp_casts = pat "whenever an opponent casts"
let p_treasure_token = pat "treasure token"
let p_without_paying = pat "without paying its mana cost"
let p_double = pat "double"
let p_copy = pat "copy"
let p_exile_the_top = pat "exile the top"
let p_reveal = pat "reveal"
let p_choose_card_name = pat "choose a card name"
let p_exile = pat "exile"
let p_exile_your_library = pat "exile your library"
let p_additional_combat = pat "additional combat phase"
let p_lose = pat "lose"
let p_destroy = pat "destroy"
let p_search_your_library = pat "search your library"
let p_counter = pat "counter"

let has_keyword (oracle : Card.Oracle_card.t) kw =
  List.mem oracle.keywords kw ~equal:Card.Keyword.equal
;;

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

type attack_tax_spec =
  | No_tax
  | Fixed_tax of int
  | Enchantment_count_tax

let parse_braced_token_after_pays text =
  match String.Search_pattern.index p_pays_space ~in_:text with
  | None -> None
  | Some idx ->
    let start = idx + 5 in
    let rest = String.sub text ~pos:start ~len:(String.length text - start) in
    (match String.lsplit2 rest ~on:'{' with
     | None -> None
     | Some (_, after_open) ->
       (match String.lsplit2 after_open ~on:'}' with
        | None -> None
        | Some (inside, _) -> Some (String.strip inside)))
;;

let is_life_loss_to_gain_trigger text =
  (has_pat p_opp_loses_life text || has_pat p_opps_lose_life text)
  && has_pat p_gain text
  && has_pat p_life text
;;

let is_life_gain_to_loss_trigger text =
  has_pat p_you_gain_life text
  && (has_pat p_loses_that_much_life text
      || has_pat p_loses_life text
      || has_pat p_deals_that_much_damage text)
;;

let has_life_cannon_activation text =
  (has_pat p_pay_50_life text || has_pat p_50_damage text) && has_pat p_damage text
;;

let has_win_game_text text =
  has_pat p_you_win_the_game text
  || has_pat p_loses_the_game text
  || has_pat p_take_an_extra_turn text
;;

module Card_role_base = struct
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

  let classify_external_text ~is_creature ~is_permanent o =
    if has_pat p_counter_target o
    then Counterspell
    else if has_pat p_destroy_all_creatures o
            || has_pat p_exile_all_creatures o
            || has_pat p_all_creatures_get_minus o
    then Board_wipe
    else if has_pat p_destroy_target o || has_pat p_exile_target o
    then Spot_removal
    else if has_pat p_creatures_you_control_get_plus o
    then Combat_pump
    else if (has_pat p_tap_add o || has_pat p_search_basic_land o) && not is_creature
    then Mana_ramp
    else if has_pat p_draw_two o
            || has_pat p_draw_three o
            || has_pat p_draw_2 o
            || has_pat p_draw_3 o
            || has_pat p_draw_x o
    then Card_draw
    else if is_creature
    then Creature_threat
    else if is_permanent
    then Noncreature_engine
    else Utility
  ;;
end

type oracle_text_info =
  { has_win_game : bool
  ; has_life_cannon : bool
  ; is_loss_to_gain : bool
  ; is_gain_to_loss : bool
  ; tax_or_draw_static_bonus : float
  ; tap_add : bool
  ; attack_tax : attack_tax_spec
  ; external_role_creature : Card_role_base.t
  ; external_role_permanent : Card_role_base.t
  ; external_role_other : Card_role_base.t
  }

let empty_oracle_text_info : oracle_text_info =
  { has_win_game = false
  ; has_life_cannon = false
  ; is_loss_to_gain = false
  ; is_gain_to_loss = false
  ; tax_or_draw_static_bonus = 0.0
  ; tap_add = false
  ; attack_tax = No_tax
  ; external_role_creature = Creature_threat
  ; external_role_permanent = Noncreature_engine
  ; external_role_other = Utility
  }
;;

(* Lock-free, bounded, multicore-safe memo table for pure static oracle-text analysis. *)
let oracle_text_cache : oracle_text_info String.Map.t Atomic.t =
  Atomic.make String.Map.empty
;;

let compute_oracle_text_info (raw : string) : oracle_text_info =
  if String.is_empty raw
  then empty_oracle_text_info
  else (
    let o = String.lowercase raw in
    let attack_tax =
      if (has_pat p_cant_attack_you o || has_pat p_cannot_attack_you o)
         && has_pat p_unless_controller_pays o
      then (
        match parse_braced_token_after_pays o with
        | Some tok ->
          (match Int.of_string_opt tok with
           | Some n -> Fixed_tax (Int.max 0 n)
           | None when String.equal tok "x" ->
             if has_pat p_num_enchantments o then Enchantment_count_tax else Fixed_tax 2
           | None -> Fixed_tax 2)
        | None -> Fixed_tax 2)
      else No_tax
    in
    let static_s =
      let s = ref 0.0 in
      if has_pat p_whenever_opp_draws o || has_pat p_whenever_opp_casts o
      then s := !s +. 30.0;
      if has_pat p_treasure_token o then s := !s +. 14.0;
      if has_pat p_draw_a_card o || has_pat p_draw_two o || has_pat p_draw_cards o
      then s := !s +. 16.0;
      if has_pat p_without_paying o || has_pat p_double o || has_pat p_copy o
      then s := !s +. 20.0;
      if has_pat p_creatures_you_control_get_plus o
         || has_pat p_other_creatures_you_control_get_plus o
      then s := !s +. 18.0;
      !s
    in
    { has_win_game = has_win_game_text o
    ; has_life_cannon = has_life_cannon_activation o
    ; is_loss_to_gain = is_life_loss_to_gain_trigger o
    ; is_gain_to_loss = is_life_gain_to_loss_trigger o
    ; tax_or_draw_static_bonus = static_s
    ; tap_add = has_pat p_tap_add o
    ; attack_tax
    ; external_role_creature =
        Card_role_base.classify_external_text ~is_creature:true ~is_permanent:true o
    ; external_role_permanent =
        Card_role_base.classify_external_text ~is_creature:false ~is_permanent:true o
    ; external_role_other =
        Card_role_base.classify_external_text ~is_creature:false ~is_permanent:false o
    })
;;

let analyze_oracle_text (raw : string) : oracle_text_info =
  if String.is_empty raw
  then empty_oracle_text_info
  else (
    let cur = Atomic.get oracle_text_cache in
    match Map.find cur raw with
    | Some info -> info
    | None ->
      let info = compute_oracle_text_info raw in
      let next =
        if Map.length cur >= 4096
        then String.Map.singleton raw info
        else Map.set cur ~key:raw ~data:info
      in
      let _ =
        Atomic.compare_and_set oracle_text_cache ~if_phys_equal_to:cur ~replace_with:next
      in
      info)
;;

module Card_role = struct
  include Card_role_base

  let is_negative_toughness_mod : Cr_types.Static_mod.t -> bool = function
    | Modify_pt (_, Scale (k, _)) -> k < 0
    | Modify_pt (_, Const k) -> k < 0
    | _ -> false
  ;;

  let is_positive_pt_mod : Cr_types.Static_mod.t -> bool = function
    | Modify_pt (Const p, Const t) -> p > 0 || t > 0
    | Modify_pt (Const p, _) -> p > 0
    | _ -> false
  ;;

  let rec core_effect_role (ce : Cr_card_dsl.Core_effect.t) : t option =
    match ce with
    | Counter_spell _ -> Some Counterspell
    | Move_matching { from_zone = `Battlefield; _ }
    | Deal_damage_each { objects = Some _; _ } -> Some Board_wipe
    | Apply_continuous { target = Matching _; mods; _ } ->
      if List.exists mods ~f:is_negative_toughness_mod
      then Some Board_wipe
      else if List.exists mods ~f:is_positive_pt_mod
      then Some Combat_pump
      else None
    | Move_object
        ( Permanent (_, (Destroy _ | Exile | Sacrifice))
        | Bounce _
        | Tuck _ ) -> Some Spot_removal
    | Deal_damage (target, _) ->
      (match target with
       | Target (`Player _ | `Damageable _)
       | Divide_between_two (`Player _ | `Damageable _)
       | Random_player _ -> Some Direct_burn
       | Target (`Creature _ | `Damageable_permanent _)
       | Divide_between_two (`Creature _ | `Damageable_permanent _)
       | From_creature _ -> Some Spot_removal
       | Event_subject | Event_controller | Affected_player -> None)
    | Draw _ | Exile_impulse _ | Move_object (Exile_top _) -> Some Card_draw
    | Search_library { to_zone = Battlefield; _ } | Add_mana _ -> Some Mana_ramp
    | Sequence xs ->
      let roles = List.filter_map xs ~f:core_effect_role in
      let pick r = List.find roles ~f:(equal r) in
      Option.first_some
        (pick Counterspell)
        (Option.first_some
           (pick Board_wipe)
           (Option.first_some (pick Spot_removal) (List.hd roles)))
    | May e -> core_effect_role e
    | Up_to_one_target { chosen; declined; _ } ->
      Option.first_some (core_effect_role chosen) (core_effect_role declined)
    | If { then_; else_; _ } ->
      Option.first_some (core_effect_role then_) (core_effect_role else_)
    | Modal { modes; _ } ->
      let roles = List.filter_map modes ~f:(fun (_, e) -> core_effect_role e) in
      let pick r = List.find roles ~f:(equal r) in
      Option.first_some
        (pick Counterspell)
        (Option.first_some
           (pick Board_wipe)
           (Option.first_some (pick Spot_removal) (List.hd roles)))
    | Choose_in_turn { choices; _ } ->
      List.find_map choices ~f:(fun (_, e) -> core_effect_role e)
    | Reflexive_sacrifice { body; _ } -> core_effect_role body
    | Nop
    | Require_target _
    | Discard _
    | Mill _
    | Gain_life _
    | Lose_life _
    | Deal_damage_each { objects = None; _ }
    | Move_object
        ( Permanent (_, Hand)
        | From_graveyard_up_to _
        | From_graveyard _
        | Reanimate _
        | Exile_card _
        | Source _
        | Event_permanent _
        | Linked _
        | Open_attraction
        | Flicker _
        | Random_card _ )
    | Move_matching { from_zone = `Previous_cards | `Graveyards _; _ }
    | Choose_cards _
    | Sacrifice_choice _
    | Create_token _
    | Create_copy _
    | Search_library
        { to_zone =
            Hand
            | Library
            | Graveyard
            | Exile
            | Stack
            | Command
            | Outside_game
            | Attraction_deck
            | Junkyard
            | Wishboard
        ; _
        }
    | Grant_play_permission _
    | Schedule_delayed_trigger _
    | Counters _
    | Set_status _
    | Apply_continuous
        { target = Target _ | Event_permanent | Previous_permanents | One_or_two _ | Up_to _
        ; _
        }
    | Change_control _
    | Attach_self _
    | Copy_spell _
    | Prevent _
    | Extra _
    | Grant_next_cast_keyword _
    | Win_game _
    | Randomize _
    | Player_rule _
    | Look_at _
    | Cast_now _
    | Redirect _
    | Transform _
    | Pair _ -> None
  ;;

  let special_effect_role : Cr_card_dsl.Special_effect.t -> t option = function
    | Promise_of_loyalty | Starfall_invocation -> Some Board_wipe
    | Chaos_warp | Deathmark | Grasp_of_fate_etb | Reins_of_power -> Some Spot_removal
    | Gifts_ungiven | Minds_aglow | Expressive_iteration | Kwain_activate | Falcon_give ->
      Some Card_draw
    | Oath_land -> Some Mana_ramp
    | Approach_of_the_second_sun
    | Tunnel_of_love
    | Teferis_protection
    | Nahiri_soldier
    | Sorin_steal
    | Clever_concealment
    | Dawns_truce
    | Torrential_gearhulk_etb
    | Tezzeret_ultimate
    | Nelly_borca_attack -> None
  ;;

  let effect_role : Cr_card_dsl.Effect.t -> t option = function
    | Core ce -> core_effect_role ce
    | Special sp -> special_effect_role sp
  ;;

  let classify_card_def
    ?(overloaded = false)
    ~is_creature
    ~is_land
    ~is_permanent
    (def : Cr_card_dsl.Card_def.t)
    : t
    =
    if is_land
    then Land
    else (
      let spell_role =
        if overloaded
        then
          List.find_map def.alt_costs ~f:(function
            | Cr_card_dsl.Alt_cost.Overload { body; _ } ->
              effect_role (Cr_card_dsl.Untargeted_effect.body body)
            | _ -> None)
        else (
          match def.spell with
          | Resolve eff -> effect_role eff
          | Permanent_aura _ -> Some Noncreature_engine)
      in
      match spell_role with
      | Some r -> r
      | None ->
        if (not is_creature) && not (List.is_empty def.mana_abilities)
        then Mana_ramp
        else if is_creature
        then Creature_threat
        else if is_permanent
        then Noncreature_engine
        else Utility)
  ;;

  let classify_oracle (oracle : Card.Oracle_card.t) : t =
    if Card.Oracle_card.is_land oracle
    then Land
    else (
      let is_creature = Card.Oracle_card.is_creature oracle in
      let is_permanent = Card.Oracle_card.is_permanent oracle in
      match Cr_card_dsl.lookup_by_name oracle.name with
      | Some def -> classify_card_def ~overloaded:false ~is_creature ~is_land:false ~is_permanent def
      | None ->
        let fallback_external () =
          let info = analyze_oracle_text oracle.oracle_text in
          if is_creature
          then info.external_role_creature
          else if is_permanent
          then info.external_role_permanent
          else info.external_role_other
        in
        (match oracle.effect_spec with
         | Basic_or_dual_land _ -> Land
         | Mana_rock _ -> Mana_ramp
         | Counter_target_spell _ -> Counterspell
         | Board_wipe_creatures -> Board_wipe
         | Destroy_target_permanent _ -> Spot_removal
         | Direct_damage _ -> Direct_burn
         | Pump_all_own_creatures _ -> Combat_pump
         | Draw_cards _ -> Card_draw
         | Etb_draw _ | Etb_damage_each_opponent _ | Etb_destroy_target_creature ->
           if is_creature then Creature_threat else fallback_external ()
         | Vanilla_creature ->
           if is_creature then Creature_threat else fallback_external ()
         | Gain_life _ -> Utility
         | External -> fallback_external ()))
  ;;

  let classify_cast_choice ~(oracle : Card.Oracle_card.t option) ~card_name : t =
    let overloaded =
      String.is_substring (String.lowercase card_name) ~substring:"[overload]"
    in
    match oracle with
    | Some o ->
      if overloaded
      then (
        match Cr_card_dsl.lookup_by_name o.name with
        | Some def ->
          classify_card_def
            ~overloaded:true
            ~is_creature:(Card.Oracle_card.is_creature o)
            ~is_land:(Card.Oracle_card.is_land o)
            ~is_permanent:(Card.Oracle_card.is_permanent o)
            def
        | None -> classify_oracle o)
      else classify_oracle o
    | None ->
      let base_name =
        match String.lsplit2 card_name ~on:'[' with
        | Some (lhs, _) -> String.strip lhs
        | None -> card_name
      in
      (match Cr_card_dsl.lookup_by_name base_name with
       | Some def ->
         classify_card_def
           ~overloaded
           ~is_creature:false
           ~is_land:false
           ~is_permanent:false
           def
       | None -> Utility)
  ;;

  let overload_wipe_cost (oracle : Card.Oracle_card.t) : Cr_types.Cr_mana_cost.t option =
    Option.bind (Cr_card_dsl.lookup_by_name oracle.name) ~f:(fun def ->
      List.find_map def.alt_costs ~f:(function
        | Cr_card_dsl.Alt_cost.Overload { cost; body } ->
          (match effect_role (Cr_card_dsl.Untargeted_effect.body body) with
           | Some Board_wipe -> Some cost
           | _ -> None)
        | _ -> None))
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

let is_enchantment (oracle : Card.Oracle_card.t) =
  List.mem oracle.types Card.Card_type.Enchantment ~equal:Card.Card_type.equal
;;

let attack_tax_of_info (view : View.Seat_view.t) ?ench_counts controller (info : oracle_text_info) =
  match info.attack_tax with
  | No_tax -> 0
  | Fixed_tax n -> n
  | Enchantment_count_tax ->
    (match ench_counts with
     | Some arr -> arr.(Seat.to_int controller)
     | None ->
       List.count view.battlefield ~f:(fun p ->
         Seat.equal p.controller controller && is_enchantment p.oracle))
;;

let attack_tax_per_attacker (view : View.Seat_view.t) ~defender =
  List.sum (module Int) view.battlefield ~f:(fun perm ->
    if Seat.equal perm.controller defender
    then
      attack_tax_of_info
        view
        perm.controller
        (analyze_oracle_text perm.oracle.oracle_text)
    else 0)
;;

let controller_has_drain_loop (view : View.Seat_view.t) controller =
  let has_loss_to_gain = ref false in
  let has_gain_to_loss = ref false in
  List.iter view.battlefield ~f:(fun perm ->
    if Seat.equal perm.controller controller
    then (
      let info = analyze_oracle_text perm.oracle.oracle_text in
      if info.is_loss_to_gain then has_loss_to_gain := true;
      if info.is_gain_to_loss then has_gain_to_loss := true));
  !has_loss_to_gain && !has_gain_to_loss
;;

let engine_text_bonus_with_ctx
  ?drain_loops
  ?ench_counts
  ?life_by_seat
  (view : View.Seat_view.t)
  (perm : Card.Permanent_view.t)
  (info : oracle_text_info)
  =
  let cidx = Seat.to_int perm.controller in
  let controller_life =
    match life_by_seat with
    | Some arr -> arr.(cidx)
    | None ->
      find_player view perm.controller |> Option.value_map ~default:40 ~f:(fun p -> p.life)
  in
  let win_bonus = if info.has_win_game then 85.0 else 0.0 in
  let life_cannon_bonus =
    if info.has_life_cannon
    then
      if controller_life >= 50
      then 110.0
      else if controller_life >= 42
      then 65.0
      else 28.0
    else 0.0
  in
  let drain_piece = info.is_loss_to_gain || info.is_gain_to_loss in
  let drain_bonus =
    if drain_piece
    then (
      let has_loop =
        match drain_loops with
        | Some arr -> arr.(cidx)
        | None -> controller_has_drain_loop view perm.controller
      in
      let loop_bonus = if has_loop then 70.0 else 0.0 in
      32.0 +. loop_bonus)
    else 0.0
  in
  let tax_bonus =
    if attack_tax_of_info view ?ench_counts perm.controller info > 0 then 16.0 else 0.0
  in
  win_bonus +. life_cannon_bonus +. drain_bonus +. info.tax_or_draw_static_bonus +. tax_bonus
;;

let permanent_threat_value_with_ctx
  ?drain_loops
  ?ench_counts
  ?life_by_seat
  (view : View.Seat_view.t)
  (perm : Card.Permanent_view.t)
  =
  let oracle = perm.oracle in
  let info = analyze_oracle_text oracle.oracle_text in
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
  let engine_bonus =
    engine_text_bonus_with_ctx ?drain_loops ?ench_counts ?life_by_seat view perm info
  in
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
    let dork_bonus = if info.tap_add then 4.5 else 0.0 in
    base_pt +. kw_bonus +. cmd_bonus +. dork_bonus +. engine_bonus)
  else if Card.Oracle_card.is_land oracle
  then 2.0 +. (engine_bonus *. 0.6)
  else (
    let rock_bonus =
      match oracle.effect_spec with
      | Mana_rock { amount; _ } -> (Float.of_int amount *. 7.5) +. 4.0
      | _ -> if info.tap_add then 10.0 else 0.0
    in
    let noncreature_base =
      let mv_term = Float.of_int (Int.min mv 8) *. 2.5 in
      let text_term = if String.length oracle.oracle_text >= 25 then 10.0 else 4.0 in
      mv_term +. text_term
    in
    noncreature_base +. rock_bonus +. cmd_bonus +. engine_bonus)
;;

let permanent_threat_value (view : View.Seat_view.t) (perm : Card.Permanent_view.t) =
  permanent_threat_value_with_ctx view perm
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
  else if (has_pat p_exile_the_top o && has_pat p_reveal o)
          || (has_pat p_choose_card_name o && has_pat p_exile o)
          || has_pat p_exile_your_library o
  then 105.0
  else if has_pat p_destroy_all_creatures o
          || has_pat p_exile_all_creatures o
          || has_pat p_all_creatures_get_minus o
  then (
    let net = my_creature_val -. (opp_creature_val *. 0.45) in
    if Float.(net > 10.0) || List.length my_creatures >= 2
    then Float.clamp_exn (60.0 +. (net *. 0.9)) ~min:55.0 ~max:110.0
    else 18.0)
  else if has_pat p_creatures_you_control_get_plus o || has_pat p_additional_combat o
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
        has_pat p_gain o
        && has_pat p_life o
        && (not (has_pat p_lose o))
        && (not (has_pat p_damage o))
        && (not (has_pat p_destroy o))
        && (not (has_pat p_exile o))
        && (not (has_pat p_search_your_library o))
        && (not (has_pat p_draw_two o))
        && (not (has_pat p_draw_three o))
        && (not (has_pat p_draw_2 o))
        && (not (has_pat p_draw_3 o))
        && (not (has_pat p_draw_x o))
        && not (has_win_game_text o)
      in
      let tiny_cantrip =
        has_pat p_draw_a_card o
        && String.length o <= 45
        && (not (has_pat p_destroy o))
        && (not (has_pat p_exile o))
        && not (has_pat p_counter o)
      in
      pure_lifegain || tiny_cantrip
    in
    if is_minor_lifegain_or_cantrip && Float.(target_threat <= 0.0)
    then 12.0
    else (
      let engine_or_tutor_threat =
        let s = ref 22.0 in
        if has_pat p_search_your_library o then s := !s +. 38.0;
        if has_pat p_draw_three o
           || has_pat p_draw_3 o
           || has_pat p_draw_x o
           || has_pat p_draw_cards_equal o
        then s := !s +. 38.0
        else if has_pat p_draw_two o || has_pat p_draw_2 o
        then s := !s +. 24.0;
        if has_pat p_without_paying o then s := !s +. 45.0;
        if is_life_loss_to_gain_trigger o || is_life_gain_to_loss_trigger o
        then s := !s +. 45.0;
        if has_life_cannon_activation o then s := !s +. 50.0;
        if has_pat p_whenever_opp_draws o || has_pat p_whenever_opp_casts o
        then s := !s +. 42.0;
        if has_pat p_destroy o || has_pat p_exile o then s := !s +. 14.0;
        !s
      in
      Float.max target_threat engine_or_tutor_threat))
;;

let all_seat_strengths (view : View.Seat_view.t) : float array =
  let life_by_seat = Array.create ~len:4 40 in
  let player_by_seat = Array.create ~len:4 None in
  List.iter view.players ~f:(fun p ->
    let idx = Seat.to_int p.seat in
    life_by_seat.(idx) <- p.life;
    player_by_seat.(idx) <- Some p);
  let has_ltg = Array.create ~len:4 false in
  let has_gtl = Array.create ~len:4 false in
  let ench_counts = Array.create ~len:4 0 in
  List.iter view.battlefield ~f:(fun perm ->
    let idx = Seat.to_int perm.controller in
    let info = analyze_oracle_text perm.oracle.oracle_text in
    if info.is_loss_to_gain then has_ltg.(idx) <- true;
    if info.is_gain_to_loss then has_gtl.(idx) <- true;
    if is_enchantment perm.oracle then ench_counts.(idx) <- ench_counts.(idx) + 1);
  let drain_loops = Array.init 4 ~f:(fun i -> has_ltg.(i) && has_gtl.(i)) in
  let board_vals = Array.create ~len:4 0.0 in
  List.iter view.battlefield ~f:(fun perm ->
    let idx = Seat.to_int perm.controller in
    match player_by_seat.(idx) with
    | Some p when p.alive && p.life > 0 ->
      board_vals.(idx)
      <- board_vals.(idx)
         +. permanent_threat_value_with_ctx
              ~drain_loops
              ~ench_counts
              ~life_by_seat
              view
              perm
    | _ -> ());
  Array.init 4 ~f:(fun idx ->
    match player_by_seat.(idx) with
    | None -> Float.neg_infinity
    | Some p ->
      if (not p.alive) || p.life <= 0
      then Float.neg_infinity
      else (
        let board_val = board_vals.(idx) in
        let hand_val = Float.of_int p.hand_count *. 3.5 in
        let mana_val = Float.of_int p.open_mana_sources *. 1.5 in
        let life_val = Float.sqrt (Float.of_int (Int.max 0 p.life)) *. 5.0 in
        let cmd_dmg = max_commander_damage_on view p.seat in
        let cmd_danger_penalty =
          if cmd_dmg >= 15
          then Float.of_int cmd_dmg *. 1.4
          else Float.of_int cmd_dmg *. 0.45
        in
        let emblem_val = Float.of_int (List.length p.emblems) *. 12.0 in
        board_val +. hand_val +. mana_val +. life_val +. emblem_val -. cmd_danger_penalty))
;;

let win_probabilities ?(temperature = 35.0) (view : View.Seat_view.t) =
  let temp = Float.max 1.0 temperature in
  let strength_arr = all_seat_strengths view in
  let strengths = List.map Seat.all ~f:(fun s -> s, strength_arr.(Seat.to_int s)) in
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
  let strength_arr = all_seat_strengths view in
  Seat.opponents view.for_seat
  |> List.filter ~f:(fun s -> Float.is_finite strength_arr.(Seat.to_int s))
  |> List.max_elt ~compare:(fun a b ->
    Float.compare strength_arr.(Seat.to_int a) strength_arr.(Seat.to_int b))
;;

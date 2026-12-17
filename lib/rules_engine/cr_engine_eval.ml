open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state
module Dsl = Cr_card_dsl

(* ========================================================================= *)
(* CR 613 Continuous Effects Layer Evaluation *)
(* ========================================================================= *)

let eval_context t : Cr_layers.Eval_context.t =
  { active_seat = t.active_seat
  ; life_of = (fun s -> (player t s).life)
  ; hand_size_of = (fun s -> List.length (player t s).hand)
  }
;;

let has_reconfigure (def : Dsl.Card_def.t) =
  List.exists def.activated ~f:(fun ab -> Dsl.Effect.equal ab.eff Reconfigure_toggle)
;;

(* CR 301.5c, 701.3b. Whether an Equipment can attach is a separate
   check from the legality of its creature target. *)
let can_equip t eval (equipment : Cr_object.t) wearer =
  match Map.find eval equipment.id, Map.find eval wearer with
  | Some (eq : Evaluated_characteristics.t), Some creature ->
    not (Ids.Card_instance_id.equal equipment.id wearer)
    && List.mem eq.subtypes Equipment ~equal:Subtype.equal
    && Evaluated_characteristics.is_creature creature
    && (not (Evaluated_characteristics.is_creature eq)
        || (not eq.abilities_removed && has_reconfigure (lookup_def t (Cr_object.current_face equipment))))
  | _ -> false
;;

let static_effects_for_object
  ~(extra_defs : Dsl.Card_def.t String.Map.t)
  ~(ctx : Cr_layers.Eval_context.t)
  ~(obj : Cr_object.t)
  ~(eval_so_far : Evaluated_characteristics.t Ids.Card_instance_id.Map.t)
  : Cr_layers.Continuous_effect.t list
  =
  let def = Dsl.lookup ~extra_defs (Cr_object.current_face obj) in
  let ctrl =
    match Map.find eval_so_far obj.id with
    | Some e -> e.controller
    | None -> obj.controller
  in
  let count_own_artifacts () =
    Map.count eval_so_far ~f:(fun e ->
      Seat.equal e.controller ctrl && Evaluated_characteristics.is_artifact e)
  in
  let base_id = -(Ids.Card_instance_id.to_int obj.id * 10000) in
  let mk offset filter modification : Cr_layers.Continuous_effect.t =
    { id = base_id + offset
    ; source_id = Some obj.id
    ; source_controller = ctrl
    ; timestamp = obj.timestamp
    ; duration = While_source_on_battlefield
    ; filter
    ; modification
    ; from_static_ability = true
    }
  in
  let from_extra_kws =
    List.mapi def.extra_keywords ~f:(fun i kw ->
      mk (1 + i) (Specific obj.id) (Add_keyword kw))
  in
  (* Urza Construct token dynamic +1/+1 per artifact *)
  let from_urza_token =
    if obj.is_token
       && String.equal obj.oracle.name "Construct"
       && Option.equal Int.equal obj.oracle.power (Some 0)
       && Option.equal Int.equal obj.oracle.toughness (Some 0)
    then (
      let n = count_own_artifacts () in
      [ mk 30 (Specific obj.id) (Modify_pt (n, n)) ])
    else []
  in
  let from_statics =
    List.concat_mapi def.statics ~f:(fun idx st ->
      let off = 40 + (idx * 20) in
      match st with
      | Cant_block -> [ mk off (Specific obj.id) Cant_block ]
      | Deaths_shadow_pt ->
        let x = ctx.life_of ctrl in
        [ mk off (Specific obj.id) (Modify_pt (-x, -x)) ]
      | Elenda_life_pt ->
        let life = ctx.life_of ctrl in
        let l1 =
          if life > 40
          then
            [ mk off (Specific obj.id) (Modify_pt (1, 1))
            ; mk (off + 1) (Specific obj.id) (Add_keyword Menace)
            ]
          else []
        in
        let l2 =
          if life >= 50 then [ mk (off + 2) (Specific obj.id) (Modify_pt (5, 5)) ] else []
        in
        l1 @ l2
      | Master_of_etherium_cda_and_lord ->
        let n = count_own_artifacts () in
        [ mk off (Specific obj.id) (Set_cda_pt (n, n))
        ; mk (off + 1) (Other_own_artifact_creatures ctrl) (Modify_pt (1, 1))
        ]
      | Psychosis_crawler_cda ->
        let h = ctx.hand_size_of ctrl in
        [ mk off (Specific obj.id) (Set_cda_pt (h, h)) ]
      | Storm_kiln_artist_power ->
        let n = count_own_artifacts () in
        [ mk off (Specific obj.id) (Modify_pt (n, 0)) ]
      | Waker_of_waves_debuff -> [ mk off (Opponent_creatures ctrl) (Modify_pt (-1, 0)) ]
      | Razorkin_first_strike_your_turn ->
        if Seat.equal ctx.active_seat ctrl
        then [ mk off (Specific obj.id) (Add_keyword First_strike) ]
        else []
      | Sokrates_hexproof_untapped ->
        if not obj.tapped then [ mk off (Specific obj.id) (Add_keyword Hexproof) ] else []
      | Equipment_bonus (dp, dt) -> [ mk off Attached_to_source (Modify_pt (dp, dt)) ]
      | Equipment_grant_keywords kws ->
        if Option.is_some obj.attached_to
        then
          List.mapi kws ~f:(fun j kw -> mk (off + j) Attached_to_source (Add_keyword kw))
        else []
      | Darksteel_mutation_aura ->
        if Option.is_some obj.attached_to
        then
          (* Darksteel Mutation does NOT change color! *)
          [ mk
              off
              Attached_to_source
              (Set_types_and_subtypes
                 { types = [ Artifact; Creature ]; subtypes = [ Creature_type "Insect" ] })
          ; mk (off + 2) Attached_to_source Remove_all_abilities
          ; mk (off + 3) Attached_to_source (Add_keyword Indestructible)
          ; mk (off + 4) Attached_to_source (Set_base_pt (0, 1))
          ]
        else []
      | Imprisoned_in_the_moon_aura ->
        if Option.is_some obj.attached_to
        then
          [ mk
              off
              Attached_to_source
              (Set_types_and_subtypes { types = [ Land ]; subtypes = [] })
          ; mk (off + 1) Attached_to_source (Set_colors [])
          ; mk (off + 2) Attached_to_source Remove_all_abilities
          ; mk (off + 3) Attached_to_source Grant_tap_colorless
          ]
        else []
      | Blood_moon_nonbasics_mountains ->
        [ mk off All_nonbasic_lands (Become_basic_land Mountain) ]
      | Urborg_all_lands_swamps -> [ mk off All_lands (Add_basic_land_type Swamp) ]
      | Humility_all_creatures_1_1 ->
        [ mk off All_creatures Remove_all_abilities
        ; mk (off + 1) All_creatures (Set_base_pt (1, 1))
        ]
      | Dress_down_remove_abilities -> [ mk off All_creatures Remove_all_abilities ]
      | Lord_buff { power; toughness; keywords; other_only; subtype; opp_only } ->
        let filter =
          Cr_layers.Filter.Creatures_matching
            { controller = ctrl; other_only; subtype; opp_only }
        in
        let pt_eff =
          if power <> 0 || toughness <> 0
          then [ mk off filter (Modify_pt (power, toughness)) ]
          else []
        in
        let kw_effs =
          List.mapi keywords ~f:(fun j kw ->
            mk (off + 1 + j) filter (Add_keyword kw))
        in
        pt_eff @ kw_effs
      | Attached_modify_pt (dp, dt) ->
        if Option.is_some obj.attached_to
        then [ mk off Attached_to_source (Modify_pt (dp, dt)) ]
        else []
      | _ -> [])
  in
  (* CR 702.151b. Attaching Equipment with reconfigure stops it
     being a creature for as long as it remains attached. *)
  let reconfigured =
    if Option.is_some obj.attached_to && has_reconfigure def then (
      let types = List.filter (Cr_object.current_face obj).types ~f:(function
        | Creature -> false | _ -> true) in
      let subtypes = List.filter obj.subtypes ~f:(function
        | Creature_type _ | Artifact_creature_type _ -> false | _ -> true) in
      [ mk 31 (Specific obj.id) (Set_types_and_subtypes { types; subtypes }) ])
    else []
  in
  from_extra_kws @ from_urza_token @ reconfigured @ from_statics
;;

let is_effect_currently_active t (eff : Cr_layers.Continuous_effect.t) =
  match eff.duration with
  | While_source_on_battlefield ->
    (match eff.source_id with
     | None -> true
     | Some sid ->
       (match find_obj t sid with
        | Some o -> Zone.equal o.zone Battlefield && not o.phased_out
        | None -> false))
  | Permanent_indefinite ->
    (match eff.modification, eff.filter with
     | Cant_attack_seat _, Specific id ->
       Option.exists (find_obj t id) ~f:(fun obj -> Cr_object.counter_count obj Vow > 0)
     | _ -> true)
  | Until_end_of_turn | Until_controllers_next_turn -> true
;;

let eval_cache_key_now t : eval_cache_key =
  let p0 = t.players.(0) in
  let p1 = t.players.(1) in
  let p2 = t.players.(2) in
  let p3 = t.players.(3) in
  let effect_states =
    List.map t.active_effects ~f:(fun e ->
      e.id, e.timestamp, is_effect_currently_active t e)
  in
  let objects =
    List.filter_map t.battlefield ~f:(fun id ->
      match find_obj t id with
      | None -> None
      | Some o ->
        Some
          { id
          ; controller = Cr_object.base_controller o
          ; owner = o.owner
          ; timestamp = o.timestamp
          ; tapped = o.tapped
          ; phased_out = o.phased_out
          ; suspected = o.suspected
          ; cant_be_blocked = o.cant_be_blocked_this_turn
          ; cant_block = o.cant_block_this_turn
          ; attached_to = o.attached_to
          ; copy_of = o.copy_of
          ; subtypes = o.subtypes
          ; plus_one = Cr_object.counter_count o Plus_one
          ; minus_one = Cr_object.counter_count o Minus_one
          ; vow = Cr_object.counter_count o Vow
          })
  in
  { active_seat = t.active_seat
  ; player_lives = p0.life, p1.life, p2.life, p3.life
  ; player_hands =
      List.length p0.hand, List.length p1.hand, List.length p2.hand, List.length p3.hand
  ; effect_states
  ; objects
  }
;;

let evaluate_objects t objects =
  let active_effects = List.filter t.active_effects ~f:(is_effect_currently_active t) in
  Cr_layers.evaluate_battlefield
    ~ctx:(eval_context t)
    ~objects
    ~active_effects
    ~static_effects_for:(static_effects_for_object ~extra_defs:t.extra_defs)
;;

let evaluate_battlefield t =
  let key_now = eval_cache_key_now t in
  match t.eval_cache with
  | Some (cached_key, cached_map) when equal_eval_cache_key cached_key key_now ->
    cached_map
  | _ ->
    let result = evaluate_objects t (List.filter_map t.battlefield ~f:(find_obj t)) in
    t.eval_cache <- Some (key_now, result);
    result
;;

(* CR 113.6a, 208.2a. Characteristic-defining abilities work in the
   graveyard and on the stack. Ordinary battlefield modifiers (including
   Death's Shadow) do not. A proposed spell has already left the hand for
   the purposes of calculating its cost under CR 601.2a,f. *)
let power_outside_battlefield t ~controller ?(casting_from_hand = false) face =
  let def = lookup_def t face in
  List.find_map def.statics ~f:(function
    | Master_of_etherium_cda_and_lord ->
      Some (Map.count (evaluate_battlefield t) ~f:(fun ev ->
        Seat.equal ev.controller controller && Evaluated_characteristics.is_artifact ev))
    | Psychosis_crawler_cda ->
      Some (List.length (player t controller).hand - Bool.to_int casting_from_hand)
    | _ -> None)
  |> Option.value ~default:(Option.value face.power ~default:0)
;;

(* CR 614.12. Look ahead without putting the entrant on the battlefield
   or letting a hypothetical object leak into the evaluation cache. *)
let evaluate_entry t (obj : Cr_object.t) =
  let objects = obj :: List.map t.battlefield ~f:(obj_exn t) in
  Map.find_exn (evaluate_objects t objects) obj.id
;;

let has_active_static t ?controller (pred : Dsl.Static_def.t -> bool) =
  let eval = evaluate_battlefield t in
  List.exists t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev when (not obj.phased_out) && not ev.abilities_removed ->
      let ctrl_ok =
        Option.value_map controller ~default:true ~f:(fun c -> Seat.equal ev.controller c)
      in
      ctrl_ok && List.exists (lookup_def t (Cr_object.current_face obj)).statics ~f:pred
    | _ -> false)
;;

let has_active_perm_named t ?controller name =
  let eval = evaluate_battlefield t in
  List.exists t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev when (not obj.phased_out) && not ev.abilities_removed ->
      String.equal ev.name name
      && Option.value_map controller ~default:true ~f:(fun c ->
        Seat.equal ev.controller c)
    | _ -> false)
;;

(* ========================================================================= *)
(* CR 614–616 Replacement Effect Collection *)
(* ========================================================================= *)

let collect_replacement_rules t ?etb_obj_id ?(return_commander = false) () : Cr_replacement.Rule.t list =
  let eval = evaluate_battlefield t in
  let rules = ref [] in
  let rid = ref 1 in
  let add label kind =
    let id = !rid in
    incr rid;
    rules := ({ Cr_replacement.Rule.id; label; kind } : Cr_replacement.Rule.t) :: !rules
  in
  (* Built-in game rules *)
  (* CR 903.9b is optional. The zone action asks the owner before applying it. *)
  if return_commander then
    add "Commander hand/library to command zone (CR 903.9b)" Commander_hand_or_library_to_cz;
  add "Stun counter replaces untap" Stun_counter_replaces_untap;
  (* Player-level temporary protections *)
  List.iter (all_seats t) ~f:(fun s ->
    if (player t s).teferis_protection_active
    then (
      add "Teferi's Protection (life can't change)" (Prevent_life_change { seat = s });
      add
        "Teferi's Protection (protection from everything)"
        (Prevent_all_damage_to_player { seat = s })));
  if t.combat.prevent_all_combat_damage
  then add "Batwing Brume (prevent combat damage)" Prevent_all_combat_damage;
  (* A creature can gain this ability after it lost its printed ones.
     Its controller is read at the damage event, not at activation. *)
  Map.iteri eval ~f:(fun ~key:obj_id ~data:ev ->
    if ev.sokratic_dialogue then
      add "Sokratic Dialogue"
        (Prevent_combat_damage_from_object_and_draw { obj_id; controller = ev.controller }));
  (* Battlefield permanent replacement effects *)
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev when (not obj.phased_out) && not ev.abilities_removed ->
      let def = lookup_def t (Option.value obj.copy_of ~default:obj.oracle) in
      if String.equal ev.name "Khârn the Betrayer"
      then
        add
          "Khârn the Betrayer (prevent damage & donate)"
          (Prevent_damage_to_object_and_donate { obj_id = id });
      List.iter def.statics ~f:(function
        | Double_own_life_gain ->
          add
            "The Wind Crystal (double life gain)"
            (Double_life_gain { seat = ev.controller })
        | Opps_creatures_enter_tapped ->
          add
            "Authority of the Consuls"
            (Opponents_creatures_enter_tapped { controller = ev.controller })
        | Opps_artifacts_creatures_enter_tapped ->
          add
            "Blind Obedience"
            (Opponents_artifacts_and_creatures_enter_tapped { controller = ev.controller })
        | Skip_opp_extra_turns ->
          add
            "Trouble in Pairs (skip extra turn)"
            (Skip_opponent_extra_turns { controller = ev.controller })
        | Doesnt_untap_in_untap_step ->
          add
            "Goblin Sharpshooter (doesn't untap)"
            (Skip_untap_step_for_object { obj_id = id })
        | Rest_in_peace_exile_gy -> add "Rest in Peace" Replace_graveyard_with_exile_all
        | _ -> ())
    | _ -> ());
  (* The Great Work and Gearhulk replace only graveyard moves. *)
  (* @deterministic-order-ok: sorted by Card_instance_id below *)
  Hashtbl.fold t.objects ~init:[] ~f:(fun ~key:_ ~data:obj acc ->
    match obj.stack_exit with Normal -> acc | Exile_on_exit | Exile_instead_of_graveyard -> obj :: acc)
  |> List.sort ~compare:(fun a b -> Ids.Card_instance_id.compare a.id b.id)
  |> List.iter ~f:(fun obj ->
    match obj.stack_exit with
    | Normal -> ()
    | Exile_on_exit ->
      add (obj.oracle.name ^ " flashback") (Exile_on_leaving_stack { obj_id = obj.id })
    | Exile_instead_of_graveyard ->
      add
        (obj.oracle.name ^ " exile instead of GY")
        (Replace_object_gy_with_exile { obj_id = obj.id }));
  (* ETB self-replacement rules for an entering object *)
  (match etb_obj_id with
   | None -> ()
   | Some eid ->
     (match find_obj t eid with
      | None -> ()
      | Some obj ->
        let def = lookup_def t (Cr_object.current_face obj) in
        List.iter def.statics ~f:(function
          | Enters_with_counters (kind, count) ->
            add
              (obj.oracle.name ^ " enters with counters")
              (Self_enters_with_counters { obj_id = eid; kind; count })
          | _ -> ())));
  List.rev !rules
;;

(* ========================================================================= *)
(* Mana Sources & Exact Payment Solver Integration *)
(* ========================================================================= *)

let river_of_tears_color t controller =
  if Seat.equal controller t.active_seat && t.lands_played_this_turn > 0
  then Card.Color.B
  else Card.Color.U
;;

(* CR 305.6, 613.1f. Both payment and reflection require the ability,
   while conditions such as controlling a Swamp only require the subtype. *)
let basic_land_mana_colors (ev : Evaluated_characteristics.t) =
  if ev.basic_land_mana_removed || not (Evaluated_characteristics.is_land ev)
  then []
  else
    List.filter_map ev.subtypes ~f:(function
      | Subtype.Basic blt -> Some (Basic_land_type.color blt)
      | _ -> None)
;;

(* CR 106.7 asks what the ability would produce on resolution now.
   Ignore costs and activation restrictions, but apply River's replacement.
   An opposing Orchard can also see our own lands. No further recursion is
   needed: every other player's independent colors are already visible. *)
let opponent_land_colors t seat =
  let eval = evaluate_battlefield t in
  let own = ref [] and opposing = ref [] and mirrors_own = ref false in
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev
      when not obj.phased_out && Evaluated_characteristics.is_land ev ->
      let opponent = not (Seat.equal ev.controller seat) in
      let cols = if opponent then opposing else own in
      cols := basic_land_mana_colors ev @ !cols;
      if not ev.abilities_removed
      then (
        let def = lookup_def t (Cr_object.current_face obj) in
        List.iter def.mana_abilities ~f:(function
          | Simple_colors cs | Pain cs | Horizon cs -> cols := cs @ !cols
          | Fixed_pair (c1, c2) | Signet (c1, c2) | Filter (c1, c2) -> cols := c1 :: c2 :: !cols
          | Verge { always; conditional; _ } -> cols := always :: conditional :: !cols
          | Tainted { colors; _ } -> cols := colors @ !cols
          | River_of_tears -> cols := river_of_tears_color t ev.controller :: !cols
          | Exotic_orchard -> if opponent then mirrors_own := true
          | Any_color | Forbidden_orchard | Spire_of_industry | Treasure_sac ->
            cols := Card.Color.all @ !cols
          | Command_tower -> cols := (player t ev.controller).commander_colors @ !cols
          | Colored_amount { colors; any_color; amount; _ } ->
            if amount > 0 then cols := (if any_color then Card.Color.all else colors) @ !cols
          | Vivi_power_mana ->
            if Evaluated_characteristics.effective_power ev > 0
            then cols := Card.Color.U :: Card.Color.R :: !cols
          | Colorless _ -> ()))
    | _ -> ());
  List.dedup_and_sort
    (if !mirrors_own then !opposing @ !own else !opposing)
    ~compare:Card.Color.compare
;;

(* Derive automatic payment from the same ability as explicit activation.
   Only untargeted, repeatable, counter-only mana abilities qualify. *)
let counter_mana_ability (def : Dsl.Card_def.t) =
  List.find_map def.activated ~f:(fun ab ->
    match ab.eff, ab.cost.remove_counters, ab.timing, ab.target, ab.from_zone with
    | Add_mana (symbol, amount), Some ((kind, count) as counters), Instant_speed, No_target, Battlefield
      when not ab.once_per_turn && not (Counter_kind.equal kind Loyalty)
           && count > 0 && amount > 0
           && Dsl.Activation_cost.equal ab.cost
                { Dsl.Activation_cost.empty with remove_counters = Some counters } ->
      Some (kind, count, symbol, amount)
    | _ -> None)
;;

let untapped_mana_sources
  ?(exclude_ids = Ids.Card_instance_id.Set.empty)
  t
  seat
  : Cr_mana.Mana_source.t list
  =
  let eval = evaluate_battlefield t in
  let p = player t seat in
  let has_urza =
    has_active_static t ~controller:seat (function
      | Urza_artifacts_tap_for_blue -> true
      | _ -> false)
  in
  let own_basic_types =
    Map.fold eval ~init:[] ~f:(fun ~key:_ ~data:ev acc ->
      if Seat.equal ev.controller seat
      then
        List.filter_map ev.subtypes ~f:(function
          | Subtype.Basic blt -> Some blt
          | _ -> None)
        @ acc
      else acc)
  in
  let controls_basic blt = List.mem own_basic_types blt ~equal:Basic_land_type.equal in
  let controls_artifact =
    Map.exists eval ~f:(fun ev ->
      Seat.equal ev.controller seat && Evaluated_characteristics.is_artifact ev)
  in
  let opp_colors = lazy (opponent_land_colors t seat) in
  List.filter_map t.battlefield ~f:(fun id ->
    if Set.mem exclude_ids id
    then None
    else (
      match find_obj t id, Map.find eval id with
    | Some obj, Some ev
      when (not obj.phased_out) && Seat.equal ev.controller seat ->
      let modes = ref [] in
      if not obj.tapped
      then (
        let basic_cols =
          List.map (basic_land_mana_colors ev) ~f:(fun c -> Mana_symbol.Color c)
        in
        if not (List.is_empty basic_cols)
        then
          modes
          := Cr_mana.Mana_mode.Produce_choice
               { options = basic_cols
               ; amount = 1
               ; life_cost = 0
               ; self_damage = 0
               ; sacrifice_self = false
               ; tap_self = true
               }
             :: !modes;
        (* Imprisoned in the Moon grants {T}: Add {C} *)
        if ev.extra_mana_ability_colorless
        then
          modes
          := Produce_choice
               { options = [ Colorless ]
               ; amount = 1
               ; life_cost = 0
               ; self_damage = 0
               ; sacrifice_self = false
               ; tap_self = true
               }
             :: !modes;
        (* Treasure token *)
        if List.mem ev.subtypes Subtype.Treasure ~equal:Subtype.equal
        then
          modes
          := Produce_choice
               { options = List.map Card.Color.all ~f:(fun c -> Mana_symbol.Color c)
               ; amount = 1
               ; life_cost = 0
               ; self_damage = 0
               ; sacrifice_self = true
               ; tap_self = true
               }
             :: !modes);
      (* Card's own mana abilities (only if abilities were NOT removed by Layer 4/6!) *)
      if not ev.abilities_removed
      then (
        let def = lookup_def t (Cr_object.current_face obj) in
        Option.iter (counter_mana_ability def) ~f:(fun (kind, count, symbol, amount) ->
          if Cr_object.counter_count obj kind >= count then
            modes := Produce_choice
              { options = [ symbol ]; amount; life_cost = 0; self_damage = 0
              ; sacrifice_self = false; tap_self = false } :: !modes);
        List.iter def.mana_abilities ~f:(fun spec ->
          match spec with
          | Vivi_power_mana ->
            (* {0}: does not require tapping, works even when Vivi is tapped or summoning sick *)
            let pow = Evaluated_characteristics.effective_power ev in
            if Seat.equal seat t.active_seat && obj.activated_this_turn = 0 && pow > 0
            then
              modes
              := Produce_choice
                   { options = [ Color U; Color R ]
                   ; amount = pow
                   ; life_cost = 0
                   ; self_damage = 0
                   ; sacrifice_self = false
                   ; tap_self = false
                   }
                 :: !modes
          | _ when obj.tapped || (Evaluated_characteristics.is_creature ev
                                   && obj.summoning_sick && not (Evaluated_characteristics.has_keyword ev Haste)) -> ()
          | Simple_colors cols ->
            modes
            := Produce_choice
                 { options = List.map cols ~f:(fun c -> Mana_symbol.Color c)
                 ; amount = 1
                 ; life_cost = 0
                 ; self_damage = 0
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: !modes
          | Colorless { amount; self_damage } ->
            modes
            := Produce_choice
                 { options = [ Colorless ]
                 ; amount
                 ; life_cost = 0
                 ; self_damage
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: !modes
          | Pain cols ->
            modes
            := Produce_choice
                 { options = [ Colorless ]
                 ; amount = 1
                 ; life_cost = 0
                 ; self_damage = 0
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: Produce_choice
                    { options = List.map cols ~f:(fun c -> Mana_symbol.Color c)
                    ; amount = 1
                    ; life_cost = 0
                    ; self_damage = 1
                    ; sacrifice_self = false
                    ; tap_self = true
                    }
               :: !modes
          | Horizon cols ->
            modes
            := Produce_choice
                 { options = List.map cols ~f:(fun c -> Mana_symbol.Color c)
                 ; amount = 1
                 ; life_cost = 1
                 ; self_damage = 0
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: !modes
          | (Fixed_pair (first, second) | Signet (first, second)) as pair ->
            let activation_generic = match pair with Signet _ -> 1 | _ -> 0 in
            modes
            := Produce_pair { first; second; activation_generic; tap_self = true }
               :: !modes
          | Filter (c1, c2) ->
            modes
            := Produce_choice
                 { options = [ Colorless ]
                 ; amount = 1
                 ; life_cost = 0
                 ; self_damage = 0
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: Filter_pair { color_a = c1; color_b = c2; tap_self = true }
               :: !modes
          | Command_tower ->
            if not (List.is_empty p.commander_colors)
            then
              modes
              := Produce_choice
                   { options = List.map p.commander_colors ~f:(fun c -> Mana_symbol.Color c)
                   ; amount = 1
                   ; life_cost = 0
                   ; self_damage = 0
                   ; sacrifice_self = false
                   ; tap_self = true
                   }
                 :: !modes
          | Exotic_orchard ->
            let cols = force opp_colors in
            if not (List.is_empty cols)
            then
              modes
              := Produce_choice
                   { options = List.map cols ~f:(fun c -> Mana_symbol.Color c)
                   ; amount = 1
                   ; life_cost = 0
                   ; self_damage = 0
                   ; sacrifice_self = false
                   ; tap_self = true
                   }
                 :: !modes
          | Any_color | Forbidden_orchard ->
            modes
            := Produce_choice
                 { options = List.map Card.Color.all ~f:(fun c -> Mana_symbol.Color c)
                 ; amount = 1
                 ; life_cost = 0
                 ; self_damage = 0
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: !modes
          | Verge { always; conditional; requires } ->
            let opts =
              if List.exists requires ~f:controls_basic
              then [ Mana_symbol.Color always; Color conditional ]
              else [ Color always ]
            in
            modes
            := Produce_choice
                 { options = opts
                 ; amount = 1
                 ; life_cost = 0
                 ; self_damage = 0
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: !modes
          | Tainted { colors; requires } ->
            let opts =
              if controls_basic requires
              then
                Mana_symbol.Colorless :: List.map colors ~f:(fun c -> Mana_symbol.Color c)
              else [ Colorless ]
            in
            modes
            := Produce_choice
                 { options = opts
                 ; amount = 1
                 ; life_cost = 0
                 ; self_damage = 0
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: !modes
          | River_of_tears ->
            let col = river_of_tears_color t ev.controller in
            modes
            := Produce_choice
                 { options = [ Color col ]
                 ; amount = 1
                 ; life_cost = 0
                 ; self_damage = 0
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: !modes
          | Spire_of_industry ->
            modes
            := Produce_choice
                 { options = [ Colorless ]
                 ; amount = 1
                 ; life_cost = 0
                 ; self_damage = 0
                 ; sacrifice_self = false
                 ; tap_self = true
                 }
               :: !modes;
            if controls_artifact
            then
              modes
              := Produce_choice
                   { options = List.map Card.Color.all ~f:(fun c -> Mana_symbol.Color c)
                   ; amount = 1
                   ; life_cost = 1
                   ; self_damage = 0
                   ; sacrifice_self = false
                   ; tap_self = true
                   }
                 :: !modes
          | Treasure_sac ->
            modes
            := Produce_choice
                 { options = List.map Card.Color.all ~f:(fun c -> Mana_symbol.Color c)
                 ; amount = 1
                 ; life_cost = 0
                 ; self_damage = 0
                 ; sacrifice_self = true
                 ; tap_self = true
                 }
               :: !modes
          | Colored_amount { colors; amount; any_color; life_cost; sacrifice_self } ->
            if amount > 0
            then (
              let opts =
                if any_color
                then List.map Card.Color.all ~f:(fun c -> Mana_symbol.Color c)
                else if List.is_empty colors
                then [ Mana_symbol.Colorless ]
                else List.map colors ~f:(fun c -> Mana_symbol.Color c)
              in
              modes
              := Produce_choice
                   { options = opts
                   ; amount
                   ; life_cost = Int.max 0 life_cost
                   ; self_damage = 0
                   ; sacrifice_self
                   ; tap_self = true
                   }
                 :: !modes)));
      (* CR 302.6: A creature cannot activate a {T} mana ability while summoning sick
         unless it has Haste. *)
      let can_tap_for_mana =
        (not (Evaluated_characteristics.is_creature ev))
        || (not obj.summoning_sick)
        || Evaluated_characteristics.has_keyword ev Haste
      in
      let final_modes =
        if can_tap_for_mana
        then !modes
        else
          List.filter !modes ~f:(function
            | Cr_mana.Mana_mode.Produce_choice { tap_self; _ }
            | Produce_pair { tap_self; _ }
            | Filter_pair { tap_self; _ } -> not tap_self)
      in
      (* CR 302.6: Urza's "Tap an untapped artifact you control" does not use the
         {T} symbol, so summoning-sick artifact creatures can still tap for {U}. *)
      let final_modes =
        if (not obj.tapped) && has_urza && Evaluated_characteristics.is_artifact ev
        then
          Cr_mana.Mana_mode.Produce_choice
            { options = [ Color U ]
            ; amount = 1
            ; life_cost = 0
            ; self_damage = 0
            ; sacrifice_self = false
            ; tap_self = true
            }
          :: final_modes
        else final_modes
      in
      if List.is_empty final_modes
      then None
      else
        Some
          ({ Cr_mana.Mana_source.source_id = id; name = ev.name; modes = final_modes }
           : Cr_mana.Mana_source.t)
    | _ -> None))
;;

(* ========================================================================= *)
(* Permanent Type Guards (Planeswalker Synthetic Types) & Target Enumeration *)
(* ========================================================================= *)

let is_planeswalker_obj t (obj : Cr_object.t) =
  (lookup_def t (Cr_object.current_face obj)).is_planeswalker
;;

let has_added_card_type t (obj : Cr_object.t) (ct : Card.Card_type.t) =
  List.exists t.active_effects ~f:(fun eff ->
    is_effect_currently_active t eff
    &&
    match eff.filter, eff.modification with
    | Specific id, Add_type added
      when Ids.Card_instance_id.equal id obj.id && Card.Card_type.equal added ct -> true
    | _ -> false)
;;

let is_artifact_permanent t (obj : Cr_object.t) (ev : Evaluated_characteristics.t) =
  Evaluated_characteristics.is_artifact ev
  && ((not (is_planeswalker_obj t obj)) || has_added_card_type t obj Artifact)
;;

let is_enchantment_permanent t (obj : Cr_object.t) (ev : Evaluated_characteristics.t) =
  Evaluated_characteristics.is_enchantment ev
  && ((not (is_planeswalker_obj t obj)) || has_added_card_type t obj Enchantment)
;;

let permanent_has_card_type
  t
  (obj : Cr_object.t)
  (ev : Evaluated_characteristics.t)
  (ct : Card.Card_type.t)
  =
  match ct with
  | Artifact -> is_artifact_permanent t obj ev
  | Enchantment -> is_enchantment_permanent t obj ev
  | _ -> List.mem ev.types ct ~equal:Card.Card_type.equal
;;

let can_target_permanent ~caster ~is_instant ~(ev : Evaluated_characteristics.t) =
  let is_opp = not (Seat.equal ev.controller caster) in
  if Evaluated_characteristics.has_keyword ev Shroud
     || (is_opp && Evaluated_characteristics.has_keyword ev Hexproof)
  then false
  else if is_opp
          && is_instant
          && Evaluated_characteristics.has_keyword ev Hexproof_from_instants
  then false
  else true
;;

let is_gy_auto_pick_spec (spec : Target_spec.t) =
  match spec with
  | Target_gy_card
  | Target_own_gy_creature
  | Target_own_gy_artifact
  | Target_own_gy_instant_or_sorcery
  | Target_own_gy_enchantment -> true
  | _ -> false
;;

let enumerate_targets_for_spec
  t
  ~caster
  ?(is_instant = false)
  ?(exclude_id : Ids.Card_instance_id.t option)
  (spec : Target_spec.t)
  : Action.Target.t option list
  =
  let eval = evaluate_battlefield t in
  let bf_targets pred =
    List.filter_map t.battlefield ~f:(fun id ->
      let not_excluded =
        Option.value_map exclude_id ~default:true ~f:(fun ex ->
          not (Ids.Card_instance_id.equal ex id))
      in
      match find_obj t id, Map.find eval id with
      | Some obj, Some ev
        when not_excluded
             && (not obj.phased_out)
             && can_target_permanent ~caster ~is_instant ~ev
             && pred obj ev -> Some (Some (Action.Target.Permanent id))
      | _ -> None)
  in
  let opp_players =
    List.filter_map (opponents_in_game t caster) ~f:(fun opp ->
      let op = player t opp in
      if op.alive && not op.hexproof_this_turn && not op.teferis_protection_active
      then Some (Some (Action.Target.Player opp))
      else None)
  in
  let all_players =
    List.filter_map (all_seats t) ~f:(fun s ->
      let sp = player t s in
      if sp.alive
         && (Seat.equal caster s || not sp.hexproof_this_turn)
         && not sp.teferis_protection_active
      then Some (Some (Action.Target.Player s))
      else None)
  in
  let stack_targets pred =
    List.filter_map t.stack ~f:(fun item ->
      match item.kind with
      | Spell { obj_id; _ } ->
        let obj = obj_exn t obj_id in
        if pred item (Cr_object.current_face obj)
        then Some (Some (Action.Target.Stack_item item.stack_id))
        else None
      | Triggered _ | Activated _ -> None)
  in
  match spec with
  | No_target -> [ None ]
  | Opponent_player -> opp_players
  | Any_player -> all_players
  | Any_target ->
    (* Offer ALL legal targets: opposing creatures/PWs, opposing players, own creatures/PWs, self *)
    let opp_creatures =
      bf_targets (fun obj ev ->
        (not (Seat.equal ev.controller caster))
        && (Evaluated_characteristics.is_creature ev || is_planeswalker_obj t obj))
    in
    let own_creatures =
      bf_targets (fun obj ev ->
        Seat.equal ev.controller caster
        && (Evaluated_characteristics.is_creature ev || is_planeswalker_obj t obj))
    in
    let self_player =
      if (player t caster).alive && not (player t caster).teferis_protection_active
      then [ Some (Action.Target.Player caster) ]
      else []
    in
    opp_creatures @ opp_players @ own_creatures @ self_player
  | Any_target_dealt_damage_this_turn ->
    let dmg_permanents =
      bf_targets (fun obj ev ->
        (Evaluated_characteristics.is_creature ev || is_planeswalker_obj t obj)
        && obj.dealt_damage_this_turn)
    in
    let dmg_players =
      List.filter all_players ~f:(function
        | Some (Player s) -> (player t s).dealt_damage_this_turn
        | _ -> false)
    in
    dmg_permanents @ dmg_players
  | Target_creature -> bf_targets (fun _ ev -> Evaluated_characteristics.is_creature ev)
  | Target_opponent_creature ->
    bf_targets (fun _ ev ->
      (not (Seat.equal ev.controller caster)) && Evaluated_characteristics.is_creature ev)
  | Target_own_creature ->
    bf_targets (fun _ ev ->
      Seat.equal ev.controller caster && Evaluated_characteristics.is_creature ev)
  | Target_nonartifact_creature ->
    bf_targets (fun obj ev ->
      Evaluated_characteristics.is_creature ev && not (is_artifact_permanent t obj ev))
  | Target_nonblack_creature ->
    bf_targets (fun _ ev ->
      Evaluated_characteristics.is_creature ev
      && not (List.mem ev.colors Card.Color.B ~equal:Card.Color.equal))
  | Target_creature_with_defender ->
    bf_targets (fun _ ev ->
      Evaluated_characteristics.is_creature ev
      && Evaluated_characteristics.has_keyword ev Defender)
  | Target_tapped_creature ->
    bf_targets (fun obj ev -> Evaluated_characteristics.is_creature ev && obj.tapped)
  | Target_artifact -> bf_targets (fun obj ev -> is_artifact_permanent t obj ev)
  | Target_enchantment -> bf_targets (fun obj ev -> is_enchantment_permanent t obj ev)
  | Target_land -> bf_targets (fun _ ev -> Evaluated_characteristics.is_land ev)
  | Target_planeswalker -> bf_targets (fun obj _ -> is_planeswalker_obj t obj)
  | Target_artifact_creature_enchantment_or_planeswalker ->
    bf_targets (fun obj ev ->
      is_artifact_permanent t obj ev
      || Evaluated_characteristics.is_creature ev
      || is_enchantment_permanent t obj ev
      || is_planeswalker_obj t obj)
  | Target_artifact_or_creature ->
    bf_targets (fun obj ev ->
      is_artifact_permanent t obj ev || Evaluated_characteristics.is_creature ev)
  | Target_artifact_or_enchantment ->
    bf_targets (fun obj ev ->
      is_artifact_permanent t obj ev || is_enchantment_permanent t obj ev)
  | Target_opponent_artifact_or_enchantment ->
    bf_targets (fun obj ev ->
      (not (Seat.equal ev.controller caster))
      && (is_artifact_permanent t obj ev || is_enchantment_permanent t obj ev))
  | Target_creature_or_enchantment ->
    bf_targets (fun obj ev ->
      Evaluated_characteristics.is_creature ev || is_enchantment_permanent t obj ev)
  | Target_permanent -> bf_targets (fun _ _ -> true)
  | Target_nonland_permanent ->
    bf_targets (fun _ ev -> not (Evaluated_characteristics.is_land ev))
  | Target_opponent_nonland_permanent ->
    bf_targets (fun _ ev ->
      (not (Seat.equal ev.controller caster))
      && not (Evaluated_characteristics.is_land ev))
  | Target_own_permanent -> bf_targets (fun _ ev -> Seat.equal ev.controller caster)
  | Target_own_nonland_permanent ->
    bf_targets (fun _ ev ->
      Seat.equal ev.controller caster && not (Evaluated_characteristics.is_land ev))
  | Target_other_own_permanent -> bf_targets (fun _ ev -> Seat.equal ev.controller caster)
  | Target_own_artifact_creature_or_land ->
    bf_targets (fun obj ev ->
      Seat.equal ev.controller caster
      && (is_artifact_permanent t obj ev
          || Evaluated_characteristics.is_creature ev
          || Evaluated_characteristics.is_land ev))
  | Target_monocolored_permanent -> bf_targets (fun _ ev -> List.length ev.colors = 1)
  | Target_permanent_mv_ge_4 -> bf_targets (fun _ ev -> ev.mana_value >= 4)
  | Target_permanent_owned_not_controlled ->
    bf_targets (fun _ ev ->
      Seat.equal ev.owner caster && not (Seat.equal ev.controller caster))
  | Target_creature_or_planeswalker ->
    bf_targets (fun obj ev ->
      Evaluated_characteristics.is_creature ev || is_planeswalker_obj t obj)
  | Target_creature_land_or_planeswalker ->
    bf_targets (fun obj ev ->
      Evaluated_characteristics.is_creature ev
      || Evaluated_characteristics.is_land ev
      || is_planeswalker_obj t obj)
  | Target_single_target_spell_or_ability ->
    List.filter_map t.stack ~f:(fun item ->
      (* CR 115.9a counts announced targets, including any now illegal. *)
      if Option.is_some item.target && List.is_empty (additional_targets item.choice)
      then Some (Some (Action.Target.Stack_item item.stack_id))
      else None)
  | Target_spell -> stack_targets (fun _ _ -> true)
  | Target_noncreature_spell ->
    stack_targets (fun _ face -> not (Card.Oracle_card.is_creature face))
  | Target_enchantment_instant_or_sorcery_spell ->
    stack_targets (fun _ face ->
      (List.mem face.types Enchantment ~equal:Card.Card_type.equal
       && not (lookup_def t face).is_planeswalker)
      || List.mem face.types Instant ~equal:Card.Card_type.equal
      || List.mem face.types Sorcery ~equal:Card.Card_type.equal)
  | Target_spell_or_opponent_nonland ->
    stack_targets (fun _ _ -> true)
    @ bf_targets (fun _ ev ->
      (not (Seat.equal ev.controller caster))
      && not (Evaluated_characteristics.is_land ev))
  | Target_spell_mv_le_gy ->
    stack_targets (fun item face ->
      Card.Oracle_card.mana_value face
      <= List.length (player t item.controller).graveyard)
  | Target_creature_mv_le_gy ->
    bf_targets (fun _ ev ->
      Evaluated_characteristics.is_creature ev
      && ev.mana_value <= List.length (player t ev.controller).graveyard)
  | Target_gy_card
  | Target_own_gy_card
  | Target_gy_creature
  | Target_own_gy_creature
  | Target_own_gy_artifact
  | Target_own_gy_instant_or_sorcery
  | Target_own_gy_enchantment ->
    let seats =
      match spec with Target_gy_card | Target_gy_creature -> all_seats t | _ -> [ caster ]
    in
    List.concat_map seats ~f:(fun seat ->
      List.filter_map (player t seat).graveyard ~f:(fun id ->
        let o = (obj_exn t id).oracle in
        let has typ = List.mem o.types typ ~equal:Card.Card_type.equal in
        let ok =
          match spec with
          | Target_gy_creature | Target_own_gy_creature -> Card.Oracle_card.is_creature o
          | Target_own_gy_artifact ->
            has Artifact && not (lookup_def t o).is_planeswalker
          | Target_own_gy_instant_or_sorcery -> has Instant || has Sorcery
          | Target_own_gy_enchantment ->
            has Enchantment && not (lookup_def t o).is_planeswalker
          | _ -> true
        in
        if ok then Some (Some (Action.Target.Permanent id)) else None))
;;

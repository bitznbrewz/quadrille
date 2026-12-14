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

let static_effects_for_object
  ~(ctx : Cr_layers.Eval_context.t)
  ~(obj : Cr_object.t)
  ~(eval_so_far : Evaluated_characteristics.t Ids.Card_instance_id.Map.t)
  : Cr_layers.Continuous_effect.t list
  =
  let def = Dsl.lookup obj.oracle in
  let ctrl =
    match Map.find eval_so_far obj.id with
    | Some e -> e.controller
    | None -> obj.controller
  in
  let count_own_artifacts () =
    Map.count eval_so_far ~f:(fun e ->
      Seat.equal e.controller ctrl && Evaluated_characteristics.is_artifact e)
  in
  let base_id = -(Ids.Card_instance_id.to_int obj.id * 1000) in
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
  (* Vow counters prevent attacking the player who placed them (here: opponents of
     controller) *)
  let from_vow =
    if Cr_object.counter_count obj Vow > 0
    then
      List.mapi (Seat.opponents ctrl) ~f:(fun i opp ->
        mk (35 + i) (Specific obj.id) (Cant_attack_seat opp))
    else []
  in
  let from_statics =
    List.concat_mapi def.statics ~f:(fun idx st ->
      let off = 40 + (idx * 5) in
      match st with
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
      | _ -> [])
  in
  from_extra_kws @ from_urza_token @ from_vow @ from_statics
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
  | Until_end_of_turn | Until_controllers_next_turn | Permanent_indefinite -> true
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
          ; controller = o.controller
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

let evaluate_battlefield t =
  let key_now = eval_cache_key_now t in
  match t.eval_cache with
  | Some (cached_key, cached_map) when equal_eval_cache_key cached_key key_now ->
    cached_map
  | _ ->
    let bf_objs = List.filter_map t.battlefield ~f:(find_obj t) in
    let active_effects = List.filter t.active_effects ~f:(is_effect_currently_active t) in
    let result =
      Cr_layers.evaluate_battlefield
        ~ctx:(eval_context t)
        ~objects:bf_objs
        ~active_effects
        ~static_effects_for:static_effects_for_object
    in
    t.eval_cache <- Some (key_now, result);
    result
;;

let has_active_static t ?controller (pred : Dsl.Static_def.t -> bool) =
  let eval = evaluate_battlefield t in
  List.exists t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev when (not obj.phased_out) && not ev.abilities_removed ->
      let ctrl_ok =
        Option.value_map controller ~default:true ~f:(fun c -> Seat.equal ev.controller c)
      in
      ctrl_ok && List.exists (Dsl.lookup obj.oracle).statics ~f:pred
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

let collect_replacement_rules t ?etb_obj_id () : Cr_replacement.Rule.t list =
  let eval = evaluate_battlefield t in
  let rules = ref [] in
  let rid = ref 1 in
  let add label kind =
    let id = !rid in
    incr rid;
    rules := ({ Cr_replacement.Rule.id; label; kind } : Cr_replacement.Rule.t) :: !rules
  in
  (* Built-in game rules *)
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
  List.iter t.combat.sokrates_protected ~f:(fun (obj_id, ctrl) ->
    add
      "Sokratic Dialogue"
      (Prevent_combat_damage_from_object_and_draw { obj_id; controller = ctrl }));
  (* Battlefield permanent replacement effects *)
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev when (not obj.phased_out) && not ev.abilities_removed ->
      let def = Dsl.lookup obj.oracle in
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
  (* Per-object exile-instead-of-GY (Flashback / Torrential Gearhulk) *)
  (* @deterministic-order-ok: sorted by Card_instance_id below *)
  Hashtbl.fold t.objects ~init:[] ~f:(fun ~key:_ ~data:obj acc ->
    if obj.exile_instead_of_gy then obj :: acc else acc)
  |> List.sort ~compare:(fun a b -> Ids.Card_instance_id.compare a.id b.id)
  |> List.iter ~f:(fun obj ->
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
        let def = Dsl.lookup obj.oracle in
        List.iter def.statics ~f:(function
          | Enters_with_counters (kind, count) ->
            add
              (obj.oracle.name ^ " enters with counters")
              (Self_enters_with_counters { obj_id = eid; kind; count })
          | Enters_under_opp_control ->
            let opp =
              List.find (opponents_in_game t obj.controller) ~f:(fun s ->
                (player t s).alive)
              |> Option.value ~default:obj.controller
            in
            add
              (obj.oracle.name ^ " enters under opponent's control")
              (Self_enters_under_opponent_control { obj_id = eid; new_controller = opp })
          | _ -> ())));
  List.rev !rules
;;

(* ========================================================================= *)
(* Mana Sources & Exact Payment Solver Integration *)
(* ========================================================================= *)

let opponent_land_colors t seat =
  let eval = evaluate_battlefield t in
  let cols = ref [] in
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev
      when (not obj.phased_out)
           && (not (Seat.equal ev.controller seat))
           && Evaluated_characteristics.is_land ev ->
      List.iter ev.subtypes ~f:(function
        | Subtype.Basic blt -> cols := Basic_land_type.color blt :: !cols
        | _ -> ());
      if not ev.abilities_removed
      then (
        let def = Dsl.lookup obj.oracle in
        List.iter def.mana_abilities ~f:(function
          | Simple_colors cs | Pain cs | Horizon cs -> cols := cs @ !cols
          | Signet (c1, c2) | Filter (c1, c2) -> cols := c1 :: c2 :: !cols
          | Verge { always; conditional; _ } -> cols := always :: conditional :: !cols
          | Tainted { colors; _ } -> cols := colors @ !cols
          | River_of_tears -> cols := Card.Color.U :: Card.Color.B :: !cols
          | Any_color | Forbidden_orchard | Spire_of_industry ->
            cols := Card.Color.all @ !cols
          | Command_tower -> cols := (player t ev.controller).commander_colors @ !cols
          | _ -> ()))
    | _ -> ());
  List.dedup_and_sort !cols ~compare:Card.Color.compare
;;

let untapped_mana_sources t seat : Cr_mana.Mana_source.t list =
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
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev
      when (not obj.phased_out) && (not obj.tapped) && Seat.equal ev.controller seat ->
      let modes = ref [] in
      (* Basic land subtypes always grant their intrinsic mana ability (e.g., Blood Moon /
         Urborg!) *)
      let basic_cols =
        List.filter_map ev.subtypes ~f:(function
          | Subtype.Basic blt -> Some (Mana_symbol.Color (Basic_land_type.color blt))
          | _ -> None)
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
           :: !modes;
      (* Urza: tap any untapped artifact for {U} *)
      if has_urza && Evaluated_characteristics.is_artifact ev
      then
        modes
        := Produce_choice
             { options = [ Color U ]
             ; amount = 1
             ; life_cost = 0
             ; self_damage = 0
             ; sacrifice_self = false
             ; tap_self = true
             }
           :: !modes;
      (* Card's own mana abilities (only if abilities were NOT removed by Layer 4/6!) *)
      if not ev.abilities_removed
      then (
        let def = Dsl.lookup obj.oracle in
        List.iter def.mana_abilities ~f:(function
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
          | Signet (c1, c2) ->
            modes
            := Produce_pair
                 { first = c1; second = c2; activation_generic = 1; tap_self = true }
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
            let opts =
              if List.is_empty p.commander_colors
              then [ Mana_symbol.Colorless ]
              else List.map p.commander_colors ~f:(fun c -> Mana_symbol.Color c)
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
            let col =
              if t.lands_played_this_turn > 0 then Card.Color.B else Card.Color.U
            in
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
          | Moonsnare_tap_other ->
            let has_other =
              Map.existsi eval ~f:(fun ~key:oid ~data:oev ->
                (not (Ids.Card_instance_id.equal oid id))
                && Seat.equal oev.controller seat
                && (not (obj_exn t oid).tapped)
                && (Evaluated_characteristics.is_artifact oev
                    || Evaluated_characteristics.is_creature oev))
            in
            if has_other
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
                 :: !modes
          | Vivi_power_mana ->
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
                 :: !modes));
      if List.is_empty !modes
      then None
      else
        Some
          ({ Cr_mana.Mana_source.source_id = id; name = ev.name; modes = !modes }
           : Cr_mana.Mana_source.t)
    | _ -> None)
;;

open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state
module Dsl = Cr_card_dsl

(* ========================================================================= *)
(* CR 613 Continuous Effects Layer Evaluation *)
(* ========================================================================= *)

(* CR 302.6, 702.10. Check the current type and abilities at the time
   of attack or activation. Haste does not change the control history. *)
let summoning_sick (obj : Cr_object.t) ev =
  obj.summoning_sick
  && Evaluated_characteristics.is_creature ev
  && not (Evaluated_characteristics.has_keyword ev Haste)
;;

let is_combat_attack_phase (phase : Phase.t) =
  match phase with
  | Declare_attackers | Declare_blockers | Combat_damage | End_combat -> true
  | _ -> false
;;

let attacking t id =
  is_combat_attack_phase t.phase
  && List.exists t.combat.attacks ~f:(fun attack -> Ids.Card_instance_id.equal id attack.attacker)
;;

let continuous_grant_of_static = function
  | Dsl.Static_def.Continuous_grant g -> Some g
  | Cost_modifier _
  | Grant_cast_keyword _
  | Entry _
  | Additional_spell_triggers _
  | Mana_rule _
  | Opening_hand_battlefield
  | Max_hand_size _
  | Look_at_library_top _
  | Play_from_top _
  | Attack_tax _
  | Cant_be_countered _
  | Channel_reduction _
  | Untap_on_others_steps _
  | Combat_requirement _
  | Replace_tokens _
  | Activation_cost_modifier _
  | Sacrifice_when_unattached
  | Extra_modes_with_commander
  | Replace _
  | Skip_opp_extra_turns
  | Doesnt_untap_in_untap_step
  | Replace_graveyard_with_exile
  | Additional_land_drops _
  | Saga_chapters _
  | Special _ -> None
;;

let static_condition (ctx : Eval_filter.context) ~value (cond : Dsl.Static_condition.t) =
  let source f = Option.exists ctx.source ~f in
  match cond with
  | Always -> true
  | Your_turn -> Seat.equal ctx.world.active ctx.controller
  | Untapped -> source (fun o -> not o.tapped)
  | Attached -> source (fun o -> Option.is_some o.attached_to)
  | Paired -> source (fun o -> Option.is_some o.paired_with)
  | Compare (a, op, b) -> Eval_filter.compare_int (value a) op (value b)
;;

let rec filter_world_for_bf t ~bf_lazy : Eval_filter.world =
  let n_players = Array.length t.players in
  let make_world ~graveyard : Eval_filter.world =
    let gy_index_cache = lazy (Array.create ~len:n_players None) in
    let graveyard_entry seat id =
      let cache = Lazy.force gy_index_cache in
      let idx = Seat.to_int seat in
      let tbl =
        match cache.(idx) with
        | Some tbl -> tbl
        | None ->
          let entries = graveyard seat in
          let tbl = Ids.Card_instance_id.Table.create ~size:(List.length entries) () in
          List.iter entries ~f:(fun (((obj : Cr_object.t), _) as entry) ->
            Hashtbl.set tbl ~key:obj.id ~data:entry);
          cache.(idx) <- Some tbl;
          tbl
      in
      Hashtbl.find tbl id
    in
    { active = t.active_seat
    ; all_seats = all_seats t
    ; in_game = still_playing t
    ; life_lost = (fun s -> (player t s).life_lost_this_turn)
    ; life_gained = (fun s -> (player t s).life_gained_this_turn)
    ; draws = (fun s -> (player t s).cards_drawn_this_turn)
    ; casts = (fun s -> (player t s).spells_cast_this_turn)
    ; instants_sorceries = (fun s -> (player t s).instants_sorceries_cast)
    ; visits = (fun s -> (player t s).visits_this_turn)
    ; level = (fun stamp -> Option.value (Map.find t.permanent_levels stamp) ~default:1)
    ; phased_by =
        (fun source victim ->
          Option.exists (Map.find t.phased_pairs source) ~f:(fun ids -> Set.mem ids victim))
    ; rad = (fun s -> (player t s).rad_counters)
    ; experience = (fun s -> (player t s).experience_counters)
    ; life = (fun s -> (player t s).life)
    ; hand_size = (fun s -> List.length (player t s).hand)
    ; library_size = (fun s -> List.length (player t s).library)
    ; graveyard_size = (fun s -> List.length (player t s).graveyard)
    ; graveyard
    ; graveyard_entry
    ; count_graveyard_cache = lazy (Hashtbl.Poly.create ~size:8 ())
    ; commander_casts =
        (fun s ->
          Map.fold (player t s).commander_casts ~init:0 ~f:(fun ~key:_ ~data n -> n + data))
    ; creatures_died = t.creatures_died_this_turn
    ; noncombat_damage = (fun s -> (player t s).noncombat_damage_dealt_to_opps_this_turn)
    ; player_dealt_damage = (fun s -> (player t s).dealt_damage_this_turn)
    ; damaged_by =
        (fun source victim ->
          Option.exists (Map.find t.damage_pairs_this_turn source) ~f:(fun ids ->
            Set.mem ids victim))
    ; attacking = attacking t
    ; battlefield = bf_lazy
    ; with_battlefield = (fun new_bf_lazy -> filter_world_for_bf t ~bf_lazy:new_bf_lazy)
    }
  in
  (* Iterative fixed-point graveyard CDA resolution against this exact layer's [bf_lazy]:
     1. Run a global fixed-point pass up to [total_distinct_cda_names + 1] iterations so
        arbitrary acyclic chains (including compound cross-seat chains like A0 -> B1 -> C0)
        converge to their exact unique fixed point.
     2. Only when a genuine cyclic/oscillating CDA prevents global convergence, fall back
        per-seat: stabilized seats keep their converged values while oscillating seats run
        their own seat-local iteration budget [distinct_in_seat + 1] so unrelated CDAs in
        other seats never perturb an oscillating CDA. *)
  let resolved_all_gy =
    lazy
      (let raw_arr =
         Array.init n_players ~f:(fun idx ->
           List.map t.players.(idx).graveyard ~f:(fun id ->
             let obj = obj_exn t id in
             obj, Cr_layers.outside_battlefield ~extra_defs:t.extra_defs obj))
       in
       let distinct_cda_count entries =
         List.fold
           entries
           ~init:String.Set.empty
           ~f:(fun acc (_, (ev : Evaluated_characteristics.t)) ->
             let def =
               Dsl.rules_for_face
                 ~legacy_pre_track_b:t.legacy_pre_track_b_rules
                 ~extra_defs:t.extra_defs
                 ev.face
             in
             match Dsl.Static_def.self_cda_pt def.statics with
             | Some _ -> Set.add acc ev.name
             | None -> acc)
         |> Set.length
       in
       let step_entries ~world entries =
         let seat_changed = ref false in
         let next_entries =
           List.map entries ~f:(fun ((obj : Cr_object.t), (ev : Evaluated_characteristics.t)) ->
             let def =
               Dsl.rules_for_face
                 ~legacy_pre_track_b:t.legacy_pre_track_b_rules
                 ~extra_defs:t.extra_defs
                 ev.face
             in
             let updated =
               List.fold def.statics ~init:ev ~f:(fun acc static_def ->
                 match continuous_grant_of_static static_def with
                 | Some { cond; filter = Self; mods } ->
                   let cda_ctx : Eval_filter.context =
                     { world
                     ; controller = obj.owner
                     ; source = Some obj
                     ; affected = None
                     ; x = 0
                     ; trigger_amount = 0
                     }
                   in
                   let value q = Eval_filter.quantity cda_ctx ~controller:obj.owner q in
                   if not (static_condition cda_ctx ~value cond)
                   then acc
                   else
                     List.fold mods ~init:acc ~f:(fun acc2 -> function
                       | Set_cda_pt (pq, tq) ->
                         let p = Some (value pq)
                         and tg = Some (value tq) in
                         { acc2 with
                           base_power = p
                         ; base_toughness = tg
                         ; power = p
                         ; toughness = tg
                         }
                       | Add_legendary
                       | Remove_legendary
                       | Add_type _
                       | Add_subtype _
                       | Set_types_and_subtypes _
                       | Become_basic_land _
                       | Add_basic_land_type _
                       | Set_colors _
                       | Add_color _
                       | Remove_all_abilities
                       | Add_keyword _
                       | Grant_ability _
                       | Restrict _
                       | Cant_block
                       | Set_base_stat _
                       | Set_base_pt _
                       | Modify_pt _
                       | Switch_pt -> acc2)
                 | Some _ | None -> acc)
             in
             if not
                  (Option.equal Int.equal ev.power updated.power
                   && Option.equal Int.equal ev.toughness updated.toughness)
             then seat_changed := true;
             obj, updated)
         in
         next_entries, !seat_changed
       in
       let per_seat_distinct = Array.map raw_arr ~f:distinct_cda_count in
       let total_distinct = Array.fold per_seat_distinct ~init:0 ~f:( + ) in
       if total_distinct = 0
       then raw_arr
       else (
         let max_iters = total_distinct + 1 in
         let cur = ref raw_arr in
         let iter = ref 0 in
         let changed = ref true in
         let last_seat_changed = Array.create ~len:n_players false in
         while !changed && !iter < max_iters do
           changed := false;
           let prev_arr = !cur in
           let prev_world = make_world ~graveyard:(fun s -> prev_arr.(Seat.to_int s)) in
           let next_arr =
             Array.mapi prev_arr ~f:(fun idx entries ->
               if per_seat_distinct.(idx) = 0
               then (
                 last_seat_changed.(idx) <- false;
                 entries)
               else (
                 let next_entries, sc = step_entries ~world:prev_world entries in
                 last_seat_changed.(idx) <- sc;
                 if sc then changed := true;
                 next_entries))
           in
           cur := next_arr;
           incr iter
         done;
         if not !changed
         then !cur
         else (
           (* Non-convergent cycle present: run an observation window to distinguish
              provably stabilized cards (including cross-seat acyclic chains such as
              A0 -> B1 -> C0) from truly oscillating cards. Keep every stabilized card
              at its converged value, and evaluate only the oscillating cards of each
              seat under that seat's own deterministic budget
              [unstable_distinct + 1] (Review #11 P2 #3). *)
           let unstable = ref Ids.Card_instance_id.Set.empty in
           let obs_cur = ref !cur in
           for _ = 1 to max_iters do
             let prev_arr = !obs_cur in
             let prev_world = make_world ~graveyard:(fun s -> prev_arr.(Seat.to_int s)) in
             let next_arr =
               Array.mapi prev_arr ~f:(fun idx entries ->
                 if per_seat_distinct.(idx) = 0
                 then entries
                 else (
                   let next_entries, _ = step_entries ~world:prev_world entries in
                   List.iter2_exn entries next_entries ~f:(fun (obj, ev1) (_, ev2) ->
                     if not
                          (Option.equal Int.equal ev1.power ev2.power
                           && Option.equal Int.equal ev1.toughness ev2.toughness)
                     then unstable := Set.add !unstable obj.id);
                   next_entries))
             in
             obs_cur := next_arr
           done;
           let unstable_ids = !unstable in
           let converged = !obs_cur in
           let seed_for_seat idx =
             List.map2_exn raw_arr.(idx) converged.(idx) ~f:(fun raw_e conv_e ->
               if Set.mem unstable_ids (fst raw_e).id then raw_e else conv_e)
           in
           let seeded_arr = Array.init n_players ~f:seed_for_seat in
           Array.mapi converged ~f:(fun idx conv_entries ->
             let unstable_distinct =
               List.fold
                 raw_arr.(idx)
                 ~init:String.Set.empty
                 ~f:(fun acc (obj, ev) ->
                   if Set.mem unstable_ids obj.id then Set.add acc ev.name else acc)
               |> Set.length
             in
             if unstable_distinct = 0
             then conv_entries
             else (
               let seat_max = unstable_distinct + 1 in
               let s_cur = ref seeded_arr.(idx) in
               let s_iter = ref 0 in
               let s_changed = ref true in
               while !s_changed && !s_iter < seat_max do
                 let prev_entries = !s_cur in
                 let world =
                   make_world ~graveyard:(fun s ->
                     let s_idx = Seat.to_int s in
                     if s_idx = idx then prev_entries else seeded_arr.(s_idx))
                 in
                 let stepped, _ = step_entries ~world prev_entries in
                 let next_entries, sc =
                   List.fold_right
                     (List.zip_exn prev_entries stepped)
                     ~init:([], false)
                     ~f:(fun ((obj, prev_ev), (_, step_ev)) (acc, chg) ->
                       if not (Set.mem unstable_ids obj.id)
                       then (obj, prev_ev) :: acc, chg
                       else (
                         let diff =
                           not
                             (Option.equal Int.equal prev_ev.power step_ev.power
                              && Option.equal Int.equal prev_ev.toughness step_ev.toughness)
                         in
                         (obj, step_ev) :: acc, chg || diff))
                 in
                 s_cur := next_entries;
                 s_changed := sc;
                 incr s_iter
               done;
               !s_cur)))))
  in
  make_world ~graveyard:(fun s -> (Lazy.force resolved_all_gy).(Seat.to_int s))
;;

let filter_world t eval =
  let bf_lazy =
    lazy (Map.to_alist eval |> List.map ~f:(fun (id, ev) -> obj_exn t id, ev))
  in
  filter_world_for_bf t ~bf_lazy
;;

let filter_context ?source ?affected ?(x = 0) ?(trigger_amount = 0) t ~eval ~controller
  : Eval_filter.context
  =
  { world = filter_world t eval
  ; controller
  ; source
  ; affected
  ; x
  ; trigger_amount
  }
;;

(* CR 608.2h. A filter on a pending ability can still refer to the
   owner, counters and attachments of its departed source. Use the same
   visit for damage packets, announcement and target rechecks. *)
let filter_source t (source : ability_source) =
  let obj = obj_exn t source.source_id in
  let same_visit link =
    Option.bind link ~f:(fun (id, stamp) ->
      Option.some_if (Timestamp.equal (obj_exn t id).timestamp stamp) id)
  in
  match last_known t source with
  | Some info ->
    { obj with timestamp = source.source_timestamp; zone = Battlefield
             ; tapped = info.tapped; counters = info.counters
             ; dealt_damage_this_turn = info.dealt_damage_this_turn
             ; attached_to = same_visit info.was_attached_to
             ; paired_with = same_visit info.was_paired_with }
  | None when same_source_object t source -> obj
  | None ->
    (* A Channel or graveyard activation may have left its original
       zone as a cost. Don't inherit a later visit's counters or links. *)
    { obj with timestamp = source.source_timestamp; zone = Outside_game
             ; counters = Counter_kind.Map.empty; tapped = false
             ; dealt_damage_this_turn = false; attached_to = None; paired_with = None }
;;

let eval_context t eval : Cr_layers.Eval_context.t =
  { active_seat = t.active_seat; world = filter_world t eval; extra_defs = t.extra_defs }
;;

(* Only the layer-1 face supplies rules. A name change has no bearing
   on those rules and a blanked permanent has no intrinsic abilities. *)
let active_rules t (ev : Evaluated_characteristics.t) =
  if ev.abilities_removed
  then Dsl.Card_def.default ~name:ev.name ~coverage:Full
  else Dsl.rules_for_face ~legacy_pre_track_b:t.legacy_pre_track_b_rules ~extra_defs:t.extra_defs ev.face
;;

let has_static t ev ability =
  List.mem (active_rules t ev).statics ability ~equal:Dsl.Static_def.equal
;;

let off_battlefield_face (obj : Cr_object.t) =
  if Zone.equal obj.zone Battlefield then invalid_arg "Expected a card outside the battlefield";
  Printed_characteristics.For_layers_and_view.to_oracle (Cr_object.current_face obj)
;;

(* The alternative characteristics are not an ability. Remember the face that
   created the copy in exile, even if the permanent later changes its face. *)
let prepared_spell t (obj : Cr_object.t) =
  Option.bind obj.prepared_from ~f:(fun face ->
    match (Dsl.rules_for_face ~extra_defs:t.extra_defs face).faces with
    | Prepare spell ->
      let card = Printed_characteristics.For_layers_and_view.to_oracle face in
      Some (Dsl.Face_def.alternate card Prepared_spell spell)
    | _ -> None)
;;

let prepared_spell_name t obj =
  Option.map (prepared_spell t obj) ~f:(fun face -> face.oracle.name)
;;

let turn_up_rules t (obj : Cr_object.t) =
  if obj.face_down then (Dsl.rules_for_face ~extra_defs:t.extra_defs obj.printed).faces
  else Dsl.Face_def.Single
;;

let has_reconfigure (def : Dsl.Card_def.t) =
  List.exists def.activated ~f:(fun ab -> Dsl.Effect.equal ab.body (Core (Attach_self `Reconfigure)))
;;

(* CR 301.5c, 701.3b. Whether an Equipment can attach is a separate
   check from the legality of its creature target. *)
let can_equip t eval (equipment : Cr_object.t) wearer =
  match Map.find eval equipment.id, Map.find eval wearer with
  | Some (eq : Evaluated_characteristics.t), Some creature ->
    not (Ids.Card_instance_id.equal equipment.id wearer)
    && not (Evaluated_characteristics.protected_from creature eq)
    && List.mem eq.subtypes Equipment ~equal:Subtype.equal
    && Evaluated_characteristics.is_creature creature
    && (not (Evaluated_characteristics.is_creature eq)
        || (not eq.abilities_removed && has_reconfigure (active_rules t eq)))
  | _ -> false
;;

(* Static abilities evaluate their expressions against the current layer.
   Resolving effects use the same lowering once, before adding a group of
   floating effects (CR 611.2c). *)
let concrete_mod ~value (modification : Dsl.Static_mod.t) : Cr_layers.Modification.t =
  match modification with
  | Add_legendary -> Add_legendary
  | Remove_legendary -> Remove_legendary
  | Add_type ty -> Add_type ty
  | Add_subtype ty -> Add_subtype ty
  | Set_types_and_subtypes { types; subtypes } -> Set_types_and_subtypes { types; subtypes }
  | Become_basic_land ty -> Become_basic_land ty
  | Add_basic_land_type ty -> Add_basic_land_type ty
  | Set_colors colors -> Set_colors colors
  | Add_color color -> Add_color color
  | Remove_all_abilities -> Remove_all_abilities
  | Add_keyword kw -> Add_keyword kw
  | Grant_ability ability -> Grant_ability ability
  | Restrict action -> Restrict action
  | Cant_block -> Cant_block
  | Set_cda_pt (p, t) -> Set_cda_pt (value p, value t)
  | Set_base_stat (stat, q) -> Set_base_stat (stat, value q)
  | Set_base_pt (p, t) -> Set_base_pt (value p, value t)
  | Modify_pt (p, t) -> Modify_pt (value p, value t)
  | Switch_pt -> Switch_pt
;;

let static_mod_layer (modification : Dsl.Static_mod.t) : Cr_layers.Layer.t =
  match modification with
  | Add_legendary
  | Remove_legendary
  | Add_type _
  | Add_subtype _
  | Set_types_and_subtypes _
  | Become_basic_land _
  | Add_basic_land_type _ -> L4_type
  | Set_colors _ | Add_color _ -> L5_color
  | Remove_all_abilities
  | Add_keyword _
  | Grant_ability _
  | Restrict _
  | Cant_block -> L6_ability
  | Set_cda_pt _ -> L7a_cda
  | Set_base_stat _ | Set_base_pt _ -> L7b_set_pt
  | Modify_pt _ -> L7c_modify_pt
  | Switch_pt -> L7d_switch_pt
;;

let static_layer_mask ~(obj : Cr_object.t) ~(def : Dsl.Card_def.t) : int =
  let mask = ref 0 in
  List.iter def.statics ~f:(fun st ->
    match continuous_grant_of_static st with
    | Some { mods; _ } ->
      List.iter mods ~f:(fun m -> mask := !mask lor Cr_layers.Layer.bit (static_mod_layer m))
    | None -> ());
  if Option.is_some obj.attached_to && has_reconfigure def
  then mask := !mask lor Cr_layers.Layer.bit L4_type;
  if obj.suspected then mask := !mask lor Cr_layers.Layer.bit L6_ability;
  !mask
;;

let static_effects_for_layer
  ~(ctx : Cr_layers.Eval_context.t)
  ~(obj : Cr_object.t)
  ~(def : Dsl.Card_def.t)
  ~(source : Evaluated_characteristics.t)
  ~(layer : Cr_layers.Layer.t)
  : Cr_layers.Continuous_effect.t list
  =
  let ctrl = source.controller in
  let selector : Eval_filter.context =
    { world = ctx.world
    ; controller = ctrl
    ; source = Some obj
    ; affected = None
    ; x = 0
    ; trigger_amount = 0
    }
  in
  let value q = Eval_filter.quantity selector ~controller:ctrl q in
  let base_id = -(Ids.Card_instance_id.to_int obj.id * 10000) in
  let mk offset filter modification : Cr_layers.Continuous_effect.t =
    { id = base_id + offset
    ; source_id = Some obj.id
    ; source_controller = ctrl
    ; timestamp = Cr_object.layer_timestamp obj
    ; duration = While_source_on_battlefield
    ; filter
    ; modification
    ; from_static_ability = true
    }
  in
  let acc = ref [] in
  List.iteri def.statics ~f:(fun idx st ->
    match continuous_grant_of_static st with
    | Some { cond; filter; mods }
      when List.exists mods ~f:(fun m -> Cr_layers.Layer.equal (static_mod_layer m) layer)
           && static_condition selector ~value cond ->
      List.iteri mods ~f:(fun i m ->
        if Cr_layers.Layer.equal (static_mod_layer m) layer
        then acc := mk (40 + (idx * 20) + i) filter (concrete_mod ~value m) :: !acc)
    | Some _ | None -> ());
  (* CR 701.60c. The designation persists through ability loss, but both abilities it grants can be
     removed in layer six. *)
  if Cr_layers.Layer.equal layer L6_ability && obj.suspected
  then
    acc
    := mk 32 (Specific obj.id) (Add_keyword Menace)
       :: mk 33 (Specific obj.id) Cant_block
       :: !acc;
  (* CR 702.151b. Attaching Equipment with reconfigure stops it being a creature for as long as it remains
     attached. *)
  if Cr_layers.Layer.equal layer L4_type
     && Option.is_some obj.attached_to
     && has_reconfigure def
  then (
    let types =
      List.filter source.types ~f:(function
        | Creature -> false
        | _ -> true)
    in
    let subtypes =
      List.filter source.subtypes ~f:(function
        | Creature_type _ | Artifact_creature_type _ -> false
        | _ -> true)
    in
    acc := mk 31 (Specific obj.id) (Set_types_and_subtypes { types; subtypes }) :: !acc);
  !acc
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
       Option.exists (find_obj t id) ~f:(fun obj ->
         Zone.equal obj.zone Battlefield && not obj.phased_out
         && Cr_object.counter_count obj Vow > 0)
     | _ -> true)
  | Until_end_of_turn | Until_end_of_turn_or_roll _ | Until_controllers_next_turn -> true
;;

let eval_gy_card_key_of_obj (o : Cr_object.t) : eval_gy_card_key =
  { gy_id = o.id; gy_timestamp = o.timestamp; gy_counters = o.counters }
;;

let eval_cache_key_now t : eval_cache_key =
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
          ; timestamp = Cr_object.layer_timestamp o
          ; tapped = o.tapped
          ; phased_out = o.phased_out
          ; suspected = o.suspected
          ; prepared = o.prepared
          ; attacked_this_turn = o.attacked_this_turn
          ; attached_to = o.attached_to
          ; copy_of = o.copy_of
          ; paired_with = o.paired_with
          ; counter_state = o.counters
          ; attacking = attacking t id
          ; dealt_damage = o.dealt_damage_this_turn
          })
  in
  { active_seat = t.active_seat
  ; creatures_died = t.creatures_died_this_turn
  ; player_filter_state = List.map t.seats ~f:(fun seat ->
      let p = player t seat in
      { alive = p.alive; life = p.life; hand_size = List.length p.hand
      ; library_size = List.length p.library
      ; graveyard_cards =
          List.filter_map p.graveyard ~f:(fun id ->
            Option.map (find_obj t id) ~f:eval_gy_card_key_of_obj)
      ; commander_cast_total = Map.fold p.commander_casts ~init:0 ~f:(fun ~key:_ ~data n -> n + data)
      ; dealt_damage = p.dealt_damage_this_turn
      ; noncombat_damage = p.noncombat_damage_dealt_to_opps_this_turn
      ; lost = p.life_lost_this_turn; gained = p.life_gained_this_turn
      ; draws = p.cards_drawn_this_turn; casts = p.spells_cast_this_turn
      ; instants = p.instants_sorceries_cast; experience = p.experience_counters
      ; bearer = p.ring_bearer; visits = p.visits_this_turn; rad = p.rad_counters })
  ; levels = t.permanent_levels; phase_history = t.phased_pairs
  ; damage_history = t.damage_pairs_this_turn
  ; effect_states
  ; objects
  }
;;

let evaluate_objects t objects =
  (* The emblem is independent of the bearer's abilities. Apply its supertype change in
     layer four, after copiable values are fixed. *)
  let emblems =
    List.filter_map t.seats ~f:(fun seat ->
      Option.map (player t seat).ring_bearer ~f:(fun (id, timestamp) ->
        { Cr_layers.Continuous_effect.id =
            -((Ids.Card_instance_id.to_int id * 10000) + 9900)
        ; source_id = None
        ; source_controller = seat
        ; timestamp
        ; duration = Permanent_indefinite
        ; filter = Resolved_group (Ids.Card_instance_id.Map.singleton id timestamp)
        ; modification = Add_legendary
        ; from_static_ability = false
        }))
  in
  let active_effects =
    emblems @ List.filter t.active_effects ~f:(is_effect_currently_active t)
  in
  Cr_layers.evaluate_battlefield
    ~ctx:(eval_context t Ids.Card_instance_id.Map.empty)
    ~objects
    ~active_effects
    ~static_layer_mask
    ~static_effects_for_layer
;;

let equal_bearer a b =
  phys_equal a b
  ||
  match a, b with
  | None, None -> true
  | Some (id1, ts1), Some (id2, ts2) ->
    Ids.Card_instance_id.equal id1 id2 && Timestamp.equal ts1 ts2
  | None, Some _ | Some _, None -> false
;;

let equal_card_id_opt a b =
  phys_equal a b
  ||
  match a, b with
  | None, None -> true
  | Some id1, Some id2 -> Ids.Card_instance_id.equal id1 id2
  | None, Some _ | Some _, None -> false
;;

let gy_obj_matches (o : Cr_object.t) (gk : eval_gy_card_key) =
  Zone.equal o.zone Graveyard
  && o.timestamp = gk.gy_timestamp
  && (phys_equal o.counters gk.gy_counters
      || Counter_kind.Map.equal Int.equal o.counters gk.gy_counters)
;;

let gy_matches t (p : player_state) (cached_list : Ids.Card_instance_id.t list)
    (cached_objs : (Cr_object.t * eval_gy_card_key) array)
  =
  if phys_equal p.graveyard cached_list
  then (
    let n = Array.length cached_objs in
    let rec loop j =
      if j >= n
      then true
      else (
        let o, gk = cached_objs.(j) in
        if gy_obj_matches o gk then loop (j + 1) else false)
    in
    loop 0)
  else (
    let n = Array.length cached_objs in
    let rec loop j ids =
      match ids with
      | [] -> j = n
      | id :: rest ->
        if j >= n
        then false
        else (
          let _, gk = cached_objs.(j) in
          if not (Ids.Card_instance_id.equal id gk.gy_id)
          then false
          else (
            match find_obj t id with
            | Some o when gy_obj_matches o gk -> loop (j + 1) rest
            | _ -> false))
    in
    loop 0 p.graveyard)
;;

let total_commander_casts (p : player_state) =
  Map.fold p.commander_casts ~init:0 ~f:(fun ~key:_ ~data n -> n + data)
;;

let eval_cache_matches t (entry : eval_cache_entry) =
  if not (Seat.equal t.active_seat entry.active_seat)
  then false
  else if t.creatures_died_this_turn <> entry.creatures_died
  then false
  else if not (phys_equal t.battlefield entry.battlefield_ref)
  then false
  else if not
            (phys_equal t.permanent_levels entry.levels
             || Int.Map.equal Int.equal t.permanent_levels entry.levels)
  then false
  else if not
            (phys_equal t.phased_pairs entry.phase_history
             || Int.Map.equal Int.Set.equal t.phased_pairs entry.phase_history)
  then false
  else if not
            (phys_equal t.damage_pairs_this_turn entry.damage_history
             || Int.Map.equal Int.Set.equal t.damage_pairs_this_turn entry.damage_history)
  then false
  else (
    (* Check players in-place with zero allocations *)
    let n_players = Array.length entry.seat_indices in
    let rec check_players i =
      if i >= n_players
      then true
      else (
        let p = t.players.(entry.seat_indices.(i)) in
        let pk = entry.player_keys.(i) in
        if Bool.equal p.alive pk.alive
           && p.life = pk.life
           && Bool.equal p.dealt_damage_this_turn pk.dealt_damage
           && p.noncombat_damage_dealt_to_opps_this_turn = pk.noncombat_damage
           && p.life_lost_this_turn = pk.lost
           && p.life_gained_this_turn = pk.gained
           && p.cards_drawn_this_turn = pk.draws
           && p.spells_cast_this_turn = pk.casts
           && p.instants_sorceries_cast = pk.instants
           && p.experience_counters = pk.experience
           && p.visits_this_turn = pk.visits
           && p.rad_counters = pk.rad
           && equal_bearer p.ring_bearer pk.bearer
           && (phys_equal p.hand entry.player_hands.(i) || List.length p.hand = pk.hand_size)
           && (phys_equal p.library entry.player_libs.(i)
               || List.length p.library = pk.library_size)
           && gy_matches t p entry.player_gys.(i) entry.player_gy_objs.(i)
           && (phys_equal p.commander_casts entry.player_cmd_casts.(i)
               || total_commander_casts p = pk.commander_cast_total)
        then check_players (i + 1)
        else false)
    in
    if not (check_players 0)
    then false
    else (
      (* Check active_effects in-place *)
      let n_eff = Array.length entry.effect_states in
      let rec check_effects i effs =
        match effs with
        | [] -> i = n_eff
        | e :: rest ->
          if i >= n_eff
          then false
          else (
            let eid, ets, eact = entry.effect_states.(i) in
            if e.Cr_layers.Continuous_effect.id = eid
               && e.timestamp = ets
               && Bool.equal (is_effect_currently_active t e) eact
            then check_effects (i + 1) rest
            else false)
      in
      if not (check_effects 0 t.active_effects)
      then false
      else (
        let in_combat = is_combat_attack_phase t.phase in
        let attacks_same =
          Bool.equal in_combat entry.in_combat_phase
          && phys_equal t.combat.attacks entry.attacks_ref
        in
        let has_attacks = in_combat && not (List.is_empty t.combat.attacks) in
        let n_objs = Array.length entry.obj_refs in
        let rec check_objs i =
          if i >= n_objs
          then true
          else (
            let o = entry.obj_refs.(i) in
            let ok = entry.obj_keys.(i) in
            if Zone.equal o.zone Battlefield
               && Seat.equal (Cr_object.base_controller o) ok.controller
               && Seat.equal o.owner ok.owner
               && Cr_object.layer_timestamp o = ok.timestamp
               && Bool.equal o.tapped ok.tapped
               && Bool.equal o.phased_out ok.phased_out
               && Bool.equal o.suspected ok.suspected
               && Bool.equal o.prepared ok.prepared
               && Bool.equal o.attacked_this_turn ok.attacked_this_turn
               && Bool.equal o.dealt_damage_this_turn ok.dealt_damage
               && equal_card_id_opt o.attached_to ok.attached_to
               && equal_card_id_opt o.paired_with ok.paired_with
               && (phys_equal o.copy_of ok.copy_of
                   || Option.equal Printed_characteristics.equal o.copy_of ok.copy_of)
               && (phys_equal o.counters ok.counter_state
                   || Counter_kind.Map.equal Int.equal o.counters ok.counter_state)
               && (attacks_same
                   || Bool.equal
                        (if has_attacks then attacking t ok.id else false)
                        ok.attacking)
            then check_objs (i + 1)
            else false)
        in
        check_objs 0)))
;;

let granted_ability_depends_on_paying_for = function
  | Granted_ability.Tap_for_spells _ -> true
  | Tap_for_mana _
  | Tap_for_any_color
  | Must_be_blocked
  | Sacrifice_for_any_color
  | Clue_draw
  | Create_on_attack _
  | Equip_zero
  | Switch_power_toughness
  | Untap_and_modify_pt _
  | Draw_on_damage_to_player _
  | Prevent_combat_damage_and_draw _ -> false
;;

let mana_ability_depends_on_paying_for = function
  | Dsl.Mana_ability_spec.Restricted _ -> true
  | Simple_colors _
  | Colorless _
  | Pain _
  | Horizon _
  | Signet _
  | Fixed_pair _
  | Chosen_color
  | Colors_among _
  | Produce_colors _
  | Filter _
  | Command_tower
  | Commander_color_scry _
  | Counted _
  | Exotic_orchard
  | Any_color
  | Forbidden_orchard
  | Verge _
  | Tainted _
  | River_of_tears
  | Spire_of_industry
  | Treasure_sac
  | Vivi_power_mana
  | Colored_amount _ -> false
;;

let is_spell_rule_static = function
  | Dsl.Static_def.Cost_modifier _ | Grant_cast_keyword _ -> true
  | Continuous_grant _
  | Entry _
  | Additional_spell_triggers _
  | Mana_rule _
  | Opening_hand_battlefield
  | Max_hand_size _
  | Look_at_library_top _
  | Play_from_top _
  | Attack_tax _
  | Cant_be_countered _
  | Channel_reduction _
  | Untap_on_others_steps _
  | Combat_requirement _
  | Replace_tokens _
  | Activation_cost_modifier _
  | Sacrifice_when_unattached
  | Extra_modes_with_commander
  | Replace _
  | Skip_opp_extra_turns
  | Doesnt_untap_in_untap_step
  | Replace_graveyard_with_exile
  | Additional_land_drops _
  | Saga_chapters _
  | Special _ -> false
;;

let is_grant_cast_keyword_static = function
  | Dsl.Static_def.Grant_cast_keyword _ -> true
  | Continuous_grant _
  | Cost_modifier _
  | Entry _
  | Additional_spell_triggers _
  | Mana_rule _
  | Opening_hand_battlefield
  | Max_hand_size _
  | Look_at_library_top _
  | Play_from_top _
  | Attack_tax _
  | Cant_be_countered _
  | Channel_reduction _
  | Untap_on_others_steps _
  | Combat_requirement _
  | Replace_tokens _
  | Activation_cost_modifier _
  | Sacrifice_when_unattached
  | Extra_modes_with_commander
  | Replace _
  | Skip_opp_extra_turns
  | Doesnt_untap_in_untap_step
  | Replace_graveyard_with_exile
  | Additional_land_drops _
  | Saga_chapters _
  | Special _ -> false
;;

let is_activation_discount_static = function
  | Dsl.Static_def.Activation_cost_modifier _ -> true
  | Continuous_grant _
  | Cost_modifier _
  | Grant_cast_keyword _
  | Entry _
  | Additional_spell_triggers _
  | Mana_rule _
  | Opening_hand_battlefield
  | Max_hand_size _
  | Look_at_library_top _
  | Play_from_top _
  | Attack_tax _
  | Cant_be_countered _
  | Channel_reduction _
  | Untap_on_others_steps _
  | Combat_requirement _
  | Replace_tokens _
  | Sacrifice_when_unattached
  | Extra_modes_with_commander
  | Replace _
  | Skip_opp_extra_turns
  | Doesnt_untap_in_untap_step
  | Replace_graveyard_with_exile
  | Additional_land_drops _
  | Saga_chapters _
  | Special _ -> false
;;

let is_library_top_static = function
  | Dsl.Static_def.Look_at_library_top _ | Play_from_top _ -> true
  | Continuous_grant _
  | Cost_modifier _
  | Grant_cast_keyword _
  | Entry _
  | Additional_spell_triggers _
  | Mana_rule _
  | Opening_hand_battlefield
  | Max_hand_size _
  | Attack_tax _
  | Cant_be_countered _
  | Channel_reduction _
  | Untap_on_others_steps _
  | Combat_requirement _
  | Replace_tokens _
  | Activation_cost_modifier _
  | Sacrifice_when_unattached
  | Extra_modes_with_commander
  | Replace _
  | Skip_opp_extra_turns
  | Doesnt_untap_in_untap_step
  | Replace_graveyard_with_exile
  | Additional_land_drops _
  | Saga_chapters _
  | Special _ -> false
;;

let is_attack_tax_static = function
  | Dsl.Static_def.Attack_tax _ -> true
  | Continuous_grant _
  | Cost_modifier _
  | Grant_cast_keyword _
  | Entry _
  | Additional_spell_triggers _
  | Mana_rule _
  | Opening_hand_battlefield
  | Max_hand_size _
  | Look_at_library_top _
  | Play_from_top _
  | Cant_be_countered _
  | Channel_reduction _
  | Untap_on_others_steps _
  | Combat_requirement _
  | Replace_tokens _
  | Activation_cost_modifier _
  | Sacrifice_when_unattached
  | Extra_modes_with_commander
  | Replace _
  | Skip_opp_extra_turns
  | Doesnt_untap_in_untap_step
  | Replace_graveyard_with_exile
  | Additional_land_drops _
  | Saga_chapters _
  | Special _ -> false
;;

let is_untap_on_others_steps_static = function
  | Dsl.Static_def.Untap_on_others_steps _ -> true
  | Continuous_grant _
  | Cost_modifier _
  | Grant_cast_keyword _
  | Entry _
  | Additional_spell_triggers _
  | Mana_rule _
  | Opening_hand_battlefield
  | Max_hand_size _
  | Look_at_library_top _
  | Play_from_top _
  | Attack_tax _
  | Cant_be_countered _
  | Channel_reduction _
  | Combat_requirement _
  | Replace_tokens _
  | Activation_cost_modifier _
  | Sacrifice_when_unattached
  | Extra_modes_with_commander
  | Replace _
  | Skip_opp_extra_turns
  | Doesnt_untap_in_untap_step
  | Replace_graveyard_with_exile
  | Additional_land_drops _
  | Saga_chapters _
  | Special _ -> false
;;

let is_krrik_static = function
  | Dsl.Static_def.Special Krrik_phyrexian_black -> true
  | Special
      ( Boast_twice
      | Prevent_damage_and_donate
      | Mirror_turn_draw_and_life
      | Opponent_combat_draw
      | Liesa_commander_life_tax
      | Urza_artifacts_tap_for_blue )
  | Continuous_grant _
  | Cost_modifier _
  | Grant_cast_keyword _
  | Entry _
  | Additional_spell_triggers _
  | Mana_rule _
  | Opening_hand_battlefield
  | Max_hand_size _
  | Look_at_library_top _
  | Play_from_top _
  | Attack_tax _
  | Cant_be_countered _
  | Channel_reduction _
  | Untap_on_others_steps _
  | Combat_requirement _
  | Replace_tokens _
  | Activation_cost_modifier _
  | Sacrifice_when_unattached
  | Extra_modes_with_commander
  | Replace _
  | Skip_opp_extra_turns
  | Doesnt_untap_in_untap_step
  | Replace_graveyard_with_exile
  | Additional_land_drops _
  | Saga_chapters _ -> false
;;

let is_urza_static = function
  | Dsl.Static_def.Special Urza_artifacts_tap_for_blue -> true
  | Special
      ( Boast_twice
      | Prevent_damage_and_donate
      | Mirror_turn_draw_and_life
      | Opponent_combat_draw
      | Liesa_commander_life_tax
      | Krrik_phyrexian_black )
  | Continuous_grant _
  | Cost_modifier _
  | Grant_cast_keyword _
  | Entry _
  | Additional_spell_triggers _
  | Mana_rule _
  | Opening_hand_battlefield
  | Max_hand_size _
  | Look_at_library_top _
  | Play_from_top _
  | Attack_tax _
  | Cant_be_countered _
  | Channel_reduction _
  | Untap_on_others_steps _
  | Combat_requirement _
  | Replace_tokens _
  | Activation_cost_modifier _
  | Sacrifice_when_unattached
  | Extra_modes_with_commander
  | Replace _
  | Skip_opp_extra_turns
  | Doesnt_untap_in_untap_step
  | Replace_graveyard_with_exile
  | Additional_land_drops _
  | Saga_chapters _ -> false
;;

let compute_battlefield_statics t (map : Evaluated_characteristics.t Ids.Card_instance_id.Map.t)
  : battlefield_statics
  =
  let active_rev = ref [] in
  let has_cost_modifier = ref false in
  let has_grant_cast_keyword = ref false in
  let has_krrik = ref false in
  let has_spend_as_any_color = ref false in
  let has_urza = ref false in
  let has_activation_discount = ref false in
  let has_library_top = ref false in
  let has_paying_for_mana = ref false in
  List.iter t.battlefield ~f:(fun id ->
    match Map.find map id with
    | None -> ()
    | Some ev ->
      if (not !has_paying_for_mana)
         && List.exists ev.granted_abilities ~f:granted_ability_depends_on_paying_for
      then has_paying_for_mana := true;
      if not ev.Evaluated_characteristics.abilities_removed
      then (
        let def = active_rules t ev in
        if (not !has_paying_for_mana)
           && List.exists def.mana_abilities ~f:mana_ability_depends_on_paying_for
        then has_paying_for_mana := true;
        match def.statics with
        | [] -> ()
        | statics ->
          active_rev := (obj_exn t id, ev, statics) :: !active_rev;
          List.iter statics ~f:(function
            | Dsl.Static_def.Cost_modifier _ -> has_cost_modifier := true
            | Grant_cast_keyword _ -> has_grant_cast_keyword := true
            | Special Krrik_phyrexian_black -> has_krrik := true
            | Mana_rule `Spend_as_any_color -> has_spend_as_any_color := true
            | Special Urza_artifacts_tap_for_blue -> has_urza := true
            | Activation_cost_modifier _ -> has_activation_discount := true
            | Look_at_library_top _ | Play_from_top _ -> has_library_top := true
            | Continuous_grant _
            | Entry _
            | Additional_spell_triggers _
            | Mana_rule (`Retain _)
            | Opening_hand_battlefield
            | Max_hand_size _
            | Attack_tax _
            | Cant_be_countered _
            | Channel_reduction _
            | Untap_on_others_steps _
            | Combat_requirement _
            | Replace_tokens _
            | Sacrifice_when_unattached
            | Extra_modes_with_commander
            | Replace _
            | Skip_opp_extra_turns
            | Doesnt_untap_in_untap_step
            | Replace_graveyard_with_exile
            | Additional_land_drops _
            | Saga_chapters _
            | Special
                ( Boast_twice
                | Prevent_damage_and_donate
                | Mirror_turn_draw_and_life
                | Opponent_combat_draw
                | Liesa_commander_life_tax ) -> ())));
  { active_statics = List.rev !active_rev
  ; has_cost_modifier = !has_cost_modifier
  ; has_grant_cast_keyword = !has_grant_cast_keyword
  ; has_krrik = !has_krrik
  ; has_spend_as_any_color = !has_spend_as_any_color
  ; has_urza = !has_urza
  ; has_activation_discount = !has_activation_discount
  ; has_library_top = !has_library_top
  ; has_paying_for_mana = !has_paying_for_mana
  }
;;

let statics_summary_for t ~eval : battlefield_statics option =
  match t.eval_cache with
  | Some entry
    when phys_equal eval entry.map && phys_equal t.battlefield entry.battlefield_ref ->
    Some entry.statics_summary
  | _ -> None
;;

let build_eval_cache_entry t objects map : eval_cache_entry =
  let in_combat = is_combat_attack_phase t.phase in
  let has_attacks = in_combat && not (List.is_empty t.combat.attacks) in
  let effect_states =
    Array.of_list_map t.active_effects ~f:(fun e ->
      e.id, e.timestamp, is_effect_currently_active t e)
  in
  let obj_refs = Array.of_list objects in
  let obj_keys =
    Array.map obj_refs ~f:(fun (o : Cr_object.t) ->
      { id = o.id
      ; controller = Cr_object.base_controller o
      ; owner = o.owner
      ; timestamp = Cr_object.layer_timestamp o
      ; tapped = o.tapped
      ; phased_out = o.phased_out
      ; suspected = o.suspected
      ; prepared = o.prepared
      ; attacked_this_turn = o.attacked_this_turn
      ; attached_to = o.attached_to
      ; copy_of = o.copy_of
      ; paired_with = o.paired_with
      ; counter_state = o.counters
      ; attacking = (if has_attacks then attacking t o.id else false)
      ; dealt_damage = o.dealt_damage_this_turn
      })
  in
  let seat_indices = Array.of_list_map t.seats ~f:Seat.to_int in
  let n_seats = Array.length seat_indices in
  let player_hands = Array.create ~len:n_seats [] in
  let player_libs = Array.create ~len:n_seats [] in
  let player_gys = Array.create ~len:n_seats [] in
  let player_gy_objs = Array.create ~len:n_seats [||] in
  let player_cmd_casts = Array.create ~len:n_seats Ids.Card_instance_id.Map.empty in
  let player_keys =
    Array.init n_seats ~f:(fun i ->
      let p = t.players.(seat_indices.(i)) in
      player_hands.(i) <- p.hand;
      player_libs.(i) <- p.library;
      player_gys.(i) <- p.graveyard;
      let gy_arr =
        if List.is_empty p.graveyard
        then [||]
        else
          Array.of_list
            (List.filter_map p.graveyard ~f:(fun id ->
               Option.map (find_obj t id) ~f:(fun o -> o, eval_gy_card_key_of_obj o)))
      in
      player_gy_objs.(i) <- gy_arr;
      player_cmd_casts.(i) <- p.commander_casts;
      { alive = p.alive
      ; life = p.life
      ; hand_size = List.length p.hand
      ; library_size = List.length p.library
      ; graveyard_cards = []
      ; commander_cast_total = total_commander_casts p
      ; dealt_damage = p.dealt_damage_this_turn
      ; noncombat_damage = p.noncombat_damage_dealt_to_opps_this_turn
      ; lost = p.life_lost_this_turn
      ; gained = p.life_gained_this_turn
      ; draws = p.cards_drawn_this_turn
      ; casts = p.spells_cast_this_turn
      ; instants = p.instants_sorceries_cast
      ; experience = p.experience_counters
      ; bearer = p.ring_bearer
      ; visits = p.visits_this_turn
      ; rad = p.rad_counters
      })
  in
  { active_seat = t.active_seat
  ; creatures_died = t.creatures_died_this_turn
  ; levels = t.permanent_levels
  ; phase_history = t.phased_pairs
  ; damage_history = t.damage_pairs_this_turn
  ; map
  ; battlefield_ref = t.battlefield
  ; active_effects_ref = t.active_effects
  ; attacks_ref = t.combat.attacks
  ; in_combat_phase = in_combat
  ; seat_indices
  ; player_hands
  ; player_libs
  ; player_gys
  ; player_gy_objs
  ; player_cmd_casts
  ; player_keys
  ; obj_refs
  ; obj_keys
  ; effect_states
  ; statics_summary = compute_battlefield_statics t map
  }
;;

let evaluate_battlefield t =
  match t.eval_cache with
  | Some entry when eval_cache_matches t entry -> entry.map
  | _ ->
    let objects = List.filter_map t.battlefield ~f:(find_obj t) in
    let result = evaluate_objects t objects in
    t.eval_cache <- Some (build_eval_cache_entry t objects result);
    result
;;

let controls_attraction ~eval seat =
  Map.exists eval ~f:(fun (ev : Evaluated_characteristics.t) ->
    Seat.equal ev.controller seat && List.mem ev.subtypes Attraction ~equal:Subtype.equal)
;;

let set_prepared t (obj : Cr_object.t) prepared =
  if not prepared then (
    obj.prepared <- false;
    obj.prepared_from <- None)
  else if not obj.prepared && Zone.equal obj.zone Battlefield && not obj.phased_out then
    match Map.find (evaluate_battlefield t) obj.id with
    | Some ev when Evaluated_characteristics.is_creature ev ->
      (match (Dsl.rules_for_face ~extra_defs:t.extra_defs ev.face).faces with
       | Prepare _ ->
         obj.prepared <- true;
         obj.prepared_from <- Some ev.face
       | _ -> ())
    | _ -> ()
;;

(* CR 113.6a, 208.2a. Characteristic-defining abilities work in the
   graveyard and on the stack. Ordinary battlefield modifiers (including
   Death's Shadow) do not. A proposed spell has already left the hand for
   the purposes of calculating its cost under CR 601.2a,f. *)
let outside_characteristics ?casting_from t (obj : Cr_object.t) =
  let raw_ev = Cr_layers.outside_battlefield ~extra_defs:t.extra_defs obj in
  match Dsl.Static_def.self_cda_pt (active_rules t raw_ev).statics with
  | None -> raw_ev
  | Some _ ->
    (match casting_from with
     | None when Zone.equal obj.zone Graveyard ->
       let world = filter_world t (evaluate_battlefield t) in
       (match world.graveyard_entry obj.owner obj.id with
        | Some (_, resolved_ev) -> resolved_ev
        | None -> raw_ev)
     | _ ->
       let controller = raw_ev.controller in
       List.fold (active_rules t raw_ev).statics ~init:raw_ev ~f:(fun ev -> function
         | Continuous_grant { cond; filter = Self; mods } ->
           let ctx = filter_context t ~eval:(evaluate_battlefield t) ~controller ~source:obj in
           let ctx =
             Option.value_map casting_from ~default:ctx ~f:(fun from_zone ->
               Eval_filter.when_casting ctx ~from_zone ~owner:obj.owner)
           in
           let value q = Eval_filter.quantity ctx ~controller q in
           if not (static_condition ctx ~value cond)
           then ev
           else
             List.fold mods ~init:ev ~f:(fun ev -> function
               | Set_cda_pt (power, toughness) ->
                 let power = Some (value power)
                 and toughness = Some (value toughness) in
                 { ev with power; toughness; base_power = power; base_toughness = toughness }
               | _ -> ev)
         | _ -> ev))
;;

(* The proposed face and casting player determine characteristics for
   cost increases, reductions and permission filters (CR 601.2). *)
let spell_colors (ev : Evaluated_characteristics.t) cost =
  if Evaluated_characteristics.has_keyword ev Devoid then []
  else List.filter Card.Color.all ~f:(Cr_mana_cost.has_color cost)
;;

let proposed_spell t ~controller (obj : Cr_object.t) (face : Dsl.Face_def.selected) =
  let casting_from = obj.zone in
  let obj =
    { obj with
      zone = Stack
    ; controller
    ; control_origin = None
    ; copy_of = Some (Printed_characteristics.of_oracle face.oracle)
    }
  in
  let ev = outside_characteristics ~casting_from t obj in
  ( obj
  , { ev with
      mana_cost = face.printed
    ; mana_value = Cr_mana_cost.mana_value face.printed
    ; colors = spell_colors ev face.printed
    } )
;;

let characteristics t (obj : Cr_object.t) =
  if Zone.equal obj.zone Battlefield then Map.find_exn (evaluate_battlefield t) obj.id
  else outside_characteristics t obj
;;

(* Stack copies need the announced face, controller and X of this item
   even after the physical card has moved elsewhere. *)
let spell_characteristics t ~controller (plan : Dsl.Cast_plan.t) =
  let obj = obj_exn t plan.obj_id in
  let obj =
    { obj with zone = Stack; controller; control_origin = None
    ; copy_of = Some (Printed_characteristics.of_oracle plan.face.oracle) }
  in
  let ev = outside_characteristics t obj in
  obj, { ev with mana_cost = plan.face.printed; mana_value = Dsl.Cast_plan.mana_value plan
               ; colors = spell_colors ev plan.face.printed }
;;

(* CR 614.12. Look ahead without putting the entrant on the battlefield
   or letting a hypothetical object leak into the evaluation cache. *)
let evaluate_entry t (obj : Cr_object.t) =
  let objects = obj :: List.map t.battlefield ~f:(obj_exn t) in
  Map.find_exn (evaluate_objects t objects) obj.id
;;

let has_active_static t ?eval ?controller (pred : Dsl.Static_def.t -> bool) =
  let eval = match eval with Some e -> e | None -> evaluate_battlefield t in
  match statics_summary_for t ~eval with
  | Some summary ->
    List.exists summary.active_statics ~f:(fun (obj, ev, statics) ->
      let ctrl_ok =
        Option.value_map controller ~default:true ~f:(fun c -> Seat.equal ev.controller c)
      in
      (not obj.phased_out) && ctrl_ok && List.exists statics ~f:pred)
  | None ->
    List.exists t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval id with
      | Some obj, Some ev when (not obj.phased_out) && not ev.abilities_removed ->
        let ctrl_ok =
          Option.value_map controller ~default:true ~f:(fun c -> Seat.equal ev.controller c)
        in
        ctrl_ok && List.exists (active_rules t ev).statics ~f:pred
      | _ -> false)
;;

(* Prefilters for [iter_statics] must match its snapshot semantics regardless of
   whether [eval] hits [t.eval_cache]; on a cache miss return [true] conservatively
   so [iter_statics] always executes its exact [Map.find eval id] scan. *)
let has_spell_rule t ~eval =
  match statics_summary_for t ~eval with
  | Some s -> s.has_cost_modifier || s.has_grant_cast_keyword
  | None -> true
;;

let has_grant_cast_keyword t ~eval =
  match statics_summary_for t ~eval with
  | Some s -> s.has_grant_cast_keyword
  | None -> true
;;

let has_krrik t ~eval seat =
  match statics_summary_for t ~eval with
  | Some s when not s.has_krrik -> false
  | _ -> has_active_static t ~eval ~controller:seat is_krrik_static
;;

let has_spend_as_any_color t ~eval seat =
  match statics_summary_for t ~eval with
  | Some s when not s.has_spend_as_any_color -> false
  | _ ->
    has_active_static t ~eval ~controller:seat (Dsl.Static_def.equal (Mana_rule `Spend_as_any_color))
;;

let has_activation_discount t ~eval =
  match statics_summary_for t ~eval with
  | Some s -> s.has_activation_discount
  | None -> true
;;

let has_library_top t ~eval =
  match statics_summary_for t ~eval with
  | Some s -> s.has_library_top
  | None -> true
;;

let has_paying_for_mana t ~eval =
  match statics_summary_for t ~eval with
  | Some s -> s.has_paying_for_mana
  | None -> true
;;

let iter_statics ?controller ?matches_static ?(independent_worlds = false) t ~eval ~f =
  let shared_world = lazy (filter_world t eval) in
  let visit source (ev : Evaluated_characteristics.t) statics =
    let ctrl_ok =
      Option.value_map controller ~default:true ~f:(Seat.equal ev.controller)
    in
    if ctrl_ok
    then (
      let ctx = ref None in
      let get_ctx () =
        match !ctx with
        | Some c -> c
        | None ->
          let world =
            if independent_worlds
            then filter_world t eval
            else Lazy.force shared_world
          in
          let c : Eval_filter.context =
            { world
            ; controller = ev.controller
            ; source = Some source
            ; affected = None
            ; x = 0
            ; trigger_amount = 0
            }
          in
          ctx := Some c;
          c
      in
      List.iter statics ~f:(fun st ->
        let ok =
          match matches_static with
          | None -> true
          | Some pred -> pred st
        in
        if ok then f (get_ctx ()) st))
  in
  match statics_summary_for t ~eval with
  | Some summary ->
    List.iter summary.active_statics ~f:(fun (source, ev, statics) ->
      visit source ev statics)
  | None ->
    List.iter t.battlefield ~f:(fun id ->
      match Map.find eval id with
      | Some ev when not ev.Evaluated_characteristics.abilities_removed ->
        (match (active_rules t ev).statics with
         | [] -> ()
         | statics -> visit (obj_exn t id) ev statics)
      | _ -> ())
;;

let grant_play ?(mode = Play_permission.Normal) t ~player ~lands ~zone ~scope ~duration ~free_cast ~stack_exit =
  if still_playing t player
  then
    t.play_permissions
    <- { player; lands; zone; scope; mode; duration; free_cast; stack_exit } :: t.play_permissions
;;

let grant_card ?mode t ~player ~lands ~zone (obj : Cr_object.t) ~duration ~free_cast ~stack_exit =
  if Zone.equal obj.zone zone
  then
    grant_play
      ?mode
      t
      ~player
      ~lands
      ~zone
      ~scope:(One (obj.id, obj.timestamp))
      ~duration
      ~free_cast
      ~stack_exit
;;

let permission_applies t ~seat (obj : Cr_object.t) ev (grant : Play_permission.t) =
  Seat.equal grant.player seat
  && Zone.equal obj.zone grant.zone
  && (grant.lands || not (Evaluated_characteristics.is_land ev))
  && (not (Dsl.Permission_duration.equal grant.duration Starting_next_turn))
  &&
  match grant.scope with
  | One (id, stamp) -> Ids.Card_instance_id.equal id obj.id && Timestamp.equal stamp obj.timestamp
  | Matching { filter; source; affected; x; trigger_amount } ->
    (* Quantities refer to the announcement which created the grant. The battlefield and cards in the
       permitted zone remain live. *)
    let ctx =
      filter_context
        ~source:(filter_source t source)
        ?affected
        ?x
        ~trigger_amount
        t
        ~eval:(evaluate_battlefield t)
        ~controller:seat
    in
    Eval_filter.matches ctx filter obj ev
;;

let has_play_permission t seat obj =
  List.exists t.play_permissions ~f:(fun grant ->
    permission_applies t ~seat obj (characteristics t obj) grant)
;;

(* ========================================================================= *)
(* CR 614–616 Replacement Effect Collection *)
(* ========================================================================= *)

let collect_replacement_rules t ?eval ?entrant ?(return_commander = false) () : Cr_replacement.Rule.t list =
  let eval = match eval with Some e -> e | None -> evaluate_battlefield t in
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
    if (player t s).protected_until_next_turn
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
    List.iter ev.granted_abilities ~f:(function
      | Prevent_combat_damage_and_draw label ->
        add label (Prevent_combat_damage_from_object_and_draw { obj_id; controller = ev.controller })
      | _ -> ()));
  (* Battlefield permanent replacement effects *)
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev when (not obj.phased_out) && not ev.abilities_removed ->
      let def = active_rules t ev in
      List.iter def.statics ~f:(function
        | Special Prevent_damage_and_donate ->
          add (ev.name ^ " (prevent damage & donate)")
            (Prevent_damage_to_object_and_donate { obj_id = id })
        | Replace `Double_life_gain ->
          add
            (ev.name ^ " (double life gain)")
            (Double_life_gain { seat = ev.controller })
        | Entry (Tapped filter) ->
          Option.iter entrant ~f:(fun (obj_id, incoming) ->
            let ctx = filter_context ~source:obj t ~eval ~controller:ev.controller in
            let entering = { (obj_exn t obj_id) with zone = Battlefield } in
            if Eval_filter.matches ctx filter entering incoming then
              add ev.name (Self_enters_tapped { obj_id }))
        | Skip_opp_extra_turns ->
          add
            (ev.name ^ " (skip extra turn)")
            (Skip_opponent_extra_turns { controller = ev.controller })
        | Doesnt_untap_in_untap_step ->
          add
            (ev.name ^ " (doesn't untap)")
            (Skip_untap_step_for_object { obj_id = id })
        | Replace_graveyard_with_exile -> add ev.name Replace_graveyard_with_exile_all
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
      add ((Cr_object.physical_name obj) ^ " flashback") (Exile_on_leaving_stack { obj_id = obj.id })
    | Exile_instead_of_graveyard ->
      add
        ((Cr_object.physical_name obj) ^ " exile instead of GY")
        (Replace_object_gy_with_exile { obj_id = obj.id }));
  (* The prospective battlefield snapshot already accounts for copied
     characteristics, the chosen face and any loss of abilities. *)
  Option.iter entrant ~f:(fun (id, (ev : Evaluated_characteristics.t)) ->
    (* CR 714.3a. An ordinary Saga enters with its first lore
       counter, regardless of whether it was cast, returned or copied. *)
    if List.mem ev.subtypes Saga ~equal:Subtype.equal then
      add (ev.name ^ " enters with lore")
        (Self_enters_with_counters { obj_id = id; kind = Generic "Lore"; count = 1 });
    List.iter (active_rules t ev).statics ~f:(function
      | Entry (Tapped filter) ->
        let obj = { (obj_exn t id) with zone = Battlefield } in
        let ctx = filter_context ~source:obj t ~eval ~controller:ev.controller in
        if Eval_filter.matches ctx filter obj ev then add ev.name (Self_enters_tapped { obj_id = id })
      | Entry (Counters (kind, amount)) ->
        let ctx = filter_context ~source:(obj_exn t id) t ~eval ~controller:ev.controller in
        let count = Int.max 0 (Eval_filter.quantity ctx ~controller:ev.controller amount) in
        add (ev.name ^ " enters with counters")
          (Self_enters_with_counters { obj_id = id; kind; count })
      | _ -> ()));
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
let colors_among t ~eval ~source ~controller filter =
  let ctx = filter_context ~source t ~eval ~controller in
  List.filter Card.Color.all ~f:(fun color ->
    Map.existsi eval ~f:(fun ~key:id ~data:ev ->
      List.mem ev.colors color ~equal:Card.Color.equal
      && Eval_filter.matches ctx filter (obj_exn t id) ev))
;;

let chosen_color (obj : Cr_object.t) =
  Option.bind obj.chosen_mode ~f:(List.nth Card.Color.all)
;;

let opponent_land_colors t ~eval seat =
  let own = ref [] and opposing = ref [] and mirrors_own = ref false in
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev
      when not obj.phased_out && Evaluated_characteristics.is_land ev ->
      let opponent = not (Seat.equal ev.controller seat) in
      let cols = if opponent then opposing else own in
      cols := basic_land_mana_colors ev @ !cols;
      if Evaluated_characteristics.has_grant ev Tap_for_any_color then cols := Card.Color.all;
      if not ev.abilities_removed
      then (
        let def = active_rules t ev in
        (* Scene of the Crime's second mana ability has an explicit choice
           of creature and color. CR 106.7 ignores both tap costs. *)
        List.iter def.activated ~f:(fun ab ->
          if Zone.equal ab.from_zone Battlefield then
            match ab.body with
            | Core (Add_mana { mana = Any_color; _ }) -> cols := Card.Color.all @ !cols
            | Core body ->
              (match Dsl.Core_effect.fixed_mana_output body with
               | Some (Color c, _) -> cols := c :: !cols
               | Some (Colorless, _) | None -> ())
            | Special _ -> ());
        List.iter def.mana_abilities ~f:(function
          | Simple_colors cs | Pain cs | Horizon cs | Produce_colors { colors = cs; _ } -> cols := cs @ !cols
          | Chosen_color -> cols := Option.to_list (chosen_color obj) @ !cols
          | Colors_among f -> cols := colors_among t ~eval ~source:obj ~controller:ev.controller f @ !cols
          | Fixed_pair (c1, c2) | Signet (c1, c2) | Filter (c1, c2) -> cols := c1 :: c2 :: !cols
          | Verge { always; conditional; _ } -> cols := always :: conditional :: !cols
          | Tainted { colors; _ } -> cols := colors @ !cols
          | River_of_tears -> cols := river_of_tears_color t ev.controller :: !cols
          | Exotic_orchard -> if opponent then mirrors_own := true
          | Any_color | Forbidden_orchard | Spire_of_industry | Treasure_sac ->
            cols := Card.Color.all @ !cols
          | Counted (sym, qty) ->
            let ctx = filter_context ~source:obj t ~eval ~controller:ev.controller in
            if Eval_filter.quantity ctx ~controller:ev.controller qty > 0
            then (match sym with Color c -> cols := c :: !cols | Colorless -> ())
          | Restricted (Color c, _) -> cols := c :: !cols
          | Restricted (Colorless, _) -> ()
          | Command_tower | Commander_color_scry _ -> cols := (player t ev.controller).commander_colors @ !cols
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
let counter_mana_ability ?(tap = false) (def : Dsl.Card_def.t) =
  List.find_map def.activated ~f:(fun ab ->
    match ab.body, ab.cost.remove_counters, ab.timing, Dsl.Effect.target ab.body, ab.from_zone with
    | ( Core (Add_mana { mana = Fixed symbol; amount = Const amount; retention = Until_step_end })
      , Some ((kind, count) as counters)
      , Instant_speed
      , `No_target
      , Battlefield )
      when (not ab.once_per_turn)
           && (not (Counter_kind.equal kind Loyalty))
           && count > 0
           && amount > 0
           && Dsl.Activation_cost.equal
                ab.cost
                { Dsl.Activation_cost.empty with tap_self = tap; remove_counters = Some counters } ->
      Some (kind, count, symbol, amount)
    | _ -> None)
;;

let adjusted_life_gain ?eval t seat amount =
  let p = player t seat in
  if not p.alive || amount <= 0 || p.cant_gain_life_this_turn then 0
  else (
    let rules = collect_replacement_rules t ?eval () in
    match Cr_replacement.apply ~rules (Gain_life { seat; amount }) with
    | Proceed { event = Gain_life { amount; _ }; _ } -> Int.max 0 amount
    | _ -> 0)
;;

let mana_source_has_lifelink ?eval t id =
  let eval = match eval with Some e -> e | None -> evaluate_battlefield t in
  Option.exists (Map.find eval id) ~f:(fun ev ->
    Evaluated_characteristics.has_keyword ev Lifelink)
;;

(* CR 120.3f, 614. Mana damage can cause a net gain or loss before
   costs are paid. Use the same replacements as the actual life event. *)
let mana_damage_loss ?eval t seat id amount =
  if (player t seat).protected_until_next_turn then 0
  else if mana_source_has_lifelink ?eval t id then amount - adjusted_life_gain ?eval t seat amount
  else amount
;;

(* CR 605.1b, 605.4. Triggered mana is available during the same payment. Evaluate the
   permanent when tapped, so lands that enter after a delayed trigger was set up also
   qualify. *)
let mana_on_tap t ~eval (obj : Cr_object.t) (ev : Evaluated_characteristics.t) =
  List.concat_map t.delayed_triggers ~f:(fun d ->
    let tr = d.trigger in
    match d.event, tr.eff with
    | Tapped_for_mana_this_turn filter, Core body
      when Seat.equal tr.controller ev.controller
           && still_playing t tr.controller
           && Option.value_map d.source_zone ~default:true ~f:(fun zone ->
             same_source_object t tr.source
             && Zone.equal (obj_exn t tr.source.source_id).zone zone) ->
      let ctx =
        filter_context
          t
          ~eval
          ~controller:tr.controller
          ~source:(filter_source t tr.source)
      in
      if Eval_filter.player ctx d.whose ev.controller
         && Eval_filter.matches ctx filter obj ev
      then
        Option.value_map
          (Dsl.Core_effect.fixed_mana_output body)
          ~default:[]
          ~f:(fun (symbol, n) -> List.init n ~f:(fun _ -> symbol))
      else []
    | _ -> [])
;;

let with_triggered_mana modes bonus =
  let open Cr_mana.Mana_mode in
  match bonus with
  | [] -> modes
  | bonus ->
    (* A land can have overlapping basic, printed and granted tap abilities. A single
       choice edge for the free one-mana modes avoids enumerating every assignment of
       colors across the battlefield. *)
    let free, others =
      List.partition_map modes ~f:(function
        | Cr_mana.Mana_mode.Produce_choice
            { options
            ; amount = 1
            ; life_cost = 0
            ; self_damage = 0
            ; sacrifice_self = false
            ; tap_self = true
            } -> Either.First options
        | mode -> Either.Second mode)
    in
    let choice = List.concat free |> List.stable_dedup ~compare:Mana_symbol.compare in
    let free =
      if List.is_empty choice
      then []
      else
        [ Cr_mana.Mana_mode.Produce_bundle
            { symbols = bonus
            ; choice
            ; life_cost = 0
            ; self_damage = 0
            ; sacrifice_self = false
            ; remove_counters = None
            }
        ]
    in
    free
    @ List.concat_map others ~f:(function
      | Cr_mana.Mana_mode.Produce_choice
          { options; amount = 1; life_cost; self_damage; sacrifice_self; tap_self = true }
        ->
        [ Produce_bundle
            { symbols = bonus
            ; choice = options
            ; life_cost
            ; self_damage
            ; sacrifice_self
            ; remove_counters = None
            }
        ]
      | Produce_choice
          { options; amount; life_cost; self_damage; sacrifice_self; tap_self = true } ->
        List.map options ~f:(fun chosen ->
          let symbols = List.init amount ~f:(fun _ -> chosen) @ bonus in
          Cr_mana.Mana_mode.Produce_bundle
            { symbols
            ; choice = []
            ; life_cost
            ; self_damage
            ; sacrifice_self
            ; remove_counters = None
            })
      | Produce_bundle m -> [ Produce_bundle { m with symbols = m.symbols @ bonus } ]
      | Produce_pair { first; second; activation_generic; tap_self = true } ->
        let symbols = [ Mana_symbol.Color first; Color second ] @ bonus in
        if activation_generic = 0
        then
          [ Produce_bundle
              { symbols
              ; choice = []
              ; life_cost = 0
              ; self_damage = 0
              ; sacrifice_self = false
              ; remove_counters = None
              }
          ]
        else [ Convert { activation_generic; output = `All symbols } ]
      | Convert c ->
        let outputs =
          match c.output with
          | `All syms -> [ syms ]
          | `One syms -> List.map syms ~f:List.return
        in
        List.map outputs ~f:(fun base ->
          Cr_mana.Mana_mode.Convert { c with output = `All (base @ bonus) })
      | mode -> [ mode ])
;;

let basic_land_bit = function
  | Basic_land_type.Plains -> 1 lsl 0
  | Island -> 1 lsl 1
  | Swamp -> 1 lsl 2
  | Mountain -> 1 lsl 3
  | Forest -> 1 lsl 4
;;

let untapped_mana_sources
  ?eval
  ?paying_for
  ?(exclude_ids = Ids.Card_instance_id.Set.empty)
  ?(assume_tapped = Ids.Card_instance_id.Set.empty)
  ?(ignore_tapped_and_sick = false)
  t
  seat
  : Cr_mana.Mana_source.t list
  =
  let eval = match eval with Some e -> e | None -> evaluate_battlefield t in
  let p = player t seat in
  let check_urza =
    match statics_summary_for t ~eval with
    | Some s -> s.has_urza
    | None -> true
  in
  let has_urza = ref false in
  let controls_artifact = ref false in
  let own_basic_mask = ref 0 in
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev when (not obj.phased_out) && Seat.equal ev.controller seat ->
      if Evaluated_characteristics.is_artifact ev then controls_artifact := true;
      List.iter ev.subtypes ~f:(function
        | Subtype.Basic blt -> own_basic_mask := !own_basic_mask lor basic_land_bit blt
        | _ -> ());
      if check_urza && (not !has_urza) && not ev.abilities_removed
      then (
        match (active_rules t ev).statics with
        | [] -> ()
        | statics ->
          if List.exists statics ~f:is_urza_static
          then has_urza := true)
    | _ -> ());
  let has_urza = !has_urza in
  let controls_artifact = !controls_artifact in
  let own_basic_mask = !own_basic_mask in
  let controls_basic blt = own_basic_mask land basic_land_bit blt <> 0 in
  let opp_colors = lazy (opponent_land_colors t ~eval seat) in
  List.filter_map t.battlefield ~f:(fun id ->
    if Set.mem exclude_ids id
    then None
    else (
      match find_obj t id, Map.find eval id with
    | Some obj, Some ev
      when (not obj.phased_out) && Seat.equal ev.controller seat
           && not (Evaluated_characteristics.restricted ev Activate) ->
      let tapped = (not ignore_tapped_and_sick) && (obj.tapped || Set.mem assume_tapped id) in
      let sick = (not ignore_tapped_and_sick) && summoning_sick obj ev in
      let modes = ref [] in
      if not tapped && not sick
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
        List.iter ev.granted_abilities ~f:(function
          | Tap_for_spells { amount; types } ->
            if Option.exists paying_for ~f:(fun (_, (spell : Evaluated_characteristics.t)) ->
              List.exists spell.types ~f:(List.mem types ~equal:Card.Card_type.equal))
            then modes := Conditional
                { options = List.map Card.Color.all ~f:(fun c -> Mana_symbol.Color c)
                ; spend = `Spell (amount, types); abilities = [] } :: !modes
          | (Tap_for_any_color | Sacrifice_for_any_color) as grant ->
            modes := Produce_choice
                { options = List.map Card.Color.all ~f:(fun c -> Mana_symbol.Color c)
                ; amount = 1; life_cost = 0; self_damage = 0
                ; sacrifice_self = Granted_ability.equal grant Sacrifice_for_any_color; tap_self = true }
              :: !modes
          | Tap_for_mana symbol ->
            modes := Produce_choice
                { options = [ symbol ]; amount = 1; life_cost = 0; self_damage = 0
                ; sacrifice_self = false; tap_self = true }
              :: !modes
          | _ -> ()));
      (* Card's own mana abilities (only if abilities were NOT removed by Layer 4/6!) *)
      if not ev.abilities_removed
      then (
        let def = active_rules t ev in
        (* CR 605.3a. Use the same nontapping ability a player may
           activate while holding priority, even on a new or tapped token. *)
        List.iter def.activated ~f:(fun ab ->
          Option.iter (Dsl.Activated_ability_def.sacrifice_mana ab) ~f:(fun (symbol, amount) ->
            modes := Produce_choice
              { options = [ symbol ]; amount; life_cost = 0; self_damage = 0
              ; sacrifice_self = true; tap_self = false } :: !modes));
        if not tapped && not sick then
          Option.iter (counter_mana_ability ~tap:true def) ~f:(fun (kind, count, symbol, amount) ->
            if Cr_object.counter_count obj kind >= count then
              modes := Produce_bundle { symbols = List.init amount ~f:(fun _ -> symbol)
                       ; choice = []; life_cost = 0; self_damage = 0; sacrifice_self = false
                       ; remove_counters = Some (kind, count) } :: !modes);
        Option.iter (counter_mana_ability def) ~f:(fun (kind, count, symbol, amount) ->
          let uses = Cr_object.counter_count obj kind / count in
          if uses > 0 then
            modes := Nontapping { options = [ symbol ]; amount; uses } :: !modes);
        List.iter def.mana_abilities ~f:(fun spec ->
          match spec with
          | Vivi_power_mana ->
            (* {0}: does not require tapping, works even when Vivi is tapped or summoning sick *)
            let pow = Evaluated_characteristics.effective_power ev in
            if Seat.equal seat t.active_seat && obj.activated_this_turn = 0 && pow > 0
            then
              modes := Nontapping { options = [ Color U; Color R ]; amount = pow; uses = 1 }
                       :: !modes
          | _ when tapped || sick -> ()
          | Chosen_color ->
            Option.iter (chosen_color obj) ~f:(fun color ->
              modes := Produce_choice { options = [ Color color ]; amount = 1; life_cost = 0
                ; self_damage = 0; tap_self = true; sacrifice_self = false } :: !modes)
          | (Colors_among _ | Produce_colors _) as ability ->
            let colors, all, activation_generic =
              match ability with
              | Colors_among filter -> colors_among t ~eval ~source:obj ~controller:seat filter, true, 0
              | Produce_colors { colors; all; activation_generic } -> colors, all, activation_generic
              | _ -> assert false
            in
            let symbols = List.map colors ~f:(fun c -> Mana_symbol.Color c) in
            if not (List.is_empty symbols) then (
              let mode : Cr_mana.Mana_mode.t =
                if activation_generic > 0 then Convert { activation_generic;
                  output = (if all then `All symbols else `One symbols) }
                else if all then Produce_bundle { symbols; choice = []; life_cost = 0; self_damage = 0
                       ; sacrifice_self = false; remove_counters = None }
                else Produce_choice { options = symbols; amount = 1; life_cost = 0
                       ; self_damage = 0; tap_self = true; sacrifice_self = false }
              in
              modes := mode :: !modes)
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
          | Counted (symbol, qty) ->
            let ctx = filter_context ~source:obj t ~eval ~controller:seat in
            let amount = Eval_filter.quantity ctx ~controller:seat qty in
            if amount > 0 then
              modes := Produce_choice { options = [ symbol ]; amount; life_cost = 0; self_damage = 0
                                      ; sacrifice_self = false; tap_self = true } :: !modes
          | Restricted (symbol, filter) ->
            let ctx = filter_context ~source:obj t ~eval ~controller:seat in
            let matches (o, e) = Eval_filter.matches ctx filter o e in
            let abilities = List.filter t.battlefield ~f:(fun id ->
              Option.exists (Map.find eval id) ~f:(fun e -> matches (obj_exn t id, e))) in
            let spend = if Option.exists paying_for ~f:matches then `Cost else `Ineligible in
            if not (List.is_empty abilities && Poly.equal spend `Ineligible) then
              modes := Conditional { options = [ symbol ]; spend; abilities } :: !modes
          | Commander_color_scry n ->
            if not (List.is_empty p.commander_colors) then
              modes := Conditional
                { options = List.map p.commander_colors ~f:(fun c -> Mana_symbol.Color c)
                ; spend = `Scry n; abilities = t.battlefield } :: !modes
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
      (* CR 302.6, 106.12. Urza can tap even a new artifact creature.
         This does not activate a {T} ability of that artifact. *)
      if (not tapped) && has_urza && Evaluated_characteristics.is_artifact ev
      then modes := Cr_mana.Mana_mode.Tap_without_symbol (Color U) :: !modes;
      let final_modes =
        if not sick
        then !modes
        else
          List.filter !modes ~f:(function
            | Cr_mana.Mana_mode.Produce_choice { tap_self; _ }
            | Produce_pair { tap_self; _ }
            | Filter_pair { tap_self; _ } -> not tap_self
            | Conditional _ | Convert _ | Produce_bundle _ -> false
            | Tap_without_symbol _ | Nontapping _ -> true)
      in
      let final_modes = with_triggered_mana final_modes (mana_on_tap t ~eval obj ev) in
      if List.is_empty final_modes
      then None
      else
        Some
          ({ Cr_mana.Mana_source.source_id = id; name = ev.name; modes = final_modes }
           : Cr_mana.Mana_source.t)
    | _ -> None))
;;

(* ========================================================================= *)
(* Target Enumeration *)
(* ========================================================================= *)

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

(* CR 303.4. The same filter applies when announcing, resolving and
   maintaining an Aura. Only an actual target is checked for hexproof
   and shroud. *)
let permanent_filter : Target_spec.permanent -> Object_filter.t = function
  | `Creature filter -> And [ Has_type Creature; filter ]
  | `Damageable_permanent filter -> And [ Or [ Has_type Creature; Planeswalker ]; filter ]
  | `Permanent filter -> filter
;;

let protection_allows t ~eval source (ev : Evaluated_characteristics.t) =
  not
    (List.exists ev.keywords ~f:(function
       | Protection_from_creature_type _ -> true
       | _ -> false)
     && Option.exists source ~f:(fun (o : Cr_object.t) ->
       let current =
         match last_known t (track_source o) with
         | Some info -> info.characteristics
         | None when Zone.equal o.zone Battlefield -> Map.find eval o.id
         | None -> Some (Cr_layers.outside_battlefield ~extra_defs:t.extra_defs o)
       in
       Option.exists current ~f:(Evaluated_characteristics.protected_from ev)))
;;

let matches_permanent t ~caster ?source spec obj ev =
  let eval = evaluate_battlefield t in
  let ctx = filter_context t ~eval ~controller:caster ?source in
  protection_allows t ~eval source ev
  && Eval_filter.matches ctx (permanent_filter spec) obj ev
;;

let enumerate_targets_for_spec
  t
  ~caster
  ?(is_instant = false)
  ?exclude_id
  ?source
  ?affected
  ?x
  ?trigger_amount
  (spec : Target_spec.t)
  : Action.Target.t option list
  =
  let eval = evaluate_battlefield t in
  let source = Option.first_some source (Option.bind exclude_id ~f:(find_obj t)) in
  let ctx = filter_context t ~eval ~controller:caster ?source ?affected ?x ?trigger_amount in
  let not_excluded id =
    not (Option.exists exclude_id ~f:(Ids.Card_instance_id.equal id))
  in
  let battlefield filter =
    List.filter_map t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval id with
      | Some obj, Some ev
        when not_excluded id && can_target_permanent ~caster ~is_instant ~ev
             && protection_allows t ~eval source ev
             && Eval_filter.matches ctx filter obj ev ->
        Some (Some (Action.Target.Permanent id))
      | _ -> None)
  in
  let players relation =
    let seats =
      match relation with
      | Player_rel.Opponent -> opponents_in_game t caster
      | Any | You | Owner | Affected_player | Seat _ | Active_player | Dealt_damage_this_turn -> all_seats t
    in
    List.filter_map seats ~f:(fun seat ->
      let p = player t seat in
      if p.alive && (Seat.equal caster seat || not p.hexproof_this_turn)
         && not p.protected_until_next_turn && Eval_filter.player ctx relation seat
      then Some (Some (Action.Target.Player seat))
      else None)
  in
  let spells filter =
    List.filter_map t.stack ~f:(fun item ->
      match item.kind with
      | Spell { plan; _ } ->
        let obj, ev = spell_characteristics t ~controller:item.controller plan in
        Option.some_if (Eval_filter.matches ctx filter obj ev)
          (Some (Action.Target.Stack_item item.stack_id))
      | Triggered _ | Activated _ -> None)
  in
  match spec with
  | `No_target -> [ None ]
  | `Player rel -> players rel
  | `Damageable (rel, filter) ->
    let objects = permanent_filter (`Damageable_permanent filter) in
    (* Keep opponent-first prompt order for unrestricted damage. *)
    (match rel with
     | Any ->
       battlefield (And [ Controlled_by Opponent; objects ]) @ players Opponent
       @ battlefield (And [ Controlled_by You; objects ]) @ players You
     | You | Opponent | Owner | Affected_player | Seat _ | Active_player | Dealt_damage_this_turn ->
       battlefield objects @ players rel)
  | #Target_spec.permanent as spec -> battlefield (permanent_filter spec)
  | `Stack_item ->
    List.map t.stack ~f:(fun item -> Some (Action.Target.Stack_item item.stack_id))
  | `Single_target_stack_item ->
    List.filter_map t.stack ~f:(fun item ->
      (* CR 115.9a counts announced targets, including any now illegal. *)
      if Option.is_some item.target && List.is_empty (additional_targets item.choice)
      then Some (Some (Action.Target.Stack_item item.stack_id))
      else None)
  | `Spell filter -> spells filter
  | `Spell_or_permanent (spell, permanent) -> spells spell @ battlefield permanent
  | #Target_spec.gy_card as spec ->
    let seats, filter =
      match spec with
      | `Gy_card filter -> all_seats t, filter
      | `Gy_permanent filter -> all_seats t, Object_filter.And [ Permanent; filter ]
      | `Own_gy_card filter -> [ caster ], filter
      | `Own_gy_permanent filter -> [ caster ], Object_filter.And [ Permanent; filter ]
    in
    List.concat_map seats ~f:(fun seat ->
      List.filter_map (ctx.world.graveyard seat) ~f:(fun (obj, ev) ->
        Option.some_if
          (not_excluded obj.id && Eval_filter.matches ctx filter obj ev)
          (Some (Action.Target.Permanent obj.id))))
;;

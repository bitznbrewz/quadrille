open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state
open Cr_engine_eval
module Dsl = Cr_card_dsl

(* ========================================================================= *)
(* Cost Computation & Target Enumeration *)
(* ========================================================================= *)

let base_mana_cost (obj : Cr_object.t) =
  let def = Dsl.lookup obj.oracle in
  Option.value
    def.mana_cost_override
    ~default:(Cr_mana_cost.of_protocol obj.oracle.mana_cost)
;;

let effective_spell_cost
  t
  seat
  (obj : Cr_object.t)
  ~from_command_zone
  ~use_overload
  ~use_flashback
  ~free_commander
  =
  let eval = evaluate_battlefield t in
  let def = Dsl.lookup obj.oracle in
  let is_liesa_life_tax =
    from_command_zone
    && List.mem
         def.statics
         Dsl.Static_def.Liesa_commander_life_tax
         ~equal:Dsl.Static_def.equal
  in
  let cmd_tax_mana =
    if from_command_zone && not is_liesa_life_tax
    then (player t seat).commander_casts * 2
    else 0
  in
  let cmd_tax_life =
    if is_liesa_life_tax then (player t seat).commander_casts * 2 else 0
  in
  let raw_cost =
    if free_commander
    then Cr_mana_cost.zero
    else if use_overload
    then (
      match def.overload with
      | Some (oc, _) -> oc
      | None -> base_mana_cost obj)
    else if use_flashback
    then Option.value def.flashback ~default:(base_mana_cost obj)
    else base_mana_cost obj
  in
  let with_tax = Cr_mana_cost.add_generic raw_cost cmd_tax_mana in
  (* Apply static cost reductions *)
  let reduction = ref 0 in
  let is_inst_or_sorc =
    List.mem obj.oracle.types Instant ~equal:Card.Card_type.equal
    || List.mem obj.oracle.types Sorcery ~equal:Card.Card_type.equal
  in
  let is_white = List.mem obj.oracle.mana_cost.colored W ~equal:Card.Color.equal in
  let is_creature = Card.Oracle_card.is_creature obj.oracle in
  let own_artifacts =
    Map.count eval ~f:(fun ev ->
      Seat.equal ev.controller seat && Evaluated_characteristics.is_artifact ev)
  in
  (* Self-cost reductions *)
  if List.mem def.extra_keywords Affinity_for_artifacts ~equal:Cr_keyword.equal
  then reduction := !reduction + own_artifacts;
  List.iter def.statics ~f:(function
    | Cost_reduction_attacking_creatures ->
      reduction := !reduction + List.length t.combat.attacks
    | Cost_reduction_opp_noncombat_damage ->
      reduction := !reduction + (player t seat).noncombat_damage_dealt_to_opps_this_turn
    | Cost_reduction_noncreature_artifacts_mv ->
      let total_mv =
        Map.fold eval ~init:0 ~f:(fun ~key:_ ~data:ev acc ->
          if Seat.equal ev.controller seat
             && Evaluated_characteristics.is_artifact ev
             && not (Evaluated_characteristics.is_creature ev)
          then acc + ev.mana_value
          else acc)
      in
      reduction := !reduction + total_mv
    | _ -> ());
  (* Battlefield static reductions controlled by [seat] *)
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some perm, Some ev
      when (not perm.phased_out)
           && (not ev.abilities_removed)
           && Seat.equal ev.controller seat ->
      List.iter (Dsl.lookup perm.oracle).statics ~f:(function
        | Cost_reduction_instants_sorceries n when is_inst_or_sorc ->
          reduction := !reduction + n
        | Cost_reduction_white n when is_white -> reduction := !reduction + n
        | Grant_affinity_to_creatures when is_creature ->
          reduction := !reduction + own_artifacts
        | _ -> ())
    | _ -> ());
  Cr_mana_cost.reduce_generic with_tax !reduction, cmd_tax_life
;;

let solve_spell_payment t seat (obj : Cr_object.t) ~cost ~extra_life ~x ~leave_open =
  let p = player t seat in
  let eval = evaluate_battlefield t in
  let def = Dsl.lookup obj.oracle in
  let krrik_active =
    has_active_static t ~controller:seat (function
      | Krrik_phyrexian_black -> true
      | _ -> false)
  in
  let delve_cards =
    if List.mem def.extra_keywords Delve ~equal:Cr_keyword.equal then p.graveyard else []
  in
  let has_improvise =
    List.mem def.extra_keywords Improvise ~equal:Cr_keyword.equal
    || ((not (List.mem obj.oracle.types Artifact ~equal:Card.Card_type.equal))
        && has_active_static t ~controller:seat (function
          | Grant_improvise_to_nonartifacts -> true
          | _ -> false))
  in
  let improvise_artifacts =
    if has_improvise
    then
      List.filter t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some o, Some ev ->
          (not o.phased_out)
          && (not o.tapped)
          && Seat.equal ev.controller seat
          && Evaluated_characteristics.is_artifact ev
        | _ -> false)
    else []
  in
  let convoke_creatures =
    if List.mem def.extra_keywords Convoke ~equal:Cr_keyword.equal
    then
      List.filter_map t.battlefield ~f:(fun id ->
        match find_obj t id, Map.find eval id with
        | Some o, Some ev
          when (not o.phased_out)
               && (not o.tapped)
               && Seat.equal ev.controller seat
               && Evaluated_characteristics.is_creature ev -> Some (id, ev.colors)
        | _ -> None)
    else []
  in
  let life_avail = p.life - extra_life in
  if extra_life > 0 && life_avail <= 0
  then None
  else
    Cr_mana.solve_payment
      ~pool:p.mana_pool
      ~sources:(untapped_mana_sources t seat)
      ~cost
      ~x
      ~leave_open
      ~life_available:life_avail
      ~krrik_active
      ~delve_cards
      ~improvise_artifacts
      ~convoke_creatures
      ()
;;

let can_target_permanent ~caster ~is_instant ~(ev : Evaluated_characteristics.t) =
  let is_opp = not (Seat.equal ev.controller caster) in
  if is_opp && Evaluated_characteristics.has_keyword ev Hexproof
  then false
  else if is_opp
          && is_instant
          && Evaluated_characteristics.has_keyword ev Hexproof_from_instants
  then false
  else true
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
      if op.alive && not op.teferis_protection_active
      then Some (Some (Action.Target.Player opp))
      else None)
  in
  let all_players =
    List.filter_map (all_seats t) ~f:(fun s ->
      let sp = player t s in
      if sp.alive && ((not sp.teferis_protection_active) || Seat.equal s caster)
      then Some (Some (Action.Target.Player s))
      else None)
  in
  let stack_targets pred =
    List.filter_map t.stack ~f:(fun item ->
      match item.kind with
      | Spell { obj_id; _ } ->
        let obj = obj_exn t obj_id in
        if (not (Seat.equal item.controller caster)) && pred item obj
        then Some (Some (Action.Target.Stack_item item.stack_id))
        else None
      | Triggered _ | Activated _ -> None)
  in
  match spec with
  | No_target -> [ None ]
  | Opponent_player -> opp_players
  | Any_player -> all_players
  | Any_target ->
    (* Offer ALL legal targets: opposing creatures, opposing players, own creatures, self *)
    let opp_creatures =
      bf_targets (fun _ ev ->
        (not (Seat.equal ev.controller caster))
        && Evaluated_characteristics.is_creature ev)
    in
    let own_creatures =
      bf_targets (fun _ ev ->
        Seat.equal ev.controller caster && Evaluated_characteristics.is_creature ev)
    in
    let self_player =
      if (player t caster).alive then [ Some (Action.Target.Player caster) ] else []
    in
    opp_creatures @ opp_players @ own_creatures @ self_player
  | Any_target_dealt_damage_this_turn ->
    let dmg_creatures =
      bf_targets (fun obj ev ->
        Evaluated_characteristics.is_creature ev && obj.dealt_damage_this_turn)
    in
    let dmg_players =
      List.filter_map (all_seats t) ~f:(fun s ->
        let sp = player t s in
        if sp.alive
           && ((not sp.teferis_protection_active) || Seat.equal s caster)
           && sp.life_lost_this_turn > 0
        then Some (Some (Action.Target.Player s))
        else None)
    in
    dmg_creatures @ dmg_players
  | Target_creature -> bf_targets (fun _ ev -> Evaluated_characteristics.is_creature ev)
  | Target_opponent_creature ->
    bf_targets (fun _ ev ->
      (not (Seat.equal ev.controller caster)) && Evaluated_characteristics.is_creature ev)
  | Target_own_creature ->
    bf_targets (fun _ ev ->
      Seat.equal ev.controller caster && Evaluated_characteristics.is_creature ev)
  | Target_nonartifact_creature ->
    bf_targets (fun _ ev ->
      Evaluated_characteristics.is_creature ev
      && not (Evaluated_characteristics.is_artifact ev))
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
  | Target_artifact -> bf_targets (fun _ ev -> Evaluated_characteristics.is_artifact ev)
  | Target_artifact_or_creature ->
    bf_targets (fun _ ev ->
      Evaluated_characteristics.is_artifact ev || Evaluated_characteristics.is_creature ev)
  | Target_artifact_or_enchantment ->
    bf_targets (fun _ ev ->
      Evaluated_characteristics.is_artifact ev
      || Evaluated_characteristics.is_enchantment ev)
  | Target_opponent_artifact_or_enchantment ->
    bf_targets (fun _ ev ->
      (not (Seat.equal ev.controller caster))
      && (Evaluated_characteristics.is_artifact ev
          || Evaluated_characteristics.is_enchantment ev))
  | Target_creature_or_enchantment ->
    bf_targets (fun _ ev ->
      Evaluated_characteristics.is_creature ev
      || Evaluated_characteristics.is_enchantment ev)
  | Target_permanent -> bf_targets (fun _ _ -> true)
  | Target_nonland_permanent ->
    bf_targets (fun _ ev -> not (Evaluated_characteristics.is_land ev))
  | Target_opponent_nonland_permanent ->
    bf_targets (fun _ ev ->
      (not (Seat.equal ev.controller caster))
      && not (Evaluated_characteristics.is_land ev))
  | Target_own_permanent -> bf_targets (fun _ ev -> Seat.equal ev.controller caster)
  | Target_other_own_permanent -> bf_targets (fun _ ev -> Seat.equal ev.controller caster)
  | Target_own_artifact_creature_or_land ->
    bf_targets (fun _ ev ->
      Seat.equal ev.controller caster
      && (Evaluated_characteristics.is_artifact ev
          || Evaluated_characteristics.is_creature ev
          || Evaluated_characteristics.is_land ev))
  | Target_monocolored_permanent -> bf_targets (fun _ ev -> List.length ev.colors = 1)
  | Target_permanent_mv_ge_4 -> bf_targets (fun _ ev -> ev.mana_value >= 4)
  | Target_permanent_owned_not_controlled ->
    bf_targets (fun _ ev ->
      Seat.equal ev.owner caster && not (Seat.equal ev.controller caster))
  | Target_creature_land_or_planeswalker ->
    bf_targets (fun _ ev ->
      Evaluated_characteristics.is_creature ev || Evaluated_characteristics.is_land ev)
  | Target_spell -> stack_targets (fun _ _ -> true)
  | Target_noncreature_spell ->
    stack_targets (fun _ obj -> not (Card.Oracle_card.is_creature obj.oracle))
  | Target_enchantment_instant_or_sorcery_spell ->
    stack_targets (fun _ obj ->
      List.mem obj.oracle.types Enchantment ~equal:Card.Card_type.equal
      || List.mem obj.oracle.types Instant ~equal:Card.Card_type.equal
      || List.mem obj.oracle.types Sorcery ~equal:Card.Card_type.equal)
  | Target_spell_or_opponent_nonland ->
    stack_targets (fun _ _ -> true)
    @ bf_targets (fun _ ev ->
      (not (Seat.equal ev.controller caster))
      && not (Evaluated_characteristics.is_land ev))
  | Target_spell_mv_le_gy ->
    stack_targets (fun item obj ->
      Card.Oracle_card.mana_value obj.oracle
      <= List.length (player t item.controller).graveyard)
  | Target_creature_mv_le_gy ->
    bf_targets (fun _ ev ->
      (not (Seat.equal ev.controller caster))
      && Evaluated_characteristics.is_creature ev
      && ev.mana_value <= List.length (player t ev.controller).graveyard)
  | Target_gy_card ->
    let has_gy =
      List.exists (all_seats t) ~f:(fun s -> not (List.is_empty (player t s).graveyard))
    in
    if has_gy then [ None ] else []
  | Target_own_gy_creature ->
    let has_c =
      List.exists (player t caster).graveyard ~f:(fun id ->
        Card.Oracle_card.is_creature (obj_exn t id).oracle)
    in
    if has_c then [ None ] else []
  | Target_own_gy_artifact ->
    let has_a =
      List.exists (player t caster).graveyard ~f:(fun id ->
        let o = (obj_exn t id).oracle in
        List.mem o.types Artifact ~equal:Card.Card_type.equal
        && not (Dsl.lookup o).is_planeswalker)
    in
    if has_a then [ None ] else []
  | Target_own_gy_instant_or_sorcery ->
    let has_s =
      List.exists (player t caster).graveyard ~f:(fun id ->
        let types = (obj_exn t id).oracle.types in
        List.mem types Instant ~equal:Card.Card_type.equal
        || List.mem types Sorcery ~equal:Card.Card_type.equal)
    in
    if has_s then [ None ] else []
  | Target_own_gy_enchantment ->
    let has_e =
      List.exists (player t caster).graveyard ~f:(fun id ->
        List.mem (obj_exn t id).oracle.types Enchantment ~equal:Card.Card_type.equal)
    in
    if has_e then [ None ] else []
;;

let can_play_from_top_of_library t seat (obj : Cr_object.t) =
  let eval = evaluate_battlefield t in
  let has_citadel =
    has_active_static t ~controller:seat (function
      | Play_from_top_life -> true
      | _ -> false)
  in
  let has_attached_chip =
    List.exists t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval id with
      | Some o, Some ev
        when (not o.phased_out)
             && (not ev.abilities_removed)
             && Seat.equal ev.controller seat
             && Option.is_some o.attached_to ->
        List.mem
          (Dsl.lookup o.oracle).statics
          Play_from_top_when_attached
          ~equal:Dsl.Static_def.equal
      | _ -> false)
  in
  let has_forge =
    has_active_static t ~controller:seat (function
      | Play_artifacts_colorless_from_top -> true
      | _ -> false)
  in
  let is_artifact_or_colorless =
    List.mem obj.oracle.types Artifact ~equal:Card.Card_type.equal
    || List.is_empty obj.oracle.mana_cost.colored
  in
  if has_attached_chip
  then `Yes_normal
  else if has_citadel
  then `Yes_citadel
  else if has_forge
          && (not (Card.Oracle_card.is_land obj.oracle))
          && is_artifact_or_colorless
  then `Yes_normal
  else `No
;;

let legal_priority_choices_with_internal t seat
  : (Action.Legal_choice.t * internal_action) list
  =
  let p = player t seat in
  let eval = evaluate_battlefield t in
  let can_sorcery =
    Seat.equal seat t.active_seat && Phase.is_main t.phase && List.is_empty t.stack
  in
  let has_liberator =
    has_active_static t ~controller:seat (function
      | Grant_flash_to_artifacts_colorless -> true
      | _ -> false)
  in
  let controls_commander =
    List.exists t.battlefield ~f:(fun id ->
      match find_obj t id, Map.find eval id with
      | Some o, Some ev ->
        (not o.phased_out) && o.is_commander && Seat.equal ev.controller seat
      | _ -> false)
  in
  let out = ref [] in
  let push choice internal = out := (choice, internal) :: !out in
  (* 1. Land plays from hand, top of library (Citadel / Reality Chip), and impulse exile *)
  if can_sorcery && t.lands_played_this_turn = 0
  then (
    let consider_land from_zone id =
      let obj = obj_exn t id in
      let def = Dsl.lookup obj.oracle in
      if Card.Oracle_card.is_land obj.oracle
      then
        push
          (Action.Legal_choice.Play_land { card_id = id; card_name = obj.oracle.name })
          (Int_play_land { obj_id = id; from_zone; mdfc_land = None })
      else (
        match def.mdfc_land with
        | Some mdfc ->
          push
            (Action.Legal_choice.Play_land
               { card_id = id
               ; card_name = sprintf "%s // %s [Land]" obj.oracle.name mdfc.name
               })
            (Int_play_land { obj_id = id; from_zone; mdfc_land = Some mdfc })
        | None -> ())
    in
    List.iter p.hand ~f:(consider_land Hand);
    (match p.library with
     | top_id :: _ ->
       let top = obj_exn t top_id in
       (match can_play_from_top_of_library t seat top with
        | `Yes_normal | `Yes_citadel -> consider_land Library top_id
        | `No -> ())
     | [] -> ());
    List.iter p.exile ~f:(fun id ->
      let obj = obj_exn t id in
      match obj.exiled_playable_by with
      | Some (s, exp_turn) when Seat.equal s seat && t.turn <= exp_turn ->
        consider_land Exile id
      | _ -> ()));
  (* 2. Casting spells from Command Zone, Hand, Top of Library, Graveyard
     (Flashback/Retrace/Emry), Impulse Exile *)
  let consider_spell ~from_zone ~pay_with_citadel_life id =
    let obj = obj_exn t id in
    if Card.Oracle_card.is_land obj.oracle
    then ()
    else (
      let def = Dsl.lookup obj.oracle in
      let has_flash =
        Card.Oracle_card.is_instant_speed obj.oracle
        || List.mem def.extra_keywords Flash ~equal:Cr_keyword.equal
        || (has_liberator
            && (List.mem obj.oracle.types Artifact ~equal:Card.Card_type.equal
                || List.is_empty obj.oracle.mana_cost.colored))
      in
      let timing_ok = can_sorcery || has_flash in
      if timing_ok
      then (
        let from_cz = Zone.equal from_zone Command in
        let is_instant = List.mem obj.oracle.types Instant ~equal:Card.Card_type.equal in
        let try_cast
          ~label_suffix
          ~use_overload
          ~use_flashback
          ~use_retrace
          ~free_commander
          ~spec
          =
          let cost, cmd_life =
            effective_spell_cost
              t
              seat
              obj
              ~from_command_zone:from_cz
              ~use_overload
              ~use_flashback
              ~free_commander
          in
          let extra_life =
            cmd_life + Option.value def.additional_life_or_discard ~default:0
          in
          let x_val =
            if cost.x_count > 0 && not pay_with_citadel_life
            then
              Cr_mana.max_affordable_x
                ~pool:p.mana_pool
                ~sources:(untapped_mana_sources t seat)
                ~cost
                ~life_available:(p.life - extra_life)
                ()
            else 0
          in
          let affordable =
            if pay_with_citadel_life
            then p.life > Cr_mana_cost.mana_value cost + extra_life
            else if use_retrace
                    && not
                         (List.exists p.hand ~f:(fun hid ->
                            Card.Oracle_card.is_land (obj_exn t hid).oracle))
            then false
            else if cost.x_count > 0 && x_val <= 0
            then false
            else
              Option.is_some
                (solve_spell_payment t seat obj ~cost ~extra_life ~x:x_val ~leave_open:[])
          in
          if affordable
          then (
            let targets = enumerate_targets_for_spec t ~caster:seat ~is_instant spec in
            List.iter targets ~f:(fun target ->
              push
                (Action.Legal_choice.Cast_spell
                   { card_id = id
                   ; card_name = obj.oracle.name ^ label_suffix
                   ; from_command_zone = from_cz
                   ; effective_mana_value = Cr_mana_cost.mana_value ~x:x_val cost
                   ; target
                   })
                (Int_cast_spell
                   { obj_id = id
                   ; from_zone
                   ; target
                   ; use_overload
                   ; use_flashback
                   ; use_retrace
                   ; pay_with_citadel_life
                   ; free_commander
                   ; x_value = x_val
                   })))
        in
        let main_spec =
          match def.aura_target with
          | Some at -> at
          | None -> def.spell_target
        in
        let zone_tag =
          match from_zone with
          | Library when pay_with_citadel_life -> " [Citadel]"
          | Library -> " [Top]"
          | Exile -> " [Exile]"
          | Graveyard -> " [GY]"
          | _ -> ""
        in
        if def.free_if_commander && controls_commander && not pay_with_citadel_life
        then
          try_cast
            ~label_suffix:(zone_tag ^ " [Free]")
            ~use_overload:false
            ~use_flashback:false
            ~use_retrace:false
            ~free_commander:true
            ~spec:main_spec
        else
          try_cast
            ~label_suffix:zone_tag
            ~use_overload:false
            ~use_flashback:false
            ~use_retrace:false
            ~free_commander:false
            ~spec:main_spec;
        (* Overload alternative *)
        if Option.is_some def.overload && not pay_with_citadel_life
        then
          try_cast
            ~label_suffix:(zone_tag ^ " [Overload]")
            ~use_overload:true
            ~use_flashback:false
            ~use_retrace:false
            ~free_commander:false
            ~spec:No_target))
  in
  List.iter
    p.command_zone
    ~f:(consider_spell ~from_zone:Command ~pay_with_citadel_life:false);
  List.iter p.hand ~f:(consider_spell ~from_zone:Hand ~pay_with_citadel_life:false);
  (match p.library with
   | top_id :: _ ->
     let top = obj_exn t top_id in
     (match can_play_from_top_of_library t seat top with
      | `Yes_normal ->
        consider_spell ~from_zone:Library ~pay_with_citadel_life:false top_id
      | `Yes_citadel ->
        consider_spell ~from_zone:Library ~pay_with_citadel_life:true top_id
      | `No -> ())
   | [] -> ());
  List.iter p.exile ~f:(fun id ->
    let obj = obj_exn t id in
    match obj.exiled_playable_by with
    | Some (s, exp_turn) when Seat.equal s seat && t.turn <= exp_turn ->
      consider_spell ~from_zone:Exile ~pay_with_citadel_life:false id
    | _ -> ());
  (* Graveyard casts: Flashback, Retrace, Emry *)
  List.iter p.graveyard ~f:(fun id ->
    let obj = obj_exn t id in
    let def = Dsl.lookup obj.oracle in
    if Option.is_some def.flashback && can_sorcery
    then (
      let cost, _ =
        effective_spell_cost
          t
          seat
          obj
          ~from_command_zone:false
          ~use_overload:false
          ~use_flashback:true
          ~free_commander:false
      in
      if Option.is_some
           (solve_spell_payment t seat obj ~cost ~extra_life:0 ~x:0 ~leave_open:[])
      then
        push
          (Cast_spell
             { card_id = id
             ; card_name = obj.oracle.name ^ " [Flashback]"
             ; from_command_zone = false
             ; effective_mana_value = Cr_mana_cost.mana_value cost
             ; target = None
             })
          (Int_cast_spell
             { obj_id = id
             ; from_zone = Graveyard
             ; target = None
             ; use_overload = false
             ; use_flashback = true
             ; use_retrace = false
             ; pay_with_citadel_life = false
             ; free_commander = false
             ; x_value = 0
             }))
    else if Option.equal Ids.Card_instance_id.equal p.emry_castable_artifact (Some id)
    then consider_spell ~from_zone:Graveyard ~pay_with_citadel_life:false id);
  (* 3. Activated abilities on battlefield permanents (and Metalwork Colossus from GY) *)
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev
      when (not obj.phased_out)
           && (not ev.abilities_removed)
           && Seat.equal ev.controller seat ->
      let def = Dsl.lookup obj.oracle in
      List.iteri def.activated ~f:(fun ability_index ab ->
        if Zone.equal ab.from_zone Battlefield
           && ((not ab.once_per_turn) || obj.activated_this_turn = 0)
        then (
          let timing_ok =
            match ab.timing with
            | Instant_speed -> true
            | Sorcery_speed -> can_sorcery
            | Your_turn_only -> Seat.equal seat t.active_seat
          in
          let tap_ok =
            (not ab.cost.tap_self)
            || ((not obj.tapped)
                && ((not (Evaluated_characteristics.is_creature ev))
                    || (not obj.summoning_sick)
                    || Evaluated_characteristics.has_keyword ev Haste))
          in
          let life_cost =
            ab.cost.pay_life
            +
            if ab.cost.pay_commander_colors_life
            then List.length p.commander_colors
            else 0
          in
          let life_ok = life_cost = 0 || p.life > life_cost in
          let discard_ok = (not ab.cost.discard_card) || not (List.is_empty p.hand) in
          let gy_ok = List.length p.graveyard >= ab.cost.exile_gy_cards in
          let counter_ok =
            match ab.cost.remove_counters with
            | None -> true
            | Some (ck, n) -> Cr_object.counter_count obj ck >= n
          in
          let sac_art_ok =
            ab.cost.sacrifice_artifacts = 0
            || Map.count eval ~f:(fun e ->
                 Seat.equal e.controller seat && Evaluated_characteristics.is_artifact e)
               >= ab.cost.sacrifice_artifacts
          in
          let sac_nonland_ok =
            ab.cost.sacrifice_nonlands = 0
            || Map.count eval ~f:(fun e ->
                 Seat.equal e.controller seat && not (Evaluated_characteristics.is_land e))
               >= ab.cost.sacrifice_nonlands
          in
          let sac_tok_ok =
            match ab.cost.sacrifice_token_named with
            | None -> true
            | Some tname ->
              List.exists t.battlefield ~f:(fun tid ->
                match find_obj t tid, Map.find eval tid with
                | Some to_, Some tev ->
                  to_.is_token
                  && Seat.equal tev.controller seat
                  && String.equal tev.name tname
                | _ -> false)
          in
          if timing_ok
             && tap_ok
             && life_ok
             && discard_ok
             && gy_ok
             && counter_ok
             && sac_art_ok
             && sac_nonland_ok
             && sac_tok_ok
          then (
            let x_val =
              if ab.cost.mana.x_count > 0
              then
                Cr_mana.max_affordable_x
                  ~pool:p.mana_pool
                  ~sources:(untapped_mana_sources t seat)
                  ~cost:ab.cost.mana
                  ()
              else 0
            in
            let mana_ok =
              (ab.cost.mana.x_count = 0 || x_val > 0)
              &&
              let sources =
                if ab.cost.tap_self
                then
                  List.filter (untapped_mana_sources t seat) ~f:(fun s ->
                    not (Ids.Card_instance_id.equal s.source_id id))
                else untapped_mana_sources t seat
              in
              Option.is_some
                (Cr_mana.solve_payment
                   ~pool:p.mana_pool
                   ~sources
                   ~cost:ab.cost.mana
                   ~x:x_val
                   ~life_available:(p.life - life_cost)
                   ())
            in
            if mana_ok
            then (
              let targets =
                enumerate_targets_for_spec t ~caster:seat ~exclude_id:id ab.target
              in
              List.iter targets ~f:(fun target ->
                push
                  (Cast_spell
                     { card_id = id
                     ; card_name = sprintf "Activate: %s — %s" ev.name ab.label
                     ; from_command_zone = false
                     ; effective_mana_value =
                         Cr_mana_cost.mana_value ~x:x_val ab.cost.mana
                     ; target
                     })
                  (Int_activate_ability
                     { obj_id = id; ability_index; target; x_value = x_val }))))))
    | _ -> ());
  List.iter p.hand ~f:(fun id ->
    let obj = obj_exn t id in
    let def = Dsl.lookup obj.oracle in
    (match def.cycling with
     | Some cyc_cost ->
       if Option.is_some
            (Cr_mana.solve_payment
               ~pool:p.mana_pool
               ~sources:(untapped_mana_sources t seat)
               ~cost:cyc_cost
               ())
       then
         push
           (Cast_spell
              { card_id = id
              ; card_name = obj.oracle.name ^ " [Cycling]"
              ; from_command_zone = false
              ; effective_mana_value = Cr_mana_cost.mana_value cyc_cost
              ; target = None
              })
           (Int_cycle { obj_id = id })
     | None -> ());
    match def.channel with
    | Some (ch_cost, ch_spec, _) ->
      let reduced =
        if String.equal obj.oracle.name "Otawara, Soaring City"
        then (
          let leg_creatures =
            Map.count eval ~f:(fun ev ->
              Seat.equal ev.controller seat
              && ev.is_legendary
              && Evaluated_characteristics.is_creature ev)
          in
          Cr_mana_cost.reduce_generic ch_cost leg_creatures)
        else ch_cost
      in
      if Option.is_some
           (Cr_mana.solve_payment
              ~pool:p.mana_pool
              ~sources:(untapped_mana_sources t seat)
              ~cost:reduced
              ())
      then
        List.iter (enumerate_targets_for_spec t ~caster:seat ch_spec) ~f:(fun target ->
          push
            (Cast_spell
               { card_id = id
               ; card_name = obj.oracle.name ^ " [Channel]"
               ; from_command_zone = false
               ; effective_mana_value = Cr_mana_cost.mana_value reduced
               ; target
               })
            (Int_channel { obj_id = id; target }))
    | None -> ());
  (Action.Legal_choice.Pass, Int_pass) :: List.rev !out
;;

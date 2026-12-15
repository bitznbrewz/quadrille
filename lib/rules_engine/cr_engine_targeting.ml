open! Core
open Quadrille_protocol
open Cr_types
open Cr_engine_state
open Cr_engine_eval
module Dsl = Cr_card_dsl

(* ========================================================================= *)
(* Cost Computation & Target Enumeration *)
(* ========================================================================= *)

let base_mana_cost t (obj : Cr_object.t) =
  let def = lookup_def t obj.oracle in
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
  let def = lookup_def t obj.oracle in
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
      | None -> base_mana_cost t obj)
    else if use_flashback
    then Option.value def.flashback ~default:(base_mana_cost t obj)
    else base_mana_cost t obj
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
      List.iter
        (lookup_def t (Option.value perm.copy_of ~default:perm.oracle)).statics
        ~f:(function
        | Cost_reduction_instants_sorceries n when is_inst_or_sorc ->
          reduction := !reduction + n
        | Cost_reduction_white n when is_white -> reduction := !reduction + n
        | Grant_affinity_to_creatures when is_creature ->
          reduction := !reduction + own_artifacts
        | Cost_reduction { card_types; colors; amount } ->
          let type_ok =
            List.is_empty card_types
            || List.exists card_types ~f:(fun ct ->
                 List.mem obj.oracle.types ct ~equal:Card.Card_type.equal)
          in
          let color_ok =
            List.is_empty colors
            || List.exists colors ~f:(fun c ->
                 List.mem obj.oracle.mana_cost.colored c ~equal:Card.Color.equal)
          in
          if type_ok && color_ok then reduction := !reduction + Int.max 0 amount
        | _ -> ())
    | _ -> ());
  Cr_mana_cost.reduce_generic with_tax !reduction, cmd_tax_life
;;

let solve_spell_payment t seat (obj : Cr_object.t) ~cost ~extra_life ~x ~leave_open =
  let p = player t seat in
  let eval = evaluate_battlefield t in
  let def = lookup_def t obj.oracle in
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

let strip_sac_mana_modes
  ~(no_sac_ids : Ids.Card_instance_id.Set.t)
  (sources : Cr_mana.Mana_source.t list)
  : Cr_mana.Mana_source.t list
  =
  List.filter_map sources ~f:(fun s ->
    if Set.mem no_sac_ids s.source_id
    then (
      let non_sac_modes =
        List.filter s.modes ~f:(function
          | Cr_mana.Mana_mode.Produce_choice { sacrifice_self; _ } -> not sacrifice_self
          | Produce_pair _ | Filter_pair _ -> true)
      in
      if List.is_empty non_sac_modes then None else Some { s with modes = non_sac_modes })
    else Some s)
;;

let select_activation_sacrifices
  t
  ~seat
  ~(obj : Cr_object.t)
  ~(ab : Dsl.Activated_ability_def.t)
  ~(eval : Evaluated_characteristics.t Ids.Card_instance_id.Map.t)
  ~(exclude_ids : Ids.Card_instance_id.Set.t)
  ~(prefer_last_ids : Ids.Card_instance_id.Set.t)
  : Ids.Card_instance_id.t list option
  =
  let used = ref exclude_ids in
  if ab.cost.sacrifice_self then used := Set.add !used obj.id;
  let pick_n count pred =
    if count <= 0
    then Some []
    else (
      let cands =
        List.filter t.battlefield ~f:(fun id ->
          (not (Set.mem !used id))
          &&
          match find_obj t id, Map.find eval id with
          | Some o, Some ev ->
            (not o.phased_out) && Seat.equal ev.controller seat && pred o ev
          | _ -> false)
      in
      let rank id =
        (if Ids.Card_instance_id.equal id obj.id then 2 else 0)
        + if Set.mem prefer_last_ids id then 1 else 0
      in
      let ordered =
        List.stable_sort cands ~compare:(fun a b -> Int.compare (rank a) (rank b))
      in
      if List.length ordered < count
      then None
      else (
        let chosen = List.take ordered count in
        List.iter chosen ~f:(fun cid -> used := Set.add !used cid);
        Some chosen))
  in
  let open Option.Let_syntax in
  let%bind arts =
    pick_n ab.cost.sacrifice_artifacts (fun o ev -> is_artifact_permanent t o ev)
  in
  let%bind nls =
    pick_n ab.cost.sacrifice_nonlands (fun _ ev ->
      not (Evaluated_characteristics.is_land ev))
  in
  let%bind crs =
    pick_n ab.cost.sacrifice_creatures (fun _ ev ->
      Evaluated_characteristics.is_creature ev)
  in
  let%bind toks =
    match ab.cost.sacrifice_token_named with
    | None -> Some []
    | Some tname ->
      pick_n 1 (fun o ev -> o.is_token && String.equal ev.name tname)
  in
  Some (arts @ nls @ crs @ toks)
;;

let solve_ability_activation_payment
  t
  ~seat
  ~(obj : Cr_object.t)
  ~(ab : Dsl.Activated_ability_def.t)
  ~x
  : (Cr_mana.Payment_plan.t * Ids.Card_instance_id.t list) option
  =
  let p = player t seat in
  let eval = evaluate_battlefield t in
  let life_cost =
    ab.cost.pay_life
    + if ab.cost.pay_commander_colors_life then List.length p.commander_colors else 0
  in
  if life_cost > 0 && p.life <= life_cost
  then None
  else (
    let exclude_mana =
      if ab.cost.tap_self
      then Ids.Card_instance_id.Set.singleton obj.id
      else Ids.Card_instance_id.Set.empty
    in
    let base_sources =
      untapped_mana_sources ~exclude_ids:exclude_mana t seat
      |> fun srcs ->
      if ab.cost.sacrifice_self
      then
        strip_sac_mana_modes ~no_sac_ids:(Ids.Card_instance_id.Set.singleton obj.id) srcs
      else srcs
    in
    let sac_mana_source_ids =
      List.filter_map base_sources ~f:(fun s ->
        let has_sac =
          List.exists s.modes ~f:(function
            | Cr_mana.Mana_mode.Produce_choice { sacrifice_self; _ } -> sacrifice_self
            | _ -> false)
        in
        if has_sac then Some s.source_id else None)
      |> Ids.Card_instance_id.Set.of_list
    in
    let try_mana_first () =
      match
        Cr_mana.solve_payment
          ~pool:p.mana_pool
          ~sources:base_sources
          ~cost:ab.cost.mana
          ~x
          ~life_available:(p.life - life_cost)
          ()
      with
      | None -> None
      | Some plan ->
        let mana_sac_ids =
          List.filter_map plan.activations ~f:(fun act ->
            if act.sacrifice_self then Some act.source_id else None)
          |> Ids.Card_instance_id.Set.of_list
        in
        (match
           select_activation_sacrifices
             t
             ~seat
             ~obj
             ~ab
             ~eval
             ~exclude_ids:mana_sac_ids
             ~prefer_last_ids:sac_mana_source_ids
         with
         | Some sac_ids -> Some (plan, sac_ids)
         | None -> None)
    in
    let try_sac_first () =
      match
        select_activation_sacrifices
          t
          ~seat
          ~obj
          ~ab
          ~eval
          ~exclude_ids:Ids.Card_instance_id.Set.empty
          ~prefer_last_ids:sac_mana_source_ids
      with
      | None -> None
      | Some sac_ids ->
        let sac_set = Ids.Card_instance_id.Set.of_list sac_ids in
        let sources_after_sac = strip_sac_mana_modes ~no_sac_ids:sac_set base_sources in
        (match
           Cr_mana.solve_payment
             ~pool:p.mana_pool
             ~sources:sources_after_sac
             ~cost:ab.cost.mana
             ~x
             ~life_available:(p.life - life_cost)
             ()
         with
         | Some plan -> Some (plan, sac_ids)
         | None -> None)
    in
    match try_mana_first () with
    | Some _ as ok -> ok
    | None -> try_sac_first ())
;;

let enumerate_targets_for_spec = Cr_engine_eval.enumerate_targets_for_spec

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
          (lookup_def t (Option.value o.copy_of ~default:o.oracle)).statics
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
  let extra_land_drops =
    List.fold t.battlefield ~init:0 ~f:(fun acc id ->
      match find_obj t id, Map.find eval id with
      | Some perm, Some ev
        when (not perm.phased_out)
             && (not ev.abilities_removed)
             && Seat.equal ev.controller seat ->
        List.fold
          (lookup_def t (Option.value perm.copy_of ~default:perm.oracle)).statics
          ~init:acc
          ~f:(fun a -> function
            | Additional_land_drops n -> a + Int.max 0 n
            | _ -> a)
      | _ -> acc)
  in
  if can_sorcery && t.lands_played_this_turn < 1 + extra_land_drops
  then (
    let consider_land from_zone id =
      let obj = obj_exn t id in
      let def = lookup_def t obj.oracle in
      if Card.Oracle_card.is_land obj.oracle
      then
        push
          (Action.Legal_choice.Play_land { card_id = id; card_name = obj.oracle.name })
          (Int_play_land { obj_id = id; from_zone; mdfc_land = None });
      match def.mdfc_land with
      | Some mdfc ->
        push
          (Action.Legal_choice.Play_land
             { card_id = id
             ; card_name =
                 sprintf "%s // %s [Land]" (Dsl.front_face_name obj.oracle.name) mdfc.name
             })
          (Int_play_land { obj_id = id; from_zone; mdfc_land = Some mdfc })
      | None -> ()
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
  let consider_spell ?(flashback_only = false) ~from_zone ~pay_with_citadel_life id =
    let obj = obj_exn t id in
    if Card.Oracle_card.is_land obj.oracle
    then ()
    else (
      let def = lookup_def t obj.oracle in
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
        if flashback_only
        then
          try_cast
            ~label_suffix:" [Flashback]"
            ~use_overload:false
            ~use_flashback:true
            ~use_retrace:false
            ~free_commander:false
            ~spec:def.spell_target
        else (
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
              ~spec:No_target)))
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
    let def = lookup_def t obj.oracle in
    if Option.is_some def.flashback
    then
      consider_spell
        ~flashback_only:true
        ~from_zone:Graveyard
        ~pay_with_citadel_life:false
        id
    else if Option.equal Ids.Card_instance_id.equal p.emry_castable_artifact (Some id)
    then consider_spell ~from_zone:Graveyard ~pay_with_citadel_life:false id);
  (* 3. Activated abilities on battlefield permanents (and Metalwork Colossus from GY) *)
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev
      when (not obj.phased_out)
           && (not ev.abilities_removed)
           && Seat.equal ev.controller seat ->
      let def = lookup_def t (Option.value obj.copy_of ~default:obj.oracle) in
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
          if timing_ok && tap_ok && life_ok && discard_ok && gy_ok && counter_ok
          then (
            let x_val =
              if ab.cost.mana.x_count > 0
              then (
                let exclude_mana =
                  if ab.cost.tap_self
                  then Ids.Card_instance_id.Set.singleton id
                  else Ids.Card_instance_id.Set.empty
                in
                let raw_max =
                  Cr_mana.max_affordable_x
                    ~pool:p.mana_pool
                    ~sources:(untapped_mana_sources ~exclude_ids:exclude_mana t seat)
                    ~cost:ab.cost.mana
                    ~life_available:(p.life - life_cost)
                    ()
                in
                let rec find_x xv =
                  if xv <= 0
                  then 0
                  else if Option.is_some
                            (solve_ability_activation_payment t ~seat ~obj ~ab ~x:xv)
                  then xv
                  else find_x (xv - 1)
                in
                find_x raw_max)
              else 0
            in
            let payment_ok =
              (ab.cost.mana.x_count = 0 || x_val > 0)
              && Option.is_some
                   (solve_ability_activation_payment t ~seat ~obj ~ab ~x:x_val)
            in
            if payment_ok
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
    let def = lookup_def t obj.oracle in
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

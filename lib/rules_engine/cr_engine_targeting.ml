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
    if free_commander || (Zone.equal obj.zone Exile && Option.equal String.equal obj.chosen_label (Some "Urza"))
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
  if has_active_perm_named t ~controller:seat "Heliod, the Warped Eclipse" then
    reduction := List.sum (module Int) (opponents_in_game t seat)
      ~f:(fun s -> (player t s).cards_drawn_this_turn);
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
        | Grant_affinity_to_creatures when is_creature || def.is_planeswalker ->
          reduction := !reduction + own_artifacts
        | _ -> ())
    | _ -> ());
  Cr_mana_cost.reduce_generic with_tax !reduction, cmd_tax_life
;;

let solve_spell_payment ?delve_options t seat (obj : Cr_object.t) ~cost ~extra_life ~x ~leave_open =
  let p = player t seat in
  let eval = evaluate_battlefield t in
  let def = Dsl.lookup obj.oracle in
  let krrik_active =
    has_active_static t ~controller:seat (function
      | Krrik_phyrexian_black -> true
      | _ -> false)
  in
  let delve_cards =
    if List.mem def.extra_keywords Delve ~equal:Cr_keyword.equal
    then List.filter (Option.value delve_options ~default:p.graveyard) ~f:(fun id ->
      not (Ids.Card_instance_id.equal id obj.id))
    else []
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
  if life_avail < 0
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
  if Evaluated_characteristics.has_keyword ev Shroud
     || (is_opp && Evaluated_characteristics.has_keyword ev Hexproof)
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
      if op.alive && not op.hexproof_this_turn && not op.teferis_protection_active
      then Some (Some (Action.Target.Player opp))
      else None)
  in
  let all_players =
    List.filter_map (all_seats t) ~f:(fun s ->
      let sp = player t s in
      if sp.alive && (Seat.equal caster s || not sp.hexproof_this_turn) && not sp.teferis_protection_active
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
    (* Offer ALL legal targets: opposing creatures, opposing players, own creatures, self *)
    let opp_creatures =
      bf_targets (fun obj ev ->
        (not (Seat.equal ev.controller caster))
        && (Evaluated_characteristics.is_creature ev || (Dsl.lookup (Cr_object.current_face obj)).is_planeswalker))
    in
    let own_creatures =
      bf_targets (fun obj ev ->
        Seat.equal ev.controller caster && (Evaluated_characteristics.is_creature ev || (Dsl.lookup (Cr_object.current_face obj)).is_planeswalker))
    in
    let self_player =
      if (player t caster).alive && not (player t caster).teferis_protection_active then [ Some (Action.Target.Player caster) ] else []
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
           && not sp.teferis_protection_active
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
  | Target_artifact_creature_enchantment_or_planeswalker ->
    bf_targets (fun obj ev ->
      Evaluated_characteristics.is_artifact ev || Evaluated_characteristics.is_creature ev
      || Evaluated_characteristics.is_enchantment ev || (Dsl.lookup (Cr_object.current_face obj)).is_planeswalker)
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
  | Target_creature_or_planeswalker ->
    bf_targets (fun o ev -> Evaluated_characteristics.is_creature ev || (Dsl.lookup (Cr_object.current_face o)).is_planeswalker)
  | Target_creature_land_or_planeswalker ->
    bf_targets (fun o ev ->
      Evaluated_characteristics.is_creature ev || Evaluated_characteristics.is_land ev
      || (Dsl.lookup (Cr_object.current_face o)).is_planeswalker)
  | Target_single_target_spell_or_ability ->
    List.filter_map t.stack ~f:(fun item ->
      let single = match item.kind with
        | Spell sp -> List.is_empty sp.selected
        | Triggered { eff = (Deathmark (Some _) | Falcon_give (_ :: _)); _ } -> false
        | _ -> true in
      if single && Option.is_some item.target && not (Target_spec.equal item.target_rule No_target)
      then Some (Some (Action.Target.Stack_item item.stack_id)) else None)
  | Target_spell -> stack_targets (fun _ _ -> true)
  | Target_noncreature_spell ->
    stack_targets (fun _ face -> not (Card.Oracle_card.is_creature face))
  | Target_enchantment_instant_or_sorcery_spell ->
    stack_targets (fun _ face ->
      List.mem face.types Enchantment ~equal:Card.Card_type.equal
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
  | Target_gy_card | Target_own_gy_creature | Target_own_gy_artifact
  | Target_own_gy_instant_or_sorcery | Target_own_gy_enchantment ->
    let seats = if Target_spec.equal spec Target_gy_card then all_seats t else [ caster ] in
    List.concat_map seats ~f:(fun seat ->
      List.filter_map (player t seat).graveyard ~f:(fun id ->
        let o = (obj_exn t id).oracle in
        let has typ = List.mem o.types typ ~equal:Card.Card_type.equal in
        let ok = match spec with
          | Target_own_gy_creature -> Card.Oracle_card.is_creature o
          | Target_own_gy_artifact -> has Artifact && not (Dsl.lookup o).is_planeswalker
          | Target_own_gy_instant_or_sorcery -> has Instant || has Sorcery
          | Target_own_gy_enchantment -> has Enchantment
          | _ -> true
        in
        if ok then Some (Some (Action.Target.Permanent id)) else None))
;;

let legal_modes t ~caster ~is_instant ?exclude_spell modes =
  List.filter modes ~f:(fun (_, spec, _) ->
    List.exists (enumerate_targets_for_spec t ~caster ~is_instant spec) ~f:(function
      | Some (Stack_item id) -> not (Option.exists exclude_spell ~f:(Ids.Stack_item_id.equal id))
      | _ -> true))
;;

type top_permissions =
  { play_land : bool
  ; cast_normally : bool
  ; cast_for_life : bool
  }

let top_permissions t seat (obj : Cr_object.t) =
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
    (List.mem obj.oracle.types Artifact ~equal:Card.Card_type.equal
     && not (Dsl.lookup obj.oracle).is_planeswalker)
    || List.is_empty obj.oracle.mana_cost.colored
  in
  { play_land = has_attached_chip || has_citadel
  ; cast_normally = has_attached_chip || (has_forge && is_artifact_or_colorless)
  ; cast_for_life = has_citadel
  }
;;

let activation_sources t seat (obj : Cr_object.t) (ab : Dsl.Activated_ability_def.t) =
  List.filter (untapped_mana_sources t seat) ~f:(fun s ->
    not (ab.cost.tap_self && Ids.Card_instance_id.equal s.source_id obj.id))
;;

let activation_life_cost p (ab : Dsl.Activated_ability_def.t) =
  ab.cost.pay_life + if ab.cost.pay_commander_colors_life then List.length p.commander_colors else 0
;;

let solve_activation ?(reserved = []) t seat obj (ab : Dsl.Activated_ability_def.t) ~x =
  let p = player t seat in
  let sources =
    List.filter_map (activation_sources t seat obj ab) ~f:(fun source ->
      if not (List.mem reserved source.source_id ~equal:Ids.Card_instance_id.equal)
      then Some source
      else (
        let modes = List.filter source.modes ~f:(function
          | Produce_choice { sacrifice_self = true; _ } -> false
          | _ -> true)
        in
        Option.some_if (not (List.is_empty modes)) { source with modes }))
  in
  Cr_mana.solve_payment ~pool:p.mana_pool ~sources
    ~cost:ab.cost.mana ~x ~life_available:(p.life - activation_life_cost p ab)
    ~krrik_active:(has_active_static t ~controller:seat (function Krrik_phyrexian_black -> true | _ -> false))
    ()
;;

let crew_power t id =
  let ev = Map.find_exn (evaluate_battlefield t) id in
  Evaluated_characteristics.effective_power ev
  + if (obj_exn t id).is_token && String.equal ev.name "Pilot" then 2 else 0
;;

(* These are costs and choices, never targets. In particular, shroud and
   summoning sickness do not prevent a creature from crewing. *)
let activation_options t seat (obj : Cr_object.t) (ab : Dsl.Activated_ability_def.t) =
  let eval = evaluate_battlefield t in
  let own pred =
    List.filter t.battlefield ~f:(fun id ->
      match Map.find eval id with
      | Some ev -> Seat.equal ev.controller seat && not (obj_exn t id).phased_out && pred id ev
      | None -> false)
  in
  let other id = not (Ids.Card_instance_id.equal id obj.id) in
  let untapped id = not (obj_exn t id).tapped in
  let label id = sprintf "%s (#%d)" (Cr_object.current_face (obj_exn t id)).name (Ids.Card_instance_id.to_int id) in
  let cards n ids = Some (n, n, List.map ids ~f:(fun id -> label id, Pay_card id)) in
  let mana id sym = Pay_mana_mode (Some id, seat, sym) in
  match ab.eff with
  | Activate_donation (kind, _) ->
    let recipients =
      match kind with `Trader -> all_seats t | _ -> opponents_in_game t seat
    in
    Some (1, 1, List.filter_map recipients ~f:(fun s ->
      Option.some_if ((player t s).alive && not (player t s).teferis_protection_active)
        (Seat.to_string s, Choose_recipient s)))
  | Give_colorless ->
    Some (1, 1, List.filter_map (all_seats t) ~f:(fun s ->
      Option.some_if (player t s).alive (Seat.to_string s, Pay_mana_mode (None, s, Colorless))))
  | Tap_artifact_for_blue | Tap_other_for_colorless | Tap_creature_for_color ->
    let ids = own (fun id ev ->
      untapped id &&
      match ab.eff with
      | Tap_artifact_for_blue -> Evaluated_characteristics.is_artifact ev
      | Tap_other_for_colorless ->
        other id && (Evaluated_characteristics.is_creature ev || Evaluated_characteristics.is_artifact ev)
      | _ -> other id && Evaluated_characteristics.is_creature ev)
    in
    Some (1, 1, List.concat_map ids ~f:(fun id ->
      match ab.eff with
      | Tap_artifact_for_blue -> [ label id, mana id (Color U) ]
      | Tap_other_for_colorless -> [ label id, mana id Colorless ]
      | _ -> List.map Card.Color.all ~f:(fun c ->
          sprintf "%s — {%s}" (label id) (Card.Color.to_symbol c), mana id (Color c))))
  | Crew required ->
    let ids = own (fun id ev -> other id && untapped id && Evaluated_characteristics.is_creature ev) in
    let power id = crew_power t id in
    let ids = List.stable_sort ids ~compare:(fun a b -> Int.compare (power b) (power a)) in
    let rec minimum n left = function
      | _ when left <= 0 -> n
      | [] -> n + 1
      | id :: rest -> minimum (n+1) (left - power id) rest
    in
    Some (minimum 0 required ids, List.length ids,
          List.map ids ~f:(fun id -> sprintf "%s — power %d" (label id) (power id), Pay_card id))
  | _ when Option.is_some ab.cost.sacrifice_token_named ->
    let name = Option.value_exn ab.cost.sacrifice_token_named in
    cards 1 (own (fun id ev -> (obj_exn t id).is_token && String.equal ev.name name))
  | _ when ab.cost.sacrifice_artifacts > 0 ->
    let n = ab.cost.sacrifice_artifacts in
    let artifacts = own (fun _ ev -> Evaluated_characteristics.is_artifact ev) in
    (* A rock may tap before being sacrificed, but a Treasure spent for
       mana cannot also pay the sacrifice cost. Reserve non-Treasures first. *)
    let treasure id = List.mem (Map.find_exn eval id).subtypes Treasure ~equal:Subtype.equal in
    let other, treasures = List.partition_tf artifacts ~f:(fun id -> not (treasure id)) in
    let ordered = other @ treasures in
    if List.is_empty treasures
       || Option.is_some (solve_activation ~reserved:(List.take ordered n) t seat obj ab ~x:0)
    then cards n ordered
    else cards n []
  | _ when ab.cost.sacrifice_nonlands > 0 ->
    cards ab.cost.sacrifice_nonlands (own (fun _ ev -> not (Evaluated_characteristics.is_land ev)))
  | _ when ab.cost.discard_card -> cards 1 (player t seat).hand
  | _ when ab.cost.exile_gy_cards > 0 -> cards ab.cost.exile_gy_cards (player t seat).graveyard
  | _ -> None
;;

let attacking t id =
  (match t.phase with Declare_attackers | Declare_blockers | Combat_damage | End_combat -> true | _ -> false)
  && List.exists t.combat.attacks ~f:(fun a -> Ids.Card_instance_id.equal id a.attacker)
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
          (Int_play_land { obj_id = id; from_zone; mdfc_land = None });
      Option.iter def.mdfc_land ~f:(fun mdfc ->
        push
          (Action.Legal_choice.Play_land
             { card_id = id
             ; card_name = sprintf "%s // %s [Land]" obj.oracle.name mdfc.name
             })
          (Int_play_land { obj_id = id; from_zone; mdfc_land = Some mdfc }))
    in
    List.iter p.hand ~f:(consider_land Hand);
    (match p.library with
     | top_id :: _ ->
       let top = obj_exn t top_id in
       if (top_permissions t seat top).play_land then consider_land Library top_id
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
        has_active_perm_named t ~controller:seat "Heliod, the Warped Eclipse"
        || Card.Oracle_card.is_instant_speed obj.oracle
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
            cmd_life + (if List.exists p.hand ~f:(fun id -> not (Ids.Card_instance_id.equal obj.id id)) then 0 else Option.value def.additional_life_or_discard ~default:0)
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
            then p.life >= Cr_mana_cost.mana_value (base_mana_cost obj) + extra_life
            else if use_retrace
                    && not
                         (List.exists p.hand ~f:(fun hid ->
                            Card.Oracle_card.is_land (obj_exn t hid).oracle))
            then false
            else
              Option.is_some
                (solve_spell_payment t seat obj ~cost ~extra_life ~x:x_val ~leave_open:[])
          in
          if affordable
          then (
            let legal spec = enumerate_targets_for_spec t ~caster:seat ~is_instant spec in
            let targets =
              match def.spell_effect with
              | Modal { modes; min_choices; _ } when
                  List.length (legal_modes t ~caster:seat ~is_instant modes) < min_choices -> []
              | Revival_revenge when not use_overload ->
                List.filter (legal spec) ~f:(function
                  | Some (Permanent id) -> Card.Oracle_card.mana_value (obj_exn t id).oracle <= 3
                  | _ -> false)
              | Donate_target_to_opponent when List.is_empty (legal Opponent_player) -> []
              | Exchange_control_targets ->
                let options = legal spec in
                List.filter options ~f:(function
                  | Some (Permanent a) ->
                    List.exists options ~f:(function
                      | Some (Permanent b) when not (Ids.Card_instance_id.equal a b) ->
                        List.exists (Map.find_exn eval a).types ~f:(fun ty ->
                          List.mem (Map.find_exn eval b).types ty ~equal:Card.Card_type.equal)
                      | _ -> false)
                  | _ -> false)
              | _ -> legal spec
            in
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
        if Zone.equal from_zone Graveyard && List.mem def.extra_keywords Retrace ~equal:Cr_keyword.equal
           && not p.great_work_access
        then try_cast ~label_suffix:" [Retrace]" ~use_overload:false ~use_flashback:false
               ~use_retrace:true ~free_commander:false ~spec:main_spec
        else if def.free_if_commander && controls_commander && not pay_with_citadel_life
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
           && (not (String.equal obj.oracle.name "Haliya, Guided by Light") || Zone.equal from_zone Hand)
        then (
          let label, spec =
            match obj.oracle.name with
            | "Coveted Falcon" -> "Disguise", Target_spec.No_target
            | "Revival" -> "Revenge", Target_spec.Opponent_player
            | "Haliya, Guided by Light" -> "Warp", No_target
            | "Birgi, God of Storytelling" -> "Harnfel, Horn of Bounty", No_target
            | "Coruscation Mage" -> "Offspring", No_target
            | _ -> "Overload", No_target
          in
          try_cast
            ~label_suffix:(zone_tag ^ " [" ^ label ^ "]")
            ~use_overload:true
            ~use_flashback:false
            ~use_retrace:false
            ~free_commander:false
            ~spec)))
  in
  List.iter
    p.command_zone
    ~f:(consider_spell ~from_zone:Command ~pay_with_citadel_life:false);
  List.iter p.hand ~f:(consider_spell ~from_zone:Hand ~pay_with_citadel_life:false);
  (match p.library with
   | top_id :: _ ->
     let top = obj_exn t top_id in
     let permissions = top_permissions t seat top in
     if permissions.cast_normally then
       consider_spell ~from_zone:Library ~pay_with_citadel_life:false top_id;
     if permissions.cast_for_life then
       consider_spell ~from_zone:Library ~pay_with_citadel_life:true top_id
   | [] -> ());
  List.iter p.exile ~f:(fun id ->
    let obj = obj_exn t id in
    match obj.exiled_playable_by with
    | Some (s, exp_turn) when Seat.equal s seat && t.turn <= exp_turn ->
      consider_spell ~from_zone:Exile ~pay_with_citadel_life:false id
    | _ -> ());
  if p.great_work_access then
    List.iter (all_seats t) ~f:(fun s ->
      List.iter (player t s).graveyard ~f:(fun id ->
        let types = (obj_exn t id).oracle.types in
        if List.mem types Instant ~equal:Card.Card_type.equal || List.mem types Sorcery ~equal:Card.Card_type.equal
        then consider_spell ~from_zone:Graveyard ~pay_with_citadel_life:false id));
  (* Graveyard casts: Flashback, Retrace, Emry *)
  List.iter p.graveyard ~f:(fun id ->
    let obj = obj_exn t id in
    let def = Dsl.lookup obj.oracle in
    if List.mem def.extra_keywords Retrace ~equal:Cr_keyword.equal && not p.great_work_access
    then consider_spell ~from_zone:Graveyard ~pay_with_citadel_life:false id
    else if Option.is_some def.flashback && can_sorcery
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
  let metalcraft =
    lazy (has_active_perm_named t ~controller:seat "Puresteel Paladin"
          && Map.count eval ~f:(fun ev -> Seat.equal seat ev.controller
             && Evaluated_characteristics.is_artifact ev) >= 3)
  in
  let offer (obj : Cr_object.t) (ev : Evaluated_characteristics.t option)
      (ab : Dsl.Activated_ability_def.t) =
    let id = obj.id in
    let is_creature = Option.exists ev ~f:Evaluated_characteristics.is_creature in
    let has kw = Option.exists ev ~f:(fun e -> Evaluated_characteristics.has_keyword e kw) in
    let used =
      if (Dsl.lookup (Cr_object.current_face obj)).is_planeswalker || Dsl.Effect.equal ab.eff Vivi_add_mana
      then obj.activated_this_turn > 0
      else List.mem obj.used_abilities ab.label ~equal:String.equal
    in
    let boast = Dsl.Activated_ability_def.equal_timing ab.timing Boast in
    if Zone.equal ab.from_zone obj.zone && (boast || not ab.once_per_turn || not used)
    then (
      let timing_ok =
        match ab.timing with
        | Instant_speed -> true
        | Sorcery_speed -> can_sorcery
        | Opponent_turn_only -> not (Seat.equal seat t.active_seat)
        | Your_turn_only -> Seat.equal seat t.active_seat
        | Boast ->
          let limit = if Seat.equal seat t.active_seat && has_active_static t ~controller:seat
            (Dsl.Static_def.equal Boast_twice) then 2 else 1 in
          List.mem obj.used_abilities "Attacked" ~equal:String.equal
          && List.count obj.used_abilities ~f:(String.equal ab.label) < limit
      in
      let tap_ok =
        (not ab.cost.tap_self)
        || ((not obj.tapped)
            && ((not is_creature) || not obj.summoning_sick || has Haste))
      in
      let life_cost = activation_life_cost p ab in
      let life_ok = life_cost = 0 || p.life >= life_cost in
      let options_ok =
        match activation_options t seat obj ab with
        | None -> true
        | Some (n, _, options) -> List.length options >= n
      in
      let counter_ok =
        match ab.cost.remove_counters with
        | None -> true
        | Some (ck, n) -> Cr_object.counter_count obj ck >= n
      in
      let power = Option.value_map ev ~default:0 ~f:Evaluated_characteristics.effective_power in
      let condition_ok =
        match ab.eff with
        | Transform_urabrask -> p.instants_sorceries_cast >= 3
        | Vivi_add_mana -> power > 0
        | Switch_power_toughness ->
          List.exists t.active_effects ~f:(fun e ->
            Cr_layers.Filter.equal e.filter (Specific id)
            && Cr_layers.Modification.equal e.modification (Set_base_pt (1, 4)))
        | Tap_enchanted_to_untap ->
          Option.exists obj.attached_to ~f:(fun tid ->
            not (obj_exn t tid).tapped &&
            Option.exists (Map.find eval tid) ~f:(fun e -> List.mem e.colors W ~equal:Card.Color.equal))
        | Mantle_pump -> obj.tapped && (not obj.summoning_sick || has Haste)
        | _ -> true
      in
      if timing_ok && tap_ok && life_ok && options_ok && counter_ok && condition_ok
      then (
        let x_val =
          if ab.cost.mana.x_count > 0
          then Cr_mana.max_affordable_x ~pool:p.mana_pool ~sources:(activation_sources t seat obj ab)
                 ~cost:ab.cost.mana ~life_available:(p.life - life_cost) ()
          else 0
        in
        let mana_ok = Option.is_some (solve_activation t seat obj ab ~x:x_val) in
        if mana_ok
        then (
          let targets =
            let exclude_id =
              match ab.eff, ab.target with
              | (Equip_self_to_target | Reconfigure_toggle), _ | _, Target_other_own_permanent -> Some id
              | _ -> None
            in
            let targets = enumerate_targets_for_spec t ~caster:seat ?exclude_id ab.target in
            match ab.eff with
            | Return_gy_card_to_hand _ | Emry_allow_cast_gy_artifact ->
              List.filter_map p.graveyard ~f:(fun gid ->
                let o = (obj_exn t gid).oracle in
                let valid =
                  match ab.target with
                  | Target_own_gy_creature -> Card.Oracle_card.is_creature o
                  | Target_own_gy_artifact ->
                    List.mem o.types Artifact ~equal:Card.Card_type.equal && not (Dsl.lookup o).is_planeswalker
                  | _ -> false
                in
                Option.some_if valid (Some (Action.Target.Permanent gid)))
            | Withdraw_attacker ->
              List.filter targets ~f:(function Some (Permanent tid) -> attacking t tid | _ -> false)
            | Tap_enchanted_to_untap ->
              List.filter targets ~f:(function
                | Some (Permanent tid) ->
                  let e = Map.find_exn eval tid in
                  Evaluated_characteristics.is_artifact e || Evaluated_characteristics.is_land e
                  || Evaluated_characteristics.is_creature e
                | _ -> false)
            | Target_cant_be_blocked_eot | Add_counters_target (Stun, _) -> None :: targets
            | Reconfigure_toggle when Option.is_some obj.attached_to -> None :: targets
            | _ -> targets
          in
          let display_label =
            match ab.eff with
            | Dsl.Effect.Vivi_add_mana ->
              let pow = power in
              sprintf "Add %d mana ({U}/{R})" pow
            | _ -> ab.label
          in
          List.iter targets ~f:(fun target ->
            let display_label =
              match target with
              | Some (Permanent gid) when Zone.equal (obj_exn t gid).zone Graveyard ->
                display_label ^ " — " ^ (obj_exn t gid).oracle.name
              | None when Dsl.Effect.equal ab.eff Reconfigure_toggle -> "Unattach {2}{U}"
              | _ -> display_label
            in
            push
              (Cast_spell
                 { card_id = id
                 ; card_name = sprintf "Activate: %s — %s" (Cr_object.current_face obj).name display_label
                 ; from_command_zone = false
                 ; effective_mana_value =
                     Cr_mana_cost.mana_value ~x:x_val ab.cost.mana
                 ; target
                 })
              (Int_activate_ability
                 { obj_id = id; ability = ab; target; x_value = x_val })))))
  in
  List.iter p.graveyard ~f:(fun id ->
    let obj = obj_exn t id in
    List.iter (Dsl.lookup obj.oracle).activated ~f:(offer obj None));
  List.iter t.battlefield ~f:(fun id ->
    match find_obj t id, Map.find eval id with
    | Some obj, Some ev when not obj.phased_out && Seat.equal ev.controller seat ->
      let abilities = (Dsl.lookup (Cr_object.current_face obj)).activated in
      if not ev.abilities_removed then List.iter abilities ~f:(offer obj (Some ev));
      if List.mem ev.subtypes Equipment ~equal:Subtype.equal && Lazy.force metalcraft
         && (ev.abilities_removed || not (List.mem abilities Dsl.free_equip ~equal:Dsl.Activated_ability_def.equal))
      then offer obj (Some ev) Dsl.free_equip;
      if obj.tapped && Evaluated_characteristics.is_creature ev &&
         List.exists t.battlefield ~f:(fun aid ->
           let a = obj_exn t aid in
           String.equal a.oracle.name "Umbral Mantle" && not a.phased_out
           && Option.equal Ids.Card_instance_id.equal a.attached_to (Some id)
           && Option.exists (Map.find eval aid) ~f:(fun e -> not e.abilities_removed))
      then offer obj (Some ev) Dsl.mantle_pump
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
               ~life_available:p.life ~cost:cyc_cost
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
              ~life_available:p.life ~cost:reduced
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

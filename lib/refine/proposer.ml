open! Core
open Async
module Bracket = Quadrille_core.Bracket
module Catalog = Quadrille_core.Catalog
module Color = Quadrille_core.Color
module Decklist = Quadrille_core.Decklist

let norm = Deck_patch.normalize_name

let basic_land_for_color : Color.t -> string = function
  | White -> "Plains"
  | Blue -> "Island"
  | Black -> "Swamp"
  | Red -> "Mountain"
  | Green -> "Forest"
;;

let is_within_ci ~(cmd_ci : Color.Set.t option) (entry : Catalog.Entry.t) =
  match cmd_ci with
  | None -> List.is_empty (Catalog.Entry.color_identity entry)
  | Some allowed ->
    List.for_all (Catalog.Entry.color_identity entry) ~f:(fun c -> Set.mem allowed c)
;;

let is_card_allowed_for_target
      ~(target_bracket : Bracket.Tier.t)
      ~(current_gc_count : int)
      ~(current_pfm_count : int)
      (entry : Catalog.Entry.t)
  =
  let target_int = Bracket.Tier.to_int target_bracket in
  let name = entry.name in
  let gc_ok =
    if not (Bracket.is_game_changer name)
    then true
    else (
      match Bracket.Tier.max_game_changers target_bracket with
      | None -> true
      | Some cap -> current_gc_count < cap)
  in
  let pfm_ok =
    if not (Bracket.is_permanent_fast_mana_game_changer name)
    then true
    else (
      match Bracket.Tier.max_permanent_fast_mana_game_changers target_bracket with
      | None -> true
      | Some cap -> current_pfm_count < cap)
  in
  let mld_ok = target_int >= 5 || not (Bracket.is_mass_land_denial name) in
  let extra_turn_ok =
    match Bracket.classify_extra_turn name with
    | None -> true
    | Some hit -> target_int >= 4 || (target_int >= 2 && not hit.repeatable_or_loop)
  in
  let fast_mana_ok = target_int >= 3 || not (Bracket.is_fast_mana name) in
  let free_int_ok = target_int >= 3 || not (Bracket.is_free_interaction name) in
  gc_ok && pfm_ok && mld_ok && extra_turn_ok && fast_mana_ok && free_int_ok
;;

let primary_role (entry : Catalog.Entry.t) : Catalog.Role.t =
  let traits = Catalog.Traits.of_entry entry in
  if traits.is_land
  then Land
  else if traits.is_ramp || traits.is_mana_rock || traits.is_mana_dork
  then Ramp
  else if traits.is_card_draw
  then Card_draw
  else if List.mem traits.interaction_kinds Counterspell ~equal:Catalog.Interaction_kind.equal
  then Counterspell
  else if List.mem traits.interaction_kinds Board_wipe ~equal:Catalog.Interaction_kind.equal
  then Board_wipe
  else if List.mem traits.interaction_kinds Removal ~equal:Catalog.Interaction_kind.equal
  then Removal
  else if traits.is_tutor
  then Tutor
  else Threat
;;

let matches_desired_role (desired : Catalog.Role.t) (entry : Catalog.Entry.t) =
  let traits = Catalog.Traits.of_entry entry in
  match desired with
  | Land -> traits.is_land && not traits.enters_tapped
  | Ramp | Mana_producer ->
    (not traits.is_land)
    && (traits.is_ramp || traits.is_mana_rock || traits.is_mana_dork)
    && entry.cmc <= 3
  | Card_draw -> (not traits.is_land) && traits.is_card_draw && entry.cmc <= 4
  | Counterspell ->
    List.mem traits.interaction_kinds Counterspell ~equal:Catalog.Interaction_kind.equal
    && entry.cmc <= 3
  | Removal ->
    List.mem traits.interaction_kinds Removal ~equal:Catalog.Interaction_kind.equal
    && entry.cmc <= 3
  | Board_wipe ->
    List.mem traits.interaction_kinds Board_wipe ~equal:Catalog.Interaction_kind.equal
    && entry.cmc <= 5
  | Protection ->
    List.mem traits.interaction_kinds Protection ~equal:Catalog.Interaction_kind.equal
    && entry.cmc <= 3
  (* When replacing a cut tutor (e.g. a Game Changer tutor), substitute card draw
     for fair/casual brackets rather than adding another high-variance tutor. *)
  | Tutor -> (not traits.is_land) && traits.is_card_draw && entry.cmc <= 3
  | Threat | Utility -> (not traits.is_land) && entry.cmc >= 2 && entry.cmc <= 4
;;

let pick_catalog_replacement
      ~catalog
      ~cmd_ci
      ~target_bracket
      ~current_gc_count
      ~current_pfm_count
      ~used_adds
      ~deck_names
      ~(desired_role : Catalog.Role.t)
      ?(prefer_fair = false)
      ()
  : string option
  =
  let entries = Catalog.all_entries catalog in
  let target_int = Bracket.Tier.to_int target_bracket in
  let candidates =
    List.filter entries ~f:(fun e ->
      let k = norm e.name in
      (not (Set.mem deck_names k))
      && (not (Set.mem used_adds k))
      && (not (Deck_patch.is_basic_land_name e.name))
      && is_within_ci ~cmd_ci e
      && is_card_allowed_for_target ~target_bracket ~current_gc_count ~current_pfm_count e
      && (not (prefer_fair && (Bracket.is_game_changer e.name || Bracket.is_fast_mana e.name || Bracket.is_free_interaction e.name)))
      && matches_desired_role desired_role e)
  in
  let score (e : Catalog.Entry.t) =
    let traits = Catalog.Traits.of_entry e in
    let cmc_target =
      match desired_role with
      | Land -> 0
      | Ramp | Mana_producer -> if prefer_fair || target_int <= 2 then 2 else 1
      | Card_draw -> if prefer_fair || target_int <= 2 then 3 else 2
      | Counterspell | Removal | Protection -> if prefer_fair || target_int <= 2 then 2 else 1
      | _ -> 3
    in
    let cmc_dist = Int.abs (e.cmc - cmc_target) in
    let land_color_bonus =
      if traits.is_land
      then -(List.length (Catalog.Entry.color_identity e))
      else 0
    in
    let draw_bonus = if traits.is_card_draw then -(Int.min 3 traits.draw_amount) else 0 in
    let tapped_pen = if traits.enters_tapped then 10 else 0 in
    (* Lower score is better; break ties deterministically by card name *)
    cmc_dist * 3 + land_color_bonus + draw_bonus + tapped_pen
  in
  let sorted =
    List.sort candidates ~compare:(fun a b ->
      match Int.compare (score a) (score b) with
      | 0 -> String.compare a.name b.name
      | c -> c)
  in
  match sorted with
  | best :: _ -> Some best.name
  | [] ->
    (match desired_role with
     | Land ->
       (match cmd_ci with
        | Some allowed ->
          (match Set.to_list allowed with
           | c :: _ -> Some (basic_land_for_color c)
           | [] -> Some "Wastes")
        | None -> Some "Wastes")
     | _ -> None)
;;

let unlocked_mainboard_entries ~locked_set (dl : Decklist.t) =
  let cmd_set =
    List.map dl.commanders ~f:(fun c -> norm c.name) |> String.Set.of_list
  in
  List.filter dl.mainboard ~f:(fun e ->
    let k = norm e.name in
    e.quantity > 0 && (not (Set.mem locked_set k)) && not (Set.mem cmd_set k))
;;

let pick_filler_cut
      ~catalog
      ~unlocked
      ~used_cuts
      ?(allow_lands = false)
      ?(prefer_high_cmc = true)
      ()
  : string option
  =
  let scored =
    List.filter_map unlocked ~f:(fun (e : Decklist.Entry.t) ->
      let k = norm e.name in
      if Set.mem used_cuts k
      then None
      else (
        match Catalog.find catalog e.name with
        | None ->
          let is_meta_land =
            Option.value_map
              e.metadata
              ~default:false
              ~f:(fun m -> Quadrille_core.Card_metadata.is_land m)
          in
          if allow_lands || ((not (Deck_patch.is_basic_land_name e.name)) && not is_meta_land)
          then Some (e.name, 4, 0)
          else None
        | Some ce ->
          let traits = Catalog.Traits.of_entry ce in
          if traits.is_land && not allow_lands
          then None
          else if traits.is_land
          then Some (e.name, (if traits.enters_tapped then 10 else 1), 0)
          else (
            (* Prefer cutting non-core filler (not ramp/draw/interaction/tutor) with high CMC *)
            let core_utility =
              traits.is_ramp
              || traits.is_mana_rock
              || traits.is_card_draw
              || traits.is_interaction
            in
            let utility_rank = if core_utility then 0 else 10 in
            let cmc_score = if prefer_high_cmc then ce.cmc else -ce.cmc in
            Some (e.name, utility_rank + cmc_score, ce.cmc))))
  in
  let sorted =
    List.sort scored ~compare:(fun (n1, s1, _) (n2, s2, _) ->
      match Int.descending s1 s2 with
      | 0 -> String.compare n1 n2
      | c -> c)
  in
  List.hd sorted |> Option.map ~f:(fun (name, _, _) -> name)
;;

let build_validated_proposal
      ~catalog
      ~(target_bracket : Bracket.Tier.t)
      ~locked_cards
      ~(decklist : Decklist.t)
      ~id
      ~cut
      ~add
      ?(category = "manual")
      ~reason
      ~source
      ?(evaluate_delta = true)
      ?(delta_games = 250)
      ?(base_seed = 42)
      ()
  : (Types.Swap_proposal.t, string) Result.t
  =
  let open Result.Let_syntax in
  let%bind () =
    Deck_patch.validate_swap
      ~catalog
      ~target_bracket
      ~locked_cards
      ~decklist
      ~cut
      ~add
  in
  let%map after = Deck_patch.apply_swaps ~locked_cards decklist [ cut, add ] in
  let delta =
    if not evaluate_delta
    then None
    else (
      match
        Evaluator.compare_swap_goldfish
          ~catalog
          ~num_games:delta_games
          ~base_seed
          ~before:decklist
          ~after
          ()
      with
      | Ok d -> Some d
      | Error _ -> None)
  in
  { Types.Swap_proposal.id
  ; cut
  ; add
  ; category
  ; reason
  ; source
  ; delta
  ; approved = false
  }
;;

let propose_programmatic
      ~catalog
      ~(target_bracket : Bracket.Tier.t)
      ~locked_cards
      ?(stage_0 : Types.Stage_0_report.t option)
      ?(stage_1 : Types.Stage_1_report.t option)
      ?(stage_2 : Types.Stage_2_report.t option)
      ?(stage_3 : Types.Stage_3_report.t option)
      ?(max_swaps = 5)
      ?(evaluate_deltas = true)
      ?(delta_games = 250)
      ?(base_seed = 42)
      (dl : Decklist.t)
  : Types.Swap_proposal.t list
  =
  let locked_set = List.map locked_cards ~f:norm |> String.Set.of_list in
  let cmd_ci = Deck_patch.commander_color_identity ~catalog dl in
  let unlocked = unlocked_mainboard_entries ~locked_set dl in
  let deck_names =
    Decklist.unique_names dl |> List.map ~f:norm |> String.Set.of_list
  in
  let bracket_rep =
    match stage_1, stage_0 with
    | Some s1, _ -> s1.bracket_with_velocity
    | None, Some s0 -> s0.bracket
    | None, None -> Bracket.evaluate_decklist ~catalog dl
  in
  let target_int = Bracket.Tier.to_int target_bracket in
  let est_int = Bracket.Tier.to_int bracket_rep.estimated_bracket in
  let current_gc_count = ref (List.length bracket_rep.game_changers) in
  let current_pfm_count =
    ref (List.length bracket_rep.permanent_fast_mana_game_changers)
  in
  let used_cuts = ref String.Set.empty in
  let used_adds = ref String.Set.empty in
  let proposals = Queue.create () in
  let next_id = ref 1 in
  let try_enqueue ~cut ~add ~category ~reason =
    if Queue.length proposals < max_swaps
       && (not (Set.mem !used_cuts (norm cut)))
       && (not (Set.mem !used_adds (norm add)))
    then (
      let id = sprintf "p%d" !next_id in
      match
        build_validated_proposal
          ~catalog
          ~target_bracket
          ~locked_cards
          ~decklist:dl
          ~id
          ~cut
          ~add
          ~category
          ~reason
          ~source:"programmatic"
          ~evaluate_delta:evaluate_deltas
          ~delta_games
          ~base_seed
          ()
      with
      | Error _ -> ()
      | Ok prop ->
        incr next_id;
        used_cuts := Set.add !used_cuts (norm cut);
        used_adds := Set.add !used_adds (norm add);
        if Bracket.is_game_changer cut then decr current_gc_count;
        if Bracket.is_game_changer add then incr current_gc_count;
        if Bracket.is_permanent_fast_mana_game_changer cut then decr current_pfm_count;
        if Bracket.is_permanent_fast_mana_game_changer add then incr current_pfm_count;
        Queue.enqueue proposals prop)
  in
  let is_unlocked_in_main name =
    let k = norm name in
    List.exists unlocked ~f:(fun e -> String.equal (norm e.name) k)
  in
  (* 1a. Hard bracket floor compliance: excess Permanent Fast Mana Game Changers *)
  (match Bracket.Tier.max_permanent_fast_mana_game_changers target_bracket with
   | Some cap when !current_pfm_count > cap ->
     let excess = !current_pfm_count - cap in
     let cuttable_pfms =
       List.filter bracket_rep.permanent_fast_mana_game_changers ~f:is_unlocked_in_main
       |> Fn.flip List.take excess
     in
     List.iter cuttable_pfms ~f:(fun pfm_name ->
       let role =
         Catalog.find catalog pfm_name
         |> Option.value_map ~default:Catalog.Role.Ramp ~f:primary_role
       in
       Option.iter
         (pick_catalog_replacement
            ~catalog
            ~cmd_ci
            ~target_bracket
            ~current_gc_count:!current_gc_count
            ~current_pfm_count:!current_pfm_count
            ~used_adds:!used_adds
            ~deck_names
            ~desired_role:role
            ~prefer_fair:true
            ())
         ~f:(fun add ->
           try_enqueue
             ~cut:pfm_name
             ~add
             ~category:"bracket_compliance"
             ~reason:
               (sprintf
                  "Cut Permanent Fast Mana Game Changer %s to meet %s cap (%d max); \
                   replace with same-role non-GC %s"
                  pfm_name
                  (Bracket.Tier.short_label target_bracket)
                  cap
                  add)))
   | _ -> ());
  (* 1b. Hard bracket floor compliance: excess Game Changers *)
  (match Bracket.Tier.max_game_changers target_bracket with
   | Some cap when !current_gc_count > cap ->
     let excess = !current_gc_count - cap in
     let cuttable_gcs =
       List.filter bracket_rep.game_changers ~f:(fun name ->
         is_unlocked_in_main name && not (Set.mem !used_cuts (norm name)))
       |> Fn.flip List.take excess
     in
     List.iter cuttable_gcs ~f:(fun gc_name ->
       let role =
         Catalog.find catalog gc_name
         |> Option.value_map ~default:Catalog.Role.Card_draw ~f:primary_role
       in
       Option.iter
         (pick_catalog_replacement
            ~catalog
            ~cmd_ci
            ~target_bracket
            ~current_gc_count:!current_gc_count
            ~current_pfm_count:!current_pfm_count
            ~used_adds:!used_adds
            ~deck_names
            ~desired_role:role
            ~prefer_fair:true
            ())
         ~f:(fun add ->
           try_enqueue
             ~cut:gc_name
             ~add
             ~category:"bracket_compliance"
             ~reason:
               (sprintf
                  "Cut Game Changer %s to meet %s cap (%d max); replace with same-role non-GC %s"
                  gc_name
                  (Bracket.Tier.short_label target_bracket)
                  cap
                  add)))
   | _ -> ());
  (* 1c. Mass Land Denial when targeting below Bracket 5 *)
  if target_int < 5
  then
    List.iter bracket_rep.mass_land_denial ~f:(fun mld_name ->
      if is_unlocked_in_main mld_name
      then
        Option.iter
          (pick_catalog_replacement
             ~catalog
             ~cmd_ci
             ~target_bracket
             ~current_gc_count:!current_gc_count
             ~current_pfm_count:!current_pfm_count
             ~used_adds:!used_adds
             ~deck_names
             ~desired_role:Catalog.Role.Removal
             ~prefer_fair:true
             ())
          ~f:(fun add ->
            try_enqueue
              ~cut:mld_name
              ~add
              ~category:"bracket_compliance"
              ~reason:
                (sprintf
                   "Cut Mass Land Denial card %s (disallowed in %s); replace with targeted interaction %s"
                   mld_name
                   (Bracket.Tier.short_label target_bracket)
                   add)));
  (* 1d. 2-card infinite combos violating target bracket (disallowed in Brackets 1-3) *)
  List.iter bracket_rep.two_card_combos ~f:(fun combo ->
    if target_int < 4
    then (
      let cut_opt =
        if is_unlocked_in_main combo.card_b
        then Some combo.card_b
        else if is_unlocked_in_main combo.card_a
        then Some combo.card_a
        else None
      in
      Option.iter cut_opt ~f:(fun cut ->
        let role =
          Catalog.find catalog cut
          |> Option.value_map ~default:Catalog.Role.Card_draw ~f:primary_role
        in
        Option.iter
          (pick_catalog_replacement
             ~catalog
             ~cmd_ci
             ~target_bracket
             ~current_gc_count:!current_gc_count
             ~current_pfm_count:!current_pfm_count
             ~used_adds:!used_adds
             ~deck_names
             ~desired_role:role
             ~prefer_fair:true
             ())
          ~f:(fun add ->
            try_enqueue
              ~cut
              ~add
              ~category:"bracket_compliance"
              ~reason:
                (sprintf
                   "Break %s 2-card infinite combo (%s + %s) for %s compliance"
                   (Bracket.Combo_speed.to_string combo.speed)
                   combo.card_a
                   combo.card_b
                   (Bracket.Tier.short_label target_bracket))))));
  (* 2. Mana base consistency: low lands or low keep-7 / T3 lands *)
  let needs_land =
    bracket_rep.metrics.lands < 35
    || Option.value_map stage_1 ~default:false ~f:(fun s1 ->
         Float.(s1.keep_opening_seven_rate < 0.72)
         || Option.value_map s1.turn_3_lands_mean ~default:false ~f:(fun l3 -> Float.(l3 < 2.65)))
  in
  if needs_land
  then (
    let land_swaps = Int.clamp_exn (36 - bracket_rep.metrics.lands) ~min:1 ~max:2 in
    for _ = 1 to land_swaps do
      match
        ( pick_filler_cut ~catalog ~unlocked ~used_cuts:!used_cuts ~allow_lands:false ()
        , pick_catalog_replacement
            ~catalog
            ~cmd_ci
            ~target_bracket
            ~current_gc_count:!current_gc_count
            ~current_pfm_count:!current_pfm_count
            ~used_adds:!used_adds
            ~deck_names
            ~desired_role:Catalog.Role.Land
            () )
      with
      | Some cut, Some add ->
        try_enqueue
          ~cut
          ~add
          ~category:"mana_base"
          ~reason:
            (sprintf
               "Improve opening-hand land consistency (%d lands currently) by swapping high-CMC filler %s for untapped land %s"
               bracket_rep.metrics.lands
               cut
               add)
      | _ -> ()
    done);
  (* 2b. Tapped land cleanup for Bracket 3+ *)
  if target_int >= 3 && Float.(bracket_rep.metrics.tapped_land_ratio > 0.35)
  then (
    let tapped_land_opt =
      List.find_map unlocked ~f:(fun e ->
        if Set.mem !used_cuts (norm e.name)
        then None
        else (
          match Catalog.find catalog e.name with
          | Some ce when Catalog.Entry.is_land ce && Catalog.Entry.enters_tapped ce ->
            Some e.name
          | _ -> None))
    in
    match
      ( tapped_land_opt
      , pick_catalog_replacement
          ~catalog
          ~cmd_ci
          ~target_bracket
          ~current_gc_count:!current_gc_count
          ~current_pfm_count:!current_pfm_count
          ~used_adds:!used_adds
          ~deck_names
          ~desired_role:Catalog.Role.Land
          () )
    with
    | Some cut, Some add ->
      try_enqueue
        ~cut
        ~add
        ~category:"mana_base"
        ~reason:
          (sprintf
             "Reduce tapped-land ratio (%.0f%%) by upgrading %s to untapped %s"
             (bracket_rep.metrics.tapped_land_ratio *. 100.0)
             cut
             add)
    | _ -> ());
  (* 3. Role deficits: Ramp, Card Draw, Interaction *)
  let min_m3 = if target_int >= 3 then 3.2 else 2.8 in
  let needs_ramp =
    bracket_rep.metrics.ramp_count < 8
    || Option.value_map stage_1 ~default:false ~f:(fun s1 ->
         Option.value_map s1.turn_3_mana_mean ~default:false ~f:(fun m3 ->
           Float.(m3 < min_m3)))
  in
  if needs_ramp
  then (
    match
      ( pick_filler_cut ~catalog ~unlocked ~used_cuts:!used_cuts ()
      , pick_catalog_replacement
          ~catalog
          ~cmd_ci
          ~target_bracket
          ~current_gc_count:!current_gc_count
          ~current_pfm_count:!current_pfm_count
          ~used_adds:!used_adds
          ~deck_names
          ~desired_role:Catalog.Role.Ramp
          ~prefer_fair:(target_int <= 2)
          () )
    with
    | Some cut, Some add ->
      try_enqueue
        ~cut
        ~add
        ~category:"ramp"
        ~reason:
          (sprintf
             "Address early mana ramp deficit (%d ramp pieces) with %s"
             bracket_rep.metrics.ramp_count
             add)
    | _ -> ());
  let needs_draw =
    bracket_rep.metrics.card_draw_count < 8
    || Option.value_map stage_1 ~default:false ~f:(fun s1 ->
         Option.value_map s1.turn_5_hand_size_mean ~default:false ~f:(fun h5 ->
           Float.(h5 < 3.0)))
  in
  if needs_draw
  then (
    match
      ( pick_filler_cut ~catalog ~unlocked ~used_cuts:!used_cuts ()
      , pick_catalog_replacement
          ~catalog
          ~cmd_ci
          ~target_bracket
          ~current_gc_count:!current_gc_count
          ~current_pfm_count:!current_pfm_count
          ~used_adds:!used_adds
          ~deck_names
          ~desired_role:Catalog.Role.Card_draw
          ~prefer_fair:(target_int <= 2)
          () )
    with
    | Some cut, Some add ->
      try_enqueue
        ~cut
        ~add
        ~category:"card_draw"
        ~reason:
          (sprintf
             "Strengthen card velocity (%d draw sources) by adding %s"
             bracket_rep.metrics.card_draw_count
             add)
    | _ -> ());
  if bracket_rep.metrics.interaction_count < 7
  then (
    match
      ( pick_filler_cut ~catalog ~unlocked ~used_cuts:!used_cuts ()
      , pick_catalog_replacement
          ~catalog
          ~cmd_ci
          ~target_bracket
          ~current_gc_count:!current_gc_count
          ~current_pfm_count:!current_pfm_count
          ~used_adds:!used_adds
          ~deck_names
          ~desired_role:Catalog.Role.Removal
          ~prefer_fair:(target_int <= 2)
          () )
    with
    | Some cut, Some add ->
      try_enqueue
        ~cut
        ~add
        ~category:"interaction"
        ~reason:
          (sprintf
             "Increase interactive density (%d pieces currently) with %s"
             bracket_rep.metrics.interaction_count
             add)
    | _ -> ());
  (* 4. Dead/stranded cards observed in Stage 3 LLM playtesting *)
  Option.iter stage_3 ~f:(fun s3 ->
    List.iter (List.take s3.dead_cards 2) ~f:(fun dc ->
      if is_unlocked_in_main dc.card_name
      then
        Option.iter
          (pick_catalog_replacement
             ~catalog
             ~cmd_ci
             ~target_bracket
             ~current_gc_count:!current_gc_count
             ~current_pfm_count:!current_pfm_count
             ~used_adds:!used_adds
             ~deck_names
             ~desired_role:Catalog.Role.Card_draw
             ~prefer_fair:(target_int <= 2)
             ())
          ~f:(fun add ->
            try_enqueue
              ~cut:dc.card_name
              ~add
              ~category:"curve"
              ~reason:
                (sprintf
                   "%s was drawn %dx and stranded %dx without being cast in Stage 3 pod games; swap for smoother %s"
                   dc.card_name
                   dc.times_drawn
                   dc.times_stranded
                   add))));
  (* 5. Power / velocity dial-down (or dial-up) to hit target bracket *)
  let stage_2_signal_reliable (s2 : Types.Stage_2_report.t) =
    s2.decisive_games >= 8 && s2.draws * 2 <= s2.games_played
  in
  let pod_overpowered =
    Option.value_map stage_2 ~default:false ~f:(fun s2 ->
      stage_2_signal_reliable s2 && Float.(s2.ci95_low > 0.35))
  in
  let pod_underpowered =
    Option.value_map stage_2 ~default:false ~f:(fun s2 ->
      stage_2_signal_reliable s2 && Float.(s2.ci95_high < 0.15))
  in
  if est_int > target_int || pod_overpowered
  then (
    let high_velocity_cuts =
      List.filter_map unlocked ~f:(fun e ->
        if Set.mem !used_cuts (norm e.name)
        then None
        else if Bracket.is_fast_mana e.name
                || Bracket.is_free_interaction e.name
                || Bracket.is_game_changer e.name
        then Some e.name
        else (
          match Catalog.find catalog e.name with
          | Some ce when Catalog.Entry.is_tutor ce && ce.cmc <= 2 -> Some e.name
          | _ -> None))
    in
    List.iter high_velocity_cuts ~f:(fun cut ->
      let role =
        Catalog.find catalog cut
        |> Option.value_map ~default:Catalog.Role.Card_draw ~f:primary_role
      in
      Option.iter
        (pick_catalog_replacement
           ~catalog
           ~cmd_ci
           ~target_bracket
           ~current_gc_count:!current_gc_count
           ~current_pfm_count:!current_pfm_count
           ~used_adds:!used_adds
           ~deck_names
           ~desired_role:role
           ~prefer_fair:true
           ())
        ~f:(fun add ->
          try_enqueue
            ~cut
            ~add
            ~category:"bracket_tuning"
            ~reason:
              (sprintf
                 "Dial back velocity toward %s by swapping high-power staple %s for fair curve piece %s"
                 (Bracket.Tier.short_label target_bracket)
                 cut
                 add))))
  else if est_int < target_int || pod_underpowered
  then (
    match
      ( pick_filler_cut ~catalog ~unlocked ~used_cuts:!used_cuts ()
      , pick_catalog_replacement
          ~catalog
          ~cmd_ci
          ~target_bracket
          ~current_gc_count:!current_gc_count
          ~current_pfm_count:!current_pfm_count
          ~used_adds:!used_adds
          ~deck_names
          ~desired_role:Catalog.Role.Card_draw
          ~prefer_fair:false
          () )
    with
    | Some cut, Some add ->
      try_enqueue
        ~cut
        ~add
        ~category:"bracket_tuning"
        ~reason:
          (sprintf
             "Tighten deck efficiency toward %s by replacing clunky %s with %s"
             (Bracket.Tier.short_label target_bracket)
             cut
             add)
    | _ -> ());
  Queue.to_list proposals
;;

(* === Optional Sparky Flare / OpenAI-compatible LLM Critic === *)

let parse_http_status_code (headers : string) : int option =
  let first_line =
    match String.lsplit2 headers ~on:'\n' with
    | Some (line, _) -> String.strip line
    | None -> String.strip headers
  in
  match String.split first_line ~on:' ' |> List.filter ~f:(fun s -> not (String.is_empty s)) with
  | proto :: code_str :: _ when String.is_prefix (String.uppercase proto) ~prefix:"HTTP/" ->
    Int.of_string_opt code_str
  | _ -> None
;;

let headers_indicate_chunked (headers : string) : bool =
  String.split_lines headers
  |> List.exists ~f:(fun line ->
       match String.lsplit2 line ~on:':' with
       | Some (k, v)
         when String.Caseless.equal (String.strip k) "transfer-encoding" ->
         String.split v ~on:','
         |> List.exists ~f:(fun tok -> String.Caseless.equal (String.strip tok) "chunked")
       | _ -> false)
;;

let decode_chunked_body (body : string) : string =
  let total_len = String.length body in
  let buf = Buffer.create total_len in
  let rec loop pos =
    if pos >= total_len
    then ()
    else (
      match String.substr_index body ~pos ~pattern:"\r\n" with
      | None -> ()
      | Some crlf ->
        let raw_header = String.sub body ~pos ~len:(crlf - pos) in
        let hex_len =
          (match String.lsplit2 raw_header ~on:';' with
           | Some (len_part, _) -> len_part
           | None -> raw_header)
          |> String.strip
        in
        (match Int.of_string_opt ("0x" ^ hex_len) with
         | Some len when len > 0 ->
           let start = crlf + 2 in
           if start + len <= total_len
           then (
             Buffer.add_substring buf body ~pos:start ~len;
             let next_pos = start + len + 2 in
             if next_pos < total_len then loop next_pos)
         | _ -> ()))
  in
  loop 0;
  Buffer.contents buf
;;

let strip_markdown_json_fences (raw : string) : string =
  let s = String.strip raw in
  if not (String.is_prefix s ~prefix:"```")
  then s
  else (
    let after_open =
      match String.lsplit2 s ~on:'\n' with
      | Some (_, rest) -> rest
      | None -> s
    in
    let stripped = String.strip after_open in
    match String.chop_suffix stripped ~suffix:"```" with
    | Some inner -> String.strip inner
    | None -> stripped)
;;

let extract_assistant_content (json : Yojson.Safe.t) : (string, string) Result.t =
  try
    let open Yojson.Safe.Util in
    let choices = json |> member "choices" |> to_list in
    match choices with
    | [] -> Error "Empty choices in chat completion"
    | first :: _ ->
      let msg = first |> member "message" in
      (match msg |> member "content" with
       | `String s when not (String.is_empty (String.strip s)) -> Ok s
       | _ ->
         let finish =
           try first |> member "finish_reason" |> to_string with _ -> "unknown"
         in
         Error (sprintf "Null/empty message.content (finish_reason=%s)" finish))
  with
  | exn -> Error (sprintf "Unexpected LLM response shape: %s" (Exn.to_string exn))
;;

let http_post_json ~host ~port ~path ?api_key ~timeout ~body_json ()
  : (Yojson.Safe.t, string) Result.t Deferred.t
  =
  let payload = Yojson.Safe.to_string body_json in
  let auth_header =
    match api_key with
    | None -> ""
    | Some k -> sprintf "Authorization: Bearer %s\r\n" k
  in
  let host_header =
    if String.mem host ':' then sprintf "[%s]:%d" host port else sprintf "%s:%d" host port
  in
  let request =
    sprintf
      "POST %s HTTP/1.1\r\nHost: %s\r\nContent-Type: application/json\r\n%sContent-Length: %d\r\nConnection: close\r\n\r\n%s"
      path
      host_header
      auth_header
      (String.length payload)
      payload
  in
  let%map result =
    Monitor.try_with (fun () ->
      Tcp.with_connection
        ~timeout:(Time_ns.Span.to_span_float_round_nearest timeout)
        (Tcp.Where_to_connect.of_host_and_port (Host_and_port.create ~host ~port))
        (fun _sock reader writer ->
          match%map
            Clock_ns.with_timeout timeout (
              Writer.write writer request;
              let%bind () = Writer.flushed writer in
              Reader.contents reader)
          with
          | `Timeout -> Error "Sparky Flare HTTP request timed out"
          | `Result raw_response -> Ok raw_response))
  in
  match result with
  | Error exn -> Error (Exn.to_string exn)
  | Ok (Error e) -> Error e
  | Ok (Ok raw_response) ->
    (match String.substr_index raw_response ~pattern:"\r\n\r\n" with
     | None -> Error "Malformed HTTP response from LLM endpoint"
     | Some idx ->
       let headers = String.prefix raw_response idx in
       let body = String.drop_prefix raw_response (idx + 4) in
       let decoded =
         if headers_indicate_chunked headers then decode_chunked_body body else body
       in
       (match parse_http_status_code headers with
        | Some code when code < 200 || code >= 300 ->
          Error
            (sprintf
               "HTTP %d from LLM endpoint: %s"
               code
               (String.prefix (String.strip decoded) 300))
        | _ ->
          (try Ok (Yojson.Safe.from_string decoded) with
           | exn ->
             Error
               (sprintf
                  "LLM JSON parse error: %s (body=%s)"
                  (Exn.to_string exn)
                  (String.prefix decoded 200)))))
;;

let shortlist_catalog_candidates
      ~catalog
      ~cmd_ci
      ~target_bracket
      ~current_gc_count
      ~current_pfm_count
      ~deck_names
  =
  let roles =
    [ Catalog.Role.Land
    ; Ramp
    ; Card_draw
    ; Removal
    ; Counterspell
    ; Board_wipe
    ]
  in
  let picked = Queue.create () in
  let seen = ref String.Set.empty in
  List.iter roles ~f:(fun role ->
    let entries =
      Catalog.all_entries catalog
      |> List.filter ~f:(fun e ->
           let k = norm e.name in
           (not (Set.mem deck_names k))
           && (not (Set.mem !seen k))
           && (not (Deck_patch.is_basic_land_name e.name))
           && is_within_ci ~cmd_ci e
           && is_card_allowed_for_target
                ~target_bracket
                ~current_gc_count
                ~current_pfm_count
                e
           && matches_desired_role role e)
      |> List.sort ~compare:(fun a b ->
           match Int.compare a.cmc b.cmc with
           | 0 -> String.compare a.name b.name
           | c -> c)
      |> Fn.flip List.take 6
    in
    List.iter entries ~f:(fun e ->
      seen := Set.add !seen (norm e.name);
      Queue.enqueue picked (sprintf "%s (%s, CMC %d)" e.name (Catalog.Role.to_string role) e.cmc)));
  Queue.to_list picked
;;

let critique_with_llm
      ~catalog
      ~(target_bracket : Bracket.Tier.t)
      ~locked_cards
      ~host
      ?(port = 8000)
      ?(model = "inkling-2-mini")
      ?api_key
      ?(thinking_token_budget = 192)
      ?(timeout = Time_ns.Span.of_sec 60.0)
      ?(stage_0 : Types.Stage_0_report.t option)
      ?(stage_1 : Types.Stage_1_report.t option)
      ?(stage_2 : Types.Stage_2_report.t option)
      ?(stage_3 : Types.Stage_3_report.t option)
      ?(max_swaps = 4)
      ?(evaluate_deltas = true)
      ?(delta_games = 250)
      ?(base_seed = 42)
      (dl : Decklist.t)
  : (string * Types.Swap_proposal.t list, string) Result.t Deferred.t
  =
  let locked_set = List.map locked_cards ~f:norm |> String.Set.of_list in
  let cmd_ci = Deck_patch.commander_color_identity ~catalog dl in
  let unlocked = unlocked_mainboard_entries ~locked_set dl in
  let deck_names = Decklist.unique_names dl |> List.map ~f:norm |> String.Set.of_list in
  let br =
    match stage_1, stage_0 with
    | Some s1, _ -> s1.bracket_with_velocity
    | None, Some s0 -> s0.bracket
    | None, None -> Bracket.evaluate_decklist ~catalog dl
  in
  let shortlist =
    shortlist_catalog_candidates
      ~catalog
      ~cmd_ci
      ~target_bracket
      ~current_gc_count:(List.length br.game_changers)
      ~current_pfm_count:(List.length br.permanent_fast_mana_game_changers)
      ~deck_names
  in
  let unlocked_names = List.map unlocked ~f:(fun e -> e.name) in
  let buf = Buffer.create 1024 in
  bprintf buf "Deck: %s | Commanders: %s\n" dl.name (String.concat br.commanders ~sep:", ");
  bprintf
    buf
    "Target Bracket: %s | Current Estimated: %s | Floor: %s | Power Score: %.1f\n"
    (Bracket.Tier.label target_bracket)
    (Bracket.Tier.short_label br.estimated_bracket)
    (Bracket.Tier.short_label br.minimum_bracket)
    br.power_score;
  bprintf
    buf
    "Counts: lands=%d (tapped=%.0f%%) ramp=%d draw=%d interaction=%d avg_cmc=%.2f GC=%d PFM_GC=%d\n"
    br.metrics.lands
    (br.metrics.tapped_land_ratio *. 100.0)
    br.metrics.ramp_count
    br.metrics.card_draw_count
    br.metrics.interaction_count
    br.metrics.avg_nonland_cmc
    (List.length br.game_changers)
    (List.length br.permanent_fast_mana_game_changers);
  Option.iter stage_1 ~f:(fun s1 ->
    bprintf
      buf
      "Stage 1 Goldfish (%d games): keep7=%.1f%% T3_mana=%.2f T5_mana=%.2f cmdr_rate=%.1f%% diagnostics=%s\n"
      s1.num_games
      (s1.keep_opening_seven_rate *. 100.0)
      (Option.value s1.turn_3_mana_mean ~default:0.0)
      (Option.value s1.turn_5_mana_mean ~default:0.0)
      (s1.commander_cast_rate *. 100.0)
      (String.concat s1.diagnostics ~sep:"; "));
  Option.iter stage_2 ~f:(fun s2 ->
    bprintf
      buf
      "Stage 2 Heuristic Pod (%d games, %d decisive, %d draws vs %s): raw_win=%.1f%% decisive_win=%.1f%% (95%% CI %.1f%%-%.1f%%) avg_turns=%.1f\n"
      s2.games_played
      s2.decisive_games
      s2.draws
      s2.benchmark_pod_label
      (s2.candidate_win_rate *. 100.0)
      (s2.decisive_win_rate *. 100.0)
      (s2.ci95_low *. 100.0)
      (s2.ci95_high *. 100.0)
      s2.avg_turns);
  Option.iter stage_3 ~f:(fun s3 ->
    let dead =
      List.take s3.dead_cards 5
      |> List.map ~f:(fun c -> sprintf "%s(stranded %dx)" c.card_name c.times_stranded)
      |> String.concat ~sep:", "
    in
    bprintf
      buf
      "Stage 3 LLM Pod (%d games): win=%.1f%% avg_turns=%.1f deals=%d dead_cards=[%s]\n"
      s3.games_played
      (s3.candidate_win_rate *. 100.0)
      s3.avg_turns
      s3.deals_agreed
      dead);
  bprintf buf "Unlocked mainboard cards eligible to cut: %s\n" (String.concat unlocked_names ~sep:", ");
  bprintf buf "Legal on-color catalog candidates to add: %s\n" (String.concat shortlist ~sep:", ");
  let schema =
    `Assoc
      [ "type", `String "object"
      ; ( "properties"
        , `Assoc
            [ "critique", `Assoc [ "type", `String "string" ]
            ; ( "swaps"
              , `Assoc
                  [ "type", `String "array"
                  ; ( "items"
                    , `Assoc
                        [ "type", `String "object"
                        ; ( "properties"
                          , `Assoc
                              [ "cut", `Assoc [ "type", `String "string" ]
                              ; "add", `Assoc [ "type", `String "string" ]
                              ; "reason", `Assoc [ "type", `String "string" ]
                              ] )
                        ; "required", `List [ `String "cut"; `String "add"; `String "reason" ]
                        ; "additionalProperties", `Bool false
                        ] )
                  ] )
            ] )
      ; "required", `List [ `String "critique"; `String "swaps" ]
      ; "additionalProperties", `Bool false
      ]
  in
  let body_json =
    `Assoc
      [ "model", `String model
      ; ( "messages"
        , `List
            [ `Assoc
                [ "role", `String "system"
                ; ( "content"
                  , `String
                      "You are an expert Magic: The Gathering Commander deck architect. Review the deck telemetry and target bracket, provide a concise critique, and suggest up to the requested number of 1-for-1 swaps. ONLY cut cards from the unlocked mainboard list and ONLY add exact card names from the provided legal catalog candidates (or basic lands). Return strict JSON." )
                ]
            ; `Assoc
                [ "role", `String "user"
                ; ( "content"
                  , `String
                      (sprintf
                         "%s\nSuggest at most %d high-impact 1-for-1 swaps."
                         (Buffer.contents buf)
                         max_swaps) )
                ]
            ] )
      ; "temperature", `Float 0.2
      ; "max_tokens", `Int (thinking_token_budget + 512)
      ; "thinking_token_budget", `Int thinking_token_budget
      ; ( "response_format"
        , `Assoc
            [ "type", `String "json_schema"
            ; ( "json_schema"
              , `Assoc
                  [ "name", `String "deck_refinement_critique"
                  ; "strict", `Bool true
                  ; "schema", schema
                  ] )
            ] )
      ]
  in
  match%bind
    http_post_json
      ~host
      ~port
      ~path:"/v1/chat/completions"
      ?api_key
      ~timeout
      ~body_json
      ()
  with
  | Error e -> return (Error e)
  | Ok resp ->
    (match extract_assistant_content resp with
     | Error e -> return (Error e)
     | Ok raw_content ->
       In_thread.run (fun () ->
         try
           let open Yojson.Safe.Util in
           let content = strip_markdown_json_fences raw_content in
           let parsed = Yojson.Safe.from_string content in
           let critique = parsed |> member "critique" |> to_string in
           let raw_swaps = parsed |> member "swaps" |> to_list in
           let used_cuts = ref String.Set.empty in
           let used_adds = ref String.Set.empty in
           let idx = ref 1 in
           let valid = Queue.create () in
           List.iter raw_swaps ~f:(fun item ->
             if Queue.length valid < max_swaps
             then (
               let parsed_item =
                 try
                   let cut = item |> member "cut" |> to_string |> String.strip in
                   let add = item |> member "add" |> to_string |> String.strip in
                   let reason = item |> member "reason" |> to_string |> String.strip in
                   Some (cut, add, reason)
                 with
                 | _ -> None
               in
               match parsed_item with
               | None -> ()
               | Some (cut, add, reason) ->
                 (* Hallucination guardrail: require [add] to exist in the local
                    verified catalog or be a known basic land before validation. *)
                 let add_known =
                   Catalog.mem catalog add || Deck_patch.is_basic_land_name add
                 in
                 if add_known
                    && (not (Set.mem !used_cuts (norm cut)))
                    && (not (Set.mem !used_adds (norm add)))
                 then (
                   let id = sprintf "llm%d" !idx in
                   match
                     build_validated_proposal
                       ~catalog
                       ~target_bracket
                       ~locked_cards
                       ~decklist:dl
                       ~id
                       ~cut
                       ~add
                       ~category:"llm_critique"
                       ~reason
                       ~source:"sparky_llm"
                       ~evaluate_delta:evaluate_deltas
                       ~delta_games
                       ~base_seed
                       ()
                   with
                   | Error _ -> ()
                   | Ok prop ->
                     incr idx;
                     used_cuts := Set.add !used_cuts (norm cut);
                     used_adds := Set.add !used_adds (norm add);
                     Queue.enqueue valid prop)));
           Ok (critique, Queue.to_list valid)
         with
         | exn ->
           Error (sprintf "Failed to parse LLM critique payload: %s" (Exn.to_string exn))))
;;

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

let draw_amount entry =
  if Catalog.Entry.is_card_draw entry
  then (Catalog.Traits.of_entry entry).draw_amount
  else 0
;;

let matches_desired_role (desired : Catalog.Role.t) (entry : Catalog.Entry.t) =
  let interaction kind =
    List.mem
      entry.abilities
      (Catalog.Ability.Interaction kind)
      ~equal:Catalog.Ability.equal
  in
  match desired with
  | Land -> Catalog.Entry.is_land entry && not (Catalog.Entry.enters_tapped entry)
  (* [Entry.is_ramp] includes all nonland mana producers. *)
  | Ramp | Mana_producer -> entry.cmc <= 3 && Catalog.Entry.is_ramp entry
  | Card_draw ->
    entry.cmc <= 4 && (not (Catalog.Entry.is_land entry)) && draw_amount entry > 0
  | Counterspell -> entry.cmc <= 3 && interaction Counterspell
  | Removal -> entry.cmc <= 3 && interaction Removal
  | Board_wipe -> entry.cmc <= 5 && interaction Board_wipe
  | Protection -> entry.cmc <= 3 && interaction Protection
  (* When replacing a cut tutor (e.g. a Game Changer tutor), substitute card draw for
     fair/casual brackets rather than adding another high-variance tutor. *)
  | Tutor ->
    entry.cmc <= 3 && (not (Catalog.Entry.is_land entry)) && draw_amount entry > 0
  | Threat | Utility ->
    entry.cmc >= 2 && entry.cmc <= 4 && not (Catalog.Entry.is_land entry)
;;

(* The catalog is mutable. Share work only within one proposal request, and don't
   enumerate it until a replacement is actually needed. Fairness, CMC targets and bracket
   capacity can change between picks of the same role. *)
let catalog_candidates catalog =
  let entries = lazy (Catalog.all_entries catalog) in
  let by_role = Hashtbl.create (module Catalog.Role) in
  let score_adjustment entry =
    let land_bonus =
      if Catalog.Entry.is_land entry
      then -List.length (Catalog.Entry.color_identity entry)
      else 0
    in
    let draw_bonus = -Int.clamp_exn (draw_amount entry) ~min:0 ~max:3 in
    let tapped_penalty = if Catalog.Entry.enters_tapped entry then 10 else 0 in
    land_bonus + draw_bonus + tapped_penalty
  in
  fun role ->
    Hashtbl.find_or_add by_role role ~default:(fun () ->
      List.filter_map (Lazy.force entries) ~f:(fun entry ->
        if matches_desired_role role entry
        then Some (entry, score_adjustment entry)
        else None))
;;

let pick_catalog_replacement
      ~candidates
      ~cmd_ci
      ~target_bracket
      ~current_gc_count
      ~current_pfm_count
      ~used_adds
      ~deck_names
      ~(desired_role : Catalog.Role.t)
      ~prefer_fair
  : string option
  =
  let fair_curve = prefer_fair || Bracket.Tier.to_int target_bracket <= 2 in
  let cmc_target =
    match desired_role with
    | Land -> 0
    | Ramp | Mana_producer | Counterspell | Removal | Protection ->
      if fair_curve then 2 else 1
    | Card_draw -> if fair_curve then 3 else 2
    | Board_wipe | Tutor | Threat | Utility -> 3
  in
  let eligible (entry : Catalog.Entry.t) =
    let key = norm entry.name in
    (not (Set.mem deck_names key))
    && (not (Set.mem used_adds key))
    && (not (Deck_patch.is_basic_land_name entry.name))
    && is_within_ci ~cmd_ci entry
    && is_card_allowed_for_target
         ~target_bracket
         ~current_gc_count
         ~current_pfm_count
         entry
    && not
         (prefer_fair
          && (Bracket.is_game_changer entry.name
              || Bracket.is_fast_mana entry.name
              || Bracket.is_free_interaction entry.name))
  in
  (* Check eligibility only for cards that could beat the best eligible pick. *)
  let best =
    List.fold
      (candidates desired_role)
      ~init:None
      ~f:(fun best ((entry : Catalog.Entry.t), adjustment) ->
        let score = (Int.abs (entry.cmc - cmc_target) * 3) + adjustment in
        let better =
          match best with
          | None -> true
          | Some (best_score, name) ->
            score < best_score || (score = best_score && String.compare entry.name name < 0)
        in
        if better && eligible entry then Some (score, entry.name) else best)
  in
  match best with
  | Some (_, name) -> Some name
  | None ->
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

let iter_programmatic
      ~catalog
      ~(target_bracket : Bracket.Tier.t)
      ~locked_cards
      ~emit
      ?(stage_0 : Types.Stage_0_report.t option)
      ?(stage_1 : Types.Stage_1_report.t option)
      ?(stage_2 : Types.Stage_2_report.t option)
      ?(stage_3 : Types.Stage_3_report.t option)
      ?(evaluate_deltas = true)
      ?(delta_games = 250)
      ?(base_seed = 42)
      (dl : Decklist.t)
  : unit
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
  let candidates = catalog_candidates catalog in
  let pick_replacement ?(prefer_fair = false) desired_role =
    pick_catalog_replacement
      ~candidates
      ~cmd_ci
      ~target_bracket
      ~current_gc_count:!current_gc_count
      ~current_pfm_count:!current_pfm_count
      ~used_adds:!used_adds
      ~deck_names
      ~desired_role
      ~prefer_fair
  in
  let pick_swap ?(prefer_fair = false) cut desired_role =
    Option.bind cut ~f:(fun cut ->
      Option.map (pick_replacement ~prefer_fair desired_role) ~f:(fun add -> cut, add))
  in
  let filler_cut () = pick_filler_cut ~catalog ~unlocked ~used_cuts:!used_cuts () in
  let next_id = ref 1 in
  let try_emit ~cut ~add ~category ~reason =
    if not (Set.mem !used_cuts (norm cut)) && not (Set.mem !used_adds (norm add))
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
        emit prop)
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
         (pick_replacement ~prefer_fair:true role)
         ~f:(fun add ->
           try_emit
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
         (pick_replacement ~prefer_fair:true role)
         ~f:(fun add ->
           try_emit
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
          (pick_replacement ~prefer_fair:true Removal)
          ~f:(fun add ->
            try_emit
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
          (pick_replacement ~prefer_fair:true role)
          ~f:(fun add ->
            try_emit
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
      match pick_swap (filler_cut ()) Land with
      | Some (cut, add) ->
        try_emit
          ~cut
          ~add
          ~category:"mana_base"
          ~reason:
            (sprintf
               "Improve opening-hand land consistency (%d lands currently) by swapping high-CMC filler %s for untapped land %s"
               bracket_rep.metrics.lands
               cut
               add)
      | None -> ()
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
    match pick_swap tapped_land_opt Land with
    | Some (cut, add) ->
      try_emit
        ~cut
        ~add
        ~category:"mana_base"
        ~reason:
          (sprintf
             "Reduce tapped-land ratio (%.0f%%) by upgrading %s to untapped %s"
             (bracket_rep.metrics.tapped_land_ratio *. 100.0)
             cut
             add)
    | None -> ());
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
    match pick_swap ~prefer_fair:(target_int <= 2) (filler_cut ()) Ramp with
    | Some (cut, add) ->
      try_emit
        ~cut
        ~add
        ~category:"ramp"
        ~reason:
          (sprintf
             "Address early mana ramp deficit (%d ramp pieces) with %s"
             bracket_rep.metrics.ramp_count
             add)
    | None -> ());
  let needs_draw =
    bracket_rep.metrics.card_draw_count < 8
    || Option.value_map stage_1 ~default:false ~f:(fun s1 ->
         Option.value_map s1.turn_5_hand_size_mean ~default:false ~f:(fun h5 ->
           Float.(h5 < 3.0)))
  in
  if needs_draw
  then (
    match pick_swap ~prefer_fair:(target_int <= 2) (filler_cut ()) Card_draw with
    | Some (cut, add) ->
      try_emit
        ~cut
        ~add
        ~category:"card_draw"
        ~reason:
          (sprintf
             "Strengthen card velocity (%d draw sources) by adding %s"
             bracket_rep.metrics.card_draw_count
             add)
    | None -> ());
  if bracket_rep.metrics.interaction_count < 7
  then (
    match pick_swap ~prefer_fair:(target_int <= 2) (filler_cut ()) Removal with
    | Some (cut, add) ->
      try_emit
        ~cut
        ~add
        ~category:"interaction"
        ~reason:
          (sprintf
             "Increase interactive density (%d pieces currently) with %s"
             bracket_rep.metrics.interaction_count
             add)
    | None -> ());
  (* 4. Dead/stranded cards observed in Stage 3 LLM playtesting *)
  Option.iter stage_3 ~f:(fun s3 ->
    List.iter (List.take s3.dead_cards 2) ~f:(fun dc ->
      if is_unlocked_in_main dc.card_name
      then
        Option.iter
          (pick_replacement ~prefer_fair:(target_int <= 2) Card_draw)
          ~f:(fun add ->
            try_emit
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
        (pick_replacement ~prefer_fair:true role)
        ~f:(fun add ->
          try_emit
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
    match pick_swap (filler_cut ()) Card_draw with
    | Some (cut, add) ->
      try_emit
        ~cut
        ~add
        ~category:"bracket_tuning"
        ~reason:
          (sprintf
             "Tighten deck efficiency toward %s by replacing clunky %s with %s"
             (Bracket.Tier.short_label target_bracket)
             cut
             add)
    | None -> ())
;;

let propose_programmatic
      ~catalog
      ~target_bracket
      ~locked_cards
      ?stage_0
      ?stage_1
      ?stage_2
      ?stage_3
      ?(max_swaps = 5)
      ?evaluate_deltas
      ?delta_games
      ?base_seed
      dl
  =
  let proposals = Queue.create () in
  if max_swaps > 0
  then
    With_return.with_return (fun full ->
      iter_programmatic
        ~catalog
        ~target_bracket
        ~locked_cards
        ?stage_0
        ?stage_1
        ?stage_2
        ?stage_3
        ?evaluate_deltas
        ?delta_games
        ?base_seed
        ~emit:(fun proposal ->
          Queue.enqueue proposals proposal;
          if Queue.length proposals = max_swaps then full.return ())
        dl);
  Queue.to_list proposals
;;

(* === Optional Sparky Flare / OpenAI-compatible LLM Critic === *)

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
      ?(port = Quadrille_pod.Openai_agent.Endpoint_config.default_port)
      ?(model = Quadrille_pod.Openai_agent.Endpoint_config.default_model)
      ?api_key
      ?(allow_lan_http = false)
      ?thinking_token_budget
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
      ; "max_tokens", `Int (Option.value thinking_token_budget ~default:512 + 1024)
      ; (match thinking_token_budget with
         | Some b -> "thinking_token_budget", `Int b
         | None -> "reasoning_effort", `String "low")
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
    Quadrille_pod.Llm_http.post_json
      ~host
      ~port
      ~path:"/v1/chat/completions"
      ?api_key
      ~allow_lan_http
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

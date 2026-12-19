open! Core
module Bracket = Quadrille_core.Bracket
module Card_metadata = Quadrille_core.Card_metadata
module Catalog = Quadrille_core.Catalog
module Color = Quadrille_core.Color
module Decklist = Quadrille_core.Decklist

let normalize_name s =
  Card_metadata.front_face_name s |> String.strip |> String.lowercase
;;

let basic_land_color_identity name =
  match normalize_name name with
  | "plains" | "snow-covered plains" -> Some [ Color.White ]
  | "island" | "snow-covered island" -> Some [ Color.Blue ]
  | "swamp" | "snow-covered swamp" -> Some [ Color.Black ]
  | "mountain" | "snow-covered mountain" -> Some [ Color.Red ]
  | "forest" | "snow-covered forest" -> Some [ Color.Green ]
  | "wastes" | "snow-covered wastes" -> Some []
  | _ -> None
;;

let is_basic_land_name name = Option.is_some (basic_land_color_identity name)

let format_entry (e : Decklist.Entry.t) =
  let spec =
    match e.inline_spec with
    | None -> ""
    | Some s -> sprintf " # %s" s
  in
  sprintf "%d %s%s" e.quantity e.name spec
;;

let render_decklist (dl : Decklist.t) =
  let buf = Buffer.create 2048 in
  let section label entries =
    if Buffer.length buf > 0 then Buffer.add_char buf '\n';
    Buffer.add_string buf (label ^ ":\n");
    List.iter entries ~f:(fun e ->
      Buffer.add_string buf (format_entry e);
      Buffer.add_char buf '\n')
  in
  section "Commander" dl.commanders;
  section "Deck" dl.mainboard;
  if not (List.is_empty dl.attractions) then section "Attractions" dl.attractions;
  let excluded, sideboard =
    List.partition_tf dl.sideboard ~f:(fun entry -> entry.excluded_from_wishboard)
  in
  if not (List.is_empty sideboard) then section "Sideboard" sideboard;
  if not (List.is_empty excluded) then section "Maybeboard" excluded;
  Buffer.contents buf
;;

let extract_metadata (dl : Decklist.t) =
  let tbl = String.Table.create () in
  List.iter (dl.commanders @ dl.mainboard @ dl.attractions @ dl.sideboard) ~f:(fun e ->
    Option.iter e.metadata ~f:(fun m ->
      let k = normalize_name e.name in
      if not (Hashtbl.mem tbl k) then Hashtbl.set tbl ~key:k ~data:m));
  Hashtbl.to_alist tbl
  |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
;;

let attach_metadata ?primer ~card_metadata (dl : Decklist.t) =
  let meta_map =
    List.fold card_metadata ~init:String.Map.empty ~f:(fun acc (k, m) ->
      Map.set acc ~key:(normalize_name k) ~data:m)
  in
  let enrich_entry (e : Decklist.Entry.t) =
    match e.metadata with
    | Some _ -> e
    | None ->
      (match Map.find meta_map (normalize_name e.name) with
       | Some m -> { e with metadata = Some m }
       | None -> e)
  in
  { dl with
    commanders = List.map dl.commanders ~f:enrich_entry
  ; mainboard = List.map dl.mainboard ~f:enrich_entry
  ; attractions = List.map dl.attractions ~f:enrich_entry
  ; sideboard = List.map dl.sideboard ~f:enrich_entry
  ; primer = Option.first_some dl.primer primer
  }
;;

let card_color_identity_opt ~catalog ?(metadata : Card_metadata.t option) name
  : Color.t list option
  =
  match basic_land_color_identity name with
  | Some cols -> Some cols
  | None ->
    (match metadata with
     | Some m -> Some (Quadrille_core.Color_identity.to_list m.color_identity)
     | None ->
       (match Catalog.find catalog name with
        | Some entry -> Some (Catalog.Entry.color_identity entry)
        | None -> None))
;;

let commander_color_identity ~catalog (dl : Decklist.t) : Color.Set.t option =
  if List.is_empty dl.commanders
  then None
  else (
    let resolved =
      List.map dl.commanders ~f:(fun cmd ->
        card_color_identity_opt ~catalog ?metadata:cmd.metadata cmd.name)
    in
    if List.exists resolved ~f:Option.is_none
    then None
    else (
      let all = List.concat_map resolved ~f:(Option.value ~default:[]) in
      Some (Color.Set.of_list all)))
;;

let deck_has_card (dl : Decklist.t) name =
  let target = normalize_name name in
  let wishboard =
    if Quadrille_rules.Deck_support.wishboard_enabled dl then dl.sideboard else []
  in
  List.exists (dl.commanders @ dl.mainboard @ dl.attractions @ wishboard) ~f:(fun e ->
    e.quantity > 0 && String.equal (normalize_name e.name) target)
;;

let apply_one_swap ~locked_set (dl : Decklist.t) ~(cut : string) ~(add : string)
  : (Decklist.t, string) Result.t
  =
  let cut_key = normalize_name cut in
  let add_key = normalize_name add in
  let add_clean = String.strip add in
  if String.is_empty cut_key
  then Error "Cut card name cannot be empty"
  else if String.is_empty add_clean
  then Error "Add card name cannot be empty"
  else if String.equal cut_key add_key
  then Error (sprintf "Cut and add card are identical (%S)" cut)
  else if List.exists dl.commanders ~f:(fun c -> String.equal (normalize_name c.name) cut_key)
  then Error (sprintf "Cannot cut commander %S" cut)
  else if Set.mem locked_set cut_key
  then Error (sprintf "Card %S is locked and cannot be cut" cut)
  else if (not (is_basic_land_name add_clean)) && deck_has_card dl add_clean
  then Error (sprintf "Cannot add duplicate non-basic card %S" add_clean)
  else (
    let add_entry =
      Decklist.Entry.make ~name:add_clean ~quantity:1 ~is_commander:false ()
    in
    let can_merge_basic =
      is_basic_land_name add_clean
      && List.exists dl.mainboard ~f:(fun e ->
           e.quantity > 0 && String.equal (normalize_name e.name) add_key)
    in
    let removed = ref false in
    let placed_in_place = ref false in
    let mainboard_after_cut =
      List.filter_map dl.mainboard ~f:(fun e ->
        if (not !removed) && e.quantity > 0 && String.equal (normalize_name e.name) cut_key
        then (
          removed := true;
          if e.quantity > 1
          then Some { e with quantity = e.quantity - 1 }
          else if not can_merge_basic
          then (
            (* Replace in-place so Common-Random-Numbers Fisher-Yates shuffles stay aligned *)
            placed_in_place := true;
            Some add_entry)
          else None)
        else Some e)
    in
    if not !removed
    then Error (sprintf "Card %S not found in mainboard" cut)
    else if !placed_in_place
    then Ok { dl with mainboard = mainboard_after_cut }
    else (
      let merged = ref false in
      let mainboard_after_add =
        if is_basic_land_name add_clean
        then
          List.map mainboard_after_cut ~f:(fun e ->
            if (not !merged) && String.equal (normalize_name e.name) add_key
            then (
              merged := true;
              { e with quantity = e.quantity + 1 })
            else e)
        else mainboard_after_cut
      in
      let final_mainboard =
        if !merged then mainboard_after_add else mainboard_after_add @ [ add_entry ]
      in
      Ok { dl with mainboard = final_mainboard }))
;;

let apply_swaps ~locked_cards (dl : Decklist.t) (swaps : (string * string) list)
  : (Decklist.t, string) Result.t
  =
  let locked_set = List.map locked_cards ~f:normalize_name |> String.Set.of_list in
  List.fold_result swaps ~init:dl ~f:(fun acc (cut, add) ->
    apply_one_swap ~locked_set acc ~cut ~add)
;;

let combo_key (c : Bracket.Combo_match.t) =
  let a = normalize_name c.card_a in
  let b = normalize_name c.card_b in
  if String.(a <= b) then a ^ "+" ^ b else b ^ "+" ^ a
;;

let min_bracket_for_combo (_ : Bracket.Combo_match.t) = 4

let check_bracket_transitions
      ~(target_bracket : Bracket.Tier.t)
      ~(before_rep : Bracket.Report.t)
      ~(after_rep : Bracket.Report.t)
      ~added_cards
  =
  let target_int = Bracket.Tier.to_int target_bracket in
  let before_floor = Bracket.Tier.to_int before_rep.minimum_bracket in
  let after_floor = Bracket.Tier.to_int after_rep.minimum_bracket in
  if after_floor > target_int && after_floor > before_floor
  then
    Error
      (sprintf
         "Swap raises bracket floor to %s (above target %s)"
         (Bracket.Tier.short_label after_rep.minimum_bracket)
         (Bracket.Tier.short_label target_bracket))
  else (
    let added_gc = List.find added_cards ~f:Bracket.is_game_changer in
    let gc_cap_exceeded =
      match Bracket.Tier.max_game_changers target_bracket with
      | None -> false
      | Some cap ->
        List.length after_rep.game_changers > cap
        && (Option.is_some added_gc
            || List.length after_rep.game_changers > List.length before_rep.game_changers)
    in
    if gc_cap_exceeded
    then (
      let offender = Option.value added_gc ~default:"Game Changer" in
      Error
        (sprintf
           "Adding Game Changer %S exceeds %s cap"
           offender
           (Bracket.Tier.short_label target_bracket)))
    else (
      let added_pfm =
        List.find added_cards ~f:Bracket.is_permanent_fast_mana_game_changer
      in
      let pfm_cap_exceeded =
        match Bracket.Tier.max_permanent_fast_mana_game_changers target_bracket with
        | None -> false
        | Some cap ->
          List.length after_rep.permanent_fast_mana_game_changers > cap
          && (Option.is_some added_pfm
              || List.length after_rep.permanent_fast_mana_game_changers
                 > List.length before_rep.permanent_fast_mana_game_changers)
      in
      if pfm_cap_exceeded
      then (
        let offender = Option.value added_pfm ~default:"Permanent Fast Mana Game Changer" in
        Error
          (sprintf
             "Adding Permanent Fast Mana Game Changer %S exceeds %s cap"
             offender
             (Bracket.Tier.short_label target_bracket)))
      else (
        let added_mld =
          if target_int < 5
          then List.find added_cards ~f:(fun c -> Bracket.is_mass_land_denial c)
          else None
        in
        match added_mld with
        | Some mld ->
          Error (sprintf "Adding Mass Land Denial card %S is illegal below Bracket 5" mld)
        | None ->
          let extra_turn_violation =
            List.find_map added_cards ~f:(fun c ->
              match Bracket.classify_extra_turn c with
              | None -> None
              | Some hit ->
                if target_int < 2
                then
                  Some
                    (sprintf
                       "Adding extra-turn spell %S is disallowed in %s"
                       c
                       (Bracket.Tier.short_label target_bracket))
                else if target_int < 4
                        && (hit.repeatable_or_loop || after_rep.extra_turn_chaining)
                then
                  Some
                    (sprintf
                       "Adding extra-turn card %S creates chaining/repeatable extra turns \
                        (disallowed below Bracket 4)"
                       c)
                else None)
          in
          (match extra_turn_violation with
           | Some msg -> Error msg
           | None ->
             let before_combos =
               List.map before_rep.two_card_combos ~f:combo_key |> String.Set.of_list
             in
             let new_illegal_combo =
               List.find after_rep.two_card_combos ~f:(fun c ->
                 (not (Set.mem before_combos (combo_key c)))
                 && min_bracket_for_combo c > target_int)
             in
             (match new_illegal_combo with
              | Some c ->
                Error
                  (sprintf
                     "Swap introduces %s 2-card infinite combo (%s + %s), disallowed in %s"
                     (Bracket.Combo_speed.to_string c.speed)
                     c.card_a
                     c.card_b
                     (Bracket.Tier.short_label target_bracket))
              | None -> Ok ())))))
;;

let check_card_ci ~catalog ~cmd_ci ?metadata name =
  match cmd_ci with
  | None -> Ok ()
  | Some allowed ->
    (match card_color_identity_opt ~catalog ?metadata name with
     | None -> Ok ()
     | Some cols ->
       let illegal = List.filter cols ~f:(fun c -> not (Set.mem allowed c)) in
       if List.is_empty illegal
       then Ok ()
       else
         Error
           (sprintf
              "Card %S has off-color identity (%s)"
              name
              (List.map illegal ~f:Color.to_symbol |> String.concat ~sep:",")))
;;

let validate_swap
      ~catalog
      ~(target_bracket : Bracket.Tier.t)
      ~locked_cards
      ~(decklist : Decklist.t)
      ~cut
      ~add
  =
  let open Result.Let_syntax in
  let%bind after = apply_swaps ~locked_cards decklist [ cut, add ] in
  let cmd_ci = commander_color_identity ~catalog decklist in
  let%bind () = check_card_ci ~catalog ~cmd_ci add in
  let before_rep = Bracket.evaluate_decklist ~catalog decklist in
  let after_rep = Bracket.evaluate_decklist ~catalog after in
  check_bracket_transitions ~target_bracket ~before_rep ~after_rep ~added_cards:[ add ]
;;

let validate_combined_deck
      ~catalog
      ~(target_bracket : Bracket.Tier.t)
      ~(before : Decklist.t)
      ~(after : Decklist.t)
  =
  let open Result.Let_syntax in
  let cmd_ci = commander_color_identity ~catalog after in
  let before_names =
    List.map before.mainboard ~f:(fun e -> normalize_name e.name) |> String.Set.of_list
  in
  let added_entries =
    List.filter after.mainboard ~f:(fun e ->
      e.quantity > 0 && not (Set.mem before_names (normalize_name e.name)))
  in
  let%bind () =
    List.fold_result added_entries ~init:() ~f:(fun () e ->
      check_card_ci ~catalog ~cmd_ci ?metadata:e.metadata e.name)
  in
  let added_cards = List.map added_entries ~f:(fun e -> e.name) in
  let before_rep = Bracket.evaluate_decklist ~catalog before in
  let after_rep = Bracket.evaluate_decklist ~catalog after in
  check_bracket_transitions ~target_bracket ~before_rep ~after_rep ~added_cards
;;

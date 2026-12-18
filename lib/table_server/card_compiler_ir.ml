open! Core
open Quadrille_table
open Card_compiler_fast_path
module Core_color = Quadrille_core.Color
module Core_mana = Quadrille_core.Mana
module Core_meta = Quadrille_core.Card_metadata
module Catalog = Quadrille_core.Catalog
module P_card = Quadrille_protocol.Card
module Cr_types = Quadrille_rules.Cr_types
module Dsl = Quadrille_rules.Cr_card_dsl
module Cr_engine = Quadrille_rules.Cr_engine

(* -------------------------------------------------------------------------- *)
(* Defensive JSON extraction & JSON helpers *)
(* -------------------------------------------------------------------------- *)

let strip_think_tags (s : string) : string =
  let rec loop pos acc =
    match String.substr_index s ~pos ~pattern:"<think>" with
    | None -> String.concat (List.rev (String.drop_prefix s pos :: acc))
    | Some open_idx ->
      let before = String.sub s ~pos ~len:(open_idx - pos) in
      (match String.substr_index s ~pos:(open_idx + 7) ~pattern:"</think>" with
       | None -> String.concat (List.rev (before :: acc))
       | Some close_idx -> loop (close_idx + 8) (before :: acc))
  in
  loop 0 []
;;

let strip_markdown_fences (s : string) : string =
  let trimmed = String.strip s in
  if String.is_prefix trimmed ~prefix:"```"
  then (
    let after_open =
      match String.index trimmed '\n' with
      | Some nl -> String.drop_prefix trimmed (nl + 1)
      | None -> String.drop_prefix trimmed 3
    in
    let without_close =
      let t = String.strip after_open in
      match String.chop_suffix t ~suffix:"```" with
      | Some body -> body
      | None -> t
    in
    String.strip without_close)
  else trimmed
;;

let extract_json_object (raw : string) : Yojson.Safe.t Or_error.t =
  let cleaned = strip_think_tags raw |> strip_markdown_fences in
  match String.index cleaned '{', String.rindex cleaned '}' with
  | Some start_idx, Some end_idx when end_idx >= start_idx ->
    let slice = String.sub cleaned ~pos:start_idx ~len:(end_idx - start_idx + 1) in
    Or_error.try_with (fun () -> Yojson.Safe.from_string slice)
  | _ ->
    Or_error.errorf
      "No JSON object found in compiler response (%s)"
      (String.prefix cleaned 160)
;;

let json_field json key =
  match json with
  | `Assoc fields -> List.Assoc.find fields ~equal:String.equal key
  | _ -> None
;;

let json_string_opt json key =
  match json_field json key with
  | Some (`String s) ->
    let t = String.strip s in
    if String.is_empty t then None else Some t
  | _ -> None
;;

let json_int_opt json key =
  match json_field json key with
  | Some (`Int n) -> Some n
  | Some (`Float f) -> Some (Float.to_int f)
  | Some (`String s) -> Int.of_string_opt (String.strip s)
  | _ -> None
;;

let json_bool_opt json key =
  match json_field json key with
  | Some (`Bool b) -> Some b
  | _ -> None
;;

let json_list_opt json key =
  match json_field json key with
  | Some (`List xs) -> Some xs
  | _ -> None
;;

let parse_string_list json key =
  match json_list_opt json key with
  | None -> []
  | Some xs ->
    List.filter_map xs ~f:(function
      | `String s ->
        let t = String.strip s in
        if String.is_empty t then None else Some t
      | _ -> None)
;;

(* -------------------------------------------------------------------------- *)
(* JSON -> Catalog.Ability.t lowering *)
(* -------------------------------------------------------------------------- *)

let parse_catalog_production (s : string) : Core_mana.Production.t option =
  let p = String.uppercase (String.strip s) in
  if String.equal p "ANY" || String.equal p "ANY_COLOR"
  then Some Core_mana.Production.Any_color
  else if String.equal p "C" || String.equal p "COLORLESS"
  then Some Core_mana.Production.Colorless
  else (
    let parts =
      String.split_on_chars p ~on:[ '/'; ','; ' '; '|' ]
      |> List.filter_map ~f:parse_core_color_opt
      |> List.dedup_and_sort ~compare:Core_color.compare
    in
    match parts with
    | [] -> None
    | [ c ] -> Some (Core_mana.Production.Fixed c)
    | cs -> Some (Core_mana.Production.Choice cs))
;;

let parse_one_catalog_ability (ab : Yojson.Safe.t) : Catalog.Ability.t option =
  match json_string_opt ab "kind" |> Option.map ~f:String.lowercase with
  | Some "mana_producer" ->
    let prod_str = json_string_opt ab "produces" |> Option.value ~default:"C" in
    let amount = json_int_opt ab "amount" |> Option.value ~default:1 |> Int.max 1 in
    Option.map (parse_catalog_production prod_str) ~f:(fun produces ->
      Catalog.Ability.Mana_producer { produces; amount })
  | Some "ramp" ->
    let lands_fetched = json_int_opt ab "lands_fetched" |> Option.value ~default:1 in
    let tapped = json_bool_opt ab "tapped" |> Option.value ~default:true in
    let basic_only = json_bool_opt ab "basic_only" |> Option.value ~default:true in
    let to_hand = json_int_opt ab "to_hand" |> Option.value ~default:0 in
    Some (Catalog.Ability.Ramp { lands_fetched; tapped; basic_only; to_hand })
  | Some "card_draw" ->
    let amount = json_int_opt ab "amount" |> Option.value ~default:1 in
    Some (Catalog.Ability.Card_draw amount)
  | Some "tutor" ->
    let target =
      match json_string_opt ab "target" |> Option.map ~f:String.lowercase with
      | Some "land" -> Catalog.Tutor_target.Land
      | Some "creature" -> Creature
      | Some "artifact" -> Artifact
      | Some "instant_or_sorcery" -> Instant_or_sorcery
      | Some "mana_rock" -> Mana_rock
      | _ -> Any
    in
    let to_hand = json_bool_opt ab "to_hand" |> Option.value ~default:true in
    Some (Catalog.Ability.Tutor { target; to_hand })
  | Some "interaction" ->
    (match json_string_opt ab "interaction_kind" |> Option.map ~f:String.lowercase with
     | Some "counterspell" -> Some (Catalog.Ability.Interaction Counterspell)
     | Some "removal" -> Some (Catalog.Ability.Interaction Removal)
     | Some "board_wipe" -> Some (Catalog.Ability.Interaction Board_wipe)
     | Some "protection" -> Some (Catalog.Ability.Interaction Protection)
     | _ -> None)
  | Some "extra_land_drop" ->
    let amount = json_int_opt ab "amount" |> Option.value ~default:1 in
    Some (Catalog.Ability.Extra_land_drop amount)
  | Some "landfall_draw" ->
    let amount = json_int_opt ab "amount" |> Option.value ~default:1 in
    Some (Catalog.Ability.Landfall_draw amount)
  | Some "enters_tapped" -> Some Catalog.Ability.Enters_tapped
  | Some "haste" -> Some Catalog.Ability.Haste
  | _ -> None
;;

let lower_catalog_abilities_json ~(card : Card_ref.t) (json : Yojson.Safe.t)
  : Catalog.Ability.t list
  =
  let raw_list =
    match json_list_opt json "catalog_abilities" with
    | Some xs -> xs
    | None -> Option.value (json_list_opt json "abilities") ~default:[]
  in
  let parsed = List.filter_map raw_list ~f:parse_one_catalog_ability in
  sanitize_catalog_abilities card parsed
;;

(* -------------------------------------------------------------------------- *)
(* JSON IR -> Cr_card_dsl.Card_def.t deterministic lowering *)
(* -------------------------------------------------------------------------- *)

let parse_proto_card_type_opt (s : string) : P_card.Card_type.t option =
  match String.lowercase (String.strip s) with
  | "land" -> Some Land
  | "creature" -> Some Creature
  | "artifact" -> Some Artifact
  | "enchantment" -> Some Enchantment
  | "instant" -> Some Instant
  | "sorcery" -> Some Sorcery
  | _ -> None
;;

let parse_zone_opt (s : string) : Cr_types.Zone.t option =
  match String.lowercase (String.strip s) with
  | "library" -> Some Library
  | "hand" -> Some Hand
  | "battlefield" -> Some Battlefield
  | "graveyard" | "gy" -> Some Graveyard
  | "stack" -> Some Stack
  | "exile" -> Some Exile
  | "command" -> Some Command
  | _ -> None
;;

let parse_counter_kind (s : string) : Cr_types.Counter_kind.t =
  match String.lowercase (String.strip s) with
  | "plus_one" | "+1/+1" | "plus_1" -> Plus_one
  | "minus_one" | "-1/-1" | "minus_1" -> Minus_one
  | "charge" -> Charge
  | "quest" -> Quest
  | "blood" -> Blood
  | "descent" -> Descent
  | "stun" -> Stun
  | "vow" -> Vow
  | "loyalty" -> Loyalty
  | other -> Generic other
;;

let parse_mana_symbol_opt (s : string) : Cr_types.Mana_symbol.t option =
  match String.uppercase (String.strip s) with
  | "C" | "COLORLESS" -> Some Colorless
  | other ->
    Option.map (parse_proto_color_opt other) ~f:(fun c -> Cr_types.Mana_symbol.Color c)
;;

(* Yojson preserves duplicate keys. Reject ambiguity before any first-match
   lookup, including the container of a payment or a nested modal branch. *)
let rec check_unique_fields (json : Yojson.Safe.t) =
  match json with
  | `Assoc fields ->
    (match List.find_a_dup (List.map fields ~f:fst) ~compare:String.compare with
     | Some key -> Error (sprintf "Duplicate field %S" key)
     | None ->
       List.fold_result fields ~init:() ~f:(fun () (_, value) -> check_unique_fields value))
  | `List items ->
    List.fold_result items ~init:() ~f:(fun () value -> check_unique_fields value)
  | _ -> Ok ()
;;

(* A missing component can have a default. A supplied payment must survive
   lowering with the same meaning. *)
let check_payment_keys label obj allowed =
  match obj with
  | `Assoc fields ->
    (match List.find fields ~f:(fun (key, _) -> not (List.mem allowed key ~equal:String.equal)) with
     | Some (key, _) -> Error (sprintf "Unsupported %s field %S" label key)
     | None -> Ok ())
  | _ -> Error (label ^ " must be an object")
;;

let payment_int obj key ~default =
  let error = key ^ " must be an integer" in
  match json_field obj key with
  | None -> Ok default
  | Some (`Int n) -> Ok n
  | Some (`Float f) when Float.is_integer f ->
    Result.of_option (Float.iround_towards_zero f) ~error
  | Some (`String s) when String.for_all (String.strip s) ~f:Char.is_digit ->
    Result.of_option (Int.of_string_opt (String.strip s)) ~error
  | _ -> Error error
;;

let payment_bool obj key =
  match json_field obj key with
  | None -> Ok false
  | Some (`Bool b) -> Ok b
  | _ -> Error (key ^ " must be a boolean")
;;

let optional_payment_int obj key =
  match json_field obj key with
  | None | Some `Null -> Ok None
  | Some _ -> Result.map (payment_int obj key ~default:0) ~f:Option.some
;;

let parse_cr_mana_cost_str (s : string) : (Cr_types.Cr_mana_cost.t, string) Result.t =
  let trimmed = String.strip s in
  if String.is_empty trimmed
  then Error "Empty mana cost, use {0} for zero"
  else if String.equal trimmed "{0}" || String.equal trimmed "0"
  then Ok Cr_types.Cr_mana_cost.zero
  else (
    match Core_mana.Cost.of_string trimmed with
    (* The CR mana type cannot preserve these payment alternatives. *)
    | Ok c
      when c.snow > 0
           || List.exists c.special_pips ~f:(function
             | Two_brid _ | Colorless_hybrid _ | Hybrid_phyrexian _ -> true
             | Hybrid _ | Phyrexian _ -> false) ->
      Error (sprintf "Unsupported mana cost %S" trimmed)
    | Ok c -> Ok (Cr_types.Cr_mana_cost.of_core c)
    | Error err ->
      Error (sprintf "Invalid mana cost %S: %s" trimmed (Error.to_string_hum err)))
;;

let parse_target_spec_str (raw : string) : (Cr_types.Target_spec.t, string) Result.t =
  match String.lowercase (String.strip raw) with
  | "" | "none" | "no_target" -> Ok No_target
  | "any_target" -> Ok Any_target
  | "any_target_dealt_damage_this_turn" -> Ok Any_target_dealt_damage_this_turn
  | "opponent_player" | "target_opponent" -> Ok Opponent_player
  | "any_player" | "target_player" -> Ok Any_player
  | "target_creature" | "creature" -> Ok Target_creature
  | "target_opponent_creature" -> Ok Target_opponent_creature
  | "target_own_creature" -> Ok Target_own_creature
  | "target_nonartifact_creature" -> Ok Target_nonartifact_creature
  | "target_nonblack_creature" -> Ok Target_nonblack_creature
  | "target_creature_with_defender" -> Ok Target_creature_with_defender
  | "target_tapped_creature" -> Ok Target_tapped_creature
  | "target_artifact" | "artifact" -> Ok Target_artifact
  | "target_enchantment" | "enchantment" -> Ok Target_enchantment
  | "target_land" | "land" -> Ok Target_land
  | "target_planeswalker" | "planeswalker" -> Ok Target_planeswalker
  | "target_artifact_or_creature" -> Ok Target_artifact_or_creature
  | "target_artifact_or_enchantment" -> Ok Target_artifact_or_enchantment
  | "target_opponent_artifact_or_enchantment" ->
    Ok Target_opponent_artifact_or_enchantment
  | "target_creature_or_enchantment" -> Ok Target_creature_or_enchantment
  | "target_permanent" | "permanent" -> Ok Target_permanent
  | "target_nonland_permanent" | "nonland_permanent" -> Ok Target_nonland_permanent
  | "target_opponent_nonland_permanent" -> Ok Target_opponent_nonland_permanent
  | "target_own_permanent" -> Ok Target_own_permanent
  | "target_own_nonland_permanent" -> Ok Target_own_nonland_permanent
  | "target_other_own_permanent" -> Ok Target_other_own_permanent
  | "target_own_artifact_creature_or_land" -> Ok Target_own_artifact_creature_or_land
  | "target_monocolored_permanent" -> Ok Target_monocolored_permanent
  | "target_permanent_mv_ge_4" -> Ok Target_permanent_mv_ge_4
  | "target_permanent_owned_not_controlled" -> Ok Target_permanent_owned_not_controlled
  | "target_creature_land_or_planeswalker" -> Ok Target_creature_land_or_planeswalker
  | "target_spell" | "spell" -> Ok Target_spell
  | "target_noncreature_spell" -> Ok Target_noncreature_spell
  | "target_enchantment_instant_or_sorcery_spell" ->
    Ok Target_enchantment_instant_or_sorcery_spell
  | "target_spell_or_opponent_nonland" -> Ok Target_spell_or_opponent_nonland
  | "target_spell_mv_le_gy" -> Ok Target_spell_mv_le_gy
  | "target_creature_mv_le_gy" -> Ok Target_creature_mv_le_gy
  | "target_gy_card" | "gy_card" -> Ok Target_gy_card
  | "target_own_gy_creature" | "own_gy_creature" -> Ok Target_own_gy_creature
  | "target_own_gy_artifact" | "own_gy_artifact" -> Ok Target_own_gy_artifact
  | "target_own_gy_instant_or_sorcery" -> Ok Target_own_gy_instant_or_sorcery
  | "target_own_gy_enchantment" -> Ok Target_own_gy_enchantment
  | other -> Error (sprintf "Unknown target_spec %S" other)
;;

let parse_target_spec_field json key : (Cr_types.Target_spec.t, string) Result.t =
  match json_field json key with
  | None | Some `Null -> Ok Cr_types.Target_spec.No_target
  | Some (`String s) -> parse_target_spec_str s
  | Some _ -> Error (sprintf "Field %S must be a string" key)
;;

let parse_token_spec (json : Yojson.Safe.t) : (Dsl.Token_spec.t, string) Result.t =
  match json with
  | `String preset ->
    (match String.lowercase (String.strip preset) with
     | "treasure" -> Ok Dsl.Token_spec.treasure
     | "bird" | "bird_2_2" -> Ok Dsl.Token_spec.bird_2_2
     | "elephant" | "elephant_3_3" -> Ok Dsl.Token_spec.elephant_3_3
     | "ape" | "ape_3_3" -> Ok Dsl.Token_spec.ape_3_3
     | "spirit" | "spirit_1_1" -> Ok Dsl.Token_spec.spirit_1_1
     | "soldier" | "soldier_1_1_tapped" -> Ok Dsl.Token_spec.soldier_1_1_tapped
     | "thopter" | "thopter_1_1" -> Ok Dsl.Token_spec.thopter_1_1
     | "servo" | "servo_1_1" -> Ok Dsl.Token_spec.servo_1_1
     | "beast" | "beast_3_3" ->
       Ok
         { Dsl.Token_spec.name = "Beast"
         ; types = [ Creature ]
         ; subtypes = [ Creature_type "Beast" ]
         ; colors = [ G ]
         ; power = Some 3
         ; toughness = Some 3
         ; keywords = []
         ; tapped = false
         ; dynamic_artifact_pt = false
         }
     | other -> Error (sprintf "Unknown token preset %S" other))
  | `Assoc _ ->
    let name = json_string_opt json "name" |> Option.value ~default:"Token" in
    let types =
      let raw = parse_string_list json "types" in
      let parsed = List.filter_map raw ~f:parse_proto_card_type_opt in
      if List.is_empty parsed then [ P_card.Card_type.Creature ] else parsed
    in
    let is_creature =
      List.mem types P_card.Card_type.Creature ~equal:P_card.Card_type.equal
    in
    let subtypes =
      parse_string_list json "subtypes"
      |> List.map ~f:(fun s ->
        match String.lowercase s with
        | "treasure" -> Cr_types.Subtype.Treasure
        | _ -> Cr_types.Subtype.Creature_type s)
    in
    let colors =
      parse_string_list json "colors" |> List.filter_map ~f:parse_proto_color_opt
    in
    let power =
      match json_int_opt json "power" with
      | Some p -> Some p
      | None -> if is_creature then Some 1 else None
    in
    let toughness =
      match json_int_opt json "toughness" with
      | Some tg -> Some tg
      | None -> if is_creature then Some 1 else None
    in
    let keywords =
      parse_string_list json "keywords" |> List.filter_map ~f:parse_keyword_token
    in
    let tapped = json_bool_opt json "tapped" |> Option.value ~default:false in
    Ok
      { Dsl.Token_spec.name
      ; types
      ; subtypes
      ; colors
      ; power
      ; toughness
      ; keywords
      ; tapped
      ; dynamic_artifact_pt = false
      }
  | _ -> Error "Token spec must be a JSON object or preset string"
;;

let parse_land_etb (json : Yojson.Safe.t) : (Dsl.Land_etb_condition.t, string) Result.t =
  match json_field json "land_etb" with
  | None | Some `Null -> Ok Always_untapped
  | Some (`String s) ->
    (match String.lowercase (String.strip s) with
     | "" | "always_untapped" | "untapped" -> Ok Always_untapped
     | "always_tapped" | "tapped" -> Ok Always_tapped
     | "shock_pay_2_life" | "shock" -> Ok Shock_pay_2_life
     | "bolt_pay_3_life" | "bolt" -> Ok Bolt_pay_3_life
     | "untapped_if_two_or_more_opponents" | "crowd_land" | "bond_land" ->
       Ok Untapped_if_two_or_more_opponents
     | "untapped_if_two_or_more_other_lands" | "slow_land" ->
       Ok Untapped_if_two_or_more_other_lands
     | "untapped_if_two_or_fewer_other_lands" | "fast_land" ->
       Ok Untapped_if_two_or_fewer_other_lands
     | "untapped_if_two_or_more_basic_lands" -> Ok Untapped_if_two_or_more_basic_lands
     | "untapped_if_three_or_more_other_islands" ->
       Ok Untapped_if_three_or_more_other_islands
     | other -> Error (sprintf "Unknown land_etb %S" other))
  | Some (`Assoc _ as obj) ->
    (match json_string_opt obj "kind" |> Option.map ~f:String.lowercase with
     | Some "untapped_if_controls_basic_type" ->
       let types =
         parse_string_list obj "types" |> List.filter_map ~f:parse_basic_land_type_opt
       in
       if List.is_empty types
       then Error "untapped_if_controls_basic_type requires non-empty 'types'"
       else Ok (Untapped_if_controls_basic_type types)
     | Some other -> Error (sprintf "Unknown land_etb object kind %S" other)
     | None -> Error "land_etb object missing 'kind'")
  | Some _ -> Error "land_etb must be a string or object"
;;

let parse_mana_ability (obj : Yojson.Safe.t) : (Dsl.Mana_ability_spec.t, string) Result.t =
  let open Result.Let_syntax in
  let fields keys = check_payment_keys "mana ability" obj ("kind" :: keys) in
  match json_string_opt obj "kind" |> Option.map ~f:String.lowercase with
  | None -> Error "mana_ability missing 'kind'"
  | Some "simple_colors" ->
    let%bind () = fields [ "colors" ] in
    let colors =
      parse_string_list obj "colors"
      |> List.filter_map ~f:parse_proto_color_opt
      |> List.dedup_and_sort ~compare:P_card.Color.compare
    in
    if List.is_empty colors
    then Error "simple_colors mana ability requires at least one color"
    else Ok (Dsl.Mana_ability_spec.Simple_colors colors)
  | Some "colorless" ->
    let%bind () = fields [ "amount"; "self_damage" ] in
    let%bind amount = payment_int obj "amount" ~default:1 in
    let%bind self_damage = payment_int obj "self_damage" ~default:0 in
    Ok (Dsl.Mana_ability_spec.Colorless { amount; self_damage })
  | Some "pain" ->
    let%bind () = fields [ "colors" ] in
    let colors =
      parse_string_list obj "colors" |> List.filter_map ~f:parse_proto_color_opt
    in
    if List.is_empty colors
    then Error "pain mana ability requires colors"
    else Ok (Dsl.Mana_ability_spec.Pain colors)
  | Some "horizon" ->
    let%bind () = fields [ "colors" ] in
    let colors =
      parse_string_list obj "colors" |> List.filter_map ~f:parse_proto_color_opt
    in
    if List.is_empty colors
    then Error "horizon mana ability requires colors"
    else Ok (Dsl.Mana_ability_spec.Horizon colors)
  | Some "signet" ->
    let%bind () = fields [ "c1"; "c2" ] in
    (match
       ( Option.bind (json_string_opt obj "c1") ~f:parse_proto_color_opt
       , Option.bind (json_string_opt obj "c2") ~f:parse_proto_color_opt )
     with
     | Some c1, Some c2 -> Ok (Dsl.Mana_ability_spec.Signet (c1, c2))
     | _ -> Error "signet requires valid c1 and c2 colors")
  | Some "filter" ->
    let%bind () = fields [ "c1"; "c2" ] in
    (match
       ( Option.bind (json_string_opt obj "c1") ~f:parse_proto_color_opt
       , Option.bind (json_string_opt obj "c2") ~f:parse_proto_color_opt )
     with
     | Some c1, Some c2 -> Ok (Dsl.Mana_ability_spec.Filter (c1, c2))
     | _ -> Error "filter requires valid c1 and c2 colors")
  | Some "command_tower" ->
    let%map () = fields [] in
    Dsl.Mana_ability_spec.Command_tower
  | Some "exotic_orchard" ->
    let%map () = fields [] in
    Dsl.Mana_ability_spec.Exotic_orchard
  | Some "any_color" ->
    let%map () = fields [] in
    Dsl.Mana_ability_spec.Any_color
  | Some "verge" ->
    let%bind () = fields [ "always"; "conditional"; "requires" ] in
    let requires =
      parse_string_list obj "requires" |> List.filter_map ~f:parse_basic_land_type_opt
    in
    (match
       ( Option.bind (json_string_opt obj "always") ~f:parse_proto_color_opt
       , Option.bind (json_string_opt obj "conditional") ~f:parse_proto_color_opt )
     with
     | Some always, Some conditional when not (List.is_empty requires) ->
       Ok (Dsl.Mana_ability_spec.Verge { always; conditional; requires })
     | _ -> Error "verge requires always, conditional, and requires basic land types")
  | Some "tainted" ->
    let%bind () = fields [ "colors"; "requires" ] in
    let colors =
      parse_string_list obj "colors" |> List.filter_map ~f:parse_proto_color_opt
    in
    (match Option.bind (json_string_opt obj "requires") ~f:parse_basic_land_type_opt with
     | Some requires when not (List.is_empty colors) ->
       Ok (Dsl.Mana_ability_spec.Tainted { colors; requires })
     | _ -> Error "tainted requires colors and requires basic land type")
  | Some "treasure_sac" ->
    let%map () = fields [] in
    Dsl.Mana_ability_spec.Treasure_sac
  | Some "colored_amount" ->
    let%bind () = fields [ "colors"; "amount"; "any_color"; "life_cost"; "sacrifice_self" ] in
    let colors =
      parse_string_list obj "colors" |> List.filter_map ~f:parse_proto_color_opt
    in
    let%bind amount = payment_int obj "amount" ~default:1 in
    let%bind any_color = payment_bool obj "any_color" in
    let%bind life_cost = payment_int obj "life_cost" ~default:0 in
    let%bind sacrifice_self = payment_bool obj "sacrifice_self" in
    Ok
      (Dsl.Mana_ability_spec.Colored_amount
         { colors; amount; any_color; life_cost; sacrifice_self })
  | Some other -> Error (sprintf "Unknown mana_ability kind %S" other)
;;

let rec parse_effect (json : Yojson.Safe.t) : (Dsl.Effect.t, string) Result.t =
  match json with
  | `Null -> Ok Dsl.Effect.Nop
  | `String s ->
    (match String.lowercase (String.strip s) with
     | "" | "nop" | "none" -> Ok Nop
     | "exile_target" -> Ok Exile_target
     | "bounce_target" -> Ok Bounce_target
     | "tuck_target_to_library" -> Ok Tuck_target_to_library
     | "flicker_target" -> Ok Flicker_target
     | "untap_self" -> Ok Untap_self
     | "untap_all_own_nonlands" -> Ok Untap_all_own_nonlands
     | "draw_x" -> Ok Draw_x
     | "each_player_draws_x" -> Ok Each_player_draws_x
     | "deal_damage_x_to_target" -> Ok Deal_damage_x_to_target
     | "exile_target_and_gain_power_life" -> Ok Exile_target_and_gain_power_life
     | "exile_target_and_fetch_basic" -> Ok Exile_target_and_fetch_basic
     | "exile_target_gy" -> Ok Exile_target_gy
     | "exile_each_opp_gy" -> Ok Exile_each_opp_gy
     | "exile_target_gy_card" -> Ok Exile_target_gy_card
     | "equip_self_to_target" -> Ok Equip_self_to_target
     | "return_self_from_gy_to_hand" -> Ok Return_self_from_gy_to_hand
     | "target_cant_be_blocked_eot" -> Ok Target_cant_be_blocked_eot
     | "target_cant_block_eot" -> Ok Target_cant_block_eot
     | other -> Error (sprintf "Unknown shorthand effect %S" other))
  | `Assoc _ ->
    let open Result.Let_syntax in
    let int_amt ?(default = 1) () =
      Option.first_some (json_int_opt json "amount") (json_int_opt json "count")
      |> Option.value ~default
    in
    (match json_string_opt json "kind" |> Option.map ~f:String.lowercase with
     | None -> Error "Effect object missing 'kind'"
     | Some "nop" -> Ok Nop
     | Some "sequence" ->
       (match json_list_opt json "effects" with
        | None -> Error "sequence effect missing 'effects' list"
        | Some items ->
          let%map effs = List.map items ~f:parse_effect |> Result.all in
          Dsl.Effect.Sequence effs)
     | Some "draw" -> Ok (Draw (int_amt ()))
     | Some "additional_land_drops_this_turn" ->
       Ok (Additional_land_drops_this_turn (int_amt ()))
     | Some "each_player_draws" -> Ok (Each_player_draws (int_amt ()))
     | Some "target_player_draws" -> Ok (Target_player_draws (int_amt ()))
     | Some "draw_x" -> Ok Draw_x
     | Some "each_player_draws_x" -> Ok Each_player_draws_x
     | Some "gain_life" -> Ok (Gain_life (int_amt ()))
     | Some "lose_life" -> Ok (Lose_life (int_amt ()))
     | Some "target_player_loses_life" -> Ok (Target_player_loses_life (int_amt ()))
     | Some "target_opp_loses_life" -> Ok (Target_opp_loses_life (int_amt ()))
     | Some "each_opp_loses_life" -> Ok (Each_opp_loses_life (int_amt ()))
     | Some "each_player_takes_damage" -> Ok (Each_player_takes_damage (int_amt ()))
     | Some "drain_each_opponent" -> Ok (Drain_each_opponent (int_amt ()))
     | Some "drain_affected_player" -> Ok (Drain_affected_player (int_amt ()))
     | Some "deal_damage_to_target" -> Ok (Deal_damage_to_target (int_amt ()))
     | Some "deal_damage_x_to_target" -> Ok Deal_damage_x_to_target
     | Some "deal_damage_each_opponent" -> Ok (Deal_damage_each_opponent (int_amt ()))
     | Some "deal_damage_each_opp_and_creatures" ->
       Ok (Deal_damage_each_opp_and_creatures (int_amt ()))
     | Some "deal_damage_each_opp_creatures_and_planeswalkers" ->
       Ok (Deal_damage_each_opp_creatures_and_planeswalkers (int_amt ()))
     | Some "deal_damage_each_opp_creature" ->
       Ok (Deal_damage_each_opp_creature (int_amt ()))
     | Some "destroy_target" ->
       let cant_regenerate =
         json_bool_opt json "cant_regenerate" |> Option.value ~default:false
       in
       Ok (Destroy_target { cant_regenerate })
     | Some "exile_target" -> Ok Exile_target
     | Some "exile_target_and_gain_power_life" -> Ok Exile_target_and_gain_power_life
     | Some "exile_target_and_fetch_basic" -> Ok Exile_target_and_fetch_basic
     | Some "destroy_target_and_give_token" ->
       (match json_field json "token" with
        | None -> Error "destroy_target_and_give_token missing 'token'"
        | Some tok_json ->
          let%map tok = parse_token_spec tok_json in
          Dsl.Effect.Destroy_target_and_give_token tok)
     | Some "exile_target_and_give_token" ->
       (match json_field json "token" with
        | None -> Error "exile_target_and_give_token missing 'token'"
        | Some tok_json ->
          let%map tok = parse_token_spec tok_json in
          Dsl.Effect.Exile_target_and_give_token tok)
     | Some "bounce_target" -> Ok Bounce_target
     | Some "tuck_target_to_library" -> Ok Tuck_target_to_library
     | Some "flicker_target" -> Ok Flicker_target
     | Some "board_wipe_creatures" ->
       let gain_life_per_destroyed =
         json_bool_opt json "gain_life_per_destroyed" |> Option.value ~default:false
       in
       let nonartifact_only =
         json_bool_opt json "nonartifact_only" |> Option.value ~default:false
       in
       let exile = json_bool_opt json "exile" |> Option.value ~default:false in
       Ok (Board_wipe_creatures { gain_life_per_destroyed; nonartifact_only; exile })
     | Some "board_exile_by_type" ->
       (match
          Option.bind (json_string_opt json "card_type") ~f:parse_proto_card_type_opt
        with
        | Some ct -> Ok (Board_exile_by_type ct)
        | None -> Error "board_exile_by_type missing valid 'card_type'")
     | Some "board_bounce_nonland" ->
       let opp_only = json_bool_opt json "opp_only" |> Option.value ~default:false in
       let nonhistoric_only =
         json_bool_opt json "nonhistoric_only" |> Option.value ~default:false
       in
       Ok (Board_bounce_nonland { opp_only; nonhistoric_only })
     | Some "board_wipe_by_types" ->
       let types =
         parse_string_list json "types" |> List.filter_map ~f:parse_proto_card_type_opt
       in
       if List.is_empty types
       then Error "board_wipe_by_types requires non-empty 'types'"
       else (
         let exile = json_bool_opt json "exile" |> Option.value ~default:false in
         let opp_only = json_bool_opt json "opp_only" |> Option.value ~default:false in
         let exclude_self =
           json_bool_opt json "exclude_self" |> Option.value ~default:false
         in
         let max_mv = json_int_opt json "max_mv" in
         Ok (Board_wipe_by_types { types; exile; opp_only; exclude_self; max_mv }))
     | Some "counter_target_spell" ->
       let%bind unless_pay = optional_payment_int json "unless_pay" in
       let arcane_denial =
         json_bool_opt json "arcane_denial" |> Option.value ~default:false
       in
       let%map give_tokens =
         match json_field json "give_tokens" with
         | None | Some `Null -> Ok None
         | Some gt_json ->
           let tok_json = Option.value (json_field gt_json "token") ~default:gt_json in
           let count = json_int_opt gt_json "count" |> Option.value ~default:1 in
           let%map tok = parse_token_spec tok_json in
           Some (tok, count)
       in
       Dsl.Effect.Counter_target_spell { unless_pay; give_tokens; arcane_denial }
     | Some "create_tokens" ->
       (match json_field json "token" with
        | None -> Error "create_tokens missing 'token'"
        | Some tok_json ->
          let%map token = parse_token_spec tok_json in
          let count = int_amt () in
          let for_opponent =
            json_bool_opt json "for_opponent" |> Option.value ~default:false
          in
          Dsl.Effect.Create_tokens { token; count; for_opponent })
     | Some "create_x_tokens" ->
       (match json_field json "token" with
        | None -> Error "create_x_tokens missing 'token'"
        | Some tok_json ->
          let%map token = parse_token_spec tok_json in
          Dsl.Effect.Create_x_tokens token)
     | Some "scry" -> Ok (Scry (int_amt ()))
     | Some "surveil" -> Ok (Surveil (int_amt ()))
     | Some "mill_self" -> Ok (Mill_self (int_amt ()))
     | Some "mill_target_player" -> Ok (Mill_target_player (int_amt ()))
     | Some "each_opp_mills_hand_size" -> Ok Each_opp_mills_hand_size
     | Some "discard_self" -> Ok (Discard_self (int_amt ()))
     | Some "each_opp_discards" -> Ok (Each_opp_discards (int_amt ()))
     | Some "target_player_discards" -> Ok (Target_player_discards (int_amt ()))
     | Some "loot" ->
       let draw = json_int_opt json "draw" |> Option.value ~default:1 in
       let discard = json_int_opt json "discard" |> Option.value ~default:1 in
       Ok (Loot { draw; discard })
     | Some "wheel" ->
       let each_player = json_bool_opt json "each_player" |> Option.value ~default:true in
       let draw = json_int_opt json "draw" |> Option.value ~default:7 in
       Ok (Wheel { each_player; draw })
     | Some "untap_lands" -> Ok (Untap_lands (int_amt ()))
     | Some "untap_self" -> Ok Untap_self
     | Some "untap_all_own_nonlands" -> Ok Untap_all_own_nonlands
     | Some "add_mana" ->
       let sym_str =
         Option.first_some (json_string_opt json "symbol") (json_string_opt json "color")
         |> Option.value ~default:"C"
       in
       (match parse_mana_symbol_opt sym_str with
        | Some sym -> Ok (Add_mana (sym, int_amt ()))
        | None -> Error (sprintf "Invalid mana symbol %S in add_mana" sym_str))
     | Some "add_counters_self" ->
       let counter =
         json_string_opt json "counter"
         |> Option.value ~default:"plus_one"
         |> parse_counter_kind
       in
       Ok (Add_counters_self (counter, int_amt ()))
     | Some "add_counters_target" ->
       let counter =
         json_string_opt json "counter"
         |> Option.value ~default:"plus_one"
         |> parse_counter_kind
       in
       Ok (Add_counters_target (counter, int_amt ()))
     | Some "pump_target_eot" ->
       let power = json_int_opt json "power" |> Option.value ~default:0 in
       let toughness = json_int_opt json "toughness" |> Option.value ~default:0 in
       Ok (Pump_target_eot (power, toughness))
     | Some "pump_all_own_creatures" ->
       let power = json_int_opt json "power" |> Option.value ~default:0 in
       let toughness = json_int_opt json "toughness" |> Option.value ~default:0 in
       let permanent_counters =
         json_bool_opt json "permanent_counters" |> Option.value ~default:false
       in
       Ok (Pump_all_own_creatures { power; toughness; permanent_counters })
     | Some "grant_keywords_own_creatures_eot" ->
       let kws =
         parse_string_list json "keywords" |> List.filter_map ~f:parse_keyword_token
       in
       Ok (Grant_keywords_own_creatures_eot kws)
     | Some ("grant_self_keyword_eot" | "grant_keyword_self" | "grant_self_keyword") ->
       (match Option.bind (json_string_opt json "keyword") ~f:parse_keyword_token with
        | Some kw -> Ok (Grant_self_keyword_eot kw)
        | None -> Error "grant_self_keyword_eot missing valid 'keyword'")
     | Some "target_cant_be_blocked_eot" -> Ok Target_cant_be_blocked_eot
     | Some "target_cant_block_eot" -> Ok Target_cant_block_eot
     | Some "search_library" ->
       let card_types =
         parse_string_list json "card_types"
         |> List.filter_map ~f:parse_proto_card_type_opt
       in
       let basic_only = json_bool_opt json "basic_only" |> Option.value ~default:false in
       let land_subtypes =
         let raw = parse_string_list json "land_subtypes" in
         let parsed = List.filter_map raw ~f:parse_basic_land_type_opt in
         if List.is_empty parsed then None else Some parsed
       in
       let to_zone =
         json_string_opt json "to_zone"
         |> Option.bind ~f:parse_zone_opt
         |> Option.value ~default:Cr_types.Zone.Hand
       in
       let to_top = json_bool_opt json "to_top" |> Option.value ~default:false in
       let tapped = json_bool_opt json "tapped" |> Option.value ~default:false in
       let count = int_amt () in
       Ok
         (Search_library
            { card_types; basic_only; land_subtypes; to_zone; to_top; tapped; count })
     | Some "search_land_to_battlefield" ->
       let basic_only = json_bool_opt json "basic_only" |> Option.value ~default:true in
       let subtypes =
         let raw = parse_string_list json "subtypes" in
         let parsed = List.filter_map raw ~f:parse_basic_land_type_opt in
         if List.is_empty parsed then None else Some parsed
       in
       let tapped = json_bool_opt json "tapped" |> Option.value ~default:true in
       Ok (Search_land_to_battlefield { basic_only; subtypes; tapped })
     | Some "search_basic_to_hand" ->
       let bt =
         json_string_opt json "subtype"
         |> Option.bind ~f:parse_basic_land_type_opt
         |> Option.value ~default:Cr_types.Basic_land_type.Forest
       in
       Ok (Search_basic_to_hand (bt, int_amt ()))
     | Some "return_gy_card_to_hand" ->
       let spec_key =
         if Option.is_some (json_field json "spec") then "spec" else "target"
       in
       let%map spec =
         match json_field json spec_key with
         | None | Some `Null -> Ok Cr_types.Target_spec.Target_gy_card
         | _ -> parse_target_spec_field json spec_key
       in
       Dsl.Effect.Return_gy_card_to_hand spec
     | Some "reanimate_gy_card" ->
       let spec_key =
         if Option.is_some (json_field json "spec") then "spec" else "target"
       in
       let%map spec =
         match json_field json spec_key with
         | None | Some `Null -> Ok Cr_types.Target_spec.Target_own_gy_creature
         | _ -> parse_target_spec_field json spec_key
       in
       let any_gy = json_bool_opt json "any_gy" |> Option.value ~default:false in
       let tapped = json_bool_opt json "tapped" |> Option.value ~default:false in
       let lose_mv_life =
         json_bool_opt json "lose_mv_life" |> Option.value ~default:false
       in
       Dsl.Effect.Reanimate_gy_card { spec; any_gy; tapped; lose_mv_life }
     | Some "exile_target_gy" -> Ok Exile_target_gy
     | Some "exile_each_opp_gy" -> Ok Exile_each_opp_gy
     | Some "exile_target_gy_card" -> Ok Exile_target_gy_card
     | Some "impulse_exile" ->
       let count = int_amt () in
       let until_next_turn =
         json_bool_opt json "until_next_turn" |> Option.value ~default:false
       in
       Ok (Impulse_exile { count; until_next_turn })
     | Some "each_opp_sacrifices_creature" ->
       let nontoken_only =
         json_bool_opt json "nontoken_only" |> Option.value ~default:false
       in
       let token_only = json_bool_opt json "token_only" |> Option.value ~default:false in
       Ok (Each_opp_sacrifices_creature { nontoken_only; token_only })
     | Some "equip_self_to_target" -> Ok Equip_self_to_target
     | Some "return_self_from_gy_to_hand" -> Ok Return_self_from_gy_to_hand
     | Some "modal" ->
       let header =
         json_string_opt json "header" |> Option.value ~default:"Choose mode"
       in
       let min_choices = json_int_opt json "min_choices" |> Option.value ~default:1 in
       let max_choices =
         json_int_opt json "max_choices" |> Option.value ~default:min_choices
       in
       (match json_list_opt json "modes" with
        | None | Some [] -> Error "modal effect requires non-empty 'modes' list"
        | Some raw_modes ->
          let%map modes =
            List.map raw_modes ~f:(fun m ->
              let label = json_string_opt m "label" |> Option.value ~default:"Mode" in
              let%bind target = parse_target_spec_field m "target" in
              let%map eff =
                match json_field m "effect" with
                | None -> Error "modal mode missing 'effect'"
                | Some ej -> parse_effect ej
              in
              label, target, eff)
            |> Result.all
          in
          Dsl.Effect.Modal { header; min_choices; max_choices; modes })
     | Some other -> Error (sprintf "Unknown effect kind %S" other))
  | _ -> Error "Effect must be a JSON object, string, or null"
;;

let parse_trigger_event (s : string) : (Dsl.Trigger_event.t, string) Result.t =
  match String.lowercase (String.strip s) with
  | "on_etb_self" -> Ok On_etb_self
  | "on_etb_other_creature" -> Ok On_etb_other_creature
  | "on_etb_own_creature_or_artifact" -> Ok On_etb_own_creature_or_artifact
  | "on_etb_own_artifact" -> Ok On_etb_own_artifact
  | "on_etb_opp_creature" -> Ok On_etb_opp_creature
  | "on_etb_opp_land" -> Ok On_etb_opp_land
  | "on_etb_own_land" | "landfall" -> Ok On_etb_own_land
  | "on_etb_own_creature" -> Ok On_etb_own_creature
  | "on_ltb_self" -> Ok On_ltb_self
  | "on_dies_self" -> Ok On_dies_self
  | "on_dies_any_creature" -> Ok On_dies_any_creature
  | "on_dies_own_creature" -> Ok On_dies_own_creature
  | "on_you_cast_any_spell" -> Ok On_you_cast_any_spell
  | "on_you_cast_noncreature" -> Ok On_you_cast_noncreature
  | "on_you_cast_creature" -> Ok On_you_cast_creature
  | "on_you_cast_enchantment" -> Ok On_you_cast_enchantment
  | "on_you_cast_instant_or_sorcery" -> Ok On_you_cast_instant_or_sorcery
  | "on_you_cast_artifact" -> Ok On_you_cast_artifact
  | "on_you_cast_black_spell" -> Ok On_you_cast_black_spell
  | "on_any_player_casts_spell" -> Ok On_any_player_casts_spell
  | "on_any_player_casts_second_spell" -> Ok On_any_player_casts_second_spell
  | "on_opp_casts_spell" -> Ok On_opp_casts_spell
  | "on_opp_casts_noncreature" -> Ok On_opp_casts_noncreature
  | "on_opp_casts_second_spell" -> Ok On_opp_casts_second_spell
  | "on_you_draw" -> Ok On_you_draw
  | "on_opp_draws" -> Ok On_opp_draws
  | "on_opp_draws_second_card" -> Ok On_opp_draws_second_card
  | "on_any_player_draws_second_card" -> Ok On_any_player_draws_second_card
  | "on_you_gain_life" -> Ok On_you_gain_life
  | "on_you_lose_life" -> Ok On_you_lose_life
  | "on_opp_loses_life" -> Ok On_opp_loses_life
  | "on_you_pay_life" -> Ok On_you_pay_life
  | "on_counter_put_on_self" -> Ok On_counter_put_on_self
  | "on_source_deals_exact_1_damage" -> Ok On_source_deals_exact_1_damage
  | "on_noncombat_damage_to_opp" -> Ok On_noncombat_damage_to_opp
  | "on_creature_dealt_damage" -> Ok On_creature_dealt_damage
  | "on_enchanted_deals_damage_to_opp" -> Ok On_enchanted_deals_damage_to_opp
  | "on_enchanted_deals_damage_to_player" -> Ok On_enchanted_deals_damage_to_player
  | "on_self_combat_damage_to_player" -> Ok On_self_combat_damage_to_player
  | "on_self_attacks" -> Ok On_self_attacks
  | "on_you_attack_with_two_or_more" -> Ok On_you_attack_with_two_or_more
  | "on_opp_attacks_you_with_two_or_more" -> Ok On_opp_attacks_you_with_two_or_more
  | "on_your_upkeep" -> Ok On_your_upkeep
  | "on_each_upkeep" -> Ok On_each_upkeep
  | "on_each_draw_step" -> Ok On_each_draw_step
  | "on_your_first_main" -> Ok On_your_first_main
  | "on_your_begin_combat" -> Ok On_your_begin_combat
  | "on_your_end_step" -> Ok On_your_end_step
  | "on_each_end_step" -> Ok On_each_end_step
  | "on_self_untaps" -> Ok On_self_untaps
  | "on_lose_control_of_self" -> Ok On_lose_control_of_self
  | "on_card_put_into_opp_gy" -> Ok On_card_put_into_opp_gy
  | "on_artifact_leaves_your_gy" -> Ok On_artifact_leaves_your_gy
  | other -> Error (sprintf "Unknown trigger event %S" other)
;;

let parse_trigger (obj : Yojson.Safe.t) : (Dsl.Trigger_def.t, string) Result.t =
  let open Result.Let_syntax in
  let%bind event =
    match json_string_opt obj "event" with
    | None -> Error "trigger missing 'event'"
    | Some s -> parse_trigger_event s
  in
  let label = json_string_opt obj "label" |> Option.value ~default:"Triggered ability" in
  let%bind target = parse_target_spec_field obj "target" in
  let%bind eff =
    match Option.first_some (json_field obj "effect") (json_field obj "eff") with
    | None -> Error "trigger missing 'effect'"
    | Some ej -> parse_effect ej
  in
  let once_per_turn = json_bool_opt obj "once_per_turn" |> Option.value ~default:false in
  let requires_untapped =
    json_bool_opt obj "requires_untapped" |> Option.value ~default:false
  in
  let%bind condition =
    match json_field obj "condition" with
    | None | Some `Null | Some (`String ("always" | "Always" | "")) ->
      Ok Dsl.Trigger_condition.Always
    | Some
        (`String
          ("opp_lost_at_least_2_life_this_turn" | "Opp_lost_at_least_2_life_this_turn"))
      -> Ok Dsl.Trigger_condition.Opp_lost_at_least_2_life_this_turn
    | Some (`Assoc _ as cobj) ->
      (match json_string_opt cobj "kind" |> Option.map ~f:String.lowercase with
       | Some "self_has_at_least_counters" ->
         let ck =
           json_string_opt cobj "counter"
           |> Option.value ~default:"plus_one"
           |> parse_counter_kind
         in
         let cnt = json_int_opt cobj "count" |> Option.value ~default:1 in
         Ok (Dsl.Trigger_condition.Self_has_at_least_counters (ck, cnt))
       | Some other -> Error (sprintf "Unknown trigger condition %S" other)
       | None -> Ok Dsl.Trigger_condition.Always)
    | Some _ -> Error "Invalid trigger condition"
  in
  let%map optional_payment =
    match json_field obj "optional_payment" with
    | None | Some `Null -> Ok None
    | Some (`Assoc _ as pobj) ->
      let generic make =
        let%bind () = check_payment_keys "optional_payment" pobj [ "kind"; "amount" ] in
        let%map amt = payment_int pobj "amount" ~default:1 in
        Some (make amt)
      in
      (match json_string_opt pobj "kind" |> Option.map ~f:String.lowercase with
       | Some "affected_player_may_pay_to_prevent" ->
         generic (fun n -> Dsl.Trigger_payment.Affected_player_may_pay_to_prevent n)
       | Some "controller_may_pay_to_resolve" ->
         generic (fun n -> Dsl.Trigger_payment.Controller_may_pay_to_resolve n)
       | Some "controller_may_pay_hybrid_to_resolve" ->
         let%bind () = check_payment_keys "optional_payment" pobj [ "kind"; "c1"; "c2" ] in
         (match
            ( Option.bind (json_string_opt pobj "c1") ~f:parse_proto_color_opt
            , Option.bind (json_string_opt pobj "c2") ~f:parse_proto_color_opt )
          with
          | Some c1, Some c2 when not (P_card.Color.equal c1 c2) ->
            Ok (Some (Dsl.Trigger_payment.Controller_may_pay_hybrid_to_resolve (c1, c2)))
          | _ -> Error "controller_may_pay_hybrid_to_resolve requires two distinct colors")
       | Some other -> Error (sprintf "Unknown optional_payment kind %S" other)
       | None -> Error "optional_payment missing 'kind'")
    | Some _ -> Error "optional_payment must be an object or null"
  in
  { Dsl.Trigger_def.event
  ; label
  ; target
  ; eff
  ; once_per_turn
  ; requires_untapped
  ; condition
  ; optional_payment
  }
;;

let parse_activated (obj : Yojson.Safe.t) : (Dsl.Activated_ability_def.t, string) Result.t
  =
  let open Result.Let_syntax in
  let label = json_string_opt obj "label" |> Option.value ~default:"Activated ability" in
  let cost_json = Option.value (json_field obj "cost") ~default:(`Assoc []) in
  let%bind () =
    check_payment_keys
      "activation cost"
      cost_json
      [ "mana"; "tap_self"; "sacrifice_self"; "sacrifice_artifacts"
      ; "sacrifice_nonlands"; "sacrifice_creatures"; "pay_life"
      ; "pay_commander_colors_life"; "discard_card"; "exile_gy_cards"
      ; "remove_counters"; "sacrifice_token_named"
      ]
  in
  let%bind mana =
    match json_field cost_json "mana" with
    | None -> Ok Cr_types.Cr_mana_cost.zero
    | Some (`String s) -> parse_cr_mana_cost_str s
    | Some _ -> Error "activation mana must be a string"
  in
  let%bind remove_counters =
    match json_field cost_json "remove_counters" with
    | None | Some `Null -> Ok None
    | Some rc ->
      let%bind () = check_payment_keys "remove_counters" rc [ "counter"; "count" ] in
      let%bind kind =
        match json_field rc "counter" with
        | None -> Ok Cr_types.Counter_kind.Plus_one
        | Some (`String s) when not (String.is_empty (String.strip s)) ->
          Ok (parse_counter_kind s)
        | Some _ -> Error "remove_counters.counter must be a nonempty string"
      in
      let%map n = payment_int rc "count" ~default:1 in
      Some (kind, n)
  in
  let%bind sacrifice_token_named =
    match json_field cost_json "sacrifice_token_named" with
    | None | Some `Null -> Ok None
    | Some (`String s) when not (String.is_empty (String.strip s)) ->
      Ok (Some (String.strip s))
    | Some _ -> Error "sacrifice_token_named must be a nonempty string"
  in
  let%bind tap_self = payment_bool cost_json "tap_self" in
  let%bind sacrifice_self = payment_bool cost_json "sacrifice_self" in
  let%bind sacrifice_artifacts = payment_int cost_json "sacrifice_artifacts" ~default:0 in
  let%bind sacrifice_nonlands = payment_int cost_json "sacrifice_nonlands" ~default:0 in
  let%bind sacrifice_creatures = payment_int cost_json "sacrifice_creatures" ~default:0 in
  let%bind pay_life = payment_int cost_json "pay_life" ~default:0 in
  let%bind pay_commander_colors_life = payment_bool cost_json "pay_commander_colors_life" in
  let%bind discard_card = payment_bool cost_json "discard_card" in
  let%bind exile_gy_cards = payment_int cost_json "exile_gy_cards" ~default:0 in
  let cost : Dsl.Activation_cost.t =
    { mana
    ; tap_self
    ; sacrifice_self
    ; sacrifice_artifacts
    ; sacrifice_nonlands
    ; sacrifice_creatures
    ; pay_life
    ; pay_commander_colors_life
    ; discard_card
    ; exile_gy_cards
    ; remove_counters
    ; sacrifice_token_named
    }
  in
  let timing : Dsl.Activated_ability_def.timing =
    match json_string_opt obj "timing" |> Option.map ~f:String.lowercase with
    | Some "sorcery_speed" | Some "sorcery" -> Sorcery_speed
    | Some "your_turn_only" -> Your_turn_only
    | _ -> Instant_speed
  in
  let once_per_turn = json_bool_opt obj "once_per_turn" |> Option.value ~default:false in
  let from_zone =
    json_string_opt obj "from_zone"
    |> Option.bind ~f:parse_zone_opt
    |> Option.value ~default:Cr_types.Zone.Battlefield
  in
  let%bind target = parse_target_spec_field obj "target" in
  let%map eff =
    match Option.first_some (json_field obj "effect") (json_field obj "eff") with
    | None -> Error "activated ability missing 'effect'"
    | Some ej -> parse_effect ej
  in
  { Dsl.Activated_ability_def.label; cost; timing; once_per_turn; from_zone; target; eff }
;;

let parse_static (obj : Yojson.Safe.t) : (Dsl.Static_def.t, string) Result.t =
  let open Result.Let_syntax in
  match obj with
  | `String s ->
    (match String.lowercase (String.strip s) with
     | "no_max_hand_size" -> Ok No_max_hand_size
     | "max_hand_size_twenty" -> Ok Max_hand_size_twenty
     | "attack_tax_per_enchantment" -> Ok Attack_tax_per_enchantment
     | "play_from_top_life" -> Ok Play_from_top_life
     | "play_from_top_when_attached" -> Ok Play_from_top_when_attached
     | "play_artifacts_colorless_from_top" -> Ok Play_artifacts_colorless_from_top
     | "unwinding_clock" -> Ok Unwinding_clock
     | "double_own_life_gain" -> Ok Double_own_life_gain
     | "opps_creatures_enter_tapped" -> Ok Opps_creatures_enter_tapped
     | "opps_artifacts_creatures_enter_tapped" -> Ok Opps_artifacts_creatures_enter_tapped
     | "skip_opp_extra_turns" -> Ok Skip_opp_extra_turns
     | "doesnt_untap_in_untap_step" -> Ok Doesnt_untap_in_untap_step
     | "blood_moon_nonbasics_mountains" -> Ok Blood_moon_nonbasics_mountains
     | "urborg_all_lands_swamps" -> Ok Urborg_all_lands_swamps
     | "humility_all_creatures_1_1" -> Ok Humility_all_creatures_1_1
     | "dress_down_remove_abilities" -> Ok Dress_down_remove_abilities
     | "rest_in_peace_exile_gy" -> Ok Rest_in_peace_exile_gy
     | other -> Error (sprintf "Unknown shorthand static %S" other))
  | `Assoc _ ->
    (match json_string_opt obj "kind" |> Option.map ~f:String.lowercase with
     | None -> Error "static missing 'kind'"
     | Some "attack_tax_fixed" ->
       let%map amount = payment_int obj "amount" ~default:2 in
       Dsl.Static_def.Attack_tax_fixed amount
     | Some "attack_tax_per_enchantment" -> Ok Attack_tax_per_enchantment
     | Some "no_max_hand_size" -> Ok No_max_hand_size
     | Some "max_hand_size_twenty" -> Ok Max_hand_size_twenty
     | Some "play_from_top_life" -> Ok Play_from_top_life
     | Some "play_from_top_when_attached" -> Ok Play_from_top_when_attached
     | Some "play_artifacts_colorless_from_top" -> Ok Play_artifacts_colorless_from_top
     | Some "cost_reduction_instants_sorceries" ->
       let%map amount = payment_int obj "amount" ~default:1 in
       Dsl.Static_def.Cost_reduction_instants_sorceries amount
     | Some "cost_reduction_white" ->
       let%map amount = payment_int obj "amount" ~default:1 in
       Dsl.Static_def.Cost_reduction_white amount
     | Some "cost_reduction" ->
       let card_types =
         parse_string_list obj "card_types"
         |> List.filter_map ~f:parse_proto_card_type_opt
       in
       let colors =
         parse_string_list obj "colors" |> List.filter_map ~f:parse_proto_color_opt
       in
       let%map amount = payment_int obj "amount" ~default:1 in
       Dsl.Static_def.Cost_reduction { card_types; colors; amount }
     | Some "additional_land_drops" ->
       Ok (Additional_land_drops (json_int_opt obj "amount" |> Option.value ~default:1))
     | Some "enters_with_counters" ->
       let ck =
         json_string_opt obj "counter"
         |> Option.value ~default:"plus_one"
         |> parse_counter_kind
       in
       let cnt =
         Option.first_some (json_int_opt obj "count") (json_int_opt obj "amount")
         |> Option.value ~default:1
       in
       Ok (Enters_with_counters (ck, cnt))
     | Some "lord_buff" ->
       let power = json_int_opt obj "power" |> Option.value ~default:0 in
       let toughness = json_int_opt obj "toughness" |> Option.value ~default:0 in
       let keywords =
         parse_string_list obj "keywords" |> List.filter_map ~f:parse_keyword_token
       in
       let other_only = json_bool_opt obj "other_only" |> Option.value ~default:false in
       let opp_only = json_bool_opt obj "opp_only" |> Option.value ~default:false in
       let subtype =
         Option.map (json_string_opt obj "subtype") ~f:(fun s ->
           Cr_types.Subtype.Creature_type s)
       in
       Ok (Lord_buff { power; toughness; keywords; other_only; subtype; opp_only })
     | Some "attached_modify_pt" ->
       let power = json_int_opt obj "power" |> Option.value ~default:0 in
       let toughness = json_int_opt obj "toughness" |> Option.value ~default:0 in
       Ok (Attached_modify_pt (power, toughness))
     | Some "equipment_grant_keywords" ->
       let kws =
         parse_string_list obj "keywords" |> List.filter_map ~f:parse_keyword_token
       in
       Ok (Equipment_grant_keywords kws)
     | Some "double_own_life_gain" -> Ok Double_own_life_gain
     | Some "opps_creatures_enter_tapped" -> Ok Opps_creatures_enter_tapped
     | Some "opps_artifacts_creatures_enter_tapped" ->
       Ok Opps_artifacts_creatures_enter_tapped
     | Some "skip_opp_extra_turns" -> Ok Skip_opp_extra_turns
     | Some "doesnt_untap_in_untap_step" -> Ok Doesnt_untap_in_untap_step
     | Some "unwinding_clock" -> Ok Unwinding_clock
     | Some "grant_affinity_to_creatures" -> Ok Grant_affinity_to_creatures
     | Some "grant_improvise_to_nonartifacts" -> Ok Grant_improvise_to_nonartifacts
     | Some "grant_flash_to_artifacts_colorless" -> Ok Grant_flash_to_artifacts_colorless
     | Some "blood_moon_nonbasics_mountains" -> Ok Blood_moon_nonbasics_mountains
     | Some "urborg_all_lands_swamps" -> Ok Urborg_all_lands_swamps
     | Some "humility_all_creatures_1_1" -> Ok Humility_all_creatures_1_1
     | Some "dress_down_remove_abilities" -> Ok Dress_down_remove_abilities
     | Some "rest_in_peace_exile_gy" -> Ok Rest_in_peace_exile_gy
     | Some other -> Error (sprintf "Unknown static kind %S" other))
  | _ -> Error "Static must be a JSON object or string"
;;

let lower_cr_dsl_json ~(card : Card_ref.t) (json : Yojson.Safe.t)
  : (Dsl.Card_def.t * string list, string) Result.t
  =
  let open Result.Let_syntax in
  let%bind () = check_unique_fields json in
  (* Live proposals are not stored definitions. Never silently lower a cached
     envelope as an empty, full-coverage proposal. *)
  let%bind () =
    match json_field json "schema_version", json_field json "definition" with
    | None, None -> Ok ()
    | _ -> Error "Expected fresh compiler IR, received a card overlay. Recompile the card."
  in
  let base_coverage : Dsl.Coverage_tier.t =
    match json_string_opt json "coverage" |> Option.map ~f:String.lowercase with
    | Some "partial" ->
      let note =
        json_string_opt json "omissions"
        |> Option.value ~default:"simplified or omitted card text"
      in
      Partial note
    | _ ->
      (match json_string_opt json "omissions" with
       | Some note -> Partial note
       | None -> Full)
  in
  let coverage : Dsl.Coverage_tier.t =
    match multi_face_omission_reason card with
    | None -> base_coverage
    | Some reason ->
      (match base_coverage with
       | Full | Fallback -> Partial reason
       | Partial note ->
         if String.is_substring
              (String.lowercase note)
              ~substring:(String.lowercase reason)
         then Partial note
         else Partial (sprintf "%s; %s" note reason))
  in
  let printed_kws = extract_printed_keywords card in
  let llm_kws =
    parse_string_list json "extra_keywords" |> List.filter_map ~f:parse_keyword_token
  in
  let extra_keywords =
    List.dedup_and_sort (printed_kws @ llm_kws) ~compare:Cr_types.Cr_keyword.compare
  in
  let subtypes = extract_cr_subtypes card in
  let is_planeswalker =
    let tl = parse_front_type_line card in
    List.mem
      tl.card_types
      Core_meta.Card_type.Planeswalker
      ~equal:Core_meta.Card_type.equal
  in
  let%bind land_etb = parse_land_etb json in
  let%bind mana_abilities =
    match json_list_opt json "mana_abilities" with
    | None -> Ok []
    | Some items -> List.map items ~f:parse_mana_ability |> Result.all
  in
  let%bind spell_target = parse_target_spec_field json "spell_target" in
  let%bind spell_effect =
    match json_field json "spell_effect" with
    | None | Some `Null -> Ok Dsl.Effect.Nop
    | Some ej -> parse_effect ej
  in
  let%bind aura_target =
    match json_field json "aura_target" with
    | None | Some `Null -> Ok None
    | Some (`String s) ->
      let%map spec = parse_target_spec_str s in
      Some spec
    | Some _ -> Error "aura_target must be a string or null"
  in
  let optional_mana_cost key =
    match json_field json key with
    | None | Some `Null -> Ok None
    | Some (`String s) when not (String.is_empty (String.strip s)) ->
      let%map c = parse_cr_mana_cost_str s in
      Some c
    | Some _ -> Error (key ^ " must be a mana cost or null")
  in
  let%bind flashback = optional_mana_cost "flashback" in
  let%bind cycling = optional_mana_cost "cycling" in
  let%bind overload =
    match json_field json "overload" with
    | None | Some `Null -> Ok None
    | Some ov_json ->
      let%bind cost =
        match json_string_opt ov_json "cost" with
        | None -> Error "overload missing 'cost'"
        | Some s -> parse_cr_mana_cost_str s
      in
      let%map eff =
        match json_field ov_json "effect" with
        | None -> Error "overload missing 'effect'"
        | Some ej -> parse_effect ej
      in
      Some (cost, eff)
  in
  let%bind channel =
    match json_field json "channel" with
    | None | Some `Null -> Ok None
    | Some ch_json ->
      let%bind cost =
        match json_string_opt ch_json "cost" with
        | None -> Error "channel missing 'cost'"
        | Some s -> parse_cr_mana_cost_str s
      in
      let%bind target = parse_target_spec_field ch_json "target" in
      let%map eff =
        match json_field ch_json "effect" with
        | None -> Error "channel missing 'effect'"
        | Some ej -> parse_effect ej
      in
      Some (cost, target, eff)
  in
  let%bind triggers =
    match json_list_opt json "triggers" with
    | None -> Ok []
    | Some items -> List.map items ~f:parse_trigger |> Result.all
  in
  let%bind activated =
    match json_list_opt json "activated" with
    | None -> Ok []
    | Some items -> List.map items ~f:parse_activated |> Result.all
  in
  let%bind statics =
    match json_list_opt json "statics" with
    | None -> Ok []
    | Some items -> List.map items ~f:parse_static |> Result.all
  in
  let%bind free_if_commander = payment_bool json "free_if_commander" in
  let%bind additional_life_or_discard = optional_payment_int json "additional_life_or_discard" in
  let%bind additional_pay_x_life = payment_bool json "additional_pay_x_life" in
  let mdfc_land = extract_mdfc_land_side card in
  let def : Dsl.Card_def.t =
    { name = String.strip card.name
    ; coverage
    ; is_planeswalker
    ; mana_cost_override = None
    ; extra_keywords
    ; subtypes
    ; land_etb
    ; mana_abilities
    ; spell_target
    ; spell_effect
    ; overload
    ; flashback
    ; cycling
    ; channel
    ; free_if_commander
    ; additional_life_or_discard
    ; additional_pay_x_life
    ; aura_target
    ; mdfc_land
    ; triggers
    ; activated
    ; statics
    }
  in
  let oracle = Rules_deck.card_ref_to_enriched_oracle card in
  match Cr_engine.validate_card_def ~oracle def with
  | Ok (validated_def, warnings) -> Ok (validated_def, warnings)
  | Error errs -> Error (String.concat ~sep:"; " errs)
;;

(* -------------------------------------------------------------------------- *)
(* Human-readable Card_def summary *)
(* -------------------------------------------------------------------------- *)

let color_sym : P_card.Color.t -> string = function
  | W -> "{W}"
  | U -> "{U}"
  | B -> "{B}"
  | R -> "{R}"
  | G -> "{G}"
;;

let summarize_mana_ability : Dsl.Mana_ability_spec.t -> string = function
  | Simple_colors cols -> String.concat ~sep:"/" (List.map cols ~f:color_sym)
  | Colorless { amount; self_damage } ->
    let cs = String.concat (List.init amount ~f:(fun _ -> "{C}")) in
    if self_damage > 0 then sprintf "%s (-%d life)" cs self_damage else cs
  | Pain cols -> sprintf "%s (pain)" (String.concat ~sep:"/" (List.map cols ~f:color_sym))
  | Horizon cols ->
    sprintf "%s (horizon)" (String.concat ~sep:"/" (List.map cols ~f:color_sym))
  | Fixed_pair (a, b) -> sprintf "%s%s" (color_sym a) (color_sym b)
  | Signet (a, b) -> sprintf "%s%s (signet)" (color_sym a) (color_sym b)
  | Filter (a, b) -> sprintf "%s/%s (filter)" (color_sym a) (color_sym b)
  | Command_tower -> "Commander color"
  | Exotic_orchard -> "Opponent land color"
  | Any_color -> "Any color"
  | Forbidden_orchard -> "Any color (+1/1 Spirit)"
  | Verge { always; conditional; _ } ->
    sprintf "%s / %s (verge)" (color_sym always) (color_sym conditional)
  | Tainted { colors; _ } ->
    sprintf "%s (tainted)" (String.concat ~sep:"/" (List.map colors ~f:color_sym))
  | River_of_tears -> "{U}/{B}"
  | Spire_of_industry -> "{C} / Any color"
  | Treasure_sac -> "Sac: Any color"
  | Vivi_power_mana -> "Dynamic mana"
  | Colored_amount { colors; amount; any_color; _ } ->
    if any_color
    then sprintf "%dx Any color" amount
    else sprintf "%dx %s" amount (String.concat ~sep:"/" (List.map colors ~f:color_sym))
;;

let rec summarize_effect : Dsl.Effect.t -> string = function
  | Nop -> ""
  | Sequence effs ->
    List.filter_map effs ~f:(fun e ->
      let s = summarize_effect e in
      if String.is_empty s then None else Some s)
    |> String.concat ~sep:"; "
  | Draw n -> sprintf "Draw %d" n
  | Additional_land_drops_this_turn n ->
    sprintf "+%d land play%s this turn" n (if n = 1 then "" else "s")
  | Each_player_draws n -> sprintf "Each player draws %d" n
  | Target_player_draws n -> sprintf "Target player draws %d" n
  | Draw_x -> "Draw X"
  | Each_player_draws_x -> "Each player draws X"
  | Gain_life n -> sprintf "Gain %d life" n
  | Lose_life n -> sprintf "Lose %d life" n
  | Target_player_loses_life n | Target_opp_loses_life n ->
    sprintf "Target loses %d life" n
  | Each_opp_loses_life n -> sprintf "Each opponent loses %d life" n
  | Each_player_takes_damage n -> sprintf "Each player takes %d damage" n
  | Drain_each_opponent n -> sprintf "Drain each opponent %d" n
  | Drain_affected_player n -> sprintf "Drain %d" n
  | Deal_damage_to_target n -> sprintf "Deal %d damage" n
  | Deal_damage_x_to_target -> "Deal X damage"
  | Deal_damage_each_opponent n -> sprintf "Deal %d to each opponent" n
  | Deal_damage_each_opp_and_creatures n -> sprintf "Deal %d to opponents & creatures" n
  | Deal_damage_each_opp_creatures_and_planeswalkers n ->
    sprintf "Deal %d to opponents, their creatures and planeswalkers" n
  | Deal_damage_each_opp_creature n -> sprintf "Deal %d to opp creatures" n
  | Destroy_target _ -> "Destroy target"
  | Exile_target -> "Exile target"
  | Exile_target_and_gain_power_life -> "Exile target (+power life)"
  | Exile_target_and_fetch_basic -> "Exile target (+basic land)"
  | Destroy_target_and_give_token tok -> sprintf "Destroy target (+%s token)" tok.name
  | Exile_target_and_give_token tok -> sprintf "Exile target (+%s token)" tok.name
  | Bounce_target -> "Bounce target"
  | Tuck_target_to_library -> "Tuck target"
  | Flicker_target -> "Flicker target"
  | Board_wipe_creatures { exile; _ } ->
    if exile then "Exile all creatures" else "Destroy all creatures"
  | Board_exile_by_type ct ->
    sprintf
      "Exile all %ss"
      (Sexp.to_string (P_card.Card_type.sexp_of_t ct) |> String.lowercase)
  | Board_bounce_nonland { opp_only; _ } ->
    if opp_only then "Bounce opponents' nonlands" else "Bounce all nonlands"
  | Board_wipe_by_types { exile; _ } ->
    if exile then "Exile matching permanents" else "Destroy matching permanents"
  | Counter_target_spell { unless_pay = Some n; _ } -> sprintf "Counter unless pay {%d}" n
  | Counter_target_spell _ -> "Counter target spell"
  | Create_tokens { token; count; _ } -> sprintf "Create %d %s" count token.name
  | Create_x_tokens tok -> sprintf "Create X %s" tok.name
  | Scry n -> sprintf "Scry %d" n
  | Surveil n -> sprintf "Surveil %d" n
  | Mill_self n -> sprintf "Mill %d" n
  | Mill_target_player n -> sprintf "Target mills %d" n
  | Each_opp_mills_hand_size -> "Opponents mill hand size"
  | Discard_self n -> sprintf "Discard %d" n
  | Each_opp_discards n -> sprintf "Opponents discard %d" n
  | Target_player_discards n -> sprintf "Target discards %d" n
  | Loot { draw; discard } -> sprintf "Draw %d, discard %d" draw discard
  | Wheel { draw; _ } -> sprintf "Wheel (draw %d)" draw
  | Untap_lands n -> sprintf "Untap %d lands" n
  | Untap_self -> "Untap self"
  | Untap_all_own_nonlands -> "Untap own nonlands"
  | Add_mana (_, n) -> sprintf "Add %d mana" n
  | Add_counters_self (_, n) -> sprintf "+%d counters on self" n
  | Add_counters_target (_, n) -> sprintf "+%d counters on target" n
  | Pump_target_eot (p, t) -> sprintf "Target +%d/+%d EOT" p t
  | Pump_all_own_creatures { power; toughness; _ } ->
    sprintf "Own creatures +%d/+%d" power toughness
  | Search_library { basic_only; to_zone; tapped; count; _ } ->
    let what = if basic_only then "basic" else "card" in
    let dest = Cr_types.Zone.to_string to_zone in
    sprintf "Search %d %s -> %s%s" count what dest (if tapped then " tapped" else "")
  | Search_land_to_battlefield { basic_only; tapped; _ } ->
    sprintf
      "Ramp %s -> BF%s"
      (if basic_only then "basic" else "land")
      (if tapped then " tapped" else "")
  | Search_basic_to_hand (_, n) -> sprintf "Search %d basic -> Hand" n
  | Return_gy_card_to_hand _ -> "Return GY card -> Hand"
  | Reanimate_gy_card { lose_mv_life; _ } ->
    if lose_mv_life then "Reanimate (lose MV life)" else "Reanimate from GY"
  | Exile_target_gy | Exile_each_opp_gy | Exile_target_gy_card -> "Exile graveyard"
  | Impulse_exile { count; _ } -> sprintf "Impulse exile %d" count
  | Each_opp_sacrifices_creature _ -> "Each opponent sacrifices creature"
  | Modal { modes; _ } -> sprintf "Modal (%d modes)" (List.length modes)
  | _ -> "Special effect"
;;

let summarize_trigger_event : Dsl.Trigger_event.t -> string = function
  | On_etb_self -> "ETB"
  | On_etb_own_land -> "Landfall"
  | On_etb_own_creature -> "Own creature ETB"
  | On_etb_other_creature -> "Creature ETB"
  | On_dies_self -> "Dies"
  | On_dies_any_creature -> "Any creature dies"
  | On_dies_own_creature -> "Own creature dies"
  | On_opp_casts_spell -> "Opp casts spell"
  | On_you_cast_any_spell -> "You cast spell"
  | On_you_cast_instant_or_sorcery -> "Cast instant/sorcery"
  | On_self_attacks -> "Attacks"
  | On_self_combat_damage_to_player -> "Combat damage"
  | On_your_upkeep -> "Your upkeep"
  | On_your_end_step -> "Your end step"
  | On_each_end_step -> "Each end step"
  | ev -> Sexp.to_string (Dsl.Trigger_event.sexp_of_t ev)
;;

let summarize_static : Dsl.Static_def.t -> string = function
  | Additional_land_drops n -> sprintf "+%d land drop" n
  | No_max_hand_size -> "No max hand size"
  | Attack_tax_fixed n -> sprintf "Attack tax {%d}" n
  | Attack_tax_per_enchantment -> "Attack tax/enchantment"
  | Cost_reduction { amount; _ }
  | Cost_reduction_instants_sorceries amount
  | Cost_reduction_white amount -> sprintf "Cost -{%d}" amount
  | Lord_buff { power; toughness; _ } -> sprintf "Lord +%d/+%d" power toughness
  | Attached_modify_pt (p, t) -> sprintf "Attached +%d/+%d" p t
  | Equipment_grant_keywords _ -> "Equipment keywords"
  | Enters_with_counters (_, n) -> sprintf "Enters w/ %d counters" n
  | Opps_creatures_enter_tapped -> "Opp creatures enter tapped"
  | Rest_in_peace_exile_gy -> "Exile graveyards"
  | st -> Sexp.to_string (Dsl.Static_def.sexp_of_t st)
;;

let summarize_card_def (def : Dsl.Card_def.t) : string =
  let parts = Queue.create () in
  (match def.land_etb with
   | Always_untapped -> ()
   | Always_tapped -> Queue.enqueue parts "ETB: Tapped"
   | Shock_pay_2_life -> Queue.enqueue parts "ETB: Shock (pay 2)"
   | Bolt_pay_3_life -> Queue.enqueue parts "ETB: Bolt (pay 3)"
   | _ -> Queue.enqueue parts "ETB: Conditional");
  if not (List.is_empty def.mana_abilities)
  then
    Queue.enqueue
      parts
      (sprintf
         "Mana: %s"
         (List.map def.mana_abilities ~f:summarize_mana_ability |> String.concat ~sep:", "));
  let eff_str = summarize_effect def.spell_effect in
  if not (String.is_empty eff_str) then Queue.enqueue parts (sprintf "Effect: %s" eff_str);
  List.iter def.statics ~f:(fun st ->
    Queue.enqueue parts (sprintf "Static: %s" (summarize_static st)));
  List.iter def.triggers ~f:(fun tr ->
    let e_s = summarize_effect tr.eff in
    Queue.enqueue
      parts
      (sprintf "Trigger: %s -> %s" (summarize_trigger_event tr.event) e_s));
  List.iter def.activated ~f:(fun ab ->
    let e_s = summarize_effect ab.eff in
    Queue.enqueue
      parts
      (sprintf "Activated: %s" (if String.is_empty e_s then ab.label else e_s)));
  if Queue.is_empty parts && not (List.is_empty def.extra_keywords)
  then
    Queue.enqueue
      parts
      (sprintf
         "Keywords: %s"
         (List.map def.extra_keywords ~f:(fun k ->
            Sexp.to_string (Cr_types.Cr_keyword.sexp_of_t k))
          |> String.concat ~sep:", "));
  if Queue.is_empty parts
  then "Vanilla permanent"
  else String.concat ~sep:" · " (Queue.to_list parts)
;;

(* -------------------------------------------------------------------------- *)
(* Constant Sparky system prompts (maximize Flare KV prefix caching) *)
(* -------------------------------------------------------------------------- *)

let catalog_only_system_prompt =
  {|You classify Magic: The Gathering Commander cards for a fast OCaml goldfish simulator.
Return ONLY a JSON object: {"catalog_abilities": [...]}.
Allowed items:
- {"kind":"mana_producer","produces":"W"|"U"|"B"|"R"|"G"|"C"|"Any"|"G/U","amount":1}
- {"kind":"ramp","lands_fetched":1,"tapped":true,"basic_only":true,"to_hand":0} (nonlands only)
- {"kind":"card_draw","amount":1}
- {"kind":"tutor","target":"any"|"land"|"creature"|"artifact"|"instant_or_sorcery"|"mana_rock","to_hand":true}
- {"kind":"interaction","interaction_kind":"counterspell"|"removal"|"board_wipe"|"protection"}
- {"kind":"extra_land_drop","amount":1}
- {"kind":"landfall_draw","amount":1}
- {"kind":"enters_tapped"}
- {"kind":"haste"}
No markdown fences, no commentary. Return {"catalog_abilities":[]} if none apply.|}
;;

let combined_cr_dsl_system_prompt =
  {|You compile Magic: The Gathering Commander cards into Quadrille's OCaml CR DSL JSON IR and goldfish catalog abilities.
Return ONLY one valid JSON object with no markdown fences and no commentary.

Top-level keys:
- "coverage": "full" | "partial" (MUST be "partial" if any card mechanic is omitted or simplified)
- "omissions": null | "<brief explanation of any omitted/simplified mechanic>"
- "extra_keywords": ["flying"|"first_strike"|"double_strike"|"deathtouch"|"trample"|"lifelink"|"vigilance"|"haste"|"reach"|"flash"|"indestructible"|"hexproof"|"menace"|"defender"|"ward_1"|"ward_2"|...]
- "land_etb": "always_untapped"|"always_tapped"|"shock_pay_2_life"|"bolt_pay_3_life"|"untapped_if_two_or_more_opponents"|"untapped_if_two_or_more_other_lands"|"untapped_if_two_or_fewer_other_lands"|{"kind":"untapped_if_controls_basic_type","types":["Plains","Island"]}
- "mana_abilities": [{"kind":"simple_colors","colors":["G"]}|{"kind":"colorless","amount":2,"self_damage":0}|{"kind":"any_color"}|{"kind":"pain","colors":["W","U"]}|{"kind":"command_tower"}|{"kind":"colored_amount","colors":["B"],"amount":3,"any_color":false,"life_cost":0,"sacrifice_self":false}]
- "spell_target": "no_target"|"any_target"|"target_creature"|"target_opponent_creature"|"target_permanent"|"target_nonland_permanent"|"target_opponent_nonland_permanent"|"target_artifact"|"target_enchantment"|"target_artifact_or_enchantment"|"target_spell"|"target_noncreature_spell"|"target_own_gy_creature"|"target_gy_card"|"any_player"|"opponent_player"
- "spell_effect": null | {"kind": ...}
- "aura_target": null | target_spec
- "flashback": null | "{3}{R}", "cycling": null | "{2}", "overload": null | {"cost":"{6}{U}","effect":{...}}
- "triggers": [{"event":"on_etb_self"|"on_etb_own_land"|"on_etb_own_creature"|"on_dies_self"|"on_dies_any_creature"|"on_dies_own_creature"|"on_opp_casts_spell"|"on_you_cast_any_spell"|"on_you_cast_instant_or_sorcery"|"on_self_attacks"|"on_self_combat_damage_to_player"|"on_your_upkeep"|"on_your_end_step"|"on_each_end_step","label":"...","target":"no_target","effect":{...},"once_per_turn":false}]
- "activated": [{"label":"...","cost":{"mana":"{0}","tap_self":false,"sacrifice_self":false,"sacrifice_creatures":0,"sacrifice_artifacts":0,"pay_life":0,"discard_card":false},"timing":"instant_speed"|"sorcery_speed","once_per_turn":false,"target":"no_target","effect":{...}}]
- "statics": [{"kind":"additional_land_drops","amount":1}|{"kind":"no_max_hand_size"}|{"kind":"attack_tax_fixed","amount":2}|{"kind":"cost_reduction","card_types":["Instant","Sorcery"],"colors":[],"amount":1}|{"kind":"lord_buff","power":1,"toughness":1,"keywords":[],"other_only":true,"subtype":"Elf","opp_only":false}|{"kind":"attached_modify_pt","power":2,"toughness":2}|{"kind":"equipment_grant_keywords","keywords":["haste"]}|{"kind":"enters_with_counters","counter":"plus_one","count":2}]
- "catalog_abilities": [{"kind":"mana_producer"|"ramp"|"card_draw"|"tutor"|"interaction"|"extra_land_drop"|"landfall_draw"|"enters_tapped"|"haste",...}]

Effect kinds: "nop", "sequence" ({"effects":[...]}), "draw", "additional_land_drops_this_turn", "each_player_draws", "gain_life", "lose_life", "each_opp_loses_life", "drain_each_opponent", "deal_damage_to_target", "deal_damage_x_to_target", "deal_damage_each_opponent", "destroy_target", "exile_target", "destroy_target_and_give_token", "exile_target_and_give_token", "bounce_target", "tuck_target_to_library", "flicker_target", "board_wipe_creatures", "board_wipe_by_types", "board_bounce_nonland", "counter_target_spell", "create_tokens", "scry", "surveil", "mill_self", "discard_self", "each_opp_discards", "loot", "wheel", "untap_lands", "untap_self", "add_mana", "add_counters_self", "add_counters_target", "pump_target_eot", "pump_all_own_creatures", "grant_keywords_own_creatures_eot", "search_library", "search_land_to_battlefield", "return_gy_card_to_hand", "reanimate_gy_card", "exile_target_gy", "impulse_exile", "each_opp_sacrifices_creature", "modal".

Key patterns (follow strictly):
1. Cultivate-style split ramp -> {"kind":"sequence","effects":[{"kind":"search_library","card_types":["Land"],"basic_only":true,"to_zone":"Battlefield","tapped":true,"count":1},{"kind":"search_library","card_types":["Land"],"basic_only":true,"to_zone":"Hand","tapped":false,"count":1}]}
2. Beast Within / Generous Gift -> "spell_target":"target_permanent", "spell_effect":{"kind":"destroy_target_and_give_token","token":{"name":"Beast","types":["Creature"],"subtypes":["Beast"],"colors":["G"],"power":3,"toughness":3,"keywords":[],"tapped":false}}
3. Mana dorks and mana rocks (e.g. Llanowar Elves, Sol Ring, Arcane Signet) -> put mana production in "mana_abilities" (NOT "activated")!
4. Landfall triggers (e.g. Aesi, Tatyova) -> use trigger "event":"on_etb_own_land".
5. Permanents (Creature/Artifact/Enchantment/Land/Planeswalker) MUST NOT set spell_effect, spell_target, flashback, or overload; put ETB/triggered effects in triggers, activated abilities in activated, and static abilities in statics.
6. "You may play an additional land this turn" -> {"kind":"additional_land_drops_this_turn","amount":1}. For Explore, follow with {"kind":"draw","amount":1} in a sequence. Reserve the static "additional_land_drops" for recurring permissions on permanents.
7. Rampant Growth -> {"kind":"search_land_to_battlefield","basic_only":true,"tapped":true}. Library searches let the controller choose the cards.|}
;;

(* -------------------------------------------------------------------------- *)
(* Sparky HTTP invocation with 45s timeout and 15s circuit breaker *)
(* -------------------------------------------------------------------------- *)

let format_user_prompt ~(card : Card_ref.t) ~(rulings : string list) : string =
  let buf = Buffer.create 512 in
  bprintf buf "Name: %s\n" card.name;
  bprintf buf "Mana Cost: %s\n" card.mana_cost;
  bprintf buf "Type: %s\n" card.type_line;
  (match card.power, card.toughness with
   | Some p, Some tg -> bprintf buf "P/T: %s/%s\n" p tg
   | _ -> ());
  bprintf buf "Oracle Text:\n%s\n" (front_oracle_text card);
  (match card.faces with
   | _ :: rest when not (List.is_empty rest) ->
     List.iter rest ~f:(fun (face : Card_face.t) ->
       Buffer.add_string buf "\nBack / Secondary Face:\n";
       bprintf buf "Name: %s\n" face.name;
       if not (String.is_empty (String.strip face.mana_cost))
       then bprintf buf "Mana Cost: %s\n" face.mana_cost;
       bprintf buf "Type: %s\n" face.type_line;
       (match face.power, face.toughness with
        | Some p, Some tg -> bprintf buf "P/T: %s/%s\n" p tg
        | _ -> ());
       bprintf buf "Oracle Text:\n%s\n" face.oracle_text)
   | _ -> ());
  if not (List.is_empty rulings)
  then (
    Buffer.add_string buf "\nRecent Rulings:\n";
    List.iter rulings ~f:(fun r -> bprintf buf "- %s\n" r));
  Buffer.contents buf
;;

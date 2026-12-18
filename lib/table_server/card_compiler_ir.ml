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
let check_fields label obj allowed =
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

let parse_cr_mana_cost_str = Rules_deck.parse_cr_mana_cost_str

(* JSON mirrors the typed selector algebra. A filter can only narrow a domain. An omitted
   filter means Any. Unknown keys must never broaden a selection by being silently
   dropped. *)
module Selector = struct
  open Cr_types
  open Result.Let_syntax

  let required obj key parse =
    match json_field obj key with
    | Some value -> parse value
    | None -> Error (sprintf "Missing selector field %S" key)
  ;;

  let optional obj key parse =
    match json_field obj key with
    | Some value -> Result.map (parse value) ~f:Option.some
    | None -> Ok None
  ;;

  let default obj key parse fallback =
    let%map value = optional obj key parse in
    Option.value value ~default:fallback
  ;;

  let text = function
    | `String s when not (String.is_empty (String.strip s)) -> Ok (String.strip s)
    | _ -> Error "Expected a nonempty string in selector"
  ;;

  let symbol json = Result.map (text json) ~f:String.lowercase

  let int = function
    | `Int n -> Ok n
    | _ -> Error "Expected an integer in selector"
  ;;

  let enum kind parse json =
    let%bind s = text json in
    Result.of_option (parse s) ~error:(sprintf "Unknown %s %S" kind s)
  ;;

  let player json : (Player_rel.t, string) Result.t =
    let open Player_rel in
    match%bind symbol json with
    | "any" -> Ok Any
    | "you" -> Ok You
    | "opponent" -> Ok Opponent
    | "owner" -> Ok Owner
    | "affected_player" -> Ok Affected_player
    | "active_player" -> Ok Active_player
    | "dealt_damage_this_turn" -> Ok Dealt_damage_this_turn
    | s -> Error (sprintf "Unknown player relation %S" s)
  ;;

  let subtype s : Subtype.t =
    match String.lowercase s with
    | "treasure" -> Treasure
    | "equipment" -> Equipment
    | "aura" -> Aura
    | "vehicle" -> Vehicle
    | "food" -> Food
    | "clue" -> Clue
    | "saga" -> Saga
    | _ ->
      (match parse_basic_land_type_opt s with
       | Some blt -> Basic blt
       | None -> Creature_type s)
  ;;

  let cmp json : (Cmp.t, string) Result.t =
    let open Cmp in
    match%bind symbol json with
    | "eq" -> Ok Eq
    | "ne" -> Ok Ne
    | "lt" -> Ok Lt
    | "le" -> Ok Le
    | "gt" -> Ok Gt
    | "ge" -> Ok Ge
    | s -> Error (sprintf "Unknown comparison %S" s)
  ;;

  let rec filter_at depth (json : Yojson.Safe.t) : (Object_filter.t, string) Result.t =
    let open Object_filter in
    let next = filter_at (depth + 1) in
    let comparison obj =
      let%bind () = check_fields "comparison" obj [ "cmp"; "value" ] in
      let%bind op = required obj "cmp" cmp in
      let%map value = required obj "value" (quantity next) in
      op, value
    in
    if depth > 8
    then Error "Object filter exceeds maximum depth"
    else (
      match json with
      | `String "any" -> Ok Any
      | `String "self" -> Ok Self
      | `String "attached_to_source" -> Ok Attached_to_source
      | `String "paired_with_source" -> Ok Paired_with_source
      | `String "colorless" -> Ok Colorless
      | `String "monocolored" -> Ok Monocolored
      | `String "legendary" -> Ok Legendary
      | `String "basic" -> Ok Basic
      | `String "token" -> Ok Token
      | `String "historic" -> Ok Historic
      | `String "planeswalker" -> Ok Planeswalker
      | `String "permanent" -> Ok Permanent
      | `String "tapped" -> Ok Tapped
      | `String "attacking" -> Ok Attacking
      | `String "dealt_damage_this_turn" -> Ok Dealt_damage_this_turn
      | `Assoc [ ("in_zone", x) ] ->
        let%map z = enum "zone" parse_zone_opt x in
        In_zone z
      | `Assoc [ ("type", x) ] ->
        let%map t = enum "card type" parse_proto_card_type_opt x in
        Has_type t
      | `Assoc [ ("subtype", x) ] ->
        let%map s = text x in
        Has_subtype (subtype s)
      | `Assoc [ ("basic_land_type", x) ] ->
        let%map t = enum "land type" parse_basic_land_type_opt x in
        Has_basic_land_type t
      | `Assoc [ ("color", x) ] ->
        let%map c = enum "color" parse_proto_color_opt x in
        Has_color c
      | `Assoc [ ("keyword", x) ] ->
        let%map k = enum "keyword" parse_keyword_token x in
        Has_keyword k
      | `Assoc [ ("controlled_by", x) ] ->
        let%map p = player x in
        Controlled_by p
      | `Assoc [ ("owned_by", x) ] ->
        let%map p = player x in
        Owned_by p
      | `Assoc [ ("power", x) ] ->
        let%map op, v = comparison x in
        Power (op, v)
      | `Assoc [ ("mana_value", x) ] ->
        let%map op, v = comparison x in
        Mana_value (op, v)
      | `Assoc [ ("not", x) ] ->
        let%map child = next x in
        Not child
      | `Assoc [ ((("and" | "or") as op), `List (_ :: _ as xs)) ]
        when List.length xs <= 20 ->
        let%map children = List.map xs ~f:next |> Result.all in
        if String.equal op "and" then And children else Or children
      | _ -> Error "Expected one object filter predicate or a nonempty and/or group")

  and quantity next json : (Quantity.t, string) Result.t =
    let open Quantity in
    match json with
    | `Int n -> Ok (Const n)
    | `String "x" -> Ok X
    | `String "trigger_amount" -> Ok Trigger_amount
    | `String "controller_life" -> Ok Controller_life
    | `String "controller_hand_size" -> Ok Controller_hand_size
    | `String "controller_graveyard_size" -> Ok Controller_graveyard_size
    | `String "opponent_noncombat_damage_this_turn" ->
      Ok Opponent_noncombat_damage_this_turn
    | `String "attacking_creature_count" -> Ok Attacking_creature_count
    | `Assoc [ ("count_objects", x) ] ->
      let%map child = next x in
      Count_objects child
    | `Assoc [ ("source_counters", x) ] ->
      let%map s = text x in
      Source_counters (parse_counter_kind s)
    | _ -> Error "Invalid comparison quantity"
  ;;

  let filter json = filter_at 0 json

  let target obj : (Target_spec.t, string) Result.t =
    let fields keys = check_fields "target" obj ("domain" :: keys) in
    let who () = default obj "player" player Player_rel.Any in
    let f key = default obj key filter Object_filter.Any in
    let objects make =
      let%bind () = fields [ "filter" ] in
      let%map pred = f "filter" in
      make pred
    in
    match%bind required obj "domain" symbol with
    | "player" ->
      let%bind () = fields [ "player" ] in
      let%map rel = who () in
      `Player rel
    | "creature" -> objects (fun x -> `Creature x)
    | "permanent" -> objects (fun x -> `Permanent x)
    | "damageable_permanent" -> objects (fun x -> `Damageable_permanent x)
    | "damageable" ->
      let%bind () = fields [ "player"; "filter" ] in
      let%bind rel = who () in
      let%map pred = f "filter" in
      `Damageable (rel, pred)
    | "spell" -> objects (fun x -> `Spell x)
    | "spell_or_permanent" ->
      let%bind () = fields [ "spell"; "permanent" ] in
      let%bind spell = f "spell" in
      let%map permanent = f "permanent" in
      `Spell_or_permanent (spell, permanent)
    | "gy_card" -> objects (fun x -> `Gy_card x)
    | "gy_permanent" -> objects (fun x -> `Gy_permanent x)
    | "own_gy_card" -> objects (fun x -> `Own_gy_card x)
    | "own_gy_permanent" -> objects (fun x -> `Own_gy_permanent x)
    | "single_target_stack_item" ->
      let%map () = fields [] in
      `Single_target_stack_item
    | s -> Error (sprintf "Unknown target domain %S" s)
  ;;

  let damage_target json : (Dsl.Trigger_event.damage_target, string) Result.t =
    let open Dsl.Trigger_event in
    match json with
    | `String "any" -> Ok Any_recipient
    | `Assoc [ ("player", value) ] ->
      let%map who = player value in
      Player who
    | `Assoc [ ("affected", value) ] ->
      let%map who = player value in
      Affected who
    | `Assoc [ ("creature", value) ] ->
      let%map f = filter value in
      Creature f
    | _ -> Error "Invalid damage recipient"
  ;;

  let step json : (Dsl.Trigger_event.step, string) Result.t =
    let open Dsl.Trigger_event in
    match%bind symbol json with
    | "upkeep" -> Ok Upkeep
    | "draw" -> Ok Draw
    | "first_main" -> Ok First_main
    | "postcombat_main" -> Ok Postcombat_main
    | "begin_combat" -> Ok Begin_combat
    | "end_step" -> Ok End_step
    | s -> Error (sprintf "Unknown step %S" s)
  ;;

  let event obj : (Dsl.Trigger_event.t, string) Result.t =
    let open Dsl.Trigger_event in
    let fields keys = check_fields "event" obj ("kind" :: keys) in
    let who () = required obj "player" player in
    let pred () = default obj "filter" filter Object_filter.Any in
    let occurrence make =
      let%bind () = fields [ "filter" ] in
      let%map f = pred () in
      make f
    in
    match%bind required obj "kind" symbol with
    | "enters_battlefield" ->
      let%bind () = fields [ "controller"; "filter"; "cast_only" ] in
      let%bind controller = default obj "controller" player Player_rel.Any in
      let%bind cast_only = payment_bool obj "cast_only" in
      let%map f = pred () in
      enters ~controller ~cast_only f
    | "leaves_battlefield" -> occurrence (fun f -> Leaves_battlefield f)
    | "dies" -> occurrence (fun f -> Dies f)
    | "counter_added" -> occurrence (fun f -> Counter_added f)
    | "untaps" -> occurrence (fun f -> Untaps f)
    | "lose_control" -> occurrence (fun f -> Lose_control f)
    | "tapped_for_mana" -> occurrence (fun f -> Tapped_for_mana f)
    | "cast_spell" ->
      let%bind () =
        fields [ "caster"; "filter"; "nth_this_turn"; "without_mana"; "include_copies" ]
      in
      let%bind caster = required obj "caster" player in
      let%bind nth_this_turn = optional obj "nth_this_turn" int in
      let%bind without_mana = payment_bool obj "without_mana" in
      let%bind include_copies = payment_bool obj "include_copies" in
      let%map f = pred () in
      cast ~caster ?nth_this_turn ~without_mana ~include_copies f
    | "draw_card" ->
      let%bind () = fields [ "player"; "nth_this_turn" ] in
      let%bind p = who () in
      let%map n = optional obj "nth_this_turn" int in
      Draw_card (p, n)
    | "life_change" ->
      let%bind () = fields [ "player"; "change" ] in
      let%bind p = who () in
      (match%bind required obj "change" symbol with
       | "gain" -> Ok (Life_change (p, `Gain))
       | "lose" -> Ok (Life_change (p, `Lose))
       | "pay" -> Ok (Life_change (p, `Pay))
       | _ -> Error "Expected gain, lose or pay")
    | "deals_damage" ->
      let%bind () = fields [ "source"; "target"; "damage_kind"; "exact_amount" ] in
      let%bind source = optional obj "source" filter in
      let%bind target = required obj "target" damage_target in
      let%bind exact_amount = optional obj "exact_amount" int in
      let%map kind =
        match%bind default obj "damage_kind" symbol "either" with
        | "combat" -> Ok Combat
        | "noncombat" -> Ok Noncombat
        | "either" -> Ok Either
        | _ -> Error "Expected combat, noncombat or either"
      in
      (match source, target with
       | None, Creature f -> damage_received ~kind ?exact_amount f
       | _ -> damage ~kind ?exact_amount (Option.value source ~default:Object_filter.Any) target)
    | "attacks" ->
      let%bind () =
        fields [ "attacker"; "player"; "minimum"; "first_time"; "defending" ]
      in
      let%bind attacker = optional obj "attacker" filter in
      let%bind player_rel = who () in
      let%bind minimum = default obj "minimum" int 1 in
      let%bind first_time = payment_bool obj "first_time" in
      let%map defending = optional obj "defending" player in
      attacks ?attacker ~player:player_rel ~minimum ~first_time ?defending ()
    | "step_begins" ->
      let%bind () = fields [ "step"; "player" ] in
      let%bind p = who () in
      let%map step = required obj "step" step in
      Step_begins (step, p)
    | "graveyard_move" ->
      let%bind () = fields [ "direction"; "player"; "filter" ] in
      let%bind p = who () in
      let%bind f = pred () in
      (match%bind required obj "direction" symbol with
       | "entering" -> Ok (Graveyard_move (`Entering, p, f))
       | "leaving" -> Ok (Graveyard_move (`Leaving, p, f))
       | _ -> Error "Expected entering or leaving")
    | "final_chapter" ->
      let%bind () = fields [ "player" ] in
      let%map p = who () in
      Final_chapter p
    | s -> Error (sprintf "Unknown trigger event kind %S" s)
  ;;
end

let parse_target_spec_field json key : (Cr_types.Target_spec.t, string) Result.t =
  match json_field json key with
  | None -> Ok `No_target
  | Some obj -> Selector.target obj
;;

let parse_token_spec (json : Yojson.Safe.t) : (Dsl.Token_spec.t, string) Result.t =
  match json with
  | `String preset ->
    (match String.lowercase (String.strip preset) with
     | "treasure" -> Ok Dsl.Token_spec.treasure
     | "food" -> Ok Dsl.Token_spec.food
     | "urza_construct" -> Ok Dsl.Token_spec.urza_construct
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
         ; abilities = []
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
      parse_string_list json "subtypes" |> List.map ~f:Selector.subtype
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
    let open Result.Let_syntax in
    let%map abilities =
      match json_field json "abilities" with
      | None -> Ok []
      | Some (`List abilities) ->
        List.map abilities ~f:(function
          | `String "treasure_mana" -> Ok Cr_types.Token_ability.Treasure_mana
          | `String "food_life" -> Ok Cr_types.Token_ability.Food_life
          | `String "artifact_count_bonus" -> Ok Cr_types.Token_ability.Artifact_count_bonus
          | _ -> Error "Unknown token ability")
        |> Result.all
      | Some _ -> Error "Token abilities must be a list"
    in
    { Dsl.Token_spec.name
      ; types
      ; subtypes
      ; colors
      ; power
      ; toughness
      ; keywords
      ; tapped
      ; abilities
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
  let fields keys = check_fields "mana ability" obj ("kind" :: keys) in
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

(* Narrow the closed target union at the consuming instruction. The same
   constructor is used for a spell, a mode, a trigger or a hand ability. *)
module Target = Cr_types.Target_spec

let rec parse_effect (json : Yojson.Safe.t) : (Dsl.Effect.t, string) Result.t =
  match json with
  | `Null -> Ok Dsl.Effect.Nop
  | `String kind -> parse_effect (`Assoc [ "kind", `String kind ])
  | `Assoc _ ->
    let open Result.Let_syntax in
    let open Dsl.Effect in
    let%bind target = parse_target_spec_field json "target" in
    let wrong_domain domain =
      Error (sprintf "Expected %s target, got %s" domain (Sexp.to_string (Target.sexp_of_t target)))
    in
    let player () = match target with #Target.player as p -> Ok p | _ -> wrong_domain "player" in
    let creature () = match target with #Target.creature as c -> Ok c | _ -> wrong_domain "creature" in
    let permanent () = match target with #Target.permanent as p -> Ok p | _ -> wrong_domain "permanent" in
    let damageable () = match target with #Target.damageable as d -> Ok d | _ -> wrong_domain "damageable" in
    let%bind amount =
      match json_field json "amount", json_field json "count" with
      | Some _, Some _ -> Error "Specify amount or count, not both"
      | Some _, None -> payment_int json "amount" ~default:1
      | None, Some _ -> payment_int json "count" ~default:1
      | None, None -> Ok 1
    in
    let lower () : (Dsl.Effect.t, string) Result.t =
     match json_string_opt json "kind" |> Option.map ~f:String.lowercase with
     | None -> Error "Effect object missing 'kind'"
     | Some "nop" -> Ok Nop
     | Some ("may" | "up_to_one_target" as kind) ->
       let%bind () = check_fields kind json [ "kind"; "effect" ] in
       (match json_field json "effect" with
        | None | Some `Null -> Error (kind ^ " requires an effect")
        | Some sub ->
          let%map body = parse_effect sub in
          if String.equal kind "may" then Dsl.Effect.May body else Up_to_one_target body)
     | Some "sequence" ->
       let%bind () = check_fields "sequence" json [ "kind"; "effects" ] in
       (match json_list_opt json "effects" with
        | None -> Error "sequence effect missing 'effects' list"
        | Some items ->
          let%map effs = List.map items ~f:parse_effect |> Result.all in
          Dsl.Effect.Sequence effs)
     | Some "draw" -> Ok (Draw amount)
     | Some "additional_land_drops_this_turn" ->
       Ok (Additional_land_drops_this_turn amount)
     | Some "each_player_draws" -> Ok (Each_player_draws amount)
     | Some "target_player_draws" ->
       let%map target = player () in
       Dsl.Effect.Target_player_draws (target, amount)
     | Some "draw_x" -> Ok Draw_x
     | Some "each_player_draws_x" -> Ok Each_player_draws_x
     | Some "gain_life" -> Ok (Gain_life amount)
     | Some "lose_life" -> Ok (Lose_life amount)
     | Some "target_player_loses_life" ->
       let%map target = player () in
       Dsl.Effect.Target_player_loses_life (target, amount)
     | Some "affected_player_loses_life" -> Ok (Affected_player_loses_life amount)
     | Some "affected_player_draws" -> Ok (Affected_player_draws amount)
     | Some "deal_damage_to_affected_player" -> Ok (Deal_damage_to_affected_player amount)
     | Some "deal_damage_to_event_subject" -> Ok (Deal_damage_to_event_subject amount)
     | Some "gain_life_x" -> Ok Gain_life_x
     | Some "each_opp_loses_life" -> Ok (Each_opp_loses_life amount)
     | Some "each_player_takes_damage" -> Ok (Each_player_takes_damage amount)
     | Some "drain_each_opponent" -> Ok (Drain_each_opponent amount)
     | Some "drain_affected_player" -> Ok (Drain_affected_player amount)
     | Some "deal_damage_to_target" ->
       let%map target = damageable () in
       Dsl.Effect.Deal_damage_to_target (target, amount)
     | Some "deal_damage_x_to_target" ->
       let%map target = damageable () in
       Dsl.Effect.Deal_damage_x_to_target target
     | Some "deal_damage_each_opponent" -> Ok (Deal_damage_each_opponent amount)
     | Some "deal_damage_each_opp_and_creatures" ->
       Ok (Deal_damage_each_opp_and_creatures amount)
     | Some "deal_damage_each_opp_creatures_and_planeswalkers" ->
       Ok (Deal_damage_each_opp_creatures_and_planeswalkers amount)
     | Some "deal_damage_each_opp_creature" ->
       Ok (Deal_damage_each_opp_creature amount)
     | Some "destroy_target" ->
       let cant_regenerate =
         json_bool_opt json "cant_regenerate" |> Option.value ~default:false
       in
       let%map target = permanent () in
       Dsl.Effect.Destroy_target { target; cant_regenerate }
     | Some "exile_target" ->
       let%map target = permanent () in
       Dsl.Effect.Exile_target target
     | Some "exile_target_and_gain_power_life" -> Ok Exile_target_and_gain_power_life
     | Some "exile_target_and_fetch_basic" -> Ok Exile_target_and_fetch_basic
     | Some "destroy_target_and_give_token" ->
       (match json_field json "token" with
        | None -> Error "destroy_target_and_give_token missing 'token'"
        | Some tok_json ->
          let%bind target = permanent () in
          let%map tok = parse_token_spec tok_json in
          Dsl.Effect.Destroy_target_and_give_token (target, tok))
     | Some "exile_target_and_give_token" ->
       (match json_field json "token" with
        | None -> Error "exile_target_and_give_token missing 'token'"
        | Some tok_json ->
          let%bind target = permanent () in
          let%map tok = parse_token_spec tok_json in
          Dsl.Effect.Exile_target_and_give_token (target, tok))
     | Some "bounce_target" ->
       (match target with
        | #Target.bounce as p -> Ok (Bounce_target p)
        | _ -> wrong_domain "bounceable permanent or spell")
     | Some "tuck_target_to_library" ->
       let%map target = permanent () in
       Dsl.Effect.Tuck_target_to_library target
     | Some "flicker_target" ->
       let%map target = permanent () in
       Dsl.Effect.Flicker_target target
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
       let%bind target =
         match target with #Target.spell as spec -> Ok spec | _ -> wrong_domain "spell"
       in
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
       Dsl.Effect.Counter_target_spell { target; unless_pay; give_tokens; arcane_denial }
     | Some "create_tokens" ->
       let%bind () = check_fields "create_tokens" json [ "kind"; "target"; "token"; "count"; "amount" ] in
       let%bind recipient =
         match target with
         | `No_target -> Ok `Controller
         | #Target.player as p -> Ok (p :> [ `Controller | Target.player ])
         | _ -> wrong_domain "player"
       in
       (match json_field json "token" with
        | None -> Error "create_tokens missing 'token'"
        | Some tok_json ->
          let%map token = parse_token_spec tok_json in
          Dsl.Effect.Create_tokens { token; count = amount; recipient })
     | Some "create_x_tokens" ->
       (match json_field json "token" with
        | None -> Error "create_x_tokens missing 'token'"
        | Some tok_json ->
          let%map token = parse_token_spec tok_json in
          Dsl.Effect.Create_x_tokens token)
     | Some "scry" -> Ok (Scry amount)
     | Some "surveil" -> Ok (Surveil amount)
     | Some "mill_self" -> Ok (Mill_self amount)
     | Some "mill_target_player" ->
       let%map target = player () in
       Dsl.Effect.Mill_target_player (target, amount)
     | Some "each_opp_mills_hand_size" -> Ok Each_opp_mills_hand_size
     | Some "discard_self" -> Ok (Discard_self amount)
     | Some "each_opp_discards" -> Ok (Each_opp_discards amount)
     | Some "target_player_discards" ->
       let%map target = player () in
       Dsl.Effect.Target_player_discards (target, amount)
     | Some "loot" ->
       let draw = json_int_opt json "draw" |> Option.value ~default:1 in
       let discard = json_int_opt json "discard" |> Option.value ~default:1 in
       Ok (Loot { draw; discard })
     | Some "wheel" ->
       let each_player = json_bool_opt json "each_player" |> Option.value ~default:true in
       let draw = json_int_opt json "draw" |> Option.value ~default:7 in
       Ok (Wheel { each_player; draw })
     | Some "untap_lands" -> Ok (Untap_lands amount)
     | Some "untap_self" -> Ok Untap_self
     | Some "untap_all_own_nonlands" -> Ok Untap_all_own_nonlands
     | Some "add_mana" ->
       let sym_str =
         Option.first_some (json_string_opt json "symbol") (json_string_opt json "color")
         |> Option.value ~default:"C"
       in
       (match parse_mana_symbol_opt sym_str with
        | Some sym -> Ok (Add_mana (sym, amount))
        | None -> Error (sprintf "Invalid mana symbol %S in add_mana" sym_str))
     | Some "add_counters_self" ->
       let counter =
         json_string_opt json "counter"
         |> Option.value ~default:"plus_one"
         |> parse_counter_kind
       in
       Ok (Add_counters_self (counter, amount))
     | Some "add_counters_target" ->
       let counter =
         json_string_opt json "counter"
         |> Option.value ~default:"plus_one"
         |> parse_counter_kind
       in
       let%map target = permanent () in
       Dsl.Effect.Add_counters_target (target, counter, amount)
     | Some "pump_target_eot" ->
       let power = json_int_opt json "power" |> Option.value ~default:0 in
       let toughness = json_int_opt json "toughness" |> Option.value ~default:0 in
       let%map target = creature () in
       Dsl.Effect.Pump_target_eot (target, power, toughness)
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
     | Some "target_cant_be_blocked_eot" ->
       let%map target = creature () in
       Dsl.Effect.Target_cant_be_blocked_eot target
     | Some "target_cant_block_eot" ->
       let%map target = creature () in
       Dsl.Effect.Target_cant_block_eot target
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
       let count = amount in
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
       Ok (Search_basic_to_hand (bt, amount))
     | Some "return_gy_card_to_hand" ->
       let%bind () = check_fields "return_gy_card_to_hand" json [ "kind"; "target" ] in
       (match target with
        | #Target.own_gy_card as p -> Ok (Return_gy_card_to_hand p)
        | _ -> wrong_domain "card in your graveyard")
     | Some "reanimate_gy_card" ->
       let%bind () = check_fields "reanimate_gy_card" json
         [ "kind"; "target"; "tapped"; "lose_mv_life" ] in
       let%bind tapped = payment_bool json "tapped" in
       let%bind lose_mv_life = payment_bool json "lose_mv_life" in
       (match target with
        | #Target.gy_permanent as target ->
          Ok (Reanimate_gy_card { target; tapped; lose_mv_life })
        | _ -> wrong_domain "permanent card in a graveyard")
     | Some "exile_target_gy" ->
       let%map target = player () in
       Dsl.Effect.Exile_target_gy target
     | Some "exile_each_opp_gy" -> Ok Exile_each_opp_gy
     | Some "exile_target_gy_card" ->
       (match target with
        | #Target.gy_card as p -> Ok (Exile_target_gy_card p)
        | _ -> wrong_domain "graveyard card")
     | Some "impulse_exile" ->
       let count = amount in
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
       let%bind () = check_fields "modal" json [ "kind"; "header"; "min_choices"; "max_choices"; "modes" ] in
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
              let%bind () = check_fields "mode" m [ "label"; "effect" ] in
              let%map eff =
                match json_field m "effect" with
                | None -> Error "modal mode missing 'effect'"
                | Some ej -> parse_effect ej
              in
              label, eff)
            |> Result.all
          in
          Dsl.Effect.Modal { header; min_choices; max_choices; modes })
     | Some other -> Error (sprintf "Unknown effect kind %S" other)
    in
    let%bind body = lower () in
    let%bind required = Dsl.Effect.target_result body in
    (* Fixed-filter instructions also require an explicit, exact binding.
       Wrappers inherit their binding from the enclosed instructions. *)
    (match body with
     | Sequence _ | May _ | Up_to_one_target _ | Modal _ -> Ok body
     | _ when Target.equal target required -> Ok body
     | _ -> wrong_domain (Sexp.to_string (Target.sexp_of_t required)))
  | _ -> Error "Effect must be a JSON object, string, or null"
;;

let parse_trigger (obj : Yojson.Safe.t) : (Dsl.Trigger_def.t, string) Result.t =
  let open Result.Let_syntax in
  let%bind event =
    match json_field obj "event" with
    | None -> Error "trigger missing 'event'"
    | Some event -> Selector.event event
  in
  let label = json_string_opt obj "label" |> Option.value ~default:"Triggered ability" in
  let%bind () = check_fields "trigger" obj
    [ "event"; "label"; "effect"; "once_per_turn"; "requires_untapped"; "condition"; "optional_payment" ] in
  let%bind body =
    match json_field obj "effect" with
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
        let%bind () = check_fields "optional_payment" pobj [ "kind"; "amount" ] in
        let%map amt = payment_int pobj "amount" ~default:1 in
        Some (make amt)
      in
      (match json_string_opt pobj "kind" |> Option.map ~f:String.lowercase with
       | Some "affected_player_may_pay_to_prevent" ->
         generic (fun n -> Dsl.Trigger_payment.Affected_player_may_pay_to_prevent n)
       | Some "controller_may_pay_to_resolve" ->
         generic (fun n -> Dsl.Trigger_payment.Controller_may_pay_to_resolve n)
       | Some "controller_may_pay_hybrid_to_resolve" ->
         let%bind () = check_fields "optional_payment" pobj [ "kind"; "c1"; "c2" ] in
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
  ; body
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
    check_fields
      "activation cost"
      cost_json
      [ "mana"; "tap_self"; "sacrifice_self"; "sacrifice_artifacts"
      ; "sacrifice_nonlands"; "sacrifice_creatures"; "pay_life"
      ; "pay_commander_colors_life"; "discard_card"; "exile_gy_cards"
      ; "remove_counters"; "sacrifice_token_named"; "sacrifice_matching"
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
      let%bind () = check_fields "remove_counters" rc [ "counter"; "count" ] in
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
  let%bind sacrifice_matching = Selector.optional cost_json "sacrifice_matching" Selector.filter in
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
    ; sacrifice_matching
    }
  in
  let%bind timing =
    match json_field obj "timing" with
    | None -> Ok Dsl.Activated_ability_def.Instant_speed
    | Some (`String timing) ->
      (match String.lowercase (String.strip timing) with
       | "instant_speed" | "instant" -> Ok Dsl.Activated_ability_def.Instant_speed
       | "sorcery_speed" | "sorcery" -> Ok Sorcery_speed
       | "your_turn_only" -> Ok Your_turn_only
       | "opponent_turn_only" -> Ok Opponent_turn_only
       | "boast" -> Ok Boast
       | _ -> Error (sprintf "Unknown activation timing %S" timing))
    | Some _ -> Error "Activation timing must be a string"
  in
  let%bind once_per_turn = payment_bool obj "once_per_turn" in
  let%bind from_zone =
    match json_field obj "from_zone" with
    | None -> Ok Cr_types.Zone.Battlefield
    | Some (`String zone) ->
      Result.of_option (parse_zone_opt zone) ~error:(sprintf "Unknown activation zone %S" zone)
    | Some _ -> Error "Activation zone must be a string"
  in
  let%bind () = check_fields "activation" obj
    [ "label"; "cost"; "timing"; "once_per_turn"; "from_zone"; "effect" ] in
  let%map body =
    match json_field obj "effect" with
    | None -> Error "activated ability missing 'effect'"
    | Some ej -> parse_effect ej
  in
  { Dsl.Activated_ability_def.label; cost; timing; once_per_turn; from_zone; body }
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
     | Some "no_max_hand_size_for_all" -> Ok No_max_hand_size_for_all
     | Some "grant_flash" -> Ok Grant_flash
     | Some "must_block" -> Ok Must_block
     | Some "channel_reduction" ->
       let%map f = Selector.required obj "filter" Selector.filter in
       Dsl.Static_def.Channel_reduction f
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

let parse_spell json =
  let open Result.Let_syntax in
  match json_field json "spell" with
  | None | Some `Null -> Ok (Dsl.Spell.Resolve Nop)
  | Some obj ->
    (match json_string_opt obj "kind" |> Option.map ~f:String.lowercase with
     | Some "permanent_aura" ->
       let%bind () = check_fields "permanent_aura" obj [ "kind"; "enchant" ] in
       let%bind enchant = parse_target_spec_field obj "enchant" in
       (match enchant with
        | #Target.permanent as enchant -> Ok (Dsl.Spell.Permanent_aura { enchant })
        | _ -> Error "Aura enchant requires a permanent filter")
     | _ ->
       let%map body = parse_effect obj in
       Dsl.Spell.Resolve body)
;;

let parse_required_cost obj =
  match json_field obj "cost" with
  | Some (`String cost) -> parse_cr_mana_cost_str cost
  | _ -> Error "Expected a mana cost string in 'cost'"
;;

let parse_cost_body obj =
  let open Result.Let_syntax in
  let%bind cost = parse_required_cost obj in
  match json_field obj "effect" with
  | Some `Null | None -> Error "Missing required cost effect"
  | Some raw ->
    let%map body = parse_effect raw in
    cost, body
;;

let parse_alternative obj : (Dsl.Alt_cost.t, string) Result.t =
  let open Result.Let_syntax in
  match json_string_opt obj "kind" |> Option.map ~f:String.lowercase with
  | Some "overload" ->
    let%bind () = check_fields "overload" obj [ "kind"; "cost"; "effect" ] in
    let%bind cost, body = parse_cost_body obj in
    let%map body = Dsl.Untargeted_effect.create body in
    Dsl.Alt_cost.Overload { cost; body }
  | Some ("flashback" | "warp" as kind) ->
    let%bind () = check_fields kind obj [ "kind"; "cost" ] in
    let%map cost = parse_required_cost obj in
    if String.equal kind "flashback" then Dsl.Alt_cost.Flashback cost else Warp cost
  | Some "free_if_commander" ->
    let%map () = check_fields "free_if_commander" obj [ "kind" ] in
    Dsl.Alt_cost.Free_if_commander
  | None | Some _ -> Error "Missing or unsupported alternative cost"
;;

let parse_additional obj : (Dsl.Additional_cost.t, string) Result.t =
  let open Result.Let_syntax in
  match json_string_opt obj "kind" |> Option.map ~f:String.lowercase with
  | Some "offspring" ->
    let%bind () = check_fields "offspring" obj [ "kind"; "cost" ] in
    let%map mana = parse_required_cost obj in
    Dsl.Additional_cost.Offspring mana
  | Some "pay_life_or_discard" ->
    let%bind () = check_fields "pay_life_or_discard" obj [ "kind"; "life" ] in
    let%map life = payment_int obj "life" ~default:0 in
    Dsl.Additional_cost.Pay_life_or_discard { life }
  | Some "pay_x_life" ->
    let%map () = check_fields "pay_x_life" obj [ "kind" ] in
    Dsl.Additional_cost.Pay_x_life
  | None | Some _ -> Error "Missing or unsupported additional cost"
;;

let parse_list obj key parse =
  match json_field obj key with
  | None -> Ok []
  | Some (`List items) -> List.map items ~f:parse |> Result.all
  | Some _ -> Error (key ^ " must be a list")
;;

let check_enchant subtypes spell =
  let aura = List.mem subtypes Cr_types.Subtype.Aura ~equal:Cr_types.Subtype.equal in
  match aura, (spell : Dsl.Spell.t) with
  | true, Permanent_aura _ | false, Resolve _ -> Ok ()
  | true, Resolve _ -> Error "Aura requires an enchant target"
  | false, Permanent_aura _ -> Error "Only an Aura can have an enchant target"
;;

(* Printed characteristics come from the selected source face. The
   compiler only supplies the behavior of that face. *)
let parse_faces (card : Card_ref.t) json =
  let open Result.Let_syntax in
  match json_field json "other_face", json_field json "disguise" with
  | Some _, Some _ -> Error "A card cannot have both an alternate face and disguise"
  | None, Some obj ->
    let%bind () = check_fields "disguise" obj [ "turn_up_cost"; "when_turned_up" ] in
    let%bind turn_up_cost =
      match json_field obj "turn_up_cost" with
      | Some (`String cost) -> parse_cr_mana_cost_str cost
      | _ -> Error "Disguise requires a turn_up_cost"
    in
    let%bind when_turned_up =
      match json_field obj "when_turned_up" with
      | None | Some `Null -> Ok None
      | Some body ->
        let%map body = parse_effect body in
        Some (card.name ^ " turned face up", body)
    in
    if List.length card.faces > 1
    then Error "Disguise on a multi-face card is unsupported"
    else Ok (Dsl.Face_def.Disguisable { turn_up_cost; when_turned_up })
  | Some obj, None ->
    let%bind () = check_fields "other_face" obj [ "spell"; "activated" ] in
    (match String.lowercase card.layout, card.faces with
     | ("split" | "modal_dfc" as layout), [ front; back ] ->
       let oracle = Bot_bridge.card_ref_to_oracle ~active_face:1 card in
       let other =
         { card with faces = [ back ]; type_line = back.type_line; oracle_text = back.oracle_text }
       in
       let%bind mana_cost = parse_cr_mana_cost_str back.mana_cost in
       let%bind spell = parse_spell obj in
       let subtypes = extract_cr_subtypes other in
       let%bind () = check_enchant subtypes spell in
       let%bind activated = parse_list obj "activated" parse_activated in
       let side : Dsl.Face_def.spell =
         { name = back.name
         ; mana_cost
         ; types = oracle.types
         ; subtypes
         ; extra_keywords = extract_printed_keywords other
         ; power = parse_pt_opt back.power
         ; toughness = parse_pt_opt back.toughness
         ; is_legendary = oracle.is_legendary
         ; oracle_text = back.oracle_text
         ; spell
         ; activated
         }
       in
       let permanent = P_card.Oracle_card.is_permanent oracle in
       if P_card.Oracle_card.is_land oracle || Option.is_some back.loyalty
       then Error "Unsupported second spell face. Land faces are inferred from card metadata."
       else if not permanent && Dsl.Spell.equal spell (Resolve Nop)
       then Error "A second instant or sorcery requires a spell body"
       else if String.equal layout "split" then (
         if permanent then Error "A split half must be an instant or sorcery"
         else Ok (Dsl.Face_def.Split { front_text = front.oracle_text; other = side }))
       else Ok (Dsl.Face_def.Modal_spell side)
     | _ -> Error "other_face needs two printed faces on a split card or modal DFC")
  | None, None ->
    Ok (Option.value_map (extract_back_land card) ~default:Dsl.Face_def.Single
          ~f:(fun side -> Dsl.Face_def.Modal_land side))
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
  let%bind () = check_fields "card" json
    [ "coverage"; "omissions"; "extra_keywords"; "land_etb"; "mana_abilities"
    ; "spell"; "alt_costs"; "additional_costs"; "cycling"; "channel"; "other_face"; "disguise"
    ; "triggers"; "activated"; "statics"; "catalog_abilities"; "abilities" ] in
  let%bind mana_cost_override = Rules_deck.printed_cost_override card in
  let%bind faces = parse_faces card json in
  let list key parse = parse_list json key parse in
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
    let omission =
      match faces with
      | Split _ | Modal_spell _ -> None
      | Single | Modal_land _ | Disguisable _ -> multi_face_omission_reason card
    in
    match omission with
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
  let%bind mana_abilities = list "mana_abilities" parse_mana_ability in
  let%bind spell = parse_spell json in
  let%bind () = check_enchant subtypes spell in
  let%bind alt_costs = list "alt_costs" parse_alternative in
  let%bind additional_costs = list "additional_costs" parse_additional in
  let%bind cycling =
    match json_field json "cycling" with
    | None | Some `Null -> Ok None
    | Some (`String cost) -> Result.map (parse_cr_mana_cost_str cost) ~f:Option.some
    | Some _ -> Error "cycling must be a mana cost or null"
  in
  let%bind channel =
    match json_field json "channel" with
    | None | Some `Null -> Ok None
    | Some obj ->
      let%bind () = check_fields "channel" obj [ "cost"; "effect" ] in
      Result.map (parse_cost_body obj) ~f:Option.some
  in
  let%bind triggers = list "triggers" parse_trigger in
  let%bind activated = list "activated" parse_activated in
  let%bind statics = list "statics" parse_static in
  let def : Dsl.Card_def.t =
    { name = String.strip card.name
    ; coverage
    ; is_planeswalker
    ; mana_cost_override
    ; extra_keywords
    ; subtypes
    ; land_etb
    ; mana_abilities
    ; spell
    ; faces
    ; alt_costs
    ; additional_costs
    ; cycling
    ; channel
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
  | Target_player_draws (_, n) -> sprintf "Target player draws %d" n
  | Draw_x -> "Draw X"
  | Each_player_draws_x -> "Each player draws X"
  | Gain_life n -> sprintf "Gain %d life" n
  | Lose_life n -> sprintf "Lose %d life" n
  | May body -> "May " ^ summarize_effect body
  | Up_to_one_target body -> "Up to one target: " ^ summarize_effect body
  | Affected_player_draws n -> sprintf "Affected player draws %d" n
  | Affected_player_loses_life n -> sprintf "Affected player loses %d life" n
  | Deal_damage_to_event_subject n | Deal_damage_to_affected_player n -> sprintf "Deal %d damage" n
  | Target_player_loses_life (_, n) ->
    sprintf "Target loses %d life" n
  | Each_opp_loses_life n -> sprintf "Each opponent loses %d life" n
  | Each_player_takes_damage n -> sprintf "Each player takes %d damage" n
  | Drain_each_opponent n -> sprintf "Drain each opponent %d" n
  | Drain_affected_player n -> sprintf "Drain %d" n
  | Deal_damage_to_target (_, n) -> sprintf "Deal %d damage" n
  | Deal_damage_x_to_target _ -> "Deal X damage"
  | Deal_damage_each_opponent n -> sprintf "Deal %d to each opponent" n
  | Deal_damage_each_opp_and_creatures n -> sprintf "Deal %d to opponents & creatures" n
  | Deal_damage_each_opp_creatures_and_planeswalkers n ->
    sprintf "Deal %d to opponents, their creatures and planeswalkers" n
  | Deal_damage_each_opp_creature n -> sprintf "Deal %d to opp creatures" n
  | Destroy_target _ -> "Destroy target"
  | Exile_target _ -> "Exile target"
  | Exile_target_and_gain_power_life -> "Exile target (+power life)"
  | Exile_target_and_fetch_basic -> "Exile target (+basic land)"
  | Destroy_target_and_give_token (_, tok) -> sprintf "Destroy target (+%s token)" tok.name
  | Exile_target_and_give_token (_, tok) -> sprintf "Exile target (+%s token)" tok.name
  | Bounce_target _ -> "Bounce target"
  | Tuck_target_to_library _ -> "Tuck target"
  | Flicker_target _ -> "Flicker target"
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
  | Mill_target_player (_, n) -> sprintf "Target mills %d" n
  | Each_opp_mills_hand_size -> "Opponents mill hand size"
  | Discard_self n -> sprintf "Discard %d" n
  | Each_opp_discards n -> sprintf "Opponents discard %d" n
  | Target_player_discards (_, n) -> sprintf "Target discards %d" n
  | Loot { draw; discard } -> sprintf "Draw %d, discard %d" draw discard
  | Wheel { draw; _ } -> sprintf "Wheel (draw %d)" draw
  | Untap_lands n -> sprintf "Untap %d lands" n
  | Untap_self -> "Untap self"
  | Untap_all_own_nonlands -> "Untap own nonlands"
  | Add_mana (_, n) -> sprintf "Add %d mana" n
  | Add_counters_self (_, n) -> sprintf "+%d counters on self" n
  | Add_counters_target (_, _, n) -> sprintf "+%d counters on target" n
  | Pump_target_eot (_, p, t) -> sprintf "Target +%d/+%d EOT" p t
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
  | Exile_target_gy _ | Exile_each_opp_gy | Exile_target_gy_card _ -> "Exile graveyard"
  | Impulse_exile { count; _ } -> sprintf "Impulse exile %d" count
  | Each_opp_sacrifices_creature _ -> "Each opponent sacrifices creature"
  | Modal { modes; _ } -> sprintf "Modal (%d modes)" (List.length modes)
  | _ -> "Special effect"
;;

let summarize_trigger_event : Dsl.Trigger_event.t -> string = function
  | Enters_battlefield { filter = Self; cast_only = false; controller = Any } -> "ETB"
  | Enters_battlefield { filter = Has_type Land; cast_only = false; controller = You } -> "Landfall"
  | Enters_battlefield { filter = Has_type Creature; cast_only = false; controller = You } -> "Own creature ETB"
  | Enters_battlefield { filter = And [ Has_type Creature; Not Self ]; cast_only = false; controller = Any } -> "Creature ETB"
  | Dies Self -> "Dies"
  | Dies (Has_type Creature) -> "Any creature dies"
  | Dies (And [ Has_type Creature; Controlled_by You ]) -> "Own creature dies"
  | Cast_spell { caster; filter; nth_this_turn = None; without_mana = false; include_copies = false } as event ->
    (match caster, filter with
     | Opponent, Any -> "Opp casts spell"
     | You, Any -> "You cast spell"
     | You, Or [ Has_type Instant; Has_type Sorcery ] -> "Cast instant/sorcery"
     | _ -> Sexp.to_string (Dsl.Trigger_event.sexp_of_t event))
  | Attacks { attacker = Some Self; player = Any; minimum = 1; first_time = false; defending = None } -> "Attacks"
  | Deals_damage { pattern = From_source (Self, Player Any); kind = Combat; exact_amount = None } -> "Combat damage"
  | Step_begins (Upkeep, You) -> "Your upkeep"
  | Step_begins (End_step, You) -> "Your end step"
  | Step_begins (End_step, Any) -> "Each end step"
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
  let spell_summary = function
    | Dsl.Spell.Resolve body -> summarize_effect body
    | Permanent_aura { enchant } ->
      "Enchant " ^ Sexp.to_string (Target.sexp_of_permanent enchant)
  in
  let mana = Cr_types.Cr_mana_cost.to_string in
  let add = Queue.enqueue parts in
  let eff_str = spell_summary def.spell in
  if not (String.is_empty eff_str) then add (sprintf "Effect: %s" eff_str);
  (match def.faces with
   | Single | Modal_land _ -> ()
   | Split { other; _ } | Modal_spell other ->
     let abilities = List.map other.activated ~f:(fun ab -> summarize_effect ab.body) in
     let details = List.filter (spell_summary other.spell :: abilities) ~f:(Fn.non String.is_empty) in
     add (String.concat ~sep:" — " ((other.name ^ " " ^ mana other.mana_cost) :: details))
   | Disguisable { turn_up_cost; when_turned_up } ->
     add (sprintf "Disguise %s" (mana turn_up_cost));
     Option.iter when_turned_up ~f:(fun (_, body) -> add (summarize_effect body)));
  List.iter def.alt_costs ~f:(fun cost ->
    add (match cost with
      | Overload { cost; body } ->
        sprintf "Overload %s — %s" (mana cost) (summarize_effect (Dsl.Untargeted_effect.body body))
      | Flashback cost -> "Flashback " ^ mana cost
      | Warp cost -> "Warp " ^ mana cost
      | Free_if_commander -> "Free if you control a commander"
      | Disguise cost -> "Face down for " ^ mana cost
      | Without_paying_mana_cost -> "Without paying its mana cost"
      | Bolas_citadel_life -> "Pay life equal to mana value"));
  List.iter def.additional_costs ~f:(fun cost ->
    add (match cost with
      | Offspring cost -> "Offspring " ^ mana cost
      | Pay_life_or_discard { life } -> sprintf "Pay %d life or discard a card" life
      | Pay_x_life -> "Pay X life"
      | Retrace_discard_land -> "Retrace"));
  Option.iter def.cycling ~f:(fun cost -> add ("Cycling " ^ mana cost));
  Option.iter def.channel ~f:(fun (cost, body) ->
    add (sprintf "Channel %s — %s" (mana cost) (summarize_effect body)));
  List.iter def.statics ~f:(fun st ->
    Queue.enqueue parts (sprintf "Static: %s" (summarize_static st)));
  List.iter def.triggers ~f:(fun tr ->
    let e_s = summarize_effect tr.body in
    Queue.enqueue
      parts
      (sprintf "Trigger: %s -> %s" (summarize_trigger_event tr.event) e_s));
  List.iter def.activated ~f:(fun ab ->
    let e_s = summarize_effect ab.body in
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
- "spell" is a single effect object for instants and sorceries. For an Aura use {"kind":"permanent_aura","enchant":{"domain":"creature"}} with its exact permanent filter. Omit spell for other permanents.
- For split cards and modal DFCs with a second instant, sorcery, artifact, enchantment or creature with fixed power and toughness, put that side's "spell" or "activated" in "other_face". Never duplicate the printed metadata. Back lands are inferred. Mark any unmodeled second face partial.
- For Disguise use "disguise":{"turn_up_cost":"{1}{U}","when_turned_up":{"kind":"draw","amount":1}}. Omit "when_turned_up" when there is no such trigger.
- "alt_costs" lists alternatives such as [{"kind":"flashback","cost":"{3}{R}"}], [{"kind":"free_if_commander"}], [{"kind":"warp","cost":"{W}"}] or [{"kind":"overload","cost":"{6}{U}","effect":{"kind":"board_bounce_nonland","opp_only":true}}]. An overload effect never targets.
- "additional_costs" lists costs such as [{"kind":"pay_x_life"}], [{"kind":"pay_life_or_discard","life":3}] or [{"kind":"offspring","cost":"{2}"}]. All occurrences of X in one spell or ability share one value. Copy printed costs exactly. Never supply a mana cost override.
- "cycling" is a mana cost like "{2}". "channel" is {"cost":"{1}{U}","effect":{"kind":"bounce_target","target":{"domain":"creature"}}}.
- "triggers" is a list like [{"event":{"kind":"enters_battlefield","filter":"self"},"label":"Draw on entry","effect":{"kind":"draw","amount":1},"once_per_turn":false}].
- "activated": [{"label":"...","cost":{"mana":"{0}","tap_self":false,"sacrifice_self":false,"sacrifice_creatures":0,"sacrifice_artifacts":0,"pay_life":0,"discard_card":false},"timing":"instant_speed"|"sorcery_speed","once_per_turn":false ,"effect":{...}}]
- "statics": [{"kind":"additional_land_drops","amount":1}|{"kind":"no_max_hand_size"}|{"kind":"attack_tax_fixed","amount":2}|{"kind":"cost_reduction","card_types":["Instant","Sorcery"],"colors":[],"amount":1}|{"kind":"lord_buff","power":1,"toughness":1,"keywords":[],"other_only":true,"subtype":"Elf","opp_only":false}|{"kind":"attached_modify_pt","power":2,"toughness":2}|{"kind":"equipment_grant_keywords","keywords":["haste"]}|{"kind":"enters_with_counters","counter":"plus_one","count":2}]
- "catalog_abilities": [{"kind":"mana_producer"|"ramp"|"card_draw"|"tutor"|"interaction"|"extra_land_drop"|"landfall_draw"|"enters_tapped"|"haste",...}]

Put "target" directly on each effect that consumes it. Omit target on untargeted effects and on wrappers, modes, triggers, activated abilities, and channels. In a sequence, repeat the same filter for each use of the same chosen target. Modes have a label and an effect. May wraps one "effect" and still requires its targets. For a trigger or activation with an explicit "up to one target" choice, wrap its entire effect in {"kind":"up_to_one_target","effect":...}.
- Each target is an object with a required domain. Use {"domain":"player","player":"opponent"} or {"domain":"player"} for player effects. Relations are "you", "opponent", "any", "owner", "active_player", "dealt_damage_this_turn" and, in a bound trigger body, "affected_player".
- For damage to any target use {"domain":"damageable"}. Damage also accepts player, creature or damageable_permanent (creature or planeswalker). Use {"domain":"damageable_permanent","filter":"planeswalker"} for a planeswalker alone. Removal accepts permanent, damageable_permanent or creature. A filter can only narrow the domain. For a counterspell use {"domain":"spell","filter":{"not":{"type":"Creature"}}} for noncreature spells or omit the filter for any spell. For bounce of either kind use {"domain":"spell_or_permanent","spell":"any","permanent":{"not":{"type":"Land"}}}.
- Reanimate a creature from any graveyard with {"domain":"gy_permanent","filter":{"type":"Creature"}}. Use "own_gy_permanent" for yours. Return to hand requires "own_gy_card" or "own_gy_permanent". Exile can use "gy_card". Never add a separate spec or any_gy flag.
- Omit "filter" for any object within the domain. Compose filters with {"and":[...]}, {"or":[...]} and {"not":...}. Each node has just one key. Example for a tapped creature an opponent controls with power at most three is {"domain":"creature","filter":{"and":["tapped",{"controlled_by":"opponent"},{"power":{"cmp":"le","value":3}}]}}.
- Filter atoms are "any", "self", "attached_to_source", "paired_with_source", "token", "basic", "legendary", "historic", "colorless", "monocolored", "tapped", "attacking", "dealt_damage_this_turn", "planeswalker", "permanent". Other predicates include {"type":"Artifact"}, {"subtype":"Equipment"}, {"basic_land_type":"Forest"}, {"color":"B"}, {"keyword":"flying"}, {"in_zone":"graveyard"}, {"controlled_by":"you"}, {"owned_by":"you"}.
- Compare "power" or "mana_value" with "cmp" (eq, ne, lt, le, gt, ge) and "value". Values include integers, "x" when paid, "trigger_amount" when bound, "controller_life", "controller_hand_size", "controller_graveyard_size", "opponent_noncombat_damage_this_turn", "attacking_creature_count", {"source_counters":"charge"} or {"count_objects":{"type":"Artifact"}}. Counts use the battlefield.
- An event object has a kind. enters_battlefield takes optional filter, controller and cast_only. leaves_battlefield, dies, counter_added, untaps, lose_control and tapped_for_mana take a filter. Use "self" for the source. For other creatures dying use {"kind":"dies","filter":{"and":[{"type":"Creature"},{"not":"self"}]}}.
- Use {"kind":"cast_spell","caster":"you","filter":{"or":[{"type":"Instant"},{"type":"Sorcery"}]},"include_copies":true} for magecraft. Optional cast restrictions are without_mana and nth_this_turn. draw_card takes player and optional nth_this_turn. life_change takes player and change (gain, lose, pay). graveyard_move takes player, direction (entering, leaving) and optional filter.
- Use {"kind":"deals_damage","source":"self","damage_kind":"combat","target":{"player":"any"}}. Damage kinds are either, combat and noncombat. exact_amount is optional. The event target is "any" to bind the damageable subject, {"creature":"any"} to bind the damaged creature and its controller, {"affected":"opponent"} to bind a player or {"player":"any"} for a player restriction alone. For a creature being dealt damage, omit source to observe the combined amount. Set source to a filter, including "any", to observe each source separately.
- Use {"kind":"attacks","player":"you","attacker":"self"} per matching attacker. Omit attacker for one trigger per declaration. Optional fields are minimum, defending and first_time. Use {"kind":"step_begins","step":"upkeep","player":"any"} with upkeep, draw, first_main, postcombat_main, begin_combat or end_step. final_chapter takes player.
- Use "treasure", "food" or "urza_construct" token presets for their abilities. A custom token gets only its listed abilities (treasure_mana, food_life, artifact_count_bonus). An activation cost can use "sacrifice_matching" with a filter.
- Use "affected_player_draws", "affected_player_loses_life", "drain_affected_player" or "deal_damage_to_affected_player" only when the trigger event supplies that player. These do not target.

Effect kinds: "nop", "may", "up_to_one_target", "target_player_draws", "target_player_loses_life", "target_player_discards", "mill_target_player", "draw_x", "gain_life_x", "sequence" ({"effects":[...]}), "draw", "additional_land_drops_this_turn", "each_player_draws", "gain_life", "lose_life", "each_opp_loses_life", "drain_each_opponent", "deal_damage_to_target", "deal_damage_x_to_target", "deal_damage_each_opponent", "destroy_target", "exile_target", "destroy_target_and_give_token", "exile_target_and_give_token", "bounce_target", "tuck_target_to_library", "flicker_target", "board_wipe_creatures", "board_wipe_by_types", "board_bounce_nonland", "counter_target_spell", "create_tokens", "scry", "surveil", "mill_self", "discard_self", "each_opp_discards", "loot", "wheel", "untap_lands", "untap_self", "add_mana", "add_counters_self", "add_counters_target", "pump_target_eot", "pump_all_own_creatures", "grant_keywords_own_creatures_eot", "search_library", "search_land_to_battlefield", "return_gy_card_to_hand", "reanimate_gy_card", "exile_target_gy", "impulse_exile", "each_opp_sacrifices_creature", "modal".

Key patterns (follow strictly):
1. Cultivate-style split ramp -> {"kind":"sequence","effects":[{"kind":"search_library","card_types":["Land"],"basic_only":true,"to_zone":"Battlefield","tapped":true,"count":1},{"kind":"search_library","card_types":["Land"],"basic_only":true,"to_zone":"Hand","tapped":false,"count":1}]}
2. Beast Within / Generous Gift -> "spell":{"kind":"destroy_target_and_give_token","target":{"domain":"permanent"},"token":{"name":"Beast","types":["Creature"],"subtypes":["Beast"],"colors":["G"],"power":3,"toughness":3,"keywords":[],"tapped":false}}
3. Mana dorks and mana rocks (e.g. Llanowar Elves, Sol Ring, Arcane Signet) -> put mana production in "mana_abilities" (NOT "activated")!
4. Landfall triggers (e.g. Aesi, Tatyova) -> use "event":{"kind":"enters_battlefield","controller":"you","filter":{"type":"Land"}}.
5. For permanents, put triggered effects in triggers, activated abilities in activated, and static abilities in statics. Only Auras need a spell object.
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
  let stats power toughness =
    Option.iter (Option.both power toughness) ~f:(fun (p, tg) -> bprintf buf "P/T: %s/%s\n" p tg)
  in
  stats card.power card.toughness;
  bprintf buf "Oracle Text:\n%s\n" (front_oracle_text card);
  List.iter (List.drop card.faces 1) ~f:(fun (face : Card_face.t) ->
    Buffer.add_string buf "\nBack / Secondary Face:\n";
    bprintf buf "Name: %s\n" face.name;
    if not (String.is_empty (String.strip face.mana_cost))
    then bprintf buf "Mana Cost: %s\n" face.mana_cost;
    bprintf buf "Type: %s\n" face.type_line;
    stats face.power face.toughness;
    bprintf buf "Oracle Text:\n%s\n" face.oracle_text);
  if not (List.is_empty rulings)
  then (
    Buffer.add_string buf "\nRecent Rulings:\n";
    List.iter rulings ~f:(fun r -> bprintf buf "- %s\n" r));
  Buffer.contents buf
;;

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

let has_valid_catalog_abilities_field (json : Yojson.Safe.t) : bool =
  let list_opt =
    match json_field json "catalog_abilities" with
    | Some (`List items) -> Some items
    | Some _ -> None
    | None ->
      (match json_field json "abilities" with
       | Some (`List items) -> Some items
       | _ -> None)
  in
  match list_opt with
  | None -> false
  | Some [] -> true
  | Some items ->
    List.for_all items ~f:(fun item -> Option.is_some (parse_one_catalog_ability item))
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
  | "attraction_deck" -> Some Attraction_deck
  | "junkyard" -> Some Junkyard
  | "wishboard" -> Some Wishboard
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
    | "attraction" -> Attraction
    | "class" -> Class
    | "treasure" -> Treasure
    | "equipment" -> Equipment
    | "aura" -> Aura
    | "vehicle" -> Vehicle
    | "food" -> Food
    | "clue" -> Clue
    | "adventure" -> Adventure
    | "town" -> Town
    | "cave" -> Cave
    | "planet" -> Planet
    | "lander" -> Lander
    | "book" -> Book
    | _ when String.is_prefix (String.lowercase s) ~prefix:"planeswalker:" ->
      Planeswalker_type (String.drop_prefix s 13)
    | "lesson" -> Lesson
    | "blood" -> Blood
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
      | `String "suspected" -> Ok Suspected
      | `String "attacking" -> Ok Attacking
      | `String "prepared" -> Ok Prepared
      | `String "phased_by_source" -> Ok Phased_by_source
      | `String "attacked_this_turn" -> Ok Attacked_this_turn
      | `String "damaged_by_source_this_turn" -> Ok Damaged_by_source_this_turn
      | `String "dealt_damage_this_turn" -> Ok Dealt_damage_this_turn
      | `Assoc [ ("has_counter", x) ] ->
        let%map name = text x in
        Has_counter (parse_counter_kind name)
      | `Assoc [ ("named", x) ] ->
        let%map name = text x in
        Named name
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
      | `Assoc [ ("toughness", x) ] ->
        let%map op, v = comparison x in
        Toughness (op, v)
      | `Assoc [ ("power", x) ] ->
        let%map op, v = comparison x in
        Power (op, v)
      | `Assoc [ ("mana_value", x) ] ->
        let%map op, v = comparison x in
        Mana_value (op, v)
      | `Assoc [ ("not", x) ] ->
        let%map child = next x in
        Not child
      | `Assoc [ ((("and" | "or") as op), `List (_ :: _ as xs)) ] when List.length xs <= 20 ->
        let%map children = List.map xs ~f:next |> Result.all in
        if String.equal op "and" then And children else Or children
      | _ -> Error "Expected one object filter predicate or a nonempty and/or group")

  and quantity next json : (Quantity.t, string) Result.t =
    let open Quantity in
    let rec parse depth value =
      let child = parse (depth + 1) in
      if depth > 8
      then Error "Quantity exceeds maximum depth"
      else (
        match value with
        | `Int n -> Ok (Const n)
        | `Float n when Float.is_integer n ->
          let%map n = Result.of_option (Float.iround_towards_zero n) ~error:"Quantity out of range" in
          Const n
        | `String "x" -> Ok X
        | `String "trigger_amount" -> Ok Trigger_amount
        | `String "commander_casts" -> Ok Commander_casts
        | `String "creatures_died_this_turn" -> Ok Creatures_died_this_turn
        | `String "smallest_hand_size" -> Ok Smallest_hand_size
        | `String "controller_life" -> Ok Controller_life
        | `String "source_level" -> Ok Source_level
        | `String "visits_this_turn" -> Ok Visits_this_turn
        | `String "controller_hand_size" -> Ok Controller_hand_size
        | `String "controller_library_size" -> Ok Controller_library_size
        | `String "controller_graveyard_size" -> Ok Controller_graveyard_size
        | `String "opponent_noncombat_damage_this_turn" -> Ok Opponent_noncombat_damage_this_turn
        | `String "attacking_creature_count" -> Ok Attacking_creature_count
        | `String "source_counter_total" -> Ok Source_counter_total
        | `String "spells_cast_this_turn" -> Ok Spells_cast_this_turn
        | `String "instants_sorceries_cast_this_turn" -> Ok Instants_sorceries_cast_this_turn
        | `String "life_gained_this_turn" -> Ok Life_gained_this_turn
        | `String "experience_counters" -> Ok Experience_counters
        | `String "rad_counters" -> Ok Rad_counters
        | `String "recipient_hand_size" -> Ok Recipient_hand_size
        | `String "recipient_life_lost_this_turn" -> Ok Recipient_life_lost_this_turn
        | `String "half_recipient_life_rounded_up" -> Ok Half_recipient_life_rounded_up
        | `String "previous_max_count" -> Ok Previous_max_count
        | `String "previous_count" -> Ok Previous_count
        | `String "previous_power" -> Ok Previous_power
        | `String "previous_mana_value" -> Ok Previous_mana_value
        | `Assoc [ ("half_rounded_up", q) ] ->
          let%map q = child q in
          Half_rounded_up q
        | `Assoc [ ("scale", `List [ `Int k; q ]) ] ->
          let%map q = child q in
          Scale (k, q)
        | `Assoc [ ((("add" | "max") as op), `List [ a; b ]) ] ->
          let%bind a = child a in
          let%map b = child b in
          if String.equal op "max" then Max (a, b) else Add (a, b)
        | `Assoc [ ("count_colors", x) ] ->
          let%map f = next x in
          Count_colors f
        | `Assoc [ ("count_basic_land_types", x) ] ->
          let%map f = next x in
          Count_basic_land_types f
        | `Assoc [ ("count_distinct_names", x) ] ->
          let%map f = next x in
          Count_distinct_names f
        | `Assoc [ ("count_graveyard", x) ] ->
          let%map f = next x in
          Count_graveyard f
        | `Assoc [ ("count_objects", x) ] ->
          let%map f = next x in
          Count_objects f
        | `Assoc [ ("sum_power", x) ] ->
          let%map f = next x in
          Sum_power f
        | `Assoc [ ("least_toughness", x) ] ->
          let%map f = next x in
          Least_toughness f
        | `Assoc [ ("greatest_power", x) ] ->
          let%map f = next x in
          Greatest_power f
        | `Assoc [ ("total_mana_value", x) ] ->
          let%map f = next x in
          Total_mana_value f
        | `Assoc [ ("previous_matching", x) ] ->
          let%map f = next x in
          Previous_matching f
        | `Assoc [ ("source_counters", x) ] ->
          let%map s = text x in
          Source_counters (parse_counter_kind s)
        | `Assoc [ ("devotion", x) ] ->
          let%map c = enum "color" parse_proto_color_opt x in
          Devotion c
        | `Assoc [ ("life_lost_this_turn", x) ] ->
          let%map p = player x in
          Life_lost_this_turn p
        | `Assoc [ ("cards_drawn_this_turn", x) ] ->
          let%map p = player x in
          Cards_drawn_this_turn p
        | `Assoc [ ("target_hand_size", x) ] ->
          let%map p = player x in
          Target_hand_size (`Player p)
        | _ -> Error "Invalid quantity")
    in
    parse 0 json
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
    | "stack_item" ->
      let%map () = fields [] in
      `Stack_item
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
    | "end_combat" -> Ok End_combat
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
      let%bind () = fields [ "controller"; "filter"; "cast_only"; "once_per_batch" ] in
      let%bind controller = default obj "controller" player Player_rel.Any in
      let%bind cast_only = payment_bool obj "cast_only" in
      let%bind once_per_batch = payment_bool obj "once_per_batch" in
      let%map f = pred () in
      enters ~controller ~cast_only ~once_per_batch f
    | "leaves_battlefield" -> occurrence (fun f -> Leaves_battlefield f)
    | "dies" -> occurrence (fun f -> Dies f)
    | "counter_added" ->
      let%bind () = fields [ "filter"; "counter" ] in
      let%bind counter = optional obj "counter" text in
      let%map f = pred () in
      Counter_added (f, Option.map counter ~f:parse_counter_kind)
    | "visit" -> occurrence (fun f -> Object_action (`Visit, f))
    | "sacrificed" -> occurrence (fun f -> Object_action (`Sacrificed, f))
    | "untaps" -> occurrence (fun f -> Tap_change (`Untap, f))
    | "lose_control" -> occurrence (fun f -> Object_action (`Lose_control, f))
    | "tapped_for_mana" -> occurrence (fun f -> Tap_change (`For_mana, f))
    | ("roll" | "roll_to_visit") as kind ->
      let%bind () = fields [ "player" ] in
      let%map player = who () in
      Player_action ((if String.equal kind "roll" then `Roll else `Roll_to_visit), player)
    | "library_action" ->
      let%bind () = fields [ "action"; "player" ] in
      let%bind action =
        match%bind required obj "action" symbol with
        | "scry" -> Ok `Scry
        | "surveil" -> Ok `Surveil
        | "either" -> Ok `Either
        | _ -> Error "Expected scry, surveil or either"
      in
      let%map player = who () in
      Player_action (action, player)
    | "cast_spell" ->
      let%bind () = fields [ "caster"; "filter"; "nth_this_turn"; "origin"; "expend"; "without_mana"; "include_copies"; "amount" ] in
      let%bind caster = required obj "caster" player in
      let%bind nth_this_turn = optional obj "nth_this_turn" int in
      let%bind expend = optional obj "expend" int in
      let%bind origin =
        match%bind optional obj "origin" symbol with
        | None | Some "anywhere" -> Ok `Anywhere
        | Some "outside_hand" -> Ok `Outside_hand
        | Some "prepared" -> Ok `Prepared
        | Some s ->
          let%map zone = enum "zone" parse_zone_opt (`String s) in
          `From zone
      in
      let%bind without_mana = payment_bool obj "without_mana" in
      let%bind include_copies = payment_bool obj "include_copies" in
      let%bind amount =
        match%bind optional obj "amount" symbol with
        | Some "mana_value" -> Ok `Mana_value
        | Some "earlier_instants_sorceries" -> Ok `Earlier_instants_sorceries
        | None | Some "mana_spent" -> Ok `Mana_spent
        | _ -> Error "Expected mana_value or mana_spent"
      in
      let%map f = pred () in
      cast ~caster ?nth_this_turn ~origin ?expend ~without_mana ~include_copies ~amount f
    | "draw_card" ->
      let%bind () = fields [ "player"; "nth_this_turn" ] in
      let%bind p = who () in
      let%map n = optional obj "nth_this_turn" int in
      Draw_card (p, n)
    | "life_change" ->
      let%bind () = fields [ "player"; "change" ] in
      let%bind p = who () in
      (match%bind required obj "change" symbol with
       | "first_gain" -> Ok (Life_change (p, `First_gain))
       | "gain" -> Ok (Life_change (p, `Gain))
       | "lose" -> Ok (Life_change (p, `Lose))
       | "pay" -> Ok (Life_change (p, `Pay))
       | _ -> Error "Expected gain, lose or pay")
    | "combat_damage_to_player_from_group" ->
      let%bind () = fields [ "source"; "exact_amount" ] in
      let%bind source = required obj "source" filter in
      let%map exact_amount = optional obj "exact_amount" int in
      Deals_damage { pattern = To_player_from_group source; kind = Combat; exact_amount }
    | "deals_damage" ->
      let%bind () = fields [ "source"; "target"; "damage_kind"; "exact_amount" ] in
      let%bind source = optional obj "source" filter in
      let%bind target = required obj "target" (function
        | `String "one_or_more_creatures" -> Ok None
        | json -> Result.map (damage_target json) ~f:Option.some)
      in
      let%bind exact_amount = optional obj "exact_amount" int in
      let%map kind =
        match%bind default obj "damage_kind" symbol "either" with
        | "combat" -> Ok Combat
        | "noncombat" -> Ok Noncombat
        | "either" -> Ok Either
        | _ -> Error "Expected combat, noncombat or either"
      in
      (match source, target with
       | None, Some (Creature f) -> damage_received ~kind ?exact_amount f
       | _, None ->
         Deals_damage { pattern = To_one_or_more_creatures_from (Option.value source ~default:Any)
                      ; kind; exact_amount }
       | _, Some target -> damage ~kind ?exact_amount (Option.value source ~default:Object_filter.Any) target)
    | "attacks" ->
      let%bind () = fields [ "attacker"; "player"; "minimum"; "first_time"; "per_player"; "defending" ] in
      let%bind attacker = optional obj "attacker" filter in
      let%bind player_rel = who () in
      let%bind minimum = default obj "minimum" int 1 in
      let%bind first_time = payment_bool obj "first_time" in
      let%bind per_player = payment_bool obj "per_player" in
      let%map defending = optional obj "defending" player in
      attacks ?attacker ~player:player_rel ~minimum ~first_time ~per_player ?defending ()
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
       Ok (Untapped_if_control (Has_basic_land_type Island, 3))
     | other -> Error (sprintf "Unknown land_etb %S" other))
  | Some (`Assoc _ as obj) ->
    (match json_string_opt obj "kind" |> Option.map ~f:String.lowercase with
     | Some "untapped_first_turns" ->
       let open Result.Let_syntax in
       let%bind () = check_fields "untapped_first_turns" obj [ "kind"; "count" ] in
       let%map n = payment_int obj "count" ~default:1 in
       Dsl.Land_etb_condition.Untapped_first_turns n
     | Some "untapped_if_control" ->
       let open Result.Let_syntax in
       let%bind () = check_fields "untapped_if_control" obj [ "kind"; "filter"; "count" ] in
       let%bind filter = Selector.required obj "filter" Selector.filter in
       let%map count = payment_int obj "count" ~default:1 in
       Dsl.Land_etb_condition.Untapped_if_control (filter, count)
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
  | Some "chosen_color" ->
    let%map () = fields [] in
    Dsl.Mana_ability_spec.Chosen_color
  | Some "colors_among" ->
    let%bind () = fields [ "filter" ] in
    let%map filter = Selector.required obj "filter" Selector.filter in
    Dsl.Mana_ability_spec.Colors_among filter
  | Some "produce_colors" ->
    let%bind () = fields [ "colors"; "all"; "activation_generic" ] in
    let%bind colors = List.map (parse_string_list obj "colors") ~f:(fun c ->
      Result.of_option (parse_proto_color_opt c) ~error:("Unknown color " ^ c)) |> Result.all in
    let%bind all = payment_bool obj "all" in
    let%map activation_generic = payment_int obj "activation_generic" ~default:0 in
    Dsl.Mana_ability_spec.Produce_colors { colors; all; activation_generic }
  | Some "counted" ->
    let%bind () = fields [ "symbol"; "amount" ] in
    let%bind symbol = Selector.required obj "symbol" (Selector.enum "mana symbol" parse_mana_symbol_opt) in
    let%map amount = Selector.required obj "amount" (Selector.quantity Selector.filter) in
    Dsl.Mana_ability_spec.Counted (symbol, amount)
  | Some "restricted" ->
    let%bind () = fields [ "symbol"; "filter" ] in
    let%bind symbol = Selector.required obj "symbol" (Selector.enum "mana symbol" parse_mana_symbol_opt) in
    let%map filter = Selector.required obj "filter" Selector.filter in
    Dsl.Mana_ability_spec.Restricted (symbol, filter)
  | Some "commander_color_scry" ->
    let%bind () = fields [ "count" ] in
    let%map count = payment_int obj "count" ~default:1 in
    Dsl.Mana_ability_spec.Commander_color_scry count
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

(* Only this closed instruction language is available to a compiler. The
   wrapper used by the registry is added at the ability/spell boundary. *)
module Instruction = struct
  open Result.Let_syntax
  open Cr_types
  open Selector
  open Dsl.Recipient

  let value = quantity filter

  let cast_keyword obj =
    match%bind required obj "keyword" symbol with
    | "flash" -> Ok `Flash
    | "affinity" -> Ok `Affinity
    | "improvise" -> Ok `Improvise
    | _ -> Error "Expected flash, affinity or improvise"
  ;;
  let color = enum "color" parse_proto_color_opt
  let zone = enum "zone" parse_zone_opt
  let mana_symbol = enum "mana symbol" parse_mana_symbol_opt
  let counter x = Result.map (text x) ~f:parse_counter_kind

  let list parse = function
    | `List values -> List.map values ~f:parse |> Result.all
    | _ -> Error "Expected an array"
  ;;

  let as_object = function
    | `String kind -> `Assoc [ "kind", `String kind ]
    | obj -> obj
  ;;

  let kind obj = required obj "kind" symbol
  let fields obj keys = check_fields "instruction" obj ("kind" :: keys)
  let wrong domain = Error ("Expected " ^ domain ^ " target")

  let chosen json =
    match%bind target json with
    | #Target.chosen as spec -> Ok spec
    | `No_target -> wrong "chosen"
  ;;

  let player_target json =
    match%bind target json with
    | #Target.player as who -> Ok who
    | _ -> wrong "player"
  ;;

  let permanent_target json =
    match%bind target json with
    | #Target.permanent as spec -> Ok spec
    | _ -> wrong "permanent"
  ;;

  let recipient json : (Dsl.Recipient.player, string) Result.t =
    match json with
    | `String "controller" -> Ok Controller
    | `String "previous_controller" -> Ok Previous_controller
    | `String "previous_decliners" -> Ok Previous_decliners
    | `Assoc [ ("each", x) ] ->
      let%map p = player x in
      Each p
    | `Assoc [ ("you_and", `String "affected_player") ] -> Ok (You_and `Affected_player)
    | `Assoc [ ("you_and", x) ] ->
      let%map p = player_target x in
      You_and (p :> [ `Affected_player | Target.player ])
    | _ ->
      let%map p = player_target json in
      (Target p : Dsl.Recipient.player)
  ;;

  let objects json : (Dsl.Recipient.objects, string) Result.t =
    match json with
    | `String "event_permanent" -> Ok Event_permanent
    | `String "previous_permanents" -> Ok Previous_permanents
    | `Assoc [ ("matching", x) ] ->
      let%map f = filter x in
      Matching f
    | `Assoc [ ("up_to", x) ] ->
      let%bind () = check_fields "up_to" x [ "target"; "count" ] in
      let%bind n = required x "count" value in
      (match%bind required x "target" target with
       | #Target.creature as spec -> Ok (Up_to (spec, n))
       | _ -> wrong "creature")
    | `Assoc [ ("one_or_two", x) ] ->
      (match%bind target x with
       | #Target.creature as spec -> Ok (One_or_two spec)
       | _ -> wrong "creature")
    | _ ->
      let%map spec = permanent_target json in
      Target spec
  ;;

  let damageable json : (Dsl.Recipient.damageable, string) Result.t =
    let spec x =
      match%bind target x with
      | #Target.damageable as target -> Ok target
      | _ -> wrong "damageable"
    in
    match json with
    | `String "affected_player" -> Ok Affected_player
    | `String "event_subject" -> Ok Event_subject
    | `String "event_controller" -> Ok Event_controller
    | `Assoc [ ("random_player", p) ] -> let%map who = player p in Random_player who
    | `Assoc [ ("from_creature", pair) ] ->
      let%bind () = check_fields "from_creature" pair [ "source"; "target" ] in
      let creature x =
        match%bind target x with
        | #Target.creature as t -> Ok t
        | _ -> wrong "creature"
      in
      let%bind source = required pair "source" creature in
      let%map victim = required pair "target" creature in
      From_creature (source, victim)
    | `Assoc [ ("divide_between_two", x) ] ->
      let%map t = spec x in
      Divide_between_two t
    | _ ->
      let%map t = spec json in
      (Target t : Dsl.Recipient.damageable)
  ;;

  let duration json : (Duration.t, string) Result.t =
    let open Duration in
    match json with
    | `Assoc _ ->
      let%bind () = check_fields "duration" json [ "until_end_of_turn_or_roll" ] in
      let%map n = required json "until_end_of_turn_or_roll" int in
      Until_end_of_turn_or_roll n
    | _ ->
      match%bind symbol json with
    | "until_end_of_turn" -> Ok Until_end_of_turn
    | "until_controllers_next_turn" -> Ok Until_controllers_next_turn
    | "while_source_on_battlefield" -> Ok While_source_on_battlefield
    | "permanent" -> Ok Permanent_indefinite
    | s -> Error (sprintf "Unknown continuous duration %S" s)
  ;;

  let permission_duration json : (Dsl.Permission_duration.t, string) Result.t =
    let open Dsl.Permission_duration in
    match%bind symbol json with
    | "until_end_of_turn" -> Ok Until_end_of_turn
    | "until_end_of_next_turn" -> Ok Until_end_of_next_turn
    | "while_in_zone" -> Ok While_in_zone
    | "starting_next_turn" -> Ok Starting_next_turn
    | s -> Error (sprintf "Unknown permission duration %S" s)
  ;;

  let stack_exit json : (Cr_object.stack_exit, string) Result.t =
    let open Cr_object in
    match%bind symbol json with
    | "normal" -> Ok Normal
    | "exile_on_exit" -> Ok Exile_on_exit
    | "exile_instead_of_graveyard" -> Ok Exile_instead_of_graveyard
    | s -> Error (sprintf "Unknown stack destination %S" s)
  ;;

  let permission json : (Dsl.Core_effect.permission, string) Result.t =
    let open Dsl.Core_effect in
    match json with
    | `String "exiled_source" -> Ok Exiled_source
    | `Assoc [ ("flashback_card", obj) ] ->
      let%bind () = check_fields "flashback card" obj [ "target"; "cost" ] in
      let%bind cost = required obj "cost" text in
      let%bind mana = parse_cr_mana_cost_str cost in
      (match%bind required obj "target" target with
       | #Target.own_gy_card as target -> Ok (Flashback_card (target, mana))
       | _ -> wrong "own graveyard card")
    | `Assoc [ ("from_graveyards", x) ] ->
      let%map f = filter x in
      From_graveyards f
    | _ ->
      (match%bind target json with
       | #Target.own_gy_card as t -> Ok (Graveyard_card t)
       | _ -> wrong "own graveyard card")
  ;;

  let condition json : (Dsl.Static_condition.t, string) Result.t =
    let open Dsl.Static_condition in
    match json with
    | `String "always" -> Ok Always
    | `String "your_turn" -> Ok Your_turn
    | `String "untapped" -> Ok Untapped
    | `String "attached" -> Ok Attached
    | `String "paired" -> Ok Paired
    | `Assoc [ ("compare", `List [ left; op; right ]) ] ->
      let%bind left = value left in
      let%bind op = cmp op in
      let%map right = value right in
      Compare (left, op, right)
    | _ -> Error "Expected a static condition"
  ;;

  let test json : (Dsl.Core_effect.condition, string) Result.t =
    let open Dsl.Core_effect in
    match json with
    | `Assoc [ ("resolution_number", n) ] ->
      let%map n = int n in
      Resolution_number n
    | `String "cast_outside_hand" -> Ok Cast_outside_hand
    | `String "kicked" -> Ok Kicked
    | `String "dealt_excess_damage" -> Ok Dealt_excess_damage
    | `Assoc [ ("cast_from", x) ] ->
      let%map from = zone x in
      Cast_from from
    | `Assoc [ ("graveyard_contains", f) ] ->
      let%map f = filter f in
      Graveyard_contains f
    | `Assoc [ ("paid_with", x) ] ->
      let%map c = color x in
      Paid_with c
    | `Assoc [ ("hand_contains", f) ] ->
      let%map f = filter f in
      Hand_contains f
    | `Assoc [ ("active_opponent_with_cards", x) ] ->
      let%map n = int x in
      Active_opponent_with_cards n
    | `Assoc [ ("graveyard_target_matches", obj) ] ->
      let%bind () = check_fields "graveyard condition" obj [ "target"; "filter" ] in
      let%bind f = required obj "filter" filter in
      (match%bind required obj "target" target with
       | #Target.gy_card as spec -> Ok (Graveyard_target_matches (spec, f))
       | _ -> wrong "graveyard card")
    | _ ->
      let%map cond = condition json in
      Check cond
  ;;

  let predefined json : (Predefined_token.t, string) Result.t =
    let open Predefined_token in
    match%bind symbol json with
    | "treasure" -> Ok Treasure
    | "food" -> Ok Food
    | "clue" -> Ok Clue
    | "blood" -> Ok Blood
    | s -> Error (sprintf "Unknown predefined token %S" s)
  ;;

  let granted_ability json : (Granted_ability.t, string) Result.t =
    let open Granted_ability in
    let obj = as_object json in
    let fields keys = fields obj keys in
    match%bind kind obj with
    | "must_be_blocked" -> Result.map (fields []) ~f:(fun () -> Must_be_blocked)
    | "tap_for_spells" ->
      let%bind () = fields [ "amount"; "types" ] in
      let%bind amount = required obj "amount" int in
      let%map types =
        required obj "types" (list (enum "card type" parse_proto_card_type_opt))
      in
      Tap_for_spells { amount; types }
    | "tap_for_any_color" -> Result.map (fields []) ~f:(fun () -> Tap_for_any_color)
    | "tap_for_mana" ->
      let%bind () = fields [ "mana" ] in
      let%map symbol = required obj "mana" mana_symbol in
      Tap_for_mana symbol
    | "create_on_attack" ->
      let%bind () = fields [ "token" ] in
      let%map token = required obj "token" predefined in
      Create_on_attack token
    | "sacrifice_for_any_color" -> Result.map (fields []) ~f:(fun () -> Sacrifice_for_any_color)
    | "clue_draw" -> Result.map (fields []) ~f:(fun () -> Clue_draw)
    | "equip_zero" ->
      let%map () = fields [] in
      Equip_zero
    | "switch_power_toughness" ->
      let%map () = fields [] in
      Switch_power_toughness
    | "untap_and_modify_pt" ->
      let%bind () = fields [ "mana"; "power"; "toughness" ] in
      let%bind cost = required obj "mana" text in
      let%bind mana = parse_cr_mana_cost_str cost in
      let%bind power = required obj "power" int in
      let%map toughness = required obj "toughness" int in
      Untap_and_modify_pt { mana; power; toughness }
    | "draw_on_damage_to_player" ->
      let%bind () = fields [ "label"; "count" ] in
      let%bind label = required obj "label" text in
      let%map count = default obj "count" int 1 in
      Draw_on_damage_to_player { label; count }
    | "prevent_combat_damage_and_draw" ->
      let%bind () = fields [ "label" ] in
      let%map label = required obj "label" text in
      Prevent_combat_damage_and_draw label
    | s -> Error (sprintf "Unknown granted ability %S" s)
  ;;

  let modification json : (Dsl.Static_mod.t, string) Result.t =
    let obj = as_object json in
    let no_args mod_ =
      let%map () = fields obj [] in
      mod_
    in
    let only key parse =
      let%bind () = fields obj [ key ] in
      required obj key parse
    in
    let basic = enum "basic land type" parse_basic_land_type_opt in
    let open Dsl.Static_mod in
    match%bind kind obj with
    | "add_legendary" -> no_args Add_legendary
    | "remove_legendary" -> no_args Remove_legendary
    | "add_type" ->
      let%map t = only "type" (enum "card type" parse_proto_card_type_opt) in
      Add_type t
    | "add_subtype" ->
      let%map s = only "subtype" text in
      Add_subtype (subtype s)
    | "set_types_and_subtypes" ->
      let%bind () = fields obj [ "types"; "subtypes" ] in
      let%bind types = required obj "types" (list (enum "card type" parse_proto_card_type_opt)) in
      let%map subtypes = default obj "subtypes" (list text) [] in
      Set_types_and_subtypes { types; subtypes = List.map subtypes ~f:subtype }
    | "become_basic_land" ->
      let%map t = only "type" basic in
      Become_basic_land t
    | "add_basic_land_type" ->
      let%map t = only "type" basic in
      Add_basic_land_type t
    | "set_colors" ->
      let%map colors = only "colors" (list color) in
      Set_colors colors
    | "add_color" ->
      let%map c = only "color" color in
      Add_color c
    | "remove_all_abilities" -> no_args Remove_all_abilities
    | "add_keyword" ->
      let%map kw = only "keyword" (enum "keyword" parse_keyword_token) in
      Add_keyword kw
    | "cant_activate" -> no_args (Restrict Activate)
    | "doesnt_untap" -> no_args (Restrict Untap_step)
    | "cant_be_blocked" -> no_args (Restrict Be_blocked)
    | "cant_block" -> no_args Cant_block
    | "grant_ability" ->
      let%map ability = only "ability" granted_ability in
      Grant_ability ability
    | "switch_pt" -> no_args Switch_pt
    | ("set_base_power" | "set_base_toughness") as name ->
      let%map amount = only "value" value in
      Set_base_stat
        ((if String.equal name "set_base_power" then `Power else `Toughness), amount)
    | ("set_cda_pt" | "set_base_pt" | "modify_pt") as name ->
      let%bind () = fields obj [ "power"; "toughness" ] in
      let%bind p = required obj "power" value in
      let%map t = required obj "toughness" value in
      (match name with
       | "set_cda_pt" -> Set_cda_pt (p, t)
       | "set_base_pt" -> Set_base_pt (p, t)
       | _ -> Modify_pt (p, t))
    | s -> Error (sprintf "Unknown continuous modification %S" s)
  ;;

  let continuous_grant obj : (Continuous_grant.t, string) Result.t =
    let%bind () = fields obj [ "cond"; "filter"; "mods" ] in
    let%bind cond = default obj "cond" condition Dsl.Static_condition.Always in
    let%bind filter = required obj "filter" filter in
    let%map mods = required obj "mods" (list modification) in
    { Continuous_grant.cond; filter; mods }
  ;;

  let token_ability json : (Token_ability.t, string) Result.t =
    let open Token_ability in
    let obj = as_object json in
    match%bind kind obj with
    | "sacrifice_for_mana" ->
      let%bind () = fields obj [ "symbol" ] in
      let%map symbol = required obj "symbol" mana_symbol in
      Sacrifice_for_mana symbol
    | "treasure_mana" ->
      let%map () = fields obj [] in
      Treasure_mana
    | "triggered" ->
      let%bind () = fields obj [ "event"; "filter"; "effect"; "amount" ] in
      let%bind event = match%bind required obj "event" symbol with
        | "dies" -> Ok `Dies
        | "attacks" -> Ok `Attacks
        | "cast" -> let%map f = required obj "filter" filter in `Cast f
        | _ -> Error "Invalid token trigger event"
      in
      let%bind amount = required obj "amount" int in
      let%map instruction = match%bind required obj "effect" symbol with
        | "gain_life" -> Ok (`Gain_life amount)
        | "damage_opponents" -> Ok (`Damage_opponents amount)
        | _ -> Error "Invalid token trigger effect"
      in
      Triggered (event, instruction)
    | "search_land" ->
      let%bind () = fields obj [ "mana"; "filter"; "tapped" ] in
      let%bind cost = required obj "mana" text in
      let%bind mana = parse_cr_mana_cost_str cost in
      let%bind filter = required obj "filter" filter in
      let%map tapped = payment_bool obj "tapped" in
      Search_land { mana; filter; tapped }
    | "dies_create" ->
      let%bind () = fields obj [ "token" ] in
      let%map token = required obj "token" predefined in
      Dies_create token
    | "clue_draw" -> Result.map (fields obj []) ~f:(fun () -> Clue_draw)
    | "blood_filter" -> Result.map (fields obj []) ~f:(fun () -> Blood_filter)
    | "food_life" ->
      let%map () = fields obj [] in
      Food_life
    | "continuous_grant" ->
      let%map g = continuous_grant obj in
      Continuous_grant g
    | s -> Error (sprintf "Unknown token ability %S" s)
  ;;

  let parse_token_spec (json : Yojson.Safe.t) : (Dsl.Token_spec.t, string) Result.t =
    match json with
    | `String preset ->
      (match String.lowercase (String.strip preset) with
       | "treasure" -> Ok Dsl.Token_spec.treasure
       | "food" -> Ok Dsl.Token_spec.food
       | "clue" -> Ok Dsl.Token_spec.clue
       | "blood" -> Ok Dsl.Token_spec.blood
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
      let%bind () =
        check_fields
          "token"
          json
          [ "name"
          ; "types"
          ; "subtypes"
          ; "colors"
          ; "power"
          ; "toughness"
          ; "keywords"
          ; "tapped"
          ; "abilities"
          ]
      in
      let%bind name = default json "name" text "Token" in
      let%bind types =
        default
          json
          "types"
          (list (enum "card type" parse_proto_card_type_opt))
          [ P_card.Card_type.Creature ]
      in
      let creature = List.mem types P_card.Card_type.Creature ~equal:P_card.Card_type.equal in
      let stat key =
        let%map n = optional json key int in
        if creature then Some (Option.value n ~default:1) else n
      in
      let%bind power = stat "power" in
      let%bind toughness = stat "toughness" in
      let%bind subtypes = default json "subtypes" (list text) [] in
      let%bind colors = default json "colors" (list color) [] in
      let%bind keywords = default json "keywords" (list (enum "keyword" parse_keyword_token)) [] in
      let%bind tapped = payment_bool json "tapped" in
      let%map abilities = default json "abilities" (list token_ability) [] in
      { Dsl.Token_spec.name
      ; types
      ; subtypes = List.map subtypes ~f:subtype
      ; colors
      ; power
      ; toughness
      ; keywords
      ; tapped
      ; abilities
      }
    | _ -> Error "Token spec must be a JSON object or preset string"
  ;;

  let destination obj name : (Dsl.Movement.destination, string) Result.t =
    let open Dsl.Movement in
    match name with
    | "destroy" ->
      let%map cant_regenerate = payment_bool obj "cant_regenerate" in
      Destroy { cant_regenerate }
    | "hand" -> Ok Hand
    | "exile" -> Ok Exile
    | "sacrifice" -> Ok Sacrifice
    | _ -> Error "Expected destroy, hand, exile or sacrifice"
  ;;

  let movement obj : (Dsl.Movement.t, string) Result.t =
    let open Dsl.Movement in
    let%bind dest = required obj "destination" symbol in
    let%bind () =
      fields
        obj
        ([ "target"; "destination" ]
         @
         match dest with
         | "destroy" -> [ "cant_regenerate" ]
         | "reanimate" -> [ "tapped" ]
         | "hand" -> [ "up_to" ]
         | _ -> [])
    in
    match%bind required obj "target" Result.return with
    | `String (("source" | "source_in_graveyard" | "source_on_stack") as zone) ->
      let zone = match zone with "source" -> `Battlefield | "source_on_stack" -> `Stack | _ -> `Graveyard in
      (match dest with
       | "hand" -> Ok (Source (zone, `Hand))
       | "library_top" -> Ok (Source (zone, `Library_top))
       | "library_bottom" -> Ok (Source (zone, `Library_bottom))
       | "sacrifice" -> Ok (Source (zone, `Sacrifice))
       | "exile" -> Ok (Source (zone, `Exile))
       | _ -> Error "Invalid source destination")
    | `String "linked" ->
      (match dest with
       | "sacrifice" -> Ok (Linked `Sacrifice)
       | "exile" -> Ok (Linked `Exile)
       | "return" -> Ok (Linked `Return)
       | "library_bottom" -> Ok (Linked `Bottom)
       | _ -> Error "Invalid linked destination")
    | `String "event_permanent" ->
      let%map dest = destination obj dest in
      Event_permanent dest
    | x ->
      let%bind spec = chosen x in
      (match spec, dest with
       | (#Target.bounce as t), "bounce" -> Ok (Bounce t)
       | (#Target.permanent as t), "tuck" -> Ok (Tuck t)
       | (#Target.permanent as t), "flicker" -> Ok (Flicker t)
       | (#Target.permanent as t), _ ->
         let%map dest = destination obj dest in
         Permanent (t, dest)
       | (#Target.own_gy_card as t), "hand" ->
         let%map limit = optional obj "up_to" int in
         (match limit with Some max -> From_graveyard_up_to (t, max) | None -> From_graveyard (t, `Hand))
       | (#Target.own_gy_card as t), "library_top" -> Ok (From_graveyard (t, `Library_top))
       | (#Target.gy_permanent as target), "reanimate" ->
         let%map tapped = payment_bool obj "tapped" in
         Reanimate { target; tapped }
       | (#Target.gy_card as t), "exile" -> Ok (Exile_card t)
       | _ -> Error (sprintf "Incompatible target for %S" dest))
  ;;

  let look obj : (Dsl.Core_effect.look, string) Result.t =
    let open Dsl.Core_effect in
    let fields keys = fields obj ("action" :: keys) in
    match%bind required obj "action" symbol with
    | ("scry" | "surveil") as action ->
      let%bind () = fields [ "count" ] in
      let%map count = default obj "count" int 1 in
      if String.equal action "scry" then Scry count else Surveil count
    | ("hand" | "top_card") as action ->
      let%bind () = fields [ "target" ] in
      let%map who = required obj "target" player_target in
      if String.equal action "hand" then Hand who else Top_card who
    | "reorder_top" ->
      let%bind () = fields [ "count"; "may_shuffle" ] in
      let%bind count = required obj "count" int in
      let%map may_shuffle = payment_bool obj "may_shuffle" in
      Reorder_top { count; may_shuffle }
    | "reveal_for_battlefield" ->
      let%bind () = fields [ "target"; "count"; "filter" ] in
      let%bind target = required obj "target" player_target in
      let%bind count = required obj "count" value in
      let%map filter = required obj "filter" filter in
      Reveal_for_battlefield { target; count; filter }
    | "choose_from_top" ->
      let%bind () = fields [ "look"; "take"; "rest" ] in
      let%bind look = required obj "look" int in
      let%bind take = required obj "take" int in
      let%map rest =
        match%bind required obj "rest" symbol with
        | "graveyard" -> Ok `Graveyard
        | "bottom" -> Ok `Bottom
        | _ -> Error "Expected graveyard or bottom"
      in
      Choose_from_top { look; take; rest }
    | s -> Error (sprintf "Unknown library or hand action %S" s)
  ;;

  let control obj : (Dsl.Core_effect.control, string) Result.t =
    let open Dsl.Core_effect in
    let fields keys = fields obj ("action" :: "duration" :: "on_change" :: keys) in
    match%bind required obj "action" symbol with
    | "give" ->
      let%bind () = fields [ "target"; "to" ] in
      let%bind who = required obj "to" player_target in
      let%map target =
        match%bind required obj "target" Result.return with
        | `String "self" -> Ok `Self
        | x ->
          let%map t = permanent_target x in
          (t :> [ `Self | Target.permanent ])
      in
      Give (target, who)
    | "exchange_between" ->
      let%bind () = fields [ "target"; "other" ] in
      let%bind first = required obj "target" permanent_target in
      let%map second = required obj "other" permanent_target in
      Exchange_between (first, second)
    | ("take" | "exchange") as action ->
      let%bind () = fields [ "target" ] in
      let%map spec = required obj "target" permanent_target in
      if String.equal action "take" then Take spec else Exchange spec
    | "pass_right" ->
      let%map () = fields [] in
      Pass_right
    | _ -> Error "Invalid control change"
  ;;

  let mana_output x : (Dsl.Mana_output.t, string) Result.t =
    let open Dsl.Mana_output in
    match x with
    | `String "any_color" -> Ok Any_color
    | `Assoc [ ("split", `List [ one; two ]) ] ->
      let%bind a = color one in
      let%map b = color two in
      Split (a, b)
    | `Assoc [ ("chosen_player", sym) ] ->
      let%map m = mana_symbol sym in
      Chosen_player m
    | _ ->
      let%map m = mana_symbol x in
      Fixed m
  ;;

  let rec effect_at depth (json : Yojson.Safe.t) : (Dsl.Core_effect.t, string) Result.t =
    let open Dsl.Core_effect in
    let obj = as_object json in
    let next = effect_at (depth + 1) in
    let fields keys = fields obj keys in
    let no_args e =
      let%map () = fields [] in
      e
    in
    let who () = default obj "who" recipient Dsl.Recipient.Controller in
    let pred () = default obj "filter" filter Object_filter.Any in
    let count () = default obj "count" value (Quantity.Const 1) in
    let quantity () = default obj "amount" value (Quantity.Const 1) in
    let player_quantity key make =
      let%bind () = fields [ "who"; key ] in
      let%bind who = who () in
      let%map n = default obj key value (Quantity.Const 1) in
      make who n
    in
    if depth > 8
    then Error "Effect exceeds maximum nesting depth"
    else (
      match%bind kind obj with
      | "nop" -> no_args Nop
      | "require_target" ->
        let%bind () = fields [ "target" ] in
        let%map t = required obj "target" chosen in
        Require_target t
      | "sequence" ->
        let%bind () = fields [ "effects" ] in
        let%map effects = required obj "effects" (list next) in
        Sequence effects
      | "may" ->
        let%bind () = fields [ "effect" ] in
        let%map body = required obj "effect" next in
        May body
      | "reflexive_sacrifice" ->
        let%bind () = fields [ "filter"; "count"; "label"; "body" ] in
        let%bind filter = required obj "filter" filter in
        let%bind count = required obj "count" (function
          | `String "x" -> Ok `X
          | `Int n when n > 0 -> Ok (`Fixed n)
          | _ -> Error "Expected a positive count or x") in
        let%bind label = required obj "label" text in
        let%map body = required obj "body" next in
        Reflexive_sacrifice { filter; count; label; body }
      | "up_to_one_target" ->
        let%bind () = fields [ "chosen"; "declined"; "labels" ] in
        let%bind chosen = required obj "chosen" next in
        let%bind declined = default obj "declined" next Nop in
        let%map labels =
          optional obj "labels" (function
            | `List [ `String header; `String yes; `String no ] -> Ok (header, yes, no)
            | _ -> Error "Expected a header and two option labels")
        in
        Up_to_one_target { chosen; declined; labels }
      | "if" ->
        let%bind () = fields [ "cond"; "then"; "else" ] in
        let%bind cond = required obj "cond" test in
        let%bind then_ = required obj "then" next in
        let%map else_ = default obj "else" next Nop in
        If { cond; then_; else_ }
      | "choose_in_turn" ->
        let%bind () = fields [ "who"; "header"; "choices" ] in
        let%bind who = who () in
        let%bind header = required obj "header" text in
        let parse choice =
          let%bind () = check_fields "choice" choice [ "label"; "effect" ] in
          let%bind label = required choice "label" text in
          let%map body = required choice "effect" next in
          label, body
        in
        let%map choices = required obj "choices" (list parse) in
        Choose_in_turn { who; header; choices }
      | "modal" ->
        let%bind () = fields [ "header"; "min_choices"; "max_choices"; "modes" ] in
        let%bind header = default obj "header" text "Choose a mode" in
        let%bind min_choices = default obj "min_choices" int 1 in
        let%bind max_choices = default obj "max_choices" int 1 in
        let parse mode =
          let%bind () = check_fields "mode" mode [ "label"; "effect" ] in
          let%bind label = required mode "label" text in
          let%map body = required mode "effect" next in
          label, body
        in
        let%map modes = required obj "modes" (list parse) in
        Modal { header; min_choices; max_choices; modes; presentation = `Printed }
      | "draw" -> player_quantity "count" (fun who n -> Draw (who, n))
      | "mill" -> player_quantity "count" (fun who n -> Mill (who, n))
      | "gain_life" -> player_quantity "amount" (fun who n -> Gain_life (who, n))
      | "lose_life" -> player_quantity "amount" (fun who n -> Lose_life (who, n))
      | ("discard" | "sacrifice_choice") as name ->
        let%bind () = fields [ "who"; "filter"; "count" ] in
        let%bind who = who () in
        let%bind filter = pred () in
        let%map count = count () in
        if String.equal name "discard"
        then Discard { who; count; filter }
        else Sacrifice_choice { who; filter; count }
      | "deal_damage" ->
        let%bind () = fields [ "target"; "amount" ] in
        let%bind target = required obj "target" damageable in
        let%map amount = quantity () in
        Deal_damage (target, amount)
      | "deal_damage_each" ->
        let%bind () = fields [ "players"; "objects"; "amount" ] in
        let%bind players = optional obj "players" recipient in
        let%bind objects = optional obj "objects" filter in
        let%map amount = quantity () in
        Deal_damage_each { players; objects; amount }
      | "exile_top" ->
        let%bind () = fields [ "who"; "count"; "until" ] in
        let%bind who = who () in
        (match json_field obj "until", json_field obj "count" with
         | Some raw, None ->
           let%map f = filter raw in
           Move_object (Exile_top (who, `Until f))
         | None, Some _ ->
           let%map q = count () in
           Move_object (Exile_top (who, `Count q))
         | _ -> Error "Exile top requires count or until")
      | "open_attraction" -> no_args (Move_object Open_attraction)
      | "random_discard" -> no_args (Move_object (Random_card `Discard))
      | "random_graveyard_to_hand" ->
        no_args (Move_object (Random_card `Graveyard_to_hand))
      | "move_object" ->
        let%map m = movement obj in
        Move_object m
      | "move_matching" ->
        let%bind dest = required obj "destination" symbol in
        let%bind () =
          fields
            ([ "filter"; "from_zone"; "destination" ]
             @ if String.equal dest "destroy" then [ "cant_regenerate" ] else [])
        in
        let%bind from_zone =
          default
            obj
            "from_zone"
            (function
              | `String "battlefield" -> Ok `Battlefield
              | `String "previous_cards" -> Ok `Previous_cards
              | `Assoc [ ("graveyards", x) ] ->
                let%map p = recipient x in
                `Graveyards p
              | _ -> Error "Expected battlefield or graveyards")
            `Battlefield
        in
        let%bind filter = required obj "filter" filter in
        let%map destination = destination obj dest in
        Move_matching { from_zone; filter; destination }
      | "choose_cards" ->
        let%bind () =
          fields [ "who"; "from_zone"; "filter"; "min"; "max"; "destination"; "prompt"; "decline" ]
        in
        let%bind who = who () in
        let%bind from_zone =
          match%bind required obj "from_zone" symbol with
          | "battlefield" -> Ok `Battlefield
          | "hand" -> Ok `Hand
          | "hand_or_graveyard" -> Ok `Hand_or_graveyard
          | "wishboard" -> Ok `Wishboard
          | _ -> Error "Invalid source zone"
        in
        let%bind destination =
          match%bind required obj "destination" symbol with
          | "battlefield" -> Ok `Battlefield
          | "hand" -> Ok `Hand
          | "library_top" -> Ok `Library_top
          | "library_bottom" -> Ok `Library_bottom
          | "discard" -> Ok `Discard
          | "sacrifice" -> Ok `Sacrifice
          | _ -> Error "Invalid card destination"
        in
        let%bind filter = pred () in
        let%bind min = default obj "min" int 0 in
        let%bind max = optional obj "max" int in
        let%bind decline = optional obj "decline" text in
        let%map prompt = default obj "prompt" text "Choose cards" in
        Choose_cards { who; from_zone; filter; min; max; destination; prompt; decline }
      | "counter_spell" ->
        let%bind () = fields [ "target"; "unless_pay" ] in
        let%bind target =
          match%bind required obj "target" target with
          | #Target.spell as t -> Ok (t :> [ `Event_stack_item | Target.spell ])
          | _ -> wrong "spell"
        in
        let%map unless_pay = optional obj "unless_pay" value in
        Counter_spell { target; unless_pay }
      | ("create_token" | "create_tokens" | "create_legendary_token" | "investigate") as
        op ->
        let%bind tokens =
          match op with
          | "investigate" ->
            let%map () = fields [ "who"; "count" ] in
            `Investigate
          | "create_tokens" ->
            let%bind () = fields [ "tokens"; "who"; "count" ] in
            let%map tokens = required obj "tokens" (list parse_token_spec) in
            `Batch tokens
          | _ ->
            let%bind () = fields [ "token"; "who"; "count" ] in
            let%map token = required obj "token" parse_token_spec in
            if String.equal op "create_legendary_token"
            then `Legendary token
            else `Batch [ token ]
        in
        let%bind who = who () in
        let%map count = count () in
        Create_token { who; tokens; count }
      | "copy_onto_others" ->
        let%bind () =
          fields [ "target"; "filter"; "duration"; "nonlegendary"; "base_pt" ]
        in
        let%bind target = required obj "target" permanent_target in
        let%bind filter = pred () in
        let%bind duration = required obj "duration" duration in
        let%bind nonlegendary = payment_bool obj "nonlegendary" in
        let%map base_pt =
          optional obj "base_pt" (function
            | `List [ `Int p; `Int t ] -> Ok (p, t)
            | _ -> Error "Expected [power, toughness]")
        in
        Create_copy
          { who = Controller
          ; copy = `Onto_others (target, filter, duration)
          ; tapped = false
          ; nonlegendary
          ; base_pt
          }
      | "create_copy" ->
        let%bind () = fields [ "base_pt"; "who"; "target"; "tapped"; "nonlegendary"; "attacking_other_opponents" ] in
        let%bind target = optional obj "target" permanent_target in
        let%bind attacking = payment_bool obj "attacking_other_opponents" in
        let%bind copy =
          match target, attacking with
          | None, false -> Ok `Source
          | None, true -> Ok `Attacking_other_opponents
          | Some _, true -> Error "Attacking copies must copy the source"
          | Some t, false -> Ok (t :> [ `Source | `Attacking_other_opponents | Target.permanent ])
        in
        let%bind tapped = payment_bool obj "tapped" in
        let%bind nonlegendary = payment_bool obj "nonlegendary" in
        let%bind who = who () in
        let%map base_pt =
          optional obj "base_pt" (function
            | `List [ `Int p; `Int t ] -> Ok (p, t)
            | _ -> Error "Expected [power, toughness]")
        in
        Create_copy
          { who
          ; copy :> [ `Source
                    | `Attacking_other_opponents
                    | Target.permanent
                    | `Onto_others of Target.permanent * Object_filter.t * Duration.t
                    ]
          ; nonlegendary
          ; tapped
          ; base_pt
          }
      | "search_library" ->
        let%bind () =
          fields
            [ "who"
            ; "filter"
            ; "to_zone"
            ; "to_top"
            ; "tapped"
            ; "count"
            ; "reveal"
            ; "optional"
            ; "shuffle"
            ; "by_controller"
            ]
        in
        let%bind who = who () in
        let%bind filter = pred () in
        let%bind to_zone = required obj "to_zone" zone in
        let%bind count = default obj "count" int 1 in
        let%bind to_top = payment_bool obj "to_top" in
        let%bind tapped = payment_bool obj "tapped" in
        let%bind reveal = payment_bool obj "reveal" in
        let%bind optional = payment_bool obj "optional" in
        let%bind by_controller = payment_bool obj "by_controller" in
        let%map shuffle = default obj "shuffle" (function `Bool b -> Ok b | _ -> Error "Expected shuffle boolean") true in
        Search_library { who; filter; to_zone; to_top; tapped; count; reveal; optional; shuffle; by_controller }
      | "exile_impulse" ->
        let%bind () = fields [ "count"; "duration"; "free_cast" ] in
        let%bind count = required obj "count" value in
        let%bind duration = optional obj "duration" permission_duration in
        let%map free_cast = payment_bool obj "free_cast" in
        Exile_impulse { count; duration; free_cast }
      | "grant_play_permission" ->
        let%bind () = fields [ "cards"; "lands"; "duration"; "free_cast"; "stack_exit" ] in
        let%bind cards = required obj "cards" permission in
        let%bind lands = payment_bool obj "lands" in
        let%bind duration = required obj "duration" permission_duration in
        let%bind free_cast = payment_bool obj "free_cast" in
        let%map stack_exit = default obj "stack_exit" stack_exit Cr_object.Normal in
        Grant_play_permission { cards; lands; duration; free_cast; stack_exit }
      | "copy_spell" ->
        let%bind () = fields [ "spell"; "count" ] in
        let%bind spell = required obj "spell" (function
          | `String "event_spell" -> Ok `Event_spell
          | `String "controlled_stack" -> Ok `Controlled_stack
          | json ->
            (match%bind target json with
             | `Spell f -> Ok (`Spell f)
             | _ -> wrong "spell")) in
        let%map count = default obj "count" value (Quantity.Const 1) in
        Copy_spell { spell; count }
      | "cast_now" ->
        let%bind () = fields [ "from_zone"; "filter"; "cost"; "put_lands" ] in
        let%bind from_zone =
          match%bind required obj "from_zone" symbol with
          | "hand" -> Ok `Hand
          | "reveal_top" -> Ok `Reveal_top
          | "copies_of_previous" -> Ok `Copies_of_previous
          | "copies_of_linked" -> Ok `Copies_of_linked
          | "hand_sharing_type" -> Ok `Hand_sharing_type
          | "source_in_exile" -> Ok `Source_in_exile
          | "last_exiled" -> Ok `Last_exiled
          | "last_exiled_bottom_rest" -> Ok `Last_exiled_bottom_rest
          | _ -> Error "Unknown cast permission"
        in
        let%bind filter = required obj "filter" filter in
        let%bind cost = required obj "cost" (fun json ->
          let%bind text = text json in parse_cr_mana_cost_str text) in
        let%map put_lands = payment_bool obj "put_lands" in
        Cast_now { from_zone; filter; cost; put_lands }
      | "schedule_delayed_trigger" ->
        let%bind () =
          fields
            [ "step"
            ; "link_zone"
            ; "event_links"
            ; "if_links_remain"
            ; "visit_chosen"
            ; "next_cast_this_turn"
            ; "tapped_for_mana_this_turn"
            ; "combat_damage_this_combat"
            ; "attacks_until_next_turn"
            ; "whose"
            ; "controller"
            ; "source_zone"
            ; "label"
            ; "body"
            ]
        in
        let%bind phase = optional obj "step" step in
        let%bind attacks = optional obj "attacks_until_next_turn" (fun a ->
          let%bind () = check_fields "attacks" a [ "include_planeswalkers" ] in
          payment_bool a "include_planeswalkers") in
        let%bind event =
          let%bind cast = optional obj "next_cast_this_turn" filter in
          let%bind mana = optional obj "tapped_for_mana_this_turn" filter in
          let%bind damage = optional obj "combat_damage_this_combat" filter in
          let%bind link_zone = optional obj "link_zone" zone in
          let%bind event_links = payment_bool obj "event_links" in
          let%bind if_links_remain = payment_bool obj "if_links_remain" in
          let%bind links =
            match event_links, if_links_remain, link_zone with
            | true, true, _ -> Error "Choose event links or conditional previous links"
            | true, false, None | false, true, None -> Error "Card links need a link zone"
            | true, false, Some _ -> Ok `Event
            | false, true, Some _ -> Ok `Previous_if_present
            | false, false, _ -> Ok `Previous
          in
          let%bind visit =
            optional obj "visit_chosen" (fun x ->
              let%bind () = check_fields "visit_chosen" x [ "filter"; "counter" ] in
              let%bind f = required x "filter" filter in
              let%map k = required x "counter" counter in
              Visit_chosen (f, k))
          in
          let%bind step_event =
            match phase, link_zone with
            | Some s, Some zone -> Ok (Some (Linked_step (s, zone, links)))
            | Some s, None -> Ok (Some (Step s))
            | None, Some _ -> Error "A linked card event needs a step"
            | None, None -> Ok None
          in
          match
            List.filter_opt
              [ step_event
              ; visit
              ; Option.map attacks ~f:(fun include_planeswalkers ->
                  Attacks_until_next_turn { include_planeswalkers })
              ; Option.map cast ~f:(fun f -> Next_cast_this_turn f)
              ; Option.map mana ~f:(fun f -> Tapped_for_mana_this_turn f)
              ; Option.map damage ~f:(fun f -> Combat_damage_this_combat (`Creature f))
              ]
          with
          | [ event ] -> Ok event
          | _ -> Error "Supply exactly one delayed event"
        in
        let%bind whose = required obj "whose" player in
        let%bind controller = default obj "controller" recipient Dsl.Recipient.Controller in
        let%bind source_zone = optional obj "source_zone" zone in
        let%bind label = required obj "label" text in
        let%map body = required obj "body" next in
        Schedule_delayed_trigger { event; whose; controller; source_zone; label; body }
      | "add_counters" ->
        let%bind () = fields [ "target"; "counter"; "count" ] in
        let%bind target = required obj "target" objects in
        let%bind kind = required obj "counter" counter in
        let%map count = count () in
        Counters (On_permanents (target, kind), count)
      | "source_counters" ->
        let%bind () = fields [ "zone"; "counter"; "count" ] in
        let%bind zone = required obj "zone" zone in
        let%bind kind = required obj "counter" counter in
        let%map count = count () in
        Counters (On_source (zone, kind), count)
      | "add_player_counters" ->
        let%bind () = fields [ "who"; "counter"; "count" ] in
        let%bind who = who () in
        let%bind kind =
          match%bind required obj "counter" symbol with
          | "experience" -> Ok `Experience
          | "rad" -> Ok `Rad
          | "ticket" -> Ok `Ticket
          | _ -> Error "Invalid player counter"
        in
        let%map count = count () in
        Counters (On_player (who, kind), count)
      | "tap_or_untap" | "set_status" ->
        let%bind () = fields [ "target"; "action"; "up_to"; "threshold" ] in
        let%bind target = required obj "target" objects in
        let%bind action =
          match%bind required obj "action" symbol with
          | "tap" -> Ok `Tap
          | "untap" -> Ok `Untap
          | "prepare" -> Ok `Prepare
          | "unprepare" -> Ok `Unprepare
          | "gain_level" -> Ok `Gain_level
          | "phase_until_visit" ->
            let%map n = required obj "threshold" int in
            `Phase_until_visit n
          | "choose_tap_state" -> Ok `Choose_tap_state
          | "remove_from_combat_and_untap" -> Ok `Remove_from_combat_and_untap
          | _ -> Error "Unknown status action"
        in
        let%bind () =
          match action, json_field obj "threshold" with
          | `Phase_until_visit _, _ | _, None -> Ok ()
          | _ -> Error "threshold applies only to phase_until_visit"
        in
        let%map up_to = optional obj "up_to" int in
        Set_status { target; action; up_to }
      | "apply_continuous" ->
        let%bind () = fields [ "target"; "mods"; "duration" ] in
        let%bind target = required obj "target" objects in
        let%bind mods = required obj "mods" (list modification) in
        let%map duration = required obj "duration" duration in
        Apply_continuous { target; mods; duration }
      | "change_control" ->
        let%bind control = control obj in
        let%bind duration = required obj "duration" duration in
        let%map on_change =
          optional obj "on_change" (function
            | `Assoc [ ("resolve", body) ] ->
              let%map body = next body in
              `Resolve body
            | `Assoc [ ("trigger", obj) ] ->
              let%bind () = check_fields "trigger" obj [ "label"; "body" ] in
              let%bind label = required obj "label" text in
              let%map body = required obj "body" next in
              `Trigger (label, body)
            | _ -> Error "Expected resolve or trigger after a control change")
        in
        Change_control { control; duration; on_change }
      | "attach_self" ->
        let%bind () = fields [ "action" ] in
        (match%bind required obj "action" symbol with
         | "equip" -> Ok (Attach_self `Equip)
         | "reconfigure" -> Ok (Attach_self `Reconfigure)
         | _ -> Error "Unknown attachment action")
      | "add_mana" ->
        let%bind () = fields [ "mana"; "amount"; "retention" ] in
        let%bind mana = required obj "mana" mana_output in
        let%bind amount = quantity () in
        let%map retention =
          match%bind default obj "retention" symbol "until_step_end" with
          | "until_step_end" -> Ok Mana_pool.Until_step_end
          | "until_turn_end" -> Ok Until_turn_end
          | _ -> Error "Invalid mana retention"
        in
        Add_mana { mana; amount; retention }
      | "additional_land_drops" ->
        let%bind () = fields [ "count" ] in
        let%map count = default obj "count" int 1 in
        Extra (`Land_plays count)
      | "prevent_damage" ->
        let%bind () = fields [ "scope" ] in
        (match%bind required obj "scope" symbol with
         | "all_combat" -> Ok (Prevent `All_combat)
         | _ -> Error "Expected all_combat")
      | "prevent_life_gain" ->
        let%bind () = fields [ "player" ] in
        let%map p = required obj "player" player in
        Prevent (`Life_gain p)
      | "extra_turn" ->
        let%bind () = fields [ "who" ] in
        let%map p = who () in
        Extra (`Turn p)
      | "after_first_combat" ->
        let%bind () = fields [ "label"; "body" ] in
        let%bind label = required obj "label" text in
        let%map body = required obj "body" next in
        Extra (`After_first_combat (label, body))
      | "extra_combat" -> no_args (Extra `Combat)
      | "grant_next_cast_keyword" ->
        let%bind () = fields [ "keyword" ] in
        let%map keyword = cast_keyword obj in
        Grant_next_cast_keyword keyword
      | "win_game" ->
        let%bind () = fields [ "who" ] in
        let%map p = who () in
        Win_game p
      | "roll_die" ->
        let%bind () = fields [ "sides" ] in
        let%map sides = required obj "sides" int in
        Randomize (`Die sides)
      | "roll_to_visit" -> no_args (Randomize `Visit)
      | "next_roll_ignore" ->
        let%bind () = fields [ "who" ] in
        let%map p = who () in
        Randomize (`Next_ignore p)
      | "flip_coin" -> no_args (Randomize `Coin)
      | "set_max_hand_size" ->
        let%bind () = fields [ "limit"; "emblem" ] in
        let%bind limit = optional obj "limit" int in
        let%map emblem = payment_bool obj "emblem" in
        Player_rule (`Max_hand_size (limit, emblem))
      | "ring_tempts" -> no_args (Player_rule `Ring_tempts)
      | "look_at" ->
        let%map look = look obj in
        Look_at look
      | "shuffle" -> no_args (Randomize `Shuffle)
      | "redirect" -> no_args (Redirect `Single)
      | "choose_new_targets" -> no_args (Redirect `Any)
      | "pair" -> no_args (Pair `Another)
      | "transform" ->
        let%bind () = fields [ "action" ] in
        (match%bind required obj "action" symbol with
         | "in_place" -> Ok (Transform `In_place)
         | "exile_return" -> Ok (Transform `Exile_return)
         | "return_front" -> Ok (Transform `Return_front)
         | _ -> Error "Invalid transform action")
      | s -> Error (sprintf "Unknown effect kind %S" s))
  ;;

  let parse_effect = effect_at 0

  let parse_static json : (Dsl.Static_def.t, string) Result.t =
    let open Dsl.Static_def in
    let obj = as_object json in
    let fields keys = fields obj keys in
    let no_args st =
      let%map () = fields [] in
      st
    in
    let condition () = default obj "cond" condition Dsl.Static_condition.Always in
    let applies_to () = default obj "applies_to" player Player_rel.You in
    let pred () = required obj "filter" filter in
    let filtered make =
      let%bind () = fields [ "filter" ] in
      let%map f = pred () in
      make f
    in
    match%bind kind obj with
    | "continuous_grant" ->
      let%map grant = continuous_grant obj in
      Continuous_grant grant
    | "cost_modifier" ->
      let%bind () = fields [ "filter"; "delta"; "applies_to" ] in
      let%bind filter = pred () in
      let%bind delta = required obj "delta" value in
      let%map applies_to = applies_to () in
      Cost_modifier { filter; delta; applies_to }
    | "grant_cast_keyword" ->
      let keyword = json_string_opt obj "keyword" in
      let extras =
        match keyword with
        | Some "cascade" -> [ "from_zone" ]
        | Some "casualty" -> [ "power" ]
        | _ -> []
      in
      let%bind () = fields ([ "filter"; "keyword"; "applies_to" ] @ extras) in
      let%bind filter = pred () in
      let%bind applies_to = applies_to () in
      let%map keyword =
        match keyword with
        | Some "storm" -> Ok `Storm
        | Some "cascade" ->
          let%map from_zone = optional obj "from_zone" zone in
          `Cascade from_zone
        | Some "casualty" ->
          let%map n = required obj "power" int in
          `Casualty n
        | _ -> cast_keyword obj
      in
      Grant_cast_keyword { filter; keyword; applies_to }
    | "enters_tapped" -> filtered (fun f -> Entry (Tapped f))
    | "enters_untapped" -> filtered (fun f -> Entry (Untapped f))
    | "enters_prepared" -> no_args (Entry Prepared)
    | "additional_spell_triggers" -> filtered (fun f -> Additional_spell_triggers f)
    | "opening_hand_battlefield" -> no_args Opening_hand_battlefield
    | "spend_as_any_color" -> no_args (Mana_rule `Spend_as_any_color)
    | "retain_mana" ->
      let%bind () = fields [ "mana" ] in
      let%map mana = required obj "mana" mana_symbol in
      Mana_rule (`Retain mana)
    | "additional_copies" ->
      let%bind () = fields [ "count" ] in
      let%map n = default obj "count" int 1 in
      Replace (`Additional_copies n)
    | "cant_be_countered" -> filtered (fun f -> Cant_be_countered f)
    | "untap_on_others_steps" -> filtered (fun f -> Untap_on_others_steps f)
    | "choose_on_entry" ->
      let%bind () = fields [ "choices" ] in
      let%map choices = required obj "choices" (list text) in
      Entry (Choose choices)
    | "max_hand_size" ->
      let%bind () = fields [ "applies_to"; "limit" ] in
      let%bind applies_to = applies_to () in
      let%map limit = optional obj "limit" int in
      Max_hand_size { applies_to; limit }
    | "look_at_library_top" ->
      let%bind () = fields [ "public" ] in
      let%map public = payment_bool obj "public" in
      Look_at_library_top { public }
    | "play_from_top" ->
      let%bind () = fields [ "cond"; "filter"; "lands"; "pay_life" ] in
      let%bind cond = condition () in
      let%bind filter = pred () in
      let%bind lands = payment_bool obj "lands" in
      let%map pay_life = payment_bool obj "pay_life" in
      Play_from_top { cond; filter; lands; pay_life }
    | "attack_tax" ->
      let%bind () = fields [ "amount"; "planeswalkers" ] in
      let%bind amount = required obj "amount" value in
      let%map planeswalkers = payment_bool obj "planeswalkers" in
      Attack_tax { amount; planeswalkers }
    | "channel_reduction" ->
      let%bind () = fields [ "amount" ] in
      let%map amount = required obj "amount" value in
      Channel_reduction amount
    | "enters_with_counters" ->
      let%bind () = fields [ "counter"; "count" ] in
      let%bind kind = required obj "counter" counter in
      let%map count = required obj "count" value in
      Entry (Counters (kind, count))
    | "additional_land_drops" ->
      let%bind () = fields [ "count" ] in
      let%map n = default obj "count" int 1 in
      Additional_land_drops n
    | "saga_chapters" ->
      let%bind () = fields [ "chapters" ] in
      let%map chapters = required obj "chapters" (list parse_effect) in
      Saga_chapters chapters
    | "must_attack" -> no_args (Combat_requirement `Attack)
    | "must_block" -> no_args (Combat_requirement `Block)
    | "must_be_blocked" -> no_args (Combat_requirement `Be_blocked)
    | "activation_cost_modifier" ->
      let%bind () = fields [ "filter"; "reduction"; "minimum" ] in
      let%bind filter = pred () in
      let%bind reduction = required obj "reduction" value in
      let%map minimum = default obj "minimum" int 0 in
      Activation_cost_modifier { filter; reduction; minimum }
    | "replace_tokens" ->
      let%bind () = fields [ "subtypes"; "instead" ] in
      let%bind names = required obj "subtypes" (list text) in
      let%map instead = required obj "instead" (list parse_token_spec) in
      Replace_tokens { subtypes = List.map names ~f:subtype; instead }
    | "sacrifice_when_unattached" -> no_args Sacrifice_when_unattached
    | "extra_modes_with_commander" -> no_args Extra_modes_with_commander
    | ("roll_base_pt" | "exchange_base_pt") as kind ->
      let%bind () = fields [ "sides" ] in
      let%map sides = required obj "sides" int in
      if String.equal kind "roll_base_pt"
      then Entry (Roll_base_pt sides)
      else Replace (`Exchange_base_pt sides)
    | "ignore_lowest" -> no_args (Replace `Ignore_lowest)
    | "reroll" ->
      let%bind () = fields [ "cost" ] in
      let%bind cost = required obj "cost" text in
      let%map mana = parse_cr_mana_cost_str cost in
      Replace (`Reroll mana)
    | "double_own_life_gain" -> no_args (Replace `Double_life_gain)
    | "skip_opp_extra_turns" -> no_args Skip_opp_extra_turns
    | "doesnt_untap_in_untap_step" -> no_args Doesnt_untap_in_untap_step
    | "enters_under_opp_control" -> no_args (Entry Under_opponent_control)
    | "replace_graveyard_with_exile" -> no_args Replace_graveyard_with_exile
    | s -> Error (sprintf "Unknown static kind %S" s)
  ;;
end

let parse_body json =
  Result.map (Instruction.parse_effect json) ~f:(fun body -> Dsl.Effect.Core body)
;;

let parse_trigger (obj : Yojson.Safe.t) : (Dsl.Trigger_def.t, string) Result.t =
  let open Result.Let_syntax in
  let%bind event =
    match json_field obj "event" with
    | None -> Error "trigger missing 'event'"
    | Some event -> Selector.event event
  in
  let label = json_string_opt obj "label" |> Option.value ~default:"Triggered ability" in
  let%bind () =
    check_fields
      "trigger"
      obj
      [ "event"
      ; "label"
      ; "effect"
      ; "once_per_turn"
      ; "requires_untapped"
      ; "condition"
      ; "optional_payment"
      ]
  in
  let%bind body =
    match json_field obj "effect" with
    | None -> Error "trigger missing 'effect'"
    | Some ej -> parse_body ej
  in
  let once_per_turn = json_bool_opt obj "once_per_turn" |> Option.value ~default:false in
  let requires_untapped = json_bool_opt obj "requires_untapped" |> Option.value ~default:false in
  let%bind condition =
    match json_field obj "condition" with
    | None | Some `Null | Some (`String ("always" | "Always" | "")) -> Ok Dsl.Trigger_condition.Always
    | Some (`Assoc [ ("enabled", cond) ]) ->
      let%map cond = Instruction.condition cond in
      Dsl.Trigger_condition.Enabled cond
    | Some (`Assoc [ ("check", cond) ]) ->
      let%map cond = Instruction.condition cond in
      Dsl.Trigger_condition.Check cond
    | Some (`String "controllers_turn") -> Ok Dsl.Trigger_condition.Controllers_turn
    | Some (`String "controller_attacked") -> Ok Dsl.Trigger_condition.Controller_attacked
    | Some (`String "controller_cast_creature_and_noncreature") ->
      Ok Dsl.Trigger_condition.Controller_cast_creature_and_noncreature
    | Some (`String "greater_power_or_toughness") -> Ok Dsl.Trigger_condition.Greater_power_or_toughness
    | Some (`String ("opp_lost_at_least_2_life_this_turn" | "Opp_lost_at_least_2_life_this_turn")) ->
      Ok Dsl.Trigger_condition.Opp_lost_at_least_2_life_this_turn
    | Some (`Assoc _ as cobj) ->
      (match json_string_opt cobj "kind" |> Option.map ~f:String.lowercase with
       | Some "controller_sacrificed" ->
         let%bind () = check_fields "controller_sacrificed" cobj [ "kind"; "subtype"; "count" ] in
         let%bind subtype = Selector.required cobj "subtype" Selector.text in
         let%map n = Selector.default cobj "count" Selector.int 1 in
         Dsl.Trigger_condition.Controller_sacrificed (Selector.subtype subtype, n)
       | Some "chosen_mode" ->
         let%bind () = check_fields "chosen_mode" cobj [ "kind"; "index" ] in
         let%map n = Selector.required cobj "index" Selector.int in
         Dsl.Trigger_condition.Chosen_mode n
       | Some "self_has_at_least_counters" ->
         let ck =
           json_string_opt cobj "counter" |> Option.value ~default:"plus_one" |> parse_counter_kind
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
       | Some "affected_player_may_pay_life_to_prevent" ->
         generic (fun n -> Dsl.Trigger_payment.Affected_player_may_pay_life_to_prevent n)
       | Some "affected_player_may_pay_to_prevent" ->
         generic (fun n -> Dsl.Trigger_payment.Affected_player_may_pay_to_prevent n)
       | Some "controller_may_pay_to_resolve" ->
         generic (fun n -> Dsl.Trigger_payment.Controller_may_pay_mana_to_resolve
           (Cr_types.Cr_mana_cost.make ~generic:n []))
       | Some "controller_may_pay_mana_to_resolve" ->
         let%bind () = check_fields "optional_payment" pobj [ "kind"; "mana" ] in
         let%bind cost = Selector.required pobj "mana" Selector.text in
         let%map mana = parse_cr_mana_cost_str cost in
         Some (Dsl.Trigger_payment.Controller_may_pay_mana_to_resolve mana)
       | Some "controller_may_pay_life_to_resolve" ->
         let%bind () = check_fields "optional_payment" pobj [ "kind"; "amount" ] in
         let%map q = Selector.required pobj "amount" Instruction.value in
         Some (Dsl.Trigger_payment.Controller_may_pay_life_to_resolve q)
       | Some "controller_may_pay_hybrid_to_resolve" ->
         let%bind () = check_fields "optional_payment" pobj [ "kind"; "c1"; "c2" ] in
         (match
            ( Option.bind (json_string_opt pobj "c1") ~f:parse_proto_color_opt
            , Option.bind (json_string_opt pobj "c2") ~f:parse_proto_color_opt )
          with
          | Some c1, Some c2 when not (P_card.Color.equal c1 c2) ->
            Ok (Some (Dsl.Trigger_payment.Controller_may_pay_mana_to_resolve
              (Cr_types.Cr_mana_cost.make ~hybrid:[ c1, c2 ] [])))
          | _ -> Error "controller_may_pay_hybrid_to_resolve requires two distinct colors")
       | Some other -> Error (sprintf "Unknown optional_payment kind %S" other)
       | None -> Error "optional_payment missing 'kind'")
    | Some _ -> Error "optional_payment must be an object or null"
  in
  { Dsl.Trigger_def.event; label; body; once_per_turn; requires_untapped; condition; optional_payment }
;;

let parse_activated (obj : Yojson.Safe.t) : (Dsl.Activated_ability_def.t, string) Result.t =
  let open Result.Let_syntax in
  let label = json_string_opt obj "label" |> Option.value ~default:"Activated ability" in
  let cost_json = Option.value (json_field obj "cost") ~default:(`Assoc []) in
  let%bind () =
    check_fields
      "activation cost"
      cost_json
      [ "mana"
      ; "tap_self"
      ; "sacrifice_self"
      ; "sacrifice_artifacts"
      ; "untap_self"
      ; "tap_attached"
      ; "tap_matching"
      ; "crew"
      ; "add_loyalty"
      ; "requires"
      ; "sacrifice_nonlands"
      ; "sacrifice_creatures"
      ; "pay_life"
      ; "pay_commander_colors_life"
      ; "discard_card"
      ; "exile_gy_cards"
      ; "exile_gy_filter"
      ; "remove_counters"
      ; "sacrifice_token_named"
      ; "sacrifice_matching"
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
        | Some (`String s) when not (String.is_empty (String.strip s)) -> Ok (parse_counter_kind s)
        | Some _ -> Error "remove_counters.counter must be a nonempty string"
      in
      let%map n = payment_int rc "count" ~default:1 in
      Some (kind, n)
  in
  let%bind sacrifice_matching =
    match json_field cost_json "sacrifice_matching" with
    | None | Some `Null -> Ok None
    | Some (`Assoc fields as group) when List.Assoc.mem fields "filter" ~equal:String.equal ->
      let%bind () = check_fields "sacrifice" group [ "filter"; "count"; "different_names" ] in
      let%bind filter = Selector.required group "filter" Selector.filter in
      let%bind count =
        match json_field group "count" with
        | Some (`String ("x" | "X")) -> Ok `X
        | _ ->
          let%map n = payment_int group "count" ~default:1 in
          `Fixed n
      in
      let%map different_names = payment_bool group "different_names" in
      Dsl.Activation_cost.sacrifice ~count ~different_names filter
    | Some predicate ->
      let%map filter = Selector.filter predicate in
      Dsl.Activation_cost.sacrifice filter
  in
  let%bind sacrifice_token_named =
    match json_field cost_json "sacrifice_token_named" with
    | None | Some `Null -> Ok None
    | Some (`String s) when not (String.is_empty (String.strip s)) -> Ok (Some (String.strip s))
    | Some _ -> Error "sacrifice_token_named must be a nonempty string"
  in
  let%bind tap_self = payment_bool cost_json "tap_self" in
  let%bind untap_self = payment_bool cost_json "untap_self" in
  let%bind tap_attached = Selector.optional cost_json "tap_attached" Selector.filter in
  let%bind tap_matching = Selector.optional cost_json "tap_matching" Selector.filter in
  let%bind crew = Selector.optional cost_json "crew" Selector.int in
  let%bind add_loyalty = payment_int cost_json "add_loyalty" ~default:0 in
  let%bind requires =
    Selector.default cost_json "requires" Instruction.condition Dsl.Static_condition.Always
  in
  let%bind sacrifice_self = payment_bool cost_json "sacrifice_self" in
  let%bind sacrifice_artifacts = payment_int cost_json "sacrifice_artifacts" ~default:0 in
  let%bind sacrifice_nonlands = payment_int cost_json "sacrifice_nonlands" ~default:0 in
  let%bind sacrifice_creatures = payment_int cost_json "sacrifice_creatures" ~default:0 in
  let%bind pay_life = payment_int cost_json "pay_life" ~default:0 in
  let%bind pay_commander_colors_life = payment_bool cost_json "pay_commander_colors_life" in
  let%bind discard_card = payment_bool cost_json "discard_card" in
  let%bind exile_gy_cards = payment_int cost_json "exile_gy_cards" ~default:0 in
  let%bind exile_gy_filter = Selector.default cost_json "exile_gy_filter" Selector.filter Cr_types.Object_filter.Any in
  let cost : Dsl.Activation_cost.t =
    { mana
    ; tap_self
    ; untap_self
    ; tap_attached
    ; tap_matching
    ; crew
    ; add_loyalty
    ; requires
    ; sacrifice_self
    ; sacrifice_artifacts
    ; sacrifice_nonlands
    ; sacrifice_creatures
    ; pay_life
    ; pay_commander_colors_life
    ; discard_card
    ; exile_gy_cards
    ; exile_gy_filter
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
  let%bind () =
    check_fields "activation" obj [ "label"; "cost"; "timing"; "once_per_turn"; "from_zone"; "effect" ]
  in
  let%map body =
    match json_field obj "effect" with
    | None -> Error "activated ability missing 'effect'"
    | Some ej -> parse_body ej
  in
  { Dsl.Activated_ability_def.label
  ; resolution_text = None
  ; cost
  ; timing
  ; once_per_turn
  ; from_zone
  ; body
  }
;;

let parse_spell json =
  let open Result.Let_syntax in
  match json_field json "spell" with
  | None | Some `Null -> Ok (Dsl.Spell.Resolve (Core Nop))
  | Some obj ->
    (match json_string_opt obj "kind" |> Option.map ~f:String.lowercase with
     | Some "permanent_aura" ->
       let%bind () = check_fields "permanent_aura" obj [ "kind"; "enchant" ] in
       let%bind enchant = parse_target_spec_field obj "enchant" in
       (match enchant with
        | #Target.permanent as enchant -> Ok (Dsl.Spell.Permanent_aura { enchant })
        | _ -> Error "Aura enchant requires a permanent filter")
     | _ ->
       let%map body = parse_body obj in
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
    let%map body = parse_body raw in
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
  | Some "suspend" ->
    let%bind () = check_fields "suspend" obj [ "kind"; "cost"; "time"; "no_mana_cost" ] in
    let%bind cost = parse_required_cost obj in
    let%bind time = Selector.required obj "time" Selector.int in
    let%map no_mana_cost = payment_bool obj "no_mana_cost" in
    Dsl.Alt_cost.Suspend { time; cost; no_mana_cost }
  | Some "foretell" ->
    let%bind () = check_fields "foretell" obj [ "kind"; "cost" ] in
    let%map cost = parse_required_cost obj in
    Dsl.Alt_cost.Foretell cost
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
  | Some "kicker" ->
    let%bind () = check_fields "kicker" obj [ "kind"; "cost" ] in
    let%map mana = parse_required_cost obj in
    Dsl.Additional_cost.Kicker mana
  | Some "offspring" ->
    let%bind () = check_fields "offspring" obj [ "kind"; "cost" ] in
    let%map mana = parse_required_cost obj in
    Dsl.Additional_cost.Offspring mana
  | Some "discard_card" ->
    let%map () = check_fields "discard_card" obj [ "kind" ] in
    Dsl.Additional_cost.Discard_card
  | Some "pay_life_or_discard" ->
    let%bind () = check_fields "pay_life_or_discard" obj [ "kind"; "life" ] in
    let%map life = payment_int obj "life" ~default:0 in
    Dsl.Additional_cost.Pay_life_or_discard { life }
  | Some "sacrifice_for_reduction" ->
    let%bind () = check_fields "sacrifice_for_reduction" obj [ "kind"; "filter"; "generic" ] in
    let%bind filter = Selector.required obj "filter" Selector.filter in
    let%map generic = payment_int obj "generic" ~default:1 in
    Dsl.Additional_cost.Sacrifice_for_reduction { filter; generic }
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
        let%map body = parse_body body in
        Some (card.name ^ " turned face up", body)
    in
    if List.length card.faces > 1
    then Error "Disguise on a multi-face card is unsupported"
    else Ok (Dsl.Face_def.Disguisable { turn_up_cost; when_turned_up })
  | Some obj, None ->
    (match String.lowercase card.layout, card.faces with
     | "transform", [ _; back ] ->
       let%bind () =
         check_fields "other_face" obj [ "activated"; "triggers"; "statics"; "mana_abilities" ]
       in
       let other =
         { card with faces = [ back ]; type_line = back.type_line; oracle_text = back.oracle_text }
       in
       let oracle =
         { (Bot_bridge.card_ref_to_oracle ~active_face:1 card) with
           name = back.name
         ; oracle_text = back.oracle_text
         ; power = parse_pt_opt back.power
         ; toughness = parse_pt_opt back.toughness
         ; mana_cost = P_card.Mana_cost.zero
         ; effect_spec = External
         }
       in
       let is_planeswalker =
         List.mem
           (parse_front_type_line other).card_types
           Core_meta.Card_type.Planeswalker
           ~equal:Core_meta.Card_type.equal
       in
       let%bind activated = parse_list obj "activated" parse_activated in
       let%bind triggers = parse_list obj "triggers" parse_trigger in
       let%bind statics = parse_list obj "statics" Instruction.parse_static in
       let%map mana_abilities = parse_list obj "mana_abilities" parse_mana_ability in
       Dsl.Face_def.Transforming
         { oracle
         ; is_planeswalker
         ; subtypes = extract_cr_subtypes other
         ; extra_keywords = extract_printed_keywords other
         ; activated
         ; triggers
         ; statics
         ; mana_abilities
         }
     | (("split" | "modal_dfc" | "adventure" | "prepare") as layout), [ front; back ] ->
       let%bind () = check_fields "other_face" obj [ "spell"; "activated"; "additional_costs" ] in
       let oracle = Bot_bridge.card_ref_to_oracle ~active_face:1 card in
       let other =
         { card with faces = [ back ]; type_line = back.type_line; oracle_text = back.oracle_text }
       in
       let%bind mana_cost = parse_cr_mana_cost_str back.mana_cost in
       let%bind spell = parse_spell obj in
       let subtypes = extract_cr_subtypes other in
       let%bind () = check_enchant subtypes spell in
       let%bind activated = parse_list obj "activated" parse_activated in
       let%bind additional_costs = parse_list obj "additional_costs" parse_additional in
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
         ; additional_costs
         ; activated
         }
       in
       let permanent = P_card.Oracle_card.is_permanent oracle in
       if P_card.Oracle_card.is_land oracle || Option.is_some back.loyalty
       then Error "Unsupported second spell face. Land faces are inferred from card metadata."
       else if (not permanent) && Dsl.Spell.equal spell (Resolve (Core Nop))
       then Error "A second instant or sorcery requires a spell body"
       else if String.equal layout "prepare"
       then
         if permanent || not (List.is_empty activated)
         then Error "A prepare spell must be an instant or sorcery with no activated abilities"
         else Ok (Dsl.Face_def.Prepare side)
       else if String.equal layout "adventure"
       then
         if permanent then Error "An Adventure must be an instant or sorcery"
         else Ok (Dsl.Face_def.Adventure side)
       else if String.equal layout "split"
       then
         if permanent
         then Error "A split half must be an instant or sorcery"
         else Ok (Dsl.Face_def.Split { front_text = front.oracle_text; other = side })
       else Ok (Dsl.Face_def.Modal_spell side)
     | _ -> Error "other_face needs two printed faces on a prepare card, Adventure, split card or modal or transforming DFC")
  | None, None ->
    Ok
      (Option.value_map (extract_back_land card) ~default:Dsl.Face_def.Single ~f:(fun side ->
         Dsl.Face_def.Modal_land side))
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
  let%bind explicit_omissions =
    match json_field json "omissions" with
    | None | Some `Null -> Ok None
    | Some (`String s) ->
      let trimmed = String.strip s in
      Ok (if String.is_empty trimmed then None else Some trimmed)
    | Some _ -> Error "Invalid \"omissions\" field; expected string or null"
  in
  let%bind base_coverage =
    match json_field json "coverage" with
    | Some (`String s) ->
      (match String.lowercase (String.strip s) with
       | "partial" ->
         let note =
           Option.value explicit_omissions ~default:"simplified or omitted card text"
         in
         Ok (Dsl.Coverage_tier.Partial note)
       | "full" ->
         (match explicit_omissions with
          | Some note -> Ok (Dsl.Coverage_tier.Partial note)
          | None -> Ok Dsl.Coverage_tier.Full)
       | other ->
         Error
           (sprintf
              "Invalid \"coverage\" value %S; expected \"full\" or \"partial\""
              other))
    | Some _ ->
      Error "Invalid \"coverage\" field; expected string \"full\" or \"partial\""
    | None ->
      (match explicit_omissions with
       | Some note -> Ok (Dsl.Coverage_tier.Partial note)
       | None -> Ok Dsl.Coverage_tier.Full)
  in
  let coverage : Dsl.Coverage_tier.t =
    let omission =
      match faces with
      | Split _ | Modal_spell _ | Adventure _ | Prepare _ | Transforming _ -> None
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
  let%bind statics = list "statics" Instruction.parse_static in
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
  | Chosen_color -> "Chosen color"
  | Colors_among _ -> "One mana of each matching color"
  | Produce_colors { colors; all; activation_generic } ->
    let input = if activation_generic = 0 then "" else sprintf "{%d} → " activation_generic in
    input ^ String.concat ~sep:(if all then "" else "/") (List.map colors ~f:color_sym)
  | Fixed_pair (a, b) -> sprintf "%s%s" (color_sym a) (color_sym b)
  | Signet (a, b) -> sprintf "%s%s (signet)" (color_sym a) (color_sym b)
  | Filter (a, b) -> sprintf "%s/%s (filter)" (color_sym a) (color_sym b)
  | Counted _ -> "Mana based on a count"
  | Restricted _ -> "Restricted mana"
  | Commander_color_scry n -> sprintf "Commander color, scry %d on shared type" n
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
  | Treasure_sac -> "Tap, sacrifice: Any color"
  | Vivi_power_mana -> "Dynamic mana"
  | Colored_amount { colors; amount; any_color; _ } ->
    if any_color
    then sprintf "%dx Any color" amount
    else sprintf "%dx %s" amount (String.concat ~sep:"/" (List.map colors ~f:color_sym))
;;

let describe sexp =
  Sexp.to_string_hum ~indent:1 sexp
  |> String.split_lines
  |> List.map ~f:String.strip
  |> String.concat ~sep:" "
;;

let quantity_text : Cr_types.Quantity.t -> string = function
  | Const n -> Int.to_string n
  | q -> describe (Cr_types.Quantity.sexp_of_t q)
;;

let modification_text : Dsl.Static_mod.t -> string = function
  | Set_base_stat (stat, amount) ->
    sprintf "Base %s %s" (match stat with `Power -> "power" | `Toughness -> "toughness") (quantity_text amount)
  | Set_cda_pt (p, t) | Set_base_pt (p, t) -> sprintf "%s/%s" (quantity_text p) (quantity_text t)
  | Modify_pt (Const p, Const t) -> sprintf "%+d/%+d" p t
  | Add_keyword kw -> describe (Cr_types.Cr_keyword.sexp_of_t kw)
  | Remove_all_abilities -> "Loses all abilities"
  | Set_colors [] -> "Colorless"
  | Restrict Activate -> "Activated abilities can't be activated"
  | Restrict Untap_step -> "Doesn't untap during its controller's untap step"
  | Restrict Be_blocked -> "Can't be blocked"
  | Cant_block -> "Can't block"
  | mod_ -> describe (Dsl.Static_mod.sexp_of_t mod_)
;;

let mods_text mods = List.map mods ~f:modification_text |> String.concat ~sep:", "

let rec summarize_core : Dsl.Core_effect.t -> string = function
  | Nop -> ""
  | Sequence
      [ Move_object (Permanent (_, Destroy _))
      ; Create_token { who = Previous_controller; tokens = `Batch [ token ]; count = Const 1 }
      ] -> sprintf "Destroy target (+%s token)" token.name
  | Sequence [ Move_object (Reanimate _); Lose_life (Controller, Previous_mana_value) ] ->
    "Reanimate (lose MV life)"
  | Sequence effs ->
    List.map effs ~f:summarize_core |> List.filter ~f:(Fn.non String.is_empty) |> String.concat ~sep:"; "
  | Draw (Controller, q) -> "Draw " ^ quantity_text q
  | Draw (Target _, q) -> "Target player draws " ^ quantity_text q
  | Draw (Each Any, q) -> "Each player draws " ^ quantity_text q
  | Gain_life (Controller, q) -> sprintf "Gain %s life" (quantity_text q)
  | Lose_life (Controller, q) -> sprintf "Lose %s life" (quantity_text q)
  | Lose_life (Each Opponent, q) -> sprintf "Each opponent loses %s life" (quantity_text q)
  | Lose_life (Target _, q) -> sprintf "Target loses %s life" (quantity_text q)
  | May body -> "May " ^ summarize_core body
  | Reflexive_sacrifice { body; _ } -> "Sacrifice to " ^ summarize_core body
  | Up_to_one_target { chosen; _ } -> "Up to one target: " ^ summarize_core chosen
  | Deal_damage (_, q) -> sprintf "Deal %s damage" (quantity_text q)
  | Deal_damage_each { players = Some (Each Opponent); objects = None; amount } ->
    sprintf "Deal %s to each opponent" (quantity_text amount)
  | Move_object (Permanent (_, Destroy _)) -> "Destroy target"
  | Move_object (Permanent (_, Exile)) -> "Exile target"
  | Move_object (Reanimate _) -> "Reanimate from graveyard"
  | Move_object (Bounce _) -> "Return target to hand"
  | Move_object (Flicker _) -> "Flicker target"
  | Move_object (From_graveyard (_, `Hand)) -> "Return graveyard card to hand"
  | Counter_spell { unless_pay = None; _ } -> "Counter spell"
  | Counter_spell { unless_pay = Some q; _ } -> "Counter unless paid " ^ quantity_text q
  | Create_token { tokens = `Investigate; count; _ } -> "Investigate " ^ quantity_text count
  | Create_token { tokens = `Batch tokens; count; _ } ->
    sprintf "Create %s %s" (quantity_text count)
      (String.concat ~sep:", " (List.map tokens ~f:(fun token -> token.name)))
  | Look_at (Scry n) -> sprintf "Scry %d" n
  | Look_at (Surveil n) -> sprintf "Surveil %d" n
  | Mill (Controller, q) -> "Mill " ^ quantity_text q
  | Discard { who = Controller; count; _ } -> "Discard " ^ quantity_text count
  | Add_mana { amount; _ } -> sprintf "Add %s mana" (quantity_text amount)
  | Extra (`Land_plays n) -> sprintf "+%d land play%s this turn" n (if n = 1 then "" else "s")
  | Search_library { filter; to_zone; tapped; count; _ } ->
    let basic =
      match filter with
      | Cr_types.Object_filter.Basic -> true
      | And fs -> List.mem fs Basic ~equal:Cr_types.Object_filter.equal
      | _ -> false
    in
    sprintf
      "Search %d %s -> %s%s"
      count
      (if basic then "basic" else "card")
      (Cr_types.Zone.to_string to_zone)
      (if tapped then " tapped" else "")
  | Exile_impulse { count; _ } -> "Impulse exile " ^ quantity_text count
  | Schedule_delayed_trigger { label; body; _ } -> label ^ " — " ^ summarize_core body
  | Apply_continuous { mods; _ } -> mods_text mods
  | Modal { modes; _ } -> sprintf "Modal (%d modes)" (List.length modes)
  | eff -> describe (Dsl.Core_effect.sexp_of_t eff)
;;

let summarize_effect : Dsl.Effect.t -> string = function
  | Core eff -> summarize_core eff
  | eff -> describe (Dsl.Effect.sexp_of_t eff)
;;

let summarize_trigger_event : Dsl.Trigger_event.t -> string = function
  | Enters_battlefield { filter = Self; cast_only = false; once_per_batch = false; controller = Any } -> "ETB"
  | Enters_battlefield { filter = Has_type Land; cast_only = false; once_per_batch = false; controller = You } -> "Landfall"
  | Enters_battlefield { filter = Has_type Creature; cast_only = false; once_per_batch = false; controller = You } -> "Own creature ETB"
  | Enters_battlefield { filter = And [ Has_type Creature; Not Self ]; cast_only = false; once_per_batch = false; controller = Any } -> "Creature ETB"
  | Dies Self -> "Dies"
  | Dies (Has_type Creature) -> "Any creature dies"
  | Dies (And [ Has_type Creature; Controlled_by You ]) -> "Own creature dies"
  | Cast_spell { caster; filter; nth_this_turn = None; origin = `Anywhere; expend = None; without_mana = false; include_copies = false; _ } as event ->
    (match caster, filter with
     | Opponent, Any -> "Opp casts spell"
     | You, Any -> "You cast spell"
     | You, Or [ Has_type Instant; Has_type Sorcery ] -> "Cast instant/sorcery"
     | _ -> Sexp.to_string (Dsl.Trigger_event.sexp_of_t event))
  | Attacks { attacker = Some Self; player = Any; minimum = 1; first_time = false; per_player = false; defending = None } -> "Attacks"
  | Deals_damage { pattern = From_source (Self, Player Any); kind = Combat; exact_amount = None } -> "Combat damage"
  | Step_begins (Upkeep, You) -> "Your upkeep"
  | Step_begins (End_step, You) -> "Your end step"
  | Step_begins (End_step, Any) -> "Each end step"
  | ev -> Sexp.to_string (Dsl.Trigger_event.sexp_of_t ev)
;;

let summarize_static : Dsl.Static_def.t -> string = function
  | Look_at_library_top { public = false } -> "Look at the top card of your library"
  | Look_at_library_top { public = true } -> "Play with the top card of your library revealed"
  | Additional_land_drops n -> sprintf "+%d land drop" n
  | Max_hand_size { limit = None; _ } -> "No max hand size"
  | Attack_tax { amount; _ } -> sprintf "Attack tax {%s}" (quantity_text amount)
  | Cost_modifier { delta; _ } -> sprintf "Cost modifier %s" (quantity_text delta)
  | Continuous_grant { filter; mods; _ } ->
    describe (Cr_types.Object_filter.sexp_of_t filter) ^ " — " ^ mods_text mods
  | Entry (Counters (_, n)) -> sprintf "Enters w/ %s counters" (quantity_text n)
  | Replace_graveyard_with_exile -> "Exile graveyards"
  | st -> describe (Dsl.Static_def.sexp_of_t st)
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
   | Transforming back -> add ("Transforms into " ^ back.oracle.name)
   | Split { other; _ } | Modal_spell other | Adventure other | Prepare other ->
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
      | Suspend { time; cost; _ } -> sprintf "Suspend %d—%s" time (mana cost)
      | Foretell cost -> "Foretell " ^ mana cost
      | Warp cost -> "Warp " ^ mana cost
      | Free_if_commander -> "Free if you control a commander"
      | Disguise cost -> "Face down for " ^ mana cost
      | For_mana cost -> "For " ^ mana cost
      | Without_paying_mana_cost -> "Without paying its mana cost"
      | Bolas_citadel_life -> "Pay life equal to mana value"));
  List.iter def.additional_costs ~f:(fun cost ->
    add (match cost with
      | Kicker cost -> "Kicker " ^ mana cost
      | Offspring cost -> "Offspring " ^ mana cost
      | Discard_card -> "Discard a card"
      | Pay_life_or_discard { life } -> sprintf "Pay %d life or discard a card" life
      | Sacrifice_for_reduction { generic; _ } -> sprintf "Sacrifice for {%d} reduction each" generic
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

Top-level keys (NEVER echo printed card metadata keys like "name", "mana_cost", "type", "subtypes", "power", or "toughness" at the top level):
- "coverage": "full" | "partial" (MUST be "partial" if any card mechanic is omitted or simplified)
- "omissions": null | "<brief explanation of any omitted/simplified mechanic>"
- "extra_keywords": ["flying"|"first_strike"|"double_strike"|"deathtouch"|"trample"|"lifelink"|"vigilance"|"haste"|"reach"|"flash"|"indestructible"|"hexproof"|"menace"|"defender"|"ward_1"|"ward_2"|...] — ONLY keywords printed on this card itself; NEVER copy keywords granted to equipped/enchanted permanents or created tokens into top-level "extra_keywords".
- "land_etb": "always_untapped"|"always_tapped"|"shock_pay_2_life"|"bolt_pay_3_life"|"untapped_if_two_or_more_opponents"|"untapped_if_two_or_more_other_lands"|"untapped_if_two_or_fewer_other_lands"|{"kind":"untapped_if_controls_basic_type","types":["Plains","Island"]}
- "mana_abilities": [{"kind":"simple_colors","colors":["G"]}|{"kind":"colorless","amount":2,"self_damage":0}|{"kind":"any_color"}|{"kind":"pain","colors":["W","U"]}|{"kind":"command_tower"}|{"kind":"colored_amount","colors":["B"],"amount":3,"any_color":false,"life_cost":0,"sacrifice_self":false}]
- "spell" is a single effect object for instants and sorceries. For an Aura use {"kind":"permanent_aura","enchant":{"domain":"creature"}} with its exact permanent filter. Omit spell for other permanents.
- For a transforming double-faced permanent, use {"kind":"transform","action":"in_place"} on either side or "exile_return" on the front and "return_front" on the back for exile and return. Put the back's "triggers", "activated", "statics" and "mana_abilities" in "other_face". Printed metadata comes from the card.
- For layout "prepare" use "other_face":{"spell":EFFECT} for the printed instant or sorcery. Use {"kind":"enters_prepared"} in statics only if the creature enters prepared. Use {"kind":"set_status","target":{"matching":"self"},"action":"prepare"} to prepare it. Other actions include unprepare and choose_tap_state.
- For Adventures (with any permanent front), split cards and modal DFCs with a second instant, sorcery, artifact, enchantment or creature with fixed power and toughness, put that side's "spell" or "activated" in "other_face". Never duplicate the printed metadata. Back lands are inferred. Mark any unmodeled second face partial.
- For Disguise use "disguise":{"turn_up_cost":"{1}{U}","when_turned_up":{"kind":"draw","count":1}}. Omit "when_turned_up" when there is no such trigger.
- For a card without a mana cost use {"kind":"suspend","time":4,"cost":"{U}","no_mana_cost":true} in alt_costs. For foretell supply the later cost via {"kind":"foretell","cost":"{4}{R}{R}"}. Use {"kind":"discard_card"} in additional_costs for a required discard.
- "alt_costs" lists alternatives such as [{"kind":"flashback","cost":"{3}{R}"}], [{"kind":"free_if_commander"}], [{"kind":"warp","cost":"{W}"}] or [{"kind":"overload","cost":"{6}{U}","effect":{"kind":"move_matching","filter":{"and":[{"controlled_by":"opponent"},{"not":{"type":"Land"}}]},"destination":"hand"}}]. An overload effect never targets.
- "additional_costs" lists costs such as [{"kind":"pay_x_life"}], [{"kind":"pay_life_or_discard","life":3}] [{"kind":"kicker","cost":"{2}"}] or [{"kind":"offspring","cost":"{2}"}]. All occurrences of X in one spell or ability share one value. Copy printed costs exactly. Never supply a mana cost override.
- An alternate spell can have its own "additional_costs". To allow sacrificing any number of permanents to reduce a spell's cost, use {"kind":"sacrifice_for_reduction","filter":{"type":"Creature"},"generic":2}.
- "cycling" is a mana cost like "{2}". "channel" is {"cost":"{1}{U}","effect":{"kind":"move_object","destination":"bounce","target":{"domain":"creature"}}}.
- "triggers" is a list like [{"event":{"kind":"enters_battlefield","filter":"self"},"label":"Draw on entry","effect":{"kind":"draw","count":1},"once_per_turn":false}].
- "activated": [{"label":"...","cost":{"mana":"{0}","tap_self":false,"sacrifice_self":false,"sacrifice_creatures":0,"sacrifice_artifacts":0,"pay_life":0,"discard_card":false},"timing":"instant_speed"|"sorcery_speed","once_per_turn":false ,"effect":{...}}]
- "statics" is an array of static definitions as described below.
- "catalog_abilities": [{"kind":"mana_producer"|"ramp"|"card_draw"|"tutor"|"interaction"|"extra_land_drop"|"landfall_draw"|"enters_tapped"|"haste",...}]

Put each target on the consuming instruction in its "target" or "who" field. Omit target on untargeted effects and on wrappers, modes, triggers, activated abilities, and channels. In a sequence, repeat the same filter for each use of the same chosen target. Modes have a label and an effect. May wraps one "effect" and still requires its targets. For a trigger or activation with an explicit "up to one target" choice, wrap its entire effect in {"kind":"up_to_one_target","chosen":...,"declined":{"kind":"nop"}}.
- Each target is an object with a required domain. Use {"domain":"player","player":"opponent"} or {"domain":"player"} for player effects. Relations are "you", "opponent", "any", "owner", "active_player", "dealt_damage_this_turn" and, in a bound trigger body, "affected_player".
- For damage to any target use {"domain":"damageable"}. Damage also accepts player, creature or damageable_permanent (creature or planeswalker). Use {"domain":"damageable_permanent","filter":"planeswalker"} for a planeswalker alone. Removal accepts permanent, damageable_permanent or creature. A filter can only narrow the domain. For a counterspell use {"domain":"spell","filter":{"not":{"type":"Creature"}}} for noncreature spells or omit the filter for any spell. For bounce of either kind use {"domain":"spell_or_permanent","spell":"any","permanent":{"not":{"type":"Land"}}}.
- Reanimate a creature from any graveyard with {"domain":"gy_permanent","filter":{"type":"Creature"}}. Use "own_gy_permanent" for yours. Return to hand requires "own_gy_card" or "own_gy_permanent". Exile can use "gy_card". Never add a separate spec or any_gy flag.
- Omit "filter" for any object within the domain. Compose filters with {"and":[...]}, {"or":[...]} and {"not":...}. Each node has just one key. Example for a tapped creature an opponent controls with power at most three is {"domain":"creature","filter":{"and":["tapped",{"controlled_by":"opponent"},{"power":{"cmp":"le","value":3}}]}}.
- Filter atoms are "any", "self", "attached_to_source", "paired_with_source", "token", "basic", "legendary", "historic", "colorless", "monocolored", "tapped", "attacking", "attacked_this_turn", "prepared", "suspected", "dealt_damage_this_turn", "planeswalker", "permanent". Other predicates include {"type":"Artifact"}, {"subtype":"Equipment"}, {"basic_land_type":"Forest"}, {"color":"B"}, {"keyword":"flying"}, {"in_zone":"graveyard"}, {"controlled_by":"you"}, {"owned_by":"you"}.
- Compare "power", "toughness" or "mana_value" with "cmp" (eq, ne, lt, le, gt, ge) and "value". Values include integers, "x" when paid, "trigger_amount" when bound, "controller_life", "controller_hand_size", {"half_rounded_up":"controller_library_size"}, "controller_graveyard_size", "opponent_noncombat_damage_this_turn", "attacking_creature_count", {"source_counters":"charge"} or {"count_objects":{"type":"Artifact"}}. Counts use the battlefield.
- An event object has a kind. enters_battlefield takes optional filter, controller, cast_only and once_per_batch. Attacks with per_player true counts distinct attacked players. Use {"kind":"library_action","action":"either","player":"you"} for scry or surveil. Use scry or surveil for only one. leaves_battlefield, dies, sacrificed, counter_added, untaps, lose_control and tapped_for_mana take a filter. counter_added can specify a "counter" like "plus_one". Use "self" for the source. For other creatures dying use {"kind":"dies","filter":{"and":[{"type":"Creature"},{"not":"self"}]}}.
- Use {"kind":"cast_spell","caster":"you","filter":{"or":[{"type":"Instant"},{"type":"Sorcery"}]},"include_copies":true} for magecraft. Use without_mana for free casts. For casts without copies use nth_this_turn, expend (a mana threshold) or origin ("outside_hand", "prepared" or a zone). Set "amount":"mana_value" to bind trigger_amount to the spell’s mana value, including X. The default is mana_spent. draw_card takes player and optional nth_this_turn. life_change takes player and change (gain, first_gain, lose, pay). graveyard_move takes player, direction (entering, leaving) and optional filter.
- Use {"kind":"deals_damage","source":"self","damage_kind":"combat","target":{"player":"any"}}. Damage kinds are either, combat and noncombat. exact_amount is optional. Use "one_or_more_creatures" for a single trigger per source regardless of how many creatures it damaged simultaneously. The event target is "any" to bind the damageable subject, {"creature":"any"} to bind the damaged creature and its controller, {"affected":"opponent"} to bind a player or {"player":"any"} for a player restriction alone. For a creature being dealt damage, omit source to observe the combined amount. Set source to a filter, including "any", to observe each source separately.
- Use {"kind":"attacks","player":"you","attacker":"self"} per matching attacker. Omit attacker for one trigger per declaration. Optional fields are minimum, defending and first_time. Use {"kind":"step_begins","step":"upkeep","player":"any"} with upkeep, draw, first_main, postcombat_main, begin_combat or end_step. final_chapter takes player.
- A "grant_cast_keyword" static can grant "casualty" with a minimum "power", or "cascade" with an optional "from_zone" such as "hand". Repeat the static for multiple instances. A "cast_now" from "last_exiled_bottom_rest" returns all uncast exiled cards from that instruction to the bottom in random order.
- For an optional payment by an affected player/opponent to prevent a trigger (e.g., Rhystic Study, Smothering Tithe), use "optional_payment":{"kind":"affected_player_may_pay_to_prevent","amount":2} or {"kind":"affected_player_may_pay_life_to_prevent","amount":4}. For an optional fixed mana payment by the trigger's own controller, use "optional_payment":{"kind":"controller_may_pay_mana_to_resolve","mana":"{C}{C}"}. For a generated token's nontapping mana sacrifice, use "abilities":[{"kind":"sacrifice_for_mana","symbol":"C"}] in its token spec. For a card with that ability use "activated":[{"cost":{"sacrifice_self":true},"effect":{"kind":"add_mana","mana":"C","amount":1}}].
- Use "treasure", "food", "clue", "blood" or "urza_construct" token presets for their abilities. A custom token gets only its listed abilities. Use "treasure_mana", "food_life", "clue_draw", "blood_filter" or a continuous_grant object in its "abilities" array. The grant uses the same filter, condition and modifications as a card static. An activation cost can use "sacrifice_matching":{"filter":FILTER,"count":3,"different_names":true}. Use "x" as count for any number.
- Mana abilities also include {"kind":"counted","symbol":"U","amount":{"count_objects":{"subtype":"Clue"}}}, {"kind":"restricted","symbol":"C","filter":{"type":"Artifact"}} and {"kind":"commander_color_scry","count":1}.
Write only Core_effect instructions. Each object has a lower-case "kind". Omit unsupported mechanics and describe them under "omissions". Never use card names as operations or output serialized Card_def, runtime identities or private built-in operations.

Use a Quantity for amounts, counts and P/T. Besides the values above, use {"scale":[2,"x"]}, {"add":["controller_hand_size",1]}, {"max":[0,{"sum_power":{"controlled_by":"you"}}]}, {"devotion":"B"}, {"sum_power":{"controlled_by":"you"}}, {"total_mana_value":{"type":"Artifact"}}, {"greatest_power":{"type":"Creature"}}, {"life_lost_this_turn":"opponent"}, {"cards_drawn_this_turn":"opponent"}, "life_gained_this_turn", "experience_counters", "rad_counters", "source_counter_total", "spells_cast_this_turn", "instants_sorceries_cast_this_turn" or "recipient_hand_size". Write X as "x", only with an X cost. Integers in the range 0 to 20 cover ordinary counts. Use signed integers for P/T modifiers and costs.
- "who" defaults to "controller". Use {"each":"opponent"}, {"each":"any"}, {"each":"affected_player"} or a domain object like {"domain":"player","player":"opponent"}. Only domain objects target. Use affected_player only where bound by the event. Only per-player amounts or counts with "who" can use "recipient_hand_size", "recipient_life_lost_this_turn" or "half_recipient_life_rounded_up". win_game requires one winner.
- draw, mill and discard take "who" and "count". discard and sacrifice_choice may include a "filter". gain_life and lose_life take "who" and "amount". Use {"kind":"deal_damage","target":{"domain":"damageable"},"amount":3} or target "event_subject", "event_controller" or "affected_player" where bound. For simultaneous damage use deal_damage_each with "amount" and either or both of "players" (same syntax as who) and "objects" (a filter).
- Zone predicates accept "attraction_deck", "junkyard" and "wishboard". Use dedicated instructions to open Attractions or choose Wish cards. These zones cannot be library search destinations.
- Use "open_attraction" and "roll_to_visit" for Attractions, "roll_die" with "sides" for a normal die, or "next_roll_ignore" with "who" for a player's next roll. Dice statics include "ignore_lowest", {"kind":"reroll","cost":"{1}"}, "roll_base_pt" and "exchange_base_pt" (each with sides). Trigger on {"kind":"visit","filter":"self"} or {"kind":"roll","player":"you"} or "roll_to_visit" with player. The latter two bind trigger_amount to the final result. Counts include "visits_this_turn", "source_level" and "previous_max_count".
- Use {"kind":"add_player_counters","counter":"ticket","count":2} for tickets. Use "ring_tempts" for the Ring. Use "set_status" with action "gain_level" or "phase_until_visit" (requires threshold). A continuous duration may be {"until_end_of_turn_or_roll":1}. Granted abilities include "must_be_blocked" and {"kind":"tap_for_spells","amount":2,"types":["Instant","Sorcery"]}.
- For a wish use "choose_cards" from "wishboard" to "hand" with a type filter and optional choice. "random_discard" and "random_graveyard_to_hand" use the game random stream. "choose_new_targets" targets a spell or ability. For copy casting, "cast_now" from "copies_of_previous" or "copies_of_linked" requires exiled cards and cost "{0}". Use "hand_sharing_type" only on a cast trigger.
- Use {"kind":"sequence","effects":[...]} for ordered instructions. "previous_count" reads the preceding instruction's total, including life actually lost or permanents destroyed. A moved object supplies "previous_power", "previous_mana_value" and "who":"previous_controller". A counterspell supplies previous_controller. Each mode and delayed trigger binds its own targets.
- Use {"kind":"if","cond":{"compare":["controller_life","ge",30]},"then":...,"else":...}, {"kind":"may","effect":...} or {"kind":"modal","header":"Choose one","min_choices":1,"max_choices":1,"modes":[{"label":"Draw","effect":{"kind":"draw"}},...]}. The condition {"hand_contains":{"type":"Artifact"}} checks your hand at resolution. Announce targeted modes on a top-level spell or a top-level trigger. A trigger with targeted modes must choose a single mode. Spells can announce two independent targets across two modes. To do nothing use nop.
- move_object takes "target" and "destination". Use destroy (optional cant_regenerate), exile, hand, sacrifice, flicker, tuck, bounce (also accepts spells) or reanimate (optional tapped). "source" and "source_in_graveyard" are untargeted sources. Use move_matching with "filter" and "destination" (destroy, exile, hand or sacrifice) for a group. Its "from_zone" defaults to "battlefield" or can be {"graveyards":{"each":"any"}}. Use counter_spell with "target":{"domain":"spell"} and optional "unless_pay".
- create_token takes "who", "token", "count". For simultaneous tokens use {"kind":"create_tokens","tokens":["food","clue"]}. Use {"kind":"investigate","count":1} for investigate. create_copy copies the source or a permanent "target" with optional "base_pt":[1,1], "tapped" and "nonlegendary". search_library takes "who", "filter", "to_zone", integer "count", and booleans "reveal", "optional", "tapped", "to_top". Use look_at with "action":"scry" or "surveil" and integer "count", or "action":"choose_from_top", "look":3,"take":1,"rest":"bottom" or "graveyard". Use choose_cards with "who", "from_zone":"hand", "filter", "min", "max", "destination":"library_top" or "library_bottom" and a clear "prompt". For min 0 and max 1 optionally name the "decline" choice.
- For add_counters, tap_or_untap and apply_continuous use a "target" domain object, {"matching":"self"} or {"matching":FILTER}. Supply "counter" and "count", "action":"tap" or "untap" with optional "up_to", or "mods" and "duration":"until_end_of_turn" respectively. attach_self takes "action":"equip" or "reconfigure"; standard Equip activations MUST use "timing":"sorcery_speed". change_control accepts "action":"take", a permanent "target" and "duration":"permanent" or "until_end_of_turn".
- For spell and trigger mana use {"kind":"add_mana","mana":"R","amount":2,"retention":"until_step_end"} or "until_turn_end". Use mana_abilities for mana rocks and mana dorks. additional_land_drops takes an integer "count". As an effect it applies this turn. As a static it applies each turn.
- Optional life payments on triggers use "optional_payment":{"kind":"controller_may_pay_life_to_resolve","amount":"trigger_amount"} with a bound amount, or a fixed amount.
- {"kind":"schedule_delayed_trigger","step":"upkeep","whose":"any","controller":"controller","label":"Delayed draw","body":{"kind":"draw"}}. Optionally require "source_zone":"graveyard" or "battlefield". To track previously moved cards, use "link_zone" and optionally "if_links_remain":true to trigger only if at least one is still there. exile_impulse takes "count", optional "free_cast" and "duration" ("until_end_of_turn", "until_end_of_next_turn", "starting_next_turn" or "while_in_zone"). Omit duration to exile without permission. grant_play_permission takes "cards" (own_gy_card domain, "exiled_source" after moving the source, or {"from_graveyards":FILTER}), "duration", "lands" (true to also permit land plays), "free_cast" and "stack_exit" (normal, exile_on_exit or exile_instead_of_graveyard).
- Use {"kind":"grant_next_cast_keyword","keyword":"improvise"} for the next spell this turn. A reflexive_sacrifice takes "filter", "count" (integer or "x"), "label" and "body". The body chooses its own targets after the sacrifice and may use trigger_amount.
- To copy all controlled spells followed by other controlled activated and triggered abilities use {"kind":"copy_spell","spell":"controlled_stack","count":1}.
- To copy a spell use {"kind":"copy_spell","spell":"event_spell","count":1} on a cast trigger, or replace event_spell with a {"domain":"spell","filter":FILTER} target. For next-spell triggers use "next_cast_this_turn":FILTER instead of step. Use "tapped_for_mana_this_turn":FILTER with a fixed add_mana body, or "combat_damage_this_combat":FILTER for a targeted combat damage listener.
- For a casting permission during resolution use {"kind":"cast_now","from_zone":"hand","filter":"permanent","cost":"{0}"}. With "from_zone":"reveal_top", put_lands true puts a revealed land onto the battlefield. For a copied attacking creature use {"kind":"create_copy","attacking_other_opponents":true,"tapped":true}.
- Use {"one_or_two":{"domain":"creature"}} for one or two creature targets, "up_to":2 for move_object from your graveyard to hand, and "previous_cards" for move_matching after mill. Choose_cards can also discard from hand or sacrifice from the battlefield. Use "previous_decliners" as the recipient for players who declined.
- Other quantities include commander_casts, creatures_died_this_turn, smallest_hand_size and {"count_colors":FILTER}, count_basic_land_types, count_distinct_names or count_graveyard. Use {"resolution_number":2} as an if condition in a permanent trigger. Use flip_coin followed by previous_count for a won flip.
- Other instructions include shuffle, extra_turn (who), extra_combat, prevent_damage (scope "all_combat"), prevent_life_gain (player), roll_die (sides), set_max_hand_size (optional limit), win_game (who), add_player_counters (who, counter "rad", "ticket" or "experience", count), pair and redirect. Use require_target with "target" only for an explicit target that no other instruction consumes.

For statics use Continuous_grant, Cost_modifier and the other Static_def kinds in lower case.
- {"kind":"continuous_grant","cond":"always","filter":"attached_to_source","mods":[{"kind":"modify_pt","power":2,"toughness":2},{"kind":"add_keyword","keyword":"haste"}]}. Conditions include always, your_turn, untapped, attached, paired and compare. Use "filter":"self" and "cond":"always" for characteristic-defining set_cda_pt. Use set_base_pt for base P/T changes. Both take "power" and "toughness".
- Other mods include {"kind":"set_types_and_subtypes","types":["Creature"],"subtypes":["Insect"]}, {"kind":"set_colors","colors":[]}, "remove_all_abilities", "cant_block", "cant_be_blocked", "switch_pt", {"kind":"grant_ability","ability":{"kind":"tap_for_mana","mana":"C"}}, {"kind":"add_type","type":"Artifact"}, {"kind":"add_subtype","subtype":"Elf"}, {"kind":"add_color","color":"G"}, {"kind":"become_basic_land","type":"Mountain"} and {"kind":"add_basic_land_type","type":"Swamp"}.
- Other granted abilities are "equip_zero", "switch_power_toughness", {"kind":"untap_and_modify_pt","mana":"{3}","power":2,"toughness":2}, {"kind":"draw_on_damage_to_player","label":"Draw","count":1} and {"kind":"prevent_combat_damage_and_draw","label":"Prevent and draw"}.
- {"kind":"cost_modifier","filter":{"or":[{"type":"Instant"},{"type":"Sorcery"}]},"delta":-1,"applies_to":"you"}. Positive delta increases costs. Use grant_cast_keyword with filter, applies_to and keyword "flash", "affinity" or "improvise". enters_tapped, untap_on_others_steps and cant_be_countered take a filter. attack_tax takes amount and optional planeswalkers. max_hand_size takes applies_to and optional limit (omit for unlimited). enters_with_counters takes counter and count.
- Use {"kind":"look_at_library_top","public":false} for continuous private looks. Set public to true only for a continuous reveal to everyone. This grants no plays. Use look_at effects for one-time looks. Add {"kind":"play_from_top","cond":"always","filter":"any","lands":true,"pay_life":false} for play permission. An active play permission includes a private look. Use {"type":"Land"} with lands true to allow only lands. Set pay_life true only to pay life equal to mana value instead of the mana cost.
- Spell statics include {"kind":"additional_spell_triggers","filter":FILTER}, {"kind":"additional_copies","count":1} and grant_cast_keyword with keyword "storm". For lands entering untapped use {"kind":"enters_untapped","filter":FILTER}. Also available are opening_hand_battlefield, spend_as_any_color and {"kind":"retain_mana","mana":"R"}.
- Mana outputs include {"kind":"produce_colors","colors":["U","R"],"all":true,"activation_generic":2}, {"kind":"colors_among","filter":{"controlled_by":"you"}} and chosen_color after a white, blue, black, red, green entry choice. Use tap_for_any_color as a granted ability.
- For an entry choice use {"kind":"choose_on_entry","choices":["Sun","Moon"]}. Refer to it in a trigger's "condition" with {"kind":"chosen_mode","index":0} for Sun or index 1 for Moon. Use one choices list per face. For a Saga use one {"kind":"saga_chapters","chapters":[...]} with one Core_effect per chapter, in order. channel_reduction takes an amount.
- Use {"kind":"replace_tokens","subtypes":["Food"],"instead":["food","clue"]} for token replacement, {"kind":"activation_cost_modifier","filter":{"type":"Artifact"},"reduction":1,"minimum":1} for generic activation discounts.
- Static kinds with no other fields are must_attack, must_block, must_be_blocked, sacrifice_when_unattached, extra_modes_with_commander, double_own_life_gain, skip_opp_extra_turns, doesnt_untap_in_untap_step, enters_under_opp_control and replace_graveyard_with_exile.

Example effects
- {"kind":"sequence","effects":[{"kind":"move_object","target":{"domain":"creature"},"destination":"exile"},{"kind":"gain_life","who":"previous_controller","amount":"previous_power"}]}
- {"kind":"sequence","effects":[{"kind":"move_object","target":{"domain":"permanent"},"destination":"destroy"},{"kind":"create_token","who":"previous_controller","count":1,"token":{"name":"Beast","types":["Creature"],"subtypes":["Beast"],"colors":["G"],"power":3,"toughness":3}}]}
- {"kind":"sequence","effects":[{"kind":"lose_life","who":{"each":"opponent"},"amount":"x"},{"kind":"gain_life","amount":"previous_count"}]}
- {"kind":"search_library","filter":{"and":[{"type":"Land"},"basic"]},"to_zone":"battlefield","tapped":true,"count":1,"reveal":true}|}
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

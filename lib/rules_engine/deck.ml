open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Quadrille_protocol

type t =
  { name : string
  ; commander : Card.Oracle_card.t
  ; mainboard : Card.Oracle_card.t list
  ; primer : string
  }
[@@deriving sexp, bin_io, compare, equal, yojson]

let validate_commander_legality t =
  if not (t.commander.is_legendary && Card.Oracle_card.is_creature t.commander)
  then
    Error
      (sprintf "Commander %s must be a legendary creature" t.commander.name)
  else (
    let allowed = Card.Color.Set.of_list t.commander.color_identity in
    let illegal_cards =
      List.filter_map t.mainboard ~f:(fun card ->
        let bad_colors =
          List.filter card.color_identity ~f:(fun c -> not (Set.mem allowed c))
        in
        if List.is_empty bad_colors
        then None
        else
          Some
            (sprintf
               "%s violates color identity (%s)"
               card.name
               (List.map bad_colors ~f:Card.Color.to_symbol
                |> String.concat ~sep:",")))
    in
    match illegal_cards with
    | [] -> Ok ()
    | errs -> Error (String.concat ~sep:"; " errs))
;;

let color_of_string = function
  | "W" -> Card.Color.W
  | "U" -> Card.Color.U
  | "B" -> Card.Color.B
  | "R" -> Card.Color.R
  | "G" -> Card.Color.G
  | s -> failwithf "Unknown color: %s" s ()
;;

let seat_of_string = function
  | "Seat_0" -> Seat.Seat_0
  | "Seat_1" -> Seat.Seat_1
  | "Seat_2" -> Seat.Seat_2
  | "Seat_3" -> Seat.Seat_3
  | s -> failwithf "Unknown seat: %s" s ()
;;

let card_type_of_string = function
  | "Land" -> Card.Card_type.Land
  | "Creature" -> Card.Card_type.Creature
  | "Artifact" -> Card.Card_type.Artifact
  | "Enchantment" -> Card.Card_type.Enchantment
  | "Instant" -> Card.Card_type.Instant
  | "Sorcery" -> Card.Card_type.Sorcery
  | s -> failwithf "Unknown card type: %s" s ()
;;

let keyword_of_string = function
  | "Flying" -> Card.Keyword.Flying
  | "First_strike" -> Card.Keyword.First_strike
  | "Deathtouch" -> Card.Keyword.Deathtouch
  | "Trample" -> Card.Keyword.Trample
  | "Lifelink" -> Card.Keyword.Lifelink
  | "Vigilance" -> Card.Keyword.Vigilance
  | "Haste" -> Card.Keyword.Haste
  | "Reach" -> Card.Keyword.Reach
  | "Flash" -> Card.Keyword.Flash
  | "Indestructible" -> Card.Keyword.Indestructible
  | s -> failwithf "Unknown keyword: %s" s ()
;;

let effect_spec_of_json (json : Yojson.Safe.t) : Card.Effect_spec.t =
  let open Yojson.Safe.Util in
  match json with
  | `String "Vanilla_creature" -> Vanilla_creature
  | `String "Etb_destroy_target_creature" -> Etb_destroy_target_creature
  | `String "Board_wipe_creatures" -> Board_wipe_creatures
  | `String "Counter_target_spell" -> Counter_target_spell { noncreature_only = false }
  | `List [ `String "Counter_target_spell"; obj ] ->
    Counter_target_spell { noncreature_only = obj |> member "noncreature_only" |> to_bool }
  | `String "External" -> External
  | `List [ `String "Basic_or_dual_land"; `List cols ] ->
    Basic_or_dual_land (List.map cols ~f:(fun c -> color_of_string (to_string c)))
  | `List [ `String "Mana_rock"; obj ] ->
    let produces =
      obj |> member "produces" |> to_list |> List.map ~f:(fun c -> color_of_string (to_string c))
    in
    let amount = obj |> member "amount" |> to_int in
    Mana_rock { produces; amount }
  | `List [ `String "Etb_draw"; n ] -> Etb_draw (to_int n)
  | `List [ `String "Etb_damage_each_opponent"; n ] -> Etb_damage_each_opponent (to_int n)
  | `List [ `String "Draw_cards"; n ] -> Draw_cards (to_int n)
  | `List [ `String "Gain_life"; n ] -> Gain_life (to_int n)
  | `List [ `String "Direct_damage"; obj ] ->
    Direct_damage
      { amount = obj |> member "amount" |> to_int
      ; can_target_player = obj |> member "can_target_player" |> to_bool
      }
  | `List [ `String "Destroy_target_permanent"; obj ] ->
    Destroy_target_permanent
      { nonland_only = obj |> member "nonland_only" |> to_bool
      ; creatures_only = obj |> member "creatures_only" |> to_bool
      }
  | `List [ `String "Pump_all_own_creatures"; obj ] ->
    Pump_all_own_creatures
      { power = obj |> member "power" |> to_int
      ; toughness = obj |> member "toughness" |> to_int
      }
  | other -> failwithf "Unknown effect_spec JSON: %s" (Yojson.Safe.to_string other) ()
;;

let oracle_card_of_json (json : Yojson.Safe.t) : Card.Oracle_card.t =
  let open Yojson.Safe.Util in
  let mc = json |> member "mana_cost" in
  let mana_cost : Card.Mana_cost.t =
    { generic = mc |> member "generic" |> to_int
    ; colored =
        mc |> member "colored" |> to_list |> List.map ~f:(fun c -> color_of_string (to_string c))
    }
  in
  { name = json |> member "name" |> to_string
  ; mana_cost
  ; types =
      json |> member "types" |> to_list |> List.map ~f:(fun s -> card_type_of_string (to_string s))
  ; is_legendary = json |> member "is_legendary" |> to_bool
  ; color_identity =
      json
      |> member "color_identity"
      |> to_list
      |> List.map ~f:(fun c -> color_of_string (to_string c))
  ; oracle_text = json |> member "oracle_text" |> to_string
  ; power = json |> member "power" |> to_int_option
  ; toughness = json |> member "toughness" |> to_int_option
  ; keywords =
      json |> member "keywords" |> to_list |> List.map ~f:(fun k -> keyword_of_string (to_string k))
  ; effect_spec = effect_spec_of_json (json |> member "effect_spec")
  }
;;

let load_pod_json filename =
  try
    let open Yojson.Safe.Util in
    let json = Yojson.Safe.from_file filename in
    let entries =
      json
      |> to_list
      |> List.map ~f:(function
        | `List [ seat_json; deck_json ] ->
          let seat = seat_of_string (to_string seat_json) in
          let deck : t =
            { name = deck_json |> member "name" |> to_string
            ; commander = oracle_card_of_json (deck_json |> member "commander")
            ; mainboard =
                deck_json |> member "mainboard" |> to_list |> List.map ~f:oracle_card_of_json
            ; primer = deck_json |> member "primer" |> to_string
            }
          in
          seat, deck
        | other -> failwithf "Invalid pod entry: %s" (Yojson.Safe.to_string other) ())
    in
    Ok entries
  with
  | exn -> Error (sprintf "Failed to load pod JSON %s: %s" filename (Exn.to_string exn))
;;

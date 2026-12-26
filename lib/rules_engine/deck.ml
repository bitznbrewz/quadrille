open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Quadrille_protocol
module Metadata = Quadrille_core.Card_metadata

(** The protocol projection omits subtypes. Keep the front-face evidence
    for Background and Doctor's companion through save and replay. *)
type partner =
  { card : Card.Oracle_card.t
  ; primary_subtypes : string list
  ; subtypes : string list
  }
[@@deriving sexp, bin_io, compare, equal, yojson]

type t =
  { name : string
  ; commander : Card.Oracle_card.t
  ; partner : partner option [@sexp.default None] [@yojson.default None]
  ; mainboard : Card.Oracle_card.t list
  ; attractions : Card.Oracle_card.t list [@sexp.default []] [@yojson.default []]
  ; wishboard : Card.Oracle_card.t list [@sexp.default []] [@yojson.default []]
  ; primer : string
  }
[@@deriving sexp, bin_io, compare, equal, yojson]

let commanders t = t.commander :: List.map (Option.to_list t.partner) ~f:(fun p -> p.card)
let starting_deck t = commanders t @ t.mainboard
let cards t = starting_deck t @ t.attractions @ t.wishboard

(* The Oracle bulk file is pinned per printing, including the alternate light patterns. A
   physical Attraction stays one even after a copy or type-changing effect (CR 717.6). *)
let attraction_printings =
  lazy
    (let open Yojson.Safe.Util in
     Yojson.Safe.from_string Preset_oracle.json
     |> to_list
     |> List.filter_map ~f:(fun card ->
       match member "attraction_lights" card with
       | `List lights ->
         let raw_name = member "name" card |> to_string in
         Some (String.lowercase raw_name, (raw_name, List.map lights ~f:to_int))
       | _ -> None)
     |> String.Map.of_alist_exn)
;;

let attraction_lights name =
  Map.find (force attraction_printings) (String.lowercase (String.strip name))
  |> Option.value_map ~default:[] ~f:snd
;;

let canonical_attraction_name () =
  Map.min_elt_exn (force attraction_printings) |> snd |> fst
;;

let commander_name t =
  List.map (commanders t) ~f:(fun c -> c.name) |> String.concat ~sep:" & "
;;

let color_identity t =
  List.concat_map (commanders t) ~f:(fun c -> c.color_identity)
  |> List.dedup_and_sort ~compare:Card.Color.compare
;;

(* Catalog.Entry omits Oracle text. These are the Commander-legal front faces
   with the 903.3a and copy-limit abilities, plus Grist (CR 113.6c), in the catalog
   audit's Oracle snapshot (sha256 fbb0f7447d0c74cd...). Never override supplied text. *)
let commander_planeswalkers =
  String.Set.of_list
    [ "Aminatou, the Fateshifter"
    ; "Arzakon"
    ; "Commodore Guff"
    ; "Daretti, Scrap Savant"
    ; "Dihada, Binder of Wills"
    ; "Dyfed, the Guiding Hand"
    ; "Elminster"
    ; "Estrid, the Masked"
    ; "Feroz, Ulgrotha's Warden"
    ; "Freyalise, Llanowar's Fury"
    ; "Greensleeves"
    ; "Grist, the Hunger Tide"
    ; "Jace, Multiverse Architect"
    ; "Jared Carthalion"
    ; "Jeska, Thrice Reborn"
    ; "Lord Windgrace"
    ; "Minsc & Boo, Timeless Heroes"
    ; "Nahiri, the Lithomancer"
    ; "Ob Nixilis of the Black Oath"
    ; "Quintorius, History Chaser"
    ; "Rowan Kenrith"
    ; "Saheeli, the Gifted"
    ; "Sifa Grent"
    ; "Sivitri, Dragon Master"
    ; "Tasha, the Witch Queen"
    ; "Teferi, Temporal Archmage"
    ; "Tevesh Szat, Doom of Fools"
    ; "The Unluckiest Planeswalker"
    ; "Thomil, the Destroyer"
    ; "Venser, Visionary Traveler"
    ; "Will Kenrith"
    ; "Worzel, the Protector"
    ]
;;

let catalog_permission (c : Card.Oracle_card.t) =
  c.is_legendary
  && String.is_empty c.oracle_text
  && (Set.mem commander_planeswalkers c.name || String.equal c.name "Ashaya's Enduring Bond")
;;

let unlimited_copies =
  String.Set.of_list
    [ "Cid, Timeless Artificer"
    ; "Dragon's Approach"
    ; "Hare Apparent"
    ; "Persistent Petitioners"
    ; "Rat Colony"
    ; "Relentless Rats"
    ; "Shadowborn Apostle"
    ; "Slime Against Humanity"
    ; "Sphinx's Approach"
    ; "Tempest Hawk"
    ; "Templar Knight"
    ]
;;

let normalize_name name =
  String.split_on_chars name ~on:[ ' '; '\t'; '\r'; '\n' ]
  |> List.filter ~f:(Fn.non String.is_empty)
  |> String.concat ~sep:" "
  |> String.substr_replace_all ~pattern:"’" ~with_:"'"
  |> String.substr_replace_all ~pattern:"‘" ~with_:"'"
;;

let front_name name = Metadata.front_face_name name |> normalize_name

(* CR 903.4b. The three printed abilities in the pinned snapshot require a
   pregame choice even with a colorless mainboard. A Deck.t cannot store it. *)
let requires_commander_color (card : Card.Oracle_card.t) =
  let name = front_name card.name in
  if String.is_empty (String.strip card.oracle_text)
  then
    List.mem
      [ "Clara Oswald"; "Faceless One"; "The Prismatic Piper" ]
      name
      ~equal:String.Caseless.equal
  else (
    let ability = sprintf "If %s is your commander, choose a color before the game begins." name in
    String.split_lines card.oracle_text
    |> List.take_while ~f:(fun line -> not (String.equal (String.strip line) "//"))
    |> List.exists ~f:(fun line ->
      let line = String.strip line in
      String.is_prefix line ~prefix:ability
      || String.is_substring line ~substring:(" — " ^ ability)))
;;

let copy_limit ~name (card : Card.Oracle_card.t) =
  if Card.Oracle_card.is_land card && Metadata.is_basic_land_name name
  then None
  else if String.is_empty card.oracle_text
  then (
    if Set.mem unlimited_copies name
    then None
    else if String.equal name "Seven Dwarves"
    then Some 7
    else if String.equal name "Nazgûl"
    then Some 9
    else Some 1)
  else (
    let has_rule count =
      let rule = sprintf "A deck can have %s cards named %s." count name in
      String.split_lines card.oracle_text
      |> List.exists ~f:(fun line -> String.Caseless.equal (String.strip line) rule)
    in
    if has_rule "any number of"
    then None
    else if has_rule "up to seven"
    then Some 7
    else if has_rule "up to nine"
    then Some 9
    else Some 1)
;;

let ineligible_commander name =
  Error (sprintf "%s is not eligible to be a commander under CR 903.3" name)
;;

let eligible_alone (c : Card.Oracle_card.t) =
  (* The serialized Oracle_card has no subtypes. Every eligible noncreature
     Vehicle and Spacecraft in this snapshot is a legendary artifact with P/T.
     Real imports also check the actual subtype before lowering. *)
  let artifact_with_stats =
    List.mem c.types Artifact ~equal:Card.Card_type.equal
    && Option.is_some c.power
    && Option.is_some c.toughness
  in
  (c.is_legendary && (Card.Oracle_card.is_creature c || artifact_with_stats))
  || Metadata.has_commander_ability ~name:c.name ~oracle_text:c.oracle_text
  || catalog_permission c
;;

let validate_commander_legality t =
  let open Result.Let_syntax in
  let%bind () =
    match t.partner with
    | None -> if eligible_alone t.commander then Ok () else ineligible_commander t.commander.name
    | Some p ->
      let eligible (card : Card.Oracle_card.t) subtypes =
        eligible_alone card
        || (card.is_legendary
            && List.mem card.types Enchantment ~equal:Card.Card_type.equal
            && List.mem subtypes "Background" ~equal:String.Caseless.equal)
      in
      if eligible t.commander p.primary_subtypes && eligible p.card p.subtypes
         && Partner_abilities.compatible t.commander ~subtypes_a:p.primary_subtypes
              p.card ~subtypes_b:p.subtypes
      then Ok ()
      else Error (sprintf "Multiple commanders require compatible partner abilities (CR 702.124): %s"
                    (commander_name t))
  in
  match List.find (commanders t) ~f:requires_commander_color with
  | Some c ->
    Error (sprintf "%s requires a pregame color choice, which is not supported (CR 903.4b)" c.name)
  | None ->
    let allowed = Card.Color.Set.of_list (color_identity t) in
    let illegal_cards =
      List.filter_map (t.mainboard @ t.attractions @ t.wishboard) ~f:(fun card ->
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
    | errs -> Error (String.concat ~sep:"; " errs)
;;

let validate_imported_composition t =
  let open Result.Let_syntax in
  let%bind () = validate_commander_legality t in
  let cards = starting_deck t in
  let is_attraction (card : Card.Oracle_card.t) =
    not (List.is_empty (attraction_lights card.name))
  in
  let%bind () =
    match
      ( List.find (cards @ t.wishboard) ~f:is_attraction
      , List.find t.attractions ~f:(Fn.non is_attraction) )
    with
    | Some c, _ -> Error (sprintf "%s belongs in the separate Attraction deck" c.name)
    | _, Some c -> Error (sprintf "%s is not a supported Attraction printing" c.name)
    | None, None ->
      if (not (List.is_empty t.attractions)) && List.length t.attractions < 10
      then Error "An Attraction deck requires at least 10 unique Attractions"
      else Ok ()
  in
  let count = List.length cards in
  if count <> 100
  then
    Error
      (sprintf "Commander decks require exactly 100 cards including the commander (got %d)" count)
  else (
    let counts = String.Caseless.Table.create () in
    List.fold_result (cards @ t.attractions @ t.wishboard) ~init:() ~f:(fun () card ->
      let key = front_name card.name in
      let n, limit = Option.value (Hashtbl.find counts key) ~default:(0, None) in
      (* A later copy with different metadata cannot erase an earlier limit. *)
      let limit = Option.merge limit (copy_limit ~name:key card) ~f:Int.min in
      let n = n + 1 in
      Hashtbl.set counts ~key ~data:(n, limit);
      match limit with
      | Some limit when n > limit ->
        Error (sprintf "Commander deck exceeds the copy limit for %s (%d)" card.name limit)
      | Some _ | None -> Ok ()))
;;

let validate_imported_deck ~(commander : Metadata.t) t =
  let catalog_exception =
    catalog_permission t.commander
    && (if String.equal t.commander.name "Ashaya's Enduring Bond"
        then Metadata.is_sorcery commander
        else Metadata.is_planeswalker commander)
  in
  if Option.is_none t.partner && not (Metadata.can_be_commander commander || catalog_exception)
  then ineligible_commander commander.name
  else validate_imported_composition t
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
  | "Double_strike" -> Card.Keyword.Double_strike
  | "Menace" -> Card.Keyword.Menace
  | "Horsemanship" -> Card.Keyword.Horsemanship
  | "Cant_be_blocked" -> Card.Keyword.Cant_be_blocked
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
  (match member "layout" json, member "is_token" json with
   | `String ("token" | "double_faced_token"), _ | _, `Bool true ->
     failwith "A token cannot be in a deck (CR 108.2b)"
   | _ -> ());
  (match member "quantity" json with
   | `Null | `Int 1 -> ()
   | _ -> failwith "Pod JSON requires one entry per card (quantity 1)");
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

let load_pod_json ?(allow_wishboard = false) filename =
  try
    let open Yojson.Safe.Util in
    let json = Yojson.Safe.from_file filename in
    let entries =
      json
      |> to_list
      |> List.map ~f:(function
        | `List [ seat_json; deck_json ] ->
          let seat = seat_of_string (to_string seat_json) in
          let fields = to_assoc deck_json in
          List.iter [ "commander"; "mainboard" ] ~f:(fun key ->
            if List.count fields ~f:(fun (name, _) -> String.equal key name) <> 1
            then failwithf "Pod deck requires exactly one %s field" key ());
          if List.count fields ~f:(fun (key, _) -> String.equal key "partner") > 1
          then failwith "Multiple commanders require at most one partner field";
          List.iter [ "attractions"; "wishboard"; "sideboard" ] ~f:(fun key ->
            if List.count fields ~f:(fun (name, _) -> String.equal key name) > 1
            then failwithf "Duplicate %s section in pod deck" key ());
          let collection name =
            match member name deck_json with
            | `Null -> []
            | cards -> List.map (to_list cards) ~f:oracle_card_of_json
          in
          List.iter fields ~f:(function
            | _, (`Null | `List []) -> ()
            | ("sideboard" | "wishboard"), _ when allow_wishboard -> ()
            | ("commanders" | "partners" | "background" | "second_commander"), _ ->
              failwith "Multiple commanders must be specified as commander and partner"
            | ("sideboard" | "wishboard" | "maybeboard" | "considering" | "companion"), _ ->
              failwith "Rules imports do not support a sideboard, maybeboard or outside-game companion"
            | _ -> ());
          let subtypes json =
            match member "subtypes" json with
            | `List xs -> List.map xs ~f:to_string
            | _ -> []
          in
          let partner =
            match member "partner" deck_json with
            | `Null | `List [] -> None
            | json ->
              Some { card = oracle_card_of_json json
                   ; primary_subtypes = subtypes (member "commander" deck_json)
                   ; subtypes = subtypes json }
          in
          let deck : t =
            { name = deck_json |> member "name" |> to_string
            ; partner
            ; commander = oracle_card_of_json (deck_json |> member "commander")
            ; mainboard =
                deck_json |> member "mainboard" |> to_list |> List.map ~f:oracle_card_of_json
            ; attractions = collection "attractions"
            ; wishboard = collection "sideboard" @ collection "wishboard"
            ; primer = deck_json |> member "primer" |> to_string
            }
          in
          validate_imported_composition deck |> Result.ok_or_failwith;
          seat, deck
        | other -> failwithf "Invalid pod entry: %s" (Yojson.Safe.to_string other) ())
    in
    Ok entries
  with
  | exn -> Error (sprintf "Failed to load pod JSON %s: %s" filename (Exn.to_string exn))
;;

let proto_types_of_core (types : Quadrille_core.Card_metadata.Card_type.t list)
  : Card.Card_type.t list
  =
  let mapped =
    List.filter_map types ~f:(function
      | Land -> Some Card.Card_type.Land
      | Creature -> Some Card.Card_type.Creature
      | Artifact -> Some Card.Card_type.Artifact
      | Enchantment -> Some Card.Card_type.Enchantment
      | Instant -> Some Card.Card_type.Instant
      | Sorcery -> Some Card.Card_type.Sorcery
      | Planeswalker | Battle -> Some Card.Card_type.Enchantment
      | Kindred -> None)
    |> List.dedup_and_sort ~compare:Card.Card_type.compare
  in
  if List.is_empty mapped then [ Card.Card_type.Creature ] else mapped
;;

let proto_keywords_of_metadata (meta : Quadrille_core.Card_metadata.t)
  : Card.Keyword.t list
  =
  List.filter_map meta.keywords ~f:(function
    | Flying -> Some Card.Keyword.Flying
    | First_strike -> Some Card.Keyword.First_strike
    | Double_strike -> Some Card.Keyword.Double_strike
    | Deathtouch -> Some Card.Keyword.Deathtouch
    | Trample -> Some Card.Keyword.Trample
    | Lifelink -> Some Card.Keyword.Lifelink
    | Vigilance -> Some Card.Keyword.Vigilance
    | Haste -> Some Card.Keyword.Haste
    | Reach -> Some Card.Keyword.Reach
    | Flash -> Some Card.Keyword.Flash
    | Indestructible -> Some Card.Keyword.Indestructible
    | Menace -> Some Card.Keyword.Menace
    | _ -> None)
  |> List.dedup_and_sort ~compare:Card.Keyword.compare
;;

let colors_of_production (prod : Quadrille_core.Mana.Production.t) : Card.Color.t list =
  match prod with
  | Fixed c -> [ Card.Color.of_core c ]
  | Colorless -> []
  | Any_color -> [ W; U; B; R; G ]
  | Choice cs -> List.map cs ~f:Card.Color.of_core
;;

let infer_effect_spec (entry : Quadrille_core.Catalog.Entry.t) : Card.Effect_spec.t =
  let module Cat = Quadrille_core.Catalog in
  if Cat.Entry.is_land entry
  then (
    let cols =
      Cat.Entry.mana_productions entry
      |> List.concat_map ~f:(fun (prod, _) -> colors_of_production prod)
      |> List.dedup_and_sort ~compare:Card.Color.compare
    in
    Basic_or_dual_land cols)
  else (
    let traits = Cat.Traits.of_entry entry in
    if traits.is_mana_rock
    then (
      let cols =
        traits.mana_productions
        |> List.concat_map ~f:(fun (prod, _) -> colors_of_production prod)
        |> List.dedup_and_sort ~compare:Card.Color.compare
      in
      Mana_rock { produces = cols; amount = Int.max 1 traits.max_mana_produced })
    else if List.mem traits.interaction_kinds Counterspell ~equal:Cat.Interaction_kind.equal
    then Counter_target_spell { noncreature_only = false }
    else if List.mem traits.interaction_kinds Board_wipe ~equal:Cat.Interaction_kind.equal
    then Board_wipe_creatures
    else if List.mem traits.interaction_kinds Removal ~equal:Cat.Interaction_kind.equal
    then
      if Cat.Entry.is_creature entry
      then Etb_destroy_target_creature
      else Destroy_target_permanent { nonland_only = true; creatures_only = false }
    else if traits.is_card_draw
    then (
      let amt = Int.max 1 traits.draw_amount in
      if Cat.Entry.is_permanent entry then Etb_draw amt else Draw_cards amt)
    else Vanilla_creature)
;;

let oracle_card_of_catalog_entry
      ?(metadata : Quadrille_core.Card_metadata.t option)
      (entry : Quadrille_core.Catalog.Entry.t)
  : Card.Oracle_card.t
  =
  let module Cat = Quadrille_core.Catalog in
  let types = proto_types_of_core entry.card_types in
  let is_legendary = Cat.Entry.is_legendary entry in
  let mana_cost = Card.Mana_cost.of_core entry.mana_cost in
  let core_ci =
    match metadata with
    | Some m ->
      let face_land_colors =
        List.concat_map m.faces ~f:(fun face ->
          if Metadata.Face.is_land face
          then Metadata.basic_land_type_colors face.subtypes
          else [])
      in
      Quadrille_core.Color_identity.to_list (Metadata.effective_color_identity m)
      @ face_land_colors
    | None ->
      (* CR 903.4. Simulated mana production can both omit colors and
         add ones that aren't in a card's identity. Match the entire row. *)
      (match Oracle_colors.catalog entry.name with
       | Some (expected, colors)
         when String.equal expected
                (Cat.Entry.sexp_of_t entry |> Sexp.to_string_mach
                 |> Md5.digest_string |> Md5.to_hex) ->
         List.map colors ~f:Card.Color.to_core
       | _ -> Cat.Entry.color_identity entry)
  in
  let color_identity =
    let land_colors =
      if Cat.Entry.is_land entry then Metadata.basic_land_type_colors entry.subtypes else []
    in
    List.map (core_ci @ land_colors) ~f:Card.Color.of_core
    |> List.dedup_and_sort ~compare:Card.Color.compare
  in
  let oracle_text =
    match metadata with
    | Some m -> m.oracle_text
    | None -> ""
  in
  let keywords =
    let from_meta =
      match metadata with
      | Some m -> proto_keywords_of_metadata m
      | None -> []
    in
    let from_haste =
      if Cat.Entry.has_haste entry then [ Card.Keyword.Haste ] else []
    in
    List.dedup_and_sort (from_meta @ from_haste) ~compare:Card.Keyword.compare
  in
  let power, toughness =
    if List.mem types Card.Card_type.Creature ~equal:Card.Card_type.equal
    then (
      let default_pt = Int.max 1 (Int.min 6 (Card.Mana_cost.mana_value mana_cost)) in
      ( Some (Option.value entry.power ~default:default_pt)
      , Some (Option.value entry.toughness ~default:default_pt) ))
    else entry.power, entry.toughness
  in
  { name = entry.name
  ; mana_cost
  ; types
  ; is_legendary
  ; color_identity
  ; oracle_text
  ; power
  ; toughness
  ; keywords
  ; effect_spec = infer_effect_spec entry
  }
;;

let basic_land_entry_opt name =
  let module Cat = Quadrille_core.Catalog in
  let module Mana = Quadrille_core.Mana in
  let make_basic color =
    Cat.Entry.make
      ~name
      ~supertypes:[ Basic ]
      ~card_types:[ Land ]
      ~abilities:[ Mana_producer { produces = Mana.Production.Fixed color; amount = 1 } ]
      ()
  in
  match String.lowercase (String.strip name) with
  | "plains" | "snow-covered plains" -> Some (make_basic White)
  | "island" | "snow-covered island" -> Some (make_basic Blue)
  | "swamp" | "snow-covered swamp" -> Some (make_basic Black)
  | "mountain" | "snow-covered mountain" -> Some (make_basic Red)
  | "forest" | "snow-covered forest" -> Some (make_basic Green)
  | "wastes" | "snow-covered wastes" ->
    Some
      (Cat.Entry.make
         ~name
         ~supertypes:[ Basic ]
         ~card_types:[ Land ]
         ~abilities:[ Mana_producer { produces = Mana.Production.Colorless; amount = 1 } ]
         ())
  | _ -> None
;;

let entry_of_inline_spec ~name (spec : string) : Quadrille_core.Catalog.Entry.t option =
  let parts = String.split spec ~on:'|' |> List.map ~f:String.strip in
  match parts with
  | cost_str :: type_str :: rest ->
    (match Quadrille_core.Mana.Cost.of_string cost_str with
     | Error _ -> None
     | Ok mana_cost ->
       let tl = Quadrille_core.Card_metadata.Type_line.parse type_str in
       if List.is_empty tl.card_types
       then None
       else (
         let tag_str = List.hd rest |> Option.value ~default:"" |> String.lowercase in
         let abilities = Queue.create () in
         if String.is_substring tag_str ~substring:"draw"
         then Queue.enqueue abilities (Quadrille_core.Catalog.Ability.Card_draw 2);
         if String.is_substring tag_str ~substring:"counter"
         then
           Queue.enqueue abilities (Quadrille_core.Catalog.Ability.Interaction Counterspell);
         if String.is_substring tag_str ~substring:"removal"
         then Queue.enqueue abilities (Quadrille_core.Catalog.Ability.Interaction Removal);
         if String.is_substring tag_str ~substring:"wipe"
         then Queue.enqueue abilities (Quadrille_core.Catalog.Ability.Interaction Board_wipe);
         if String.is_substring tag_str ~substring:"ramp"
            || String.is_substring tag_str ~substring:"mana"
         then
           Queue.enqueue
             abilities
             (Quadrille_core.Catalog.Ability.Mana_producer
                { produces = Quadrille_core.Mana.Production.Colorless; amount = 1 });
         Some
           (Quadrille_core.Catalog.Entry.make
              ~name
              ~mana_cost
              ~supertypes:tl.supertypes
              ~card_types:tl.card_types
              ~subtypes:tl.subtypes
              ~abilities:(Queue.to_list abilities)
              ())))
  | _ -> None
;;

let resolve_decklist_entry
      ~(catalog : Quadrille_core.Catalog.t option)
      ~(is_commander : bool)
      (entry : Quadrille_core.Decklist.Entry.t)
  : (Quadrille_core.Catalog.Entry.t * Metadata.t option) option
  =
  let module Cat = Quadrille_core.Catalog in
  (* A valid inline spec is explicit metadata even if it happens to
     reproduce the same coarse catalog row. A trailing comment is not. *)
  let from_inline =
    Option.bind entry.inline_spec ~f:(entry_of_inline_spec ~name:entry.name)
    |> Option.map ~f:(fun ce ->
      ce, Some (Option.value entry.metadata ~default:(Cat.Entry.to_metadata ce)))
  in
  let resolved =
    match Option.bind catalog ~f:(fun cat -> Cat.find cat (normalize_name entry.name)) with
    | Some _ as found -> found
    | None ->
      (match entry.metadata with
       | Some meta ->
         Some (Cat.Entry.of_metadata ~abilities:(Cat.infer_abilities_from_metadata meta) meta)
       | None -> basic_land_entry_opt entry.name)
  in
  let resolved = Option.map resolved ~f:(fun ce -> ce, entry.metadata) in
  (* An inline tag cannot turn a known commander candidate into a different card. *)
  if is_commander
  then Option.first_some resolved from_inline
  else Option.first_some from_inline resolved
;;

let mainboard_card ~catalog (entry : Quadrille_core.Decklist.Entry.t) =
  match resolve_decklist_entry ~catalog ~is_commander:false entry with
  | Some (ce, metadata) -> oracle_card_of_catalog_entry ?metadata ce
  | None ->
    (* Keep the simulation fallback for unknown mainboard cards only. *)
    { name = entry.name
    ; mana_cost = Card.Mana_cost.make ~generic:3 []
    ; types = [ Card.Card_type.Creature ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text = ""
    ; power = Some 3
    ; toughness = Some 3
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
;;

let of_decklist ?catalog ?(allow_wishboard = false) (dl : Quadrille_core.Decklist.t)
  : (t, string) Result.t
  =
  let open Result.Let_syntax in
  match dl.commanders with
  | [] -> Error "Decklist has no commander"
  | _ :: _ :: _ :: _ -> Error "Multiple commanders are limited to two (CR 702.124)"
  | _ when List.exists dl.commanders ~f:(fun e -> e.quantity <> 1) ->
    Error "The rules engine requires exactly one copy of each commander"
  | _
    when (not (List.is_empty dl.sideboard))
         && not (allow_wishboard && Quadrille_core.Decklist.supports_wishboard dl) ->
    Error "Rules imports do not support a sideboard, maybeboard or outside-game companion"
  | primary :: rest ->
    let resolve e =
      match resolve_decklist_entry ~catalog ~is_commander:true e with
      | None -> Error (sprintf "Cannot determine commander eligibility for %s" e.name)
      | Some (source, metadata) ->
        let card = oracle_card_of_catalog_entry ?metadata source in
        let meta = Quadrille_core.Catalog.Entry.to_metadata ~oracle_text:card.oracle_text source in
        Ok (card, meta)
    in
    let%bind commander, metadata = resolve primary in
    let%bind partner =
      match rest with
      | [] -> Ok None
      | second :: _ ->
        let%map card, other = resolve second in
        Some { card; primary_subtypes = metadata.subtypes; subtypes = other.subtypes }
    in
    let%bind () =
      List.fold_result (dl.commanders @ dl.mainboard @ dl.attractions @ dl.sideboard) ~init:() ~f:(fun () e ->
        match e.metadata with
        | Some { layout = Other ("token" | "double_faced_token"); _ } ->
          Error (sprintf "%s is a token and cannot be in a deck (CR 108.2b)" e.name)
        | Some m when not (Metadata.is_commander_legal m) ->
          Error (sprintf "%s is not legal in Commander" e.name)
        | Some _ | None -> Ok ())
    in
    (* Reject extreme counts before allocating an expanded list. *)
    if List.exists (dl.mainboard @ dl.attractions @ dl.sideboard) ~f:(fun e -> e.quantity < 1 || e.quantity > 99)
    then Error "Commander decks require positive quantities and at most 99 mainboard cards"
    else (
      let expand entries =
        List.concat_map entries ~f:(fun (e : Quadrille_core.Decklist.Entry.t) ->
          let card = mainboard_card ~catalog e in
          List.init e.quantity ~f:(fun _ -> card))
      in
      let primer = Option.value dl.primer ~default:"" in
      let deck =
        { name = dl.name
        ; commander
        ; partner
        ; mainboard = expand dl.mainboard
        ; attractions = expand dl.attractions
        ; wishboard = expand dl.sideboard
        ; primer
        }
      in
      let%map () = validate_imported_deck ~commander:metadata deck in
      deck)
;;

let replace_seat (pod : (Seat.t * t) list) ~seat ~deck : (Seat.t * t) list =
  let replaced = ref false in
  let out =
    List.map pod ~f:(fun (s, d) ->
      if Seat.equal s seat
      then (
        replaced := true;
        s, deck)
      else s, d)
  in
  if !replaced then out else out @ [ seat, deck ]
;;

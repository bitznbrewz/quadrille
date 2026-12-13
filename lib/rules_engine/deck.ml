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

let proto_color_of_core : Quadrille_core.Color.t -> Card.Color.t = function
  | White -> W
  | Blue -> U
  | Black -> B
  | Red -> R
  | Green -> G
;;

let proto_mana_cost_of_core (c : Quadrille_core.Mana.Cost.t) : Card.Mana_cost.t =
  let repeat col n = List.init (Int.max 0 n) ~f:(fun _ -> col) in
  let extra_generic = ref (Int.max 0 c.generic + Int.max 0 c.colorless + Int.max 0 c.snow) in
  let extra_colored = Queue.create () in
  List.iter c.special_pips ~f:(function
    | Hybrid (a, _) -> Queue.enqueue extra_colored (proto_color_of_core a)
    | Two_brid _ -> extra_generic := !extra_generic + 2
    | Colorless_hybrid a -> Queue.enqueue extra_colored (proto_color_of_core a)
    | Phyrexian a -> Queue.enqueue extra_colored (proto_color_of_core a)
    | Hybrid_phyrexian (a, _) -> Queue.enqueue extra_colored (proto_color_of_core a));
  let colored =
    repeat Card.Color.W c.white
    @ repeat Card.Color.U c.blue
    @ repeat Card.Color.B c.black
    @ repeat Card.Color.R c.red
    @ repeat Card.Color.G c.green
    @ Queue.to_list extra_colored
  in
  { generic = !extra_generic; colored }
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
    | First_strike | Double_strike -> Some Card.Keyword.First_strike
    | Deathtouch -> Some Card.Keyword.Deathtouch
    | Trample -> Some Card.Keyword.Trample
    | Lifelink -> Some Card.Keyword.Lifelink
    | Vigilance -> Some Card.Keyword.Vigilance
    | Haste -> Some Card.Keyword.Haste
    | Reach -> Some Card.Keyword.Reach
    | Flash -> Some Card.Keyword.Flash
    | Indestructible -> Some Card.Keyword.Indestructible
    | _ -> None)
  |> List.dedup_and_sort ~compare:Card.Keyword.compare
;;

let colors_of_production (prod : Quadrille_core.Mana.Production.t) : Card.Color.t list =
  match prod with
  | Fixed c -> [ proto_color_of_core c ]
  | Colorless -> []
  | Any_color -> [ W; U; B; R; G ]
  | Choice cs -> List.map cs ~f:proto_color_of_core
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
  let mana_cost = proto_mana_cost_of_core entry.mana_cost in
  let core_ci =
    match metadata with
    | Some m when not (List.is_empty (Quadrille_core.Color_identity.to_list m.color_identity)) ->
      Quadrille_core.Color_identity.to_list m.color_identity
    | _ -> Cat.Entry.color_identity entry
  in
  let color_identity =
    List.map core_ci ~f:proto_color_of_core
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
  : Card.Oracle_card.t
  =
  let module Cat = Quadrille_core.Catalog in
  let from_inline =
    Option.bind entry.inline_spec ~f:(entry_of_inline_spec ~name:entry.name)
  in
  let cat_entry =
    match from_inline with
    | Some ce -> Some ce
    | None ->
      (match catalog with
       | Some cat ->
         (match Cat.find cat entry.name with
          | Some found -> Some found
          | None ->
            (match entry.metadata with
             | Some meta -> Some (Cat.resolve_metadata cat meta)
             | None -> basic_land_entry_opt entry.name))
       | None ->
         (match entry.metadata with
          | Some meta ->
            Some (Cat.Entry.of_metadata ~abilities:(Cat.infer_abilities_from_metadata meta) meta)
          | None -> basic_land_entry_opt entry.name))
  in
  match cat_entry with
  | Some ce ->
    let card = oracle_card_of_catalog_entry ?metadata:entry.metadata ce in
    if is_commander
    then
      { card with
        is_legendary = true
      ; types =
          (if List.mem card.types Creature ~equal:Card.Card_type.equal
           then card.types
           else Creature :: card.types)
      ; power = Some (Option.value card.power ~default:3)
      ; toughness = Some (Option.value card.toughness ~default:3)
      }
    else card
  | None ->
    (* Unknown card outside catalog/metadata: safe deterministic fallback *)
    { name = entry.name
    ; mana_cost = Card.Mana_cost.make ~generic:3 []
    ; types = [ Card.Card_type.Creature ]
    ; is_legendary = is_commander
    ; color_identity = []
    ; oracle_text = ""
    ; power = Some 3
    ; toughness = Some 3
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
;;

let of_decklist ?catalog (dl : Quadrille_core.Decklist.t) : (t, string) Result.t =
  match dl.commanders with
  | [] -> Error "Decklist has no commander"
  | primary :: extra_commanders ->
    let commander = resolve_decklist_entry ~catalog ~is_commander:true primary in
    let extra_cards =
      List.concat_map extra_commanders ~f:(fun e ->
        let c = resolve_decklist_entry ~catalog ~is_commander:false e in
        List.init (Int.max 0 e.quantity) ~f:(fun _ -> c))
    in
    let main_cards =
      List.concat_map dl.mainboard ~f:(fun e ->
        let c = resolve_decklist_entry ~catalog ~is_commander:false e in
        List.init (Int.max 0 e.quantity) ~f:(fun _ -> c))
    in
    let merged_ci =
      List.concat_map (commander :: extra_cards) ~f:(fun c -> c.color_identity)
      |> List.dedup_and_sort ~compare:Card.Color.compare
    in
    let commander =
      if List.is_empty extra_commanders
      then commander
      else { commander with color_identity = merged_ci }
    in
    let primer = Option.value dl.primer ~default:"" in
    Ok
      { name = dl.name
      ; commander
      ; mainboard = extra_cards @ main_cards
      ; primer
      }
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

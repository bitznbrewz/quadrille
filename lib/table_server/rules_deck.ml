open! Core
open Async
open Quadrille_table
module P_card = Quadrille_protocol.Card
module Metadata = Quadrille_core.Card_metadata
module Deck = Quadrille_rules.Deck

type prepared_deck =
  { deck : Quadrille_rules.Deck.t
  ; card_art : Card_ref.t String.Map.t
  ; commander_name : string
  ; deck_name : string
  }

let normalize_name name = String.lowercase (String.strip name)

let has_art (card : Card_ref.t) =
  Option.is_some card.scryfall_id
  || List.exists card.faces ~f:(fun f ->
    Option.is_some f.image_uri
    || Option.is_some f.image_uri_small
    || Option.is_some f.image_uri_large
    || Option.is_some f.art_crop_uri)
;;

let add_card_art map (card : Card_ref.t) =
  let insert acc raw_name =
    let key = normalize_name raw_name in
    if String.is_empty key
    then acc
    else
      Map.update acc key ~f:(function
        | None -> card
        | Some existing ->
          if has_art card && not (has_art existing) then card else existing)
  in
  let acc = insert map card.name in
  match card.faces with
  | front :: _ when not (String.equal (normalize_name front.name) (normalize_name card.name))
    -> insert acc front.name
  | _ -> acc
;;

let build_art_map cards = List.fold cards ~init:String.Map.empty ~f:add_card_art

let face_colors ~type_line ~mana_cost ~oracle_text =
  let land_colors =
    Metadata.Type_line.parse_faces type_line
    |> List.concat_map ~f:(fun tl ->
      if List.mem tl.card_types Land ~equal:Metadata.Card_type.equal
      then Metadata.basic_land_type_colors tl.subtypes
      else [])
  in
  Metadata.oracle_mana_colors mana_cost @ Metadata.oracle_mana_colors oracle_text @ land_colors
;;

(* The protocol's mana projection has only generic and colored pips.
   Parse the original printed cost before that information is lost. *)
let parse_cr_mana_cost_str (s : string) : (Quadrille_rules.Cr_types.Cr_mana_cost.t, string) Result.t =
  let trimmed = String.strip s in
  if String.is_empty trimmed
  then Error "Empty mana cost, use {0} for zero"
  else if String.equal trimmed "{0}" || String.equal trimmed "0"
  then Ok Quadrille_rules.Cr_types.Cr_mana_cost.zero
  else (
    match Quadrille_core.Mana.Cost.of_string trimmed with
    (* The CR mana type cannot preserve these payment alternatives. *)
    | Ok c
      when c.snow > 0
           || List.exists c.special_pips ~f:(function
             | Two_brid _ | Colorless_hybrid _ | Hybrid_phyrexian _ -> true
             | Hybrid _ | Phyrexian _ -> false) ->
      Error (sprintf "Unsupported mana cost %S" trimmed)
    | Ok c -> Ok (Quadrille_rules.Cr_types.Cr_mana_cost.of_core c)
    | Error err ->
      Error (sprintf "Invalid mana cost %S: %s" trimmed (Error.to_string_hum err)))
;;

let printed_cost_override (card : Card_ref.t) =
  let text =
    match card.faces with
    | front :: _ when not (String.is_empty (String.strip front.mana_cost)) -> front.mana_cost
    | _ -> Metadata.front_face_name card.mana_cost
  in
  if String.is_empty (String.strip text) then Ok None
  else Result.map (parse_cr_mana_cost_str text) ~f:(fun cost ->
    let module Cost = Quadrille_rules.Cr_types.Cr_mana_cost in
    let projected = Cost.of_protocol (Bot_bridge.card_ref_to_oracle card).mana_cost in
    Option.some_if (not (Cost.equal cost projected)) cost)
;;

let card_ref_to_enriched_oracle (card : Card_ref.t) : P_card.Oracle_card.t =
  let base = Bot_bridge.card_ref_to_oracle card in
  let extra_colors =
    match card.faces with
    | [] ->
      face_colors ~type_line:card.type_line ~mana_cost:card.mana_cost ~oracle_text:card.oracle_text
    | faces ->
      List.concat_map faces ~f:(fun (f : Card_face.t) ->
        face_colors ~type_line:f.type_line ~mana_cost:f.mana_cost ~oracle_text:f.oracle_text)
  in
  let color_identity =
    base.color_identity @ List.map extra_colors ~f:P_card.Color.of_core
    |> List.dedup_and_sort ~compare:P_card.Color.compare
  in
  (* Color indicators and color-defining abilities do not survive the
     table's projection. Match all faces of an actual Scryfall result, so
     a custom card with the same name keeps its own rules text. *)
  let color_identity =
    match card.scryfall_id, Quadrille_rules.Oracle_colors.table base.name with
    | Some _, Some (expected, colors) ->
      let digest =
        List.map card.faces ~f:(fun face ->
          face.name, face.type_line, face.mana_cost, face.oracle_text)
        |> [%sexp_of: (string * string * string * string) list]
        |> Sexp.to_string_mach
        |> Md5.digest_string
        |> Md5.to_hex
      in
      if String.equal digest expected then colors else color_identity
    | _ -> color_identity
  in
  { base with color_identity }
;;

let of_card_refs
      ~name
      ?(primer = "")
      ~(commanders : Card_ref.t list)
      ?(attractions = [])
      ?(wishboard = [])
      ~(mainboard : Card_ref.t list)
      ()
  : (prepared_deck, string) Result.t
  =
  match commanders with
  | [] -> Error "Deck must specify a commander"
  | _ :: _ :: _ :: _ -> Error "Multiple commanders are limited to two"
  | primary_cmd :: rest ->
    let open Result.Let_syntax in
    (* Token status does not survive lowering to Oracle_card. Scryfall
       references can carry only the layout, with [is_token] unset. *)
    let%bind () =
      match
        List.find (commanders @ mainboard @ attractions @ wishboard) ~f:(fun card ->
          card.is_token
          || String.equal card.layout "token"
          || String.equal card.layout "double_faced_token"
          || String.is_prefix card.type_line ~prefix:"Token ")
      with
      | None -> Ok ()
      | Some card ->
        Error (sprintf "%s is a token and cannot be in a deck (CR 108.2b)" card.name)
    in
    let commander = card_ref_to_enriched_oracle primary_cmd in
    let front_type (c : Card_ref.t) =
      let type_line = match c.faces with front :: _ -> front.type_line | [] -> c.type_line in
      Metadata.Type_line.parse (Metadata.front_face_name type_line)
    in
    let tl = front_type primary_cmd in
    let partner =
      Option.map (List.hd rest) ~f:(fun other ->
        { Deck.card = card_ref_to_enriched_oracle other
        ; primary_subtypes = tl.subtypes
        ; subtypes = (front_type other).subtypes
        })
    in
    let metadata =
      Metadata.make
        ~name:commander.name
        ~supertypes:tl.supertypes
        ~card_types:tl.card_types
        ~subtypes:tl.subtypes
        ~oracle_text:commander.oracle_text
        ?power:commander.power
        ?toughness:commander.toughness
        ()
    in
    let mainboard_oracles = List.map mainboard ~f:card_ref_to_enriched_oracle in
    let deck : Deck.t =
      { name
      ; commander
      ; partner
      ; mainboard = mainboard_oracles
      ; attractions = List.map attractions ~f:card_ref_to_enriched_oracle
      ; wishboard = List.map wishboard ~f:card_ref_to_enriched_oracle
      ; primer = String.strip primer
      }
    in
    let commander_name = Deck.commander_name deck in
    let deck =
      if String.is_empty deck.primer
      then { deck with primer = sprintf "Commander deck led by %s." commander_name }
      else deck
    in
    (match Quadrille_rules.Deck.validate_imported_deck ~commander:metadata deck with
     | Error err -> Error err
     | Ok () ->
       let card_art = build_art_map (commanders @ mainboard @ attractions @ wishboard) in
       Ok { deck; card_art; commander_name; deck_name = name })
;;

let of_preset ~scryfall (preset : Bot_decks.Preset.t)
  : (prepared_deck, string) Deferred.Result.t
  =
  match preset.kind with
  | `Pod_deck deck ->
    (match Quadrille_rules.Deck.validate_commander_legality deck with
     | Error err -> return (Error err)
     | Ok () ->
       let fallback_cards =
         List.map (Deck.cards deck) ~f:Bot_decks.oracle_card_to_card_ref
       in
       let%map card_art =
         match%map Bot_decks.resolve_preset ~scryfall preset with
         | Ok (commanders, mainboard, _warnings) ->
           let resolved_art = build_art_map (commanders @ mainboard) in
           List.fold fallback_cards ~init:resolved_art ~f:add_card_art
         | Error _ -> build_art_map fallback_cards
       in
       Ok
         { deck
         ; card_art
         ; commander_name = Deck.commander_name deck
         ; deck_name = deck.name
         })
  | `Text_deck text ->
    (match%map Scryfall.resolve_sections ~auxiliary:`Rules scryfall text with
     | Error err -> Error (Error.to_string_hum err)
     | Ok (commanders, mainboard, attractions, wishboard, _warnings) ->
       of_card_refs
         ~name:preset.name
         ~primer:preset.primer
         ~commanders
         ~mainboard
         ~attractions
         ~wishboard
         ())
;;

let lookup_card_ref
      ~(art_by_name : Card_ref.t String.Map.t)
      (oracle : P_card.Oracle_card.t)
  : Card_ref.t
  =
  let oracle_power = Option.map oracle.power ~f:Int.to_string in
  let oracle_toughness = Option.map oracle.toughness ~f:Int.to_string in
  match Map.find art_by_name (normalize_name oracle.name) with
  | Some ref_card ->
    let power = Option.first_some ref_card.power oracle_power in
    let toughness = Option.first_some ref_card.toughness oracle_toughness in
    if [%equal: string option] power ref_card.power
       && [%equal: string option] toughness ref_card.toughness
    then ref_card
    else { ref_card with power; toughness }
  | None ->
    let fallback = Bot_decks.oracle_card_to_card_ref oracle in
    let is_token =
      fallback.is_token
      || String.is_substring (String.lowercase oracle.name) ~substring:"token"
    in
    if Bool.equal is_token fallback.is_token then fallback else { fallback with is_token }
;;

(* Stack previews and rules-mode objects read the first face. Keep the
   physical card and its art map intact for the next zone change. *)
let show_face (card : Card_ref.t) (face : Card_face.t) =
  { card with
    name = face.name
  ; type_line = face.type_line
  ; mana_cost = face.mana_cost
  ; oracle_text = face.oracle_text
  ; power = face.power
  ; toughness = face.toughness
  ; loyalty = face.loyalty
  ; faces = face :: List.filter card.faces ~f:(fun f -> not (String.equal f.name face.name))
  }
;;

let lookup_face_ref ~art_by_name ~physical (active : P_card.Oracle_card.t) =
  let lookup = lookup_card_ref ~art_by_name in
  if P_card.Oracle_card.equal physical active
  then lookup physical
  else (
    let card = lookup physical in
    let displayed =
      match List.find card.faces ~f:(fun face -> String.equal face.name active.name) with
      | Some face -> show_face card face
      | None -> lookup active
    in
    (* A physical split card may carry the combined value. The active
       face has its own printed cost, including both halves of a hybrid pip. *)
    let mana_cost =
      match (Quadrille_rules.Cr_card_dsl.lookup active).mana_cost_override with
      | Some cost -> Quadrille_rules.Cr_types.Cr_mana_cost.to_string cost
      | None -> displayed.mana_cost
    in
    let oracle_text =
      match card.faces with
      | [ face ] when String.equal face.name active.name && not (String.is_empty active.oracle_text) ->
        active.oracle_text
      | _ -> displayed.oracle_text
    in
    let faces =
      match displayed.faces with
      | [] -> []
      | first :: rest -> { first with mana_cost; oracle_text } :: rest
    in
    { displayed with
      faces
    ; mana_cost
    ; oracle_text
    ; cmc = P_card.Oracle_card.mana_value active
    ; is_land = P_card.Oracle_card.is_land active
    ; is_permanent = P_card.Oracle_card.is_permanent active
    })
;;

let preview_cards (prepared : prepared_deck) =
  let lookup = lookup_card_ref ~art_by_name:prepared.card_art in
  List.map (Deck.commanders prepared.deck) ~f:lookup, List.map prepared.deck.mainboard ~f:lookup
;;

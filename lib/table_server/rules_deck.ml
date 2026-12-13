open! Core
open Async
open Quadrille_table
module P_card = Quadrille_protocol.Card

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

let strip_parenthesized_reminder_text (s : string) : string =
  let buf = Buffer.create (String.length s) in
  let depth = ref 0 in
  String.iter s ~f:(fun ch ->
    match ch with
    | '(' -> incr depth
    | ')' -> if !depth > 0 then decr depth
    | _ -> if !depth = 0 then Buffer.add_char buf ch);
  Buffer.contents buf
;;

let colors_from_braced_symbols (text : string) : P_card.Color.t list =
  let clean = strip_parenthesized_reminder_text text in
  let len = String.length clean in
  let colors = ref [] in
  let add_char = function
    | 'W' | 'w' -> colors := P_card.Color.W :: !colors
    | 'U' | 'u' -> colors := P_card.Color.U :: !colors
    | 'B' | 'b' -> colors := P_card.Color.B :: !colors
    | 'R' | 'r' -> colors := P_card.Color.R :: !colors
    | 'G' | 'g' -> colors := P_card.Color.G :: !colors
    | _ -> ()
  in
  let i = ref 0 in
  while !i < len do
    if Char.equal clean.[!i] '{'
    then (
      let j = ref (!i + 1) in
      while !j < len && not (Char.equal clean.[!j] '}') do
        incr j
      done;
      if !j < len
      then (
        let sym = String.sub clean ~pos:(!i + 1) ~len:(!j - !i - 1) in
        String.iter sym ~f:add_char;
        i := !j + 1)
      else i := len)
    else incr i
  done;
  !colors
;;

let colors_from_basic_land_types (type_line : string) : P_card.Color.t list =
  let tl = String.lowercase type_line in
  [ "plains", P_card.Color.W
  ; "island", P_card.Color.U
  ; "swamp", P_card.Color.B
  ; "mountain", P_card.Color.R
  ; "forest", P_card.Color.G
  ]
  |> List.filter_map ~f:(fun (sub, c) ->
    if String.is_substring tl ~substring:sub then Some c else None)
;;

let dedup_colors (colors : P_card.Color.t list) : P_card.Color.t list =
  List.dedup_and_sort colors ~compare:P_card.Color.compare
;;

let card_ref_to_enriched_oracle (card : Card_ref.t) : P_card.Oracle_card.t =
  let base = Bot_bridge.card_ref_to_oracle card in
  let extra_colors =
    let from_faces =
      match card.faces with
      | [] ->
        colors_from_braced_symbols card.oracle_text
        @ if card.is_land then colors_from_basic_land_types card.type_line else []
      | faces ->
        List.concat_map faces ~f:(fun (f : Card_face.t) ->
          colors_from_braced_symbols f.mana_cost
          @ colors_from_braced_symbols f.oracle_text
          @
          if card.is_land || String.is_substring (String.lowercase f.type_line) ~substring:"land"
          then colors_from_basic_land_types f.type_line
          else [])
    in
    from_faces
  in
  let color_identity = dedup_colors (base.color_identity @ extra_colors) in
  { base with color_identity }
;;

let of_card_refs
      ~name
      ?(primer = "")
      ~(commanders : Card_ref.t list)
      ~(mainboard : Card_ref.t list)
      ()
  : (prepared_deck, string) Result.t
  =
  match commanders with
  | [] -> Error "Deck must specify a commander"
  | primary_cmd :: extra_cmds ->
    let primary_oracle = card_ref_to_enriched_oracle primary_cmd in
    let extra_oracles = List.map extra_cmds ~f:card_ref_to_enriched_oracle in
    let merged_color_identity =
      dedup_colors
        (primary_oracle.color_identity
         @ List.concat_map extra_oracles ~f:(fun c -> c.color_identity))
    in
    let commander = { primary_oracle with color_identity = merged_color_identity } in
    let mainboard_oracles =
      extra_oracles @ List.map mainboard ~f:card_ref_to_enriched_oracle
    in
    let deck_primer =
      let trimmed = String.strip primer in
      if String.is_empty trimmed
      then sprintf "Commander deck led by %s." commander.name
      else trimmed
    in
    let deck : Quadrille_rules.Deck.t =
      { name; commander; mainboard = mainboard_oracles; primer = deck_primer }
    in
    (match Quadrille_rules.Deck.validate_commander_legality deck with
     | Error err -> Error err
     | Ok () ->
       let card_art = build_art_map (commanders @ mainboard) in
       Ok { deck; card_art; commander_name = commander.name; deck_name = name })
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
         Bot_decks.oracle_card_to_card_ref deck.commander
         :: List.map deck.mainboard ~f:Bot_decks.oracle_card_to_card_ref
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
         ; commander_name = deck.commander.name
         ; deck_name = deck.name
         })
  | `Text_deck _ ->
    (match%map Bot_decks.resolve_preset ~scryfall preset with
     | Error err -> Error (Error.to_string_hum err)
     | Ok (commanders, mainboard, _warnings) ->
       of_card_refs ~name:preset.name ~primer:preset.primer ~commanders ~mainboard ())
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

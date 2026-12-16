open! Core
open Async
open Quadrille_table

module Preset = struct
  type t =
    { id : string
    ; name : string
    ; commander : string
    ; source_label : string
    ; primer : string
    ; kind :
        [ `Pod_deck of Quadrille_rules.Deck.t
        | `Text_deck of string
        ]
    }
end

let sanitize_id s =
  String.lowercase s
  |> String.map ~f:(fun c -> if Char.is_alphanum c then c else '_')
  |> String.strip ~drop:(Char.equal '_')
;;

let card_type_to_string = function
  | Quadrille_protocol.Card.Card_type.Land -> "Land"
  | Creature -> "Creature"
  | Artifact -> "Artifact"
  | Enchantment -> "Enchantment"
  | Instant -> "Instant"
  | Sorcery -> "Sorcery"
;;

let oracle_card_to_card_ref (c : Quadrille_protocol.Card.Oracle_card.t) : Card_ref.t =
  let type_parts =
    (if c.is_legendary then [ "Legendary" ] else [])
    @ List.map c.types ~f:card_type_to_string
  in
  let type_line = String.concat ~sep:" " type_parts in
  let is_land = Quadrille_protocol.Card.Oracle_card.is_land c in
  let is_permanent = Quadrille_protocol.Card.Oracle_card.is_permanent c in
  let mana_cost =
    if is_land
    then ""
    else Quadrille_protocol.Card.Mana_cost.to_string c.mana_cost
  in
  let power = Option.map c.power ~f:Int.to_string in
  let toughness = Option.map c.toughness ~f:Int.to_string in
  let cmc = Quadrille_protocol.Card.Oracle_card.mana_value c in
  Card_ref.simple
    ~type_line
    ~mana_cost
    ~oracle_text:c.oracle_text
    ?power
    ?toughness
    ~cmc
    ~is_land
    ~is_permanent
    c.name
;;

let file_exists path =
  match Sys_unix.file_exists path with
  | `Yes -> true
  | `No | `Unknown -> false
;;

let load_playgroup_presets ~repo_root : Preset.t list =
  let path = Filename.concat repo_root "data/playgroup_pod.json" in
  if not (file_exists path)
  then []
  else (
    match Quadrille_rules.Deck.load_pod_json path with
    | Error _ -> []
    | Ok entries ->
      List.mapi entries ~f:(fun idx (_seat, deck) ->
        { Preset.id = sprintf "playgroup_%d_%s" idx (sanitize_id deck.commander.name)
        ; name = deck.name
        ; commander = deck.commander.name
        ; source_label = "playgroup_pod.json"
        ; primer = deck.primer
        ; kind = `Pod_deck deck
        }))
;;

let load_text_deck_presets ~repo_root : Preset.t list =
  let dir = Filename.concat repo_root "decks" in
  match Sys_unix.is_directory dir with
  | `No | `Unknown -> []
  | `Yes ->
    let files =
      try Sys_unix.ls_dir dir |> List.sort ~compare:String.compare with
      | _ -> []
    in
    List.filter_map files ~f:(fun fname ->
      if not (String.is_suffix fname ~suffix:".txt")
      then None
      else (
        let path = Filename.concat dir fname in
        try
          let text = In_channel.read_all path in
          match Quadrille_core.Decklist.of_string text with
          | Error _ -> None
          | Ok parsed ->
            let commander =
              match parsed.commanders with
              | first :: _ -> first.name
              | [] -> Filename.chop_extension fname
            in
            let pretty_name =
              Filename.chop_extension fname
              |> String.tr ~target:'_' ~replacement:' '
              |> String.split ~on:' '
              |> List.map ~f:String.capitalize
              |> String.concat ~sep:" "
            in
            Some
              { Preset.id = "deck_" ^ sanitize_id (Filename.chop_extension fname)
              ; name = pretty_name
              ; commander
              ; source_label = "decks/" ^ fname
              ; primer = sprintf "Commander deck led by %s." commander
              ; kind = `Text_deck text
              }
        with
        | _ -> None))
;;

let load_sample_presets () : Preset.t list =
  List.mapi Quadrille_rules.Sample_decks.default_pod ~f:(fun idx (_seat, deck) ->
    { Preset.id = sprintf "sample_%d_%s" idx (sanitize_id deck.commander.name)
    ; name = deck.name
    ; commander = deck.commander.name
    ; source_label = "Built-in Sample"
    ; primer = deck.primer
    ; kind = `Pod_deck deck
    })
;;

let load_presets ?(repo_root = ".") () : Preset.t list =
  let playgroup = load_playgroup_presets ~repo_root in
  let text_decks = load_text_deck_presets ~repo_root in
  let samples = load_sample_presets () in
  playgroup @ text_decks @ samples
;;

(* Sample_decks uses fictional cards with their own rules. These names supply
   artwork only, and only when the original name didn't resolve. *)
let sample_art_alias =
  let aliases =
    String.Caseless.Map.of_alist_exn
      [ "Grand Arbiter Valen", "Grand Arbiter Augustin IV"
      ; "Sun Titan Sentinel", "Sun Titan"
      ; "Aurelia, Warblade", "Aurelia, the Warleader"
      ; "Gisela's Vanguard", "Gisela, Blade of Goldnight"
      ; "Inferno Pursuer", "Inferno Titan"
      ; "Meren of the Rot", "Meren of Clan Nel Toth"
      ; "Questing Viper", "Questing Beast"
      ; "Gray Merchant", "Gray Merchant of Asphodel"
      ; "Xenagos's Champion", "Xenagos, God of Revels"
      ; "Ruric's Hydra", "Kalonian Hydra"
      ; "Ghalta's Herald", "Ghalta, Primal Hunger"
      ]
  in
  fun name -> Map.find aliases (String.strip name)
;;

let with_art_from (card : Card_ref.t) (source : Card_ref.t) =
  let faces =
    match card.faces, source.faces with
    | face :: rest, art :: _ ->
      { face with
        image_uri = art.image_uri
      ; image_uri_small = art.image_uri_small
      ; image_uri_large = art.image_uri_large
      ; art_crop_uri = art.art_crop_uri
      }
      :: rest
    | _ -> card.faces
  in
  { card with scryfall_id = source.scryfall_id; faces }
;;

let merge_scryfall_and_oracle
      ~(oracle : Quadrille_protocol.Card.Oracle_card.t)
      ~(find : string -> Card_ref.t option)
  : Card_ref.t
  =
  let fallback = oracle_card_to_card_ref oracle in
  match find oracle.name with
  | None ->
    Option.bind (sample_art_alias oracle.name) ~f:find
    |> Option.value_map ~default:fallback ~f:(with_art_from fallback)
  | Some scry ->
    (* Keep Scryfall artwork & richer text when resolved, but fill any empty metadata
       (such as in test fixtures or offline fallbacks) from the Oracle_card record. *)
    let mana_cost =
      if String.is_empty (String.strip scry.mana_cost)
      then fallback.mana_cost
      else scry.mana_cost
    in
    let oracle_text =
      if String.is_empty (String.strip scry.oracle_text)
      then fallback.oracle_text
      else scry.oracle_text
    in
    let type_line =
      if String.is_empty (String.strip scry.type_line)
      then fallback.type_line
      else scry.type_line
    in
    let power = Option.first_some scry.power fallback.power in
    let toughness = Option.first_some scry.toughness fallback.toughness in
    let cmc = if scry.cmc > 0 || fallback.cmc = 0 then scry.cmc else fallback.cmc in
    let faces =
      match scry.faces with
      | f :: rest ->
        let f' =
          { f with
            mana_cost =
              if String.is_empty (String.strip f.mana_cost) then mana_cost else f.mana_cost
          ; oracle_text =
              if String.is_empty (String.strip f.oracle_text)
              then oracle_text
              else f.oracle_text
          ; type_line =
              if String.is_empty (String.strip f.type_line) then type_line else f.type_line
          ; power = Option.first_some f.power power
          ; toughness = Option.first_some f.toughness toughness
          }
        in
        f' :: rest
      | [] -> fallback.faces
    in
    { scry with
      faces
    ; type_line
    ; mana_cost
    ; oracle_text
    ; power
    ; toughness
    ; cmc
    ; is_land = fallback.is_land || scry.is_land
    ; is_permanent = fallback.is_permanent || scry.is_permanent
    }
;;

let resolve_preset ~scryfall (preset : Preset.t) =
  match preset.kind with
  | `Text_deck text -> Scryfall.resolve_decklist scryfall text
  | `Pod_deck deck ->
    let names = deck.commander.name :: List.map deck.mainboard ~f:(fun c -> c.name) in
    let%map resolved_map, warnings =
      Scryfall.resolve_names ~fallback_name:sample_art_alias scryfall names
    in
    let find name = Map.find resolved_map (String.lowercase (String.strip name)) in
    let lookup oracle = merge_scryfall_and_oracle ~oracle ~find in
    let commanders = [ lookup deck.commander ] in
    let mainboard = List.map deck.mainboard ~f:lookup in
    Ok (commanders, mainboard, warnings)
;;

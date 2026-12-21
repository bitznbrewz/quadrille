open! Core
open Quadrille_table
module Core_color = Quadrille_core.Color
module Core_mana = Quadrille_core.Mana
module Core_meta = Quadrille_core.Card_metadata
module Catalog = Quadrille_core.Catalog
module P_card = Quadrille_protocol.Card
module Cr_types = Quadrille_rules.Cr_types
module Dsl = Quadrille_rules.Cr_card_dsl
module Cr_engine = Quadrille_rules.Cr_engine

(* -------------------------------------------------------------------------- *)
(* Deterministic card metadata & reminder-text helpers *)
(* -------------------------------------------------------------------------- *)

let front_face_of (card : Card_ref.t) =
  match card.faces with
  | front :: _ -> front
  | [] ->
    { Card_face.name = card.name
    ; image_uri = None
    ; image_uri_small = None
    ; image_uri_large = None
    ; art_crop_uri = None
    ; type_line = card.type_line
    ; mana_cost = card.mana_cost
    ; oracle_text = card.oracle_text
    ; power = card.power
    ; toughness = card.toughness
    ; loyalty = card.loyalty
    }
;;

let strip_reminder_text (s : string) : string =
  let buf = Buffer.create (String.length s) in
  let depth = ref 0 in
  String.iter s ~f:(fun ch ->
    match ch with
    | '(' -> incr depth
    | ')' -> if !depth > 0 then decr depth
    | _ -> if !depth = 0 then Buffer.add_char buf ch);
  Buffer.contents buf
;;

let parse_pt_opt (s : string option) : int option =
  match s with
  | None -> None
  | Some raw -> Int.of_string_opt (String.strip raw)
;;

let parse_front_type_line (card : Card_ref.t) : Core_meta.Type_line.t =
  let front = front_face_of card in
  let tl_str =
    if not (String.is_empty (String.strip front.type_line))
    then front.type_line
    else Core_meta.front_face_name card.type_line
  in
  let parsed = Core_meta.Type_line.parse tl_str in
  let card_types =
    if not (List.is_empty parsed.card_types)
    then parsed.card_types
    else if card.is_land
    then [ Core_meta.Card_type.Land ]
    else if Option.is_some (parse_pt_opt front.power)
            || Option.is_some (parse_pt_opt card.power)
    then [ Core_meta.Card_type.Creature ]
    else [ Core_meta.Card_type.Sorcery ]
  in
  { parsed with card_types }
;;

let parse_front_mana_cost (card : Card_ref.t) : Core_mana.Cost.t =
  let front = front_face_of card in
  let mc_str =
    if not (String.is_empty (String.strip front.mana_cost))
    then front.mana_cost
    else Core_meta.front_face_name card.mana_cost
  in
  match Core_mana.Cost.of_string mc_str with
  | Ok cost -> cost
  | Error _ -> Core_mana.Cost.zero
;;

let front_oracle_text (card : Card_ref.t) : string =
  let front = front_face_of card in
  if not (String.is_empty (String.strip front.oracle_text))
  then front.oracle_text
  else card.oracle_text
;;

let parse_basic_land_type_opt (s : string) : Cr_types.Basic_land_type.t option =
  match String.lowercase (String.strip s) with
  | "plains" -> Some Plains
  | "island" -> Some Island
  | "swamp" -> Some Swamp
  | "mountain" -> Some Mountain
  | "forest" -> Some Forest
  | _ -> None
;;

let extract_cr_subtypes (card : Card_ref.t) : Cr_types.Subtype.t list =
  let tl = parse_front_type_line card in
  let is_artifact =
    List.mem tl.card_types Core_meta.Card_type.Artifact ~equal:Core_meta.Card_type.equal
  in
  let is_creature =
    List.mem tl.card_types Core_meta.Card_type.Creature ~equal:Core_meta.Card_type.equal
  in
  List.filter_map tl.subtypes ~f:(fun raw ->
    let s = String.strip raw in
    match String.lowercase s with
    | "" -> None
    | "plains" -> Some (Cr_types.Subtype.Basic Plains)
    | "island" -> Some (Cr_types.Subtype.Basic Island)
    | "swamp" -> Some (Cr_types.Subtype.Basic Swamp)
    | "mountain" -> Some (Cr_types.Subtype.Basic Mountain)
    | "forest" -> Some (Cr_types.Subtype.Basic Forest)
    | "attraction" -> Some Cr_types.Subtype.Attraction
    | "class" -> Some Cr_types.Subtype.Class
    | "treasure" -> Some Cr_types.Subtype.Treasure
    | "clue" -> Some Cr_types.Subtype.Clue
    | "adventure" -> Some Cr_types.Subtype.Adventure
    | "book" -> Some Cr_types.Subtype.Book
    | "town" -> Some Cr_types.Subtype.Town
    | "cave" -> Some Cr_types.Subtype.Cave
    | "planet" -> Some Cr_types.Subtype.Planet
    | "lander" -> Some Cr_types.Subtype.Lander
    | "food" -> Some Cr_types.Subtype.Food
    | "blood" -> Some Cr_types.Subtype.Blood
    | "saga" -> Some Cr_types.Subtype.Saga
    | "equipment" -> Some Cr_types.Subtype.Equipment
    | "aura" -> Some Cr_types.Subtype.Aura
    | "vehicle" -> Some Cr_types.Subtype.Vehicle
    | _ when List.mem tl.card_types Planeswalker ~equal:Core_meta.Card_type.equal ->
      Some (Cr_types.Subtype.Planeswalker_type s)
    | _ when is_artifact && is_creature ->
      Some (Cr_types.Subtype.Artifact_creature_type s)
    | _ when is_creature -> Some (Cr_types.Subtype.Creature_type s)
    | _ -> None)
  |> List.dedup_and_sort ~compare:Cr_types.Subtype.compare
;;

let parse_braced_symbols (text : string) : string list =
  let clean = strip_reminder_text text in
  let len = String.length clean in
  let acc = Queue.create () in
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
        Queue.enqueue acc (String.sub clean ~pos:(!i + 1) ~len:(!j - !i - 1));
        i := !j + 1)
      else i := len)
    else incr i
  done;
  Queue.to_list acc
;;

let parse_proto_color_opt (s : string) : P_card.Color.t option =
  match String.uppercase (String.strip s) with
  | "W" | "WHITE" -> Some W
  | "U" | "BLUE" -> Some U
  | "B" | "BLACK" -> Some B
  | "R" | "RED" -> Some R
  | "G" | "GREEN" -> Some G
  | _ -> None
;;

let parse_core_color_opt (s : string) : Core_color.t option =
  match String.uppercase (String.strip s) with
  | "W" | "WHITE" -> Some White
  | "U" | "BLUE" -> Some Blue
  | "B" | "BLACK" -> Some Black
  | "R" | "RED" -> Some Red
  | "G" | "GREEN" -> Some Green
  | _ -> None
;;

let parse_keyword_token (raw : string) : Cr_types.Cr_keyword.t option =
  let s =
    String.strip raw
    |> String.rstrip ~drop:(fun c -> Char.equal c '.' || Char.equal c ';')
    |> String.lowercase
  in
  match s with
  | "horsemanship" -> Some Horsemanship
  | s when String.is_prefix s ~prefix:"protection_from_creature_type_" ->
    Some (Protection_from_creature_type (String.chop_prefix_exn s ~prefix:"protection_from_creature_type_"))
  | "devoid" -> Some Devoid
  | "flying" -> Some Flying
  | "first strike" | "first_strike" -> Some First_strike
  | "double strike" | "double_strike" -> Some Double_strike
  | "deathtouch" -> Some Deathtouch
  | "trample" -> Some Trample
  | "lifelink" -> Some Lifelink
  | "vigilance" -> Some Vigilance
  | "haste" -> Some Haste
  | "reach" -> Some Reach
  | "flash" -> Some Flash
  | "indestructible" -> Some Indestructible
  | "hexproof" -> Some Hexproof
  | "hexproof from instants" | "hexproof_from_instants" -> Some Hexproof_from_instants
  | "menace" -> Some Menace
  | "defender" -> Some Defender
  | "cant_be_blocked" | "can't be blocked" | "unblockable" -> Some Cant_be_blocked
  | "prowess" -> Some Prowess
  | "extort" -> Some Extort
  | "storm" -> Some Storm
  | "gravestorm" -> Some Gravestorm
  | "cascade" -> Some Cascade
  | value when String.is_prefix value ~prefix:"casualty " ->
    Option.bind (Int.of_string_opt (String.drop_prefix value 9)) ~f:(fun n ->
      Option.some_if (n >= 0) (Cr_types.Cr_keyword.Casualty n))
  | "affinity for artifacts" | "affinity_for_artifacts" -> Some Affinity_for_artifacts
  | "improvise" -> Some Improvise
  | "delve" -> Some Delve
  | "convoke" -> Some Convoke
  | "retrace" -> Some Retrace
  | "soulbond" -> Some Soulbond
  | _ ->
    let try_ward prefix =
      match String.chop_prefix s ~prefix with
      | None -> None
      | Some rest ->
        let cleaned =
          String.strip rest
          |> String.filter ~f:(fun c ->
            not (Char.equal c '{' || Char.equal c '}' || Char.equal c '_'))
        in
        Option.bind (Int.of_string_opt cleaned) ~f:(fun n ->
          if n >= 0 && n <= 10 then Some (Cr_types.Cr_keyword.Ward n) else None)
    in
    let life =
      match String.chop_prefix s ~prefix:"ward_life_" with
      | Some amount -> Int.of_string_opt amount
      | None ->
        Option.bind (String.chop_prefix s ~prefix:"ward—pay ") ~f:(fun rest ->
          Option.bind (String.chop_suffix rest ~suffix:" life") ~f:Int.of_string_opt)
    in
    match life with
    | Some n when n > 0 && n <= 20 -> Some (Ward_life n)
    | _ -> Option.first_some (try_ward "ward ") (try_ward "ward_")
;;

let extract_printed_keywords (card : Card_ref.t) : Cr_types.Cr_keyword.t list =
  let oracle = strip_reminder_text (front_oracle_text card) in
  let lines = String.split_lines oracle in
  let kws = Queue.create () in
  List.iter lines ~f:(fun raw_line ->
    let line = String.strip raw_line in
    if (not (String.is_empty line))
       && (not (String.mem line ':'))
       && (not (String.is_substring (String.lowercase line) ~substring:"when "))
       && (not (String.is_substring (String.lowercase line) ~substring:"whenever "))
       && not (String.is_substring (String.lowercase line) ~substring:"at the ")
    then (
      let parts = String.split line ~on:',' |> List.map ~f:String.strip in
      let parsed = List.map parts ~f:parse_keyword_token in
      if List.for_all parsed ~f:Option.is_some
      then List.iter parsed ~f:(Option.iter ~f:(Queue.enqueue kws))));
  Queue.to_list kws |> List.dedup_and_sort ~compare:Cr_types.Cr_keyword.compare
;;

let is_keyword_only_oracle (oracle_text : string) : Cr_types.Cr_keyword.t list option =
  let clean = strip_reminder_text oracle_text |> String.strip in
  if String.is_empty clean
  then Some []
  else (
    let lines =
      String.split_lines clean
      |> List.map ~f:String.strip
      |> List.filter ~f:(fun s -> not (String.is_empty s))
    in
    let parsed_all =
      List.concat_map lines ~f:(fun line ->
        String.split line ~on:','
        |> List.map ~f:String.strip
        |> List.filter ~f:(fun s -> not (String.is_empty s))
        |> List.map ~f:parse_keyword_token)
    in
    if List.for_all parsed_all ~f:Option.is_some
    then
      Some
        (List.filter_opt parsed_all
         |> List.dedup_and_sort ~compare:Cr_types.Cr_keyword.compare)
    else None)
;;

(* -------------------------------------------------------------------------- *)
(* Deterministic Catalog builder, sanitizer, and fast-path *)
(* -------------------------------------------------------------------------- *)

let sanitize_catalog_abilities (card : Card_ref.t) (abilities : Catalog.Ability.t list)
  : Catalog.Ability.t list
  =
  let tl = parse_front_type_line card in
  let is_land =
    card.is_land
    || List.mem tl.card_types Core_meta.Card_type.Land ~equal:Core_meta.Card_type.equal
  in
  let is_permanent =
    card.is_permanent || List.exists tl.card_types ~f:Core_meta.Card_type.is_permanent
  in
  let is_creature =
    List.mem tl.card_types Core_meta.Card_type.Creature ~equal:Core_meta.Card_type.equal
  in
  let has_printed_haste =
    List.mem
      (extract_printed_keywords card)
      Cr_types.Cr_keyword.Haste
      ~equal:Cr_types.Cr_keyword.equal
  in
  let cleaned =
    List.filter_map abilities ~f:(function
      | Catalog.Ability.Mana_producer { produces; amount } ->
        let amount = Int.clamp_exn amount ~min:1 ~max:10 in
        Some
          (Catalog.Ability.Mana_producer
             { produces = Core_mana.Production.normalize produces; amount })
      | Ramp { lands_fetched; tapped; basic_only; to_hand } ->
        if is_land
        then None
        else (
          let lands_fetched = Int.clamp_exn lands_fetched ~min:0 ~max:4 in
          let to_hand = Int.clamp_exn to_hand ~min:0 ~max:4 in
          if lands_fetched = 0 && to_hand = 0
          then None
          else Some (Ramp { lands_fetched; tapped; basic_only; to_hand }))
      | Card_draw n ->
        if n <= 0 then None else Some (Card_draw (Int.clamp_exn n ~min:1 ~max:10))
      | Tutor _ as t -> Some t
      | Interaction _ as i -> Some i
      | Extra_land_drop n ->
        if n <= 0 then None else Some (Extra_land_drop (Int.clamp_exn n ~min:1 ~max:5))
      | Landfall_draw n ->
        if n <= 0 then None else Some (Landfall_draw (Int.clamp_exn n ~min:1 ~max:5))
      | Enters_tapped -> if is_permanent then Some Enters_tapped else None
      | Enters_tapped_after n as entry -> Option.some_if (is_land && n >= 0) entry
      | Enters_tapped_unless_reveal types as entry ->
        Option.some_if (is_land && not (List.is_empty types)) entry
      | Return_land_on_entry as entry -> Option.some_if is_land entry
      | Haste -> if is_creature || has_printed_haste then Some Haste else None)
  in
  let with_haste =
    if has_printed_haste && is_creature then Catalog.Ability.Haste :: cleaned else cleaned
  in
  List.dedup_and_sort with_haste ~compare:Catalog.Ability.compare
;;

let build_catalog_entry (card : Card_ref.t) (abilities : Catalog.Ability.t list)
  : Catalog.Entry.t
  =
  let front = front_face_of card in
  let tl = parse_front_type_line card in
  let mana_cost = parse_front_mana_cost card in
  let cmc =
    let cost_cmc = Core_mana.Cost.cmc mana_cost in
    if card.cmc > 0 then card.cmc else cost_cmc
  in
  let power = Option.first_some (parse_pt_opt front.power) (parse_pt_opt card.power) in
  let toughness =
    Option.first_some (parse_pt_opt front.toughness) (parse_pt_opt card.toughness)
  in
  let clean_abilities = sanitize_catalog_abilities card abilities in
  { Catalog.Entry.name = String.strip card.name
  ; mana_cost
  ; cmc
  ; supertypes = tl.supertypes
  ; card_types = tl.card_types
  ; subtypes = tl.subtypes
  ; abilities = clean_abilities
  ; power
  ; toughness
  }
;;

let parse_simple_tap_mana_clause (clause : string)
  : (Dsl.Mana_ability_spec.t * Core_mana.Production.t * int) option
  =
  let low = String.lowercase (String.strip clause) in
  if not
       (String.is_prefix low ~prefix:"{t}: add "
        || String.is_prefix low ~prefix:"{t}: add\n")
  then None
  else if String.is_substring low ~substring:"if "
          || String.is_substring low ~substring:"unless"
          || String.is_substring low ~substring:"spend this mana only"
          || String.is_substring low ~substring:"for each"
          || String.is_substring low ~substring:"commander"
          || String.is_substring low ~substring:"damage"
          || String.is_substring low ~substring:"pay "
          || String.is_substring low ~substring:"lose "
  then None
  else if String.is_substring low ~substring:"one mana of any color"
  then Some (Dsl.Mana_ability_spec.Any_color, Core_mana.Production.Any_color, 1)
  else (
    let after_colon =
      match String.lsplit2 clause ~on:':' with
      | Some (_, rhs) -> rhs
      | None -> clause
    in
    let syms = parse_braced_symbols after_colon in
    if List.is_empty syms
    then None
    else if List.for_all syms ~f:(fun s -> String.equal (String.uppercase s) "C")
    then (
      let amt = List.length syms in
      if amt >= 1 && amt <= 3
      then
        Some
          ( Dsl.Mana_ability_spec.Colorless { amount = amt; self_damage = 0 }
          , Core_mana.Production.Colorless
          , amt )
      else None)
    else if List.for_all syms ~f:(fun s -> Option.is_some (parse_proto_color_opt s))
    then (
      let proto_cols =
        List.filter_map syms ~f:parse_proto_color_opt
        |> List.dedup_and_sort ~compare:P_card.Color.compare
      in
      let core_cols =
        List.filter_map syms ~f:parse_core_color_opt
        |> List.dedup_and_sort ~compare:Core_color.compare
      in
      let is_choice =
        String.is_substring low ~substring:" or "
        || (List.length proto_cols = 1 && List.length syms = 1)
      in
      if is_choice && not (List.is_empty proto_cols)
      then (
        let prod =
          match core_cols with
          | [ c ] -> Core_mana.Production.Fixed c
          | cs -> Core_mana.Production.Choice cs
        in
        Some (Dsl.Mana_ability_spec.Simple_colors proto_cols, prod, 1))
      else None)
    else None)
;;

let basic_land_production (card : Card_ref.t)
  : (Dsl.Mana_ability_spec.t * Core_mana.Production.t * Cr_types.Subtype.t list) option
  =
  let front_name = Core_meta.front_face_name card.name |> String.lowercase in
  let tl = parse_front_type_line card in
  let is_basic_land =
    (List.mem tl.supertypes Core_meta.Supertype.Basic ~equal:Core_meta.Supertype.equal
     && List.mem tl.card_types Core_meta.Card_type.Land ~equal:Core_meta.Card_type.equal)
    || Core_meta.is_basic_land_name front_name
  in
  if not is_basic_land
  then None
  else (
    match front_name with
    | "plains" | "snow-covered plains" ->
      Some (Simple_colors [ W ], Fixed White, [ Basic Plains ])
    | "island" | "snow-covered island" ->
      Some (Simple_colors [ U ], Fixed Blue, [ Basic Island ])
    | "swamp" | "snow-covered swamp" ->
      Some (Simple_colors [ B ], Fixed Black, [ Basic Swamp ])
    | "mountain" | "snow-covered mountain" ->
      Some (Simple_colors [ R ], Fixed Red, [ Basic Mountain ])
    | "forest" | "snow-covered forest" ->
      Some (Simple_colors [ G ], Fixed Green, [ Basic Forest ])
    | "wastes" | "snow-covered wastes" ->
      Some (Colorless { amount = 1; self_damage = 0 }, Colorless, [])
    | _ ->
      let basics = List.filter_map tl.subtypes ~f:parse_basic_land_type_opt in
      (match basics with
       | [ bt ] ->
         let pc = Cr_types.Basic_land_type.color bt in
         Some
           ( Simple_colors [ pc ]
           , Fixed (P_card.Color.to_core pc)
           , [ Cr_types.Subtype.Basic bt ] )
       | _ -> None))
;;

let is_non_mdfc_layout (layout : string) : bool =
  match String.lowercase (String.strip layout) with
  | "transform" | "adventure" | "split" | "flip" | "meld" | "reversible_card" -> true
  | _ -> false
;;

let extract_back_land (card : Card_ref.t) : Dsl.Face_def.land_face option =
  if is_non_mdfc_layout card.layout
  then None
  else (
    match card.faces with
    | _ :: back :: _ ->
      let low_tl = String.lowercase back.type_line in
      if not (String.is_substring low_tl ~substring:"land")
      then None
      else (
        let low_oracle = String.lowercase (strip_reminder_text back.oracle_text) in
        let etb =
          if String.is_substring low_oracle ~substring:"pay 3 life"
          then Dsl.Land_etb_condition.Bolt_pay_3_life
          else if String.is_substring low_oracle ~substring:"pay 2 life"
          then Dsl.Land_etb_condition.Shock_pay_2_life
          else if String.is_substring low_oracle ~substring:"enters tapped"
                  || String.is_substring
                       low_oracle
                       ~substring:"enters the battlefield tapped"
          then Dsl.Land_etb_condition.Always_tapped
          else Dsl.Land_etb_condition.Always_untapped
        in
        let colors =
          let from_syms =
            parse_braced_symbols back.oracle_text
            |> List.filter_map ~f:parse_proto_color_opt
          in
          let from_basics =
            [ "plains", P_card.Color.W
            ; "island", P_card.Color.U
            ; "swamp", P_card.Color.B
            ; "mountain", P_card.Color.R
            ; "forest", P_card.Color.G
            ]
            |> List.filter_map ~f:(fun (sub, col) ->
              if String.is_substring low_tl ~substring:sub then Some col else None)
          in
          List.dedup_and_sort (from_syms @ from_basics) ~compare:P_card.Color.compare
        in
        let line = Core_meta.Type_line.parse back.type_line in
        let land_types = List.filter_map line.subtypes ~f:parse_basic_land_type_opt in
        Some
          { Dsl.Face_def.name = back.name; colors; land_types; etb
          ; oracle_text = back.oracle_text
          ; is_legendary = List.mem line.supertypes Legendary ~equal:Core_meta.Supertype.equal
          })
    | _ -> None)
;;

let face_has_basic_land_type (face : Card_face.t) : bool =
  let low_tl = String.lowercase face.type_line in
  List.exists [ "plains"; "island"; "swamp"; "mountain"; "forest" ] ~f:(fun bt ->
    String.is_substring low_tl ~substring:bt)
;;

let is_etb_tapped_or_pay_life_line ~name line =
  (* Pay-life text is modeled only for the complete optional as-entry clause.
     An additional instruction on the same line still requires Partial. *)
  let low = String.lowercase line in
  List.exists [ "this land"; String.lowercase name ] ~f:(fun subject ->
    String.equal low (subject ^ " enters tapped.")
    || List.exists [ 2; 3 ] ~f:(fun cost ->
         String.equal low
           (sprintf "as %s enters, you may pay %d life. if you don't, it enters tapped."
              subject cost)))
;;

let is_pure_mana_only_land_face (face : Card_face.t) : bool =
  let low_tl = String.lowercase face.type_line in
  if (not (String.is_substring low_tl ~substring:"land"))
     || String.is_substring low_tl ~substring:"creature"
  then false
  else (
    let clean =
      strip_reminder_text face.oracle_text
      |> String.strip
      |> String.substr_replace_all ~pattern:"enters the battlefield" ~with_:"enters"
      |> String.substr_replace_all ~pattern:"’" ~with_:"'"
    in
    let low = String.lowercase clean in
    let has_basic = face_has_basic_land_type face in
    let has_tap_add = String.is_substring low ~substring:"{t}: add" in
    let forbidden =
      [ "draw"
      ; "search"
      ; "destroy"
      ; "exile"
      ; "create"
      ; "damage"
      ; "counter"
      ; "sacrifice"
      ; "whenever"
      ; "when "
      ; "at the beginning"
      ]
    in
    if String.length clean >= 120
    then false
    else if not (has_tap_add || has_basic)
    then false
    else if List.exists forbidden ~f:(fun kw -> String.is_substring low ~substring:kw)
    then false
    else (
      let lines =
        String.split_lines clean
        |> List.map ~f:String.strip
        |> List.filter ~f:(fun s -> not (String.is_empty s))
      in
      List.for_all lines ~f:(fun line ->
        Option.is_some (parse_simple_tap_mana_clause line)
        || is_etb_tapped_or_pay_life_line ~name:face.name line)))
;;

let multi_face_omission_reason (card : Card_ref.t) : string option =
  match card.faces with
  | [] | [ _ ] -> None
  | [ _; back ] ->
    (match extract_back_land card with
     | Some _ ->
       if is_pure_mana_only_land_face back then None
       else Some (sprintf "MDFC back land face (%s) non-mana abilities omitted" back.name)
     | None -> Some (sprintf "secondary face (%s) not modeled in CR DSL" back.name))
  | _ :: rest ->
    let names = List.map rest ~f:(fun f -> f.name) |> String.concat ~sep:", " in
    Some (sprintf "secondary faces (%s) not modeled in CR DSL" names)
;;

let face_core_mana_colors (face : Card_face.t) : Core_color.t list =
  let from_syms =
    parse_braced_symbols face.oracle_text |> List.filter_map ~f:parse_core_color_opt
  in
  let low_tl = String.lowercase face.type_line in
  let from_basics =
    [ "plains", Core_color.White
    ; "island", Core_color.Blue
    ; "swamp", Core_color.Black
    ; "mountain", Core_color.Red
    ; "forest", Core_color.Green
    ]
    |> List.filter_map ~f:(fun (sub, col) ->
      if String.is_substring low_tl ~substring:sub then Some col else None)
  in
  from_syms @ from_basics
;;

let is_pathway_land_mdfc (card : Card_ref.t) : bool =
  match card.faces with
  | [ front; back ] ->
    Option.is_some (extract_back_land card)
    && is_pure_mana_only_land_face front
    && is_pure_mana_only_land_face back
    && Option.is_none (multi_face_omission_reason card)
  | _ -> false
;;

(* Match complete spells so an extra cost or instruction cannot silently disappear. *)
let simple_ramp_spell (tl : Core_meta.Type_line.t) oracle
  : (Dsl.Effect.t * Catalog.Ability.t list) option
  =
  match tl.card_types with
  | [ Sorcery ] | [ Instant ] ->
    let text =
      strip_reminder_text oracle
      |> String.lowercase
      |> String.split_on_chars ~on:[ ' '; '\t'; '\r'; '\n' ]
      |> List.filter ~f:(Fn.non String.is_empty)
      |> String.concat ~sep:" "
      |> String.rstrip ~drop:(Char.equal '.')
    in
    (match text with
     | "you may play an additional land this turn" ->
       Some ((Core (Extra (`Land_plays 1))), [ Extra_land_drop 1 ])
     | "you may play an additional land this turn. draw a card" ->
       Some
         ( (Core (Sequence [ Extra (`Land_plays 1); Draw (Controller, Const 1) ]))
         , [ Extra_land_drop 1; Card_draw 1 ] )
     | "draw three cards. you may play an additional land this turn" ->
       Some
         ( (Core (Sequence [ Draw (Controller, Const 3); Extra (`Land_plays 1) ]))
         , [ Card_draw 3; Extra_land_drop 1 ] )
     | "you may play up to three additional lands this turn"
     | "you may play three additional lands this turn" ->
       Some ((Core (Extra (`Land_plays 3))), [ Extra_land_drop 3 ])
     | "search your library for a basic land card, put that card onto the battlefield \
        tapped, then shuffle"
     | "search your library for a basic land card, put it onto the battlefield tapped, \
        then shuffle" ->
       Some
         ( (Core (Search_library { who = Controller; filter = And [ Has_type Land; Basic ]; to_zone = Battlefield; to_top = false; tapped = true; count = 1; reveal = true; optional = false; shuffle = true; by_controller = false }))
         , [ Ramp { lands_fetched = 1; tapped = true; basic_only = true; to_hand = 0 } ] )
     | _ -> None)
  | _ -> None
;;

let try_fast_path_catalog (card : Card_ref.t) : Catalog.Entry.t option =
  match card.faces with
  | [ front; back ] when is_pathway_land_mdfc card ->
    let all_colors =
      List.dedup_and_sort
        (face_core_mana_colors front @ face_core_mana_colors back)
        ~compare:Core_color.compare
    in
    let prod_opt =
      match all_colors with
      | [] ->
        let low_f = String.lowercase (strip_reminder_text front.oracle_text) in
        let low_b = String.lowercase (strip_reminder_text back.oracle_text) in
        if String.is_substring low_f ~substring:"{c}"
           || String.is_substring low_b ~substring:"{c}"
        then Some Core_mana.Production.Colorless
        else None
      | [ c ] -> Some (Core_mana.Production.Fixed c)
      | cs -> Some (Core_mana.Production.Choice cs)
    in
    Option.map prod_opt ~f:(fun produces ->
      let face_always_tapped (face : Card_face.t) =
        let low_f = String.lowercase (strip_reminder_text face.oracle_text) in
        (String.is_substring low_f ~substring:"enters tapped"
         || String.is_substring low_f ~substring:"enters the battlefield tapped")
        && (not (String.is_substring low_f ~substring:"unless"))
        && (not (String.is_substring low_f ~substring:"pay 2 life"))
        && not (String.is_substring low_f ~substring:"pay 3 life")
      in
      let abilities =
        Catalog.Ability.Mana_producer { produces; amount = 1 }
        ::
        (if face_always_tapped front && face_always_tapped back
         then [ Catalog.Ability.Enters_tapped ]
         else [])
      in
      build_catalog_entry card abilities)
  | _ :: _ :: _ -> None
  | _ ->
    let tl = parse_front_type_line card in
    let oracle = front_oracle_text card in
    let clean_oracle = strip_reminder_text oracle |> String.strip in
    let low = String.lowercase clean_oracle in
    let is_land =
      card.is_land
      || List.mem tl.card_types Core_meta.Card_type.Land ~equal:Core_meta.Card_type.equal
    in
    let is_creature =
      List.mem tl.card_types Core_meta.Card_type.Creature ~equal:Core_meta.Card_type.equal
    in
    (match basic_land_production card with
     | Some (_, prod, _) ->
       Some
         (build_catalog_entry
            card
            [ Catalog.Ability.Mana_producer { produces = prod; amount = 1 } ])
     | None ->
       (* Pure fetchlands *)
       if is_land
          && String.is_substring low ~substring:"sacrifice"
          && String.is_substring low ~substring:"search your library"
          && String.is_substring low ~substring:"onto the battlefield"
          && not (String.is_substring low ~substring:"{t}: add")
       then (
         let base =
           [ Catalog.Ability.Mana_producer
               { produces = Core_mana.Production.Any_color; amount = 1 }
           ]
         in
         let abilities =
           if String.is_substring low ~substring:"onto the battlefield tapped"
              && not (String.is_substring low ~substring:"unless")
           then Catalog.Ability.Enters_tapped :: base
           else base
         in
         Some (build_catalog_entry card abilities))
       else if is_land
               && String.length clean_oracle < 140
               && (not (String.is_substring low ~substring:"search your library"))
               && (not (String.is_substring low ~substring:"draw"))
               && (not (String.is_substring low ~substring:"destroy"))
               && (not (String.is_substring low ~substring:"exile"))
               && (not (String.is_substring low ~substring:"create "))
               && (not (String.is_substring low ~substring:"when "))
               && not (String.is_substring low ~substring:"whenever ")
       then (
         let lines =
           String.split_lines clean_oracle
           |> List.map ~f:String.strip
           |> List.filter ~f:(fun s -> not (String.is_empty s))
         in
         let tap_mana = List.find_map lines ~f:parse_simple_tap_mana_clause in
         match tap_mana with
         | Some (_, prod, amt) ->
           let enters_tapped =
             (String.is_substring low ~substring:"enters tapped"
              || String.is_substring low ~substring:"enters the battlefield tapped")
             && (not (String.is_substring low ~substring:"unless"))
             && (not (String.is_substring low ~substring:"pay 2 life"))
             && not (String.is_substring low ~substring:"two or more opponents")
           in
           let abilities =
             Catalog.Ability.Mana_producer { produces = prod; amount = amt }
             :: (if enters_tapped then [ Catalog.Ability.Enters_tapped ] else [])
           in
           Some (build_catalog_entry card abilities)
         | None -> None)
       else if is_creature
       then (
         match is_keyword_only_oracle oracle with
         | Some kws ->
           let abilities =
             if List.mem kws Cr_types.Cr_keyword.Haste ~equal:Cr_types.Cr_keyword.equal
             then [ Catalog.Ability.Haste ]
             else []
           in
           Some (build_catalog_entry card abilities)
         | None -> None)
       else if String.is_empty clean_oracle
       then Some (build_catalog_entry card [])
       else
         Option.map (simple_ramp_spell tl oracle) ~f:(fun (_, abilities) ->
           build_catalog_entry card abilities))
;;

let is_unconditional_enters_tapped_line (line : string) : bool =
  let low = String.lowercase (String.strip line) in
  (String.is_substring low ~substring:"enters tapped"
   || String.is_substring low ~substring:"enters the battlefield tapped")
  && (not (String.is_substring low ~substring:"unless"))
  && (not (String.is_substring low ~substring:"pay "))
  && (not (String.is_substring low ~substring:"if "))
  && (not (String.is_substring low ~substring:"control"))
  && (not (String.is_substring low ~substring:"you may"))
  && not (String.is_substring low ~substring:"when")
;;

let try_fast_path_rules (card : Card_ref.t) : (Dsl.Card_def.t * string list) option =
  if List.length card.faces > 1 && not (is_pathway_land_mdfc card)
  then None
  else (
    let oracle_card = Rules_deck.card_ref_to_enriched_oracle card in
    let tl = parse_front_type_line card in
    let is_land =
      card.is_land
      || List.mem tl.card_types Core_meta.Card_type.Land ~equal:Core_meta.Card_type.equal
    in
    let is_creature =
      List.mem tl.card_types Core_meta.Card_type.Creature ~equal:Core_meta.Card_type.equal
    in
    let is_nonperm =
      List.mem tl.card_types Core_meta.Card_type.Instant ~equal:Core_meta.Card_type.equal
      || List.mem
           tl.card_types
           Core_meta.Card_type.Sorcery
           ~equal:Core_meta.Card_type.equal
    in
    let faces = Option.value_map (extract_back_land card) ~default:Dsl.Face_def.Single
      ~f:(fun side -> Dsl.Face_def.Modal_land side) in
    let validate (def : Dsl.Card_def.t) =
      match Rules_deck.printed_cost_override card with
      | Error _ -> None
      | Ok mana_cost_override ->
        Cr_engine.validate_card_def ~oracle:oracle_card { def with mana_cost_override; faces }
        |> Result.ok
    in
    match basic_land_production card with
    | Some (ma_spec, _, basic_subs) ->
      let def =
        { (Dsl.Card_def.default ~name:card.name ~coverage:Full) with
          subtypes = basic_subs
        ; land_etb = Always_untapped
        ; mana_abilities = [ ma_spec ]
        }
      in
      validate def
    | None ->
      if is_land && not is_creature
      then (
        let clean = strip_reminder_text (front_oracle_text card) |> String.strip in
        let low = String.lowercase clean in
        if String.is_substring low ~substring:"when "
           || String.is_substring low ~substring:"whenever "
           || String.is_substring low ~substring:"sacrifice"
           || String.is_substring low ~substring:"search"
           || String.is_substring low ~substring:"draw"
           || String.is_substring low ~substring:"cycling"
           || String.is_substring low ~substring:"channel"
           || String.is_substring low ~substring:"unless"
           || String.is_substring low ~substring:"pay "
        then None
        else (
          let lines =
            String.split_lines clean
            |> List.map ~f:String.strip
            |> List.filter ~f:(fun s -> not (String.is_empty s))
          in
          if List.is_empty lines || List.length lines > 2
          then None
          else (
            let tapped = ref false in
            let mana_specs = ref [] in
            let ok =
              List.for_all lines ~f:(fun line ->
                if is_unconditional_enters_tapped_line line
                then (
                  tapped := true;
                  true)
                else (
                  match parse_simple_tap_mana_clause line with
                  | Some (spec, _, _) ->
                    mana_specs := spec :: !mana_specs;
                    true
                  | None -> false))
            in
            if ok && not (List.is_empty !mana_specs)
            then (
              let def =
                { (Dsl.Card_def.default ~name:card.name ~coverage:Full) with
                  subtypes = extract_cr_subtypes card
                ; land_etb = (if !tapped then Always_tapped else Always_untapped)
                ; mana_abilities = List.rev !mana_specs
                }
              in
              validate def)
            else None)))
      else if is_creature && (not is_land) && not is_nonperm
      then (
        match is_keyword_only_oracle (front_oracle_text card) with
        | Some kws ->
          let def =
            { (Dsl.Card_def.default ~name:card.name ~coverage:Full) with
              extra_keywords = kws
            ; subtypes = extract_cr_subtypes card
            }
          in
          validate def
        | None -> None)
      else
        Option.bind (simple_ramp_spell tl (front_oracle_text card)) ~f:(fun (body, _) ->
          validate { (Dsl.Card_def.default ~name:card.name ~coverage:Full) with spell = Resolve body }))
;;

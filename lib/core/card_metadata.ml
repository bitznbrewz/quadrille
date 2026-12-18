open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives

module Supertype = struct
  type t =
    | Basic
    | Legendary
    | Snow
    | World
    | Ongoing
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]

  let to_string = function
    | Basic -> "Basic"
    | Legendary -> "Legendary"
    | Snow -> "Snow"
    | World -> "World"
    | Ongoing -> "Ongoing"
  ;;

  let of_string_opt s =
    match String.lowercase (String.strip s) with
    | "basic" -> Some Basic
    | "legendary" -> Some Legendary
    | "snow" -> Some Snow
    | "world" -> Some World
    | "ongoing" -> Some Ongoing
    | _ -> None
  ;;
end

module Card_type = struct
  type t =
    | Land
    | Creature
    | Artifact
    | Enchantment
    | Instant
    | Sorcery
    | Planeswalker
    | Battle
    | Kindred
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]

  let to_string = function
    | Land -> "Land"
    | Creature -> "Creature"
    | Artifact -> "Artifact"
    | Enchantment -> "Enchantment"
    | Instant -> "Instant"
    | Sorcery -> "Sorcery"
    | Planeswalker -> "Planeswalker"
    | Battle -> "Battle"
    | Kindred -> "Kindred"
  ;;

  let of_string_opt s =
    match String.lowercase (String.strip s) with
    | "land" -> Some Land
    | "creature" -> Some Creature
    | "artifact" -> Some Artifact
    | "enchantment" -> Some Enchantment
    | "instant" -> Some Instant
    | "sorcery" -> Some Sorcery
    | "planeswalker" -> Some Planeswalker
    | "battle" -> Some Battle
    | "kindred" | "tribal" -> Some Kindred
    | _ -> None
  ;;

  let is_permanent = function
    | Land | Creature | Artifact | Enchantment | Planeswalker | Battle -> true
    | Instant | Sorcery | Kindred -> false
  ;;
end

module Keyword = struct
  type t =
    | Flying
    | First_strike
    | Double_strike
    | Deathtouch
    | Trample
    | Lifelink
    | Vigilance
    | Haste
    | Reach
    | Flash
    | Indestructible
    | Hexproof
    | Shroud
    | Menace
    | Defender
    | Ward
    | Other of string
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let of_string raw =
    let s = String.strip raw in
    match String.lowercase s |> String.tr ~target:'_' ~replacement:' ' with
    | "flying" -> Flying
    | "first strike" -> First_strike
    | "double strike" -> Double_strike
    | "deathtouch" -> Deathtouch
    | "trample" -> Trample
    | "lifelink" -> Lifelink
    | "vigilance" -> Vigilance
    | "haste" -> Haste
    | "reach" -> Reach
    | "flash" -> Flash
    | "indestructible" -> Indestructible
    | "hexproof" -> Hexproof
    | "shroud" -> Shroud
    | "menace" -> Menace
    | "defender" -> Defender
    | "ward" -> Ward
    | _ -> Other s
  ;;

  let to_string = function
    | Flying -> "Flying"
    | First_strike -> "First strike"
    | Double_strike -> "Double strike"
    | Deathtouch -> "Deathtouch"
    | Trample -> "Trample"
    | Lifelink -> "Lifelink"
    | Vigilance -> "Vigilance"
    | Haste -> "Haste"
    | Reach -> "Reach"
    | Flash -> "Flash"
    | Indestructible -> "Indestructible"
    | Hexproof -> "Hexproof"
    | Shroud -> "Shroud"
    | Menace -> "Menace"
    | Defender -> "Defender"
    | Ward -> "Ward"
    | Other s -> s
  ;;
end

module Layout = struct
  type t =
    | Normal
    | Split
    | Flip
    | Transform
    | Modal_dfc
    | Adventure
    | Meld
    | Class
    | Saga
    | Prototype
    | Room
    | Other of string
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let of_string raw =
    let s = String.strip raw in
    match String.lowercase s with
    | "" | "normal" -> Normal
    | "split" -> Split
    | "flip" -> Flip
    | "transform" -> Transform
    | "modal_dfc" | "mdfc" -> Modal_dfc
    | "adventure" -> Adventure
    | "meld" -> Meld
    | "class" -> Class
    | "saga" -> Saga
    | "prototype" -> Prototype
    | "room" -> Room
    | _ -> Other s
  ;;

  let to_string = function
    | Normal -> "normal"
    | Split -> "split"
    | Flip -> "flip"
    | Transform -> "transform"
    | Modal_dfc -> "modal_dfc"
    | Adventure -> "adventure"
    | Meld -> "meld"
    | Class -> "class"
    | Saga -> "saga"
    | Prototype -> "prototype"
    | Room -> "room"
    | Other s -> s
  ;;
end

module Legality = struct
  type t =
    | Legal
    | Not_legal
    | Banned
    | Restricted
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]

  let of_string_opt s =
    match String.lowercase (String.strip s) with
    | "legal" -> Some Legal
    | "not_legal" | "not legal" -> Some Not_legal
    | "banned" -> Some Banned
    | "restricted" -> Some Restricted
    | _ -> None
  ;;

  let to_string = function
    | Legal -> "legal"
    | Not_legal -> "not_legal"
    | Banned -> "banned"
    | Restricted -> "restricted"
  ;;

  let is_legal = function
    | Legal -> true
    | Not_legal | Banned | Restricted -> false
  ;;
end

module Type_line = struct
  type t =
    { supertypes : Supertype.t list
    ; card_types : Card_type.t list
    ; subtypes : string list
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let split_once_on_substring s ~pattern =
    match String.substr_index s ~pattern with
    | None -> None
    | Some idx ->
      let left = String.prefix s idx in
      let right = String.drop_prefix s (idx + String.length pattern) in
      Some (left, right)
  ;;

  let split_on_double_slash s =
    let rec loop acc rest =
      match split_once_on_substring rest ~pattern:"//" with
      | None -> List.rev (String.strip rest :: acc)
      | Some (left, right) -> loop (String.strip left :: acc) right
    in
    loop [] s |> List.filter ~f:(Fn.non String.is_empty)
  ;;

  let split_words s =
    String.split s ~on:' '
    |> List.map ~f:String.strip
    |> List.filter ~f:(Fn.non String.is_empty)
  ;;

  let has_type_word s =
    split_words s
    |> List.exists ~f:(fun w ->
      Option.is_some (Card_type.of_string_opt w)
      || Option.is_some (Supertype.of_string_opt w))
  ;;

  let split_type_and_subtype s =
    let s = String.strip s in
    let patterns = [ "\xe2\x80\x94"; "\xe2\x80\x93"; " - "; " -"; "- " ] in
    match List.find_map patterns ~f:(fun pattern -> split_once_on_substring s ~pattern) with
    | Some (l, r) -> String.strip l, String.strip r
    | None ->
      (* Also allow tight ASCII hyphen like "Creature-Elf" or
         "Artifact Creature-Assembly-Worker" when the left side contains a
         recognized card type or supertype, without splitting bare hyphenated
         subtypes like "Assembly-Worker". *)
      (match String.lsplit2 s ~on:'-' with
       | Some (l, r) when has_type_word l -> String.strip l, String.strip r
       | _ -> s, "")
  ;;

  (* CR 205.3m. The two words form a single creature type, including in
     older catalogs that split every word of the printed type line. *)
  let rec normalize_subtypes = function
    | "Time" :: "Lord" :: rest -> "Time Lord" :: normalize_subtypes rest
    | first :: rest -> first :: normalize_subtypes rest
    | [] -> []
  ;;

  let parse raw =
    let left, right = split_type_and_subtype raw in
    let left_words = split_words left in
    let supertypes = List.filter_map left_words ~f:Supertype.of_string_opt in
    let card_types = List.filter_map left_words ~f:Card_type.of_string_opt in
    let subtypes = normalize_subtypes (split_words right) in
    { supertypes; card_types; subtypes }
  ;;

  let parse_faces raw =
    match split_on_double_slash raw with
    | [] -> [ parse raw ]
    | parts -> List.map parts ~f:parse
  ;;

  let to_string t =
    let left =
      List.map t.supertypes ~f:Supertype.to_string
      @ List.map t.card_types ~f:Card_type.to_string
      |> String.concat ~sep:" "
    in
    match t.subtypes with
    | [] -> left
    | subs -> sprintf "%s \xe2\x80\x94 %s" left (String.concat subs ~sep:" ")
  ;;
end

module Face = struct
  type t =
    { name : string
    ; mana_cost : Mana.Cost.t
    ; supertypes : Supertype.t list
    ; card_types : Card_type.t list
    ; subtypes : string list
    ; oracle_text : string
    ; power : int option
    ; toughness : int option
    ; loyalty : int option
    ; keywords : Keyword.t list
    }
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let is_land t = List.mem t.card_types Card_type.Land ~equal:Card_type.equal
  let is_creature t = List.mem t.card_types Card_type.Creature ~equal:Card_type.equal
  let is_permanent t = List.exists t.card_types ~f:Card_type.is_permanent
  let mana_value t = Mana.Cost.cmc t.mana_cost
end

type t =
  { name : string
  ; layout : Layout.t
  ; mana_cost : Mana.Cost.t
  ; cmc : int
  ; color_identity : Color_identity.t
  ; supertypes : Supertype.t list
  ; card_types : Card_type.t list
  ; subtypes : string list
  ; power : int option
  ; toughness : int option
  ; loyalty : int option
  ; keywords : Keyword.t list
  ; oracle_text : string
  ; faces : Face.t list
  ; commander_legality : Legality.t
  }
[@@deriving sexp, bin_io, compare, equal, hash, yojson]

let front_face_name name =
  let s = String.strip name in
  match String.substr_index s ~pattern:"//" with
  | None -> s
  | Some idx -> String.strip (String.prefix s idx)
;;

let split_face_names name = Type_line.split_on_double_slash name

let names_match a b =
  let a = String.strip a in
  let b = String.strip b in
  if String.is_empty a || String.is_empty b
  then false
  else
    String.Caseless.equal a b
    || String.Caseless.equal (front_face_name a) (front_face_name b)
;;

let strip_reminder_text text =
  let buf = Buffer.create (String.length text) in
  let depth = ref 0 in
  String.iter text ~f:(fun ch ->
    match ch with
    | '(' -> Int.incr depth
    | ')' -> if !depth > 0 then Int.decr depth
    | _ -> if !depth = 0 then Buffer.add_char buf ch);
  Buffer.contents buf
;;

let oracle_mana_colors oracle_text =
  let text = strip_reminder_text oracle_text in
  let len = String.length text in
  let acc = ref Color.Set.empty in
  let rec loop i =
    if i >= len
    then ()
    else if Char.equal text.[i] '{'
    then (
      match String.index_from text (i + 1) '}' with
      | None -> ()
      | Some j ->
        let sym = String.sub text ~pos:(i + 1) ~len:(j - i - 1) in
        (match Mana.Cost.of_string (sprintf "{%s}" sym) with
         | Ok cost ->
           List.iter (Mana.Cost.colors cost) ~f:(fun c -> acc := Set.add !acc c)
         | Error _ -> ());
        loop (j + 1))
    else loop (i + 1)
  in
  loop 0;
  Color_identity.of_set !acc |> Color_identity.to_list
;;

let basic_land_info name =
  match String.lowercase (String.strip name) with
  | "plains" -> Some ([ Supertype.Basic ], [ "Plains" ])
  | "island" -> Some ([ Supertype.Basic ], [ "Island" ])
  | "swamp" -> Some ([ Supertype.Basic ], [ "Swamp" ])
  | "mountain" -> Some ([ Supertype.Basic ], [ "Mountain" ])
  | "forest" -> Some ([ Supertype.Basic ], [ "Forest" ])
  | "wastes" -> Some ([ Supertype.Basic ], [])
  | "snow-covered plains" -> Some ([ Supertype.Basic; Snow ], [ "Plains" ])
  | "snow-covered island" -> Some ([ Supertype.Basic; Snow ], [ "Island" ])
  | "snow-covered swamp" -> Some ([ Supertype.Basic; Snow ], [ "Swamp" ])
  | "snow-covered mountain" -> Some ([ Supertype.Basic; Snow ], [ "Mountain" ])
  | "snow-covered forest" -> Some ([ Supertype.Basic; Snow ], [ "Forest" ])
  | "snow-covered wastes" -> Some ([ Supertype.Basic; Snow ], [])
  | _ -> None
;;

let is_basic_land_name name = Option.is_some (basic_land_info name)

let basic_land_type_colors subtypes =
  List.filter_map subtypes ~f:(fun subtype ->
    match String.lowercase subtype with
    | "plains" -> Some Color.White
    | "island" -> Some Color.Blue
    | "swamp" -> Some Color.Black
    | "mountain" -> Some Color.Red
    | "forest" -> Some Color.Green
    | _ -> None)
;;

let make
      ~name
      ?(layout = Layout.Normal)
      ?(mana_cost = Mana.Cost.zero)
      ?cmc
      ?color_identity
      ?(supertypes = [])
      ~card_types
      ?(subtypes = [])
      ?power
      ?toughness
      ?loyalty
      ?(keywords = [])
      ?(oracle_text = "")
      ?(faces = [])
      ?(commander_legality = Legality.Legal)
      ()
  =
  let cmc = Option.value cmc ~default:(Mana.Cost.cmc mana_cost) in
  let color_identity =
    match color_identity with
    | Some ci -> ci
    | None ->
      let from_cost = Mana.Cost.colors mana_cost in
      let from_faces =
        List.concat_map faces ~f:(fun (f : Face.t) ->
          Mana.Cost.colors f.mana_cost @ oracle_mana_colors f.oracle_text)
      in
      let from_oracle = oracle_mana_colors oracle_text in
      Color_identity.of_list (from_cost @ from_faces @ from_oracle)
  in
  { name
  ; layout
  ; mana_cost
  ; cmc
  ; color_identity
  ; supertypes
  ; card_types
  ; subtypes
  ; power
  ; toughness
  ; loyalty
  ; keywords
  ; oracle_text
  ; faces
  ; commander_legality
  }
;;

let is_land t = List.mem t.card_types Card_type.Land ~equal:Card_type.equal

let is_basic_land t =
  is_land t && List.mem t.supertypes Supertype.Basic ~equal:Supertype.equal
;;

let is_legendary t = List.mem t.supertypes Supertype.Legendary ~equal:Supertype.equal
let is_creature t = List.mem t.card_types Card_type.Creature ~equal:Card_type.equal
let is_artifact t = List.mem t.card_types Card_type.Artifact ~equal:Card_type.equal
let is_enchantment t = List.mem t.card_types Card_type.Enchantment ~equal:Card_type.equal
let is_instant t = List.mem t.card_types Card_type.Instant ~equal:Card_type.equal
let is_sorcery t = List.mem t.card_types Card_type.Sorcery ~equal:Card_type.equal
let is_planeswalker t = List.mem t.card_types Card_type.Planeswalker ~equal:Card_type.equal
let is_battle t = List.mem t.card_types Card_type.Battle ~equal:Card_type.equal
let is_permanent t = List.exists t.card_types ~f:Card_type.is_permanent

let is_instant_speed t =
  is_instant t || List.mem t.keywords Keyword.Flash ~equal:Keyword.equal
;;

let is_mdfc t = Layout.equal t.layout Modal_dfc
let is_split t = Layout.equal t.layout Split || Layout.equal t.layout Room
let is_adventure t = Layout.equal t.layout Adventure
let is_transform t = Layout.equal t.layout Transform

let is_double_faced t =
  List.length t.faces >= 2
  || is_mdfc t
  || is_split t
  || is_adventure t
  || is_transform t
;;

let front_face t = List.hd t.faces

let back_face t =
  match t.faces with
  | _ :: second :: _ -> Some second
  | _ -> None
;;

let can_be_played_as_land t =
  is_land t
  || (is_mdfc t && List.exists t.faces ~f:Face.is_land)
;;

let is_commander_legal t = Legality.is_legal t.commander_legality

let has_commander_ability ~name ~oracle_text =
  let permission = front_face_name name ^ " can be your commander." in
  strip_reminder_text oracle_text
  |> String.split_lines
  |> List.take_while ~f:(fun line -> not (String.equal (String.strip line) "//"))
  |> List.exists ~f:(fun line ->
    let line = String.strip line in
    String.Caseless.equal line permission
    || String.Caseless.equal line "This card can be your commander."
    (* Grist is a creature even before the game begins (CR 113.6c). *)
    || (String.equal name "Grist, the Hunger Tide"
        && String.equal
             line
             "As long as Grist isn't on the battlefield, it's a 1/1 Insect creature in addition to its other types."))
;;

let can_be_commander t =
  let has_subtype name = List.mem t.subtypes name ~equal:String.Caseless.equal in
  let printed_stats = Option.is_some t.power && Option.is_some t.toughness in
  (is_legendary t
   && (is_creature t
       || (is_artifact t
           && (has_subtype "Vehicle" || (has_subtype "Spacecraft" && printed_stats)))))
  || has_commander_ability ~name:t.name ~oracle_text:t.oracle_text
;;

let colors t =
  let from_top = Mana.Cost.colors t.mana_cost in
  let from_faces =
    match t.faces with
    | [] -> []
    | front :: _ when is_transform t || is_mdfc t -> Mana.Cost.colors front.mana_cost
    | faces -> List.concat_map faces ~f:(fun f -> Mana.Cost.colors f.mana_cost)
  in
  Color_identity.of_list (from_top @ from_faces) |> Color_identity.to_list
;;

let effective_color_identity t =
  let from_cost = Mana.Cost.colors t.mana_cost in
  let from_oracle = oracle_mana_colors t.oracle_text in
  let from_faces =
    List.concat_map t.faces ~f:(fun (f : Face.t) ->
      Mana.Cost.colors f.mana_cost @ oracle_mana_colors f.oracle_text)
  in
  Color_identity.union
    t.color_identity
    (Color_identity.of_list (from_cost @ from_oracle @ from_faces))
;;

let parse_int_stat_opt = function
  | `Int n -> Some n
  | `Float f -> Some (Float.to_int f)
  | `String s -> Int.of_string_opt (String.strip s)
  | `Null | _ -> None
;;

let parse_mana_cost_first_face s =
  let first = front_face_name s in
  Mana.Cost.of_string first
;;

let string_member_opt json key =
  match Yojson.Safe.Util.member key json with
  | `String s -> Some s
  | _ -> None
;;

let string_list_member json key =
  match Yojson.Safe.Util.member key json with
  | `List items ->
    List.filter_map items ~f:(function
      | `String s -> Some s
      | _ -> None)
  | _ -> []
;;

let parse_scryfall_face (json : Yojson.Safe.t) : Face.t Or_error.t =
  let open Or_error.Let_syntax in
  let name = Option.value (string_member_opt json "name") ~default:"" in
  let raw_cost = Option.value (string_member_opt json "mana_cost") ~default:"" in
  let%map mana_cost = parse_mana_cost_first_face raw_cost in
  let tl =
    Type_line.parse (Option.value (string_member_opt json "type_line") ~default:"")
  in
  let oracle_text = Option.value (string_member_opt json "oracle_text") ~default:"" in
  let power = parse_int_stat_opt (Yojson.Safe.Util.member "power" json) in
  let toughness = parse_int_stat_opt (Yojson.Safe.Util.member "toughness" json) in
  let loyalty = parse_int_stat_opt (Yojson.Safe.Util.member "loyalty" json) in
  let keywords = string_list_member json "keywords" |> List.map ~f:Keyword.of_string in
  { Face.name
  ; mana_cost
  ; supertypes = tl.supertypes
  ; card_types = tl.card_types
  ; subtypes = tl.subtypes
  ; oracle_text
  ; power
  ; toughness
  ; loyalty
  ; keywords
  }
;;

let of_scryfall_json (json : Yojson.Safe.t) : t Or_error.t =
  let open Or_error.Let_syntax in
  let%bind name =
    match string_member_opt json "name" with
    | Some s when not (String.is_empty (String.strip s)) -> Ok (String.strip s)
    | _ -> Or_error.error_string "Scryfall card JSON missing required string field 'name'"
  in
  let layout =
    Option.value_map (string_member_opt json "layout") ~default:Layout.Normal ~f:Layout.of_string
  in
  let raw_faces =
    match Yojson.Safe.Util.member "card_faces" json with
    | `List faces -> faces
    | _ -> []
  in
  let%bind faces = List.map raw_faces ~f:parse_scryfall_face |> Or_error.combine_errors in
  let front_opt = List.hd faces in
  let%bind mana_cost =
    (* A land front explicitly costs nothing, even if the top-level cost
       contains the cost of its Adventure. Fall back only for a missing field. *)
    match List.hd raw_faces, front_opt with
    | Some raw, Some face when Option.is_some (string_member_opt raw "mana_cost") ->
      Ok face.mana_cost
    | _ ->
      Option.value_map
        (string_member_opt json "mana_cost")
        ~default:(Ok Mana.Cost.zero)
        ~f:parse_mana_cost_first_face
  in
  let top_type_line =
    match string_member_opt json "type_line" with
    | Some s when not (String.is_empty (String.strip s)) ->
      Type_line.parse (front_face_name s)
    | _ ->
      (match front_opt with
       | Some f ->
         { Type_line.supertypes = f.supertypes
         ; card_types = f.card_types
         ; subtypes = f.subtypes
         }
       | None -> { Type_line.supertypes = []; card_types = []; subtypes = [] })
  in
  let cmc =
    match Yojson.Safe.Util.member "cmc" json with
    | `Int n -> n
    | `Float f -> Float.to_int (Float.round_nearest f)
    | _ ->
      if Layout.equal layout Split || Layout.equal layout Room
      then List.sum (module Int) faces ~f:Face.mana_value
      else Mana.Cost.cmc mana_cost
  in
  let%bind color_identity =
    let raw_ci = string_list_member json "color_identity" in
    List.map raw_ci ~f:Color.of_string
    |> Or_error.combine_errors
    |> Or_error.map ~f:Color_identity.of_list
  in
  let keywords = string_list_member json "keywords" |> List.map ~f:Keyword.of_string in
  let oracle_text =
    match string_member_opt json "oracle_text" with
    | Some s -> s
    | None ->
      List.map faces ~f:(fun f -> f.oracle_text)
      |> List.filter ~f:(Fn.non String.is_empty)
      |> String.concat ~sep:"\n//\n"
  in
  let power =
    Option.first_some
      (parse_int_stat_opt (Yojson.Safe.Util.member "power" json))
      (Option.bind front_opt ~f:(fun f -> f.power))
  in
  let toughness =
    Option.first_some
      (parse_int_stat_opt (Yojson.Safe.Util.member "toughness" json))
      (Option.bind front_opt ~f:(fun f -> f.toughness))
  in
  let loyalty =
    Option.first_some
      (parse_int_stat_opt (Yojson.Safe.Util.member "loyalty" json))
      (Option.bind front_opt ~f:(fun f -> f.loyalty))
  in
  let commander_legality =
    match Yojson.Safe.Util.member "legalities" json with
    | `Assoc _ as leg ->
      Option.bind (string_member_opt leg "commander") ~f:Legality.of_string_opt
      |> Option.value ~default:Legality.Legal
    | _ -> Legality.Legal
  in
  Ok
    { name
    ; layout
    ; mana_cost
    ; cmc
    ; color_identity
    ; supertypes = top_type_line.supertypes
    ; card_types = top_type_line.card_types
    ; subtypes = top_type_line.subtypes
    ; power
    ; toughness
    ; loyalty
    ; keywords
    ; oracle_text
    ; faces
    ; commander_legality
    }
;;

let of_pod_card_json (json : Yojson.Safe.t) : t Or_error.t =
  let open Or_error.Let_syntax in
  let%bind name =
    match string_member_opt json "name" with
    | Some s when not (String.is_empty (String.strip s)) -> Ok (String.strip s)
    | _ -> Or_error.error_string "Pod card JSON missing required string field 'name'"
  in
  let%bind mana_cost =
    match Yojson.Safe.Util.member "mana_cost" json with
    | `Assoc _ as mc ->
      let generic =
        match Yojson.Safe.Util.member "generic" mc with
        | `Int n -> n
        | _ -> 0
      in
      let%map colored =
        string_list_member mc "colored"
        |> List.map ~f:Color.of_string
        |> Or_error.combine_errors
      in
      Mana.Cost.of_generic_and_colors ~generic ~colored
    | `String s -> Mana.Cost.of_string s
    | _ -> Ok Mana.Cost.zero
  in
  let card_types =
    string_list_member json "types" |> List.filter_map ~f:Card_type.of_string_opt
  in
  let is_legendary =
    match Yojson.Safe.Util.member "is_legendary" json with
    | `Bool b -> b
    | _ -> false
  in
  let base_supertypes = if is_legendary then [ Supertype.Legendary ] else [] in
  let supertypes, subtypes =
    match basic_land_info name with
    | Some (basic_supers, basic_subs) ->
      let supers =
        List.dedup_and_sort (base_supertypes @ basic_supers) ~compare:Supertype.compare
      in
      supers, basic_subs
    | None ->
      base_supertypes, Type_line.normalize_subtypes (string_list_member json "subtypes")
  in
  let%bind color_identity =
    string_list_member json "color_identity"
    |> List.map ~f:Color.of_string
    |> Or_error.combine_errors
    |> Or_error.map ~f:Color_identity.of_list
  in
  let oracle_text = Option.value (string_member_opt json "oracle_text") ~default:"" in
  let power = parse_int_stat_opt (Yojson.Safe.Util.member "power" json) in
  let toughness = parse_int_stat_opt (Yojson.Safe.Util.member "toughness" json) in
  let keywords = string_list_member json "keywords" |> List.map ~f:Keyword.of_string in
  Ok
    { name
    ; layout = Normal
    ; mana_cost
    ; cmc = Mana.Cost.cmc mana_cost
    ; color_identity
    ; supertypes
    ; card_types
    ; subtypes
    ; power
    ; toughness
    ; loyalty = None
    ; keywords
    ; oracle_text
    ; faces = []
    ; commander_legality = Legality.Legal
    }
;;

let to_string t =
  let types =
    List.map t.card_types ~f:Card_type.to_string |> String.concat ~sep:" "
  in
  let subtypes =
    match t.subtypes with
    | [] -> ""
    | xs -> " - " ^ String.concat xs ~sep:" "
  in
  if is_land t
  then sprintf "%s (%s%s)" t.name types subtypes
  else
    sprintf
      "%s %s (%s%s, CMC %d)"
      t.name
      (Mana.Cost.to_string t.mana_cost)
      types
      subtypes
      t.cmc
;;

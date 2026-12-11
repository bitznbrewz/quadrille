(** Core card model with types, subtypes, mana cost, CMC, and tagged abilities.
    All types derive [sexp], [compare], and [equal] so card catalogs can be
    serialized/deserialized cleanly (e.g. from offline LLM-tagged Scryfall data). *)

open! Core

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
  [@@deriving sexp, compare, equal, enumerate]

  let to_string = function
    | Land -> "Land"
    | Creature -> "Creature"
    | Artifact -> "Artifact"
    | Enchantment -> "Enchantment"
    | Instant -> "Instant"
    | Sorcery -> "Sorcery"
    | Planeswalker -> "Planeswalker"
    | Battle -> "Battle"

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
    | _ -> None
end

module Supertype = struct
  type t =
    | Basic
    | Legendary
    | Snow
  [@@deriving sexp, compare, equal, enumerate]

  let of_string_opt s =
    match String.lowercase (String.strip s) with
    | "basic" -> Some Basic
    | "legendary" -> Some Legendary
    | "snow" -> Some Snow
    | _ -> None
end

module Tutor_target = struct
  type t =
    | Any
    | Land
    | Creature
    | Artifact
    | Instant_or_sorcery
    | Mana_rock
  [@@deriving sexp, compare, equal]
end

module Interaction_kind = struct
  type t =
    | Counterspell
    | Removal
    | Board_wipe
    | Protection
  [@@deriving sexp, compare, equal]
end

module Ability = struct
  type t =
    | Mana_producer of {
        produces : Mana.Production.t;
        amount : int;
      }
    | Ramp of {
        lands_fetched : int;
        tapped : bool;
        basic_only : bool;
        to_hand : int;
      }
    | Card_draw of int
    | Tutor of {
        target : Tutor_target.t;
        to_hand : bool;
      }
    | Interaction of Interaction_kind.t
    | Extra_land_drop of int
    | Landfall_draw of int
    | Enters_tapped
    | Haste
  [@@deriving sexp, compare, equal]
end

type t = {
  name : string;
  mana_cost : Mana.Cost.t;
  cmc : int;
  supertypes : Supertype.t list;
  card_types : Card_type.t list;
  subtypes : string list;
  abilities : Ability.t list;
  power : int option;
  toughness : int option;
}
[@@deriving sexp, compare, equal]

let make
    ~name
    ?(mana_cost = Mana.Cost.zero)
    ?(supertypes = [])
    ~card_types
    ?(subtypes = [])
    ?(abilities = [])
    ?power
    ?toughness
    () =
  {
    name;
    mana_cost;
    cmc = Mana.Cost.cmc mana_cost;
    supertypes;
    card_types;
    subtypes;
    abilities;
    power;
    toughness;
  }

let front_face_name name =
  let s = String.strip name in
  match String.substr_index s ~pattern:"//" with
  | None -> s
  | Some idx -> String.strip (String.prefix s idx)

let names_match a b =
  let a = String.strip a in
  let b = String.strip b in
  if String.is_empty a || String.is_empty b then false
  else
    String.Caseless.equal a b
    || String.Caseless.equal (front_face_name a) (front_face_name b)

let name_matches ~target t = names_match target t.name

let is_land t = List.mem t.card_types Card_type.Land ~equal:Card_type.equal

let is_basic_land t =
  is_land t && List.mem t.supertypes Supertype.Basic ~equal:Supertype.equal

let is_creature t = List.mem t.card_types Card_type.Creature ~equal:Card_type.equal
let is_artifact t = List.mem t.card_types Card_type.Artifact ~equal:Card_type.equal
let is_enchantment t = List.mem t.card_types Card_type.Enchantment ~equal:Card_type.equal
let is_instant t = List.mem t.card_types Card_type.Instant ~equal:Card_type.equal
let is_sorcery t = List.mem t.card_types Card_type.Sorcery ~equal:Card_type.equal

let is_permanent t =
  List.exists t.card_types ~f:(function
    | Land | Creature | Artifact | Enchantment | Planeswalker | Battle -> true
    | Instant | Sorcery -> false)

let enters_tapped t = List.mem t.abilities Ability.Enters_tapped ~equal:Ability.equal
let has_haste t = List.mem t.abilities Ability.Haste ~equal:Ability.equal

let mana_productions t =
  List.filter_map t.abilities ~f:(function
    | Ability.Mana_producer { produces; amount } -> Some (produces, amount)
    | _ -> None)

let is_mana_producer t = not (List.is_empty (mana_productions t))

let max_mana_produced t =
  List.sum (module Int) (mana_productions t) ~f:snd

let is_mana_rock t = is_artifact t && (not (is_land t)) && is_mana_producer t
let is_mana_dork t = is_creature t && (not (is_land t)) && is_mana_producer t

let is_ramp t =
  (not (is_land t))
  && (is_mana_producer t
     || List.exists t.abilities ~f:(function
          | Ability.Ramp _ | Ability.Extra_land_drop _ -> true
          | _ -> false))

let is_card_draw t =
  List.exists t.abilities ~f:(function
    | Ability.Card_draw n when n > 0 -> true
    | Ability.Landfall_draw n when n > 0 -> true
    | _ -> false)

let is_tutor t =
  List.exists t.abilities ~f:(function Ability.Tutor _ -> true | _ -> false)

let is_interaction t =
  List.exists t.abilities ~f:(function Ability.Interaction _ -> true | _ -> false)

let is_instant_interaction t = is_instant t && is_interaction t

let extra_land_drops t =
  List.sum (module Int) t.abilities ~f:(function
    | Ability.Extra_land_drop n -> n
    | _ -> 0)

let landfall_draws t =
  List.sum (module Int) t.abilities ~f:(function
    | Ability.Landfall_draw n -> n
    | _ -> 0)

let colors t = Mana.Cost.colors t.mana_cost

let color_identity t =
  let set =
    List.fold (colors t) ~init:Mana.Color.Set.empty ~f:Set.add
  in
  let set =
    List.fold (mana_productions t) ~init:set ~f:(fun acc (prod, _) ->
        match prod with
        | Mana.Production.Fixed col -> Set.add acc col
        | Mana.Production.Choice cols -> List.fold cols ~init:acc ~f:Set.add
        | Mana.Production.Colorless | Mana.Production.Any_color -> acc)
  in
  List.filter Mana.Color.all ~f:(Set.mem set)

let effective_cost_with_tax ~commander_tax t =
  Mana.Cost.add_generic t.mana_cost (2 * commander_tax)

let to_string t =
  let types =
    List.map t.card_types ~f:Card_type.to_string |> String.concat ~sep:" "
  in
  let subtypes =
    match t.subtypes with
    | [] -> ""
    | xs -> " - " ^ String.concat xs ~sep:" "
  in
  if is_land t then sprintf "%s (%s%s)" t.name types subtypes
  else
    sprintf "%s %s (%s%s, CMC %d)" t.name (Mana.Cost.to_string t.mana_cost)
      types subtypes t.cmc

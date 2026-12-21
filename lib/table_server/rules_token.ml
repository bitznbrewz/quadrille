open! Core
open Quadrille_rules.Cr_types
module Card = Quadrille_protocol.Card

let color : Card.Color.t -> string = function
  | W -> "White"
  | U -> "Blue"
  | B -> "Black"
  | R -> "Red"
  | G -> "Green"
;;

let colors = function
  | [] -> "Colorless"
  | cs -> String.concat ~sep:" and " (List.map cs ~f:color)
;;

let mana : Mana_symbol.t -> string = function
  | Color c -> "{" ^ Card.Color.to_symbol c ^ "}"
  | Colorless -> "{C}"
;;

let card_type : Card.Card_type.t -> string = function
  | Artifact -> "Artifact"
  | Enchantment -> "Enchantment"
  | Creature -> "Creature"
  | Land -> "Land"
  | Instant -> "Instant"
  | Sorcery -> "Sorcery"
;;

let subtype : Subtype.t -> string = function
  | Basic basic -> Basic_land_type.to_string basic
  | Artifact_creature_type s | Creature_type s | Planeswalker_type s -> s
  | Treasure -> "Treasure"
  | Equipment -> "Equipment"
  | Aura -> "Aura"
  | Vehicle -> "Vehicle"
  | Food -> "Food"
  | Clue -> "Clue"
  | Adventure -> "Adventure"
  | Town -> "Town"
  | Planet -> "Planet"
  | Cave -> "Cave"
  | Lander -> "Lander"
  | Book -> "Book"
  | Lesson -> "Lesson"
  | Blood -> "Blood"
  | Saga -> "Saga"
  | Attraction -> "Attraction"
  | Class -> "Class"
;;

let keyword : Cr_keyword.t -> string = function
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
  | Shroud -> "Shroud"
  | Attack_haste -> "Can attack as though it had haste"
  | Hexproof -> "Hexproof"
  | Hexproof_from_instants -> "Hexproof from instants"
  | Menace -> "Menace"
  | Defender -> "Defender"
  | Cant_be_blocked -> "Cannot be blocked"
  | Ward n -> sprintf "Ward {%d}" n
  | Ward_life n -> sprintf "Ward—Pay %d life" n
  | Prowess -> "Prowess"
  | Extort -> "Extort"
  | Storm -> "Storm"
  | Gravestorm -> "Gravestorm"
  | Cascade -> "Cascade"
  | Casualty n -> sprintf "Casualty %d" n
  | Affinity_for_artifacts -> "Affinity for artifacts"
  | Improvise -> "Improvise"
  | Delve -> "Delve"
  | Convoke -> "Convoke"
  | Retrace -> "Retrace"
  | Soulbond -> "Soulbond"
  | Changeling -> "Changeling"
  | Devoid -> "Devoid"
  | Horsemanship -> "Horsemanship"
  | Protection_from_creature_type t -> "Protection from " ^ t
  | Crew_power_plus_two -> "Crews as though its power were 2 greater"
;;

let predefined : Predefined_token.t -> string = function
  | Treasure -> "Treasure"
  | Clue -> "Clue"
  | Food -> "Food"
  | Blood -> "Blood"
;;

let treasure = "{T}, Sacrifice this token: Add one mana of any color."
let clue = "{2}, Sacrifice this token: Draw a card."

let granted : Granted_ability.t -> string = function
  | Tap_for_mana m -> "{T}: Add " ^ mana m ^ "."
  | Tap_for_any_color -> "{T}: Add one mana of any color."
  | Tap_for_spells { amount; types } ->
    sprintf
      "{T}: Add %d mana of any one color for %s spells."
      amount
      (String.concat
         ~sep:" or "
         (List.map types ~f:(fun t -> String.lowercase (card_type t))))
  | Must_be_blocked -> "Must be blocked if able."
  | Sacrifice_for_any_color -> treasure
  | Clue_draw -> clue
  | Create_on_attack t -> "When this attacks, create a " ^ predefined t ^ " token."
  | Equip_zero -> "Equip {0}"
  | Switch_power_toughness -> "{0}: Switch power and toughness until end of turn."
  | Untap_and_modify_pt { mana; power; toughness } ->
    sprintf
      "%s, {Q}: %+d/%+d until end of turn."
      (Cr_mana_cost.to_string mana)
      power
      toughness
  | Draw_on_damage_to_player { count; _ } ->
    sprintf
      "When this deals damage to a player, draw %s."
      (if count = 1 then "a card" else sprintf "%d cards" count)
  | Prevent_combat_damage_and_draw _ ->
    "Prevent combat damage this would deal and draw a card."
;;

(* These are short descriptions for the board, not a second evaluator. A token's own
   modified stats and grants are already on its evaluated face. *)
let static : Static_mod.t -> string = function
  | Add_legendary -> "Legendary"
  | Remove_legendary -> "Loses legendary"
  | Add_type t -> card_type t
  | Add_subtype t -> subtype t
  | Set_types_and_subtypes { types; subtypes } ->
    String.concat ~sep:" " (List.map types ~f:card_type @ List.map subtypes ~f:subtype)
  | Become_basic_land ty | Add_basic_land_type ty -> Basic_land_type.to_string ty
  | Set_colors cs -> colors cs
  | Add_color c -> color c
  | Remove_all_abilities -> "Loses all abilities"
  | Add_keyword k -> keyword k
  | Grant_ability a -> granted a
  | Restrict Activate -> "Cannot activate abilities"
  | Restrict Untap_step -> "Does not untap during the untap step"
  | Restrict Be_blocked -> "Cannot be blocked"
  | Cant_block -> "Cannot block"
  | Set_cda_pt _ | Set_base_pt _ | Set_base_stat _ -> "Sets base stats"
  | Modify_pt (Const p, Const t) -> sprintf "%+d/%+d" p t
  | Modify_pt (p, t) ->
    let artifacts =
      Quantity.Count_objects (And [ Has_type Artifact; Controlled_by You ])
    in
    if Quantity.equal p artifacts && Quantity.equal t artifacts
    then "+1/+1 per artifact you control"
    else "Variable power and toughness"
  | Switch_pt -> "Switch power and toughness"
;;

let ability : Token_ability.t -> string = function
  | Treasure_mana -> treasure
  | Sacrifice_for_mana m -> "Sacrifice this token: Add " ^ mana m ^ "."
  | Food_life -> "{2}, {T}, Sacrifice this token: Gain 3 life."
  | Clue_draw -> clue
  | Blood_filter -> "{1}, {T}, Discard a card, Sacrifice this token: Draw a card."
  | Dies_create t -> "When this dies, create a " ^ predefined t ^ " token."
  | Triggered (event, outcome) ->
    let trigger =
      match event with
      | `Dies -> "When this dies"
      | `Attacks -> "When this attacks"
      | `Cast f ->
        if Object_filter.equal f (Not (Has_type Creature))
        then "When you cast a noncreature spell"
        else "On a qualifying cast"
    in
    let result =
      match outcome with
      | `Gain_life n -> sprintf "you gain %d life" n
      | `Damage_opponents n -> sprintf "this deals %d damage to each opponent" n
    in
    trigger ^ ", " ^ result ^ "."
  | Search_land { mana; filter; tapped } ->
    sprintf
      "%s, {T}, Sacrifice this token: Search for a %sland and put it onto the \
       battlefield%s."
      (Cr_mana_cost.to_string mana)
      (if Object_filter.equal filter Basic then "basic " else "qualifying ")
      (if tapped then " tapped" else "")
  | Continuous_grant grant ->
    let subject =
      if Object_filter.equal grant.filter Attached_to_source
      then "Equipped creature: "
      else if Object_filter.equal grant.filter Self
      then ""
      else "Affected objects: "
    in
    subject ^ String.concat ~sep:", " (List.map grant.mods ~f:static)
;;

let card_ref (ev : Evaluated_characteristics.t) =
  Option.map
    (Printed_characteristics.For_layers_and_view.token_text ev.face)
    ~f:(fun (_, intrinsic) ->
      let types =
        List.filter_opt
          [ Some "Token"
          ; Option.some_if ev.is_basic "Basic"
          ; Option.some_if ev.is_legendary "Legendary"
          ]
        @ List.map ev.types ~f:card_type
        @ if ev.is_planeswalker then [ "Planeswalker" ] else []
      in
      let type_line =
        String.concat ~sep:" " types
        ^
        match ev.subtypes with
        | [] -> ""
        | ts -> " — " ^ String.concat ~sep:" " (List.map ts ~f:subtype)
      in
      let keywords =
        List.map ev.keywords ~f:keyword |> List.stable_dedup ~compare:String.compare
      in
      let oracle_text =
        (if List.is_empty keywords then [] else [ String.concat ~sep:", " keywords ])
        @ (if ev.abilities_removed then [] else List.map intrinsic ~f:ability)
        @ List.map ev.granted_abilities ~f:granted
        @ (if ev.cant_block then [ "Cannot block" ] else [])
        @ [ colors ev.colors ]
        |> List.stable_dedup ~compare:String.compare
        |> String.concat ~sep:"\n"
      in
      Quadrille_table.Card_ref.simple
        ~layout:"token"
        ~is_token:true
        ~type_line
        ~oracle_text
        ?power:(Option.map ev.power ~f:Int.to_string)
        ?toughness:(Option.map ev.toughness ~f:Int.to_string)
        ~is_permanent:true
        ~is_land:(Evaluated_characteristics.is_land ev)
        ev.name)
;;

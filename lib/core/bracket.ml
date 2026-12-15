open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives

let rules_version = "2026-12-14 (WotC Commander Brackets Update, 59 Game Changers)"

module Tier = struct
  type t =
    | Bracket_1
    | Bracket_2
    | Bracket_3
    | Bracket_4
    | Bracket_5
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]

  let to_int = function
    | Bracket_1 -> 1
    | Bracket_2 -> 2
    | Bracket_3 -> 3
    | Bracket_4 -> 4
    | Bracket_5 -> 5
  ;;

  let of_int_opt = function
    | 1 -> Some Bracket_1
    | 2 -> Some Bracket_2
    | 3 -> Some Bracket_3
    | 4 -> Some Bracket_4
    | 5 -> Some Bracket_5
    | _ -> None
  ;;

  let name = function
    | Bracket_1 -> "Exhibition"
    | Bracket_2 -> "Battlecruiser"
    | Bracket_3 -> "Clash"
    | Bracket_4 -> "High-Power"
    | Bracket_5 -> "Unlimited"
  ;;

  let short_label t = sprintf "B%d" (to_int t)
  let label t = sprintf "Bracket %d (%s)" (to_int t) (name t)

  let expected_turns = function
    | Bracket_1 -> "9+ turns"
    | Bracket_2 -> "8+ turns"
    | Bracket_3 -> "6-7 turns"
    | Bracket_4 -> "5+ turns"
    | Bracket_5 -> "Any turn"
  ;;

  let max_game_changers = function
    | Bracket_1 | Bracket_2 -> Some 0
    | Bracket_3 -> Some 3
    | Bracket_4 -> Some 6
    | Bracket_5 -> None
  ;;

  let max_permanent_fast_mana_game_changers = function
    | Bracket_1 | Bracket_2 | Bracket_3 -> Some 0
    | Bracket_4 -> Some 3
    | Bracket_5 -> None
  ;;

  let description = function
    | Bracket_1 ->
      "Theme and self-expression over power; 0 Game Changers, 0 Permanent Fast Mana Game \
       Changers, no MLD, no extra turns, no 2-card infinite combos."
    | Bracket_2 ->
      "Unoptimized casual / precon-baseline power; 0 Game Changers, 0 Permanent Fast Mana \
       Game Changers, no MLD, no extra-turn chaining, no 2-card infinite combos."
    | Bracket_3 ->
      "Focused synergy and stronger staples; up to 3 Game Changers, 0 Permanent Fast Mana \
       Game Changers, no 2-card combos, no MLD, no extra-turn chaining."
    | Bracket_4 ->
      "High-power casual/optimized Commander; up to 6 Game Changers (at most 3 Permanent \
       Fast Mana Game Changers), 2-card combos and extra turns allowed, no MLD."
    | Bracket_5 ->
      "Unrestricted Commander including cEDH; unlimited Game Changers & Permanent Fast \
       Mana, MLD, extra-turn chaining, and fast combos all allowed."
  ;;

  let max a b = if to_int a >= to_int b then a else b
  let min a b = if to_int a <= to_int b then a else b
end

module Game_changer_category = struct
  type t =
    | Disruption
    | Tutors
    | Resource_advantage
    | Permanent_fast_mana
    | Combo_pieces
  [@@deriving sexp, bin_io, compare, equal, hash, enumerate, yojson]

  let to_string = function
    | Disruption -> "Disruption"
    | Tutors -> "Tutors"
    | Resource_advantage -> "Resource Advantage"
    | Permanent_fast_mana -> "Permanent Fast Mana"
    | Combo_pieces -> "Combo Pieces"
  ;;
end

module Combo_speed = struct
  type t =
    | Early
    | Late
  [@@deriving sexp, bin_io, compare, equal, hash, yojson]

  let to_string = function
    | Early -> "early"
    | Late -> "late"
  ;;
end

module Combo_match = struct
  type t =
    { card_a : string
    ; card_b : string
    ; speed : Combo_speed.t
    ; description : string
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]

  let to_string t =
    sprintf
      "%s + %s [%s: %s]"
      t.card_a
      t.card_b
      (Combo_speed.to_string t.speed)
      t.description
  ;;
end

module Extra_turn_hit = struct
  type t =
    { card_name : string
    ; repeatable_or_loop : bool
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]
end

module Floor_trigger = struct
  type kind =
    | Game_changers of { count : int }
    | Mass_land_denial of { count : int }
    | Extra_turns of
        { count : int
        ; chaining : bool
        }
    | Two_card_combo of { speed : Combo_speed.t }
    | Permanent_fast_mana of { count : int }
  [@@deriving sexp, bin_io, compare, equal, yojson]

  type t =
    { kind : kind
    ; floor : Tier.t
    ; cards : string list
    ; reason : string
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]
end

module Heuristic_signal = struct
  type t =
    { label : string
    ; points : float
    ; detail : string
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]
end

module Velocity_metrics = struct
  type t =
    { num_games : int
    ; turn_3_mana_mean : float option
    ; turn_5_mana_mean : float option
    ; commander_cast_turn_mean : float option
    ; commander_cast_rate : float
    ; keep_opening_seven_rate : float
    ; fastest_combo_turn_median : float option
    ; fastest_combo_turn_p25 : float option
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]
end

module Metrics = struct
  type t =
    { total_cards : int
    ; lands : int
    ; tapped_lands : int
    ; tapped_land_ratio : float
    ; avg_nonland_cmc : float
    ; ramp_count : int
    ; fast_mana_count : int
    ; has_sol_ring : bool
    ; card_draw_count : int
    ; tutor_count : int
    ; cheap_tutor_count : int
    ; interaction_count : int
    ; free_interaction_count : int
    ; cedh_staple_count : int
    ; cedh_commander : bool
    ; catalog_hits : int
    ; catalog_coverage : float
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]
end

module Card_input = struct
  type t =
    { name : string
    ; is_commander : bool
    ; quantity : int
    ; oracle_text : string option
    ; entry : Catalog.Entry.t option
    ; metadata : Card_metadata.t option
    ; game_changer_override : bool option
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]

  let make
        ~name
        ?(is_commander = false)
        ?(quantity = 1)
        ?oracle_text
        ?entry
        ?metadata
        ?game_changer_override
        ()
    =
    { name
    ; is_commander
    ; quantity = Int.max 1 quantity
    ; oracle_text
    ; entry
    ; metadata
    ; game_changer_override
    }
  ;;
end

(* === Name normalization & lookup helpers === *)

let normalize_key name = String.strip name |> String.lowercase

let name_keys name =
  let full = normalize_key name in
  let front = normalize_key (Card_metadata.front_face_name name) in
  if String.equal full front then [ full ] else [ full; front ]
;;

let build_name_set names =
  let tbl = String.Hash_set.create ~size:(List.length names * 2) () in
  List.iter names ~f:(fun name ->
    List.iter (name_keys name) ~f:(Hash_set.add tbl));
  tbl
;;

let mem_name_set set name = List.exists (name_keys name) ~f:(Hash_set.mem set)

(* === Official 59-card Commander Game Changers list (Dec 14, 2026 / 5 official categories) === *)

let game_changers_by_category : (Game_changer_category.t * string list) list =
  [ ( Game_changer_category.Disruption
    , [ "Aura Shards"
      ; "Braids, Cabal Minion"
      ; "Cyclonic Rift"
      ; "Drannith Magistrate"
      ; "Farewell"
      ; "Fierce Guardianship"
      ; "Force of Will"
      ; "Glacial Chasm"
      ; "Grand Arbiter Augustin IV"
      ; "Humility"
      ; "Narset, Parter of Veils"
      ; "Notion Thief"
      ; "Opposition Agent"
      ; "Orcish Bowmasters"
      ; "Teferi's Protection"
      ; "Tergrid, God of Fright // Tergrid's Lantern"
      ; "The Tabernacle at Pendrell Vale"
      ] )
  ; ( Game_changer_category.Tutors
    , [ "Crop Rotation"
      ; "Demonic Consultation"
      ; "Demonic Tutor"
      ; "Enlightened Tutor"
      ; "Entomb"
      ; "Gamble"
      ; "Gifts Ungiven"
      ; "Imperial Seal"
      ; "Intuition"
      ; "Mystical Tutor"
      ; "Natural Order"
      ; "Survival of the Fittest"
      ; "Tainted Pact"
      ; "Vampiric Tutor"
      ; "Worldly Tutor"
      ] )
  ; ( Game_changer_category.Resource_advantage
    , [ "Bolas's Citadel"
      ; "Field of the Dead"
      ; "Griselbrand"
      ; "Jeska's Will"
      ; "Mana Drain"
      ; "Necropotence"
      ; "Rhystic Study"
      ; "Seedborn Muse"
      ; "Smothering Tithe"
      ; "Sylvan Primordial"
      ; "The One Ring"
      ] )
  ; ( Game_changer_category.Permanent_fast_mana
    , [ "Ancient Tomb"
      ; "Chrome Mox"
      ; "Gaea's Cradle"
      ; "Gemstone Caverns"
      ; "Grim Monolith"
      ; "Lion's Eye Diamond"
      ; "Mana Vault"
      ; "Mishra's Workshop"
      ; "Mox Amber"
      ; "Mox Diamond"
      ; "Mox Opal"
      ; "Serra's Sanctum"
      ] )
  ; ( Game_changer_category.Combo_pieces
    , [ "Ad Nauseam"
      ; "Displacer Kitten"
      ; "Thassa's Oracle"
      ; "Underworld Breach"
      ] )
  ]
;;

let game_changers =
  List.concat_map game_changers_by_category ~f:snd
  |> List.sort ~compare:String.compare
;;

let game_changer_category_table =
  let tbl = String.Table.create ~size:(List.length game_changers * 2) () in
  List.iter game_changers_by_category ~f:(fun (cat, names) ->
    List.iter names ~f:(fun name ->
      List.iter (name_keys name) ~f:(fun key -> Hashtbl.set tbl ~key ~data:cat)));
  tbl
;;

let game_changer_category name =
  List.find_map (name_keys name) ~f:(Hashtbl.find game_changer_category_table)
;;

let is_game_changer name = Option.is_some (game_changer_category name)

let is_permanent_fast_mana_game_changer name =
  match game_changer_category name with
  | Some Permanent_fast_mana -> true
  | _ -> false
;;

(* === Mass Land Denial (MLD) registry + conservative Oracle fallback === *)

let mld_cards =
  [ "Acid Rain"
  ; "Apocalypse"
  ; "Armageddon"
  ; "Back to Basics"
  ; "Bearer of the Heavens"
  ; "Blood Moon"
  ; "Boil"
  ; "Boiling Seas"
  ; "Boom // Bust"
  ; "Burning of Xinye"
  ; "Cataclysm"
  ; "Catastrophe"
  ; "Choke"
  ; "Contamination"
  ; "Death Cloud"
  ; "Decree of Annihilation"
  ; "Desolation"
  ; "Desolation Angel"
  ; "Destructive Force"
  ; "Devastation"
  ; "Epicenter"
  ; "Fall of the Thran"
  ; "Flashfires"
  ; "Global Ruin"
  ; "Hall of Gemstone"
  ; "Harbinger of the Seas"
  ; "Hokori, Dust Drinker"
  ; "Impending Disaster"
  ; "Infernal Darkness"
  ; "Jokulhaups"
  ; "Keldon Firebombers"
  ; "Magus of the Moon"
  ; "Mana Web"
  ; "Myojin of Infinite Rage"
  ; "Numot, the Devastator"
  ; "Obliterate"
  ; "Omen of Fire"
  ; "Pox"
  ; "Price of Glory"
  ; "Ravages of War"
  ; "Razia's Purification"
  ; "Realm Razer"
  ; "Restore Balance"
  ; "Rising Waters"
  ; "Ruination"
  ; "Smokestack"
  ; "Stasis"
  ; "Static Orb"
  ; "Sunder"
  ; "Tangle Wire"
  ; "Tectonic Break"
  ; "Thoughts of Ruin"
  ; "Tsunami"
  ; "Vorinclex, Voice of Hunger"
  ; "Wake of Destruction"
  ; "Wildfire"
  ; "Winter Moon"
  ; "Winter Orb"
  ; "Worldfire"
  ; "Worldslayer"
  ]
;;

let mld_set = build_name_set mld_cards

let oracle_indicates_mld oracle_text =
  let low = String.lowercase oracle_text in
  let has sub = String.is_substring low ~substring:sub in
  (* Exclude cards that replace destroyed nonbasic lands with basics
     (e.g., From the Ashes, Wave of Vitriol). *)
  let replaces_with_basics =
    has "search their library for" && has "basic land" && has "onto the battlefield"
  in
  if replaces_with_basics
  then false
  else
    has "destroy all lands"
    || has "exile all lands"
    || has "destroy all nonbasic lands"
    || has "exile all nonbasic lands"
    || has "return all lands to their owners' hands"
    || has "lands don't untap during their controllers' untap steps"
    || has "nonbasic lands don't untap during their controllers' untap steps"
    || has "players can't untap more than one land"
    || has "each player sacrifices all lands"
;;

let is_mass_land_denial ?oracle_text name =
  mem_name_set mld_set name
  ||
  match oracle_text with
  | Some txt when not (String.is_empty txt) -> oracle_indicates_mld txt
  | _ -> false
;;

(* === Extra-turn cards (isolated vs. repeatable/loopable) === *)

let repeatable_extra_turn_cards =
  [ "Beacon of Tomorrows"
  ; "Expropriate"
  ; "Lighthouse Chronologist"
  ; "Magistrate's Scepter"
  ; "Medomai the Ageless"
  ; "Nexus of Fate"
  ; "Sage of Hours"
  ; "Time Sieve"
  ; "Time Stretch"
  ; "Timestream Navigator"
  ; "Walk the Aeons"
  ; "Wanderwine Prophets"
  ]
;;

let single_extra_turn_cards =
  [ "Alchemist's Gambit"
  ; "Alrund's Epiphany"
  ; "Capture of Jingzhou"
  ; "Chance for Glory"
  ; "Final Fortune"
  ; "Gonti's Aether Heart"
  ; "Ichormoon Gauntlet"
  ; "Karn's Temporal Sundering"
  ; "Last Chance"
  ; "Notorious Throng"
  ; "Part the Waterveil"
  ; "Plea for Power"
  ; "Ral Zarek"
  ; "Rise of the Eldrazi"
  ; "Savor the Moment"
  ; "Second Chance"
  ; "Seedtime"
  ; "Stitch in Time"
  ; "Temporal Extortion"
  ; "Temporal Manipulation"
  ; "Temporal Mastery"
  ; "Temporal Trespass"
  ; "Time Warp"
  ; "Timesifter"
  ; "Ugin's Nexus"
  ; "Warrior's Oath"
  ]
;;

let repeatable_extra_turn_set = build_name_set repeatable_extra_turn_cards
let single_extra_turn_set = build_name_set single_extra_turn_cards

let oracle_indicates_extra_turn oracle_text =
  let low = String.lowercase oracle_text in
  let has sub = String.is_substring low ~substring:sub in
  (* Exclude hate pieces (Trouble in Pairs / Stranglehold) and opponent makeup
     turns (Emrakul, the Promised End). *)
  let is_excluded =
    has "would begin an extra turn"
    || has "skips that turn"
    || has "would take an extra turn"
    || has "can't take extra turns"
    || has "that player takes an extra turn"
    || has "target opponent takes an extra turn"
  in
  if is_excluded
  then false
  else
    has "take an extra turn"
    || has "takes an extra turn"
    || has "take two extra turns"
    || has "takes two extra turns"
;;

let classify_extra_turn ?oracle_text name =
  if mem_name_set repeatable_extra_turn_set name
  then Some { Extra_turn_hit.card_name = name; repeatable_or_loop = true }
  else if mem_name_set single_extra_turn_set name
  then Some { Extra_turn_hit.card_name = name; repeatable_or_loop = false }
  else (
    match oracle_text with
    | Some txt when (not (String.is_empty txt)) && oracle_indicates_extra_turn txt ->
      let low = String.lowercase txt in
      let repeatable =
        String.is_substring low ~substring:"shuffle"
        || String.is_substring low ~substring:"buyback"
        || String.is_substring low ~substring:"two extra turns"
      in
      Some { Extra_turn_hit.card_name = name; repeatable_or_loop = repeatable }
    | _ -> None)
;;

(* === Known high-signal 2-card infinite / game-ending combos === *)

type combo_spec =
  { a : string
  ; b : string
  ; speed : Combo_speed.t
  ; description : string
  }

let two_card_combo_specs : combo_spec list =
  let early a b description = { a; b; speed = Early; description } in
  let late a b description = { a; b; speed = Late; description } in
  [ (* Thassa's Oracle lines *)
    early "Thassa's Oracle" "Demonic Consultation" "Instant library-exile win"
  ; early "Thassa's Oracle" "Tainted Pact" "Instant library-exile win"
  ; (* Underworld Breach / LED / Brain Freeze *)
    early "Underworld Breach" "Lion's Eye Diamond" "Fast mana + graveyard storm loop"
  ; early "Underworld Breach" "Brain Freeze" "Self-mill storm win engine"
  ; (* Isochron Scepter / Dramatic Reversal *)
    early "Isochron Scepter" "Dramatic Reversal" "Infinite mana & untaps with rocks"
  ; (* Heliod / Walking Ballista *)
    early "Heliod, Sun-Crowned" "Walking Ballista" "Infinite lifelink ping damage"
  ; (* Basalt / Grim Monolith infinite colorless *)
    early "Basalt Monolith" "Kinnan, Bonder Prodigy" "Infinite colorless mana"
  ; early "Basalt Monolith" "Zirda, the Dawnwaker" "Infinite colorless mana"
  ; early "Basalt Monolith" "Rings of Brighthearth" "Infinite colorless mana"
  ; late "Basalt Monolith" "Forsaken Monument" "Infinite colorless mana"
  ; early "Grim Monolith" "Power Artifact" "Infinite colorless mana"
  ; early "Grim Monolith" "Zirda, the Dawnwaker" "Infinite colorless mana"
  ; (* Chain of Smog magecraft *)
    early "Witherbloom Apprentice" "Chain of Smog" "Infinite life drain via magecraft"
  ; late "Professor Onyx" "Chain of Smog" "Infinite life drain via magecraft"
  ; (* Food Chain exile creatures *)
    early "Food Chain" "Squee, the Immortal" "Infinite creature mana"
  ; early "Food Chain" "Eternal Scourge" "Infinite creature mana"
  ; early "Food Chain" "Misthollow Griffin" "Infinite creature mana"
  ; (* Dualcaster Mage clone loops *)
    early "Dualcaster Mage" "Twinflame" "Infinite hasty Dualcaster tokens"
  ; early "Dualcaster Mage" "Heat Shimmer" "Infinite hasty Dualcaster tokens"
  ; early "Dualcaster Mage" "Molten Duplication" "Infinite hasty Dualcaster tokens"
  ; early "Dualcaster Mage" "Saw in Half" "Infinite Dualcaster ETBs/tokens"
  ; (* Devoted Druid infinite green *)
    early "Devoted Druid" "Vizier of Remedies" "Infinite green mana"
  ; early "Devoted Druid" "Swift Reconfiguration" "Infinite green mana"
  ; early "Devoted Druid" "Machine God's Effigy" "Infinite green mana"
  ; (* Worldgorger Dragon / Abdel Adrian flicker loops *)
    early "Worldgorger Dragon" "Animate Dead" "Infinite mana & ETB flicker loop"
  ; early "Worldgorger Dragon" "Dance of the Dead" "Infinite mana & ETB flicker loop"
  ; early "Worldgorger Dragon" "Necromancy" "Infinite mana & ETB flicker loop"
  ; early "Abdel Adrian, Gorion's Ward" "Animate Dead" "Infinite tokens & mana flicker"
  ; early "Abdel Adrian, Gorion's Ward" "Dance of the Dead" "Infinite tokens & mana flicker"
  ; early "Abdel Adrian, Gorion's Ward" "Necromancy" "Infinite tokens & mana flicker"
  ; (* Kiki-Jiki / Splinter Twin *)
    early "Kiki-Jiki, Mirror Breaker" "Zealous Conscripts" "Infinite hasty tokens"
  ; early "Kiki-Jiki, Mirror Breaker" "Felidar Guardian" "Infinite hasty tokens"
  ; early "Kiki-Jiki, Mirror Breaker" "Pestermite" "Infinite hasty tokens"
  ; early "Kiki-Jiki, Mirror Breaker" "Deceiver Exarch" "Infinite hasty tokens"
  ; early "Kiki-Jiki, Mirror Breaker" "Village Bell-Ringer" "Infinite hasty tokens"
  ; early "Kiki-Jiki, Mirror Breaker" "Restoration Angel" "Infinite hasty tokens"
  ; early "Kiki-Jiki, Mirror Breaker" "Combat Celebrant" "Infinite combat steps"
  ; early "Kiki-Jiki, Mirror Breaker" "Hyrax Tower Scout" "Infinite hasty tokens"
  ; early "Splinter Twin" "Pestermite" "Infinite hasty tokens"
  ; early "Splinter Twin" "Deceiver Exarch" "Infinite hasty tokens"
  ; early "Splinter Twin" "Zealous Conscripts" "Infinite hasty tokens"
  ; early "Splinter Twin" "Village Bell-Ringer" "Infinite hasty tokens"
  ; (* Commander cEDH 2-card lines *)
    early "Malcolm, Keen-Eyed Navigator" "Glint-Horn Buccaneer" "Infinite damage & Treasures"
  ; early "Magda, Brazen Outlaw" "Clock of Omens" "Infinite tapped Treasures & tutor chain"
  ; early "Stella Lee, Wild Card" "Twisted Fealty" "Infinite copy burn win"
  ; early "Stella Lee, Wild Card" "Cerulean Wisps" "Draw entire library"
  ; early "Stella Lee, Wild Card" "Refocus" "Draw entire library"
  ; early "Stella Lee, Wild Card" "Twitch" "Draw entire library"
  ; early "Godo, Bandit Warlord" "Helm of the Host" "Infinite combat steps"
  ; early "Time Sieve" "Tivit, Seller of Secrets" "Infinite extra turns"
  ; early "Painter's Servant" "Grindstone" "Mill opponent's entire library"
  ; (* Curiosity / Niv-Mizzet *)
    late "Niv-Mizzet, Parun" "Curiosity" "Draw deck & deal lethal pings"
  ; late "Niv-Mizzet, Parun" "Ophidian Eye" "Draw deck & deal lethal pings"
  ; late "Niv-Mizzet, Parun" "Tandem Lookout" "Draw deck & deal lethal pings"
  ; late "Niv-Mizzet, the Firemind" "Curiosity" "Draw deck & deal lethal pings"
  ; late "Niv-Mizzet, the Firemind" "Ophidian Eye" "Draw deck & deal lethal pings"
  ; late "Niv-Mizzet, Parun" "Niv-Mizzet, Visionary" "Draw deck & deal lethal pings"
  ; (* Mindcrank *)
    early "Mindcrank" "Bloodchief Ascension" "Infinite mill & life drain"
  ; early "Mindcrank" "Duskmantle Guildmage" "Infinite mill & life loss"
  ; (* Broodscale / Scurry Oak *)
    early "Basking Broodscale" "Sadistic Glee" "Infinite Eldrazi Spawn & mana"
  ; early "Basking Broodscale" "Rosie Cotton of South Lane" "Infinite Eldrazi Spawn & mana"
  ; early "Scurry Oak" "Rosie Cotton of South Lane" "Infinite Squirrel tokens"
  ; late "Scurry Oak" "Ivy Lane Denizen" "Infinite Squirrel tokens"
  ; late "Herd Baloth" "Ivy Lane Denizen" "Infinite Beast tokens"
  ; (* Life-drain loops (high mana / late-game) *)
    late "Exquisite Blood" "Sanguine Bond" "Infinite life gain / life loss loop"
  ; late "Exquisite Blood" "Vito, Thorn of the Dusk Rose" "Infinite life gain / life loss loop"
  ; late "Exquisite Blood" "Dina, Soul Steeper" "Infinite life gain / life loss loop"
  ; late "Exquisite Blood" "Marauding Blight-Priest" "Infinite life gain / life loss loop"
  ; late "Exquisite Blood" "Enduring Tenacity" "Infinite life gain / life loss loop"
  ; late "Bloodthirsty Conqueror" "Sanguine Bond" "Infinite life gain / life loss loop"
  ; late "Bloodthirsty Conqueror" "Vito, Thorn of the Dusk Rose" "Infinite life gain / life loss loop"
  ; late "Bloodthirsty Conqueror" "Dina, Soul Steeper" "Infinite life gain / life loss loop"
  ; late "Bloodthirsty Conqueror" "Marauding Blight-Priest" "Infinite life gain / life loss loop"
  ; late "Bloodthirsty Conqueror" "Enduring Tenacity" "Infinite life gain / life loss loop"
  ; (* High-mana classic 2-card loops *)
    late "Mikaeus, the Unhallowed" "Triskelion" "Infinite undying ping damage"
  ; late "Deadeye Navigator" "Peregrine Drake" "Infinite mana via flicker"
  ; late "Deadeye Navigator" "Palinchron" "Infinite mana via flicker"
  ; late "Deadeye Navigator" "Great Whale" "Infinite mana via flicker"
  ; late "Aurelia, the Warleader" "Helm of the Host" "Infinite combat steps"
  ; late "Aggravated Assault" "Savage Ventmaw" "Infinite combat steps"
  ; late "Aggravated Assault" "Old Gnawbone" "Infinite combat steps"
  ; late "Aggravated Assault" "Sword of Feast and Famine" "Infinite combat steps"
  ]
;;

let detect_combos names =
  let present = build_name_set names in
  List.filter_map two_card_combo_specs ~f:(fun spec ->
    if mem_name_set present spec.a && mem_name_set present spec.b
    then
      Some
        { Combo_match.card_a = spec.a
        ; card_b = spec.b
        ; speed = spec.speed
        ; description = spec.description
        }
    else None)
;;

(* === Heuristic power registries (fast mana, free interaction, cEDH meta) === *)

let fast_mana_cards =
  (* Explosive net-positive or 0-CMC acceleration (Sol Ring is tracked separately
     since it appears in virtually all precons / Bracket 2 decks). *)
  [ "Ancient Tomb"
  ; "Cabal Ritual"
  ; "Carpet of Flowers"
  ; "Chrome Mox"
  ; "City of Traitors"
  ; "Culling the Weak"
  ; "Dark Ritual"
  ; "Desperate Ritual"
  ; "Elvish Spirit Guide"
  ; "Gaea's Cradle"
  ; "Gemstone Caverns"
  ; "Grim Monolith"
  ; "Jeska's Will"
  ; "Lion's Eye Diamond"
  ; "Lotus Petal"
  ; "Mana Vault"
  ; "Mishra's Workshop"
  ; "Mox Amber"
  ; "Mox Diamond"
  ; "Mox Opal"
  ; "Pyretic Ritual"
  ; "Rain of Filth"
  ; "Rite of Flame"
  ; "Seething Song"
  ; "Serra's Sanctum"
  ; "Simian Spirit Guide"
  ; "Songs of the Damned"
  ]
;;

let fast_mana_set = build_name_set fast_mana_cards
let is_fast_mana name = mem_name_set fast_mana_set name

let free_interaction_cards =
  [ "Commandeer"
  ; "Daze"
  ; "Deadly Rollick"
  ; "Deflecting Swat"
  ; "Disrupting Shoal"
  ; "Endurance"
  ; "Fierce Guardianship"
  ; "Flare of Denial"
  ; "Flare of Duplication"
  ; "Flare of Fortitude"
  ; "Flare of Malice"
  ; "Flawless Maneuver"
  ; "Foil"
  ; "Force of Negation"
  ; "Force of Vigor"
  ; "Force of Will"
  ; "Fury"
  ; "Grief"
  ; "Mental Misstep"
  ; "Mindbreak Trap"
  ; "Misdirection"
  ; "Pact of Negation"
  ; "Slaughter Pact"
  ; "Snuff Out"
  ; "Solitude"
  ; "Subtlety"
  ]
;;

let free_interaction_set = build_name_set free_interaction_cards
let is_free_interaction name = mem_name_set free_interaction_set name

let cedh_staples =
  [ "Ad Nauseam"
  ; "Ancient Tomb"
  ; "Brain Freeze"
  ; "Cabal Ritual"
  ; "Carpet of Flowers"
  ; "Chrome Mox"
  ; "City of Brass"
  ; "City of Traitors"
  ; "Culling the Weak"
  ; "Dark Ritual"
  ; "Deflecting Swat"
  ; "Demonic Consultation"
  ; "Demonic Tutor"
  ; "Diabolic Intent"
  ; "Drannith Magistrate"
  ; "Enlightened Tutor"
  ; "Esper Sentinel"
  ; "Fierce Guardianship"
  ; "Finale of Devastation"
  ; "Flusterstorm"
  ; "Force of Negation"
  ; "Force of Will"
  ; "Gaea's Cradle"
  ; "Gamble"
  ; "Gemstone Caverns"
  ; "Grand Abolisher"
  ; "Grim Monolith"
  ; "Imperial Seal"
  ; "Intuition"
  ; "Jeska's Will"
  ; "Lion's Eye Diamond"
  ; "Lotho, Corrupt Shirriff"
  ; "Lotus Petal"
  ; "Mana Confluence"
  ; "Mana Vault"
  ; "Mental Misstep"
  ; "Mindbreak Trap"
  ; "Mox Amber"
  ; "Mox Diamond"
  ; "Mox Opal"
  ; "Mystic Remora"
  ; "Mystical Tutor"
  ; "Necropotence"
  ; "Opposition Agent"
  ; "Orcish Bowmasters"
  ; "Pact of Negation"
  ; "Pollywog Prodigy"
  ; "Ragavan, Nimble Pilferer"
  ; "Ranger-Captain of Eos"
  ; "Rhystic Study"
  ; "Rite of Flame"
  ; "Sevinne's Reclamation"
  ; "Silence"
  ; "Simian Spirit Guide"
  ; "Smothering Tithe"
  ; "Swan Song"
  ; "Tainted Pact"
  ; "Thassa's Oracle"
  ; "The One Ring"
  ; "Underworld Breach"
  ; "Vampiric Tutor"
  ; "Wheel of Fortune"
  ; "Wishclaw Talisman"
  ; "Worldly Tutor"
  ]
;;

let cedh_staples_set = build_name_set cedh_staples

let cedh_commanders =
  [ "Atraxa, Grand Unifier"
  ; "Dargo, the Shipwrecker"
  ; "Derevi, Empyrial Tactician"
  ; "Etali, Primal Conqueror // Etali, Primal Sickness"
  ; "Godo, Bandit Warlord"
  ; "Inalla, Archmage Ritualist"
  ; "K'rrik, Son of Yawgmoth"
  ; "Kenrith, the Returned King"
  ; "Kinnan, Bonder Prodigy"
  ; "Korvold, Fae-Cursed King"
  ; "Kraum, Ludevic's Opus"
  ; "Magda, Brazen Outlaw"
  ; "Malcolm, Keen-Eyed Navigator"
  ; "Najeela, the Blade-Blossom"
  ; "Ob Nixilis, Captive Kingpin"
  ; "Ral, Monsoon Mage // Ral, Leyline Prodigy"
  ; "Rocco, Cabaretti Caterer"
  ; "Rograkh, Son of Rohgahh"
  ; "Silas Renn, Seeker Adept"
  ; "Sisay, Weatherlight Captain"
  ; "Stella Lee, Wild Card"
  ; "Talion, the Kindly Lord"
  ; "Tayam, Luminous Enigma"
  ; "Tevesh Szat, Doom of Fools"
  ; "Thrasios, Triton Hero"
  ; "Tivit, Seller of Secrets"
  ; "Tymna the Weaver"
  ; "Urza, Lord High Artificer"
  ; "Vial Smasher the Fierce"
  ; "Winota, Joiner of Forces"
  ; "Yuriko, the Tiger's Shadow"
  ]
;;

let cedh_commanders_set = build_name_set cedh_commanders

(* === Report === *)

module Report = struct
  type t =
    { deck_name : string
    ; commanders : string list
    ; rules_version : string
    ; minimum_bracket : Tier.t
    ; estimated_bracket : Tier.t
    ; power_score : float
    ; game_changers : string list
    ; permanent_fast_mana_game_changers : string list [@sexp.default []] [@yojson.default []]
    ; mass_land_denial : string list
    ; extra_turns : Extra_turn_hit.t list
    ; extra_turn_chaining : bool
    ; two_card_combos : Combo_match.t list
    ; floor_triggers : Floor_trigger.t list
    ; signals : Heuristic_signal.t list
    ; metrics : Metrics.t
    ; velocity : Velocity_metrics.t option
    ; downgrade_suggestions : string list
    ; notes : string list
    }
  [@@deriving sexp, bin_io, compare, equal, yojson]

  let one_line_summary t =
    let gc_str =
      match List.length t.game_changers, List.length t.permanent_fast_mana_game_changers with
      | 0, _ -> "0 GC"
      | n, 0 -> sprintf "%d GC" n
      | n, pfm -> sprintf "%d GC (%d PFM)" n pfm
    in
    let extra_parts =
      let q = Queue.create () in
      Queue.enqueue q gc_str;
      if not (List.is_empty t.mass_land_denial)
      then Queue.enqueue q (sprintf "%d MLD" (List.length t.mass_land_denial));
      if not (List.is_empty t.extra_turns)
      then
        Queue.enqueue
          q
          (sprintf
             "%d extra-turn%s"
             (List.length t.extra_turns)
             (if t.extra_turn_chaining then " (chaining)" else ""));
      if not (List.is_empty t.two_card_combos)
      then Queue.enqueue q (sprintf "%d 2-card combo(s)" (List.length t.two_card_combos));
      String.concat (Queue.to_list q) ~sep:", "
    in
    if Tier.equal t.minimum_bracket t.estimated_bracket
    then sprintf "%s [%s]" (Tier.label t.estimated_bracket) extra_parts
    else
      sprintf
        "%s (floor %s) [%s]"
        (Tier.label t.estimated_bracket)
        (Tier.short_label t.minimum_bracket)
        extra_parts
  ;;

  let to_string t =
    let buf = Buffer.create 1024 in
    let p fmt = bprintf buf fmt in
    p "Commander Bracket Report: %s\n" t.deck_name;
    (match t.commanders with
     | [] -> ()
     | cs -> p "  Commander:          %s\n" (String.concat cs ~sep:" / "));
    p "  Ruleset:            %s\n" t.rules_version;
    p
      "  Estimated Bracket:  %s  (expected pace: %s)\n"
      (Tier.label t.estimated_bracket)
      (Tier.expected_turns t.estimated_bracket);
    p "  Hard Floor:         %s\n" (Tier.label t.minimum_bracket);
    p "  Heuristic Score:    %.1f / 100.0\n" t.power_score;
    p "\nHard Bracket Rules:\n";
    p
      "  Game Changers (%d):  %s\n"
      (List.length t.game_changers)
      (if List.is_empty t.game_changers
       then "none"
       else String.concat t.game_changers ~sep:", ");
    p
      "  Perm. Fast Mana (%d): %s\n"
      (List.length t.permanent_fast_mana_game_changers)
      (if List.is_empty t.permanent_fast_mana_game_changers
       then "none"
       else String.concat t.permanent_fast_mana_game_changers ~sep:", ");
    p
      "  Mass Land Denial:   %s\n"
      (if List.is_empty t.mass_land_denial
       then "none"
       else String.concat t.mass_land_denial ~sep:", ");
    p
      "  Extra Turns (%d):    %s%s\n"
      (List.length t.extra_turns)
      (if List.is_empty t.extra_turns
       then "none"
       else
         List.map t.extra_turns ~f:(fun h ->
           if h.repeatable_or_loop then h.card_name ^ " [repeatable]" else h.card_name)
         |> String.concat ~sep:", ")
      (if t.extra_turn_chaining then " -> chaining risk" else "");
    p
      "  2-Card Combos (%d):  %s\n"
      (List.length t.two_card_combos)
      (if List.is_empty t.two_card_combos
       then "none"
       else List.map t.two_card_combos ~f:Combo_match.to_string |> String.concat ~sep:"; ");
    if not (List.is_empty t.floor_triggers)
    then (
      p "\nFloor Triggers:\n";
      List.iter t.floor_triggers ~f:(fun tr ->
        p "  - [%s+] %s\n" (Tier.short_label tr.floor) tr.reason));
    let m = t.metrics in
    p "\nDeck Metrics:\n";
    p
      "  Cards: %d | Lands: %d (tapped: %d, %.0f%%) | Avg Nonland CMC: %.2f\n"
      m.total_cards
      m.lands
      m.tapped_lands
      (m.tapped_land_ratio *. 100.0)
      m.avg_nonland_cmc;
    p
      "  Ramp: %d | Fast Mana: %d%s | Draw: %d | Tutors: %d (<=2 CMC: %d)\n"
      m.ramp_count
      m.fast_mana_count
      (if m.has_sol_ring then " (+Sol Ring)" else "")
      m.card_draw_count
      m.tutor_count
      m.cheap_tutor_count;
    p
      "  Interaction: %d (free: %d) | cEDH Staples: %d | Catalog Coverage: %.0f%%\n"
      m.interaction_count
      m.free_interaction_count
      m.cedh_staple_count
      (m.catalog_coverage *. 100.0);
    Option.iter t.velocity ~f:(fun v ->
      let fmt_opt = function
        | Some x -> sprintf "%.2f" x
        | None -> "n/a"
      in
      p "\nGoldfish Velocity (%d games):\n" v.num_games;
      p
        "  T3 Mana: %s | T5 Mana: %s | Keep-7: %.1f%% | Cmdr Rate: %.1f%%%s\n"
        (fmt_opt v.turn_3_mana_mean)
        (fmt_opt v.turn_5_mana_mean)
        (v.keep_opening_seven_rate *. 100.0)
        (v.commander_cast_rate *. 100.0)
        (match v.commander_cast_turn_mean with
         | None -> ""
         | Some ct -> sprintf " (avg T%.2f)" ct);
      Option.iter v.fastest_combo_turn_median ~f:(fun med ->
        let p25_str =
          match v.fastest_combo_turn_p25 with
          | None -> ""
          | Some p25 -> sprintf ", p25 T%.1f" p25
        in
        p "  Detected Combo Assembly: median T%.1f%s\n" med p25_str));
    if not (List.is_empty t.signals)
    then (
      p "\nHeuristic Breakdown:\n";
      List.iter t.signals ~f:(fun s ->
        let sign = if Float.( >= ) s.points 0.0 then "+" else "" in
        p "  %s%-5.1f  %-22s %s\n" sign s.points s.label s.detail));
    if not (List.is_empty t.downgrade_suggestions)
    then (
      p "\nHow To Lower Bracket:\n";
      List.iter t.downgrade_suggestions ~f:(fun sug -> p "  - %s\n" sug));
    if not (List.is_empty t.notes)
    then (
      p "\nNotes:\n";
      List.iter t.notes ~f:(fun note -> p "  * %s\n" note));
    Buffer.contents buf
  ;;
end

(* === Core evaluation === *)

let resolve_entry ?catalog (input : Card_input.t) : Catalog.Entry.t option * bool =
  match input.entry with
  | Some e -> Some e, true
  | None ->
    (match Option.bind catalog ~f:(fun cat -> Catalog.find cat input.name) with
     | Some e -> Some e, true
     | None ->
       (match input.metadata with
        | Some meta ->
          let abilities = Catalog.infer_abilities_from_metadata meta in
          Some (Catalog.Entry.of_metadata ~abilities meta), true
        | None -> None, false))
;;

let effective_oracle_text (input : Card_input.t) : string option =
  match input.oracle_text with
  | Some s when not (String.is_empty (String.strip s)) -> Some s
  | _ ->
    (match input.metadata with
     | Some meta when not (String.is_empty (String.strip meta.oracle_text)) ->
       Some meta.oracle_text
     | _ -> None)
;;

let dedup_names xs =
  let seen = String.Hash_set.create () in
  List.filter xs ~f:(fun name ->
    let k = normalize_key name in
    if Hash_set.mem seen k
    then false
    else (
      Hash_set.add seen k;
      true))
;;

let evaluate_cards ?(deck_name = "Unnamed Deck") ?catalog ?velocity (inputs : Card_input.t list)
  : Report.t
  =
  let inputs = List.filter inputs ~f:(fun c -> c.quantity > 0) in
  let commanders =
    List.filter_map inputs ~f:(fun c -> Option.some_if c.is_commander c.name) |> dedup_names
  in
  let expanded_names =
    List.concat_map inputs ~f:(fun c -> List.init c.quantity ~f:(fun _ -> c.name))
  in
  let total_cards = List.length expanded_names in
  (* 1. Collect hard-rule hits *)
  let game_changers_found = Queue.create () in
  let permanent_fast_mana_gcs_found = Queue.create () in
  let mld_found = Queue.create () in
  let extra_turns_found = Queue.create () in
  let seen_et = String.Hash_set.create () in
  let has_panoptic_mirror = ref false in
  (* 2. Collect deck metrics *)
  let lands = ref 0 in
  let tapped_lands = ref 0 in
  let nonland_count = ref 0 in
  let nonland_cmc_sum = ref 0 in
  let ramp_count = ref 0 in
  let fast_mana_count = ref 0 in
  let has_sol_ring = ref false in
  let card_draw_count = ref 0 in
  let tutor_count = ref 0 in
  let cheap_tutor_count = ref 0 in
  let interaction_count = ref 0 in
  let free_interaction_count = ref 0 in
  let cedh_staple_count = ref 0 in
  let catalog_hits = ref 0 in
  List.iter inputs ~f:(fun input ->
    let qty = input.quantity in
    let oracle_text = effective_oracle_text input in
    let gc =
      match input.game_changer_override with
      | Some b -> b
      | None -> is_game_changer input.name
    in
    if gc
    then (
      Queue.enqueue game_changers_found input.name;
      if is_permanent_fast_mana_game_changer input.name
      then Queue.enqueue permanent_fast_mana_gcs_found input.name);
    if is_mass_land_denial ?oracle_text input.name then Queue.enqueue mld_found input.name;
    (match classify_extra_turn ?oracle_text input.name with
     | Some hit ->
       let k = normalize_key hit.card_name in
       if not (Hash_set.mem seen_et k)
       then (
         Hash_set.add seen_et k;
         Queue.enqueue extra_turns_found hit)
     | None -> ());
    if Card_metadata.names_match input.name "Sol Ring" then has_sol_ring := true;
    if Card_metadata.names_match input.name "Panoptic Mirror"
    then has_panoptic_mirror := true;
    if is_fast_mana input.name then fast_mana_count := !fast_mana_count + qty;
    if is_free_interaction input.name
    then free_interaction_count := !free_interaction_count + qty;
    if mem_name_set cedh_staples_set input.name
    then cedh_staple_count := !cedh_staple_count + qty;
    let entry_opt, hit = resolve_entry ?catalog input in
    if hit then catalog_hits := !catalog_hits + qty;
    match entry_opt with
    | Some entry ->
      let traits = Catalog.Traits.of_entry entry in
      if traits.is_land
      then (
        lands := !lands + qty;
        if traits.enters_tapped then tapped_lands := !tapped_lands + qty)
      else (
        nonland_count := !nonland_count + qty;
        nonland_cmc_sum := !nonland_cmc_sum + (entry.cmc * qty);
        if traits.is_ramp || traits.is_mana_rock || traits.is_mana_dork
        then ramp_count := !ramp_count + qty;
        if traits.is_card_draw then card_draw_count := !card_draw_count + qty;
        if traits.is_tutor
        then (
          let only_land_tutor =
            List.for_all traits.tutor_targets ~f:(fun tgt ->
              Catalog.Tutor_target.equal tgt Land)
          in
          if not only_land_tutor
          then (
            tutor_count := !tutor_count + qty;
            if entry.cmc <= 2 then cheap_tutor_count := !cheap_tutor_count + qty));
        if traits.is_interaction then interaction_count := !interaction_count + qty)
    | None ->
      if Card_metadata.is_basic_land_name input.name then lands := !lands + qty);
  let game_changers = dedup_names (Queue.to_list game_changers_found) in
  let permanent_fast_mana_game_changers =
    dedup_names (Queue.to_list permanent_fast_mana_gcs_found)
  in
  let mass_land_denial = dedup_names (Queue.to_list mld_found) in
  let extra_turns = Queue.to_list extra_turns_found in
  let two_card_combos = detect_combos expanded_names in
  let panoptic_extra_turn_loop = !has_panoptic_mirror && not (List.is_empty extra_turns) in
  let extra_turn_chaining =
    List.length extra_turns >= 3
    || List.exists extra_turns ~f:(fun h -> h.repeatable_or_loop)
    || panoptic_extra_turn_loop
  in
  (* 3. Compute deterministic minimum bracket floor & triggers *)
  let floor = ref Tier.Bracket_1 in
  let triggers = Queue.create () in
  let add_trigger kind trig_floor cards reason =
    floor := Tier.max !floor trig_floor;
    Queue.enqueue triggers { Floor_trigger.kind; floor = trig_floor; cards; reason }
  in
  let gc_count = List.length game_changers in
  if gc_count >= 7
  then
    add_trigger
      (Game_changers { count = gc_count })
      Bracket_5
      game_changers
      (sprintf "%d Game Changers (Bracket 4 allows at most 6)" gc_count)
  else if gc_count >= 4
  then
    add_trigger
      (Game_changers { count = gc_count })
      Bracket_4
      game_changers
      (sprintf "%d Game Changers (Bracket 3 allows at most 3)" gc_count)
  else if gc_count >= 1
  then
    add_trigger
      (Game_changers { count = gc_count })
      Bracket_3
      game_changers
      (sprintf "%d Game Changer(s) (Brackets 1-2 allow 0)" gc_count);
  let pfm_count = List.length permanent_fast_mana_game_changers in
  if pfm_count >= 4
  then
    add_trigger
      (Permanent_fast_mana { count = pfm_count })
      Bracket_5
      permanent_fast_mana_game_changers
      (sprintf
         "%d Permanent Fast Mana Game Changers (Bracket 4 allows at most 3)"
         pfm_count)
  else if pfm_count >= 1
  then
    add_trigger
      (Permanent_fast_mana { count = pfm_count })
      Bracket_4
      permanent_fast_mana_game_changers
      (sprintf
         "%d Permanent Fast Mana Game Changer(s) (Brackets 1-3 allow 0)"
         pfm_count);
  let mld_count = List.length mass_land_denial in
  if mld_count >= 1
  then
    add_trigger
      (Mass_land_denial { count = mld_count })
      Bracket_5
      mass_land_denial
      (sprintf
         "Mass Land Denial present (%s) — disallowed in Brackets 1-4"
         (String.concat mass_land_denial ~sep:", "));
  let et_count = List.length extra_turns in
  if extra_turn_chaining
  then (
    let et_cards =
      let base = List.map extra_turns ~f:(fun h -> h.card_name) in
      if panoptic_extra_turn_loop then dedup_names ("Panoptic Mirror" :: base) else base
    in
    let reason =
      if panoptic_extra_turn_loop
      then
        sprintf
          "Panoptic Mirror + extra-turn spell(s) (%s) — repeatable extra-turn loop \
           disallowed in Brackets 1-3"
          (List.map extra_turns ~f:(fun h -> h.card_name) |> String.concat ~sep:", ")
      else
        sprintf
          "Extra-turn chaining / repeatable engine (%d card(s)) — disallowed in Brackets \
           1-3"
          et_count
    in
    add_trigger (Extra_turns { count = et_count; chaining = true }) Bracket_4 et_cards reason)
  else if et_count >= 1
  then
    add_trigger
      (Extra_turns { count = et_count; chaining = false })
      Bracket_2
      (List.map extra_turns ~f:(fun h -> h.card_name))
      (sprintf "Extra-turn spell(s) present (%d) — avoided in Bracket 1" et_count);
  let early_combos =
    List.filter two_card_combos ~f:(fun c -> Combo_speed.equal c.speed Early)
  in
  let late_combos =
    List.filter two_card_combos ~f:(fun c -> Combo_speed.equal c.speed Late)
  in
  if not (List.is_empty early_combos)
  then
    add_trigger
      (Two_card_combo { speed = Early })
      Bracket_4
      (List.concat_map early_combos ~f:(fun c -> [ c.card_a; c.card_b ]) |> dedup_names)
      (sprintf
         "Early 2-card infinite combo(s): %s (disallowed in Brackets 1-3)"
         (List.map early_combos ~f:(fun c -> sprintf "%s + %s" c.card_a c.card_b)
          |> String.concat ~sep:"; "))
  else if not (List.is_empty late_combos)
  then
    add_trigger
      (Two_card_combo { speed = Late })
      Bracket_4
      (List.concat_map late_combos ~f:(fun c -> [ c.card_a; c.card_b ]) |> dedup_names)
      (sprintf
         "Late-game 2-card infinite combo(s): %s (disallowed in Brackets 1-3)"
         (List.map late_combos ~f:(fun c -> sprintf "%s + %s" c.card_a c.card_b)
          |> String.concat ~sep:"; "));
  let avg_nonland_cmc =
    if !nonland_count = 0
    then 0.0
    else Float.of_int !nonland_cmc_sum /. Float.of_int !nonland_count
  in
  let tapped_land_ratio =
    if !lands = 0 then 0.0 else Float.of_int !tapped_lands /. Float.of_int !lands
  in
  let catalog_coverage =
    if total_cards = 0
    then 0.0
    else Float.of_int !catalog_hits /. Float.of_int total_cards
  in
  let cedh_commander = List.exists commanders ~f:(mem_name_set cedh_commanders_set) in
  let metrics : Metrics.t =
    { total_cards
    ; lands = !lands
    ; tapped_lands = !tapped_lands
    ; tapped_land_ratio
    ; avg_nonland_cmc
    ; ramp_count = !ramp_count
    ; fast_mana_count = !fast_mana_count
    ; has_sol_ring = !has_sol_ring
    ; card_draw_count = !card_draw_count
    ; tutor_count = !tutor_count
    ; cheap_tutor_count = !cheap_tutor_count
    ; interaction_count = !interaction_count
    ; free_interaction_count = !free_interaction_count
    ; cedh_staple_count = !cedh_staple_count
    ; cedh_commander
    ; catalog_hits = !catalog_hits
    ; catalog_coverage
    }
  in
  (* 4. Heuristic power score (transparent breakdown) *)
  let signals = Queue.create () in
  let add_signal label points detail =
    if Float.( <> ) points 0.0
    then Queue.enqueue signals { Heuristic_signal.label; points; detail }
  in
  (* Curve efficiency *)
  if !nonland_count > 0
  then (
    let pts, desc =
      if Float.( <= ) avg_nonland_cmc 2.15
      then 15.0, sprintf "Avg nonland CMC %.2f (very low curve)" avg_nonland_cmc
      else if Float.( <= ) avg_nonland_cmc 2.65
      then 11.0, sprintf "Avg nonland CMC %.2f (low high-power curve)" avg_nonland_cmc
      else if Float.( <= ) avg_nonland_cmc 3.15
      then 8.0, sprintf "Avg nonland CMC %.2f (focused clash curve)" avg_nonland_cmc
      else if Float.( <= ) avg_nonland_cmc 3.65
      then 4.0, sprintf "Avg nonland CMC %.2f (battlecruiser / precon curve)" avg_nonland_cmc
      else 1.0, sprintf "Avg nonland CMC %.2f (heavy casual curve)" avg_nonland_cmc
    in
    add_signal "Mana Curve" pts desc);
  (* Explosive fast mana *)
  if metrics.fast_mana_count > 0 || metrics.has_sol_ring
  then (
    let fast_pts =
      Float.min 24.0 (Float.of_int metrics.fast_mana_count *. 4.0)
      +. if metrics.has_sol_ring then 1.0 else 0.0
    in
    add_signal
      "Fast Mana"
      fast_pts
      (sprintf
         "%d fast-mana piece(s)%s"
         metrics.fast_mana_count
         (if metrics.has_sol_ring then " + Sol Ring" else "")));
  (* Ramp & mana base speed *)
  if metrics.ramp_count >= 10
  then add_signal "Ramp Density" 5.0 (sprintf "%d ramp / rock / dork cards" metrics.ramp_count)
  else if metrics.ramp_count >= 6
  then add_signal "Ramp Density" 3.0 (sprintf "%d ramp / rock / dork cards" metrics.ramp_count)
  else if Float.( >= ) metrics.catalog_coverage 0.5 && metrics.ramp_count <= 3
  then add_signal "Ramp Density" (-2.0) (sprintf "Only %d ramp pieces" metrics.ramp_count);
  if metrics.lands >= 25
  then
    if Float.( <= ) metrics.tapped_land_ratio 0.10
    then
      add_signal
        "Mana Base Speed"
        6.0
        (sprintf
           "Only %d/%d lands enter tapped (%.0f%%)"
           metrics.tapped_lands
           metrics.lands
           (metrics.tapped_land_ratio *. 100.0))
    else if Float.( <= ) metrics.tapped_land_ratio 0.22
    then
      add_signal
        "Mana Base Speed"
        3.0
        (sprintf
           "%d/%d lands enter tapped (%.0f%%)"
           metrics.tapped_lands
           metrics.lands
           (metrics.tapped_land_ratio *. 100.0))
    else if Float.( >= ) metrics.tapped_land_ratio 0.35
    then
      add_signal
        "Mana Base Speed"
        (-4.0)
        (sprintf
           "%d/%d lands enter tapped (%.0f%%)"
           metrics.tapped_lands
           metrics.lands
           (metrics.tapped_land_ratio *. 100.0));
  (* Card draw & interaction *)
  if metrics.card_draw_count >= 10
  then add_signal "Card Draw" 5.0 (sprintf "%d card-advantage pieces" metrics.card_draw_count)
  else if metrics.card_draw_count >= 6
  then add_signal "Card Draw" 3.0 (sprintf "%d card-advantage pieces" metrics.card_draw_count)
  else if Float.( >= ) metrics.catalog_coverage 0.5 && metrics.card_draw_count <= 3
  then add_signal "Card Draw" (-2.0) (sprintf "Only %d draw pieces" metrics.card_draw_count);
  if metrics.interaction_count >= 10
  then add_signal "Interaction" 5.0 (sprintf "%d interaction spells" metrics.interaction_count)
  else if metrics.interaction_count >= 6
  then add_signal "Interaction" 3.0 (sprintf "%d interaction spells" metrics.interaction_count)
  else if Float.( >= ) metrics.catalog_coverage 0.5 && metrics.interaction_count <= 3
  then
    add_signal "Interaction" (-2.0) (sprintf "Only %d interaction spells" metrics.interaction_count);
  (* Nonland tutors *)
  if metrics.tutor_count > 0
  then (
    let other_tutors = Int.max 0 (metrics.tutor_count - metrics.cheap_tutor_count) in
    let tutor_pts =
      Float.min 16.0 (Float.of_int metrics.cheap_tutor_count *. 4.0)
      +. Float.min 6.0 (Float.of_int other_tutors *. 1.5)
    in
    add_signal
      "Nonland Tutors"
      tutor_pts
      (sprintf
         "%d nonland tutor(s) (%d at <=2 CMC)"
         metrics.tutor_count
         metrics.cheap_tutor_count));
  (* Free interaction *)
  if metrics.free_interaction_count > 0
  then (
    let free_pts = Float.min 16.0 (Float.of_int metrics.free_interaction_count *. 4.0) in
    add_signal
      "Free Interaction"
      free_pts
      (sprintf "%d free/pitch interaction spell(s)" metrics.free_interaction_count));
  (* Game Changers & hard-rule power pressure *)
  if gc_count > 0
  then (
    let gc_pts = Float.min 18.0 (Float.of_int gc_count *. 3.0) in
    add_signal "Game Changers" gc_pts (sprintf "%d official Game Changer(s)" gc_count));
  if not (List.is_empty early_combos)
  then
    add_signal
      "Early 2-Card Combos"
      6.0
      (sprintf "%d compact 2-card infinite combo(s)" (List.length early_combos))
  else if not (List.is_empty late_combos)
  then
    add_signal
      "Late 2-Card Combos"
      2.5
      (sprintf "%d late-game 2-card infinite combo(s)" (List.length late_combos));
  if mld_count > 0 || extra_turn_chaining
  then add_signal "Resource/Turn Lock" 4.0 "MLD or repeatable/chained extra turns";
  (* cEDH meta signature *)
  if metrics.cedh_commander
  then add_signal "cEDH Commander" 6.0 "Known competitive Commander metagame general";
  if metrics.cedh_staple_count >= 12
  then
    add_signal
      "cEDH Staple Density"
      8.0
      (sprintf "%d high-density cEDH meta staples" metrics.cedh_staple_count)
  else if metrics.cedh_staple_count >= 7
  then
    add_signal
      "cEDH Staple Density"
      4.0
      (sprintf "%d cEDH meta staples" metrics.cedh_staple_count);
  (* Optional Goldfish velocity signals *)
  Option.iter velocity ~f:(fun (v : Velocity_metrics.t) ->
    if v.num_games > 0
    then (
      Option.iter v.turn_3_mana_mean ~f:(fun t3 ->
        if Float.( >= ) t3 5.2
        then add_signal "Goldfish T3 Mana" 8.0 (sprintf "Mean %.2f mana on Turn 3 (explosive)" t3)
        else if Float.( >= ) t3 4.2
        then add_signal "Goldfish T3 Mana" 4.0 (sprintf "Mean %.2f mana on Turn 3 (fast)" t3)
        else if Float.( <= ) t3 2.8
        then add_signal "Goldfish T3 Mana" (-3.0) (sprintf "Mean %.2f mana on Turn 3 (slow)" t3));
      Option.iter v.turn_5_mana_mean ~f:(fun t5 ->
        if Float.( >= ) t5 8.5
        then add_signal "Goldfish T5 Mana" 6.0 (sprintf "Mean %.2f mana on Turn 5 (very fast)" t5)
        else if Float.( >= ) t5 6.8
        then add_signal "Goldfish T5 Mana" 3.0 (sprintf "Mean %.2f mana on Turn 5 (strong ramp)" t5)
        else if Float.( <= ) t5 4.5
        then add_signal "Goldfish T5 Mana" (-3.0) (sprintf "Mean %.2f mana on Turn 5 (slow)" t5));
      Option.iter v.fastest_combo_turn_median ~f:(fun med ->
        if Float.( <= ) med 4.5
        then
          add_signal
            "Goldfish Combo Clock"
            10.0
            (sprintf "Detected 2-card combo assembled by median Turn %.1f" med)
        else if Float.( <= ) med 6.5
        then
          add_signal
            "Goldfish Combo Clock"
            4.0
            (sprintf "Detected 2-card combo assembled by median Turn %.1f" med))));
  let raw_score =
    Queue.to_list signals |> List.sum (module Float) ~f:(fun s -> s.points)
  in
  let power_score = Float.clamp_exn raw_score ~min:0.0 ~max:100.0 in
  let cedh_structural_gate =
    !nonland_count > 0
    && Float.( >= ) metrics.catalog_coverage 0.50
    && Float.( <= ) metrics.avg_nonland_cmc 2.45
    && metrics.fast_mana_count >= 4
    && metrics.cedh_staple_count >= 12
    && (metrics.free_interaction_count >= 2
        || metrics.cheap_tutor_count >= 3
        || not (List.is_empty early_combos))
  in
  let heuristic_tier =
    if Float.( >= ) power_score 78.0 && cedh_structural_gate
    then Tier.Bracket_5
    else if Float.( >= ) power_score 60.0
    then Tier.Bracket_4
    else if Float.( >= ) power_score 28.0
    then Tier.Bracket_3
    else if Float.( >= ) power_score 12.0
    then Tier.Bracket_2
    else Tier.Bracket_1
  in
  let minimum_bracket = !floor in
  let estimated_bracket = Tier.max minimum_bracket heuristic_tier in
  (* 5. Actionable downgrade suggestions & diagnostic notes *)
  let suggestions = Queue.create () in
  if gc_count > 6
  then
    Queue.enqueue
      suggestions
      (sprintf
         "Cut %d of your %d Game Changers (%s) to drop the Game Changer floor to Bracket 4 \
          (High-Power)."
         (gc_count - 6)
         gc_count
         (String.concat game_changers ~sep:", "))
  else if gc_count > 3
  then
    Queue.enqueue
      suggestions
      (sprintf
         "Cut %d of your %d Game Changers (%s) to drop the Game Changer floor to Bracket 3 \
          (Clash)."
         (gc_count - 3)
         gc_count
         (String.concat game_changers ~sep:", "))
  else if gc_count >= 1
  then
    Queue.enqueue
      suggestions
      (sprintf
         "Cut %d Game Changer(s) (%s) to qualify for Bracket 2 (Battlecruiser)."
         gc_count
         (String.concat game_changers ~sep:", "));
  if pfm_count > 3
  then
    Queue.enqueue
      suggestions
      (sprintf
         "Cut %d of your %d Permanent Fast Mana Game Changers (%s) to qualify for Bracket 4 \
          (High-Power) (<=3 max), or cut all %d for Bracket 3 (Clash)."
         (pfm_count - 3)
         pfm_count
         (String.concat permanent_fast_mana_game_changers ~sep:", ")
         pfm_count)
  else if pfm_count >= 1
  then
    Queue.enqueue
      suggestions
      (sprintf
         "Cut %d Permanent Fast Mana Game Changer(s) (%s) to qualify for Bracket 3 (Clash) \
          or lower (0 permitted)."
         pfm_count
         (String.concat permanent_fast_mana_game_changers ~sep:", "));
  if mld_count > 0
  then
    Queue.enqueue
      suggestions
      (sprintf
         "Remove Mass Land Denial (%s) to qualify for Bracket 4 (High-Power) or lower."
         (String.concat mass_land_denial ~sep:", "));
  if extra_turn_chaining
  then
    Queue.enqueue
      suggestions
      "Remove repeatable/loopable extra-turn pieces or trim to <=2 isolated extra-turn \
       spells for Bracket 3 (Clash) or lower.";
  if not (List.is_empty early_combos)
  then
    Queue.enqueue
      suggestions
      (sprintf
         "Break early 2-card infinite combo(s) (%s) to qualify for Bracket 3 (Clash) or \
          lower."
         (List.map early_combos ~f:(fun c -> sprintf "%s + %s" c.card_a c.card_b)
          |> String.concat ~sep:"; "))
  else if not (List.is_empty late_combos)
  then
    Queue.enqueue
      suggestions
      (sprintf
         "Break late-game 2-card infinite combo(s) (%s) to qualify for Bracket 3 (Clash) or \
          lower."
         (List.map late_combos ~f:(fun c -> sprintf "%s + %s" c.card_a c.card_b)
          |> String.concat ~sep:"; "));
  let notes = Queue.create () in
  if total_cards > 0 && total_cards <> 100
  then
    Queue.enqueue
      notes
      (sprintf "Deck has %d cards (standard Commander decks have 100)." total_cards);
  if total_cards > 0 && Float.( < ) metrics.catalog_coverage 0.70
  then
    Queue.enqueue
      notes
      (sprintf
         "Catalog coverage is %.0f%% (%d/%d cards); pass catalogs/edh_staples.sexp or \
          Scryfall metadata for sharper curve/role heuristics."
         (metrics.catalog_coverage *. 100.0)
         metrics.catalog_hits
         total_cards);
  if Tier.equal estimated_bracket Bracket_1 || Tier.equal estimated_bracket Bracket_2
  then
    Queue.enqueue
      notes
      "WotC's Bracket 1 vs. Bracket 2 distinction is heavily intent-driven (theme/vibe vs. \
       precon baseline); treat this estimate as a pre-game conversation starting point.";
  { Report.deck_name
  ; commanders
  ; rules_version
  ; minimum_bracket
  ; estimated_bracket
  ; power_score
  ; game_changers
  ; permanent_fast_mana_game_changers
  ; mass_land_denial
  ; extra_turns
  ; extra_turn_chaining
  ; two_card_combos
  ; floor_triggers = Queue.to_list triggers
  ; signals = Queue.to_list signals
  ; metrics
  ; velocity
  ; downgrade_suggestions = Queue.to_list suggestions
  ; notes = Queue.to_list notes
  }
;;

let evaluate_decklist ?catalog ?velocity (dl : Decklist.t) : Report.t =
  let to_input ~is_commander (entry : Decklist.Entry.t) =
    Card_input.make
      ~name:entry.name
      ~is_commander
      ~quantity:entry.quantity
      ?metadata:entry.metadata
      ()
  in
  let cards =
    List.map dl.commanders ~f:(to_input ~is_commander:true)
    @ List.map dl.mainboard ~f:(to_input ~is_commander:false)
  in
  evaluate_cards ~deck_name:dl.name ?catalog ?velocity cards
;;

let evaluate_names
      ?(deck_name = "Unnamed Deck")
      ?(commanders = [])
      ?catalog
      ?velocity
      names
  : Report.t
  =
  let cmdr_set = build_name_set commanders in
  let present_names = build_name_set names in
  let missing_commanders =
    List.filter commanders ~f:(fun c -> not (mem_name_set present_names c))
    |> List.map ~f:(fun name -> Card_input.make ~name ~is_commander:true ())
  in
  let cards =
    missing_commanders
    @ List.map names ~f:(fun name ->
      Card_input.make ~name ~is_commander:(mem_name_set cmdr_set name) ())
  in
  evaluate_cards ~deck_name ?catalog ?velocity cards
;;

let format_rules_reference () =
  let buf = Buffer.create 2048 in
  let p fmt = bprintf buf fmt in
  p "Commander Brackets Reference (%s)\n" rules_version;
  p "==============================================================================\n\n";
  List.iter Tier.all ~f:(fun tier ->
    let gc_cap =
      match Tier.max_game_changers tier with
      | Some n -> sprintf "%d max" n
      | None -> "Unlimited"
    in
    let pfm_cap =
      match Tier.max_permanent_fast_mana_game_changers tier with
      | Some n -> sprintf "%d max" n
      | None -> "Unlimited"
    in
    p
      "%s — Game Changers: %s | Perm. Fast Mana GC: %s | Expected Pace: %s\n  %s\n\n"
      (Tier.label tier)
      gc_cap
      pfm_cap
      (Tier.expected_turns tier)
      (Tier.description tier));
  p
    "Official Game Changers List (%d cards across %d categories):\n\n"
    (List.length game_changers)
    (List.length game_changers_by_category);
  List.iter game_changers_by_category ~f:(fun (cat, cards) ->
    p "  %s (%d):\n" (Game_changer_category.to_string cat) (List.length cards);
    List.iteri cards ~f:(fun idx name -> p "    %2d. %s\n" (idx + 1) name);
    p "\n");
  Buffer.contents buf
;;

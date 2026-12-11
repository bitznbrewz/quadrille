(** Built-in catalog of Commander (EDH) staples, sexp catalog loader,
    and inline card-spec parser. *)

open! Core

let cost = Mana.Cost.of_string_exn

let basic_land name subtype color =
  Card.make ~name ~supertypes:[ Basic ] ~card_types:[ Land ]
    ~subtypes:[ subtype ]
    ~abilities:[ Mana_producer { produces = Fixed color; amount = 1 } ]
    ()

let dual_land ?(tapped = false) name subtypes c1 c2 =
  let abilities =
    Card.Ability.Mana_producer { produces = Choice [ c1; c2 ]; amount = 1 }
    :: (if tapped then [ Enters_tapped ] else [])
  in
  Card.make ~name ~card_types:[ Land ] ~subtypes ~abilities ()

let triome name subtypes c1 c2 c3 =
  Card.make ~name ~card_types:[ Land ] ~subtypes
    ~abilities:
      [ Mana_producer { produces = Choice [ c1; c2; c3 ]; amount = 1 }; Enters_tapped ]
    ()

let any_land ?(tapped = false) name =
  let abilities =
    Card.Ability.Mana_producer { produces = Any_color; amount = 1 }
    :: (if tapped then [ Enters_tapped ] else [])
  in
  Card.make ~name ~card_types:[ Land ] ~abilities ()

let colorless_land ?(tapped = false) ?(amount = 1) name =
  let abilities =
    Card.Ability.Mana_producer { produces = Colorless; amount }
    :: (if tapped then [ Enters_tapped ] else [])
  in
  Card.make ~name ~card_types:[ Land ] ~abilities ()

let fetch_land name =
  Card.make ~name ~card_types:[ Land ]
    ~abilities:[ Mana_producer { produces = Any_color; amount = 1 } ]
    ()

let rock ?(tapped = false) name mana produces amount =
  let abilities =
    Card.Ability.Mana_producer { produces; amount }
    :: (if tapped then [ Enters_tapped ] else [])
  in
  Card.make ~name ~mana_cost:(cost mana) ~card_types:[ Artifact ] ~abilities ()

let dork name mana subtypes produces ?(amount = 1) ?(power = 1) ?(toughness = 1) () =
  Card.make ~name ~mana_cost:(cost mana) ~card_types:[ Creature ] ~subtypes
    ~abilities:[ Mana_producer { produces; amount } ]
    ~power ~toughness ()

let builtin_cards : Card.t list =
  let open Mana.Color in
  let open Mana.Production in
  let open Card.Card_type in
  let open Card.Supertype in
  let open Card.Ability in
  let open Card.Tutor_target in
  let open Card.Interaction_kind in
  [
    (* === Basic Lands === *)
    basic_land "Plains" "Plains" White;
    basic_land "Island" "Island" Blue;
    basic_land "Swamp" "Swamp" Black;
    basic_land "Mountain" "Mountain" Red;
    basic_land "Forest" "Forest" Green;
    basic_land "Snow-Covered Plains" "Plains" White;
    basic_land "Snow-Covered Island" "Island" Blue;
    basic_land "Snow-Covered Swamp" "Swamp" Black;
    basic_land "Snow-Covered Mountain" "Mountain" Red;
    basic_land "Snow-Covered Forest" "Forest" Green;
    Card.make ~name:"Wastes" ~supertypes:[ Basic ] ~card_types:[ Land ]
      ~abilities:[ Mana_producer { produces = Colorless; amount = 1 } ]
      ();
    (* === Rainbow / Utility Lands === *)
    any_land "Command Tower";
    any_land "Exotic Orchard";
    any_land "City of Brass";
    any_land "Mana Confluence";
    any_land "Reflecting Pool";
    any_land ~tapped:true "Path of Ancestry";
    any_land ~tapped:true "Evolving Wilds";
    any_land ~tapped:true "Terramorphic Expanse";
    any_land ~tapped:true "Fabled Passage";
    colorless_land "Reliquary Tower";
    colorless_land ~amount:2 "Ancient Tomb";
    colorless_land ~amount:2 ~tapped:true "Temple of the False God";
    colorless_land "Rogue's Passage";
    colorless_land "War Room";
    (* === Shock Lands & Duals === *)
    dual_land "Hallowed Fountain" [ "Plains"; "Island" ] White Blue;
    dual_land "Watery Grave" [ "Island"; "Swamp" ] Blue Black;
    dual_land "Blood Crypt" [ "Swamp"; "Mountain" ] Black Red;
    dual_land "Stomping Ground" [ "Mountain"; "Forest" ] Red Green;
    dual_land "Temple Garden" [ "Forest"; "Plains" ] Green White;
    dual_land "Godless Shrine" [ "Plains"; "Swamp" ] White Black;
    dual_land "Overgrown Tomb" [ "Swamp"; "Forest" ] Black Green;
    dual_land "Breeding Pool" [ "Forest"; "Island" ] Green Blue;
    dual_land "Steam Vents" [ "Island"; "Mountain" ] Blue Red;
    dual_land "Sacred Foundry" [ "Mountain"; "Plains" ] Red White;
    (* === Bond / Pain / Check / Fast Duals === *)
    dual_land "Rejuvenating Springs" [] Green Blue;
    dual_land "Hinterland Harbor" [] Green Blue;
    dual_land "Yavimaya Coast" [] Green Blue;
    dual_land "Dreamroot Cascade" [] Green Blue;
    dual_land "Vineglimmer Snarl" [] Green Blue;
    dual_land "Barkchannel Pathway" [] Green Blue;
    dual_land ~tapped:true "Simic Growth Chamber" [] Green Blue;
    dual_land ~tapped:true "Temple of Mystery" [] Green Blue;
    dual_land "Luxury Suite" [] Black Red;
    dual_land "Dragonskull Summit" [] Black Red;
    dual_land "Sulfurous Springs" [] Black Red;
    dual_land "Haunted Ridge" [] Black Red;
    dual_land "Blightstep Pathway" [] Black Red;
    dual_land ~tapped:true "Rakdos Carnarium" [] Black Red;
    dual_land ~tapped:true "Temple of Malice" [] Black Red;
    dual_land "Sea of Clouds" [] White Blue;
    dual_land "Glacial Fortress" [] White Blue;
    dual_land "Adarkar Wastes" [] White Blue;
    dual_land "Deserted Beach" [] White Blue;
    dual_land "Hengegate Pathway" [] White Blue;
    dual_land ~tapped:true "Azorius Chancery" [] White Blue;
    dual_land "Spire Garden" [] Red Green;
    dual_land "Rootbound Crag" [] Red Green;
    dual_land "Karplusan Forest" [] Red Green;
    dual_land "Rockfall Vale" [] Red Green;
    dual_land "Cragcrown Pathway" [] Red Green;
    dual_land "Undergrowth Stadium" [] Black Green;
    dual_land "Woodland Cemetery" [] Black Green;
    dual_land "Llanowar Wastes" [] Black Green;
    dual_land "Deathcap Glade" [] Black Green;
    dual_land "Training Center" [] Blue Red;
    dual_land "Sulfur Falls" [] Blue Red;
    dual_land "Shivan Reef" [] Blue Red;
    dual_land "Stormcarved Coast" [] Blue Red;
    dual_land "Morphic Pool" [] Blue Black;
    dual_land "Drowned Catacomb" [] Blue Black;
    dual_land "Underground River" [] Blue Black;
    dual_land "Shipwreck Marsh" [] Blue Black;
    dual_land "Spectator Seating" [] Red White;
    dual_land "Clifftop Retreat" [] Red White;
    dual_land "Battlefield Forge" [] Red White;
    dual_land "Bountiful Promenade" [] Green White;
    dual_land "Sunpetal Grove" [] Green White;
    dual_land "Brushland" [] Green White;
    dual_land "Vault of Champions" [] White Black;
    dual_land "Isolated Chapel" [] White Black;
    dual_land "Caves of Koilos" [] White Black;
    (* === Triomes === *)
    triome "Spara's Headquarters" [ "Forest"; "Plains"; "Island" ] Green White Blue;
    triome "Raffine's Tower" [ "Plains"; "Island"; "Swamp" ] White Blue Black;
    triome "Xander's Lounge" [ "Island"; "Swamp"; "Mountain" ] Blue Black Red;
    triome "Ziatora's Proving Ground" [ "Swamp"; "Mountain"; "Forest" ] Black Red Green;
    triome "Jetmir's Garden" [ "Mountain"; "Forest"; "Plains" ] Red Green White;
    triome "Zagoth Triome" [ "Swamp"; "Forest"; "Island" ] Black Green Blue;
    triome "Ketria Triome" [ "Forest"; "Island"; "Mountain" ] Green Blue Red;
    (* === Fetch Lands === *)
    fetch_land "Misty Rainforest";
    fetch_land "Scalding Tarn";
    fetch_land "Verdant Catacombs";
    fetch_land "Polluted Delta";
    fetch_land "Flooded Strand";
    fetch_land "Bloodstained Mire";
    fetch_land "Wooded Foothills";
    fetch_land "Windswept Heath";
    fetch_land "Marsh Flats";
    fetch_land "Arid Mesa";
    (* === Mana Rocks === *)
    rock "Sol Ring" "{1}" Colorless 2;
    rock "Mana Vault" "{1}" Colorless 3;
    rock "Chrome Mox" "{0}" Any_color 1;
    rock "Mox Diamond" "{0}" Any_color 1;
    rock "Arcane Signet" "{2}" Any_color 1;
    rock "Fellwar Stone" "{2}" Any_color 1;
    rock "Mind Stone" "{2}" Colorless 1;
    rock "Thought Vessel" "{2}" Colorless 1;
    rock "Liquimetal Torque" "{2}" Colorless 1;
    rock "Everflowing Chalice" "{2}" Colorless 1;
    rock "Commander's Sphere" "{3}" Any_color 1;
    rock "Chromatic Lantern" "{3}" Any_color 1;
    rock "Coalition Relic" "{3}" Any_color 1;
    rock "Relic of Legends" "{3}" Any_color 1;
    rock "Worn Powerstone" ~tapped:true "{3}" Colorless 2;
    rock "Thran Dynamo" "{4}" Colorless 3;
    rock "Gilded Lotus" "{5}" Any_color 3;
    rock "Simic Signet" "{2}" (Choice [ Green; Blue ]) 1;
    rock "Talisman of Curiosity" "{2}" (Choice [ Green; Blue ]) 1;
    rock "Rakdos Signet" "{2}" (Choice [ Black; Red ]) 1;
    rock "Talisman of Indulgence" "{2}" (Choice [ Black; Red ]) 1;
    rock "Azorius Signet" "{2}" (Choice [ White; Blue ]) 1;
    rock "Talisman of Progress" "{2}" (Choice [ White; Blue ]) 1;
    rock "Dimir Signet" "{2}" (Choice [ Blue; Black ]) 1;
    rock "Talisman of Dominance" "{2}" (Choice [ Blue; Black ]) 1;
    rock "Izzet Signet" "{2}" (Choice [ Blue; Red ]) 1;
    rock "Talisman of Creativity" "{2}" (Choice [ Blue; Red ]) 1;
    rock "Gruul Signet" "{2}" (Choice [ Red; Green ]) 1;
    rock "Talisman of Impulse" "{2}" (Choice [ Red; Green ]) 1;
    rock "Golgari Signet" "{2}" (Choice [ Black; Green ]) 1;
    rock "Talisman of Resilience" "{2}" (Choice [ Black; Green ]) 1;
    rock "Orzhov Signet" "{2}" (Choice [ White; Black ]) 1;
    rock "Talisman of Hierarchy" "{2}" (Choice [ White; Black ]) 1;
    rock "Selesnya Signet" "{2}" (Choice [ Green; White ]) 1;
    rock "Talisman of Unity" "{2}" (Choice [ Green; White ]) 1;
    rock "Boros Signet" "{2}" (Choice [ Red; White ]) 1;
    rock "Talisman of Conviction" "{2}" (Choice [ Red; White ]) 1;
    (* === Mana Dorks === *)
    dork "Llanowar Elves" "{G}" [ "Elf"; "Druid" ] (Fixed Green) ();
    dork "Elvish Mystic" "{G}" [ "Elf"; "Druid" ] (Fixed Green) ();
    dork "Fyndhorn Elves" "{G}" [ "Elf"; "Druid" ] (Fixed Green) ();
    dork "Birds of Paradise" "{G}" [ "Bird" ] Any_color ~power:0 ~toughness:1 ();
    dork "Delighted Halfling" "{G}" [ "Halfling"; "Citizen" ] Any_color ~power:1 ~toughness:2 ();
    dork "Noble Hierarch" "{G}" [ "Human"; "Druid" ] (Choice [ Green; White; Blue ]) ~power:0 ~toughness:1 ();
    dork "Ignoble Hierarch" "{G}" [ "Goblin"; "Shaman" ] (Choice [ Black; Red; Green ]) ~power:0 ~toughness:1 ();
    dork "Bloom Tender" "{1}{G}" [ "Elf"; "Druid" ] Any_color ~amount:2 ();
    dork "Paradise Druid" "{1}{G}" [ "Elf"; "Druid" ] Any_color ~power:2 ~toughness:1 ();
    dork "Sylvan Caryatid" "{1}{G}" [ "Plant" ] Any_color ~power:0 ~toughness:3 ();
    dork "Selvala, Heart of the Wilds" "{1}{G}{G}" [ "Elf"; "Scout" ] Any_color ~amount:2 ~power:2 ~toughness:3 ();
    dork "Ornithopter of Paradise" "{2}" [ "Thopter" ] Any_color ~power:0 ~toughness:2 ();
    (* === Land Ramp & Extra Land Drops === *)
    Card.make ~name:"Rampant Growth" ~mana_cost:(cost "{1}{G}") ~card_types:[ Sorcery ]
      ~abilities:[ Ramp { lands_fetched = 1; tapped = true; basic_only = true; to_hand = 0 } ]
      ();
    Card.make ~name:"Nature's Lore" ~mana_cost:(cost "{1}{G}") ~card_types:[ Sorcery ]
      ~abilities:[ Ramp { lands_fetched = 1; tapped = false; basic_only = false; to_hand = 0 } ]
      ();
    Card.make ~name:"Three Visits" ~mana_cost:(cost "{1}{G}") ~card_types:[ Sorcery ]
      ~abilities:[ Ramp { lands_fetched = 1; tapped = false; basic_only = false; to_hand = 0 } ]
      ();
    Card.make ~name:"Farseek" ~mana_cost:(cost "{1}{G}") ~card_types:[ Sorcery ]
      ~abilities:[ Ramp { lands_fetched = 1; tapped = true; basic_only = false; to_hand = 0 } ]
      ();
    Card.make ~name:"Sakura-Tribe Elder" ~mana_cost:(cost "{1}{G}")
      ~card_types:[ Creature ] ~subtypes:[ "Snake"; "Shaman" ] ~power:1 ~toughness:1
      ~abilities:[ Ramp { lands_fetched = 1; tapped = true; basic_only = true; to_hand = 0 } ]
      ();
    Card.make ~name:"Growth Spiral" ~mana_cost:(cost "{G}{U}") ~card_types:[ Instant ]
      ~abilities:[ Card_draw 1; Ramp { lands_fetched = 1; tapped = false; basic_only = false; to_hand = 0 } ]
      ();
    Card.make ~name:"Explore" ~mana_cost:(cost "{1}{G}") ~card_types:[ Sorcery ]
      ~abilities:[ Card_draw 1; Ramp { lands_fetched = 1; tapped = false; basic_only = false; to_hand = 0 } ]
      ();
    Card.make ~name:"Cultivate" ~mana_cost:(cost "{2}{G}") ~card_types:[ Sorcery ]
      ~abilities:[ Ramp { lands_fetched = 1; tapped = true; basic_only = true; to_hand = 1 } ]
      ();
    Card.make ~name:"Kodama's Reach" ~mana_cost:(cost "{2}{G}") ~card_types:[ Sorcery ]
      ~abilities:[ Ramp { lands_fetched = 1; tapped = true; basic_only = true; to_hand = 1 } ]
      ();
    Card.make ~name:"Harrow" ~mana_cost:(cost "{2}{G}") ~card_types:[ Instant ]
      ~abilities:[ Ramp { lands_fetched = 2; tapped = false; basic_only = true; to_hand = 0 } ]
      ();
    Card.make ~name:"Skyshroud Claim" ~mana_cost:(cost "{3}{G}") ~card_types:[ Sorcery ]
      ~abilities:[ Ramp { lands_fetched = 2; tapped = false; basic_only = false; to_hand = 0 } ]
      ();
    Card.make ~name:"Explosive Vegetation" ~mana_cost:(cost "{3}{G}") ~card_types:[ Sorcery ]
      ~abilities:[ Ramp { lands_fetched = 2; tapped = true; basic_only = true; to_hand = 0 } ]
      ();
    Card.make ~name:"Migration Path" ~mana_cost:(cost "{3}{G}") ~card_types:[ Sorcery ]
      ~abilities:[ Ramp { lands_fetched = 2; tapped = true; basic_only = true; to_hand = 0 } ]
      ();
    Card.make ~name:"Solemn Simulacrum" ~mana_cost:(cost "{4}")
      ~card_types:[ Artifact; Creature ] ~subtypes:[ "Golem" ] ~power:2 ~toughness:2
      ~abilities:[ Ramp { lands_fetched = 1; tapped = true; basic_only = true; to_hand = 0 } ]
      ();
    Card.make ~name:"Wayfarer's Bauble" ~mana_cost:(cost "{3}") ~card_types:[ Artifact ]
      ~abilities:[ Ramp { lands_fetched = 1; tapped = true; basic_only = true; to_hand = 0 } ]
      ();
    Card.make ~name:"Exploration" ~mana_cost:(cost "{G}") ~card_types:[ Enchantment ]
      ~abilities:[ Extra_land_drop 1 ] ();
    Card.make ~name:"Azusa, Lost but Seeking" ~mana_cost:(cost "{2}{G}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ~subtypes:[ "Human"; "Monk" ]
      ~power:1 ~toughness:2 ~abilities:[ Extra_land_drop 2 ] ();
    Card.make ~name:"Oracle of Mul Daya" ~mana_cost:(cost "{3}{G}")
      ~card_types:[ Creature ] ~subtypes:[ "Elf"; "Shaman" ]
      ~power:2 ~toughness:2 ~abilities:[ Extra_land_drop 1 ] ();
    Card.make ~name:"Dryad of the Ilysian Grove" ~mana_cost:(cost "{2}{G}")
      ~card_types:[ Enchantment; Creature ] ~subtypes:[ "Nymph"; "Dryad" ]
      ~power:2 ~toughness:4 ~abilities:[ Extra_land_drop 1 ] ();
    Card.make ~name:"Coiling Oracle" ~mana_cost:(cost "{G}{U}")
      ~card_types:[ Creature ] ~subtypes:[ "Snake"; "Elf"; "Druid" ]
      ~power:1 ~toughness:1 ~abilities:[ Card_draw 1 ] ();
    Card.make ~name:"Uro, Titan of Nature's Wrath" ~mana_cost:(cost "{1}{G}{U}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ~subtypes:[ "Elder"; "Giant" ]
      ~power:6 ~toughness:6
      ~abilities:[ Card_draw 1; Ramp { lands_fetched = 1; tapped = false; basic_only = false; to_hand = 0 } ]
      ();
    (* === Card Draw === *)
    Card.make ~name:"Ponder" ~mana_cost:(cost "{U}") ~card_types:[ Sorcery ]
      ~abilities:[ Card_draw 1 ] ();
    Card.make ~name:"Preordain" ~mana_cost:(cost "{U}") ~card_types:[ Sorcery ]
      ~abilities:[ Card_draw 1 ] ();
    Card.make ~name:"Brainstorm" ~mana_cost:(cost "{U}") ~card_types:[ Instant ]
      ~abilities:[ Card_draw 1 ] ();
    Card.make ~name:"Opt" ~mana_cost:(cost "{U}") ~card_types:[ Instant ]
      ~abilities:[ Card_draw 1 ] ();
    Card.make ~name:"Consider" ~mana_cost:(cost "{U}") ~card_types:[ Instant ]
      ~abilities:[ Card_draw 1 ] ();
    Card.make ~name:"Night's Whisper" ~mana_cost:(cost "{1}{B}") ~card_types:[ Sorcery ]
      ~abilities:[ Card_draw 2 ] ();
    Card.make ~name:"Sign in Blood" ~mana_cost:(cost "{B}{B}") ~card_types:[ Sorcery ]
      ~abilities:[ Card_draw 2 ] ();
    Card.make ~name:"Faithless Looting" ~mana_cost:(cost "{R}") ~card_types:[ Sorcery ]
      ~abilities:[ Card_draw 1 ] ();
    Card.make ~name:"Deadly Dispute" ~mana_cost:(cost "{1}{B}") ~card_types:[ Instant ]
      ~abilities:[ Card_draw 2 ] ();
    Card.make ~name:"Read the Bones" ~mana_cost:(cost "{2}{B}") ~card_types:[ Sorcery ]
      ~abilities:[ Card_draw 2 ] ();
    Card.make ~name:"Divination" ~mana_cost:(cost "{2}{U}") ~card_types:[ Sorcery ]
      ~abilities:[ Card_draw 2 ] ();
    Card.make ~name:"Quick Study" ~mana_cost:(cost "{2}{U}") ~card_types:[ Instant ]
      ~abilities:[ Card_draw 2 ] ();
    Card.make ~name:"Fact or Fiction" ~mana_cost:(cost "{3}{U}") ~card_types:[ Instant ]
      ~abilities:[ Card_draw 3 ] ();
    Card.make ~name:"Harmonize" ~mana_cost:(cost "{2}{G}{G}") ~card_types:[ Sorcery ]
      ~abilities:[ Card_draw 3 ] ();
    Card.make ~name:"Urban Evolution" ~mana_cost:(cost "{3}{G}{U}") ~card_types:[ Sorcery ]
      ~abilities:[ Card_draw 3; Ramp { lands_fetched = 1; tapped = false; basic_only = false; to_hand = 0 } ]
      ();
    Card.make ~name:"Rishkar's Expertise" ~mana_cost:(cost "{4}{G}{G}") ~card_types:[ Sorcery ]
      ~abilities:[ Card_draw 4 ] ();
    Card.make ~name:"Return of the Wildspeaker" ~mana_cost:(cost "{4}{G}") ~card_types:[ Instant ]
      ~abilities:[ Card_draw 4 ] ();
    Card.make ~name:"Rhystic Study" ~mana_cost:(cost "{2}{U}") ~card_types:[ Enchantment ]
      ~abilities:[ Card_draw 2 ] ();
    Card.make ~name:"Mystic Remora" ~mana_cost:(cost "{U}") ~card_types:[ Enchantment ]
      ~abilities:[ Card_draw 2 ] ();
    Card.make ~name:"Sylvan Library" ~mana_cost:(cost "{1}{G}") ~card_types:[ Enchantment ]
      ~abilities:[ Card_draw 2 ] ();
    Card.make ~name:"Phyrexian Arena" ~mana_cost:(cost "{1}{B}{B}") ~card_types:[ Enchantment ]
      ~abilities:[ Card_draw 1 ] ();
    Card.make ~name:"Esper Sentinel" ~mana_cost:(cost "{W}")
      ~card_types:[ Artifact; Creature ] ~subtypes:[ "Human"; "Soldier" ]
      ~power:1 ~toughness:1 ~abilities:[ Card_draw 1 ] ();
    Card.make ~name:"Mulldrifter" ~mana_cost:(cost "{4}{U}")
      ~card_types:[ Creature ] ~subtypes:[ "Elemental" ]
      ~power:2 ~toughness:2 ~abilities:[ Card_draw 2 ] ();
    Card.make ~name:"Consecrated Sphinx" ~mana_cost:(cost "{4}{U}{U}")
      ~card_types:[ Creature ] ~subtypes:[ "Sphinx" ]
      ~power:4 ~toughness:6 ~abilities:[ Card_draw 3 ] ();
    Card.make ~name:"Tatyova, Benthic Druid" ~mana_cost:(cost "{3}{G}{U}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ~subtypes:[ "Merfolk"; "Druid" ]
      ~power:3 ~toughness:3 ~abilities:[ Landfall_draw 1 ] ();
    (* === Tutors === *)
    Card.make ~name:"Demonic Tutor" ~mana_cost:(cost "{1}{B}") ~card_types:[ Sorcery ]
      ~abilities:[ Tutor { target = Any; to_hand = true } ] ();
    Card.make ~name:"Vampiric Tutor" ~mana_cost:(cost "{B}") ~card_types:[ Instant ]
      ~abilities:[ Tutor { target = Any; to_hand = false } ] ();
    Card.make ~name:"Diabolic Intent" ~mana_cost:(cost "{1}{B}") ~card_types:[ Sorcery ]
      ~abilities:[ Tutor { target = Any; to_hand = true } ] ();
    Card.make ~name:"Grim Tutor" ~mana_cost:(cost "{1}{B}{B}") ~card_types:[ Sorcery ]
      ~abilities:[ Tutor { target = Any; to_hand = true } ] ();
    Card.make ~name:"Worldly Tutor" ~mana_cost:(cost "{G}") ~card_types:[ Instant ]
      ~abilities:[ Tutor { target = Creature; to_hand = false } ] ();
    Card.make ~name:"Mystical Tutor" ~mana_cost:(cost "{U}") ~card_types:[ Instant ]
      ~abilities:[ Tutor { target = Instant_or_sorcery; to_hand = false } ] ();
    Card.make ~name:"Enlightened Tutor" ~mana_cost:(cost "{W}") ~card_types:[ Instant ]
      ~abilities:[ Tutor { target = Artifact; to_hand = false } ] ();
    Card.make ~name:"Sylvan Scrying" ~mana_cost:(cost "{1}{G}") ~card_types:[ Sorcery ]
      ~abilities:[ Tutor { target = Land; to_hand = true } ] ();
    Card.make ~name:"Crop Rotation" ~mana_cost:(cost "{G}") ~card_types:[ Instant ]
      ~abilities:[ Tutor { target = Land; to_hand = true } ] ();
    Card.make ~name:"Expedition Map" ~mana_cost:(cost "{3}") ~card_types:[ Artifact ]
      ~abilities:[ Tutor { target = Land; to_hand = true } ] ();
    Card.make ~name:"Fabricate" ~mana_cost:(cost "{2}{U}") ~card_types:[ Sorcery ]
      ~abilities:[ Tutor { target = Artifact; to_hand = true } ] ();
    Card.make ~name:"Eladamri's Call" ~mana_cost:(cost "{G}{W}") ~card_types:[ Instant ]
      ~abilities:[ Tutor { target = Creature; to_hand = true } ] ();
    Card.make ~name:"Chord of Calling" ~mana_cost:(cost "{G}{G}{G}") ~card_types:[ Instant ]
      ~abilities:[ Tutor { target = Creature; to_hand = true } ] ();
    (* === Interaction === *)
    Card.make ~name:"Swan Song" ~mana_cost:(cost "{U}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Counterspell ] ();
    Card.make ~name:"An Offer You Can't Refuse" ~mana_cost:(cost "{U}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Counterspell ] ();
    Card.make ~name:"Counterspell" ~mana_cost:(cost "{U}{U}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Counterspell ] ();
    Card.make ~name:"Arcane Denial" ~mana_cost:(cost "{1}{U}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Counterspell ] ();
    Card.make ~name:"Negate" ~mana_cost:(cost "{1}{U}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Counterspell ] ();
    Card.make ~name:"Mana Drain" ~mana_cost:(cost "{U}{U}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Counterspell ] ();
    Card.make ~name:"Fierce Guardianship" ~mana_cost:(cost "{2}{U}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Counterspell ] ();
    Card.make ~name:"Swords to Plowshares" ~mana_cost:(cost "{W}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Removal ] ();
    Card.make ~name:"Path to Exile" ~mana_cost:(cost "{W}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Removal ] ();
    Card.make ~name:"Pongify" ~mana_cost:(cost "{U}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Removal ] ();
    Card.make ~name:"Rapid Hybridization" ~mana_cost:(cost "{U}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Removal ] ();
    Card.make ~name:"Nature's Claim" ~mana_cost:(cost "{G}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Removal ] ();
    Card.make ~name:"Beast Within" ~mana_cost:(cost "{2}{G}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Removal ] ();
    Card.make ~name:"Generous Gift" ~mana_cost:(cost "{2}{W}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Removal ] ();
    Card.make ~name:"Chaos Warp" ~mana_cost:(cost "{2}{R}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Removal ] ();
    Card.make ~name:"Terminate" ~mana_cost:(cost "{B}{R}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Removal ] ();
    Card.make ~name:"Bedevil" ~mana_cost:(cost "{B}{B}{R}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Removal ] ();
    Card.make ~name:"Abrade" ~mana_cost:(cost "{1}{R}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Removal ] ();
    Card.make ~name:"Feed the Swarm" ~mana_cost:(cost "{1}{B}") ~card_types:[ Sorcery ]
      ~abilities:[ Interaction Removal ] ();
    Card.make ~name:"Heroic Intervention" ~mana_cost:(cost "{1}{G}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Protection ] ();
    Card.make ~name:"Teferi's Protection" ~mana_cost:(cost "{2}{W}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Protection ] ();
    Card.make ~name:"Cyclonic Rift" ~mana_cost:(cost "{1}{U}") ~card_types:[ Instant ]
      ~abilities:[ Interaction Board_wipe ] ();
    Card.make ~name:"Blasphemous Act" ~mana_cost:(cost "{2}{R}") ~card_types:[ Sorcery ]
      ~abilities:[ Interaction Board_wipe ] ();
    Card.make ~name:"Toxic Deluge" ~mana_cost:(cost "{2}{B}") ~card_types:[ Sorcery ]
      ~abilities:[ Interaction Board_wipe ] ();
    Card.make ~name:"Wrath of God" ~mana_cost:(cost "{2}{W}{W}") ~card_types:[ Sorcery ]
      ~abilities:[ Interaction Board_wipe ] ();
    (* === Popular Commanders & Payoffs === *)
    Card.make ~name:"Aesi, Tyrant of Gyre Strait" ~mana_cost:(cost "{4}{G}{U}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ~subtypes:[ "Serpent" ]
      ~power:5 ~toughness:5
      ~abilities:[ Extra_land_drop 1; Landfall_draw 1 ] ();
    Card.make ~name:"Kinnan, Bonder Prodigy" ~mana_cost:(cost "{G}{U}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ~subtypes:[ "Human"; "Druid" ]
      ~power:2 ~toughness:2 ();
    Card.make ~name:"Prosper, Tome-Bound" ~mana_cost:(cost "{2}{B}{R}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ~subtypes:[ "Tiefling"; "Warlock" ]
      ~power:1 ~toughness:4 ~abilities:[ Card_draw 1 ] ();
    Card.make ~name:"Krenko, Mob Boss" ~mana_cost:(cost "{2}{R}{R}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ~subtypes:[ "Goblin"; "Warrior" ]
      ~power:3 ~toughness:3 ();
    Card.make ~name:"Atraxa, Praetors' Voice" ~mana_cost:(cost "{G}{W}{U}{B}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ~subtypes:[ "Phyrexian"; "Angel"; "Horror" ]
      ~power:4 ~toughness:4 ();
    Card.make ~name:"Yuriko, the Tiger's Shadow" ~mana_cost:(cost "{1}{U}{B}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ~subtypes:[ "Human"; "Ninja" ]
      ~power:1 ~toughness:3 ~abilities:[ Card_draw 1 ] ();
    Card.make ~name:"Brago, King Eternal" ~mana_cost:(cost "{2}{W}{U}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ~subtypes:[ "Spirit"; "Noble" ]
      ~power:2 ~toughness:4 ();
    Card.make ~name:"Scute Swarm" ~mana_cost:(cost "{2}{G}")
      ~card_types:[ Creature ] ~subtypes:[ "Insect" ] ~power:1 ~toughness:1 ();
    Card.make ~name:"Avenger of Zendikar" ~mana_cost:(cost "{5}{G}{G}")
      ~card_types:[ Creature ] ~subtypes:[ "Elemental" ] ~power:5 ~toughness:5 ();
    Card.make ~name:"Rampaging Baloths" ~mana_cost:(cost "{4}{G}{G}")
      ~card_types:[ Creature ] ~subtypes:[ "Beast" ] ~power:6 ~toughness:6 ();
    Card.make ~name:"Craterhoof Behemoth" ~mana_cost:(cost "{5}{G}{G}{G}")
      ~card_types:[ Creature ] ~subtypes:[ "Beast" ] ~power:5 ~toughness:5
      ~abilities:[ Haste ] ();
    Card.make ~name:"Eternal Witness" ~mana_cost:(cost "{1}{G}{G}")
      ~card_types:[ Creature ] ~subtypes:[ "Human"; "Shaman" ] ~power:2 ~toughness:1 ();
    Card.make ~name:"Reclamation Sage" ~mana_cost:(cost "{2}{G}")
      ~card_types:[ Creature ] ~subtypes:[ "Elf"; "Shaman" ] ~power:2 ~toughness:1
      ~abilities:[ Interaction Removal ] ();
    Card.make ~name:"Tireless Provisioner" ~mana_cost:(cost "{2}{G}")
      ~card_types:[ Creature ] ~subtypes:[ "Elf"; "Scout" ] ~power:3 ~toughness:2
      ~abilities:[ Mana_producer { produces = Any_color; amount = 1 } ] ();
    Card.make ~name:"Lotus Cobra" ~mana_cost:(cost "{1}{G}")
      ~card_types:[ Creature ] ~subtypes:[ "Snake" ] ~power:2 ~toughness:1
      ~abilities:[ Mana_producer { produces = Any_color; amount = 1 } ] ();
    Card.make ~name:"Ramunap Excavator" ~mana_cost:(cost "{2}{G}")
      ~card_types:[ Creature ] ~subtypes:[ "Naga"; "Cleric" ] ~power:2 ~toughness:3 ();
    Card.make ~name:"Ancient Greenwarden" ~mana_cost:(cost "{4}{G}{G}")
      ~card_types:[ Creature ] ~subtypes:[ "Elemental" ] ~power:5 ~toughness:7 ();
    Card.make ~name:"Nezahal, Primal Tide" ~mana_cost:(cost "{5}{U}{U}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ~subtypes:[ "Elder"; "Dinosaur" ]
      ~power:7 ~toughness:7 ~abilities:[ Card_draw 2 ] ();
    Card.make ~name:"Koma, Cosmos Serpent" ~mana_cost:(cost "{3}{G}{G}{U}{U}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ~subtypes:[ "Serpent" ]
      ~power:6 ~toughness:6 ();
    Card.make ~name:"Lightning Greaves" ~mana_cost:(cost "{2}")
      ~card_types:[ Artifact ] ~subtypes:[ "Equipment" ] ~abilities:[ Interaction Protection ] ();
    Card.make ~name:"Swiftfoot Boots" ~mana_cost:(cost "{2}")
      ~card_types:[ Artifact ] ~subtypes:[ "Equipment" ] ~abilities:[ Interaction Protection ] ();
    Card.make ~name:"Skullclamp" ~mana_cost:(cost "{1}")
      ~card_types:[ Artifact ] ~subtypes:[ "Equipment" ] ~abilities:[ Card_draw 2 ] ();
    Card.make ~name:"Bolas's Citadel" ~mana_cost:(cost "{3}{B}{B}{B}")
      ~supertypes:[ Legendary ] ~card_types:[ Artifact ] ~abilities:[ Card_draw 3 ] ();
    Card.make ~name:"Jeska's Will" ~mana_cost:(cost "{2}{R}")
      ~card_types:[ Sorcery ] ~abilities:[ Card_draw 3 ] ();
    Card.make ~name:"Dark Ritual" ~mana_cost:(cost "{B}")
      ~card_types:[ Instant ] ~abilities:[ Mana_producer { produces = Fixed Black; amount = 3 } ] ();
    Card.make ~name:"Xorn" ~mana_cost:(cost "{2}{R}")
      ~card_types:[ Creature ] ~subtypes:[ "Elemental" ] ~power:3 ~toughness:2
      ~abilities:[ Mana_producer { produces = Any_color; amount = 1 } ] ();
    Card.make ~name:"Mayhem Devil" ~mana_cost:(cost "{1}{B}{R}")
      ~card_types:[ Creature ] ~subtypes:[ "Devil" ] ~power:3 ~toughness:3 ();
    Card.make ~name:"Marionette Master" ~mana_cost:(cost "{4}{B}{B}")
      ~card_types:[ Creature ] ~subtypes:[ "Human"; "Artificer" ] ~power:1 ~toughness:3 ();
    Card.make ~name:"Academy Manufactor" ~mana_cost:(cost "{3}")
      ~card_types:[ Artifact; Creature ] ~subtypes:[ "Assembly-Worker" ] ~power:1 ~toughness:3
      ~abilities:[ Mana_producer { produces = Any_color; amount = 1 } ] ();
    Card.make ~name:"Professional Face-Breaker" ~mana_cost:(cost "{2}{R}")
      ~card_types:[ Creature ] ~subtypes:[ "Human"; "Warrior" ] ~power:2 ~toughness:3
      ~abilities:[ Mana_producer { produces = Any_color; amount = 1 } ] ();
    Card.make ~name:"Goldspan Dragon" ~mana_cost:(cost "{3}{R}{R}")
      ~card_types:[ Creature ] ~subtypes:[ "Dragon" ] ~power:4 ~toughness:4
      ~abilities:[ Haste; Mana_producer { produces = Any_color; amount = 2 } ] ();
    Card.make ~name:"Birgi, God of Storytelling" ~mana_cost:(cost "{2}{R}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ~subtypes:[ "God" ]
      ~power:3 ~toughness:3 ~abilities:[ Mana_producer { produces = Fixed Red; amount = 1 } ] ();
    Card.make ~name:"Storm-Kiln Artist" ~mana_cost:(cost "{3}{R}")
      ~card_types:[ Creature ] ~subtypes:[ "Dwarf"; "Shaman" ] ~power:2 ~toughness:2
      ~abilities:[ Mana_producer { produces = Any_color; amount = 1 } ] ();
    Card.make ~name:"Reckless Impulse" ~mana_cost:(cost "{1}{R}")
      ~card_types:[ Sorcery ] ~abilities:[ Card_draw 2 ] ();
    Card.make ~name:"Wrenn's Resolve" ~mana_cost:(cost "{1}{R}")
      ~card_types:[ Sorcery ] ~abilities:[ Card_draw 2 ] ();
    Card.make ~name:"Light Up the Stage" ~mana_cost:(cost "{2}{R}")
      ~card_types:[ Sorcery ] ~abilities:[ Card_draw 2 ] ();
    Card.make ~name:"Valakut Exploration" ~mana_cost:(cost "{2}{R}")
      ~card_types:[ Enchantment ] ~abilities:[ Landfall_draw 1 ] ();
    Card.make ~name:"Laelia, the Blade Reforged" ~mana_cost:(cost "{2}{R}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ~subtypes:[ "Spirit"; "Warrior" ]
      ~power:2 ~toughness:2 ~abilities:[ Haste; Card_draw 1 ] ();
    Card.make ~name:"Nadier's Nightblade" ~mana_cost:(cost "{2}{B}")
      ~card_types:[ Creature ] ~subtypes:[ "Elf"; "Warrior" ] ~power:1 ~toughness:3 ();
    Card.make ~name:"Mirkwood Bats" ~mana_cost:(cost "{3}{B}")
      ~card_types:[ Creature ] ~subtypes:[ "Bat" ] ~power:2 ~toughness:3 ();
    Card.make ~name:"Reckless Fireweaver" ~mana_cost:(cost "{1}{R}")
      ~card_types:[ Creature ] ~subtypes:[ "Human"; "Artificer" ] ~power:1 ~toughness:3 ();
    Card.make ~name:"Ingenious Artillerist" ~mana_cost:(cost "{2}{R}")
      ~card_types:[ Creature ] ~subtypes:[ "Human"; "Artificer" ] ~power:3 ~toughness:1 ();
    Card.make ~name:"Gonti, Lord of Luxury" ~mana_cost:(cost "{2}{B}{B}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ~subtypes:[ "Aetherborn"; "Rogue" ]
      ~power:2 ~toughness:3 ~abilities:[ Card_draw 1 ] ();
    Card.make ~name:"Etali, Primal Storm" ~mana_cost:(cost "{4}{R}{R}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ~subtypes:[ "Elder"; "Dinosaur" ]
      ~power:6 ~toughness:6 ~abilities:[ Card_draw 2 ] ();
    Card.make ~name:"Revel in Riches" ~mana_cost:(cost "{4}{B}")
      ~card_types:[ Enchantment ] ();
    Card.make ~name:"Impulsive Pilferer" ~mana_cost:(cost "{R}")
      ~card_types:[ Creature ] ~subtypes:[ "Goblin"; "Pirate" ] ~power:1 ~toughness:1
      ~abilities:[ Mana_producer { produces = Any_color; amount = 1 } ] ();
    Card.make ~name:"Ragavan, Nimble Pilferer" ~mana_cost:(cost "{R}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ~subtypes:[ "Monkey"; "Pirate" ]
      ~power:2 ~toughness:1
      ~abilities:[ Mana_producer { produces = Any_color; amount = 1 }; Card_draw 1 ] ();
    Card.make ~name:"Kalain, Reclusive Painter" ~mana_cost:(cost "{B}{R}")
      ~supertypes:[ Legendary ] ~card_types:[ Creature ] ~subtypes:[ "Human"; "Bard" ]
      ~power:1 ~toughness:2 ~abilities:[ Mana_producer { produces = Any_color; amount = 1 } ] ();
    Card.make ~name:"Strike It Rich" ~mana_cost:(cost "{R}")
      ~card_types:[ Sorcery ] ~abilities:[ Mana_producer { produces = Any_color; amount = 1 } ] ();
    Card.make ~name:"Big Score" ~mana_cost:(cost "{3}{R}")
      ~card_types:[ Instant ] ~abilities:[ Card_draw 2 ] ();
    Card.make ~name:"Unexpected Windfall" ~mana_cost:(cost "{2}{R}{R}")
      ~card_types:[ Instant ] ~abilities:[ Card_draw 2 ] ();
    Card.make ~name:"Tibalt's Trickery" ~mana_cost:(cost "{1}{R}")
      ~card_types:[ Instant ] ~abilities:[ Interaction Counterspell ] ();
    Card.make ~name:"Deflecting Swat" ~mana_cost:(cost "{2}{R}")
      ~card_types:[ Instant ] ~abilities:[ Interaction Protection ] ();
    Card.make ~name:"Withering Torment" ~mana_cost:(cost "{2}{B}")
      ~card_types:[ Instant ] ~abilities:[ Interaction Removal ] ();
    Card.make ~name:"Rakdos Charm" ~mana_cost:(cost "{B}{R}")
      ~card_types:[ Instant ] ~abilities:[ Interaction Removal ] ();
  ]

type t = Card.t String.Caseless.Table.t

let default_catalog : t =
  let tbl = String.Caseless.Table.create ~size:256 () in
  List.iter builtin_cards ~f:(fun card ->
      Hashtbl.set tbl ~key:(String.strip card.name) ~data:card);
  tbl

let find ?(catalog = default_catalog) name =
  let key = String.strip name in
  match Hashtbl.find catalog key with
  | Some _ as hit -> hit
  | None -> (
      match String.substr_index key ~pattern:"//" with
      | None -> None
      | Some idx -> Hashtbl.find catalog (String.strip (String.prefix key idx)))

let load_sexp_catalog path =
  Or_error.try_with (fun () ->
      let cards = Sexp.load_sexps_conv_exn path Card.t_of_sexp in
      let tbl = Hashtbl.copy default_catalog in
      List.iter cards ~f:(fun card ->
          Hashtbl.set tbl ~key:(String.strip card.name) ~data:card);
      tbl)

let parse_production_token s : Mana.Production.t option =
  match String.uppercase (String.strip s) with
  | "ANY" -> Some Any_color
  | "C" -> Some Colorless
  | tok -> (
      let cols =
        String.split tok ~on:'/'
        |> List.filter_map ~f:(fun part ->
               if Int.equal (String.length part) 1 then Mana.Color.of_char part.[0]
               else None)
      in
      match cols with
      | [] -> None
      | [ c ] -> Some (Fixed c)
      | cs -> Some (Choice cs))

let parse_ability_tag raw : Card.Ability.t option =
  let open Option.Let_syntax in
  let open Card.Ability in
  let open Card.Tutor_target in
  let open Card.Interaction_kind in
  let lower = String.lowercase (String.strip raw) in
  match lower with
  | "" -> None
  | "tapped" | "enters_tapped" -> Some Enters_tapped
  | "haste" -> Some Haste
  | "counter" | "counterspell" -> Some (Interaction Counterspell)
  | "removal" -> Some (Interaction Removal)
  | "wipe" | "board_wipe" -> Some (Interaction Board_wipe)
  | "protection" -> Some (Interaction Protection)
  | _ -> (
      match String.split lower ~on:':' with
      | [ "mana"; prod_spec ] -> (
          match String.split prod_spec ~on:'*' with
          | [ p; amt_s ] ->
              let%bind produces = parse_production_token p in
              let%map amount = Int.of_string_opt amt_s in
              Mana_producer { produces; amount }
          | [ p ] ->
              let%map produces = parse_production_token p in
              Mana_producer { produces; amount = 1 }
          | _ -> None)
      | [ "draw"; n_s ] ->
          let%map n = Int.of_string_opt n_s in
          Card_draw n
      | [ "ramp"; spec ] ->
          let parts = String.split spec ~on:',' in
          let lands_fetched =
            match parts with
            | n_s :: _ -> Option.value (Int.of_string_opt n_s) ~default:1
            | [] -> 1
          in
          let tapped = not (List.mem parts "untapped" ~equal:String.equal) in
          let basic_only = not (List.mem parts "any" ~equal:String.equal) in
          let to_hand = if List.mem parts "hand" ~equal:String.equal then 1 else 0 in
          Some (Ramp { lands_fetched; tapped; basic_only; to_hand })
      | [ "tutor"; tgt ] ->
          let target =
            match tgt with
            | "land" -> Land
            | "creature" -> Creature
            | "artifact" -> Artifact
            | "instant" | "sorcery" | "spell" -> Instant_or_sorcery
            | "rock" | "mana_rock" -> Mana_rock
            | _ -> Any
          in
          Some (Tutor { target; to_hand = true })
      | [ "extra_land"; n_s ] ->
          let%map n = Int.of_string_opt n_s in
          Extra_land_drop n
      | [ "landfall_draw"; n_s ] ->
          let%map n = Int.of_string_opt n_s in
          Landfall_draw n
      | _ -> None)

let parse_inline_spec ~name spec =
  let open Or_error.Let_syntax in
  let parts = String.split spec ~on:'|' |> List.map ~f:String.strip in
  match parts with
  | cost_str :: type_str :: rest ->
      let%map mana_cost = Mana.Cost.of_string cost_str in
      let left, subtypes =
        match String.lsplit2 type_str ~on:'-' with
        | None -> (String.strip type_str, [])
        | Some (l, r) ->
            let subs =
              String.split r ~on:' '
              |> List.map ~f:String.strip
              |> List.filter ~f:(Fn.non String.is_empty)
            in
            (String.strip l, subs)
      in
      let words =
        String.split left ~on:' '
        |> List.map ~f:String.strip
        |> List.filter ~f:(Fn.non String.is_empty)
      in
      let supertypes = List.filter_map words ~f:Card.Supertype.of_string_opt in
      let card_types =
        match List.filter_map words ~f:Card.Card_type.of_string_opt with
        | [] -> [ Card.Card_type.Sorcery ]
        | ts -> ts
      in
      let abilities =
        match rest with
        | [] -> []
        | ab_str :: _ ->
            String.split ab_str ~on:',' |> List.filter_map ~f:parse_ability_tag
      in
      Card.make ~name ~mana_cost ~supertypes ~card_types ~subtypes ~abilities ()
  | _ ->
      Or_error.error_s
        [%message
          "Inline card spec must look like: {cost} | Type - Subtype | ability1, ability2"
            (name : string)
            (spec : string)]

let fallback_card name =
  Card.make ~name ~mana_cost:(cost "{3}") ~card_types:[ Card.Card_type.Creature ]
    ~power:3 ~toughness:3 ()

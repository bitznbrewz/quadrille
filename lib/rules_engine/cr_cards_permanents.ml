open! Core
open Quadrille_protocol
open Cr_types
open Cr_dsl_types

let defs : Card_def.t list =
  let open Card.Color in
  [ (* ==================== LANDS ==================== *)
    basic_land "Plains" Plains
  ; basic_land "Island" Island
  ; basic_land "Swamp" Swamp
  ; basic_land "Mountain" Mountain
  ; basic_land "Forest" Forest
  ; base_def
      ~coverage:Full
      "Ghost Town"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Return to hand"
            ~timing:Opponent_turn_only
            (Core (Move_object (Source (`Battlefield, `Hand))))
        ]
  ; base_def
      ~coverage:Full
      "Wandering Fumarole"
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ U; R ] ]
      ~activated:
        [ act
            ~label:"Become a 1/4 Elemental"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [ U; R ] }
            (Core
               (this_turn
                  (Matching Self)
                  [ Set_types_and_subtypes
                      { types = [ Land; Creature ]
                      ; subtypes = [ Creature_type "Elemental" ]
                      }
                  ; Set_colors [ U; R ]
                  ; Grant_ability Switch_power_toughness
                  ; Set_base_pt (Const 1, Const 4)
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Reconnaissance"
      ~activated:
        [ act
            ~label:"Remove from combat and untap"
            (Core
               (Set_status
                  { target = Target (`Creature (And [ Controlled_by You; Attacking ]))
                  ; action = `Remove_from_combat_and_untap
                  ; up_to = None
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Instill Energy"
      ~subtypes:[ Aura ]
      ~spell:(Permanent_aura { enchant = `Creature Object_filter.Any })
      ~statics:[ grant Attached_to_source [ Add_keyword Attack_haste ] ]
      ~activated:
        [ act
            ~label:"Untap enchanted creature"
            ~timing:Your_turn_only
            ~once_per_turn:true
            (Core (untap (Matching Attached_to_source)))
        ]
  ; base_def
      ~coverage:Full
      "Nature's Chosen"
      ~subtypes:[ Aura ]
      ~spell:(Permanent_aura { enchant = `Creature (Object_filter.Controlled_by You) })
      ~activated:
        [ act
            ~label:"Untap enchanted creature"
            ~timing:Your_turn_only
            ~once_per_turn:true
            (Core (untap (Matching Attached_to_source)))
        ; act
            ~label:"Tap enchanted creature to untap permanent"
            ~once_per_turn:true
            ~cost:{ Activation_cost.empty with tap_attached = Some (Has_color W) }
            (Core
               (untap
                  (Target
                     (`Permanent
                       (Or [ Has_type Land; Has_type Artifact; Has_type Creature ])))))
        ]
  ; base_def
      ~coverage:Full
      "Lightning Greaves"
      ~subtypes:[ Equipment ]
      ~statics:[ grant Attached_to_source [ Add_keyword Haste; Add_keyword Shroud ] ]
      ~activated:[ free_equip ]
  ; base_def
      ~coverage:Full
      "Grafted Wargear"
      ~subtypes:[ Equipment ]
      ~statics:
        [ grant Attached_to_source [ Modify_pt (Const 3, Const 2) ]
        ; Sacrifice_when_unattached
        ]
      ~activated:[ free_equip ]
  ; base_def
      ~coverage:Full
      "Leather Armor"
      ~subtypes:[ Equipment ]
      ~statics:
        [ grant Attached_to_source [ Modify_pt (Const 0, Const 1) ]
        ; grant Attached_to_source [ Add_keyword (Ward 1) ]
        ]
      ~activated:[ { free_equip with once_per_turn = true } ]
  ; base_def
      ~coverage:Full
      "Umbral Mantle"
      ~statics:
        [ grant
            Attached_to_source
            [ Grant_ability
                (Untap_and_modify_pt { mana = mc ~generic:3 []; power = 2; toughness = 2 })
            ]
        ]
      ~subtypes:[ Equipment ]
      ~activated:[ free_equip ]
  ; base_def
      ~coverage:Full
      "Puresteel Paladin"
      ~statics:
        [ grant
            ~cond:
              (Compare
                 ( Count_objects (And [ Has_type Artifact; Controlled_by You ])
                 , Ge
                 , Const 3 ))
            (And [ Has_subtype Equipment; Controlled_by You ])
            [ Grant_ability Equip_zero ]
        ]
      ~subtypes:[ Creature_type "Human"; Creature_type "Knight" ]
      ~triggers:
        [ trig
            ~label:"Equipment entered — draw a card?"
            (Trigger_event.enters ~controller:You (Has_subtype Equipment))
            (Core (May (Draw (Controller, Const 1))))
        ]
  ; base_def
      ~coverage:Full
      "Nahiri, the Lithomancer"
      ~is_planeswalker:true
      ~statics:[ Entry (Counters (Loyalty, Const 3)) ]
      ~activated:
        [ act
            ~label:"+2: Create a Kor Soldier"
            ~timing:Sorcery_speed
            ~once_per_turn:true
            ~cost:{ Activation_cost.empty with add_loyalty = 2 }
            (Special Nahiri_soldier)
        ; act
            ~label:"-2: Put Equipment onto the battlefield"
            ~cost:{ Activation_cost.empty with remove_counters = Some (Loyalty, 2) }
            ~timing:Sorcery_speed
            ~once_per_turn:true
            (Core
               (Choose_cards
                  { who = Controller
                  ; decline = Some "Decline"
                  ; from_zone = `Hand_or_graveyard
                  ; filter = Has_subtype Equipment
                  ; min = 0
                  ; max = Some 1
                  ; destination = `Battlefield
                  ; prompt = "Nahiri — put Equipment onto the battlefield?"
                  }))
        ; act
            ~label:"-10: Create Stoneforged Blade"
            ~cost:{ Activation_cost.empty with remove_counters = Some (Loyalty, 10) }
            ~timing:Sorcery_speed
            ~once_per_turn:true
            (Core (create_token Token_spec.stoneforged_blade))
        ]
  ; base_def
      ~coverage:Full
      "Stoneforged Blade"
      ~subtypes:[ Equipment ]
      ~extra_keywords:[ Indestructible ]
      ~statics:
        [ grant Attached_to_source [ Modify_pt (Const 5, Const 5) ]
        ; grant Attached_to_source [ Add_keyword Double_strike ]
        ]
      ~activated:[ free_equip ]
  ; shock_land "Godless Shrine" Plains Swamp
  ; shock_land "Hallowed Fountain" Plains Island
  ; shock_land "Sacred Foundry" Mountain Plains
  ; shock_land "Steam Vents" Island Mountain
  ; shock_land "Watery Grave" Island Swamp
  ; bond_land "Sea of Clouds" W U
  ; bond_land "Spectator Seating" R W
  ; bond_land "Training Center" U R
  ; bond_land "Vault of Champions" W B
  ; slow_land "Deserted Beach" W U
  ; slow_land "Shattered Sanctum" W B
  ; slow_land "Shipwreck Marsh" U B
  ; slow_land "Stormcarved Coast" U R
  ; slow_land "Sundown Pass" R W
  ; fast_land "Concealed Courtyard" W B
  ; fast_land "Spirebluff Canal" U R
  ; fast_land "Darkslick Shores" U B
  ; check_land "Clifftop Retreat" Mountain Plains
  ; check_land "Drowned Catacomb" Island Swamp
  ; check_land "Glacial Fortress" Plains Island
  ; check_land "Isolated Chapel" Plains Swamp
  ; check_land "Sulfur Falls" Island Mountain
  ; pain_land "Adarkar Wastes" W U
  ; pain_land "Battlefield Forge" R W
  ; pain_land "Caves of Koilos" W B
  ; pain_land "Shivan Reef" U R
  ; pain_land "Underground River" U B
  ; filter_land "Cascade Bluffs" U R
  ; filter_land "Fetid Heath" W B
  ; filter_land "Mystic Gate" W U
  ; filter_land "Rugged Prairie" R W
  ; filter_land "Sunken Ruins" U B
  ; base_def
      ~coverage:Full
      "Frostboil Snarl"
      ~land_etb:(Untapped_if_reveal [ Island; Mountain ])
      ~mana_abilities:[ Simple_colors [ U; R ] ]
  ; base_def
      ~coverage:Full
      "Izzet Boilerworks"
      ~land_etb:Always_tapped
      ~mana_abilities:[ Fixed_pair (U, R) ]
      ~triggers:
        [ trig
            ~label:"Izzet Boilerworks"
            (Trigger_event.enters Self)
            (Core
               (Choose_cards
                  { who = Controller
                  ; decline = None
                  ; from_zone = `Battlefield
                  ; filter = And [ Has_type Land; Controlled_by You ]
                  ; min = 1
                  ; max = Some 1
                  ; destination = `Hand
                  ; prompt = "Return a land you control to its owner's hand"
                  }))
        ]
  ; signet_land "Ferrous Lake" U R
  ; base_def
      ~coverage:Full
      "Desolate Lighthouse"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Draw, then discard"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:1 [ U; R ]
              ; tap_self = true
              }
            (Core
               (Sequence
                  [ Draw (Controller, Const 1)
                  ; Discard { who = Controller; count = Const 1; filter = Any }
                  ]))
        ]
  ; signet_land "Darkwater Catacombs" U B
  ; signet_land "Desolate Mire" W B
  ; horizon_land "Fiery Islet" U R
  ; horizon_land "Silent Clearing" W B
  ; surveil_land "Shadowy Backstreet" Plains Swamp
  ; surveil_land "Thundering Falls" Island Mountain
  ; base_def
      ~coverage:Full
      "Sunken Hollow"
      ~subtypes:[ Basic Island; Basic Swamp ]
      ~land_etb:Untapped_if_two_or_more_basic_lands
      ~mana_abilities:[ Simple_colors [ U; B ] ]
  ; base_def
      ~coverage:Full
      "Raugrin Triome"
      ~subtypes:[ Basic Island; Basic Mountain; Basic Plains ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ U; R; W ] ]
      ~cycling:(mc ~generic:3 [])
  ; base_def
      ~coverage:Full
      "Bleachbone Verge"
      ~mana_abilities:
        [ Verge { always = B; conditional = W; requires = [ Plains; Swamp ] } ]
  ; base_def
      ~coverage:Full
      "Riverpyre Verge"
      ~mana_abilities:
        [ Verge { always = R; conditional = U; requires = [ Island; Mountain ] } ]
  ; base_def
      ~coverage:Full
      "Tainted Field"
      ~mana_abilities:[ Tainted { colors = [ W; B ]; requires = Swamp } ]
  ; base_def
      ~coverage:Full
      "Tainted Isle"
      ~mana_abilities:[ Tainted { colors = [ U; B ]; requires = Swamp } ]
  ; base_def
      ~coverage:Full
      "Brightclimb Pathway"
      ~mana_abilities:[ Simple_colors [ W ] ]
      ~faces:(mana_land_face "Grimclimb Pathway" B `Untapped)
  ; base_def
      ~coverage:Full
      "Riverglide Pathway"
      ~mana_abilities:[ Simple_colors [ U ] ]
      ~faces:(mana_land_face "Lavaglide Pathway" R `Untapped)
  ; base_def ~coverage:Full "Command Tower" ~mana_abilities:[ Command_tower ]
  ; base_def ~coverage:Full "Exotic Orchard" ~mana_abilities:[ Exotic_orchard ]
  ; base_def
      ~coverage:Full
      "Forbidden Orchard"
      ~mana_abilities:[ Forbidden_orchard ]
      ~triggers:
        [ trig
            ~label:"Forbidden Orchard spirit"
            (Trigger_event.Tap_change (`For_mana, Self))
            (Core
               (create_token
                  ~who:(Target (`Player Player_rel.Opponent))
                  Token_spec.spirit_1_1))
        ]
  ; base_def
      ~coverage:Full
      "Ancient Tomb"
      ~mana_abilities:[ Colorless { amount = 2; self_damage = 2 } ]
  ; base_def
      ~coverage:Full
      "Bojuka Bog"
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ B ] ]
      ~triggers:
        [ trig
            ~label:"Bojuka Bog exile GY"
            (Trigger_event.enters Self)
            (Core
               (move_matching
                  ~from_zone:(`Graveyards (Target (`Player Player_rel.Any)))
                  Any
                  Exile))
        ]
  ; base_def
      ~coverage:Full
      "Buried Ruin"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Return artifact from GY"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:2 []
              ; tap_self = true
              ; sacrifice_self = true
              }
            (Core
               (Move_object
                  (From_graveyard
                     (`Own_gy_permanent (Object_filter.Has_type Artifact), `Hand))))
        ]
  ; base_def
      ~coverage:Full
      "Castle Locthwain"
      ~land_etb:(Untapped_if_controls_basic_type [ Swamp ])
      ~mana_abilities:[ Simple_colors [ B ] ]
      ~activated:
        [ act
            ~label:"Draw a card and lose life = hand size"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:1 [ B; B ]
              ; tap_self = true
              }
            (Core
               (Sequence
                  [ Draw (Controller, Const 1)
                  ; Lose_life (Controller, Controller_hand_size)
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Darksteel Citadel"
      ~extra_keywords:[ Indestructible ]
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
  ; base_def
      ~coverage:Full
      "Mistvault Bridge"
      ~extra_keywords:[ Indestructible ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ U; B ] ]
  ; base_def ~coverage:Full "Seat of the Synod" ~mana_abilities:[ Simple_colors [ U ] ]
  ; base_def ~coverage:Full "Vault of Whispers" ~mana_abilities:[ Simple_colors [ B ] ]
  ; base_def
      ~coverage:Full
      "Scene of the Crime"
      ~subtypes:[ Clue ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Tap a creature: Add any color"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; tap_matching = Some (And [ Not Self; Has_type Creature ])
              }
            (Core
               (Add_mana
                  { mana = Any_color; amount = Const 1; retention = Until_step_end }))
        ; act
            ~label:"Sacrifice: Draw a card"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:2 []
              ; sacrifice_self = true
              }
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Treasure Vault"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Create X Treasure tokens"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~x_count:2 []
              ; tap_self = true
              ; sacrifice_self = true
              }
            (Core (create_token ~count:X Token_spec.treasure))
        ]
  ; base_def
      ~coverage:Full
      "Geier Reach Sanitarium"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Each player loots"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            (Core
               (Sequence
                  [ Draw (Each Any, Const 1)
                  ; Discard { who = Each Any; count = Const 1; filter = Any }
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Mikokoro, Center of the Sea"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Each player draws a card"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            (Core (Draw (Each Any, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Mystic Sanctuary"
      ~subtypes:[ Basic Island ]
      ~land_etb:(Untapped_if_control (Has_basic_land_type Island, 3))
      ~mana_abilities:[ Simple_colors [ U ] ]
      ~triggers:
        [ trig
            ~label:"Mystic Sanctuary reclaim spell"
            ~requires_untapped:true
            (Trigger_event.enters Self)
            (Core
               (May
                  (Move_object
                     (From_graveyard
                        ( `Own_gy_card (Or [ Has_type Instant; Has_type Sorcery ])
                        , `Library_top )))))
        ]
  ; base_def
      ~coverage:Full
      "Otawara, Soaring City"
      ~statics:
        [ Channel_reduction
            (Count_objects (And [ Controlled_by You; Legendary; Has_type Creature ]))
        ]
      ~mana_abilities:[ Simple_colors [ U ] ]
      ~channel:
        ( mc ~generic:3 [ U ]
        , Core
            (Move_object
               (Bounce
                  (`Permanent
                    (Object_filter.Or
                       [ Has_type Artifact
                       ; Has_type Creature
                       ; Has_type Enchantment
                       ; Planeswalker
                       ])))) )
  ; base_def
      ~coverage:Full
      "Reliquary Tower"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~statics:[ Max_hand_size { applies_to = You; limit = None } ]
  ; base_def ~coverage:Full "River of Tears" ~mana_abilities:[ River_of_tears ]
  ; fetch_land "Scalding Tarn" Island Mountain
  ; base_def ~coverage:Full "Spire of Industry" ~mana_abilities:[ Spire_of_industry ]
  ; base_def
      ~coverage:Full
      "Vault of the Archangel"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Grant deathtouch and lifelink"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:2 [ W; B ]
              ; tap_self = true
              }
            (Core
               (this_turn
                  (Matching (And [ Has_type Creature; Controlled_by You ]))
                  [ Add_keyword Deathtouch; Add_keyword Lifelink ]))
        ]
  ; base_def
      ~coverage:Full
      "War Room"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Draw a card"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:3 []
              ; tap_self = true
              ; pay_commander_colors_life = true
              }
            (Core (Draw (Controller, Const 1)))
        ]
    (* ==================== ARTIFACTS ==================== *)
  ; base_def
      ~coverage:Full
      "Sol Ring"
      ~mana_abilities:[ Colorless { amount = 2; self_damage = 0 } ]
  ; base_def ~coverage:Full "Arcane Signet" ~mana_abilities:[ Command_tower ]
  ; base_def ~coverage:Full "Fellwar Stone" ~mana_abilities:[ Exotic_orchard ]
  ; signet_artifact "Dimir Signet" U B
  ; signet_artifact "Izzet Signet" U R
  ; signet_artifact "Orzhov Signet" W B
  ; talisman "Talisman of Conviction" R W
  ; talisman "Talisman of Creativity" U R
  ; talisman "Talisman of Dominance" U B
  ; talisman "Talisman of Hierarchy" W B
  ; talisman "Talisman of Progress" W U
  ; base_def
      ~coverage:Full
      "Decanter of Endless Water"
      ~mana_abilities:[ Any_color ]
      ~statics:[ Max_hand_size { applies_to = You; limit = None } ]
  ; base_def
      ~coverage:Full
      "Thought Vessel"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~statics:[ Max_hand_size { applies_to = You; limit = None } ]
  ; base_def
      ~coverage:Full
      "Mind Stone"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Sacrifice: Draw a card"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:1 []
              ; tap_self = true
              ; sacrifice_self = true
              }
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Liquimetal Torque"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~activated:
        [ act
            ~label:"Make permanent an artifact"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core
               (this_turn
                  (Target (`Permanent (Object_filter.Not (Has_type Land))))
                  [ Add_type Artifact ]))
        ]
  ; base_def
      ~coverage:Full
      "Moonsnare Prototype"
      ~activated:
        [ act
            ~label:"Tap another artifact or creature: Add {C}"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; tap_matching =
                  Some (And [ Not Self; Or [ Has_type Artifact; Has_type Creature ] ])
              }
            (Core
               (Add_mana
                  { mana = Fixed Colorless; amount = Const 1; retention = Until_step_end }))
        ]
      ~channel:
        ( mc ~generic:4 [ U ]
        , Core (Move_object (Tuck (`Permanent (Object_filter.Not (Has_type Land))))) )
  ; base_def
      ~coverage:Full
      "Victory Chimes"
      ~mana_abilities:[ Colorless { amount = 1; self_damage = 0 } ]
      ~statics:[ Untap_on_others_steps Self ]
      ~activated:
        [ act
            ~label:"Choose a player to add {C}"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core
               (Add_mana
                  { mana = Chosen_player Colorless
                  ; amount = Const 1
                  ; retention = Until_step_end
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Basilisk Collar"
      ~subtypes:[ Equipment ]
      ~statics:
        [ grant Attached_to_source [ Add_keyword Deathtouch; Add_keyword Lifelink ] ]
      ~activated:
        [ act
            ~label:"Equip {2}"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [] }
            ~timing:Sorcery_speed
            (Core (Attach_self `Equip))
        ]
  ; base_def
      ~coverage:Full
      "Gorgon's Head"
      ~subtypes:[ Equipment ]
      ~statics:[ grant Attached_to_source [ Add_keyword Deathtouch ] ]
      ~activated:
        [ act
            ~label:"Equip {2}"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [] }
            ~timing:Sorcery_speed
            (Core (Attach_self `Equip))
        ]
  ; base_def
      ~coverage:Full
      "Swiftfoot Boots"
      ~subtypes:[ Equipment ]
      ~statics:[ grant Attached_to_source [ Add_keyword Hexproof; Add_keyword Haste ] ]
      ~activated:
        [ act
            ~label:"Equip {1}"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [] }
            ~timing:Sorcery_speed
            (Core (Attach_self `Equip))
        ]
  ; base_def
      ~coverage:Full
      "Aether Spellbomb"
      ~activated:
        [ act
            ~label:"Bounce creature"
            ~cost:{ Activation_cost.empty with mana = mc [ U ]; sacrifice_self = true }
            (Core (Move_object (Bounce (`Creature Object_filter.Any))))
        ; act
            ~label:"Draw a card"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:1 []
              ; sacrifice_self = true
              }
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Aetherflux Reservoir"
      ~triggers:
        [ trig
            ~label:"Aetherflux storm life"
            (Trigger_event.cast Any)
            (Core (Gain_life (Controller, Spells_cast_this_turn)))
        ]
      ~activated:
        [ act
            ~label:"Pay 50 life: Deal 50 damage"
            ~cost:{ Activation_cost.empty with pay_life = 50 }
            (Core (Deal_damage (Target (`Damageable (Any, Any)), Const 50)))
        ]
  ; base_def
      ~coverage:Full
      "Archaeomancer's Map"
      ~triggers:
        [ trig
            ~label:"Archaeomancer's Map search Plains"
            (Trigger_event.enters Self)
            (Core
               (search_and_reveal
                  ~count:2
                  ~to_zone:Hand
                  (And [ Basic; Has_basic_land_type Plains ])))
        ; trig
            ~label:"Map — land"
            ~condition:Affected_player_controls_more_lands
            (Trigger_event.enters ~controller:Opponent (Has_type Land))
            (Core
               (Choose_cards
                  { who = Controller
                  ; decline = None
                  ; from_zone = `Hand
                  ; filter = Has_type Land
                  ; min = 0
                  ; max = Some 1
                  ; destination = `Battlefield
                  ; prompt = "Put a land onto the battlefield?"
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Bolas's Citadel"
      ~statics:
        [ Play_from_top { cond = Always; filter = Any; lands = true; pay_life = true } ]
      ~activated:
        [ act
            ~label:"Sacrifice 10 nonlands: Each opponent loses 10 life"
            ~resolution_text:"Bolas's Citadel drained each opponent for 10"
            ~cost:{ Activation_cost.empty with tap_self = true; sacrifice_nonlands = 10 }
            (Core (Lose_life (Each Opponent, Const 10)))
        ]
  ; base_def
      ~coverage:Full
      "Bucknard's Everfull Purse"
      ~activated:
        [ act
            ~label:"Roll d4 for Treasures and pass right"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 []; tap_self = true }
            (Core
               (Sequence
                  [ Randomize (`Die 4)
                  ; create_token ~count:Previous_count Token_spec.treasure
                  ; Change_control
                      { control = Pass_right
                      ; duration = Permanent_indefinite
                      ; on_change = None
                      }
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Collector's Vault"
      ~activated:
        [ act
            ~label:"Loot and create Treasure"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            (Core
               (Sequence
                  [ Draw (Controller, Const 1)
                  ; Discard { who = Controller; count = Const 1; filter = Any }
                  ; create_token Token_spec.treasure
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Cryogen Relic"
      ~triggers:
        [ trig
            ~label:"Cryogen Relic ETB draw"
            (Trigger_event.enters Self)
            (Core (Draw (Controller, Const 1)))
        ; trig
            ~label:"Cryogen Relic LTB draw"
            (Trigger_event.Leaves_battlefield Self)
            (Core (Draw (Controller, Const 1)))
        ]
      ~activated:
        [ act
            ~label:"Put stun counter on tapped creature"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:1 [ U ]
              ; sacrifice_self = true
              }
            (Core
               (Up_to_one_target
                  { labels = None
                  ; chosen =
                      add_counters
                        ~target:(Target (`Creature Object_filter.Tapped))
                        Stun
                        (Const 1)
                  ; declined = Nop
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Executioner's Capsule"
      ~activated:
        [ act
            ~label:"Destroy nonblack creature"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:1 [ B ]
              ; tap_self = true
              ; sacrifice_self = true
              }
            (Core (destroy (`Creature (Object_filter.Not (Has_color B)))))
        ]
  ; base_def
      ~coverage:Full
      "Folio of Fancies"
      ~statics:[ Max_hand_size { applies_to = Any; limit = None } ]
      ~activated:
        [ act
            ~label:"Each player draws X"
            ~cost:{ Activation_cost.empty with mana = mc ~x_count:2 []; tap_self = true }
            (Core (Draw (Each Any, X)))
        ; act
            ~label:"Each opponent mills hand size"
            ~cost:
              { Activation_cost.empty with mana = mc ~generic:2 [ U ]; tap_self = true }
            (Core (Mill (Each Opponent, Recipient_hand_size)))
        ]
  ; base_def
      ~coverage:Full
      "Font of Mythos"
      ~triggers:
        [ trig
            ~label:"Font of Mythos draw 2"
            (Trigger_event.Step_begins (Draw, Any))
            (Core (Draw (Each Affected_player, Const 2)))
        ]
  ; base_def
      ~coverage:Full
      "Howling Mine"
      ~triggers:
        [ trig
            ~label:"Howling Mine draw"
            ~condition:Self_is_untapped
            (Trigger_event.Step_begins (Draw, Any))
            (Core (Draw (Each Affected_player, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Ichor Wellspring"
      ~triggers:
        [ trig
            ~label:"Ichor Wellspring ETB draw"
            (Trigger_event.enters Self)
            (Core (Draw (Controller, Const 1)))
        ; trig
            ~label:"Ichor Wellspring dies draw"
            (Trigger_event.Dies Self)
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Inspiring Statuary"
      ~statics:
        [ Grant_cast_keyword
            { filter = Not (Has_type Artifact); keyword = `Improvise; applies_to = You }
        ]
  ; base_def
      ~coverage:Full
      "Key to the City"
      ~triggers:
        [ trig
            ~label:"Key to the City untap draw"
            ~optional_payment:(Controller_may_pay_mana_to_resolve (mc ~generic:2 []))
            (Trigger_event.Tap_change (`Untap, Self))
            (Core (Draw (Controller, Const 1)))
        ]
      ~activated:
        [ act
            ~label:"Make creature unblockable"
            ~cost:{ Activation_cost.empty with tap_self = true; discard_card = true }
            (Core
               (Up_to_one_target
                  { labels = None
                  ; chosen =
                      this_turn
                        (Target (`Creature Object_filter.Any))
                        [ Add_keyword Cant_be_blocked ]
                  ; declined = Nop
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Mishra's Bauble"
      ~activated:
        [ act
            ~label:"Sacrifice: Look at top card and draw next upkeep"
            ~resolution_text:"Looked at the top card"
            ~cost:{ Activation_cost.empty with tap_self = true; sacrifice_self = true }
            (Core
               (Sequence
                  [ Look_at (Top_card (`Player Any))
                  ; Schedule_delayed_trigger
                      { event = Step Upkeep
                      ; whose = Any
                      ; controller = Controller
                      ; source_zone = None
                      ; label = "Mishra's Bauble — delayed draw"
                      ; body = Draw (Controller, Const 1)
                      }
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Mystic Forge"
      ~statics:
        [ Play_from_top
            { cond = Always
            ; filter = Or [ Has_type Artifact; Colorless ]
            ; lands = false
            ; pay_life = false
            }
        ]
      ~activated:
        [ act
            ~label:"Exile top card"
            ~cost:{ Activation_cost.empty with tap_self = true; pay_life = 1 }
            (Core (Exile_impulse { count = Const 1; duration = None; free_cast = false }))
        ]
  ; base_def
      ~coverage:Full
      "Pendant of Prosperity"
      ~statics:[ Entry Under_opponent_control ]
      ~activated:
        [ (let draw_and_drop who : Core_effect.t =
             Sequence
               [ Draw (who, Const 1)
               ; Choose_cards
                   { who
                   ; from_zone = `Hand
                   ; filter = Has_type Land
                   ; min = 0
                   ; max = Some 1
                   ; destination = `Battlefield
                   ; decline = Some "Decline"
                   ; prompt = "Pendant of Prosperity — put a land onto the battlefield?"
                   }
               ]
           in
           act
             ~label:"Draw and drop land with owner"
             ~resolution_text:"Pendant of Prosperity activated"
             ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
             (Core (Sequence [ draw_and_drop Controller; draw_and_drop (Each Owner) ])))
        ]
  ; base_def
      ~coverage:Full
      "Reckoner Bankbuster"
      ~subtypes:[ Vehicle ]
      ~statics:[ Entry (Counters (Charge, Const 3)) ]
      ~activated:
        [ act
            ~label:"Remove charge counter: Draw"
            ~resolution_text:"Bankbuster drew a card"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:2 []
              ; tap_self = true
              ; remove_counters = Some (Charge, 1)
              }
            (Core
               (Sequence
                  [ Draw (Controller, Const 1)
                  ; If
                      { cond = Check (Compare (Source_counters Charge, Eq, Const 0))
                      ; then_ =
                          Sequence
                            [ create_token Token_spec.treasure
                            ; create_token Token_spec.pilot_1_1
                            ]
                      ; else_ = Nop
                      }
                  ]))
        ; act
            ~label:"Crew 3"
            ~cost:{ Activation_cost.empty with crew = Some 3 }
            (Core
               (this_turn
                  (Matching Self)
                  [ Add_type Creature; Set_base_pt (Const 4, Const 4) ]))
        ]
  ; base_def
      ~coverage:Full
      "Retrofitter Foundry"
      ~activated:
        [ act
            ~label:"Create 1/1 Servo"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            (Core (create_token Token_spec.servo_1_1))
        ; act
            ~label:"Sac Servo -> 1/1 Thopter"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:1 []
              ; tap_self = true
              ; sacrifice_matching =
                  Activation_cost.sacrifice (Has_subtype (Creature_type "Servo"))
              }
            (Core (create_token Token_spec.thopter_1_1))
        ; act
            ~label:"Sac Thopter -> 4/4 Construct"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; sacrifice_matching =
                  Activation_cost.sacrifice (Has_subtype (Creature_type "Thopter"))
              }
            (Core (create_token Token_spec.construct_4_4))
        ; act
            ~label:"Untap Foundry"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:3 [] }
            (Core (untap (Matching Self)))
        ]
  ; base_def
      ~coverage:Full
      "Sensei's Divining Top"
      ~activated:
        [ act
            ~label:"Look at top 3"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [] }
            (Core (Look_at (Reorder_top { count = 3; may_shuffle = false })))
        ; act
            ~label:"Draw and put Top on library"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core
               (Sequence
                  [ Draw (Controller, Const 1)
                  ; Move_object (Source (`Battlefield, `Library_top))
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Soul-Guide Lantern"
      ~triggers:
        [ trig
            ~label:"Soul-Guide Lantern ETB"
            (Trigger_event.enters Self)
            (Core (Move_object (Exile_card (`Gy_card Object_filter.Any))))
        ]
      ~activated:
        [ act
            ~label:"Exile opponents' graveyards"
            ~cost:{ Activation_cost.empty with tap_self = true; sacrifice_self = true }
            (Core (move_matching ~from_zone:(`Graveyards (Each Opponent)) Any Exile))
        ; act
            ~label:"Draw a card"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:1 []
              ; tap_self = true
              ; sacrifice_self = true
              }
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Tainted Sigil"
      ~activated:
        [ act
            ~label:"Gain life = total life lost this turn"
            ~cost:{ Activation_cost.empty with tap_self = true; sacrifice_self = true }
            (Core (Gain_life (Controller, Life_lost_this_turn Any)))
        ]
  ; base_def
      ~coverage:Full
      "Temple Bell"
      ~activated:
        [ act
            ~label:"Each player draws a card"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core (Draw (Each Any, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Tezzeret, Master of the Bridge"
      ~is_planeswalker:true
      ~statics:
        [ Grant_cast_keyword
            { filter = Or [ Has_type Creature; Planeswalker ]
            ; keyword = `Affinity
            ; applies_to = You
            }
        ; Entry (Counters (Loyalty, Const 5))
        ]
      ~activated:
        [ act
            ~label:"+2: Drain X = artifacts"
            ~timing:Sorcery_speed
            ~once_per_turn:true
            ~cost:{ Activation_cost.empty with add_loyalty = 2 }
            (Core
               (Sequence
                  [ damage_each
                      ~players:(Each Opponent)
                      (Count_objects (And [ Has_type Artifact; Controlled_by You ]))
                  ; Gain_life
                      ( Controller
                      , Count_objects (And [ Has_type Artifact; Controlled_by You ]) )
                  ]))
        ; act
            ~label:"-8: Exile ten and put artifacts onto battlefield"
            ~cost:{ Activation_cost.empty with remove_counters = Some (Loyalty, 8) }
            ~timing:Sorcery_speed
            ~once_per_turn:true
            (Special Tezzeret_ultimate)
        ; act
            ~label:"-3: Return artifact from GY"
            ~cost:{ Activation_cost.empty with remove_counters = Some (Loyalty, 3) }
            ~timing:Sorcery_speed
            ~once_per_turn:true
            (Core
               (Move_object
                  (From_graveyard
                     (`Own_gy_permanent (Object_filter.Has_type Artifact), `Hand))))
        ]
  ; base_def
      ~coverage:Full
      "The Wind Crystal"
      ~statics:
        [ Cost_modifier { filter = Has_color W; delta = Const (-1); applies_to = You }
        ; Replace `Double_life_gain
        ]
      ~activated:
        [ act
            ~label:"Grant flying and lifelink"
            ~resolution_text:"Granted keywords to own creatures until EOT"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:4 [ W; W ]
              ; tap_self = true
              }
            (Core
               (this_turn
                  (Matching (And [ Has_type Creature; Controlled_by You ]))
                  [ Add_keyword Flying; Add_keyword Lifelink ]))
        ]
  ; base_def
      ~coverage:Full
      "Unwinding Clock"
      ~statics:[ Untap_on_others_steps (And [ Controlled_by You; Has_type Artifact ]) ]
  ; base_def
      ~coverage:Full
      "Wayfarer's Bauble"
      ~activated:
        [ act
            ~label:"Search basic land tapped"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:2 []
              ; tap_self = true
              ; sacrifice_self = true
              }
            (Core
               (search_and_reveal
                  ~tapped:true
                  ~to_zone:Battlefield
                  (And [ Has_type Land; Basic ])))
        ]
  ; base_def
      ~coverage:Full
      "Wedding Ring"
      ~statics:[ Special Mirror_turn_draw_and_life ]
      ~triggers:
        [ trig
            ~label:"Wedding Ring copy"
            (Trigger_event.enters ~cast_only:true Self)
            (Core
               (Create_copy
                  { who = Target (`Player Opponent)
                  ; copy = `Source
                  ; tapped = false
                  ; nonlegendary = false
                  ; base_pt = None
                  }))
        ]
    (* ==================== ENCHANTMENTS + CR STAPLES ==================== *)
  ; base_def
      ~coverage:Full
      "Roiling Vortex"
      ~triggers:
        [ trig
            ~label:"Roiling Vortex upkeep"
            (Trigger_event.Step_begins (Upkeep, Any))
            (Core (Deal_damage (Affected_player, Const 1)))
        ; trig
            ~label:"Roiling Vortex free spell"
            (Trigger_event.cast ~caster:Any ~without_mana:true Any)
            (Core (Deal_damage (Affected_player, Const 5)))
        ]
      ~activated:
        [ act
            ~label:"Opponents can't gain life this turn"
            ~cost:{ Activation_cost.empty with mana = mc [ R ] }
            (Core (Prevent (`Life_gain Opponent)))
        ]
  ; base_def
      ~coverage:Full
      "Fevered Visions"
      ~triggers:
        [ trig
            ~label:"Fevered Visions"
            (Trigger_event.Step_begins (End_step, Active_player))
            (Core
               (Sequence
                  [ Draw (Each Affected_player, Const 1)
                  ; If
                      { cond = Active_opponent_with_cards 4
                      ; then_ = Deal_damage (Affected_player, Const 2)
                      ; else_ = Nop
                      }
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Authority of the Consuls"
      ~statics:[ Entry (Tapped (And [ Controlled_by Opponent; Has_type Creature ])) ]
      ~triggers:
        [ trig
            ~label:"Authority of the Consuls gain 1"
            (Trigger_event.enters ~controller:Opponent (Has_type Creature))
            (Core (Gain_life (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Black Market Connections"
      ~triggers:
        [ trig
            ~label:"Black Market Connections"
            (Trigger_event.Step_begins (First_main, You))
            (Core
               (Modal
                  { header = "Black Market Connections"
                  ; presentation = `Printed
                  ; min_choices = 1
                  ; max_choices = 3
                  ; modes =
                      [ ( "Sell Contraband — Treasure"
                        , Sequence
                            [ create_token Token_spec.treasure
                            ; Lose_life (Controller, Const 1)
                            ] )
                      ; ( "Buy Information — draw"
                        , Sequence
                            [ Draw (Controller, Const 1)
                            ; Lose_life (Controller, Const 2)
                            ] )
                      ; ( "Hire a Mercenary — 3/2 Shapeshifter"
                        , Sequence
                            [ create_token Token_spec.shapeshifter_3_2
                            ; Lose_life (Controller, Const 3)
                            ] )
                      ]
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Blind Obedience"
      ~extra_keywords:[ Extort ]
      ~statics:
        [ Entry
            (Tapped
               (And
                  [ Controlled_by Opponent; Or [ Has_type Artifact; Has_type Creature ] ]))
        ]
  ; base_def
      ~coverage:Full
      "Bloodchief Ascension"
      ~triggers:
        [ trig
            ~label:"Bloodchief quest counter"
            ~condition:Opp_lost_at_least_2_life_this_turn
            (Trigger_event.Step_begins (End_step, Any))
            (Core (May (add_counters Quest (Const 1))))
        ; trig
            ~label:"Bloodchief drain 2"
            ~condition:(Self_has_at_least_counters (Quest, 3))
            (Trigger_event.Graveyard_move (`Entering, Opponent, Any))
            (Core
               (May
                  (Sequence
                     [ Lose_life (Each Affected_player, Const 2)
                     ; Gain_life (Controller, Previous_count)
                     ])))
        ]
  ; base_def
      ~coverage:Full
      "Curiosity"
      ~subtypes:[ Aura ]
      ~spell:(Permanent_aura { enchant = `Creature Object_filter.Any })
      ~triggers:
        [ trig
            ~label:"Curiosity draw"
            (Trigger_event.damage Attached_to_source (Player Opponent))
            (Core (May (Draw (Controller, Const 1))))
        ]
  ; base_def
      ~coverage:Full
      "Darksteel Mutation"
      ~subtypes:[ Aura ]
      ~spell:(Permanent_aura { enchant = `Creature Object_filter.Any })
      ~statics:
        [ grant
            Attached_to_source
            [ Set_types_and_subtypes
                { types = [ Artifact; Creature ]; subtypes = [ Creature_type "Insect" ] }
            ; Remove_all_abilities
            ; Add_keyword Indestructible
            ; Set_base_pt (Const 0, Const 1)
            ]
        ]
  ; base_def
      ~coverage:Full
      "Descent into Avernus"
      ~triggers:
        [ trig
            ~label:"Descent into Avernus"
            (Trigger_event.Step_begins (Upkeep, You))
            (Core
               (Sequence
                  [ add_counters Descent (Const 2)
                  ; create_token
                      ~who:(Each Any)
                      ~count:(Source_counters Descent)
                      Token_spec.treasure
                  ; damage_each ~players:(Each Any) (Source_counters Descent)
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Dictate of Kruphix"
      ~extra_keywords:[ Flash ]
      ~triggers:
        [ trig
            ~label:"Dictate of Kruphix draw"
            (Trigger_event.Step_begins (Draw, Any))
            (Core (Draw (Each Affected_player, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Exquisite Blood"
      ~triggers:
        [ trig
            ~label:"Exquisite Blood gain"
            (Trigger_event.Life_change (Opponent, `Lose))
            (Core (Gain_life (Controller, Trigger_amount)))
        ]
  ; base_def
      ~coverage:Full
      "Font of Agonies"
      ~triggers:
        [ trig
            ~label:"Font of Agonies blood counters"
            (Trigger_event.Life_change (You, `Pay))
            (Core (add_counters Blood Trigger_amount))
        ]
      ~activated:
        [ act
            ~label:"Remove 4 blood counters: Destroy creature"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:1 [ B ]
              ; remove_counters = Some (Blood, 4)
              }
            (Core (destroy (`Creature Object_filter.Any)))
        ]
  ; base_def
      ~coverage:Full
      "Courser of Kruphix"
      ~subtypes:[ Creature_type "Centaur" ]
      ~statics:
        [ Look_at_library_top { public = true }
        ; Play_from_top
            { cond = Always; filter = Has_type Land; lands = true; pay_life = false }
        ]
      ~triggers:
        [ trig
            ~label:"Courser of Kruphix — landfall"
            (Trigger_event.enters ~controller:You (Has_type Land))
            (Core (Gain_life (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Future Sight"
      ~statics:
        [ Look_at_library_top { public = true }
        ; Play_from_top { cond = Always; filter = Any; lands = true; pay_life = false }
        ]
  ; base_def
      ~coverage:Full
      "Ghostly Prison"
      ~statics:[ Attack_tax { amount = Const 2; planeswalkers = false } ]
  ; base_def
      ~coverage:Full
      "Grasp of Fate"
      ~triggers:
        [ trig
            ~label:"Grasp of Fate ETB exile"
            (Trigger_event.enters Self)
            (Special Grasp_of_fate_etb)
        ]
  ; base_def
      ~coverage:Full
      "Greed"
      ~activated:
        [ act
            ~label:"Pay B + 2 life: Draw"
            ~cost:{ Activation_cost.empty with mana = mc [ B ]; pay_life = 2 }
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Imprisoned in the Moon"
      ~subtypes:[ Aura ]
      ~spell:
        (Permanent_aura
           { enchant =
               `Permanent
                 (Object_filter.Or [ Has_type Creature; Has_type Land; Planeswalker ])
           })
      ~statics:
        [ grant
            Attached_to_source
            [ Set_types_and_subtypes { types = [ Land ]; subtypes = [] }
            ; Set_colors []
            ; Remove_all_abilities
            ; Grant_ability (Tap_for_mana Colorless)
            ]
        ]
  ; base_def
      ~coverage:Full
      "Lunar Convocation"
      ~triggers:
        [ trig
            ~label:"Lunar Convocation end step"
            ~condition:Controller_gained_life
            (Trigger_event.Step_begins (End_step, You))
            (Core (Lose_life (Each Opponent, Const 1)))
        ; trig
            ~label:"Lunar Convocation Bat"
            ~condition:Controller_gained_and_lost_life
            (Trigger_event.Step_begins (End_step, You))
            (Core (create_token Token_spec.bat_1_1_flying))
        ]
      ~activated:
        [ act
            ~label:"Pay 1B + 2 life: Draw"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [ B ]; pay_life = 2 }
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Oath of Lieges"
      ~triggers:
        [ trig
            ~label:"Oath of Lieges land fetch"
            (Trigger_event.Step_begins (Upkeep, Any))
            (Special Oath_land)
        ]
  ; base_def
      ~coverage:Full
      "Ophidian Eye"
      ~extra_keywords:[ Flash ]
      ~subtypes:[ Aura ]
      ~spell:(Permanent_aura { enchant = `Creature Object_filter.Any })
      ~triggers:
        [ trig
            ~label:"Ophidian Eye draw"
            (Trigger_event.damage Attached_to_source (Player Opponent))
            (Core (May (Draw (Controller, Const 1))))
        ]
  ; base_def
      ~coverage:Full
      "Phyrexian Reclamation"
      ~activated:
        [ act
            ~label:"Return creature from GY"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [ B ]; pay_life = 2 }
            (Core
               (Move_object
                  (From_graveyard
                     (`Own_gy_permanent (Object_filter.Has_type Creature), `Hand))))
        ]
  ; base_def
      ~coverage:Full
      "Polluted Bonds"
      (* CR 609.3. The gain is independent of whether the opponent can lose life. *)
      ~triggers:
        [ trig
            ~label:"Polluted Bonds drain 2"
            (Trigger_event.enters ~controller:Opponent (Has_type Land))
            (Core
               (Sequence
                  [ Lose_life (Each Affected_player, Const 2)
                  ; Gain_life (Controller, Const 2)
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Propaganda"
      ~statics:[ Attack_tax { amount = Const 2; planeswalkers = false } ]
  ; base_def
      ~coverage:Full
      "Repercussion"
      ~triggers:
        [ trig
            ~label:"Repercussion redirect"
            (Trigger_event.damage_received Any)
            (Core (Deal_damage (Event_controller, Trigger_amount)))
        ]
  ; base_def
      ~coverage:Full
      "Sanguine Bond"
      ~triggers:
        [ trig
            ~label:"Sanguine Bond drain"
            (Trigger_event.Life_change (You, `Gain))
            (Core (Lose_life (Target (`Player Player_rel.Opponent), Trigger_amount)))
        ]
  ; base_def
      ~coverage:Full
      "Sigil of Sleep"
      ~subtypes:[ Aura ]
      ~spell:(Permanent_aura { enchant = `Creature Object_filter.Any })
      ~triggers:
        [ trig
            ~label:"Sigil of Sleep bounce"
            (Trigger_event.damage Attached_to_source (Affected Any))
            (Core (Move_object (Bounce (`Creature (Controlled_by Affected_player)))))
        ]
  ; base_def
      ~coverage:Full
      "Smothering Tithe"
      ~triggers:
        [ trig
            ~label:"Smothering Tithe"
            ~optional_payment:(Affected_player_may_pay_to_prevent 2)
            (Trigger_event.Draw_card (Opponent, None))
            (Core (create_token Token_spec.treasure))
        ]
  ; base_def
      ~coverage:Full
      "Sphere of Safety"
      ~statics:
        [ Attack_tax
            { amount = Count_objects (And [ Has_type Enchantment; Controlled_by You ])
            ; planeswalkers = true
            }
        ]
  ; base_def
      ~coverage:Full
      "Struggle for Project Purity"
      ~statics:[ Entry (Choose [ "Brotherhood"; "Enclave" ]) ]
      ~triggers:
        [ trig
            ~label:"Struggle for Project Purity Brotherhood"
            ~condition:(Chosen_mode 0)
            (Trigger_event.Step_begins (Upkeep, You))
            (Core
               (Sequence
                  [ Draw (Each Opponent, Const 1); Draw (Controller, Previous_count) ]))
        ; trig
            ~label:"Enclave"
            ~condition:(Chosen_mode 1)
            (Trigger_event.attacks ~player:Opponent ~defending:You ())
            (Core
               (Counters
                  (On_player (Each Affected_player, `Rad), Scale (2, Trigger_amount))))
        ]
  ; base_def
      ~coverage:Full
      "Trouble in Pairs"
      ~statics:[ Skip_opp_extra_turns ]
      ~triggers:
        [ trig
            ~label:"Trouble in Pairs (2nd draw)"
            (Trigger_event.Draw_card (Opponent, Some 2))
            (Core (Draw (Controller, Const 1)))
        ; trig
            ~label:"Trouble in Pairs (2nd spell)"
            (Trigger_event.cast ~caster:Opponent ~nth_this_turn:2 Any)
            (Core (Draw (Controller, Const 1)))
        ; trig
            ~label:"Trouble in Pairs (2+ attackers)"
            (Trigger_event.attacks ~player:Opponent ~defending:You ~minimum:2 ())
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Unstoppable Plan"
      ~triggers:
        [ trig
            ~label:"Unstoppable Plan untap"
            (Trigger_event.Step_begins (End_step, You))
            (Core (untap (Matching (And [ Controlled_by You; Not (Has_type Land) ]))))
        ]
  ; base_def
      ~coverage:Full
      "Wound Reflection"
      ~triggers:
        [ trig
            ~label:"Wound Reflection"
            (Trigger_event.Step_begins (End_step, Any))
            (Core (Lose_life (Each Opponent, Recipient_life_lost_this_turn)))
        ]
    (* Classic CR Layer & Replacement test staples *)
  ; base_def
      ~coverage:Full
      "Blood Moon"
      ~statics:[ grant (And [ Has_type Land; Not Basic ]) [ Become_basic_land Mountain ] ]
  ; base_def
      ~coverage:Full
      "Magus of the Moon"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~statics:[ grant (And [ Has_type Land; Not Basic ]) [ Become_basic_land Mountain ] ]
  ; base_def
      ~coverage:Full
      "Urborg, Tomb of Yawgmoth"
      ~statics:[ grant (Has_type Land) [ Add_basic_land_type Swamp ] ]
  ; base_def
      ~coverage:Full
      "Humility"
      ~statics:
        [ grant
            (Has_type Creature)
            [ Remove_all_abilities; Set_base_pt (Const 1, Const 1) ]
        ]
  ; base_def
      ~coverage:Full
      "Dress Down"
      ~extra_keywords:[ Flash ]
      ~statics:[ grant (Has_type Creature) [ Remove_all_abilities ] ]
      ~triggers:
        [ trig
            ~label:"Dress Down — draw"
            (Trigger_event.enters Self)
            (Core (Draw (Controller, Const 1)))
        ; trig
            ~label:"Dress Down — sacrifice"
            (Trigger_event.Step_begins (End_step, Any))
            (Core (Move_object (Source (`Battlefield, `Sacrifice))))
        ]
  ; base_def
      ~coverage:Full
      "Rest in Peace"
      ~statics:[ Replace_graveyard_with_exile ]
      ~triggers:
        [ trig
            ~label:"Rest in Peace exile all graveyards"
            (Trigger_event.enters Self)
            (Core (move_matching ~from_zone:(`Graveyards (Each Any)) Any Exile))
        ]
  ; base_def
      ~coverage:Full
      "Boomerang"
      ~spell:(resolves (Move_object (Bounce (`Permanent Object_filter.Any))))
  ]
;;

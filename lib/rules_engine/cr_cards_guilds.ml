open! Core
open Quadrille_protocol
open Cr_types
open Cr_dsl_types

let defs : Card_def.t list =
  let open Card.Color in
  let card = base_def ~coverage:Full in
  let creature
    ?extra_keywords
    ?triggers
    ?activated
    ?statics
    ?mana_abilities
    ?mana_cost_override
    name
    types
    =
    card
      name
      ?extra_keywords
      ?triggers
      ?activated
      ?statics
      ?mana_abilities
      ?mana_cost_override
      ~subtypes:(List.map types ~f:(fun t -> Subtype.Creature_type t))
  in
  let token ?(keywords = []) name colors size : Token_spec.t =
    { Token_spec.soldier_1_1_tapped with
      name = name ^ " Token"
    ; tapped = false
    ; colors
    ; keywords
    ; subtypes =
        String.split name ~on:' ' |> List.map ~f:(fun s -> Subtype.Creature_type s)
    ; power = Some size
    ; toughness = Some size
    }
  in
  let make count token : Core_effect.t = create_token ~count:(Const count) token in
  let soldiers n = make n (token "Soldier" [ W ] 1) in
  let goblins n = make n (token "Goblin" [ R ] 1) in
  let zombies n = make n (token "Zombie" [ B ] 2) in
  let saproling = make 1 (token "Saproling" [ G ] 1) in
  let pump power toughness : Core_effect.t =
    this_turn
      (Matching (And [ Has_type Creature; Controlled_by You ]))
      [ Modify_pt (Const power, Const toughness) ]
  in
  let lord ?(other_only = false) ?subtype ?(opp_only = false) power toughness keywords
    : Static_def.t
    =
    let filter =
      Object_filter.And
        ([ Object_filter.Has_type Creature
         ; Controlled_by (if opp_only then Opponent else You)
         ]
         @ (if other_only then [ Object_filter.Not Self ] else [])
         @ Option.to_list (Option.map subtype ~f:(fun ty -> Object_filter.Has_subtype ty))
        )
    in
    let mods = List.map keywords ~f:(fun kw -> Static_mod.Add_keyword kw) in
    let mods =
      if Int.equal power 0 && Int.equal toughness 0
      then mods
      else Static_mod.Modify_pt (Const power, Const toughness) :: mods
    in
    grant filter mods
  in
  let haste = lord 0 0 [ Haste ] in
  let other_trample = lord ~other_only:true 0 0 [ Trample ] in
  let attack =
    trig
      ~label:"Battle cry"
      (Trigger_event.attacks ~attacker:Self ())
      (Core
         (this_turn
            (Matching (And [ Has_type Creature; Controlled_by You; Attacking; Not Self ]))
            [ Modify_pt (Const 1, Const 0) ]))
  in
  let destroy_all : Core_effect.t =
    move_matching (Has_type Creature) (Destroy { cant_regenerate = false })
  in
  let land_search : Core_effect.t =
    search_and_reveal ~tapped:true ~to_zone:Battlefield (And [ Has_type Land; Basic ])
  in
  let forest_search : Core_effect.t =
    search_and_reveal
      ~to_zone:Battlefield
      (And [ Has_type Land; Has_basic_land_type Forest ])
  in
  let sac_self ?(mana = Cr_mana_cost.zero) label eff =
    act ~label ~cost:{ Activation_cost.empty with mana; sacrifice_self = true } eff
  in
  let sac_creature ?(mana = Cr_mana_cost.zero) label eff =
    act ~label ~cost:{ Activation_cost.empty with mana; sacrifice_creatures = 1 } eff
  in
  let edict : Core_effect.t =
    Sacrifice_choice { who = Each Opponent; filter = Has_type Creature; count = Const 1 }
  in
  let cutthroat =
    trig
      ~label:"Each opponent loses 1, gain 1"
      (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You ]))
      (Core
         (Sequence [ Lose_life (Each Opponent, Const 1); Gain_life (Controller, Const 1) ]))
  in
  let firebreathing =
    act
      ~label:"{R}: +1/+0"
      ~cost:{ Activation_cost.empty with mana = mc [ R ] }
      (Core (this_turn (Matching Self) [ Modify_pt (Const 1, Const 0) ]))
  in
  [ (* Commanders *)
    base_def
      ~coverage:Full
      "Grand Arbiter Augustin IV"
      ~subtypes:[ Creature_type "Human"; Creature_type "Advisor" ]
      ~statics:
        [ Cost_modifier { filter = Has_color W; delta = Const (-1); applies_to = You }
        ; Cost_modifier { filter = Has_color U; delta = Const (-1); applies_to = You }
        ; Cost_modifier { filter = Any; delta = Const 1; applies_to = Opponent }
        ]
  ; base_def
      ~coverage:Full
      "Aurelia, the Warleader"
      ~subtypes:[ Creature_type "Angel" ]
      ~extra_keywords:[ Flying; Vigilance; Haste ]
      ~triggers:
        [ trig
            ~label:"Aurelia — untap and add a combat"
            (Trigger_event.attacks ~attacker:Self ~first_time:true ())
            (Core
               (Sequence
                  [ untap (Matching (And [ Has_type Creature; Controlled_by You ]))
                  ; Extra `Combat
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Meren of Clan Nel Toth"
      ~subtypes:[ Creature_type "Human"; Creature_type "Shaman" ]
      ~triggers:
        [ trig
            ~label:"Meren — gain experience"
            (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You; Not Self ]))
            (Core (Counters (On_player (Controller, `Experience), Const 1)))
        ; trig
            ~label:"Meren — return a creature"
            (Trigger_event.Step_begins (End_step, You))
            (Core
               (If
                  { cond =
                      Graveyard_target_matches
                        ( `Own_gy_permanent (Has_type Creature)
                        , Mana_value (Le, Experience_counters) )
                  ; then_ =
                      Move_object
                        (Reanimate
                           { target = `Own_gy_permanent (Has_type Creature)
                           ; tapped = false
                           })
                  ; else_ =
                      Move_object
                        (From_graveyard (`Own_gy_permanent (Has_type Creature), `Hand))
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Ruric Thar, the Unbowed"
      ~subtypes:[ Creature_type "Ogre"; Creature_type "Warrior" ]
      ~extra_keywords:[ Reach; Vigilance ]
      ~statics:[ Combat_requirement `Attack ]
      ~triggers:
        [ trig
            ~label:"Ruric Thar — 6 damage to caster"
            (Trigger_event.cast ~caster:Any (Not (Has_type Creature)))
            (Core (Deal_damage (Affected_player, Const 6)))
        ]
    (* Mana bases *)
  ; shock_land "Overgrown Tomb" Swamp Forest
  ; shock_land "Stomping Ground" Mountain Forest
  ; bond_land "Undergrowth Stadium" B G
  ; bond_land "Spire Garden" R G
  ; check_land "Woodland Cemetery" Swamp Forest
  ; check_land "Rootbound Crag" Mountain Forest
  ; pain_land "Llanowar Wastes" B G
  ; pain_land "Karplusan Forest" R G
  ; slow_land "Deathcap Glade" B G
  ; slow_land "Rockfall Vale" R G
  ; filter_land "Twilight Mire" B G
  ; filter_land "Fire-Lit Thicket" R G
  ; fetch_land "Flooded Strand" Plains Island
  ; fetch_land "Arid Mesa" Mountain Plains
  ; fetch_land "Verdant Catacombs" Swamp Forest
  ; fetch_land "Wooded Foothills" Mountain Forest
  ; surveil_land "Meticulous Archive" Plains Island
  ; surveil_land "Elegant Parlor" Mountain Plains
  ; surveil_land "Underground Mortuary" Swamp Forest
  ; surveil_land "Commercial District" Mountain Forest
  ; horizon_land "Sunbaked Canyon" R W
  ; horizon_land "Nurturing Peatland" B G
  ; signet_artifact "Azorius Signet" W U
  ; signet_artifact "Boros Signet" R W (* Control, card advantage and interaction *)
  ; creature
      "Wall of Omens"
      [ "Wall" ]
      ~extra_keywords:[ Defender ]
      ~triggers:
        [ trig
            ~label:"Wall of Omens — draw"
            (Trigger_event.enters Self)
            (Core (Draw (Controller, Const 1)))
        ]
  ; card
      "Rhystic Study"
      ~triggers:
        [ trig
            ~label:"Rhystic Study"
            ~optional_payment:(Affected_player_may_pay_to_prevent 1)
            (Trigger_event.cast ~caster:Opponent Any)
            (Core (May (Draw (Controller, Const 1))))
        ]
  ; card
      "Sphinx's Revelation"
      ~mana_cost_override:(mc ~x_count:1 [ W; U; U ])
      ~spell:(resolves (Sequence [ Gain_life (Controller, X); Draw (Controller, X) ]))
  ; card
      "Dovin's Veto"
      ~statics:[ Cant_be_countered Self ]
      ~spell:(resolves (counter (`Spell (Object_filter.Not (Has_type Creature)))))
  ; card
      "Absorb"
      ~spell:
        (resolves
           (Sequence
              [ counter (`Spell Object_filter.Any); Gain_life (Controller, Const 3) ]))
  ; card
      "Supreme Verdict"
      ~statics:[ Cant_be_countered Self ]
      ~spell:(resolves destroy_all)
  ; creature
      "Windborn Muse"
      [ "Spirit" ]
      ~extra_keywords:[ Flying ]
      ~statics:[ Attack_tax { amount = Const 2; planeswalkers = false } ]
  ; creature
      "Cloudblazer"
      [ "Human"; "Scout" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Cloudblazer"
            (Trigger_event.enters Self)
            (Core
               (Sequence [ Gain_life (Controller, Const 2); Draw (Controller, Const 2) ]))
        ]
  ; creature
      "Azorius Skyguard"
      [ "Human"; "Knight" ]
      ~extra_keywords:[ Flying; First_strike ]
      ~statics:[ lord ~opp_only:true (-1) 0 [] ]
  ; creature
      "Drogskol Reaver"
      [ "Spirit" ]
      ~extra_keywords:[ Flying; Double_strike; Lifelink ]
      ~triggers:
        [ trig
            ~label:"Drogskol Reaver — draw"
            (Trigger_event.Life_change (You, `Gain))
            (Core (Draw (Controller, Const 1)))
        ]
    (* Combat, tokens and anthems *)
  ; card
      "Skullclamp"
      ~subtypes:[ Equipment ]
      ~statics:[ grant Attached_to_source [ Modify_pt (Const 1, Const (-1)) ] ]
      ~activated:
        [ act
            ~label:"Equip {1}"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 [] }
            ~timing:Sorcery_speed
            (Core (Attach_self `Equip))
        ]
      ~triggers:
        [ trig
            ~label:"Skullclamp — draw two"
            (Trigger_event.Dies (And [ Has_type Creature; Attached_to_source ]))
            (Core (Draw (Controller, Const 2)))
        ]
  ; creature
      "Welcoming Vampire"
      [ "Vampire" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Welcoming Vampire — draw"
            ~once_per_turn:true
            (Trigger_event.enters
               ~controller:You
               (And [ Has_type Creature; Not Self; Power (Le, Const 2) ]))
            (Core (Draw (Controller, Const 1)))
        ]
  ; creature
      "Aurelia, the Law Above"
      [ "Angel" ]
      ~extra_keywords:[ Flying; Vigilance; Haste ]
      ~triggers:
        [ trig
            ~label:"Aurelia — draw"
            (Trigger_event.attacks ~minimum:3 ())
            (Core (Draw (Controller, Const 1)))
        ; trig
            ~label:"Aurelia — damage and gain life"
            (Trigger_event.attacks ~minimum:5 ())
            (Core
               (Sequence
                  [ damage_each ~players:(Each Opponent) (Const 3)
                  ; Gain_life (Controller, Const 3)
                  ]))
        ]
  ; card
      "Rip Apart"
      ~spell:
        (resolves
           (Modal
              { presentation = `Printed
              ; header = "Rip Apart"
              ; min_choices = 1
              ; max_choices = 1
              ; modes =
                  [ ( "Deal 3 damage"
                    , Deal_damage
                        (Target (`Damageable_permanent Object_filter.Any), Const 3) )
                  ; ( "Destroy an artifact or enchantment"
                    , destroy
                        (`Permanent
                          (Object_filter.Or [ Has_type Artifact; Has_type Enchantment ]))
                    )
                  ]
              }))
  ; card
      "Hour of Reckoning"
      ~extra_keywords:[ Convoke ]
      ~spell:
        (resolves
           (move_matching
              (And [ Has_type Creature; Not Token ])
              (Destroy { cant_regenerate = false })))
  ; card "Raise the Alarm" ~spell:(resolves (soldiers 2))
  ; creature
      "Resolute Reinforcements"
      [ "Human"; "Soldier" ]
      ~extra_keywords:[ Flash ]
      ~triggers:
        [ trig ~label:"Create a Soldier" (Trigger_event.enters Self) (Core (soldiers 1)) ]
  ; creature
      "Goblin Instigator"
      [ "Goblin"; "Rogue" ]
      ~triggers:
        [ trig ~label:"Create a Goblin" (Trigger_event.enters Self) (Core (goblins 1)) ]
  ; card "Dragon Fodder" ~spell:(resolves (goblins 2))
  ; card "Krenko's Command" ~spell:(resolves (goblins 2))
  ; card "Hordeling Outburst" ~spell:(resolves (goblins 3))
  ; card "Captain's Call" ~spell:(resolves (soldiers 3))
  ; card
      "Heroic Reinforcements"
      ~spell:
        (resolves
           (Sequence
              [ soldiers 2
              ; pump 1 1
              ; this_turn
                  (Matching (And [ Has_type Creature; Controlled_by You ]))
                  [ Add_keyword Haste ]
              ]))
  ; creature
      "Captain of the Watch"
      [ "Human"; "Soldier" ]
      ~extra_keywords:[ Vigilance ]
      ~statics:
        [ lord ~other_only:true ~subtype:(Creature_type "Soldier") 1 1 [ Vigilance ] ]
      ~triggers:
        [ trig
            ~label:"Create three Soldiers"
            (Trigger_event.enters Self)
            (Core (soldiers 3))
        ]
  ; card
      "Secure the Wastes"
      ~mana_cost_override:(mc ~x_count:1 [ W ])
      ~spell:(resolves (create_token ~count:X (token "Warrior" [ W ] 1)))
  ; creature
      "Swiftblade Vindicator"
      [ "Human"; "Soldier" ]
      ~extra_keywords:[ Double_strike; Vigilance; Trample ]
  ; creature "Boros Swiftblade" [ "Human"; "Soldier" ] ~extra_keywords:[ Double_strike ]
  ; creature "Accorder Paladin" [ "Human"; "Knight" ] ~triggers:[ attack ]
  ; creature "Goblin Wardriver" [ "Goblin"; "Warrior" ] ~triggers:[ attack ]
  ; creature "Honored Crop-Captain" [ "Human"; "Warrior" ] ~triggers:[ attack ]
  ; creature
      "Tajic, Blade of the Legion"
      [ "Human"; "Soldier" ]
      ~extra_keywords:[ Indestructible ]
      ~triggers:
        [ trig
            ~label:"Tajic — battalion"
            (Trigger_event.attacks ~attacker:Self ~minimum:3 ())
            (Core (this_turn (Matching Self) [ Modify_pt (Const 5, Const 5) ]))
        ]
  ; creature
      "Goldnight Commander"
      [ "Human"; "Cleric"; "Soldier" ]
      ~triggers:
        [ trig
            ~label:"Goldnight Commander"
            (Trigger_event.enters ~controller:You (And [ Has_type Creature; Not Self ]))
            (Core (pump 1 1))
        ]
  ; card
      "Impact Tremors"
      ~triggers:
        [ trig
            ~label:"Impact Tremors"
            (Trigger_event.enters ~controller:You (Has_type Creature))
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; creature
      "Witty Roastmaster"
      [ "Devil"; "Citizen" ]
      ~triggers:
        [ trig
            ~label:"Witty Roastmaster"
            (Trigger_event.enters ~controller:You (And [ Has_type Creature; Not Self ]))
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; card
      "Warleader's Call"
      ~statics:[ lord 1 1 [] ]
      ~triggers:
        [ trig
            ~label:"Warleader's Call"
            (Trigger_event.enters ~controller:You (Has_type Creature))
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; card "Glorious Anthem" ~statics:[ lord 1 1 [] ]
  ; card "Fervor" ~statics:[ haste ]
  ; card
      "Rally the Peasants"
      ~alt_costs:[ Flashback (mc ~generic:2 [ R ]) ]
      ~spell:(resolves (pump 2 0))
  ; card "True Conviction" ~statics:[ lord 0 0 [ Double_strike; Lifelink ] ]
  ; card
      "Assemble the Legion"
      ~triggers:
        [ trig
            ~label:"Assemble the Legion"
            (Trigger_event.Step_begins (Upkeep, You))
            (Core
               (Sequence
                  [ add_counters (Generic "Muster") (Const 1)
                  ; create_token
                      ~count:(Source_counters (Generic "Muster"))
                      { Token_spec.soldier_1_1_tapped with
                        tapped = false
                      ; colors = [ R; W ]
                      ; keywords = [ Haste ]
                      }
                  ]))
        ]
  ; card
      "Cathars' Crusade"
      ~triggers:
        [ trig
            ~label:"Cathars' Crusade"
            (Trigger_event.enters ~controller:You (Has_type Creature))
            (Core
               (add_counters
                  ~target:(Matching (And [ Has_type Creature; Controlled_by You ]))
                  Plus_one
                  (Const 1)))
        ]
  ; card
      "Make a Stand"
      ~spell:
        (resolves
           (Sequence
              [ pump 1 0
              ; this_turn
                  (Matching (And [ Has_type Creature; Controlled_by You ]))
                  [ Add_keyword Indestructible ]
              ]))
    (* Ramp, landfall and card draw *)
  ; creature
      "Solemn Simulacrum"
      [ "Golem" ]
      ~triggers:
        [ trig
            ~label:"Solemn Simulacrum — find a basic"
            (Trigger_event.enters Self)
            (Core (May land_search))
        ; trig
            ~label:"Solemn Simulacrum — draw"
            (Trigger_event.Dies Self)
            (Core (May (Draw (Controller, Const 1))))
        ]
  ; creature
      "Birds of Paradise"
      [ "Bird" ]
      ~extra_keywords:[ Flying ]
      ~mana_abilities:[ Any_color ]
  ; creature "Llanowar Elves" [ "Elf"; "Druid" ] ~mana_abilities:[ Simple_colors [ G ] ]
  ; creature "Elvish Mystic" [ "Elf"; "Druid" ] ~mana_abilities:[ Simple_colors [ G ] ]
  ; creature "Fyndhorn Elves" [ "Elf"; "Druid" ] ~mana_abilities:[ Simple_colors [ G ] ]
  ; creature
      "Llanowar Tribe"
      [ "Elf"; "Druid" ]
      ~mana_abilities:
        [ Colored_amount
            { colors = [ G ]
            ; amount = 3
            ; any_color = false
            ; life_cost = 0
            ; sacrifice_self = false
            }
        ]
  ; creature
      "Skull Prophet"
      [ "Human"; "Druid" ]
      ~mana_abilities:[ Simple_colors [ B; G ] ]
      ~activated:
        [ act
            ~label:"Mill two"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core (Mill (Controller, Const 2)))
        ]
  ; creature
      "Zhur-Taa Druid"
      [ "Human"; "Druid" ]
      ~mana_abilities:[ Simple_colors [ G ] ]
      ~triggers:
        [ trig
            ~label:"Zhur-Taa Druid"
            (Trigger_event.Tap_change (`For_mana, Self))
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; creature
      "Sakura-Tribe Elder"
      [ "Snake"; "Shaman" ]
      ~activated:[ sac_self "Find a basic land" (Core land_search) ]
  ; creature
      "Dawntreader Elk"
      [ "Elk" ]
      ~activated:[ sac_self ~mana:(mc [ G ]) "Find a basic land" (Core land_search) ]
  ; creature
      "Wood Elves"
      [ "Elf"; "Scout" ]
      ~triggers:
        [ trig
            ~label:"Wood Elves — find a Forest"
            (Trigger_event.enters Self)
            (Core forest_search)
        ]
  ; creature
      "Farhaven Elf"
      [ "Elf"; "Druid" ]
      ~triggers:
        [ trig
            ~label:"Farhaven Elf — find a basic"
            (Trigger_event.enters Self)
            (Core (May land_search))
        ]
  ; creature
      "Llanowar Visionary"
      [ "Elf"; "Druid" ]
      ~mana_abilities:[ Simple_colors [ G ] ]
      ~triggers:
        [ trig
            ~label:"Llanowar Visionary — draw"
            (Trigger_event.enters Self)
            (Core (Draw (Controller, Const 1)))
        ]
  ; card "Nature's Lore" ~spell:(resolves forest_search)
  ; card "Three Visits" ~spell:(resolves forest_search)
  ; card
      "Skyshroud Claim"
      ~spell:
        (resolves
           (search_and_reveal
              ~count:2
              ~to_zone:Battlefield
              (And [ Has_type Land; Has_basic_land_type Forest ])))
  ; creature
      "Elvish Visionary"
      [ "Elf"; "Shaman" ]
      ~triggers:
        [ trig
            ~label:"Elvish Visionary — draw"
            (Trigger_event.enters Self)
            (Core (Draw (Controller, Const 1)))
        ]
  ; creature
      "Wall of Blossoms"
      [ "Plant"; "Wall" ]
      ~extra_keywords:[ Defender ]
      ~triggers:
        [ trig
            ~label:"Wall of Blossoms — draw"
            (Trigger_event.enters Self)
            (Core (Draw (Controller, Const 1)))
        ]
  ; card "Harmonize" ~spell:(resolves (Draw (Controller, Const 3)))
  ; creature
      "Beast Whisperer"
      [ "Elf"; "Druid" ]
      ~triggers:
        [ trig
            ~label:"Beast Whisperer — draw"
            (Trigger_event.cast (Has_type Creature))
            (Core (Draw (Controller, Const 1)))
        ]
  ; creature
      "Primordial Sage"
      [ "Spirit" ]
      ~triggers:
        [ trig
            ~label:"Primordial Sage — draw"
            (Trigger_event.cast (Has_type Creature))
            (Core (May (Draw (Controller, Const 1))))
        ]
  ; creature
      "Soul of the Harvest"
      [ "Elemental" ]
      ~extra_keywords:[ Trample ]
      ~triggers:
        [ trig
            ~label:"Soul of the Harvest"
            (Trigger_event.enters
               ~controller:You
               (And [ Has_type Creature; Not Self; Not Token ]))
            (Core (May (Draw (Controller, Const 1))))
        ]
  ; creature
      "Garruk's Packleader"
      [ "Beast" ]
      ~triggers:
        [ trig
            ~label:"Garruk's Packleader"
            (Trigger_event.enters
               ~controller:You
               (And [ Has_type Creature; Not Self; Power (Ge, Const 3) ]))
            (Core (May (Draw (Controller, Const 1))))
        ]
  ; card
      "Elemental Bond"
      ~triggers:
        [ trig
            ~label:"Elemental Bond"
            (Trigger_event.enters
               ~controller:You
               (And [ Has_type Creature; Power (Ge, Const 3) ]))
            (Core (Draw (Controller, Const 1)))
        ]
  ; card
      "Garruk's Uprising"
      ~statics:[ lord 0 0 [ Trample ] ]
      ~triggers:
        [ trig
            ~label:"Garruk's Uprising — enter"
            ~condition:Controller_controls_power_four_or_more
            (Trigger_event.enters Self)
            (Core (Draw (Controller, Const 1)))
        ; trig
            ~label:"Garruk's Uprising — draw"
            (Trigger_event.enters
               ~controller:You
               (And [ Has_type Creature; Power (Ge, Const 4) ]))
            (Core (Draw (Controller, Const 1)))
        ]
  ; creature
      "Rampaging Baloths"
      [ "Beast" ]
      ~extra_keywords:[ Trample ]
      ~triggers:
        [ trig
            ~label:"Rampaging Baloths — landfall"
            (Trigger_event.enters ~controller:You (Has_type Land))
            (Core (make 1 (token "Beast" [ G ] 4)))
        ]
    (* Sacrifice, death triggers and graveyard recursion *)
  ; creature
      "Viscera Seer"
      [ "Vampire"; "Wizard" ]
      ~activated:[ sac_creature "Scry 1" (Core (Look_at (Scry 1))) ]
  ; creature
      "Carrion Feeder"
      [ "Zombie" ]
      ~statics:[ grant Self [ Cant_block ] ]
      ~activated:
        [ sac_creature "Add a +1/+1 counter" (Core (add_counters Plus_one (Const 1))) ]
  ; creature
      "Bloodthrone Vampire"
      [ "Vampire" ]
      ~activated:
        [ sac_creature
            "Bloodthrone Vampire gets +2/+2"
            (Core (this_turn (Matching Self) [ Modify_pt (Const 2, Const 2) ]))
        ]
  ; card
      "Vampiric Rites"
      ~activated:
        [ sac_creature
            ~mana:(mc ~generic:1 [ B ])
            "Gain 1 life, draw"
            (Core
               (Sequence [ Gain_life (Controller, Const 1); Draw (Controller, Const 1) ]))
        ]
  ; card
      "Attrition"
      ~activated:
        [ sac_creature
            ~mana:(mc [ B ])
            "Destroy a nonblack creature"
            (Core (destroy (`Creature (Object_filter.Not (Has_color B)))))
        ]
  ; creature
      "Spore Frog"
      [ "Frog" ]
      ~activated:[ sac_self "Prevent combat damage" (Core (Prevent `All_combat)) ]
  ; creature
      "Blood Artist"
      [ "Vampire" ]
      ~triggers:
        [ trig
            ~label:"Blood Artist"
            (Trigger_event.Dies (Has_type Creature))
            (Core
               (Sequence
                  [ Lose_life (Target (`Player Player_rel.Any), Const 1)
                  ; Gain_life (Controller, Const 1)
                  ]))
        ]
  ; creature "Zulaport Cutthroat" [ "Human"; "Rogue"; "Ally" ] ~triggers:[ cutthroat ]
  ; card
      "Bastion of Remembrance"
      ~triggers:
        [ trig
            ~label:"Create a Human Soldier"
            (Trigger_event.enters Self)
            (Core (make 1 (token "Human Soldier" [ W ] 1)))
        ; cutthroat
        ]
  ; creature
      "Poison-Tip Archer"
      [ "Elf"; "Archer" ]
      ~extra_keywords:[ Reach; Deathtouch ]
      ~triggers:
        [ trig
            ~label:"Poison-Tip Archer"
            (Trigger_event.Dies (And [ Has_type Creature; Not Self ]))
            (Core (Lose_life (Each Opponent, Const 1)))
        ]
  ; creature
      "Kokusho, the Evening Star"
      [ "Dragon"; "Spirit" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Kokusho"
            (Trigger_event.Dies Self)
            (Core
               (Sequence
                  [ Lose_life (Each Opponent, Const 5)
                  ; Gain_life (Controller, Previous_count)
                  ]))
        ]
  ; card
      "Phyrexian Arena"
      ~triggers:
        [ trig
            ~label:"Phyrexian Arena"
            (Trigger_event.Step_begins (Upkeep, You))
            (Core
               (Sequence [ Draw (Controller, Const 1); Lose_life (Controller, Const 1) ]))
        ]
  ; card
      "Moldervine Reclamation"
      ~triggers:
        [ trig
            ~label:"Moldervine Reclamation"
            (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You ]))
            (Core
               (Sequence [ Gain_life (Controller, Const 1); Draw (Controller, Const 1) ]))
        ]
  ; card
      "Golgari Germination"
      ~triggers:
        [ trig
            ~label:"Golgari Germination"
            (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You; Not Token ]))
            (Core saproling)
        ]
  ; creature
      "Deathbloom Thallid"
      [ "Fungus" ]
      ~triggers:
        [ trig ~label:"Create a Saproling" (Trigger_event.Dies Self) (Core saproling) ]
  ; creature
      "Doomed Dissenter"
      [ "Human" ]
      ~triggers:
        [ trig ~label:"Create a Zombie" (Trigger_event.Dies Self) (Core (zombies 1)) ]
  ; creature
      "Feral Prowler"
      [ "Cat" ]
      ~triggers:
        [ trig
            ~label:"Feral Prowler — draw"
            (Trigger_event.Dies Self)
            (Core (Draw (Controller, Const 1)))
        ]
  ; creature
      "Stitcher's Supplier"
      [ "Zombie" ]
      ~triggers:
        [ trig
            ~label:"Stitcher's Supplier — enter"
            (Trigger_event.enters Self)
            (Core (Mill (Controller, Const 3)))
        ; trig
            ~label:"Stitcher's Supplier — die"
            (Trigger_event.Dies Self)
            (Core (Mill (Controller, Const 3)))
        ]
  ; creature
      "Mire Triton"
      [ "Zombie"; "Merfolk" ]
      ~extra_keywords:[ Deathtouch ]
      ~triggers:
        [ trig
            ~label:"Mire Triton"
            (Trigger_event.enters Self)
            (Core
               (Sequence [ Mill (Controller, Const 2); Gain_life (Controller, Const 2) ]))
        ]
  ; creature
      "Grave Titan"
      [ "Giant" ]
      ~extra_keywords:[ Deathtouch ]
      ~triggers:
        [ trig ~label:"Grave Titan — enter" (Trigger_event.enters Self) (Core (zombies 2))
        ; trig
            ~label:"Grave Titan — attack"
            (Trigger_event.attacks ~attacker:Self ())
            (Core (zombies 2))
        ]
  ; creature
      "Fleshbag Marauder"
      [ "Zombie"; "Warrior" ]
      ~triggers:
        [ trig
            ~label:"Fleshbag Marauder"
            (Trigger_event.enters Self)
            (Core
               (Sacrifice_choice
                  { who = Each Any; filter = Has_type Creature; count = Const 1 }))
        ]
  ; creature
      "Merciless Executioner"
      [ "Orc"; "Warrior" ]
      ~triggers:
        [ trig
            ~label:"Merciless Executioner"
            (Trigger_event.enters Self)
            (Core
               (Sacrifice_choice
                  { who = Each Any; filter = Has_type Creature; count = Const 1 }))
        ]
  ; card
      "Grave Pact"
      ~triggers:
        [ trig
            ~label:"Grave Pact"
            (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You ]))
            (Core edict)
        ]
  ; card
      "Dictate of Erebos"
      ~extra_keywords:[ Flash ]
      ~triggers:
        [ trig
            ~label:"Dictate of Erebos"
            (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You ]))
            (Core edict)
        ]
  ; creature
      "Butcher of Malakir"
      [ "Vampire"; "Warrior" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Butcher of Malakir"
            (Trigger_event.Dies (And [ Has_type Creature; Controlled_by You ]))
            (Core edict)
        ]
  ; card
      "Regrowth"
      ~spell:
        (resolves (Move_object (From_graveyard (`Own_gy_card Object_filter.Any, `Hand))))
  ; creature
      "Eternal Witness"
      [ "Human"; "Shaman" ]
      ~triggers:
        [ trig
            ~label:"Eternal Witness"
            (Trigger_event.enters Self)
            (Core
               (May (Move_object (From_graveyard (`Own_gy_card Object_filter.Any, `Hand)))))
        ]
  ; creature
      "Gravedigger"
      [ "Zombie" ]
      ~triggers:
        [ trig
            ~label:"Gravedigger"
            (Trigger_event.enters Self)
            (Core
               (May
                  (Move_object
                     (From_graveyard
                        (`Own_gy_permanent (Object_filter.Has_type Creature), `Hand)))))
        ]
  ; card
      "Reanimate"
      ~spell:
        (resolves
           (Sequence
              [ Move_object
                  (Reanimate
                     { target = `Gy_permanent (Object_filter.Has_type Creature)
                     ; tapped = false
                     })
              ; Lose_life (Controller, Previous_mana_value)
              ]))
    (* Removal and protection *)
  ; card
      "Lightning Bolt"
      ~spell:
        (resolves
           (Deal_damage (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 3)))
  ; card
      "Beast Within"
      ~spell:
        (resolves
           (Sequence
              [ destroy (`Permanent Object_filter.Any)
              ; create_token ~who:Previous_controller (token "Beast" [ G ] 3)
              ]))
  ; card
      "Putrefy"
      ~spell:
        (resolves
           (destroy
              ~cant_regenerate:true
              (`Permanent (Object_filter.Or [ Has_type Artifact; Has_type Creature ]))))
  ; card
      "Deathsprout"
      ~spell:(resolves (Sequence [ destroy (`Creature Object_filter.Any); land_search ]))
  ; card
      "Blasphemous Act"
      ~statics:
        [ Cost_modifier
            { filter = Self
            ; delta = Scale (-1, Count_objects (Has_type Creature))
            ; applies_to = You
            }
        ]
      ~spell:(resolves (damage_each ~objects:(Has_type Creature) (Const 13)))
  ; card
      "Heroic Intervention"
      ~spell:
        (resolves
           (this_turn
              (Matching (Controlled_by You))
              [ Add_keyword Hexproof; Add_keyword Indestructible ]))
  ; creature
      "Caustic Caterpillar"
      [ "Insect" ]
      ~activated:
        [ sac_self
            ~mana:(mc ~generic:1 [ G ])
            "Destroy an artifact or enchantment"
            (Core
               (destroy
                  (`Permanent
                    (Object_filter.Or [ Has_type Artifact; Has_type Enchantment ]))))
        ]
  ; creature
      "Thrashing Brontodon"
      [ "Dinosaur" ]
      ~activated:
        [ sac_self
            ~mana:(mc ~generic:1 [])
            "Destroy an artifact or enchantment"
            (Core
               (destroy
                  (`Permanent
                    (Object_filter.Or [ Has_type Artifact; Has_type Enchantment ]))))
        ]
  ; creature
      "Reclamation Sage"
      [ "Elf"; "Shaman" ]
      ~triggers:
        [ trig
            ~label:"Reclamation Sage"
            (Trigger_event.enters Self)
            (Core
               (May
                  (destroy
                     (`Permanent
                       (Object_filter.Or [ Has_type Artifact; Has_type Enchantment ])))))
        ]
  ; creature
      "Ravenous Chupacabra"
      [ "Beast"; "Horror" ]
      ~triggers:
        [ trig
            ~label:"Ravenous Chupacabra"
            (Trigger_event.enters Self)
            (Core (destroy (`Creature (Object_filter.Controlled_by Opponent))))
        ]
  ; creature
      "Flametongue Kavu"
      [ "Kavu" ]
      ~triggers:
        [ trig
            ~label:"Flametongue Kavu"
            (Trigger_event.enters Self)
            (Core (Deal_damage (Target (`Creature Object_filter.Any), Const 4)))
        ]
  ; creature
      "Tyrant of Kher Ridges"
      [ "Dragon" ]
      ~extra_keywords:[ Flying ]
      ~activated:[ firebreathing ]
      ~triggers:
        [ trig
            ~label:"Tyrant of Kher Ridges"
            (Trigger_event.enters Self)
            (Core
               (Deal_damage
                  (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 4)))
        ]
    (* Large creatures, combat and finishers *)
  ; creature
      "Shivan Dragon"
      [ "Dragon" ]
      ~extra_keywords:[ Flying ]
      ~activated:[ firebreathing ]
  ; creature
      "Raging Regisaur"
      [ "Dinosaur" ]
      ~triggers:
        [ trig
            ~label:"Raging Regisaur"
            (Trigger_event.attacks ~attacker:Self ())
            (Core
               (Deal_damage
                  (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 1)))
        ]
  ; creature
      "Burning-Tree Emissary"
      [ "Human"; "Shaman" ]
      ~mana_cost_override:(mc ~hybrid:[ R, G; R, G ] [])
      ~triggers:
        [ trig
            ~label:"Burning-Tree Emissary"
            (Trigger_event.enters Self)
            (Core
               (Sequence
                  [ Add_mana
                      { mana = Fixed (Color R)
                      ; amount = Const 1
                      ; retention = Until_step_end
                      }
                  ; Add_mana
                      { mana = Fixed (Color G)
                      ; amount = Const 1
                      ; retention = Until_step_end
                      }
                  ]))
        ]
  ; creature
      "Rumbling Slum"
      [ "Elemental" ]
      ~triggers:
        [ trig
            ~label:"Rumbling Slum"
            (Trigger_event.Step_begins (Upkeep, You))
            (Core (damage_each ~players:(Each Any) (Const 1)))
        ]
  ; creature
      "Tuktuk Rubblefort"
      [ "Wall" ]
      ~extra_keywords:[ Defender; Reach ]
      ~statics:[ haste ]
  ; card
      "Fires of Yavimaya"
      ~statics:[ haste ]
      ~activated:
        [ sac_self
            "Give +2/+2"
            (Core
               (this_turn
                  (Target (`Creature Object_filter.Any))
                  [ Modify_pt (Const 2, Const 2) ]))
        ]
  ; creature "Garruk's Companion" [ "Beast" ] ~extra_keywords:[ Trample ]
  ; creature "Colossal Dreadmaw" [ "Dinosaur" ] ~extra_keywords:[ Trample ]
  ; creature
      "Giant Solifuge"
      [ "Insect" ]
      ~mana_cost_override:(mc ~generic:2 ~hybrid:[ R, G; R, G ] [])
      ~extra_keywords:[ Trample; Haste; Shroud ]
  ; creature "Plated Crusher" [ "Beast" ] ~extra_keywords:[ Trample; Hexproof ]
  ; creature
      "Khenra Charioteer"
      [ "Jackal"; "Warrior" ]
      ~extra_keywords:[ Trample ]
      ~statics:[ other_trample ]
  ; creature
      "Aggressive Mammoth"
      [ "Elephant" ]
      ~extra_keywords:[ Trample ]
      ~statics:[ other_trample ]
  ; creature
      "Pelakka Wurm"
      [ "Wurm" ]
      ~extra_keywords:[ Trample ]
      ~triggers:
        [ trig
            ~label:"Pelakka Wurm — gain life"
            (Trigger_event.enters Self)
            (Core (Gain_life (Controller, Const 7)))
        ; trig
            ~label:"Pelakka Wurm — draw"
            (Trigger_event.Dies Self)
            (Core (Draw (Controller, Const 1)))
        ]
  ; creature
      "Prowling Serpopard"
      [ "Cat"; "Snake" ]
      ~statics:
        [ Cant_be_countered Self
        ; Cant_be_countered (And [ Controlled_by You; Has_type Creature ])
        ]
  ; creature
      "Spellbreaker Behemoth"
      [ "Beast" ]
      ~statics:
        [ Cant_be_countered Self
        ; Cant_be_countered
            (And [ Controlled_by You; Has_type Creature; Power (Ge, Const 5) ])
        ]
  ; creature
      "Carnage Tyrant"
      [ "Dinosaur" ]
      ~extra_keywords:[ Trample; Hexproof ]
      ~statics:[ Cant_be_countered Self ]
  ; creature
      "Terra Stomper"
      [ "Beast" ]
      ~extra_keywords:[ Trample ]
      ~statics:[ Cant_be_countered Self ]
  ; creature
      "Ghalta, Primal Hunger"
      [ "Elder"; "Dinosaur" ]
      ~extra_keywords:[ Trample ]
      ~statics:
        [ Cost_modifier
            { filter = Self
            ; delta =
                Scale
                  ( -1
                  , Max (Const 0, Sum_power (And [ Has_type Creature; Controlled_by You ]))
                  )
            ; applies_to = You
            }
        ]
  ; creature
      "Ghalta, Stampede Tyrant"
      [ "Elder"; "Dinosaur" ]
      ~extra_keywords:[ Trample ]
      ~triggers:
        [ trig
            ~label:"Ghalta — put creatures onto the battlefield"
            (Trigger_event.enters Self)
            (Core
               (Choose_cards
                  { who = Controller
                  ; decline = None
                  ; from_zone = `Hand
                  ; filter = Has_type Creature
                  ; min = 0
                  ; max = None
                  ; destination = `Battlefield
                  ; prompt = "Put any number of creatures onto the battlefield"
                  }))
        ]
  ; creature
      "Goreclaw, Terror of Qal Sisma"
      [ "Bear" ]
      ~statics:
        [ Cost_modifier
            { filter = And [ Has_type Creature; Power (Ge, Const 4) ]
            ; delta = Const (-2)
            ; applies_to = You
            }
        ]
      ~triggers:
        [ trig
            ~label:"Goreclaw"
            (Trigger_event.attacks ~attacker:Self ())
            (Core
               (this_turn
                  (Matching
                     (And [ Has_type Creature; Controlled_by You; Power (Ge, Const 4) ]))
                  [ Modify_pt (Const 1, Const 1); Add_keyword Trample ]))
        ]
  ; card
      "Overrun"
      ~spell:
        (resolves
           (Sequence
              [ pump 3 3
              ; this_turn
                  (Matching (And [ Has_type Creature; Controlled_by You ]))
                  [ Add_keyword Trample ]
              ]))
  ; card
      "Overwhelming Stampede"
      ~spell:
        (resolves
           (this_turn
              (Matching (And [ Has_type Creature; Controlled_by You ]))
              [ Modify_pt
                  ( Greatest_power (And [ Has_type Creature; Controlled_by You ])
                  , Greatest_power (And [ Has_type Creature; Controlled_by You ]) )
              ; Add_keyword Trample
              ]))
  ; creature
      "Pathbreaker Ibex"
      [ "Goat" ]
      ~triggers:
        [ trig
            ~label:"Pathbreaker Ibex"
            (Trigger_event.attacks ~attacker:Self ())
            (Core
               (this_turn
                  (Matching (And [ Has_type Creature; Controlled_by You ]))
                  [ Modify_pt
                      ( Greatest_power (And [ Has_type Creature; Controlled_by You ])
                      , Greatest_power (And [ Has_type Creature; Controlled_by You ]) )
                  ; Add_keyword Trample
                  ]))
        ]
  ; creature
      "Craterhoof Behemoth"
      [ "Beast" ]
      ~extra_keywords:[ Haste ]
      ~triggers:
        [ trig
            ~label:"Craterhoof Behemoth"
            (Trigger_event.enters Self)
            (Core
               (this_turn
                  (Matching (And [ Has_type Creature; Controlled_by You ]))
                  [ Modify_pt
                      ( Count_objects (And [ Has_type Creature; Controlled_by You ])
                      , Count_objects (And [ Has_type Creature; Controlled_by You ]) )
                  ; Add_keyword Trample
                  ]))
        ]
  ; creature
      "End-Raze Forerunners"
      [ "Boar" ]
      ~extra_keywords:[ Vigilance; Trample; Haste ]
      ~triggers:
        [ trig
            ~label:"End-Raze Forerunners"
            (Trigger_event.enters Self)
            (Core
               (this_turn
                  (Matching (And [ Has_type Creature; Controlled_by You; Not Self ]))
                  [ Modify_pt (Const 2, Const 2)
                  ; Add_keyword Vigilance
                  ; Add_keyword Trample
                  ]))
        ]
  ]
;;

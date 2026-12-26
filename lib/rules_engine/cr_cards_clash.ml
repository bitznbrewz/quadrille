open! Core
open Quadrille_protocol
open Cr_types
open Cr_dsl_types

(* The four Clash decks share tokens, large colorless spells and utility lands. Keep
   printed creature types and abilities here so all import paths agree. *)
let defs : Card_def.t list =
  let open Card.Color in
  let card = base_def ~coverage:Full in
  let subtypes names = List.map names ~f:(fun name -> Subtype.Creature_type name) in
  let creature
    name
    types
    ?extra_keywords
    ?triggers
    ?activated
    ?statics
    ?mana_abilities
    ?mana_cost_override
    ()
    =
    card
      name
      ~subtypes:(subtypes types)
      ?extra_keywords
      ?triggers
      ?activated
      ?statics
      ?mana_abilities
      ?mana_cost_override
  in
  let token
    ?(tapped = false)
    ?(artifact = false)
    ?(keywords = [])
    ?(abilities = [])
    names
    colors
    power
    toughness
    : Token_spec.t
    =
    { name = String.concat ~sep:" " names ^ " Token"
    ; types = (if artifact then [ Artifact; Creature ] else [ Creature ])
    ; subtypes = subtypes names
    ; colors
    ; power = Some power
    ; toughness = Some toughness
    ; keywords
    ; tapped
    ; abilities
    }
  in
  let make n spec = create_token ~count:(Const n) spec in
  let body label event instruction = trig ~label event (Core instruction) in
  let etb label instruction = body label (Trigger_event.enters Self) instruction in
  let dies label instruction = body label (Trigger_event.Dies Self) instruction in
  let activate label cost instruction = act ~label ~cost (Core instruction) in
  let tap
    ?(mana = Cr_mana_cost.zero)
    ?(requires = Static_condition.Always)
    ?(sacrifice_self = false)
    label
    instruction
    =
    activate
      label
      { Activation_cost.empty with tap_self = true; mana; requires; sacrifice_self }
      instruction
  in
  let draw n = Core_effect.Draw (Controller, Const n) in
  let own kind = Object_filter.And [ Controlled_by You; Has_type kind ] in
  let subtype name = Object_filter.Has_subtype (Creature_type name) in
  let landfall label instruction =
    body label (Trigger_event.enters ~controller:You (Has_type Land)) instruction
  in
  let colorless amount = [ Mana_ability_spec.Colorless { amount; self_damage = 0 } ] in
  let c = colorless 1 in
  let saproling = token [ "Saproling" ] [ G ] 1 1 in
  let grow = make 1 saproling in
  let grow_for mana =
    activate "Create a Saproling" { Activation_cost.empty with mana } grow
  in
  let saprolings = Object_filter.And [ Has_type Creature; subtype "Saproling" ] in
  let spirit = token ~keywords:[ Flying ] [ "Spirit" ] [ W ] 1 1 in
  let soldier = token ~keywords:[ Lifelink ] [ "Soldier" ] [ W ] 1 1 in
  let vampire = token ~keywords:[ Lifelink ] [ "Vampire" ] [ W ] 1 1 in
  let group name count spec = card name ~spell:(resolves (make count spec)) in
  let artifact_token = token ~artifact:true in
  let split_artifact name types keywords label =
    let tokens =
      List.map keywords ~f:(fun keyword ->
        artifact_token ~keywords:[ keyword ] types [] 3 3)
    in
    creature
      name
      types
      ~extra_keywords:keywords
      ~triggers:
        [ dies
            label
            (Create_token { who = Controller; count = Const 1; tokens = `Batch tokens })
        ]
      ()
  in
  let zombie = token [ "Zombie" ] [ B ] 2 2 in
  let mana_rock name amount =
    card
      name
      ~mana_abilities:(colorless amount)
      ~activated:
        [ tap
            ~mana:(mc ~generic:amount [])
            ~sacrifice_self:true
            (sprintf "Sacrifice to draw %d cards" amount)
            (draw amount)
        ]
  in
  let cost_reduction filter =
    Static_def.Cost_modifier { filter; delta = Const (-1); applies_to = You }
  in
  let other_creature = Object_filter.And [ own Creature; Not Self ] in
  let nonartifact_creatures =
    Object_filter.And [ Has_type Creature; Not (Has_type Artifact) ]
  in
  let all_artifacts_creatures_enchantments =
    Object_filter.Or [ Has_type Artifact; Has_type Creature; Has_type Enchantment ]
  in
  let generic generic = mc ~generic [] in
  let sacrifice_for_life mana filter =
    activate
      "Sacrifice to gain 1 life"
      { Activation_cost.empty with
        mana
      ; tap_self = true
      ; sacrifice_matching = Activation_cost.sacrifice filter
      }
      (Gain_life (Controller, Const 1))
  in
  let eldrazi ?(types = []) name = creature name ("Eldrazi" :: types) in
  let drone name = eldrazi ~types:[ "Drone" ] name in
  let brood name power =
    token ~abilities:[ Sacrifice_for_mana Colorless ] [ "Eldrazi"; name ] [] power 1
  in
  let spawn = brood "Spawn" 0 in
  let scion = brood "Scion" 1 in
  let spawns n = make n spawn in
  let scions n = make n scion in
  let eldrazi_type = subtype "Eldrazi" in
  let brood_type kind =
    Object_filter.And [ Has_type Creature; eldrazi_type; subtype kind ]
  in
  let large_spell = Object_filter.Mana_value (Ge, Const 7) in
  let own_colorless = Object_filter.And [ own Creature; Colorless ] in
  let annihilator =
    body
      "Annihilator 2"
      (Trigger_event.attacks ~attacker:Self ())
      (Sacrifice_choice
         { who = Each Affected_player; filter = Permanent; count = Const 2 })
  in
  let vanguard = body "Put a +1/+1 counter on each colorless creature you control" in
  let bolster = add_counters ~target:(Matching own_colorless) Plus_one (Const 1) in
  let colorless_spell = Trigger_event.cast Colorless in
  let cast_self = Trigger_event.cast Self in
  let kindred name instruction =
    card name ~subtypes:(subtypes [ "Eldrazi" ]) ~spell:(resolves instruction)
  in
  let cascade_from_hand =
    Static_def.Grant_cast_keyword
      { keyword = `Cascade (Some Hand)
      ; filter = And [ Colorless; large_spell ]
      ; applies_to = You
      }
  in
  [ eldrazi
      "Ulalek, Fused Atrocity"
      ~extra_keywords:[ Devoid ]
      ~mana_cost_override:(mc ~colorless_hybrid:[ W; U; B; R; G ] [])
      ~triggers:
        [ trig
            ~label:"Ulalek — copy spells and abilities"
            ~optional_payment:(Controller_may_pay_mana_to_resolve (mc ~colorless:2 []))
            (Trigger_event.cast eldrazi_type)
            (Core (Copy_spell { spell = `Controlled_stack; count = Const 1 }))
        ]
      ()
  ; eldrazi
      "Zhulodok, Void Gorger"
      ~mana_cost_override:(mc ~generic:5 ~colorless:1 [])
      ~statics:[ cascade_from_hand; cascade_from_hand ]
      ()
  ; creature
      "Silverquill, the Disputant"
      [ "Elder"; "Dragon" ]
      ~extra_keywords:[ Flying; Vigilance ]
      ~statics:
        [ Grant_cast_keyword
            { keyword = `Casualty 1
            ; filter = Or [ Has_type Instant; Has_type Sorcery ]
            ; applies_to = You
            }
        ]
      ()
  ; (* Slimefoot and Saprolings *)
    creature
      "Slimefoot, the Stowaway"
      [ "Fungus" ]
      ~activated:[ grow_for (mc ~generic:4 []) ]
      ~triggers:
        [ body
            "Slimefoot — damage each opponent and gain 1 life"
            (Dies (And [ Controlled_by You; saprolings ]))
            (Sequence
               [ damage_each ~players:(Each Opponent) (Const 1)
               ; Gain_life (Controller, Const 1)
               ])
        ]
      ()
  ; creature
      "Tukatongue Thallid"
      [ "Fungus" ]
      ~triggers:[ dies "Create a Saproling" grow ]
      ()
  ; card
      "Fungal Infection"
      ~spell:
        (resolves
           (Sequence
              [ this_turn (Target (`Creature Any)) [ Modify_pt (Const (-1), Const (-1)) ]
              ; grow
              ]))
  ; creature
      "Sporecrown Thallid"
      [ "Fungus" ]
      ~statics:
        [ grant
            (And [ other_creature; Or [ subtype "Fungus"; subtype "Saproling" ] ])
            [ Modify_pt (Const 1, Const 1) ]
        ]
      ()
  ; card
      "Saproling Migration"
      ~additional_costs:[ Kicker (mc ~generic:4 []) ]
      ~spell:
        (resolves
           (If { cond = Kicked; then_ = make 4 saproling; else_ = make 2 saproling }))
  ; creature
      "Jade Mage"
      [ "Human"; "Shaman" ]
      ~activated:[ grow_for (mc ~generic:2 [ G ]) ]
      ()
  ; card
      "Necrogenesis"
      ~activated:
        [ activate
            "Exile a creature card and create a Saproling"
            { Activation_cost.empty with mana = mc ~generic:2 [] }
            (Sequence [ Move_object (Exile_card (`Gy_card (Has_type Creature))); grow ])
        ]
  ; creature
      "Shroofus Sproutsire"
      [ "Saproling" ]
      ~extra_keywords:[ Trample ]
      ~triggers:
        [ body
            "Shroofus — create Saprolings"
            (Trigger_event.damage
               ~kind:Combat
               (And [ saprolings; Controlled_by You ])
               (Player Any))
            (create_token ~count:Trigger_amount saproling)
        ]
      ()
  ; creature
      "Undercellar Myconid"
      [ "Fungus" ]
      ~mana_abilities:[ Any_color ]
      ~triggers:[ etb "Create a Saproling" grow; dies "Create a Saproling" grow ]
      ()
  ; creature
      "Yavimaya Sapherd"
      [ "Fungus" ]
      ~triggers:[ etb "Create a Saproling" grow ]
      ()
  ; card
      "Fungal Sprouting"
      ~spell:(resolves (create_token ~count:(Greatest_power (own Creature)) saproling))
  ; group "Spore Swarm" 3 saproling
  ; card
      "Spontaneous Generation"
      ~spell:(resolves (create_token ~count:Controller_hand_size saproling))
  ; creature "Sporemound" [ "Fungus" ] ~triggers:[ landfall "Create a Saproling" grow ] ()
  ; creature
      "Nemata, Grove Guardian"
      [ "Treefolk" ]
      ~activated:
        [ grow_for (mc ~generic:2 [ G ])
        ; activate
            "Sacrifice a Saproling to give Saprolings +1/+1"
            { Activation_cost.empty with
              sacrifice_matching = Activation_cost.sacrifice saprolings
            }
            (this_turn (Matching saprolings) [ Modify_pt (Const 1, Const 1) ])
        ]
      ()
  ; creature
      "Verdant Force"
      [ "Elemental" ]
      ~triggers:[ body "Create a Saproling" (Step_begins (Upkeep, Any)) grow ]
      ()
  ; creature
      "Seedborn Muse"
      [ "Spirit" ]
      ~statics:[ Untap_on_others_steps (Controlled_by You) ]
      ()
    (* Silverquill's token spells and rewards *)
  ; group "Shadow Summoning" 2 { spirit with tapped = true }
  ; group "Hop to It" 3 (token [ "Rabbit" ] [ W ] 1 1)
  ; group "Midnight Haunting" 2 spirit
  ; group "Sworn Companions" 2 soldier
  ; group "Queen's Commission" 2 vampire
  ; group "Call to the Feast" 3 vampire
  ; group "Release the Dogs" 4 (token [ "Dog" ] [ W ] 1 1)
  ; card
      "Grand Crescendo"
      ~mana_cost_override:(mc ~x_count:1 [ W; W ])
      ~spell:
        (resolves
           (Sequence
              [ create_token ~count:X (token [ "Citizen" ] [ W; G ] 1 1)
              ; this_turn (Matching (own Creature)) [ Add_keyword Indestructible ]
              ]))
  ; card
      "Deploy to the Front"
      ~spell:
        (resolves
           (create_token
              ~count:(Count_objects (Has_type Creature))
              (token [ "Soldier" ] [ W ] 1 1)))
  ; creature
      "Doomed Traveler"
      [ "Human"; "Soldier" ]
      ~triggers:[ dies "Create a flying Spirit" (make 1 spirit) ]
      ()
  ; creature
      "Hunted Witness"
      [ "Human" ]
      ~triggers:[ dies "Create a Soldier with lifelink" (make 1 soldier) ]
      ()
  ; creature
      "Monastery Mentor"
      [ "Human"; "Monk" ]
      ~extra_keywords:[ Prowess ]
      ~triggers:
        [ body
            "Create a Monk with prowess"
            (Trigger_event.cast (Not (Has_type Creature)))
            (make 1 (token ~keywords:[ Prowess ] [ "Monk" ] [ W ] 1 1))
        ]
      ()
  ; creature
      "Elas il-Kor, Sadistic Pilgrim"
      [ "Phyrexian"; "Kor"; "Cleric" ]
      ~extra_keywords:[ Deathtouch ]
      ~triggers:
        [ body
            "Elas — gain 1 life"
            (Trigger_event.enters other_creature)
            (Gain_life (Controller, Const 1))
        ; body
            "Elas — each opponent loses 1 life"
            (Dies other_creature)
            (Lose_life (Each Opponent, Const 1))
        ]
      ()
  ; card
      "Read the Bones"
      ~spell:
        (resolves
           (Sequence [ Look_at (Scry 2); draw 2; Lose_life (Controller, Const 2) ]))
  ; card
      "Lingering Souls"
      ~alt_costs:[ Flashback (mc ~generic:1 [ B ]) ]
      ~spell:(resolves (make 2 spirit))
  ; card
      "Intangible Virtue"
      ~statics:
        [ grant
            (And [ Token; own Creature ])
            [ Modify_pt (Const 1, Const 1); Add_keyword Vigilance ]
        ]
  ; card
      "Tocasia's Welcome"
      ~triggers:
        [ trig
            ~once_per_turn:true
            ~label:"Tocasia's Welcome — draw"
            (Trigger_event.enters
               ~controller:You
               ~once_per_batch:true
               (And [ Has_type Creature; Mana_value (Le, Const 3) ]))
            (Core (draw 1))
        ]
    (* Lands and acceleration *)
  ; card "Wastes" ~mana_abilities:c
  ; card "Snow-Covered Wastes" ~mana_abilities:c
  ; pain_land "Brushland" G W
  ; pain_land "Sulfurous Springs" B R
  ; shock_land "Temple Garden" Forest Plains
  ; fetch_land "Misty Rainforest" Forest Island
  ; fetch_land "Marsh Flats" Plains Swamp
  ; talisman "Talisman of Curiosity" G U
  ; talisman "Talisman of Impulse" R G
  ; talisman "Talisman of Resilience" B G
  ; signet_artifact "Golgari Signet" B G
  ; card
      "Farseek"
      ~spell:
        (resolves
           (search_and_reveal
              ~to_zone:Battlefield
              ~tapped:true
              (And
                 [ Has_type Land
                 ; Or
                     (List.map
                        [ Basic_land_type.Plains; Island; Swamp; Mountain ]
                        ~f:(fun ty -> Object_filter.Has_basic_land_type ty))
                 ])))
  ; card "Mana Confluence" ~mana_abilities:[ Horizon Card.Color.all ]
  ; card
      "Field of the Dead"
      ~land_etb:Always_tapped
      ~mana_abilities:c
      ~triggers:
        [ trig
            ~label:"Field of the Dead — create a Zombie"
            ~condition:(Check (Compare (Count_distinct_names (own Land), Ge, Const 7)))
            (Trigger_event.enters ~controller:You (Has_type Land))
            (Core (make 1 zombie))
        ]
  ; card
      "Tomb of the Spirit Dragon"
      ~mana_abilities:c
      ~activated:
        [ tap
            ~mana:(generic 2)
            "Gain life for each colorless creature"
            (Gain_life (Controller, Count_objects (And [ own Creature; Colorless ])))
        ]
  ; card
      "Guildless Commons"
      ~land_etb:Always_tapped
      ~mana_abilities:(colorless 2)
      ~triggers:
        [ etb
            "Guildless Commons"
            (Choose_cards
               { who = Controller
               ; from_zone = `Battlefield
               ; filter = own Land
               ; min = 1
               ; max = Some 1
               ; destination = `Hand
               ; prompt = "Return a land you control to its owner's hand"
               ; decline = None
               })
        ]
  ; card
      "Bonders' Enclave"
      ~mana_abilities:c
      ~activated:
        [ tap
            ~mana:(generic 3)
            ~requires:
              (Compare
                 (Count_objects (And [ own Creature; Power (Ge, Const 4) ]), Ge, Const 1))
            "Draw a card"
            (draw 1)
        ]
  ; card
      "Sea Gate Wreckage"
      ~mana_abilities:c
      ~activated:
        [ tap
            ~mana:(mc ~generic:2 ~colorless:1 [])
            ~requires:(Compare (Controller_hand_size, Eq, Const 0))
            "Draw a card"
            (draw 1)
        ]
  ; card
      "High Market"
      ~mana_abilities:c
      ~activated:[ sacrifice_for_life Cr_mana_cost.zero (Has_type Creature) ]
  ; card "Zhalfirin Void" ~mana_abilities:c ~triggers:[ etb "Scry 1" (Look_at (Scry 1)) ]
  ; card
      "Radiant Fountain"
      ~mana_abilities:c
      ~triggers:[ etb "Gain 2 life" (Gain_life (Controller, Const 2)) ]
  ; card
      "Phyrexia's Core"
      ~mana_abilities:c
      ~activated:[ sacrifice_for_life (generic 1) (Has_type Artifact) ]
  ; card
      "Foundry of the Consuls"
      ~mana_abilities:c
      ~activated:
        [ tap
            ~mana:(generic 5)
            ~sacrifice_self:true
            "Create two flying Thopters"
            (make 2 Token_spec.thopter_1_1)
        ]
  ; creature "Hedron Crawler" [ "Construct" ] ~mana_abilities:c ()
  ; card "Worn Powerstone" ~land_etb:Always_tapped ~mana_abilities:(colorless 2)
  ; creature "Palladium Myr" [ "Myr" ] ~mana_abilities:(colorless 2) ()
  ; creature
      "Foundry Inspector"
      [ "Construct" ]
      ~statics:[ cost_reduction (Has_type Artifact) ]
      ()
  ; creature
      "Jhoira's Familiar"
      [ "Bird" ]
      ~extra_keywords:[ Flying ]
      ~statics:[ cost_reduction Historic ]
      ()
  ; card "Thran Dynamo" ~mana_abilities:(colorless 3)
  ; mana_rock "Hedron Archive" 2
  ; mana_rock "Dreamstone Hedron" 3 (* Colorless spells to cast and find with cascade *)
  ; creature
      "Skyscanner"
      [ "Thopter" ]
      ~extra_keywords:[ Flying ]
      ~triggers:[ etb "Draw a card" (draw 1) ]
      ()
  ; creature
      "Filigree Familiar"
      [ "Fox" ]
      ~triggers:
        [ etb "Gain 2 life" (Gain_life (Controller, Const 2))
        ; dies "Draw a card" (draw 1)
        ]
      ()
  ; card
      "Mind's Eye"
      ~triggers:
        [ trig
            ~label:"Mind's Eye — draw a card"
            ~optional_payment:(Controller_may_pay_mana_to_resolve (mc ~generic:1 []))
            (Draw_card (Opponent, None))
            (Core (draw 1))
        ]
  ; card
      "Spatial Contortion"
      ~mana_cost_override:(mc ~generic:1 ~colorless:1 [])
      ~spell:
        (resolves
           (this_turn (Target (`Creature Any)) [ Modify_pt (Const 3, Const (-3)) ]))
  ; card
      "Introduction to Annihilation"
      ~subtypes:[ Lesson ]
      ~spell:
        (resolves
           (Sequence
              [ Move_object (Permanent (`Permanent (Not (Has_type Land)), Exile))
              ; Draw (Previous_controller, Const 1)
              ]))
  ; card
      "Zuko's Exile"
      ~subtypes:[ Lesson ]
      ~spell:
        (resolves
           (Sequence
              [ Move_object
                  (Permanent (`Permanent all_artifacts_creatures_enchantments, Exile))
              ; create_token ~who:Previous_controller Token_spec.clue
              ]))
  ; split_artifact
      "Wurmcoil Engine"
      [ "Phyrexian"; "Wurm" ]
      [ Deathtouch; Lifelink ]
      "Create two Phyrexian Wurms"
  ; card
      "Nevinyrral's Disk"
      ~land_etb:Always_tapped
      ~activated:
        [ tap
            ~mana:(generic 1)
            "Destroy all artifacts, creatures and enchantments"
            (move_matching
               all_artifacts_creatures_enchantments
               (Destroy { cant_regenerate = false }))
        ]
  ; card
      "Unstable Obelisk"
      ~mana_abilities:c
      ~activated:
        [ tap
            ~mana:(generic 7)
            ~sacrifice_self:true
            "Destroy target permanent"
            (destroy (`Permanent Any))
        ]
  ; creature
      "Meteor Golem"
      [ "Golem" ]
      ~triggers:
        [ etb
            "Destroy an opponent's nonland permanent"
            (destroy (`Permanent (And [ Not (Has_type Land); Controlled_by Opponent ])))
        ]
      ()
  ; card
      "Spine of Ish Sah"
      ~triggers:
        [ etb "Destroy target permanent" (destroy (`Permanent Any))
        ; dies "Return Spine to hand" (Move_object (Source (`Graveyard, `Hand)))
        ]
  ; card
      "Scour from Existence"
      ~spell:(resolves (Move_object (Permanent (`Permanent Any, Exile))))
  ; creature "Myr Enforcer" [ "Myr" ] ~extra_keywords:[ Affinity_for_artifacts ] ()
  ; creature "Iron Giant" [ "Demon" ] ~extra_keywords:[ Reach; Vigilance; Trample ] ()
  ; creature
      "Barricade Breaker"
      [ "Juggernaut" ]
      ~extra_keywords:[ Improvise ]
      ~statics:[ Combat_requirement `Attack ]
      ()
  ; creature
      "Crystalline Entity"
      [ "Elemental" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ body
            "Destroy all nonartifact creatures"
            (Trigger_event.enters ~cast_only:true Self)
            (move_matching nonartifact_creatures (Destroy { cant_regenerate = false }))
        ]
      ()
  ; creature
      "Krang, Utrom Warlord"
      [ "Utrom"; "Robot" ]
      ~extra_keywords:[ Flying; Trample; Indestructible; Haste ]
      ~statics:
        [ grant
            (And [ other_creature; Has_type Artifact ])
            [ Add_keyword Flying
            ; Add_keyword Trample
            ; Add_keyword Indestructible
            ; Add_keyword Haste
            ]
        ]
      ()
  ; split_artifact
      "Triplicate Titan"
      [ "Golem" ]
      [ Flying; Vigilance; Trample ]
      "Create three Golems"
  ; creature
      "Memnarch, the Warden"
      [ "Wizard" ]
      ~extra_keywords:[ Indestructible ]
      ~triggers:
        [ etb "Create two Myr" (make 2 (artifact_token [ "Myr" ] [] 1 1))
        ; body
            "Draw for each artifact"
            (Trigger_event.attacks ~attacker:Self ())
            (Draw (Controller, Count_objects (own Artifact)))
        ]
      ()
  ; creature
      "Panther Robot"
      [ "Cat"; "Robot" ]
      ~extra_keywords:[ Affinity_for_artifacts; Reach; Trample ]
      ()
  ; (* Eldrazi and their brood *)
    drone
      "Blisterpod"
      ~extra_keywords:[ Devoid ]
      ~triggers:[ dies "Create a Scion" (scions 1) ]
      ()
  ; drone "Nest Invader" ~triggers:[ etb "Create a Spawn" (spawns 1) ] ()
  ; drone "Kozilek's Predator" ~triggers:[ etb "Create two Spawn" (spawns 2) ] ()
  ; drone "Emrakul's Hatcher" ~triggers:[ etb "Create three Spawn" (spawns 3) ] ()
  ; drone
      "Scion Summoner"
      ~extra_keywords:[ Devoid ]
      ~triggers:[ etb "Create a Scion" (scions 1) ]
      ()
  ; drone
      "Eyeless Watcher"
      ~extra_keywords:[ Devoid ]
      ~triggers:[ etb "Create two Scions" (scions 2) ]
      ()
  ; drone
      "Brood Monitor"
      ~extra_keywords:[ Devoid ]
      ~triggers:[ etb "Create three Scions" (scions 3) ]
      ()
  ; drone
      "Eldrazi Skyspawner"
      ~extra_keywords:[ Devoid; Flying ]
      ~triggers:[ etb "Create a Scion" (scions 1) ]
      ()
  ; drone
      "Eldrazi Repurposer"
      ~extra_keywords:[ Devoid ]
      ~triggers:
        [ body "Create a Spawn" cast_self (spawns 1); dies "Create a Spawn" (spawns 1) ]
      ()
  ; drone
      "Catacomb Sifter"
      ~extra_keywords:[ Devoid ]
      ~triggers:
        [ etb "Create a Scion" (scions 1)
        ; body "Scry 1" (Dies other_creature) (Look_at (Scry 1))
        ]
      ()
  ; eldrazi
      "Sifter of Skulls"
      ~extra_keywords:[ Devoid ]
      ~triggers:
        [ body "Create a Scion" (Dies (And [ other_creature; Not Token ])) (scions 1) ]
      ()
  ; eldrazi
      ~types:[ "Faerie"; "Rogue" ]
      "Emrakul's Messenger"
      ~extra_keywords:[ Devoid; Flying ]
      ~triggers:[ body "Create a Spawn" (Draw_card (You, Some 2)) (spawns 1) ]
      ()
  ; drone
      "Glaring Fleshraker"
      ~mana_cost_override:(mc ~generic:2 ~colorless:1 [])
      ~triggers:
        [ body "Create a Spawn" colorless_spell (spawns 1)
        ; body
            "Deal 1 damage to each opponent"
            (Trigger_event.enters
               ~controller:You
               (And [ Has_type Creature; Not Self; Colorless ]))
            (damage_each ~players:(Each Opponent) (Const 1))
        ]
      ()
  ; drone
      "Nettle Drone"
      ~extra_keywords:[ Devoid ]
      ~activated:
        [ tap
            "Deal 1 damage to each opponent"
            (damage_each ~players:(Each Opponent) (Const 1))
        ]
      ~triggers:[ body "Untap Nettle Drone" colorless_spell (untap (Matching Self)) ]
      ()
  ; drone
      "Herald of Kozilek"
      ~extra_keywords:[ Devoid ]
      ~statics:[ cost_reduction Colorless ]
      ()
  ; drone
      "It That Heralds the End"
      ~mana_cost_override:(mc ~generic:1 ~colorless:1 [])
      ~statics:
        [ cost_reduction (And [ Colorless; large_spell ])
        ; grant (And [ own_colorless; Not Self ]) [ Modify_pt (Const 1, Const 1) ]
        ]
      ()
  ; drone
      "Broodwarden"
      ~statics:
        [ grant
            (And [ Controlled_by You; brood_type "Spawn" ])
            [ Modify_pt (Const 2, Const 1) ]
        ]
      ()
  ; drone
      "Rapacious One"
      ~extra_keywords:[ Trample ]
      ~triggers:
        [ body
            "Create a Spawn for each point of combat damage"
            (Trigger_event.damage ~kind:Combat Self (Player Any))
            (create_token ~count:Trigger_amount spawn)
        ]
      ()
  ; eldrazi
      "Titans' Vanguard"
      ~extra_keywords:[ Devoid; Trample ]
      ~triggers:
        [ vanguard cast_self bolster
        ; vanguard (Trigger_event.attacks ~attacker:Self ()) bolster
        ]
      ()
  ; eldrazi "Kozilek's Channeler" ~mana_abilities:(colorless 2) ()
  ; eldrazi
      ~types:[ "Turtle" ]
      "Snapping Voidcraw"
      ~extra_keywords:[ Devoid ]
      ~mana_abilities:(colorless 2)
      ~activated:[ tap ~mana:(mc ~generic:3 ~colorless:1 []) "Draw a card" (draw 1) ]
      ()
  ; eldrazi
      ~types:[ "Snake" ]
      "Hope-Ender Coatl"
      ~extra_keywords:[ Devoid; Flash; Flying ]
      ~triggers:
        [ body
            "Counter an opposing spell unless its controller pays {1}"
            cast_self
            (counter ~unless_pay:(Const 1) (`Spell (Controlled_by Opponent)))
        ]
      ()
  ; eldrazi
      "Drowner of Hope"
      ~extra_keywords:[ Devoid ]
      ~triggers:[ etb "Create two Scions" (scions 2) ]
      ~activated:
        [ activate
            "Sacrifice an Eldrazi Scion to tap a creature"
            { Activation_cost.empty with
              sacrifice_matching = Activation_cost.sacrifice (brood_type "Scion")
            }
            (Set_status { target = Target (`Creature Any); action = `Tap; up_to = None })
        ]
      ()
  ; eldrazi
      "Sire of Stagnation"
      ~extra_keywords:[ Devoid ]
      ~triggers:
        [ body
            "Opponent exiles two cards, you draw two"
            (Trigger_event.enters ~controller:Opponent (Has_type Land))
            (Sequence
               [ Move_object (Exile_top (Each Affected_player, `Count (Const 2)))
               ; draw 2
               ])
        ]
      ()
  ; eldrazi
      "Spawnbed Protector"
      ~triggers:
        [ body
            "Recover up to one Eldrazi creature and create two Scions"
            (Step_begins (End_step, You))
            (Up_to_one_target
               { chosen =
                   Sequence
                     [ Move_object
                         (From_graveyard
                            (`Own_gy_card (And [ Has_type Creature; eldrazi_type ]), `Hand))
                     ; scions 2
                     ]
               ; declined = scions 2
               ; labels = None
               })
        ]
      ()
  ; eldrazi
      "Sire of Seven Deaths"
      ~extra_keywords:
        [ Reach; First_strike; Vigilance; Menace; Trample; Lifelink; Ward_life 7 ]
      ()
  ; eldrazi "Eldrazi Devastator" ~extra_keywords:[ Trample ] ()
  ; eldrazi
      "Ulamog's Crusher"
      ~triggers:[ annihilator ]
      ~statics:[ Combat_requirement `Attack ]
      ()
  ; eldrazi
      "Artisan of Kozilek"
      ~triggers:
        [ body
            "Return target creature card to the battlefield"
            cast_self
            (May
               (Move_object
                  (Reanimate
                     { target = `Own_gy_permanent (Has_type Creature); tapped = false })))
        ; annihilator
        ]
      ()
  ; eldrazi
      "Desolation Twin"
      ~triggers:
        [ body "Create a 10/10 Eldrazi" cast_self (make 1 (token [ "Eldrazi" ] [] 10 10))
        ]
      ()
  ; kindred "All Is Dust" (move_matching (Not Colorless) Sacrifice)
  ; kindred "Skittering Invasion" (spawns 5)
  ; card
      "Awakening Zone"
      ~triggers:[ body "Create a Spawn" (Step_begins (Upkeep, You)) (May (spawns 1)) ]
  ; card
      "From Beyond"
      ~extra_keywords:[ Devoid ]
      ~triggers:[ body "Create a Scion" (Step_begins (Upkeep, You)) (scions 1) ]
      ~activated:
        [ activate
            "Find an Eldrazi"
            { Activation_cost.empty with
              mana = mc ~generic:1 [ G ]
            ; sacrifice_self = true
            }
            (search_and_reveal ~to_zone:Hand eldrazi_type)
        ]
  ; card
      "Kozilek's Unsealing"
      ~extra_keywords:[ Devoid ]
      ~triggers:
        [ body
            "Create two Spawn"
            (Trigger_event.cast
               (And
                  [ Has_type Creature
                  ; Mana_value (Ge, Const 4)
                  ; Mana_value (Le, Const 6)
                  ]))
            (spawns 2)
        ; body
            "Draw three cards"
            (Trigger_event.cast (And [ Has_type Creature; large_spell ]))
            (draw 3)
        ]
  ; card
      "Spawning Bed"
      ~mana_abilities:c
      ~activated:
        [ tap ~mana:(generic 6) ~sacrifice_self:true "Create three Scions" (scions 3) ]
  ]
;;

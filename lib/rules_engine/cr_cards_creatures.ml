open! Core
open Quadrille_protocol
open Cr_types
open Cr_dsl_types

let defs : Card_def.t list =
  let open Card.Color in
  (* ==================== CREATURES ==================== *)
  [ base_def
      ~coverage:Full
      "Runaway Steam-Kin"
      ~subtypes:[ Creature_type "Elemental" ]
      ~triggers:
        [ trig
            ~label:"Runaway Steam-Kin"
            ~condition:(Self_has_fewer_than_counters (Plus_one, 3))
            (Trigger_event.cast (Has_color R))
            (Core (add_counters Plus_one (Const 1)))
        ]
      ~activated:
        [ act
            ~label:"Remove three +1/+1 counters to add {R}{R}{R}"
            ~cost:{ Activation_cost.empty with remove_counters = Some (Plus_one, 3) }
            (Core
               (Add_mana
                  { mana = Fixed (Color R); amount = Const 3; retention = Until_step_end }))
        ]
  ; base_def
      ~coverage:Full
      "Prodigal Pyromancer"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~activated:[ ping ]
  ; base_def
      ~coverage:Full
      "Third Path Iconoclast"
      ~subtypes:[ Creature_type "Human"; Creature_type "Monk" ]
      ~triggers:
        [ trig
            ~label:"Third Path Iconoclast"
            (Trigger_event.cast (Not (Has_type Creature)))
            (Core
               (create_token
                  { Token_spec.servo_1_1 with
                    name = "Soldier Token"
                  ; subtypes = [ Artifact_creature_type "Soldier" ]
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Thought Monitor"
      ~subtypes:[ Creature_type "Construct" ]
      ~extra_keywords:[ Flying; Affinity_for_artifacts ]
      ~triggers:
        [ trig
            ~label:"Thought Monitor"
            (Trigger_event.enters Self)
            (Core (Draw (Controller, Const 2)))
        ]
  ; base_def
      ~coverage:Full
      "The Gaffer"
      ~subtypes:[ Creature_type "Halfling"; Creature_type "Peasant" ]
      ~triggers:
        [ trig
            ~label:"The Gaffer"
            ~condition:Controller_gained_three_life
            (Trigger_event.Step_begins (End_step, Any))
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Indulging Patrician"
      ~subtypes:[ Creature_type "Vampire"; Creature_type "Noble" ]
      ~extra_keywords:[ Flying; Lifelink ]
      ~triggers:
        [ trig
            ~label:"Indulging Patrician"
            ~condition:Controller_gained_three_life
            (Trigger_event.Step_begins (End_step, You))
            (Core (Lose_life (Each Opponent, Const 3)))
        ]
  ; base_def
      ~coverage:Full
      "Gelectrode"
      ~subtypes:[ Creature_type "Weird" ]
      ~triggers:
        [ trig
            ~label:"Untap Gelectrode"
            (Trigger_event.cast (Or [ Has_type Instant; Has_type Sorcery ]))
            (Core (May (untap (Matching Self))))
        ]
      ~activated:[ ping ]
  ; base_def
      ~coverage:Full
      "Ancient Stone Idol"
      ~subtypes:[ Creature_type "Golem" ]
      ~extra_keywords:[ Flash; Trample ]
      ~statics:
        [ Cost_modifier
            { filter = Self
            ; delta = Scale (-1, Attacking_creature_count)
            ; applies_to = You
            }
        ]
      ~triggers:
        [ trig
            ~label:"Ancient Stone Idol Construct token"
            (Trigger_event.Dies Self)
            (Core (create_token Token_spec.construct_6_12_trample))
        ]
  ; base_def
      ~coverage:Full
      "Archmage Emeritus"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~triggers:
        [ trig
            ~label:"Archmage Emeritus Magecraft"
            (Trigger_event.cast
               ~include_copies:true
               (Or [ Has_type Instant; Has_type Sorcery ]))
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Astarion, the Decadent"
      ~subtypes:[ Creature_type "Vampire"; Creature_type "Elf"; Creature_type "Rogue" ]
      ~extra_keywords:[ Deathtouch; Lifelink ]
      ~triggers:
        [ trig
            ~label:"Astarion end step"
            (Trigger_event.Step_begins (End_step, You))
            (Core
               (Up_to_one_target
                  { labels = Some ("Astarion — choose Feed or Friends", "Feed", "Friends")
                  ; chosen =
                      Lose_life (Target (`Player Opponent), Recipient_life_lost_this_turn)
                  ; declined = Gain_life (Controller, Life_gained_this_turn)
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Baleful Strix"
      ~subtypes:[ Creature_type "Bird" ]
      ~extra_keywords:[ Flying; Deathtouch ]
      ~triggers:
        [ trig
            ~label:"Baleful Strix ETB"
            (Trigger_event.enters Self)
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Bazaar Trader"
      ~subtypes:[ Creature_type "Goblin" ]
      ~activated:
        [ act
            ~label:"Donate permanent"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core
               (Change_control
                  { control =
                      Give
                        ( `Permanent
                            (And
                               [ Controlled_by You
                               ; Or
                                   [ Has_type Artifact; Has_type Creature; Has_type Land ]
                               ])
                        , `Player Any )
                  ; duration = Permanent_indefinite
                  ; on_change = None
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Birgi, God of Storytelling"
      ~subtypes:[ Creature_type "God" ]
      ~statics:[ Special Boast_twice ]
      ~faces:
        (Modal_spell
           { name = "Harnfel, Horn of Bounty"
           ; mana_cost = mc ~generic:4 [ R ]
           ; types = [ Artifact ]
           ; subtypes = []
           ; extra_keywords = []
           ; power = None
           ; toughness = None
           ; is_legendary = true
           ; oracle_text =
               "Discard a card: Exile the top two cards of your library. You may play \
                those cards this turn."
           ; spell = resolves Nop
           ; additional_costs = []
           ; activated =
               [ act
                   ~label:"Discard a card to exile two"
                   ~cost:{ Activation_cost.empty with discard_card = true }
                   (Core
                      (Exile_impulse
                         { count = Const 2
                         ; duration = Some Until_end_of_turn
                         ; free_cast = false
                         }))
               ]
           })
      ~triggers:
        [ trig
            ~label:"Birgi red mana"
            (Trigger_event.cast Any)
            (Core
               (Add_mana
                  { mana = Fixed (Color R); amount = Const 1; retention = Until_turn_end }))
        ]
    (* Back face verified via Scryfall MH3 #243:
       https://scryfall.com/card/mh3/243/boggart-trawler-boggart-bog "As this land enters,
       you may pay 3 life. If you don't, it enters tapped. [{T}]: Add [{B}]." *)
  ; base_def
      ~coverage:Full
      "Boggart Trawler"
      ~subtypes:[ Creature_type "Goblin" ]
      ~faces:(mana_land_face "Boggart Bog" B `Pay_three)
      ~triggers:
        [ trig
            ~label:"Boggart Trawler exile GY"
            (Trigger_event.enters Self)
            (Core
               (move_matching
                  ~from_zone:(`Graveyards (Target (`Player Player_rel.Any)))
                  Any
                  Exile))
        ]
  ; base_def
      ~coverage:Full
      "Chandra's Incinerator"
      ~subtypes:[ Creature_type "Elemental" ]
      ~extra_keywords:[ Trample ]
      ~statics:
        [ Cost_modifier
            { filter = Self
            ; delta = Scale (-1, Opponent_noncombat_damage_this_turn)
            ; applies_to = You
            }
        ]
      ~triggers:
        [ trig
            ~label:"Chandra's Incinerator burn"
            (Trigger_event.damage ~kind:Noncombat (Controlled_by You) (Affected Opponent))
            (Core
               (Deal_damage
                  ( Target (`Damageable_permanent (Controlled_by Affected_player))
                  , Trigger_amount )))
        ]
  ; base_def
      ~coverage:Full
      "Children of Korlis"
      ~subtypes:[ Creature_type "Human"; Creature_type "Rebel"; Creature_type "Cleric" ]
      ~activated:
        [ act
            ~label:"Sacrifice: Gain life lost this turn"
            ~cost:{ Activation_cost.empty with sacrifice_self = true }
            (Core (Gain_life (Controller, Life_lost_this_turn You)))
        ]
  ; base_def
      ~coverage:Full
      "Consecrated Sphinx"
      ~subtypes:[ Creature_type "Sphinx" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Consecrated Sphinx draw 2"
            (Trigger_event.Draw_card (Opponent, None))
            (Core (May (Draw (Controller, Const 2))))
        ]
  ; base_def
      ~coverage:Full
      "Coruscation Mage"
      ~subtypes:[ Creature_type "Otter"; Creature_type "Wizard" ]
        (* CR 702.175a. The optional payment is in addition to the spell's cost, including
           when cast without paying that cost. *)
      ~additional_costs:[ Offspring (mc ~generic:2 []) ]
      ~triggers:
        [ trig
            ~label:"Coruscation Mage ping"
            (Trigger_event.cast (Not (Has_type Creature)))
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Coveted Falcon"
      ~subtypes:[ Creature_type "Bird" ]
      ~faces:
        (Disguisable
           { turn_up_cost = mc ~generic:1 [ U ]
           ; when_turned_up = Some ("Coveted Falcon — donate", Special Falcon_give)
           })
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Coveted Falcon reclaim"
            (Trigger_event.attacks ~attacker:Self ())
            (Core
               (Change_control
                  { control =
                      Take (`Permanent (And [ Owned_by You; Controlled_by Opponent ]))
                  ; duration = Permanent_indefinite
                  ; on_change = None
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Death's Shadow"
      ~subtypes:[ Creature_type "Avatar" ]
      ~statics:
        [ grant
            Self
            [ Modify_pt (Scale (-1, Controller_life), Scale (-1, Controller_life)) ]
        ]
  ; base_def
      ~coverage:Full
      "Electrostatic Field"
      ~subtypes:[ Creature_type "Wall" ]
      ~extra_keywords:[ Defender ]
      ~triggers:
        [ trig
            ~label:"Electrostatic Field ping"
            (Trigger_event.cast (Or [ Has_type Instant; Has_type Sorcery ]))
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Elenda, Saint of Dusk"
      ~subtypes:[ Creature_type "Vampire"; Creature_type "Knight" ]
      ~extra_keywords:[ Lifelink; Hexproof_from_instants ]
      ~statics:
        [ grant
            ~cond:(Compare (Controller_life, Gt, Const 40))
            Self
            [ Modify_pt (Const 1, Const 1); Add_keyword Menace ]
        ; grant
            ~cond:(Compare (Controller_life, Ge, Const 50))
            Self
            [ Modify_pt (Const 5, Const 5) ]
        ]
  ; base_def
      ~coverage:Full
      "Emry, Lurker of the Loch"
      ~subtypes:[ Creature_type "Merfolk"; Creature_type "Wizard" ]
      ~extra_keywords:[ Affinity_for_artifacts ]
      ~triggers:
        [ trig
            ~label:"Emry mill 4"
            (Trigger_event.enters Self)
            (Core (Mill (Controller, Const 4)))
        ]
      ~activated:
        [ act
            ~label:"Enable casting GY artifact"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core
               (Grant_play_permission
                  { lands = false
                  ; cards = Graveyard_card (`Own_gy_permanent (Has_type Artifact))
                  ; duration = Until_end_of_turn
                  ; free_cast = false
                  ; stack_exit = Normal
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Erebor Flamesmith"
      ~subtypes:[ Creature_type "Dwarf"; Creature_type "Artificer" ]
      ~triggers:
        [ trig
            ~label:"Erebor Flamesmith ping"
            (Trigger_event.cast (Or [ Has_type Instant; Has_type Sorcery ]))
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Exemplar of Light"
      ~subtypes:[ Creature_type "Angel" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Exemplar +1/+1 counter"
            (Trigger_event.Life_change (You, `Gain))
            (Core (add_counters Plus_one (Const 1)))
        ; trig
            ~label:"Exemplar draw"
            ~once_per_turn:true
            (Trigger_event.Counter_added (Self, Some Plus_one))
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Faerie Mastermind"
      ~subtypes:[ Creature_type "Faerie"; Creature_type "Rogue" ]
      ~extra_keywords:[ Flash; Flying ]
      ~triggers:
        [ trig
            ~label:"Faerie Mastermind draw"
            (Trigger_event.Draw_card (Opponent, Some 2))
            (Core (Draw (Controller, Const 1)))
        ]
      ~activated:
        [ act
            ~label:"Each player draws"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:3 [ U ] }
            (Core (Draw (Each Any, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Firebrand Archer"
      ~subtypes:[ Creature_type "Human"; Creature_type "Archer" ]
      ~triggers:
        [ trig
            ~label:"Firebrand Archer ping"
            (Trigger_event.cast (Not (Has_type Creature)))
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Ghyrson Starn, Kelermorph"
      ~subtypes:[ Creature_type "Tyranid"; Creature_type "Human" ]
      ~extra_keywords:[ Ward 2 ]
      ~triggers:
        [ trig
            ~label:"Three Autostubs (+2 dmg)"
            (Trigger_event.damage
               ~exact_amount:1
               (And [ Not Self; Controlled_by You ])
               Any_recipient)
            (Core (Deal_damage (Event_subject, Const 2)))
        ]
  ; base_def
      ~coverage:Full
      "Goblin Electromancer"
      ~subtypes:[ Creature_type "Goblin"; Creature_type "Wizard" ]
      ~statics:
        [ Cost_modifier
            { filter = Or [ Has_type Instant; Has_type Sorcery ]
            ; delta = Const (-1)
            ; applies_to = You
            }
        ]
  ; base_def
      ~coverage:Full
      "Goblin Sharpshooter"
      ~subtypes:[ Creature_type "Goblin" ]
      ~statics:[ Doesnt_untap_in_untap_step ]
      ~triggers:
        [ trig
            ~label:"Goblin Sharpshooter untap"
            (Trigger_event.Dies (Has_type Creature))
            (Core (untap (Matching Self)))
        ]
      ~activated:[ ping ]
  ; base_def
      ~coverage:Full
      "Golbez, Crystal Collector"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~triggers:
        [ trig
            ~label:"Golbez surveil 1"
            (Trigger_event.enters ~controller:You (Has_type Artifact))
            (Core (Look_at (Surveil 1)))
        ; trig
            ~label:"Golbez end step"
            ~condition:Controller_controls_four_or_more_artifacts
            (Trigger_event.Step_begins (End_step, You))
            (Core
               (If
                  { cond =
                      Check
                        (Compare
                           ( Count_objects (And [ Has_type Artifact; Controlled_by You ])
                           , Ge
                           , Const 4 ))
                  ; then_ =
                      Sequence
                        [ Move_object
                            (From_graveyard (`Own_gy_permanent (Has_type Creature), `Hand))
                        ; If
                            { cond =
                                Check
                                  (Compare
                                     ( Count_objects
                                         (And [ Has_type Artifact; Controlled_by You ])
                                     , Ge
                                     , Const 8 ))
                            ; then_ = Lose_life (Each Opponent, Previous_power)
                            ; else_ = Nop
                            }
                        ]
                  ; else_ = Nop
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Gray Merchant of Asphodel"
      ~subtypes:[ Creature_type "Zombie" ]
      ~triggers:
        [ trig
            ~label:"Gray Merchant devotion drain"
            (Trigger_event.enters Self)
            (Core
               (Sequence
                  [ Lose_life (Each Opponent, Devotion B)
                  ; Gain_life (Controller, Previous_count)
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Haliya, Guided by Light"
      ~subtypes:[ Creature_type "Human"; Creature_type "Soldier" ]
      ~alt_costs:[ Warp (mc [ W ]) ]
      ~triggers:
        [ trig
            ~label:"Haliya gain 1 life"
            (Trigger_event.enters
               ~controller:You
               (Or [ Has_type Creature; Has_type Artifact ]))
            (Core (Gain_life (Controller, Const 1)))
        ; trig
            ~label:"Haliya end step draw"
            (Trigger_event.Step_begins (End_step, You))
            (Core
               (If
                  { cond = Check (Compare (Life_gained_this_turn, Ge, Const 3))
                  ; then_ = Draw (Controller, Const 1)
                  ; else_ = Nop
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Heliod, the Radiant Dawn"
      ~faces:
        (transforming
           ~types:[ Enchantment; Creature ]
           ~power:4
           ~toughness:6
           ~mana_cost:(Card.Mana_cost.make ~generic:2 [ W; U ])
           "Heliod, the Warped Eclipse"
           ~subtypes:[ Creature_type "Phyrexian"; Creature_type "God" ]
           ~statics:
             [ Grant_cast_keyword { filter = Any; keyword = `Flash; applies_to = You }
             ; Cost_modifier
                 { filter = Any
                 ; delta = Scale (-1, Cards_drawn_this_turn Opponent)
                 ; applies_to = You
                 }
             ])
      ~subtypes:[ Creature_type "God" ]
      ~activated:
        [ act
            ~label:"Transform Heliod"
            ~timing:Sorcery_speed
            ~cost:{ Activation_cost.empty with mana = mc ~generic:3 ~phyrexian:[ U ] [] }
            (Core (Transform `In_place))
        ]
      ~triggers:
        [ trig
            ~label:"Heliod return enchantment"
            (Trigger_event.enters Self)
            (Core
               (Move_object
                  (From_graveyard
                     ( `Own_gy_permanent
                         (And
                            [ Has_type Enchantment
                            ; Not (Has_subtype (Creature_type "God"))
                            ])
                     , `Hand ))))
        ]
  ; base_def
      ~coverage:Full
      "Humble Defector"
      ~subtypes:[ Creature_type "Human"; Creature_type "Rogue" ]
      ~activated:
        [ act
            ~label:"Draw 2 and donate"
            ~cost:{ Activation_cost.empty with tap_self = true }
            ~timing:Your_turn_only
            (Core
               (Sequence
                  [ Draw (Controller, Const 2)
                  ; Change_control
                      { control = Give (`Self, `Player Opponent)
                      ; duration = Permanent_indefinite
                      ; on_change = None
                      }
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Imotekh the Stormlord"
      ~subtypes:[ Creature_type "Necron" ]
      ~triggers:
        [ trig
            ~label:"Imotekh create two 2/2 Necrons"
            (Trigger_event.Graveyard_move (`Leaving, You, Has_type Artifact))
            (Core (create_token ~count:(Const 2) Token_spec.necron_2_2))
        ; trig
            ~label:"Imotekh Grand Strategist"
            (Trigger_event.Step_begins (Begin_combat, You))
            (let target : Target_spec.creature =
               `Creature (And [ Controlled_by You; Has_type Artifact; Not Self ])
             in
             Core
               (this_turn
                  (Target (target :> Target_spec.permanent))
                  [ Modify_pt (Const 2, Const 2); Add_keyword Menace ]))
        ]
  ; base_def
      ~coverage:Full
      "K'rrik, Son of Yawgmoth"
      ~subtypes:
        [ Creature_type "Phyrexian"; Creature_type "Horror"; Creature_type "Minion" ]
      ~mana_cost_override:(mc ~generic:4 ~phyrexian:[ B; B; B ] [])
      ~extra_keywords:[ Lifelink ]
      ~statics:[ Special Krrik_phyrexian_black ]
      ~triggers:
        [ trig
            ~label:"K'rrik +1/+1"
            (Trigger_event.cast (Has_color B))
            (Core (add_counters Plus_one (Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Kambal, Consul of Allocation"
      ~subtypes:[ Creature_type "Human"; Creature_type "Advisor" ]
      ~triggers:
        [ trig
            ~label:"Kambal drain 2"
            (Trigger_event.cast ~caster:Opponent (Not (Has_type Creature)))
            (Core
               (Sequence
                  [ Lose_life (Each Affected_player, Const 2)
                  ; Gain_life (Controller, Const 2)
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Kami of the Crescent Moon"
      ~subtypes:[ Creature_type "Spirit" ]
      ~triggers:
        [ trig
            ~label:"Kami draw"
            (Trigger_event.Step_begins (Draw, Any))
            (Core (Draw (Each Affected_player, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Karlov of the Ghost Council"
      ~subtypes:[ Creature_type "Spirit"; Creature_type "Advisor" ]
      ~triggers:
        [ trig
            ~label:"Karlov +2/+2 counters"
            (Trigger_event.Life_change (You, `Gain))
            (Core (add_counters Plus_one (Const 2)))
        ]
      ~activated:
        [ act
            ~label:"Exile target creature"
            ~cost:
              { Activation_cost.empty with
                mana = mc [ W; B ]
              ; remove_counters = Some (Plus_one, 6)
              }
            (Core (Move_object (Permanent (`Creature Object_filter.Any, Exile))))
        ]
  ; base_def
      ~coverage:Full
      "Kessig Flamebreather"
      ~subtypes:[ Creature_type "Human"; Creature_type "Shaman" ]
      ~triggers:
        [ trig
            ~label:"Kessig Flamebreather ping"
            (Trigger_event.cast (Not (Has_type Creature)))
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Khârn the Betrayer"
      ~statics:
        [ Combat_requirement `Attack
        ; Combat_requirement `Block
        ; Special Prevent_damage_and_donate
        ]
      ~subtypes:[ Creature_type "Astartes"; Creature_type "Berserker" ]
      ~triggers:
        [ trig
            ~label:"Khârn Sigil of Corruption"
            (Trigger_event.Object_action (`Lose_control, Self))
            (Core (Draw (Controller, Const 2)))
        ]
  ; base_def
      ~coverage:Full
      "Kwain, Itinerant Meddler"
      ~subtypes:[ Creature_type "Rabbit"; Creature_type "Wizard" ]
      ~activated:
        [ act
            ~label:"Each player draws and gains 1"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Special Kwain_activate)
        ]
  ; base_def
      ~coverage:Full
      "Liberator, Urza's Battlethopter"
      ~subtypes:[ Creature_type "Thopter" ]
      ~extra_keywords:[ Flash; Flying ]
      ~statics:
        [ Grant_cast_keyword
            { filter = Or [ Has_type Artifact; Colorless ]
            ; keyword = `Flash
            ; applies_to = You
            }
        ]
      ~triggers:
        [ trig
            ~label:"Liberator grow"
            ~condition:Self_power_below_mana_spent
            (Trigger_event.cast Any)
            (Core (add_counters Plus_one (Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Liesa, Shroud of Dusk"
      ~subtypes:[ Creature_type "Angel" ]
      ~extra_keywords:[ Flying; Lifelink ]
      ~statics:[ Special Liesa_commander_life_tax ]
      ~triggers:
        [ trig
            ~label:"Liesa spell tax"
            (Trigger_event.cast ~caster:Any Any)
            (Core (Lose_life (Each Affected_player, Const 2)))
        ]
  ; base_def
      ~coverage:Full
      "Loran of the Third Path"
      ~subtypes:[ Creature_type "Human"; Creature_type "Artificer" ]
      ~extra_keywords:[ Vigilance ]
      ~triggers:
        [ trig
            ~label:"Loran destroy artifact/enchantment"
            (Trigger_event.enters Self)
            (Core
               (Up_to_one_target
                  { labels = None
                  ; chosen =
                      destroy
                        (`Permanent
                          (Object_filter.Or [ Has_type Artifact; Has_type Enchantment ]))
                  ; declined = Nop
                  }))
        ]
      ~activated:
        [ act
            ~label:"You and opponent draw"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core (Draw (You_and (`Player Opponent), Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Lotho, Corrupt Shirriff"
      ~subtypes:[ Creature_type "Halfling"; Creature_type "Rogue" ]
      ~triggers:
        [ trig
            ~label:"Lotho Treasure"
            (Trigger_event.cast ~caster:Any ~nth_this_turn:2 Any)
            (Core
               (Sequence
                  [ Lose_life (Controller, Const 1); create_token Token_spec.treasure ]))
        ]
  ; base_def
      ~coverage:Full
      "Master of Etherium"
      ~subtypes:[ Creature_type "Vedalken"; Creature_type "Wizard" ]
      ~statics:
        [ grant
            Self
            [ Set_cda_pt
                ( Count_objects (And [ Has_type Artifact; Controlled_by You ])
                , Count_objects (And [ Has_type Artifact; Controlled_by You ]) )
            ]
        ; grant
            (And [ Has_type Creature; Has_type Artifact; Controlled_by You; Not Self ])
            [ Modify_pt (Const 1, Const 1) ]
        ]
  ; base_def
      ~coverage:Full
      "Metalwork Colossus"
      ~subtypes:[ Creature_type "Construct" ]
      ~statics:
        [ Cost_modifier
            { filter = Self
            ; delta =
                Scale
                  ( -1
                  , Total_mana_value
                      (And
                         [ Has_type Artifact; Not (Has_type Creature); Controlled_by You ])
                  )
            ; applies_to = You
            }
        ]
      ~activated:
        [ act
            ~label:"Return from GY"
            ~cost:{ Activation_cost.empty with sacrifice_artifacts = 2 }
            ~from_zone:Graveyard
            (Core (Move_object (Source (`Graveyard, `Hand))))
        ]
  ; base_def
      ~coverage:Full
      "Necron Deathmark"
      ~subtypes:[ Creature_type "Necron" ]
      ~extra_keywords:[ Flash ]
      ~triggers:
        [ trig
            ~label:"Necron Deathmark destroy + mill 3"
            (Trigger_event.enters Self)
            (Special Deathmark)
        ]
  ; base_def
      ~coverage:Full
      "Nelly Borca, Impulsive Accuser"
      ~statics:[ Special Opponent_combat_draw ]
      ~subtypes:[ Creature_type "Human"; Creature_type "Detective" ]
      ~extra_keywords:[ Vigilance ]
      ~triggers:
        [ trig
            ~label:"Nelly Borca suspect & goad"
            (Trigger_event.attacks ~attacker:Self ())
            (Special Nelly_borca_attack)
        ]
  ; base_def
      ~coverage:Full
      "Niv-Mizzet, Ghost Counsel"
      ~subtypes:[ Creature_type "Spirit"; Creature_type "Dragon" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Niv-Mizzet life-to-cards"
            (Trigger_event.Life_change (You, `Gain))
            ~optional_payment:(Controller_may_pay_life_to_resolve Trigger_amount)
            (Core (Draw (Controller, Trigger_amount)))
        ]
      ~activated:
        [ act
            ~label:"Each opponent loses 1, you gain 1"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core
               (Sequence
                  [ Lose_life (Each Opponent, Const 1); Gain_life (Controller, Const 1) ]))
        ]
    (* Back face verified via Scryfall MH3 #246:
       https://scryfall.com/card/mh3/246/pinnacle-monk-mystic-peak "As this land enters,
       you may pay 3 life. If you don't, it enters tapped. [{T}]: Add [{R}]." *)
  ; base_def
      ~coverage:Full
      "Pinnacle Monk"
      ~subtypes:[ Creature_type "Djinn"; Creature_type "Monk" ]
      ~extra_keywords:[ Prowess ]
      ~faces:(mana_land_face "Mystic Peak" R `Pay_three)
      ~triggers:
        [ trig
            ~label:"Pinnacle Monk return spell"
            (Trigger_event.enters Self)
            (Core
               (Move_object
                  (From_graveyard
                     ( `Own_gy_card
                         (Object_filter.Or [ Has_type Instant; Has_type Sorcery ])
                     , `Hand ))))
        ]
  ; base_def
      ~coverage:Full
      "Psychic Frog"
      ~subtypes:[ Creature_type "Frog" ]
      ~triggers:
        [ trig
            ~label:"Psychic Frog draw"
            (Trigger_event.damage ~kind:Combat Self (Player Any))
            (Core (Draw (Controller, Const 1)))
        ]
      ~activated:
        [ act
            ~label:"Discard: +1/+1 counter"
            ~cost:{ Activation_cost.empty with discard_card = true }
            (Core (add_counters Plus_one (Const 1)))
        ; act
            ~label:"Exile 3 GY cards: Flying"
            ~cost:{ Activation_cost.empty with exile_gy_cards = 3 }
            (Core (this_turn (Matching Self) [ Add_keyword Flying ]))
        ]
  ; base_def
      ~coverage:Full
      "Psychosis Crawler"
      ~subtypes:[ Creature_type "Phyrexian"; Creature_type "Horror" ]
      ~statics:[ grant Self [ Set_cda_pt (Controller_hand_size, Controller_hand_size) ] ]
      ~triggers:
        [ trig
            ~label:"Psychosis Crawler drain"
            (Trigger_event.Draw_card (You, None))
            (Core (Lose_life (Each Opponent, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Razorkin Needlehead"
      ~subtypes:[ Creature_type "Human"; Creature_type "Assassin" ]
      ~statics:[ grant ~cond:Your_turn Self [ Add_keyword First_strike ] ]
      ~triggers:
        [ trig
            ~label:"Razorkin Needlehead ping"
            (Trigger_event.Draw_card (Opponent, None))
            (Core (Deal_damage (Affected_player, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Sai, Master Thopterist"
      ~subtypes:[ Creature_type "Human"; Creature_type "Artificer" ]
      ~triggers:
        [ trig
            ~label:"Sai Thopter token"
            (Trigger_event.cast (Has_type Artifact))
            (Core (create_token Token_spec.thopter_1_1))
        ]
      ~activated:
        [ act
            ~label:"Sacrifice 2 artifacts: Draw"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:1 [ U ]
              ; sacrifice_artifacts = 2
              }
            (Core (Draw (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Scrawling Crawler"
      ~subtypes:[ Creature_type "Phyrexian"; Creature_type "Construct" ]
      ~triggers:
        [ trig
            ~label:"Scrawling Crawler upkeep draw"
            (Trigger_event.Step_begins (Upkeep, You))
            (Core (Draw (Each Any, Const 1)))
        ; trig
            ~label:"Scrawling Crawler draw ping"
            (Trigger_event.Draw_card (Opponent, None))
            (Core (Lose_life (Each Affected_player, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Sokrates, Athenian Teacher"
      ~subtypes:[ Creature_type "Human"; Creature_type "Advisor" ]
      ~extra_keywords:[ Defender ]
      ~statics:[ grant ~cond:Untapped Self [ Add_keyword Hexproof ] ]
      ~activated:
        [ act
            ~label:"Sokratic Dialogue"
            ~resolution_text:"Sokratic Dialogue applied"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core
               (this_turn
                  (Target (`Creature Any))
                  [ Grant_ability (Prevent_combat_damage_and_draw "Sokratic Dialogue") ]))
        ]
  ; base_def
      ~coverage:Full
      "Sorin of House Markov"
      ~faces:
        (transforming
           ~types:[]
           "Sorin, Ravenous Neonate"
           ~is_planeswalker:true
           ~extra_keywords:[ Extort ]
           ~statics:[ Entry (Counters (Loyalty, Const 3)) ]
           ~activated:
             [ act
                 ~label:"+2: Create a Food"
                 ~timing:Sorcery_speed
                 ~once_per_turn:true
                 ~cost:{ Activation_cost.empty with add_loyalty = 2 }
                 (Core (create_token Token_spec.food))
             ; act
                 ~label:"-1: Deal damage"
                 ~timing:Sorcery_speed
                 ~once_per_turn:true
                 ~cost:{ Activation_cost.empty with remove_counters = Some (Loyalty, 1) }
                 (Core
                    (Deal_damage (Target (`Damageable (Any, Any)), Life_gained_this_turn)))
             ; act
                 ~label:"-6: Gain control"
                 ~timing:Sorcery_speed
                 ~once_per_turn:true
                 ~cost:{ Activation_cost.empty with remove_counters = Some (Loyalty, 6) }
                 (Special Sorin_steal)
             ])
      ~triggers:
        [ trig
            ~label:"Transform Sorin"
            ~condition:Controller_gained_three_life
            (Trigger_event.Step_begins (Postcombat_main, You))
            (Core (Transform `Exile_return))
        ]
      ~subtypes:[ Creature_type "Human"; Creature_type "Noble" ]
      ~extra_keywords:[ Lifelink; Extort ]
  ; base_def
      ~coverage:Full
      "Soul Warden"
      ~subtypes:[ Creature_type "Human"; Creature_type "Cleric" ]
      ~triggers:
        [ trig
            ~label:"Soul Warden gain 1"
            (Trigger_event.enters (And [ Has_type Creature; Not Self ]))
            (Core (Gain_life (Controller, Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Stiltzkin, Moogle Merchant"
      ~subtypes:[ Creature_type "Moogle" ]
      ~extra_keywords:[ Lifelink ]
      ~activated:
        [ act
            ~label:"Donate permanent and draw"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 []; tap_self = true }
            (Core
               (Change_control
                  { control =
                      Give
                        ( `Permanent (And [ Controlled_by You; Not Self ])
                        , `Player Opponent )
                  ; duration = Permanent_indefinite
                  ; on_change = Some (`Resolve (Draw (Controller, Const 1)))
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Storm-Kiln Artist"
      ~subtypes:[ Creature_type "Dwarf"; Creature_type "Shaman" ]
      ~statics:
        [ grant
            Self
            [ Modify_pt
                (Count_objects (And [ Has_type Artifact; Controlled_by You ]), Const 0)
            ]
        ]
      ~triggers:
        [ trig
            ~label:"Storm-Kiln Artist Treasure"
            (Trigger_event.cast
               ~include_copies:true
               (Or [ Has_type Instant; Has_type Sorcery ]))
            (Core (create_token Token_spec.treasure))
        ]
  ; base_def
      ~coverage:Full
      "Suture Priest"
      ~subtypes:[ Creature_type "Phyrexian"; Creature_type "Cleric" ]
      ~triggers:
        [ trig
            ~label:"Suture Priest gain 1"
            (Trigger_event.enters ~controller:You (And [ Has_type Creature; Not Self ]))
            (Core (May (Gain_life (Controller, Const 1))))
        ; trig
            ~label:"Suture Priest opp loses 1"
            (Trigger_event.enters ~controller:Opponent (Has_type Creature))
            (Core (May (Lose_life (Each Affected_player, Const 1))))
        ]
  ; base_def
      ~coverage:Full
      "Tandem Lookout"
      ~statics:
        [ grant
            ~cond:Paired
            (Or [ Self; Paired_with_source ])
            [ Grant_ability
                (Draw_on_damage_to_player { label = "Tandem Lookout draw"; count = 1 })
            ]
        ]
      ~subtypes:[ Creature_type "Human"; Creature_type "Scout" ]
      ~extra_keywords:[ Soulbond ]
      ~triggers:
        [ trig ~label:"Soulbond" (Trigger_event.enters Self) (Core (Pair `Another)) ]
  ; base_def
      ~coverage:Full
      "The Council of Four"
      ~subtypes:[ Creature_type "Human"; Creature_type "Noble" ]
      ~triggers:
        [ trig
            ~label:"Council of Four draw"
            (Trigger_event.Draw_card (Active_player, Some 2))
            (Core (Draw (Controller, Const 1)))
        ; trig
            ~label:"Council of Four Knight"
            (Trigger_event.cast ~caster:Active_player ~nth_this_turn:2 Any)
            (Core (create_token Token_spec.knight_2_2))
        ]
  ; base_def
      ~coverage:Full
      "The Locust God"
      ~subtypes:[ Creature_type "God" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Locust God Insect token"
            (Trigger_event.Draw_card (You, None))
            (Core (create_token Token_spec.insect_1_1_haste))
        ; trig
            ~label:"Locust God return to hand"
            (Trigger_event.Dies Self)
            (Core
               (Schedule_delayed_trigger
                  { event = Step End_step
                  ; whose = Any
                  ; controller = Controller
                  ; source_zone = Some Graveyard
                  ; label = "The Locust God — return"
                  ; body = Move_object (Source (`Graveyard, `Hand))
                  }))
        ]
      ~activated:
        [ act
            ~label:"Loot"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [ U; R ] }
            (Core
               (Sequence
                  [ Draw (Controller, Const 1)
                  ; Discard { who = Controller; count = Const 1; filter = Any }
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "The Reality Chip"
      ~subtypes:[ Equipment; Creature_type "Jellyfish" ]
      ~statics:
        [ Look_at_library_top { public = false }
        ; Play_from_top { cond = Attached; filter = Any; lands = true; pay_life = false }
        ]
      ~activated:
        [ act
            ~label:"Reconfigure {2}{U}"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [ U ] }
            ~timing:Sorcery_speed
            (Core (Attach_self `Reconfigure))
        ]
  ; base_def
      ~coverage:Full
      "Thermo-Alchemist"
      ~subtypes:[ Creature_type "Human"; Creature_type "Shaman" ]
      ~extra_keywords:[ Defender ]
      ~triggers:
        [ trig
            ~label:"Thermo-Alchemist untap"
            (Trigger_event.cast (Or [ Has_type Instant; Has_type Sorcery ]))
            (Core (untap (Matching Self)))
        ]
      ~activated:
        [ act
            ~label:"Deal 1 damage to each opponent"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Torrential Gearhulk"
      ~subtypes:[ Creature_type "Construct" ]
      ~extra_keywords:[ Flash ]
      ~triggers:
        [ trig
            ~label:"Torrential Gearhulk cast instant"
            (Trigger_event.enters Self)
            (Special Torrential_gearhulk_etb)
        ]
  ; base_def
      ~coverage:Full
      "Tribute Mage"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~triggers:
        [ trig
            ~label:"Tribute Mage tutor MV 2 artifact"
            (Trigger_event.enters Self)
            (Core
               (search_and_reveal
                  ~to_zone:Hand
                  (And [ Has_type Artifact; Mana_value (Eq, Const 2) ])))
        ]
  ; base_def
      ~coverage:Full
      "Trinket Mage"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~triggers:
        [ trig
            ~label:"Trinket Mage tutor MV <= 1 artifact"
            (Trigger_event.enters Self)
            (Core
               (search_and_reveal
                  ~to_zone:Hand
                  (And [ Has_type Artifact; Mana_value (Le, Const 1) ])))
        ]
  ; base_def
      ~coverage:Full
      "Twenty-Toed Toad"
      ~subtypes:[ Creature_type "Frog"; Creature_type "Wizard" ]
      ~statics:[ Max_hand_size { applies_to = You; limit = Some 20 } ]
      ~triggers:
        [ trig
            ~label:"Twenty-Toed Toad grow & draw"
            (Trigger_event.attacks ~player:You ~minimum:2 ())
            (Core
               (Sequence [ add_counters Plus_one (Const 1); Draw (Controller, Const 1) ]))
        ; trig
            ~label:"Twenty-Toed Toad win check"
            (Trigger_event.attacks ~attacker:Self ())
            (Core
               (If
                  { cond = Check (Compare (Source_counter_total, Ge, Const 20))
                  ; then_ = Win_game Controller
                  ; else_ =
                      If
                        { cond = Check (Compare (Controller_hand_size, Ge, Const 20))
                        ; then_ = Win_game Controller
                        ; else_ = Nop
                        }
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Unruly Catapult"
      ~subtypes:[ Creature_type "Construct" ]
      ~extra_keywords:[ Defender ]
      ~triggers:
        [ trig
            ~label:"Unruly Catapult untap"
            (Trigger_event.cast (Or [ Has_type Instant; Has_type Sorcery ]))
            (Core (untap (Matching Self)))
        ]
      ~activated:
        [ act
            ~label:"Deal 1 damage to each opponent"
            ~cost:{ Activation_cost.empty with tap_self = true }
            (Core (damage_each ~players:(Each Opponent) (Const 1)))
        ]
  ; base_def
      ~coverage:Full
      "Urabrask"
      ~faces:
        (transforming
           ~types:[ Enchantment ]
           ~is_legendary:false
           "The Great Work"
           ~subtypes:[ Saga ]
           ~statics:
             [ Saga_chapters
                 [ damage_each
                     ~players:(Target (`Player Opponent))
                     ~objects:(And [ Controlled_by Affected_player; Has_type Creature ])
                     (Const 3)
                 ; create_token ~count:(Const 3) Token_spec.treasure
                 ; Sequence
                     [ Grant_play_permission
                         { lands = false
                         ; cards =
                             From_graveyards (Or [ Has_type Instant; Has_type Sorcery ])
                         ; duration = Until_end_of_turn
                         ; free_cast = false
                         ; stack_exit = Exile_instead_of_graveyard
                         }
                     ; Transform `Return_front
                     ]
                 ]
             ])
      ~subtypes:[ Creature_type "Phyrexian"; Creature_type "Praetor" ]
      ~activated:
        [ act
            ~label:"Transform into The Great Work"
            ~timing:Sorcery_speed
            ~cost:
              { Activation_cost.empty with
                mana = mc [ R ]
              ; requires = Compare (Instants_sorceries_cast_this_turn, Ge, Const 3)
              }
            (Core (Transform `Exile_return))
        ]
      ~extra_keywords:[ First_strike ]
      ~triggers:
        [ trig
            ~label:"Urabrask ping + R"
            (Trigger_event.cast (Or [ Has_type Instant; Has_type Sorcery ]))
            (Core
               (Sequence
                  [ Deal_damage (Target (`Player Player_rel.Opponent), Const 1)
                  ; Add_mana
                      { mana = Fixed (Color R)
                      ; amount = Const 1
                      ; retention = Until_step_end
                      }
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Urza, Lord High Artificer"
      ~subtypes:[ Creature_type "Human"; Creature_type "Artificer" ]
      ~statics:[ Special Urza_artifacts_tap_for_blue ]
      ~triggers:
        [ trig
            ~label:"Urza Construct token"
            (Trigger_event.enters Self)
            (Core (create_token Token_spec.urza_construct))
        ]
      ~activated:
        [ act
            ~label:"Exile and play top card"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:5 [] }
            (Core
               (Sequence
                  [ Randomize `Shuffle
                  ; Exile_impulse
                      { count = Const 1
                      ; duration = Some Until_end_of_turn
                      ; free_cast = true
                      }
                  ]))
        ; act
            ~label:"Tap an artifact: Add {U}"
            ~cost:{ Activation_cost.empty with tap_matching = Some (Has_type Artifact) }
            (Core
               (Add_mana
                  { mana = Fixed (Color U); amount = Const 1; retention = Until_step_end }))
        ]
  ; base_def
      ~coverage:Full
      "Vilis, Broker of Blood"
      ~subtypes:[ Creature_type "Demon" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ trig
            ~label:"Vilis draw on life loss"
            (Trigger_event.Life_change (You, `Lose))
            (Core (Draw (Controller, Trigger_amount)))
        ]
      ~activated:
        [ act
            ~label:"Give creature -1/-1"
            ~cost:{ Activation_cost.empty with mana = mc [ B ]; pay_life = 2 }
            (Core
               (this_turn
                  (Target (`Creature Object_filter.Any))
                  [ Modify_pt (Const (-1), Const (-1)) ]))
        ]
  ; base_def
      ~coverage:Full
      "Vivi Ornitier"
      ~subtypes:[ Creature_type "Wizard" ]
      ~mana_abilities:[ Vivi_power_mana ]
      ~activated:
        [ act
            ~label:"Add X mana ({U}/{R})"
            ~cost:Activation_cost.empty
            ~timing:Your_turn_only
            ~once_per_turn:true
            (Core
               (Add_mana
                  { mana = Split (U, R)
                  ; amount = Greatest_power Self
                  ; retention = Until_step_end
                  }))
        ]
      ~triggers:
        [ trig
            ~label:"Vivi grow + ping"
            (Trigger_event.cast (Not (Has_type Creature)))
            (Core
               (Sequence
                  [ add_counters Plus_one (Const 1)
                  ; damage_each ~players:(Each Opponent) (Const 1)
                  ]))
        ]
  ; base_def
      ~coverage:Full
      "Waker of Waves"
      ~subtypes:[ Creature_type "Whale" ]
      ~statics:
        [ grant
            (And [ Has_type Creature; Controlled_by Opponent ])
            [ Modify_pt (Const (-1), Const 0) ]
        ]
      ~channel:
        ( mc ~generic:1 [ U ]
        , Core (Look_at (Choose_from_top { look = 2; take = 1; rest = `Graveyard })) )
    (* Back face verified via Scryfall MH3 #239:
       https://scryfall.com/card/mh3/239/witch-enchanter-witch-blessed-meadow "As this
       land enters, you may pay 3 life. If you don't, it enters tapped. [{T}]: Add [{W}]." *)
  ; base_def
      ~coverage:Full
      "Witch Enchanter"
      ~subtypes:[ Creature_type "Human"; Creature_type "Warlock" ]
      ~faces:(mana_land_face "Witch-Blessed Meadow" W `Pay_three)
      ~triggers:
        [ trig
            ~label:"Witch Enchanter destroy artifact/enchantment"
            (Trigger_event.enters Self)
            (Core
               (Move_object
                  (Permanent
                     ( `Permanent
                         (Object_filter.And
                            [ Controlled_by Opponent
                            ; Or [ Has_type Artifact; Has_type Enchantment ]
                            ])
                     , Destroy { cant_regenerate = false } ))))
        ]
  ; base_def
      ~coverage:Full
      "Witch of the Moors"
      ~subtypes:[ Creature_type "Human"; Creature_type "Warlock" ]
      ~extra_keywords:[ Deathtouch ]
      ~triggers:
        [ trig
            ~label:"Witch of the Moors end step"
            ~condition:Controller_gained_life
            (Trigger_event.Step_begins (End_step, You))
            (Core
               (Up_to_one_target
                  { labels = None
                  ; chosen =
                      Sequence
                        [ Sacrifice_choice
                            { who = Each Opponent
                            ; filter = Has_type Creature
                            ; count = Const 1
                            }
                        ; Move_object
                            (From_graveyard (`Own_gy_permanent (Has_type Creature), `Hand))
                        ]
                  ; declined =
                      Sacrifice_choice
                        { who = Each Opponent
                        ; filter = Has_type Creature
                        ; count = Const 1
                        }
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Yes Man, Personal Securitron"
      ~subtypes:[ Creature_type "Robot" ]
      ~triggers:
        [ trig
            ~label:"Yes Man Soldiers"
            (Trigger_event.Leaves_battlefield Self)
            (Core
               (create_token
                  ~who:(Each Owner)
                  ~count:Trigger_amount
                  Token_spec.soldier_1_1_tapped))
        ]
      ~activated:
        [ act
            ~label:"Donate Yes Man and draw 2"
            ~cost:{ Activation_cost.empty with tap_self = true }
            ~timing:Your_turn_only
            (Core
               (Change_control
                  { control = Give (`Self, `Player Opponent)
                  ; duration = Permanent_indefinite
                  ; on_change =
                      Some
                        (`Trigger
                          ( "Yes Man — draw and add a quest counter"
                          , Sequence
                              [ Draw (Controller, Const 2); add_counters Quest (Const 1) ]
                          ))
                  }))
        ]
  ; base_def
      ~coverage:Full
      "Zedruu the Greathearted"
      ~subtypes:[ Creature_type "Minotaur"; Creature_type "Monk" ]
      ~triggers:
        [ trig
            ~label:"Zedruu upkeep"
            (Trigger_event.Step_begins (Upkeep, You))
            (Core
               (Sequence
                  [ Gain_life
                      ( Controller
                      , Count_objects (And [ Owned_by You; Controlled_by Opponent ]) )
                  ; Draw
                      ( Controller
                      , Count_objects (And [ Owned_by You; Controlled_by Opponent ]) )
                  ]))
        ]
      ~activated:
        [ act
            ~label:"Donate target permanent to opponent"
            ~cost:{ Activation_cost.empty with mana = mc [ U; R; W ] }
            (Core
               (Change_control
                  { control = Give (`Permanent (Controlled_by You), `Player Opponent)
                  ; duration = Permanent_indefinite
                  ; on_change = None
                  }))
        ]
  ]
;;

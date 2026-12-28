open! Core
open Quadrille_protocol
open Cr_types
open Cr_dsl_types

let defs : Card_def.t list =
  let open Card.Color in
  (* ==================== INSTANTS ==================== *)
  [ base_def
      ~coverage:Full
      "Aetherize"
      ~spell:(resolves (move_matching (And [ Has_type Creature; Attacking ]) Hand))
  ; base_def
      ~coverage:Full
      "Spell Pierce"
      ~spell:
        (resolves
           (counter
              ~unless_pay:(Const 2)
              (`Spell (Object_filter.Not (Has_type Creature)))))
  ; base_def
      ~coverage:Full
      "An Offer You Can't Refuse"
      ~spell:
        (resolves
           (Sequence
              [ counter (`Spell (Object_filter.Not (Has_type Creature)))
              ; create_token ~who:Previous_controller ~count:(Const 2) Token_spec.treasure
              ]))
  ; base_def
      ~coverage:Full
      "Anguished Unmaking"
      ~spell:
        (resolves
           (Sequence
              [ Move_object
                  (Permanent (`Permanent (Object_filter.Not (Has_type Land)), Exile))
              ; Lose_life (Controller, Const 3)
              ]))
  ; base_def
      ~coverage:Full
      "Arcane Denial"
      ~spell:
        (resolves
           (Sequence
              [ counter (`Spell Object_filter.Any)
              ; Schedule_delayed_trigger
                  { event = Step Upkeep
                  ; whose = Any
                  ; controller = Previous_controller
                  ; source_zone = None
                  ; label = "Arcane Denial draw"
                  ; body =
                      Choose_in_turn
                        { who = Controller
                        ; header = "Arcane Denial draw"
                        ; choices =
                            [ "Draw two", Draw (Controller, Const 2)
                            ; "Draw one", Draw (Controller, Const 1)
                            ; "Decline", Nop
                            ]
                        }
                  }
              ; Schedule_delayed_trigger
                  { event = Step Upkeep
                  ; whose = Any
                  ; controller = Controller
                  ; source_zone = None
                  ; label = "Arcane Denial draw"
                  ; body = Draw (Controller, Const 1)
                  }
              ]))
  ; base_def
      ~coverage:Full
      "Batwing Brume"
      ~mana_cost_override:(mc ~generic:1 ~hybrid:[ W, B ] [])
      ~spell:
        (resolves
           (Sequence
              [ If { cond = Paid_with W; then_ = Prevent `All_combat; else_ = Nop }
              ; If
                  { cond = Paid_with B
                  ; then_ = Lose_life (Each Active_player, Attacking_creature_count)
                  ; else_ = Nop
                  }
              ]))
  ; base_def
      ~coverage:Full
      "Bitter Triumph"
      ~additional_costs:[ Pay_life_or_discard { life = 3 } ]
      ~spell:(resolves (destroy (`Damageable_permanent Object_filter.Any)))
  ; base_def
      ~coverage:Full
      "Brainstorm"
      ~spell:
        (resolves
           (Sequence
              [ Draw (Controller, Const 3)
              ; Choose_cards
                  { who = Controller
                  ; decline = None
                  ; from_zone = `Hand
                  ; filter = Any
                  ; min = 2
                  ; max = Some 2
                  ; destination = `Library_top
                  ; prompt = "Return two cards, top first"
                  }
              ]))
  ; base_def ~coverage:Full "Chaos Warp" ~spell:(Resolve (Special Chaos_warp))
  ; base_def
      ~coverage:Full
      "Clever Concealment"
      ~extra_keywords:[ Convoke ]
      ~spell:(Resolve (Special Clever_concealment))
  ; base_def
      ~coverage:Full
      "Consider"
      ~spell:(resolves (Sequence [ Look_at (Surveil 1); Draw (Controller, Const 1) ]))
  ; base_def
      ~coverage:Full
      "Counterspell"
      ~spell:(resolves (counter (`Spell Object_filter.Any)))
  ; base_def
      ~coverage:Full
      "Cyclonic Rift"
      ~spell:
        (resolves
           (Move_object
              (Bounce
                 (`Permanent
                   (Object_filter.And [ Controlled_by Opponent; Not (Has_type Land) ])))))
      ~alt_costs:
        [ overload
            (mc ~generic:6 [ U ])
            (Core
               (move_matching (And [ Not (Has_type Land); Controlled_by Opponent ]) Hand))
        ]
  ; base_def ~coverage:Full "Dawn's Truce" ~spell:(Resolve (Special Dawns_truce))
  ; base_def
      ~coverage:Full
      "Despark"
      ~spell:
        (resolves
           (Move_object
              (Permanent (`Permanent (Object_filter.Mana_value (Ge, Const 4)), Exile))))
  ; base_def
      ~coverage:Full
      "Desynchronization"
      ~spell:(resolves (move_matching (And [ Not (Has_type Land); Not Historic ]) Hand))
  ; base_def
      ~coverage:Full
      "Dig Through Time"
      ~extra_keywords:[ Delve ]
      ~spell:(resolves (Look_at (Choose_from_top { look = 7; take = 2; rest = `Bottom })))
  ; base_def
      ~coverage:Full
      "Drown in the Loch"
      ~spell:
        (resolves
           (Modal
              { presentation = `Printed
              ; header = "Drown in the Loch — choose one"
              ; min_choices = 1
              ; max_choices = 1
              ; modes =
                  [ ( "Counter target spell (MV <= controller GY)"
                    , counter
                        (`Spell
                          (Object_filter.Mana_value (Le, Controller_graveyard_size))) )
                  ; ( "Destroy target creature (MV <= controller GY)"
                    , destroy
                        (`Creature
                          (Object_filter.Mana_value (Le, Controller_graveyard_size))) )
                  ]
              }))
  ; base_def
      ~coverage:Full
      "Electrickery"
      ~spell:
        (resolves
           (Deal_damage
              (Target (`Creature (Object_filter.Controlled_by Opponent)), Const 1)))
      ~alt_costs:
        [ overload
            (mc ~generic:1 [ R ])
            (Core
               (damage_each
                  ~objects:(And [ Controlled_by Opponent; Has_type Creature ])
                  (Const 1)))
        ]
    (* Back face verified via Scryfall MH3 #244:
       https://scryfall.com/card/mh3/244/fell-the-profane-fell-mire "As this land enters,
       you may pay 3 life. If you don't, it enters tapped. [{T}]: Add [{B}]." *)
  ; base_def
      ~coverage:Full
      "Fell the Profane"
      ~faces:(mana_land_face "Fell Mire" B `Pay_three)
      ~spell:(resolves (destroy (`Damageable_permanent Object_filter.Any)))
  ; base_def
      ~coverage:Full
      "Fierce Guardianship"
      ~alt_costs:[ Free_if_commander ]
      ~spell:(resolves (counter (`Spell (Object_filter.Not (Has_type Creature)))))
  ; base_def
      ~coverage:Full
      "Frantic Search"
      ~spell:
        (resolves
           (Sequence
              [ Sequence
                  [ Draw (Controller, Const 2)
                  ; Discard { who = Controller; count = Const 2; filter = Any }
                  ]
              ; Set_status
                  { target = Matching (Has_type Land); action = `Untap; up_to = Some 3 }
              ]))
  ; base_def
      ~coverage:Full
      "Generous Gift"
      ~spell:
        (resolves
           (Sequence
              [ destroy (`Permanent Object_filter.Any)
              ; create_token ~who:Previous_controller Token_spec.elephant_3_3
              ]))
  ; base_def ~coverage:Full "Gifts Ungiven" ~spell:(Resolve (Special Gifts_ungiven))
  ; base_def
      ~coverage:Full
      "Go for the Throat"
      ~spell:(resolves (destroy (`Creature (Object_filter.Not (Has_type Artifact)))))
  ; base_def
      ~coverage:Full
      "Infernal Grasp"
      ~spell:
        (resolves
           (Sequence
              [ destroy (`Creature Object_filter.Any); Lose_life (Controller, Const 2) ]))
  ; base_def
      ~coverage:Full
      "Metallic Rebuke"
      ~extra_keywords:[ Improvise ]
      ~spell:(resolves (counter ~unless_pay:(Const 3) (`Spell Object_filter.Any)))
  ; base_def
      ~coverage:Full
      "Needle Drop"
      ~spell:
        (resolves
           (Sequence
              [ Deal_damage
                  ( Target
                      (`Damageable
                        ( Player_rel.Dealt_damage_this_turn
                        , Object_filter.Dealt_damage_this_turn ))
                  , Const 1 )
              ; Draw (Controller, Const 1)
              ]))
  ; base_def
      ~coverage:Full
      "Negate"
      ~spell:(resolves (counter (`Spell (Object_filter.Not (Has_type Creature)))))
  ; base_def
      ~coverage:Full
      "Opt"
      ~spell:(resolves (Sequence [ Look_at (Scry 1); Draw (Controller, Const 1) ]))
  ; base_def
      ~coverage:Full
      "Path to Exile"
      ~spell:
        (resolves
           (Sequence
              [ Move_object (Permanent (`Creature Any, Exile))
              ; search_and_reveal
                  ~who:Previous_controller
                  ~optional:true
                  ~tapped:true
                  ~to_zone:Battlefield
                  (And [ Has_type Land; Basic ])
              ]))
  ; base_def
      ~coverage:Full
      "Pongify"
      ~spell:
        (resolves
           (Sequence
              [ destroy (`Creature Object_filter.Any)
              ; create_token ~who:Previous_controller Token_spec.ape_3_3
              ]))
  ; base_def ~coverage:Full "Reins of Power" ~spell:(Resolve (Special Reins_of_power))
  ; base_def
      ~coverage:Full
      "Resculpt"
      ~spell:
        (resolves
           (Sequence
              [ Move_object
                  (Permanent
                     ( `Permanent
                         (Object_filter.Or [ Has_type Artifact; Has_type Creature ])
                     , Exile ))
              ; create_token ~who:Previous_controller Token_spec.elemental_4_4
              ]))
  ; base_def
      ~coverage:Full
      "Sheoldred's Edict"
      ~spell:
        (resolves
           (Modal
              { presentation = `Printed
              ; header = "Sheoldred's Edict — choose one"
              ; min_choices = 1
              ; max_choices = 1
              ; modes =
                  [ ( "Each opponent sacrifices a nontoken creature"
                    , Sacrifice_choice
                        { who = Each Opponent
                        ; filter = And [ Has_type Creature; Not Token ]
                        ; count = Const 1
                        } )
                  ; ( "Each opponent sacrifices a creature token"
                    , Sacrifice_choice
                        { who = Each Opponent
                        ; filter = And [ Has_type Creature; Token ]
                        ; count = Const 1
                        } )
                  ; ( "Each opponent sacrifices a planeswalker"
                    , Sacrifice_choice
                        { who = Each Opponent; filter = Planeswalker; count = Const 1 } )
                  ]
              }))
    (* Back face verified via Scryfall MH3 #241:
       https://scryfall.com/card/mh3/241/sink-into-stupor-soporific-springs "As this land
       enters, you may pay 3 life. If you don't, it enters tapped. [{T}]: Add [{U}]." *)
  ; base_def
      ~coverage:Full
      "Sink into Stupor"
      ~faces:(mana_land_face "Soporific Springs" U `Pay_three)
      ~spell:
        (resolves
           (Move_object
              (Bounce
                 (`Spell_or_permanent
                   ( Object_filter.Controlled_by Opponent
                   , Object_filter.And [ Controlled_by Opponent; Not (Has_type Land) ] )))))
  ; base_def
      ~coverage:Full
      "Swan Song"
      ~spell:
        (resolves
           (Sequence
              [ counter
                  (`Spell
                    (Object_filter.Or
                       [ Has_type Enchantment; Has_type Instant; Has_type Sorcery ]))
              ; create_token ~who:Previous_controller Token_spec.bird_2_2
              ]))
  ; base_def
      ~coverage:Full
      "Swords to Plowshares"
      ~spell:
        (resolves
           (Sequence
              [ Move_object (Permanent (`Creature Any, Exile))
              ; Gain_life (Previous_controller, Previous_power)
              ]))
  ; base_def
      ~coverage:Full
      "Teferi's Protection"
      ~spell:(Resolve (Special Teferis_protection))
  ; base_def
      ~coverage:Full
      "Thirst for Knowledge"
      ~spell:
        (let discard filter n : Core_effect.t =
           Discard { who = Controller; filter; count = Const n }
         in
         let two = discard Any 2 in
         resolves
           (Sequence
              [ Draw (Controller, Const 3)
              ; If
                  { cond = Hand_contains (Has_type Artifact)
                  ; then_ =
                      Modal
                        { header = "Thirst for Knowledge"
                        ; min_choices = 1
                        ; max_choices = 1
                        ; presentation = `Printed
                        ; modes =
                            [ "Discard an artifact", discard (Has_type Artifact) 1
                            ; "Discard two cards", two
                            ]
                        }
                  ; else_ = two
                  }
              ]))
  ; base_def
      ~coverage:Full
      "Untimely Malfunction"
      ~spell:
        (resolves
           (Modal
              { presentation = `Printed
              ; header = "Untimely Malfunction — choose one"
              ; min_choices = 1
              ; max_choices = 1
              ; modes =
                  [ ( "Destroy target artifact"
                    , destroy (`Permanent (Object_filter.Has_type Artifact)) )
                  ; ( "One or two target creatures can't block this turn"
                    , this_turn (One_or_two (`Creature Object_filter.Any)) [ Cant_block ]
                    )
                  ; "Redirect target spell/ability", Redirect `Single
                  ]
              }))
    (* Back face verified via Scryfall ZNR #174:
       https://scryfall.com/card/znr/174/valakut-awakening-valakut-stoneforge "This land
       enters tapped. [{T}]: Add [{R}]." *)
  ; base_def
      ~coverage:Full
      "Valakut Awakening"
      ~faces:(mana_land_face "Valakut Stoneforge" R `Tapped)
      ~spell:
        (resolves
           (Sequence
              [ Choose_cards
                  { who = Controller
                  ; decline = None
                  ; from_zone = `Hand
                  ; filter = Any
                  ; min = 0
                  ; max = None
                  ; destination = `Library_bottom
                  ; prompt = "Select cards for the bottom in order"
                  }
              ; Draw (Controller, Add (Previous_count, Const 1))
              ]))
  ; base_def
      ~coverage:Full
      "Vanishing Verse"
      ~spell:
        (resolves (Move_object (Permanent (`Permanent Object_filter.Monocolored, Exile))))
  ; base_def
      ~coverage:Full
      "Withering Torment"
      ~spell:
        (resolves
           (Sequence
              [ destroy
                  (`Permanent
                    (Object_filter.Or [ Has_type Creature; Has_type Enchantment ]))
              ; Lose_life (Controller, Const 2)
              ]))
    (* ==================== SORCERIES ==================== *)
  ; base_def
      ~coverage:Full
      "Explore"
      ~spell:(resolves (Sequence [ Extra (`Land_plays 1); Draw (Controller, Const 1) ]))
  ; base_def
      ~coverage:Full
      "Rampant Growth"
      ~spell:
        (resolves
           (search_and_reveal
              ~tapped:true
              ~to_zone:Battlefield
              (And [ Has_type Land; Basic ])))
  ; base_def ~coverage:Full "Summer Bloom" ~spell:(resolves (Extra (`Land_plays 3)))
  ; base_def
      ~coverage:Full
      "Urban Evolution"
      ~spell:(resolves (Sequence [ Draw (Controller, Const 3); Extra (`Land_plays 1) ]))
  ; base_def
      ~coverage:Full
      "Mana Geyser"
      ~spell:
        (resolves
           (Add_mana
              { mana = Fixed (Color R)
              ; amount =
                  Count_objects (And [ Has_type Land; Controlled_by Opponent; Tapped ])
              ; retention = Until_step_end
              }))
  ; base_def
      ~coverage:Full
      "Exsanguinate"
      ~mana_cost_override:(mc ~x_count:1 [ B; B ])
      ~spell:
        (resolves
           (Sequence
              [ Lose_life (Each Opponent, X); Gain_life (Controller, Previous_count) ]))
  ; base_def
      ~coverage:Full
      "Blazing Volley"
      ~spell:
        (resolves
           (damage_each
              ~objects:(And [ Controlled_by Opponent; Has_type Creature ])
              (Const 1)))
  ; base_def
      ~coverage:Full
      "Approach of the Second Sun"
      ~spell:(Resolve (Special Approach_of_the_second_sun))
  ; base_def
      ~coverage:Full
      "Damn"
      ~spell:(resolves (destroy ~cant_regenerate:true (`Creature Object_filter.Any)))
      ~alt_costs:
        [ overload
            (mc ~generic:2 [ W; W ])
            (Core
               (move_matching (Has_type Creature) (Destroy { cant_regenerate = false })))
        ]
  ; base_def
      ~coverage:Full
      "Debt to the Deathless"
      ~mana_cost_override:(mc ~x_count:1 [ W; W; B; B ])
      ~spell:
        (resolves
           (Sequence
              [ Lose_life (Each Opponent, Scale (2, X))
              ; Gain_life (Controller, Previous_count)
              ]))
  ; base_def
      ~coverage:Full
      "End the Festivities"
      ~spell:
        (resolves
           (damage_each
              ~players:(Each Opponent)
              ~objects:
                (And [ Controlled_by Opponent; Or [ Has_type Creature; Planeswalker ] ])
              (Const 1)))
  ; base_def
      ~coverage:Full
      "Expressive Iteration"
      ~spell:(Resolve (Special Expressive_iteration))
  ; base_def
      ~coverage:Full
      "Faithless Looting"
      ~alt_costs:[ Flashback (mc ~generic:2 [ R ]) ]
      ~spell:
        (resolves
           (Sequence
              [ Draw (Controller, Const 2)
              ; Discard { who = Controller; count = Const 2; filter = Any }
              ]))
  ; base_def
      ~coverage:Full
      "Farewell"
      ~spell:
        (resolves
           (Modal
              { presentation = `Printed
              ; header = "Farewell — choose one or more"
              ; min_choices = 1
              ; max_choices = 4
              ; modes =
                  [ "Exile all artifacts", move_matching (Has_type Artifact) Exile
                  ; "Exile all creatures", move_matching (Has_type Creature) Exile
                  ; "Exile all enchantments", move_matching (Has_type Enchantment) Exile
                  ; ( "Exile all graveyards"
                    , move_matching ~from_zone:(`Graveyards (Each Any)) Any Exile )
                  ]
              }))
  ; base_def
      ~coverage:Full
      "Flame Jab"
      ~extra_keywords:[ Retrace ]
      ~spell:
        (resolves
           (Deal_damage (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 1)))
  ; base_def
      ~coverage:Full
      "Forked Bolt"
      ~spell:
        (resolves
           (Deal_damage
              ( Divide_between_two (`Damageable (Player_rel.Any, Object_filter.Any))
              , Const 2 )))
  ; base_def
      ~coverage:Full
      "Fumigate"
      ~spell:
        (resolves
           (Sequence
              [ move_matching (Has_type Creature) (Destroy { cant_regenerate = false })
              ; Gain_life (Controller, Previous_count)
              ]))
  ; base_def
      ~coverage:Full
      "Gitaxian Probe"
      ~mana_cost_override:(mc ~phyrexian:[ U ] [])
      ~spell:
        (resolves (Sequence [ Look_at (Hand (`Player Any)); Draw (Controller, Const 1) ]))
  ; base_def
      ~coverage:Full
      "Grapeshot"
      ~extra_keywords:[ Storm ]
      ~spell:
        (resolves
           (Deal_damage (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 1)))
  ; base_def
      ~coverage:Full
      "Harmless Offering"
      ~spell:
        (resolves
           (Change_control
              { control = Give (`Permanent (Controlled_by You), `Player Opponent)
              ; duration = Permanent_indefinite
              ; on_change = None
              }))
  ; base_def
      ~coverage:Full
      "Jeska's Will"
      ~statics:[ Extra_modes_with_commander ]
      ~spell:
        (resolves
           (Modal
              { presentation = `Reversed
              ; header = "Jeska's Will — choose one (or both with commander)"
              ; min_choices = 1
              ; max_choices = 2
              ; modes =
                  [ ( "Add {R} per card in opponent's hand"
                    , Add_mana
                        { mana = Fixed (Color R)
                        ; amount = Target_hand_size (`Player Opponent)
                        ; retention = Until_step_end
                        } )
                  ; ( "Exile top 3 (playable this turn)"
                    , Exile_impulse
                        { count = Const 3
                        ; duration = Some Until_end_of_turn
                        ; free_cast = false
                        } )
                  ]
              }))
  ; base_def ~coverage:Full "Minds Aglow" ~spell:(Resolve (Special Minds_aglow))
  ; base_def
      ~coverage:Full
      "Night's Whisper"
      ~spell:
        (resolves
           (Sequence [ Draw (Controller, Const 2); Lose_life (Controller, Const 2) ]))
  ; base_def
      ~coverage:Full
      "Playful Shove"
      ~spell:
        (resolves
           (Sequence
              [ Deal_damage
                  (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 1)
              ; Draw (Controller, Const 1)
              ]))
  ; base_def
      ~coverage:Full
      "Ponder"
      ~spell:
        (resolves
           (Sequence
              [ Look_at (Reorder_top { count = 3; may_shuffle = true })
              ; Draw (Controller, Const 1)
              ]))
  ; base_def
      ~coverage:Full
      "Preordain"
      ~spell:(resolves (Sequence [ Look_at (Scry 2); Draw (Controller, Const 1) ]))
  ; base_def
      ~coverage:Full
      "Promise of Loyalty"
      ~spell:(Resolve (Special Promise_of_loyalty))
  ; base_def
      ~coverage:Full
      "Prosperity"
      ~mana_cost_override:(mc ~x_count:1 [ U ])
      ~spell:(resolves (Draw (Each Any, X)))
  ; base_def
      ~coverage:Full
      "Reckless Impulse"
      ~spell:
        (resolves
           (Exile_impulse
              { count = Const 2
              ; duration = Some Until_end_of_next_turn
              ; free_cast = false
              }))
  ; base_def
      ~coverage:Full
      "Revival"
      ~mana_cost_override:(mc ~hybrid:[ W, B; W, B ] [])
      ~faces:
        (Split
           { front_text =
               "Return target creature card with mana value 3 or less from your \
                graveyard to the battlefield."
           ; other =
               { name = "Revenge"
               ; mana_cost = mc ~generic:4 [ W; B ]
               ; types = [ Sorcery ]
               ; subtypes = []
               ; extra_keywords = []
               ; power = None
               ; toughness = None
               ; is_legendary = false
               ; oracle_text =
                   "Double your life total. Target opponent loses half their life, \
                    rounded up."
               ; spell =
                   resolves
                     (Sequence
                        [ Gain_life (Controller, Controller_life)
                        ; Lose_life
                            (Target (`Player Opponent), Half_recipient_life_rounded_up)
                        ])
               ; additional_costs = []
               ; activated = []
               }
           })
      ~spell:
        (resolves
           (Move_object
              (Reanimate
                 { target =
                     `Own_gy_permanent
                       (And [ Has_type Creature; Mana_value (Le, Const 3) ])
                 ; tapped = false
                 })))
  ; base_def
      ~coverage:Full
      "Role Reversal"
      ~spell:
        (resolves
           (Change_control
              { control = Exchange (`Permanent Object_filter.Any)
              ; duration = Permanent_indefinite
              ; on_change = None
              }))
    (* Back face verified via Scryfall ZNR #76:
       https://scryfall.com/card/znr/76/sea-gate-restoration-sea-gate-reborn "As this land
       enters, you may pay 3 life. If you don't, it enters tapped. [{T}]: Add [{U}]." *)
  ; base_def
      ~coverage:Full
      "Sea Gate Restoration"
      ~faces:(mana_land_face "Sea Gate, Reborn" U `Pay_three)
      ~spell:
        (resolves
           (Sequence
              [ Draw (Controller, Add (Controller_hand_size, Const 1))
              ; Player_rule (`Max_hand_size (None, false))
              ]))
  ; base_def
      ~coverage:Full
      "Sign in Blood"
      ~spell:
        (resolves
           (Sequence
              [ Draw (Target (`Player Player_rel.Any), Const 2)
              ; Lose_life (Target (`Player Player_rel.Any), Const 2)
              ]))
  ; base_def
      ~coverage:Full
      "Smash to Dust"
      ~spell:
        (resolves
           (Modal
              { presentation = `Printed
              ; header = "Smash to Dust — choose one"
              ; min_choices = 1
              ; max_choices = 1
              ; modes =
                  [ ( "Deal 1 damage to each opponent's creature"
                    , damage_each
                        ~objects:(And [ Controlled_by Opponent; Has_type Creature ])
                        (Const 1) )
                  ; ( "Destroy target artifact"
                    , destroy (`Permanent (Object_filter.Has_type Artifact)) )
                  ; ( "Destroy target creature with defender"
                    , destroy (`Creature (Object_filter.Has_keyword Defender)) )
                  ]
              }))
  ; base_def
      ~coverage:Full
      "Starfall Invocation"
      ~spell:(Resolve (Special Starfall_invocation))
  ; base_def
      ~coverage:Full
      "Tectonic Hazard"
      ~spell:
        (resolves
           (damage_each
              ~players:(Each Opponent)
              ~objects:(And [ Controlled_by Opponent; Has_type Creature ])
              (Const 1)))
  ; base_def
      ~coverage:Full
      "Their Name Is Death"
      ~spell:
        (resolves
           (move_matching
              (And [ Has_type Creature; Not (Has_type Artifact) ])
              (Destroy { cant_regenerate = false })))
  ; base_def
      ~coverage:Full
      "Toxic Deluge"
      ~additional_costs:[ Pay_x_life ]
      ~spell:
        (resolves
           (this_turn
              (Matching (Has_type Creature))
              [ Modify_pt (Scale (-1, X), Scale (-1, X)) ]))
  ; base_def
      ~coverage:Full
      "Treasure Cruise"
      ~extra_keywords:[ Delve ]
      ~spell:(resolves (Draw (Controller, Const 3)))
  ; base_def
      ~coverage:Full
      "Unmarked Grave"
      ~spell:(resolves (search_and_reveal ~to_zone:Graveyard (Not Legendary)))
  ; base_def
      ~coverage:Full
      "Wrenn's Resolve"
      ~spell:
        (resolves
           (Exile_impulse
              { count = Const 2
              ; duration = Some Until_end_of_next_turn
              ; free_cast = false
              }))
  ]
;;

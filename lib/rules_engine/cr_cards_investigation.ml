open! Core
open Quadrille_protocol
open Cr_types
open Cr_dsl_types

(* Clues, Foods and their supporting cards. An investigation is a separate creation event,
   even when one instruction investigates several times. *)
let defs : Card_def.t list =
  let open Card.Color in
  let card = base_def ~coverage:Full in
  let creature
    ?faces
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
      ?faces
      ?extra_keywords
      ?triggers
      ?activated
      ?statics
      ?mana_abilities
      ?mana_cost_override
      ~subtypes:(List.map types ~f:(fun s -> Subtype.Creature_type s))
  in
  let token ?(abilities = []) name colors power toughness : Token_spec.t =
    { Token_spec.bird_2_2 with
      name = name ^ " Token"
    ; subtypes =
        List.map (String.split name ~on:' ') ~f:(fun s -> Subtype.Creature_type s)
    ; colors
    ; power = Some power
    ; toughness = Some toughness
    ; abilities
    ; keywords = []
    }
  in
  let investigate_n count : Core_effect.t =
    Create_token { who = Controller; tokens = `Investigate; count }
  in
  let investigate = investigate_n (Const 1) in
  let food = create_token Token_spec.food in
  let clue = create_token Token_spec.clue in
  let treasure = create_token Token_spec.treasure in
  let each tokens : Core_effect.t =
    Create_token { who = Controller; tokens = `Batch tokens; count = Const 1 }
  in
  let trio = Token_spec.[ clue; food; treasure ] in
  let yours filter : Object_filter.t = And [ Controlled_by You; filter ] in
  let foods = yours (Has_subtype Food) in
  let clue_count = Quantity.Count_objects (yours (Has_subtype Clue)) in
  let creature_target = Recipient.Target (`Creature Any) in
  let plus = add_counters Plus_one (Const 1) in
  let plus_target filter =
    add_counters ~target:(Target (`Creature filter)) Plus_one (Const 1)
  in
  let evasive = [ Static_mod.Restrict Be_blocked ] in
  let on_entry label body = trig ~label (Trigger_event.enters Self) (Core body) in
  let creates_food = on_entry "Create a Food" food in
  let investigates = on_entry "Investigate" investigate in
  let on_sacrifice filter label body =
    trig ~label (Object_action (`Sacrificed, yours filter)) (Core body)
  in
  let on_clue = on_sacrifice (Has_subtype Clue) in
  let on_food = on_sacrifice (Has_subtype Food) in
  let tap ?(mana = Cr_mana_cost.zero) label body =
    act ~label ~cost:{ Activation_cost.empty with mana; tap_self = true } (Core body)
  in
  let tap_investigate n = tap ~mana:(mc ~generic:n []) "Investigate" investigate in
  let room name colors =
    card
      name
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors colors ]
      ~activated:[ tap_investigate 4 ]
  in
  let colorless = [ Mana_ability_spec.Colorless { amount = 1; self_damage = 0 } ] in
  let sacrifice_food ?once_per_turn mana label body =
    act
      ~label
      ?once_per_turn
      ~cost:
        { Activation_cost.empty with
          mana
        ; sacrifice_matching = Activation_cost.sacrifice (Has_subtype Food)
        }
      (Core body)
  in
  let loyalty n label body =
    let cost =
      if Int.(n >= 0)
      then { Activation_cost.empty with add_loyalty = n }
      else { Activation_cost.empty with remove_counters = Some (Loyalty, -n) }
    in
    act
      ~label:(sprintf "%+d: %s" n label)
      ~cost
      ~timing:Sorcery_speed
      ~once_per_turn:true
      (Core body)
  in
  let evolve body =
    trig
      ~label:"Greater power or toughness"
      ~condition:Greater_power_or_toughness
      (Trigger_event.enters ~controller:You (Has_type Creature))
      (Core body)
  in
  let land_search ?optional () =
    search_and_reveal
      ?optional
      ~to_zone:Battlefield
      ~tapped:true
      (And [ Has_type Land; Basic ])
  in
  let adventure name =
    Face_def.Adventure
      { name
      ; mana_cost = mc [ G ]
      ; types = [ Sorcery ]
      ; subtypes = [ Adventure ]
      ; extra_keywords = []
      ; power = None
      ; toughness = None
      ; is_legendary = false
      ; oracle_text = "Create a Food token."
      ; spell = resolves food
      ; additional_costs = []
      ; activated = []
      }
  in
  let choice ?(count = 1) header modes : Core_effect.t =
    Modal
      { header; presentation = `Printed; min_choices = count; max_choices = count; modes }
  in
  [ creature
      "Academy Manufactor"
      [ "Assembly-Worker" ]
      ~statics:[ Replace_tokens { subtypes = [ Clue; Food; Treasure ]; instead = trio } ]
  ; creature
      "Jenny Flint"
      [ "Human"; "Detective" ]
      ~extra_keywords:[ First_strike ]
      ~triggers:
        [ partner_with "Madame Vastra"
        ; trig
            ~label:"Training"
            (Trigger_event.attacks
               ~minimum:2
               ~attacker:
                 (And [ Self; Power (Lt, Greatest_power (And [ Attacking; Not Self ])) ])
               ())
            (Core plus)
        ; on_sacrifice
            (Or [ Has_subtype Clue; Has_subtype Food ])
            "Put a counter on another creature"
            (plus_target (yours (Not Self)))
        ]
  ; creature
      "Madame Vastra"
      [ "Lizard"; "Detective" ]
      ~statics:[ Combat_requirement `Be_blocked ]
      ~triggers:
        [ partner_with "Jenny Flint"
        ; trig
            ~label:"Create a Clue and a Food"
            (Dies (And [ Has_type Creature; Damaged_by_source_this_turn ]))
            (Core (each Token_spec.[ clue; food ]))
        ]
  ; creature
      "Briarbridge Patrol"
      [ "Human"; "Warrior" ]
      ~triggers:
        [ trig
            ~label:"Investigate"
            (Deals_damage
               { pattern = To_one_or_more_creatures_from Self
               ; kind = Either
               ; exact_amount = None
               })
            (Core investigate)
        ; trig
            ~label:"Put a creature onto the battlefield"
            ~condition:(Controller_sacrificed (Clue, 3))
            (Step_begins (End_step, Any))
            (Core
               (Choose_cards
                  { who = Controller
                  ; from_zone = `Hand
                  ; filter = Has_type Creature
                  ; min = 0
                  ; max = Some 1
                  ; destination = `Battlefield
                  ; prompt = "Choose a creature to put onto the battlefield"
                  ; decline = None
                  }))
        ]
  ; creature
      "Daring Sleuth"
      [ "Human"; "Rogue" ]
      ~triggers:[ on_clue "Transform" (Transform `In_place) ]
      ~faces:
        (transforming
           "Bearer of Overwhelming Truths"
           ~is_legendary:false
           ~types:[ Creature ]
           ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
           ~power:3
           ~toughness:2
           ~extra_keywords:[ Prowess ]
           ~triggers:
             [ trig
                 ~label:"Investigate"
                 (Trigger_event.damage ~kind:Combat Self (Player Any))
                 (Core investigate)
             ])
  ; card
      "Torch the Witness"
      ~mana_cost_override:(mc ~x_count:1 [ R ])
      ~spell:
        (resolves
           (Sequence
              [ Deal_damage (Target (`Creature Any), Scale (2, X))
              ; If { cond = Dealt_excess_damage; then_ = investigate; else_ = Nop }
              ]))
  ; card
      "Campsite Cuisine"
      ~triggers:
        [ trig
            ~label:"Create a Food"
            (Trigger_event.enters
               (Or [ Self; yours (And [ Has_type Creature; Legendary ]) ]))
            (Core food)
        ; trig
            ~label:"Sacrifice X Foods?"
            (Trigger_event.attacks ~player:You ())
            (Core
               (May
                  (Reflexive_sacrifice
                     { filter = Has_subtype Food
                     ; count = `X
                     ; label = "Strengthen attacking creatures"
                     ; body =
                         this_turn
                           (Up_to (`Creature Attacking, Trigger_amount))
                           [ Modify_pt (Const 3, Const 3)
                           ; Add_keyword Trample
                           ; Add_keyword Indestructible
                           ]
                     })))
        ]
  ; creature
      "The Fugitive Doctor"
      [ "Time Lord"; "Doctor" ]
      ~triggers:
        [ investigates
        ; trig
            ~label:"Sacrifice a Clue?"
            (Trigger_event.attacks ~attacker:Self ())
            (Core
               (May
                  (Reflexive_sacrifice
                     { filter = Has_subtype Clue
                     ; count = `Fixed 1
                     ; label = "Grant flashback"
                     ; body =
                         Grant_play_permission
                           { cards =
                               Flashback_card
                                 ( `Own_gy_card (Or [ Has_type Instant; Has_type Sorcery ])
                                 , mc ~generic:2 [ R; G ] )
                           ; duration = Until_end_of_turn
                           ; lands = false
                           ; free_cast = false
                           ; stack_exit = Exile_on_exit
                           }
                     })))
        ]
  ; (let gift =
       choice
         "Choose a gift"
         [ "Give another creature a counter", plus_target (Not Self)
         ; "Create a Food", food
         ; "Create a Treasure", treasure
         ]
     in
     creature
       "Galadriel, Gift-Giver"
       [ "Elf"; "Noble" ]
       ~triggers:
         [ on_entry "Choose a gift" gift
         ; trig
             ~label:"Choose a gift"
             (Trigger_event.attacks ~attacker:Self ())
             (Core gift)
         ])
  ; card
      "Leaves from the Vine"
      ~subtypes:[ Saga ]
      ~statics:
        [ Saga_chapters
            [ Sequence [ Mill (Controller, Const 3); food ]
            ; add_counters
                ~target:(Up_to (`Creature (Controlled_by You), Const 2))
                Plus_one
                (Const 1)
            ; If
                { cond = Graveyard_contains (Or [ Has_type Creature; Has_subtype Lesson ])
                ; then_ = Draw (Controller, Const 1)
                ; else_ = Nop
                }
            ]
        ]
  ; card
      "Stew the Coneys"
      ~spell:
        (resolves
           (Sequence
              [ Deal_damage
                  ( From_creature
                      (`Creature (Controlled_by You), `Creature (Not (Controlled_by You)))
                  , Sum_power Self )
              ; food
              ]))
  ; (let eligible = Object_filter.Or [ Has_type Artifact; Has_type Creature ] in
     card
       "Oko, Thief of Crowns"
       ~is_planeswalker:true
       ~statics:[ Entry (Counters (Loyalty, Const 4)) ]
       ~activated:
         [ loyalty 2 "Create a Food" food
         ; loyalty
             1
             "Turn an artifact or creature into an Elk"
             (Apply_continuous
                { target = Target (`Permanent eligible)
                ; duration = Permanent_indefinite
                ; mods =
                    [ Set_types_and_subtypes
                        { types = [ Creature ]; subtypes = [ Creature_type "Elk" ] }
                    ; Set_colors [ G ]
                    ; Remove_all_abilities
                    ; Set_base_pt (Const 3, Const 3)
                    ]
                })
         ; loyalty
             (-5)
             "Exchange control"
             (Change_control
                { control =
                    Exchange_between
                      ( `Permanent (yours eligible)
                      , `Creature (And [ Controlled_by Opponent; Power (Le, Const 3) ]) )
                ; duration = Permanent_indefinite
                ; on_change = None
                })
         ])
  ; (let target =
       `Own_gy_card (Object_filter.Or [ Has_type Instant; Has_type Sorcery ])
     in
     let recover = Core_effect.Move_object (From_graveyard (target, `Hand)) in
     creature
       "Tamiyo, Inquisitive Student"
       [ "Moonfolk"; "Wizard" ]
       ~extra_keywords:[ Flying ]
       ~triggers:
         [ trig
             ~label:"Investigate"
             (Trigger_event.attacks ~attacker:Self ())
             (Core investigate)
         ; trig
             ~label:"Exile and return transformed"
             (Draw_card (You, Some 3))
             (Core (Transform `Exile_return))
         ]
       ~faces:
         (transforming
            "Tamiyo, Seasoned Scholar"
            ~types:[ Enchantment ]
            ~is_planeswalker:true
            ~statics:[ Entry (Counters (Loyalty, Const 2)) ]
            ~activated:
              [ loyalty
                  2
                  "Weaken attackers until your next turn"
                  (Schedule_delayed_trigger
                     { event = Attacks_until_next_turn { include_planeswalkers = true }
                     ; whose = You
                     ; controller = Controller
                     ; source_zone = None
                     ; label = "Attacking creature gets -1/-0"
                     ; body =
                         this_turn Event_permanent [ Modify_pt (Const (-1), Const 0) ]
                     })
              ; loyalty
                  (-3)
                  "Return an instant or sorcery"
                  (If
                     { cond = Graveyard_target_matches (target, Has_color G)
                     ; then_ =
                         Sequence
                           [ recover
                           ; Add_mana
                               { mana = Any_color
                               ; amount = Const 1
                               ; retention = Until_step_end
                               }
                           ]
                     ; else_ = recover
                     })
              ; loyalty
                  (-7)
                  "Draw half your library and get an emblem"
                  (Sequence
                     [ Draw (Controller, Half_rounded_up Controller_library_size)
                     ; Player_rule (`Max_hand_size (None, true))
                     ])
              ]))
  ; creature
      "Bilbo, Fellow Conspirator"
      [ "Halfling"; "Citizen" ]
      ~statics:
        [ Replace_tokens { subtypes = [ Food ]; instead = Token_spec.[ food; treasure ] }
        ]
  ; creature
      "Bakersbane Duo"
      [ "Squirrel"; "Raccoon" ]
      ~triggers:
        [ creates_food
        ; trig
            ~label:"Expend 4"
            (Trigger_event.cast ~expend:4 Any)
            (Core (this_turn (Matching Self) [ Modify_pt (Const 1, Const 1) ]))
        ]
  ; creature
      "Bosco, Just a Bear"
      [ "Bear" ]
      ~triggers:
        [ on_entry
            "Create a Food for each legendary creature"
            (create_token
               Token_spec.food
               ~count:(Count_objects (yours (And [ Legendary; Has_type Creature ]))))
        ]
      ~activated:
        [ sacrifice_food
            (mc ~generic:2 [ G ])
            "Two counters and trample"
            (Sequence
               [ add_counters Plus_one (Const 2)
               ; this_turn (Matching Self) [ Add_keyword Trample ]
               ])
        ]
  ; creature
      "Briarbridge Tracker"
      [ "Human"; "Scout" ]
      ~extra_keywords:[ Vigilance ]
      ~triggers:[ investigates ]
      ~statics:
        [ grant
            ~cond:(Compare (Count_objects (yours Token), Gt, Const 0))
            Self
            [ Modify_pt (Const 2, Const 0) ]
        ]
  ; card
      "Confirm Suspicions"
      ~spell:(resolves (Sequence [ counter (`Spell Any); investigate_n (Const 3) ]))
  ; card
      "Confront the Unknown"
      ~spell:
        (resolves
           (Sequence
              [ investigate
              ; this_turn creature_target [ Modify_pt (clue_count, clue_count) ]
              ]))
  ; card
      "Creeping Crystal Coating"
      ~subtypes:[ Aura ]
      ~extra_keywords:[ Flash ]
      ~spell:(Permanent_aura { enchant = `Creature Any })
      ~statics:
        [ grant
            Attached_to_source
            [ Modify_pt (Const 0, Const 3); Grant_ability (Create_on_attack Food) ]
        ]
  ; card
      "Cunning Maneuver"
      ~spell:
        (resolves
           (Sequence [ this_turn creature_target [ Modify_pt (Const 3, Const 1) ]; clue ]))
  ; creature "Curious Pair" [ "Human"; "Peasant" ] ~faces:(adventure "Treats to Share")
  ; creature
      "Hollow Scavenger"
      [ "Wolf" ]
      ~faces:(adventure "Bakery Raid")
      ~activated:
        [ sacrifice_food
            ~once_per_turn:true
            (mc ~generic:1 [])
            "+2/+2"
            (this_turn (Matching Self) [ Modify_pt (Const 2, Const 2) ])
        ]
  ; card
      "Secrets of the Key"
      ~alt_costs:[ Flashback (mc ~generic:3 [ U ]) ]
      ~spell:
        (resolves
           (If
              { cond = Cast_from Graveyard
              ; then_ = investigate_n (Const 2)
              ; else_ = investigate
              }))
  ; card
      "Jet's Brainwashing"
      ~additional_costs:[ Kicker (mc ~generic:3 []) ]
      ~spell:
        (resolves
           (Sequence
              [ this_turn creature_target [ Cant_block ]
              ; If
                  { cond = Kicked
                  ; then_ =
                      Sequence
                        [ Change_control
                            { control = Take (`Creature Any)
                            ; duration = Until_end_of_turn
                            ; on_change = None
                            }
                        ; untap creature_target
                        ; this_turn creature_target [ Add_keyword Haste ]
                        ]
                  ; else_ = Nop
                  }
              ; clue
              ]))
  ; card
      "Replicator"
      ~triggers:[ creates_food ]
      ~activated:
        [ tap
            ~mana:(mc ~generic:2 [])
            "Copy a token"
            (Create_copy
               { who = Controller
               ; copy = `Permanent (yours Token)
               ; tapped = true
               ; nonlegendary = false
               ; base_pt = None
               })
        ]
  ; creature
      "Elanor Gardner"
      [ "Halfling"; "Scout" ]
      ~triggers:
        [ creates_food
        ; trig
            ~label:"Search for a basic land"
            ~condition:(Controller_sacrificed (Food, 1))
            (Step_begins (End_step, You))
            (Core (land_search ~optional:true ()))
        ]
  ; card
      "Fae Offering"
      ~triggers:
        [ trig
            ~label:"Create a Clue, a Food and a Treasure"
            ~condition:Controller_cast_creature_and_noncreature
            (Step_begins (End_step, Any))
            (Core (each trio))
        ]
  ; card
      "Five Hundred Year Diary"
      ~subtypes:[ Clue; Book ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Counted (Color U, clue_count) ]
      ~activated:[ sacrifice_draw ~blood:false ]
  ; creature
      "Osgood, Operation Double"
      [ "Human"; "Alien"; "Shapeshifter" ]
      ~mana_abilities:[ Restricted (Colorless, Has_type Artifact) ]
      ~triggers:
        [ trig
            ~label:"Create a nonlegendary copy"
            (Trigger_event.cast Self)
            (Core
               (Create_copy
                  { who = Controller
                  ; copy = `Source
                  ; nonlegendary = true
                  ; tapped = false
                  ; base_pt = None
                  }))
        ; trig
            ~label:"Paradox"
            (Trigger_event.cast ~origin:`Outside_hand Any)
            (Core investigate)
        ]
  ; card
      "Archway of Innovation"
      ~mana_abilities:[ Simple_colors [ U ] ]
      ~land_etb:(Untapped_if_control (Has_basic_land_type Island, 1))
      ~activated:
        [ tap
            ~mana:(mc [ U ])
            "Next spell has improvise"
            (Grant_next_cast_keyword `Improvise)
        ]
  ; card
      "Path of Ancestry"
      ~land_etb:Always_tapped
      ~mana_abilities:[ Commander_color_scry 1 ]
  ; card
      "Fleeting Memories"
      ~triggers:
        [ investigates; on_clue "Mill three" (Mill (Target (`Player Any), Const 3)) ]
  ; creature "Floodhound" [ "Elemental"; "Dog" ] ~activated:[ tap_investigate 3 ]
  ; card "Follow the Bodies" ~extra_keywords:[ Gravestorm ] ~spell:(resolves investigate)
  ; creature
      "Forecasting Fortune Teller"
      [ "Human"; "Advisor"; "Ally" ]
      ~triggers:[ on_entry "Create a Clue" clue ]
  ; creature
      "Forensic Gadgeteer"
      [ "Vedalken"; "Artificer"; "Detective" ]
      ~triggers:
        [ trig
            ~label:"Investigate"
            (Trigger_event.cast (Has_type Artifact))
            (Core investigate)
        ]
      ~statics:
        [ Activation_cost_modifier
            { filter = yours (Has_type Artifact); reduction = Const 1; minimum = 1 }
        ]
  ; creature
      "Gilded Goose"
      [ "Bird" ]
      ~extra_keywords:[ Flying ]
      ~triggers:[ creates_food ]
      ~activated:
        [ tap ~mana:(mc ~generic:1 [ G ]) "Create a Food" food
        ; act
            ~label:"Sacrifice a Food for mana"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; sacrifice_matching = Activation_cost.sacrifice (Has_subtype Food)
              }
            (Core
               (Add_mana
                  { mana = Any_color; amount = Const 1; retention = Until_step_end }))
        ]
  ; creature
      "Gleaming Geardrake"
      [ "Drake" ]
      ~extra_keywords:[ Flying ]
      ~triggers:
        [ investigates; on_sacrifice (Has_type Artifact) "Put a +1/+1 counter" plus ]
  ; creature
      "Graf Mole"
      [ "Mole"; "Beast" ]
      ~triggers:[ on_clue "Gain 3 life" (Gain_life (Controller, Const 3)) ]
  ; card
      "Hard Evidence"
      ~spell:(resolves (Sequence [ create_token (token "Crab" [ U ] 0 3); investigate ]))
  ; card
      "Hold for Questioning"
      ~subtypes:[ Aura ]
      ~spell:(Permanent_aura { enchant = `Damageable_permanent Any })
      ~triggers:
        [ on_entry
            "Tap enchanted permanent and investigate"
            (Sequence
               [ Set_status
                   { target = Matching Attached_to_source; action = `Tap; up_to = None }
               ; investigate
               ])
        ]
      ~statics:[ grant Attached_to_source [ Restrict Untap_step; Restrict Activate ] ]
  ; card "Hot Dog Cart" ~mana_abilities:[ Any_color ] ~triggers:[ creates_food ]
  ; creature
      "Knowledge Seeker"
      [ "Fox"; "Spirit" ]
      ~extra_keywords:[ Vigilance ]
      ~triggers:
        [ trig ~label:"Second card" (Draw_card (You, Some 2)) (Core plus)
        ; trig ~label:"Create a Clue" (Dies Self) (Core clue)
        ]
  ; creature
      "Lonis, Cryptozoologist"
      [ "Snake"; "Elf"; "Scout" ]
      ~triggers:
        [ trig
            ~label:"Investigate"
            (Trigger_event.enters
               ~controller:You
               (And [ Has_type Creature; Not Token; Not Self ]))
            (Core investigate)
        ]
      ~activated:
        [ act
            ~label:"Sacrifice X Clues to reveal cards"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; sacrifice_matching =
                  Activation_cost.sacrifice ~count:`X (Has_subtype Clue)
              }
            (Core
               (Look_at
                  (Reveal_for_battlefield
                     { target = `Player Opponent
                     ; count = X
                     ; filter = And [ Not (Has_type Land); Mana_value (Le, X) ]
                     })))
        ]
  ; creature
      "Lonis, Genetics Expert"
      [ "Snake"; "Elf"; "Detective" ]
      ~mana_cost_override:(mc ~generic:1 ~hybrid:[ G, U; G, U ] [])
      ~triggers:
        [ evolve plus
        ; trig
            ~label:"Investigate for each counter"
            (Counter_added (Self, Some Plus_one))
            (Core (investigate_n Trigger_amount))
        ; on_clue "Put a counter on another creature" (plus_target (yours (Not Self)))
        ]
  ; card "Magnifying Glass" ~mana_abilities:colorless ~activated:[ tap_investigate 4 ]
  ; card
      "Many Partings"
      ~spell:
        (resolves
           (Sequence
              [ search_and_reveal ~to_zone:Hand (And [ Basic; Has_type Land ]); food ]))
  ; creature
      "Martha Jones"
      [ "Human"; "Cleric" ]
      ~triggers:
        [ investigates
        ; on_clue
            "Cannot be blocked"
            (Up_to_one_target
               { chosen =
                   Sequence
                     [ this_turn (Matching Self) evasive
                     ; this_turn (Target (`Creature (Not Self))) evasive
                     ]
               ; declined = this_turn (Matching Self) evasive
               ; labels = None
               })
        ]
  ; creature
      "Michelangelo, the Heart"
      [ "Mutant"; "Ninja"; "Turtle" ]
      ~extra_keywords:[ Trample ]
      ~triggers:
        [ trig
            ~label:"Raid"
            ~condition:Controller_attacked
            (Step_begins (Postcombat_main, You))
            (Core (Sequence [ plus_target Any; food ]))
        ]
  ; creature
      "Neelix, Moral Support"
      [ "Talaxian"; "Advisor" ]
      ~triggers:
        [ creates_food; trig ~label:"Life gain" (Life_change (You, `Gain)) (Core plus) ]
  ; card
      "Night of the Sweets' Revenge"
      ~triggers:[ creates_food ]
      ~statics:[ grant foods [ Grant_ability (Tap_for_mana (Color G)) ] ]
      ~activated:
        [ act
            ~label:"Give creatures +X/+X"
            ~timing:Sorcery_speed
            ~cost:
              { Activation_cost.empty with
                sacrifice_self = true
              ; mana = mc ~generic:5 [ G; G ]
              }
            (Core
               (this_turn
                  (Matching (yours (Has_type Creature)))
                  [ Modify_pt (Count_objects foods, Count_objects foods) ]))
        ]
  ; card
      "Ninja Pizza"
      ~statics:[ grant foods [ Grant_ability Sacrifice_for_any_color ] ]
      ~triggers:
        [ trig ~label:"Create a Food" (Step_begins (Postcombat_main, You)) (Core food) ]
  ; card
      "Nuka-Cola Vending Machine"
      ~activated:[ tap ~mana:(mc ~generic:1 []) "Create a Food" food ]
      ~triggers:
        [ on_food
            "Create a tapped Treasure"
            (create_token { Token_spec.treasure with tapped = true })
        ]
  ; creature
      "Piper Wright, Publick Reporter"
      [ "Human"; "Detective" ]
      ~triggers:
        [ trig
            ~label:"Investigate for damage"
            (Trigger_event.damage ~kind:Combat Self (Player Any))
            (Core (investigate_n Trigger_amount))
        ; on_clue "Put a +1/+1 counter" (plus_target (Controlled_by You))
        ]
  ; card
      "Return from the Wilds"
      ~spell:
        (resolves
           (choice
              ~count:2
              "Choose two"
              [ "Search for a basic land", land_search ()
              ; "Create a Human", create_token (token "Human" [ W ] 1 1)
              ; "Create a Food", food
              ]))
  ; creature
      "Sam Kirk, Xenoanthropologist"
      [ "Human"; "Scientist" ]
      ~triggers:
        [ trig
            ~label:"Investigate"
            (Trigger_event.cast ~caster:Opponent (Has_type Creature))
            (Core investigate)
        ]
  ; creature
      "Senator Peacock"
      [ "Human"; "Advisor" ]
      ~statics:
        [ grant (yours (Has_type Artifact)) [ Add_subtype Clue; Grant_ability Clue_draw ]
        ]
      ~triggers:[ on_clue "Cannot be blocked" (this_turn creature_target evasive) ]
  ; creature
      "Sharp-Eyed Rookie"
      [ "Human"; "Detective" ]
      ~extra_keywords:[ Vigilance ]
      ~triggers:[ evolve (Sequence [ plus; investigate ]) ]
  ; creature
      "Starfleet Security"
      [ "Human"; "Officer" ]
      ~extra_keywords:[ Haste ]
      ~triggers:
        [ trig
            ~condition:Controllers_turn
            ~label:"Investigate"
            (Dies Self)
            (Core investigate)
        ]
  ; creature
      "The Third Doctor"
      [ "Time Lord"; "Doctor" ]
      ~extra_keywords:[ Trample ]
      ~statics:
        [ (let n =
             Quantity.Count_objects (yours (And [ Token; Not (Has_type Creature) ]))
           in
           grant Self [ Modify_pt (n, n) ])
        ]
      ~triggers:
        [ on_entry
            "Create a token"
            (Choose_in_turn
               { who = Controller
               ; header = "Choose a token"
               ; choices = [ "Clue", clue; "Food", food; "Treasure", treasure ]
               })
        ]
  ; card "They Went This Way" ~spell:(resolves (Sequence [ land_search (); investigate ]))
  ; creature
      "Tireless Tracker"
      [ "Human"; "Scout" ]
      ~triggers:
        [ trig
            ~label:"Landfall"
            (Trigger_event.enters ~controller:You (Has_type Land))
            (Core investigate)
        ; on_clue "Put a +1/+1 counter" plus
        ]
  ; card
      "Ulvenwald Mysteries"
      ~triggers:
        [ trig
            ~label:"Investigate"
            (Dies (yours (And [ Has_type Creature; Not Token ])))
            (Core investigate)
        ; on_clue
            "Create a Human Soldier"
            (create_token (token "Human Soldier" [ W ] 1 1))
        ]
  ; card
      "Tamiyo's Journal"
      ~subtypes:[ Book ]
      ~triggers:
        [ trig ~label:"Investigate" (Step_begins (Upkeep, You)) (Core investigate) ]
      ~activated:
        [ act
            ~label:"Sacrifice three Clues to search"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; sacrifice_matching =
                  Activation_cost.sacrifice ~count:(`Fixed 3) (Has_subtype Clue)
              }
            (Core
               (Search_library
                  { who = Controller
                  ; filter = Any
                  ; to_zone = Hand
                  ; to_top = false
                  ; tapped = false
                  ; count = 1
                  ; reveal = false
                  ; optional = false
                  ; shuffle = true
                  ; by_controller = false
                  }))
        ]
  ; card
      "Transmutation Font"
      ~activated:
        [ tap
            "Create a token"
            (choice
               "Choose a token"
               [ "Blood", create_token Token_spec.blood; "Clue", clue; "Food", food ])
        ; act
            ~label:"Sacrifice three artifact tokens with different names"
            ~timing:Sorcery_speed
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:3 []
              ; tap_self = true
              ; sacrifice_matching =
                  Activation_cost.sacrifice
                    ~count:(`Fixed 3)
                    ~different_names:true
                    (And [ Token; Has_type Artifact ])
              }
            (Core (search_and_reveal ~to_zone:Battlefield (Has_type Artifact)))
        ]
  ; creature
      "Unlucky Cabbage Merchant"
      [ "Human"; "Citizen" ]
      ~triggers:
        [ creates_food
        ; on_food
            "Search for a basic land and put this creature on the bottom"
            (May
               (Sequence
                  [ search_and_reveal
                      ~to_zone:Battlefield
                      ~tapped:true
                      ~shuffle:false
                      (And [ Basic; Has_type Land ])
                  ; Move_object (Source (`Battlefield, `Library_bottom))
                  ; Randomize `Shuffle
                  ]))
        ]
  ; card
      "Witch's Oven"
      ~activated:
        [ act
            ~label:"Sacrifice a creature to create Food"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; sacrifice_matching = Activation_cost.sacrifice (Has_type Creature)
              }
            (Core
               (If
                  { cond =
                      Check
                        (Compare (Previous_matching (Toughness (Ge, Const 4)), Gt, Const 0))
                  ; then_ = create_token Token_spec.food ~count:(Const 2)
                  ; else_ = food
                  }))
        ]
  ; card
      "Wolf's Quarry"
      ~spell:
        (resolves
           (create_token
              ~count:(Const 3)
              (token "Boar" [ G ] 1 1 ~abilities:[ Dies_create Food ])))
  ; shock_land "Breeding Pool" Island Forest
  ; room "Dining Room" [ R; G ]
  ; slow_land "Dreamroot Cascade" G U
  ; card
      "Frontier Bivouac"
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ G; U; R ] ]
  ; check_land "Hinterland Harbor" Forest Island
  ; card
      "Ketria Triome"
      ~subtypes:[ Basic Island; Basic Mountain; Basic Forest ]
      ~land_etb:Always_tapped
      ~cycling:(mc ~generic:3 [])
      ~mana_abilities:[ Simple_colors [ G; U; R ] ]
  ; card
      "Gingerbread Cabin"
      ~subtypes:[ Basic Forest ]
      ~mana_abilities:[ Simple_colors [ G ] ]
      ~land_etb:(Untapped_if_control (Has_basic_land_type Forest, 3))
      ~triggers:
        [ trig
            ~label:"Create a Food"
            ~requires_untapped:true
            (Trigger_event.enters Self)
            (Core food)
        ]
  ; card
      "The Shire"
      ~mana_abilities:[ Simple_colors [ G ] ]
      ~land_etb:(Untapped_if_control (And [ Has_type Creature; Legendary ], 1))
      ~activated:
        [ act
            ~label:"Tap a creature to create a Food"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; tap_matching = Some (Has_type Creature)
              ; mana = mc ~generic:1 [ G ]
              }
            (Core food)
        ]
  ; room "Kitchen" [ G; U ]
  ; room "Library" [ U; R ]
  ; bond_land "Rejuvenating Springs" G U
  ; card
      "Rogue's Passage"
      ~mana_abilities:colorless
      ~activated:
        [ tap
            ~mana:(mc ~generic:4 [])
            "Cannot be blocked"
            (this_turn creature_target evasive)
        ]
  ; card
      "Temple of Mystery"
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ G; U ] ]
      ~triggers:[ on_entry "Scry 1" (Look_at (Scry 1)) ]
  ; card
      "Vineglimmer Snarl"
      ~land_etb:(Untapped_if_reveal [ Forest; Island ])
      ~mana_abilities:[ Simple_colors [ G; U ] ]
  ; pain_land "Yavimaya Coast" G U
  ]
;;

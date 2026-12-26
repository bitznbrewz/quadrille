open! Core
open Quadrille_protocol
open Cr_types
open Cr_dsl_types

(* One set of portable instructions serves the preset, imported lists, and copies cast by
   a different player. The printing controls the Visit lights. *)
let defs : Card_def.t list =
  let open Card.Color in
  let open Core_effect in
  let card = base_def ~coverage:Full in
  let spell ?alt_costs ?additional_costs name body =
    card ?alt_costs ?additional_costs name ~spell:(resolves body)
  in
  let spells = Object_filter.Or [ Has_type Instant; Has_type Sorcery ] in
  let yours filter = Object_filter.And [ Controlled_by You; filter ] in
  let on_spell label body = trig ~label (Trigger_event.cast spells) (Core body) in
  let etb label body = trig ~label (Trigger_event.enters Self) (Core body) in
  let creature ?(extra_keywords = []) ?statics ?activated ?triggers name types =
    card
      name
      ~subtypes:(List.map types ~f:(fun s -> Subtype.Creature_type s))
      ~extra_keywords
      ?statics
      ?activated
      ?triggers
  in
  let token ?(types = [ Card.Card_type.Creature ]) ?(keywords = []) subtypes colors p t
    : Token_spec.t
    =
    { name = String.concat ~sep:" " subtypes ^ " Token"
    ; types
    ; subtypes = List.map subtypes ~f:(fun s -> Subtype.Creature_type s)
    ; colors
    ; power = Some p
    ; toughness = Some t
    ; keywords
    ; tapped = false
    ; abilities = []
    }
  in
  let treasure = create_token Token_spec.treasure in
  let draw n = Draw (Controller, Const n) in
  let loot who =
    Sequence [ Draw (who, Const 2); Discard { who; count = Const 2; filter = Any } ]
  in
  let rummage name n =
    spell
      ~additional_costs:[ Discard_card ]
      name
      (if Int.equal n 0
       then draw 2
       else Sequence [ draw 2; create_token ~count:(Const n) Token_spec.treasure ])
  in
  let modal n header modes =
    Modal { header; presentation = `Printed; min_choices = n; max_choices = n; modes }
  in
  let player : Recipient.player = Target (`Player Any) in
  let creature_target = `Creature Object_filter.Any in
  let damage n = Deal_damage (Target (`Damageable (Any, Any)), Const n) in
  let damage_creature n = Deal_damage (Target creature_target, Const n) in
  let destroy_artifact = destroy (`Permanent (Has_type Artifact)) in
  let opponents n = damage_each ~players:(Each Opponent) (Const n) in
  let ritual n =
    Add_mana { mana = Fixed (Color R); amount = Const n; retention = Until_step_end }
  in
  let extra_turn = Extra (`Turn Controller) in
  let select look take = Look_at (Choose_from_top { look; take; rest = `Bottom }) in
  let search
    ?(who = Recipient.Controller)
    ?(by_controller = false)
    ?(shuffle = true)
    ?(reveal = true)
    filter
    to_zone
    =
    Search_library
      { who
      ; filter
      ; to_zone
      ; to_top = true
      ; tapped = false
      ; count = 1
      ; reveal
      ; optional = false
      ; shuffle
      ; by_controller
      }
  in
  let wish ty prompt =
    Sequence
      [ Choose_cards
          { who = Controller
          ; from_zone = `Wishboard
          ; filter = Has_type ty
          ; min = 0
          ; max = Some 1
          ; destination = `Hand
          ; prompt
          ; decline = Some "Decline"
          }
      ; Move_object (Source (`Stack, `Exile))
      ]
  in
  let gain = Effect.Core (Gain_life (Controller, Const 1)) in
  let owned_creatures = yours (Has_type Creature) in
  let foe_creatures = Object_filter.And [ Has_type Creature; Controlled_by Opponent ] in
  let your_target = Recipient.Target (`Creature (Controlled_by You)) in
  let open_ride = Move_object Open_attraction in
  let sticker =
    Coverage_tier.Partial
      "Sticker placement requires Unfinity sticker sheets (not modeled)"
  in
  let visit ?(coverage = Coverage_tier.Full) name body =
    base_def
      ~coverage
      name
      ~subtypes:[ Attraction ]
      ~triggers:
        [ trig ~label:("Visit — " ^ name) (Object_action (`Visit, Self)) (Core body) ]
  in
  let pump n = this_turn (Matching owned_creatures) [ Modify_pt (Const n, Const 0) ] in
  let on_roll ?condition label body =
    trig ~label ?condition (Player_action (`Roll, You)) (Core body)
  in
  let level cost n =
    act
      ~label:(sprintf "Level %d" n)
      ~timing:Sorcery_speed
      ~cost:
        { Activation_cost.empty with
          mana = cost
        ; requires = Compare (Source_level, Eq, Const (n - 1))
        }
      (Core (Set_status { target = Matching Self; action = `Gain_level; up_to = None }))
  in
  let advantage = Static_def.Replace `Ignore_lowest in
  let luck = Counter_kind.Generic "luck" in
  let when_at_least q n body =
    If { cond = Check (Compare (q, Ge, Const n)); then_ = body; else_ = Nop }
  in
  let midway = Counter_kind.Generic "midway" in
  let cast_now from_zone filter =
    Cast_now { from_zone; filter; cost = Cr_mana_cost.zero; put_lands = false }
  in
  let mastery exile =
    Sequence
      [ exile
      ; cast_now `Copies_of_previous spells
      ; Move_object (Source (`Stack, `Exile))
      ]
  in
  let animate target =
    Sequence
      [ Apply_continuous
          { target
          ; mods = [ Add_type Creature; Set_base_pt (Const 0, Const 0) ]
          ; duration = Permanent_indefinite
          }
      ; add_counters ~target:Previous_permanents Plus_one (Const 4)
      ]
  in
  let noncreature_artifact = yours (And [ Has_type Artifact; Not (Has_type Creature) ]) in
  let delayed_move ?(if_present = false) ~whose ~zone ~label action =
    let links = if if_present then `Previous_if_present else `Previous in
    Schedule_delayed_trigger
      { event = Linked_step (End_step, zone, links)
      ; whose
      ; controller = Controller
      ; source_zone = None
      ; label
      ; body = Move_object (Linked action)
      }
  in
  let first_mate =
    { (token [ "Monkey"; "Pirate" ] [ R ] 2 1) with name = "First Mate Ragavan" }
  in
  let tap_for_spells kind amount =
    grant
      (yours (Has_type kind))
      [ Grant_ability (Tap_for_spells { amount; types = [ Instant; Sorcery ] }) ]
  in
  let suspend time cost = Alt_cost.Suspend { time; cost; no_mana_cost = true } in
  let blast n = damage_each ~players:(Each Opponent) ~objects:foe_creatures (Const n) in
  [ spell ~alt_costs:[ suspend 4 (mc [ U ]) ] "Ancestral Vision" (Draw (player, Const 3))
  ; spell
      ~alt_costs:[ suspend 3 (mc ~generic:1 [ U; U ]) ]
      "Inevitable Betrayal"
      (search
         ~who:(Target (`Player Opponent))
         ~by_controller:true
         ~reveal:false
         (Has_type Creature)
         Battlefield)
  ; spell
      ~alt_costs:[ Foretell (mc ~generic:4 [ R; R ]) ]
      "Delayed Blast Fireball"
      (If { cond = Cast_from Exile; then_ = blast 5; else_ = blast 2 })
  ; spell
      "Ensnared by the Mara"
      (Choose_in_turn
         { who = Each Opponent
         ; header = "Face a villainous choice"
         ; choices =
             [ ( "Exile through the first nonland card. The caster may cast it for free."
               , Sequence
                   [ Move_object
                       (Exile_top (Each Affected_player, `Until (Not (Has_type Land))))
                   ; cast_now `Last_exiled (Not (Has_type Land))
                   ] )
             ; ( "Exile four cards and take damage equal to their total mana value."
               , Sequence
                   [ Move_object (Exile_top (Each Affected_player, `Count (Const 4)))
                   ; Deal_damage (Affected_player, Previous_mana_value)
                   ] )
             ]
         })
  ; card
      "Fiery Inscription"
      ~triggers:
        [ etb "The Ring tempts you" (Player_rule `Ring_tempts)
        ; on_spell "Deal 2 damage to each opponent" (opponents 2)
        ]
  ; creature
      "Galazeth Prismari"
      [ "Elder"; "Dragon" ]
      ~extra_keywords:[ Flying ]
      ~triggers:[ etb "Create a Treasure" treasure ]
      ~statics:[ tap_for_spells Artifact 1 ]
  ; card
      "Resonating Lute"
      ~statics:[ tap_for_spells Land 2 ]
      ~activated:
        [ act
            ~label:"Draw a card"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; requires = Compare (Controller_hand_size, Ge, Const 7)
              }
            (Core (draw 1))
        ]
  ; creature
      "Baral and Kari Zev"
      [ "Human" ]
      ~extra_keywords:[ First_strike; Menace ]
      ~triggers:
        [ trig
            ~label:"Cast a lesser spell or create First Mate Ragavan"
            ~condition:
              (Enabled (Compare (Instants_sorceries_cast_this_turn, Eq, Const 1)))
            (Trigger_event.cast ~amount:`Mana_value spells)
            (Core
               (Sequence
                  [ cast_now `Hand_sharing_type (Mana_value (Lt, Trigger_amount))
                  ; If
                      { cond = Check (Compare (Previous_count, Eq, Const 0))
                      ; else_ = Nop
                      ; then_ =
                          Sequence
                            [ Create_token
                                { who = Controller
                                ; tokens = `Legendary first_mate
                                ; count = Const 1
                                }
                            ; this_turn Previous_permanents [ Add_keyword Haste ]
                            ]
                      }
                  ]))
        ]
  ; creature
      "Knuckles the Echidna"
      [ "Echidna"; "Warrior" ]
      ~extra_keywords:[ Double_strike; Trample; Haste ]
      ~triggers:
        [ trig
            ~label:"Create a Treasure"
            (Deals_damage
               { pattern = To_player_from_group owned_creatures
               ; kind = Combat
               ; exact_amount = None
               })
            (Core treasure)
        ; trig
            ~label:"Treasure Hunter"
            ~condition:
              (Check (Compare (Count_objects (yours (Has_type Artifact)), Ge, Const 30)))
            (Step_begins (Upkeep, You))
            (Core (Win_game Controller))
        ]
  ; visit
      "Hall of Mirrors"
      (Create_copy
         { who = Controller
         ; copy =
             `Onto_others
               (`Creature (Controlled_by You), owned_creatures, Until_end_of_turn)
         ; tapped = false
         ; nonlegendary = true
         ; base_pt = None
         })
  ; visit
      "Swinging Ship"
      (Extra
         (`After_first_combat
           ( "Untap creatures that attacked this turn"
           , untap (Matching (And [ Has_type Creature; Attacked_this_turn ])) )))
  ; card
      "Tunnel of Love"
      ~subtypes:[ Attraction ]
      ~triggers:
        [ trig
            ~label:"Visit — Tunnel of Love"
            (Object_action (`Visit, Self))
            (Special Tunnel_of_love)
        ]
  ; creature
      "Myra the Magnificent"
      [ "Human"; "Performer" ]
      ~triggers:
        [ trig
            ~label:"Open an Attraction"
            (Trigger_event.cast ~origin:(`From Hand) spells)
            (Core open_ride)
        ]
      ~activated:
        [ act
            ~label:"Exile a spell and put a midway counter on an Attraction"
            ~cost:{ Activation_cost.empty with mana = mc ~x_count:1 []; tap_self = true }
            (Core
               (Sequence
                  [ Move_object
                      (Exile_card (`Own_gy_card (And [ spells; Mana_value (Eq, X) ])))
                  ; Schedule_delayed_trigger
                      { event =
                          Visit_chosen
                            ( yours
                                (And [ Has_subtype Attraction; Not (Has_counter midway) ])
                            , midway )
                      ; whose = You
                      ; controller = Controller
                      ; source_zone = Some Battlefield
                      ; label = "Copy the exiled card"
                      ; body = cast_now `Copies_of_linked spells
                      }
                  ]))
        ]
  ; visit
      "Storybook Ride"
      (Sequence
         [ Exile_impulse
             { count = Visits_this_turn
             ; duration = Some Until_end_of_turn
             ; free_cast = false
             }
         ; delayed_move
             ~if_present:true
             ~whose:Any
             ~zone:Exile
             ~label:"Put the remaining cards on the bottom"
             `Bottom
         ])
  ; visit
      "Haunted House"
      (Sequence
         [ Move_object
             (Reanimate { target = `Own_gy_permanent (Has_type Creature); tapped = false })
         ; Apply_continuous
             { target = Previous_permanents
             ; mods = [ Add_keyword Haste ]
             ; duration = Permanent_indefinite
             }
         ; delayed_move
             ~whose:You
             ~zone:Battlefield
             ~label:"Exile the returned creature"
             `Exile
         ])
  ; spell
      "Mizzix's Mastery"
      ~alt_costs:
        [ overload
            (mc ~generic:5 [ R; R; R ])
            (Core
               (mastery (move_matching ~from_zone:(`Graveyards Controller) spells Exile)))
        ]
      (mastery (Move_object (Exile_card (`Own_gy_card spells))))
  ; spell
      "Rise and Shine"
      ~alt_costs:
        [ overload
            (mc ~generic:4 [ U; U ])
            (Core (animate (Matching noncreature_artifact)))
        ]
      (animate (Target (`Permanent noncreature_artifact)))
  ; creature
      "Bamboozling Beeble"
      [ "Beeble" ]
      ~extra_keywords:[ Protection_from_creature_type "Robot" ]
      ~activated:
        [ act
            ~label:"Choose a die to ignore on the next roll"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:1 []; tap_self = true }
            (Core (Randomize (`Next_ignore player)))
        ]
  ; card
      "Barbarian Class"
      ~subtypes:[ Class ]
      ~statics:
        [ advantage
        ; grant
            ~cond:(Compare (Source_level, Ge, Const 3))
            owned_creatures
            [ Add_keyword Haste ]
        ]
      ~activated:[ level (mc ~generic:1 [ R ]) 2; level (mc ~generic:2 [ R ]) 3 ]
      ~triggers:
        [ on_roll
            ~condition:(Enabled (Compare (Source_level, Ge, Const 2)))
            "Grant +2/+0 and menace"
            (this_turn your_target [ Modify_pt (Const 2, Const 0); Add_keyword Menace ])
        ]
  ; base_def
      ~coverage:sticker
      "Command Performance"
      ~spell:
        (resolves
           (modal
              2
              "Choose two"
              [ "Open an Attraction", open_ride
              ; "Roll to visit your Attractions", Randomize `Visit
              ; "Get two tickets", Counters (On_player (Controller, `Ticket), Const 2)
              ; "Put a sticker on a nonland permanent you own (not modeled)", Nop
              ]))
  ; creature
      "Monitor Monitor"
      [ "Human"; "Employee" ]
      ~statics:[ Replace (`Reroll (mc ~generic:1 [])) ]
      ~triggers:[ etb "Open an Attraction" open_ride ]
  ; creature "Pixie Guide" [ "Faerie" ] ~extra_keywords:[ Flying ] ~statics:[ advantage ]
  ; creature
      "Vedalken Squirrel-Whacker"
      [ "Vedalken"; "Guest" ]
      ~statics:[ Entry (Roll_base_pt 6); Replace (`Exchange_base_pt 6) ]
  ; creature
      "Wyll, Blade of Frontiers"
      [ "Human"; "Warlock" ]
      ~statics:[ advantage ]
      ~triggers:
        [ on_roll "Put a +1/+1 counter on this creature" (add_counters Plus_one (Const 1))
        ]
  ; visit
      "Balloon Stand"
      (modal
         1
         "Choose one"
         [ ( "Create a Balloon"
           , create_token (token ~keywords:[ Flying ] [ "Balloon" ] [ R ] 1 1) )
         ; ( "Sacrifice a Balloon to give target creature flying"
           , Sequence
               [ Choose_cards
                   { who = Controller
                   ; from_zone = `Battlefield
                   ; filter = Has_subtype (Creature_type "Balloon")
                   ; min = 1
                   ; max = Some 1
                   ; destination = `Sacrifice
                   ; prompt = "Sacrifice a Balloon"
                   ; decline = None
                   }
               ; when_at_least
                   Previous_count
                   1
                   (this_turn (Target creature_target) [ Add_keyword Flying ])
               ] )
         ])
  ; visit
      "Bounce Chamber"
      (Choose_cards
         { who = Controller
         ; from_zone = `Battlefield
         ; filter = And [ foe_creatures; Toughness (Eq, Least_toughness foe_creatures) ]
         ; min = 1
         ; max = Some 1
         ; destination = `Hand
         ; prompt = "Return a creature with the lowest toughness"
         ; decline = None
         })
  ; visit
      "Bumper Cars"
      (this_turn (Target creature_target) [ Grant_ability Must_be_blocked ])
  ; visit
      "Clown Extruder"
      (create_token (token ~types:[ Artifact; Creature ] [ "Clown"; "Robot" ] [ W ] 1 1))
  ; visit "Concession Stand" (create_token Token_spec.food)
  ; visit ~coverage:sticker "Costume Shop" Nop
  ; visit
      "Drop Tower"
      (Apply_continuous
         { target = Target creature_target
         ; mods = [ Add_keyword Flying ]
         ; duration = Until_end_of_turn_or_roll 1
         })
  ; visit
      "Ferris Wheel"
      (Set_status
         { target = Target (`Creature (Not Phased_by_source))
         ; action = `Phase_until_visit 3
         ; up_to = None
         })
  ; visit
      "Foam Weapons Kiosk"
      (Sequence
         [ add_counters ~target:your_target Plus_one (Const 1)
         ; this_turn your_target [ Add_keyword Vigilance ]
         ])
  ; visit "Fortune Teller" (Look_at (Scry 1))
  ; visit "Information Booth" (draw 1)
  ; visit "Kiddie Coaster" (pump 1)
  ; visit
      "Merry-Go-Round"
      (this_turn
         (Matching (And [ owned_creatures; Power (Le, Const 2) ]))
         [ Add_keyword Horsemanship ])
  ; visit
      "Pick-a-Beeble"
      (Sequence
         [ Randomize (`Die 6)
         ; add_counters luck Previous_count
         ; treasure
         ; when_at_least
             (Source_counters luck)
             6
             (Sequence
                [ create_token ~count:(Const 2) Token_spec.treasure
                ; Move_object (Source (`Battlefield, `Sacrifice))
                ; open_ride
                ])
         ])
  ; visit "Roller Coaster" (pump 2)
  ; visit
      "Spinny Ride"
      (Set_status
         { target = Target (`Creature (Controlled_by Opponent))
         ; action = `Tap
         ; up_to = None
         })
  ; visit
      "Trash Bin"
      (Sequence
         [ Mill (Controller, Const 2); Move_object (Random_card `Graveyard_to_hand) ])
  ; spell
      "Abrade"
      (modal
         1
         "Choose one"
         [ "Deal 3 damage to target creature", damage_creature 3
         ; "Destroy target artifact", destroy_artifact
         ])
  ; spell "Burning Wish" (wish Sorcery "Reveal a sorcery from your wishboard?")
  ; spell "Cunning Wish" (wish Instant "Reveal an instant from your wishboard?")
  ; spell ~alt_costs:[ Free_if_commander ] "Deflecting Swat" (Redirect `Any)
  ; spell
      "Gamble"
      (Sequence
         [ search ~shuffle:false ~reveal:false Any Hand
         ; Move_object (Random_card `Discard)
         ; Randomize `Shuffle
         ])
  ; creature
      "Guttersnipe"
      [ "Goblin"; "Shaman" ]
      ~triggers:[ on_spell "Deal 2 to each opponent" (opponents 2) ]
  ; spell
      "Izzet Charm"
      (modal
         1
         "Choose one"
         [ ( "Counter a noncreature spell unless its controller pays {2}"
           , counter ~unless_pay:(Const 2) (`Spell (Not (Has_type Creature))) )
         ; "Deal 2 damage to target creature", damage_creature 2
         ; "Draw two cards, then discard two cards", loot Controller
         ])
  ; creature
      "Niv-Mizzet, Parun"
      [ "Dragon"; "Wizard" ]
      ~extra_keywords:[ Flying ]
      ~statics:[ Cant_be_countered Self ]
      ~triggers:
        [ trig
            ~label:"Deal 1 damage to any target"
            (Draw_card (You, None))
            (Core (damage 1))
        ; trig
            ~label:"Draw a card"
            (Trigger_event.cast ~caster:Any spells)
            (Core (draw 1))
        ]
  ; spell
      "Prismari Command"
      (modal
         2
         "Choose two"
         [ "Deal 2 damage to any target", damage 2
         ; "Target player draws two, then discards two", loot player
         ; ( "Target player creates a Treasure"
           , create_token ~who:player Token_spec.treasure )
         ; "Destroy target artifact", destroy_artifact
         ])
  ; card
      "Scorched Geyser"
      ~subtypes:[ Basic Island; Basic Mountain ]
      ~land_etb:Untapped_if_two_or_more_basic_lands
      ~mana_abilities:[ Simple_colors [ U; R ] ]
  ; spell
      "See the Truth"
      (If { cond = Cast_outside_hand; then_ = select 3 3; else_ = select 3 1 })
  ; spell "Seething Song" (ritual 5)
  ; rummage "Seize the Spoils" 1
  ; spell "Serum Visions" (Sequence [ draw 1; Look_at (Scry 2) ])
  ; spell
      "Snap"
      (Sequence
         [ Move_object (Bounce creature_target)
         ; Set_status
             { target = Matching (Has_type Land); action = `Untap; up_to = Some 2 }
         ])
  ; spell "Solve the Equation" (search spells Hand)
  ; card
      "Staff of the Flame Magus"
      ~triggers:
        [ trig ~label:"Gain 1 life" (Trigger_event.cast (Has_color R)) gain
        ; trig
            ~label:"Gain 1 life"
            (Trigger_event.enters ~controller:You (Has_basic_land_type Mountain))
            gain
        ]
  ; creature
      "Talrand, Sky Summoner"
      [ "Merfolk"; "Wizard" ]
      ~triggers:
        [ on_spell
            "Create a Drake"
            (create_token (token ~keywords:[ Flying ] [ "Drake" ] [ U ] 2 2))
        ]
  ; card
      "Temple of Epiphany"
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ U; R ] ]
      ~triggers:[ etb "Scry 1" (Look_at (Scry 1)) ]
  ; card
      "Thousand-Year Storm"
      ~triggers:
        [ trig
            ~label:"Copy for each earlier instant or sorcery"
            (Trigger_event.cast ~amount:`Earlier_instants_sorceries spells)
            (Core (Copy_spell { spell = `Event_spell; count = Trigger_amount }))
        ]
  ; rummage "Thrill of Possibility" 0
  ; rummage "Unexpected Windfall" 2
  ; spell
      "Windfall"
      (Sequence
         [ Discard { who = Each Any; count = Recipient_hand_size; filter = Any }
         ; Draw (Each Any, Previous_max_count)
         ])
  ; creature
      "Young Pyromancer"
      [ "Human"; "Shaman" ]
      ~triggers:
        [ on_spell "Create an Elemental" (create_token (token [ "Elemental" ] [ R ] 1 1))
        ]
  ; rummage "Big Score" 2
  ; spell "Boltwave" (opponents 3)
  ; spell
      "Brass's Bounty"
      (create_token ~count:(Count_objects (yours (Has_type Land))) Token_spec.treasure)
  ; spell "Capture of Jingzhou" extra_turn
  ; spell "Dramatic Reversal" (untap (Matching (yours (Not (Has_type Land)))))
  ; card
      "Elemental Eruption"
      ~extra_keywords:[ Storm ]
      ~spell:
        (resolves
           (create_token
              (token ~keywords:[ Flying; Prowess ] [ "Dragon"; "Elemental" ] [ R ] 4 4)))
  ; spell
      "Flow State"
      (If
         { cond = Graveyard_contains (Has_type Instant)
         ; then_ =
             If
               { cond = Graveyard_contains (Has_type Sorcery)
               ; then_ = select 3 2
               ; else_ = select 3 1
               }
         ; else_ = select 3 1
         })
  ; spell "Mystical Tutor" (search spells Library)
  ; rummage "Pirate's Pillage" 2
  ; spell "Pyretic Ritual" (ritual 3)
  ; spell
      "Stitch in Time"
      (Sequence
         [ Randomize `Coin
         ; If
             { cond = Check (Compare (Previous_count, Eq, Const 1))
             ; then_ = extra_turn
             ; else_ = Nop
             }
         ])
  ; spell "Stock Up" (select 5 2)
  ; spell ~alt_costs:[ Flashback (mc ~generic:2 [ R ]) ] "Strike It Rich" treasure
  ; spell "Temporal Manipulation" extra_turn
  ; card
      "Thoughtcast"
      ~extra_keywords:[ Affinity_for_artifacts ]
      ~spell:(resolves (draw 2))
  ; spell "Time Warp" (Extra (`Turn player))
  ; (let filter = Object_filter.And [ Has_type Artifact; Controlled_by Opponent ] in
     spell
       ~alt_costs:
         [ overload
             (mc ~generic:4 [ R ])
             (Core (move_matching filter (Destroy { cant_regenerate = false })))
         ]
       "Vandalblast"
       (destroy (`Permanent filter)))
  ]
;;

open! Core
open Quadrille_protocol
open Cr_types
open Cr_dsl_types

(* Inset spells use the same target, payment and resolution language as standalone spells.
   Their layout determines how they can be cast. *)
let defs : Card_def.t list =
  let open Card.Color in
  let card = base_def ~coverage:Full in
  let inset ?(additional_costs = []) name mana_cost kind oracle_text body : Face_def.spell
    =
    { name
    ; mana_cost
    ; types = [ kind ]
    ; subtypes = []
    ; extra_keywords = []
    ; power = None
    ; toughness = None
    ; is_legendary = false
    ; oracle_text
    ; spell = resolves body
    ; additional_costs
    ; activated = []
    }
  in
  let adventure name mana kind text body =
    { (inset name mana kind text body) with subtypes = [ Adventure ] }
  in
  let five = [ W; U; B; R; G ] in
  let spells = Object_filter.Or [ Has_type Instant; Has_type Sorcery ] in
  let creatures = Object_filter.And [ Controlled_by You; Has_type Creature ] in
  let lands = Object_filter.And [ Controlled_by You; Has_type Land ] in
  let reduce =
    Static_def.Cost_modifier { filter = spells; delta = Const (-1); applies_to = You }
  in
  let grant_spells keyword =
    Static_def.Grant_cast_keyword { filter = spells; applies_to = You; keyword }
  in
  let status action target = Core_effect.Set_status { target; action; up_to = None } in
  let prepare = status `Prepare (Matching Self) in
  let prepare_on ?condition event =
    trig ~label:"Become prepared" ?condition event (Core prepare)
  in
  let magecraft body =
    trig
      ~label:"Magecraft"
      (Trigger_event.cast ~amount:`Mana_value ~include_copies:true spells)
      (Core body)
  in
  let etb label body = trig ~label (Trigger_event.enters Self) (Core body) in
  let tap ?timing mana label body =
    act
      ~label
      ?timing
      ~cost:{ Activation_cost.empty with mana; tap_self = true }
      (Core body)
  in
  let draw n = Core_effect.Draw (Controller, Const n) in
  let gain n = Core_effect.Gain_life (Controller, Const n) in
  let drain n = Core_effect.Sequence [ Lose_life (Each Opponent, Const n); gain n ] in
  let player_target : Recipient.player = Target (`Player Any) in
  let pump target p t = this_turn target [ Modify_pt (Const p, Const t) ] in
  let self : Recipient.objects = Matching Self in
  let make_red n =
    Core_effect.Add_mana
      { mana = Fixed (Color R); amount = Const n; retention = Until_step_end }
  in
  let when_ cond then_ = Core_effect.If { cond; then_; else_ = Nop } in
  let compare_then q op n = when_ (Check (Compare (q, op, Const n))) in
  let token ?(keywords = []) ?(abilities = []) name colors power toughness : Token_spec.t =
    { name = name ^ " Token"
    ; types = [ Creature ]
    ; subtypes = [ Creature_type name ]
    ; colors
    ; power = Some power
    ; toughness = Some toughness
    ; keywords
    ; tapped = false
    ; abilities
    }
  in
  let copy count = Core_effect.Copy_spell { spell = `Event_spell; count } in
  let copy_next count =
    Core_effect.Schedule_delayed_trigger
      { event = Next_cast_this_turn spells
      ; whose = You
      ; controller = Controller
      ; source_zone = None
      ; label = "Copy the next instant or sorcery"
      ; body = copy count
      }
  in
  let tutor =
    Core_effect.Search_library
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
      }
  in
  let put_lands max =
    Core_effect.Choose_cards
      { who = Controller
      ; from_zone = `Hand
      ; filter = Has_type Land
      ; min = 0
      ; max
      ; destination = `Battlefield
      ; prompt = "Put land cards from your hand onto the battlefield"
      ; decline = None
      }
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
  let colorless = [ Mana_ability_spec.Colorless { amount = 1; self_damage = 0 } ] in
  [ card
      "Adventurer's Inn"
      ~subtypes:[ Town ]
      ~mana_abilities:colorless
      ~triggers:[ etb "Gain 2 life" (gain 2) ]
  ; card
      "Aeve, Progenitor Ooze"
      ~subtypes:[ Creature_type "Ooze" ]
      ~extra_keywords:[ Storm ]
      ~statics:
        [ grant (And [ Self; Token ]) [ Remove_legendary ]
        ; Entry
            (Counters
               ( Plus_one
               , Count_objects
                   (And
                      [ Controlled_by You; Has_subtype (Creature_type "Ooze"); Not Self ])
               ))
        ]
  ; card
      "Ashling, Flame Dancer"
      ~subtypes:[ Creature_type "Elemental"; Creature_type "Shaman" ]
      ~statics:[ Mana_rule (`Retain (Color R)) ]
      ~triggers:
        [ magecraft
            (Sequence
               [ Discard { who = Controller; count = Const 1; filter = Any }
               ; draw 1
               ; when_
                   (Resolution_number 2)
                   (damage_each
                      ~players:(Each Opponent)
                      ~objects:(And [ Has_type Creature; Controlled_by Opponent ])
                      (Const 2))
               ; when_ (Resolution_number 3) (make_red 4)
               ])
        ]
  ; card
      "Biblioplex Tomekeeper"
      ~subtypes:[ Creature_type "Construct" ]
      ~triggers:
        [ etb
            "Choose up to one"
            (Modal
               { header = "Choose up to one"
               ; presentation = `Printed
               ; min_choices = 1
               ; max_choices = 1
               ; modes =
                   [ "Prepare", status `Prepare (Target (`Creature Any))
                   ; "Unprepare", status `Unprepare (Target (`Creature Any))
                   ; "Choose no mode", Nop
                   ]
               })
        ]
  ; card
      "Blazing Firesinger"
      ~subtypes:[ Creature_type "Dwarf"; Creature_type "Bard" ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Seething Song"
              (mc ~generic:2 [ R ])
              Instant
              "Add {R}{R}{R}{R}{R}."
              (make_red 5)))
  ; card
      "Bloom Tender"
      ~subtypes:[ Creature_type "Elf"; Creature_type "Druid" ]
      ~mana_abilities:[ Colors_among (Controlled_by You) ]
  ; card
      "Blossom-Blessed Angel"
      ~subtypes:[ Creature_type "Angel"; Creature_type "Cleric" ]
      ~extra_keywords:[ Flying; Vigilance ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Seed Suture"
              (mc ~hybrid:[ G, W ] [])
              Sorcery
              "Put a +1/+1 counter on target creature. You gain 1 life."
              (Sequence
                 [ add_counters ~target:(Target (`Creature Any)) Plus_one (Const 1)
                 ; gain 1
                 ])))
  ; card
      "Campus Composer"
      ~subtypes:[ Creature_type "Merfolk"; Creature_type "Bard" ]
      ~extra_keywords:[ Ward 2 ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Aqueous Aria"
              (mc ~generic:4 [ U ])
              Sorcery
              "Create a 3/3 blue and red Elemental creature token with flying."
              (create_token (token ~keywords:[ Flying ] "Elemental" [ U; R ] 3 3))))
  ; card
      "Capital City"
      ~subtypes:[ Town ]
      ~mana_abilities:
        (colorless
         @ [ Produce_colors { colors = five; all = false; activation_generic = 1 } ])
      ~cycling:(mc ~generic:2 [])
  ; card
      "Cheerful Osteomancer"
      ~subtypes:[ Creature_type "Orc"; Creature_type "Warlock" ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Raise Dead"
              (mc [ B ])
              Sorcery
              "Return target creature card from your graveyard to your hand."
              (Move_object (From_graveyard (`Own_gy_permanent (Has_type Creature), `Hand)))))
  ; card
      "Chromatic Lantern"
      ~mana_abilities:[ Any_color ]
      ~statics:[ grant lands [ Grant_ability Tap_for_any_color ] ]
  ; card
      "Chromatic Orrery"
      ~mana_abilities:[ Colorless { amount = 5; self_damage = 0 } ]
      ~statics:[ Mana_rule `Spend_as_any_color ]
      ~activated:
        [ tap
            (mc ~generic:5 [])
            "Draw for each color among permanents you control"
            (Draw (Controller, Count_colors (Controlled_by You)))
        ]
  ; card
      "Clever Lumimancer"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~triggers:[ magecraft (pump self 2 2) ]
  ; card
      "Coalition Victory"
      ~spell:
        (resolves
           (compare_then
              (Count_basic_land_types lands)
              Eq
              5
              (compare_then (Count_colors creatures) Eq 5 (Win_game Controller))))
  ; card
      "Codie, Ravenous Codex"
      ~subtypes:[ Book; Creature_type "Construct" ]
      ~triggers:
        [ trig
            ~label:"Copy a prepared spell"
            (Trigger_event.cast ~origin:`Prepared Any)
            (Core (copy (Const 1)))
        ]
      ~activated:
        [ tap
            (mc five)
            "Prepare each creature you control"
            (status `Prepare (Matching creatures))
        ]
  ; card
      "Crossroads Village"
      ~subtypes:[ Town ]
      ~mana_abilities:[ Chosen_color ]
      ~land_etb:Always_tapped
      ~statics:[ Entry (Choose [ "White"; "Blue"; "Black"; "Red"; "Green" ]) ]
  ; card
      "Crystal Quarry"
      ~mana_abilities:
        (colorless
         @ [ Produce_colors { colors = five; all = true; activation_generic = 5 } ])
  ; card
      "Defacing Duskmage"
      ~subtypes:[ Creature_type "Dog"; Creature_type "Warlock" ]
      ~extra_keywords:[ Deathtouch ]
      ~faces:
        (Prepare
           (inset
              "Vandal's Edit"
              (mc ~generic:1 [ W; B ])
              Instant
              "Draw two cards. Each player loses 2 life."
              (Sequence [ draw 2; Lose_life (Each Any, Const 2) ])))
      ~triggers:[ prepare_on (Draw_card (Opponent, Some 2)) ]
  ; card "Demonic Tutor" ~spell:(resolves tutor)
  ; card
      "Dirgur Focusmage"
      ~subtypes:[ Creature_type "Djinn"; Creature_type "Monk" ]
      ~faces:
        (Prepare
           (inset
              "Braingeyser"
              (mc ~x_count:1 [ U; U ])
              Sorcery
              "Target player draws X cards."
              (Draw (player_target, X))))
      ~statics:[ reduce ]
      ~triggers:
        [ prepare_on
            (Trigger_event.cast
               ~origin:(`From Hand)
               (And [ spells; Mana_value (Ge, Const 5) ]))
        ]
  ; card
      "Diviner of Victory"
      ~subtypes:[ Creature_type "Dwarf"; Creature_type "Wizard" ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Unwind History"
              (mc ~generic:1 [ U ])
              Sorcery
              "Return target creature an opponent controls with mana value 3 or less to \
               its owner's hand. Surveil 1."
              (Sequence
                 [ Move_object
                     (Bounce
                        (`Creature
                          (And [ Controlled_by Opponent; Mana_value (Le, Const 3) ])))
                 ; Look_at (Surveil 1)
                 ])))
      ~triggers:
        [ trig
            ~label:"Scry or surveil"
            (Player_action (`Either, You))
            (Core (pump self 1 1))
        ]
  ; card
      "Dragonsguard Elite"
      ~subtypes:[ Creature_type "Human"; Creature_type "Druid" ]
      ~triggers:[ magecraft (add_counters Plus_one (Const 1)) ]
      ~activated:
        [ act
            ~label:"Double +1/+1 counters"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:4 [ G; G ] }
            (Core (add_counters Plus_one (Source_counters Plus_one)))
        ]
  ; card
      "Elite Interceptor"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Rejoinder"
              (mc ~generic:1 [ W ])
              Sorcery
              "You may tap or untap target creature.\nDraw a card."
              (Sequence [ status `Choose_tap_state (Target (`Creature Any)); draw 1 ])))
  ; card
      "Emeritus of Conflict"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~extra_keywords:[ First_strike ]
      ~faces:
        (Prepare
           (inset
              "Lightning Bolt"
              (mc [ R ])
              Instant
              "Lightning Bolt deals 3 damage to any target."
              (Deal_damage (Target (`Damageable (Any, Any)), Const 3))))
      ~triggers:[ prepare_on (Trigger_event.cast ~nth_this_turn:3 Any) ]
  ; card
      "Emeritus of Woe"
      ~subtypes:[ Creature_type "Vampire"; Creature_type "Warlock" ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Demonic Tutor"
              (mc ~generic:1 [ B ])
              Sorcery
              "Search your library for a card, put that card into your hand, then \
               shuffle."
              tutor))
      ~triggers:
        [ prepare_on
            ~condition:(Check (Compare (Creatures_died_this_turn, Ge, Const 2)))
            (Step_begins (End_step, You))
        ]
  ; card
      "Extus, Oriq Overlord"
      ~subtypes:[ Creature_type "Human"; Creature_type "Warlock" ]
      ~extra_keywords:[ Double_strike ]
      ~faces:
        (Modal_spell
           (inset
              ~additional_costs:
                [ Sacrifice_for_reduction { filter = Has_type Creature; generic = 2 } ]
              "Awaken the Blood Avatar"
              (mc ~generic:6 [ B; R ])
              Sorcery
              "As an additional cost to cast this spell, you may sacrifice any number of \
               creatures. This spell costs {2} less to cast for each creature sacrificed \
               this way.\n\
               Each opponent sacrifices a creature of their choice. Create a 3/6 black \
               and red Avatar creature token with haste and \"Whenever this token \
               attacks, it deals 3 damage to each opponent.\""
              (Sequence
                 [ Sacrifice_choice
                     { who = Each Opponent; filter = Has_type Creature; count = Const 1 }
                 ; create_token
                     (token
                        "Avatar"
                        [ B; R ]
                        3
                        6
                        ~keywords:[ Haste ]
                        ~abilities:[ Triggered (`Attacks, `Damage_opponents 3) ])
                 ])))
      ~triggers:
        [ magecraft
            (Move_object
               (From_graveyard
                  (`Own_gy_permanent (And [ Has_type Creature; Not Legendary ]), `Hand)))
        ]
  ; card
      "Glamdring, Foe-hammer"
      ~subtypes:[ Equipment ]
      ~faces:
        (Adventure
           (adventure
              "Gleam of Death"
              (mc ~generic:3 [ U ])
              Sorcery
              "Mill six cards, then put all instant and sorcery cards from among them \
               into your hand. (Then exile this card. You may cast the artifact later \
               from exile.)"
              (Sequence
                 [ Mill (Controller, Const 6)
                 ; move_matching ~from_zone:`Previous_cards spells Hand
                 ])))
      ~statics:
        [ Cost_modifier
            { filter = spells
            ; applies_to = You
            ; delta = Scale (-1, Max (Const 0, Greatest_power Attached_to_source))
            }
        ]
      ~activated:
        [ act
            ~label:"Equip {2}"
            ~timing:Sorcery_speed
            ~cost:{ Activation_cost.empty with mana = mc ~generic:2 [] }
            (Core (Attach_self `Equip))
        ]
  ; card
      "Goblin Glasswright"
      ~subtypes:[ Creature_type "Goblin"; Creature_type "Sorcerer" ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Craft with Pride"
              (mc [ R ])
              Sorcery
              "Create a Treasure token. (It's an artifact with \"{T}, Sacrifice this \
               token: Add one mana of any color.\")"
              (create_token Token_spec.treasure)))
  ; card
      "Gohn, Town of Ruin"
      ~subtypes:[ Town ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ B; G ] ]
  ; card
      "Gongaga, Reactor Town"
      ~subtypes:[ Town ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ R; G ] ]
  ; card
      "Grave Researcher"
      ~subtypes:[ Creature_type "Troll"; Creature_type "Warlock" ]
      ~faces:
        (Prepare
           (inset
              "Reanimate"
              (mc [ B ])
              Sorcery
              "Put target creature card from a graveyard onto the battlefield under your \
               control. You lose life equal to that card's mana value."
              (Sequence
                 [ Move_object
                     (Reanimate
                        { target = `Gy_permanent (Has_type Creature); tapped = false })
                 ; Lose_life (Controller, Previous_mana_value)
                 ])))
      ~triggers:
        [ trig
            ~label:"Surveil, then check for three creature cards"
            (Step_begins (Upkeep, You))
            (Core
               (Sequence
                  [ Look_at (Surveil 1)
                  ; compare_then (Count_graveyard (Has_type Creature)) Ge 3 prepare
                  ]))
        ]
  ; card
      "Guadosalam, Farplane Gateway"
      ~subtypes:[ Town ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ G; U ] ]
  ; card
      "Hexhaven Dueling Arena"
      ~mana_abilities:colorless
      ~activated:
        [ tap
            ~timing:Sorcery_speed
            (mc ~generic:2 [])
            "Prepare a creature that attacked this turn"
            (status `Prepare (Target (`Creature Attacked_this_turn)))
        ; tap
            (mc ~generic:4 [])
            "Prepare a creature"
            (status `Prepare (Target (`Creature Any)))
        ]
  ; card
      "Horizon Explorer"
      ~subtypes:[ Creature_type "Insect"; Creature_type "Scout" ]
      ~statics:[ Entry (Untapped lands) ]
      ~triggers:
        [ trig
            ~label:"Create a Lander"
            (Trigger_event.attacks ~player:You ~per_player:true ())
            (Core
               (create_token
                  { Token_spec.clue with
                    name = "Lander Token"
                  ; subtypes = [ Lander ]
                  ; abilities =
                      [ Search_land
                          { mana = mc ~generic:2 []; filter = Basic; tapped = true }
                      ]
                  }))
        ]
  ; card
      "Infirmary Healer"
      ~subtypes:[ Creature_type "Cat"; Creature_type "Cleric" ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Stream of Life"
              (mc ~x_count:1 [ G ])
              Sorcery
              "Target player gains X life."
              (Gain_life (player_target, X))))
  ; card
      "Insomnia, Crown City"
      ~subtypes:[ Town ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ W; B ] ]
  ; card
      "Ishgard, the Holy See"
      ~subtypes:[ Town ]
      ~faces:
        (Adventure
           (adventure
              "Faith & Grief"
              (mc ~generic:3 [ W; W ])
              Sorcery
              "Return up to two target artifact and/or enchantment cards from your \
               graveyard to your hand. (Then exile this card. You may play the land \
               later from exile.)"
              (Move_object
                 (From_graveyard_up_to
                    (`Own_gy_permanent (Or [ Has_type Artifact; Has_type Enchantment ]), 2)))))
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ W ] ]
  ; card
      "Jadzi, Oracle of Arcavios"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~faces:
        (Modal_spell
           (inset
              "Journey to the Oracle"
              (mc ~generic:2 [ G; G ])
              Sorcery
              "You may put any number of land cards from your hand onto the battlefield. \
               Then if you control eight or more lands, you may discard a card. If you \
               do, return Journey to the Oracle to its owner's hand."
              (Sequence
                 [ put_lands None
                 ; compare_then
                     (Count_objects lands)
                     Ge
                     8
                     (Sequence
                        [ Choose_cards
                            { who = Controller
                            ; from_zone = `Hand
                            ; filter = Any
                            ; min = 0
                            ; max = Some 1
                            ; destination = `Discard
                            ; prompt = "Discard to return this spell to your hand?"
                            ; decline = None
                            }
                        ; compare_then
                            Previous_count
                            Gt
                            0
                            (Move_object (Source (`Stack, `Hand)))
                        ])
                 ])))
      ~triggers:
        [ magecraft
            (Cast_now
               { from_zone = `Reveal_top
               ; filter = Any
               ; cost = mc ~generic:1 []
               ; put_lands = true
               })
        ]
      ~activated:
        [ act
            ~label:"Discard a card to return this creature to hand"
            ~cost:{ Activation_cost.empty with discard_card = true }
            (Core (Move_object (Source (`Battlefield, `Hand))))
        ]
  ; card
      "Kellan, the Kid"
      ~subtypes:[ Creature_type "Human"; Creature_type "Faerie"; Creature_type "Rogue" ]
      ~extra_keywords:[ Flying; Lifelink ]
      ~triggers:
        [ trig
            ~label:"Cast a permanent or put a land onto the battlefield"
            (Trigger_event.cast ~origin:`Outside_hand ~amount:`Mana_value Any)
            (Core
               (Sequence
                  [ Cast_now
                      { from_zone = `Hand
                      ; filter = And [ Permanent; Mana_value (Le, Trigger_amount) ]
                      ; cost = mc []
                      ; put_lands = false
                      }
                  ; compare_then Previous_count Eq 0 (put_lands (Some 1))
                  ]))
        ]
  ; card
      "Leech Collector"
      ~subtypes:[ Creature_type "Human"; Creature_type "Warlock" ]
      ~faces:
        (Prepare
           (inset
              "Bloodletting"
              (mc [ B ])
              Sorcery
              "Each opponent loses 2 life."
              (Lose_life (Each Opponent, Const 2))))
      ~triggers:[ prepare_on (Life_change (You, `First_gain)) ]
  ; card
      "Leonin Lightscribe"
      ~subtypes:[ Creature_type "Cat"; Creature_type "Cleric" ]
      ~triggers:[ magecraft (pump (Matching creatures) 1 1) ]
  ; card
      "Leyline of the Guildpact"
      ~mana_cost_override:(mc ~hybrid:[ G, W; G, U; B, G; R, G ] [])
      ~statics:
        [ Opening_hand_battlefield
        ; grant (And [ Controlled_by You; Not (Has_type Land) ]) [ Set_colors five ]
        ; grant
            lands
            (List.map
               [ Basic_land_type.Plains; Island; Swamp; Mountain; Forest ]
               ~f:(fun ty -> Static_mod.Add_basic_land_type ty))
        ]
  ; card
      "Lindblum, Industrial Regency"
      ~subtypes:[ Town ]
      ~faces:
        (Adventure
           (adventure
              "Mage Siege"
              (mc ~generic:2 [ R ])
              Instant
              "Create a 0/1 black Wizard creature token with \"Whenever you cast a \
               noncreature spell, this token deals 1 damage to each opponent.\""
              (create_token
                 (token
                    "Wizard"
                    [ B ]
                    0
                    1
                    ~abilities:
                      [ Triggered (`Cast (Not (Has_type Creature)), `Damage_opponents 1) ]))))
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ R ] ]
  ; card
      "Lluwen, Exchange Student"
      ~subtypes:[ Creature_type "Elf"; Creature_type "Druid" ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Pest Friend"
              (mc ~hybrid:[ B, G ] [])
              Sorcery
              "Create a 1/1 black and green Pest creature token with \"Whenever this \
               token attacks, you gain 1 life.\""
              (create_token
                 (token
                    "Pest"
                    [ B; G ]
                    1
                    1
                    ~abilities:[ Triggered (`Attacks, `Gain_life 1) ]))))
      ~activated:
        [ act
            ~label:"Exile a creature card to prepare"
            ~timing:Sorcery_speed
            ~cost:
              { Activation_cost.empty with
                exile_gy_cards = 1
              ; exile_gy_filter = Has_type Creature
              }
            (Core prepare)
        ]
  ; card
      "Maelstrom Artisan"
      ~subtypes:[ Creature_type "Minotaur"; Creature_type "Sorcerer" ]
      ~extra_keywords:[ Haste ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Rocket Volley"
              (mc ~generic:1 [ R ])
              Sorcery
              "Destroy target nonbasic land."
              (destroy (`Permanent (And [ Has_type Land; Not Basic ])))))
  ; card
      "Midgar, City of Mako"
      ~subtypes:[ Town ]
      ~faces:
        (Adventure
           (adventure
              "Reactor Raid"
              (mc ~generic:2 [ B ])
              Sorcery
              "You may sacrifice an artifact or creature. If you do, draw two cards. \
               (Then exile this card. You may play the land later from exile.)"
              (Sequence
                 [ Choose_cards
                     { who = Controller
                     ; from_zone = `Battlefield
                     ; filter = Or [ Has_type Artifact; Has_type Creature ]
                     ; min = 0
                     ; max = Some 1
                     ; destination = `Sacrifice
                     ; prompt = "Sacrifice an artifact or creature?"
                     ; decline = None
                     }
                 ; compare_then Previous_count Gt 0 (draw 2)
                 ])))
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ B ] ]
  ; card
      "Naktamun Lorespinner"
      ~subtypes:[ Creature_type "Jackal"; Creature_type "Wizard" ]
      ~faces:
        (Prepare
           (inset
              "Wheel of Fortune"
              (mc ~generic:2 [ R ])
              Sorcery
              "Each player discards their hand, then draws seven cards."
              (Sequence
                 [ Discard { who = Each Any; count = Recipient_hand_size; filter = Any }
                 ; Draw (Each Any, Const 7)
                 ])))
      ~triggers:
        [ prepare_on
            ~condition:(Check (Compare (Smallest_hand_size, Le, Const 1)))
            (Step_begins (Upkeep, You))
        ]
  ; card
      "Pigment Wrangler"
      ~subtypes:[ Creature_type "Orc"; Creature_type "Sorcerer" ]
      ~extra_keywords:[ Flying ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Striking Palette"
              (mc [ R ])
              Sorcery
              "When you next cast an instant or sorcery spell this turn, copy that \
               spell. You may choose new targets for the copy."
              (copy_next (Const 1))))
  ; card
      "Prismari, the Inspiration"
      ~subtypes:[ Creature_type "Elder"; Creature_type "Dragon" ]
      ~extra_keywords:[ Flying; Ward_life 5 ]
      ~statics:[ grant_spells `Storm ]
  ; card
      "Professor Onyx"
      ~subtypes:[ Planeswalker_type "Liliana" ]
      ~is_planeswalker:true
      ~statics:[ Entry (Counters (Loyalty, Const 5)) ]
      ~triggers:[ magecraft (drain 2) ]
      ~activated:
        [ loyalty
            1
            "Look at the top three cards"
            (Sequence
               [ Lose_life (Controller, Const 1)
               ; Look_at (Choose_from_top { look = 3; take = 1; rest = `Graveyard })
               ])
        ; loyalty
            (-3)
            "Each opponent sacrifices a creature with greatest power"
            (Sacrifice_choice
               { who = Each Opponent
               ; count = Const 1
               ; filter =
                   And
                     [ Has_type Creature
                     ; Power
                         ( Eq
                         , Greatest_power
                             (And [ Controlled_by Affected_player; Has_type Creature ]) )
                     ]
               })
        ; loyalty
            (-8)
            "Each opponent discards or loses 3 life seven times"
            (Sequence
               (List.init 7 ~f:(fun i ->
                  Core_effect.Sequence
                    [ Choose_cards
                        { who = Each Opponent
                        ; from_zone = `Hand
                        ; filter = Any
                        ; min = 0
                        ; max = Some 1
                        ; destination = `Discard
                        ; prompt = sprintf "Discard a card or lose 3 life (%d/7)" (i + 1)
                        ; decline = Some "Lose 3 life"
                        }
                    ; Lose_life (Previous_decliners, Const 3)
                    ])))
        ]
  ; card
      "Pyre Rhymer"
      ~subtypes:[ Creature_type "Elemental"; Creature_type "Sorcerer" ]
      ~extra_keywords:[ Prowess ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "Molten Tide"
              (mc [ R ])
              Instant
              "Until end of turn, whenever you tap a Mountain for mana, add an \
               additional {R}."
              (Schedule_delayed_trigger
                 { event = Tapped_for_mana_this_turn (Has_basic_land_type Mountain)
                 ; whose = You
                 ; controller = Controller
                 ; source_zone = None
                 ; label = "Additional red mana"
                 ; body = make_red 1
                 })))
  ; card
      "Rabanastre, Royal City"
      ~subtypes:[ Town ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ R; W ] ]
  ; card
      "Ral, Storm Conduit"
      ~subtypes:[ Planeswalker_type "Ral" ]
      ~is_planeswalker:true
      ~statics:[ Entry (Counters (Loyalty, Const 4)) ]
      ~triggers:
        [ magecraft (Deal_damage (Target (`Damageable (Opponent, Planeswalker)), Const 1))
        ]
      ~activated:
        [ loyalty 2 "Scry 1" (Look_at (Scry 1))
        ; loyalty (-2) "Copy your next instant or sorcery" (copy_next (Const 1))
        ]
  ; card
      "Scheming Silvertongue"
      ~subtypes:[ Creature_type "Vampire"; Creature_type "Warlock" ]
      ~extra_keywords:[ Flying; Lifelink ]
      ~faces:
        (Prepare
           (inset
              "Sign in Blood"
              (mc [ B; B ])
              Sorcery
              "Target player draws two cards and loses 2 life."
              (Sequence
                 [ Draw (player_target, Const 2); Lose_life (player_target, Const 2) ])))
      ~triggers:
        [ prepare_on
            ~condition:(Check (Compare (Life_gained_this_turn, Ge, Const 2)))
            (Step_begins (Postcombat_main, You))
        ]
  ; card
      "Sedgemoor Witch"
      ~subtypes:[ Creature_type "Human"; Creature_type "Warlock" ]
      ~extra_keywords:[ Menace; Ward_life 3 ]
      ~triggers:
        [ magecraft
            (create_token
               (token "Pest" [ B; G ] 1 1 ~abilities:[ Triggered (`Dies, `Gain_life 1) ]))
        ]
  ; card
      "Sharlayan, Nation of Scholars"
      ~subtypes:[ Town ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ W; U ] ]
  ; card
      "Skycoach Conductor"
      ~subtypes:[ Creature_type "Bird"; Creature_type "Pilot" ]
      ~extra_keywords:[ Flash; Flying; Vigilance ]
      ~statics:[ Entry Prepared ]
      ~faces:
        (Prepare
           (inset
              "All Aboard"
              (mc [ U ])
              Instant
              "Exile target non-Pilot creature you control, then return that card to the \
               battlefield under its owner's control."
              (Move_object
                 (Flicker
                    (`Creature
                      (And
                         [ Controlled_by You; Not (Has_subtype (Creature_type "Pilot")) ]))))))
  ; card
      "Skycoach Waypoint"
      ~mana_abilities:colorless
      ~activated:
        [ tap
            (mc ~generic:3 [])
            "Prepare a creature"
            (status `Prepare (Target (`Creature Any)))
        ]
  ; card
      "Spell Satchel"
      ~triggers:[ magecraft (add_counters (Generic "book") (Const 1)) ]
      ~activated:
        [ act
            ~label:"Remove a book counter: Add {C}"
            ~cost:
              { Activation_cost.empty with
                tap_self = true
              ; remove_counters = Some (Generic "book", 1)
              }
            (Core
               (Add_mana
                  { mana = Fixed Colorless; amount = Const 1; retention = Until_step_end }))
        ; act
            ~label:"Remove three book counters: Draw a card"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:3 []
              ; tap_self = true
              ; remove_counters = Some (Generic "book", 3)
              }
            (Core (draw 1))
        ]
  ; card
      "Spelunking"
      ~statics:[ Entry (Untapped lands) ]
      ~triggers:
        [ etb
            "Draw a card and put a land onto the battlefield"
            (Sequence
               [ draw 1
               ; put_lands (Some 1)
               ; compare_then (Previous_matching (Has_subtype Cave)) Gt 0 (gain 4)
               ])
        ]
  ; card
      "Spiritcall Enthusiast"
      ~subtypes:[ Creature_type "Cat"; Creature_type "Cleric" ]
      ~faces:
        (Prepare
           (inset
              "Scrollboost"
              (mc ~generic:1 [ W ])
              Sorcery
              "One or two target creatures each get +2/+2 until end of turn."
              (pump (One_or_two (`Creature Any)) 2 2)))
      ~triggers:
        [ prepare_on (Trigger_event.enters ~controller:You ~once_per_batch:true Token) ]
  ; card
      "Starting Town"
      ~subtypes:[ Town ]
      ~land_etb:(Untapped_first_turns 3)
      ~mana_abilities:
        (colorless
         @ [ Colored_amount
               { colors = []
               ; any_color = true
               ; amount = 1
               ; life_cost = 1
               ; sacrifice_self = false
               }
           ])
  ; card
      "Stensian Sanguinist"
      ~subtypes:[ Creature_type "Vampire"; Creature_type "Cleric" ]
      ~faces:
        (Prepare
           (inset
              "Exsanguinate"
              (mc ~x_count:1 [ B; B ])
              Sorcery
              "Each opponent loses X life. You gain life equal to the life lost this way."
              (Sequence
                 [ Lose_life (Each Opponent, X); Gain_life (Controller, Previous_count) ])))
      ~triggers:
        [ trig
            ~label:"Grant deathtouch"
            (Trigger_event.attacks ~player:You ())
            (Core
               (Sequence
                  [ this_turn (Target (`Creature Any)) [ Add_keyword Deathtouch ]
                  ; Schedule_delayed_trigger
                      { event = Combat_damage_this_combat (`Creature Any)
                      ; whose = Any
                      ; controller = Controller
                      ; source_zone = None
                      ; label = "Become prepared"
                      ; body = prepare
                      }
                  ]))
        ]
  ; card
      "Stingerquill Voxmancer"
      ~subtypes:[ Creature_type "Goblin"; Creature_type "Sorcerer" ]
      ~mana_cost_override:(mc ~hybrid:[ B, R ] [])
      ~faces:
        (Prepare
           (inset
              "Vicious Verse"
              (mc ~hybrid:[ B, R ] [])
              Sorcery
              "Vicious Verse deals 1 damage to target opponent."
              (Deal_damage (Target (`Player Opponent), Const 1))))
      ~triggers:
        [ prepare_on
            ~condition:
              (Check (Compare (Count_objects (And [ Self; Prepared ]), Eq, Const 0)))
            (Step_begins (Upkeep, You))
        ]
  ; card
      "Storm Skreelix"
      ~subtypes:[ Creature_type "Drake"; Creature_type "Horror" ]
      ~extra_keywords:[ Flying ]
      ~statics:[ reduce ]
      ~triggers:
        [ trig
            ~label:"Instant or sorcery"
            (Trigger_event.cast spells)
            (Core (pump self 2 0))
        ]
  ; card
      "Stormcatch Mentor"
      ~subtypes:[ Creature_type "Otter"; Creature_type "Wizard" ]
      ~extra_keywords:[ Haste; Prowess ]
      ~statics:[ reduce ]
  ; card
      "Tendrils of Agony"
      ~extra_keywords:[ Storm ]
      ~spell:(resolves (Sequence [ Lose_life (player_target, Const 2); gain 2 ]))
  ; card
      "The Gold Saucer"
      ~subtypes:[ Town ]
      ~mana_abilities:colorless
      ~activated:
        [ tap
            (mc ~generic:2 [])
            "Flip a coin for a Treasure"
            (Sequence
               [ Randomize `Coin
               ; compare_then Previous_count Eq 1 (create_token Token_spec.treasure)
               ])
        ; act
            ~label:"Sacrifice two artifacts: Draw a card"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:3 []
              ; tap_self = true
              ; sacrifice_artifacts = 2
              }
            (Core (draw 1))
        ]
  ; card
      "The Wandering Minstrel"
      ~subtypes:[ Creature_type "Human"; Creature_type "Bard" ]
      ~statics:[ Entry (Untapped lands) ]
      ~triggers:
        [ trig
            ~label:"The Minstrel's Ballad"
            (Step_begins (Begin_combat, You))
            ~condition:
              (Check
                 (Compare (Count_objects (And [ lands; Has_subtype Town ]), Ge, Const 5)))
            (Core (create_token (token "Elemental" five 2 2)))
        ]
      ~activated:
        [ act
            ~label:"Boost other creatures for each Town"
            ~cost:{ Activation_cost.empty with mana = mc ~generic:3 five }
            (let n = Quantity.Count_objects (And [ lands; Has_subtype Town ]) in
             Core
               (this_turn (Matching (And [ creatures; Not Self ])) [ Modify_pt (n, n) ]))
        ]
  ; card
      "Thunderclap Drake"
      ~subtypes:[ Creature_type "Drake" ]
      ~extra_keywords:[ Flying ]
      ~statics:[ reduce ]
      ~activated:
        [ act
            ~label:"Copy your next instant or sorcery for each commander cast"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:2 [ U ]
              ; sacrifice_self = true
              }
            (Core (copy_next Commander_casts))
        ]
  ; card
      "Timeless Lotus"
      ~land_etb:Always_tapped
      ~mana_abilities:
        [ Produce_colors { colors = five; all = true; activation_generic = 0 } ]
  ; card
      "Treno, Dark City"
      ~subtypes:[ Town ]
      ~land_etb:Always_tapped
      ~mana_abilities:[ Simple_colors [ U; B ] ]
  ; card
      "Twinning Staff"
      ~statics:[ Replace (`Additional_copies 1) ]
      ~activated:
        [ tap
            (mc ~generic:7 [])
            "Copy an instant or sorcery you control"
            (Copy_spell
               { spell = `Spell (And [ spells; Controlled_by You ]); count = Const 1 })
        ]
  ; card
      "Veyran, Voice of Duality"
      ~subtypes:[ Creature_type "Efreet"; Creature_type "Wizard" ]
      ~statics:[ Additional_spell_triggers spells ]
      ~triggers:[ magecraft (pump self 1 1) ]
  ; card
      "Warp Speed"
      ~statics:
        [ Entry (Untapped lands)
        ; Activation_cost_modifier
            { filter = Self; reduction = Count_distinct_names lands; minimum = 0 }
        ]
      ~triggers:
        [ etb
            "Search for a basic land or Planet"
            (search_and_reveal
               ~to_zone:Hand
               (Or [ And [ Has_type Land; Basic ]; Has_subtype Planet ]))
        ]
      ~activated:
        [ act
            ~label:"Strange new worlds"
            ~cost:
              { Activation_cost.empty with
                mana = mc ~generic:7 [ U; U ]
              ; sacrifice_self = true
              }
            (Core (draw 2))
        ]
  ; card
      "Witherbloom Apprentice"
      ~subtypes:[ Creature_type "Human"; Creature_type "Druid" ]
      ~triggers:[ magecraft (drain 1) ]
  ; card
      "Witherbloom Pledgemage"
      ~subtypes:[ Creature_type "Treefolk"; Creature_type "Warlock" ]
      ~mana_cost_override:(mc ~generic:3 ~hybrid:[ B, G; B, G ] [])
      ~triggers:[ magecraft (gain 1) ]
  ; card
      "Wizards of Thay"
      ~subtypes:[ Creature_type "Human"; Creature_type "Wizard" ]
      ~statics:
        [ reduce
        ; Grant_cast_keyword
            { filter = Has_type Sorcery; keyword = `Flash; applies_to = You }
        ]
      ~triggers:
        [ trig
            ~label:"Myriad"
            (Trigger_event.attacks ~attacker:Self ())
            (Core
               (Create_copy
                  { who = Controller
                  ; copy = `Attacking_other_opponents
                  ; tapped = true
                  ; nonlegendary = false
                  ; base_pt = None
                  }))
        ]
  ; card
      "Zaffai, Thunder Conductor"
      ~subtypes:[ Creature_type "Human"; Creature_type "Shaman" ]
      ~triggers:
        [ magecraft
            (Sequence
               [ Look_at (Scry 1)
               ; compare_then
                   Trigger_amount
                   Ge
                   5
                   (create_token (token "Elemental" [ U; R ] 4 4))
               ; compare_then
                   Trigger_amount
                   Ge
                   10
                   (Deal_damage (Random_player Opponent, Const 10))
               ])
        ]
  ]
;;

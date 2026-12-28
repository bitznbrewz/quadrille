open! Core
open Quadrille_protocol
open Card

let make_land name colors text : Oracle_card.t =
  { name
  ; mana_cost = Mana_cost.zero
  ; types = [ Land ]
  ; is_legendary = false
  ; color_identity = colors
  ; oracle_text = text
  ; power = None
  ; toughness = None
  ; keywords = []
  ; effect_spec = Basic_or_dual_land colors
  }
;;

let rock name ~generic ~produces ~amount text : Oracle_card.t =
  { name
  ; mana_cost = Mana_cost.make ~generic []
  ; types = [ Artifact ]
  ; is_legendary = false
  ; color_identity = produces
  ; oracle_text = text
  ; power = None
  ; toughness = None
  ; keywords = []
  ; effect_spec = Mana_rock { produces; amount }
  }
;;

let creature
      name
      ~generic
      ~colored
      ?(is_legendary = false)
      ~p
      ~t
      ?(keywords = [])
      ?(effect_spec = Effect_spec.Vanilla_creature)
      text
  : Oracle_card.t
  =
  { name
  ; mana_cost = Mana_cost.make ~generic colored
  ; types = [ Creature ]
  ; is_legendary
  ; color_identity = List.dedup_and_sort colored ~compare:Color.compare
  ; oracle_text = text
  ; power = Some p
  ; toughness = Some t
  ; keywords
  ; effect_spec
  }
;;

let spell name ~typ ~generic ~colored ~effect_spec text : Oracle_card.t =
  { name
  ; mana_cost = Mana_cost.make ~generic colored
  ; types = [ typ ]
  ; is_legendary = false
  ; color_identity = List.dedup_and_sort colored ~compare:Color.compare
  ; oracle_text = text
  ; power = None
  ; toughness = None
  ; keywords = []
  ; effect_spec
  }
;;

let repeat n x = List.init n ~f:(fun _ -> x)

let sol_ring =
  rock "Sol Ring" ~generic:1 ~produces:[] ~amount:2 "{T}: Add {C}{C}."
;;

let arcane_signet colors =
  rock
    "Arcane Signet"
    ~generic:2
    ~produces:colors
    ~amount:1
    "{T}: Add one mana of any color in your commander's color identity."
;;

let mind_stone =
  rock "Mind Stone" ~generic:2 ~produces:[] ~amount:1 "{T}: Add {C}."
;;

let azorius_control : Deck.t =
  let commander =
    creature
      "Grand Arbiter Valen"
      ~generic:2
      ~colored:[ W; U ]
      ~is_legendary:true
      ~p:3
      ~t:4
      ~keywords:[ Flying; Vigilance ]
      ~effect_spec:(Etb_draw 2)
      "Flying, vigilance. When Grand Arbiter Valen enters the battlefield, draw two cards."
  in
  let mainboard =
    List.concat
      [ repeat 16 (make_land "Plains" [ W ] "{T}: Add {W}.")
      ; repeat 16 (make_land "Island" [ U ] "{T}: Add {U}.")
      ; repeat 6 (make_land "Hallowed Fountain" [ W; U ] "{T}: Add {W} or {U}.")
      ; [ sol_ring; arcane_signet [ W; U ]; mind_stone ]
      ; repeat
          6
          (spell
             "Counterspell"
             ~typ:Instant
             ~generic:0
             ~colored:[ U; U ]
             ~effect_spec:(Counter_target_spell { noncreature_only = false })
             "Counter target spell.")
      ; repeat
          5
          (spell
             "Swords to Plowshares"
             ~typ:Instant
             ~generic:0
             ~colored:[ W ]
             ~effect_spec:
               (Destroy_target_permanent { nonland_only = true; creatures_only = true })
             "Exile target creature.")
      ; repeat
          4
          (spell
             "Supreme Verdict"
             ~typ:Sorcery
             ~generic:1
             ~colored:[ W; W; U ]
             ~effect_spec:Board_wipe_creatures
             "Destroy all creatures.")
      ; repeat
          6
          (spell
             "Divination"
             ~typ:Sorcery
             ~generic:2
             ~colored:[ U ]
             ~effect_spec:(Draw_cards 2)
             "Draw two cards.")
      ; repeat
          5
          (spell
             "Revitalize"
             ~typ:Instant
             ~generic:1
             ~colored:[ W ]
             ~effect_spec:(Gain_life 5)
             "You gain 5 life.")
      ; repeat
          8
          (creature
             "Cloudblazer"
             ~generic:3
             ~colored:[ W; U ]
             ~p:2
             ~t:2
             ~keywords:[ Flying ]
             ~effect_spec:(Etb_draw 2)
             "Flying. When Cloudblazer enters, draw two cards.")
      ; repeat
          8
          (creature
             "Serra Angel"
             ~generic:3
             ~colored:[ W; W ]
             ~p:4
             ~t:4
             ~keywords:[ Flying; Vigilance ]
             "Flying, vigilance.")
      ; repeat
          8
          (creature
             "Sphinx of Foresight"
             ~generic:2
             ~colored:[ U; U ]
             ~p:4
             ~t:4
             ~keywords:[ Flying ]
             ~effect_spec:(Etb_draw 1)
             "Flying. When Sphinx of Foresight enters, draw a card.")
      ; repeat
          8
          (creature
             "Sun Titan Sentinel"
             ~generic:4
             ~colored:[ W; W ]
             ~p:6
             ~t:6
             ~keywords:[ Vigilance ]
             "Vigilance.")
      ]
  in
  { name = "Azorius Stack Control"
  ; commander
  ; partner = None
  ; attractions = []
  ; wishboard = []
  ; mainboard
  ; primer =
      "Play patiently, hold up {U}{U} for Counterspell against game-ending threats, use \
       Supreme Verdict when opponents overextend, and close the game with evasive fliers \
       and Grand Arbiter Valen card advantage. Negotiate with the table to avoid becoming \
       the early archenemy."
  }
;;

let boros_aggro : Deck.t =
  let commander =
    creature
      "Aurelia, Warblade"
      ~generic:2
      ~colored:[ R; W ]
      ~is_legendary:true
      ~p:5
      ~t:4
      ~keywords:[ Flying; First_strike; Haste ]
      "Flying, first strike, haste. Threatens lethal 21 commander damage quickly."
  in
  let mainboard =
    List.concat
      [ repeat 16 (make_land "Mountain" [ R ] "{T}: Add {R}.")
      ; repeat 15 (make_land "Plains" [ W ] "{T}: Add {W}.")
      ; repeat 6 (make_land "Sacred Foundry" [ R; W ] "{T}: Add {R} or {W}.")
      ; [ sol_ring; arcane_signet [ R; W ]; mind_stone ]
      ; repeat
          8
          (spell
             "Lightning Helix"
             ~typ:Instant
             ~generic:0
             ~colored:[ R; W ]
             ~effect_spec:(Direct_damage { amount = 4; can_target_player = true })
             "Deal 4 damage to any target.")
      ; repeat
          6
          (spell
             "Path to Exile"
             ~typ:Instant
             ~generic:0
             ~colored:[ W ]
             ~effect_spec:
               (Destroy_target_permanent { nonland_only = true; creatures_only = true })
             "Exile target creature.")
      ; repeat
          6
          (spell
             "Heroic Charge"
             ~typ:Instant
             ~generic:2
             ~colored:[ R; W ]
             ~effect_spec:(Pump_all_own_creatures { power = 2; toughness = 1 })
             "Creatures you control get +2/+1 permanently (counters).")
      ; repeat
          10
          (creature
             "Boros Swiftblade"
             ~generic:1
             ~colored:[ R; W ]
             ~p:3
             ~t:2
             ~keywords:[ First_strike; Double_strike; Haste ]
             "First strike, double strike, haste.")
      ; repeat
          10
          (creature
             "Skyknight Vanguard"
             ~generic:1
             ~colored:[ R; W ]
             ~p:3
             ~t:3
             ~keywords:[ Flying ]
             "Flying.")
      ; repeat
          10
          (creature
             "Gisela's Vanguard"
             ~generic:3
             ~colored:[ R; W ]
             ~p:4
             ~t:4
             ~keywords:[ Lifelink; Haste ]
             "Lifelink, haste.")
      ; repeat
          9
          (creature
             "Inferno Pursuer"
             ~generic:3
             ~colored:[ R; R ]
             ~p:5
             ~t:4
             ~keywords:[ Haste ]
             ~effect_spec:(Etb_damage_each_opponent 2)
             "Haste. When Inferno Pursuer enters, it deals 2 damage to each opponent.")
      ]
  in
  { name = "Boros Commander Aggro"
  ; commander
  ; partner = None
  ; attractions = []
  ; wishboard = []
  ; mainboard
  ; primer =
      "Curve out early with hasty attackers, pressure the greediest value deck first, and \
       push 21 commander damage with Aurelia, Warblade. Use table talk to strike temporary \
       deals so you don't get 3v1'd after an aggressive start."
  }
;;

let golgari_attrition : Deck.t =
  let commander =
    creature
      "Meren of the Rot"
      ~generic:2
      ~colored:[ B; G ]
      ~is_legendary:true
      ~p:4
      ~t:4
      ~keywords:[ Deathtouch ]
      ~effect_spec:Etb_destroy_target_creature
      "Deathtouch. When Meren of the Rot enters, destroy target creature."
  in
  let mainboard =
    List.concat
      [ repeat 16 (make_land "Swamp" [ B ] "{T}: Add {B}.")
      ; repeat 16 (make_land "Forest" [ G ] "{T}: Add {G}.")
      ; repeat 6 (make_land "Overgrown Tomb" [ B; G ] "{T}: Add {B} or {G}.")
      ; [ sol_ring; arcane_signet [ B; G ]; mind_stone ]
      ; repeat
          8
          (spell
             "Assassin's Trophy"
             ~typ:Instant
             ~generic:0
             ~colored:[ B; G ]
             ~effect_spec:
               (Destroy_target_permanent { nonland_only = true; creatures_only = false })
             "Destroy target nonland permanent.")
      ; repeat
          5
          (spell
             "Sign in Blood"
             ~typ:Sorcery
             ~generic:0
             ~colored:[ B; B ]
             ~effect_spec:(Draw_cards 2)
             "Draw two cards.")
      ; repeat
          4
          (spell
             "Damnation"
             ~typ:Sorcery
             ~generic:2
             ~colored:[ B; B ]
             ~effect_spec:Board_wipe_creatures
             "Destroy all creatures.")
      ; repeat
          10
          (creature
             "Ravenous Chupacabra"
             ~generic:2
             ~colored:[ B; B ]
             ~p:2
             ~t:2
             ~effect_spec:Etb_destroy_target_creature
             "When Ravenous Chupacabra enters, destroy target creature.")
      ; repeat
          10
          (creature
             "Questing Viper"
             ~generic:2
             ~colored:[ G; G ]
             ~p:4
             ~t:4
             ~keywords:[ Deathtouch; Vigilance ]
             "Deathtouch, vigilance.")
      ; repeat
          10
          (creature
             "Gray Merchant"
             ~generic:3
             ~colored:[ B; B ]
             ~p:3
             ~t:4
             ~keywords:[ Lifelink ]
             ~effect_spec:(Etb_damage_each_opponent 3)
             "Lifelink. When Gray Merchant enters, each opponent loses 3 life.")
      ; repeat
          11
          (creature
             "Grave Titan"
             ~generic:4
             ~colored:[ B; B ]
             ~p:6
             ~t:6
             ~keywords:[ Deathtouch ]
             "Deathtouch.")
      ]
  in
  { name = "Golgari Attrition"
  ; commander
  ; partner = None
  ; attractions = []
  ; wishboard = []
  ; mainboard
  ; primer =
      "Grind the table down with deathtouch blockers, ETB creature removal, and Gray \
       Merchant drain. Position yourself as the table's 'reasonable threat remover' so \
       others point removal at the Aggro and Stompy players first."
  }
;;

let gruul_stompy : Deck.t =
  let commander =
    creature
      "Xenagos's Champion"
      ~generic:3
      ~colored:[ R; G ]
      ~is_legendary:true
      ~p:6
      ~t:5
      ~keywords:[ Trample; Haste ]
      "Trample, haste. Massive commander damage threat."
  in
  let mainboard =
    List.concat
      [ repeat 16 (make_land "Forest" [ G ] "{T}: Add {G}.")
      ; repeat 15 (make_land "Mountain" [ R ] "{T}: Add {R}.")
      ; repeat 6 (make_land "Stomping Ground" [ R; G ] "{T}: Add {R} or {G}.")
      ; [ sol_ring; arcane_signet [ R; G ]; mind_stone; rock "Gruul Signet" ~generic:2 ~produces:[ R; G ] ~amount:1 "{T}: Add {R} or {G}." ]
      ; repeat
          6
          (spell
             "Beast Within"
             ~typ:Instant
             ~generic:2
             ~colored:[ G ]
             ~effect_spec:
               (Destroy_target_permanent { nonland_only = true; creatures_only = false })
             "Destroy target nonland permanent.")
      ; repeat
          6
          (spell
             "Harmonize"
             ~typ:Sorcery
             ~generic:2
             ~colored:[ G; G ]
             ~effect_spec:(Draw_cards 3)
             "Draw three cards.")
      ; repeat
          6
          (spell
             "Overrun"
             ~typ:Sorcery
             ~generic:2
             ~colored:[ G; G; G ]
             ~effect_spec:(Pump_all_own_creatures { power = 2; toughness = 2 })
             "Creatures you control get +2/+2 permanently (counters).")
      ; repeat
          10
          (creature
             "Gruul Spellbreaker"
             ~generic:1
             ~colored:[ R; G ]
             ~p:4
             ~t:3
             ~keywords:[ Trample; Haste ]
             "Trample, haste.")
      ; repeat
          10
          (creature
             "Charging Monstrosaur"
             ~generic:4
             ~colored:[ R ]
             ~p:5
             ~t:5
             ~keywords:[ Trample; Haste ]
             "Trample, haste.")
      ; repeat
          10
          (creature
             "Ruric's Hydra"
             ~generic:3
             ~colored:[ G; G ]
             ~p:5
             ~t:5
             ~keywords:[ Reach; Trample ]
             "Reach, trample.")
      ; repeat
          10
          (creature
             "Ghalta's Herald"
             ~generic:4
             ~colored:[ G; G ]
             ~p:7
             ~t:6
             ~keywords:[ Trample ]
             "Trample.")
      ]
  in
  { name = "Gruul Big Mana"
  ; commander
  ; partner = None
  ; attractions = []
  ; wishboard = []
  ; mainboard
  ; primer =
      "Ramp early with mana rocks, deploy oversized tramplers that punish chump blockers, \
       and threaten lethal swings with Xenagos's Champion and Overrun. Beware Azorius \
       board wipes—don't dump your whole hand into open {W}{W}{U}."
  }
;;

let default_pod =
  [ Seat.Seat_0, azorius_control
  ; Seat.Seat_1, boros_aggro
  ; Seat.Seat_2, golgari_attrition
  ; Seat.Seat_3, gruul_stompy
  ]
;;

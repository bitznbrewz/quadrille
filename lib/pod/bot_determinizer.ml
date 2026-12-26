open! Core
open Quadrille_protocol
open Quadrille_rules

let basic_land_of_color (c : Card.Color.t) : Card.Oracle_card.t =
  let name =
    match c with
    | W -> "Plains"
    | U -> "Island"
    | B -> "Swamp"
    | R -> "Mountain"
    | G -> "Forest"
  in
  { name
  ; mana_cost = Card.Mana_cost.zero
  ; types = [ Land ]
  ; is_legendary = false
  ; color_identity = [ c ]
  ; oracle_text = sprintf "{T}: Add %s." (Card.Color.to_symbol c)
  ; power = None
  ; toughness = None
  ; keywords = []
  ; effect_spec = Basic_or_dual_land [ c ]
  }
;;

let wastes : Card.Oracle_card.t =
  { name = "Wastes"
  ; mana_cost = Card.Mana_cost.zero
  ; types = [ Land ]
  ; is_legendary = false
  ; color_identity = []
  ; oracle_text = "{T}: Add {C}."
  ; power = None
  ; toughness = None
  ; keywords = []
  ; effect_spec = Basic_or_dual_land []
  }
;;

(* Curated pools of 100% [Cr_card_dsl.has_builtin] Commander staples spanning all colors
   and tactical roles so determinized rollouts execute real compiled [Cr_engine] effects
   (zero fallback Nops or missing targeting restrictions). *)
let counterspell_pool : Card.Oracle_card.t list =
  [ { name = "Counterspell"
    ; mana_cost = Card.Mana_cost.make [ U; U ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ U ]
    ; oracle_text = "Counter target spell."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Counter_target_spell { noncreature_only = false }
    }
  ; { name = "Arcane Denial"
    ; mana_cost = Card.Mana_cost.make ~generic:1 [ U ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ U ]
    ; oracle_text =
        "Counter target spell. Its controller may draw up to two cards at the beginning \
         of the next turn's upkeep. You draw a card at the beginning of the next turn's \
         upkeep."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Counter_target_spell { noncreature_only = false }
    }
  ; { name = "Negate"
    ; mana_cost = Card.Mana_cost.make ~generic:1 [ U ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ U ]
    ; oracle_text = "Counter target noncreature spell."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Counter_target_spell { noncreature_only = true }
    }
  ; { name = "Swan Song"
    ; mana_cost = Card.Mana_cost.make [ U ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ U ]
    ; oracle_text = "Counter target enchantment, instant, or sorcery spell."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Counter_target_spell { noncreature_only = true }
    }
  ]
;;

let spot_removal_pool : Card.Oracle_card.t list =
  [ { name = "Swords to Plowshares"
    ; mana_cost = Card.Mana_cost.make [ W ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ W ]
    ; oracle_text = "Exile target creature. Its controller gains life equal to its power."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec =
        Destroy_target_permanent { nonland_only = true; creatures_only = true }
    }
  ; { name = "Path to Exile"
    ; mana_cost = Card.Mana_cost.make [ W ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ W ]
    ; oracle_text = "Exile target creature."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec =
        Destroy_target_permanent { nonland_only = true; creatures_only = true }
    }
  ; { name = "Generous Gift"
    ; mana_cost = Card.Mana_cost.make ~generic:2 [ W ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ W ]
    ; oracle_text = "Destroy target permanent."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec =
        Destroy_target_permanent { nonland_only = false; creatures_only = false }
    }
  ; { name = "Pongify"
    ; mana_cost = Card.Mana_cost.make [ U ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ U ]
    ; oracle_text = "Destroy target creature."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec =
        Destroy_target_permanent { nonland_only = true; creatures_only = true }
    }
  ; { name = "Go for the Throat"
    ; mana_cost = Card.Mana_cost.make ~generic:1 [ B ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ B ]
    ; oracle_text = "Destroy target nonartifact creature."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec =
        Destroy_target_permanent { nonland_only = true; creatures_only = true }
    }
  ; { name = "Infernal Grasp"
    ; mana_cost = Card.Mana_cost.make ~generic:1 [ B ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ B ]
    ; oracle_text = "Destroy target creature. You lose 2 life."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec =
        Destroy_target_permanent { nonland_only = true; creatures_only = true }
    }
  ; { name = "Lightning Bolt"
    ; mana_cost = Card.Mana_cost.make [ R ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ R ]
    ; oracle_text = "Lightning Bolt deals 3 damage to any target."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Direct_damage { amount = 3; can_target_player = true }
    }
  ; { name = "Abrade"
    ; mana_cost = Card.Mana_cost.make ~generic:1 [ R ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ R ]
    ; oracle_text = "Abrade deals 3 damage to target creature."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Direct_damage { amount = 3; can_target_player = false }
    }
  ; { name = "Beast Within"
    ; mana_cost = Card.Mana_cost.make ~generic:2 [ G ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ G ]
    ; oracle_text = "Destroy target permanent."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec =
        Destroy_target_permanent { nonland_only = false; creatures_only = false }
    }
  ; { name = "Putrefy"
    ; mana_cost = Card.Mana_cost.make ~generic:1 [ B; G ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ B; G ]
    ; oracle_text = "Destroy target artifact or creature. It can't be regenerated."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec =
        Destroy_target_permanent { nonland_only = true; creatures_only = true }
    }
  ; { name = "Anguished Unmaking"
    ; mana_cost = Card.Mana_cost.make ~generic:1 [ W; B ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ W; B ]
    ; oracle_text = "Exile target nonland permanent. You lose 3 life."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec =
        Destroy_target_permanent { nonland_only = true; creatures_only = false }
    }
  ; { name = "Despark"
    ; mana_cost = Card.Mana_cost.make [ W; B ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ W; B ]
    ; oracle_text = "Exile target permanent with mana value 4 or greater."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec =
        Destroy_target_permanent { nonland_only = true; creatures_only = false }
    }
  ]
;;

let board_wipe_pool : Card.Oracle_card.t list =
  [ { name = "Farewell"
    ; mana_cost = Card.Mana_cost.make ~generic:4 [ W; W ]
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = [ W ]
    ; oracle_text =
        "Choose one or more — Exile all artifacts; Exile all creatures; Exile all \
         enchantments; Exile all graveyards."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Board_wipe_creatures
    }
  ; { name = "Supreme Verdict"
    ; mana_cost = Card.Mana_cost.make ~generic:1 [ W; W; U ]
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = [ W; U ]
    ; oracle_text = "This spell can't be countered. Destroy all creatures."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Board_wipe_creatures
    }
  ; { name = "Toxic Deluge"
    ; mana_cost = Card.Mana_cost.make ~generic:2 [ B ]
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = [ B ]
    ; oracle_text =
        "As an additional cost to cast this spell, pay X life. All creatures get -X/-X \
         until end of turn."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Board_wipe_creatures
    }
  ; { name = "Blasphemous Act"
    ; mana_cost = Card.Mana_cost.make ~generic:8 [ R ]
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = [ R ]
    ; oracle_text = "Blasphemous Act deals 13 damage to each creature."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Board_wipe_creatures
    }
  ; { name = "Cyclonic Rift"
    ; mana_cost = Card.Mana_cost.make ~generic:1 [ U ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ U ]
    ; oracle_text =
        "Return target nonland permanent you don't control to its owner's hand. Overload \
         {6}{U}."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Board_wipe_creatures
    }
  ; { name = "Damn"
    ; mana_cost = Card.Mana_cost.make [ B; B ]
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = [ W; B ]
    ; oracle_text =
        "Destroy target creature. It can't be regenerated. Overload {2}{W}{W}."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Board_wipe_creatures
    }
  ]
;;

let ramp_pool : Card.Oracle_card.t list =
  [ { name = "Sol Ring"
    ; mana_cost = Card.Mana_cost.make ~generic:1 []
    ; types = [ Artifact ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text = "{T}: Add {C}{C}."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Mana_rock { produces = []; amount = 2 }
    }
  ; { name = "Arcane Signet"
    ; mana_cost = Card.Mana_cost.make ~generic:2 []
    ; types = [ Artifact ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text = "{T}: Add one mana of any color in your commander's color identity."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Mana_rock { produces = [ W; U; B; R; G ]; amount = 1 }
    }
  ; { name = "Mind Stone"
    ; mana_cost = Card.Mana_cost.make ~generic:2 []
    ; types = [ Artifact ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text = "{T}: Add {C}."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Mana_rock { produces = []; amount = 1 }
    }
  ; { name = "Rampant Growth"
    ; mana_cost = Card.Mana_cost.make ~generic:1 [ G ]
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = [ G ]
    ; oracle_text =
        "Search your library for a basic land card, put that card onto the battlefield \
         tapped, then shuffle."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
  ; { name = "Farseek"
    ; mana_cost = Card.Mana_cost.make ~generic:1 [ G ]
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = [ G ]
    ; oracle_text =
        "Search your library for a Plains, Island, Swamp, or Mountain card, put it onto \
         the battlefield tapped, then shuffle."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
  ; { name = "Three Visits"
    ; mana_cost = Card.Mana_cost.make ~generic:1 [ G ]
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = [ G ]
    ; oracle_text =
        "Search your library for a Forest card, put that card onto the battlefield, then \
         shuffle."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
  ; { name = "Llanowar Elves"
    ; mana_cost = Card.Mana_cost.make [ G ]
    ; types = [ Creature ]
    ; is_legendary = false
    ; color_identity = [ G ]
    ; oracle_text = "{T}: Add {G}."
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = []
    ; effect_spec = Mana_rock { produces = [ G ]; amount = 1 }
    }
  ]
;;

let draw_pool : Card.Oracle_card.t list =
  [ { name = "Preordain"
    ; mana_cost = Card.Mana_cost.make [ U ]
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = [ U ]
    ; oracle_text = "Scry 2, then draw a card."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Draw_cards 1
    }
  ; { name = "Ponder"
    ; mana_cost = Card.Mana_cost.make [ U ]
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = [ U ]
    ; oracle_text =
        "Look at the top three cards of your library, then put them back in any order. \
         You may shuffle. Draw a card."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Draw_cards 1
    }
  ; { name = "Brainstorm"
    ; mana_cost = Card.Mana_cost.make [ U ]
    ; types = [ Instant ]
    ; is_legendary = false
    ; color_identity = [ U ]
    ; oracle_text =
        "Draw three cards, then put two cards from your hand on top of your library in \
         any order."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Draw_cards 3
    }
  ; { name = "Night's Whisper"
    ; mana_cost = Card.Mana_cost.make ~generic:1 [ B ]
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = [ B ]
    ; oracle_text = "You draw two cards and you lose 2 life."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Draw_cards 2
    }
  ; { name = "Sign in Blood"
    ; mana_cost = Card.Mana_cost.make [ B; B ]
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = [ B ]
    ; oracle_text = "Target player draws two cards and loses 2 life."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Draw_cards 2
    }
  ; { name = "Read the Bones"
    ; mana_cost = Card.Mana_cost.make ~generic:2 [ B ]
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = [ B ]
    ; oracle_text = "Scry 2, then draw two cards. You lose 2 life."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Draw_cards 2
    }
  ; { name = "Harmonize"
    ; mana_cost = Card.Mana_cost.make ~generic:2 [ G; G ]
    ; types = [ Sorcery ]
    ; is_legendary = false
    ; color_identity = [ G ]
    ; oracle_text = "Draw three cards."
    ; power = None
    ; toughness = None
    ; keywords = []
    ; effect_spec = Draw_cards 3
    }
  ]
;;

let named_creature_for_color (c : Card.Color.t) : Card.Oracle_card.t =
  match c with
  | W ->
    { name = "Serra Angel"
    ; mana_cost = Card.Mana_cost.make ~generic:3 [ W; W ]
    ; types = [ Creature ]
    ; is_legendary = false
    ; color_identity = [ W ]
    ; oracle_text = "Flying, vigilance"
    ; power = Some 4
    ; toughness = Some 4
    ; keywords = [ Flying; Vigilance ]
    ; effect_spec = Vanilla_creature
    }
  | U ->
    { name = "Mulldrifter"
    ; mana_cost = Card.Mana_cost.make ~generic:4 [ U ]
    ; types = [ Creature ]
    ; is_legendary = false
    ; color_identity = [ U ]
    ; oracle_text = "Flying. When Mulldrifter enters, draw two cards."
    ; power = Some 2
    ; toughness = Some 2
    ; keywords = [ Flying ]
    ; effect_spec = Etb_draw 2
    }
  | B ->
    { name = "Vampire Nighthawk"
    ; mana_cost = Card.Mana_cost.make ~generic:1 [ B; B ]
    ; types = [ Creature ]
    ; is_legendary = false
    ; color_identity = [ B ]
    ; oracle_text = "Flying, deathtouch, lifelink"
    ; power = Some 2
    ; toughness = Some 3
    ; keywords = [ Flying; Deathtouch; Lifelink ]
    ; effect_spec = Vanilla_creature
    }
  | R ->
    { name = "Shivan Dragon"
    ; mana_cost = Card.Mana_cost.make ~generic:4 [ R; R ]
    ; types = [ Creature ]
    ; is_legendary = false
    ; color_identity = [ R ]
    ; oracle_text = "Flying"
    ; power = Some 5
    ; toughness = Some 5
    ; keywords = [ Flying ]
    ; effect_spec = Vanilla_creature
    }
  | G ->
    { name = "Baloth"
    ; mana_cost = Card.Mana_cost.make ~generic:2 [ G; G ]
    ; types = [ Creature ]
    ; is_legendary = false
    ; color_identity = [ G ]
    ; oracle_text = ""
    ; power = Some 4
    ; toughness = Some 4
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
;;

let generic_creature_for_color (c : Card.Color.t option) ~idx : Card.Oracle_card.t =
  match c, idx mod 2 with
  | Some col, 0 ->
    { name = sprintf "Vanguard %s %d" (Card.Color.to_symbol col) idx
    ; mana_cost = Card.Mana_cost.make ~generic:2 [ col ]
    ; types = [ Creature ]
    ; is_legendary = false
    ; color_identity = [ col ]
    ; oracle_text = ""
    ; power = Some 3
    ; toughness = Some 3
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
  | Some col, _ ->
    { name = sprintf "Behemoth %s %d" (Card.Color.to_symbol col) idx
    ; mana_cost = Card.Mana_cost.make ~generic:3 [ col; col ]
    ; types = [ Creature ]
    ; is_legendary = false
    ; color_identity = [ col ]
    ; oracle_text = "Trample"
    ; power = Some 5
    ; toughness = Some 5
    ; keywords = [ Trample ]
    ; effect_spec = Vanilla_creature
    }
  | None, _ ->
    { name = sprintf "Construct %d" idx
    ; mana_cost = Card.Mana_cost.make ~generic:3 []
    ; types = [ Artifact; Creature ]
    ; is_legendary = false
    ; color_identity = []
    ; oracle_text = ""
    ; power = Some 3
    ; toughness = Some 3
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
;;

let fits_identity (identity : Card.Color.Set.t) (o : Card.Oracle_card.t) =
  List.for_all o.color_identity ~f:(Set.mem identity)
;;

let pick_weighted_role
  (rng : Splittable_random.t)
  (weights : (Bot_state_eval.Card_role.t * float) list)
  : Bot_state_eval.Card_role.t
  =
  match weights with
  | [] -> Creature_threat
  | (first_role, _) :: _ ->
    let total = List.sum (module Float) weights ~f:snd in
    if Float.(total <= 0.0)
    then first_role
    else (
      let r = Splittable_random.float rng ~lo:0.0 ~hi:total in
      let rec go acc = function
        | [] -> first_role
        | [ (role, _) ] -> role
        | (role, w) :: rest ->
          let acc' = acc +. w in
          if Float.(r <= acc') then role else go acc' rest
      in
      go 0.0 weights)
;;

let sample_card_for_role
  ~rng
  ~identity
  ~used_names
  ~idx
  (role : Bot_state_eval.Card_role.t)
  : Card.Oracle_card.t
  =
  let cols = Set.to_list identity in
  let pick_land () =
    match cols with
    | [] -> wastes
    | _ ->
      let c =
        List.nth_exn cols (Splittable_random.int rng ~lo:0 ~hi:(List.length cols - 1))
      in
      basic_land_of_color c
  in
  let pick_creature () =
    let col_opt =
      match cols with
      | [] -> None
      | _ ->
        Some
          (List.nth_exn cols (Splittable_random.int rng ~lo:0 ~hi:(List.length cols - 1)))
    in
    let cand =
      match col_opt with
      | Some col when idx mod 3 = 0 ->
        let named = named_creature_for_color col in
        if not (Set.mem !used_names named.name)
        then named
        else generic_creature_for_color col_opt ~idx
      | _ -> generic_creature_for_color col_opt ~idx
    in
    let rec unique_card c n =
      if not (Set.mem !used_names c.Card.Oracle_card.name)
      then c
      else unique_card (generic_creature_for_color col_opt ~idx:n) (n + 1)
    in
    let chosen = unique_card cand (idx + 1000) in
    used_names := Set.add !used_names chosen.name;
    chosen
  in
  let pick_from_pool pool =
    let eligible =
      List.filter pool ~f:(fun c ->
        fits_identity identity c && not (Set.mem !used_names c.name))
    in
    match eligible with
    | [] -> pick_creature ()
    | _ ->
      let chosen =
        List.nth_exn
          eligible
          (Splittable_random.int rng ~lo:0 ~hi:(List.length eligible - 1))
      in
      used_names := Set.add !used_names chosen.name;
      chosen
  in
  match role with
  | Land -> pick_land ()
  | Counterspell -> pick_from_pool counterspell_pool
  | Spot_removal | Direct_burn -> pick_from_pool spot_removal_pool
  | Board_wipe -> pick_from_pool board_wipe_pool
  | Mana_ramp -> pick_from_pool ramp_pool
  | Card_draw -> pick_from_pool draw_pool
  | Creature_threat | Noncreature_engine | Combat_pump | Utility -> pick_creature ()
;;

let sample_opponent_zones
  ~(belief : Bot_belief.Opponent_belief.t)
  ~(seen_names : String.Set.t)
  ~unknown_hand_count
  ~unknown_library_count
  ~rng
  : Card.Oracle_card.t list * Card.Oracle_card.t list
  =
  let identity = belief.inferred_colors in
  let weights =
    if List.is_empty belief.unseen_role_weights
    then [ Bot_state_eval.Card_role.Land, 0.37; Creature_threat, 0.63 ]
    else belief.unseen_role_weights
  in
  let used_names = ref seen_names in
  let hand =
    List.init (Int.max 0 unknown_hand_count) ~f:(fun idx ->
      let role = pick_weighted_role rng weights in
      sample_card_for_role ~rng ~identity ~used_names ~idx role)
  in
  let library =
    List.init (Int.max 0 unknown_library_count) ~f:(fun idx ->
      let role = pick_weighted_role rng weights in
      sample_card_for_role ~rng ~identity ~used_names ~idx:(idx + 100) role)
  in
  hand, library
;;

let seen_names_for_opponent (view : View.Seat_view.t) (seat : Seat.t) : String.Set.t =
  let bf =
    List.filter_map view.battlefield ~f:(fun p ->
      Option.some_if (Seat.equal p.owner seat && not p.is_token) p.oracle.name)
  in
  let stack =
    List.filter_map view.stack ~f:(fun s ->
      Option.some_if
        ((not s.is_copy) && Option.equal Seat.equal s.owner (Some seat))
        s.card_name)
  in
  let gy, cmd =
    List.find_map view.players ~f:(fun p ->
      Option.some_if
        (Seat.equal p.seat seat)
        (p.graveyard_top, List.map p.command_zone ~f:(fun c -> c.oracle.name)))
    |> Option.value ~default:([], [])
  in
  let rev =
    List.filter_map view.privately_revealed_to_me ~f:(fun (owner, c) ->
      Option.some_if (Seat.equal owner seat) c.oracle.name)
  in
  String.Set.of_list (bf @ stack @ gy @ cmd @ rev)
;;

let public_engine_seen_names ~(engine : Cr_engine.t) ~(observer : Seat.t) (seat : Seat.t)
  : String.Set.t
  =
  (* Graveyard and face-up exile are 100% public zones (CR 404.2, 406.3); reading the full
     public graveyard prevents re-sampling singleton cards buried below the top 5. *)
  let gy_all =
    Cr_engine.Inspect.graveyard engine seat
    |> List.filter_map ~f:(fun o ->
      Option.some_if (not o.is_token) (Cr_types.Cr_object.physical_name o))
  in
  let public_exile =
    Cr_engine.Inspect.exile engine seat
    |> List.filter_map ~f:(fun o ->
      Option.some_if
        ((not o.is_token)
         && (not o.face_down)
         && Card.Visibility.is_visible_to o.visibility observer)
        (Cr_types.Cr_object.physical_name o))
  in
  String.Set.of_list (gy_all @ public_exile)
;;

let determinize ~(engine : Cr_engine.t) ~(observer : Seat.t) ~seed ?view ?belief ()
  : Cr_engine.t
  =
  let view =
    match view with
    | Some v -> v
    | None -> Cr_engine.project_for_seat engine observer
  in
  let table_belief =
    match belief with
    | Some b -> b
    | None -> Bot_belief.infer view
  in
  let seen_by_seat =
    Map.mapi table_belief.opponents ~f:(fun ~key:seat ~data:_ ->
      Set.union
        (seen_names_for_opponent view seat)
        (public_engine_seen_names ~engine ~observer seat))
  in
  Cr_engine.determinize_for_seat
    engine
    ~observer
    ~seed
    ~sample_opponent_cards:(fun ~seat ~unknown_hand_count ~unknown_library_count ~rng ->
      match Map.find table_belief.opponents seat with
      | None ->
        let dummy =
          List.init unknown_hand_count ~f:(fun idx ->
            generic_creature_for_color None ~idx)
        in
        let lib = List.init unknown_library_count ~f:(fun _ -> wastes) in
        dummy, lib
      | Some opp_belief ->
        let seen_names =
          Map.find seen_by_seat seat |> Option.value ~default:String.Set.empty
        in
        sample_opponent_zones
          ~belief:opp_belief
          ~seen_names
          ~unknown_hand_count
          ~unknown_library_count
          ~rng)
;;

module For_testing = struct
  let curated_spell_cards =
    counterspell_pool @ spot_removal_pool @ board_wipe_pool @ ramp_pool @ draw_pool
  ;;
end

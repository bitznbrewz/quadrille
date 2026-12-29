open! Core
open Quadrille_protocol
open Quadrille_rules
open Quadrille_pod
open Cr_types
module Dsl = Cr_card_dsl

let mk_oracle
  ~name
  ?(mana_cost = Card.Mana_cost.zero)
  ~types
  ?(is_legendary = false)
  ?(color_identity = [])
  ?power
  ?toughness
  ?(keywords = [])
  ?(effect_spec = Card.Effect_spec.Vanilla_creature)
  ()
  : Card.Oracle_card.t
  =
  { name
  ; mana_cost
  ; types
  ; is_legendary
  ; color_identity
  ; oracle_text = ""
  ; power
  ; toughness
  ; keywords
  ; effect_spec
  }
;;

let basic_land name col =
  mk_oracle ~name ~types:[ Land ] ~effect_spec:(Basic_or_dual_land [ col ]) ()
;;

let make_two_seat_decks () =
  let cmd =
    mk_oracle
      ~name:"Test Commander"
      ~mana_cost:(Card.Mana_cost.make ~generic:1 [ W; U; B; R; G ])
      ~types:[ Creature ]
      ~is_legendary:true
      ~color_identity:Card.Color.all
      ~power:4
      ~toughness:4
      ()
  in
  let mainboard =
    [ basic_land "Plains" W
    ; basic_land "Island" U
    ; basic_land "Swamp" B
    ; basic_land "Mountain" R
    ; basic_land "Forest" G
    ; basic_land "Plains" W
    ; basic_land "Island" U
    ; basic_land "Swamp" B
    ; basic_land "Mountain" R
    ; basic_land "Forest" G
    ; mk_oracle
        ~name:"Grizzly Bears"
        ~mana_cost:(Card.Mana_cost.make ~generic:1 [ G ])
        ~types:[ Creature ]
        ~power:2
        ~toughness:2
        ()
    ; mk_oracle
        ~name:"Optic Cantrip"
        ~mana_cost:(Card.Mana_cost.make [ U ])
        ~types:[ Instant ]
        ~effect_spec:(Draw_cards 1)
        ()
    ]
  in
  let deck : Deck.t =
    { name = "Test"
    ; commander = cmd
    ; partner = None
    ; attractions = []
    ; wishboard = []
    ; mainboard
    ; primer = "Test"
    }
  in
  [ Seat.Seat_0, deck; Seat.Seat_1, deck ]
;;

let make_engine ?(extra_defs = String.Map.empty) ?(seed = 42) () =
  let eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 7001)
      ~seed
      ~max_turns:10
      ~enable_talk:false
      ~extra_defs
      ~decks:(make_two_seat_decks ())
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng true;
  eng
;;

let find_choice_idx choices ~f =
  List.find_mapi choices ~f:(fun i c -> if f c then Some i else None)
;;

let choose_and_resolve ?choose_option eng seat ~f =
  match Cr_engine.advance eng with
  | Needs_decision { seat = s; prompt = Priority choices; _ } when Seat.equal s seat ->
    let idx = find_choice_idx choices ~f |> Option.value_exn in
    Cr_engine.apply_action
      eng
      seat
      (Choose_legal_index { index = idx; mana_constraint = None })
    |> Result.ok_or_failwith;
    Option.iter choose_option ~f:(fun pick ->
      match Cr_engine.advance eng with
      | Needs_decision { seat = os; prompt = Choose_options { min_choices; _ }; _ } ->
        Cr_engine.apply_action eng os (Choose_option_indices (pick min_choices))
        |> Result.ok_or_failwith
      | other ->
        failwithf
          "Expected Choose_options after action, got %s"
          (Sexp.to_string (Engine_intf.Step_result.sexp_of_t other))
          ());
    Cr_engine.Inspect.resolve_all_stack eng
  | other ->
    failwithf
      "Expected Priority for %s, got %s"
      (Seat.to_string seat)
      (Sexp.to_string (Engine_intf.Step_result.sexp_of_t other))
      ()
;;

let%expect_test "extra_defs overlay lookup: normalization, front-face, built-in \
                 precedence, coverage, and Replay_journal"
  =
  let custom_def =
    { (Dsl.Card_def.default
         ~name:"Urza\xe2\x80\x99s Custom Engine // Back"
         ~coverage:Full)
      with
      mana_abilities =
        [ Colored_amount
            { colors = [ U ]
            ; amount = 2
            ; any_color = false
            ; life_cost = 0
            ; sacrifice_self = false
            }
        ]
    }
  in
  (* Attempt to override built-in Sol Ring via extra_defs — built-in MUST win! *)
  let fake_sol_ring =
    { (Dsl.Card_def.default ~name:"Sol Ring" ~coverage:(Partial "fake override")) with
      mana_abilities = []
    }
  in
  let extra_defs =
    String.Map.of_alist_exn
      [ "Urza\xe2\x80\x99s Custom Engine // Back", custom_def; "Sol Ring", fake_sol_ring ]
    |> Dsl.normalize_extra_defs
  in
  let builtin_case = Dsl.lookup_by_name ~extra_defs "  SOL RING  " |> Option.value_exn in
  let builtin_curly =
    Dsl.lookup_by_name ~extra_defs "Teferi\xe2\x80\x99s Protection" |> Option.value_exn
  in
  let builtin_mdfc =
    Dsl.lookup_by_name ~extra_defs "Sea Gate Restoration // Sea Gate, Reborn"
    |> Option.value_exn
  in
  let custom_exact =
    Dsl.lookup_by_name ~extra_defs "urza's custom engine // back" |> Option.value_exn
  in
  let custom_front =
    Dsl.lookup_by_name ~extra_defs "URZA'S CUSTOM ENGINE" |> Option.value_exn
  in
  let unnorm_extra =
    String.Map.singleton
      "Llanowar Mystic"
      (Dsl.Card_def.default ~name:"Llanowar Mystic" ~coverage:Full)
  in
  let unnorm_hit =
    Dsl.lookup_by_name ~extra_defs:unnorm_extra "Llanowar Mystic" |> Option.is_some
  in
  (* Coverage_report.compute respects extra_defs *)
  let custom_oracle =
    mk_oracle
      ~name:"Urza's Custom Engine"
      ~mana_cost:(Card.Mana_cost.make ~generic:2 [])
      ~types:[ Artifact ]
      ()
  in
  let cmd =
    mk_oracle
      ~name:"Test Commander"
      ~mana_cost:(Card.Mana_cost.make ~generic:1 [ U ])
      ~types:[ Creature ]
      ~is_legendary:true
      ~color_identity:[ U ]
      ~power:2
      ~toughness:2
      ()
  in
  let cov_deck : Deck.t =
    { name = "Cov"
    ; commander = cmd
    ; partner = None
    ; attractions = []
    ; wishboard = []
    ; mainboard = [ custom_oracle ]
    ; primer = ""
    }
  in
  let cov_without = Dsl.Coverage_report.compute [ Seat_0, cov_deck ] in
  let cov_with = Dsl.Coverage_report.compute ~extra_defs [ Seat_0, cov_deck ] in
  (* Replay_journal persists extra_defs through Sexp + Yojson and verifies cleanly *)
  let decks = make_two_seat_decks () in
  let extra_list = [ "Urza's Custom Engine", custom_def ] in
  let rec_ =
    Replay_journal.Recorder.create
      ~game_id:(Ids.Game_id.of_int 7002)
      ~seed:9
      ~max_turns:2
      ~enable_talk:false
      ~decks
      ()
  in
  Replay_journal.Recorder.set_extra_defs rec_ extra_list;
  let eng =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 7002)
      ~seed:9
      ~max_turns:2
      ~enable_talk:false
      ~extra_defs:(String.Map.of_alist_exn extra_list)
      ~decks
      ()
    |> Result.ok_or_failwith
  in
  let journal = Replay_journal.Recorder.finalize ~events:(Cr_engine.events eng) rec_ in
  let sexp_rt = Replay_journal.t_of_sexp (Replay_journal.sexp_of_t journal) in
  let json_rt = Replay_journal.t_of_yojson (Replay_journal.yojson_of_t journal) in
  let verify_sexp =
    Replay_journal.verify ~check_invariants:true sexp_rt |> Result.is_ok
  in
  let verify_json =
    Replay_journal.verify ~check_invariants:true json_rt |> Result.is_ok
  in
  printf
    "sol_ring_preserved=%b curly_hit=%b mdfc_hit=%b custom_exact=%b custom_front=%b \
     unnorm_hit=%b has_builtin_sol=%b has_builtin_custom=%b has_compiled_custom=%b \
     cov_full=%d->%d replay_ok=%b/%b\n"
    (not (List.is_empty builtin_case.mana_abilities))
    (String.equal builtin_curly.name "Teferi's Protection")
    (String.equal builtin_mdfc.name "Sea Gate Restoration")
    (Dsl.Card_def.equal custom_exact custom_def)
    (Dsl.Card_def.equal custom_front custom_def)
    unnorm_hit
    (Dsl.has_builtin "sol ring")
    (Dsl.has_builtin "Urza's Custom Engine")
    (Dsl.has_compiled ~extra_defs "Urza's Custom Engine")
    cov_without.unique_full
    cov_with.unique_full
    verify_sexp
    verify_json;
  [%expect
    {|
    sol_ring_preserved=true curly_hit=true mdfc_hit=true custom_exact=true custom_front=true unnorm_hit=true has_builtin_sol=true has_builtin_custom=false has_compiled_custom=true cov_full=0->1 replay_ok=true/true
    |}]
;;

let%expect_test "CR 302.6 mana dork summoning sickness + Haste dork + MDFC back-face \
                 land mana"
  =
  let dork_def =
    { (Dsl.Card_def.default ~name:"Custom Mystic" ~coverage:Full) with
      mana_abilities =
        [ Colored_amount
            { colors = [ G ]
            ; amount = 1
            ; any_color = false
            ; life_cost = 0
            ; sacrifice_self = false
            }
        ]
    }
  in
  let haste_dork_def =
    { (Dsl.Card_def.default ~name:"Hasty Mystic" ~coverage:Full) with
      extra_keywords = [ Haste ]
    ; mana_abilities =
        [ Colored_amount
            { colors = [ R ]
            ; amount = 1
            ; any_color = false
            ; life_cost = 0
            ; sacrifice_self = false
            }
        ]
    }
  in
  let extra_defs =
    String.Map.of_alist_exn [ "Custom Mystic", dork_def; "Hasty Mystic", haste_dork_def ]
  in
  let eng = make_engine ~extra_defs () in
  let dork_oracle =
    mk_oracle
      ~name:"Custom Mystic"
      ~mana_cost:(Card.Mana_cost.make [ G ])
      ~types:[ Creature ]
      ~power:1
      ~toughness:1
      ()
  in
  let haste_oracle =
    mk_oracle
      ~name:"Hasty Mystic"
      ~mana_cost:(Card.Mana_cost.make [ R ])
      ~types:[ Creature ]
      ~power:1
      ~toughness:1
      ()
  in
  let dork =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_0
      ~summoning_sick:true
      dork_oracle
  in
  let open_while_sick = Cr_engine.Inspect.open_mana_sources eng Seat_0 in
  dork.summoning_sick <- false;
  let open_after_untap = Cr_engine.Inspect.open_mana_sources eng Seat_0 in
  ignore
    (Cr_engine.Inspect.put_on_battlefield
       eng
       ~owner:Seat_0
       ~summoning_sick:true
       haste_oracle
     : Cr_object.t);
  let open_with_haste = Cr_engine.Inspect.open_mana_sources eng Seat_0 in
  (* MDFC back-face land tapping for mana *)
  let eng2 = make_engine () in
  let sea_gate_oracle =
    mk_oracle
      ~name:"Sea Gate Restoration"
      ~mana_cost:(Card.Mana_cost.make ~generic:4 [ U; U; U ])
      ~types:[ Sorcery ]
      ()
  in
  let sg = Cr_engine.Inspect.put_in_hand eng2 ~owner:Seat_0 sea_gate_oracle in
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_0 Precombat_main;
  choose_and_resolve
    ~choose_option:(fun _ -> [ 1 ])
    eng2
    Seat_0
    ~f:(function
      | Play_land { card_id; _ } -> Ids.Card_instance_id.equal card_id sg.id
      | _ -> false);
  let mdfc_open_mana = Cr_engine.Inspect.open_mana_sources eng2 Seat_0 in
  (* Verify we can actually pay {U} using the MDFC back-face land! *)
  let opt =
    Cr_engine.Inspect.put_in_hand
      eng2
      ~owner:Seat_0
      (mk_oracle
         ~name:"Optic Cantrip"
         ~mana_cost:(Card.Mana_cost.make [ U ])
         ~types:[ Instant ]
         ~effect_spec:(Draw_cards 1)
         ())
  in
  let can_cast_blue =
    match Cr_engine.advance eng2 with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      List.exists choices ~f:(function
        | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id opt.id
        | _ -> false)
    | _ -> false
  in
  Cr_engine.invariant eng;
  Cr_engine.invariant eng2;
  printf
    "sick=%d not_sick=%d with_haste=%d mdfc_mana=%d can_cast_blue=%b\n"
    open_while_sick
    open_after_untap
    open_with_haste
    mdfc_open_mana
    can_cast_blue;
  [%expect {|
    sick=0 not_sick=1 with_haste=2 mdfc_mana=1 can_cast_blue=true
    |}]
;;

let%expect_test "Landfall, additional land plays, continuous grants and cost reduction"
  =
  let exploration_def =
    { (Dsl.Card_def.default ~name:"Extra Lands Aura" ~coverage:Full) with
      statics = [ Additional_land_drops 1 ]
    }
  in
  let landfall_def =
    { (Dsl.Card_def.default ~name:"Landfall Watcher" ~coverage:Full) with
      triggers =
        [ { event = Dsl.Trigger_event.enters ~controller:You (Has_type Land)
          ; label = "Landfall gain 2 life"
          ; body = Core (Gain_life (Controller, Const 2))
          ; once_per_turn = false
          ; requires_untapped = false
          ; condition = Always
          ; optional_payment = None
          }
        ]
    }
  in
  let elf_lord_def =
    { (Dsl.Card_def.default ~name:"Elf Archdruid Test" ~coverage:Full) with
      subtypes = [ Creature_type "Elf" ]
    ; statics =
        [ Continuous_grant
            { cond = Always
            ; filter =
                And
                  [ Has_type Creature
                  ; Controlled_by You
                  ; Not Self
                  ; Has_subtype (Creature_type "Elf")
                  ]
            ; mods = Modify_pt (Const 1, Const 1) :: [ Add_keyword Trample ]
            }
        ]
    }
  in
  let elf_def =
    { (Dsl.Card_def.default ~name:"Test Elf" ~coverage:Full) with
      subtypes = [ Creature_type "Elf" ]
    }
  in
  let sword_def =
    { (Dsl.Card_def.default ~name:"Test Sword" ~coverage:Full) with
      subtypes = [ Equipment ]
    ; statics =
        [ Continuous_grant
            { cond = Always
            ; filter = Attached_to_source
            ; mods = [ Modify_pt (Const 2, Const 3) ]
            }
        ]
    }
  in
  let medallion_def =
    { (Dsl.Card_def.default ~name:"Blue Medallion Test" ~coverage:Full) with
      statics =
        [ Cost_modifier
            { filter = And [ Or [ Has_type Instant; Has_type Sorcery ]; Has_color U ]
            ; delta = Const (-2)
            ; applies_to = You
            }
        ]
    }
  in
  let extra_defs =
    String.Map.of_alist_exn
      [ "Extra Lands Aura", exploration_def
      ; "Landfall Watcher", landfall_def
      ; "Elf Archdruid Test", elf_lord_def
      ; "Test Elf", elf_def
      ; "Test Sword", sword_def
      ; "Blue Medallion Test", medallion_def
      ]
  in
  let eng = make_engine ~extra_defs () in
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  ignore
    (Cr_engine.Inspect.put_on_battlefield
       eng
       ~owner:Seat_0
       (mk_oracle ~name:"Extra Lands Aura" ~types:[ Enchantment ] ())
     : Cr_object.t);
  ignore
    (Cr_engine.Inspect.put_on_battlefield
       eng
       ~owner:Seat_0
       (mk_oracle ~name:"Landfall Watcher" ~types:[ Creature ] ~power:2 ~toughness:2 ())
     : Cr_object.t);
  let l1 = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (basic_land "Forest" G) in
  let l2 = Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 (basic_land "Island" U) in
  choose_and_resolve eng Seat_0 ~f:(function
    | Play_land { card_id; _ } -> Ids.Card_instance_id.equal card_id l1.id
    | _ -> false);
  choose_and_resolve eng Seat_0 ~f:(function
    | Play_land { card_id; _ } -> Ids.Card_instance_id.equal card_id l2.id
    | _ -> false);
  let life_after_2_lands = Cr_engine.Inspect.life eng Seat_0 in
  (* The lord's grant and the attached equipment's grant stack. *)
  let lord =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_0
      (mk_oracle ~name:"Elf Archdruid Test" ~types:[ Creature ] ~power:2 ~toughness:2 ())
  in
  let elf =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_0
      (mk_oracle ~name:"Test Elf" ~types:[ Creature ] ~power:1 ~toughness:1 ())
  in
  let sword =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_0
      (mk_oracle ~name:"Test Sword" ~types:[ Artifact ] ())
  in
  Cr_engine.Inspect.attach_to eng ~attachment_id:sword.id ~target_id:elf.id;
  let lord_ev = Cr_engine.Inspect.evaluated_object eng lord.id |> Option.value_exn in
  let elf_ev = Cr_engine.Inspect.evaluated_object eng elf.id |> Option.value_exn in
  (* Blue Medallion Test reduces {2}{U} to {U}. *)
  ignore
    (Cr_engine.Inspect.put_on_battlefield
       eng
       ~owner:Seat_0
       (mk_oracle ~name:"Blue Medallion Test" ~types:[ Artifact ] ())
     : Cr_object.t);
  let big_blue =
    Cr_engine.Inspect.put_in_hand
      eng
      ~owner:Seat_0
      (mk_oracle
         ~name:"Divination Test"
         ~mana_cost:(Card.Mana_cost.make ~generic:2 [ U ])
         ~types:[ Sorcery ]
         ~effect_spec:(Draw_cards 2)
         ())
  in
  (* Tap the Island for {U} only (leave Forest tapped so only 1 mana available!) *)
  l1.tapped <- true;
  let reduced_cast_ok =
    match Cr_engine.advance eng with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      List.exists choices ~f:(function
        | Cast_spell { card_id; effective_mana_value; _ } ->
          Ids.Card_instance_id.equal card_id big_blue.id && effective_mana_value = 1
        | _ -> false)
    | _ -> false
  in
  Cr_engine.invariant eng;
  printf
    "life=%d lord_pt=%d/%d elf_pt=%d/%d elf_trample=%b reduced_cast_ok=%b\n"
    life_after_2_lands
    (Evaluated_characteristics.effective_power lord_ev)
    (Evaluated_characteristics.effective_toughness lord_ev)
    (Evaluated_characteristics.effective_power elf_ev)
    (Evaluated_characteristics.effective_toughness elf_ev)
    (Evaluated_characteristics.has_keyword elf_ev Trample)
    reduced_cast_ok;
  [%expect {|
    life=44 lord_pt=2/2 elf_pt=4/5 elf_trample=true reduced_cast_ok=true
    |}]
;;

let%expect_test "Search, reanimation, filtered destruction, discard, flicker, opponent \
                 casts, own creature deaths and sacrifice"
  =
  let ramp_def =
    { (Dsl.Card_def.default ~name:"Custom Ramp" ~coverage:Full) with
      spell =
        Resolve
          (Core
             (Search_library
                { who = Controller
                ; filter = And [ Has_type Land; Basic ]
                ; to_zone = Battlefield
                ; to_top = false
                ; tapped = true
                ; count = 1
                ; reveal = true
                ; optional = false
                ; shuffle = true
                ; by_controller = false
                }))
    }
  in
  let reanimate_def =
    { (Dsl.Card_def.default ~name:"Custom Reanimate" ~coverage:(Partial "auto-picks gy")) with
      spell =
        Resolve
          (Core
             (Sequence
                [ Move_object
                    (Reanimate
                       { target = `Gy_permanent (Object_filter.Has_type Creature); tapped = true })
                ; Lose_life (Controller, Previous_mana_value)
                ]))
    }
  in
  let wipe_def =
    { (Dsl.Card_def.default ~name:"Custom Wipe" ~coverage:Full) with
      spell =
        Resolve
          (Core
             (Move_matching
                { from_zone = `Battlefield
                ; filter =
                    And
                      [ Or [ Has_type Artifact; Has_type Enchantment ]
                      ; Controlled_by Opponent
                      ; Not Self
                      ; Mana_value (Le, Const 3)
                      ]
                ; destination = Destroy { cant_regenerate = false }
                }))
    }
  in
  let discard_def =
    { (Dsl.Card_def.default ~name:"Custom Discard" ~coverage:(Partial "auto-picks discard")) with
      spell = Resolve (Core (Discard { who = Each Opponent; count = Const 2; filter = Any }))
    }
  in
  let flicker_def =
    { (Dsl.Card_def.default ~name:"Custom Flicker" ~coverage:Full) with
      spell = Resolve (Core (Move_object (Flicker (`Creature (Object_filter.Controlled_by You)))))
    }
  in
  let etb_draw_creature_def =
    { (Dsl.Card_def.default ~name:"Mulldrifter Test" ~coverage:Full) with
      triggers =
        [ { event = Dsl.Trigger_event.enters Self
          ; label = "ETB draw 1"
          ; body = Core (Draw (Controller, Const 1))
          ; once_per_turn = false
          ; requires_untapped = false
          ; condition = Always
          ; optional_payment = None
          }
        ]
    }
  in
  let rhystic_def =
    { (Dsl.Card_def.default ~name:"Tax Watcher" ~coverage:Full) with
      triggers =
        [ { event = Dsl.Trigger_event.cast ~caster:Opponent Any
          ; label = "Tax Watcher draw"
          ; body = Core (Draw (Controller, Const 1))
          ; once_per_turn = false
          ; requires_untapped = false
          ; condition = Always
          ; optional_payment = None
          }
        ]
    }
  in
  let sac_outlet_def =
    { (Dsl.Card_def.default ~name:"Sac Altar" ~coverage:Full) with
      triggers =
        [ { event = Dsl.Trigger_event.Dies (And [ Has_type Creature; Controlled_by You ])
          ; label = "Death ping"
          ; body = Core (Lose_life (Each Opponent, Const 1))
          ; once_per_turn = false
          ; requires_untapped = false
          ; condition = Always
          ; optional_payment = None
          }
        ]
    ; activated =
        [ { label = "Sac creature to gain 2"
          ; cost = { Dsl.Activation_cost.empty with sacrifice_creatures = 1 }
          ; timing = Instant_speed
          ; once_per_turn = false
          ; resolution_text = None
          ; from_zone = Battlefield
          ; body = Core (Gain_life (Controller, Const 2))
          }
        ]
    }
  in
  let extra_defs =
    String.Map.of_alist_exn
      [ "Custom Ramp", ramp_def
      ; "Custom Reanimate", reanimate_def
      ; "Custom Wipe", wipe_def
      ; "Custom Discard", discard_def
      ; "Custom Flicker", flicker_def
      ; "Mulldrifter Test", etb_draw_creature_def
      ; "Tax Watcher", rhystic_def
      ; "Sac Altar", sac_outlet_def
      ]
  in
  let eng = make_engine ~extra_defs () in
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  List.iter [ Mana_symbol.Color W; Color U; Color B; Color R; Color G; Colorless ] ~f:(fun s ->
    Cr_engine.Inspect.add_mana eng Seat_0 s 10);
  (* 1. Search_library *)
  let bf_before = List.length (Cr_engine.Inspect.battlefield eng) in
  let ramp =
    Cr_engine.Inspect.put_in_hand
      eng
      ~owner:Seat_0
      (mk_oracle ~name:"Custom Ramp" ~types:[ Sorcery ] ())
  in
  choose_and_resolve eng Seat_0 ~f:(function
    | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id ramp.id
    | _ -> false);
  Cr_engine.apply_action eng Seat_0 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  let bf_after_ramp = List.length (Cr_engine.Inspect.battlefield eng) in
  (* 2. Reanimate a creature tapped from an opponent's graveyard and lose its mana value in life. *)
  let opp_dead =
    Cr_engine.Inspect.put_in_graveyard
      eng
      ~owner:Seat_1
      (mk_oracle
         ~name:"Opp Titan"
         ~mana_cost:(Card.Mana_cost.make ~generic:3 [ B; B ])
         ~types:[ Creature ]
         ~power:5
         ~toughness:5
         ())
  in
  let rean =
    Cr_engine.Inspect.put_in_hand
      eng
      ~owner:Seat_0
      (mk_oracle ~name:"Custom Reanimate" ~types:[ Sorcery ] ())
  in
  choose_and_resolve eng Seat_0 ~f:(function
    | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id rean.id
    | _ -> false);
  let reanimated_ok =
    Zone.equal opp_dead.zone Battlefield
    && Seat.equal opp_dead.controller Seat_0
    && opp_dead.tapped
    && Cr_engine.Inspect.life eng Seat_0 = 35
  in
  (* 3. Only destroy opposing artifacts with mana value three or less. *)
  let opp_small_art =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_1
      (mk_oracle
         ~name:"Small Relic"
         ~mana_cost:(Card.Mana_cost.make ~generic:2 [])
         ~types:[ Artifact ]
         ())
  in
  let opp_big_art =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_1
      (mk_oracle
         ~name:"Big Relic"
         ~mana_cost:(Card.Mana_cost.make ~generic:5 [])
         ~types:[ Artifact ]
         ())
  in
  let own_small_art =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_0
      (mk_oracle
         ~name:"Own Relic"
         ~mana_cost:(Card.Mana_cost.make ~generic:1 [])
         ~types:[ Artifact ]
         ())
  in
  let wipe =
    Cr_engine.Inspect.put_in_hand
      eng
      ~owner:Seat_0
      (mk_oracle ~name:"Custom Wipe" ~types:[ Sorcery ] ())
  in
  choose_and_resolve eng Seat_0 ~f:(function
    | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id wipe.id
    | _ -> false);
  let wipe_ok =
    Zone.equal opp_small_art.zone Graveyard
    && Zone.equal opp_big_art.zone Battlefield
    && Zone.equal own_small_art.zone Battlefield
  in
  (* 4. Each opponent chooses two cards to discard. *)
  let opp_hand_before = List.length (Cr_engine.Inspect.hand eng Seat_1) in
  let disc =
    Cr_engine.Inspect.put_in_hand
      eng
      ~owner:Seat_0
      (mk_oracle ~name:"Custom Discard" ~types:[ Sorcery ] ())
  in
  choose_and_resolve eng Seat_0 ~f:(function
    | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id disc.id
    | _ -> false);
  (match Cr_engine.advance eng with
   | Needs_decision
       { seat = Seat_1; prompt = Choose_options { min_choices = 2; max_choices = 2; _ }; _ } ->
     Cr_engine.apply_action eng Seat_1 (Choose_option_indices [ 1; 0 ]) |> Result.ok_or_failwith
   | _ -> failwith "Expected two private discards");
  let opp_discarded = opp_hand_before - List.length (Cr_engine.Inspect.hand eng Seat_1) in
  (* 5. Flickering a permanent clears its counters and triggers the entry draw again. *)
  let mull =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_0
      (mk_oracle ~name:"Mulldrifter Test" ~types:[ Creature ] ~power:2 ~toughness:2 ())
  in
  Cr_object.add_counters mull Plus_one 3;
  let hand_before_flicker = List.length (Cr_engine.Inspect.hand eng Seat_0) in
  let flick =
    Cr_engine.Inspect.put_in_hand
      eng
      ~owner:Seat_0
      (mk_oracle ~name:"Custom Flicker" ~types:[ Instant ] ())
  in
  choose_and_resolve eng Seat_0 ~f:(function
    | Cast_spell { card_id; target = Some (Permanent tid); _ } ->
      Ids.Card_instance_id.equal card_id flick.id && Ids.Card_instance_id.equal tid mull.id
    | _ -> false);
  let flicker_ok =
    Zone.equal mull.zone Battlefield
    && Cr_object.counter_count mull Plus_one = 0
    && List.length (Cr_engine.Inspect.hand eng Seat_0) = hand_before_flicker + 1
  in
  (* 6. An opponent casts a spell. *)
  ignore
    (Cr_engine.Inspect.put_on_battlefield
       eng
       ~owner:Seat_1
       (mk_oracle ~name:"Tax Watcher" ~types:[ Enchantment ] ())
     : Cr_object.t);
  let s1_hand_before = List.length (Cr_engine.Inspect.hand eng Seat_1) in
  let dummy_spell =
    Cr_engine.Inspect.put_in_hand
      eng
      ~owner:Seat_0
      (mk_oracle ~name:"Dummy Spell" ~types:[ Sorcery ] ())
  in
  choose_and_resolve eng Seat_0 ~f:(function
    | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id dummy_spell.id
    | _ -> false);
  let opp_cast_drew = List.length (Cr_engine.Inspect.hand eng Seat_1) - s1_hand_before in
  (* 7. sacrifice_creatures + creature death trigger *)
  let altar =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_0
      (mk_oracle ~name:"Sac Altar" ~types:[ Artifact ] ())
  in
  let s0_life_before_sac = Cr_engine.Inspect.life eng Seat_0 in
  let s1_life_before_sac = Cr_engine.Inspect.life eng Seat_1 in
  choose_and_resolve
    ~choose_option:(fun n -> List.init n ~f:Fn.id)
    eng
    Seat_0
    ~f:(function
      | Cast_spell { card_id; card_name; _ } ->
        Ids.Card_instance_id.equal card_id altar.id
        && String.is_prefix card_name ~prefix:"Activate:"
      | _ -> false);
  let sac_gain = Cr_engine.Inspect.life eng Seat_0 - s0_life_before_sac in
  let sac_ping = s1_life_before_sac - Cr_engine.Inspect.life eng Seat_1 in
  Cr_engine.invariant eng;
  printf
    "ramp=%d->%d reanimated=%b wipe=%b opp_disc=%d flicker=%b opp_cast_drew=%d sac_gain=%d \
     sac_ping=%d\n"
    bf_before
    bf_after_ramp
    reanimated_ok
    wipe_ok
    opp_discarded
    flicker_ok
    opp_cast_drew
    sac_gain
    sac_ping;
  [%expect
    {|
    ramp=0->1 reanimated=true wipe=true opp_disc=2 flicker=true opp_cast_drew=1 sac_gain=2 sac_ping=1
    |}]
;;

let%expect_test "Cr_engine.validate_card_def: valid cards, rejection rules, and mechanical \
                 honesty downgrade"
  =
  let bolt_oracle =
    mk_oracle ~name:"Custom Bolt" ~mana_cost:(Card.Mana_cost.make [ R ]) ~types:[ Instant ] ()
  in
  let valid_bolt =
    { (Dsl.Card_def.default ~name:"Custom Bolt" ~coverage:Full) with
      spell =
        Resolve
          (Core (Deal_damage (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 3)))
    }
  in
  let valid_res = Cr_engine.validate_card_def ~oracle:bolt_oracle valid_bolt in
  (* Reject negative sentinel *)
  let neg_bolt =
    { valid_bolt with
      spell =
        Resolve
          (Core
             (Deal_damage (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const (-1))))
    }
  in
  let neg_res = Cr_engine.validate_card_def ~oracle:bolt_oracle neg_bolt in
  (* Reject absurd bound *)
  let big_bolt = { valid_bolt with spell = Resolve (Core (Draw (Controller, Const 50))) } in
  let big_res = Cr_engine.validate_card_def ~oracle:bolt_oracle big_bolt in
  (* Reject repeatable zero-cost activated ability *)
  let perm_oracle = mk_oracle ~name:"Loop Artifact" ~types:[ Artifact ] () in
  let loop_def =
    { (Dsl.Card_def.default ~name:"Loop Artifact" ~coverage:Full) with
      activated =
        [ { label = "Free infinite draw"
          ; cost = Dsl.Activation_cost.empty
          ; timing = Instant_speed
          ; once_per_turn = false
          ; resolution_text = None
          ; from_zone = Battlefield
          ; body = Core (Draw (Controller, Const 1))
          }
        ]
    }
  in
  let loop_res = Cr_engine.validate_card_def ~oracle:perm_oracle loop_def in
  (* Reject hardcoded card-specific constructor *)
  let hardcoded_def =
    { (Dsl.Card_def.default ~name:"Loop Artifact" ~coverage:Full) with
      statics = [ Special Krrik_phyrexian_black ]
    }
  in
  let hardcoded_res = Cr_engine.validate_card_def ~oracle:perm_oracle hardcoded_def in
  let hardcoded_eff_def =
    { (Dsl.Card_def.default ~name:"Custom Bolt" ~coverage:Full) with
      spell = Resolve (Special Grasp_of_fate_etb)
    }
  in
  let hardcoded_eff_res = Cr_engine.validate_card_def ~oracle:bolt_oracle hardcoded_eff_def in
  (* Reject unsupported from_zone and invalid Modal *)
  let bad_modal =
    { valid_bolt with
      spell =
        Resolve
          (Core
             (Modal
                { presentation = `Printed
                ; header = "Bad"
                ; min_choices = 1
                ; max_choices = 1
                ; modes = []
                }))
    }
  in
  let bad_modal_res = Cr_engine.validate_card_def ~oracle:bolt_oracle bad_modal in
  (* Scry explicitly asks which cards to put on the bottom and how to order the rest. *)
  let scry_oracle =
    mk_oracle ~name:"Custom Ponder" ~mana_cost:(Card.Mana_cost.make [ U ]) ~types:[ Sorcery ] ()
  in
  let scry_full =
    { (Dsl.Card_def.default ~name:"Custom Ponder" ~coverage:Full) with
      spell = Resolve (Core (Sequence [ Look_at (Scry 2); Draw (Controller, Const 1) ]))
    }
  in
  let scry_ok, scry_tier, warning_count =
    match Cr_engine.validate_card_def ~oracle:scry_oracle scry_full with
    | Ok (sanitized, warnings) ->
      true, Dsl.Coverage_tier.to_string sanitized.coverage, List.length warnings
    | Error _ -> false, "error", 0
  in
  (* Wheel is NOT auto-picked: stays Full with 0 warnings *)
  let wheel_oracle =
    mk_oracle
      ~name:"Custom Wheel"
      ~mana_cost:(Card.Mana_cost.make ~generic:2 [ R ])
      ~types:[ Sorcery ]
      ()
  in
  let wheel_def =
    { (Dsl.Card_def.default ~name:"Custom Wheel" ~coverage:Full) with
      spell =
        Resolve
          (Core
             (Sequence
                [ Discard { who = Each Any; count = Recipient_hand_size; filter = Any }
                ; Draw (Each Any, Const 7)
                ]))
    }
  in
  let wheel_stays_full =
    match Cr_engine.validate_card_def ~oracle:wheel_oracle wheel_def with
    | Ok (sanitized, warnings) ->
      Dsl.Coverage_tier.is_full sanitized.coverage && List.is_empty warnings
    | Error _ -> false
  in
  printf
    "valid=%b neg_err=%b big_err=%b loop_err=%b hc_stat_err=%b hc_eff_err=%b modal_err=%b \
     scry_ok=%b tier=%s warnings=%d wheel_full=%b\n"
    (Result.is_ok valid_res)
    (Result.is_error neg_res)
    (Result.is_error big_res)
    (Result.is_error loop_res)
    (Result.is_error hardcoded_res)
    (Result.is_error hardcoded_eff_res)
    (Result.is_error bad_modal_res)
    scry_ok
    scry_tier
    warning_count
    wheel_stays_full;
  [%expect
    {|
    valid=true neg_err=true big_err=true loop_err=true hc_stat_err=true hc_eff_err=true modal_err=true scry_ok=true tier=Full warnings=0 wheel_full=true
    |}]
;;

(* ========================================================================= *)
(* Core.Quickcheck Property-Based Tests for Cr_card_dsl, Validator & Engine *)
(* ========================================================================= *)

let gen_color = Quickcheck.Generator.of_list Card.Color.all
let gen_card_type = Quickcheck.Generator.of_list Card.Card_type.all
let gen_basic_land_type = Quickcheck.Generator.of_list Basic_land_type.all

let gen_valid_search_zone =
  Quickcheck.Generator.of_list [ Zone.Battlefield; Hand; Library; Graveyard; Exile ]
;;

let gen_invalid_search_zone =
  Quickcheck.Generator.of_list [ Zone.Stack; Command; Outside_game ]
;;

let gen_any_zone =
  Quickcheck.Generator.of_list
    [ Zone.Library; Hand; Battlefield; Graveyard; Stack; Exile; Command; Outside_game ]
;;

let gen_keyword =
  let open Quickcheck.Generator.Let_syntax in
  let%bind tag = Int.gen_incl 0 11 in
  match tag with
  | 0 -> return Cr_keyword.Flying
  | 1 -> return Cr_keyword.First_strike
  | 2 -> return Cr_keyword.Deathtouch
  | 3 -> return Cr_keyword.Trample
  | 4 -> return Cr_keyword.Lifelink
  | 5 -> return Cr_keyword.Vigilance
  | 6 -> return Cr_keyword.Haste
  | 7 -> return Cr_keyword.Reach
  | 8 -> return Cr_keyword.Flash
  | 9 -> return Cr_keyword.Indestructible
  | 10 -> return Cr_keyword.Menace
  | _ ->
    let%map w = Int.gen_incl 0 3 in
    Cr_keyword.Ward w
;;

let gen_subtype =
  Quickcheck.Generator.of_list
    [ Subtype.Basic Plains
    ; Basic Island
    ; Basic Swamp
    ; Basic Mountain
    ; Basic Forest
    ; Equipment
    ; Aura
    ; Treasure
    ; Creature_type "Elf"
    ; Creature_type "Goblin"
    ; Creature_type "Wizard"
    ]
;;

let gen_counter_kind =
  Quickcheck.Generator.of_list
    [ Counter_kind.Plus_one; Minus_one; Charge; Quest; Blood; Stun; Loyalty ]
;;

let gen_permanent_filter : Target_spec.permanent Quickcheck.Generator.t =
  Quickcheck.Generator.of_list
    [ `Creature Object_filter.Any
    ; `Creature (Object_filter.Controlled_by You)
    ; `Creature (Object_filter.Controlled_by Opponent)
    ; `Permanent (Object_filter.Has_type Artifact)
    ; `Permanent (Object_filter.Has_type Enchantment)
    ; `Permanent Object_filter.Any
    ; `Permanent (Object_filter.Not (Has_type Land))
    ]
;;

let gen_mana_cost =
  let open Quickcheck.Generator.Let_syntax in
  let%bind generic = Int.gen_incl 0 4 in
  let%bind n_colored = Int.gen_incl 0 2 in
  let%bind colored = List.gen_with_length n_colored gen_color in
  let%bind colorless = Int.gen_incl 0 1 in
  return (Cr_mana_cost.make ~generic ~colorless colored)
;;

let gen_prompted_effect : Dsl.Core_effect.t Quickcheck.Generator.t =
  let open Quickcheck.Generator.Let_syntax in
  let%bind tag = Int.gen_incl 0 2 in
  match tag with
  | 0 ->
    let%map n = Int.gen_incl 1 3 in
    Dsl.Core_effect.Look_at (Scry n)
  | 1 ->
    let%map n = Int.gen_incl 1 3 in
    Dsl.Core_effect.Look_at (Surveil n)
  | _ ->
    let%bind target =
      Quickcheck.Generator.of_list
        [ `Gy_permanent (Object_filter.Has_type Creature)
        ; `Own_gy_permanent (Object_filter.Has_type Creature)
        ; `Own_gy_permanent (Object_filter.Has_type Artifact)
        ; `Own_gy_permanent (Object_filter.Has_type Enchantment)
        ]
    in
    let%bind tapped = Bool.quickcheck_generator in
    let%map lose_mv_life = Bool.quickcheck_generator in
    let move = Dsl.Core_effect.Move_object (Reanimate { target; tapped }) in
    if lose_mv_life
    then Dsl.Core_effect.Sequence [ move; Lose_life (Controller, Previous_mana_value) ]
    else move
;;

let gen_discard_effect : Dsl.Effect.t Quickcheck.Generator.t =
  let open Quickcheck.Generator.Let_syntax in
  let%bind tag = Int.gen_incl 0 3 in
  match tag with
  | 0 ->
    let%bind draw = Int.gen_incl 1 2 in
    let%map discard = Int.gen_incl 1 2 in
    Dsl.Effect.Core
      (Sequence
         [ Draw (Controller, Const draw)
         ; Discard { who = Controller; count = Const discard; filter = Any }
         ])
  | 1 ->
    let%map n = Int.gen_incl 1 2 in
    Dsl.Effect.Core (Discard { who = Controller; count = Const n; filter = Any })
  | 2 ->
    let%map n = Int.gen_incl 1 2 in
    Dsl.Effect.Core (Discard { who = Each Opponent; count = Const n; filter = Any })
  | _ ->
    let%map n = Int.gen_incl 1 2 in
    Dsl.Effect.Core
      (Discard { who = Target (`Player Player_rel.Opponent); count = Const n; filter = Any })
;;

let gen_rich_effect : Dsl.Effect.t Quickcheck.Generator.t =
  let open Quickcheck.Generator.Let_syntax in
  let%bind tag = Int.gen_incl 0 12 in
  match tag with
  | 12 -> gen_discard_effect
  | 0 -> Quickcheck.Generator.map gen_prompted_effect ~f:(fun e -> Dsl.Effect.Core e)
  | 1 ->
    let%map n = Int.gen_incl 1 3 in
    Dsl.Effect.Core (Extra (`Land_plays n))
  | 2 ->
    let%bind n_types = Int.gen_incl 0 2 in
    let%bind card_types = List.gen_with_length n_types gen_card_type in
    let%bind basic_only = Bool.quickcheck_generator in
    let%bind land_subtypes =
      Option.quickcheck_generator (List.gen_with_length 1 gen_basic_land_type)
    in
    let%bind to_zone = gen_valid_search_zone in
    let%bind to_top = Bool.quickcheck_generator in
    let%bind tapped = Bool.quickcheck_generator in
    let%map count = Int.gen_incl 1 2 in
    Dsl.Effect.Core
      (Search_library
         { who = Controller
         ; filter =
             And
               [ (if List.is_empty card_types
                  then Any
                  else Or (List.map card_types ~f:(fun t -> Object_filter.Has_type t)))
               ; (if basic_only then Basic else Any)
               ; (match land_subtypes with
                  | None -> Any
                  | Some types ->
                    Or (List.map types ~f:(fun t -> Object_filter.Has_basic_land_type t)))
               ]
         ; to_zone
         ; to_top
         ; tapped
         ; count
         ; reveal = true
         ; optional = false
         ; shuffle = true
         ; by_controller = false
         })
  | 3 ->
    let%bind n_types = Int.gen_incl 1 3 in
    let%bind types = List.gen_with_length n_types gen_card_type in
    let%bind exile = Bool.quickcheck_generator in
    let%bind opp_only = Bool.quickcheck_generator in
    let%bind exclude_self = Bool.quickcheck_generator in
    let%map max_mv = Option.quickcheck_generator (Int.gen_incl 1 6) in
    Dsl.Effect.Core
      (Move_matching
         { from_zone = `Battlefield
         ; filter =
             And
               [ (if List.is_empty types
                  then Any
                  else Or (List.map types ~f:(fun t -> Object_filter.Has_type t)))
               ; (if opp_only then Controlled_by Opponent else Any)
               ; (if exclude_self then Not Self else Any)
               ; (match max_mv with
                  | None -> Any
                  | Some n -> Mana_value (Le, Const n))
               ]
         ; destination = (if exile then Exile else Destroy { cant_regenerate = false })
         })
  | 4 ->
    let%map target = gen_permanent_filter in
    Dsl.Effect.Core (Move_object (Flicker target))
  | 5 ->
    let%bind each_player = Bool.quickcheck_generator in
    let%map draw = Int.gen_incl 1 7 in
    Dsl.Effect.Core
      (Sequence
         [ Discard
             { who = (if each_player then Each Any else Controller)
             ; count = Recipient_hand_size
             ; filter = Any
             }
         ; Draw ((if each_player then Each Any else Controller), Const draw)
         ])
  | 6 ->
    let%map n = Int.gen_incl 1 3 in
    Dsl.Effect.Core (Draw (Controller, Const n))
  | 7 ->
    let%map n = Int.gen_incl 1 4 in
    Dsl.Effect.Core (Gain_life (Controller, Const n))
  | 8 ->
    let%bind target =
      Quickcheck.Generator.of_list
        [ `Damageable (Player_rel.Any, Object_filter.Any)
        ; `Player Player_rel.Any
        ; `Player Player_rel.Opponent
        ; `Creature Object_filter.Any
        ]
    in
    let%map n = Int.gen_incl 1 4 in
    Dsl.Effect.Core (Deal_damage (Target target, Const n))
  | 9 ->
    let%bind ck = gen_counter_kind in
    let%map n = Int.gen_incl 1 3 in
    Dsl.Effect.Core (Counters (On_permanents (Matching Self, ck), Const n))
  | 10 ->
    let%bind e1 = gen_prompted_effect in
    let%map n = Int.gen_incl 1 2 in
    Dsl.Effect.Core (Sequence [ e1; Dsl.Core_effect.Gain_life (Controller, Const n) ])
  | _ ->
    let%bind to_zone = gen_any_zone in
    let%map count = Int.gen_incl 0 2 in
    Dsl.Effect.Core
      (Search_library
         { who = Controller
         ; filter = And [ Has_type Land; Basic; Has_basic_land_type Forest ]
         ; to_zone
         ; to_top = true
         ; tapped = false
         ; count
         ; reveal = true
         ; optional = false
         ; shuffle = true
         ; by_controller = false
         })
;;

let gen_rich_card_def : Dsl.Card_def.t Quickcheck.Generator.t =
  let open Quickcheck.Generator.Let_syntax in
  let%bind idx = Int.gen_incl 1 999 in
  let name = sprintf "QC Custom Card %d" idx in
  let%bind cov_tag = Int.gen_incl 0 2 in
  let coverage =
    match cov_tag with
    | 0 -> Dsl.Coverage_tier.Full
    | 1 -> Partial "qc partial"
    | _ -> Fallback
  in
  let%bind n_kw = Int.gen_incl 0 2 in
  let%bind extra_keywords = List.gen_with_length n_kw gen_keyword in
  let%bind n_sub = Int.gen_incl 0 2 in
  let%bind subtypes = List.gen_with_length n_sub gen_subtype in
  let%bind use_colored_mana = Bool.quickcheck_generator in
  let%bind mana_colors = List.gen_with_length 2 gen_color in
  let%bind mana_amt = Int.gen_incl 1 3 in
  let%bind mana_any = Bool.quickcheck_generator in
  let%bind mana_life = Int.gen_incl 0 2 in
  let%bind mana_sac = Bool.quickcheck_generator in
  let mana_abilities =
    if use_colored_mana
    then
      [ Dsl.Mana_ability_spec.Colored_amount
          { colors = mana_colors
          ; amount = mana_amt
          ; any_color = mana_any
          ; life_cost = mana_life
          ; sacrifice_self = mana_sac
          }
      ]
    else []
  in
  let%bind body = gen_rich_effect in
  let%bind trig_event =
    Quickcheck.Generator.of_list
      [ Dsl.Trigger_event.enters ~controller:You (Has_type Land)
      ; Dsl.Trigger_event.cast ~caster:Opponent Any
      ; Dsl.Trigger_event.Dies (And [ Has_type Creature; Controlled_by You ])
      ; Dsl.Trigger_event.enters Self
      ]
  in
  let%bind trig_eff = gen_rich_effect in
  let%bind include_trigger = Bool.quickcheck_generator in
  let triggers =
    if include_trigger
    then
      [ { Dsl.Trigger_def.event = trig_event
        ; label = "QC trigger"
        ; body = trig_eff
        ; once_per_turn = false
        ; requires_untapped = false
        ; condition = Always
        ; optional_payment = None
        }
      ]
    else []
  in
  let%bind include_act = Bool.quickcheck_generator in
  let%bind sac_creatures = Int.gen_incl 0 2 in
  let%bind act_mana = gen_mana_cost in
  let%bind act_eff = gen_rich_effect in
  let activated =
    if include_act
    then
      [ { Dsl.Activated_ability_def.label = "QC activate"
        ; cost =
            { Dsl.Activation_cost.empty with
              mana = act_mana
            ; tap_self = true
            ; sacrifice_creatures = sac_creatures
            }
        ; timing = Instant_speed
        ; once_per_turn = false
        ; resolution_text = None
        ; from_zone = Battlefield
        ; body = act_eff
        }
      ]
    else []
  in
  let%bind static_tag = Int.gen_incl 0 4 in
  let%bind lord_p = Int.gen_incl (-2) 3 in
  let%bind lord_t = Int.gen_incl (-2) 3 in
  let%bind lord_kw = gen_keyword in
  let%bind lord_sub = Option.quickcheck_generator gen_subtype in
  let%bind lord_other = Bool.quickcheck_generator in
  let%bind lord_opp = Bool.quickcheck_generator in
  let%bind red_amt = Int.gen_incl 1 3 in
  let%bind add_lands = Int.gen_incl 1 2 in
  let statics =
    match static_tag with
    | 0 ->
      [ Dsl.Static_def.Continuous_grant
          { cond = Always
          ; filter =
              And
                ([ Object_filter.Has_type Creature
                 ; Controlled_by (if lord_opp then Opponent else You)
                 ]
                 @ (if lord_other then [ Object_filter.Not Self ] else [])
                 @ Option.to_list
                     (Option.map lord_sub ~f:(fun ty -> Object_filter.Has_subtype ty)))
          ; mods = Modify_pt (Const lord_p, Const lord_t) :: [ Add_keyword lord_kw ]
          }
      ]
    | 1 ->
      [ Dsl.Static_def.Continuous_grant
          { cond = Always
          ; filter = Attached_to_source
          ; mods = [ Modify_pt (Const lord_p, Const lord_t) ]
          }
      ]
    | 2 ->
      [ Dsl.Static_def.Cost_modifier
          { filter = And [ Or [ Has_type Instant; Has_type Sorcery ]; Has_color U ]
          ; delta = Scale (-1, Const red_amt)
          ; applies_to = You
          }
      ]
    | 3 -> [ Dsl.Static_def.Additional_land_drops add_lands ]
    | _ -> []
  in
  return
    { (Dsl.Card_def.default ~name ~coverage) with
      extra_keywords
    ; subtypes
    ; mana_abilities
    ; spell = Resolve body
    ; triggers
    ; activated
    ; statics
    }
;;

let%expect_test "Quickcheck: Card_def Sexp & Yojson round-trip identity across all new \
                 DSL primitives"
  =
  let trials_run = ref 0 in
  Quickcheck.test
    ~seed:(`Deterministic "quadrille-card-def-roundtrip")
    ~trials:100
    gen_rich_card_def
    ~f:(fun def ->
      incr trials_run;
      let sexp_rt = Dsl.Card_def.t_of_sexp (Dsl.Card_def.sexp_of_t def) in
      let json_rt = Dsl.Card_def.t_of_yojson (Dsl.Card_def.yojson_of_t def) in
      assert (Dsl.Card_def.equal def sexp_rt);
      assert (Dsl.Card_def.equal def json_rt));
  printf "card_def_roundtrip_trials=%d ok=true\n" !trials_run;
  [%expect {|
    card_def_roundtrip_trials=100 ok=true
    |}]
;;

let%expect_test "Quickcheck: normalize_name & normalize_extra_defs idempotence + \
                 built-in precedence law"
  =
  let builtins = Dsl.registered_card_names () in
  let gen_mutated_name base =
    let open Quickcheck.Generator.Let_syntax in
    let%bind mode = Int.gen_incl 0 4 in
    let%bind pad_l = Bool.quickcheck_generator in
    let%bind pad_r = Bool.quickcheck_generator in
    let%bind add_back = Bool.quickcheck_generator in
    let core =
      match mode with
      | 0 -> String.uppercase base
      | 1 -> String.lowercase base
      | 2 -> String.substr_replace_all base ~pattern:"'" ~with_:"\xe2\x80\x99"
      | 3 ->
        String.uppercase
          (String.substr_replace_all base ~pattern:"'" ~with_:"\xe2\x80\x99")
      | _ -> base
    in
    let with_back = if add_back then core ^ " // Fake Back Face" else core in
    let s = (if pad_l then "  " else "") ^ with_back ^ if pad_r then "  " else "" in
    return s
  in
  let gen_case =
    let open Quickcheck.Generator.Let_syntax in
    let%bind b1 = Quickcheck.Generator.of_list builtins in
    let%bind b2 = Quickcheck.Generator.of_list builtins in
    let%bind m1 = gen_mutated_name b1 in
    let%bind m2 = gen_mutated_name b2 in
    let%bind custom_idx = Int.gen_incl 1 500 in
    let custom_raw = sprintf "  Custom\xe2\x80\x99s Relic %d // Back  " custom_idx in
    return (b1, m1, b2, m2, custom_raw)
  in
  let trials_run = ref 0 in
  Quickcheck.test
    ~seed:(`Deterministic "quadrille-normalize-precedence")
    ~trials:100
    gen_case
    ~f:(fun (b1, m1, b2, m2, custom_raw) ->
      incr trials_run;
      (* normalize_name idempotence *)
      List.iter [ b1; m1; b2; m2; custom_raw ] ~f:(fun s ->
        let n1 = Dsl.normalize_name s in
        let n2 = Dsl.normalize_name n1 in
        assert (String.equal n1 n2));
      let decoy name =
        { (Dsl.Card_def.default ~name ~coverage:(Partial "decoy_override_must_not_win")) with
          spell = Resolve (Core (Gain_life (Controller, Const 19)))
        }
      in
      let custom_def =
        { (Dsl.Card_def.default ~name:custom_raw ~coverage:Full) with
          spell = Resolve (Core (Draw (Controller, Const 1)))
        }
      in
      let raw_extra =
        List.fold
          [ m1, decoy m1; m2, decoy m2; custom_raw, custom_def ]
          ~init:String.Map.empty
          ~f:(fun acc (k, v) -> Map.set acc ~key:k ~data:v)
      in
      (* normalize_extra_defs idempotence *)
      let norm1 = Dsl.normalize_extra_defs raw_extra in
      let norm2 = Dsl.normalize_extra_defs norm1 in
      assert (Map.equal Dsl.Card_def.equal norm1 norm2);
      (* Built-in precedence law: extra_defs NEVER overrides a built-in card *)
      List.iter
        [ b1, m1; b2, m2 ]
        ~f:(fun (orig, mutated) ->
          let oracle_orig = mk_oracle ~name:orig ~types:[ Artifact ] () in
          let oracle_mut = mk_oracle ~name:mutated ~types:[ Artifact ] () in
          let expected = Dsl.lookup oracle_orig in
          let got_orig = Dsl.lookup ~extra_defs:raw_extra oracle_orig in
          let got_norm = Dsl.lookup ~extra_defs:norm1 oracle_orig in
          let got_mut = Dsl.lookup ~extra_defs:norm1 oracle_mut in
          assert (Dsl.Card_def.equal expected got_orig);
          assert (Dsl.Card_def.equal expected got_norm);
          assert (Dsl.Card_def.equal expected got_mut);
          assert (not (Dsl.Card_def.equal got_norm (decoy mutated))));
      (* Custom card IS still found in extra_defs *)
      let custom_front = Dsl.front_face_name custom_raw in
      assert (Option.is_some (Dsl.lookup_by_name ~extra_defs:norm1 custom_front)));
  printf "normalize_and_precedence_trials=%d ok=true\n" !trials_run;
  [%expect {|
    normalize_and_precedence_trials=100 ok=true
    |}]
;;

let%expect_test "Quickcheck: explicit choices preserve coverage and fixed payment order requires Partial" =
  let gen_prompted_card =
    let open Quickcheck.Generator.Let_syntax in
    let%bind idx = Int.gen_incl 1 500 in
    let name = sprintf "Honesty Test Card %d" idx in
    let%bind eff = gen_prompted_effect in
    let%bind placement = Int.gen_incl 0 3 in
    let%bind start_full = Bool.quickcheck_generator in
    let coverage =
      if start_full
      then Dsl.Coverage_tier.Full
      else Dsl.Coverage_tier.Partial "declared partial"
    in
    match placement with
    | 0 ->
      let oracle =
        mk_oracle
          ~name
          ~mana_cost:(Card.Mana_cost.make ~generic:1 [ U ])
          ~types:[ Sorcery ]
          ()
      in
      let def = { (Dsl.Card_def.default ~name ~coverage) with spell = Resolve (Core eff) } in
      return (oracle, def, start_full)
    | 1 ->
      let oracle =
        mk_oracle
          ~name
          ~mana_cost:(Card.Mana_cost.make ~generic:1 [ B ])
          ~types:[ Instant ]
          ()
      in
      let def =
        { (Dsl.Card_def.default ~name ~coverage) with
          spell = Resolve (Core (Sequence [ Gain_life (Controller, Const 1); eff ]))
        }
      in
      return (oracle, def, start_full)
    | 2 ->
      let oracle =
        mk_oracle
          ~name
          ~mana_cost:(Card.Mana_cost.make ~generic:1 [ G ])
          ~types:[ Creature ]
          ~power:2
          ~toughness:2
          ()
      in
      let def =
        { (Dsl.Card_def.default ~name ~coverage) with
          triggers =
            [ { event = Dsl.Trigger_event.enters Self
              ; label = "Prompted ETB"
              ; body = Core eff
              ; once_per_turn = false
              ; requires_untapped = false
              ; condition = Always
              ; optional_payment = None
              }
            ]
        }
      in
      return (oracle, def, start_full)
    | _ ->
      let oracle =
        mk_oracle
          ~name
          ~mana_cost:(Card.Mana_cost.make ~generic:1 [])
          ~types:[ Artifact ]
          ()
      in
      let def =
        { (Dsl.Card_def.default ~name ~coverage) with
          activated =
            [ { label = "Prompted activation"
              ; cost = { Dsl.Activation_cost.empty with tap_self = true }
              ; timing = Instant_speed
              ; once_per_turn = false
              ; resolution_text = None
              ; from_zone = Battlefield
              ; body = Core eff
              }
            ]
        }
      in
      return (oracle, def, start_full)
  in
  let trials_run = ref 0 in
  let passed = ref 0 in
  Quickcheck.test
    ~seed:(`Deterministic "quadrille-mechanical-honesty-law")
    ~trials:100
    gen_prompted_card
    ~f:(fun (oracle, def, start_full) ->
      incr trials_run;
      (match Cr_engine.validate_card_def ~oracle def with
       | Error errs -> failwith (String.concat ~sep:", " errs)
       | Ok (validated, warnings) ->
         assert (Dsl.Coverage_tier.equal validated.coverage def.coverage);
         assert (List.is_empty warnings));
      (* The same choice inside an activation with two different groups of
         card payments still has a fixed payment order. *)
      let body = match def.triggers, def.activated with
        | tr :: _, _ -> tr.body
        | _, ab :: _ -> ab.body
        | _ -> Dsl.Spell.body def.spell
      in
      let constrained =
        { (Dsl.Card_def.default ~name:oracle.name ~coverage:def.coverage) with
          activated =
            [ { label = "Discard and sacrifice"
              ; cost = { Dsl.Activation_cost.empty with discard_card = true; sacrifice_self = true }
              ; timing = Instant_speed
              ; once_per_turn = false
              ; resolution_text = None
              ; from_zone = Battlefield
              ; body
              }
            ]
        }
      in
      let artifact = mk_oracle ~name:oracle.name ~types:[ Artifact ] () in
      match Cr_engine.validate_card_def ~oracle:artifact constrained with
      | Error errs -> failwith (String.concat ~sep:", " errs)
      | Ok (validated, warnings) ->
        incr passed;
        assert (Dsl.Coverage_tier.is_partial validated.coverage);
        if start_full then assert (not (List.is_empty warnings)));
  printf "prompted_trials=%d fixed_order_partial=%d\n" !trials_run !passed;
  [%expect {| prompted_trials=100 fixed_order_partial=100 |}]
;;

let%expect_test "Quickcheck: Safety Law (negative numbers, invalid Search_library zones, and \
                 repeatable zero-cost abilities ALWAYS rejected)"
  =
  let gen_unsafe_card =
    let open Quickcheck.Generator.Let_syntax in
    let%bind idx = Int.gen_incl 1 500 in
    let name = sprintf "Unsafe Card %d" idx in
    let%bind kind = Int.gen_incl 0 3 in
    match kind with
    | 0 ->
      (* Negative numeric effect / mana / counter / static amount *)
      let%bind neg = Int.gen_incl (-10) (-1) in
      let%bind sub = Int.gen_incl 0 8 in
      let types = if sub <= 4 then [ Card.Card_type.Sorcery ] else [ Artifact ] in
      let oracle = mk_oracle ~name ~mana_cost:(Card.Mana_cost.make ~generic:1 []) ~types () in
      let base = Dsl.Card_def.default ~name ~coverage:Full in
      let def =
        match sub with
        | 0 -> { base with spell = Resolve (Core (Draw (Controller, Const neg))) }
        | 1 -> { base with spell = Resolve (Core (Gain_life (Controller, Const neg))) }
        | 2 ->
          { base with
            spell =
              Resolve
                (Core
                   (Deal_damage
                      (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const neg)))
          }
        | 3 ->
          { base with
            spell =
              Resolve
                (Core
                   (Add_mana
                      { mana = Fixed (Color R); amount = Const neg; retention = Until_step_end }))
          }
        | 4 ->
          { base with
            spell =
              Resolve
                (Core
                   (Counters (On_permanents (Matching Self, Plus_one), Const neg)))
          }
        | 5 ->
          { base with
            mana_abilities =
              [ Colored_amount
                  { colors = [ G ]
                  ; amount = neg
                  ; any_color = false
                  ; life_cost = 0
                  ; sacrifice_self = false
                  }
              ]
          }
        | 6 ->
          { base with
            mana_abilities =
              [ Colored_amount
                  { colors = [ B ]
                  ; amount = 1
                  ; any_color = false
                  ; life_cost = neg
                  ; sacrifice_self = false
                  }
              ]
          }
        | 7 -> { base with statics = [ Entry (Counters (Plus_one, Const neg)) ] }
        | _ -> { base with statics = [ Additional_land_drops neg ] }
      in
      return (`Neg, oracle, def)
    | 1 ->
      (* Invalid Search_library destination zone: Stack, Command, or Outside_game *)
      let%bind bad_zone = gen_invalid_search_zone in
      let%bind count = Int.gen_incl 1 2 in
      let%bind nested = Bool.quickcheck_generator in
      let oracle =
        mk_oracle ~name ~mana_cost:(Card.Mana_cost.make ~generic:1 [ G ]) ~types:[ Sorcery ] ()
      in
      let search =
        Dsl.Core_effect.Search_library
          { who = Controller
          ; filter = And [ Has_type Land; Basic ]
          ; to_zone = bad_zone
          ; to_top = false
          ; tapped = false
          ; count
          ; reveal = true
          ; optional = false
          ; shuffle = true
          ; by_controller = false
          }
      in
      let body =
        if nested
        then Dsl.Effect.Core (Sequence [ Gain_life (Controller, Const 1); search ])
        else Dsl.Effect.Core search
      in
      let def =
        { (Dsl.Card_def.default ~name ~coverage:(Partial "search")) with spell = Resolve body }
      in
      return (`Bad_zone, oracle, def)
    | 2 ->
      (* Repeatable zero-cost activated ability *)
      let%bind eff_tag = Int.gen_incl 0 2 in
      let eff =
        match eff_tag with
        | 0 -> Dsl.Effect.Core (Draw (Controller, Const 1))
        | 1 -> Dsl.Effect.Core (Gain_life (Controller, Const 1))
        | _ ->
          Dsl.Effect.Core
            (Counters (On_permanents (Matching Self, Plus_one), Const 1))
      in
      let oracle =
        mk_oracle ~name ~mana_cost:(Card.Mana_cost.make ~generic:1 []) ~types:[ Artifact ] ()
      in
      let def =
        { (Dsl.Card_def.default ~name ~coverage:Full) with
          activated =
            [ { label = "Infinite zero-cost"
              ; cost = Dsl.Activation_cost.empty
              ; timing = Instant_speed
              ; once_per_turn = false
              ; resolution_text = None
              ; from_zone = Battlefield
              ; body = eff
              }
            ]
        }
      in
      return (`Zero_cost, oracle, def)
    | _ ->
      (* Permanent card with spell-only fields or non-Aura enchant filter *)
      let%bind perm_type =
        Quickcheck.Generator.of_list [ Card.Card_type.Creature; Artifact; Enchantment; Land ]
      in
      let%bind violation = Int.gen_incl 0 4 in
      let oracle =
        mk_oracle ~name ~mana_cost:(Card.Mana_cost.make ~generic:1 []) ~types:[ perm_type ] ()
      in
      let base = Dsl.Card_def.default ~name ~coverage:Full in
      let def =
        match violation with
        | 0 -> { base with spell = Resolve (Core (Draw (Controller, Const 1))) }
        | 1 ->
          { base with
            spell =
              Resolve (Core (Require_target (`Damageable (Player_rel.Any, Object_filter.Any))))
          }
        | 2 -> { base with alt_costs = [ Flashback (Cr_mana_cost.make [ R ]) ] }
        | 3 ->
          { base with
            alt_costs =
              [ Overload
                  { cost = Cr_mana_cost.make ~generic:2 [ U ]
                  ; body =
                      Dsl.Untargeted_effect.create (Core (Draw (Controller, Const 1)))
                      |> Result.ok_or_failwith
                  }
              ]
          }
        | _ -> { base with spell = Permanent_aura { enchant = `Creature Object_filter.Any } }
      in
      return (`Perm_spell, oracle, def)
  in
  let trials_run = ref 0 in
  let neg_count = ref 0 in
  let bad_zone_count = ref 0 in
  let zero_cost_count = ref 0 in
  let perm_spell_count = ref 0 in
  Quickcheck.test
    ~seed:(`Deterministic "quadrille-safety-law")
    ~trials:100
    gen_unsafe_card
    ~f:(fun (cat, oracle, def) ->
      incr trials_run;
      (match cat with
       | `Neg -> incr neg_count
       | `Bad_zone -> incr bad_zone_count
       | `Zero_cost -> incr zero_cost_count
       | `Perm_spell -> incr perm_spell_count);
      match Cr_engine.validate_card_def ~oracle def with
      | Error _ -> ()
      | Ok _ ->
        failwithf
          "Safety Law violated: unsafe card %S was accepted by validate_card_def"
          oracle.name
          ());
  printf
    "safety_trials=%d rejected_all=true (neg=%d bad_zone=%d zero_cost=%d perm_spell=%d)\n"
    !trials_run
    !neg_count
    !bad_zone_count
    !zero_cost_count
    !perm_spell_count;
  [%expect
    {| safety_trials=100 rejected_all=true (neg=24 bad_zone=18 zero_cost=28 perm_spell=30) |}]
;;

let%expect_test "Quickcheck: randomized Cr_engine multi-turn traces with runtime-compiled \
                 extra_defs (invariants + hidden-info + double-replay determinism)"
  =
  let custom_specs =
    [ ( mk_oracle
          ~name:"QC Landfall Scout"
          ~mana_cost:(Card.Mana_cost.make ~generic:1 [ G ])
          ~types:[ Creature ]
          ~power:2
          ~toughness:2
          ()
      , { (Dsl.Card_def.default ~name:"QC Landfall Scout" ~coverage:Full) with
          subtypes = [ Creature_type "Elf" ]
        ; triggers =
            [ { event = Dsl.Trigger_event.enters ~controller:You (Has_type Land)
              ; label = "Landfall +1/+1 & gain 1"
              ; body =
                  Core
                    (Sequence
                       [ Gain_life (Controller, Const 1)
                       ; Counters (On_permanents (Matching Self, Plus_one), Const 1)
                       ])
              ; once_per_turn = false
              ; requires_untapped = false
              ; condition = Always
              ; optional_payment = None
              }
            ]
        } )
    ; ( mk_oracle
          ~name:"QC Extra Lands"
          ~mana_cost:(Card.Mana_cost.make [ G ])
          ~types:[ Enchantment ]
          ()
      , { (Dsl.Card_def.default ~name:"QC Extra Lands" ~coverage:Full) with
          statics = [ Additional_land_drops 1 ]
        } )
    ; ( mk_oracle
          ~name:"QC Mana Dork"
          ~mana_cost:(Card.Mana_cost.make [ G ])
          ~types:[ Creature ]
          ~power:1
          ~toughness:1
          ()
      , { (Dsl.Card_def.default ~name:"QC Mana Dork" ~coverage:Full) with
          subtypes = [ Creature_type "Elf" ]
        ; mana_abilities =
            [ Colored_amount
                { colors = [ G; U ]
                ; amount = 1
                ; any_color = false
                ; life_cost = 0
                ; sacrifice_self = false
                }
            ]
        } )
    ; ( mk_oracle
          ~name:"QC Elf Lord"
          ~mana_cost:(Card.Mana_cost.make ~generic:1 [ G ])
          ~types:[ Creature ]
          ~power:2
          ~toughness:2
          ()
      , { (Dsl.Card_def.default ~name:"QC Elf Lord" ~coverage:Full) with
          subtypes = [ Creature_type "Elf" ]
        ; statics =
            [ Continuous_grant
                { cond = Always
                ; filter =
                    And
                      [ Has_type Creature
                      ; Controlled_by You
                      ; Not Self
                      ; Has_subtype (Creature_type "Elf")
                      ]
                ; mods = Modify_pt (Const 1, Const 1) :: [ Add_keyword Vigilance ]
                }
            ]
        } )
    ; ( mk_oracle
          ~name:"QC Ramp Search"
          ~mana_cost:(Card.Mana_cost.make ~generic:1 [ G ])
          ~types:[ Sorcery ]
          ()
      , { (Dsl.Card_def.default ~name:"QC Ramp Search" ~coverage:Full) with
          spell =
            Resolve
              (Core
                 (Search_library
                    { who = Controller
                    ; filter = And [ Has_type Land; Basic ]
                    ; to_zone = Battlefield
                    ; to_top = false
                    ; tapped = true
                    ; count = 1
                    ; reveal = true
                    ; optional = false
                    ; shuffle = true
                    ; by_controller = false
                    }))
        } )
    ; ( mk_oracle
          ~name:"QC Reanimate"
          ~mana_cost:(Card.Mana_cost.make ~generic:1 [ B ])
          ~types:[ Sorcery ]
          ()
      , { (Dsl.Card_def.default ~name:"QC Reanimate" ~coverage:(Partial "auto-picks gy")) with
          spell =
            Resolve
              (Core
                 (Sequence
                    [ Move_object
                        (Reanimate
                           { target = `Gy_permanent (Object_filter.Has_type Creature)
                           ; tapped = false
                           })
                    ; Lose_life (Controller, Previous_mana_value)
                    ]))
        } )
    ; ( mk_oracle
          ~name:"QC Relic Wipe"
          ~mana_cost:(Card.Mana_cost.make ~generic:2 [ W ])
          ~types:[ Sorcery ]
          ()
      , { (Dsl.Card_def.default ~name:"QC Relic Wipe" ~coverage:Full) with
          spell =
            Resolve
              (Core
                 (Move_matching
                    { from_zone = `Battlefield
                    ; filter =
                        And
                          [ Or [ Has_type Artifact; Has_type Enchantment ]
                          ; Controlled_by Opponent
                          ; Not Self
                          ; Mana_value (Le, Const 4)
                          ]
                    ; destination = Destroy { cant_regenerate = false }
                    }))
        } )
    ; ( mk_oracle ~name:"QC Flicker" ~mana_cost:(Card.Mana_cost.make [ W ]) ~types:[ Instant ] ()
      , { (Dsl.Card_def.default ~name:"QC Flicker" ~coverage:Full) with
          spell =
            Resolve (Core (Move_object (Flicker (`Creature (Object_filter.Controlled_by You)))))
        } )
    ]
  in
  let extra_defs =
    List.fold custom_specs ~init:String.Map.empty ~f:(fun acc (oracle, def) ->
      let validated, _ =
        Cr_engine.validate_card_def ~oracle def
        |> Result.map_error ~f:(String.concat ~sep:"; ")
        |> Result.ok_or_failwith
      in
      Map.set acc ~key:oracle.name ~data:validated)
    |> Dsl.normalize_extra_defs
  in
  let cmd =
    mk_oracle
      ~name:"QC Five-Color Commander"
      ~mana_cost:(Card.Mana_cost.make ~generic:1 [ W; U; B; G ])
      ~types:[ Creature ]
      ~is_legendary:true
      ~color_identity:Card.Color.all
      ~power:4
      ~toughness:4
      ()
  in
  let custom_oracles = List.map custom_specs ~f:fst in
  let mainboard =
    [ basic_land "Forest" G
    ; basic_land "Forest" G
    ; basic_land "Forest" G
    ; basic_land "Plains" W
    ; basic_land "Plains" W
    ; basic_land "Swamp" B
    ; basic_land "Swamp" B
    ; basic_land "Island" U
    ; basic_land "Island" U
    ; basic_land "Forest" G
    ; basic_land "Plains" W
    ; basic_land "Swamp" B
    ]
    @ custom_oracles
    @ custom_oracles
  in
  let deck : Deck.t =
    { name = "QC Extra Defs Deck"
    ; commander = cmd
    ; partner = None
    ; attractions = []
    ; wishboard = []
    ; mainboard
    ; primer = "QC"
    }
  in
  let decks = [ Seat.Seat_0, deck; Seat.Seat_1, deck ] in
  let pick_action rng (prompt : Action.Prompt_kind.t) : Action.t =
    match prompt with
    | Priority choices ->
      let non_pass =
        List.filter_mapi choices ~f:(fun i ch ->
          match ch with
          | Action.Legal_choice.Pass -> None
          | Play_land _ | Cast_spell _ | Special_action _ -> Some i)
      in
      if (not (List.is_empty non_pass)) && Splittable_random.int rng ~lo:0 ~hi:9 < 8
      then (
        let pick =
          List.nth_exn non_pass (Splittable_random.int rng ~lo:0 ~hi:(List.length non_pass - 1))
        in
        Action.Choose_legal_index { index = pick; mana_constraint = None })
      else Action.Pass { standing_yield = None }
    | Declare_attackers { eligible_attackers; legal_defenders } ->
      (match legal_defenders with
       | [] -> Action.Declare_attackers []
       | defs ->
         let attacks =
           List.filter_map eligible_attackers ~f:(fun att ->
             if Splittable_random.bool rng
             then (
               let def =
                 List.nth_exn defs (Splittable_random.int rng ~lo:0 ~hi:(List.length defs - 1))
               in
               Some { Action.Attack_assignment.attacker = att; defender = def })
             else None)
         in
         Action.Declare_attackers attacks)
    | Declare_blockers { incoming_attackers; eligible_blockers } ->
      let pairs =
        match incoming_attackers, eligible_blockers with
        | att :: _, blk :: _ when Splittable_random.bool rng ->
          [ { Action.Block_assignment.blocker = blk; attacker = att } ]
        | _ -> []
      in
      Action.Declare_blockers pairs
    | Choose_options { min_choices; options; _ } ->
      let n = Int.min min_choices (List.length options) in
      Action.Choose_option_indices (List.init n ~f:Fn.id)
  in
  let trials_run = ref 0 in
  let total_steps = ref 0 in
  let total_custom_casts = ref 0 in
  let custom_name_set = List.map custom_oracles ~f:(fun o -> o.name) |> String.Set.of_list in
  Quickcheck.test
    ~seed:(`Deterministic "quadrille-cr-engine-extra-defs-traces")
    ~trials:20
    (Int.gen_incl 1 100_000)
    ~f:(fun seed ->
      incr trials_run;
      let rng = Splittable_random.of_int ((seed * 17) + 3) in
      let eng1 =
        Cr_engine.create
          ~game_id:(Ids.Game_id.of_int (8000 + seed))
          ~seed
          ~max_turns:4
          ~enable_talk:false
          ~extra_defs
          ~decks
          ()
        |> Result.ok_or_failwith
      in
      Cr_engine.set_check_invariants eng1 true;
      let recorded = ref [] in
      let finished = ref false in
      let rec loop step =
        if step >= 80 || !finished
        then ()
        else (
          match Cr_engine.advance eng1 with
          | Finished _ ->
            finished := true;
            Cr_engine.invariant eng1;
            Cr_engine.Inspect.check_hidden_info_invariant eng1
          | Needs_talk _ -> ()
          | Needs_decision { seat; prompt; _ } ->
            let action = pick_action rng prompt in
            Cr_engine.apply_action eng1 seat action |> Result.ok_or_failwith;
            recorded := (seat, action) :: !recorded;
            incr total_steps;
            Cr_engine.invariant eng1;
            Cr_engine.Inspect.check_hidden_info_invariant eng1;
            loop (step + 1))
      in
      loop 0;
      let steps = List.rev !recorded in
      (* Count custom card spells cast during trace *)
      List.iter (Cr_engine.events eng1) ~f:(fun ev ->
        match ev.payload with
        | Spell_cast { card_name; _ } when Set.mem custom_name_set card_name ->
          incr total_custom_casts
        | _ -> ());
      (* Double-replay determinism check *)
      let eng2 =
        Cr_engine.create
          ~game_id:(Ids.Game_id.of_int (8000 + seed))
          ~seed
          ~max_turns:4
          ~enable_talk:false
          ~extra_defs
          ~decks
          ()
        |> Result.ok_or_failwith
      in
      Cr_engine.set_check_invariants eng2 true;
      List.iter steps ~f:(fun (seat, action) ->
        match Cr_engine.advance eng2 with
        | Needs_decision { seat = exp_seat; _ } ->
          assert (Seat.equal seat exp_seat);
          Cr_engine.apply_action eng2 seat action |> Result.ok_or_failwith
        | other ->
          failwithf
            "Double-replay diverged: expected Needs_decision, got %s"
            (Sexp.to_string (Engine_intf.Step_result.sexp_of_t other))
            ());
      if !finished
      then (
        match Cr_engine.advance eng2 with
        | Finished _ -> ()
        | other ->
          failwithf
            "Double-replay expected Finished, got %s"
            (Sexp.to_string (Engine_intf.Step_result.sexp_of_t other))
            ());
      Cr_engine.invariant eng2;
      Cr_engine.Inspect.check_hidden_info_invariant eng2;
      let d1 = Replay_journal.compute_event_digest (Cr_engine.events eng1) in
      let d2 = Replay_journal.compute_event_digest (Cr_engine.events eng2) in
      assert (String.equal d1 d2);
      assert (
        [%equal: (int * Event.Payload.t) list]
          (Replay_journal.engine_event_trace (Cr_engine.events eng1))
          (Replay_journal.engine_event_trace (Cr_engine.events eng2))));
  printf
    "trace_trials=%d steps_gt_0=%b custom_casts_gt_0=%b all_deterministic_and_valid=true\n"
    !trials_run
    (!total_steps > 0)
    (!total_custom_casts > 0);
  [%expect
    {|
    trace_trials=20 steps_gt_0=true custom_casts_gt_0=true all_deterministic_and_valid=true
    |}]
;;

let%expect_test "H1: triggered ability targeting (Reclamation Sage, CR 603.3d skip, and 2+ \
                 target prompts)"
  =
  let rec_sage_def =
    { (Dsl.Card_def.default ~name:"Compiled Reclamation Sage" ~coverage:Full) with
      triggers =
        [ { event = Dsl.Trigger_event.enters Self
          ; label = "Reclamation Sage ETB"
          ; body =
              Core
                (Move_object
                   (Permanent
                      ( `Permanent (Object_filter.Or [ Has_type Artifact; Has_type Enchantment ])
                      , Destroy { cant_regenerate = false } )))
          ; condition = Always
          ; requires_untapped = false
          ; once_per_turn = false
          ; optional_payment = None
          }
        ]
    }
  in
  let creature_pinger_def =
    { (Dsl.Card_def.default ~name:"Creature Ping ETB" ~coverage:Full) with
      triggers =
        [ { event = Dsl.Trigger_event.enters Self
          ; label = "Ping creature ETB"
          ; body = Core (Deal_damage (Target (`Creature Object_filter.Any), Const 2))
          ; condition = Always
          ; requires_untapped = false
          ; once_per_turn = false
          ; optional_payment = None
          }
        ]
    }
  in
  let any_pinger_def =
    { (Dsl.Card_def.default ~name:"Any Target Ping ETB" ~coverage:Full) with
      triggers =
        [ { event = Dsl.Trigger_event.enters Self
          ; label = "Ping any target ETB"
          ; body =
              Core
                (Deal_damage (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 3))
          ; condition = Always
          ; requires_untapped = false
          ; once_per_turn = false
          ; optional_payment = None
          }
        ]
    }
  in
  let opp_nonland_exiler_def =
    { (Dsl.Card_def.default ~name:"Opp Nonland Exile ETB" ~coverage:Full) with
      triggers =
        [ { event = Dsl.Trigger_event.enters Self
          ; label = "Exile opp nonland ETB"
          ; body =
              Core
                (Move_object
                   (Permanent
                      ( `Permanent
                          (Object_filter.And [ Controlled_by Opponent; Not (Has_type Land) ])
                      , Exile )))
          ; condition = Always
          ; requires_untapped = false
          ; once_per_turn = false
          ; optional_payment = None
          }
        ]
    }
  in
  let extra_defs =
    String.Map.of_alist_exn
      [ "Compiled Reclamation Sage", rec_sage_def
      ; "Creature Ping ETB", creature_pinger_def
      ; "Any Target Ping ETB", any_pinger_def
      ; "Opp Nonland Exile ETB", opp_nonland_exiler_def
      ]
  in
  let sage_oracle =
    mk_oracle
      ~name:"Compiled Reclamation Sage"
      ~mana_cost:(Card.Mana_cost.make ~generic:2 [ G ])
      ~types:[ Creature ]
      ~power:2
      ~toughness:1
      ()
  in
  let relic_oracle =
    mk_oracle
      ~name:"Opponent Relic"
      ~mana_cost:(Card.Mana_cost.make ~generic:2 [])
      ~types:[ Artifact ]
      ()
  in
  (* 1. Single legal artifact target: Reclamation Sage ETB binds and destroys it *)
  let eng1 = make_engine ~extra_defs () in
  Cr_engine.Inspect.set_phase eng1 ~active:Seat_0 Precombat_main;
  ignore (Cr_engine.Inspect.put_on_battlefield eng1 ~owner:Seat_1 relic_oracle : Cr_object.t);
  ignore (Cr_engine.Inspect.put_in_hand eng1 ~owner:Seat_0 sage_oracle : Cr_object.t);
  Cr_engine.Inspect.add_mana eng1 Seat_0 (Color G) 3;
  choose_and_resolve eng1 Seat_0 ~f:(function
    | Cast_spell { card_name; _ } -> String.equal card_name "Compiled Reclamation Sage"
    | _ -> false);
  let relic_destroyed =
    List.exists (Cr_engine.Inspect.graveyard eng1 Seat_1) ~f:(fun o ->
      String.equal (Cr_object.physical_name o) "Opponent Relic")
  in
  (* 2. Zero legal targets (CR 603.3d): trigger is NOT pushed onto the stack *)
  let eng2 = make_engine ~extra_defs () in
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_0 Precombat_main;
  ignore (Cr_engine.Inspect.put_in_hand eng2 ~owner:Seat_0 sage_oracle : Cr_object.t);
  Cr_engine.Inspect.add_mana eng2 Seat_0 (Color G) 3;
  (match Cr_engine.advance eng2 with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_name; _ } -> String.equal card_name "Compiled Reclamation Sage"
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action
       eng2
       Seat_0
       (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> failwith "expected priority");
  (* Pass priority to resolve Reclamation Sage itself *)
  Cr_engine.Inspect.resolve_all_stack eng2;
  let zero_target_stack_empty = List.is_empty (Cr_engine.Inspect.stack_entries eng2) in
  let zero_target_no_prompt =
    match Cr_engine.Inspect.pending_prompt eng2 with
    | None -> true
    | Some _ -> false
  in
  (* 3. 2+ legal targets prompt player for (`Creature Object_filter.Any), `Damageable
     (Player_rel.Any, Object_filter.Any), and (`Permanent (Object_filter.And
     [ Controlled_by Opponent; Not (Has_type Land) ])) *)
  let check_prompt_for ~card_oracle ~setup ~pick_opt_contains =
    let eng = make_engine ~extra_defs () in
    Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
    setup eng;
    ignore (Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 card_oracle : Cr_object.t);
    Cr_engine.Inspect.add_mana eng Seat_0 (Color R) 3;
    (match Cr_engine.advance eng with
     | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
       let idx =
         find_choice_idx choices ~f:(function
           | Cast_spell { card_name; _ } -> String.equal card_name card_oracle.name
           | _ -> false)
         |> Option.value_exn
       in
       Cr_engine.apply_action
         eng
         Seat_0
         (Choose_legal_index { index = idx; mana_constraint = None })
       |> Result.ok_or_failwith
     | _ -> failwith "expected priority");
    (* Resolve spell via passing so ETB trigger enters stack and opens target prompt *)
    let rec drive steps =
      if steps > 20
      then failwith "too many steps waiting for trigger target prompt"
      else (
        match Cr_engine.advance eng with
        | Needs_decision { seat = Seat_0; prompt = Choose_options { header; options; _ }; _ }
          when String.is_prefix header ~prefix:"Choose target for" ->
          let chosen_idx =
            List.find_mapi options ~f:(fun i opt ->
              if String.is_substring opt ~substring:pick_opt_contains then Some i else None)
            |> Option.value ~default:0
          in
          Cr_engine.apply_action eng Seat_0 (Choose_option_indices [ chosen_idx ])
          |> Result.ok_or_failwith;
          Cr_engine.Inspect.resolve_all_stack eng;
          List.length options, eng
        | Needs_decision { seat; prompt = Priority choices; _ } ->
          let pass_idx =
            find_choice_idx choices ~f:(function
              | Pass -> true
              | _ -> false)
            |> Option.value_exn
          in
          Cr_engine.apply_action
            eng
            seat
            (Choose_legal_index { index = pass_idx; mana_constraint = None })
          |> Result.ok_or_failwith;
          drive (steps + 1)
        | other ->
          failwithf
            "unexpected step %s"
            (Sexp.to_string (Engine_intf.Step_result.sexp_of_t other))
            ())
    in
    drive 0
  in
  let bear =
    mk_oracle
      ~name:"Target Bear"
      ~mana_cost:(Card.Mana_cost.make ~generic:1 [ G ])
      ~types:[ Creature ]
      ~power:2
      ~toughness:2
      ()
  in
  let cr_opts, cr_eng =
    check_prompt_for
      ~card_oracle:
        (mk_oracle
           ~name:"Creature Ping ETB"
           ~mana_cost:(Card.Mana_cost.make [ R ])
           ~types:[ Creature ]
           ~power:2
           ~toughness:2
           ())
      ~setup:(fun eng ->
        ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 bear : Cr_object.t))
      ~pick_opt_contains:"Target Bear"
  in
  let bear_died =
    List.exists (Cr_engine.Inspect.graveyard cr_eng Seat_1) ~f:(fun o ->
      String.equal (Cr_object.physical_name o) "Target Bear")
  in
  let any_opts, any_eng =
    check_prompt_for
      ~card_oracle:
        (mk_oracle
           ~name:"Any Target Ping ETB"
           ~mana_cost:(Card.Mana_cost.make [ R ])
           ~types:[ Creature ]
           ~power:1
           ~toughness:1
           ())
      ~setup:(fun _ -> ())
      ~pick_opt_contains:"Seat_1"
  in
  let opp_took_3 = Cr_engine.Inspect.life any_eng Seat_1 = 37 in
  let opp_nl_opts, opp_nl_eng =
    check_prompt_for
      ~card_oracle:
        (mk_oracle
           ~name:"Opp Nonland Exile ETB"
           ~mana_cost:(Card.Mana_cost.make [ R ])
           ~types:[ Creature ]
           ~power:1
           ~toughness:1
           ())
      ~setup:(fun eng ->
        ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 relic_oracle : Cr_object.t);
        ignore (Cr_engine.Inspect.put_on_battlefield eng ~owner:Seat_1 bear : Cr_object.t))
      ~pick_opt_contains:"Opponent Relic"
  in
  let relic_exiled =
    List.exists (Cr_engine.Inspect.exile opp_nl_eng Seat_1) ~f:(fun o ->
      String.equal (Cr_object.physical_name o) "Opponent Relic")
  in
  printf
    "relic_destroyed=%b zero_stack_empty=%b zero_no_prompt=%b cr_opts=%d bear_died=%b \
     any_opts=%d opp_took_3=%b opp_nl_opts=%d relic_exiled=%b\n"
    relic_destroyed
    zero_target_stack_empty
    zero_target_no_prompt
    cr_opts
    bear_died
    any_opts
    opp_took_3
    opp_nl_opts
    relic_exiled;
  [%expect
    {|
    relic_destroyed=true zero_stack_empty=true zero_no_prompt=true cr_opts=2 bear_died=true any_opts=3 opp_took_3=true opp_nl_opts=2 relic_exiled=true
    |}]
;;

let%expect_test "M1: Search_library permanent check (CR 304.4/307.4), Snow-Covered basics, and \
                 validator rejection"
  =
  let search_bf_any_def =
    { (Dsl.Card_def.default ~name:"Battlefield Tutor" ~coverage:Full) with
      spell =
        Resolve
          (Core
             (Search_library
                { who = Controller
                ; filter = Any
                ; to_zone = Battlefield
                ; to_top = false
                ; tapped = false
                ; count = 1
                ; reveal = false
                ; optional = false
                ; shuffle = true
                ; by_controller = false
                }))
    }
  in
  let search_basic_def =
    { (Dsl.Card_def.default ~name:"Snow Basic Fetch" ~coverage:Full) with
      spell =
        Resolve
          (Core
             (Search_library
                { who = Controller
                ; filter = And [ Has_type Land; Basic ]
                ; to_zone = Battlefield
                ; to_top = false
                ; tapped = true
                ; count = 1
                ; reveal = true
                ; optional = false
                ; shuffle = true
                ; by_controller = false
                }))
    }
  in
  let extra_defs =
    String.Map.of_alist_exn
      [ "Battlefield Tutor", search_bf_any_def; "Snow Basic Fetch", search_basic_def ]
  in
  let eng = make_engine ~extra_defs () in
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  (* Put an Instant on top of library and a Snow-Covered Forest underneath *)
  let snow_forest = basic_land "Snow-Covered Forest" G in
  let top_instant =
    mk_oracle ~name:"Library Instant" ~mana_cost:(Card.Mana_cost.make [ U ]) ~types:[ Instant ] ()
  in
  ignore (Cr_engine.Inspect.put_on_top_of_library eng ~owner:Seat_0 snow_forest : Cr_object.t);
  ignore (Cr_engine.Inspect.put_on_top_of_library eng ~owner:Seat_0 top_instant : Cr_object.t);
  let bf_tutor =
    mk_oracle
      ~name:"Battlefield Tutor"
      ~mana_cost:(Card.Mana_cost.make [ G ])
      ~types:[ Sorcery ]
      ()
  in
  ignore (Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 bf_tutor : Cr_object.t);
  Cr_engine.Inspect.add_mana eng Seat_0 (Color G) 2;
  choose_and_resolve eng Seat_0 ~f:(function
    | Cast_spell { card_name; _ } -> String.equal card_name "Battlefield Tutor"
    | _ -> false);
  (match Cr_engine.Inspect.pending_prompt eng with
   | Some (Seat_0, Choose_options { options; _ }) ->
     assert (not (List.mem options "Library Instant" ~equal:String.equal))
   | _ -> failwith "Expected a permanent search");
  Cr_rules_test.Activation_test.choose eng [ "Snow-Covered Forest" ];
  let instant_on_bf =
    List.exists (Cr_engine.Inspect.battlefield eng) ~f:(fun o ->
      String.equal (Cr_object.physical_name o) "Library Instant")
  in
  let snow_on_bf =
    List.exists (Cr_engine.Inspect.battlefield eng) ~f:(fun o ->
      String.equal (Cr_object.physical_name o) "Snow-Covered Forest")
  in
  (* Test basic_only=true finds Snow-Covered Forest specifically *)
  let eng2 = make_engine ~extra_defs () in
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_0 Precombat_main;
  ignore (Cr_engine.Inspect.put_on_top_of_library eng2 ~owner:Seat_0 snow_forest : Cr_object.t);
  let snow_fetch =
    mk_oracle
      ~name:"Snow Basic Fetch"
      ~mana_cost:(Card.Mana_cost.make [ G ])
      ~types:[ Sorcery ]
      ()
  in
  ignore (Cr_engine.Inspect.put_in_hand eng2 ~owner:Seat_0 snow_fetch : Cr_object.t);
  Cr_engine.Inspect.add_mana eng2 Seat_0 (Color G) 1;
  choose_and_resolve eng2 Seat_0 ~f:(function
    | Cast_spell { card_name; _ } -> String.equal card_name "Snow Basic Fetch"
    | _ -> false);
  Cr_rules_test.Activation_test.choose eng2 [ "Snow-Covered Forest" ];
  let snow_fetched =
    List.exists (Cr_engine.Inspect.battlefield eng2) ~f:(fun o ->
      String.equal (Cr_object.physical_name o) "Snow-Covered Forest")
  in
  (* Validator rejects Search_library to Battlefield with Instant/Sorcery card_types *)
  let bad_search_oracle = mk_oracle ~name:"Bad Instant Tutor" ~types:[ Sorcery ] () in
  let bad_search_def =
    { (Dsl.Card_def.default ~name:"Bad Instant Tutor" ~coverage:(Partial "search")) with
      spell =
        Resolve
          (Core
             (Search_library
                { who = Controller
                ; filter = Has_type Instant
                ; to_zone = Battlefield
                ; to_top = false
                ; tapped = false
                ; count = 1
                ; reveal = true
                ; optional = false
                ; shuffle = true
                ; by_controller = false
                }))
    }
  in
  let validator_rejected =
    Result.is_error (Cr_engine.Inspect.Validator.lint_card_def ~oracle:bad_search_oracle bad_search_def)
  in
  printf
    "instant_on_bf=%b snow_on_bf=%b snow_fetched=%b validator_rejected=%b\n"
    instant_on_bf
    snow_on_bf
    snow_fetched
    validator_rejected;
  [%expect
    {|
    instant_on_bf=false snow_on_bf=true snow_fetched=true validator_rejected=true
    |}]
;;

let%expect_test "M2 & L4: validator honesty downgrades, forbidden Gifts, list caps, and \
                 sacrifice double-spend prevention"
  =
  let is_downgraded oracle def =
    match Cr_engine.Inspect.Validator.lint_card_def ~oracle def with
    | Ok (sanitized, _warnings) -> not (Dsl.Coverage_tier.is_full sanitized.coverage)
    | Error errs ->
      failwithf "Expected Ok with downgrade, got Error: %s" (String.concat ~sep:"; " errs) ()
  in
  let o_sac = mk_oracle ~name:"Sac Outlet" ~types:[ Artifact ] () in
  let d_sac =
    { (Dsl.Card_def.default ~name:"Sac Outlet" ~coverage:Full) with
      activated =
        [ { label = "Sac creature"
          ; cost = { Dsl.Activation_cost.empty with sacrifice_creatures = 1 }
          ; timing = Instant_speed
          ; body = Core (Draw (Controller, Const 1))
          ; resolution_text = None
          ; from_zone = Battlefield
          ; once_per_turn = false
          }
        ]
    }
  in
  let o_disc = mk_oracle ~name:"Discard Outlet" ~types:[ Artifact ] () in
  let d_disc =
    { (Dsl.Card_def.default ~name:"Discard Outlet" ~coverage:Full) with
      activated =
        [ { label = "Discard"
          ; cost = { Dsl.Activation_cost.empty with discard_card = true }
          ; timing = Instant_speed
          ; body = Core (Draw (Controller, Const 1))
          ; resolution_text = None
          ; from_zone = Battlefield
          ; once_per_turn = false
          }
        ]
    }
  in
  let o_nested_modal = mk_oracle ~name:"Nested Modal Spell" ~types:[ Sorcery ] () in
  let d_nested_modal =
    { (Dsl.Card_def.default ~name:"Nested Modal Spell" ~coverage:Full) with
      spell =
        Resolve
          (Core
             (Sequence
                [ Gain_life (Controller, Const 1)
                ; Modal
                    { presentation = `Printed
                    ; header = "Nested"
                    ; min_choices = 1
                    ; max_choices = 1
                    ; modes =
                        [ "Draw", Draw (Controller, Const 1)
                        ; "Life", Gain_life (Controller, Const 2)
                        ]
                    }
                ]))
    }
  in
  let o_targeted_modal = mk_oracle ~name:"Targeted Modal Spell" ~types:[ Sorcery ] () in
  let d_targeted_modal =
    { (Dsl.Card_def.default ~name:"Targeted Modal Spell" ~coverage:Full) with
      spell =
        Resolve
          (Core
             (Modal
                { presentation = `Printed
                ; header = "Targeted"
                ; min_choices = 1
                ; max_choices = 1
                ; modes =
                    [ ( "Destroy"
                      , Move_object
                          (Permanent
                             (`Creature Object_filter.Any, Destroy { cant_regenerate = false })) )
                    ; "Draw", Draw (Controller, Const 1)
                    ]
                }))
    }
  in
  let o_add_life = mk_oracle ~name:"Life Or Discard Spell" ~types:[ Sorcery ] () in
  let d_add_life =
    { (Dsl.Card_def.default ~name:"Life Or Discard Spell" ~coverage:Full) with
      additional_costs = [ Pay_life_or_discard { life = 3 } ]
    ; spell = Resolve (Core (Draw (Controller, Const 2)))
    }
  in
  let o_gifts = mk_oracle ~name:"Fake Gifts" ~types:[ Instant ] () in
  let d_gifts =
    { (Dsl.Card_def.default ~name:"Fake Gifts" ~coverage:Full) with
      spell = Resolve (Special Gifts_ungiven)
    }
  in
  (* L4. Reject more than 16 printed keywords or more than 16 modifications in one grant. *)
  let o_kw_cap = mk_oracle ~name:"Too Many Keywords" ~types:[ Creature ] () in
  let d_extra_kw_cap =
    { (Dsl.Card_def.default ~name:"Too Many Keywords" ~coverage:Full) with
      extra_keywords = List.init 17 ~f:(fun _ -> Cr_keyword.Flying)
    }
  in
  let d_lord_kw_cap =
    { (Dsl.Card_def.default ~name:"Too Many Keywords" ~coverage:Full) with
      statics =
        [ Continuous_grant
            { cond = Always
            ; filter = And [ Has_type Creature; Controlled_by You ]
            ; mods =
                Modify_pt (Const 1, Const 1)
                :: List.map
                     (List.init 17 ~f:(fun _ -> Cr_keyword.Haste))
                     ~f:(fun kw -> Dsl.Static_mod.Add_keyword kw)
            }
        ]
    }
  in
  (* Engine double-spend tests *)
  let art_sac_engine_def =
    { (Dsl.Card_def.default ~name:"Art Sac Engine" ~coverage:(Partial "sac auto")) with
      activated =
        [ { label = "Pay 1 and sac artifact"
          ; cost =
              { Dsl.Activation_cost.empty with
                mana = Cr_mana_cost.make ~generic:1 []
              ; sacrifice_artifacts = 1
              }
          ; timing = Instant_speed
          ; body = Core (Draw (Controller, Const 1))
          ; resolution_text = None
          ; from_zone = Battlefield
          ; once_per_turn = false
          }
        ]
    }
  in
  let sac_self_and_cr_def =
    { (Dsl.Card_def.default ~name:"Double Sac Creature" ~coverage:(Partial "sac auto")) with
      activated =
        [ { label = "Sac self and creature"
          ; cost =
              { Dsl.Activation_cost.empty with sacrifice_self = true; sacrifice_creatures = 1 }
          ; timing = Instant_speed
          ; body = Core (Draw (Controller, Const 1))
          ; resolution_text = None
          ; from_zone = Battlefield
          ; once_per_turn = false
          }
        ]
    }
  in
  let extra_defs =
    String.Map.of_alist_exn
      [ "Art Sac Engine", art_sac_engine_def
      ; "Double Sac Creature", sac_self_and_cr_def
      ; "Treasure", Cr_rules_test.treasure_def
      ]
  in
  let has_activate_choice eng label_sub =
    match Cr_engine.advance eng with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      List.exists choices ~f:(function
        | Cast_spell { card_name; _ } -> String.is_substring card_name ~substring:label_sub
        | _ -> false)
    | _ -> false
  in
  let treasure_oracle = mk_oracle ~name:"Treasure" ~types:[ Artifact ] () in
  let art_sac_oracle = mk_oracle ~name:"Art Sac Engine" ~types:[ Enchantment ] () in
  (* 1 Treasure cannot pay BOTH {1} mana AND sacrifice_artifacts=1 *)
  let eng_t1 = make_engine ~extra_defs () in
  Cr_engine.Inspect.set_phase eng_t1 ~active:Seat_0 Precombat_main;
  ignore (Cr_engine.Inspect.put_on_battlefield eng_t1 ~owner:Seat_0 art_sac_oracle : Cr_object.t);
  ignore (Cr_engine.Inspect.put_on_battlefield eng_t1 ~owner:Seat_0 treasure_oracle : Cr_object.t);
  let one_treasure_can_activate = has_activate_choice eng_t1 "Pay 1 and sac artifact" in
  (* 2 Treasures CAN activate *)
  let eng_t2 = make_engine ~extra_defs () in
  Cr_engine.Inspect.set_phase eng_t2 ~active:Seat_0 Precombat_main;
  ignore (Cr_engine.Inspect.put_on_battlefield eng_t2 ~owner:Seat_0 art_sac_oracle : Cr_object.t);
  ignore (Cr_engine.Inspect.put_on_battlefield eng_t2 ~owner:Seat_0 treasure_oracle : Cr_object.t);
  ignore (Cr_engine.Inspect.put_on_battlefield eng_t2 ~owner:Seat_0 treasure_oracle : Cr_object.t);
  let two_treasures_can_activate = has_activate_choice eng_t2 "Pay 1 and sac artifact" in
  (* sacrifice_self + sacrifice_creatures=1 requires a second creature *)
  let dsc_oracle =
    mk_oracle ~name:"Double Sac Creature" ~types:[ Creature ] ~power:1 ~toughness:1 ()
  in
  let eng_c1 = make_engine ~extra_defs () in
  Cr_engine.Inspect.set_phase eng_c1 ~active:Seat_0 Precombat_main;
  ignore (Cr_engine.Inspect.put_on_battlefield eng_c1 ~owner:Seat_0 dsc_oracle : Cr_object.t);
  let solo_creature_can_activate = has_activate_choice eng_c1 "Sac self and creature" in
  let buddy_oracle = mk_oracle ~name:"Sac Buddy" ~types:[ Creature ] ~power:1 ~toughness:1 () in
  let eng_c2 = make_engine ~extra_defs () in
  Cr_engine.Inspect.set_phase eng_c2 ~active:Seat_0 Precombat_main;
  ignore (Cr_engine.Inspect.put_on_battlefield eng_c2 ~owner:Seat_0 dsc_oracle : Cr_object.t);
  ignore (Cr_engine.Inspect.put_on_battlefield eng_c2 ~owner:Seat_0 buddy_oracle : Cr_object.t);
  let two_creatures_can_activate = has_activate_choice eng_c2 "Sac self and creature" in
  choose_and_resolve
    ~choose_option:(fun n -> List.init n ~f:Fn.id)
    eng_c2
    Seat_0
    ~f:(function
      | Cast_spell { card_name; _ } ->
        String.is_substring card_name ~substring:"Sac self and creature"
      | _ -> false);
  let both_in_gy =
    List.exists (Cr_engine.Inspect.graveyard eng_c2 Seat_0) ~f:(fun o ->
      String.equal (Cr_object.physical_name o) "Double Sac Creature")
    && List.exists (Cr_engine.Inspect.graveyard eng_c2 Seat_0) ~f:(fun o ->
      String.equal (Cr_object.physical_name o) "Sac Buddy")
  in
  printf
    "dg_sac=%b dg_disc=%b dg_nested=%b dg_targeted=%b dg_addlife=%b rej_gifts=%b rej_extra_kw=%b \
     rej_lord_kw=%b t1_can=%b t2_can=%b c1_can=%b c2_can=%b both_gy=%b\n"
    (is_downgraded o_sac d_sac)
    (is_downgraded o_disc d_disc)
    (is_downgraded o_nested_modal d_nested_modal)
    (is_downgraded o_targeted_modal d_targeted_modal)
    (is_downgraded o_add_life d_add_life)
    (Result.is_error (Cr_engine.Inspect.Validator.lint_card_def ~oracle:o_gifts d_gifts))
    (Result.is_error (Cr_engine.Inspect.Validator.lint_card_def ~oracle:o_kw_cap d_extra_kw_cap))
    (Result.is_error (Cr_engine.Inspect.Validator.lint_card_def ~oracle:o_kw_cap d_lord_kw_cap))
    one_treasure_can_activate
    two_treasures_can_activate
    solo_creature_can_activate
    two_creatures_can_activate
    both_in_gy;
  [%expect
    {|
    dg_sac=false dg_disc=false dg_nested=true dg_targeted=false dg_addlife=true rej_gifts=true rej_extra_kw=true rej_lord_kw=true t1_can=false t2_can=true c1_can=false c2_can=true both_gy=true
    |}]
;;

let%expect_test "M4 & L1: Continuous_grant subtype matching across Artifact_creature_type and \
                 Planeswalker Artifact/Enchantment guard"
  =
  let construct_lord_upper =
    { (Dsl.Card_def.default ~name:"Construct Lord Upper" ~coverage:Full) with
      statics =
        [ Continuous_grant
            { cond = Always
            ; filter =
                And
                  [ Has_type Creature
                  ; Controlled_by You
                  ; Has_subtype (Creature_type "Construct")
                  ]
            ; mods = Modify_pt (Const 1, Const 1) :: [ Add_keyword Trample ]
            }
        ]
    }
  in
  let construct_lord_lower =
    { (Dsl.Card_def.default ~name:"Construct Lord Lower" ~coverage:Full) with
      statics =
        [ Continuous_grant
            { cond = Always
            ; filter =
                And
                  [ Has_type Creature
                  ; Controlled_by You
                  ; Has_subtype (Creature_type "construct")
                  ]
            ; mods = Modify_pt (Const 2, Const 2) :: []
            }
        ]
    }
  in
  let pw_def =
    { (Dsl.Card_def.default ~name:"Synthetic Planeswalker" ~coverage:Full) with
      is_planeswalker = true
    ; statics = [ Entry (Counters (Loyalty, Const 4)) ]
    }
  in
  let destroy_art_def =
    { (Dsl.Card_def.default ~name:"Destroy Art Spell" ~coverage:Full) with
      spell =
        Resolve
          (Core
             (Move_object
                (Permanent
                   ( `Permanent (Object_filter.Has_type Artifact)
                   , Destroy { cant_regenerate = false } ))))
    }
  in
  let destroy_ench_def =
    { (Dsl.Card_def.default ~name:"Destroy Ench Spell" ~coverage:Full) with
      spell =
        Resolve
          (Core
             (Move_object
                (Permanent
                   ( `Permanent (Object_filter.Has_type Enchantment)
                   , Destroy { cant_regenerate = false } ))))
    }
  in
  let wipe_art_ench_def =
    { (Dsl.Card_def.default ~name:"Bane of Artifacts" ~coverage:Full) with
      spell =
        Resolve
          (Core
             (Move_matching
                { from_zone = `Battlefield
                ; filter = Or [ Has_type Artifact; Has_type Enchantment ]
                ; destination = Destroy { cant_regenerate = false }
                }))
    }
  in
  let extra_defs =
    String.Map.of_alist_exn
      [ "Construct Lord Upper", construct_lord_upper
      ; "Construct Lord Lower", construct_lord_lower
      ; "Synthetic Planeswalker", pw_def
      ; "Destroy Art Spell", destroy_art_def
      ; "Destroy Ench Spell", destroy_ench_def
      ; "Bane of Artifacts", wipe_art_ench_def
      ]
  in
  let eng = make_engine ~extra_defs () in
  Cr_engine.Inspect.set_phase eng ~active:Seat_0 Precombat_main;
  (* M4: Artifact_creature_type "Construct" gets buffed by both "Construct" and "construct" *)
  let construct =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_0
      (mk_oracle
         ~name:"Clockwork Construct"
         ~types:[ Artifact; Creature ]
         ~power:1
         ~toughness:1
         ())
  in
  construct.copy_of
  <- Some
       (Printed_characteristics.of_oracle
          ~subtypes:[ Artifact_creature_type "Construct" ]
          (Cr_object.For_view.oracle construct));
  ignore
    (Cr_engine.Inspect.put_on_battlefield
       eng
       ~owner:Seat_0
       (mk_oracle ~name:"Construct Lord Upper" ~types:[ Enchantment ] ())
     : Cr_object.t);
  ignore
    (Cr_engine.Inspect.put_on_battlefield
       eng
       ~owner:Seat_0
       (mk_oracle ~name:"Construct Lord Lower" ~types:[ Enchantment ] ())
     : Cr_object.t);
  let ev_c = Cr_engine.Inspect.evaluated_object eng construct.id |> Option.value_exn in
  let construct_pt =
    ( Evaluated_characteristics.effective_power ev_c
    , Evaluated_characteristics.effective_toughness ev_c )
  in
  let construct_has_trample = Evaluated_characteristics.has_keyword ev_c Trample in
  (* L1: Planeswalker with synthetic [Artifact; Enchantment] is NOT targeted or wiped *)
  let pw_obj =
    Cr_engine.Inspect.put_on_battlefield
      eng
      ~owner:Seat_1
      (mk_oracle ~name:"Synthetic Planeswalker" ~types:[ Artifact; Enchantment ] ())
  in
  Cr_object.add_counters pw_obj Loyalty 4;
  let d_art =
    mk_oracle
      ~name:"Destroy Art Spell"
      ~mana_cost:(Card.Mana_cost.make [ R ])
      ~types:[ Instant ]
      ()
  in
  let d_ench =
    mk_oracle
      ~name:"Destroy Ench Spell"
      ~mana_cost:(Card.Mana_cost.make [ W ])
      ~types:[ Instant ]
      ()
  in
  let wipe =
    mk_oracle
      ~name:"Bane of Artifacts"
      ~mana_cost:(Card.Mana_cost.make [ G ])
      ~types:[ Sorcery ]
      ()
  in
  ignore (Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 d_art : Cr_object.t);
  ignore (Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 d_ench : Cr_object.t);
  ignore (Cr_engine.Inspect.put_in_hand eng ~owner:Seat_0 wipe : Cr_object.t);
  Cr_engine.Inspect.add_mana eng Seat_0 (Color R) 1;
  Cr_engine.Inspect.add_mana eng Seat_0 (Color W) 1;
  Cr_engine.Inspect.add_mana eng Seat_0 (Color G) 1;
  let pw_targetable_by_art, pw_targetable_by_ench =
    match Cr_engine.advance eng with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      let check spell_name =
        List.exists choices ~f:(function
          | Cast_spell { card_name; target = Some (Permanent pid); _ } ->
            String.equal card_name spell_name && Ids.Card_instance_id.equal pid pw_obj.id
          | _ -> false)
      in
      check "Destroy Art Spell", check "Destroy Ench Spell"
    | _ -> failwith "expected priority"
  in
  choose_and_resolve eng Seat_0 ~f:(function
    | Cast_spell { card_name; _ } -> String.equal card_name "Bane of Artifacts"
    | _ -> false);
  Cr_rules_test.order_graveyard eng Seat_0 3;
  let pw_survived_wipe =
    List.exists (Cr_engine.Inspect.battlefield eng) ~f:(fun o ->
      Ids.Card_instance_id.equal o.id pw_obj.id)
  in
  let construct_wiped =
    not
      (List.exists (Cr_engine.Inspect.battlefield eng) ~f:(fun o ->
         Ids.Card_instance_id.equal o.id construct.id))
  in
  printf
    "construct_pt=(%d,%d) trample=%b pw_by_art=%b pw_by_ench=%b pw_survived=%b construct_wiped=%b\n"
    (fst construct_pt)
    (snd construct_pt)
    construct_has_trample
    pw_targetable_by_art
    pw_targetable_by_ench
    pw_survived_wipe
    construct_wiped;
  [%expect
    {|
    construct_pt=(4,4) trample=true pw_by_art=false pw_by_ench=false pw_survived=true construct_wiped=true
    |}]
;;

let%expect_test "M-NEW-1: Pathway Land // Land MDFC offers both front Red and back White \
                 faces and taps for chosen color"
  =
  let pathway_def =
    { (Dsl.Card_def.default
         ~name:"Needleverge Pathway // Pillarverge Pathway"
         ~coverage:Full)
      with
      mana_abilities = [ Simple_colors [ R ] ]
    ; faces = Modal_land
        { name = "Pillarverge Pathway"; colors = [ W ]; etb = Always_untapped
        ; land_types = []; is_legendary = false; oracle_text = "{T}: Add {W}." }
    }
  in
  let pathway_oracle =
    mk_oracle
      ~name:"Needleverge Pathway // Pillarverge Pathway"
      ~types:[ Land ]
      ~effect_spec:(Basic_or_dual_land [ R ])
      ()
  in
  let validated_pathway, _ =
    Cr_engine.validate_card_def ~oracle:pathway_oracle pathway_def
    |> Result.map_error ~f:(String.concat ~sep:"; ")
    |> Result.ok_or_failwith
  in
  let extra_defs =
    String.Map.singleton pathway_oracle.name validated_pathway |> Dsl.normalize_extra_defs
  in
  let white_spell =
    mk_oracle
      ~name:"White Ping"
      ~mana_cost:(Card.Mana_cost.make [ W ])
      ~types:[ Instant ]
      ~effect_spec:(Gain_life 1)
      ()
  in
  let red_spell =
    mk_oracle
      ~name:"Red Ping"
      ~mana_cost:(Card.Mana_cost.make [ R ])
      ~types:[ Instant ]
      ~effect_spec:(Gain_life 1)
      ()
  in
  let eng_back = make_engine ~extra_defs () in
  Cr_engine.Inspect.set_phase eng_back ~active:Seat_0 Precombat_main;
  let pw_card = Cr_engine.Inspect.put_in_hand eng_back ~owner:Seat_0 pathway_oracle in
  let land_choices =
    match Cr_engine.advance eng_back with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      List.filter_map choices ~f:(function
        | Play_land { card_id; card_name }
          when Ids.Card_instance_id.equal card_id pw_card.id -> Some card_name
        | _ -> None)
    | _ -> failwith "expected priority"
  in
  let has_front =
    List.exists land_choices ~f:(fun n ->
      String.equal n "Needleverge Pathway // Pillarverge Pathway")
  in
  let has_back =
    List.exists land_choices ~f:(fun n ->
      String.is_substring n ~substring:"Pillarverge Pathway [Land]")
  in
  (* Play back face (White) *)
  choose_and_resolve eng_back Seat_0 ~f:(function
    | Play_land { card_id; card_name } ->
      Ids.Card_instance_id.equal card_id pw_card.id
      && String.is_substring card_name ~substring:"[Land]"
    | _ -> false);
  [%test_eq: string] "{T}: Add {W}." (Cr_object.For_view.face pw_card).oracle_text;
  let ws = Cr_engine.Inspect.put_in_hand eng_back ~owner:Seat_0 white_spell in
  let rs = Cr_engine.Inspect.put_in_hand eng_back ~owner:Seat_0 red_spell in
  let back_can_white, back_can_red =
    match Cr_engine.advance eng_back with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      let can id =
        List.exists choices ~f:(function
          | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id id
          | _ -> false)
      in
      can ws.id, can rs.id
    | _ -> failwith "expected priority"
  in
  (* Play front face (Red) in fresh engine *)
  let eng_front = make_engine ~extra_defs () in
  Cr_engine.Inspect.set_phase eng_front ~active:Seat_0 Precombat_main;
  let pw_front = Cr_engine.Inspect.put_in_hand eng_front ~owner:Seat_0 pathway_oracle in
  choose_and_resolve eng_front Seat_0 ~f:(function
    | Play_land { card_id; card_name } ->
      Ids.Card_instance_id.equal card_id pw_front.id
      && not (String.is_substring card_name ~substring:"[Land]")
    | _ -> false);
  let ws2 = Cr_engine.Inspect.put_in_hand eng_front ~owner:Seat_0 white_spell in
  let rs2 = Cr_engine.Inspect.put_in_hand eng_front ~owner:Seat_0 red_spell in
  let front_can_white, front_can_red =
    match Cr_engine.advance eng_front with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      let can id =
        List.exists choices ~f:(function
          | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id id
          | _ -> false)
      in
      can ws2.id, can rs2.id
    | _ -> failwith "expected priority"
  in
  Cr_engine.invariant eng_back;
  Cr_engine.invariant eng_front;
  printf
    "count=%d front=%b back=%b back_W=%b back_R=%b front_W=%b front_R=%b\n"
    (List.length land_choices)
    has_front
    has_back
    back_can_white
    back_can_red
    front_can_white
    front_can_red;
  [%expect
    {|
    count=2 front=true back=true back_W=true back_R=false front_W=false front_R=true
    |}]
;;

let%expect_test "M-NEW-2: validate_card_def rejects permanent spell bodies, flashback, overload \
                 and non-Aura enchant filters"
  =
  let perm_oracle =
    mk_oracle
      ~name:"Test Permanent"
      ~mana_cost:(Card.Mana_cost.make ~generic:2 [ G ])
      ~types:[ Creature ]
      ~power:2
      ~toughness:2
      ()
  in
  let base_perm = Dsl.Card_def.default ~name:"Test Permanent" ~coverage:Full in
  let rej_eff =
    Result.is_error
      (Cr_engine.validate_card_def
         ~oracle:perm_oracle
         { base_perm with spell = Resolve (Core (Draw (Controller, Const 1))) })
  in
  let rej_tgt =
    Result.is_error
      (Cr_engine.validate_card_def
         ~oracle:perm_oracle
         { base_perm with
           spell =
             Resolve (Core (Require_target (`Damageable (Player_rel.Any, Object_filter.Any))))
         })
  in
  let rej_fb =
    Result.is_error
      (Cr_engine.validate_card_def
         ~oracle:perm_oracle
         { base_perm with alt_costs = [ Flashback (Cr_mana_cost.make [ G ]) ] })
  in
  let rej_ov =
    Result.is_error
      (Cr_engine.validate_card_def
         ~oracle:perm_oracle
         { base_perm with
           alt_costs =
             [ Overload
                 { cost = Cr_mana_cost.make ~generic:3 [ G ]
                 ; body =
                     Dsl.Untargeted_effect.create (Core (Draw (Controller, Const 2)))
                     |> Result.ok_or_failwith
                 }
             ]
         })
  in
  let non_aura_ench = mk_oracle ~name:"Plain Enchantment" ~types:[ Enchantment ] () in
  let rej_non_aura_ench =
    Result.is_error
      (Cr_engine.validate_card_def
         ~oracle:non_aura_ench
         { (Dsl.Card_def.default ~name:"Plain Enchantment" ~coverage:Full) with
           spell = Permanent_aura { enchant = `Creature Object_filter.Any }
         })
  in
  let rej_aura_creature =
    Result.is_error
      (Cr_engine.validate_card_def
         ~oracle:perm_oracle
         { base_perm with
           subtypes = [ Aura ]
         ; spell = Permanent_aura { enchant = `Creature Object_filter.Any }
         })
  in
  let valid_aura_sub =
    Result.is_ok
      (Cr_engine.validate_card_def
         ~oracle:non_aura_ench
         { (Dsl.Card_def.default ~name:"Plain Enchantment" ~coverage:Full) with
           subtypes = [ Aura ]
         ; spell = Permanent_aura { enchant = `Creature Object_filter.Any }
         })
  in
  let aura_by_text : Card.Oracle_card.t =
    { (mk_oracle ~name:"Text Aura" ~types:[ Enchantment ] ()) with
      oracle_text = "Enchant creature\nEnchanted creature gets +1/+1."
    }
  in
  let valid_aura_text =
    Result.is_ok
      (Cr_engine.validate_card_def
         ~oracle:aura_by_text
         { (Dsl.Card_def.default ~name:"Text Aura" ~coverage:Full) with
           spell = Permanent_aura { enchant = `Creature Object_filter.Any }
         })
  in
  printf
    "rej_eff=%b rej_tgt=%b rej_fb=%b rej_ov=%b rej_non_aura_ench=%b rej_aura_creature=%b \
     valid_aura_sub=%b valid_aura_text=%b\n"
    rej_eff
    rej_tgt
    rej_fb
    rej_ov
    rej_non_aura_ench
    rej_aura_creature
    valid_aura_sub
    valid_aura_text;
  [%expect
    {|
    rej_eff=true rej_tgt=true rej_fb=true rej_ov=true rej_non_aura_ench=true rej_aura_creature=true valid_aura_sub=true valid_aura_text=true
    |}]
;;

let%expect_test "M-NEW-3: Instant-speed targeted Flashback (Ancient Grudge) + CR 601.2c \
                 zero-target guard + X-cost Flashback"
  =
  let grudge_def =
    { (Dsl.Card_def.default ~name:"Compiled Ancient Grudge" ~coverage:Full) with
      spell =
        Resolve
          (Core
             (Move_object
                (Permanent
                   ( `Permanent (Object_filter.Has_type Artifact)
                   , Destroy { cant_regenerate = false } ))))
    ; alt_costs = [ Flashback (Cr_mana_cost.make [ G ]) ]
    }
  in
  let x_burn_def =
    { (Dsl.Card_def.default ~name:"Compiled Flashback Blaze" ~coverage:Full) with
      mana_cost_override = Some (Cr_mana_cost.make ~x_count:1 [ R ])
    ; spell = Resolve (Core (Deal_damage (Target (`Player Player_rel.Opponent), X)))
    ; alt_costs = [ Flashback (Cr_mana_cost.make ~x_count:1 [ R; R ]) ]
    }
  in
  let grudge_oracle =
    mk_oracle
      ~name:"Compiled Ancient Grudge"
      ~mana_cost:(Card.Mana_cost.make ~generic:1 [ R ])
      ~types:[ Instant ]
      ()
  in
  let x_burn_oracle =
    mk_oracle
      ~name:"Compiled Flashback Blaze"
      ~mana_cost:(Card.Mana_cost.make ~generic:1 [ R ])
      ~types:[ Sorcery ]
      ()
  in
  let extra_defs =
    String.Map.of_alist_exn
      [ "Compiled Ancient Grudge", grudge_def; "Compiled Flashback Blaze", x_burn_def ]
    |> Dsl.normalize_extra_defs
  in
  (* 1. Zero artifacts on battlefield: Ancient Grudge Flashback MUST NOT be offered (CR 601.2c) *)
  let eng1 = make_engine ~extra_defs () in
  Cr_engine.Inspect.set_phase eng1 ~active:Seat_0 Precombat_main;
  let gr1 = Cr_engine.Inspect.put_in_graveyard eng1 ~owner:Seat_0 grudge_oracle in
  Cr_engine.Inspect.add_mana eng1 Seat_0 (Color G) 2;
  let offered_with_no_artifacts =
    match Cr_engine.advance eng1 with
    | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
      List.exists choices ~f:(function
        | Cast_spell { card_id; _ } -> Ids.Card_instance_id.equal card_id gr1.id
        | _ -> false)
    | _ -> failwith "expected priority"
  in
  (* 2. On opponent's turn (active = Seat_1), after Seat_1 passes priority to Seat_0, Seat_0 CAN
     flashback Instant Ancient Grudge targeting Seat_1's artifact! *)
  let eng2 = make_engine ~extra_defs () in
  Cr_engine.Inspect.set_phase eng2 ~active:Seat_1 Precombat_main;
  let opp_art =
    Cr_engine.Inspect.put_on_battlefield
      eng2
      ~owner:Seat_1
      (mk_oracle ~name:"Opp Artifact" ~types:[ Artifact ] ())
  in
  let gr2 = Cr_engine.Inspect.put_in_graveyard eng2 ~owner:Seat_0 grudge_oracle in
  Cr_engine.Inspect.add_mana eng2 Seat_0 (Color G) 1;
  (* Seat_1 passes priority so Seat_0 receives priority on opponent's turn *)
  (match Cr_engine.advance eng2 with
   | Needs_decision { seat = Seat_1; prompt = Priority _; _ } ->
     Cr_engine.apply_action eng2 Seat_1 (Pass { standing_yield = None }) |> Result.ok_or_failwith
   | _ -> failwith "expected Seat_1 priority");
  choose_and_resolve eng2 Seat_0 ~f:(function
    | Cast_spell { card_id; card_name; target = Some (Permanent tid); _ } ->
      Ids.Card_instance_id.equal card_id gr2.id
      && String.is_substring card_name ~substring:"[Flashback]"
      && Ids.Card_instance_id.equal tid opp_art.id
    | _ -> false);
  let opp_art_destroyed = Zone.equal opp_art.zone Graveyard in
  let grudge_exiled = Zone.equal gr2.zone Exile in
  (* 3. X-cost Flashback spell computes X > 0 and deals X damage *)
  let eng3 = make_engine ~extra_defs () in
  Cr_engine.Inspect.set_phase eng3 ~active:Seat_0 Precombat_main;
  let xb = Cr_engine.Inspect.put_in_graveyard eng3 ~owner:Seat_0 x_burn_oracle in
  Cr_engine.Inspect.add_mana eng3 Seat_0 (Color R) 5;
  (match Cr_engine.advance eng3 with
   | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
     let idx =
       find_choice_idx choices ~f:(function
         | Cast_spell { card_id; target = Some (Player Seat_1); _ } ->
           Ids.Card_instance_id.equal card_id xb.id
         | _ -> false)
       |> Option.value_exn
     in
     Cr_engine.apply_action
       eng3
       Seat_0
       (Choose_legal_index { index = idx; mana_constraint = None })
     |> Result.ok_or_failwith
   | _ -> failwith "expected priority");
  (* Choose X = 3 (first option, highest X) *)
  (match Cr_engine.advance eng3 with
   | Needs_decision { seat = Seat_0; prompt = Choose_options _; _ } ->
     Cr_engine.apply_action eng3 Seat_0 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith
   | _ -> failwith "expected Choose_options for X");
  Cr_engine.Inspect.resolve_all_stack eng3;
  let opp_life_after_x = Cr_engine.Inspect.life eng3 Seat_1 in
  let xb_exiled = Zone.equal xb.zone Exile in
  Cr_engine.invariant eng1;
  Cr_engine.invariant eng2;
  Cr_engine.invariant eng3;
  printf
    "offered_no_art=%b opp_art_destroyed=%b grudge_exiled=%b opp_life_after_x=%d xb_exiled=%b\n"
    offered_with_no_artifacts
    opp_art_destroyed
    grudge_exiled
    opp_life_after_x
    xb_exiled;
  [%expect
    {|
    offered_no_art=false opp_art_destroyed=true grudge_exiled=true opp_life_after_x=37 xb_exiled=true
    |}]
;;

let%expect_test "M-NEW-4: interactive payment, token and untap choices and forbidden card-specific \
                 Mana_ability_spec variants"
  =
  let is_downgraded oracle def =
    match Cr_engine.validate_card_def ~oracle def with
    | Ok (sanitized, warnings) ->
      Dsl.Coverage_tier.is_partial sanitized.coverage && not (List.is_empty warnings)
    | Error errs ->
      failwithf "Expected Ok downgrade, got Error: %s" (String.concat ~sep:"; " errs) ()
  in
  let stays_full oracle def =
    match Cr_engine.validate_card_def ~oracle def with
    | Ok (sanitized, warnings) ->
      Dsl.Coverage_tier.is_full sanitized.coverage && List.is_empty warnings
    | Error errs -> failwithf "Expected Ok full, got Error: %s" (String.concat ~sep:"; " errs) ()
  in
  let o_counter = mk_oracle ~name:"Mana Leak Test" ~types:[ Instant ] () in
  let full_unless_pay =
    stays_full
      o_counter
      { (Dsl.Card_def.default ~name:"Mana Leak Test" ~coverage:Full) with
        spell =
          Resolve
            (Core
               (Counter_spell { target = `Spell Object_filter.Any; unless_pay = Some (Const 2) }))
      }
  in
  let full_hard_counter =
    stays_full
      o_counter
      { (Dsl.Card_def.default ~name:"Mana Leak Test" ~coverage:Full) with
        spell =
          Resolve (Core (Counter_spell { target = `Spell Object_filter.Any; unless_pay = None }))
      }
  in
  let tok : Dsl.Token_spec.t =
    { name = "Spirit"
    ; types = [ Creature ]
    ; subtypes = []
    ; colors = [ W ]
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = []
    ; tapped = false
    ; abilities = []
    }
  in
  let o_tok = mk_oracle ~name:"Give Token Test" ~types:[ Sorcery ] () in
  let full_for_opp =
    stays_full
      o_tok
      { (Dsl.Card_def.default ~name:"Give Token Test" ~coverage:Full) with
        spell =
          Resolve
            (Core
               (Create_token
                  { who = Target (`Player Player_rel.Opponent); tokens = `Batch [ tok ]; count = Const 1 }))
      }
  in
  let full_for_self =
    stays_full
      o_tok
      { (Dsl.Card_def.default ~name:"Give Token Test" ~coverage:Full) with
        spell = Resolve (Core (Create_token { who = Controller; tokens = `Batch [ tok ]; count = Const 1 }))
      }
  in
  let o_untap = mk_oracle ~name:"Frantic Untap Test" ~types:[ Instant ] () in
  let full_untap =
    stays_full
      o_untap
      { (Dsl.Card_def.default ~name:"Frantic Untap Test" ~coverage:Full) with
        spell =
          Resolve
            (Core
               (Set_status
                  { target = Matching (Has_type Land); action = `Untap; up_to = Some 2 }))
      }
  in
  let o_sac_tok = mk_oracle ~name:"Treasure Sac Test" ~types:[ Artifact ] () in
  let dg_sac_tok =
    is_downgraded
      o_sac_tok
      { (Dsl.Card_def.default ~name:"Treasure Sac Test" ~coverage:Full) with
        activated =
          [ { label = "Sac Treasure"
            ; cost = { Dsl.Activation_cost.empty with sacrifice_token_named = Some "Treasure" }
            ; timing = Instant_speed
            ; once_per_turn = false
            ; resolution_text = None
            ; from_zone = Battlefield
            ; body = Core (Draw (Controller, Const 1))
            }
          ]
      }
  in
  let o_land = mk_oracle ~name:"Bad Mana Land" ~types:[ Land ] () in
  let rej_mana spec =
    Result.is_error
      (Cr_engine.validate_card_def
         ~oracle:o_land
         { (Dsl.Card_def.default ~name:"Bad Mana Land" ~coverage:Full) with
           mana_abilities = [ spec ]
         })
  in
  printf
    "full_unless=%b full_hard=%b full_opp_tok=%b full_self_tok=%b full_untap=%b dg_sac_tok=%b \
     rej_orchard=%b rej_moonsnare=%b rej_river=%b rej_spire=%b\n"
    full_unless_pay
    full_hard_counter
    full_for_opp
    full_for_self
    full_untap
    dg_sac_tok
    (rej_mana Forbidden_orchard)
    (rej_mana Vivi_power_mana)
    (rej_mana River_of_tears)
    (rej_mana Spire_of_industry);
  [%expect
    {|
    full_unless=true full_hard=true full_opp_tok=true full_self_tok=true full_untap=true dg_sac_tok=false rej_orchard=true rej_moonsnare=true rej_river=true rej_spire=true
    |}]
;;

let%expect_test "M-NEW-5: shock/bolt ETB, Delve/Retrace/Soulbond/targeted Storm, and \
                 card-specific statics/effects"
  =
  let is_downgraded oracle def =
    match Cr_engine.validate_card_def ~oracle def with
    | Ok (validated, _w) -> Dsl.Coverage_tier.is_partial validated.coverage
    | Error _ -> false
  in
  let stays_full oracle def =
    match Cr_engine.validate_card_def ~oracle def with
    | Ok (validated, _w) -> Dsl.Coverage_tier.is_full validated.coverage
    | Error _ -> false
  in
  (* Use non-builtins so the report has to read these validated definitions. *)
  let payment_is_full oracle def =
    match Cr_engine.validate_card_def ~oracle def with
    | Error _ -> false
    | Ok (validated, warnings) ->
      let extra_defs = String.Map.singleton validated.name validated in
      let deck : Deck.t =
        { name = "ETB"
        ; commander = oracle
        ; partner = None
        ; attractions = []
        ; wishboard = []
        ; mainboard = []
        ; primer = ""
        }
      in
      let report = Dsl.Coverage_report.compute ~extra_defs [ Seat_0, deck ] in
      List.is_empty warnings && report.full_cards = 1 && List.is_empty report.partial_entries
  in
  let o_shock = mk_oracle ~name:"Shock Land Test" ~types:[ Land ] () in
  let full_shock =
    payment_is_full
      o_shock
      { (Dsl.Card_def.default ~name:o_shock.name ~coverage:Full) with
        land_etb = Shock_pay_2_life
      ; mana_abilities = [ Simple_colors [ G; U ] ]
      }
  in
  let o_mdfc = mk_oracle ~name:"Bolt MDFC Test" ~types:[ Instant ] () in
  let full_bolt_mdfc =
    payment_is_full
      o_mdfc
      { (Dsl.Card_def.default ~name:"Bolt MDFC Test" ~coverage:Full) with
        spell = Resolve (Core (Draw (Controller, Const 1)))
      ; faces =
          Modal_land
            { name = "Bolt Back"
            ; colors = [ U ]
            ; etb = Bolt_pay_3_life
            ; land_types = []
            ; is_legendary = false
            ; oracle_text =
                "As this land enters, you may pay 3 life. If you don't, it enters tapped.\n\
                 {T}: Add {U}."
            }
      }
  in
  let o_delve = mk_oracle ~name:"Gurmag Angler" ~types:[ Creature ] ~power:5 ~toughness:5 () in
  let dg_delve =
    is_downgraded
      o_delve
      { (Dsl.Card_def.default ~name:"Gurmag Angler" ~coverage:Full) with
        extra_keywords = [ Delve ]
      }
  in
  let o_retrace = mk_oracle ~name:"Retrace Test" ~types:[ Sorcery ] () in
  let dg_retrace =
    is_downgraded
      o_retrace
      { (Dsl.Card_def.default ~name:"Retrace Test" ~coverage:Full) with
        extra_keywords = [ Retrace ]
      ; spell = Resolve (Core (Draw (Controller, Const 1)))
      }
  in
  let o_soulbond = mk_oracle ~name:"Soulbond Test" ~types:[ Creature ] ~power:2 ~toughness:2 () in
  let dg_soulbond =
    is_downgraded
      o_soulbond
      { (Dsl.Card_def.default ~name:"Soulbond Test" ~coverage:Full) with
        extra_keywords = [ Soulbond ]
      }
  in
  let o_storm = mk_oracle ~name:"Storm Test" ~types:[ Sorcery ] () in
  let full_targeted_storm =
    payment_is_full
      o_storm
      { (Dsl.Card_def.default ~name:"Storm Test" ~coverage:Full) with
        extra_keywords = [ Storm ]
      ; spell =
          Resolve
            (Core
               (Deal_damage (Target (`Damageable (Player_rel.Any, Object_filter.Any)), Const 1)))
      }
  in
  let full_untargeted_storm =
    stays_full
      o_storm
      { (Dsl.Card_def.default ~name:"Storm Test" ~coverage:Full) with
        extra_keywords = [ Storm ]
      ; spell = Resolve (Core (Gain_life (Controller, Const 2)))
      }
  in
  let o_exch = mk_oracle ~name:"Exchange Test" ~types:[ Sorcery ] () in
  let dg_exchange =
    is_downgraded
      o_exch
      { (Dsl.Card_def.default ~name:"Exchange Test" ~coverage:Full) with
        spell =
          Resolve
            (Core
               (Change_control
                  { control = Exchange (`Permanent (Object_filter.Controlled_by You))
                  ; duration = Permanent_indefinite
                  ; on_change = None
                  }))
      }
  in
  let o_perm = mk_oracle ~name:"Static Test" ~types:[ Artifact ] () in
  let dg_enters_opp =
    is_downgraded
      o_perm
      { (Dsl.Card_def.default ~name:"Static Test" ~coverage:Full) with
        statics = [ (Entry Under_opponent_control) ]
      }
  in
  let rej_eff eff =
    Result.is_error
      (Cr_engine.validate_card_def
         ~oracle:o_exch
         { (Dsl.Card_def.default ~name:"Exchange Test" ~coverage:Full) with spell = Resolve eff })
  in
  let rej_static st =
    Result.is_error
      (Cr_engine.validate_card_def
         ~oracle:o_perm
         { (Dsl.Card_def.default ~name:"Static Test" ~coverage:Full) with statics = [ st ] })
  in
  printf
    "full_shock=%b full_bolt_mdfc=%b dg_delve=%b dg_retrace=%b dg_soulbond=%b full_tgt_storm=%b \
     full_untgt_storm=%b dg_exchange=%b dg_enters_opp=%b rej_donate=%b rej_draw=%b rej_urza=%b \
     rej_mirror=%b rej_prevent=%b\n"
    full_shock
    full_bolt_mdfc
    dg_delve
    dg_retrace
    dg_soulbond
    full_targeted_storm
    full_untargeted_storm
    dg_exchange
    dg_enters_opp
    (rej_eff (Special Falcon_give))
    (rej_static (Special Opponent_combat_draw))
    (rej_static (Special Urza_artifacts_tap_for_blue))
    (rej_static (Special Mirror_turn_draw_and_life))
    (rej_static (Special Prevent_damage_and_donate));
  [%expect
    {|
    full_shock=true full_bolt_mdfc=true dg_delve=true dg_retrace=true dg_soulbond=true full_tgt_storm=true full_untgt_storm=true dg_exchange=true dg_enters_opp=true rej_donate=true rej_draw=true rej_urza=true rej_mirror=true rej_prevent=true
    |}]
;;

let%test_unit "Mulligan declarations are public in order and redraws wait for the whole round" =
  let engine =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 9200)
      ~seed:1337
      ~enable_talk:false
      ~opening_mulligans:true
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants engine true;
  let module I = Cr_engine.Inspect in
  let prompt = I.opening_prompt engine in
  let hand seat =
    let view = Cr_engine.project_for_seat engine seat in
    assert (List.is_empty view.privately_revealed_to_me);
    List.map view.my_hand ~f:(fun card -> card.instance_id)
  in
  let turn_starts () =
    List.count (Cr_engine.events engine) ~f:(fun ev ->
      match ev.payload with
      | Turn_started _ -> true
      | _ -> false)
  in
  let check_waiting expected =
    I.check_hidden_info_invariant engine;
    assert (turn_starts () = 0);
    match I.pending_prompt engine, Cr_engine.advance engine with
    | Some (s, a), Needs_decision { seat; prompt = b; _ } ->
      assert (Seat.equal seat expected && Seat.equal seat s);
      assert (Action.Prompt_kind.equal a b)
    | _ -> failwith "Expected a pending opening choice"
  in
  let choose seat indices =
    Cr_engine.apply_action engine seat (Choose_option_indices indices)
    |> Result.ok_or_failwith
  in
  let original = List.map Seat.all ~f:hand in
  List.iter original ~f:(fun h -> assert (List.length h = 7));
  check_waiting Seat_0;
  assert (Option.is_none (prompt Seat_2));
  choose Seat_0 [ 0 ];
  choose Seat_1 [ 1 ];
  check_waiting Seat_2;
  (match prompt Seat_2 with
   | Some (Keep_or_mull { hand_card_ids; mulligans_taken = 0; _ }) ->
     assert (List.equal Ids.Card_instance_id.equal hand_card_ids (hand Seat_2))
   | _ -> failwith "Seat 2 must be able to declare");
  choose Seat_2 [ 1 ];
  [%test_eq: Ids.Card_instance_id.t list list] original (List.map Seat.all ~f:hand);
  [%test_eq: (Seat.t * int * bool) list]
    [ Seat_0, 0, true; Seat_1, 1, false; Seat_2, 1, false; Seat_3, 0, false ]
    (I.mulligan_status engine);
  let events_before = List.length (Cr_engine.events engine) in
  choose Seat_3 [ 0 ];
  let redraws =
    List.filter_map (List.drop (Cr_engine.events engine) events_before) ~f:(fun ev ->
      match ev.payload with Card_drawn { seat; _ } -> Some seat | _ -> None)
  in
  [%test_eq: Seat.t list]
    (List.concat_map [ Seat.Seat_1; Seat_2 ] ~f:(fun s -> List.init 7 ~f:(fun _ -> s)))
    redraws;
  check_waiting Seat_1;
  choose Seat_1 [ 0 ];
  choose Seat_2 [ 1 ];
  let bottom = prompt Seat_2 in
  let chosen =
    match bottom with
    | Some (Bottom { bottom_count = 1; mulligans_taken = 2; hand_card_ids }) ->
      List.nth_exn hand_card_ids 5
    | _ -> failwith "Seat 2 must choose a card to bottom"
  in
  List.iter
    [ Seat.Seat_2, [ -1 ]; Seat_2, [ 7 ]; Seat_2, []; Seat_3, [ 1 ] ]
    ~f:(fun (seat, indices) ->
      assert (Result.is_error (Cr_engine.apply_action engine seat (Choose_option_indices indices))));
  assert (Option.equal I.Opening_prompt.equal bottom (prompt Seat_2));
  check_waiting Seat_2;
  choose Seat_2 [ 5 ];
  let last = List.last_exn (I.library engine Seat_2) in
  assert (Ids.Card_instance_id.equal chosen last.id);
  assert (Card.Visibility.equal last.visibility Hidden_from_all);
  assert (List.length (hand Seat_2) = 6);
  [%test_eq: Ids.Card_instance_id.t list] (List.hd_exn original) (hand Seat_0);
  [%test_eq: Ids.Card_instance_id.t list] (List.last_exn original) (hand Seat_3);
  check_waiting Seat_2;
  choose Seat_2 [ 0 ];
  assert (Option.is_none (I.pending_prompt engine));
  assert (List.is_empty (I.mulligan_status engine));
  assert (turn_starts () = 0);
  assert ((Cr_engine.stats engine).decisions_requested = 8);
  (match Cr_engine.advance engine with
   | Needs_decision { seat = Seat_0; prompt = Priority _; _ } -> ()
   | _ -> failwith "Expected normal priority for Seat 0");
  assert (I.turn engine = 1 && turn_starts () = 1);
  assert (
    Result.is_error
      (Cr_engine.apply_action engine Seat_1 (Pass { standing_yield = None })));
  I.check_hidden_info_invariant engine
;;

let%test_unit "Only remaining seats can have opening choices at a sparse table" =
  let decks =
    List.filter Sample_decks.default_pod ~f:(fun (seat, _) ->
      not (Seat.equal seat Seat_1))
  in
  let engine =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 9204)
      ~seed:1234
      ~enable_talk:false
      ~opening_mulligans:true
      ~decks
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants engine true;
  let module I = Cr_engine.Inspect in
  let choose seat index =
    Cr_engine.apply_action engine seat (Choose_option_indices [ index ])
  in
  assert (Option.is_none (I.opening_prompt engine Seat_1));
  assert (Result.is_error (choose Seat_1 0));
  List.iter [ Seat.Seat_0, 0; Seat_2, 1; Seat_3, 1; Seat_2, 1; Seat_3, 1 ]
    ~f:(fun (seat, i) -> choose seat i |> Result.ok_or_failwith);
  (match I.opening_prompt engine Seat_3 with
   | Some (Bottom { bottom_count = 1; _ }) -> ()
   | _ -> failwith "Expected a pending bottom choice");
  I.set_life engine Seat_3 0;
  I.run_sbas_and_flush_triggers engine;
  assert (Option.is_none (I.opening_prompt engine Seat_3));
  choose Seat_2 0 |> Result.ok_or_failwith;
  (match I.pending_prompt engine with
   | Some (Seat_2, Choose_options _) -> ()
   | _ -> failwith "Expected the first remaining undecided seat");
  choose Seat_2 0 |> Result.ok_or_failwith;
  assert (List.is_empty (I.mulligan_status engine));
  I.check_hidden_info_invariant engine
;;

let%expect_test "Commander London Mulligan (CR 103.4-103.5c): 4-seat free first + tap-order bottoming, 2-seat strict London, invalid/duplicate rejection, and legacy default" =
  let has_turn_started eng =
    List.exists (Cr_engine.events eng) ~f:(fun ev ->
      match ev.payload with
      | Turn_started _ -> true
      | _ -> false)
  in
  let expect_opening_prompt eng expected_seat =
    match Cr_engine.advance eng with
    | Needs_decision { seat; prompt = Choose_options { min_choices; max_choices; options; _ }; _ } ->
      assert (Seat.equal seat expected_seat);
      Cr_engine.Inspect.check_hidden_info_invariant eng;
      (min_choices, max_choices, options), Option.value_exn (Cr_engine.Inspect.opening_prompt eng seat)
    | other ->
      failwithf
        "Expected opening Choose_options for %s, got %s"
        (Seat.to_string expected_seat)
        (Sexp.to_string (Engine_intf.Step_result.sexp_of_t other))
        ()
  in
  (* 1. 4-seat Commander game: free first mulligan, ordered declarations, mulligan #2 -> bottom 1,
        mulligan #3 -> bottom 2 in exact tap order, Turn_started only after all 4 seats keep *)
  let eng4 =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 9201)
      ~seed:1337
      ~max_turns:5
      ~enable_talk:false
      ~opening_mulligans:true
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng4 true;
  let pre_turn_started = has_turn_started eng4 in
  (* Both Seat_0 and Seat_2 take a free mulligan while the others keep. *)
  let (_, _, opts_s0_r1), info_s0_r1 = expect_opening_prompt eng4 Seat_0 in
  let r1_s0_free =
    match info_s0_r1 with
    | Keep_or_mull { mulligans_taken = 0; next_mulligan_free = true; bottom_if_keep = 0; can_mulligan = true; hand_card_ids } ->
      List.length hand_card_ids = 7 && [%equal: string list] opts_s0_r1 [ "Keep"; "Mulligan" ]
    | _ -> false
  in
  Cr_engine.apply_action eng4 Seat_0 (Choose_option_indices [ 1 ]) |> Result.ok_or_failwith;
  Cr_engine.apply_action eng4 Seat_1 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  Cr_engine.apply_action eng4 Seat_2 (Choose_option_indices [ 1 ]) |> Result.ok_or_failwith;
  Cr_engine.apply_action eng4 Seat_3 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  let mid_turn_started = has_turn_started eng4 in
  (* Seat_0 takes mulligan #2 and Seat_2 keeps the free redraw. *)
  let _, info_s0_r2 = expect_opening_prompt eng4 Seat_0 in
  let r2_s0_meta_ok =
    match info_s0_r2 with
    | Keep_or_mull { mulligans_taken = 1; next_mulligan_free = false; bottom_if_keep = 0; can_mulligan = true; hand_card_ids } ->
      List.length hand_card_ids = 7
    | _ -> false
  in
  Cr_engine.apply_action eng4 Seat_0 (Choose_option_indices [ 1 ]) |> Result.ok_or_failwith;
  let info_s2_r2 = Cr_engine.Inspect.opening_prompt eng4 Seat_2 |> Option.value_exn in
  let r2_s2_free_keep_ok =
    match info_s2_r2 with
    | Keep_or_mull { mulligans_taken = 1; next_mulligan_free = false; bottom_if_keep = 0; can_mulligan = true; _ } -> true
    | _ -> false
  in
  Cr_engine.apply_action eng4 Seat_2 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  (* Seat_0 takes mulligan #3, testing multi-card tap-order preservation
     and invalid/duplicate bottom rejection. *)
  let _, info_s0_r3 = expect_opening_prompt eng4 Seat_0 in
  let r3_s0_bottom_1 =
    match info_s0_r3 with
    | Bottom { mulligans_taken = 2; bottom_count = 1; _ } -> true
    | _ -> false
  in
  Cr_engine.apply_action eng4 Seat_0 (Choose_option_indices [ 4 ]) |> Result.ok_or_failwith;
  let _, next = expect_opening_prompt eng4 Seat_0 in
  (match next with
   | Keep_or_mull { bottom_if_keep = 0; hand_card_ids; _ } -> assert (List.length hand_card_ids = 6)
   | _ -> failwith "Expected six cards after bottoming");
  Cr_engine.apply_action eng4 Seat_0 (Choose_option_indices [ 1 ]) |> Result.ok_or_failwith;
  let _, info_s0_r4 = expect_opening_prompt eng4 Seat_0 in
  let r4_s0_bottom_2 =
    match info_s0_r4 with
    | Bottom { mulligans_taken = 3; bottom_count = 2; _ } -> true
    | _ -> false
  in
  let (bot_min, bot_max, _), info_bot = expect_opening_prompt eng4 Seat_0 in
  let bot_hand_ids =
    match info_bot with
    | Bottom { mulligans_taken = 3; bottom_count = 2; hand_card_ids } ->
      assert (bot_min = 2 && bot_max = 2);
      hand_card_ids
    | _ -> failwith "Expected Bottom 2 prompt for Seat_0"
  in
  (* Reject invalid out-of-range, wrong-count, and duplicate bottom indices cleanly *)
  let rej_oob =
    Cr_engine.apply_action eng4 Seat_0 (Choose_option_indices [ 0; 9 ]) |> Result.is_error
  in
  let rej_wrong_len =
    Cr_engine.apply_action eng4 Seat_0 (Choose_option_indices [ 0 ]) |> Result.is_error
  in
  let rej_dup =
    Cr_engine.apply_action eng4 Seat_0 (Choose_option_indices [ 2; 2 ]) |> Result.is_error
  in
  (* Submit tap order [5; 1] (deliberately unsorted) -> tail of library MUST be [id5; id1] *)
  let id_first_tap = List.nth_exn bot_hand_ids 5 in
  let id_second_tap = List.nth_exn bot_hand_ids 1 in
  Cr_engine.apply_action eng4 Seat_0 (Choose_option_indices [ 5; 1 ]) |> Result.ok_or_failwith;
  Cr_engine.apply_action eng4 Seat_0 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  let s0_hand_after_keep = Cr_engine.Inspect.hand eng4 Seat_0 in
  let s0_lib_after_keep = Cr_engine.Inspect.library eng4 Seat_0 in
  let lib_len = List.length s0_lib_after_keep in
  let bottom_two = List.drop s0_lib_after_keep (lib_len - 2) in
  let tap_order_exact =
    match bottom_two with
    | [ a; b ] ->
      Ids.Card_instance_id.equal a.id id_first_tap
      && Ids.Card_instance_id.equal b.id id_second_tap
      && Card.Visibility.equal a.visibility Hidden_from_all
      && Card.Visibility.equal b.visibility Hidden_from_all
    | _ -> false
  in
  (* With all seats kept, advance into Turn 1. *)
  (match Cr_engine.advance eng4 with
   | Needs_decision { prompt = Priority _; _ } -> ()
   | other ->
     failwithf
       "Expected Turn 1 Priority after all seats kept, got %s"
       (Sexp.to_string (Engine_intf.Step_result.sexp_of_t other))
       ());
  let post_turn_started = has_turn_started eng4 in
  let status_cleared = List.is_empty (Cr_engine.Inspect.mulligan_status eng4) in
  let mull_events_ok =
    let evs =
      List.filter_map (Cr_engine.events eng4) ~f:(fun ev ->
        match ev.payload with
        | Mulligan_taken { seat; mulligans_taken; free } ->
          Some (sprintf "M(%s,%d,%b)" (Seat.to_string seat) mulligans_taken free)
        | Opening_hand_kept { seat; hand_size; bottomed } ->
          Some (sprintf "K(%s,%d,%d)" (Seat.to_string seat) hand_size bottomed)
        | _ -> None)
    in
    String.concat ~sep:" " evs
  in
  (* 2. 2-seat game: strict London mulligan (mulligan #1 is NOT free and bottoms 1;
        mulling 7 times reaches can_mulligan = false with only ["Keep"]) *)
  let two_decks = List.take Sample_decks.default_pod 2 in
  let eng2 =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 9202)
      ~seed:2026
      ~max_turns:5
      ~enable_talk:false
      ~opening_mulligans:true
      ~decks:two_decks
      ()
    |> Result.ok_or_failwith
  in
  Cr_engine.set_check_invariants eng2 true;
  let _, p2_s0_r1 = expect_opening_prompt eng2 Seat_0 in
  let strict_no_free =
    match p2_s0_r1 with
    | Keep_or_mull { mulligans_taken = 0; next_mulligan_free = false; bottom_if_keep = 0; can_mulligan = true; _ } -> true
    | _ -> false
  in
  Cr_engine.apply_action eng2 Seat_0 (Choose_option_indices [ 1 ]) |> Result.ok_or_failwith;
  Cr_engine.apply_action eng2 Seat_1 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  let _, p2_s0_r2 = expect_opening_prompt eng2 Seat_0 in
  let strict_m1_bottoms_1 =
    match p2_s0_r2 with
    | Bottom { mulligans_taken = 1; bottom_count = 1; _ } -> true
    | _ -> false
  in
  Cr_engine.apply_action eng2 Seat_0 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  for n = 2 to 7 do
    let _, decision = expect_opening_prompt eng2 Seat_0 in
    (match decision with
     | Keep_or_mull { can_mulligan = true; hand_card_ids; _ } ->
       assert (List.length hand_card_ids = 8 - n)
     | _ -> failwith "Mulligan to zero should remain legal");
    Cr_engine.apply_action eng2 Seat_0 (Choose_option_indices [ 1 ]) |> Result.ok_or_failwith;
    ignore (expect_opening_prompt eng2 Seat_0 : _ * _);
    Cr_engine.apply_action eng2 Seat_0 (Choose_option_indices (List.init n ~f:Fn.id))
    |> Result.ok_or_failwith
  done;
  let (_, _, opts_cap), info_cap = expect_opening_prompt eng2 Seat_0 in
  let strict_cap_at_7 =
    [%equal: string list] opts_cap [ "Keep" ]
    &&
    match info_cap with
    | Keep_or_mull { mulligans_taken = 7; bottom_if_keep = 0; can_mulligan = false; _ } -> true
    | _ -> false
  in
  let rej_mull_at_cap =
    Cr_engine.apply_action eng2 Seat_0 (Choose_option_indices [ 1 ]) |> Result.is_error
  in
  Cr_engine.apply_action eng2 Seat_0 (Choose_option_indices [ 0 ]) |> Result.ok_or_failwith;
  let s0_2p_kept_0 = List.is_empty (Cr_engine.Inspect.hand eng2 Seat_0) in
  (* 3. Legacy default (~opening_mulligans:false vs omitted) is 100% bit-identical *)
  let eng_default =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 9203)
      ~seed:777
      ~max_turns:3
      ~enable_talk:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  let eng_explicit_false =
    Cr_engine.create
      ~game_id:(Ids.Game_id.of_int 9203)
      ~seed:777
      ~max_turns:3
      ~enable_talk:false
      ~opening_mulligans:false
      ~decks:Sample_decks.default_pod
      ()
    |> Result.ok_or_failwith
  in
  let legacy_identical =
    [%equal: Event.t list] (Cr_engine.events eng_default) (Cr_engine.events eng_explicit_false)
    && has_turn_started eng_default
    && List.is_empty (Cr_engine.Inspect.mulligan_status eng_default)
  in
  printf
    "4p: pre=%b mid=%b post=%b r1_free=%b r2_meta=%b r2_s2_free=%b r3_b1=%b r4_b2=%b \
     rej=(%b,%b,%b) hand5=%b tap_exact=%b cleared=%b\n"
    pre_turn_started
    mid_turn_started
    post_turn_started
    r1_s0_free
    r2_s0_meta_ok
    r2_s2_free_keep_ok
    r3_s0_bottom_1
    r4_s0_bottom_2
    rej_oob
    rej_wrong_len
    rej_dup
    (List.length s0_hand_after_keep = 5)
    tap_order_exact
    status_cleared;
  printf "4p_events: %s\n" mull_events_ok;
  printf
    "2p: no_free=%b m1_b1=%b cap7=%b rej_cap=%b kept0=%b legacy_identical=%b\n"
    strict_no_free
    strict_m1_bottoms_1
    strict_cap_at_7
    rej_mull_at_cap
    s0_2p_kept_0
    legacy_identical;
  [%expect
    {|
    4p: pre=false mid=false post=true r1_free=true r2_meta=true r2_s2_free=true r3_b1=true r4_b2=true rej=(true,true,true) hand5=true tap_exact=true cleared=true
    4p_events: M(Seat_0,1,true) K(Seat_1,7,0) M(Seat_2,1,true) K(Seat_3,7,0) M(Seat_0,2,false) K(Seat_2,7,0) M(Seat_0,3,false) K(Seat_0,5,2)
    2p: no_free=true m1_b1=true cap7=true rej_cap=true kept0=true legacy_identical=true
    |}]
;;

let%test_unit "padded raw extra_defs lookup and fallback partner_with cache stay consistent" =
  let raw_def = Dsl.Card_def.default ~name:"My Custom Relic" ~coverage:Full in
  let extra_defs = String.Map.singleton "My Custom Relic" raw_def in
  let padded_oracle =
    mk_oracle
      ~name:"  My Custom Relic  "
      ~mana_cost:(Card.Mana_cost.make ~generic:2 [])
      ~types:[ Artifact ]
      ()
  in
  assert (Option.is_some (Dsl.lookup_by_name ~extra_defs "  My Custom Relic  "));
  assert (Dsl.has_compiled ~extra_defs "  My Custom Relic  ");
  assert (
    match Dsl.resolve ~extra_defs padded_oracle with
    | Compiled _ -> true
    | Builtin _ | Fallback _ -> false);
  let looked_up = Dsl.lookup ~extra_defs padded_oracle in
  [%test_eq: string] "My Custom Relic" looked_up.name;
  (* Fallback partner_with lookup with empty text, padded name, reminder text, and text updates *)
  let frodo_empty =
    { (mk_oracle
         ~name:"  Frodo, Adventurous Hobbit  "
         ~mana_cost:(Card.Mana_cost.make ~generic:1 [ W ])
         ~types:[ Creature ]
         ~is_legendary:true
         ())
      with
      oracle_text = "   "
    }
  in
  let frodo_def = Dsl.lookup frodo_empty in
  assert (not (List.is_empty frodo_def.triggers));
  (* Same name with explicit non-partner oracle_text must NOT return stale cached partner trigger *)
  let frodo_non_partner = { frodo_empty with oracle_text = "Flying (This creature can't be blocked.)" } in
  let frodo_non_partner_def = Dsl.lookup frodo_non_partner in
  assert (List.is_empty frodo_non_partner_def.triggers);
  (* Text mentioning Partner with only inside reminder text must not create a trigger *)
  let reminder_only =
    { (mk_oracle
         ~name:"Reminder Only Relic"
         ~mana_cost:(Card.Mana_cost.make ~generic:1 [])
         ~types:[ Artifact ]
         ())
      with
      oracle_text = "Vigilance (Not Partner with anything)"
    }
  in
  assert (List.is_empty (Dsl.lookup reminder_only).triggers);
  (* Same name and same oracle_text with different effect_spec must not return stale cached def *)
  let spec_a =
    mk_oracle
      ~name:"Cache Spec Discriminator"
      ~mana_cost:(Card.Mana_cost.make ~generic:2 [ U ])
      ~types:[ Sorcery ]
      ~effect_spec:Vanilla_creature
      ()
  in
  let spec_b = { spec_a with effect_spec = Draw_cards 2 } in
  let def_a = Dsl.lookup spec_a in
  let def_b = Dsl.lookup spec_b in
  assert (
    match def_a.spell with
    | Resolve (Core Nop) -> true
    | _ -> false);
  assert (
    match def_b.spell with
    | Resolve (Core (Draw (Controller, Const 2))) -> true
    | _ -> false)
;;
;;

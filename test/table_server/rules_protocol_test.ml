open! Core
open Quadrille_table
open Quadrille_table_server
module P_seat = Quadrille_protocol.Seat
module P_ids = Quadrille_protocol.Ids
module P_card = Quadrille_protocol.Card
module P_action = Quadrille_protocol.Action
module P_event = Quadrille_protocol.Event
module P_phase = Quadrille_protocol.Phase
module P_talk = Quadrille_protocol.Table_talk

let%expect_test "Rules protocol JSON round-trips and TypeScript wire format compatibility" =
  let state_view : Protocol.Rules_state_view.t =
    { mode = Protocol.Rules_mode.Rules_enforced
    ; phase = Protocol.Rules_game_phase.Active
    ; seats_readiness =
        [ { seat = 0
          ; name = "bitznbrewz"
          ; is_bot = false
          ; deck_name = Some "Ghyrson Starn Pingers"
          ; commander_name = Some "Ghyrson Starn, Kelermorph"
          ; deck_valid = true
          ; deck_error = None
          ; coverage = None
          }
        ; { seat = 1
          ; name = "Bot 1"
          ; is_bot = true
          ; deck_name = None
          ; commander_name = None
          ; deck_valid = false
          ; deck_error = Some "No deck loaded"
          ; coverage = None
          }
        ]
    ; can_start = false
    ; start_blocker = Some "Waiting for seat 2 deck"
    ; awaiting_seat = Some 0
    ; pending_prompt =
        Some
          (Protocol.Rules_prompt.of_protocol
             (P_action.Prompt_kind.Priority
                [ P_action.Legal_choice.Pass
                ; P_action.Legal_choice.Play_land
                    { card_id = P_ids.Card_instance_id.of_int 11; card_name = "Island" }
                ; P_action.Legal_choice.Cast_spell
                    { card_id = P_ids.Card_instance_id.of_int 12
                    ; card_name = "Playful Shove"
                    ; from_command_zone = false
                    ; effective_mana_value = 2
                    ; target = Some (P_action.Target.Player P_seat.Seat_1)
                    }
                ]))
    ; playable_card_ids = [ 11; 12 ]
    ; my_standing_yield = Some Protocol.Rules_standing_yield.Wake_on_high_leverage
    ; my_hold_priority = false
    ; players_meta =
        [ { seat = 0
          ; alive = true
          ; open_mana_sources = 3
          ; mana_pool = [ "R", 1; "U", 1 ]
          ; standing_yield = Some Protocol.Rules_standing_yield.Wake_on_high_leverage
          ; hold_priority = false
          }
        ]
    ; combat =
        { attackers = [ { attacker = 21; defender = 1 } ]
        ; blockers = [ { blocker = 31; attacker = 21 } ]
        }
    ; auto_passes_compressed = 7
    ; mulligan_status =
        [ { seat = 0; mulligans_taken = 0; kept = false }
        ; { seat = 1; mulligans_taken = 1; kept = true }
        ]
    ; recovery_notice = None
    }
  in
  let server_msg = Protocol.Server_msg.Rules_state state_view in
  let encoded = Protocol.encode_server_msg server_msg in
  let decoded = Protocol.decode_server_msg encoded |> Or_error.ok_exn in
  assert (Protocol.Server_msg.equal server_msg decoded);
  let keys_of = function
    | `Assoc fields -> List.map fields ~f:fst |> String.concat ~sep:", "
    | _ -> "<not assoc>"
  in
  let rules_state_payload =
    match Yojson.Safe.from_string encoded with
    | `List [ `String "Rules_state"; (`Assoc _ as payload) ] -> payload
    | _ -> failwith "unexpected Server_msg.Rules_state shape"
  in
  printf "Rules_state keys: %s\n" (keys_of rules_state_payload);
  (* Also check Finished phase and other Rules_prompt variants *)
  let other_prompts =
    [ Protocol.Rules_prompt.of_protocol
        (P_action.Prompt_kind.Declare_attackers
           { eligible_attackers = [ P_ids.Card_instance_id.of_int 21 ]
           ; legal_defenders = [ P_seat.Seat_1; P_seat.Seat_2 ]
           })
    ; Protocol.Rules_prompt.of_protocol
        (P_action.Prompt_kind.Declare_blockers
           { incoming_attackers = [ P_ids.Card_instance_id.of_int 21 ]
           ; eligible_blockers = [ P_ids.Card_instance_id.of_int 31 ]
           })
    ; Protocol.Rules_prompt.of_protocol
        (P_action.Prompt_kind.Choose_options
           { header = "Choose a mode"
           ; min_choices = 1
           ; max_choices = 1
           ; options = [ "Draw a card"; "Deal 2 damage" ]
           })
    ; Protocol.Rules_prompt.Opening_hand
        { stage = Protocol.Opening_hand_stage.Decide
        ; mulligans_taken = 0
        ; next_mulligan_free = true
        ; can_mulligan = true
        ; bottom_count = 0
        ; hand_card_ids = [ 11; 12; 13; 14; 15; 16; 17 ]
        }
    ; Protocol.Rules_prompt.Opening_hand
        { stage = Protocol.Opening_hand_stage.Bottom
        ; mulligans_taken = 2
        ; next_mulligan_free = false
        ; can_mulligan = false
        ; bottom_count = 1
        ; hand_card_ids = [ 11; 12; 13; 14; 15; 16; 17 ]
        }
    ]
  in
  List.iter other_prompts ~f:(fun p ->
    let s = Protocol.Rules_prompt.yojson_of_t p |> Yojson.Safe.to_string in
    let p' = Yojson.Safe.from_string s |> Protocol.Rules_prompt.t_of_yojson in
    assert (Protocol.Rules_prompt.equal p p'));
  let finished_phase =
    Protocol.Rules_game_phase.Finished { winner = Some 0; reason = "Last player standing" }
  in
  assert (
    Protocol.Rules_game_phase.equal
      finished_phase
      (Protocol.Rules_game_phase.yojson_of_t finished_phase
       |> Protocol.Rules_game_phase.t_of_yojson));
  (* Check all new Client_msg variants round-trip *)
  let client_msgs =
    [ Protocol.Client_msg.Set_rules_mode
        { seq = 1; mode = Protocol.Rules_mode.Rules_enforced }
    ; Protocol.Client_msg.Load_preset_deck { seq = 2; preset_id = "sample_0_ghyrson" }
    ; Protocol.Client_msg.Fill_bots_and_start_rules
        { seq = 3; engine = Protocol.Bot_engine.Heuristic }
    ; Protocol.Client_msg.Start_rules_game { seq = 4; seed = Some 1337 }
    ; Protocol.Client_msg.Start_rules_game { seq = 5; seed = None }
    ; Protocol.Client_msg.Rules_action
        { seq = 6; action = Protocol.Rules_action.Pass { standing_yield = None } }
    ; Protocol.Client_msg.Rules_action
        { seq = 7
        ; action =
            Protocol.Rules_action.Pass
              { standing_yield = Some Protocol.Rules_standing_yield.Until_my_turn }
        }
    ; Protocol.Client_msg.Rules_action
        { seq = 8; action = Protocol.Rules_action.Choose_legal_index { index = 2 } }
    ; Protocol.Client_msg.Rules_action
        { seq = 9
        ; action =
            Protocol.Rules_action.Declare_attackers
              { assignments = [ { attacker = 21; defender = 1 } ] }
        }
    ; Protocol.Client_msg.Rules_action
        { seq = 10
        ; action =
            Protocol.Rules_action.Declare_blockers
              { assignments = [ { blocker = 31; attacker = 21 } ] }
        }
    ; Protocol.Client_msg.Rules_action
        { seq = 11; action = Protocol.Rules_action.Choose_option_indices { indices = [ 0 ] } }
    ; Protocol.Client_msg.Set_rules_standing_yield
        { seq = 12; standing_yield = Some Protocol.Rules_standing_yield.Until_combat }
    ; Protocol.Client_msg.Set_rules_standing_yield { seq = 13; standing_yield = None }
    ; Protocol.Client_msg.Set_rules_hold_priority { seq = 14; hold_priority = true }
    ]
  in
  List.iter client_msgs ~f:(fun msg ->
    let s = Protocol.encode_client_msg msg in
    let decoded = Protocol.decode_client_msg s |> Or_error.ok_exn in
    assert (Protocol.Client_msg.equal msg decoded));
  (* Verify TypeScript wire payloads with BOTH omitted optional keys and explicit JSON null *)
  let ts_wire_payloads =
    [ {|["Hello",{"room":"pod1","name":"Alice"}]|}
    ; {|["Set_rules_mode",{"seq":1,"mode":["Rules_enforced"]}]|}
    ; {|["Start_rules_game",{"seq":2}]|}
    ; {|["Start_rules_game",{"seq":3,"seed":null}]|}
    ; {|["Start_rules_game",{"seq":4,"seed":42}]|}
    ; {|["Rules_action",{"seq":5,"action":["Pass",{}]}]|}
    ; {|["Rules_action",{"seq":6,"action":["Pass",{"standing_yield":null}]}]|}
    ; {|["Rules_action",{"seq":7,"action":["Pass",{"standing_yield":["Until_my_turn"]}]}]|}
    ; {|["Set_rules_standing_yield",{"seq":8}]|}
    ; {|["Set_rules_standing_yield",{"seq":9,"standing_yield":null}]|}
    ; {|["Set_rules_standing_yield",{"seq":10,"standing_yield":["Wake_on_high_leverage"]}]|}
    ; {|["Set_rules_hold_priority",{"seq":11,"hold_priority":true}]|}
    ; {|["Set_max_seats",{"seq":12,"max_seats":2}]|}
    ]
  in
  List.iter ts_wire_payloads ~f:(fun raw ->
    let decoded = Protocol.decode_client_msg raw |> Or_error.ok_exn in
    printf "OK: %s\n" (Sexp.to_string (Protocol.Client_msg.sexp_of_t decoded)));
  (* Verify protocol conversion helpers *)
  List.iter
    [ Protocol.Rules_standing_yield.Until_my_turn
    ; Until_combat
    ; Wake_on_high_leverage
    ]
    ~f:(fun sy ->
      assert (
        Protocol.Rules_standing_yield.equal
          sy
          (Protocol.Rules_standing_yield.of_protocol
             (Protocol.Rules_standing_yield.to_protocol sy))));
  List.iter
    [ Protocol.Rules_target.Player 2; Permanent 55; Stack_item 9 ]
    ~f:(fun tgt ->
      assert (
        Protocol.Rules_target.equal
          tgt
          (Protocol.Rules_target.of_protocol (Protocol.Rules_target.to_protocol tgt))));
  assert (Option.is_none (Protocol.Rules_target.to_protocol_opt (Player 7)));
  let attack_proto =
    Protocol.Rules_action.to_protocol
      (Declare_attackers { assignments = [ { attacker = 21; defender = 1 } ] })
  in
  assert (
    P_action.equal
      attack_proto
      (P_action.Declare_attackers
         [ { attacker = P_ids.Card_instance_id.of_int 21; defender = P_seat.Seat_1 } ]));
  assert (
    Result.is_error
      (Protocol.Rules_action.to_protocol_or_error
         (Declare_attackers { assignments = [ { attacker = 21; defender = 9 } ] })));
  [%expect
    {|
    Rules_state keys: mode, phase, seats_readiness, can_start, start_blocker, awaiting_seat, pending_prompt, playable_card_ids, my_standing_yield, my_hold_priority, players_meta, combat, auto_passes_compressed, mulligan_status, recovery_notice
    OK: (Hello(room pod1)(name Alice)(token())(max_seats())(as_spectator()))
    OK: (Set_rules_mode(seq 1)(mode Rules_enforced))
    OK: (Start_rules_game(seq 2)(seed()))
    OK: (Start_rules_game(seq 3)(seed()))
    OK: (Start_rules_game(seq 4)(seed(42)))
    OK: (Rules_action(seq 5)(action(Pass(standing_yield()))))
    OK: (Rules_action(seq 6)(action(Pass(standing_yield()))))
    OK: (Rules_action(seq 7)(action(Pass(standing_yield(Until_my_turn)))))
    OK: (Set_rules_standing_yield(seq 8)(standing_yield()))
    OK: (Set_rules_standing_yield(seq 9)(standing_yield()))
    OK: (Set_rules_standing_yield(seq 10)(standing_yield(Wake_on_high_leverage)))
    OK: (Set_rules_hold_priority(seq 11)(hold_priority true))
    OK: (Set_max_seats(seq 12)(max_seats 2))
    |}]
;;

let%expect_test "Rules_deck.of_card_refs validates commander legality and builds art catalog" =
  let ghyrson =
    Card_ref.simple
      ~scryfall_id:"scry-ghyrson"
      ~image_uri:"https://img.example/ghyrson.jpg"
      ~type_line:"Legendary Creature — Tyranid Human"
      ~mana_cost:"{1}{U}{R}"
      ~oracle_text:"Ward {2}. Whenever another source you control deals exactly 1 damage to a permanent or player, Ghyrson Starn deals 2 damage to that permanent or player."
      ~power:"3"
      ~toughness:"2"
      ~cmc:3
      ~is_land:false
      ~is_permanent:true
      "Ghyrson Starn, Kelermorph"
  in
  let island =
    Card_ref.simple
      ~scryfall_id:"scry-island"
      ~image_uri:"https://img.example/island.jpg"
      ~type_line:"Basic Land — Island"
      ~oracle_text:"({T}: Add {U}.)"
      ~is_land:true
      ~is_permanent:true
      "Island"
  in
  let mountain =
    Card_ref.simple
      ~type_line:"Basic Land — Mountain"
      ~oracle_text:"({T}: Add {R}.)"
      ~is_land:true
      ~is_permanent:true
      "Mountain"
  in
  let playful_shove =
    Card_ref.simple
      ~scryfall_id:"scry-shove"
      ~image_uri:"https://img.example/playful_shove.jpg"
      ~type_line:"Sorcery"
      ~mana_cost:"{1}{R}"
      ~oracle_text:"Playful Shove deals 1 damage to any target. Draw a card."
      ~cmc:2
      ~is_land:false
      ~is_permanent:false
      "Playful Shove"
  in
  let forest =
    Card_ref.simple
      ~type_line:"Basic Land — Forest"
      ~oracle_text:"({T}: Add {G}.)"
      ~is_land:true
      ~is_permanent:true
      "Forest"
  in
  let bear =
    Card_ref.simple
      ~type_line:"Creature — Bear"
      ~mana_cost:"{1}{G}"
      ~power:"2"
      ~toughness:"2"
      ~cmc:2
      ~is_land:false
      ~is_permanent:true
      "Grizzly Bears"
  in
  (* Valid UR deck *)
  let prepared =
    Rules_deck.of_card_refs
      ~name:"Ghyrson Pingers"
      ~commanders:[ ghyrson ]
      ~mainboard:[ island; mountain; playful_shove ]
      ()
    |> Result.ok_or_failwith
  in
  printf
    "valid deck=%s commander=%s mainboard=%d\n"
    prepared.deck_name
    prepared.commander_name
    (List.length prepared.deck.mainboard);
  let looked_up =
    Rules_deck.lookup_card_ref ~art_by_name:prepared.card_art prepared.deck.commander
  in
  printf
    "looked_up scryfall_id=%s\n"
    (Option.value looked_up.scryfall_id ~default:"none");
  (* Token fallback when absent from art_by_name *)
  let token_oracle : P_card.Oracle_card.t =
    { name = "Goblin Token"
    ; mana_cost = P_card.Mana_cost.zero
    ; types = [ Creature ]
    ; is_legendary = false
    ; color_identity = [ R ]
    ; oracle_text = ""
    ; power = Some 1
    ; toughness = Some 1
    ; keywords = []
    ; effect_spec = Vanilla_creature
    }
  in
  let token_ref = Rules_deck.lookup_card_ref ~art_by_name:prepared.card_art token_oracle in
  printf
    "token name=%s is_token=%b pt=%s/%s\n"
    token_ref.name
    token_ref.is_token
    (Option.value token_ref.power ~default:"?")
    (Option.value token_ref.toughness ~default:"?");
  (* Missing commander rejected *)
  let no_cmd =
    Rules_deck.of_card_refs ~name:"No Cmd" ~commanders:[] ~mainboard:[ island ] ()
  in
  printf "no_cmd=%s\n" (match no_cmd with Error e -> e | Ok _ -> "unexpected ok");
  (* Non-legendary commander rejected *)
  let non_leg =
    Rules_deck.of_card_refs ~name:"Bear Cmd" ~commanders:[ bear ] ~mainboard:[ forest ] ()
  in
  printf "non_leg=%s\n" (match non_leg with Error e -> e | Ok _ -> "unexpected ok");
  (* Off-color card rejected *)
  let off_color =
    Rules_deck.of_card_refs
      ~name:"Bad Colors"
      ~commanders:[ ghyrson ]
      ~mainboard:[ island; forest ]
      ()
  in
  printf "off_color=%s\n" (match off_color with Error e -> e | Ok _ -> "unexpected ok");
  [%expect
    {|
    valid deck=Ghyrson Pingers commander=Ghyrson Starn, Kelermorph mainboard=3
    looked_up scryfall_id=scry-ghyrson
    token name=Goblin Token is_token=true pt=1/1
    no_cmd=Deck must specify a commander
    non_leg=Commander Grizzly Bears must be a legendary creature
    off_color=Forest violates color identity (G)
    |}]
;;

let%expect_test "Rules_deck.of_preset preserves Pod_deck exactly and attaches Scryfall art" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let tmp_dir = Filename_unix.temp_dir "rules_deck_test" "" in
    let _seat, sample_deck = List.hd_exn Quadrille_rules.Sample_decks.default_pod in
    let preset : Bot_decks.Preset.t =
      { id = "sample_test"
      ; name = sample_deck.name
      ; commander = sample_deck.commander.name
      ; source_label = "test"
      ; primer = sample_deck.primer
      ; kind = `Pod_deck sample_deck
      }
    in
    let custom_resolver names =
      let map =
        List.fold names ~init:String.Map.empty ~f:(fun acc name ->
          let key = String.lowercase (String.strip name) in
          let card =
            Card_ref.simple
              ~scryfall_id:("scry-" ^ key)
              ~image_uri:("https://img.example/" ^ key ^ ".jpg")
              name
          in
          Map.set acc ~key ~data:card)
      in
      return (map, [])
    in
    let scryfall = Scryfall.create ~cache_dir:tmp_dir ~custom_resolver () in
    let%bind prepared =
      Rules_deck.of_preset ~scryfall preset >>| Result.ok_or_failwith
    in
    (* Zero lossy round-trip: exact Quadrille_rules.Deck.t preserved *)
    assert (Quadrille_rules.Deck.equal sample_deck prepared.deck);
    let cmd_ref =
      Rules_deck.lookup_card_ref ~art_by_name:prepared.card_art prepared.deck.commander
    in
    (* This resolver returns both Valen and Augustin. The exact hit must win. *)
    assert (Option.equal String.equal cmd_ref.scryfall_id (Some "scry-grand arbiter valen"));
    printf
      "pod_preset exact=%b has_art=%b cmd=%s\n"
      (Quadrille_rules.Deck.equal sample_deck prepared.deck)
      (Option.is_some cmd_ref.scryfall_id)
      prepared.commander_name;
    (* Text_deck preset also converts cleanly *)
    let text_resolver _names =
      let ghyrson =
        Card_ref.simple
          ~scryfall_id:"scry-ghyrson"
          ~image_uri:"https://img.example/ghyrson.jpg"
          ~type_line:"Legendary Creature — Tyranid Human"
          ~mana_cost:"{1}{U}{R}"
          ~power:"3"
          ~toughness:"2"
          ~cmc:3
          ~is_permanent:true
          "Ghyrson Starn, Kelermorph"
      in
      let island =
        Card_ref.simple
          ~type_line:"Basic Land — Island"
          ~is_land:true
          ~is_permanent:true
          "Island"
      in
      let map =
        String.Map.of_alist_exn
          [ "ghyrson starn, kelermorph", ghyrson; "island", island ]
      in
      return (map, [])
    in
    let text_scryfall =
      Scryfall.create ~cache_dir:tmp_dir ~custom_resolver:text_resolver ()
    in
    let text_preset : Bot_decks.Preset.t =
      { id = "text_test"
      ; name = "Ghyrson Text"
      ; commander = "Ghyrson Starn, Kelermorph"
      ; source_label = "decks/ghyrson.txt"
      ; primer = "Pingers."
      ; kind = `Text_deck "Commander\n1 Ghyrson Starn, Kelermorph\n\nDeck\n2 Island\n"
      }
    in
    let%map text_prepared =
      Rules_deck.of_preset ~scryfall:text_scryfall text_preset >>| Result.ok_or_failwith
    in
    printf
      "text_preset name=%s cmd=%s mainboard=%d\n"
      text_prepared.deck_name
      text_prepared.commander_name
      (List.length text_prepared.deck.mainboard));
  [%expect
    {|
    pod_preset exact=true has_art=true cmd=Grand Arbiter Valen
    text_preset name=Ghyrson Text cmd=Ghyrson Starn, Kelermorph mainboard=2
    |}]
;;

let scryfall_miss name = sprintf "Card not found on Scryfall (using plain text): %s" name

let%expect_test "sample presets use real artwork without borrowing the source card's rules" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let cache_dir = Filename_unix.temp_dir "sample_art" "" in
    (* The exact names returned by Scryfall for the four samples and their art
       sources. Keep this independent of the production alias table. *)
    let real_names =
      String.Set.of_list
        [ "Arcane Signet"; "Assassin's Trophy"; "Aurelia, the Warleader"; "Beast Within"
        ; "Boros Swiftblade"; "Charging Monstrosaur"; "Cloudblazer"; "Counterspell"
        ; "Damnation"; "Divination"; "Forest"; "Ghalta, Primal Hunger"
        ; "Gisela, Blade of Goldnight"; "Grand Arbiter Augustin IV"; "Grave Titan"
        ; "Gray Merchant of Asphodel"; "Gruul Signet"; "Gruul Spellbreaker"
        ; "Hallowed Fountain"; "Harmonize"; "Heroic Charge"; "Inferno Titan"; "Island"
        ; "Kalonian Hydra"; "Lightning Helix"; "Meren of Clan Nel Toth"; "Mind Stone"
        ; "Mountain"; "Overgrown Tomb"; "Overrun"; "Path to Exile"; "Plains"
        ; "Questing Beast"; "Ravenous Chupacabra"; "Revitalize"; "Sacred Foundry"
        ; "Serra Angel"; "Sign in Blood"; "Skyknight Vanguard"; "Sol Ring"
        ; "Sphinx of Foresight"; "Stomping Ground"; "Sun Titan"; "Supreme Verdict"
        ; "Swamp"; "Swords to Plowshares"; "Xenagos, God of Revels"
        ]
    in
    let batches = ref 0 in
    let requested = ref String.Set.empty in
    let custom_resolver names =
      incr batches;
      requested := String.Set.of_list names;
      let hits, misses = List.partition_tf names ~f:(Set.mem real_names) in
      let cards =
        List.map hits ~f:(fun name ->
          (* Distinct image values and deliberately conflicting metadata. *)
          ( name
          , Card_ref.simple
              ~scryfall_id:name
              ~image_uri:("normal/" ^ name)
              ~image_uri_small:("small/" ^ name)
              ~image_uri_large:("large/" ^ name)
              ~art_crop_uri:("crop/" ^ name)
              ~type_line:"Legendary Creature — Advisor"
              ~mana_cost:"{9}"
              ~oracle_text:"Spells your opponents cast cost {1} more to cast."
              ~power:"9"
              ~toughness:"9"
              ~cmc:9
              ~is_land:true
              ~is_permanent:false
              name ))
        |> String.Map.of_alist_exn
      in
      return (cards, List.map misses ~f:scryfall_miss)
    in
    let scryfall = Scryfall.create ~cache_dir ~custom_resolver () in
    let presets = Bot_decks.load_presets ~repo_root:cache_dir () in
    let seen = String.Hash_set.create () in
    let%map () =
      Deferred.List.iter ~how:`Sequential presets ~f:(fun preset ->
        let deck =
          match preset.kind with
          | `Pod_deck deck -> deck
          | `Text_deck _ -> failwith "expected built-in samples only"
        in
        let%bind commanders, mainboard, warnings =
          Bot_decks.resolve_preset ~scryfall preset >>| Or_error.ok_exn
        in
        assert (List.is_empty warnings);
        let%map prepared = Rules_deck.of_preset ~scryfall preset >>| Result.ok_or_failwith in
        assert (Quadrille_rules.Deck.equal deck prepared.deck);
        List.iter2_exn
          (deck.commander :: deck.mainboard)
          (commanders @ mainboard)
          ~f:(fun oracle manual ->
            let rules = Rules_deck.lookup_card_ref ~art_by_name:prepared.card_art oracle in
            assert (Set.mem !requested oracle.name);
            assert (Card_ref.equal manual rules);
            let source = Option.value_exn manual.scryfall_id in
            assert (List.length manual.faces = 1);
            let face = List.hd_exn manual.faces in
            assert (String.equal (Option.value_exn face.image_uri) ("normal/" ^ source));
            assert (String.equal (Option.value_exn face.image_uri_small) ("small/" ^ source));
            assert (String.equal (Option.value_exn face.image_uri_large) ("large/" ^ source));
            assert (String.equal (Option.value_exn face.art_crop_uri) ("crop/" ^ source));
            if Set.mem real_names oracle.name
            then assert (String.equal source oracle.name)
            else (
              let plain_face =
                { face with
                  image_uri = None
                ; image_uri_small = None
                ; image_uri_large = None
                ; art_crop_uri = None
                }
              in
              let plain = { manual with scryfall_id = None; faces = [ plain_face ] } in
              assert (Card_ref.equal plain (Bot_decks.oracle_card_to_card_ref oracle));
              match Hash_set.strict_add seen oracle.name with
              | Duplicate -> ()
              | Ok -> printf "%s -> %s\n" oracle.name source)))
    in
    printf "%d decks, %d batches across both modes\n" (List.length presets) !batches);
  [%expect
    {|
    Grand Arbiter Valen -> Grand Arbiter Augustin IV
    Sun Titan Sentinel -> Sun Titan
    Aurelia, Warblade -> Aurelia, the Warleader
    Gisela's Vanguard -> Gisela, Blade of Goldnight
    Inferno Pursuer -> Inferno Titan
    Meren of the Rot -> Meren of Clan Nel Toth
    Questing Viper -> Questing Beast
    Gray Merchant -> Gray Merchant of Asphodel
    Xenagos's Champion -> Xenagos, God of Revels
    Ruric's Hydra -> Kalonian Hydra
    Ghalta's Herald -> Ghalta, Primal Hunger
    4 decks, 8 batches across both modes
    |}]
;;

let%expect_test "misses report only the original name and preserve other resolver warnings" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let cache_dir = Filename_unix.temp_dir "sample_art_offline" "" in
    let custom_resolver names =
      return (String.Map.empty, "offline" :: List.map names ~f:scryfall_miss)
    in
    let scryfall = Scryfall.create ~cache_dir ~custom_resolver () in
    let preset = List.hd_exn (Bot_decks.load_presets ~repo_root:cache_dir ()) in
    let deck = { Quadrille_rules.Sample_decks.azorius_control with mainboard = [] } in
    let%map commanders, _, warnings =
      Bot_decks.resolve_preset ~scryfall { preset with kind = `Pod_deck deck }
      >>| Or_error.ok_exn
    in
    assert (
      Card_ref.equal
        (List.hd_exn commanders)
        (Bot_decks.oracle_card_to_card_ref deck.commander));
    List.iter warnings ~f:print_endline);
  [%expect
    {|
    offline
    Card not found on Scryfall (using plain text): Grand Arbiter Valen
    |}]
;;

let%expect_test "Rules_log.event_to_log_entry formats events cleanly and preserves hidden info" =
  let seat_names = function
    | P_seat.Seat_0 -> "bitznbrewz"
    | P_seat.Seat_1 -> "Ghyrson Starn"
    | P_seat.Seat_2 -> "Atraxa"
    | P_seat.Seat_3 -> "Najeela"
  in
  let object_name id =
    match P_ids.Card_instance_id.to_int id with
    | 101 -> Some "Goblin Token"
    | 102 -> Some "Rimrock Knight"
    | 201 -> Some "Wall of Omens"
    | _ -> None
  in
  let mk seq payload : P_event.t =
    { seq = P_ids.Event_seq.of_int seq; turn = 3; payload }
  in
  (* 1. Noisy internal events are skipped *)
  let skipped_auto =
    Rules_log.event_to_log_entry
      ~id:1
      ~seat_names
      ~object_name
      (mk
         1
         (Auto_pass_compressed
            { seat = Seat_0; phase = Precombat_main; reason = "no_legal_non_pass_actions" }))
  in
  let skipped_dec =
    Rules_log.event_to_log_entry
      ~id:2
      ~seat_names
      ~object_name
      (mk
         2
         (Decision_recorded
            { seat = Seat_1
            ; decision_id = P_ids.Decision_id.of_int 1
            ; tier_label = "T1"
            ; num_choices = 3
            ; action_summary = "Pass"
            ; source = Heuristic
            ; finish_reason = None
            ; latency_ms = 1.0
            ; prompt_tokens = 0
            ; cached_tokens = 0
            ; completion_tokens = 0
            ; reasoning_tokens = 0
            }))
  in
  printf
    "skipped auto=%b decision=%b\n"
    (Option.is_none skipped_auto)
    (Option.is_none skipped_dec);
  (* 2. Card_drawn hidden-info privacy check *)
  let draw_entry =
    Rules_log.event_to_log_entry
      ~id:3
      ~seat_names
      ~object_name
      (mk 3 (Card_drawn { seat = Seat_1; card_name_private = "Playful Shove" }))
    |> Option.value_exn
  in
  printf
    "draw(self)=%s\n"
    (Log_entry.for_viewer draw_entry (Viewer.Seat 1)).text;
  printf
    "draw(other)=%s\n"
    (Log_entry.for_viewer draw_entry (Viewer.Seat 0)).text;
  printf
    "draw(spectator)=%s\n"
    (Log_entry.for_viewer draw_entry Viewer.Spectator).text;
  (* 3. Playful Shove cast + resolve + life change *)
  let sample_events =
    [ mk 4 (Turn_started { turn = 3; active = Seat_1 })
    ; mk 5 (Phase_changed { turn = 3; active = Seat_1; phase = Precombat_main })
    ; mk
        6
        (Land_played
           { seat = Seat_1
           ; card_id = P_ids.Card_instance_id.of_int 50
           ; card_name = "Mountain"
           })
    ; mk
        7
        (Spell_cast
           { seat = Seat_1
           ; stack_id = P_ids.Stack_item_id.of_int 1
           ; card_name = "Playful Shove"
           ; from_command_zone = false
           ; target = Some (Player Seat_0)
           })
    ; mk
        8
        (Stack_resolved
           { stack_id = P_ids.Stack_item_id.of_int 1
           ; card_name = "Playful Shove"
           ; controller = Seat_1
           ; effect_summary = "Dealt 1 damage to Seat_0 and drew a card"
           ; deeds = []
           })
    ; mk
        9
        (Life_changed
           { seat = Seat_0
           ; old_life = 40
           ; new_life = 39
           ; reason = "Playful Shove"
           ; cause =
               Noncombat_damage
                 { actor = Seat_1
                 ; source_name = "Playful Shove"
                 ; stack_id = Some (P_ids.Stack_item_id.of_int 1)
                 }
           })
    ; mk
        10
        (Life_changed
           { seat = Seat_0
           ; old_life = 39
           ; new_life = 41
           ; reason = "Food Token"
           ; cause = Life_gain
           })
    ; mk
        11
        (Spell_cast
           { seat = Seat_1
           ; stack_id = P_ids.Stack_item_id.of_int 2
           ; card_name = "Ghyrson Starn, Kelermorph"
           ; from_command_zone = true
           ; target = None
           })
    ; mk
        12
        (Stack_countered
           { stack_id = P_ids.Stack_item_id.of_int 2
           ; card_name = "Ghyrson Starn, Kelermorph"
           ; countered_by = Seat_2
           })
    ; mk
        13
        (Combat_declared
           { attacker_seat = Seat_1
           ; attacks =
               [ { attacker = P_ids.Card_instance_id.of_int 101; defender = Seat_0 }
               ; { attacker = P_ids.Card_instance_id.of_int 102; defender = Seat_0 }
               ]
           })
    ; mk
        14
        (Blockers_declared
           { defender_seat = Seat_0
           ; blocks =
               [ { blocker = P_ids.Card_instance_id.of_int 201
                 ; attacker = P_ids.Card_instance_id.of_int 101
                 }
               ]
           })
    ; mk
        15
        (Permanent_destroyed
           { card_id = P_ids.Card_instance_id.of_int 101
           ; card_name = "Ghyrson Starn, Kelermorph"
           ; owner = Seat_1
           ; returned_to_command_zone = true
           ; cause = Combat_or_sba
           })
    ; mk
        16
        (Talk_spoken
           { utterance =
               { seq = P_ids.Event_seq.of_int 16
               ; turn = 3
               ; speaker = Seat_1
               ; trigger = Start_of_turn { active = Seat_1 }
               ; text = "Just a friendly ping!"
               }
           ; private_plan_audit = Some "SECRET: kill Seat_0 next turn"
           })
    ; mk 17 (Player_eliminated { seat = Seat_3; reason = Zero_life })
    ; mk 18 (Game_ended { outcome = Winner Seat_1 })
    ; mk 19 (Mulligan_taken { seat = Seat_0; mulligans_taken = 1; free = true })
    ; mk 20 (Mulligan_taken { seat = Seat_0; mulligans_taken = 2; free = false })
    ; mk 21 (Opening_hand_kept { seat = Seat_1; hand_size = 7; bottomed = 0 })
    ; mk 22 (Opening_hand_kept { seat = Seat_0; hand_size = 6; bottomed = 1 })
    ; mk 23 (Game_ended { outcome = Draw_turn_limit { max_turns = 3; surviving_seats = [] } })
    ; mk
        24
        (Game_ended
           { outcome =
               Draw_turn_limit { max_turns = 24; surviving_seats = [ Seat_1, 5; Seat_2, 4 ] }
           })
    ]
  in
  List.iteri sample_events ~f:(fun i ev ->
    match Rules_log.event_to_log_entry ~id:(10 + i) ~seat_names ~object_name ev with
    | None -> printf "[%d] <skipped>\n" i
    | Some entry ->
      let vis = Log_entry.for_viewer entry Viewer.Spectator in
      assert (not (String.is_substring vis.text ~substring:"SECRET"));
      printf "[%s] %s\n" (Sexp.to_string (Log_kind.sexp_of_t vis.kind)) vis.text);
  [%expect
    {|
    skipped auto=true decision=true
    draw(self)=Ghyrson Starn draws Playful Shove.
    draw(other)=Ghyrson Starn draws a card.
    draw(spectator)=Ghyrson Starn draws a card.
    [Turn] Turn 3 — Ghyrson Starn's turn.
    [Turn] Ghyrson Starn — Main 1.
    [Action] Ghyrson Starn plays Mountain.
    [Action] Ghyrson Starn casts Playful Shove targeting bitznbrewz.
    [Action] Resolves: Playful Shove — Dealt 1 damage to bitznbrewz and drew a card
    [Action] bitznbrewz loses 1 life (40 → 39): Playful Shove
    [Action] bitznbrewz gains 2 life (39 → 41): Food Token
    [Action] Ghyrson Starn casts Ghyrson Starn, Kelermorph from command zone.
    [Action] Ghyrson Starn, Kelermorph is countered by Atraxa.
    [Action] Ghyrson Starn attacks bitznbrewz with Goblin Token, Rimrock Knight.
    [Action] bitznbrewz blocks Goblin Token with Wall of Omens.
    [Action] Ghyrson Starn's Ghyrson Starn, Kelermorph is destroyed (returned to command zone).
    [Chat] Ghyrson Starn: Just a friendly ping!
    [System] Najeela is eliminated (0 life).
    [System] Game over — Ghyrson Starn wins!
    [Action] bitznbrewz takes a free mulligan.
    [Action] bitznbrewz mulligans (mulligan #2).
    [Action] Ghyrson Starn keeps 7 cards.
    [Action] bitznbrewz keeps 6 cards (bottomed 1).
    [System] Game over — draw (all remaining players were eliminated).
    [System] Game over — draw (turn limit 24 reached).
    |}]
;;

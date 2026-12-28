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
    ; decision_id = Some 12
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
    ; playable_library_top_id = Some 11
    ; my_standing_yield = Some Protocol.Rules_standing_yield.Wake_on_high_leverage
    ; my_hold_priority = false
    ; players_meta =
        [ { seat = 0
          ; alive = true
          ; open_mana_sources = 3
          ; mana_pool = [ "R", 1; "U", 1 ]
          ; wishboard = []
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
    ; Protocol.Client_msg.Load_preset_deck { seq = 2; preset_id = "deck_aesi_simic_ramp" }
    ; Protocol.Client_msg.Fill_bots_and_start_rules
        { seq = 3; engine = Protocol.Bot_engine.Heuristic }
    ; Protocol.Client_msg.Start_rules_game { seq = 4; seed = Some 1337 }
    ; Protocol.Client_msg.Start_rules_game { seq = 5; seed = None }
    ; Protocol.Client_msg.Rules_action
        { seq = 6; decision_id = 12; action = Protocol.Rules_action.Pass { standing_yield = None } }
    ; Protocol.Client_msg.Rules_action
        { seq = 7
        ; decision_id = 12
        ; action =
            Protocol.Rules_action.Pass
              { standing_yield = Some Protocol.Rules_standing_yield.Until_my_turn }
        }
    ; Protocol.Client_msg.Rules_action
        { seq = 8; decision_id = 12; action = Protocol.Rules_action.Choose_legal_index { index = 2 } }
    ; Protocol.Client_msg.Rules_action
        { seq = 9
        ; decision_id = 12
        ; action =
            Protocol.Rules_action.Declare_attackers
              { assignments = [ { attacker = 21; defender = 1 } ] }
        }
    ; Protocol.Client_msg.Rules_action
        { seq = 10
        ; decision_id = 12
        ; action =
            Protocol.Rules_action.Declare_blockers
              { assignments = [ { blocker = 31; attacker = 21 } ] }
        }
    ; Protocol.Client_msg.Rules_action
        { seq = 11; decision_id = 12; action = Protocol.Rules_action.Choose_option_indices { indices = [ 0 ] } }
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
    ; {|["Rules_action",{"seq":6,"decision_id":12,"action":["Pass",{"standing_yield":null}]}]|}
    ; {|["Rules_action",{"seq":7,"decision_id":12,"action":["Pass",{"standing_yield":["Until_my_turn"]}]}]|}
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
    Rules_state keys: mode, phase, seats_readiness, can_start, start_blocker, awaiting_seat, pending_prompt, decision_id, playable_card_ids, playable_library_top_id, my_standing_yield, my_hold_priority, players_meta, combat, auto_passes_compressed, mulligan_status, recovery_notice
    OK: (Hello(room pod1)(name Alice)(token())(max_seats())(as_spectator()))
    OK: (Set_rules_mode(seq 1)(mode Rules_enforced))
    OK: (Start_rules_game(seq 2)(seed()))
    OK: (Start_rules_game(seq 3)(seed()))
    OK: (Start_rules_game(seq 4)(seed(42)))
    OK: (Rules_action(seq 5)(decision_id -1)(action(Pass(standing_yield()))))
    OK: (Rules_action(seq 6)(decision_id 12)(action(Pass(standing_yield()))))
    OK: (Rules_action(seq 7)(decision_id 12)(action(Pass(standing_yield(Until_my_turn)))))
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
      ~mainboard:(mountain :: playful_shove :: List.init 97 ~f:(fun _ -> island))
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
    valid deck=Ghyrson Pingers commander=Ghyrson Starn, Kelermorph mainboard=99
    looked_up scryfall_id=scry-ghyrson
    token name=Goblin Token is_token=true pt=1/1
    no_cmd=Deck must specify a commander
    non_leg=Grizzly Bears is not eligible to be a commander under CR 903.3
    off_color=Forest violates color identity (G)
    |}]
;;

let%test_unit "Rules imports check original subtypes, permissions and commander count" =
  let wastes = Card_ref.simple ~type_line:"Basic Land" "Wastes" in
  let prepare ?(copies = 99) commanders =
    Rules_deck.of_card_refs
      ~name:"Commanders"
      ~commanders
      ~mainboard:(List.init copies ~f:(fun _ -> wastes))
      ()
  in
  let artifact subtype name =
    Card_ref.simple
      ~type_line:("Legendary Artifact — " ^ subtype)
      ~power:"4"
      ~toughness:"5"
      name
  in
  let vehicle = artifact "Vehicle" "Weatherlight" in
  let spacecraft = artifact "Spacecraft" "Surveyor" in
  let walker =
    Card_ref.simple
      ~type_line:"Legendary Planeswalker — Explorer"
      ~oracle_text:"Explorer can be your commander."
      "Explorer"
  in
  List.iter [ vehicle; spacecraft; walker ] ~f:(fun commander ->
    let prepared = prepare [ commander ] |> Result.ok_or_failwith in
    [%test_eq: P_card.Oracle_card.t]
      (Rules_deck.card_ref_to_enriched_oracle commander)
      prepared.deck.commander;
    assert (not (P_card.Oracle_card.is_creature prepared.deck.commander)));
  let empty_spacecraft =
    Card_ref.simple ~type_line:"Legendary Artifact — Spacecraft" "The Eternity Elevator"
  in
  let bear = Card_ref.simple ~type_line:"Creature — Bear" "Bear" in
  let two_faces = { bear with faces = bear.faces @ walker.faces } in
  List.iter [ empty_spacecraft; artifact "Equipment" "Blade"; two_faces ] ~f:(fun card ->
    assert (Result.is_error (prepare [ card ])));
  assert (Result.is_error (prepare ~copies:98 [ vehicle ]));
  match prepare ~copies:98 [ vehicle; spacecraft ] with
  | Error message -> assert (String.is_substring message ~substring:"Multiple commanders")
  | Ok _ -> failwith "Second commander must not enter the library"
;;

let%test_unit "Rules imports check back-face color identity and printed copy exceptions" =
  let commander =
    Card_ref.simple ~type_line:"Legendary Creature" ~mana_cost:"{1}{B}" "Test commander"
  in
  let prepare card =
    Rules_deck.of_card_refs
      ~name:"Copies"
      ~commanders:[ commander ]
      ~mainboard:(List.init 99 ~f:(fun _ -> card))
      ()
  in
  let rats =
    Card_ref.simple
      ~type_line:"Creature — Rat"
      ~mana_cost:"{1}{B}"
      ~oracle_text:"A deck can have any number of cards named Rat Colony.\n(Reminder {W}.)"
      "Rat Colony"
  in
  assert (Result.is_ok (prepare rats));
  let wrong_name =
    Card_ref.simple
      ~type_line:"Creature — Rat"
      ~oracle_text:"A deck can have any number of cards named Relentless Rats."
      "Rat Colony"
  in
  assert (Result.is_error (prepare wrong_name));
  let back = Card_ref.simple ~type_line:"Land — Forest" "Back" in
  match prepare { rats with faces = rats.faces @ back.faces } with
  | Error message -> assert (String.is_substring message ~substring:"color identity (G)")
  | Ok _ -> failwith "Off-color reverse face was ignored"
;;

let%test_unit "CR 903.4b rejects a required pregame color but permits a single partner" =
  let wastes = Card_ref.simple ~type_line:"Basic Land" "Wastes" in
  let prepare commanders =
    Rules_deck.of_card_refs
      ~name:"Partner"
      ~commanders
      ~mainboard:(List.init (100 - List.length commanders) ~f:(fun _ -> wastes))
      ()
  in
  let partner =
    Card_ref.simple
      ~type_line:"Legendary Creature — Human Cleric"
      ~mana_cost:"{1}{W}{B}"
      ~oracle_text:"Partner"
      "Tymna the Weaver"
  in
  let clara =
    Card_ref.simple
      ~type_line:"Legendary Creature — Human Advisor"
      ~mana_cost:"{6}"
      ~oracle_text:
        "Impossible Girl — If Clara Oswald is your commander, choose a color before the \
         game begins. Clara Oswald is the chosen color.\n\
         Doctor's companion"
      "Clara Oswald"
  in
  assert (Result.is_ok (prepare [ partner ]));
  let reject ~substring commanders =
    match prepare commanders with
    | Error message -> assert (String.is_substring message ~substring)
    | Ok _ -> failwith "Accepted an unsupported commander"
  in
  reject [ partner; clara ] ~substring:"Multiple commanders";
  reject [ clara ] ~substring:"pregame color choice"
;;

let%test_unit "CR 108.2b cannot put a token into a Commander deck" =
  let from_json json =
    Scryfall.card_ref_of_scryfall_json (Yojson.Safe.from_string json) |> Or_error.ok_exn
  in
  let void =
    from_json
      {|{"name":"The Void","type_line":"Token Legendary Creature — Horror Villain","layout":"token","power":"5","toughness":"5"}|}
  in
  let treasure =
    from_json
      {|{"name":"Treasure","type_line":"Token Artifact — Treasure","layout":"token"}|}
  in
  let commander = Card_ref.simple ~type_line:"Legendary Creature" "Test commander" in
  let wastes = Card_ref.simple ~type_line:"Basic Land" "Wastes" in
  let reject cmd card =
    match
      Rules_deck.of_card_refs
        ~name:"Tokens"
        ~commanders:[ cmd ]
        ~mainboard:(card :: List.init 98 ~f:(fun _ -> wastes))
        ()
    with
    | Error message -> assert (String.is_substring message ~substring:"token")
    | Ok _ -> failwith "Accepted a token as a card"
  in
  reject void wastes;
  reject commander treasure;
  reject commander (Card_ref.simple ~is_token:true "Treasure");
  reject commander (Card_ref.simple ~type_line:"Token Artifact — Treasure" "Treasure");
  reject commander (Card_ref.simple ~layout:"double_faced_token" "Human // Wolf")
;;

let%test_unit "CR 903.5b copy permissions apply independent of input order" =
  let commander =
    Card_ref.simple ~type_line:"Legendary Creature" ~mana_cost:"{B}" "Test commander"
  in
  let swamp = Card_ref.simple ~type_line:"Basic Land — Swamp" "Swamp" in
  let rat name =
    Card_ref.simple
      ~type_line:"Creature — Rat"
      ~mana_cost:"{1}{B}"
      ~oracle_text:("A deck can have any number of cards named " ^ name ^ ".")
      "Rat Colony"
  in
  let prepare a b =
    Rules_deck.of_card_refs
      ~name:"Copies"
      ~commanders:[ commander ]
      ~mainboard:(a :: b :: List.init 97 ~f:(fun _ -> swamp))
      ()
  in
  let printed, conflicting = rat "Rat Colony", rat "Relentless Rats" in
  assert (Result.is_ok (prepare printed printed));
  assert (Result.is_error (prepare printed conflicting));
  assert (Result.is_error (prepare conflicting printed));
  let snow name = Card_ref.simple ~type_line:"Basic Snow Land — Swamp" name in
  assert (Result.is_ok (prepare (snow "Snow-Covered Swamp") (snow "Snow-Covered  Swamp")));
  let sphere name = Card_ref.simple ~type_line:"Artifact" name in
  assert (
    Result.is_error (prepare (sphere "Commander's Sphere") (sphere "Commander’s Sphere")))
;;

let%test_unit "CR 307.1, 702.8, 702.34: table imports distinguish Flash from Flashback, \
               grants and additional costs"
  =
  let module Engine = Quadrille_rules.Cr_engine in
  let module I = Engine.Inspect in
  let import ?pt name type_line mana_cost oracle_text =
    let stats =
      match pt with
      | None -> []
      | Some (p, t) -> [ "power", `String p; "toughness", `String t ]
    in
    Scryfall.card_ref_of_scryfall_json
      (`Assoc
        ([ "name", `String name
         ; "type_line", `String type_line
         ; "mana_cost", `String mana_cost
         ; "oracle_text", `String oracle_text
         ]
         @ stats))
    |> Or_error.ok_exn
  in
  let commander =
    import
      ~pt:("3", "2")
      "Ghyrson Starn, Kelermorph"
      "Legendary Creature — Tyranid Human"
      "{1}{U}{R}"
      "Ward {2}"
  in
  let island = import "Island" "Basic Land — Island" "" "({T}: Add {U}.)" in
  let cases =
    [ ( import
          "Faithless Looting"
          "Sorcery"
          "{R}"
          "Draw two cards, then discard two cards.\n\
           Flashback {2}{R} (You may cast this card from your graveyard for its \
           flashback cost. Then exile it.)"
      , false )
    ; ( import
          ~pt:("2", "1")
          "Faerie Mastermind"
          "Creature — Faerie Rogue"
          "{1}{U}"
          "Flash\n\
           Flying\n\
           Whenever an opponent draws their second card each turn, you draw a card.\n\
           {3}{U}: Each player draws a card."
      , true )
    ; ( import
          "Leyline of Anticipation"
          "Enchantment"
          "{2}{U}{U}"
          "If this card is in your opening hand, you may begin the game with it on the \
           battlefield.\n\
           You may cast spells as though they had flash."
      , false )
    ; ( import
          ~pt:("2", "2")
          "Harbinger of the Tides"
          "Creature — Merfolk Wizard"
          "{U}{U}"
          "You may cast this spell as though it had flash if you pay {2} more to cast \
           it. (You may cast it any time you could cast an instant.)\n\
           When this creature enters, you may return target tapped creature an opponent \
           controls to its owner's hand."
      , false )
    ]
  in
  List.iter cases ~f:(fun (card, has_flash) ->
    let prepared =
      Rules_deck.of_card_refs
        ~name:"Timing"
        ~commanders:[ commander ]
        ~mainboard:(card :: List.init 98 ~f:(fun _ -> island))
        ()
      |> Result.ok_or_failwith
    in
    (* Seed 842 puts the imported spell in the opening hand. Give the caster only its
       printed cost, so Harbinger cannot pay the extra two mana. *)
    let t =
      Engine.create
        ~game_id:(P_ids.Game_id.of_int 1)
        ~seed:842
        ~enable_talk:false
        ~decks:[ P_seat.Seat_0, prepared.deck; Seat_1, prepared.deck ]
        ()
      |> Result.ok_or_failwith
    in
    Engine.set_check_invariants t true;
    I.set_hold_priority t Seat_0 true;
    let spell =
      List.find_exn (I.hand t Seat_0) ~f:(fun o -> String.equal (Quadrille_rules.Cr_types.Cr_object.physical_name o) card.name)
    in
    let cost = (Quadrille_rules.Cr_types.Cr_object.For_view.oracle spell).mana_cost in
    List.iter cost.colored ~f:(fun color -> I.add_mana t Seat_0 (Color color) 1);
    I.add_mana t Seat_0 Colorless cost.generic;
    let castable phase =
      I.set_phase t ~active:Seat_0 phase;
      match Engine.advance t with
      | Needs_decision { seat = Seat_0; prompt = Priority choices; _ } ->
        I.check_hidden_info_invariant t;
        List.exists choices ~f:(function
          | Cast_spell { card_id; _ } -> P_ids.Card_instance_id.equal spell.id card_id
          | _ -> false)
      | _ -> failwith "Expected priority"
    in
    [%test_eq: bool] has_flash (castable Upkeep);
    assert (castable Precombat_main);
    [%test_eq: bool]
      has_flash
      (P_card.Oracle_card.is_instant_speed (Bot_bridge.card_ref_to_oracle card)))
;;

let%test_unit "Table keywords respect lists, reminder text, grants, conditions, and \
               active faces"
  =
  let check text expected =
    let card = Card_ref.simple ~oracle_text:text "Keyword test" in
    [%test_eq: P_card.Keyword.t list]
      expected
      (Bot_bridge.card_ref_to_oracle card).keywords
  in
  check
    "Flash; convoke (Your creatures can help cast this spell.)\nFlying"
    [ Flying; Flash ];
  check
    "Flying, first strike, vigilance, trample, haste, protection from black and from red"
    [ Flying; First_strike; Trample; Vigilance; Haste ];
  check
    "Reach (This creature can block creatures with flying.)\nDeathtouch"
    [ Deathtouch; Reach ];
  check "Defender, reach\nCreatures you control have haste." [ Reach ];
  check
    "Exile three cards from your graveyard: This creature gains flying until end of turn."
    [];
  check "Equipped creature has first strike, trample, and haste." [];
  check "This spell has flash as long as you control a Merfolk." [];
  check "Station (Tap another creature you control.)\n3+ | Flying, haste" [];
  check
    "You may cast this spell as though it had flash. If you cast it any time a sorcery \
     couldn't have been cast, the controller of the permanent it becomes sacrifices it \
     at the beginning of the next cleanup step."
    [ Flash ];
  let front = Card_ref.simple ~oracle_text:"Haste" "Front" in
  let back = Card_ref.simple ~oracle_text:"Flash\nLifelink" "Back" in
  let card = { front with faces = front.faces @ back.faces } in
  [%test_eq: P_card.Keyword.t list]
    [ Haste ]
    (Bot_bridge.card_ref_to_oracle card).keywords;
  [%test_eq: P_card.Keyword.t list]
    [ Lifelink; Flash ]
    (Bot_bridge.card_ref_to_oracle ~active_face:1 card).keywords
;;

let%test_unit "Multiplayer presets come only from the playgroup pod and text deck files" =
  (* Dune runs this test below the root containing both declared fixture sources. *)
  let presets = Bot_decks.load_presets () in
  let ids = List.map ~f:(fun (p : Bot_decks.Preset.t) -> p.id) in
  [%test_eq: string list]
    (ids presets)
    (ids (Bot_decks.load_presets ~repo_root:"../.." ()));
  (* Neither the player picker nor random bot selection may serve import examples. *)
  let preset_ids = ids presets in
  List.iter
    [ "deck_lesbian_mukbang"; "deck_codie_ravenous_codex"; "deck_circus_of_value" ]
    ~f:(fun id -> assert (not (List.mem preset_ids id ~equal:String.equal)));
  let fictional_commanders =
    List.map Quadrille_rules.Sample_decks.default_pod ~f:(fun (_, deck) ->
      deck.commander.name)
  in
  List.iter presets ~f:(fun p ->
    assert (not (String.is_prefix p.id ~prefix:"sample_"));
    assert (not (String.equal p.source_label "Built-in Sample"));
    assert (not (List.mem fictional_commanders p.commander ~equal:String.Caseless.equal)));
  let pod, text =
    List.partition_tf presets ~f:(fun p ->
      match p.kind with
      | `Pod_deck _ -> true
      | `Text_deck _ -> false)
  in
  let playgroup =
    Quadrille_rules.Deck.load_pod_json "../../data/playgroup_pod.json"
    |> Result.ok_or_failwith
  in
  [%test_eq: string list]
    (List.map pod ~f:(fun p -> p.commander))
    (List.map playgroup ~f:(fun (_, deck) -> deck.commander.name));
  let text_files =
    Sys_unix.ls_dir "../../decks"
    |> List.filter ~f:(String.is_suffix ~suffix:".txt")
    |> List.sort ~compare:String.compare
    |> List.map ~f:(Filename.concat "decks")
  in
  assert (not (List.is_empty text_files));
  [%test_eq: string list] (List.map text ~f:(fun p -> p.source_label)) text_files
;;

let%test_unit "An explicit empty preset root never inherits decks from its ancestors" =
  let empty_dir = Filename_unix.temp_dir ~in_dir:"." "empty_presets" "" in
  Exn.protect
    ~finally:(fun () -> Core_unix.rmdir empty_dir)
    ~f:(fun () -> assert (List.is_empty (Bot_decks.load_presets ~repo_root:empty_dir ())))
;;

let pod_fixture (deck : Quadrille_rules.Deck.t) : Bot_decks.Preset.t =
  { id = "test_pod"
  ; name = deck.name
  ; commander = deck.commander.name
  ; source_label = "test"
  ; primer = deck.primer
  ; kind = `Pod_deck deck
  }
;;

let%expect_test "Rules_deck.of_preset preserves Pod_deck exactly and attaches Scryfall art" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let tmp_dir = Filename_unix.temp_dir "rules_deck_test" "" in
    let _seat, sample_deck = List.hd_exn Quadrille_rules.Sample_decks.default_pod in
    let preset = pod_fixture sample_deck in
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
      ; kind = `Text_deck "Commander\n1 Ghyrson Starn, Kelermorph\n\nDeck\n99 Island\n"
      }
    in
    let with_sideboard =
      "Commander: Ghyrson Starn, Kelermorph\nDeck:\n99 Island\nSideboard:\n1 Sol Ring\n"
    in
    let%bind commanders, mainboard, _ =
      Scryfall.resolve_decklist text_scryfall with_sideboard >>| Or_error.ok_exn
    in
    [%test_eq: int] 1 (List.length commanders);
    [%test_eq: int] 99 (List.length mainboard);
    let%bind () =
      Deferred.List.iter
        ~how:`Sequential
        [ with_sideboard, "sideboard"
        ; "Commander: 2 Ghyrson Starn, Kelermorph\nDeck:\n99 Island\n", "Multiple commanders"
        ; ( "Commander: Karlov of the Ghost Council\nDeck:\n99 Plains\nCompanion: Lurrus of the Dream-Den"
          , "outside-game companion" )
        ]
        ~f:(fun (text, substring) ->
          let preset = { text_preset with kind = `Text_deck text } in
          match%map Rules_deck.of_preset ~scryfall:text_scryfall preset with
          | Error message -> assert (String.is_substring message ~substring)
          | Ok _ -> failwith "Unexpectedly accepted rules preset")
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
    text_preset name=Ghyrson Text cmd=Ghyrson Starn, Kelermorph mainboard=99
    |}]
;;

let%test_unit "Offline pod lookups preserve Oracle metadata and resolver warnings" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let cache_dir = Filename_unix.temp_dir "pod_offline" "" in
    let deck = { Quadrille_rules.Sample_decks.azorius_control with mainboard = [] } in
    let custom_resolver names =
      [%test_eq: string list] names [ deck.commander.name ];
      return (String.Map.empty, [ "offline" ])
    in
    let scryfall = Scryfall.create ~cache_dir ~custom_resolver () in
    let%map commanders, _, warnings =
      Bot_decks.resolve_preset ~scryfall (pod_fixture deck) >>| Or_error.ok_exn
    in
    [%test_eq: string list] warnings [ "offline" ];
    assert (
      Card_ref.equal
        (List.hd_exn commanders)
        (Bot_decks.oracle_card_to_card_ref deck.commander)))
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

let%test_unit "Revival stack preview keeps the selected cost and rules text without art" =
  let decks =
    Quadrille_rules.Deck.load_pod_json "../../data/playgroup_pod.json"
    |> Result.ok_or_failwith
  in
  let physical =
    List.concat_map decks ~f:(fun (_, (d : Quadrille_rules.Deck.t)) -> d.mainboard)
    |> List.find_exn ~f:(fun c -> String.equal c.name "Revival")
  in
  let active =
    { physical with
      mana_cost = P_card.Mana_cost.make [ W; W ]
    ; oracle_text =
        "Return target creature card with mana value 3 or less from your graveyard to the battlefield."
    }
  in
  let preview = Rules_deck.lookup_face_ref ~art_by_name:String.Map.empty ~physical in
  let selected = preview active in
  let face = List.hd_exn selected.faces in
  [%test_eq: int] 2 selected.cmc;
  [%test_eq: string] "{W/B}{W/B}" selected.mana_cost;
  [%test_eq: string] selected.mana_cost face.mana_cost;
  [%test_eq: string] active.oracle_text selected.oracle_text;
  [%test_eq: string] selected.oracle_text face.oracle_text;
  [%test_eq: int] 8 (preview physical).cmc
;;

(* Import the same text a player would paste into a rules-enforced room. *)
let import_example ~scryfall filename =
  let open Async in
  let text = In_channel.read_all (Filename.concat "../../decks/examples" filename) in
  let%map resolved = Scryfall.resolve_sections ~auxiliary:`Rules scryfall text in
  let commanders, mainboard, attractions, wishboard, warnings = Or_error.ok_exn resolved in
  [%test_eq: string list] [] warnings;
  Rules_deck.of_card_refs
    ~name:(Bot_decks.commander_label commanders)
    ~commanders
    ~mainboard
    ~attractions
    ~wishboard
    ()
  |> Result.ok_or_failwith
;;

let%test_unit "The Temur partner import preserves both commanders and alternate faces \
               offline"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let custom_resolver _ = return (String.Map.empty, []) in
    let scryfall =
      Scryfall.create
        ~cache_dir:(Filename_unix.temp_dir "partner_import" "")
        ~custom_resolver
        ()
    in
    let%bind prepared = import_example ~scryfall "lesbian_mukbang.txt" in
    let commanders, mainboard = Rules_deck.preview_cards prepared in
    [%test_eq: string] "Jenny Flint & Madame Vastra" prepared.commander_name;
    [%test_eq: string] prepared.commander_name (Bot_decks.commander_label commanders);
    [%test_eq: string list]
      [ "Jenny Flint"; "Madame Vastra" ]
      (List.map commanders ~f:(fun c -> c.name));
    [%test_eq: int] 98 (List.length mainboard);
    [%test_eq: int] 4 (List.count mainboard ~f:(fun c -> List.length c.faces = 2));
    [%test_eq: P_card.Color.t list]
      [ U; R; G ]
      (Quadrille_rules.Deck.color_identity prepared.deck);
    let coverage =
      Quadrille_rules.Cr_card_dsl.Coverage_report.compute [ Seat_0, prepared.deck ]
    in
    [%test_eq: int * int * int * int]
      (100, 92, 0, 0)
      ( coverage.full_cards
      , coverage.unique_full
      , coverage.unique_partial
      , coverage.unique_fallback );
    let room_code = "partner-restore" in
    let on_update ~new_logs:_ = ()
    and on_bots_changed () = () in
    let seats =
      List.init 2 ~f:(fun seat ->
        { Rules_session.Seat_setup.seat
        ; deck = prepared
        ; name = Int.to_string seat
        ; bot = None
        })
    in
    let%bind session =
      Rules_session.create
        ~room_code
        ~seed:2026
        ~seats
        ~bot_think_delay:Time_ns.Span.zero
        ~on_update
        ~on_bots_changed
        ()
      >>| Result.ok_or_failwith
    in
    let%bind () = Rules_session.advance_until_human_or_done session in
    let check session =
      let catalog = View.Card_catalog.create () in
      let view, _ =
        Rules_session.project_view_interned ~catalog ~viewer:(Viewer.Seat 1) session
      in
      let p = List.hd_exn view.players in
      [%test_eq: int * int * int]
        (91, 7, 0)
        (p.library_count, p.hand_count, List.length p.hand);
      [%test_eq: string list]
        [ "Jenny Flint"; "Madame Vastra" ]
        (List.map p.command ~f:(fun obj ->
           assert obj.is_commander;
           let card =
             View.Card_catalog.find catalog (Option.value_exn obj.card_id)
             |> Option.value_exn
           in
           card.name));
      [%test_eq: (string * int) list]
        [ "Jenny Flint", 0; "Madame Vastra", 0 ]
        (List.map p.commander_casts ~f:(fun entry -> entry.commander_name, entry.count));
      assert (List.is_empty p.commander_damage);
      view
    in
    let before = check session in
    let persisted =
      Rules_session.export_persisted_state session
      |> Rules_session.Persisted_state.yojson_of_t
      |> Rules_session.Persisted_state.t_of_yojson
    in
    Rules_session.close session;
    let%map restored =
      Rules_session.restore ~room_code ~persisted ~on_update ~on_bots_changed ()
      >>| Result.ok_or_failwith
    in
    [%test_eq: View.t] before (check restored);
    Rules_session.close restored)
;;

let%test_unit "Codie import admits 100 cards and previews inset spells entirely offline" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let scryfall =
      Scryfall.create
        ~cache_dir:(Filename_unix.temp_dir "codie_import" "")
        ~custom_resolver:(fun _ -> return (String.Map.empty, []))
        ()
    in
    let%map prepared = import_example ~scryfall "codie_ravenous_codex.txt" in
    let commanders, mainboard = Rules_deck.preview_cards prepared in
    [%test_eq: string list]
      [ "Codie, Ravenous Codex" ]
      (List.map commanders ~f:(fun c -> c.name));
    [%test_eq: int] 99 (List.length mainboard);
    [%test_eq: P_card.Color.t list]
      [ W; U; B; R; G ]
      (Quadrille_rules.Deck.color_identity prepared.deck);
    let coverage =
      Quadrille_rules.Cr_card_dsl.Coverage_report.compute [ Seat_0, prepared.deck ]
    in
    [%test_eq: int * int * int * int]
      (100, 95, 0, 0)
      ( coverage.full_cards
      , coverage.unique_full
      , coverage.unique_partial
      , coverage.unique_fallback );
    let module D = Quadrille_rules.Cr_card_dsl in
    let module Mana = Quadrille_rules.Cr_types.Cr_mana_cost in
    let formats =
      List.filter_map mainboard ~f:(fun card ->
        let front = List.hd_exn card.faces in
        let def = D.lookup_by_name front.name |> Option.value_exn ~message:front.name in
        let layout =
          match def.faces with
          | Prepare _ -> Some "prepare"
          | Adventure _ -> Some "adventure"
          | Modal_spell _ -> Some "modal_dfc"
          | _ -> None
        in
        Option.map layout ~f:(fun expected ->
          [%test_eq: string] expected card.layout;
          [%test_eq: int] 2 (List.length card.faces);
          let other = List.last_exn card.faces in
          let spell = D.Face_def.back_spell def.faces |> Option.value_exn in
          [%test_eq: string] other.name spell.name;
          [%test_eq: string] other.mana_cost (Mana.to_string spell.mana_cost);
          [%test_eq: string] other.oracle_text spell.oracle_text;
          expected))
    in
    [%test_eq: int list]
      [ 24; 4; 2 ]
      (List.map [ "prepare"; "adventure"; "modal_dfc" ] ~f:(fun layout ->
         List.count formats ~f:(String.equal layout))))
;;

let%test_unit "Rules_session.restore preserves bot opening_bottomed_cards between Bottom and Keep_or_mull" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let island : P_card.Oracle_card.t =
      { name = "Island"
      ; mana_cost = P_card.Mana_cost.zero
      ; types = [ Land ]
      ; is_legendary = false
      ; color_identity = [ U ]
      ; oracle_text = "{T}: Add {U}."
      ; power = None
      ; toughness = None
      ; keywords = []
      ; effect_spec = Basic_or_dual_land [ U ]
      }
    in
    let u_2drop : P_card.Oracle_card.t =
      { name = "Sea Sprite"
      ; mana_cost = P_card.Mana_cost.make ~generic:1 [ U ]
      ; types = [ Creature ]
      ; is_legendary = false
      ; color_identity = [ U ]
      ; oracle_text = ""
      ; power = Some 2
      ; toughness = Some 2
      ; keywords = []
      ; effect_spec = Vanilla_creature
      }
    in
    let cmd : P_card.Oracle_card.t =
      { name = "Blue Arbiter"
      ; mana_cost = P_card.Mana_cost.make ~generic:2 [ U; U ]
      ; types = [ Creature ]
      ; is_legendary = true
      ; color_identity = [ U ]
      ; oracle_text = ""
      ; power = Some 3
      ; toughness = Some 4
      ; keywords = []
      ; effect_spec = Vanilla_creature
      }
    in
    (* Standard 38-land mono-U deck: average 6-card hands are strong, so 0-1 land or
       6-7 land opening hands reliably trigger a paid mulligan -> Bottom 1 in 2-seat mode. *)
    let test_deck : Rules_deck.prepared_deck =
      { deck =
          { Quadrille_rules.Deck.name = "MonoUDeck"
          ; commander = cmd
          ; partner = None
          ; mainboard =
              List.init 38 ~f:(fun _ -> island) @ List.init 61 ~f:(fun _ -> u_2drop)
          ; attractions = []
          ; wishboard = []
          ; primer = ""
          }
      ; card_art = String.Map.empty
      ; commander_name = cmd.name
      ; deck_name = "MonoUDeck"
      }
    in
    let bot_spec : Rules_session.Bot_spec.t =
      { persona = Protocol.Bot_persona.Timmy
      ; engine = Protocol.Bot_engine.Heuristic
      ; sparky_config = Bot_seat.Sparky_config.default ()
      }
    in
    let seats =
      [ { Rules_session.Seat_setup.seat = 0
        ; deck = test_deck
        ; name = "Human"
        ; bot = None
        }
      ; { Rules_session.Seat_setup.seat = 1
        ; deck = test_deck
        ; name = "Bot"
        ; bot = Some bot_spec
        }
      ]
    in
    let room_code = "mull-bottom-restore" in
    let on_update ~new_logs:_ = ()
    and on_bots_changed () = () in
    let rec find_bottomed_session seed =
      if seed > 60
      then failwith "No seed triggered a Round-0 bot mulligan + Bottom 1"
      else (
        let%bind session =
          Rules_session.create
            ~room_code
            ~seed
            ~seats
            ~bot_think_delay:Time_ns.Span.zero
            ~on_update
            ~on_bots_changed
            ()
          >>| Result.ok_or_failwith
        in
        let%bind () = Rules_session.advance_until_human_or_done session in
        let st0 =
          Rules_session.project_rules_state
            ~viewer:(Viewer.Seat 0)
            ~seats_readiness:[]
            session
        in
        let decision_id = Option.value_exn st0.decision_id in
        (* Human submits Round-0 Mulligan first so turn-order Decide advances to Bot Seat 1.
           When Bot also mulligans, both enter Bottom 1 and advance_until_human_or_done
           executes Bot's Bottom 1 immediately while pausing for Human's Bottom 1! *)
        Rules_session.apply_human_action
          session
          ~seat:0
          ~decision_id
          (Protocol.Rules_action.Choose_option_indices { indices = [ 1 ] })
        |> Result.ok_or_failwith;
        let%bind () = Rules_session.advance_until_human_or_done session in
        let live_bottomed =
          Rules_session.For_testing.bot_opening_bottomed_cards session 1
        in
        if List.length live_bottomed = 1
        then return (session, live_bottomed)
        else (
          Rules_session.close session;
          find_bottomed_session (seed + 1)))
    in
    let%bind session, live_bottomed = find_bottomed_session 1 in
    [%test_eq: int] 1 (List.length live_bottomed);
    let persisted =
      Rules_session.export_persisted_state session
      |> Rules_session.Persisted_state.yojson_of_t
      |> Rules_session.Persisted_state.t_of_yojson
    in
    Rules_session.close session;
    let%map restored =
      Rules_session.restore ~room_code ~persisted ~on_update ~on_bots_changed ()
      >>| Result.ok_or_failwith
    in
    let restored_bottomed =
      Rules_session.For_testing.bot_opening_bottomed_cards restored 1
    in
    [%test_eq: P_card.Oracle_card.t list] live_bottomed restored_bottomed;
    Rules_session.close restored)
;;

let%test_unit "Rules_session restore preserves negotiated bot deals with identical \
               created_seq"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let prepared_of_deck (deck : Quadrille_rules.Deck.t) : Rules_deck.prepared_deck =
      { deck
      ; card_art = String.Map.empty
      ; commander_name = deck.commander.name
      ; deck_name = deck.name
      }
    in
    let bot_spec : Rules_session.Bot_spec.t =
      { persona = Protocol.Bot_persona.Politician
      ; engine = Protocol.Bot_engine.Heuristic
      ; sparky_config = Bot_seat.Sparky_config.default ()
      }
    in
    let seats =
      List.map Quadrille_rules.Sample_decks.default_pod ~f:(fun (s, deck) ->
        let idx = P_seat.to_int s in
        { Rules_session.Seat_setup.seat = idx
        ; deck = prepared_of_deck deck
        ; name = sprintf "Bot_%d" idx
        ; bot = Some bot_spec
        })
    in
    let room_code = "deal-restore-seq" in
    let on_update ~new_logs:_ = ()
    and on_bots_changed () = () in
    let%bind session =
      Rules_session.create
        ~room_code
        ~seed:7
        ~max_turns:8
        ~seats
        ~bot_think_delay:Time_ns.Span.zero
        ~on_update
        ~on_bots_changed
        ()
      >>| Result.ok_or_failwith
    in
    let%bind () = Rules_session.advance_until_human_or_done session in
    let live_ledgers =
      List.init 4 ~f:(fun idx ->
        idx, Rules_session.For_testing.bot_social_ledger session idx)
    in
    let any_deals_recorded =
      List.exists live_ledgers ~f:(fun (_, ledger_opt) ->
        Option.exists ledger_opt ~f:(fun l ->
          not (List.is_empty l.active_deals && List.is_empty l.past_deals)))
    in
    assert any_deals_recorded;
    let persisted =
      Rules_session.export_persisted_state session
      |> Rules_session.Persisted_state.yojson_of_t
      |> Rules_session.Persisted_state.t_of_yojson
    in
    Rules_session.close session;
    let%bind restored =
      Rules_session.restore ~room_code ~persisted ~on_update ~on_bots_changed ()
      >>| Result.ok_or_failwith
    in
    List.iter live_ledgers ~f:(fun (idx, live_opt) ->
      let restored_opt = Rules_session.For_testing.bot_social_ledger restored idx in
      [%test_eq: P_talk.Social_ledger.t option] live_opt restored_opt);
    (* #24: Every seated bot (including witnesses) receives public deals in both live
       play and restore replay! *)
    let all_deals_of (l : P_talk.Social_ledger.t) =
      List.map (l.active_deals @ l.past_deals) ~f:(fun d ->
        d.proposer, d.counterparty, d.created_seq)
      |> List.sort ~compare:[%compare: P_seat.t * P_seat.t * int]
    in
    let ref_deals =
      List.hd_exn live_ledgers |> snd |> Option.value_exn |> all_deals_of
    in
    List.iter live_ledgers ~f:(fun (_, l_opt) ->
      [%test_eq: (P_seat.t * P_seat.t * int) list]
        ref_deals
        (all_deals_of (Option.value_exn l_opt)));
    (* #24: Witness betrayal (-0.15 trust) and 7th-deal eviction across all 4 seated bots. *)
    let%bind fresh =
      Rules_session.create
        ~room_code:"deal-witness-evict"
        ~seed:9
        ~max_turns:4
        ~seats
        ~bot_think_delay:Time_ns.Span.zero
        ~on_update
        ~on_bots_changed
        ()
      >>| Result.ok_or_failwith
    in
    let mk_deal i ~proposer ~counterparty : P_talk.Deal_entry.t =
      { proposer
      ; counterparty
      ; kind = P_talk.Deal_kind.Truce
      ; summary = sprintf "Truce #%d" i
      ; turn_made = 1
      ; expires_turn = 10
      ; status = P_talk.Deal_status.Active
      ; created_seq = i
      }
    in
    let d1 = mk_deal 1 ~proposer:P_seat.Seat_1 ~counterparty:P_seat.Seat_2 in
    Rules_session.For_testing.record_public_deal fresh d1;
    (* Witness Seat 0 must hold the Seat_1 <-> Seat_2 deal and apply -0.15 trust penalty
       when Seat_2 attacks Seat_1. *)
    let witness_before =
      Rules_session.For_testing.bot_social_ledger fresh 0 |> Option.value_exn
    in
    [%test_eq: int] 1 (List.length witness_before.active_deals);
    let trust_before =
      P_talk.Social_ledger.trust_of witness_before P_seat.Seat_2
    in
    let betrayal_deed =
      P_talk.Public_deed.Combat_damage
        { seq = 2; attacker = P_seat.Seat_2; victim = P_seat.Seat_1; amount = 3 }
    in
    let witness_after, verdicts =
      P_talk.Social_ledger.reconcile_with_deeds
        witness_before
        ~self:P_seat.Seat_0
        ~current_turn:2
        ~max_seq:2
        ~deeds:[ betrayal_deed ]
    in
    [%test_eq: int] 1 (List.length verdicts);
    let trust_after =
      P_talk.Social_ledger.trust_of witness_after P_seat.Seat_2
    in
    assert Float.(abs ((trust_before -. trust_after) -. 0.15) < 1e-6);
    (* Recording an Attack_seat deal and evicting it with 6 more distinct deals applies
       the -0.08 Expired reputation penalty identically to the session ledger (P2 #2). *)
    let attack_deal =
      { (mk_deal 10 ~proposer:P_seat.Seat_0 ~counterparty:P_seat.Seat_1) with
        kind = P_talk.Deal_kind.Attack_seat { target = P_seat.Seat_2 }
      }
    in
    Rules_session.For_testing.record_public_deal fresh attack_deal;
    let extra_deals =
      [ 11, P_seat.Seat_0, P_seat.Seat_1, P_talk.Deal_kind.Truce
      ; 12, P_seat.Seat_0, P_seat.Seat_2, P_talk.Deal_kind.Truce
      ; 13, P_seat.Seat_0, P_seat.Seat_3, P_talk.Deal_kind.Truce
      ; 14, P_seat.Seat_1, P_seat.Seat_3, P_talk.Deal_kind.Truce
      ; 15, P_seat.Seat_2, P_seat.Seat_3, P_talk.Deal_kind.Truce
      ; 16, P_seat.Seat_0, P_seat.Seat_1, P_talk.Deal_kind.Spare_board
      ]
    in
    List.iter extra_deals ~f:(fun (i, proposer, counterparty, kind) ->
      Rules_session.For_testing.record_public_deal
        fresh
        { (mk_deal i ~proposer ~counterparty) with kind });
    let seat0_ledger =
      Rules_session.For_testing.bot_social_ledger fresh 0 |> Option.value_exn
    in
    assert Float.(abs (P_talk.Social_ledger.trust_of seat0_ledger P_seat.Seat_1 -. 0.42) < 1e-6);
    for seat_idx = 0 to 3 do
      let l =
        Rules_session.For_testing.bot_social_ledger fresh seat_idx |> Option.value_exn
      in
      [%test_eq: int] 6 (List.length l.active_deals);
      assert (not (List.is_empty l.past_deals))
    done;
    Rules_session.close fresh;
    Rules_session.close restored;
    return ())
;;

let%test_unit "Shared public_rules_snapshot matches independent projections across \
               all seats and spectator (#22)"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let prepared_of_deck (deck : Quadrille_rules.Deck.t) : Rules_deck.prepared_deck =
      { deck
      ; card_art = String.Map.empty
      ; commander_name = deck.commander.name
      ; deck_name = deck.name
      }
    in
    let bot_spec : Rules_session.Bot_spec.t =
      { persona = Protocol.Bot_persona.Politician
      ; engine = Protocol.Bot_engine.Heuristic
      ; sparky_config = Bot_seat.Sparky_config.default ()
      }
    in
    let seats =
      List.map Quadrille_rules.Sample_decks.default_pod ~f:(fun (s, deck) ->
        let idx = P_seat.to_int s in
        { Rules_session.Seat_setup.seat = idx
        ; deck = prepared_of_deck deck
        ; name = sprintf "Seat_%d" idx
        ; bot = if idx = 0 then None else Some bot_spec
        })
    in
    let on_update ~new_logs:_ = ()
    and on_bots_changed () = () in
    let%bind session =
      Rules_session.create
        ~room_code:"shared-public-snapshot"
        ~seed:79000
        ~max_turns:4
        ~seats
        ~bot_think_delay:Time_ns.Span.zero
        ~on_update
        ~on_bots_changed
        ()
      >>| Result.ok_or_failwith
    in
    let viewers =
      [ Viewer.Seat 0; Viewer.Seat 1; Viewer.Seat 2; Viewer.Seat 3; Viewer.Spectator ]
    in
    let assert_matches () =
      let snap = Rules_session.public_rules_snapshot session in
      List.iter viewers ~f:(fun viewer ->
        let direct =
          Rules_session.project_rules_state ~viewer ~seats_readiness:[] session
        in
        let shared =
          Rules_session.project_rules_state
            ~viewer
            ~seats_readiness:[]
            ~public_snapshot:snap
            session
        in
        [%test_eq: Protocol.Rules_state_view.t] direct shared)
    in
    assert_matches ();
    let%bind () = Rules_session.advance_until_human_or_done session in
    assert_matches ();
    (* Cross-session snapshot reuse must raise invalid_arg. *)
    let%bind other_session =
      Rules_session.create
        ~room_code:"other-public-snapshot"
        ~seed:79001
        ~max_turns:4
        ~seats:(List.take seats 2)
        ~bot_think_delay:Time_ns.Span.zero
        ~on_update
        ~on_bots_changed
        ()
      >>| Result.ok_or_failwith
    in
    let other_snap = Rules_session.public_rules_snapshot other_session in
    assert (
      Exn.does_raise (fun () ->
        ignore
          (Rules_session.project_rules_state
             ~viewer:(Viewer.Seat 0)
             ~seats_readiness:[]
             ~public_snapshot:other_snap
             session
           : Protocol.Rules_state_view.t)));
    Rules_session.close other_session;
    Rules_session.close session;
    return ())
;;

let%test_unit "VTT Disguise hides physical IDs in public logs (P1 #2), matches stack \
               arrows per viewer (P2 #7), and flags Turn_face_up as special action (Nit \
               #4)"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let playgroup =
      Quadrille_rules.Deck.load_pod_json "../../data/playgroup_pod.json"
      |> Result.ok_or_failwith
    in
    let find_card name =
      List.concat_map playgroup ~f:(fun (_, (d : Quadrille_rules.Deck.t)) ->
        d.commander :: d.mainboard)
      |> List.find_exn ~f:(fun c -> String.equal c.name name)
    in
    let commander0 = (List.nth_exn playgroup 0 |> snd).commander in
    let falcon = find_card "Coveted Falcon" in
    let island = find_card "Island" in
    let sol_ring = find_card "Sol Ring" in
    let plains = find_card "Plains" in
    let swords = find_card "Swords to Plowshares" in
    let mk_prepared ~name ~commander mainboard : Rules_deck.prepared_deck =
      { deck =
          { name
          ; commander
          ; partner = None
          ; mainboard
          ; attractions = []
          ; wishboard = []
          ; primer = ""
          }
      ; card_art = String.Map.empty
      ; commander_name = commander.name
      ; deck_name = name
      }
    in
    let deck0 =
      mk_prepared
        ~name:"DisguiseSeat"
        ~commander:commander0
        (List.init 35 ~f:(fun _ -> island)
         @ List.init 32 ~f:(fun _ -> sol_ring)
         @ List.init 32 ~f:(fun _ -> falcon))
    in
    let deck1 =
      mk_prepared
        ~name:"RemovalSeat"
        ~commander:commander0
        (List.init 55 ~f:(fun _ -> plains) @ List.init 44 ~f:(fun _ -> swords))
    in
    let seats =
      [ { Rules_session.Seat_setup.seat = 0; deck = deck0; name = "Seat_0"; bot = None }
      ; { Rules_session.Seat_setup.seat = 1; deck = deck1; name = "Seat_1"; bot = None }
      ]
    in
    let on_update ~new_logs:_ = ()
    and on_bots_changed () = () in
    let%bind session =
      Rules_session.create
        ~room_code:"vtt-disguise-review2"
        ~seed:11
        ~max_turns:6
        ~seats
        ~bot_think_delay:Time_ns.Span.zero
        ~on_update
        ~on_bots_changed
        ()
      >>| Result.ok_or_failwith
    in
    let%bind () = Rules_session.advance_until_human_or_done session in
    let state_of seat =
      Rules_session.project_rules_state ~viewer:(Viewer.Seat seat) ~seats_readiness:[] session
    in
    let submit seat action =
      let st = state_of seat in
      let decision_id = Option.value_exn st.decision_id in
      Rules_session.apply_human_action session ~seat ~decision_id action
      |> Result.ok_or_failwith;
      Rules_session.advance_until_human_or_done session
    in
    (* Both humans keep opening hands. *)
    let%bind () = submit 0 (Choose_option_indices { indices = [ 0 ] }) in
    let%bind () = submit 1 (Choose_option_indices { indices = [ 0 ] }) in
    let find_choice (choices : Protocol.Rules_legal_choice.t list) ~f =
      List.find_map choices ~f:(fun c -> Option.some_if (f c.kind) c.index)
    in
    let find_cast_substr choices sub =
      find_choice choices ~f:(function
        | Protocol.Rules_legal_choice.Cast_spell { card_name; _ } ->
          String.is_substring card_name ~substring:sub
        | _ -> false)
    in
    let find_land choices name =
      find_choice choices ~f:(function
        | Protocol.Rules_legal_choice.Play_land { card_name; _ } ->
          String.equal card_name name
        | _ -> false)
    in
    let checked_turn_up_preview = ref false in
    let checked_stack_arrows = ref false in
    let checked_attack_log = ref false in
    let rec loop steps =
      if steps > 120 || (!checked_turn_up_preview && !checked_stack_arrows && !checked_attack_log)
      then return ()
      else (
        let st0 = state_of 0 in
        let st1 = state_of 1 in
        let acting_seat, st =
          if Option.is_some st0.pending_prompt then 0, st0 else 1, st1
        in
        match st.pending_prompt with
        | None -> return ()
        | Some (Priority { choices }) ->
          if acting_seat = 0
          then (
            (* Check Nit #4: Payment_preview for Turn_face_up sets is_special_action=true *)
            (match find_cast_substr choices "Turn face up" with
             | Some idx when not !checked_turn_up_preview ->
               let decision_id = Option.value_exn st.decision_id in
               let preview =
                 Rules_session.preview_payment
                   session
                   ~seat:0
                   ~decision_id
                   { index = idx; leave_open = [] }
                 |> Result.ok_or_failwith
               in
               assert preview.is_special_action;
               assert (not preview.is_activation);
               checked_turn_up_preview := true
             | _ -> ());
            let action =
              match find_land choices "Island" with
              | Some idx -> Protocol.Rules_action.Choose_legal_index { index = idx }
              | None ->
                (match find_cast_substr choices "Sol Ring" with
                 | Some idx -> Choose_legal_index { index = idx }
                 | None ->
                   (match find_cast_substr choices "Disguise" with
                    | Some idx -> Choose_legal_index { index = idx }
                    | None -> Pass { standing_yield = None }))
            in
            let%bind () = submit 0 action in
            loop (steps + 1))
          else (
            Rules_session.set_hold_priority session ~seat:1 true |> Result.ok_or_failwith;
            let action =
              match find_land choices "Plains" with
              | Some idx -> Protocol.Rules_action.Choose_legal_index { index = idx }
              | None ->
                (match
                   find_choice choices ~f:(function
                     | Cast_spell { card_name; target = Some (Permanent tid); _ } ->
                       String.is_substring card_name ~substring:"Swords to Plowshares"
                       && tid >= 1_000_000
                     | _ -> false)
                 with
                 | Some idx when !checked_attack_log && not !checked_stack_arrows ->
                   Choose_legal_index { index = idx }
                 | _ -> Pass { standing_yield = None })
            in
            let%bind () = submit 1 action in
            (* Right after Swords is put on the stack targeting face-down Falcon, verify
               owner vs opponent/spectator stack arrow target IDs match battlefield IDs! *)
            let cat0 = View.Card_catalog.create () in
            let v0, _ =
              Rules_session.project_view_interned ~catalog:cat0 ~viewer:(Viewer.Seat 0) session
            in
            if !checked_attack_log
               && (not !checked_stack_arrows)
               && List.exists v0.stack ~f:(fun s ->
                 String.is_substring s.label ~substring:"Swords to Plowshares")
            then (
              let cat1 = View.Card_catalog.create () in
              let v1, _ =
                Rules_session.project_view_interned ~catalog:cat1 ~viewer:(Viewer.Seat 1) session
              in
              let cat_s = View.Card_catalog.create () in
              let vs, _ =
                Rules_session.project_view_interned ~catalog:cat_s ~viewer:Viewer.Spectator session
              in
              let bf_fd (v : View.t) =
                List.find_exn
                  (List.hd_exn v.players).battlefield
                  ~f:(fun o -> o.face_down)
              in
              let f0 = bf_fd v0 in
              let f1 = bf_fd v1 in
              let fs = bf_fd vs in
              assert (f0.id < 1_000_000);
              assert (f1.id >= 1_000_000);
              [%test_eq: int] f1.id fs.id;
              let swords_target (v : View.t) =
                let item =
                  List.find_exn v.stack ~f:(fun s ->
                    String.is_substring s.label ~substring:"Swords to Plowshares")
                in
                match item.targets with
                | [ Types.Target.Object id ] -> id
                | other ->
                  raise_s
                    [%message "Expected single Object target" (other : Types.Target.t list)]
              in
              [%test_eq: int] f0.id (swords_target v0);
              [%test_eq: int] f1.id (swords_target v1);
              [%test_eq: int] fs.id (swords_target vs);
              checked_stack_arrows := true);
            loop (steps + 1))
        | Some (Declare_attackers { eligible_attackers; _ }) ->
          let%bind () =
            submit
              acting_seat
              (Declare_attackers
                 { assignments =
                     List.map eligible_attackers ~f:(fun attacker ->
                       { Protocol.Rules_attack_assignment.attacker; defender = 1 })
                 })
          in
          if not (List.is_empty eligible_attackers)
          then (
            let logs = Rules_session.full_log_for_viewer session Viewer.Spectator in
            let log_texts = List.map logs ~f:(fun l -> l.text) in
            assert (
              List.exists log_texts ~f:(fun txt ->
                String.is_substring txt ~substring:"Face-down creature (#100000"));
            assert (
              not
                (List.exists log_texts ~f:(fun txt ->
                   String.is_substring txt ~substring:"permanent #")));
            checked_attack_log := true);
          loop (steps + 1)
        | Some (Declare_blockers _) ->
          let%bind () = submit acting_seat (Declare_blockers { assignments = [] }) in
          loop (steps + 1)
        | Some (Choose_options _) ->
          let%bind () = submit acting_seat (Choose_option_indices { indices = [ 0 ] }) in
          loop (steps + 1)
        | Some (Opening_hand _) ->
          let%bind () = submit acting_seat (Choose_option_indices { indices = [ 0 ] }) in
          loop (steps + 1))
    in
    let%bind () = loop 0 in
    assert !checked_turn_up_preview;
    assert !checked_attack_log;
    assert !checked_stack_arrows;
    (* Review #4 P1 #3: Persisted_state round-trip preserves face_down_id_encoding across
       repeated restore -> export -> restore cycles! *)
    let exported = Rules_session.export_persisted_state session in
    [%test_eq: Quadrille_pod.Replay_journal.Face_down_id_encoding.t option]
      (Some Quadrille_pod.Replay_journal.Face_down_id_encoding.Disjoint_public_ids_v2)
      exported.face_down_id_encoding;
    let%bind restored1 =
      Rules_session.restore
        ~room_code:"vtt-disguise-review2"
        ~bot_think_delay:Time_ns.Span.zero
        ~persisted:exported
        ~on_update
        ~on_bots_changed
        ()
      >>| Result.ok_or_failwith
    in
    let exported2 = Rules_session.export_persisted_state restored1 in
    [%test_eq: Quadrille_pod.Replay_journal.Face_down_id_encoding.t option]
      exported.face_down_id_encoding
      exported2.face_down_id_encoding;
    let%bind restored2 =
      Rules_session.restore
        ~room_code:"vtt-disguise-review2"
        ~bot_think_delay:Time_ns.Span.zero
        ~persisted:exported2
        ~on_update
        ~on_bots_changed
        ()
      >>| Result.ok_or_failwith
    in
    (* Also verify unversioned [face_down_id_encoding = None] restores, records the
       resolved encoding on re-export, and survives a second restore! *)
    let unversioned = { exported with face_down_id_encoding = None } in
    let%bind restored_unv1 =
      Rules_session.restore
        ~room_code:"vtt-disguise-review2"
        ~bot_think_delay:Time_ns.Span.zero
        ~persisted:unversioned
        ~on_update
        ~on_bots_changed
        ()
      >>| Result.ok_or_failwith
    in
    let exported_unv2 = Rules_session.export_persisted_state restored_unv1 in
    assert (Option.is_some exported_unv2.face_down_id_encoding);
    let%bind restored_unv2 =
      Rules_session.restore
        ~room_code:"vtt-disguise-review2"
        ~bot_think_delay:Time_ns.Span.zero
        ~persisted:exported_unv2
        ~on_update
        ~on_bots_changed
        ()
      >>| Result.ok_or_failwith
    in
    (* Review #5 Test Nit #2 + Review #6 P1 #2/#3: Verify exported replay journal from
       restored session, AND verify a continued legacy session (restoring a historical
       unversioned pre-redacted save, checking spectator log redaction, continuing live
       play, re-exporting, 2nd restore, and journal verify)! *)
    let exported_journal = Rules_session.export_replay_journal restored_unv2 in
    assert (Result.is_ok (Rules_session.verify_replay_journal ~check_invariants:true exported_journal));
    (* Continue live play on restored_unv2 (pass once), re-export, 2nd restore, and
       verify journal! *)
    let st_cont0 =
      Rules_session.project_rules_state ~viewer:(Viewer.Seat 0) ~seats_readiness:[] restored_unv2
    in
    let st_cont1 =
      Rules_session.project_rules_state ~viewer:(Viewer.Seat 1) ~seats_readiness:[] restored_unv2
    in
    let cont_seat, cont_st =
      if Option.is_some st_cont0.pending_prompt then 0, st_cont0 else 1, st_cont1
    in
    let%bind () =
      match cont_st.decision_id with
      | None -> return ()
      | Some did ->
        Rules_session.apply_human_action
          restored_unv2
          ~seat:cont_seat
          ~decision_id:did
          (Pass { standing_yield = None })
        |> Result.ok_or_failwith;
        Rules_session.advance_until_human_or_done restored_unv2
    in
    let exported_cont = Rules_session.export_persisted_state restored_unv2 in
    let%map restored_cont =
      Rules_session.restore
        ~room_code:"vtt-disguise-review2"
        ~bot_think_delay:Time_ns.Span.zero
        ~persisted:exported_cont
        ~on_update
        ~on_bots_changed
        ()
      >>| Result.ok_or_failwith
    in
    let cont_journal = Rules_session.export_replay_journal restored_cont in
    assert (Result.is_ok (Rules_session.verify_replay_journal ~check_invariants:true cont_journal));
    let spec_logs = Rules_session.full_log_for_viewer restored_cont Viewer.Spectator in
    assert (
      not
        (List.exists spec_logs ~f:(fun l ->
           String.is_substring l.text ~substring:"Coveted Falcon")));
    Rules_session.close restored_cont;
    Rules_session.close restored_unv2;
    Rules_session.close restored_unv1;
    Rules_session.close restored2;
    Rules_session.close restored1;
    Rules_session.close session)
;;

let%test_unit "Review #12 P1 #1: restored pre-Track-B Kambal VTT save persists rules \
               boundary, re-exports cleanly, switches live play to current Track B \
               rules, and survives continued save/restore/verify"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let island =
      { Quadrille_protocol.Card.Oracle_card.name = "Island"
      ; mana_cost = Quadrille_protocol.Card.Mana_cost.zero
      ; types = [ Land ]
      ; is_legendary = false
      ; color_identity = [ U ]
      ; oracle_text = "{T}: Add {U}."
      ; power = None
      ; toughness = None
      ; keywords = []
      ; effect_spec = Basic_or_dual_land [ U ]
      }
    in
    let cmd_tower =
      { Quadrille_protocol.Card.Oracle_card.name = "Command Tower"
      ; mana_cost = Quadrille_protocol.Card.Mana_cost.zero
      ; types = [ Land ]
      ; is_legendary = false
      ; color_identity = []
      ; oracle_text = "{T}: Add one mana of any color in your commander's color identity."
      ; power = None
      ; toughness = None
      ; keywords = []
      ; effect_spec = Basic_or_dual_land [ W; B ]
      }
    in
    let opt_card =
      { Quadrille_protocol.Card.Oracle_card.name = "Opt"
      ; mana_cost = Quadrille_protocol.Card.Mana_cost.make [ U ]
      ; types = [ Instant ]
      ; is_legendary = false
      ; color_identity = [ U ]
      ; oracle_text = "Scry 1. Draw a card."
      ; power = None
      ; toughness = None
      ; keywords = []
      ; effect_spec = External
      }
    in
    let kambal_card =
      { Quadrille_protocol.Card.Oracle_card.name = "Kambal, Consul of Allocation"
      ; mana_cost = Quadrille_protocol.Card.Mana_cost.make ~generic:1 [ W; B ]
      ; types = [ Creature ]
      ; is_legendary = true
      ; color_identity = [ W; B ]
      ; oracle_text =
          "Whenever an opponent casts a noncreature spell, that player loses 2 life and \
           you gain 2 life."
      ; power = Some 2
      ; toughness = Some 3
      ; keywords = []
      ; effect_spec = External
      }
    in
    let zedruu_cmd =
      { Quadrille_protocol.Card.Oracle_card.name = "Zedruu the Greathearted"
      ; mana_cost = Quadrille_protocol.Card.Mana_cost.make ~generic:1 [ U; R; W ]
      ; types = [ Creature ]
      ; is_legendary = true
      ; color_identity = [ U; R; W ]
      ; oracle_text = ""
      ; power = Some 2
      ; toughness = Some 4
      ; keywords = []
      ; effect_spec = Vanilla_creature
      }
    in
    let d0 : Quadrille_rules.Deck.t =
      { name = "OptCaster"
      ; commander = zedruu_cmd
      ; partner = None
      ; mainboard =
          List.init 50 ~f:(fun _ -> island) @ List.init 49 ~f:(fun _ -> opt_card)
      ; attractions = []
      ; wishboard = []
      ; primer = ""
      }
    in
    let d1 : Quadrille_rules.Deck.t =
      { name = "KambalPlayer"
      ; commander = kambal_card
      ; partner = None
      ; mainboard = List.init 99 ~f:(fun _ -> cmd_tower)
      ; attractions = []
      ; wishboard = []
      ; primer = ""
      }
    in
    let decks = [ Quadrille_protocol.Seat.Seat_0, d0; Seat_1, d1 ] in
    let legacy_game_id =
      Quadrille_protocol.Ids.Game_id.of_int
        (Int.abs (String.hash "vtt-legacy-kambal-r12") lxor 79155)
    in
    let leg_eng =
      Quadrille_rules.Cr_engine.create
        ~game_id:legacy_game_id
        ~seed:79155
        ~max_turns:10
        ~enable_talk:true
        ~opening_mulligans:true
        ~decks
        ()
      |> Result.ok_or_failwith
    in
    Quadrille_rules.Cr_engine.Inspect.set_legacy_pre_track_b_rules leg_eng true;
    let leg_rec =
      Quadrille_pod.Replay_journal.Recorder.create
        ~game_id:legacy_game_id
        ~seed:79155
        ~max_turns:10
        ~enable_talk:true
        ~opening_mulligans:true
        ~decks
        ()
    in
    let saw_legacy_drain = ref false in
    let rec drive_legacy steps =
      if steps >= 800 || !saw_legacy_drain
      then ()
      else (
        match Quadrille_rules.Cr_engine.advance leg_eng with
        | Finished _ -> ()
        | Needs_talk { trigger; seats_to_ask } ->
          Quadrille_pod.Replay_journal.Recorder.record_advance_talk leg_rec ~trigger;
          List.iter seats_to_ask ~f:(fun seat ->
            Quadrille_rules.Cr_engine.record_speech
              leg_eng
              seat
              trigger
              Quadrille_protocol.Table_talk.Submission.Silent;
            Quadrille_pod.Replay_journal.Recorder.record_talk
              leg_rec
              ~seat
              ~trigger
              ~submission:Quadrille_protocol.Table_talk.Submission.Silent
              ());
          drive_legacy (steps + 1)
        | Needs_decision { seat; prompt; _ } ->
          let action =
            match prompt with
            | Priority legal_choices ->
              let find_idx pred =
                List.find_mapi legal_choices ~f:(fun i c -> Option.some_if (pred c) i)
              in
              let kambal_on_board =
                List.exists (Quadrille_rules.Cr_engine.Inspect.battlefield leg_eng) ~f:(fun o ->
                  Quadrille_protocol.Seat.equal o.controller Seat_1
                  && String.is_substring
                       (Quadrille_rules.Cr_types.Cr_object.physical_name o)
                       ~substring:"Kambal")
              in
              (match
                 find_idx (function
                   | Quadrille_protocol.Action.Legal_choice.Play_land _ -> true
                   | _ -> false)
               with
               | Some i ->
                 Quadrille_protocol.Action.Choose_legal_index
                   { index = i; mana_constraint = None }
               | None ->
                 (match
                    find_idx (function
                      | Cast_spell { card_name; _ } ->
                        String.is_substring card_name ~substring:"Kambal"
                        || (kambal_on_board
                            && String.is_substring card_name ~substring:"Opt")
                      | _ -> false)
                  with
                  | Some i -> Choose_legal_index { index = i; mana_constraint = None }
                  | None -> Pass { standing_yield = None }))
            | _ -> Quadrille_rules.Cr_engine.fallback_action leg_eng prompt
          in
          let ok = Result.is_ok (Quadrille_rules.Cr_engine.apply_action leg_eng seat action) in
          Quadrille_pod.Replay_journal.Recorder.record_action
            leg_rec
            ~seat
            ~action
            ~expected_ok:ok;
          assert ok;
          if List.exists (Quadrille_rules.Cr_engine.events leg_eng) ~f:(fun (ev : Quadrille_protocol.Event.t) ->
               match ev.payload with
               | Stack_resolved { effect_summary; _ } ->
                 String.is_prefix effect_summary ~prefix:"Drained Seat_"
               | _ -> false)
          then saw_legacy_drain := true;
          drive_legacy (steps + 1))
    in
    drive_legacy 0;
    assert !saw_legacy_drain;
    let legacy_steps = Quadrille_pod.Replay_journal.Recorder.steps leg_rec in
    let legacy_trace =
      Quadrille_pod.Replay_journal.engine_event_trace
        (Quadrille_rules.Cr_engine.events leg_eng)
    in
    let mk_seat_wire seat name (deck : Quadrille_rules.Deck.t) =
      { Rules_session.Persisted_state.Seat_wire.seat
      ; name
      ; deck =
          { deck
          ; card_art = []
          ; commander_name = deck.commander.name
          ; deck_name = deck.name
          }
      ; bot = None
      }
    in
    let persisted_legacy : Rules_session.Persisted_state.t =
      { seed = 79155
      ; max_turns = 10
      ; initial_version = 1
      ; current_version = None
      ; initial_log_id = 1
      ; seats = [ mk_seat_wire 0 "Seat_0" d0; mk_seat_wire 1 "Seat_1" d1 ]
      ; extra_defs = []
      ; steps = legacy_steps
      ; chat_messages = []
      ; expected_outcome = None
      ; round_mulligans = true
      ; face_down_id_encoding = None
      ; legacy_pre_track_b_until_step = None
      ; snapshot_step_count = Some (List.length legacy_steps)
      ; snapshot_step_digest =
          Some (Quadrille_pod.Replay_journal.compute_step_digest legacy_steps)
      ; snapshot_engine_event_count = Some (List.length legacy_trace)
      ; snapshot_event_digest =
          Some (Quadrille_pod.Replay_journal.snapshot_digest ~legacy_counters:false legacy_trace)
      }
    in
    let on_update ~new_logs:_ = ()
    and on_bots_changed () = () in
    (* 1. Initial restore of genuine unversioned pre-Track-B Kambal save succeeds. *)
    let%bind session1 =
      Rules_session.restore
        ~room_code:"vtt-legacy-kambal-r12"
        ~bot_think_delay:Time_ns.Span.zero
        ~persisted:persisted_legacy
        ~on_update
        ~on_bots_changed
        ()
      >>| Result.ok_or_failwith
    in
    (* 2. Exported Persisted_state stamps the rules boundary independently, journal
       verifies, AND second restore succeeds! *)
    let exp1 = Rules_session.export_persisted_state session1 in
    [%test_eq: int option] (Some (List.length legacy_steps)) exp1.legacy_pre_track_b_until_step;
    let j1 = Rules_session.export_replay_journal session1 in
    assert (Result.is_ok (Rules_session.verify_replay_journal ~check_invariants:true j1));
    let%bind session2 =
      Rules_session.restore
        ~room_code:"vtt-legacy-kambal-r12"
        ~bot_think_delay:Time_ns.Span.zero
        ~persisted:exp1
        ~on_update
        ~on_bots_changed
        ()
      >>| Result.ok_or_failwith
    in
    (* 3. Continue live play on restored session2 until another Opt triggers Kambal ->
       verify live play uses current Track B wording ("Kambal drain 2"), then re-save,
       re-restore, and verify the mixed historical+current journal! *)
    let%bind () = Rules_session.advance_until_human_or_done session2 in
    let state_of s seat =
      Rules_session.project_rules_state ~viewer:(Viewer.Seat seat) ~seats_readiness:[] s
    in
    let saw_current_kambal = ref false in
    let rec continue_live steps =
      if steps >= 120 || !saw_current_kambal
      then return ()
      else (
        let st0 = state_of session2 0 in
        let st1 = state_of session2 1 in
        let acting_opt =
          if Option.is_some st0.pending_prompt
          then Some (0, st0)
          else if Option.is_some st1.pending_prompt
          then Some (1, st1)
          else None
        in
        match acting_opt with
        | None -> return ()
        | Some (seat, st) ->
          let did = Option.value_exn st.decision_id in
          let action =
            match st.pending_prompt with
            | Some (Priority { choices }) ->
              let opt_choice =
                List.find_map choices ~f:(fun c ->
                  match c.kind with
                  | Protocol.Rules_legal_choice.Cast_spell { card_name; _ }
                    when String.is_substring card_name ~substring:"Opt" -> Some c.index
                  | _ -> None)
              in
              (match opt_choice with
               | Some idx -> Protocol.Rules_action.Choose_legal_index { index = idx }
               | None -> Pass { standing_yield = None })
            | Some (Choose_options _) -> Choose_option_indices { indices = [ 0 ] }
            | _ -> Pass { standing_yield = None }
          in
          Rules_session.apply_human_action session2 ~seat ~decision_id:did action
          |> Result.ok_or_failwith;
          let%bind () = Rules_session.advance_until_human_or_done session2 in
          let j_now = Rules_session.export_replay_journal session2 in
          if List.exists j_now.events ~f:(fun (ev : Quadrille_protocol.Event.t) ->
               match ev.payload with
               | Stack_resolved { effect_summary; _ } ->
                 String.equal effect_summary "Kambal drain 2"
               | _ -> false)
          then saw_current_kambal := true;
          continue_live (steps + 1))
    in
    let%bind () = continue_live 0 in
    assert !saw_current_kambal;
    let exp_cont = Rules_session.export_persisted_state session2 in
    let j_cont = Rules_session.export_replay_journal session2 in
    assert (Result.is_ok (Rules_session.verify_replay_journal ~check_invariants:true j_cont));
    (* Review #13 P2 #2: Out-of-bounds legacy_pre_track_b_until_step cutoffs are rejected
       by BOTH Rules_session.restore and Replay_journal.verify. *)
    assert (
      Result.is_error
        (Rules_session.verify_replay_journal
           ~check_invariants:true
           { j_cont with legacy_pre_track_b_until_step = Some (List.length j_cont.steps + 5) }));
    assert (
      Result.is_error
        (Rules_session.verify_replay_journal
           ~check_invariants:true
           { j_cont with legacy_pre_track_b_until_step = Some (-1) }));
    let%bind bad_future_res =
      Rules_session.restore
        ~room_code:"vtt-legacy-kambal-r12"
        ~bot_think_delay:Time_ns.Span.zero
        ~persisted:
          { exp_cont with
            legacy_pre_track_b_until_step = Some (List.length exp_cont.steps + 10)
          }
        ~on_update
        ~on_bots_changed
        ()
    in
    assert (Result.is_error bad_future_res);
    (* Review #13 P1 #1: Unversioned historical snapshot with a historical WAL tail
       (snapshot_step_count < total steps, Kambal in WAL tail) still restores ALL
       historical steps under pre-Track-B wording ("Drained Seat_0 for 2") and stamps
       legacy_pre_track_b_until_step = Some (List.length legacy_steps). *)
    let wal_tail_persisted =
      let snap_prefix_len = Int.max 0 (List.length legacy_steps - 5) in
      let snap_prefix = List.take legacy_steps snap_prefix_len in
      { persisted_legacy with
        snapshot_step_count = Some snap_prefix_len
      ; snapshot_step_digest =
          Some (Quadrille_pod.Replay_journal.compute_step_digest snap_prefix)
      ; snapshot_engine_event_count = None
      ; snapshot_event_digest = None
      }
    in
    let%bind session_wal =
      Rules_session.restore
        ~room_code:"vtt-legacy-kambal-r12"
        ~bot_think_delay:Time_ns.Span.zero
        ~persisted:wal_tail_persisted
        ~on_update
        ~on_bots_changed
        ()
      >>| Result.ok_or_failwith
    in
    let exp_wal = Rules_session.export_persisted_state session_wal in
    [%test_eq: int option]
      (Some (List.length legacy_steps))
      exp_wal.legacy_pre_track_b_until_step;
    let j_wal = Rules_session.export_replay_journal session_wal in
    assert (
      List.exists j_wal.events ~f:(fun (ev : Quadrille_protocol.Event.t) ->
        match ev.payload with
        | Stack_resolved { effect_summary; _ } ->
          String.is_prefix effect_summary ~prefix:"Drained Seat_"
        | _ -> false));
    assert (Result.is_ok (Rules_session.verify_replay_journal ~check_invariants:true j_wal));
    (* Review #14 P2 #6: Unversioned (face_down_id_encoding = None) journals validate
       legacy_pre_track_b_until_step BEFORE fallback and NEVER override an explicit
       cutoff (e.g. Some 0 on a pre-Track-B Kambal journal must fail instead of falling
       back to total_steps; Some (-1) or Some 1 on a 0-step unversioned journal must be
       rejected). *)
    let unversioned_kambal_j =
      { j1 with face_down_id_encoding = None; public_face_down_ids = false }
    in
    assert (
      Result.is_error
        (Rules_session.verify_replay_journal
           ~check_invariants:true
           { unversioned_kambal_j with legacy_pre_track_b_until_step = Some 0 }));
    assert (
      Result.is_error
        (Rules_session.verify_replay_journal
           ~check_invariants:true
           { unversioned_kambal_j with
             steps = []
           ; legacy_pre_track_b_until_step = Some (-1)
           }));
    assert (
      Result.is_error
        (Rules_session.verify_replay_journal
           ~check_invariants:true
           { unversioned_kambal_j with
             steps = []
           ; legacy_pre_track_b_until_step = Some 1
           }));
    let%map session3 =
      Rules_session.restore
        ~room_code:"vtt-legacy-kambal-r12"
        ~bot_think_delay:Time_ns.Span.zero
        ~persisted:exp_cont
        ~on_update
        ~on_bots_changed
        ()
      >>| Result.ok_or_failwith
    in
    Rules_session.close session_wal;
    Rules_session.close session3;
    Rules_session.close session2;
    Rules_session.close session1)
;;

let%test_unit "Review #15 P1 #1: migrated legacy session advanced at exact cutoff step \
               (Sink into Stupor + Opt auto-pass) verifies and restores cleanly before \
               next human action"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let island =
      { Quadrille_protocol.Card.Oracle_card.name = "Island"
      ; mana_cost = Quadrille_protocol.Card.Mana_cost.zero
      ; types = [ Land ]
      ; is_legendary = false
      ; color_identity = [ U ]
      ; oracle_text = "{T}: Add {U}."
      ; power = None
      ; toughness = None
      ; keywords = []
      ; effect_spec = Basic_or_dual_land [ U ]
      }
    in
    let opt_card =
      { Quadrille_protocol.Card.Oracle_card.name = "Opt"
      ; mana_cost = Quadrille_protocol.Card.Mana_cost.make [ U ]
      ; types = [ Instant ]
      ; is_legendary = false
      ; color_identity = [ U ]
      ; oracle_text = "Scry 1. Draw a card."
      ; power = None
      ; toughness = None
      ; keywords = []
      ; effect_spec = External
      }
    in
    let sink_card =
      { Quadrille_protocol.Card.Oracle_card.name = "Sink into Stupor"
      ; mana_cost = Quadrille_protocol.Card.Mana_cost.make ~generic:1 [ U; U ]
      ; types = [ Instant ]
      ; is_legendary = false
      ; color_identity = [ U ]
      ; oracle_text =
          "Return target spell or nonland permanent an opponent controls to its owner's \
           hand."
      ; power = None
      ; toughness = None
      ; keywords = []
      ; effect_spec = External
      }
    in
    let zedruu_cmd =
      { Quadrille_protocol.Card.Oracle_card.name = "Zedruu the Greathearted"
      ; mana_cost = Quadrille_protocol.Card.Mana_cost.make ~generic:1 [ U; R; W ]
      ; types = [ Creature ]
      ; is_legendary = true
      ; color_identity = [ U; R; W ]
      ; oracle_text = ""
      ; power = Some 2
      ; toughness = Some 4
      ; keywords = []
      ; effect_spec = Vanilla_creature
      }
    in
    let d0 : Quadrille_rules.Deck.t =
      { name = "SinkOpt"
      ; commander = zedruu_cmd
      ; partner = None
      ; mainboard =
          List.init 60 ~f:(fun _ -> island)
          @ List.init 20 ~f:(fun _ -> opt_card)
          @ List.init 19 ~f:(fun _ -> sink_card)
      ; attractions = []
      ; wishboard = []
      ; primer = ""
      }
    in
    let d1 : Quadrille_rules.Deck.t =
      { name = "Islands"
      ; commander = zedruu_cmd
      ; partner = None
      ; mainboard = List.init 99 ~f:(fun _ -> island)
      ; attractions = []
      ; wishboard = []
      ; primer = ""
      }
    in
    let decks = [ Quadrille_protocol.Seat.Seat_0, d0; Seat_1, d1 ] in
    let game_id =
      Quadrille_protocol.Ids.Game_id.of_int
        (Int.abs (String.hash "vtt-legacy-cutoff-r15") lxor 1701)
    in
    let leg_eng =
      Quadrille_rules.Cr_engine.create
        ~game_id
        ~seed:1701
        ~max_turns:12
        ~enable_talk:true
        ~opening_mulligans:true
        ~decks
        ()
      |> Result.ok_or_failwith
    in
    Quadrille_rules.Cr_engine.Inspect.set_legacy_pre_track_b_rules leg_eng true;
    let leg_rec =
      Quadrille_pod.Replay_journal.Recorder.create
        ~game_id
        ~seed:1701
        ~max_turns:12
        ~enable_talk:true
        ~opening_mulligans:true
        ~decks
        ()
    in
    let reached_sink_only_prompt = ref false in
    let rec drive steps =
      if steps >= 600 || !reached_sink_only_prompt
      then ()
      else (
        match Quadrille_rules.Cr_engine.advance leg_eng with
        | Finished _ -> ()
        | Needs_talk { trigger; seats_to_ask } ->
          Quadrille_pod.Replay_journal.Recorder.record_advance_talk leg_rec ~trigger;
          List.iter seats_to_ask ~f:(fun seat ->
            Quadrille_rules.Cr_engine.record_speech
              leg_eng
              seat
              trigger
              Quadrille_protocol.Table_talk.Submission.Silent;
            Quadrille_pod.Replay_journal.Recorder.record_talk
              leg_rec
              ~seat
              ~trigger
              ~submission:Quadrille_protocol.Table_talk.Submission.Silent
              ());
          drive (steps + 1)
        | Needs_decision { seat; prompt; _ } ->
          let is_sink_only =
            match prompt with
            | Priority choices when Quadrille_protocol.Seat.equal seat Seat_0 ->
              let non_pass =
                List.filter choices ~f:(function
                  | Quadrille_protocol.Action.Legal_choice.Pass -> false
                  | _ -> true)
              in
              (not (List.is_empty non_pass))
              && List.for_all non_pass ~f:(function
                | Cast_spell { card_name; _ } ->
                  String.is_substring card_name ~substring:"Sink into Stupor"
                | _ -> false)
            | _ -> false
          in
          if is_sink_only
          then reached_sink_only_prompt := true
          else (
            let action =
              match prompt with
              | Priority choices ->
                let find_idx pred =
                  List.find_mapi choices ~f:(fun i c -> Option.some_if (pred c) i)
                in
                (match
                   find_idx (function
                     | Play_land _ -> true
                     | _ -> false)
                 with
                 | Some i ->
                   Quadrille_protocol.Action.Choose_legal_index
                     { index = i; mana_constraint = None }
                 | None ->
                   let lands =
                     List.count (Quadrille_rules.Cr_engine.Inspect.battlefield leg_eng) ~f:(fun o ->
                       Quadrille_protocol.Seat.equal o.controller Seat_0)
                   in
                   let has_sink =
                     List.exists (Quadrille_rules.Cr_engine.Inspect.hand leg_eng Seat_0) ~f:(fun o ->
                       String.equal
                         (Quadrille_rules.Cr_types.Cr_object.physical_name o)
                         "Sink into Stupor")
                   in
                   if Quadrille_protocol.Seat.equal seat Seat_0 && lands >= 4 && has_sink
                   then (
                     match
                       find_idx (function
                         | Cast_spell { card_name; _ } ->
                           String.is_substring card_name ~substring:"Opt"
                         | _ -> false)
                     with
                     | Some i -> Choose_legal_index { index = i; mana_constraint = None }
                     | None -> Pass { standing_yield = None })
                   else Pass { standing_yield = None })
              | _ -> Quadrille_rules.Cr_engine.fallback_action leg_eng prompt
            in
            let ok = Result.is_ok (Quadrille_rules.Cr_engine.apply_action leg_eng seat action) in
            Quadrille_pod.Replay_journal.Recorder.record_action
              leg_rec
              ~seat
              ~action
              ~expected_ok:ok;
            assert ok;
            drive (steps + 1)))
    in
    drive 0;
    assert !reached_sink_only_prompt;
    let legacy_steps = Quadrille_pod.Replay_journal.Recorder.steps leg_rec in
    let legacy_trace =
      Quadrille_pod.Replay_journal.engine_event_trace
        (Quadrille_rules.Cr_engine.events leg_eng)
    in
    let mk_seat_wire seat name (deck : Quadrille_rules.Deck.t) =
      { Rules_session.Persisted_state.Seat_wire.seat
      ; name
      ; deck =
          { deck
          ; card_art = []
          ; commander_name = deck.commander.name
          ; deck_name = deck.name
          }
      ; bot = None
      }
    in
    let persisted_legacy : Rules_session.Persisted_state.t =
      { seed = 1701
      ; max_turns = 12
      ; initial_version = 1
      ; current_version = None
      ; initial_log_id = 1
      ; seats = [ mk_seat_wire 0 "Seat_0" d0; mk_seat_wire 1 "Seat_1" d1 ]
      ; extra_defs = []
      ; steps = legacy_steps
      ; chat_messages = []
      ; expected_outcome = None
      ; round_mulligans = true
      ; face_down_id_encoding = None
      ; legacy_pre_track_b_until_step = None
      ; snapshot_step_count = Some (List.length legacy_steps)
      ; snapshot_step_digest =
          Some (Quadrille_pod.Replay_journal.compute_step_digest legacy_steps)
      ; snapshot_engine_event_count = Some (List.length legacy_trace)
      ; snapshot_event_digest =
          Some
            (Quadrille_pod.Replay_journal.snapshot_digest
               ~legacy_counters:false
               legacy_trace)
      }
    in
    let on_update ~new_logs:_ = ()
    and on_bots_changed () = () in
    let%bind session1 =
      Rules_session.restore
        ~room_code:"vtt-legacy-cutoff-r15"
        ~bot_think_delay:Time_ns.Span.zero
        ~persisted:persisted_legacy
        ~on_update
        ~on_bots_changed
        ()
      >>| Result.ok_or_failwith
    in
    (* Immediately after restore (before live advance): journal verifies at legacy count. *)
    let j_before = Rules_session.export_replay_journal session1 in
    assert (
      Result.is_ok (Rules_session.verify_replay_journal ~check_invariants:true j_before));
    (* Advance live under current rules WITHOUT submitting any new action: Sink into
       Stupor self-target is gone, so Seat_0 auto-passes into Opt's Scry prompt! *)
    let%bind () = Rules_session.advance_until_human_or_done session1 in
    let st_after =
      Rules_session.project_rules_state
        ~viewer:(Viewer.Seat 0)
        ~seats_readiness:[]
        session1
    in
    (match st_after.pending_prompt with
     | Some (Choose_options _) -> ()
     | _ -> failwith "Expected Opt Scry prompt after live cutoff advance");
    let j_after = Rules_session.export_replay_journal session1 in
    assert (j_after.engine_event_count > j_before.engine_event_count);
    assert (
      Result.is_ok (Rules_session.verify_replay_journal ~check_invariants:true j_after));
    let exp_after = Rules_session.export_persisted_state session1 in
    let%map session2 =
      Rules_session.restore
        ~room_code:"vtt-legacy-cutoff-r15"
        ~bot_think_delay:Time_ns.Span.zero
        ~persisted:exp_after
        ~on_update
        ~on_bots_changed
        ()
      >>| Result.ok_or_failwith
    in
    Rules_session.close session2;
    Rules_session.close session1)
;;

let%test_unit "Review #16 P1 #1: migrated legacy room rejects post-cutoff physical \
               combat IDs consistently across live play, journal verification, and \
               second restore"
  =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let island =
      { Quadrille_protocol.Card.Oracle_card.name = "Island"
      ; mana_cost = Quadrille_protocol.Card.Mana_cost.zero
      ; types = [ Land ]
      ; is_legendary = false
      ; color_identity = [ U ]
      ; oracle_text = "{T}: Add {U}."
      ; power = None
      ; toughness = None
      ; keywords = []
      ; effect_spec = Basic_or_dual_land [ U ]
      }
    in
    let falcon =
      { Quadrille_protocol.Card.Oracle_card.name = "Coveted Falcon"
      ; mana_cost = Quadrille_protocol.Card.Mana_cost.make ~generic:1 [ U; U ]
      ; types = [ Artifact; Creature ]
      ; is_legendary = false
      ; color_identity = [ U ]
      ; oracle_text = "Flying\nDisguise {1}{U}"
      ; power = Some 1
      ; toughness = Some 4
      ; keywords = [ Flying ]
      ; effect_spec = External
      }
    in
    let zedruu_cmd =
      { Quadrille_protocol.Card.Oracle_card.name = "Zedruu the Greathearted"
      ; mana_cost = Quadrille_protocol.Card.Mana_cost.make ~generic:1 [ U; R; W ]
      ; types = [ Creature ]
      ; is_legendary = true
      ; color_identity = [ U; R; W ]
      ; oracle_text = ""
      ; power = Some 2
      ; toughness = Some 4
      ; keywords = []
      ; effect_spec = Vanilla_creature
      }
    in
    let d0 : Quadrille_rules.Deck.t =
      { name = "FalconAttacker"
      ; commander = zedruu_cmd
      ; partner = None
      ; mainboard =
          List.init 60 ~f:(fun _ -> island) @ List.init 39 ~f:(fun _ -> falcon)
      ; attractions = []
      ; wishboard = []
      ; primer = ""
      }
    in
    let memnite =
      { Quadrille_protocol.Card.Oracle_card.name = "Memnite"
      ; mana_cost = Quadrille_protocol.Card.Mana_cost.zero
      ; types = [ Artifact; Creature ]
      ; is_legendary = false
      ; color_identity = []
      ; oracle_text = ""
      ; power = Some 1
      ; toughness = Some 1
      ; keywords = []
      ; effect_spec = Vanilla_creature
      }
    in
    let d1 : Quadrille_rules.Deck.t =
      { name = "Defender"
      ; commander = zedruu_cmd
      ; partner = None
      ; mainboard =
          List.init 60 ~f:(fun _ -> island) @ List.init 39 ~f:(fun _ -> memnite)
      ; attractions = []
      ; wishboard = []
      ; primer = ""
      }
    in
    let decks = [ Quadrille_protocol.Seat.Seat_0, d0; Seat_1, d1 ] in
    let game_id =
      Quadrille_protocol.Ids.Game_id.of_int
        (Int.abs (String.hash "vtt-legacy-combat-r16") lxor 1701)
    in
    let leg_eng =
      Quadrille_rules.Cr_engine.create
        ~game_id
        ~seed:1701
        ~max_turns:12
        ~enable_talk:true
        ~opening_mulligans:true
        ~decks
        ()
      |> Result.ok_or_failwith
    in
    Quadrille_rules.Cr_engine.Inspect.set_legacy_pre_track_b_rules leg_eng true;
    let leg_rec =
      Quadrille_pod.Replay_journal.Recorder.create
        ~game_id
        ~seed:1701
        ~max_turns:12
        ~enable_talk:true
        ~opening_mulligans:true
        ~decks
        ()
    in
    (* Record just the 2 opening hand keeps under legacy rules (cutoff = 2). *)
    let rec keep_opening kept =
      if kept >= 2
      then ()
      else (
        match Quadrille_rules.Cr_engine.advance leg_eng with
        | Needs_decision { seat; prompt; _ } ->
          let action = Quadrille_rules.Cr_engine.fallback_action leg_eng prompt in
          let ok = Result.is_ok (Quadrille_rules.Cr_engine.apply_action leg_eng seat action) in
          Quadrille_pod.Replay_journal.Recorder.record_action
            leg_rec
            ~seat
            ~action
            ~expected_ok:ok;
          assert ok;
          keep_opening (kept + 1)
        | _ -> failwith "Expected opening keep decision")
    in
    keep_opening 0;
    let legacy_steps = Quadrille_pod.Replay_journal.Recorder.steps leg_rec in
    let legacy_trace =
      Quadrille_pod.Replay_journal.engine_event_trace
        (Quadrille_rules.Cr_engine.events leg_eng)
    in
    let mk_seat_wire seat name (deck : Quadrille_rules.Deck.t) =
      { Rules_session.Persisted_state.Seat_wire.seat
      ; name
      ; deck =
          { deck
          ; card_art = []
          ; commander_name = deck.commander.name
          ; deck_name = deck.name
          }
      ; bot = None
      }
    in
    let persisted_legacy : Rules_session.Persisted_state.t =
      { seed = 1701
      ; max_turns = 12
      ; initial_version = 1
      ; current_version = None
      ; initial_log_id = 1
      ; seats = [ mk_seat_wire 0 "Seat_0" d0; mk_seat_wire 1 "Seat_1" d1 ]
      ; extra_defs = []
      ; steps = legacy_steps
      ; chat_messages = []
      ; expected_outcome = None
      ; round_mulligans = true
      ; face_down_id_encoding = None
      ; legacy_pre_track_b_until_step = None
      ; snapshot_step_count = Some (List.length legacy_steps)
      ; snapshot_step_digest =
          Some (Quadrille_pod.Replay_journal.compute_step_digest legacy_steps)
      ; snapshot_engine_event_count = Some (List.length legacy_trace)
      ; snapshot_event_digest =
          Some
            (Quadrille_pod.Replay_journal.snapshot_digest
               ~legacy_counters:false
               legacy_trace)
      }
    in
    let on_update ~new_logs:_ = ()
    and on_bots_changed () = () in
    (* Review #17 P1 #1: Also test the 7ee197f format ([face_down_id_encoding = Some
       Physical_legacy] with [legacy_pre_track_b_until_step = None]): restoring stamps
       the cutoff at [total_steps] so post-cutoff rejected physical combat IDs verify
       and restore cleanly too! *)
    let%bind () =
      Deferred.List.iter
        ~how:`Sequential
        [ None; Some Quadrille_pod.Replay_journal.Face_down_id_encoding.Physical_legacy ]
        ~f:(fun enc ->
          let persisted_start = { persisted_legacy with face_down_id_encoding = enc } in
          let%bind session1 =
            Rules_session.restore
              ~room_code:"vtt-legacy-combat-r16"
              ~bot_think_delay:Time_ns.Span.zero
              ~persisted:persisted_start
              ~on_update
              ~on_bots_changed
              ()
            >>| Result.ok_or_failwith
          in
          let%bind () = Rules_session.advance_until_human_or_done session1 in
          let state_of seat =
            Rules_session.project_rules_state
              ~viewer:(Viewer.Seat seat)
              ~seats_readiness:[]
              session1
          in
          let tested_reject = ref false in
          let last_attacker_phys_id = ref None in
          let rec play fuel =
            if fuel <= 0 || !tested_reject
            then return ()
            else (
              let st0 = state_of 0 in
              let st1 = state_of 1 in
              let acting =
                if Option.is_some st0.pending_prompt
                then Some (0, st0)
                else if Option.is_some st1.pending_prompt
                then Some (1, st1)
                else None
              in
              match acting with
              | None -> return ()
              | Some (seat, st) ->
                let did = Option.value_exn st.decision_id in
                (match st.pending_prompt with
                 | Some (Declare_attackers { eligible_attackers; _ }) ->
                   let assigns =
                     match seat, eligible_attackers with
                     | 0, aid :: _ ->
                       last_attacker_phys_id := Some aid;
                       [ { Protocol.Rules_attack_assignment.attacker = aid
                         ; defender = 1
                         }
                       ]
                     | _ -> []
                   in
                   Rules_session.apply_human_action
                     session1
                     ~seat
                     ~decision_id:did
                     (Declare_attackers { assignments = assigns })
                   |> Result.ok_or_failwith
                 | Some (Declare_blockers { incoming_attackers; eligible_blockers })
                   when seat = 1 ->
                   (match incoming_attackers, eligible_blockers, !last_attacker_phys_id with
                    | atk_id :: _, blk_id :: _, Some phys_id when atk_id >= 1_000_000 ->
                      assert (phys_id <> atk_id);
                      let bad_res =
                        Rules_session.apply_human_action
                          session1
                          ~seat:1
                          ~decision_id:did
                          (Declare_blockers
                             { assignments = [ { blocker = blk_id; attacker = phys_id } ]
                             })
                      in
                      assert (Result.is_error bad_res);
                      Rules_session.apply_human_action
                        session1
                        ~seat:1
                        ~decision_id:did
                        (Declare_blockers
                           { assignments = [ { blocker = blk_id; attacker = atk_id } ] })
                      |> Result.ok_or_failwith;
                      tested_reject := true
                    | _ ->
                      Rules_session.apply_human_action
                        session1
                        ~seat
                        ~decision_id:did
                        (Declare_blockers { assignments = [] })
                      |> Result.ok_or_failwith)
                 | Some (Priority { choices }) ->
                   let find_choice pred =
                     List.find_map choices ~f:(fun c -> Option.some_if (pred c.kind) c.index)
                   in
                   let act_choice =
                     match
                       find_choice (function
                         | Protocol.Rules_legal_choice.Play_land _ -> true
                         | _ -> false)
                     with
                     | Some idx -> Protocol.Rules_action.Choose_legal_index { index = idx }
                     | None ->
                       (match
                          find_choice (function
                            | Cast_spell { card_name; _ } ->
                              String.is_substring card_name ~substring:"Disguise"
                              || (seat = 1
                                  && String.is_substring card_name ~substring:"Memnite")
                            | _ -> false)
                        with
                        | Some idx -> Choose_legal_index { index = idx }
                        | None -> Pass { standing_yield = None })
                   in
                   Rules_session.apply_human_action session1 ~seat ~decision_id:did act_choice
                   |> Result.ok_or_failwith
                 | _ ->
                   Rules_session.apply_human_action
                     session1
                     ~seat
                     ~decision_id:did
                     (Pass { standing_yield = None })
                   |> Result.ok_or_failwith);
                let%bind () = Rules_session.advance_until_human_or_done session1 in
                play (fuel - 1))
          in
          let%bind () = play 400 in
          assert !tested_reject;
          let j = Rules_session.export_replay_journal session1 in
          assert (
            Result.is_ok (Rules_session.verify_replay_journal ~check_invariants:true j));
          let exp = Rules_session.export_persisted_state session1 in
          let%map session2 =
            Rules_session.restore
              ~room_code:"vtt-legacy-combat-r16"
              ~bot_think_delay:Time_ns.Span.zero
              ~persisted:exp
              ~on_update
              ~on_bots_changed
              ()
            >>| Result.ok_or_failwith
          in
          Rules_session.close session2;
          Rules_session.close session1)
    in
    return ())
;;

open! Core
open Quadrille_table
open Quadrille_table_server

(* -------------------------------------------------------------------------- *)
(* Compile-time exhaustive pattern-match witnesses (no wildcard `_`). *)
(* Under dune dev flags (-w @8), adding any constructor to these OCaml types *)
(* breaks compilation until this fixture generator is updated. *)
(* -------------------------------------------------------------------------- *)

let server_msg_tag : Protocol.Server_msg.t -> string = function
  | Welcome _ -> "Welcome"
  | View _ -> "View"
  | Manual_chat_delta _ -> "Manual_chat_delta"
  | Log _ -> "Log"
  | Bots _ -> "Bots"
  | Import_result _ -> "Import_result"
  | Compile_missing_progress _ -> "Compile_missing_progress"
  | Compile_missing_result _ -> "Compile_missing_result"
  | Engine_upgrade_result _ -> "Engine_upgrade_result"
  | Error _ -> "Error"
  | Pong _ -> "Pong"
  | Rules_state _ -> "Rules_state"
  | Payment_preview _ -> "Payment_preview"
;;

let client_msg_tag : Protocol.Client_msg.t -> string = function
  | Hello _ -> "Hello"
  | Command _ -> "Command"
  | Import_deck _ -> "Import_deck"
  | Add_bot _ -> "Add_bot"
  | Control_bot _ -> "Control_bot"
  | List_bot_presets _ -> "List_bot_presets"
  | Ping _ -> "Ping"
  | Set_rules_mode _ -> "Set_rules_mode"
  | Init_rules_mode _ -> "Init_rules_mode"
  | Load_preset_deck _ -> "Load_preset_deck"
  | Fill_bots_and_start_rules _ -> "Fill_bots_and_start_rules"
  | Start_rules_game _ -> "Start_rules_game"
  | Rules_action _ -> "Rules_action"
  | Preview_payment _ -> "Preview_payment"
  | Set_rules_standing_yield _ -> "Set_rules_standing_yield"
  | Set_rules_hold_priority _ -> "Set_rules_hold_priority"
  | Set_max_seats _ -> "Set_max_seats"
  | Compile_missing_cards _ -> "Compile_missing_cards"
  | Request_engine_upgrade _ -> "Request_engine_upgrade"
  | Reset_to_rules_lobby _ -> "Reset_to_rules_lobby"
;;

let command_tag : Types.Command.t -> string = function
  | Load_deck _ -> "Load_deck"
  | Move_object _ -> "Move_object"
  | Move_from_library _ -> "Move_from_library"
  | Reorder_library_top _ -> "Reorder_library_top"
  | Move_position _ -> "Move_position"
  | Move_positions _ -> "Move_positions"
  | Bring_to_front _ -> "Bring_to_front"
  | Reorder_hand _ -> "Reorder_hand"
  | Set_stack_count _ -> "Set_stack_count"
  | Declare_attackers _ -> "Declare_attackers"
  | Draw _ -> "Draw"
  | Shuffle _ -> "Shuffle"
  | Mill _ -> "Mill"
  | Look_top_library _ -> "Look_top_library"
  | Search_library -> "Search_library"
  | Close_library_view -> "Close_library_view"
  | Reveal_objects _ -> "Reveal_objects"
  | Reveal_hand _ -> "Reveal_hand"
  | Hide_reveal _ -> "Hide_reveal"
  | Tap _ -> "Tap"
  | Untap _ -> "Untap"
  | Untap_all _ -> "Untap_all"
  | Set_does_not_untap _ -> "Set_does_not_untap"
  | Set_object_counter _ -> "Set_object_counter"
  | Adjust_object_counter _ -> "Adjust_object_counter"
  | Set_player_counter _ -> "Set_player_counter"
  | Adjust_player_counter _ -> "Adjust_player_counter"
  | Set_life _ -> "Set_life"
  | Adjust_life _ -> "Adjust_life"
  | Adjust_commander_damage _ -> "Adjust_commander_damage"
  | Adjust_commander_casts _ -> "Adjust_commander_casts"
  | Create_token _ -> "Create_token"
  | Copy_object _ -> "Copy_object"
  | Remove_token _ -> "Remove_token"
  | Attach _ -> "Attach"
  | Detach _ -> "Detach"
  | Set_face_down _ -> "Set_face_down"
  | Transform _ -> "Transform"
  | Flip _ -> "Flip"
  | Change_controller _ -> "Change_controller"
  | Set_note _ -> "Set_note"
  | Cast _ -> "Cast"
  | Add_stack_placeholder _ -> "Add_stack_placeholder"
  | Add_target_arrow _ -> "Add_target_arrow"
  | Remove_target_arrow _ -> "Remove_target_arrow"
  | Clear_arrows -> "Clear_arrows"
  | Pass_priority -> "Pass_priority"
  | Reopen_priority -> "Reopen_priority"
  | Set_auto_pass _ -> "Set_auto_pass"
  | Resolve_top_of_stack -> "Resolve_top_of_stack"
  | Counter_stack_item _ -> "Counter_stack_item"
  | Next_step -> "Next_step"
  | Set_step _ -> "Set_step"
  | End_turn -> "End_turn"
  | Mulligan _ -> "Mulligan"
  | Roll_die _ -> "Roll_die"
  | Flip_coin -> "Flip_coin"
  | Chat _ -> "Chat"
  | Undo -> "Undo"
;;

let table_event_tag : Types.Table_event.t -> string = function
  | Moved _ -> "Moved"
  | Tapped _ -> "Tapped"
  | Life_changed _ -> "Life_changed"
  | Spell_cast _ -> "Spell_cast"
  | Stack_resolved _ -> "Stack_resolved"
  | Stack_countered _ -> "Stack_countered"
  | Turn_changed _ -> "Turn_changed"
  | Priority_changed _ -> "Priority_changed"
  | Token_created _ -> "Token_created"
  | Counter_changed _ -> "Counter_changed"
  | Attackers_declared _ -> "Attackers_declared"
  | Arrow_added _ -> "Arrow_added"
  | Chat_posted _ -> "Chat_posted"
;;

let opening_hand_stage_tag : Protocol.Opening_hand_stage.t -> string = function
  | Decide -> "Decide"
  | Bottom -> "Bottom"
;;

let rules_prompt_tag : Protocol.Rules_prompt.t -> string = function
  | Priority _ -> "Priority"
  | Declare_attackers _ -> "Declare_attackers"
  | Declare_blockers _ -> "Declare_blockers"
  | Choose_options _ -> "Choose_options"
  | Opening_hand _ -> "Opening_hand"
;;

let rules_action_tag : Protocol.Rules_action.t -> string = function
  | Pass _ -> "Pass"
  | Choose_legal_index _ -> "Choose_legal_index"
  | Choose_with_mana _ -> "Choose_with_mana"
  | Declare_attackers _ -> "Declare_attackers"
  | Declare_blockers _ -> "Declare_blockers"
  | Choose_option_indices _ -> "Choose_option_indices"
;;

let rules_legal_choice_kind_tag : Protocol.Rules_legal_choice.kind -> string = function
  | Pass -> "Pass"
  | Play_land _ -> "Play_land"
  | Cast_spell _ -> "Cast_spell"
  | Special_action _ -> "Special_action"
;;

let zone_tag : Types.Zone.t -> string = function
  | Library _ -> "Library"
  | Hand _ -> "Hand"
  | Battlefield _ -> "Battlefield"
  | Graveyard _ -> "Graveyard"
  | Exile _ -> "Exile"
  | Command _ -> "Command"
  | Stack -> "Stack"
;;

let zone_destination_tag : Types.Zone_destination.t -> string = function
  | Library_top _ -> "Library_top"
  | Library_bottom _ -> "Library_bottom"
  | Library_index _ -> "Library_index"
  | Hand _ -> "Hand"
  | Battlefield _ -> "Battlefield"
  | Graveyard _ -> "Graveyard"
  | Exile _ -> "Exile"
  | Command _ -> "Command"
  | Stack -> "Stack"
;;

let viewer_tag : Types.Viewer.t -> string = function
  | Seat _ -> "Seat"
  | Spectator -> "Spectator"
;;

let auto_pass_tag : Types.Auto_pass.t -> string = function
  | Off -> "Off"
  | Until_stack_changes -> "Until_stack_changes"
  | Until_end_of_turn -> "Until_end_of_turn"
  | Until_my_next_turn -> "Until_my_next_turn"
;;

let step_tag : Types.Step.t -> string = function
  | Untap -> "Untap"
  | Upkeep -> "Upkeep"
  | Draw -> "Draw"
  | First_main -> "First_main"
  | Beginning_of_combat -> "Beginning_of_combat"
  | Declare_attackers -> "Declare_attackers"
  | Declare_blockers -> "Declare_blockers"
  | Combat_damage -> "Combat_damage"
  | End_of_combat -> "End_of_combat"
  | Second_main -> "Second_main"
  | End_step -> "End_step"
  | Cleanup -> "Cleanup"
;;

let reveal_audience_tag : Types.Reveal_audience.t -> string = function
  | Everyone -> "Everyone"
  | Seats _ -> "Seats"
;;

let stack_item_kind_tag : Types.Stack_item_kind.t -> string = function
  | Card _ -> "Card"
  | Placeholder _ -> "Placeholder"
;;

let target_tag : Types.Target.t -> string = function
  | Object _ -> "Object"
  | Player _ -> "Player"
  | Stack_item _ -> "Stack_item"
;;

let arrow_source_tag : Types.Arrow_source.t -> string = function
  | Stack_item _ -> "Stack_item"
  | Object _ -> "Object"
;;

let log_kind_tag : Types.Log_kind.t -> string = function
  | Action -> "Action"
  | Chat -> "Chat"
  | Turn -> "Turn"
  | Undo -> "Undo"
  | System -> "System"
;;

let bot_persona_tag : Protocol.Bot_persona.t -> string = function
  | Politician -> "Politician"
  | Archenemy -> "Archenemy"
  | Timmy -> "Timmy"
  | Control -> "Control"
;;

let bot_engine_tag : Protocol.Bot_engine.t -> string = function
  | Heuristic -> "Heuristic"
  | Sparky_llm -> "Sparky_llm"
;;

let bot_deck_source_tag : Protocol.Bot_deck_source.t -> string = function
  | Preset _ -> "Preset"
  | Custom_decklist _ -> "Custom_decklist"
;;

let bot_control_action_tag : Protocol.Bot_control_action.t -> string = function
  | Pause -> "Pause"
  | Resume -> "Resume"
  | Remove -> "Remove"
;;

let rules_mode_tag : Protocol.Rules_mode.t -> string = function
  | Manual -> "Manual"
  | Rules_enforced -> "Rules_enforced"
;;

let rules_game_phase_tag : Protocol.Rules_game_phase.t -> string = function
  | Lobby -> "Lobby"
  | Active -> "Active"
  | Finished _ -> "Finished"
;;

let rules_standing_yield_tag : Protocol.Rules_standing_yield.t -> string = function
  | Until_my_turn -> "Until_my_turn"
  | Until_combat -> "Until_combat"
  | Wake_on_high_leverage -> "Wake_on_high_leverage"
;;

let rules_target_tag : Protocol.Rules_target.t -> string = function
  | Player _ -> "Player"
  | Permanent _ -> "Permanent"
  | Stack_item _ -> "Stack_item"
;;

let compiled_rules_status_tag : Protocol.Compiled_rules_status.t -> string = function
  | Builtin -> "Builtin"
  | Full -> "Full"
  | Partial -> "Partial"
  | Failed -> "Failed"
  | Skipped -> "Skipped"
;;

let compile_stage_tag : Protocol.Compile_stage.t -> string = function
  | Queued -> "Queued"
  | Fetching_rulings -> "Fetching_rulings"
  | Compiling -> "Compiling"
  | Validating -> "Validating"
  | Persisting -> "Persisting"
  | Complete -> "Complete"
;;

(* -------------------------------------------------------------------------- *)
(* Representative fixture values covering every constructor and optional case *)
(* -------------------------------------------------------------------------- *)

let sample_normal_card : Types.Card_ref.t =
  Types.Card_ref.simple
    ~scryfall_id:"00000000-0000-0000-0000-000000000001"
    ~image_uri:"https://cards.scryfall.io/normal/front/s/o/sol-ring.jpg"
    ~image_uri_small:"https://cards.scryfall.io/small/front/s/o/sol-ring.jpg"
    ~image_uri_large:"https://cards.scryfall.io/large/front/s/o/sol-ring.jpg"
    ~art_crop_uri:"https://cards.scryfall.io/art_crop/front/s/o/sol-ring.jpg"
    ~type_line:"Artifact"
    ~mana_cost:"{1}"
    ~oracle_text:"{T}: Add {C}{C}."
    ~cmc:1
    ~is_land:false
    ~is_permanent:true
    ~is_token:false
    ~layout:"normal"
    "Sol Ring"
;;

let sample_prepare_card : Types.Card_ref.t =
  let creature =
    Types.Card_ref.simple ~layout:"prepare" ~type_line:"Creature — Human Wizard"
      ~mana_cost:"{1}{R}" ~cmc:2 ~power:"2" ~toughness:"2"
      ~oracle_text:"First strike\nWhenever you cast your third spell each turn, this creature becomes prepared."
      "Emeritus of Conflict"
  in
  let inset =
    Types.Card_ref.simple ~type_line:"Instant" ~mana_cost:"{R}" ~cmc:1
      ~oracle_text:"Lightning Bolt deals 3 damage to any target." "Lightning Bolt"
  in
  { creature with faces = creature.faces @ inset.faces }
;;

let sample_mdfc_card : Types.Card_ref.t =
  let front : Types.Card_face.t =
    { name = "Bala Ged Recovery"
    ; image_uri = Some "https://cards.scryfall.io/normal/front/b/g/recovery.jpg"
    ; image_uri_small = Some "https://cards.scryfall.io/small/front/b/g/recovery.jpg"
    ; image_uri_large = None
    ; art_crop_uri = Some "https://cards.scryfall.io/art_crop/front/b/g/recovery.jpg"
    ; type_line = "Sorcery"
    ; mana_cost = "{2}{G}"
    ; oracle_text = "Return target card from your graveyard to your hand."
    ; power = None
    ; toughness = None
    ; loyalty = None
    }
  in
  let back : Types.Card_face.t =
    { name = "Bala Ged Sanctuary"
    ; image_uri = Some "https://cards.scryfall.io/normal/back/b/g/sanctuary.jpg"
    ; image_uri_small = None
    ; image_uri_large = Some "https://cards.scryfall.io/large/back/b/g/sanctuary.jpg"
    ; art_crop_uri = None
    ; type_line = "Land"
    ; mana_cost = ""
    ; oracle_text = "Bala Ged Sanctuary enters tapped.\n{T}: Add {G}."
    ; power = None
    ; toughness = None
    ; loyalty = None
    }
  in
  { name = "Bala Ged Recovery // Bala Ged Sanctuary"
  ; scryfall_id = Some "00000000-0000-0000-0000-000000000002"
  ; faces = [ front; back ]
  ; type_line = "Sorcery // Land"
  ; mana_cost = "{2}{G}"
  ; oracle_text = front.oracle_text
  ; power = None
  ; toughness = None
  ; loyalty = None
  ; cmc = 3
  ; is_land = false
  ; is_permanent = false
  ; is_token = false
  ; layout = "modal_dfc"
  }
;;

let sample_token_card : Types.Card_ref.t =
  Types.Card_ref.token
    ~name:"Treasure"
    ~type_line:"Token Artifact — Treasure"
    ~oracle_text:"{T}, Sacrifice this artifact: Add one mana of any color."
    ~power:"0"
    ~toughness:"0"
    ()
;;

let sample_commander_card : Types.Card_ref.t =
  Types.Card_ref.simple
    ~scryfall_id:"00000000-0000-0000-0000-000000000003"
    ~type_line:"Legendary Creature — Tiefling Warlock"
    ~mana_cost:"{2}{B}{R}"
    ~oracle_text:"Deathtouch"
    ~power:"1"
    ~toughness:"4"
    ~cmc:4
    ~is_land:false
    ~is_permanent:true
    ~is_token:false
    ~layout:"normal"
    "Prosper, Tome-Bound"
;;

let sample_counters_obj : Types.Counter_map.t =
  Types.Counter_map.of_alist_exn [ "+1/+1", 3; "charge", 2 ]
;;

let sample_counters_player : Types.Counter_map.t =
  Types.Counter_map.of_alist_exn [ "poison", 4; "energy", 2 ]
;;

let sample_pos : Types.Position.t = { x = 3.5; y = 1.25 }

let sample_arrow : Types.Arrow.t =
  { source = Types.Arrow_source.Stack_item 101; target = Types.Target.Object 42 }
;;

let sample_arrow_from_obj : Types.Arrow.t =
  { source = Types.Arrow_source.Object 42; target = Types.Target.Player 1 }
;;

let sample_visible_object_hydrated : View.Visible_object.t =
  { id = 42
  ; card_id = Some 1
  ; card = Some sample_normal_card
  ; owner = 0
  ; controller = 0
  ; zone = Types.Zone.Battlefield 0
  ; tapped = true
  ; prepared_spell = None
  ; rules_status = None
  ; does_not_untap = false
  ; face_down = false
  ; active_face = 0
  ; flipped = false
  ; counters = sample_counters_obj
  ; attached_to = Some 99
  ; note = "Tapped for mana"
  ; position = sample_pos
  ; z_index = 4
  ; hand_index = None
  ; stack_count = 1
  ; is_commander = false
  ; revealed_to_all = false
  ; revealed_to_seats = [ 1; 2 ]
  }
;;

let sample_visible_object_interned : View.Visible_object.t =
  { id = 43
  ; card_id = Some 2
  ; card = None
  ; owner = 0
  ; controller = 0
  ; zone = Types.Zone.Hand 0
  ; tapped = false
  ; prepared_spell = None
  ; rules_status = None
  ; does_not_untap = false
  ; face_down = false
  ; active_face = 1
  ; flipped = false
  ; counters = Types.Counter_map.empty
  ; attached_to = None
  ; note = ""
  ; position = Types.Position.origin
  ; z_index = 0
  ; hand_index = Some 0
  ; stack_count = 1
  ; is_commander = false
  ; revealed_to_all = true
  ; revealed_to_seats = []
  }
;;

let sample_visible_object_facedown : View.Visible_object.t =
  { id = 44
  ; card_id = None
  ; card = None
  ; owner = 1
  ; controller = 1
  ; zone = Types.Zone.Battlefield 1
  ; tapped = false
  ; prepared_spell = None
  ; rules_status = None
  ; does_not_untap = true
  ; face_down = true
  ; active_face = 0
  ; flipped = true
  ; counters = Types.Counter_map.empty
  ; attached_to = None
  ; note = "Morph"
  ; position = { x = 6.0; y = 2.0 }
  ; z_index = 1
  ; hand_index = None
  ; stack_count = 2
  ; is_commander = false
  ; revealed_to_all = false
  ; revealed_to_seats = []
  }
;;

let sample_table_view : View.t =
  { viewer = Types.Viewer.Seat 0
  ; turn_number = 5
  ; active_player = 0
  ; step = Types.Step.First_main
  ; priority = Some 0
  ; passed_seats = [ 1 ]
  ; can_reopen_priority = true
  ; players =
      [ { seat = 0
        ; name = "Alice"
        ; life = 37
        ; commander_damage =
            [ { from_seat = 1; commander_name = "Prosper, Tome-Bound"; damage = 4 } ]
        ; counters = sample_counters_player
        ; commander_casts = [ { commander_name = "Prosper, Tome-Bound"; count = 1 } ]
        ; emblems = []
        ; rules_status =
            Some
              { attraction_deck_count = 20
              ; junkyard = [ "Information Booth" ]
              ; visits_this_turn = 1
              ; last_visit =
                  Some { rolls = [ 1; 6 ]; result = 6; attractions = [ "Balloon Stand" ] }
              ; wishboard_count = 2
              ; tickets = 2
              ; ring_level = 1
              ; restricted_mana = [ "R", [ "Instant"; "Sorcery" ] ]
              }
        ; auto_pass = Types.Auto_pass.Until_stack_changes
        ; mulligan_count = 1
        ; library_count = 85
        ; revealed_library_top = None
        ; hand_count = 1
        ; hand = [ sample_visible_object_interned ]
        ; revealed_hand_cards = []
        ; battlefield =
            [ sample_visible_object_hydrated
            ; { sample_visible_object_hydrated with
                id = 51
              ; card_id = Some 5
              ; card = Some sample_prepare_card
              ; tapped = false
              ; prepared_spell = Some "Lightning Bolt"
              ; counters = Types.Counter_map.empty
              ; attached_to = None
              ; note = ""
              }
            ; { sample_visible_object_hydrated with
                id = 52
              ; card_id = None
              ; card =
                  Some
                    (Types.Card_ref.simple
                       ~scryfall_id:"2e9eaed8-e956-4fb2-a23d-3d442cd2fa5c"
                       ~type_line:"Artifact — Attraction"
                       "Balloon Stand")
              ; tapped = false
              ; rules_status =
                  Some
                    { attraction_lights = [ 2; 6 ]
                    ; midway = [ "Ancestral Vision" ]
                    ; ring_bearer = false
                    ; class_level = None
                    ; foretold = false
                    ; suspended = None
                    }
              ; counters = Types.Counter_map.empty
              ; attached_to = None
              ; note = ""
              }
            ]
        ; graveyard = []
        ; exile = []
        ; command =
            [ { sample_visible_object_hydrated with
                id = 50
              ; card_id = Some 3
              ; card = Some sample_commander_card
              ; zone = Types.Zone.Command 0
              ; tapped = false
              ; is_commander = true
              ; attached_to = None
              ; counters = Types.Counter_map.empty
              }
            ]
        }
      ; { seat = 1
        ; name = "Bob"
        ; life = 40
        ; commander_damage = []
        ; counters = Types.Counter_map.empty
        ; commander_casts = []
        ; emblems = []
        ; rules_status = None
        ; auto_pass = Types.Auto_pass.Off
        ; mulligan_count = 0
        ; library_count = 92
        ; revealed_library_top = Some sample_normal_card
        ; hand_count = 7
        ; hand = []
        ; revealed_hand_cards = [ sample_normal_card ]
        ; battlefield = [ sample_visible_object_facedown ]
        ; graveyard = []
        ; exile = []
        ; command = []
        }
      ]
  ; stack =
      [ { id = 101
        ; controller = 0
        ; kind = Types.Stack_item_kind.Card 42
        ; card_id = Some 1
        ; card = None
        ; label = "Sol Ring"
        ; targets = [ Types.Target.Player 1; Types.Target.Stack_item 100 ]
        }
      ; { id = 102
        ; controller = 1
        ; kind =
            Types.Stack_item_kind.Placeholder
              { label = "Pact Trigger"; source_object_id = Some 44 }
        ; card_id = None
        ; card = None
        ; label = "Pact Trigger"
        ; targets = [ Types.Target.Object 42 ]
        }
      ]
  ; arrows = [ sample_arrow; sample_arrow_from_obj ]
  ; library_view =
      Some
        { seat = 0
        ; total_count = 85
        ; is_full_search = false
        ; cards = [ { index = 0; card = sample_mdfc_card } ]
        }
  ; castable_ids = [ 43; 50; 11 ]
  ; alerts = [ "Bob has 10 poison counters (10+)." ]
  }
;;

let sample_table_view_spectator : View.t =
  { sample_table_view with
    viewer = Types.Viewer.Spectator
  ; priority = None
  ; passed_seats = []
  ; can_reopen_priority = false
  ; players =
      List.mapi sample_table_view.players ~f:(fun idx p ->
        { p with
          auto_pass =
            (if idx = 0
             then Types.Auto_pass.Until_end_of_turn
             else Types.Auto_pass.Until_my_next_turn)
        ; hand = []
        })
  ; stack =
      [ { id = 103
        ; controller = 0
        ; kind =
            Types.Stack_item_kind.Placeholder
              { label = "Delayed Trigger"; source_object_id = None }
        ; card_id = None
        ; card = None
        ; label = "Delayed Trigger"
        ; targets = []
        }
      ]
  ; library_view = None
  ; castable_ids = []
  ; alerts = []
  }
;;

let sample_log_entries : Types.Visible_log_entry.t list =
  [ { id = 1
    ; actor = Some 0
    ; kind = Types.Log_kind.Action
    ; text = "Alice tapped Sol Ring"
    }
  ; { id = 2; actor = Some 1; kind = Types.Log_kind.Chat; text = "Nice ramp!" }
  ; { id = 3; actor = None; kind = Types.Log_kind.Turn; text = "Turn 5: Alice" }
  ; { id = 4
    ; actor = Some 0
    ; kind = Types.Log_kind.Undo
    ; text = "Alice undid last action"
    }
  ; { id = 5; actor = None; kind = Types.Log_kind.System; text = "Room ready" }
  ]
;;

let all_zones : Types.Zone.t list =
  [ Types.Zone.Library 0
  ; Types.Zone.Hand 0
  ; Types.Zone.Battlefield 0
  ; Types.Zone.Graveyard 0
  ; Types.Zone.Exile 0
  ; Types.Zone.Command 0
  ; Types.Zone.Stack
  ]
;;

let all_zone_destinations : Types.Zone_destination.t list =
  [ Types.Zone_destination.Library_top 0
  ; Types.Zone_destination.Library_bottom 0
  ; Types.Zone_destination.Library_index { seat = 0; index = 2 }
  ; Types.Zone_destination.Hand 0
  ; Types.Zone_destination.Battlefield { seat = 0; position = Some sample_pos }
  ; Types.Zone_destination.Battlefield { seat = 1; position = None }
  ; Types.Zone_destination.Graveyard 0
  ; Types.Zone_destination.Exile 0
  ; Types.Zone_destination.Command 0
  ; Types.Zone_destination.Stack
  ]
;;

let table_event_fixtures : Types.Table_event.t list =
  [ Moved
      { object_id = Some 42
      ; old_object_id = Some 41
      ; from_zone = Types.Zone.Hand 0
      ; to_zone = Types.Zone.Battlefield 0
      ; seat = 0
      }
  ; Moved
      { object_id = None
      ; old_object_id = None
      ; from_zone = Types.Zone.Library 0
      ; to_zone = Types.Zone.Graveyard 0
      ; seat = 0
      }
  ; Moved
      { object_id = Some 50
      ; old_object_id = Some 50
      ; from_zone = Types.Zone.Command 0
      ; to_zone = Types.Zone.Stack
      ; seat = 0
      }
  ; Moved
      { object_id = Some 51
      ; old_object_id = Some 51
      ; from_zone = Types.Zone.Stack
      ; to_zone = Types.Zone.Exile 0
      ; seat = 0
      }
  ; Tapped { object_id = 42; tapped = true; seat = 0 }
  ; Life_changed { seat = 0; delta = -3; new_life = 37 }
  ; Spell_cast
      { stack_item_id = 101
      ; object_id = Some 42
      ; seat = 0
      ; label = "Sol Ring"
      ; targets = [ Types.Target.Player 1 ]
      }
  ; Spell_cast
      { stack_item_id = 102
      ; object_id = None
      ; seat = 1
      ; label = "Pact Trigger"
      ; targets = []
      }
  ; Stack_resolved { stack_item_id = 101; label = "Sol Ring" }
  ; Stack_countered { stack_item_id = 102; label = "Pact Trigger" }
  ; Turn_changed { turn_number = 5; active_player = 0; step = Types.Step.First_main }
  ; Priority_changed { priority = Some 1 }
  ; Priority_changed { priority = None }
  ; Token_created { object_ids = [ 200; 201 ]; seat = 0; name = "Treasure"; count = 2 }
  ; Counter_changed { object_id = 42; counter = "+1/+1"; delta = 1; new_value = 4 }
  ; Attackers_declared { seat = 0; attacker_ids = [ 42; 50 ]; target_seat = 1 }
  ; Arrow_added { arrow = sample_arrow }
  ; Chat_posted { seat = 0; message = "Good luck, have fun!" }
  ]
;;

let command_fixtures : Types.Command.t list =
  let base : Types.Command.t list =
    [ Load_deck
        { commanders = [ sample_commander_card ]
        ; mainboard = [ sample_normal_card; sample_mdfc_card ]
        ; shuffle_and_draw_opening = true
        }
    ; Move_object
        { object_id = 42
        ; destination =
            Types.Zone_destination.Battlefield { seat = 0; position = Some sample_pos }
        ; face_down = Some false
        }
    ; Move_object
        { object_id = 43
        ; destination = Types.Zone_destination.Library_top 0
        ; face_down = None
        }
    ; Move_object
        { object_id = 44
        ; destination = Types.Zone_destination.Library_bottom 0
        ; face_down = None
        }
    ; Move_object
        { object_id = 45
        ; destination = Types.Zone_destination.Library_index { seat = 0; index = 2 }
        ; face_down = None
        }
    ; Move_object
        { object_id = 46; destination = Types.Zone_destination.Hand 0; face_down = None }
    ; Move_object
        { object_id = 47
        ; destination = Types.Zone_destination.Graveyard 0
        ; face_down = None
        }
    ; Move_object
        { object_id = 48; destination = Types.Zone_destination.Exile 0; face_down = None }
    ; Move_object
        { object_id = 49
        ; destination = Types.Zone_destination.Command 0
        ; face_down = None
        }
    ; Move_object
        { object_id = 50; destination = Types.Zone_destination.Stack; face_down = None }
    ; Move_from_library
        { seat = 0
        ; index = 0
        ; destination = Types.Zone_destination.Battlefield { seat = 0; position = None }
        ; face_down = Some true
        }
    ; Reorder_library_top { seat = 0; new_order = [ 2; 0; 1 ] }
    ; Move_position { object_id = 42; position = sample_pos }
    ; Move_positions { moves = [ 42, sample_pos; 43, { x = 5.0; y = 2.0 } ] }
    ; Bring_to_front { object_id = 42 }
    ; Reorder_hand { order = [ 43; 44; 45 ] }
    ; Set_stack_count { object_id = 200; count = 5 }
    ; Declare_attackers { attacker_ids = [ 42; 50 ]; target_seat = 1 }
    ; Draw { seat = 0; count = 2 }
    ; Shuffle { seat = 0 }
    ; Mill { seat = 0; count = 3 }
    ; Look_top_library { count = 4 }
    ; Search_library
    ; Close_library_view
    ; Reveal_objects { object_ids = [ 43 ]; audience = Types.Reveal_audience.Everyone }
    ; Reveal_hand { audience = Types.Reveal_audience.Seats [ 1; 2 ] }
    ; Hide_reveal { object_id = 43 }
    ; Tap { object_id = 42 }
    ; Untap { object_id = 42 }
    ; Untap_all { seat = 0 }
    ; Set_does_not_untap { object_id = 42; does_not_untap = true }
    ; Set_object_counter { object_id = 42; counter = "+1/+1"; value = 3 }
    ; Adjust_object_counter { object_id = 42; counter = "+1/+1"; delta = -1 }
    ; Set_player_counter { seat = 0; counter = "poison"; value = 2 }
    ; Adjust_player_counter { seat = 0; counter = "energy"; delta = 3 }
    ; Set_life { seat = 0; life = 40 }
    ; Adjust_life { seat = 0; delta = -2 }
    ; Adjust_commander_damage
        { target_seat = 0
        ; source_seat = 1
        ; commander_name = "Prosper, Tome-Bound"
        ; delta = 3
        ; also_adjust_life = true
        }
    ; Adjust_commander_casts
        { seat = 0; commander_name = "Prosper, Tome-Bound"; delta = 1 }
    ; Create_token { card = sample_token_card; count = 2; position = Some sample_pos }
    ; Copy_object { object_id = 42; position = None }
    ; Remove_token { object_id = 200 }
    ; Attach { object_id = 42; target_object_id = 50 }
    ; Detach { object_id = 42 }
    ; Set_face_down { object_id = 42; face_down = true }
    ; Transform { object_id = 43 }
    ; Flip { object_id = 44 }
    ; Change_controller { object_id = 42; new_controller = 1 }
    ; Set_note { object_id = 42; note = "Exiled with Prosper" }
    ; Cast { object_id = 43; targets = [ Types.Target.Object 42; Types.Target.Player 1 ] }
    ; Add_stack_placeholder
        { label = "EtB Trigger"
        ; source_object_id = Some 42
        ; targets = [ Types.Target.Stack_item 101 ]
        }
    ; Add_target_arrow
        { source = Types.Arrow_source.Object 42; target = Types.Target.Player 1 }
    ; Remove_target_arrow
        { source = Types.Arrow_source.Stack_item 101; target = Types.Target.Object 42 }
    ; Clear_arrows
    ; Pass_priority
    ; Reopen_priority
    ; Set_auto_pass { mode = Types.Auto_pass.Off }
    ; Set_auto_pass { mode = Types.Auto_pass.Until_stack_changes }
    ; Set_auto_pass { mode = Types.Auto_pass.Until_end_of_turn }
    ; Set_auto_pass { mode = Types.Auto_pass.Until_my_next_turn }
    ; Resolve_top_of_stack
    ; Counter_stack_item { stack_item_id = 101 }
    ; Next_step
    ; End_turn
    ; Mulligan { free = true }
    ; Roll_die { sides = 20 }
    ; Flip_coin
    ; Chat { message = "Passing priority" }
    ; Undo
    ]
  in
  base @ List.map Types.Step.all ~f:(fun step -> Types.Command.Set_step { step })
;;

let rules_legal_choices : Protocol.Rules_legal_choice.t list =
  [ { index = 0; kind = Pass; description = "Pass priority" }
  ; { index = 1
    ; kind = Play_land { card_id = 11; card_name = sample_mdfc_card.name ^ " [Land]" }
    ; description = "Play land Bala Ged Sanctuary"
    }
  ; { index = 2
    ; kind =
        Cast_spell
          { card_id = 12
          ; card_name = "Lightning Bolt"
          ; from_command_zone = false
          ; effective_mana_value = 1
          ; target = Some (Protocol.Rules_target.Player 1)
          }
    ; description = "Cast Lightning Bolt targeting Seat 2"
    }
  ; { index = 3
    ; kind =
        Cast_spell
          { card_id = 13
          ; card_name = "Swords to Plowshares"
          ; from_command_zone = false
          ; effective_mana_value = 1
          ; target = Some (Protocol.Rules_target.Permanent 42)
          }
    ; description = "Cast Swords to Plowshares targeting permanent 42"
    }
  ; { index = 4
    ; kind =
        Cast_spell
          { card_id = 14
          ; card_name = "Counterspell"
          ; from_command_zone = false
          ; effective_mana_value = 2
          ; target = Some (Protocol.Rules_target.Stack_item 101)
          }
    ; description = "Cast Counterspell targeting stack item 101"
    }
  ; { index = 5
    ; kind =
        Cast_spell
          { card_id = 15
          ; card_name = "Prosper, Tome-Bound"
          ; from_command_zone = true
          ; effective_mana_value = 6
          ; target = None
          }
    ; description = "Cast Prosper, Tome-Bound from command zone"
    }
  ; { index = 6
    ; kind =
        Special_action
          { card_id = 16
          ; card_name = "Ancestral Vision"
          ; action = `Suspend 4
          ; cost = "{U}"
          }
    ; description = "Suspend Ancestral Vision for {U} with 4 time counters"
    }
  ; { index = 7
    ; kind =
        Special_action
          { card_id = 17
          ; card_name = "Delayed Blast Fireball"
          ; action = `Foretell
          ; cost = "{2}"
          }
    ; description = "Foretell Delayed Blast Fireball for {2}"
    }
  ]
;;

let rules_prompt_fixtures : Protocol.Rules_prompt.t list =
  [ Priority { choices = rules_legal_choices }
  ; Declare_attackers { eligible_attackers = [ 21; 22 ]; legal_defenders = [ 1; 2; 3 ] }
  ; Declare_blockers { incoming_attackers = [ 21 ]; eligible_blockers = [ 31; 32 ] }
  ; Choose_options
      { header = "Choose modes for Austere Command"
      ; min_choices = 2
      ; max_choices = 2
      ; options =
          [ "Destroy all artifacts"
          ; "Destroy all enchantments"
          ; "Destroy all creatures with MV <= 3"
          ; "Destroy all creatures with MV >= 4"
          ]
      }
  ; Opening_hand
      { stage = Protocol.Opening_hand_stage.Decide
      ; mulligans_taken = 0
      ; next_mulligan_free = true
      ; can_mulligan = true
      ; bottom_count = 0
      ; hand_card_ids = [ 11; 12; 13; 14; 15; 16; 17 ]
      }
  ; Opening_hand
      { stage = Protocol.Opening_hand_stage.Bottom
      ; mulligans_taken = 2
      ; next_mulligan_free = false
      ; can_mulligan = false
      ; bottom_count = 1
      ; hand_card_ids = [ 11; 12; 13; 14; 15; 16; 17 ]
      }
  ]
;;

let rules_action_fixtures : Protocol.Rules_action.t list =
  [ Pass { standing_yield = None }
  ; Pass { standing_yield = Some Protocol.Rules_standing_yield.Until_my_turn }
  ; Pass { standing_yield = Some Protocol.Rules_standing_yield.Until_combat }
  ; Pass { standing_yield = Some Protocol.Rules_standing_yield.Wake_on_high_leverage }
  ; Choose_legal_index { index = 2 }
  ; Choose_with_mana { index = 2; leave_open = [ U; U ] }
  ; Declare_attackers { assignments = [ { attacker = 21; defender = 1 } ] }
  ; Declare_blockers { assignments = [ { blocker = 31; attacker = 21 } ] }
  ; Choose_option_indices { indices = [ 0; 3 ] }
  ]
;;

let sample_coverage_summary : Protocol.Deck_coverage_summary.t =
  { total_unique = 72
  ; catalog_covered = 69
  ; missing_catalog_cards = [ "Beast Within"; "Aesi, Tyrant of Gyre Strait"; "Cultivate" ]
  ; rules_full = 58
  ; rules_partial = 11
  ; rules_fallback = 3
  ; rules_runtime_compiled = 2
  ; missing_rules_cards = [ "Beast Within"; "Aesi, Tyrant of Gyre Strait"; "Cultivate" ]
  ; partial_rules_cards =
      [ "Cultivate", "auto-picked choice(s): Search_library" ]
  ; sparky_configured = true
  ; upgrade_webhook_configured = true
  ; upgrade_requested_cards = [ "Warp World" ]
  }
;;

let sample_compiled_card_reports : Protocol.Compiled_card_report.t list =
  [ { card_name = "Cultivate"
    ; catalog_added = true
    ; catalog_roles = [ "Ramp" ]
    ; rules_status = Protocol.Compiled_rules_status.Partial
    ; rules_omissions = Some "auto-picked choice(s): Search_library"
    ; summary = "Effect: Search 1 basic -> Battlefield tapped; Search 1 basic -> Hand"
    ; sexp_preview = Some "((name Cultivate) (coverage (Partial \"auto-picked\")))"
    ; warnings = [ "Downgraded coverage from Full to Partial" ]
    }
  ; { card_name = "Sol Ring"
    ; catalog_added = false
    ; catalog_roles = [ "Mana_rock" ]
    ; rules_status = Protocol.Compiled_rules_status.Builtin
    ; rules_omissions = None
    ; summary = "Built-in CR rules"
    ; sexp_preview = None
    ; warnings = []
    }
  ; { card_name = "Beast Within"
    ; catalog_added = true
    ; catalog_roles = [ "Removal" ]
    ; rules_status = Protocol.Compiled_rules_status.Full
    ; rules_omissions = None
    ; summary = "Effect: Destroy target (+Beast token)"
    ; sexp_preview = Some "((name \"Beast Within\") (coverage Full))"
    ; warnings = []
    }
  ; { card_name = "Warp World"
    ; catalog_added = false
    ; catalog_roles = []
    ; rules_status = Protocol.Compiled_rules_status.Failed
    ; rules_omissions = None
    ; summary = "CR validation failed: unsupported shuffle mechanic"
    ; sexp_preview = None
    ; warnings = [ "unsupported shuffle mechanic" ]
    }
  ; { card_name = "Custom Catalog Only"
    ; catalog_added = true
    ; catalog_roles = [ "Card_draw" ]
    ; rules_status = Protocol.Compiled_rules_status.Skipped
    ; rules_omissions = None
    ; summary = "Catalog compiled"
    ; sexp_preview = None
    ; warnings = []
    }
  ]
;;

let sample_rules_state_active : Protocol.Rules_state_view.t =
  { mode = Protocol.Rules_mode.Rules_enforced
  ; phase = Protocol.Rules_game_phase.Active
  ; seats_readiness =
      [ { seat = 0
        ; name = "Alice"
        ; is_bot = false
        ; deck_name = Some "Prosper Rakdos Treasure"
        ; commander_name = Some "Prosper, Tome-Bound"
        ; deck_valid = true
        ; deck_error = None
        ; coverage = Some sample_coverage_summary
        }
      ; { seat = 1
        ; name = "Sparky"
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
  ; pending_prompt = Some (List.hd_exn rules_prompt_fixtures)
  ; playable_card_ids = [ 11; 12; 15 ]
  ; playable_library_top_id = Some 11
  ; my_standing_yield = Some Protocol.Rules_standing_yield.Wake_on_high_leverage
  ; my_hold_priority = true
  ; players_meta =
      [ { seat = 0
        ; alive = true
        ; open_mana_sources = 4
        ; mana_pool = [ "R", 2; "B", 1; "C", 2 ]
        ; standing_yield = Some Protocol.Rules_standing_yield.Until_combat
        ; wishboard = [ "Ancestral Vision"; "Cunning Wish" ]
        ; hold_priority = true
        }
      ; { seat = 1
        ; alive = true
        ; open_mana_sources = 3
        ; mana_pool = []
        ; standing_yield = None
        ; wishboard = []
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
;;

let sample_rules_state_finished : Protocol.Rules_state_view.t =
  { sample_rules_state_active with
    mode = Protocol.Rules_mode.Manual
  ; phase =
      Protocol.Rules_game_phase.Finished { winner = Some 0; reason = "Combat damage" }
  ; can_start = true
  ; start_blocker = None
  ; awaiting_seat = None
  ; decision_id = None
  ; pending_prompt = None
  ; playable_card_ids = []
  ; playable_library_top_id = None
  ; my_standing_yield = None
  ; my_hold_priority = false
  ; mulligan_status = []
  ; recovery_notice =
      Some
        { kind = Protocol.Room_recovery_kind.Legacy_disconnected_seats
        ; message = "Legacy room reloaded without live bot loops."
        ; disconnected_seats = [ 1; 2; 3 ]
        ; can_reset_to_rules_lobby = true
        }
  }
;;

let sample_rules_state_draw : Protocol.Rules_state_view.t =
  { sample_rules_state_finished with
    mode = Protocol.Rules_mode.Rules_enforced
  ; phase = Protocol.Rules_game_phase.Finished { winner = None; reason = "Draw" }
  ; combat = { attackers = []; blockers = [] }
  ; auto_passes_compressed = 0
  ; recovery_notice =
      Some
        { kind = Protocol.Room_recovery_kind.Rules_replay_failed
        ; message = "Rules replay failed after server restart."
        ; disconnected_seats = []
        ; can_reset_to_rules_lobby = false
        }
  }
;;

let sample_rules_state_lobby : Protocol.Rules_state_view.t =
  { sample_rules_state_finished with
    mode = Protocol.Rules_mode.Rules_enforced
  ; phase = Protocol.Rules_game_phase.Lobby
  ; combat = { attackers = []; blockers = [] }
  ; auto_passes_compressed = 0
  ; recovery_notice =
      Some
        { kind = Protocol.Room_recovery_kind.Manual_bots_unavailable
        ; message = "Manual bots could not be respawned."
        ; disconnected_seats = [ 1 ]
        ; can_reset_to_rules_lobby = true
        }
  }
;;

let sample_bracket_summary : Protocol.Deck_bracket_summary.t =
  { minimum_bracket = 3
  ; estimated_bracket = 3
  ; tier_name = "Clash"
  ; short_label = "B3"
  ; expected_turns = "6-7 turns"
  ; power_score = 6.75
  ; game_changers = [ "Rhystic Study" ]
  ; permanent_fast_mana_game_changers = []
  ; mass_land_denial = []
  ; extra_turns = [ "Time Warp" ]
  ; extra_turn_chaining = false
  ; two_card_combos = []
  ; downgrade_suggestions = [ "Cut Rhystic Study for Phyrexian Arena" ]
  ; summary = "Bracket 3 (Clash) — 1 game changer"
  }
;;

let server_msg_fixtures : Protocol.Server_msg.t list =
  [ Welcome
      { room = "pod-42"
      ; viewer = Types.Viewer.Seat 0
      ; token = Some "tok_abc123"
      ; max_seats = 4
      }
  ; Welcome
      { room = "pod-42"; viewer = Types.Viewer.Spectator; token = None; max_seats = 4 }
  ; View
      { version = 12
      ; can_undo = true
      ; ack_seq = Some 7
      ; catalog_reset = true
      ; card_catalog =
          [ { card_id = 1; card = sample_normal_card }
          ; { card_id = 2; card = sample_mdfc_card }
          ; { card_id = 3; card = sample_commander_card }
          ; { card_id = 4; card = sample_token_card }
          ; { card_id = 5; card = sample_prepare_card }
          ]
      ; log_reset = false
      ; view = sample_table_view
      ; log = sample_log_entries
      ; events = table_event_fixtures
      }
  ; View
      { version = 13
      ; can_undo = false
      ; ack_seq = None
      ; catalog_reset = false
      ; card_catalog = []
      ; log_reset = true
      ; view = sample_table_view_spectator
      ; log = []
      ; events = []
      }
  ; Manual_chat_delta
      { version = 13
      ; can_undo = true
      ; ack_seq = Some 8
      ; log =
          [ { id = 6
            ; actor = Some 0
            ; kind = Types.Log_kind.Chat
            ; text = "Alice: Passing priority"
            }
          ]
      ; events = [ Chat_posted { seat = 0; message = "Passing priority" } ]
      }
  ; Log { entries = sample_log_entries }
  ; Bots
      { bots =
          [ { seat = 1
            ; name = "Vraska Bot"
            ; persona = Protocol.Bot_persona.Politician
            ; engine = Protocol.Bot_engine.Heuristic
            ; deck_name = "Prosper"
            ; paused = false
            ; status = "Thinking"
            }
          ; { seat = 2
            ; name = "Sparky"
            ; persona = Protocol.Bot_persona.Archenemy
            ; engine = Protocol.Bot_engine.Sparky_llm
            ; deck_name = "Custom"
            ; paused = true
            ; status = "Paused"
            }
          ; { seat = 3
            ; name = "Ghalta Bot"
            ; persona = Protocol.Bot_persona.Timmy
            ; engine = Protocol.Bot_engine.Heuristic
            ; deck_name = "Stompy"
            ; paused = false
            ; status = "Idle"
            }
          ; { seat = 4
            ; name = "Baral Bot"
            ; persona = Protocol.Bot_persona.Control
            ; engine = Protocol.Bot_engine.Sparky_llm
            ; deck_name = "Draw-Go"
            ; paused = false
            ; status = "Idle"
            }
          ]
      ; max_seats = 4
      ; sparky_default_host = "http://localhost:11434"
      ; presets =
          [ { id = "prosper"
            ; name = "Prosper Rakdos Treasure"
            ; commander = "Prosper, Tome-Bound"
            ; source_label = "Built-in"
            }
          ]
      ; has_human_players = true
      }
  ; Import_result
      { seq = 3
      ; imported_cards = 100
      ; warnings = [ "1 unknown printing defaulted to latest" ]
      ; bracket = Some sample_bracket_summary
      ; coverage = Some sample_coverage_summary
      }
  ; Import_result
      { seq = 4; imported_cards = 99; warnings = []; bracket = None; coverage = None }
  ; Compile_missing_progress
      { seq = 30
      ; completed = 0
      ; total = 5
      ; current_card = None
      ; stage = Protocol.Compile_stage.Queued
      }
  ; Compile_missing_progress
      { seq = 30
      ; completed = 0
      ; total = 5
      ; current_card = Some "Cultivate"
      ; stage = Protocol.Compile_stage.Fetching_rulings
      }
  ; Compile_missing_progress
      { seq = 30
      ; completed = 1
      ; total = 5
      ; current_card = Some "Cultivate"
      ; stage = Protocol.Compile_stage.Compiling
      }
  ; Compile_missing_progress
      { seq = 30
      ; completed = 2
      ; total = 5
      ; current_card = Some "Beast Within"
      ; stage = Protocol.Compile_stage.Validating
      }
  ; Compile_missing_progress
      { seq = 30
      ; completed = 5
      ; total = 5
      ; current_card = Some "Custom Catalog Only"
      ; stage = Protocol.Compile_stage.Persisting
      }
  ; Compile_missing_progress
      { seq = 30
      ; completed = 5
      ; total = 5
      ; current_card = None
      ; stage = Protocol.Compile_stage.Complete
      }
  ; Compile_missing_result
      { seq = 30
      ; catalog_added = 3
      ; rules_compiled = 2
      ; rules_failed = 1
      ; results = sample_compiled_card_reports
      ; updated_bracket = Some sample_bracket_summary
      ; updated_coverage = Some sample_coverage_summary
      ; warnings = []
      }
  ; Engine_upgrade_result
      { seq = 31
      ; submitted_cards = [ "Warp World" ]
      ; already_requested_cards = []
      ; message = "Requested engine upgrade in T3 Code for 1 card"
      ; updated_coverage = Some sample_coverage_summary
      }
  ; Error { seq = Some 8; message = "Seat is full" }
  ; Error { seq = None; message = "Invalid JSON" }
  ; Pong { ts = 1700000000 }
  ; Payment_preview
      { seq = 28
      ; decision_id = 12
      ; preview =
          { tapped = [ 41; 42 ]
          ; spent = []
          ; life_paid = 0
          ; open_sources = 2
          ; needs_choice = false
          ; is_activation = false
          ; is_special_action = false
          }
      }
  ; Rules_state sample_rules_state_active
  ; Rules_state sample_rules_state_finished
  ; Rules_state sample_rules_state_draw
  ; Rules_state sample_rules_state_lobby
  ]
;;

let client_msg_fixtures : Protocol.Client_msg.t list =
  [ Hello
      { room = "pod-42"
      ; name = "Alice"
      ; token = None
      ; max_seats = None
      ; as_spectator = None
      }
  ; Hello
      { room = "pod-42"
      ; name = "Alice"
      ; token = Some "tok_abc123"
      ; max_seats = Some 4
      ; as_spectator = Some false
      }
  ; Command { seq = 1; command = List.hd_exn command_fixtures }
  ; Import_deck
      { seq = 2
      ; decklist_text = "1 Sol Ring\n1 Command Tower"
      ; shuffle_and_draw_opening = true
      }
  ; Add_bot
      { seq = 3
      ; name = None
      ; persona = Protocol.Bot_persona.Timmy
      ; engine = Protocol.Bot_engine.Heuristic
      ; deck = Protocol.Bot_deck_source.Preset { preset_id = "prosper" }
      ; spark_host = None
      }
  ; Add_bot
      { seq = 4
      ; name = Some "Control Bot"
      ; persona = Protocol.Bot_persona.Control
      ; engine = Protocol.Bot_engine.Sparky_llm
      ; deck =
          Protocol.Bot_deck_source.Custom_decklist
            { decklist_text = "1 Island\n1 Sol Ring" }
      ; spark_host = Some "http://localhost:11434"
      }
  ; Add_bot
      { seq = 22
      ; name = Some "Politician Bot"
      ; persona = Protocol.Bot_persona.Politician
      ; engine = Protocol.Bot_engine.Heuristic
      ; deck = Protocol.Bot_deck_source.Preset { preset_id = "prosper" }
      ; spark_host = None
      }
  ; Add_bot
      { seq = 23
      ; name = Some "Archenemy Bot"
      ; persona = Protocol.Bot_persona.Archenemy
      ; engine = Protocol.Bot_engine.Sparky_llm
      ; deck = Protocol.Bot_deck_source.Preset { preset_id = "prosper" }
      ; spark_host = None
      }
  ; Control_bot { seq = 5; seat = 1; action = Protocol.Bot_control_action.Pause }
  ; Control_bot { seq = 6; seat = 1; action = Protocol.Bot_control_action.Resume }
  ; Control_bot { seq = 7; seat = 1; action = Protocol.Bot_control_action.Remove }
  ; List_bot_presets { seq = 8 }
  ; Ping { ts = 1700000000 }
  ; Set_rules_mode { seq = 9; mode = Protocol.Rules_mode.Rules_enforced }
  ; Init_rules_mode { seq = 10; mode = Protocol.Rules_mode.Manual }
  ; Load_preset_deck { seq = 11; preset_id = "prosper" }
  ; Fill_bots_and_start_rules { seq = 12; engine = Protocol.Bot_engine.Heuristic }
  ; Start_rules_game { seq = 13; seed = None }
  ; Start_rules_game { seq = 14; seed = Some 1337 }
  ; Rules_action { seq = 15; decision_id = 12; action = Pass { standing_yield = None } }
  ; Rules_action
      { seq = 16
      ; decision_id = 12
      ; action = Pass { standing_yield = Some Protocol.Rules_standing_yield.Until_combat }
      }
  ; Preview_payment
      { seq = 28; decision_id = 12; payment = { index = 2; leave_open = [ U; U ] } }
  ; Rules_action { seq = 17; decision_id = 12; action = Choose_legal_index { index = 1 } }
  ; Set_rules_standing_yield { seq = 18; standing_yield = None }
  ; Set_rules_standing_yield
      { seq = 19; standing_yield = Some Protocol.Rules_standing_yield.Until_my_turn }
  ; Set_rules_hold_priority { seq = 20; hold_priority = true }
  ; Set_max_seats { seq = 21; max_seats = 4 }
  ; Compile_missing_cards
      { seq = 24; compile_catalog = true; compile_rules = true; target_seat = None }
  ; Compile_missing_cards
      { seq = 25; compile_catalog = true; compile_rules = false; target_seat = Some 1 }
  ; Request_engine_upgrade { seq = 27; target_seat = None }
  ; Request_engine_upgrade { seq = 28; target_seat = Some 1 }
  ; Reset_to_rules_lobby { seq = 26 }
  ]
;;

(* -------------------------------------------------------------------------- *)
(* Self-checks: OCaml round-trip + constructor coverage *)
(* -------------------------------------------------------------------------- *)

let assert_unique_tag_count ~label ~expected ~tag_of items =
  let tags = List.map items ~f:tag_of |> String.Set.of_list in
  let actual = Set.length tags in
  if actual <> expected
  then
    failwithf
      "%s: expected %d distinct constructor tags, found %d"
      label
      expected
      actual
      ()
;;

let verify_self_consistency () =
  assert_unique_tag_count
    ~label:"Server_msg"
    ~expected:13
    ~tag_of:server_msg_tag
    server_msg_fixtures;
  assert_unique_tag_count
    ~label:"Client_msg"
    ~expected:20
    ~tag_of:client_msg_tag
    client_msg_fixtures;
  assert_unique_tag_count
    ~label:"Command"
    ~expected:59
    ~tag_of:command_tag
    command_fixtures;
  assert_unique_tag_count
    ~label:"Table_event"
    ~expected:13
    ~tag_of:table_event_tag
    table_event_fixtures;
  assert_unique_tag_count
    ~label:"Rules_prompt"
    ~expected:5
    ~tag_of:rules_prompt_tag
    rules_prompt_fixtures;
  let emitted_opening_stages =
    List.filter_map rules_prompt_fixtures ~f:(function
      | Opening_hand { stage; _ } -> Some stage
      | Priority _ | Declare_attackers _ | Declare_blockers _ | Choose_options _ -> None)
  in
  assert_unique_tag_count
    ~label:"Opening_hand_stage"
    ~expected:(List.length Protocol.Opening_hand_stage.all)
    ~tag_of:opening_hand_stage_tag
    emitted_opening_stages;
  assert_unique_tag_count
    ~label:"Rules_action"
    ~expected:6
    ~tag_of:rules_action_tag
    rules_action_fixtures;
  assert_unique_tag_count
    ~label:"Rules_legal_choice.kind"
    ~expected:4
    ~tag_of:(fun (c : Protocol.Rules_legal_choice.t) ->
      rules_legal_choice_kind_tag c.kind)
    rules_legal_choices;
  assert_unique_tag_count ~label:"Zone" ~expected:7 ~tag_of:zone_tag all_zones;
  assert_unique_tag_count
    ~label:"Zone_destination"
    ~expected:9
    ~tag_of:zone_destination_tag
    all_zone_destinations;
  (* Nested protocol sum-type coverage assertions extracted directly from emitted fixtures *)
  let emitted_viewers =
    List.filter_map server_msg_fixtures ~f:(function
      | Welcome { viewer; _ } -> Some viewer
      | View { view; _ } -> Some view.viewer
      | Manual_chat_delta _
      | Log _
      | Bots _
      | Import_result _
      | Compile_missing_progress _
      | Compile_missing_result _
      | Engine_upgrade_result _
      | Error _
      | Pong _
      | Payment_preview _
      | Rules_state _ -> None)
  in
  assert_unique_tag_count ~label:"Viewer" ~expected:2 ~tag_of:viewer_tag emitted_viewers;
  let emitted_view_auto_pass =
    List.concat_map server_msg_fixtures ~f:(function
      | View { view; _ } -> List.map view.players ~f:(fun p -> p.auto_pass)
      | Welcome _
      | Manual_chat_delta _
      | Log _
      | Bots _
      | Import_result _
      | Compile_missing_progress _
      | Compile_missing_result _
      | Engine_upgrade_result _
      | Error _
      | Pong _
      | Payment_preview _
      | Rules_state _ -> [])
  in
  assert_unique_tag_count
    ~label:"Auto_pass (View)"
    ~expected:4
    ~tag_of:auto_pass_tag
    emitted_view_auto_pass;
  let emitted_cmd_auto_pass =
    List.filter_map command_fixtures ~f:(function
      | Set_auto_pass { mode } -> Some mode
      | _ -> None)
  in
  assert_unique_tag_count
    ~label:"Auto_pass (Command)"
    ~expected:4
    ~tag_of:auto_pass_tag
    emitted_cmd_auto_pass;
  let emitted_steps =
    List.filter_map command_fixtures ~f:(function
      | Set_step { step } -> Some step
      | _ -> None)
  in
  assert_unique_tag_count ~label:"Step" ~expected:12 ~tag_of:step_tag emitted_steps;
  let emitted_reveal_audiences =
    List.filter_map command_fixtures ~f:(function
      | Reveal_objects { audience; _ } | Reveal_hand { audience } -> Some audience
      | _ -> None)
  in
  assert_unique_tag_count
    ~label:"Reveal_audience"
    ~expected:2
    ~tag_of:reveal_audience_tag
    emitted_reveal_audiences;
  let emitted_stack_item_kinds =
    List.concat_map server_msg_fixtures ~f:(function
      | View { view; _ } -> List.map view.stack ~f:(fun item -> item.kind)
      | Welcome _
      | Manual_chat_delta _
      | Log _
      | Bots _
      | Import_result _
      | Compile_missing_progress _
      | Compile_missing_result _
      | Engine_upgrade_result _
      | Error _
      | Pong _
      | Payment_preview _
      | Rules_state _ -> [])
  in
  assert_unique_tag_count
    ~label:"Stack_item_kind"
    ~expected:2
    ~tag_of:stack_item_kind_tag
    emitted_stack_item_kinds;
  let emitted_targets =
    List.concat_map server_msg_fixtures ~f:(function
      | View { view; _ } ->
        List.concat_map view.stack ~f:(fun item -> item.targets)
        @ List.map view.arrows ~f:(fun arrow -> arrow.target)
      | Welcome _
      | Manual_chat_delta _
      | Log _
      | Bots _
      | Import_result _
      | Compile_missing_progress _
      | Compile_missing_result _
      | Engine_upgrade_result _
      | Error _
      | Pong _
      | Payment_preview _
      | Rules_state _ -> [])
    @ List.concat_map command_fixtures ~f:(function
      | Cast { targets; _ } | Add_stack_placeholder { targets; _ } -> targets
      | Add_target_arrow { target; _ } | Remove_target_arrow { target; _ } -> [ target ]
      | _ -> [])
  in
  assert_unique_tag_count ~label:"Target" ~expected:3 ~tag_of:target_tag emitted_targets;
  let emitted_arrow_sources =
    List.concat_map server_msg_fixtures ~f:(function
      | View { view; _ } -> List.map view.arrows ~f:(fun arrow -> arrow.source)
      | Welcome _
      | Manual_chat_delta _
      | Log _
      | Bots _
      | Import_result _
      | Compile_missing_progress _
      | Compile_missing_result _
      | Engine_upgrade_result _
      | Error _
      | Pong _
      | Payment_preview _
      | Rules_state _ -> [])
    @ List.filter_map command_fixtures ~f:(function
      | Add_target_arrow { source; _ } | Remove_target_arrow { source; _ } -> Some source
      | _ -> None)
  in
  assert_unique_tag_count
    ~label:"Arrow_source"
    ~expected:2
    ~tag_of:arrow_source_tag
    emitted_arrow_sources;
  let emitted_log_kinds =
    List.concat_map server_msg_fixtures ~f:(function
      | Log { entries } -> List.map entries ~f:(fun e -> e.kind)
      | View { log; _ } | Manual_chat_delta { log; _ } -> List.map log ~f:(fun e -> e.kind)
      | Welcome _
      | Bots _
      | Import_result _
      | Compile_missing_progress _
      | Compile_missing_result _
      | Engine_upgrade_result _
      | Error _
      | Pong _
      | Payment_preview _
      | Rules_state _ -> [])
  in
  assert_unique_tag_count
    ~label:"Log_kind"
    ~expected:5
    ~tag_of:log_kind_tag
    emitted_log_kinds;
  let emitted_server_bot_personas =
    List.concat_map server_msg_fixtures ~f:(function
      | Bots { bots; _ } -> List.map bots ~f:(fun b -> b.persona)
      | Welcome _
      | View _
      | Manual_chat_delta _
      | Log _
      | Import_result _
      | Compile_missing_progress _
      | Compile_missing_result _
      | Engine_upgrade_result _
      | Error _
      | Pong _
      | Payment_preview _
      | Rules_state _ -> [])
  in
  assert_unique_tag_count
    ~label:"Bot_persona (Server_msg)"
    ~expected:4
    ~tag_of:bot_persona_tag
    emitted_server_bot_personas;
  let emitted_client_bot_personas =
    List.filter_map client_msg_fixtures ~f:(function
      | Add_bot { persona; _ } -> Some persona
      | _ -> None)
  in
  assert_unique_tag_count
    ~label:"Bot_persona (Client_msg)"
    ~expected:4
    ~tag_of:bot_persona_tag
    emitted_client_bot_personas;
  let emitted_bot_engines =
    List.concat_map server_msg_fixtures ~f:(function
      | Bots { bots; _ } -> List.map bots ~f:(fun b -> b.engine)
      | Welcome _
      | View _
      | Manual_chat_delta _
      | Log _
      | Import_result _
      | Compile_missing_progress _
      | Compile_missing_result _
      | Engine_upgrade_result _
      | Error _
      | Pong _
      | Payment_preview _
      | Rules_state _ -> [])
    @ List.filter_map client_msg_fixtures ~f:(function
      | Add_bot { engine; _ } | Fill_bots_and_start_rules { engine; _ } -> Some engine
      | _ -> None)
  in
  assert_unique_tag_count
    ~label:"Bot_engine"
    ~expected:2
    ~tag_of:bot_engine_tag
    emitted_bot_engines;
  let emitted_bot_deck_sources =
    List.filter_map client_msg_fixtures ~f:(function
      | Add_bot { deck; _ } -> Some deck
      | _ -> None)
  in
  assert_unique_tag_count
    ~label:"Bot_deck_source"
    ~expected:2
    ~tag_of:bot_deck_source_tag
    emitted_bot_deck_sources;
  let emitted_bot_control_actions =
    List.filter_map client_msg_fixtures ~f:(function
      | Control_bot { action; _ } -> Some action
      | _ -> None)
  in
  assert_unique_tag_count
    ~label:"Bot_control_action"
    ~expected:3
    ~tag_of:bot_control_action_tag
    emitted_bot_control_actions;
  let emitted_rules_modes =
    List.filter_map server_msg_fixtures ~f:(function
      | Rules_state s -> Some s.mode
      | Payment_preview _
      | Welcome _
      | View _
      | Manual_chat_delta _
      | Log _
      | Bots _
      | Import_result _
      | Compile_missing_progress _
      | Compile_missing_result _
      | Engine_upgrade_result _
      | Error _
      | Pong _ -> None)
  in
  assert_unique_tag_count
    ~label:"Rules_mode"
    ~expected:2
    ~tag_of:rules_mode_tag
    emitted_rules_modes;
  let emitted_rules_game_phases =
    List.filter_map server_msg_fixtures ~f:(function
      | Rules_state s -> Some s.phase
      | Payment_preview _
      | Welcome _
      | View _
      | Manual_chat_delta _
      | Log _
      | Bots _
      | Import_result _
      | Compile_missing_progress _
      | Compile_missing_result _
      | Engine_upgrade_result _
      | Error _
      | Pong _ -> None)
  in
  assert_unique_tag_count
    ~label:"Rules_game_phase"
    ~expected:3
    ~tag_of:rules_game_phase_tag
    emitted_rules_game_phases;
  let emitted_standing_yields =
    List.filter_map rules_action_fixtures ~f:(function
      | Pass { standing_yield } -> standing_yield
      | Choose_with_mana _
      | Choose_legal_index _
      | Declare_attackers _
      | Declare_blockers _
      | Choose_option_indices _ -> None)
  in
  assert_unique_tag_count
    ~label:"Rules_standing_yield"
    ~expected:3
    ~tag_of:rules_standing_yield_tag
    emitted_standing_yields;
  let emitted_rules_targets =
    List.filter_map rules_legal_choices ~f:(fun (c : Protocol.Rules_legal_choice.t) ->
      match c.kind with
      | Cast_spell { target; _ } -> target
      | Pass | Play_land _ | Special_action _ -> None)
  in
  assert_unique_tag_count
    ~label:"Rules_target"
    ~expected:3
    ~tag_of:rules_target_tag
    emitted_rules_targets;
  let emitted_compile_stages =
    List.filter_map server_msg_fixtures ~f:(function
      | Compile_missing_progress { stage; _ } -> Some stage
      | Welcome _
      | View _
      | Manual_chat_delta _
      | Log _
      | Bots _
      | Import_result _
      | Compile_missing_result _
      | Engine_upgrade_result _
      | Error _
      | Pong _
      | Payment_preview _
      | Rules_state _ -> None)
  in
  assert_unique_tag_count
    ~label:"Compile_stage"
    ~expected:(List.length Protocol.Compile_stage.all)
    ~tag_of:compile_stage_tag
    emitted_compile_stages;
  let emitted_compiled_rules_statuses =
    List.concat_map server_msg_fixtures ~f:(function
      | Compile_missing_result { results; _ } ->
        List.map results ~f:(fun r -> r.rules_status)
      | Welcome _
      | View _
      | Manual_chat_delta _
      | Log _
      | Bots _
      | Import_result _
      | Compile_missing_progress _
      | Engine_upgrade_result _
      | Error _
      | Pong _
      | Payment_preview _
      | Rules_state _ -> [])
  in
  assert_unique_tag_count
    ~label:"Compiled_rules_status"
    ~expected:(List.length Protocol.Compiled_rules_status.all)
    ~tag_of:compiled_rules_status_tag
    emitted_compiled_rules_statuses;
  List.iteri server_msg_fixtures ~f:(fun idx msg ->
    let encoded = Protocol.encode_server_msg msg in
    match Protocol.decode_server_msg encoded with
    | Error err ->
      failwithf
        "Server_msg[%d] (%s) round-trip decode failed: %s"
        idx
        (server_msg_tag msg)
        (Error.to_string_hum err)
        ()
    | Ok decoded ->
      if not (Protocol.Server_msg.equal msg decoded)
      then failwithf "Server_msg[%d] (%s) round-trip mismatch" idx (server_msg_tag msg) ());
  List.iteri client_msg_fixtures ~f:(fun idx msg ->
    let encoded = Protocol.encode_client_msg msg in
    match Protocol.decode_client_msg encoded with
    | Error err ->
      failwithf
        "Client_msg[%d] (%s) round-trip decode failed: %s"
        idx
        (client_msg_tag msg)
        (Error.to_string_hum err)
        ()
    | Ok decoded ->
      if not (Protocol.Client_msg.equal msg decoded)
      then failwithf "Client_msg[%d] (%s) round-trip mismatch" idx (client_msg_tag msg) ())
;;

(* -------------------------------------------------------------------------- *)
(* TypeScript fixture emitter *)
(* -------------------------------------------------------------------------- *)

let render_array ~export_name ~ts_type ~to_yojson items =
  let lines =
    List.map items ~f:(fun item ->
      sprintf "  %s," (to_yojson item |> Yojson.Safe.to_string))
  in
  String.concat
    ~sep:"\n"
    ([ sprintf "export const %s: %s[] = [" export_name ts_type ] @ lines @ [ "];" ])
;;

let generate_ts () =
  verify_self_consistency ();
  String.concat
    ~sep:"\n\n"
    [ "// AUTO-GENERATED by test/table_server/gen_wire_fixtures.ml — DO NOT EDIT BY HAND.\n\
       // Regenerate with:\n\
       //   opam exec --switch=oxcaml -- dune exec \
       test/table_server/gen_wire_fixtures.exe -- \\\n\
       //     --write web/src/__tests__/ocaml_wire_fixtures.generated.ts"
    ; "import type {\n\
      \  ClientMsg,\n\
      \  Command,\n\
      \  RulesAction,\n\
      \  RulesPrompt,\n\
      \  ServerMsg,\n\
      \  WireTableEvent,\n\
       } from '../protocol.ts';"
    ; render_array
        ~export_name:"OCAML_SERVER_MSG_FIXTURES"
        ~ts_type:"ServerMsg"
        ~to_yojson:Protocol.Server_msg.yojson_of_t
        server_msg_fixtures
    ; render_array
        ~export_name:"OCAML_CLIENT_MSG_FIXTURES"
        ~ts_type:"ClientMsg"
        ~to_yojson:Protocol.Client_msg.yojson_of_t
        client_msg_fixtures
    ; render_array
        ~export_name:"OCAML_COMMAND_FIXTURES"
        ~ts_type:"Command"
        ~to_yojson:Types.Command.yojson_of_t
        command_fixtures
    ; render_array
        ~export_name:"OCAML_TABLE_EVENT_FIXTURES"
        ~ts_type:"WireTableEvent"
        ~to_yojson:Types.Table_event.yojson_of_t
        table_event_fixtures
    ; render_array
        ~export_name:"OCAML_RULES_PROMPT_FIXTURES"
        ~ts_type:"RulesPrompt"
        ~to_yojson:Protocol.Rules_prompt.yojson_of_t
        rules_prompt_fixtures
    ; render_array
        ~export_name:"OCAML_RULES_ACTION_FIXTURES"
        ~ts_type:"RulesAction"
        ~to_yojson:Protocol.Rules_action.yojson_of_t
        rules_action_fixtures
    ]
  ^ "\n"
;;

let verify_client_jsonl () =
  let lines = In_channel.input_lines In_channel.stdin in
  let failures = ref 0 in
  let checked = ref 0 in
  List.iteri lines ~f:(fun idx raw_line ->
    let line = String.strip raw_line in
    if not (String.is_empty line)
    then (
      incr checked;
      match Protocol.decode_client_msg line with
      | Ok _ -> ()
      | Error err ->
        incr failures;
        eprintf
          "Line %d failed Protocol.decode_client_msg: %s\n  input: %s\n%!"
          (idx + 1)
          (Error.to_string_hum err)
          line));
  if !failures > 0
  then (
    eprintf "Failed to decode %d of %d client JSONL lines.\n%!" !failures !checked;
    exit 1);
  if !checked = 0
  then (
    eprintf "No client JSONL lines provided on stdin.\n%!";
    exit 1)
;;

let usage () =
  eprintf
    "Usage:\n\
    \  gen_wire_fixtures.exe --write <path>\n\
    \  gen_wire_fixtures.exe --check <path>\n\
    \  gen_wire_fixtures.exe --verify-client-jsonl < messages.jsonl\n\
     %!";
  exit 2
;;

let () =
  match Array.to_list Stdlib.Sys.argv with
  | [ _; "--write"; path ] ->
    let content = generate_ts () in
    Out_channel.write_all path ~data:content
  | [ _; "--check"; path ] ->
    let expected = generate_ts () in
    let actual =
      try Some (In_channel.read_all path) with
      | Sys_error _ -> None
    in
    (match actual with
     | Some content when String.equal content expected -> ()
     | None ->
       eprintf
         "Wire fixture file missing: %s\n\
          Regenerate with:\n\
         \  opam exec --switch=oxcaml -- dune exec \
          test/table_server/gen_wire_fixtures.exe -- --write %s\n\
          %!"
         path
         path;
       exit 1
     | Some _ ->
       eprintf
         "Wire fixture file is out of date: %s\n\
          Regenerate with:\n\
         \  opam exec --switch=oxcaml -- dune exec \
          test/table_server/gen_wire_fixtures.exe -- --write %s\n\
          %!"
         path
         path;
       exit 1)
  | [ _; "--verify-client-jsonl" ] -> verify_client_jsonl ()
  | _ -> usage ()
;;

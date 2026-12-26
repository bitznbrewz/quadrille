open! Core
open Quadrille_table
open Quadrille_table_server

let make_bf_obj
      ~id
      ~name
      ~type_line
      ?(mana_cost = "")
      ?(oracle_text = "")
      ?(power = None)
      ?(toughness = None)
      ?(is_land = false)
      ?(tapped = false)
      ()
  : View.Visible_object.t
  =
  let card =
    Card_ref.simple
      ~type_line
      ~mana_cost
      ~oracle_text
      ?power
      ?toughness
      ~is_land
      ~is_permanent:true
      name
  in
  { id
  ; card_id = None
  ; card = Some card
  ; owner = 0
  ; controller = 0
  ; zone = Zone.Battlefield 0
  ; tapped
  ; prepared_spell = None
  ; rules_status = None
  ; does_not_untap = false
  ; face_down = false
  ; active_face = 0
  ; flipped = false
  ; counters = Counter_map.empty
  ; attached_to = None
  ; note = ""
  ; position = Position.origin
  ; z_index = 0
  ; hand_index = None
  ; stack_count = 1
  ; is_commander = false
  ; revealed_to_all = false
  ; revealed_to_seats = []
  }
;;

let make_ws_tracker () =
  let catalog : Card_ref.t Int.Table.t = Int.Table.create () in
  let latest_view : View.t option ref = ref None in
  let latest_log : Visible_log_entry.t list ref = ref [] in
  let latest_bots : Protocol.Bot_seat_info.t list ref = ref [] in
  let all_events : Table_event.t list ref = ref [] in
  let hydrate_obj (o : View.Visible_object.t) : View.Visible_object.t =
    match o.card, o.card_id with
    | Some _, _ | None, None -> o
    | None, Some cid -> { o with card = Hashtbl.find catalog cid }
  in
  let hydrate_player (p : View.Player_view.t) : View.Player_view.t =
    { p with
      hand = List.map p.hand ~f:hydrate_obj
    ; battlefield = List.map p.battlefield ~f:hydrate_obj
    ; graveyard = List.map p.graveyard ~f:hydrate_obj
    ; exile = List.map p.exile ~f:hydrate_obj
    ; command = List.map p.command ~f:hydrate_obj
    }
  in
  let hydrate_stack (s : View.Visible_stack_item.t) : View.Visible_stack_item.t =
    match s.card, s.card_id with
    | Some _, _ | None, None -> s
    | None, Some cid -> { s with card = Hashtbl.find catalog cid }
  in
  let on_msg (msg : Protocol.Server_msg.t) =
    match msg with
    | Protocol.Server_msg.View
        { catalog_reset; card_catalog; log_reset; view; log; events; _ } ->
      if catalog_reset then Hashtbl.clear catalog;
      List.iter card_catalog ~f:(fun (e : Card_catalog_entry.t) ->
        Hashtbl.set catalog ~key:e.card_id ~data:e.card);
      let hydrated =
        { view with
          players = List.map view.players ~f:hydrate_player
        ; stack = List.map view.stack ~f:hydrate_stack
        }
      in
      latest_view := Some hydrated;
      if log_reset
      then latest_log := log
      else latest_log := !latest_log @ log;
      if not (List.is_empty events) then all_events := !all_events @ events
    | Protocol.Server_msg.Bots { bots; _ } -> latest_bots := bots
    | _ -> ()
  in
  latest_view, latest_log, latest_bots, all_events, on_msg
;;

let%expect_test "Bot_macros auto-tapper preserves flexible sources and respects summoning sickness & commander tax" =
  let forest1 = make_bf_obj ~id:1 ~name:"Forest" ~type_line:"Basic Land — Forest" ~is_land:true () in
  let island1 = make_bf_obj ~id:2 ~name:"Island" ~type_line:"Basic Land — Island" ~is_land:true () in
  let tower =
    make_bf_obj
      ~id:3
      ~name:"Command Tower"
      ~type_line:"Land"
      ~oracle_text:"{T}: Add one mana of any color in your commander's color identity."
      ~is_land:true
      ()
  in
  let sol_ring =
    make_bf_obj
      ~id:4
      ~name:"Sol Ring"
      ~type_line:"Artifact"
      ~mana_cost:"{1}"
      ~oracle_text:"{T}: Add {C}{C}."
      ()
  in
  let elves =
    make_bf_obj
      ~id:5
      ~name:"Llanowar Elves"
      ~type_line:"Creature — Elf Druid"
      ~mana_cost:"{G}"
      ~oracle_text:"{T}: Add {G}."
      ~power:(Some "1")
      ~toughness:(Some "1")
      ()
  in
  let bf = [ forest1; island1; tower; sol_ring; elves ] in
  let sick = Int.Set.singleton 5 in
  (* {1}{G}: should tap Forest (#1) and Island (#2), preserving Command Tower (#3) & Sol Ring (#4)! *)
  let tap_1g =
    Bot_macros.solve_mana_payment ~battlefield:bf ~summoning_sick_ids:sick ~mana_cost:"{1}{G}" ~extra_generic:0
  in
  (* {1}{U}{G} + commander tax 2 (= {3}{U}{G}): needs all 4 non-sick sources (5 mana total) *)
  let tap_taxed =
    Bot_macros.solve_mana_payment ~battlefield:bf ~summoning_sick_ids:sick ~mana_cost:"{1}{U}{G}" ~extra_generic:2
  in
  (* {G}{G} with Llanowar Elves sick: must tap Forest (#1) + Command Tower (#3) *)
  let tap_gg_sick =
    Bot_macros.solve_mana_payment ~battlefield:bf ~summoning_sick_ids:sick ~mana_cost:"{G}{G}" ~extra_generic:0
  in
  (* {4}{U}{G} + tax 4 (= {8}{U}{G}): unaffordable *)
  let tap_unaffordable =
    Bot_macros.solve_mana_payment ~battlefield:bf ~summoning_sick_ids:sick ~mana_cost:"{4}{U}{G}" ~extra_generic:4
  in
  printf "tap_1g=%s\n" (Sexp.to_string ([%sexp_of: int list option] tap_1g));
  printf "tap_taxed=%s\n" (Sexp.to_string ([%sexp_of: int list option] tap_taxed));
  printf "tap_gg_sick=%s\n" (Sexp.to_string ([%sexp_of: int list option] tap_gg_sick));
  printf "tap_unaffordable=%s\n" (Sexp.to_string ([%sexp_of: int list option] tap_unaffordable));
  (* Verify Declare_attack macro lowering respects vigilance, adds arrows, and posts combat math *)
  let assignments : Bot_macros.Attack_assignment.t list =
    [ { object_id = 10
      ; card_name = "Grizzly Bears"
      ; power = 2
      ; toughness = 2
      ; vigilance = false
      ; defender_seat = 0
      ; defender_name = "Alice"
      }
    ; { object_id = 11
      ; card_name = "Serra Angel"
      ; power = 4
      ; toughness = 4
      ; vigilance = true
      ; defender_seat = 0
      ; defender_name = "Alice"
      }
    ]
  in
  let summary = Bot_macros.format_combat_summary assignments in
  let cmds =
    Bot_macros.to_commands
      ~seat:1
      (Bot_macros.Macro.Declare_attack { assignments; combat_summary = summary })
  in
  printf "combat_summary=%s\n" summary;
  printf "combat_cmds=%s\n"
    (List.map cmds ~f:Command.short_description |> String.concat ~sep:" | ");
  [%expect
    {|
    tap_1g=((1 2))
    tap_taxed=((1 2 3 4))
    tap_gg_sick=((1 3))
    tap_unaffordable=()
    combat_summary=Attacking Alice with Grizzly Bears (2/2), Serra Angel (4/4) (6 total power).
    combat_cmds=declare attackers | chat
    |}]
;;

let%expect_test "in-process Fourtop bots: Add_bot (custom & Sparky fallback), hidden-info firewall, auto-tap cast, attack arrows, table talk, pause/remove" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_bot_srv_" "" in
    let fixture_resolver names =
      let resolved =
        List.fold names ~init:String.Map.empty ~f:(fun m name ->
          let lower = String.lowercase (String.strip name) in
          let card =
            match lower with
            | "forest" ->
              Card_ref.simple
                ~type_line:"Basic Land — Forest"
                ~oracle_text:"({T}: Add {G}.)"
                ~is_land:true
                ~is_permanent:true
                "Forest"
            | "llanowar elves" ->
              Card_ref.simple
                ~type_line:"Creature — Elf Druid"
                ~mana_cost:"{G}"
                ~oracle_text:"{T}: Add {G}."
                ~power:"1"
                ~toughness:"1"
                ~cmc:1
                ~is_land:false
                ~is_permanent:true
                "Llanowar Elves"
            | "grizzly bears" ->
              Card_ref.simple
                ~type_line:"Creature — Bear"
                ~mana_cost:"{1}{G}"
                ~oracle_text:""
                ~power:"2"
                ~toughness:"2"
                ~cmc:2
                ~is_land:false
                ~is_permanent:true
                "Grizzly Bears"
            | "aesi, tyrant of gyre strait" ->
              Card_ref.simple
                ~type_line:"Legendary Creature — Serpent"
                ~mana_cost:"{4}{G}{U}"
                ~oracle_text:"You may play an additional land on each of your turns."
                ~power:"5"
                ~toughness:"5"
                ~cmc:6
                ~is_land:false
                ~is_permanent:true
                "Aesi, Tyrant of Gyre Strait"
            | _ ->
              Card_ref.simple
                ~type_line:"Creature — Custom"
                ~mana_cost:"{G}"
                ~oracle_text:"Haste"
                ~power:"2"
                ~toughness:"2"
                ~cmc:1
                ~is_land:false
                ~is_permanent:true
                name
          in
          Map.set m ~key:lower ~data:card)
      in
      return (resolved, [])
    in
    (* Configure Sparky to point at a guaranteed-unreachable local port (1) with short timeout
       so we deterministically test the automatic fast Heuristic fallback + circuit breaker. *)
    let sleeping_sparky =
      Bot_seat.Sparky_config.default
        ~host:"127.0.0.1"
        ~port:1
        ~model:"inkling-2-mini"
        ~http_timeout:(Time_ns.Span.of_ms 250.0)
        ~cooldown:(Time_ns.Span.of_sec 60.0)
        ()
    in
    let%bind server =
      Quadrille_table_server.start
        ~port:0
        ~static_dir:"/nonexistent_static"
        ~data_dir
        ~scryfall_resolver:fixture_resolver
        ~sparky_config:sleeping_sparky
        ~bot_think_delay:Time_ns.Span.zero
        ()
    in
    Monitor.protect
      ~finally:(fun () -> Quadrille_table_server.close server)
      (fun () ->
        let port = Quadrille_table_server.listening_port server in
        (* 1. Verify /api/bot-presets HTTP endpoint *)
        let%bind _resp, body =
          Cohttp_async.Client.get (Uri.of_string (sprintf "http://127.0.0.1:%d/api/bot-presets" port))
        in
        let%bind body_str = Cohttp_async.Body.to_string body in
        let presets_json = Yojson.Safe.from_string body_str in
        let presets_list = Yojson.Safe.Util.(presets_json |> member "presets" |> to_list) in
        printf "api_presets_nonempty=%b\n" (not (List.is_empty presets_list));
        (* 2. Connect human Alice to a 4-seat room *)
        let%bind _, ws =
          Cohttp_async_websocket.Client.create
            ~opcode:`Text
            (Uri.of_string (sprintf "http://127.0.0.1:%d/ws" port))
          >>| Or_error.ok_exn
        in
        let reader, writer = Websocket.pipes ws in
        let send_client (msg : Protocol.Client_msg.t) =
          Pipe.write_without_pushback writer (Protocol.encode_client_msg msg)
        in
        let latest_view, latest_log, latest_bots, all_events, on_msg = make_ws_tracker () in
        let wait_until ~pred =
          let rec loop () =
            if pred ()
            then return ()
            else (
              match%bind Clock_ns.with_timeout (Time_ns.Span.of_sec 10.0) (Pipe.read reader) with
              | `Timeout -> failwith "timed out waiting for server message"
              | `Result `Eof -> failwith "unexpected EOF"
              | `Result (`Ok raw) ->
                let msg = Protocol.decode_server_msg raw |> Or_error.ok_exn in
                on_msg msg;
                loop ())
          in
          loop ()
        in
        send_client
          (Protocol.Client_msg.Hello
             { room = "bot-arena"
             ; name = "Alice"
             ; token = None
             ; max_seats = Some 4
             ; as_spectator = None
             });
        let%bind () = wait_until ~pred:(fun () -> Option.is_some !latest_view) in
        (* 3. Alice adds Bot 1 (Heuristic + custom pasted Moxfield decklist with Haste creatures) *)
        (* Any seven cards must contain both a land and a castable
           creature, regardless of the manual room's shuffle seed. *)
        let custom_deck =
          "Commander:\n1 Aesi, Tyrant of Gyre Strait\n\nDeck:\n6 Forest\n6 Blitz Wolf\n"
        in
        send_client
          (Protocol.Client_msg.Add_bot
             { seq = 1
             ; name = Some "TimmyBot"
             ; persona = Protocol.Bot_persona.Timmy
             ; engine = Protocol.Bot_engine.Heuristic
             ; deck = Protocol.Bot_deck_source.Custom_decklist { decklist_text = custom_deck }
             ; spark_host = None
             });
        let%bind () =
          wait_until ~pred:(fun () ->
            List.length !latest_bots = 1
            && Option.value_map !latest_view ~default:false ~f:(fun v ->
              List.length v.players = 2
              && (List.nth_exn v.players 1).hand_count = 7))
        in
        (* 4. Verify hidden-information firewall: Alice sees Bot's hand_count=7 but empty hand list *)
        let view_after_bot1 = Option.value_exn !latest_view in
        let bot1_in_alice_view = List.nth_exn view_after_bot1.players 1 in
        printf
          "bot1_joined: name=%s hand_count=%d alice_sees_bot_hand=%d cmd_count=%d\n"
          bot1_in_alice_view.name
          bot1_in_alice_view.hand_count
          (List.length bot1_in_alice_view.hand)
          (List.length bot1_in_alice_view.command);
        (* 5. Alice ends her turn -> Turn 2 (TimmyBot's turn).
           Whenever priority passes to Alice during Turn 2 (including to respond to Blitz Wolf on the stack!),
           Alice passes priority so TimmyBot resolves its spell, attacks, and finishes Turn 2! *)
        let alice_seq = ref 2 in
        let send_alice_cmd command =
          let s = !alice_seq in
          incr alice_seq;
          send_client (Protocol.Client_msg.Command { seq = s; command })
        in
        send_alice_cmd Quadrille_table.Command.End_turn;
        let saw_bot_spell_on_stack = ref false in
        let last_alice_passed_ver = ref (-1) in
        let rec drive_turn2 () =
          match !latest_view with
          | Some v when v.turn_number >= 3 && v.active_player = 0 -> return ()
          | _ ->
            (match%bind Clock_ns.with_timeout (Time_ns.Span.of_sec 5.0) (Pipe.read reader) with
             | `Timeout ->
               let dbg =
                 Option.value_map !latest_view ~default:"none" ~f:(fun v ->
                   sprintf
                     "turn=%d active=%d step=%s prio=%s stack=%d"
                     v.turn_number
                     v.active_player
                     (Step.to_string v.step)
                     (Option.value_map v.priority ~default:"none" ~f:Int.to_string)
                     (List.length v.stack))
               in
               failwithf "timed out driving turn 2 (%s)" dbg ()
             | `Result `Eof -> failwith "unexpected EOF"
             | `Result (`Ok raw) ->
               let msg = Protocol.decode_server_msg raw |> Or_error.ok_exn in
               on_msg msg;
               (match msg with
                | Protocol.Server_msg.View { version; view; _ } ->
                  if not (List.is_empty view.stack) then saw_bot_spell_on_stack := true;
                  if view.turn_number = 2
                     && Option.equal Int.equal view.priority (Some 0)
                     && version > !last_alice_passed_ver
                  then (
                    last_alice_passed_ver := version;
                    send_alice_cmd Quadrille_table.Command.Pass_priority)
                | _ -> ());
               drive_turn2 ())
        in
        let%bind () = drive_turn2 () in
        let v_t3 = Option.value_exn !latest_view in
        let bot1_t3 = List.nth_exn v_t3.players 1 in
        let bot1_has_land =
          List.exists bot1_t3.battlefield ~f:(fun o ->
            Option.value_map o.card ~default:false ~f:(fun c -> c.is_land))
        in
        let bot1_has_creature =
          List.exists bot1_t3.battlefield ~f:(fun o ->
            Option.value_map o.card ~default:false ~f:(fun c ->
              String.is_substring (String.lowercase c.type_line) ~substring:"creature"))
        in
        let combat_chat_posted =
          List.exists !latest_log ~f:(fun e ->
            Log_kind.equal e.kind Log_kind.Chat
            && String.is_substring e.text ~substring:"Attacking Alice")
        in
        let attack_event_emitted =
          List.exists !all_events ~f:(function
            | Table_event.Attackers_declared { seat = 1; target_seat = 0; _ } -> true
            | _ -> false)
        in
        printf
          "after_bot1_turn: turn=%d active=%d saw_stack=%b land_played=%b creature_cast=%b combat_math_chat=%b attack_event=%b\n"
          v_t3.turn_number
          v_t3.active_player
          !saw_bot_spell_on_stack
          bot1_has_land
          bot1_has_creature
          combat_chat_posted
          attack_event_emitted;
        (* 6. Alice sends a truce/deal message in room chat -> TimmyBot replies via Social_ledger! *)
        let chat_count_before =
          List.count !latest_log ~f:(fun e ->
            Log_kind.equal e.kind Log_kind.Chat
            && Option.equal Int.equal e.actor (Some 1))
        in
        send_client
          (Protocol.Client_msg.Command
             { seq = 4
             ; command =
                 Quadrille_table.Command.Chat
                   { message = "Hey TimmyBot, want to make a truce?" }
             });
        let%bind () =
          wait_until ~pred:(fun () ->
            List.count !latest_log ~f:(fun e ->
              Log_kind.equal e.kind Log_kind.Chat
              && Option.equal Int.equal e.actor (Some 1))
            > chat_count_before)
        in
        printf "bot1_replied_to_deal=true\n";
        (* 7. Add Bot 2 with Sparky_llm pointing at unreachable port -> falls back to Heuristic cleanly *)
        let first_preset_id =
          Yojson.Safe.Util.(List.hd_exn presets_list |> member "id" |> to_string)
        in
        send_client
          (Protocol.Client_msg.Add_bot
             { seq = 5
             ; name = Some "SparkyPolitician"
             ; persona = Protocol.Bot_persona.Politician
             ; engine = Protocol.Bot_engine.Sparky_llm
             ; deck = Protocol.Bot_deck_source.Preset { preset_id = first_preset_id }
             ; spark_host = None
             });
        let%bind () =
          wait_until ~pred:(fun () ->
            List.length !latest_bots = 2
            && Option.value_map !latest_view ~default:false ~f:(fun v ->
              List.length v.players = 3
              && (List.nth_exn v.players 2).hand_count = 7))
        in
        (* 8. Pause Bot 1, then send a deal chat so SparkyPolitician exercises its sleeping-Sparky fallback! *)
        send_client
          (Protocol.Client_msg.Control_bot
             { seq = 6; seat = 1; action = Protocol.Bot_control_action.Pause });
        let%bind () =
          wait_until ~pred:(fun () ->
            List.exists !latest_bots ~f:(fun b -> b.seat = 1 && b.paused))
        in
        let paused_ok = List.exists !latest_bots ~f:(fun b -> b.seat = 1 && b.paused) in
        send_alice_cmd
          (Quadrille_table.Command.Chat
             { message = "SparkyPolitician, truce for 2 turns?" });
        let%bind () =
          wait_until ~pred:(fun () ->
            List.exists !latest_bots ~f:(fun b ->
              b.seat = 2 && String.is_substring b.status ~substring:"fallback"))
        in
        let sparky_fell_back =
          List.exists !latest_bots ~f:(fun b ->
            b.seat = 2 && String.is_substring b.status ~substring:"fallback")
        in
        send_client
          (Protocol.Client_msg.Control_bot
             { seq = 7; seat = 1; action = Protocol.Bot_control_action.Remove });
        let%bind () =
          wait_until ~pred:(fun () ->
            not (List.exists !latest_bots ~f:(fun b -> b.seat = 1)))
        in
        printf
          "control_bot: paused_ok=%b sparky_fell_back=%b remaining_bots=%d remaining_engine=%s\n"
          paused_ok
          sparky_fell_back
          (List.length !latest_bots)
          (Sexp.to_string
             (Protocol.Bot_engine.sexp_of_t (List.hd_exn !latest_bots).engine));
        Pipe.close writer;
        return ()));
  [%expect
    {|
    api_presets_nonempty=true
    bot1_joined: name=TimmyBot hand_count=7 alice_sees_bot_hand=0 cmd_count=1
    after_bot1_turn: turn=3 active=0 saw_stack=true land_played=true creature_cast=true combat_math_chat=true attack_event=true
    bot1_replied_to_deal=true
    control_bot: paused_ok=true sparky_fell_back=true remaining_bots=1 remaining_engine=Sparky_llm
    |}]
;;

let%expect_test "Bot_bridge 6-seat projection stays sticky across life changes and never mis-maps unprojected active_player to self" =
  let make_player seat life : View.Player_view.t =
    { seat
    ; name = sprintf "P%d" seat
    ; life
    ; commander_damage = []
    ; counters = Counter_map.empty
    ; commander_casts = []
    ; emblems = []
    ; rules_status = None
    ; auto_pass = Auto_pass.Off
    ; mulligan_count = 0
    ; library_count = 50
    ; hand_count = 7
    ; hand = []
    ; revealed_library_top = None
    ; revealed_hand_cards = []
    ; battlefield = []
    ; graveyard = []
    ; exile = []
    ; command = []
    }
  in
  let players_6 = List.init 6 ~f:(fun s -> make_player s 40) in
  let m4 = Bot_bridge.Seat_mapping.create ~my_seat:4 ~players:players_6 () in
  let show_map label m =
    let pairs =
      List.filter_map [ 0; 1; 2; 3; 4; 5 ] ~f:(fun s ->
        Option.map (Bot_bridge.Seat_mapping.to_proto m s) ~f:(fun ps ->
          sprintf "%d->%s" s (Quadrille_protocol.Seat.to_string ps)))
    in
    printf "%s: %s\n" label (String.concat ~sep:", " pairs)
  in
  show_map "seat4_initial" m4;
  (* Change life totals dramatically: pinned opponents (5, 0, 1) must NOT reshuffle *)
  let players_life_changed =
    List.map players_6 ~f:(fun p ->
      if p.seat = 2 || p.seat = 3
      then { p with life = 99 }
      else if p.seat = 5
      then { p with life = 5 }
      else p)
  in
  let m4_sticky =
    Bot_bridge.Seat_mapping.create ~previous:m4 ~my_seat:4 ~players:players_life_changed ()
  in
  show_map "seat4_after_life_change" m4_sticky;
  (* Eliminate seat 5 (life=0): only seat 5's slot (Seat_1) should refill with seat 2; seats 0 and 1 stay pinned *)
  let players_seat5_dead =
    List.map players_life_changed ~f:(fun p -> if p.seat = 5 then { p with life = 0 } else p)
  in
  let m4_after_ko =
    Bot_bridge.Seat_mapping.create
      ~previous:m4_sticky
      ~my_seat:4
      ~players:players_seat5_dead
      ()
  in
  show_map "seat4_after_seat5_ko" m4_after_ko;
  (* Unprojected seat 3 is active_player: Seat_view.active_seat must NOT equal for_seat! *)
  let view_unproj : View.t =
    { viewer = Viewer.Seat 4
    ; turn_number = 4
    ; active_player = 3
    ; step = Step.First_main
    ; priority = Some 3
    ; passed_seats = []
    ; can_reopen_priority = false
    ; players = players_6
    ; stack = []
    ; arrows = []
    ; library_view = None
    ; castable_ids = []
    ; alerts = []
    }
  in
  let sv =
    Bot_bridge.build_seat_view
      ~game_id:(Quadrille_protocol.Ids.Game_id.of_int 1)
      ~mapping:m4
      ~my_seat:4
      ~deck_name:"Seat4Deck"
      ~summoning_sick_ids:Int.Set.empty
      ~log:[]
      view_unproj
  in
  printf
    "unprojected_active: for_seat=%s active_seat=%s active_is_self=%b\n"
    (Quadrille_protocol.Seat.to_string sv.for_seat)
    (Quadrille_protocol.Seat.to_string sv.active_seat)
    (Quadrille_protocol.Seat.equal sv.for_seat sv.active_seat);
  (* Seat 1 in a 4-player pod keeps Seat_1 even after Seat 4 & Seat 5 join! *)
  let players_4 = List.take players_6 4 in
  let m1_4p = Bot_bridge.Seat_mapping.create ~my_seat:1 ~players:players_4 () in
  let m1_6p =
    Bot_bridge.Seat_mapping.create ~previous:m1_4p ~my_seat:1 ~players:players_6 ()
  in
  printf
    "seat1_proto_stable: 4p=%s 6p=%s\n"
    (Quadrille_protocol.Seat.to_string (Bot_bridge.Seat_mapping.my_proto_seat m1_4p))
    (Quadrille_protocol.Seat.to_string (Bot_bridge.Seat_mapping.my_proto_seat m1_6p));
  [%expect
    {|
    seat4_initial: 0->Seat_2, 1->Seat_3, 4->Seat_0, 5->Seat_1
    seat4_after_life_change: 0->Seat_2, 1->Seat_3, 4->Seat_0, 5->Seat_1
    seat4_after_seat5_ko: 0->Seat_2, 1->Seat_3, 2->Seat_1, 4->Seat_0
    unprojected_active: for_seat=Seat_0 active_seat=Seat_1 active_is_self=false
    seat1_proto_stable: 4p=Seat_1 6p=Seat_1
    |}]
;;

let%expect_test "smart Auto_pass defaults (zero LLM calls on opponent turn) & 6-seat pod with bots in Seat 4 and Seat 5" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_bot_6seat_" "" in
    let fixture_resolver names =
      let resolved =
        List.fold names ~init:String.Map.empty ~f:(fun m name ->
          let lower = String.lowercase (String.strip name) in
          let card =
            match lower with
            | "forest" ->
              Card_ref.simple
                ~type_line:"Basic Land — Forest"
                ~oracle_text:"({T}: Add {G}.)"
                ~is_land:true
                ~is_permanent:true
                "Forest"
            | "aesi, tyrant of gyre strait" ->
              Card_ref.simple
                ~type_line:"Legendary Creature — Serpent"
                ~mana_cost:"{4}{G}{U}"
                ~oracle_text:""
                ~power:"5"
                ~toughness:"5"
                ~cmc:6
                ~is_land:false
                ~is_permanent:true
                "Aesi, Tyrant of Gyre Strait"
            | "sol ring" ->
              Card_ref.simple
                ~type_line:"Artifact"
                ~mana_cost:"{1}"
                ~oracle_text:"{T}: Add {C}{C}."
                ~cmc:1
                ~is_land:false
                ~is_permanent:true
                "Sol Ring"
            | "sky wolf" ->
              Card_ref.simple
                ~type_line:"Creature — Wolf"
                ~mana_cost:"{G}"
                ~oracle_text:"Flying, Haste"
                ~power:"3"
                ~toughness:"3"
                ~cmc:1
                ~is_land:false
                ~is_permanent:true
                "Sky Wolf"
            | _ ->
              Card_ref.simple
                ~type_line:"Creature — Wolf"
                ~mana_cost:"{G}"
                ~oracle_text:"Haste"
                ~power:"2"
                ~toughness:"2"
                ~cmc:1
                ~is_land:false
                ~is_permanent:true
                name
          in
          Map.set m ~key:lower ~data:card)
      in
      return (resolved, [])
    in
    (* Unreachable Sparky port: if smart Auto_pass ever wrongly invokes the LLM on an
       opponent's turn with no instant responses, status would flip to "fallback". *)
    let unreachable_sparky =
      Bot_seat.Sparky_config.default
        ~host:"127.0.0.1"
        ~port:1
        ~model:"inkling-2-mini"
        ~http_timeout:(Time_ns.Span.of_ms 200.0)
        ~cooldown:(Time_ns.Span.of_sec 60.0)
        ()
    in
    let%bind server =
      Quadrille_table_server.start
        ~port:0
        ~static_dir:"/nonexistent_static"
        ~data_dir
        ~scryfall_resolver:fixture_resolver
        ~sparky_config:unreachable_sparky
        ~bot_think_delay:Time_ns.Span.zero
        ()
    in
    Monitor.protect
      ~finally:(fun () -> Quadrille_table_server.close server)
      (fun () ->
        let port = Quadrille_table_server.listening_port server in
        let%bind _, ws =
          Cohttp_async_websocket.Client.create
            ~opcode:`Text
            (Uri.of_string (sprintf "http://127.0.0.1:%d/ws" port))
          >>| Or_error.ok_exn
        in
        let reader, writer = Websocket.pipes ws in
        let send_client (msg : Protocol.Client_msg.t) =
          Pipe.write_without_pushback writer (Protocol.encode_client_msg msg)
        in
        let latest_view, latest_log, latest_bots, _all_events, on_msg = make_ws_tracker () in
        let wait_until ~pred =
          let rec loop () =
            if pred ()
            then return ()
            else (
              match%bind Clock_ns.with_timeout (Time_ns.Span.of_sec 10.0) (Pipe.read reader) with
              | `Timeout -> failwith "timed out waiting in 6-seat/auto-pass test"
              | `Result `Eof -> failwith "unexpected EOF"
              | `Result (`Ok raw) ->
                let msg = Protocol.decode_server_msg raw |> Or_error.ok_exn in
                on_msg msg;
                loop ())
          in
          loop ()
        in
        let seq = ref 1 in
        let next_seq () =
          let s = !seq in
          incr seq;
          s
        in
        (* 1. Alice creates a 6-seat room and imports a deck with Sol Ring *)
        send_client
          (Protocol.Client_msg.Hello
             { room = "six-pod"
             ; name = "Alice"
             ; token = None
             ; max_seats = Some 6
             ; as_spectator = None
             });
        let%bind () = wait_until ~pred:(fun () -> Option.is_some !latest_view) in
        send_client
          (Protocol.Client_msg.Import_deck
             { seq = next_seq ()
             ; decklist_text = "Commander:\n1 Aesi, Tyrant of Gyre Strait\nDeck:\n10 Sol Ring\n"
             ; shuffle_and_draw_opening = true
             });
        let%bind () =
          wait_until ~pred:(fun () ->
            Option.value_map !latest_view ~default:false ~f:(fun v ->
              (List.nth_exn v.players 0).hand_count = 7))
        in
        (* 2. Seat 5 bots into Seats 1, 2, 3, 4, and 5!
           Seat 1 uses Sparky_llm (unreachable port) to prove zero LLM calls on Alice's turn;
           Seats 2..5 use Heuristic, specifically exercising Bots in Seat 4 and Seat 5. *)
        (* 4. Keep deck compact (12 cards per bot) so 6-player room persistence in test stays fast;
           make Seat 4 & Seat 5 creatures Flying 3/3 Haste so they always have favorable attacks! *)
        let sorcery_deck =
          "Commander:\n1 Aesi, Tyrant of Gyre Strait\nDeck:\n6 Forest\n6 Sky Wolf\n"
        in
        let add_bot ~name ~persona ~engine =
          send_client
            (Protocol.Client_msg.Add_bot
               { seq = next_seq ()
               ; name = Some name
               ; persona
               ; engine
               ; deck = Protocol.Bot_deck_source.Custom_decklist { decklist_text = sorcery_deck }
               ; spark_host = None
               })
        in
        add_bot ~name:"SparkySeat1" ~persona:Protocol.Bot_persona.Control ~engine:Protocol.Bot_engine.Sparky_llm;
        add_bot ~name:"BotSeat2" ~persona:Protocol.Bot_persona.Politician ~engine:Protocol.Bot_engine.Heuristic;
        add_bot ~name:"BotSeat3" ~persona:Protocol.Bot_persona.Archenemy ~engine:Protocol.Bot_engine.Heuristic;
        add_bot ~name:"BotSeat4" ~persona:Protocol.Bot_persona.Timmy ~engine:Protocol.Bot_engine.Heuristic;
        add_bot ~name:"BotSeat5" ~persona:Protocol.Bot_persona.Archenemy ~engine:Protocol.Bot_engine.Heuristic;
        (* Wait until all 6 seats are filled, loaded, and all 5 bots proactively armed Until_my_next_turn! *)
        let%bind () =
          wait_until ~pred:(fun () ->
            List.length !latest_bots = 5
            && Option.value_map !latest_view ~default:false ~f:(fun v ->
              List.length v.players = 6
              && List.for_all (List.tl_exn v.players) ~f:(fun p ->
                p.hand_count = 7
                && Auto_pass.equal p.auto_pass Auto_pass.Until_my_next_turn)))
        in
        printf "all_5_bots_proactively_autopass=true\n";
        (* 3. On Turn 1, Alice casts Sol Ring onto the stack and passes priority.
           All 5 bots wake briefly, see no instant-speed response, and IMMEDIATELY re-arm
           Until_my_next_turn with ZERO LLM calls (SparkySeat1 never enters fallback!). *)
        let sol_id =
          (List.hd_exn (List.nth_exn (Option.value_exn !latest_view).players 0).hand).id
        in
        send_client
          (Protocol.Client_msg.Command
             { seq = next_seq (); command = Quadrille_table.Command.Cast { object_id = sol_id; targets = [] } });
        send_client
          (Protocol.Client_msg.Command
             { seq = next_seq (); command = Quadrille_table.Command.Pass_priority });
        let%bind () =
          wait_until ~pred:(fun () ->
            Option.value_map !latest_view ~default:false ~f:(fun v ->
              v.turn_number = 1
              && List.is_empty v.stack
              && List.length (List.nth_exn v.players 0).battlefield = 1
              && Option.equal Int.equal v.priority (Some 0)))
        in
        let sparky_never_called_on_opp_turn =
          List.exists !latest_bots ~f:(fun b ->
            b.seat = 1 && String.equal b.status "Ready (Sparky)")
        in
        printf
          "alice_spell_resolved_without_llm_latency=%b\n"
          sparky_never_called_on_opp_turn;
        (* 4. Pause SparkySeat1, BotSeat2, BotSeat3? No — let all 5 bots take turns 2..6
           all the way through Seat 4 (Turn 5) and Seat 5 (Turn 6) back to Alice (Turn 7)! *)
        send_client
          (Protocol.Client_msg.Command
             { seq = next_seq (); command = Quadrille_table.Command.End_turn });
        let last_alice_passed_ver = ref (-1) in
        let rec drive_round () =
          match !latest_view with
          | Some v when v.turn_number >= 7 && v.active_player = 0 -> return ()
          | _ ->
            (match%bind Clock_ns.with_timeout (Time_ns.Span.of_sec 10.0) (Pipe.read reader) with
             | `Timeout ->
               let dbg =
                 Option.value_map !latest_view ~default:"none" ~f:(fun v ->
                   sprintf
                     "turn=%d active=%d step=%s prio=%s stack=%d"
                     v.turn_number
                     v.active_player
                     (Step.to_string v.step)
                     (Option.value_map v.priority ~default:"none" ~f:Int.to_string)
                     (List.length v.stack))
               in
               failwithf "timed out driving 6-seat round (%s)" dbg ()
             | `Result `Eof -> failwith "unexpected EOF"
             | `Result (`Ok raw) ->
               let msg = Protocol.decode_server_msg raw |> Or_error.ok_exn in
               on_msg msg;
               (match msg with
                | Protocol.Server_msg.View { version; view; _ } ->
                  if view.turn_number >= 2
                     && view.turn_number <= 6
                     && Option.equal Int.equal view.priority (Some 0)
                     && version > !last_alice_passed_ver
                  then (
                    last_alice_passed_ver := version;
                    send_client
                      (Protocol.Client_msg.Command
                         { seq = next_seq (); command = Quadrille_table.Command.Pass_priority }))
                | _ -> ());
               drive_round ())
        in
        let%bind () = drive_round () in
        let v_t7 = Option.value_exn !latest_view in
        let seat4 = List.nth_exn v_t7.players 4 in
        let seat5 = List.nth_exn v_t7.players 5 in
        let has_land (p : View.Player_view.t) =
          List.exists p.battlefield ~f:(fun o ->
            Option.value_map o.card ~default:false ~f:(fun c -> c.is_land))
        in
        let has_creature (p : View.Player_view.t) =
          List.exists p.battlefield ~f:(fun o ->
            Option.value_map o.card ~default:false ~f:(fun c ->
              String.is_substring (String.lowercase c.type_line) ~substring:"creature"))
        in
        let seat4_attacked =
          List.exists !latest_log ~f:(fun e ->
            Log_kind.equal e.kind Log_kind.Chat
            && Option.equal Int.equal e.actor (Some 4)
            && String.is_substring e.text ~substring:"Attacking ")
        in
        let seat5_attacked =
          List.exists !latest_log ~f:(fun e ->
            Log_kind.equal e.kind Log_kind.Chat
            && Option.equal Int.equal e.actor (Some 5)
            && String.is_substring e.text ~substring:"Attacking ")
        in
        printf
          "six_seat_round_complete: turn=%d active=%d seat4_ok=(%b,%b,%b) seat5_ok=(%b,%b,%b) seat4_ap=%s seat5_ap=%s\n"
          v_t7.turn_number
          v_t7.active_player
          (has_land seat4)
          (has_creature seat4)
          seat4_attacked
          (has_land seat5)
          (has_creature seat5)
          seat5_attacked
          (Auto_pass.to_string seat4.auto_pass)
          (Auto_pass.to_string seat5.auto_pass);
        Pipe.close writer;
        return ()));
  [%expect
    {|
    all_5_bots_proactively_autopass=true
    alice_spell_resolved_without_llm_latency=true
    six_seat_round_complete: turn=7 active=0 seat4_ok=(true,true,true) seat5_ok=(true,true,true) seat4_ap=Until my next turn seat5_ap=Until my next turn
    |}]
;;

let%expect_test "Bot_bridge.Deed_extractor.of_events & Social_ledger truce reconciliation: monotonic deed_seq, no double-count, no false break on Life_changed, exact Stack_countered attribution" =
  let make_player seat bf : View.Player_view.t =
    { seat
    ; name = sprintf "P%d" seat
    ; life = 40
    ; commander_damage = []
    ; counters = Counter_map.empty
    ; commander_casts = []
    ; emblems = []
    ; rules_status = None
    ; auto_pass = Auto_pass.Off
    ; mulligan_count = 0
    ; library_count = 50
    ; hand_count = 7
    ; hand = []
    ; revealed_library_top = None
    ; revealed_hand_cards = []
    ; battlefield = bf
    ; graveyard = []
    ; exile = []
    ; command = []
    }
  in
  let target_creature =
    make_bf_obj ~id:42 ~name:"Grizzly Bears" ~type_line:"Creature — Bear" ()
  in
  let players = [ make_player 0 [ target_creature ]; make_player 1 []; make_player 2 [] ] in
  let mapping = Bot_bridge.Seat_mapping.create ~my_seat:1 ~players () in
  let view : View.t =
    { viewer = Viewer.Seat 1
    ; turn_number = 3
    ; active_player = 2
    ; step = Step.Declare_attackers
    ; priority = Some 1
    ; passed_seats = []
    ; can_reopen_priority = false
    ; players
    ; stack = []
    ; arrows = []
    ; library_view = None
    ; castable_ids = []
    ; alerts = []
    }
  in
  let events : Table_event.t list =
    [ Table_event.Attackers_declared { seat = 2; attacker_ids = [ 10; 11 ]; target_seat = 0 }
    ; Table_event.Spell_cast
        { stack_item_id = 5
        ; object_id = Some 99
        ; seat = 2
        ; label = "Murder"
        ; targets = [ Target.Object 42 ]
        }
    ; (* Arbitrary negative Life_changed (e.g. fetchland / shockland) must NOT emit Combat_damage *)
      Table_event.Life_changed { seat = 0; delta = -4; new_life = 36 }
    ; (* Companion Moved (Stack -> Graveyard owner) provides exact actor & victim for Stack_countered *)
      Table_event.Moved
        { object_id = Some 105
        ; old_object_id = Some 99
        ; from_zone = Zone.Stack
        ; to_zone = Zone.Graveyard 2
        ; seat = 1
        }
    ; Table_event.Stack_countered { stack_item_id = 5; label = "Murder" }
    ]
  in
  let deeds = Bot_bridge.Deed_extractor.of_events ~mapping ~seq:12 ~view events in
  List.iter deeds ~f:(fun d ->
    let actor, victim, desc = Quadrille_protocol.Table_talk.Public_deed.actor_victim_desc d in
    printf "%s -> %s: %s\n"
      (Quadrille_protocol.Seat.to_string actor)
      (Quadrille_protocol.Seat.to_string victim)
      desc);
  (* Stack_countered without companion Moved or with self-counter (seat = owner) emits nothing *)
  let orphan_counter =
    Bot_bridge.Deed_extractor.of_events
      ~mapping
      ~seq:13
      ~view
      [ Table_event.Stack_countered { stack_item_id = 6; label = "Orphan" } ]
  in
  let self_counter =
    Bot_bridge.Deed_extractor.of_events
      ~mapping
      ~seq:14
      ~view
      [ Table_event.Moved
          { object_id = Some 106
          ; old_object_id = Some 100
          ; from_zone = Zone.Stack
          ; to_zone = Zone.Graveyard 2
          ; seat = 2
          }
      ; Table_event.Stack_countered { stack_item_id = 7; label = "SelfSpell" }
      ]
  in
  printf
    "orphan_counter=%d self_counter=%d\n"
    (List.length orphan_counter)
    (List.length self_counter);
  (* Social_ledger truce reconciliation: non-combat Life_changed must NOT break a truce,
     while a later Attackers_declared with monotonic deed_seq > created_seq breaks it once. *)
  let module P_seat = Quadrille_protocol.Seat in
  let module P_talk = Quadrille_protocol.Table_talk in
  let deal : P_talk.Deal_entry.t =
    { proposer = P_seat.Seat_2
    ; counterparty = P_seat.Seat_1
    ; kind = P_talk.Deal_kind.Truce
    ; summary = "Two-turn peace"
    ; turn_made = 3
    ; expires_turn = 5
    ; status = P_talk.Deal_status.Active
    ; created_seq = 5
    }
  in
  let ledger0 =
    P_talk.Social_ledger.empty ~self:P_seat.Seat_1
    |> fun l -> P_talk.Social_ledger.record_deal l deal
  in
  let shockland_deeds =
    Bot_bridge.Deed_extractor.of_events
      ~mapping
      ~seq:6
      ~view
      [ Table_event.Life_changed { seat = 1; delta = -2; new_life = 38 } ]
  in
  let ledger1, verdicts1 =
    P_talk.Social_ledger.reconcile_with_deeds
      ledger0
      ~self:P_seat.Seat_1
      ~current_turn:3
      ~max_seq:6
      ~deeds:shockland_deeds
  in
  let betrayal_deeds =
    Bot_bridge.Deed_extractor.of_events
      ~mapping
      ~seq:7
      ~view
      [ Table_event.Attackers_declared { seat = 2; attacker_ids = [ 10 ]; target_seat = 1 }
      ; Table_event.Life_changed { seat = 1; delta = -3; new_life = 35 }
      ]
  in
  let ledger2, verdicts2 =
    P_talk.Social_ledger.reconcile_with_deeds
      ledger1
      ~self:P_seat.Seat_1
      ~current_turn:3
      ~max_seq:7
      ~deeds:betrayal_deeds
  in
  printf
    "truce_after_life_loss: active=%d verdicts=%d\n"
    (List.length ledger1.active_deals)
    (List.length verdicts1);
  printf
    "truce_after_attack: active=%d verdicts=%d culprit=%s betrayal_deeds=%d\n"
    (List.length ledger2.active_deals)
    (List.length verdicts2)
    (match verdicts2 with
     | (_, Some c, _) :: _ -> P_seat.to_string c
     | _ -> "none")
    (List.length betrayal_deeds);
  [%expect
    {|
    Seat_2 -> Seat_0: Seat_2 dealt 4 combat dmg to Seat_0
    Seat_2 -> Seat_0: Seat_2 destroyed Seat_0's Grizzly Bears (Murder)
    Seat_1 -> Seat_2: Seat_1 countered Seat_2's Murder
    orphan_counter=0 self_counter=0
    truce_after_life_loss: active=1 verdicts=0
    truce_after_attack: active=0 verdicts=1 culprit=Seat_2 betrayal_deeds=1
    |}]
;;

let%expect_test "Bot_macros.solve_mana_payment edge cases (empty vs {0}, X=0 vs X>=1, snow, hybrid, Phyrexian, face-down, MDFC land) & attack_assignments_to_macro validation" =
  let forest = make_bf_obj ~id:1 ~name:"Forest" ~type_line:"Basic Land — Forest" ~is_land:true () in
  let island = make_bf_obj ~id:2 ~name:"Island" ~type_line:"Basic Land — Island" ~is_land:true () in
  let snow_forest =
    make_bf_obj ~id:3 ~name:"Snow-Covered Forest" ~type_line:"Basic Snow Land — Forest" ~is_land:true ()
  in
  let face_down_forest =
    { (make_bf_obj ~id:4 ~name:"Forest" ~type_line:"Basic Land — Forest" ~is_land:true ()) with
      face_down = true
    }
  in
  let mdfc_card : Card_ref.t =
    { name = "Bala Ged Recovery // Bala Ged Sanctuary"
    ; scryfall_id = None
    ; faces =
        [ { name = "Bala Ged Recovery"
          ; image_uri = None
          ; image_uri_small = None
          ; image_uri_large = None
          ; art_crop_uri = None
          ; type_line = "Sorcery"
          ; mana_cost = "{2}{G}"
          ; oracle_text = "Return target card from your graveyard to your hand."
          ; power = None
          ; toughness = None
          ; loyalty = None
          }
        ; { name = "Bala Ged Sanctuary"
          ; image_uri = None
          ; image_uri_small = None
          ; image_uri_large = None
          ; art_crop_uri = None
          ; type_line = "Land"
          ; mana_cost = ""
          ; oracle_text = "{T}: Add {G}."
          ; power = None
          ; toughness = None
          ; loyalty = None
          }
        ]
    ; type_line = "Sorcery // Land"
    ; mana_cost = "{2}{G}"
    ; oracle_text = ""
    ; power = None
    ; toughness = None
    ; loyalty = None
    ; cmc = 3
    ; is_land = false
    ; is_permanent = false
    ; is_token = false
    ; layout = "modal_dfc"
    }
  in
  let mdfc_back_land : View.Visible_object.t =
    { (make_bf_obj ~id:5 ~name:"Bala Ged Sanctuary" ~type_line:"Land" ()) with
      card = Some mdfc_card
    ; active_face = 1
    }
  in
  let solve bf cost extra =
    Bot_macros.solve_mana_payment
      ~battlefield:bf
      ~summoning_sick_ids:Int.Set.empty
      ~mana_cost:cost
      ~extra_generic:extra
    |> [%sexp_of: int list option]
    |> Sexp.to_string
  in
  printf "empty_cost=%s\n" (solve [ forest ] "" 0);
  printf "zero_cost=%s\n" (solve [ forest ] "{0}" 0);
  printf "zero_cost_tax2=%s\n" (solve [ forest; island ] "{0}" 2);
  printf "x_spell_mx0=%s\n" (solve [ forest ] "{X}{G}" 0);
  printf "x_spell_mx1=%s\n" (solve [ forest; island ] "{X}{G}" 0);
  printf "snow_without_snow=%s\n" (solve [ forest ] "{S}" 0);
  printf "snow_with_snow=%s\n" (solve [ forest; snow_forest ] "{S}" 0);
  printf "hybrid_wu_with_island=%s\n" (solve [ island ] "{W/U}" 0);
  printf "phyrexian_gp_with_forest=%s\n" (solve [ forest ] "{G/P}" 0);
  printf "phyrexian_gp_with_island=%s\n" (solve [ island ] "{G/P}" 0);
  printf "face_down_ignored=%s\n" (solve [ face_down_forest ] "{G}" 0);
  printf "mdfc_back_land=%s\n" (solve [ mdfc_back_land ] "{G}" 0);
  (* Verify attack_assignments_to_macro rejects ineligible, duplicate, self, and dead defenders *)
  let eligible_beast =
    make_bf_obj ~id:10 ~name:"Beast" ~type_line:"Creature — Beast" ~power:(Some "3") ~toughness:(Some "3") ()
  in
  let wall =
    make_bf_obj ~id:11 ~name:"Wall of Omens" ~type_line:"Creature — Wall" ~oracle_text:"Defender" ~power:(Some "0") ~toughness:(Some "4") ()
  in
  let sick_bear =
    make_bf_obj ~id:12 ~name:"Sick Bear" ~type_line:"Creature — Bear" ~power:(Some "2") ~toughness:(Some "2") ()
  in
  let tapped_angel =
    make_bf_obj ~id:13 ~name:"Tapped Angel" ~type_line:"Creature — Angel" ~power:(Some "4") ~toughness:(Some "4") ~tapped:true ()
  in
  let zero_power =
    make_bf_obj ~id:14 ~name:"Zero Power" ~type_line:"Creature — Plant" ~power:(Some "0") ~toughness:(Some "3") ()
  in
  let make_player seat life bf : View.Player_view.t =
    { seat
    ; name = sprintf "P%d" seat
    ; life
    ; commander_damage = []
    ; counters = Counter_map.empty
    ; commander_casts = []
    ; emblems = []
    ; rules_status = None
    ; auto_pass = Auto_pass.Off
    ; mulligan_count = 0
    ; library_count = 50
    ; hand_count = 0
    ; hand = []
    ; revealed_library_top = None
    ; revealed_hand_cards = []
    ; battlefield = bf
    ; graveyard = []
    ; exile = []
    ; command = []
    }
  in
  let players =
    [ make_player 0 40 [ eligible_beast; forest; wall; sick_bear; tapped_angel; face_down_forest; zero_power ]
    ; make_player 1 40 []
    ; make_player 2 0 []
    ]
  in
  let view : View.t =
    { viewer = Viewer.Seat 0
    ; turn_number = 4
    ; active_player = 0
    ; step = Step.Declare_attackers
    ; priority = Some 0
    ; passed_seats = []
    ; can_reopen_priority = false
    ; players
    ; stack = []
    ; arrows = []
    ; library_view = None
    ; castable_ids = []
    ; alerts = []
    }
  in
  let mapping = Bot_bridge.Seat_mapping.create ~my_seat:0 ~players () in
  let module P_action = Quadrille_protocol.Action in
  let module P_ids = Quadrille_protocol.Ids in
  let module P_seat = Quadrille_protocol.Seat in
  let mk_atk id def : P_action.Attack_assignment.t =
    { attacker = P_ids.Card_instance_id.of_int id; defender = def }
  in
  let raw_assignments =
    [ mk_atk 10 P_seat.Seat_1 (* valid *)
    ; mk_atk 10 P_seat.Seat_1 (* duplicate attacker ID *)
    ; mk_atk 1 P_seat.Seat_1  (* land, non-creature *)
    ; mk_atk 11 P_seat.Seat_1 (* defender *)
    ; mk_atk 12 P_seat.Seat_1 (* summoning sick *)
    ; mk_atk 13 P_seat.Seat_1 (* tapped *)
    ; mk_atk 4 P_seat.Seat_1  (* face-down *)
    ; mk_atk 14 P_seat.Seat_1 (* 0 power *)
    ; mk_atk 999 P_seat.Seat_1 (* nonexistent *)
    ; mk_atk 10 P_seat.Seat_0 (* attacking self *)
    ; mk_atk 10 P_seat.Seat_2 (* dead defender *)
    ]
  in
  let atk_macro =
    Bot_bridge.attack_assignments_to_macro
      ~mapping
      ~my_seat:0
      ~summoning_sick_ids:(Int.Set.singleton 12)
      view
      raw_assignments
  in
  let accepted_ids =
    match atk_macro with
    | Some (Bot_macros.Macro.Declare_attack { assignments; _ }) ->
      List.map assignments ~f:(fun a -> a.object_id, a.defender_seat)
    | _ -> []
  in
  printf "accepted_attackers=%s\n"
    (Sexp.to_string ([%sexp_of: (int * int) list] accepted_ids));
  [%expect
    {|
    empty_cost=()
    zero_cost=(())
    zero_cost_tax2=((1 2))
    x_spell_mx0=()
    x_spell_mx1=((1 2))
    snow_without_snow=()
    snow_with_snow=((3))
    hybrid_wu_with_island=((2))
    phyrexian_gp_with_forest=((1))
    phyrexian_gp_with_island=()
    face_down_ignored=()
    mdfc_back_land=((5))
    accepted_attackers=((10 1))
    |}]
;;

let%expect_test "security: spark_host validation & override gating, spectator Add_bot/Control_bot auth, and oversized Custom_decklist rejection" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    (* 1. Direct spark_host validator checks *)
    let valid_hosts = [ "192.0.2.1"; "127.0.0.1"; "::1"; "sparky.local"; "my-spark-1.lan" ] in
    let invalid_hosts =
      [ ""
      ; "127.0.0.1\r\nX-Injected: 1"
      ; "127.0.0.1\nEvil"
      ; "127.0.0.1:8000"
      ; "http://127.0.0.1"
      ; "user@127.0.0.1"
      ; "bad host"
      ; "-bad.com"
      ; "bad..com"
      ; String.make 254 'a'
      ]
    in
    printf
      "validate_host: all_valid_ok=%b all_invalid_err=%b\n"
      (List.for_all valid_hosts ~f:(fun h -> Result.is_ok (Bot_seat.Sparky_config.validate_host h)))
      (List.for_all invalid_hosts ~f:(fun h -> Result.is_error (Bot_seat.Sparky_config.validate_host h)));
    let data_dir = Filename_unix.temp_dir "quadrille_bot_sec_" "" in
    let resolver_calls = ref 0 in
    let fixture_resolver names =
      incr resolver_calls;
      let resolved =
        List.fold names ~init:String.Map.empty ~f:(fun m name ->
          let lower = String.lowercase (String.strip name) in
          let card =
            Card_ref.simple
              ~type_line:"Basic Land — Forest"
              ~oracle_text:"({T}: Add {G}.)"
              ~is_land:true
              ~is_permanent:true
              name
          in
          Map.set m ~key:lower ~data:card)
      in
      return (resolved, [])
    in
    let%bind server =
      Quadrille_table_server.start
        ~port:0
        ~static_dir:"/nonexistent_static"
        ~data_dir
        ~scryfall_resolver:fixture_resolver
        ~sparky_config:(Bot_seat.Sparky_config.default ~host:"10.20.30.40" ~port:1 ())
        ~bot_think_delay:Time_ns.Span.zero
        ()
    in
    Monitor.protect
      ~finally:(fun () -> Quadrille_table_server.close server)
      (fun () ->
        let port = Quadrille_table_server.listening_port server in
        (* Default server hides internal LAN IP from /api/bot-presets *)
        let%bind _resp, body =
          Cohttp_async.Client.get
            (Uri.of_string (sprintf "http://127.0.0.1:%d/api/bot-presets" port))
        in
        let%bind body_str = Cohttp_async.Body.to_string body in
        let presets_json = Yojson.Safe.from_string body_str in
        let exposed_host =
          Yojson.Safe.Util.(presets_json |> member "sparky_default_host" |> to_string)
        in
        printf "default_api_exposed_host=%S\n" exposed_host;
        let connect () =
          let%map _, ws =
            Cohttp_async_websocket.Client.create
              ~opcode:`Text
              (Uri.of_string (sprintf "http://127.0.0.1:%d/ws" port))
            >>| Or_error.ok_exn
          in
          Websocket.pipes ws
        in
        let send_client w (msg : Protocol.Client_msg.t) =
          Pipe.write_without_pushback w (Protocol.encode_client_msg msg)
        in
        let rec wait_for r ~f =
          match%bind Clock_ns.with_timeout (Time_ns.Span.of_sec 5.0) (Pipe.read r) with
          | `Timeout -> failwith "timed out waiting for message in security test"
          | `Result `Eof -> failwith "unexpected EOF in security test"
          | `Result (`Ok raw) ->
            let msg = Protocol.decode_server_msg raw |> Or_error.ok_exn in
            (match f msg with
             | Some x -> return x
             | None -> wait_for r ~f)
        in
        let%bind r_alice, w_alice = connect () in
        send_client
          w_alice
          (Protocol.Client_msg.Hello
             { room = "sec-room"
             ; name = "Alice"
             ; token = None
             ; max_seats = Some 4
             ; as_spectator = None
             });
        let%bind bots_host_ws =
          wait_for r_alice ~f:(function
            | Protocol.Server_msg.Bots { sparky_default_host; _ } -> Some sparky_default_host
            | _ -> None)
        in
        printf "default_ws_exposed_host=%S\n" bots_host_ws;
        let small_deck = "Commander:\n1 Aesi\nDeck:\n10 Forest\n" in
        (* 2. Client-supplied spark_host override & CRLF injection rejected *)
        send_client
          w_alice
          (Protocol.Client_msg.Add_bot
             { seq = 10
             ; name = Some "BadOverride"
             ; persona = Protocol.Bot_persona.Timmy
             ; engine = Protocol.Bot_engine.Sparky_llm
             ; deck = Protocol.Bot_deck_source.Custom_decklist { decklist_text = small_deck }
             ; spark_host = Some "127.0.0.1"
             });
        let%bind err_override =
          wait_for r_alice ~f:(function
            | Protocol.Server_msg.Error { seq = Some 10; message } -> Some message
            | _ -> None)
        in
        send_client
          w_alice
          (Protocol.Client_msg.Add_bot
             { seq = 11
             ; name = Some "BadCrlf"
             ; persona = Protocol.Bot_persona.Timmy
             ; engine = Protocol.Bot_engine.Sparky_llm
             ; deck = Protocol.Bot_deck_source.Custom_decklist { decklist_text = small_deck }
             ; spark_host = Some "127.0.0.1\r\nX-Evil: 1"
             });
        let%bind err_crlf =
          wait_for r_alice ~f:(function
            | Protocol.Server_msg.Error { seq = Some 11; message } -> Some message
            | _ -> None)
        in
        (* 3. Oversized Custom_decklist (99999999 Forest) rejected BEFORE Scryfall call *)
        let calls_before = !resolver_calls in
        send_client
          w_alice
          (Protocol.Client_msg.Add_bot
             { seq = 12
             ; name = Some "HugeBot"
             ; persona = Protocol.Bot_persona.Timmy
             ; engine = Protocol.Bot_engine.Heuristic
             ; deck =
                 Protocol.Bot_deck_source.Custom_decklist
                   { decklist_text = "Commander:\n1 Aesi\nDeck:\n99999999 Forest\n" }
             ; spark_host = None
             });
        let%bind err_huge =
          wait_for r_alice ~f:(function
            | Protocol.Server_msg.Error { seq = Some 12; message } -> Some message
            | _ -> None)
        in
        let calls_after_huge = !resolver_calls in
        printf
          "spark_override_rejected=%b crlf_rejected=%b huge_deck_rejected=%b scryfall_skipped=%b\n"
          (String.is_substring err_override ~substring:"disabled")
          (String.is_substring err_crlf ~substring:"Invalid spark_host")
          (String.is_substring err_huge ~substring:"exceeds maximum")
          (calls_before = calls_after_huge);
        (* Alice adds a legitimate bot at Seat 1 *)
        send_client
          w_alice
          (Protocol.Client_msg.Add_bot
             { seq = 13
             ; name = Some "GoodBot"
             ; persona = Protocol.Bot_persona.Timmy
             ; engine = Protocol.Bot_engine.Heuristic
             ; deck = Protocol.Bot_deck_source.Custom_decklist { decklist_text = small_deck }
             ; spark_host = None
             });
        let%bind () =
          wait_for r_alice ~f:(function
            | Protocol.Server_msg.Bots { bots; _ } when List.length bots = 1 -> Some ()
            | _ -> None)
        in
        (* 4. Spectator joins sec-room (human Alice is seated) -> Add_bot & Control_bot REJECTED *)
        let%bind r_spec, w_spec = connect () in
        send_client
          w_spec
          (Protocol.Client_msg.Hello
             { room = "sec-room"
             ; name = "Watcher"
             ; token = None
             ; max_seats = None
             ; as_spectator = Some true
             });
        let%bind () =
          wait_for r_spec ~f:(function
            | Protocol.Server_msg.Bots _ -> Some ()
            | _ -> None)
        in
        send_client
          w_spec
          (Protocol.Client_msg.Add_bot
             { seq = 20
             ; name = Some "SpecBot"
             ; persona = Protocol.Bot_persona.Control
             ; engine = Protocol.Bot_engine.Heuristic
             ; deck = Protocol.Bot_deck_source.Custom_decklist { decklist_text = small_deck }
             ; spark_host = None
             });
        let%bind err_spec_add =
          wait_for r_spec ~f:(function
            | Protocol.Server_msg.Error { seq = Some 20; message } -> Some message
            | _ -> None)
        in
        send_client
          w_spec
          (Protocol.Client_msg.Control_bot
             { seq = 21; seat = 1; action = Protocol.Bot_control_action.Pause });
        let%bind err_spec_ctrl =
          wait_for r_spec ~f:(function
            | Protocol.Server_msg.Error { seq = Some 21; message } -> Some message
            | _ -> None)
        in
        printf
          "spectator_blocked_when_human_seated: add=%b ctrl=%b\n"
          (String.is_substring err_spec_add ~substring:"Spectators cannot add bots")
          (String.is_substring err_spec_ctrl ~substring:"Spectators cannot control bots");
        (* 5. Spectator-hosted all-bot room (0 humans) allows Add_bot & Control_bot until a human joins *)
        let%bind r_host, w_host = connect () in
        send_client
          w_host
          (Protocol.Client_msg.Hello
             { room = "all-bot-room"
             ; name = "HostSpec"
             ; token = None
             ; max_seats = Some 4
             ; as_spectator = Some true
             });
        let%bind () =
          wait_for r_host ~f:(function
            | Protocol.Server_msg.Bots _ -> Some ()
            | _ -> None)
        in
        send_client
          w_host
          (Protocol.Client_msg.Add_bot
             { seq = 30
             ; name = Some "SoloBot"
             ; persona = Protocol.Bot_persona.Timmy
             ; engine = Protocol.Bot_engine.Heuristic
             ; deck = Protocol.Bot_deck_source.Custom_decklist { decklist_text = small_deck }
             ; spark_host = None
             });
        let%bind () =
          wait_for r_host ~f:(function
            | Protocol.Server_msg.Bots { bots; _ } when List.length bots = 1 -> Some ()
            | _ -> None)
        in
        send_client
          w_host
          (Protocol.Client_msg.Control_bot
             { seq = 31; seat = 0; action = Protocol.Bot_control_action.Pause });
        let%bind () =
          wait_for r_host ~f:(function
            | Protocol.Server_msg.Bots { bots; _ }
              when List.exists bots ~f:(fun b -> b.seat = 0 && b.paused) -> Some ()
            | _ -> None)
        in
        (* Now human Bob sits in all-bot-room -> spectator can no longer control bots *)
        let%bind r_bob, w_bob = connect () in
        send_client
          w_bob
          (Protocol.Client_msg.Hello
             { room = "all-bot-room"
             ; name = "Bob"
             ; token = None
             ; max_seats = None
             ; as_spectator = None
             });
        let%bind () =
          wait_for r_bob ~f:(function
            | Protocol.Server_msg.Bots _ -> Some ()
            | _ -> None)
        in
        send_client
          w_host
          (Protocol.Client_msg.Control_bot
             { seq = 32; seat = 0; action = Protocol.Bot_control_action.Resume });
        let%bind err_after_human =
          wait_for r_host ~f:(function
            | Protocol.Server_msg.Error { seq = Some 32; message } -> Some message
            | _ -> None)
        in
        printf
          "spectator_all_bot_allowed_then_locked_on_human=%b\n"
          (String.is_substring err_after_human ~substring:"Spectators cannot control bots");
        Pipe.close w_alice;
        Pipe.close w_spec;
        Pipe.close w_host;
        Pipe.close w_bob;
        return ()));
  [%expect
    {|
    validate_host: all_valid_ok=true all_invalid_err=true
    default_api_exposed_host=""
    default_ws_exposed_host=""
    spark_override_rejected=true crlf_rejected=true huge_deck_rejected=true scryfall_skipped=true
    spectator_blocked_when_human_seated: add=true ctrl=true
    spectator_all_bot_allowed_then_locked_on_human=true
    |}]
;;

let%expect_test "bot lifecycle cleanup: auto-pause on last WS disconnect, idle room eviction stops bots, and on_stop fires on pipe EOF" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_bot_life_" "" in
    let fixture_resolver names =
      let resolved =
        List.fold names ~init:String.Map.empty ~f:(fun m name ->
          let lower = String.lowercase (String.strip name) in
          let card =
            Card_ref.simple
              ~type_line:"Basic Land — Forest"
              ~oracle_text:"({T}: Add {G}.)"
              ~is_land:true
              ~is_permanent:true
              name
          in
          Map.set m ~key:lower ~data:card)
      in
      return (resolved, [])
    in
    let%bind server =
      Quadrille_table_server.start
        ~port:0
        ~static_dir:"/nonexistent_static"
        ~data_dir
        ~max_rooms:1
        ~scryfall_resolver:fixture_resolver
        ~bot_think_delay:Time_ns.Span.zero
        ()
    in
    Monitor.protect
      ~finally:(fun () -> Quadrille_table_server.close server)
      (fun () ->
        let port = Quadrille_table_server.listening_port server in
        let connect () =
          let%map _, ws =
            Cohttp_async_websocket.Client.create
              ~opcode:`Text
              (Uri.of_string (sprintf "http://127.0.0.1:%d/ws" port))
            >>| Or_error.ok_exn
          in
          Websocket.pipes ws
        in
        let send_client w (msg : Protocol.Client_msg.t) =
          Pipe.write_without_pushback w (Protocol.encode_client_msg msg)
        in
        let rec wait_for r ~f =
          match%bind Clock_ns.with_timeout (Time_ns.Span.of_sec 5.0) (Pipe.read r) with
          | `Timeout -> failwith "timed out in lifecycle test"
          | `Result `Eof -> failwith "unexpected EOF in lifecycle test"
          | `Result (`Ok raw) ->
            let msg = Protocol.decode_server_msg raw |> Or_error.ok_exn in
            (match f msg with
             | Some x -> return x
             | None -> wait_for r ~f)
        in
        (* 1. Alice joins room-a and seats a bot *)
        let%bind r1, w1 = connect () in
        send_client
          w1
          (Protocol.Client_msg.Hello
             { room = "room-a"
             ; name = "Alice"
             ; token = None
             ; max_seats = Some 4
             ; as_spectator = None
             });
        let%bind alice_token =
          wait_for r1 ~f:(function
            | Protocol.Server_msg.Welcome { token; _ } -> Some token
            | _ -> None)
        in
        send_client
          w1
          (Protocol.Client_msg.Add_bot
             { seq = 1
             ; name = Some "IdleBot"
             ; persona = Protocol.Bot_persona.Timmy
             ; engine = Protocol.Bot_engine.Heuristic
             ; deck =
                 Protocol.Bot_deck_source.Custom_decklist
                   { decklist_text = "Commander:\n1 Aesi\nDeck:\n10 Forest\n" }
             ; spark_host = None
             });
        let%bind () =
          wait_for r1 ~f:(function
            | Protocol.Server_msg.Bots { bots; _ }
              when List.exists bots ~f:(fun b -> b.seat = 1 && not b.paused) -> Some ()
            | _ -> None)
        in
        (* 2. Last WS client (Alice) disconnects -> bot auto-pauses *)
        Pipe.close w1;
        Pipe.close_read r1;
        let%bind () = Clock_ns.after (Time_ns.Span.of_ms 50.0) in
        let%bind r2, w2 = connect () in
        send_client
          w2
          (Protocol.Client_msg.Hello
             { room = "room-a"
             ; name = "Alice"
             ; token = alice_token
             ; max_seats = None
             ; as_spectator = None
             });
        let%bind paused_after_abandon =
          wait_for r2 ~f:(function
            | Protocol.Server_msg.Bots { bots; _ } ->
              Some (List.exists bots ~f:(fun b -> b.seat = 1 && b.paused))
            | _ -> None)
        in
        printf "auto_paused_on_last_disconnect=%b\n" paused_after_abandon;
        (* 3. Disconnect again; room-a (only bot local_seat left) is idle & evictable when max_rooms=1 *)
        Pipe.close w2;
        Pipe.close_read r2;
        let%bind () = Clock_ns.after (Time_ns.Span.of_ms 50.0) in
        let%bind r_bob, w_bob = connect () in
        send_client
          w_bob
          (Protocol.Client_msg.Hello
             { room = "room-b"
             ; name = "Bob"
             ; token = None
             ; max_seats = Some 2
             ; as_spectator = None
             });
        let%bind evicted_and_joined_room_b =
          wait_for r_bob ~f:(function
            | Protocol.Server_msg.Welcome { room; _ } -> Some (String.equal room "room-b")
            | Protocol.Server_msg.Error _ -> Some false
            | _ -> None)
        in
        printf "bot_only_room_evictable=%b\n" evicted_and_joined_room_b;
        Pipe.close w_bob;
        Pipe.close_read r_bob;
        (* 4. Direct Transport EOF invokes on_stop cleanly *)
        let incoming_r, incoming_w = Pipe.create () in
        let stop_called = Ivar.create () in
        let transport : Bot_seat.Transport.t =
          { seat = 1
          ; send_batch = (fun ~batch_id:_ _ -> ())
          ; incoming = incoming_r
          ; close = (fun () -> Pipe.close_read incoming_r)
          }
        in
        let%bind eof_bot =
          Bot_seat.spawn_with_transport
            ~room_code:"eof-room"
            ~name:"EofBot"
            ~persona:Protocol.Bot_persona.Timmy
            ~engine:Protocol.Bot_engine.Heuristic
            ~deck_name:"Test"
            ~deck_primer:""
            ~commanders:[]
            ~mainboard:[]
            ~sparky_config:(Bot_seat.Sparky_config.default ())
            ~think_delay:Time_ns.Span.zero
            ~transport
            ~on_status_change:(fun ~seat:_ ~status:_ ~paused:_ -> ())
            ~on_stop:(fun ~seat -> Ivar.fill_if_empty stop_called seat)
            ()
        in
        Pipe.close incoming_w;
        let%bind stopped_seat =
          match%map Clock_ns.with_timeout (Time_ns.Span.of_sec 2.0) (Ivar.read stop_called) with
          | `Result s -> s
          | `Timeout -> failwith "on_stop was not called on pipe EOF"
        in
        printf "on_stop_on_eof: seat=%d is_stopped=%b\n" stopped_seat (Bot_seat.is_stopped eof_bot);
        return ()));
  [%expect
    {|
    auto_paused_on_last_disconnect=true
    bot_only_room_evictable=true
    on_stop_on_eof: seat=1 is_stopped=true
    |}]
;;

let%expect_test "Bot_seat Pause/Stop during in-flight LLM decision does not clobber status or send stale commands, and failed batch falls back to Pass_priority once" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let forest_card =
      Card_ref.simple
        ~type_line:"Basic Land — Forest"
        ~oracle_text:"({T}: Add {G}.)"
        ~is_land:true
        ~is_permanent:true
        "Forest"
    in
    let bolt_card =
      Card_ref.simple
        ~type_line:"Creature — Bear"
        ~mana_cost:"{G}"
        ~oracle_text:"Haste"
        ~power:"2"
        ~toughness:"2"
        ~cmc:1
        ~is_land:false
        ~is_permanent:true
        "Bear"
    in
    let make_hand_obj id card : View.Visible_object.t =
      { id
      ; card_id = None
      ; card = Some card
      ; owner = 1
      ; controller = 1
      ; zone = Zone.Hand 1
      ; tapped = false
      ; prepared_spell = None
      ; rules_status = None
      ; does_not_untap = false
      ; face_down = false
      ; active_face = 0
      ; flipped = false
      ; counters = Counter_map.empty
      ; attached_to = None
      ; note = ""
      ; position = Position.origin
      ; z_index = 0
      ; hand_index = Some 0
      ; stack_count = 1
      ; is_commander = false
      ; revealed_to_all = false
      ; revealed_to_seats = []
      }
    in
    let make_view ~hand ~bf : View.t =
      let p0 : View.Player_view.t =
        { seat = 0
        ; name = "Alice"
        ; life = 40
        ; commander_damage = []
        ; counters = Counter_map.empty
        ; commander_casts = []
        ; emblems = []
        ; rules_status = None
        ; auto_pass = Auto_pass.Off
        ; mulligan_count = 0
        ; library_count = 40
        ; hand_count = 7
        ; hand = []
        ; revealed_library_top = None
        ; revealed_hand_cards = []
        ; battlefield = []
        ; graveyard = []
        ; exile = []
        ; command = []
        }
      in
      let p1 : View.Player_view.t =
        { seat = 1
        ; name = "TestBot"
        ; life = 40
        ; commander_damage = []
        ; counters = Counter_map.empty
        ; commander_casts = []
        ; emblems = []
        ; rules_status = None
        ; auto_pass = Auto_pass.Off
        ; mulligan_count = 0
        ; library_count = 40
        ; hand_count = List.length hand
        ; hand
        ; revealed_library_top = None
        ; revealed_hand_cards = []
        ; battlefield = bf
        ; graveyard = []
        ; exile = []
        ; command = []
        }
      in
      { viewer = Viewer.Seat 1
      ; turn_number = 2
      ; active_player = 1
      ; step = Step.First_main
      ; priority = Some 1
      ; passed_seats = []
      ; can_reopen_priority = false
      ; players = [ p0; p1 ]
      ; stack = []
      ; arrows = []
      ; library_view = None
      ; castable_ids = []
      ; alerts = []
      }
    in
    (* Part 1: Hold an LLM HTTP connection open so we deterministically pause mid-run_decide *)
    let req_started = Ivar.create () in
    let release_http = Ivar.create () in
    let%bind stub_server =
      Tcp.Server.create
        ~on_handler_error:`Ignore
        Tcp.Where_to_listen.of_port_chosen_by_os
        (fun _addr _reader writer ->
          Ivar.fill_if_empty req_started ();
          let%bind () = Ivar.read release_http in
          Writer.close writer)
    in
    let%bind () =
      Monitor.protect
        ~finally:(fun () -> Tcp.Server.close stub_server)
        (fun () ->
          let stub_port = Tcp.Server.listening_on stub_server in
          let incoming_r, incoming_w = Pipe.create () in
          let sent_batches = ref [] in
          let transport : Bot_seat.Transport.t =
            { seat = 1
            ; send_batch =
                (fun ~batch_id cmds ->
                  sent_batches := !sent_batches @ [ cmds ];
                  Pipe.write_without_pushback
                    incoming_w
                    (Bot_seat.Transport.Batch_acked { batch_id; any_failed = false }))
            ; incoming = incoming_r
            ; close = (fun () -> Pipe.close_read incoming_r)
            }
          in
          let%bind bot =
            Bot_seat.spawn_with_transport
              ~room_code:"inflight-test"
              ~name:"SparkyTest"
              ~persona:Protocol.Bot_persona.Timmy
              ~engine:Protocol.Bot_engine.Sparky_llm
              ~deck_name:"Test"
              ~deck_primer:""
              ~commanders:[]
              ~mainboard:[ forest_card ]
              ~sparky_config:
                (Bot_seat.Sparky_config.default
                   ~host:"127.0.0.1"
                   ~port:stub_port
                   ~http_timeout:(Time_ns.Span.of_sec 5.0)
                   ())
              ~think_delay:Time_ns.Span.zero
              ~transport
              ~on_status_change:(fun ~seat:_ ~status:_ ~paused:_ -> ())
              ()
          in
          let bf_forest =
            { (make_bf_obj ~id:1 ~name:"Forest" ~type_line:"Basic Land — Forest" ~is_land:true ()) with
              owner = 1
            ; controller = 1
            ; zone = Zone.Battlefield 1
            }
          in
          (* Hand has both Forest and castable Bear so choices.length > 2 -> invokes run_decide (Sparky) *)
          let view =
            make_view
              ~hand:[ make_hand_obj 2 forest_card; make_hand_obj 3 bolt_card ]
              ~bf:[ bf_forest ]
          in
          Pipe.write_without_pushback
            incoming_w
            (Bot_seat.Transport.View_update
               { version = 10; view; log = []; log_reset = true; events = [] });
          let%bind () =
            match%map Clock_ns.with_timeout (Time_ns.Span.of_sec 3.0) (Ivar.read req_started) with
            | `Result () -> ()
            | `Timeout -> failwith "bot did not start in-flight Sparky decision"
          in
          let batches_before_pause = List.length !sent_batches in
          Bot_seat.pause bot;
          Ivar.fill_if_empty release_http ();
          let%bind () = Clock_ns.after (Time_ns.Span.of_ms 80.0) in
          let info_after = Bot_seat.info bot in
          let batches_after_pause = List.length !sent_batches in
          printf
            "inflight_pause: paused=%b status=%S no_stale_cmds=%b\n"
            info_after.paused
            info_after.status
            (batches_before_pause = batches_after_pause);
          Bot_seat.stop bot;
          Pipe.close incoming_w;
          return ())
    in
    (* Part 1b: Stop during an in-flight LLM decision does not clobber status or send stale commands *)
    let req_started_stop = Ivar.create () in
    let release_http_stop = Ivar.create () in
    let%bind stub_server_stop =
      Tcp.Server.create
        ~on_handler_error:`Ignore
        Tcp.Where_to_listen.of_port_chosen_by_os
        (fun _addr _reader writer ->
          Ivar.fill_if_empty req_started_stop ();
          let%bind () = Ivar.read release_http_stop in
          Writer.close writer)
    in
    let%bind () =
      Monitor.protect
        ~finally:(fun () -> Tcp.Server.close stub_server_stop)
        (fun () ->
          let stub_port = Tcp.Server.listening_on stub_server_stop in
          let incoming_r, incoming_w = Pipe.create () in
          let sent_batches = ref [] in
          let on_stop_count = ref 0 in
          let transport : Bot_seat.Transport.t =
            { seat = 1
            ; send_batch =
                (fun ~batch_id cmds ->
                  sent_batches := !sent_batches @ [ cmds ];
                  Pipe.write_without_pushback
                    incoming_w
                    (Bot_seat.Transport.Batch_acked { batch_id; any_failed = false }))
            ; incoming = incoming_r
            ; close = (fun () -> Pipe.close_read incoming_r)
            }
          in
          let%bind bot =
            Bot_seat.spawn_with_transport
              ~room_code:"inflight-stop-test"
              ~name:"SparkyStop"
              ~persona:Protocol.Bot_persona.Timmy
              ~engine:Protocol.Bot_engine.Sparky_llm
              ~deck_name:"Test"
              ~deck_primer:""
              ~commanders:[]
              ~mainboard:[ forest_card ]
              ~sparky_config:
                (Bot_seat.Sparky_config.default
                   ~host:"127.0.0.1"
                   ~port:stub_port
                   ~http_timeout:(Time_ns.Span.of_sec 5.0)
                   ())
              ~think_delay:Time_ns.Span.zero
              ~transport
              ~on_status_change:(fun ~seat:_ ~status:_ ~paused:_ -> ())
              ~on_stop:(fun ~seat:_ -> incr on_stop_count)
              ()
          in
          let bf_forest =
            { (make_bf_obj ~id:1 ~name:"Forest" ~type_line:"Basic Land — Forest" ~is_land:true ()) with
              owner = 1
            ; controller = 1
            ; zone = Zone.Battlefield 1
            }
          in
          let view =
            make_view
              ~hand:[ make_hand_obj 2 forest_card; make_hand_obj 3 bolt_card ]
              ~bf:[ bf_forest ]
          in
          Pipe.write_without_pushback
            incoming_w
            (Bot_seat.Transport.View_update
               { version = 10; view; log = []; log_reset = true; events = [] });
          let%bind () =
            match%map
              Clock_ns.with_timeout (Time_ns.Span.of_sec 3.0) (Ivar.read req_started_stop)
            with
            | `Result () -> ()
            | `Timeout -> failwith "bot did not start in-flight Sparky decision for stop test"
          in
          let batches_before_stop = List.length !sent_batches in
          Bot_seat.stop bot;
          Ivar.fill_if_empty release_http_stop ();
          let%bind () = Clock_ns.after (Time_ns.Span.of_ms 80.0) in
          let info_after = Bot_seat.info bot in
          printf
            "inflight_stop: stopped=%b status=%S on_stop_count=%d no_stale_cmds=%b\n"
            (Bot_seat.is_stopped bot)
            info_after.status
            !on_stop_count
            (batches_before_stop = List.length !sent_batches);
          Pipe.close incoming_w;
          return ())
    in
    (* Part 2: Command batch fails while bot still holds priority at same version -> falls back
       to Pass_priority exactly ONCE instead of deadlocking or spinning. *)
    let incoming_r2, incoming_w2 = Pipe.create () in
    let recorded_cmds = ref [] in
    let got_fallback_pass = Ivar.create () in
    let transport2 : Bot_seat.Transport.t =
      { seat = 1
      ; send_batch =
          (fun ~batch_id cmds ->
            recorded_cmds := !recorded_cmds @ cmds;
            let is_load =
              List.exists cmds ~f:(function
                | Quadrille_table.Command.Load_deck _ -> true
                | _ -> false)
            in
            let is_pass =
              List.exists cmds ~f:(function
                | Quadrille_table.Command.Pass_priority -> true
                | _ -> false)
            in
            if is_pass then Ivar.fill_if_empty got_fallback_pass ();
            (* Fail all non-Load_deck commands without advancing version *)
            Pipe.write_without_pushback
              incoming_w2
              (Bot_seat.Transport.Batch_acked { batch_id; any_failed = not is_load }))
      ; incoming = incoming_r2
      ; close = (fun () -> Pipe.close_read incoming_r2)
      }
    in
    let%bind bot2 =
      Bot_seat.spawn_with_transport
        ~room_code:"fail-fallback"
        ~name:"FallbackBot"
        ~persona:Protocol.Bot_persona.Timmy
        ~engine:Protocol.Bot_engine.Heuristic
        ~deck_name:"Test"
        ~deck_primer:""
        ~commanders:[]
        ~mainboard:[ forest_card ]
        ~sparky_config:(Bot_seat.Sparky_config.default ())
        ~think_delay:Time_ns.Span.zero
        ~transport:transport2
        ~on_status_change:(fun ~seat:_ ~status:_ ~paused:_ -> ())
        ()
    in
    let view2 = make_view ~hand:[ make_hand_obj 2 forest_card ] ~bf:[] in
    Pipe.write_without_pushback
      incoming_w2
      (Bot_seat.Transport.View_update
         { version = 10; view = view2; log = []; log_reset = true; events = [] });
    let%bind () =
      match%map Clock_ns.with_timeout (Time_ns.Span.of_sec 3.0) (Ivar.read got_fallback_pass) with
      | `Result () -> ()
      | `Timeout -> failwith "bot deadlocked instead of falling back to Pass_priority"
    in
    let%bind () = Clock_ns.after (Time_ns.Span.of_ms 50.0) in
    let pass_count =
      List.count !recorded_cmds ~f:(function
        | Quadrille_table.Command.Pass_priority -> true
        | _ -> false)
    in
    let cmd_descs =
      List.map !recorded_cmds ~f:Quadrille_table.Command.short_description
      |> String.concat ~sep:" | "
    in
    printf "failed_batch_fallback: pass_count=%d cmds=%s\n" pass_count cmd_descs;
    Bot_seat.stop bot2;
    Pipe.close incoming_w2;
    return ());
  [%expect
    {|
    inflight_pause: paused=true status="Paused" no_stale_cmds=true
    inflight_stop: stopped=true status="Removed" on_stop_count=1 no_stale_cmds=true
    failed_batch_fallback: pass_count=1 cmds=load deck | move card | pass priority
    |}]
;;

let%expect_test "Round 2 regressions: stale-view supersede during silent deal-reply emit_talk & failed batch Pause->Resume fallback" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let forest_card =
      Card_ref.simple
        ~type_line:"Basic Land — Forest"
        ~oracle_text:"({T}: Add {G}.)"
        ~is_land:true
        ~is_permanent:true
        "Forest"
    in
    let make_hand_obj id card : View.Visible_object.t =
      { id
      ; card_id = None
      ; card = Some card
      ; owner = 1
      ; controller = 1
      ; zone = Zone.Hand 1
      ; tapped = false
      ; prepared_spell = None
      ; rules_status = None
      ; does_not_untap = false
      ; face_down = false
      ; active_face = 0
      ; flipped = false
      ; counters = Counter_map.empty
      ; attached_to = None
      ; note = ""
      ; position = Position.origin
      ; z_index = 0
      ; hand_index = Some 0
      ; stack_count = 1
      ; is_commander = false
      ; revealed_to_all = false
      ; revealed_to_seats = []
      }
    in
    let make_view ~step ~hand : View.t =
      let p0 : View.Player_view.t =
        { seat = 0
        ; name = "Alice"
        ; life = 40
        ; commander_damage = []
        ; counters = Counter_map.empty
        ; commander_casts = []
        ; emblems = []
        ; rules_status = None
        ; auto_pass = Auto_pass.Off
        ; mulligan_count = 0
        ; library_count = 40
        ; hand_count = 7
        ; hand = []
        ; revealed_library_top = None
        ; revealed_hand_cards = []
        ; battlefield = []
        ; graveyard = []
        ; exile = []
        ; command = []
        }
      in
      let p1 : View.Player_view.t =
        { seat = 1
        ; name = "SilentBot"
        ; life = 40
        ; commander_damage = []
        ; counters = Counter_map.empty
        ; commander_casts = []
        ; emblems = []
        ; rules_status = None
        ; auto_pass = Auto_pass.Off
        ; mulligan_count = 0
        ; library_count = 40
        ; hand_count = List.length hand
        ; hand
        ; revealed_library_top = None
        ; revealed_hand_cards = []
        ; battlefield = []
        ; graveyard = []
        ; exile = []
        ; command = []
        }
      in
      { viewer = Viewer.Seat 1
      ; turn_number = 2
      ; active_player = 1
      ; step
      ; priority = Some 1
      ; passed_seats = []
      ; can_reopen_priority = false
      ; players = [ p0; p1 ]
      ; stack = []
      ; arrows = []
      ; library_view = None
      ; castable_ids = []
      ; alerts = []
      }
    in
    (* Part 1: View supersedes version while deal-reply emit_talk is in flight and returns Silent.
       v10 is Upkeep (Tier-0 Pass_priority if stale fallthrough happened); v11 is First_main
       (Play_land / Move_object). Must emit ZERO stale Pass_priority and instead play the Forest! *)
    let speak_started = Ivar.create () in
    let release_speak = Ivar.create () in
    let silent_json =
      {|{"choices":[{"finish_reason":"stop","message":{"role":"assistant","content":"{\"speak\":false,\"text\":\"\",\"private_plan\":\"\"}"}}]}|}
    in
    let http_response =
      sprintf
        "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
        (String.length silent_json)
        silent_json
    in
    let%bind stub_server =
      Tcp.Server.create
        ~on_handler_error:`Ignore
        Tcp.Where_to_listen.of_port_chosen_by_os
        (fun _addr _reader writer ->
          Ivar.fill_if_empty speak_started ();
          let%bind () = Ivar.read release_speak in
          Writer.write writer http_response;
          let%bind () = Writer.flushed writer in
          Writer.close writer)
    in
    let%bind () =
      Monitor.protect
        ~finally:(fun () -> Tcp.Server.close stub_server)
        (fun () ->
          let stub_port = Tcp.Server.listening_on stub_server in
          let incoming_r, incoming_w = Pipe.create () in
          let recorded_cmds = ref [] in
          let got_play_land = Ivar.create () in
          let transport : Bot_seat.Transport.t =
            { seat = 1
            ; send_batch =
                (fun ~batch_id cmds ->
                  recorded_cmds := !recorded_cmds @ cmds;
                  if
                    List.exists cmds ~f:(function
                      | Quadrille_table.Command.Move_object _ -> true
                      | _ -> false)
                  then Ivar.fill_if_empty got_play_land ();
                  Pipe.write_without_pushback
                    incoming_w
                    (Bot_seat.Transport.Batch_acked { batch_id; any_failed = false }))
            ; incoming = incoming_r
            ; close = (fun () -> Pipe.close_read incoming_r)
            }
          in
          let%bind bot =
            Bot_seat.spawn_with_transport
              ~room_code:"silent-supersede"
              ~name:"SilentBot"
              ~persona:Protocol.Bot_persona.Politician
              ~engine:Protocol.Bot_engine.Sparky_llm
              ~deck_name:"Test"
              ~deck_primer:""
              ~commanders:[]
              ~mainboard:[ forest_card ]
              ~sparky_config:
                (Bot_seat.Sparky_config.default
                   ~host:"127.0.0.1"
                   ~port:stub_port
                   ~http_timeout:(Time_ns.Span.of_sec 5.0)
                   ())
              ~think_delay:Time_ns.Span.zero
              ~transport
              ~on_status_change:(fun ~seat:_ ~status:_ ~paused:_ -> ())
              ()
          in
          let v10 = make_view ~step:Step.Upkeep ~hand:[ make_hand_obj 2 forest_card ] in
          Pipe.write_without_pushback
            incoming_w
            (Bot_seat.Transport.View_update
               { version = 10
               ; view = v10
               ; log = []
               ; log_reset = true
               ; events =
                   [ Table_event.Chat_posted
                       { seat = 0; message = "Hey SilentBot, want a truce?" }
                   ]
               });
          let%bind () =
            match%map
              Clock_ns.with_timeout (Time_ns.Span.of_sec 3.0) (Ivar.read speak_started)
            with
            | `Result () -> ()
            | `Timeout -> failwith "deal-reply emit_talk did not start"
          in
          (* Supersede v10 (Upkeep) with v11 (First_main) while emit_talk is in flight! *)
          let v11 = make_view ~step:Step.First_main ~hand:[ make_hand_obj 2 forest_card ] in
          Pipe.write_without_pushback
            incoming_w
            (Bot_seat.Transport.View_update
               { version = 11; view = v11; log = []; log_reset = false; events = [] });
          Ivar.fill_if_empty release_speak ();
          let%bind () =
            match%map
              Clock_ns.with_timeout (Time_ns.Span.of_sec 3.0) (Ivar.read got_play_land)
            with
            | `Result () -> ()
            | `Timeout -> failwith "bot did not re-evaluate v11 and play land after silent talk"
          in
          let%bind () = Clock_ns.after (Time_ns.Span.of_ms 40.0) in
          let stale_pass_count =
            List.count !recorded_cmds ~f:(function
              | Quadrille_table.Command.Pass_priority -> true
              | _ -> false)
          in
          let cmd_descs =
            List.map !recorded_cmds ~f:Quadrille_table.Command.short_description
            |> String.concat ~sep:" | "
          in
          printf
            "silent_deal_supersede: stale_passes=%d cmds=%s\n"
            stale_pass_count
            cmd_descs;
          Bot_seat.stop bot;
          Pipe.close incoming_w;
          return ())
    in
    (* Part 2: Failed batch coincides with Pause -> Resume -> recovers with single Pass_priority *)
    let incoming_r2, incoming_w2 = Pipe.create () in
    let bot2_ref : Bot_seat.t option ref = ref None in
    let recorded_cmds2 = ref [] in
    let got_failed_move = Ivar.create () in
    let got_resume_pass = Ivar.create () in
    let transport2 : Bot_seat.Transport.t =
      { seat = 1
      ; send_batch =
          (fun ~batch_id cmds ->
            recorded_cmds2 := !recorded_cmds2 @ cmds;
            let is_load =
              List.exists cmds ~f:(function
                | Quadrille_table.Command.Load_deck _ -> true
                | _ -> false)
            in
            let is_move =
              List.exists cmds ~f:(function
                | Quadrille_table.Command.Move_object _ -> true
                | _ -> false)
            in
            let is_pass =
              List.exists cmds ~f:(function
                | Quadrille_table.Command.Pass_priority -> true
                | _ -> false)
            in
            if is_move
            then (
              (* Pause BEFORE delivering failed Batch_acked so actor_loop wakes while paused *)
              Option.iter !bot2_ref ~f:Bot_seat.pause;
              Ivar.fill_if_empty got_failed_move ());
            if is_pass then Ivar.fill_if_empty got_resume_pass ();
            Pipe.write_without_pushback
              incoming_w2
              (Bot_seat.Transport.Batch_acked { batch_id; any_failed = not is_load }))
      ; incoming = incoming_r2
      ; close = (fun () -> Pipe.close_read incoming_r2)
      }
    in
    let%bind bot2 =
      Bot_seat.spawn_with_transport
        ~room_code:"pause-resume-fail"
        ~name:"PauseResumeBot"
        ~persona:Protocol.Bot_persona.Timmy
        ~engine:Protocol.Bot_engine.Heuristic
        ~deck_name:"Test"
        ~deck_primer:""
        ~commanders:[]
        ~mainboard:[ forest_card ]
        ~sparky_config:(Bot_seat.Sparky_config.default ())
        ~think_delay:Time_ns.Span.zero
        ~transport:transport2
        ~on_status_change:(fun ~seat:_ ~status:_ ~paused:_ -> ())
        ()
    in
    bot2_ref := Some bot2;
    let v_main = make_view ~step:Step.First_main ~hand:[ make_hand_obj 2 forest_card ] in
    Pipe.write_without_pushback
      incoming_w2
      (Bot_seat.Transport.View_update
         { version = 10; view = v_main; log = []; log_reset = true; events = [] });
    let%bind () =
      match%map
        Clock_ns.with_timeout (Time_ns.Span.of_sec 3.0) (Ivar.read got_failed_move)
      with
      | `Result () -> ()
      | `Timeout -> failwith "bot did not attempt Move_object"
    in
    (* While paused, actor_loop must NOT send Pass_priority and must preserve pending_failed_batch *)
    let%bind () = Clock_ns.after (Time_ns.Span.of_ms 50.0) in
    let pass_while_paused =
      List.count !recorded_cmds2 ~f:(function
        | Quadrille_table.Command.Pass_priority -> true
        | _ -> false)
    in
    (* Resume -> bot must immediately emit a single Pass_priority fallback (no deadlock!) *)
    Bot_seat.resume bot2;
    let%bind () =
      match%map
        Clock_ns.with_timeout (Time_ns.Span.of_sec 3.0) (Ivar.read got_resume_pass)
      with
      | `Result () -> ()
      | `Timeout -> failwith "bot deadlocked after Resume instead of falling back to Pass_priority"
    in
    let%bind () = Clock_ns.after (Time_ns.Span.of_ms 50.0) in
    let pass_after_resume =
      List.count !recorded_cmds2 ~f:(function
        | Quadrille_table.Command.Pass_priority -> true
        | _ -> false)
    in
    printf
      "failed_batch_pause_resume: pass_while_paused=%d pass_after_resume=%d\n"
      pass_while_paused
      pass_after_resume;
    Bot_seat.stop bot2;
    Pipe.close incoming_w2;
    return ());
  [%expect
    {|
    silent_deal_supersede: stale_passes=0 cmds=load deck | move card
    failed_batch_pause_resume: pass_while_paused=0 pass_after_resume=1
    |}]
;;

let%expect_test "Round 2 regression: spectator-hosted all-bot room stays controllable after removing a bot until a human joins" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_bot_spec_rm_" "" in
    let fixture_resolver names =
      let resolved =
        List.fold names ~init:String.Map.empty ~f:(fun m name ->
          let lower = String.lowercase (String.strip name) in
          let card =
            Card_ref.simple
              ~type_line:"Basic Land — Forest"
              ~oracle_text:"({T}: Add {G}.)"
              ~is_land:true
              ~is_permanent:true
              name
          in
          Map.set m ~key:lower ~data:card)
      in
      return (resolved, [])
    in
    let%bind server =
      Quadrille_table_server.start
        ~port:0
        ~static_dir:"/nonexistent_static"
        ~data_dir
        ~scryfall_resolver:fixture_resolver
        ~bot_think_delay:Time_ns.Span.zero
        ()
    in
    Monitor.protect
      ~finally:(fun () -> Quadrille_table_server.close server)
      (fun () ->
        let port = Quadrille_table_server.listening_port server in
        let connect () =
          let%map _, ws =
            Cohttp_async_websocket.Client.create
              ~opcode:`Text
              (Uri.of_string (sprintf "http://127.0.0.1:%d/ws" port))
            >>| Or_error.ok_exn
          in
          Websocket.pipes ws
        in
        let send_client w (msg : Protocol.Client_msg.t) =
          Pipe.write_without_pushback w (Protocol.encode_client_msg msg)
        in
        let rec wait_for r ~f =
          match%bind Clock_ns.with_timeout (Time_ns.Span.of_sec 5.0) (Pipe.read r) with
          | `Timeout -> failwith "timed out in spectator bot-removal test"
          | `Result `Eof -> failwith "unexpected EOF in spectator bot-removal test"
          | `Result (`Ok raw) ->
            let msg = Protocol.decode_server_msg raw |> Or_error.ok_exn in
            (match f msg with
             | Some x -> return x
             | None -> wait_for r ~f)
        in
        let small_deck = "Commander:\n1 Aesi\nDeck:\n10 Forest\n" in
        let%bind r_spec, w_spec = connect () in
        send_client
          w_spec
          (Protocol.Client_msg.Hello
             { room = "spec-all-bots"
             ; name = "HostSpec"
             ; token = None
             ; max_seats = Some 4
             ; as_spectator = Some true
             });
        let%bind init_has_humans =
          wait_for r_spec ~f:(function
            | Protocol.Server_msg.Bots { has_human_players; _ } -> Some has_human_players
            | _ -> None)
        in
        (* Add 2 bots (Seat 0 and Seat 1) *)
        send_client
          w_spec
          (Protocol.Client_msg.Add_bot
             { seq = 1
             ; name = Some "BotA"
             ; persona = Protocol.Bot_persona.Timmy
             ; engine = Protocol.Bot_engine.Heuristic
             ; deck = Protocol.Bot_deck_source.Custom_decklist { decklist_text = small_deck }
             ; spark_host = None
             });
        let%bind () =
          wait_for r_spec ~f:(function
            | Protocol.Server_msg.Bots { bots; _ } when List.length bots = 1 -> Some ()
            | _ -> None)
        in
        send_client
          w_spec
          (Protocol.Client_msg.Add_bot
             { seq = 2
             ; name = Some "BotB"
             ; persona = Protocol.Bot_persona.Control
             ; engine = Protocol.Bot_engine.Heuristic
             ; deck = Protocol.Bot_deck_source.Custom_decklist { decklist_text = small_deck }
             ; spark_host = None
             });
        let%bind () =
          wait_for r_spec ~f:(function
            | Protocol.Server_msg.Bots { bots; _ } when List.length bots = 2 -> Some ()
            | _ -> None)
        in
        (* Remove BotA (Seat 0): Seat 0 remains in State.players, but has_human_players MUST stay false! *)
        send_client
          w_spec
          (Protocol.Client_msg.Control_bot
             { seq = 3; seat = 0; action = Protocol.Bot_control_action.Remove });
        let%bind has_humans_after_remove =
          wait_for r_spec ~f:(function
            | Protocol.Server_msg.Bots { bots; has_human_players; _ }
              when List.length bots = 1 -> Some has_human_players
            | _ -> None)
        in
        (* Spectator can STILL pause and resume BotB (Seat 1)! *)
        send_client
          w_spec
          (Protocol.Client_msg.Control_bot
             { seq = 4; seat = 1; action = Protocol.Bot_control_action.Pause });
        let%bind paused_ok =
          wait_for r_spec ~f:(function
            | Protocol.Server_msg.Bots { bots; _ }
              when List.exists bots ~f:(fun b -> b.seat = 1 && b.paused) -> Some true
            | Protocol.Server_msg.Error { seq = Some 4; _ } -> Some false
            | _ -> None)
        in
        send_client
          w_spec
          (Protocol.Client_msg.Control_bot
             { seq = 5; seat = 1; action = Protocol.Bot_control_action.Resume });
        let%bind resumed_ok =
          wait_for r_spec ~f:(function
            | Protocol.Server_msg.Bots { bots; _ }
              when List.exists bots ~f:(fun b -> b.seat = 1 && not b.paused) -> Some true
            | Protocol.Server_msg.Error { seq = Some 5; _ } -> Some false
            | _ -> None)
        in
        (* Spectator can STILL add a replacement BotC (Seat 2)! *)
        send_client
          w_spec
          (Protocol.Client_msg.Add_bot
             { seq = 6
             ; name = Some "BotC"
             ; persona = Protocol.Bot_persona.Politician
             ; engine = Protocol.Bot_engine.Heuristic
             ; deck = Protocol.Bot_deck_source.Custom_decklist { decklist_text = small_deck }
             ; spark_host = None
             });
        let%bind replacement_ok, has_humans_after_replace =
          wait_for r_spec ~f:(function
            | Protocol.Server_msg.Bots { bots; has_human_players; _ }
              when List.length bots = 2 && List.exists bots ~f:(fun b -> b.seat = 2) ->
              Some (true, has_human_players)
            | Protocol.Server_msg.Error { seq = Some 6; _ } -> Some (false, true)
            | _ -> None)
        in
        (* Now human Alice joins Seat 3 -> spectator receives has_human_players=true and is locked out *)
        let%bind r_human, w_human = connect () in
        send_client
          w_human
          (Protocol.Client_msg.Hello
             { room = "spec-all-bots"
             ; name = "Alice"
             ; token = None
             ; max_seats = None
             ; as_spectator = None
             });
        let%bind () =
          wait_for r_human ~f:(function
            | Protocol.Server_msg.Welcome _ -> Some ()
            | _ -> None)
        in
        let%bind has_humans_after_join =
          wait_for r_spec ~f:(function
            | Protocol.Server_msg.Bots { has_human_players = true; _ } -> Some true
            | _ -> None)
        in
        send_client
          w_spec
          (Protocol.Client_msg.Control_bot
             { seq = 7; seat = 1; action = Protocol.Bot_control_action.Pause });
        let%bind locked_out_after_human =
          wait_for r_spec ~f:(function
            | Protocol.Server_msg.Error { seq = Some 7; message } ->
              Some (String.is_substring message ~substring:"Spectators cannot control bots")
            | _ -> None)
        in
        printf
          "spec_all_bot: init_humans=%b after_remove_humans=%b paused_ok=%b resumed_ok=%b replacement_ok=%b after_replace_humans=%b after_human_join=%b locked_out=%b\n"
          init_has_humans
          has_humans_after_remove
          paused_ok
          resumed_ok
          replacement_ok
          has_humans_after_replace
          has_humans_after_join
          locked_out_after_human;
        Pipe.close w_spec;
        Pipe.close w_human;
        return ()));
  [%expect
    {|
    spec_all_bot: init_humans=false after_remove_humans=false paused_ok=true resumed_ok=true replacement_ok=true after_replace_humans=false after_human_join=true locked_out=true
    |}]
;;

let%expect_test "Bot_bridge: preserves Target.Stack_item, lethal player burn, cross-seat removal slots, and leave_open mana"
  =
  let island_1 = make_bf_obj ~id:1 ~name:"Island" ~type_line:"Basic Land — Island" ~is_land:true () in
  let island_2 = make_bf_obj ~id:2 ~name:"Island" ~type_line:"Basic Land — Island" ~is_land:true () in
  let mountain_1 =
    make_bf_obj ~id:3 ~name:"Mountain" ~type_line:"Basic Land — Mountain" ~is_land:true ()
  in
  let mountain_2 =
    make_bf_obj ~id:4 ~name:"Mountain" ~type_line:"Basic Land — Mountain" ~is_land:true ()
  in
  let tap_leave_uu =
    Bot_macros.solve_mana_payment_with_reservation
      ~leave_open:[ Quadrille_core.Color.Blue; Quadrille_core.Color.Blue ]
      ~battlefield:[ island_1; island_2; mountain_1; mountain_2 ]
      ~summoning_sick_ids:Int.Set.empty
      ~mana_cost:"{1}{R}"
      ~extra_generic:0
  in
  (* Counterexample #6: 2 Islands + 1 Mountain, pay {1} while reserving {U}{R} ->
     must tap one Island and keep the other Island + sole Mountain untapped! *)
  let tap_joint_ur =
    Bot_macros.solve_mana_payment_with_reservation
      ~leave_open:[ Quadrille_core.Color.Blue; Quadrille_core.Color.Red ]
      ~battlefield:[ island_1; island_2; mountain_1 ]
      ~summoning_sick_ids:Int.Set.empty
      ~mana_cost:"{1}"
      ~extra_generic:0
  in
  printf
    "leave_uu_taps=%s joint_ur_taps=%s\n"
    (Sexp.to_string ([%sexp_of: int list option] tap_leave_uu))
    (Sexp.to_string ([%sexp_of: int list option] tap_joint_ur));
  let make_hand_obj ~id ~name ~type_line ~mana_cost ~oracle_text =
    let base = make_bf_obj ~id ~name ~type_line ~mana_cost ~oracle_text () in
    { base with zone = Zone.Hand 0 }
  in
  let bolt =
    make_hand_obj
      ~id:50
      ~name:"Lightning Bolt"
      ~type_line:"Instant"
      ~mana_cost:"{R}"
      ~oracle_text:"Lightning Bolt deals 3 damage to any target."
  in
  let cs =
    make_hand_obj
      ~id:51
      ~name:"Counterspell"
      ~type_line:"Instant"
      ~mana_cost:"{U}{U}"
      ~oracle_text:"Counter target spell."
  in
  let vindicate =
    make_hand_obj
      ~id:52
      ~name:"Generous Gift"
      ~type_line:"Instant"
      ~mana_cost:"{2}{W}"
      ~oracle_text:"Destroy target permanent."
  in
  let plains = make_bf_obj ~id:5 ~name:"Plains" ~type_line:"Basic Land — Plains" ~is_land:true () in
  (* Seat 1 has 7 huge 8/8 creatures; Seat 2 has 1 modest 2/2 and is at 3 life *)
  let s1_creatures =
    List.init 7 ~f:(fun i ->
      let o =
        make_bf_obj
          ~id:(100 + i)
          ~name:(sprintf "Seat1 Giant %d" i)
          ~type_line:"Creature — Giant"
          ~power:(Some "8")
          ~toughness:(Some "8")
          ()
      in
      { o with owner = 1; controller = 1; zone = Zone.Battlefield 1 })
  in
  let s2_bear =
    let o =
      make_bf_obj
        ~id:200
        ~name:"Seat2 Bear"
        ~type_line:"Creature — Bear"
        ~power:(Some "2")
        ~toughness:(Some "2")
        ()
    in
    { o with owner = 2; controller = 2; zone = Zone.Battlefield 2 }
  in
  let mk_player ~seat ~life ~hand ~battlefield : View.Player_view.t =
    { seat
    ; name = sprintf "P%d" seat
    ; life
    ; commander_damage = []
    ; counters = Counter_map.empty
    ; commander_casts = []
    ; emblems = []
    ; rules_status = None
    ; auto_pass = Auto_pass.Off
    ; mulligan_count = 0
    ; library_count = 60
    ; revealed_library_top = None
    ; hand_count = List.length hand
    ; hand
    ; revealed_hand_cards = []
    ; battlefield
    ; graveyard = []
    ; exile = []
    ; command = []
    }
  in
  let view : View.t =
    { viewer = Viewer.Seat 0
    ; turn_number = 4
    ; active_player = 0
    ; step = Step.First_main
    ; priority = Some 0
    ; passed_seats = []
    ; can_reopen_priority = true
    ; players =
        [ mk_player
            ~seat:0
            ~life:40
            ~hand:[ bolt; cs; vindicate ]
            ~battlefield:[ island_1; island_2; mountain_1; mountain_2; plains ]
        ; mk_player ~seat:1 ~life:40 ~hand:[] ~battlefield:s1_creatures
        ; mk_player ~seat:2 ~life:3 ~hand:[] ~battlefield:[ s2_bear ]
        ]
    ; stack =
        [ { id = 900
          ; card_id = None
          ; kind = Stack_item_kind.Card 901
          ; card =
              Some
                (Card_ref.simple
                   ~type_line:"Sorcery"
                   ~mana_cost:"{2}{B}{B}"
                   ~oracle_text:"Destroy all creatures."
                   ~is_land:false
                   ~is_permanent:false
                   "Damnation")
          ; controller = 1
          ; label = "Damnation"
          ; targets = []
          }
        ]
    ; arrows = []
    ; library_view = None
    ; castable_ids = []
    ; alerts = []
    }
  in
  let mapping = Bot_bridge.Seat_mapping.create ~my_seat:0 ~players:view.players () in
  let choices =
    Bot_bridge.legal_priority_choices
      ~mapping
      ~my_seat:0
      ~land_played_this_turn:true
      ~summoning_sick_ids:Int.Set.empty
      view
  in
  let has_stack_item_target =
    List.exists choices ~f:(fun (_, m) ->
      match m with
      | Bot_macros.Macro.Cast_from_hand { card_name = "Counterspell"; targets = [ Target.Stack_item 900 ]; _ } ->
        true
      | _ -> false)
  in
  let has_lethal_player_bolt =
    List.exists choices ~f:(fun (_, m) ->
      match m with
      | Bot_macros.Macro.Cast_from_hand { card_name = "Lightning Bolt"; targets = [ Target.Player 2 ]; _ } ->
        true
      | _ -> false)
  in
  let has_seat2_removal =
    List.exists choices ~f:(fun (_, m) ->
      match m with
      | Bot_macros.Macro.Cast_from_hand { card_name = "Generous Gift"; targets = [ Target.Object 200 ]; _ } ->
        true
      | _ -> false)
  in
  printf
    "stack_item_preserved=%b lethal_player_bolt=%b cross_seat_slot=%b\n"
    has_stack_item_target
    has_lethal_player_bolt
    has_seat2_removal;
  (* Verify Sandbox bridge preserves revealed_hand_cards into privately_revealed_to_me +
     revealed_card_zones so Bot_belief recognizes revealed Counterspells/Wraths! *)
  let counterspell_ref =
    Card_ref.simple
      ~type_line:"Instant"
      ~mana_cost:"{U}{U}"
      ~oracle_text:"Counter target spell."
      ~is_land:false
      ~is_permanent:false
      "Counterspell"
  in
  let view_with_reveal =
    { view with
      players =
        List.map view.players ~f:(fun p ->
          if p.seat = 1
          then
            { p with
              hand_count = 3
            ; revealed_hand_cards = [ counterspell_ref ]
            ; battlefield =
                [ { island_1 with owner = 1; controller = 1 }
                ; { island_2 with owner = 1; controller = 1 }
                ]
            }
          else p)
    }
  in
  let proto_view =
    Bot_bridge.build_seat_view
      ~game_id:(Quadrille_protocol.Ids.Game_id.of_int 77)
      ~mapping
      ~my_seat:0
      ~deck_name:"Test"
      ~summoning_sick_ids:Int.Set.empty
      ~log:[]
      view_with_reveal
  in
  let belief = Quadrille_pod.Bot_belief.infer proto_view in
  let opp_cs_prob = belief.max_counterspell_prob in
  printf
    "sandbox_revealed_hand: count=%d zone_count=%d cs_prob=%.2f\n"
    (List.length proto_view.privately_revealed_to_me)
    (List.length proto_view.revealed_card_zones)
    opp_cs_prob;
  (* Verify imperative "Deal 4 damage to any target." (Lightning Helix) parses as
     Direct_damage { amount = 4; can_target_player = true } and generates targeted choices. *)
  let helix_ref =
    Card_ref.simple
      ~type_line:"Instant"
      ~mana_cost:"{R}{W}"
      ~oracle_text:"Deal 4 damage to any target. You gain 4 life."
      ~is_land:false
      ~is_permanent:false
      "Lightning Helix"
  in
  let helix_oracle = Bot_bridge.card_ref_to_oracle helix_ref in
  let helix_direct_4 =
    match helix_oracle.effect_spec with
    | Direct_damage { amount = 4; can_target_player = true } -> true
    | _ -> false
  in
  printf "helix_direct_4=%b\n" helix_direct_4;
  [%expect
    {|
    leave_uu_taps=((3 4)) joint_ur_taps=((2))
    stack_item_preserved=true lethal_player_bolt=true cross_seat_slot=true
    sandbox_revealed_hand: count=1 zone_count=1 cs_prob=1.00
    helix_direct_4=true
    |}]
;;

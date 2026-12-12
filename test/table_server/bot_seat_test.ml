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
        let custom_deck =
          "Commander:\n1 Aesi, Tyrant of Gyre Strait\n\nDeck:\n20 Forest\n20 Blitz Wolf\n"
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
    ; auto_pass = Auto_pass.Off
    ; mulligan_count = 0
    ; library_count = 50
    ; hand_count = 7
    ; hand = []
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

let%expect_test "Bot_bridge.Deed_extractor.of_events extracts combat, spell targeting, life loss, and counters from Table_event.t" =
  let make_player seat bf : View.Player_view.t =
    { seat
    ; name = sprintf "P%d" seat
    ; life = 40
    ; commander_damage = []
    ; counters = Counter_map.empty
    ; commander_casts = []
    ; auto_pass = Auto_pass.Off
    ; mulligan_count = 0
    ; library_count = 50
    ; hand_count = 7
    ; hand = []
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
    ; Table_event.Life_changed { seat = 0; delta = -4; new_life = 36 }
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
  [%expect
    {|
    Seat_2 -> Seat_0: Seat_2 dealt 4 combat dmg to Seat_0
    Seat_2 -> Seat_0: Seat_2 destroyed Seat_0's Grizzly Bears (Murder)
    Seat_2 -> Seat_0: Seat_2 dealt 4 combat dmg to Seat_0
    Seat_1 -> Seat_2: Seat_1 countered Seat_2's Murder
    |}]
;;

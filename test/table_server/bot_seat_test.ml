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
  ; is_commander = false
  ; revealed_to_all = false
  ; revealed_to_seats = []
  }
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
    combat_cmds=tap | add target arrow | add target arrow | chat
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
        let latest_view : View.t option ref = ref None in
        let latest_log : Visible_log_entry.t list ref = ref [] in
        let latest_bots : Protocol.Bot_seat_info.t list ref = ref [] in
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
                (match msg with
                 | Protocol.Server_msg.View { view; log; _ } ->
                   latest_view := Some view;
                   latest_log := log
                 | Protocol.Server_msg.Bots { bots; _ } -> latest_bots := bots
                 | _ -> ());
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
               (match msg with
                | Protocol.Server_msg.View { version; view; log; _ } ->
                  latest_view := Some view;
                  latest_log := log;
                  if not (List.is_empty view.stack) then saw_bot_spell_on_stack := true;
                  if view.turn_number = 2
                     && Option.equal Int.equal view.priority (Some 0)
                     && version > !last_alice_passed_ver
                  then (
                    last_alice_passed_ver := version;
                    send_alice_cmd Quadrille_table.Command.Pass_priority)
                | Protocol.Server_msg.Bots { bots; _ } -> latest_bots := bots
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
        printf
          "after_bot1_turn: turn=%d active=%d saw_stack=%b land_played=%b creature_cast=%b combat_math_chat=%b\n"
          v_t3.turn_number
          v_t3.active_player
          !saw_bot_spell_on_stack
          bot1_has_land
          bot1_has_creature
          combat_chat_posted;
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
    after_bot1_turn: turn=3 active=0 saw_stack=true land_played=true creature_cast=true combat_math_chat=true
    bot1_replied_to_deal=true
    control_bot: paused_ok=true sparky_fell_back=true remaining_bots=1 remaining_engine=Sparky_llm
    |}]
;;

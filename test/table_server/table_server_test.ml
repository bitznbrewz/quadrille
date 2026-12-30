open! Core
open Quadrille_table
open Quadrille_table_server

type client_state =
  { catalog : Card_ref.t Int.Table.t
  ; mutable log : Visible_log_entry.t list
  ; mutable last_events : Table_event.t list
  ; mutable last_ack_seq : int option
  }

let create_client_state () =
  { catalog = Int.Table.create ()
  ; log = []
  ; last_events = []
  ; last_ack_seq = None
  }
;;

let apply_view_update
  (cs : client_state)
  ~catalog_reset
  ~card_catalog
  ~log_reset
  ~log
  ~events
  ~ack_seq
  =
  if catalog_reset then Hashtbl.clear cs.catalog;
  List.iter card_catalog ~f:(fun (e : Card_catalog_entry.t) ->
    Hashtbl.set cs.catalog ~key:e.card_id ~data:e.card);
  if log_reset then cs.log <- log else cs.log <- cs.log @ log;
  cs.last_events <- events;
  cs.last_ack_seq <- ack_seq
;;

let%expect_test "server WebSocket lifecycle: two seats + spectator, interned catalog, incremental log, ack_seq, hidden info, token reconnect, restart persistence" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_table_srv_" "" in
    let fixture_resolver names =
      let resolved, warnings =
        List.fold names ~init:(String.Map.empty, []) ~f:(fun (m, w) name ->
          let lower = String.lowercase (String.strip name) in
          if String.equal lower "mystery homebrew card"
          then m, w @ [ sprintf "Unresolved: %s" name ]
          else (
            let type_line =
              if String.equal lower "forest"
              then "Basic Land — Forest"
              else if String.equal lower "sol ring"
              then "Artifact"
              else "Legendary Creature"
            in
            let card =
              Card_ref.simple
                ~scryfall_id:("id-" ^ lower)
                ~image_uri:("https://cards.scryfall.io/normal/" ^ lower ^ ".jpg")
                ~image_uri_small:("https://cards.scryfall.io/small/" ^ lower ^ ".jpg")
                ~image_uri_large:("https://cards.scryfall.io/large/" ^ lower ^ ".jpg")
                ~type_line
                name
            in
            Map.set m ~key:lower ~data:card, w))
      in
      return (resolved, warnings)
    in
    let send_client writer (msg : Protocol.Client_msg.t) =
      Pipe.write_without_pushback writer (Protocol.encode_client_msg msg)
    in
    let read_server reader =
      match%map Pipe.read reader with
      | `Eof -> failwith "unexpected WebSocket EOF"
      | `Ok raw -> Protocol.decode_server_msg raw |> Or_error.ok_exn
    in
    let rec read_until_view reader (cs : client_state) ~min_version =
      match%bind read_server reader with
      | Protocol.Server_msg.View
          { version
          ; can_undo
          ; ack_seq
          ; catalog_reset
          ; card_catalog
          ; log_reset
          ; view
          ; log
          ; events
          } ->
        apply_view_update
          cs
          ~catalog_reset
          ~card_catalog
          ~log_reset
          ~log
          ~events
          ~ack_seq;
        if version >= min_version
        then return (version, can_undo, ack_seq, catalog_reset, log_reset, view)
        else read_until_view reader cs ~min_version
      | _ -> read_until_view reader cs ~min_version
    in
    let rec read_until_import_result reader (cs : client_state) =
      match%bind read_server reader with
      | Protocol.Server_msg.View
          { ack_seq; catalog_reset; card_catalog; log_reset; log; events; _ } ->
        apply_view_update
          cs
          ~catalog_reset
          ~card_catalog
          ~log_reset
          ~log
          ~events
          ~ack_seq;
        read_until_import_result reader cs
      | Protocol.Server_msg.Import_result { imported_cards; warnings; _ } ->
        return (imported_cards, warnings)
      | _ -> read_until_import_result reader cs
    in
    (* Start Server Instance #1 *)
    let%bind server1 =
      Quadrille_table_server.start
        ~port:0
        ~static_dir:"/nonexistent_static"
        ~data_dir
        ~scryfall_resolver:fixture_resolver
        ()
    in
    let port1 = Quadrille_table_server.listening_port server1 in
    let ws_uri port = Uri.of_string (sprintf "http://127.0.0.1:%d/ws" port) in
    let connect port =
      let%map _, ws =
        Cohttp_async_websocket.Client.create ~opcode:`Text (ws_uri port) >>| Or_error.ok_exn
      in
      Websocket.pipes ws
    in
    let cs_a = create_client_state () in
    let cs_b = create_client_state () in
    let cs_s = create_client_state () in
    (* 1. Seat 0 (Alice), Seat 1 (Bob), and extra connection (Spectator) join room "friday" with max_seats=2 *)
    let%bind r_a, w_a = connect port1 in
    send_client
      w_a
      (Protocol.Client_msg.Hello
         { room = "friday"
         ; name = "Alice"
         ; token = None
         ; max_seats = Some 2
         ; as_spectator = None
         });
    let%bind alice_token =
      match%map read_server r_a with
      | Protocol.Server_msg.Welcome { viewer = Viewer.Seat 0; token = Some tok; _ } -> tok
      | other -> failwithf "unexpected welcome for Alice: %s" (Sexp.to_string (Protocol.Server_msg.sexp_of_t other)) ()
    in
    let%bind _, _, _, init_cat_reset, init_log_reset, _ =
      read_until_view r_a cs_a ~min_version:1
    in
    let%bind r_b, w_b = connect port1 in
    send_client
      w_b
      (Protocol.Client_msg.Hello
         { room = "friday"
         ; name = "Bob"
         ; token = None
         ; max_seats = None
         ; as_spectator = None
         });
    let%bind bob_seat =
      match%map read_server r_b with
      | Protocol.Server_msg.Welcome { viewer = Viewer.Seat s; token = Some _; _ } -> s
      | other -> failwithf "unexpected welcome for Bob: %s" (Sexp.to_string (Protocol.Server_msg.sexp_of_t other)) ()
    in
    let%bind _ = read_until_view r_b cs_b ~min_version:1 in
    let%bind r_s, w_s = connect port1 in
    send_client
      w_s
      (Protocol.Client_msg.Hello
         { room = "friday"
         ; name = "Carol_Watcher"
         ; token = None
         ; max_seats = None
         ; as_spectator = None
         });
    let%bind spec_viewer =
      match%map read_server r_s with
      | Protocol.Server_msg.Welcome { viewer; token = None; _ } -> viewer
      | other -> failwithf "unexpected welcome for spectator: %s" (Sexp.to_string (Protocol.Server_msg.sexp_of_t other)) ()
    in
    let%bind v_init, _, _, _, _, _ = read_until_view r_s cs_s ~min_version:1 in
    printf "joined: bob_seat=%d spectator=%s init_resets=%b,%b\n"
      bob_seat
      (Sexp.to_string (Viewer.sexp_of_t spec_viewer))
      init_cat_reset
      init_log_reset;
    (* 2. Alice imports a deck with 1 commander, 2 resolved cards, 1 unresolvable plain-text card *)
    let deck_text =
      "Commander:\n1 Aesi, Tyrant of Gyre Strait\nDeck:\n1 Sol Ring\n1 Forest\n1 Mystery Homebrew Card\n"
    in
    send_client
      w_a
      (Protocol.Client_msg.Import_deck
         { seq = 1; decklist_text = deck_text; shuffle_and_draw_opening = false });
    let%bind imported_cards, import_warnings = read_until_import_result r_a cs_a in
    printf "import: cards=%d warnings=%d\n"
      imported_cards
      (List.length import_warnings);
    (* 3. Alice draws 1 card and adjusts her life to 37 *)
    send_client
      w_a
      (Protocol.Client_msg.Command
         { seq = 2; command = Quadrille_table.Command.Draw { seat = 0; count = 1 } });
    send_client
      w_a
      (Protocol.Client_msg.Command
         { seq = 3; command = Quadrille_table.Command.Set_life { seat = 0; life = 37 } });
    let target_ver = v_init + 3 in
    let%bind _, _, ack_a, inc_cat_reset, inc_log_reset, view_a =
      read_until_view r_a cs_a ~min_version:target_ver
    in
    let%bind _, _, ack_b, _, _, view_b =
      read_until_view r_b cs_b ~min_version:target_ver
    in
    let%bind _, _, ack_s, _, _, view_s =
      read_until_view r_s cs_s ~min_version:target_ver
    in
    let alice_in_a = List.nth_exn view_a.players 0 in
    let alice_in_b = List.nth_exn view_b.players 0 in
    let alice_in_s = List.nth_exn view_s.players 0 in
    assert (List.is_empty alice_in_b.hand && alice_in_b.hand_count = 1);
    assert (List.is_empty alice_in_s.hand && alice_in_s.hand_count = 1);
    let drawn_obj = List.hd_exn alice_in_a.hand in
    let drawn_card_interned_ok =
      Option.is_none drawn_obj.card && Option.is_some drawn_obj.card_id
    in
    let drawn_card_name =
      let cid = Option.value_exn drawn_obj.card_id in
      (Hashtbl.find_exn cs_a.catalog cid).name
    in
    let bob_json = View.yojson_of_t view_b |> Yojson.Safe.to_string in
    let spec_json = View.yojson_of_t view_s |> Yojson.Safe.to_string in
    let bob_cat_has_drawn =
      Hashtbl.exists cs_b.catalog ~f:(fun c -> String.equal c.name drawn_card_name)
    in
    let spec_cat_has_drawn =
      Hashtbl.exists cs_s.catalog ~f:(fun c -> String.equal c.name drawn_card_name)
    in
    let alice_log_has_name =
      List.exists cs_a.log ~f:(fun e -> String.is_substring e.text ~substring:drawn_card_name)
    in
    let bob_log_has_name =
      List.exists cs_b.log ~f:(fun e -> String.is_substring e.text ~substring:drawn_card_name)
    in
    let spec_log_has_name =
      List.exists cs_s.log ~f:(fun e -> String.is_substring e.text ~substring:drawn_card_name)
    in
    printf
      "after_draw: alice_hand=%d interned=%b acks=%s,%s,%s inc_resets=%b,%b\n"
      (List.length alice_in_a.hand)
      drawn_card_interned_ok
      (Option.value_map ack_a ~default:"none" ~f:Int.to_string)
      (Option.value_map ack_b ~default:"none" ~f:Int.to_string)
      (Option.value_map ack_s ~default:"none" ~f:Int.to_string)
      inc_cat_reset
      inc_log_reset;
    printf
      "hidden_isolation: bob_view=%b bob_cat=%b spec_view=%b spec_cat=%b alice_log=%b bob_log=%b spec_log=%b\n"
      (String.is_substring bob_json ~substring:drawn_card_name)
      bob_cat_has_drawn
      (String.is_substring spec_json ~substring:drawn_card_name)
      spec_cat_has_drawn
      alice_log_has_name
      bob_log_has_name
      spec_log_has_name;
    (* A watch link with a saved token must not inherit Alice's hand or rename her. *)
    let%bind r_watch, w_watch = connect port1 in
    send_client w_watch
      (Protocol.Client_msg.Hello
         { room = "friday"; name = "Watch"; token = Some alice_token
         ; max_seats = None; as_spectator = Some true });
    let%bind () =
      match%map read_server r_watch with
      | Protocol.Server_msg.Welcome { viewer = Spectator; token = None; _ } -> ()
      | _ -> failwith "Explicit spectator reclaimed a seat"
    in
    let%bind _, _, _, _, _, watched =
      read_until_view r_watch (create_client_state ()) ~min_version:target_ver
    in
    let watched_alice = List.nth_exn watched.players 0 in
    assert (List.is_empty watched_alice.hand && String.equal watched_alice.name "Alice");
    Pipe.close w_watch;
    (* 4. Alice disconnects and reconnects with her token *)
    Pipe.close w_a;
    let cs_a2 = create_client_state () in
    let%bind r_a2, w_a2 = connect port1 in
    send_client
      w_a2
      (Protocol.Client_msg.Hello
         { room = "friday"
         ; name = "Alice"
         ; token = Some alice_token
         ; max_seats = None
         ; as_spectator = None
         });
    let%bind reconnected_viewer =
      match%map read_server r_a2 with
      | Protocol.Server_msg.Welcome { viewer; _ } -> viewer
      | other -> failwithf "unexpected reconnect welcome: %s" (Sexp.to_string (Protocol.Server_msg.sexp_of_t other)) ()
    in
    let%bind _, _, _, _, _, view_a2 = read_until_view r_a2 cs_a2 ~min_version:target_ver in
    let alice_life_reconnected = (List.nth_exn view_a2.players 0).life in
    printf "reconnected: viewer=%s life=%d hand=%d catalog_size=%d\n"
      (Sexp.to_string (Viewer.sexp_of_t reconnected_viewer))
      alice_life_reconnected
      (List.length (List.nth_exn view_a2.players 0).hand)
      (Hashtbl.length cs_a2.catalog);
    (* 5. Close all clients and Server #1; start Server #2 from SAME data_dir and verify persistence *)
    Pipe.close w_a2;
    Pipe.close w_b;
    Pipe.close w_s;
    let%bind () = Quadrille_table_server.close server1 in
    let%bind server2 =
      Quadrille_table_server.start
        ~port:0
        ~static_dir:"/nonexistent_static"
        ~data_dir
        ~scryfall_resolver:fixture_resolver
        ()
    in
    let port2 = Quadrille_table_server.listening_port server2 in
    Monitor.protect
      ~finally:(fun () -> Quadrille_table_server.close server2)
      (fun () ->
        let cs_a3 = create_client_state () in
        let%bind r_a3, w_a3 = connect port2 in
        send_client
          w_a3
          (Protocol.Client_msg.Hello
             { room = "friday"
             ; name = "Alice"
             ; token = Some alice_token
             ; max_seats = None
             ; as_spectator = None
             });
        let%bind restored_viewer =
          match%map read_server r_a3 with
          | Protocol.Server_msg.Welcome { viewer; _ } -> viewer
          | other -> failwithf "unexpected restore welcome: %s" (Sexp.to_string (Protocol.Server_msg.sexp_of_t other)) ()
        in
        let%bind ver3, can_undo3, _, _, _, view_a3 =
          read_until_view r_a3 cs_a3 ~min_version:target_ver
        in
        let alice3 = List.nth_exn view_a3.players 0 in
        printf "after_restart: viewer=%s ver_ge=%b can_undo=%b life=%d hand=%d cmd=%d\n"
          (Sexp.to_string (Viewer.sexp_of_t restored_viewer))
          (ver3 >= target_ver)
          can_undo3
          alice3.life
          (List.length alice3.hand)
          (List.length alice3.command);
        Pipe.close w_a3;
        return ()));
  [%expect
    {|
    joined: bob_seat=1 spectator=Spectator init_resets=true,true
    import: cards=4 warnings=1
    after_draw: alice_hand=1 interned=true acks=3,none,none inc_resets=false,false
    hidden_isolation: bob_view=false bob_cat=false spec_view=false spec_cat=false alice_log=true bob_log=false spec_log=false
    reconnected: viewer=(Seat 0) life=37 hand=1 catalog_size=2
    after_restart: viewer=(Seat 0) ver_ge=true can_undo=true life=37 hand=1 cmd=1
    |}]
;;

let%test_unit "stalled room subscribers drain queued views before EOF" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let data_dir = Filename_unix.temp_dir "quadrille_broadcast_" "" in
    let scryfall = Scryfall.create ~cache_dir:(Filename.concat data_dir "cache") () in
    let mgr = Room.Manager.create ~data_dir ~scryfall ~presets:[] () in
    let room = "bounded" in
    let attach name =
      Room.Manager.attach_local_seat mgr ~room ~name () >>| Or_error.ok_exn
    in
    let%bind actor = attach "Alice" in
    let%bind stalled = attach "Bob" in
    let%bind dropped = attach "Carol" in
    let updates = Room.Local_seat.updates in
    List.iter [ actor; stalled; dropped ] ~f:(fun seat -> Pipe.clear (updates seat));
    let spectator () =
      let reader, requests = Pipe.create () in
      let views, writer = Pipe.create () in
      let finished = Room.Manager.handle_connection mgr ~reader ~writer in
      Pipe.write_without_pushback
        requests
        (Protocol.encode_client_msg
           (Hello
              { room
              ; name = "Watcher"
              ; token = None
              ; max_seats = None
              ; as_spectator = Some true
              }));
      (* Drain Welcome, initial View, Bots and Rules_state before counting updates. *)
      match%map
        Clock_ns.with_timeout
          (Time_ns.Span.of_sec 5.)
          (Pipe.read_exactly views ~num_values:4)
      with
      | `Result (`Exactly _) ->
        ( views
        , fun () ->
            Pipe.close requests;
            finished )
      | `Timeout | `Result (`Eof | `Fewer _) -> failwith "incomplete spectator handshake"
    in
    let%bind fast, close_fast = spectator () in
    let%bind slow, close_slow = spectator () in
    let%bind quit, close_quit = spectator () in
    let command = Quadrille_table.Command.Adjust_life { seat = 0; delta = 1 } in
    let broadcast () =
      let%map () = Room.Local_seat.send_command actor command >>| Or_error.ok_exn in
      let local = Pipe.read_now_exn (updates actor) in
      let raw = Pipe.read_now_exn fast in
      (match Protocol.decode_server_msg raw |> Or_error.ok_exn with
       | View { version; ack_seq = None; view = { viewer = Spectator; _ }; _ } ->
         assert (version = local.version)
       | _ -> failwith "expected spectator view");
      local.version, raw
    in
    let cap = Room.Manager.max_outbound_queue in
    let%bind queued =
      Deferred.List.map ~how:`Sequential (List.init cap ~f:Fn.id) ~f:(fun _ ->
        broadcast ())
    in
    assert (Pipe.length slow = cap && not (Pipe.is_closed slow));
    assert (Pipe.length (updates stalled) = cap && not (Pipe.is_closed (updates stalled)));
    Pipe.close_read quit;
    Pipe.close_read (updates dropped);
    let%bind _ = broadcast () in
    List.iter queued ~f:(fun (version, raw) ->
      assert (String.equal (Pipe.read_now_exn slow) raw);
      assert ((Pipe.read_now_exn (updates stalled)).version = version));
    let expect_eof reader =
      match Pipe.read_now reader with
      | `Eof -> ()
      | `Nothing_available | `Ok _ -> failwith "expected EOF after the queued tail"
    in
    expect_eof slow;
    expect_eof (updates stalled);
    let%bind () =
      Deferred.List.iter ~how:`Sequential [ stalled; dropped ] ~f:(fun seat ->
        let%map result = Room.Local_seat.send_command seat command in
        assert (Result.is_error result))
    in
    let%bind _ = broadcast () in
    Room.Local_seat.detach actor;
    let%bind () = Deferred.all_unit [ close_fast (); close_slow (); close_quit () ] in
    Room.Manager.flush_all mgr)
;;

let%expect_test "M3 turn skeleton over WebSockets: priority, stack placeholders, auto-resolution, auto-pass, untap & draw" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_table_m3_" "" in
    let fixture_resolver names =
      let m =
        List.fold names ~init:String.Map.empty ~f:(fun acc name ->
          let k = String.lowercase (String.strip name) in
          let type_line =
            if String.is_substring k ~substring:"forest"
               || String.is_substring k ~substring:"mountain"
            then "Basic Land"
            else if String.is_substring k ~substring:"bolt"
            then "Instant"
            else "Artifact"
          in
          Map.set acc ~key:k ~data:(Card_ref.simple ~type_line name))
      in
      return (m, [])
    in
    let%bind server =
      Quadrille_table_server.start
        ~port:0
        ~static_dir:"/nonexistent_static"
        ~data_dir
        ~scryfall_resolver:fixture_resolver
        ()
    in
    let port = Quadrille_table_server.listening_port server in
    let ws_uri = Uri.of_string (sprintf "http://127.0.0.1:%d/ws" port) in
    let send_client w (m : Protocol.Client_msg.t) =
      Pipe.write_without_pushback w (Protocol.encode_client_msg m)
    in
    let read_server r =
      match%map Pipe.read r with
      | `Eof -> failwith "unexpected EOF"
      | `Ok raw -> Protocol.decode_server_msg raw |> Or_error.ok_exn
    in
    let rec wait_view r ~pred =
      match%bind read_server r with
      | Protocol.Server_msg.View { view; _ } when pred view -> return view
      | Protocol.Server_msg.Error { message; _ } ->
        failwithf "unexpected server error: %s" message ()
      | _ -> wait_view r ~pred
    in
    Monitor.protect
      ~finally:(fun () -> Quadrille_table_server.close server)
      (fun () ->
        let%bind _, ws0 = Cohttp_async_websocket.Client.create ~opcode:`Text ws_uri >>| Or_error.ok_exn in
        let%bind _, ws1 = Cohttp_async_websocket.Client.create ~opcode:`Text ws_uri >>| Or_error.ok_exn in
        let r0, w0 = Websocket.pipes ws0 in
        let r1, w1 = Websocket.pipes ws1 in
        send_client w0 (Protocol.Client_msg.Hello { room = "m3-game"; name = "Alice"; token = None; max_seats = Some 2; as_spectator = None });
        let%bind _ = wait_view r0 ~pred:(fun v -> List.length v.players = 1) in
        send_client w1 (Protocol.Client_msg.Hello { room = "m3-game"; name = "Bob"; token = None; max_seats = None; as_spectator = None });
        let%bind _ = wait_view r1 ~pred:(fun v -> List.length v.players = 2) in
        (* Import decks *)
        send_client w0 (Protocol.Client_msg.Import_deck { seq = 1; decklist_text = "Commander:\n1 Aesi\nDeck:\n1 Sol Ring\n1 Forest\n1 Forest\n"; shuffle_and_draw_opening = false });
        let%bind _ = wait_view r0 ~pred:(fun v -> (List.nth_exn v.players 0).library_count = 3) in
        send_client w1 (Protocol.Client_msg.Import_deck { seq = 1; decklist_text = "Commander:\n1 Prosper\nDeck:\n1 Lightning Bolt\n1 Mountain\n1 Mountain\n"; shuffle_and_draw_opening = false });
        let%bind _ = wait_view r1 ~pred:(fun v -> (List.nth_exn v.players 1).library_count = 3) in
        (* Both draw 1 *)
        send_client w0 (Protocol.Client_msg.Command { seq = 2; command = Quadrille_table.Command.Draw { seat = 0; count = 1 } });
        let%bind v0 = wait_view r0 ~pred:(fun v -> List.length (List.nth_exn v.players 0).hand = 1) in
        send_client w1 (Protocol.Client_msg.Command { seq = 2; command = Quadrille_table.Command.Draw { seat = 1; count = 1 } });
        let%bind v1 = wait_view r1 ~pred:(fun v -> List.length (List.nth_exn v.players 1).hand = 1) in
        let sol_id = (List.hd_exn (List.nth_exn v0.players 0).hand).id in
        let bolt_id = (List.hd_exn (List.nth_exn v1.players 1).hand).id in
        (* Alice casts Sol Ring, passes; Bob responds with Lightning Bolt + a trigger placeholder *)
        send_client w0 (Protocol.Client_msg.Command { seq = 3; command = Quadrille_table.Command.Cast { object_id = sol_id; targets = [] } });
        send_client w0 (Protocol.Client_msg.Command { seq = 4; command = Quadrille_table.Command.Pass_priority });
        let%bind _ = wait_view r1 ~pred:(fun v -> Option.equal Int.equal v.priority (Some 1) && List.length v.stack = 1) in
        send_client w1 (Protocol.Client_msg.Command { seq = 3; command = Quadrille_table.Command.Cast { object_id = bolt_id; targets = [ Target.Player 0 ] } });
        send_client w1 (Protocol.Client_msg.Command { seq = 4; command = Quadrille_table.Command.Add_stack_placeholder { label = "Prowess trigger"; source_object_id = None; targets = [] } });
        let%bind v_stack = wait_view r0 ~pred:(fun v -> List.length v.stack = 3) in
        printf "stack_len=%d top=%s arrows=%d\n"
          (List.length v_stack.stack)
          (List.hd_exn v_stack.stack).label
          (List.length v_stack.arrows);
        (* Bob sets auto-pass Until_end_of_turn -> Bob passes -> Alice passes 3 times to resolve all 3 items *)
        send_client w1 (Protocol.Client_msg.Command { seq = 5; command = Quadrille_table.Command.Set_auto_pass { mode = Auto_pass.Until_end_of_turn } });
        let%bind _ = wait_view r0 ~pred:(fun v -> Option.equal Int.equal v.priority (Some 0)) in
        send_client w0 (Protocol.Client_msg.Command { seq = 5; command = Quadrille_table.Command.Pass_priority });
        send_client w0 (Protocol.Client_msg.Command { seq = 6; command = Quadrille_table.Command.Pass_priority });
        send_client w0 (Protocol.Client_msg.Command { seq = 7; command = Quadrille_table.Command.Pass_priority });
        let%bind v_resolved = wait_view r0 ~pred:(fun v -> List.is_empty v.stack && List.length (List.nth_exn v.players 0).battlefield = 1) in
        printf "resolved: alice_bf=%d bob_gy=%d arrows=%d\n"
          (List.length (List.nth_exn v_resolved.players 0).battlefield)
          (List.length (List.nth_exn v_resolved.players 1).graveyard)
          (List.length v_resolved.arrows);
        (* Tap Alice's Sol Ring, end Alice's turn -> Turn 2 Bob Upkeep, then Next_step -> Bob Draw step auto-draws! *)
        let sol_bf_id = (List.hd_exn (List.nth_exn v_resolved.players 0).battlefield).id in
        send_client w0 (Protocol.Client_msg.Command { seq = 8; command = Quadrille_table.Command.Tap { object_id = sol_bf_id } });
        send_client w0 (Protocol.Client_msg.Command { seq = 9; command = Quadrille_table.Command.End_turn });
        let%bind v_t2 = wait_view r1 ~pred:(fun v -> v.turn_number = 2 && v.active_player = 1) in
        send_client w1 (Protocol.Client_msg.Command { seq = 6; command = Quadrille_table.Command.Next_step });
        let%bind v_draw = wait_view r1 ~pred:(fun v -> Step.equal v.step Step.Draw) in
        printf "turn2: step=%s bob_ap=%s bob_hand_after_draw=%d\n"
          (Step.to_string v_draw.step)
          (Auto_pass.to_string (List.nth_exn v_t2.players 1).auto_pass)
          (List.length (List.nth_exn v_draw.players 1).hand);
        Pipe.close w0;
        Pipe.close w1;
        return ()));
  [%expect
    {|
    stack_len=3 top=Prowess trigger arrows=1
    resolved: alice_bf=1 bob_gy=1 arrows=0
    turn2: step=Draw bob_ap=Off bob_hand_after_draw=1
    |}]
;;

let%expect_test "Phase 1 persistence: 100-card deck + 200 commands stay compact (KB, zero undo blowup) and reload accurately" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_table_persist_" "" in
    let scryfall = Scryfall.create ~cache_dir:(Filename.concat data_dir "cache") () in
    let mgr1 = Room.Manager.create ~snapshot_interval:50 ~data_dir ~scryfall () in
    let%bind bot =
      Room.Manager.attach_local_seat mgr1 ~room:"big-deck" ~name:"Alice" ~max_seats:2 ()
      >>| Or_error.ok_exn
    in
    let token = Room.Local_seat.token bot in
    (* Build a full 100-card Commander deck with realistic Scryfall metadata *)
    let make_rich_card i =
      Card_ref.simple
        ~scryfall_id:(sprintf "00000000-0000-0000-0000-%012d" i)
        ~image_uri:(sprintf "https://cards.scryfall.io/normal/front/a/b/card-%03d.jpg" i)
        ~image_uri_small:(sprintf "https://cards.scryfall.io/small/front/a/b/card-%03d.jpg" i)
        ~image_uri_large:(sprintf "https://cards.scryfall.io/large/front/a/b/card-%03d.jpg" i)
        ~art_crop_uri:(sprintf "https://cards.scryfall.io/art_crop/front/a/b/card-%03d.jpg" i)
        ~type_line:(if i mod 3 = 0 then "Basic Land — Forest" else "Creature — Elf Warrior")
        ~mana_cost:"{2}{G}"
        ~oracle_text:"Whenever this creature enters the battlefield, draw a card and gain 1 life. {T}: Add {G}."
        ~power:"3"
        ~toughness:"3"
        ~cmc:3
        (sprintf "Commander Card #%03d" i)
    in
    let commander = make_rich_card 0 in
    let mainboard = List.init 99 ~f:(fun i -> make_rich_card (i + 1)) in
    let latest_update : Room.Local_update.t option ref = ref None in
    let reader_done =
      Pipe.iter (Room.Local_seat.updates bot) ~f:(fun u ->
        latest_update := Some u;
        return ())
    in
    let%bind () =
      Room.Local_seat.send_command
        bot
        (Quadrille_table.Command.Load_deck
           { commanders = [ commander ]; mainboard; shuffle_and_draw_opening = true })
      >>| Or_error.ok_exn
    in
    let%bind () = Scheduler.yield () in
    let u0 = Option.value_exn !latest_update in
    let cmd_id = (List.hd_exn (List.nth_exn u0.view.players 0).command).id in
    let%bind () =
      Room.Local_seat.send_command
        bot
        (Quadrille_table.Command.Move_object
           { object_id = cmd_id
           ; destination = Zone_destination.Battlefield { seat = 0; position = Some { x = 2.0; y = 0.5 } }
           ; face_down = None
           })
      >>| Or_error.ok_exn
    in
    (* Execute 200 commands: alternating life adjustments, taps/untaps, and position moves *)
    let%bind () =
      Deferred.List.iter (List.init 200 ~f:Fn.id) ~how:`Sequential ~f:(fun i ->
        let cmd =
          match i mod 4 with
          | 0 -> Quadrille_table.Command.Adjust_life { seat = 0; delta = -1 }
          | 1 -> Quadrille_table.Command.Tap { object_id = cmd_id }
          | 2 -> Quadrille_table.Command.Untap { object_id = cmd_id }
          | _ ->
            Quadrille_table.Command.Move_position
              { object_id = cmd_id
              ; position = { x = Float.of_int (i mod 10) +. 0.5; y = 1.0 }
              }
        in
        let%bind () = Room.Local_seat.send_command bot cmd >>| Or_error.ok_exn in
        if i mod 16 = 0 then Scheduler.yield () else return ())
    in
    Room.Local_seat.detach bot;
    let%bind () = reader_done in
    let u_end = Option.value_exn !latest_update in
    let expected_life = (List.nth_exn u_end.view.players 0).life in
    let expected_ver = u_end.version in
    let%bind () = Room.Manager.flush_all mgr1 in
    (* Measure total bytes on disk in rooms_dir and check snapshot contains zero undo_stack *)
    let rooms_dir = Filename.concat data_dir "rooms" in
    let%bind files = Sys.ls_dir rooms_dir in
    let%bind total_bytes =
      Deferred.List.fold files ~init:0 ~f:(fun acc fname ->
        let%map st = Unix.stat (Filename.concat rooms_dir fname) in
        acc + Int64.to_int_exn st.size)
    in
    let snap_path = Filename.concat rooms_dir "big-deck.snapshot.json" in
    let%bind snap_contents = Reader.file_contents snap_path in
    let has_undo_stack = String.is_substring snap_contents ~substring:"undo_stack" in
    (* Reload in a fresh Manager and verify state accuracy *)
    let mgr2 = Room.Manager.create ~snapshot_interval:50 ~data_dir ~scryfall () in
    let%bind bot2 =
      Room.Manager.attach_local_seat mgr2 ~room:"big-deck" ~name:"Alice" ~token ()
      >>| Or_error.ok_exn
    in
    let%bind reloaded_u =
      match%map Pipe.read (Room.Local_seat.updates bot2) with
      | `Ok u -> u
      | `Eof -> failwith "unexpected eof"
    in
    let p0 = List.nth_exn reloaded_u.view.players 0 in
    Room.Local_seat.detach bot2;
    printf
      "persist_200: total_under_250kb=%b has_undo_stack=%b life_match=%b ver_match=%b bf=%d hand=%d lib=%d\n"
      (total_bytes < 250 * 1024)
      has_undo_stack
      (p0.life = expected_life)
      (reloaded_u.version = expected_ver)
      (List.length p0.battlefield)
      (List.length p0.hand)
      p0.library_count;
    return ());
  [%expect
    {|
    persist_200: total_under_250kb=true has_undo_stack=false life_match=true ver_match=true bf=1 hand=7 lib=92
    |}]
;;

let%expect_test "Phase 1 & 2 security, network hygiene, Origin check, WS size cap, lazy disk creation, Ping/Pong, Scryfall 3 image sizes" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_table_sec_" "" in
    let%bind server =
      Quadrille_table_server.start
        ~port:0
        ~static_dir:"/nonexistent_static"
        ~data_dir
        ~allowed_origins:[ "https://tunnel.example.com" ]
        ()
    in
    let addr_str =
      Quadrille_table_server.listening_address server
      |> Socket.Address.Inet.addr
      |> Unix.Inet_addr.to_string
    in
    let port = Quadrille_table_server.listening_port server in
    let ws_uri = Uri.of_string (sprintf "http://127.0.0.1:%d/ws" port) in
    (* 1. Origin check unit + live WS rejection *)
    let hdr origin host =
      Cohttp.Header.of_list [ "origin", origin; "host", host ]
    in
    let ok_local =
      Result.is_ok
        (Quadrille_table_server.check_origin
           ~allowed_origins:[]
           (hdr "http://localhost:5173" "localhost:5173"))
    in
    List.iter
      [ hdr "https://table.example.com" "table.example.com"
      ; hdr "http://localhost:5173" "127.0.0.1:8080"
      ; hdr "http://localhost:8080" "table.example.com"
      ; hdr "http://localhost:8081" "localhost:8080"
      ; hdr "null" "localhost:8080"
      ; Cohttp.Header.of_list [ "origin", "http://localhost"; "origin", "null"; "host", "localhost" ]
      ]
      ~f:(fun headers ->
        assert (Result.is_error (Quadrille_table_server.check_origin ~allowed_origins:[] headers)));
    let ok_allowed =
      Result.is_ok
        (Quadrille_table_server.check_origin
           ~allowed_origins:[ "https://tunnel.example.com" ]
           (hdr "https://tunnel.example.com" "127.0.0.1:8080"))
    in
    let reject_evil_unit =
      Result.is_error
        (Quadrille_table_server.check_origin
           ~allowed_origins:[]
           (hdr "https://evil.example.com" "127.0.0.1:8080"))
    in
    Monitor.protect
      ~finally:(fun () -> Quadrille_table_server.close server)
      (fun () ->
        let%bind evil_ws_res =
          Cohttp_async_websocket.Client.create
            ~opcode:`Text
            ~headers:(Cohttp.Header.init_with "origin" "https://evil.example.com")
            ws_uri
        in
        let reject_evil_live = Result.is_error evil_ws_res in
        let%bind () =
          Deferred.List.iter [ "/"; "/api/health"; "/api/refine/sessions" ] ~how:`Sequential
            ~f:(fun path ->
              let%map result =
                Cohttp_async_websocket.Client.create
                  ~headers:(Cohttp.Header.init_with "origin" "https://tunnel.example.com")
                  (Uri.with_path ws_uri path)
              in
              assert (Result.is_error result))
        in
        let%bind _, ws =
          Cohttp_async_websocket.Client.create
            ~opcode:`Text
            ~headers:(Cohttp.Header.init_with "origin" (sprintf "http://127.0.0.1:%d" port))
            ws_uri
          >>| Or_error.ok_exn
        in
        let r, w = Websocket.pipes ws in
        (* 2. Ping / Pong *)
        Pipe.write_without_pushback w (Protocol.encode_client_msg (Protocol.Client_msg.Ping { ts = 12345 }));
        let%bind pong_ts =
          match%map Pipe.read r with
          | `Ok raw ->
            (match Protocol.decode_server_msg raw |> Or_error.ok_exn with
             | Protocol.Server_msg.Pong { ts } -> ts
             | _ -> -1)
          | `Eof -> -1
        in
        (* 3. Oversized frame (> 256 KB) rejected cleanly with Error *)
        let huge = String.make (Room.Manager.max_inbound_message_bytes + 64) 'x' in
        Pipe.write_without_pushback w huge;
        let%bind huge_err =
          match%map Pipe.read r with
          | `Ok raw ->
            (match Protocol.decode_server_msg raw |> Or_error.ok_exn with
             | Protocol.Server_msg.Error { message; _ } ->
               String.is_substring message ~substring:"maximum size"
             | _ -> false)
          | `Eof -> false
        in
        (* 4. Lazy disk creation: spectator joining nonexistent room creates zero files *)
        Pipe.write_without_pushback
          w
          (Protocol.encode_client_msg
             (Protocol.Client_msg.Hello
                { room = "ghost-room"
                ; name = "Watcher"
                ; token = None
                ; max_seats = None
                ; as_spectator = Some true
                }));
        let%bind _ = Pipe.read r in
        let%bind _ = Pipe.read r in
        Pipe.close w;
        let%bind room_files = Sys.ls_dir (Filename.concat data_dir "rooms") in
        (* 5. Scryfall 3-image-size parsing *)
        let scryfall_sample =
          Yojson.Safe.from_string
            {|{
              "id": "scry-123",
              "name": "Sol Ring",
              "layout": "normal",
              "type_line": "Artifact",
              "mana_cost": "{1}",
              "oracle_text": "{T}: Add {C}{C}.",
              "cmc": 1,
              "image_uris": {
                "small": "https://cards.scryfall.io/small/sol.jpg",
                "normal": "https://cards.scryfall.io/normal/sol.jpg",
                "large": "https://cards.scryfall.io/large/sol.jpg",
                "art_crop": "https://cards.scryfall.io/art_crop/sol.jpg"
              }
            }|}
        in
        let parsed = Scryfall.card_ref_of_scryfall_json scryfall_sample |> Or_error.ok_exn in
        let face = List.hd_exn parsed.faces in
        printf "bind_host=%s origins=%b,%b,%b,%b\n"
          addr_str
          ok_local
          ok_allowed
          reject_evil_unit
          reject_evil_live;
        printf "pong_ts=%d huge_err=%b ghost_files=%d\n"
          pong_ts
          huge_err
          (List.length room_files);
        printf "scryfall_imgs=%b,%b,%b,%b\n"
          (Option.equal String.equal face.image_uri (Some "https://cards.scryfall.io/normal/sol.jpg"))
          (Option.equal String.equal face.image_uri_small (Some "https://cards.scryfall.io/small/sol.jpg"))
          (Option.equal String.equal face.image_uri_large (Some "https://cards.scryfall.io/large/sol.jpg"))
          (Option.equal String.equal face.art_crop_uri (Some "https://cards.scryfall.io/art_crop/sol.jpg"));
        return ()));
  [%expect
    {|
    bind_host=127.0.0.1 origins=true,true,true,true
    pong_ts=12345 huge_err=true ghost_files=0
    scryfall_imgs=true,true,true,true
    |}]
;;

let%expect_test "Phase 2 typed local-seat bot hook (attach_local_seat) interoperates with WebSocket client" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_table_bot_" "" in
    let%bind server =
      Quadrille_table_server.start
        ~port:0
        ~static_dir:"/nonexistent_static"
        ~data_dir
        ()
    in
    let port = Quadrille_table_server.listening_port server in
    let mgr = Quadrille_table_server.room_manager server in
    let ws_uri = Uri.of_string (sprintf "http://127.0.0.1:%d/ws" port) in
    Monitor.protect
      ~finally:(fun () -> Quadrille_table_server.close server)
      (fun () ->
        (* Human joins seat 0 via WS *)
        let%bind _, ws = Cohttp_async_websocket.Client.create ~opcode:`Text ws_uri >>| Or_error.ok_exn in
        let r_ws, w_ws = Websocket.pipes ws in
        Pipe.write_without_pushback
          w_ws
          (Protocol.encode_client_msg
             (Protocol.Client_msg.Hello
                { room = "bot-match"
                ; name = "Human"
                ; token = None
                ; max_seats = Some 2
                ; as_spectator = None
                }));
        let%bind _ = Pipe.read r_ws in
        let%bind _ = Pipe.read r_ws in
        (* In-process OCaml bot attaches to seat 1 via attach_local_seat *)
        let%bind bot =
          Room.Manager.attach_local_seat mgr ~room:"bot-match" ~name:"FourtopBot" ()
          >>| Or_error.ok_exn
        in
        let%bind _init_bot_u = Pipe.read (Room.Local_seat.updates bot) in
        let bear = Card_ref.simple ~type_line:"Creature — Bear" "Grizzly Bears" in
        let%bind () =
          Room.Local_seat.send_command
            bot
            (Quadrille_table.Command.Load_deck { commanders = []; mainboard = [ bear ]; shuffle_and_draw_opening = false })
          >>| Or_error.ok_exn
        in
        let%bind () =
          Room.Local_seat.send_command bot (Quadrille_table.Command.Draw { seat = 1; count = 1 })
          >>| Or_error.ok_exn
        in
        (* Bot sees hydrated Card_ref.t in its own hand *)
        let rec wait_bot_hand () =
          match%bind Pipe.read (Room.Local_seat.updates bot) with
          | `Ok u when List.length (List.nth_exn u.view.players 1).hand = 1 -> return u
          | `Ok _ -> wait_bot_hand ()
          | `Eof -> failwith "bot eof"
        in
        let%bind bot_u = wait_bot_hand () in
        let bot_bear = List.hd_exn (List.nth_exn bot_u.view.players 1).hand in
        let bot_hydrated = Option.is_some bot_bear.card in
        let%bind () =
          Room.Local_seat.send_command
            bot
            (Quadrille_table.Command.Move_object
               { object_id = bot_bear.id
               ; destination = Zone_destination.Battlefield { seat = 1; position = None }
               ; face_down = None
               })
          >>| Or_error.ok_exn
        in
        let%bind () =
          Room.Local_seat.send_command
            bot
            (Quadrille_table.Command.Declare_attackers { attacker_ids = [ bot_bear.id ]; target_seat = 0 })
          >>| Or_error.ok_exn
        in
        let rec wait_bot_atk () =
          match%bind Pipe.read (Room.Local_seat.updates bot) with
          | `Ok u
            when List.exists u.events ~f:(function
                   | Table_event.Attackers_declared _ -> true
                   | _ -> false) -> return u
          | `Ok _ -> wait_bot_atk ()
          | `Eof -> failwith "bot eof"
        in
        let%bind bot_atk = wait_bot_atk () in
        (* WS human also receives the Attackers_declared event & Bear in card_catalog *)
        let cs = create_client_state () in
        let rec wait_ws_atk () =
          match%bind Pipe.read r_ws with
          | `Ok raw ->
            (match Protocol.decode_server_msg raw |> Or_error.ok_exn with
             | Protocol.Server_msg.View
                 { ack_seq; catalog_reset; card_catalog; log_reset; log; events; _ } ->
               apply_view_update
                 cs
                 ~catalog_reset
                 ~card_catalog
                 ~log_reset
                 ~log
                 ~events
                 ~ack_seq;
               if List.exists events ~f:(function
                    | Table_event.Attackers_declared _ -> true
                    | _ -> false)
               then return ()
               else wait_ws_atk ()
             | _ -> wait_ws_atk ())
          | `Eof -> failwith "ws eof"
        in
        let%bind () = wait_ws_atk () in
        let ws_has_bear_in_catalog =
          Hashtbl.exists cs.catalog ~f:(fun c -> String.equal c.name "Grizzly Bears")
        in
        Room.Local_seat.detach bot;
        Pipe.close w_ws;
        printf "bot_seat=%d hydrated=%b bot_atk_events=%d ws_saw_bear_catalog=%b\n"
          (Room.Local_seat.seat bot)
          bot_hydrated
          (List.length bot_atk.events)
          ws_has_bear_in_catalog;
        return ()));
  [%expect
    {|
    bot_seat=1 hydrated=true bot_atk_events=3 ws_saw_bear_catalog=true
    |}]
;;

let%expect_test "exact JSON wire format shapes for frontend cross-check" =
  let card =
    Card_ref.simple
      ~scryfall_id:"scry-1"
      ~image_uri:"https://img/normal.jpg"
      ~image_uri_small:"https://img/small.jpg"
      ~image_uri_large:"https://img/large.jpg"
      ~art_crop_uri:"https://img/art.jpg"
      ~type_line:"Creature — Bear"
      ~mana_cost:"{1}{G}"
      ~oracle_text:"Vanilla bear."
      ~power:"2"
      ~toughness:"2"
      ~cmc:2
      "Grizzly Bears"
  in
  let s = State.create ~seed:1 ~player_names:[ "Alice"; "Bob" ] |> Or_error.ok_exn in
  let s, _ =
    State.apply
      s
      ~actor:0
      (Command.Load_deck { commanders = []; mainboard = [ card ]; shuffle_and_draw_opening = false })
    |> Or_error.ok_exn
  in
  let s, _ = State.apply s ~actor:0 (Command.Draw { seat = 0; count = 1 }) |> Or_error.ok_exn in
  let hand_id = (State.objects_in_zone s (Zone.Hand 0) |> List.hd_exn).id in
  let s, _, events =
    State.apply_with_events s ~actor:0 (Command.Cast { object_id = hand_id; targets = [ Target.Player 1 ] })
    |> Or_error.ok_exn
  in
  let catalog = View.Card_catalog.create () in
  let view, card_catalog = View.for_viewer_interned ~catalog s (Viewer.Seat 0) in
  let msg =
    Protocol.Server_msg.View
      { version = 4
      ; can_undo = true
      ; ack_seq = Some 7
      ; catalog_reset = true
      ; card_catalog
      ; log_reset = true
      ; view
      ; log = []
      ; events = List.map events ~f:(fun e -> Table_event.for_viewer e (Viewer.Seat 0))
      }
  in
  let encoded = Protocol.encode_server_msg msg in
  let decoded = Protocol.decode_server_msg encoded |> Or_error.ok_exn in
  assert (Protocol.Server_msg.equal msg decoded);
  let json = Yojson.Safe.from_string encoded in
  let keys_of = function
    | `Assoc fields -> List.map fields ~f:fst |> String.concat ~sep:", "
    | _ -> "<not assoc>"
  in
  let view_payload =
    match json with
    | `List [ `String "View"; (`Assoc _ as payload) ] -> payload
    | _ -> failwith "unexpected Server_msg.View shape"
  in
  let field j k =
    match j with
    | `Assoc fs -> List.Assoc.find_exn fs ~equal:String.equal k
    | _ -> failwith "not assoc"
  in
  let first_cat =
    match field view_payload "card_catalog" with
    | `List (x :: _) -> x
    | _ -> failwith "empty catalog"
  in
  let first_face =
    match field (field first_cat "card") "faces" with
    | `List (x :: _) -> x
    | _ -> failwith "empty faces"
  in
  let first_stack =
    match field (field view_payload "view") "stack" with
    | `List (x :: _) -> x
    | _ -> failwith "empty stack"
  in
  (* Also check Visible_object keys by putting a token on battlefield *)
  let s2, _ =
    State.apply s ~actor:0 (Command.Create_token { card = Card_ref.token ~name:"Treasure" (); count = 1; position = None })
    |> Or_error.ok_exn
  in
  let view2, _ = View.for_viewer_interned ~catalog s2 (Viewer.Seat 0) in
  let first_obj_json =
    List.hd_exn (List.nth_exn view2.players 0).battlefield |> View.Visible_object.yojson_of_t
  in
  printf "Server_msg.View keys: %s\n" (keys_of view_payload);
  printf "Card_catalog_entry keys: %s\n" (keys_of first_cat);
  printf "Card_face keys: %s\n" (keys_of first_face);
  printf "Visible_object keys: %s\n" (keys_of first_obj_json);
  printf "Visible_stack_item keys: %s\n" (keys_of first_stack);
  printf "Sample events JSON: %s\n" (Yojson.Safe.to_string (field view_payload "events"));
  (* Check new client command JSON shapes *)
  let sample_cmds =
    [ Command.Move_positions { moves = [ 1, { x = 2.5; y = 1.0 } ] }
    ; Command.Bring_to_front { object_id = 1 }
    ; Command.Reorder_hand { order = [ 3; 2; 1 ] }
    ; Command.Set_stack_count { object_id = 1; count = 5 }
    ; Command.Declare_attackers { attacker_ids = [ 1; 2 ]; target_seat = 1 }
    ]
  in
  List.iter sample_cmds ~f:(fun command ->
    let s = Protocol.encode_client_msg (Protocol.Client_msg.Command { seq = 1; command }) in
    let _ = Protocol.decode_client_msg s |> Or_error.ok_exn in
    printf "Client_cmd: %s\n" s);
  [%expect
    {|
    Server_msg.View keys: version, can_undo, ack_seq, catalog_reset, card_catalog, log_reset, view, log, events
    Card_catalog_entry keys: card_id, card
    Card_face keys: name, image_uri, image_uri_small, image_uri_large, art_crop_uri, type_line, mana_cost, oracle_text, power, toughness, loyalty
    Visible_object keys: id, card_id, card, owner, controller, zone, tapped, prepared_spell, rules_status, does_not_untap, face_down, active_face, flipped, counters, attached_to, note, position, z_index, hand_index, stack_count, is_commander, revealed_to_all, revealed_to_seats
    Visible_stack_item keys: id, controller, kind, card_id, card, label, targets
    Sample events JSON: [["Moved",{"object_id":2,"old_object_id":2,"from_zone":["Hand",0],"to_zone":["Stack"],"seat":0}],["Spell_cast",{"stack_item_id":1,"object_id":2,"seat":0,"label":"Grizzly Bears","targets":[["Player",1]]}],["Arrow_added",{"arrow":{"source":["Stack_item",1],"target":["Player",1]}}],["Priority_changed",{"priority":0}]]
    Client_cmd: ["Command",{"seq":1,"command":["Move_positions",{"moves":[[1,{"x":2.5,"y":1.0}]]}]}]
    Client_cmd: ["Command",{"seq":1,"command":["Bring_to_front",{"object_id":1}]}]
    Client_cmd: ["Command",{"seq":1,"command":["Reorder_hand",{"order":[3,2,1]}]}]
    Client_cmd: ["Command",{"seq":1,"command":["Set_stack_count",{"object_id":1,"count":5}]}]
    Client_cmd: ["Command",{"seq":1,"command":["Declare_attackers",{"attacker_ids":[1,2],"target_seat":1}]}]
    |}]
;;

let%expect_test "regression H2: per-client card_id catalogs are strictly independent across seats (zero cross-seat oracle)" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_table_h2_" "" in
    let%bind server =
      Quadrille_table_server.start
        ~port:0
        ~static_dir:"/nonexistent_static"
        ~data_dir
        ()
    in
    let port = Quadrille_table_server.listening_port server in
    let ws_uri = Uri.of_string (sprintf "http://127.0.0.1:%d/ws" port) in
    let send_client w (m : Protocol.Client_msg.t) =
      Pipe.write_without_pushback w (Protocol.encode_client_msg m)
    in
    let read_server r =
      match%map Pipe.read r with
      | `Eof -> failwith "unexpected EOF"
      | `Ok raw -> Protocol.decode_server_msg raw |> Or_error.ok_exn
    in
    let rec wait_view r (cs : client_state) ~pred =
      match%bind read_server r with
      | Protocol.Server_msg.View
          { ack_seq; catalog_reset; card_catalog; log_reset; log; events; view; _ } ->
        apply_view_update
          cs
          ~catalog_reset
          ~card_catalog
          ~log_reset
          ~log
          ~events
          ~ack_seq;
        if pred view then return view else wait_view r cs ~pred
      | Protocol.Server_msg.Error { message; _ } ->
        failwithf "unexpected error: %s" message ()
      | _ -> wait_view r cs ~pred
    in
    Monitor.protect
      ~finally:(fun () -> Quadrille_table_server.close server)
      (fun () ->
        let%bind _, ws0 = Cohttp_async_websocket.Client.create ~opcode:`Text ws_uri >>| Or_error.ok_exn in
        let%bind _, ws1 = Cohttp_async_websocket.Client.create ~opcode:`Text ws_uri >>| Or_error.ok_exn in
        let r0, w0 = Websocket.pipes ws0 in
        let r1, w1 = Websocket.pipes ws1 in
        let cs0 = create_client_state () in
        let cs1 = create_client_state () in
        send_client w0 (Protocol.Client_msg.Hello { room = "iso-cat"; name = "Alice"; token = None; max_seats = Some 2; as_spectator = None });
        let%bind _ = wait_view r0 cs0 ~pred:(fun v -> List.length v.players = 1) in
        send_client w1 (Protocol.Client_msg.Hello { room = "iso-cat"; name = "Bob"; token = None; max_seats = None; as_spectator = None });
        let%bind _ = wait_view r1 cs1 ~pred:(fun v -> List.length v.players = 2) in
        (* Both load decks with an IDENTICAL card ("Sol Ring") and unique secret cards *)
        let sol = Card_ref.simple ~type_line:"Artifact" "Sol Ring" in
        let alice_secret = Card_ref.simple ~type_line:"Instant" "Alice Secret" in
        let bob_secret = Card_ref.simple ~type_line:"Instant" "Bob Secret" in
        send_client
          w0
          (Protocol.Client_msg.Command
             { seq = 1
             ; command =
                 Quadrille_table.Command.Load_deck
                   { commanders = []; mainboard = [ alice_secret; sol ]; shuffle_and_draw_opening = false }
             });
        send_client
          w1
          (Protocol.Client_msg.Command
             { seq = 1
             ; command =
                 Quadrille_table.Command.Load_deck
                   { commanders = []; mainboard = [ bob_secret; sol ]; shuffle_and_draw_opening = false }
             });
        let%bind _ = wait_view r0 cs0 ~pred:(fun v -> (List.nth_exn v.players 1).library_count = 2) in
        (* Alice draws BOTH cards first (interning 1, 2 in Alice's catalog) *)
        send_client w0 (Protocol.Client_msg.Command { seq = 2; command = Quadrille_table.Command.Draw { seat = 0; count = 2 } });
        let%bind v0 = wait_view r0 cs0 ~pred:(fun v -> List.length (List.nth_exn v.players 0).hand = 2) in
        (* Bob now draws BOTH cards (including identical "Sol Ring") *)
        send_client w1 (Protocol.Client_msg.Command { seq = 2; command = Quadrille_table.Command.Draw { seat = 1; count = 2 } });
        let%bind v1 = wait_view r1 cs1 ~pred:(fun v -> List.length (List.nth_exn v.players 1).hand = 2) in
        let alice_ids =
          (List.nth_exn v0.players 0).hand
          |> List.filter_map ~f:(fun o -> o.card_id)
          |> List.sort ~compare:Int.compare
        in
        let bob_ids =
          (List.nth_exn v1.players 1).hand
          |> List.filter_map ~f:(fun o -> o.card_id)
          |> List.sort ~compare:Int.compare
        in
        let alice_cat_keys = Hashtbl.keys cs0.catalog |> List.sort ~compare:Int.compare in
        let bob_cat_keys = Hashtbl.keys cs1.catalog |> List.sort ~compare:Int.compare in
        printf
          "alice_ids=%s bob_ids=%s alice_cat=%s bob_cat=%s\n"
          (List.map alice_ids ~f:Int.to_string |> String.concat ~sep:",")
          (List.map bob_ids ~f:Int.to_string |> String.concat ~sep:",")
          (List.map alice_cat_keys ~f:Int.to_string |> String.concat ~sep:",")
          (List.map bob_cat_keys ~f:Int.to_string |> String.concat ~sep:",");
        Pipe.close w0;
        Pipe.close w1;
        return ()));
  [%expect {| alice_ids=1,2 bob_ids=1,2 alice_cat=1,2 bob_cat=1,2 |}]
;;

let%expect_test "regression H3: Undo after snapshot compaction + subsequent command reloads identically from disk" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_table_h3_" "" in
    let scryfall = Scryfall.create ~cache_dir:(Filename.concat data_dir "cache") () in
    let mgr1 = Room.Manager.create ~snapshot_interval:4 ~data_dir ~scryfall () in
    let%bind bot1 =
      Room.Manager.attach_local_seat mgr1 ~room:"undo-snap" ~name:"Alice" ~max_seats:2 ()
      >>| Or_error.ok_exn
    in
    let tok = Room.Local_seat.token bot1 in
    let latest = ref None in
    let reader_done =
      Pipe.iter (Room.Local_seat.updates bot1) ~f:(fun u ->
        latest := Some u;
        return ())
    in
    (* 5 commands -> triggers snapshot compaction at interval=4 (life: 40 -> 35) *)
    let%bind () =
      Deferred.List.iter (List.init 5 ~f:Fn.id) ~how:`Sequential ~f:(fun _ ->
        Room.Local_seat.send_command bot1 (Quadrille_table.Command.Adjust_life { seat = 0; delta = -1 })
        >>| Or_error.ok_exn)
    in
    (* Undo twice across the snapshot boundary (life: 35 -> 36 -> 37) *)
    let%bind () = Room.Local_seat.send_command bot1 Quadrille_table.Command.Undo >>| Or_error.ok_exn in
    let%bind () = Room.Local_seat.send_command bot1 Quadrille_table.Command.Undo >>| Or_error.ok_exn in
    (* Further command after Undo (life: 37 -> 34) *)
    let%bind () =
      Room.Local_seat.send_command bot1 (Quadrille_table.Command.Adjust_life { seat = 0; delta = -3 })
      >>| Or_error.ok_exn
    in
    Room.Local_seat.detach bot1;
    let%bind () = reader_done in
    let live_u = Option.value_exn !latest in
    let live_life = (List.nth_exn live_u.view.players 0).life in
    let live_ver = live_u.version in
    let%bind () = Room.Manager.flush_all mgr1 in
    (* The second Undo took a snapshot. The final life change is still in the journal. *)
    let%bind snapshot =
      Reader.file_contents (Filename.concat data_dir "rooms/undo-snap.snapshot.json")
    in
    let snapshot_log =
      Yojson.Safe.from_string snapshot
      |> Yojson.Safe.Util.member "log"
      |> Yojson.Safe.Util.to_list
      |> List.map ~f:Log_entry.t_of_yojson
    in
    [%test_eq: int list] [ 1; 2; 3; 4; 5; 6; 7 ] (List.map snapshot_log ~f:(fun e -> e.id));
    (* Reload in fresh Manager *)
    let mgr2 = Room.Manager.create ~snapshot_interval:4 ~data_dir ~scryfall () in
    let%bind bot2 =
      Room.Manager.attach_local_seat mgr2 ~room:"undo-snap" ~name:"Alice" ~token:tok ()
      >>| Or_error.ok_exn
    in
    let%bind reload_u =
      match%map Pipe.read (Room.Local_seat.updates bot2) with
      | `Ok u -> u
      | `Eof -> failwith "unexpected eof"
    in
    Room.Local_seat.detach bot2;
    [%test_eq: Visible_log_entry.t list]
      (List.map snapshot_log ~f:(fun e -> Log_entry.for_viewer e (Seat 0)) @ live_u.log)
      reload_u.log;
    [%test_eq: int] 8 (List.last_exn reload_u.log).id;
    let reload_life = (List.nth_exn reload_u.view.players 0).life in
    printf
      "undo_snap: live_life=%d reload_life=%d ver_match=%b\n"
      live_life
      reload_life
      (reload_u.version = live_ver);
    return ());
  [%expect {| undo_snap: live_life=34 reload_life=34 ver_match=true |}]
;;

let%expect_test "regression H4 server/WAL: Undo after Player_added preserves seat 1, allows commands, avoids seat-token collision, and replays cleanly" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_table_h4_" "" in
    let scryfall = Scryfall.create ~cache_dir:(Filename.concat data_dir "cache") () in
    let mgr1 = Room.Manager.create ~snapshot_interval:50 ~data_dir ~scryfall () in
    let%bind alice =
      Room.Manager.attach_local_seat mgr1 ~room:"join-undo" ~name:"Alice" ~max_seats:4 ()
      >>| Or_error.ok_exn
    in
    let%bind () =
      Room.Local_seat.send_command alice (Quadrille_table.Command.Adjust_life { seat = 0; delta = -5 })
      >>| Or_error.ok_exn
    in
    let%bind bob =
      Room.Manager.attach_local_seat mgr1 ~room:"join-undo" ~name:"Bob" ()
      >>| Or_error.ok_exn
    in
    let bob_tok = Room.Local_seat.token bob in
    let%bind () =
      Room.Local_seat.send_command alice Quadrille_table.Command.Undo >>| Or_error.ok_exn
    in
    (* Bob MUST still exist and be able to issue commands after Undo *)
    let%bind () =
      Room.Local_seat.send_command bob (Quadrille_table.Command.Adjust_life { seat = 1; delta = -2 })
      >>| Or_error.ok_exn
    in
    (* Carol MUST get seat 2, not collide with Bob's seat 1 *)
    let%bind carol =
      Room.Manager.attach_local_seat mgr1 ~room:"join-undo" ~name:"Carol" ()
      >>| Or_error.ok_exn
    in
    let carol_seat = Room.Local_seat.seat carol in
    Room.Local_seat.detach alice;
    Room.Local_seat.detach bob;
    Room.Local_seat.detach carol;
    let%bind () = Room.Manager.flush_all mgr1 in
    (* Reload in fresh Manager and verify Bob reconnects cleanly with his token and exact state *)
    let mgr2 = Room.Manager.create ~snapshot_interval:50 ~data_dir ~scryfall () in
    let%bind bob2 =
      Room.Manager.attach_local_seat mgr2 ~room:"join-undo" ~name:"Bob" ~token:bob_tok ()
      >>| Or_error.ok_exn
    in
    let%bind u =
      match%map Pipe.read (Room.Local_seat.updates bob2) with
      | `Ok u -> u
      | `Eof -> failwith "unexpected eof"
    in
    let bob2_seat = Room.Local_seat.seat bob2 in
    Room.Local_seat.detach bob2;
    printf
      "join_undo: carol_seat=%d players=%d alice_life=%d bob_seat=%d bob_life=%d\n"
      carol_seat
      (List.length u.view.players)
      (List.nth_exn u.view.players 0).life
      bob2_seat
      (List.nth_exn u.view.players 1).life;
    return ());
  [%expect {| join_undo: carol_seat=2 players=3 alice_life=40 bob_seat=1 bob_life=38 |}]
;;

let%expect_test "regression H5: concurrent Hello calls to a cold room on disk join the exact same room instance" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_table_h5_" "" in
    let send_client w (m : Protocol.Client_msg.t) =
      Pipe.write_without_pushback w (Protocol.encode_client_msg m)
    in
    let read_server r =
      match%map Pipe.read r with
      | `Eof -> failwith "unexpected EOF"
      | `Ok raw -> Protocol.decode_server_msg raw |> Or_error.ok_exn
    in
    (* Server #1 creates and persists "cold-race" with Alice, then shuts down *)
    let%bind server1 =
      Quadrille_table_server.start ~port:0 ~static_dir:"/nonexistent_static" ~data_dir ()
    in
    let ws_uri1 =
      Uri.of_string (sprintf "http://127.0.0.1:%d/ws" (Quadrille_table_server.listening_port server1))
    in
    let%bind _, ws_init = Cohttp_async_websocket.Client.create ~opcode:`Text ws_uri1 >>| Or_error.ok_exn in
    let r_init, w_init = Websocket.pipes ws_init in
    send_client w_init (Protocol.Client_msg.Hello { room = "cold-race"; name = "Alice"; token = None; max_seats = Some 2; as_spectator = None });
    let%bind alice_token =
      match%map read_server r_init with
      | Protocol.Server_msg.Welcome { viewer = Viewer.Seat 0; token = Some tok; _ } -> tok
      | _ -> failwith "expected welcome"
    in
    let%bind _ = read_server r_init in
    Pipe.close w_init;
    let%bind () = Quadrille_table_server.close server1 in
    (* Server #2 starts cold; two clients send Hello concurrently *)
    let%bind server2 =
      Quadrille_table_server.start ~port:0 ~static_dir:"/nonexistent_static" ~data_dir ()
    in
    let ws_uri2 =
      Uri.of_string (sprintf "http://127.0.0.1:%d/ws" (Quadrille_table_server.listening_port server2))
    in
    Monitor.protect
      ~finally:(fun () -> Quadrille_table_server.close server2)
      (fun () ->
        let%bind _, ws_a = Cohttp_async_websocket.Client.create ~opcode:`Text ws_uri2 >>| Or_error.ok_exn in
        let%bind _, ws_b = Cohttp_async_websocket.Client.create ~opcode:`Text ws_uri2 >>| Or_error.ok_exn in
        let r_a, w_a = Websocket.pipes ws_a in
        let r_b, w_b = Websocket.pipes ws_b in
        (* Fire both Hellos back-to-back before yielding *)
        send_client w_a (Protocol.Client_msg.Hello { room = "cold-race"; name = "Alice"; token = Some alice_token; max_seats = None; as_spectator = None });
        send_client w_b (Protocol.Client_msg.Hello { room = "cold-race"; name = "Bob"; token = None; max_seats = None; as_spectator = None });
        let%bind wa, wb = Deferred.both (read_server r_a) (read_server r_b) in
        let seat_a =
          match wa with
          | Protocol.Server_msg.Welcome { viewer = Viewer.Seat s; _ } -> s
          | _ -> failwith "expected Alice welcome"
        in
        let seat_b =
          match wb with
          | Protocol.Server_msg.Welcome { viewer = Viewer.Seat s; _ } -> s
          | _ -> failwith "expected Bob welcome"
        in
        (* Alice changes life to 27 -> Bob MUST receive live broadcast on the SAME room instance *)
        send_client w_a (Protocol.Client_msg.Command { seq = 1; command = Quadrille_table.Command.Set_life { seat = 0; life = 27 } });
        let rec wait_life r =
          match%bind read_server r with
          | Protocol.Server_msg.View { view; _ }
            when List.length view.players = 2 && (List.nth_exn view.players 0).life = 27 ->
            return true
          | _ -> wait_life r
        in
        let%bind bob_saw_27 = wait_life r_b in
        Pipe.close w_a;
        Pipe.close w_b;
        printf "cold_race: seat_a=%d seat_b=%d same_room_live=%b\n" seat_a seat_b bob_saw_27;
        return ()));
  [%expect {| cold_race: seat_a=0 seat_b=1 same_room_live=true |}]
;;

let%expect_test "regression H6: evicted room debounced snapshot timer does NOT overwrite reloaded room on disk" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_table_h6_" "" in
    let scryfall = Scryfall.create ~cache_dir:(Filename.concat data_dir "cache") () in
    (* max_rooms=1 forces eviction when joining a second room; 60ms debounce delay tests timer race *)
    let mgr1 =
      Room.Manager.create
        ~max_rooms:1
        ~snapshot_interval:40
        ~debounce_snapshot_delay:(Time_ns.Span.of_ms 60.)
        ~data_dir
        ~scryfall
        ()
    in
    let%bind seat_a1 =
      Room.Manager.attach_local_seat mgr1 ~room:"evict-room" ~name:"Alice" ~max_seats:2 ()
      >>| Or_error.ok_exn
    in
    let tok_a = Room.Local_seat.token seat_a1 in
    (* 22 events >= 20 threshold -> arms the 60ms debounced snapshot timer, below snapshot_interval=40 *)
    let%bind () =
      Deferred.List.iter (List.init 22 ~f:Fn.id) ~how:`Sequential ~f:(fun _ ->
        Room.Local_seat.send_command seat_a1 (Quadrille_table.Command.Adjust_life { seat = 0; delta = -1 })
        >>| Or_error.ok_exn)
    in
    Room.Local_seat.detach seat_a1;
    (* Join another room -> evicts "evict-room" from mgr1 while its 60ms debounce timer is pending *)
    let%bind seat_b =
      Room.Manager.attach_local_seat mgr1 ~room:"other-room" ~name:"Bob" ~max_seats:2 ()
      >>| Or_error.ok_exn
    in
    Room.Local_seat.detach seat_b;
    (* Re-join "evict-room" (reloads from disk into a fresh room instance) and set life = 99 *)
    let%bind seat_a2 =
      Room.Manager.attach_local_seat mgr1 ~room:"evict-room" ~name:"Alice" ~token:tok_a ()
      >>| Or_error.ok_exn
    in
    let%bind () =
      Room.Local_seat.send_command seat_a2 (Quadrille_table.Command.Set_life { seat = 0; life = 99 })
      >>| Or_error.ok_exn
    in
    (* Wait well past the old evicted room's 60ms debounce window *)
    let%bind () = Clock_ns.after (Time_ns.Span.of_ms 150.) in
    Room.Local_seat.detach seat_a2;
    let%bind () = Room.Manager.flush_all mgr1 in
    (* Reload in fresh Manager -> life MUST still be 99, never overwritten by stale evicted timer! *)
    let mgr2 = Room.Manager.create ~data_dir ~scryfall () in
    let%bind seat_a3 =
      Room.Manager.attach_local_seat mgr2 ~room:"evict-room" ~name:"Alice" ~token:tok_a ()
      >>| Or_error.ok_exn
    in
    let%bind u =
      match%map Pipe.read (Room.Local_seat.updates seat_a3) with
      | `Ok u -> u
      | `Eof -> failwith "unexpected eof"
    in
    Room.Local_seat.detach seat_a3;
    printf "after_evict_timer: life=%d\n" (List.nth_exn u.view.players 0).life;
    return ());
  [%expect {| after_evict_timer: life=99 |}]
;;

let%expect_test "regression R1-M1: flush_all keeps live connected rooms operational, persistent, and free of split-brain" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_table_r1m1_" "" in
    let scryfall = Scryfall.create ~cache_dir:(Filename.concat data_dir "cache") () in
    let mgr1 = Room.Manager.create ~snapshot_interval:50 ~data_dir ~scryfall () in
    let%bind alice =
      Room.Manager.attach_local_seat mgr1 ~room:"live-flush" ~name:"Alice" ~max_seats:2 ()
      >>| Or_error.ok_exn
    in
    let alice_tok = Room.Local_seat.token alice in
    let%bind () =
      Room.Local_seat.send_command alice (Quadrille_table.Command.Set_life { seat = 0; life = 35 })
      >>| Or_error.ok_exn
    in
    (* Mid-game flush_all while Alice is still connected! *)
    let%bind () = Room.Manager.flush_all mgr1 in
    (* Bob joins the same room after flush_all -> must join the SAME live room instance (seat 1) *)
    let%bind bob =
      Room.Manager.attach_local_seat mgr1 ~room:"live-flush" ~name:"Bob" ()
      >>| Or_error.ok_exn
    in
    let bob_seat = Room.Local_seat.seat bob in
    (* Alice executes another command AFTER flush_all -> must broadcast to Bob AND persist to disk! *)
    let%bind () =
      Room.Local_seat.send_command alice (Quadrille_table.Command.Set_life { seat = 0; life = 22 })
      >>| Or_error.ok_exn
    in
    let rec wait_bob_sees_22 () =
      match%bind Pipe.read (Room.Local_seat.updates bob) with
      | `Ok u when (List.nth_exn u.view.players 0).life = 22 -> return true
      | `Ok _ -> wait_bob_sees_22 ()
      | `Eof -> return false
    in
    let%bind bob_saw_live = wait_bob_sees_22 () in
    Room.Local_seat.detach alice;
    Room.Local_seat.detach bob;
    let%bind () = Room.Manager.flush_all mgr1 in
    (* Reload in fresh Manager -> Alice's post-flush command (life=22) AND Bob must both be persisted! *)
    let mgr2 = Room.Manager.create ~snapshot_interval:50 ~data_dir ~scryfall () in
    let%bind alice2 =
      Room.Manager.attach_local_seat mgr2 ~room:"live-flush" ~name:"Alice" ~token:alice_tok ()
      >>| Or_error.ok_exn
    in
    let%bind u =
      match%map Pipe.read (Room.Local_seat.updates alice2) with
      | `Ok u -> u
      | `Eof -> failwith "unexpected eof"
    in
    Room.Local_seat.detach alice2;
    printf
      "flush_live: bob_seat=%d bob_saw_live=%b reloaded_players=%d reloaded_alice_life=%d\n"
      bob_seat
      bob_saw_live
      (List.length u.view.players)
      (List.nth_exn u.view.players 0).life;
    return ());
  [%expect {| flush_live: bob_seat=1 bob_saw_live=true reloaded_players=2 reloaded_alice_life=22 |}]
;;

let%expect_test "regression R1-M3: corrupt snapshot quarantines both snapshot.json and stale events.jsonl without replaying stale WAL" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_table_r1m3_" "" in
    let scryfall = Scryfall.create ~cache_dir:(Filename.concat data_dir "cache") () in
    let mgr1 = Room.Manager.create ~snapshot_interval:50 ~data_dir ~scryfall () in
    let%bind seat0 =
      Room.Manager.attach_local_seat mgr1 ~room:"corrupt-wal" ~name:"OldAlice" ~max_seats:2 ()
      >>| Or_error.ok_exn
    in
    let%bind () =
      Room.Local_seat.send_command seat0 (Quadrille_table.Command.Set_life { seat = 0; life = 11 })
      >>| Or_error.ok_exn
    in
    Room.Local_seat.detach seat0;
    let%bind () = Room.Manager.flush_all mgr1 in
    let rooms_dir = Filename.concat data_dir "rooms" in
    let snap_path = Filename.concat rooms_dir "corrupt-wal.snapshot.json" in
    let events_path = Filename.concat rooms_dir "corrupt-wal.events.jsonl" in
    (* Corrupt snapshot.json while leaving non-empty stale events.jsonl intact *)
    let%bind () = Writer.save snap_path ~contents:"{ not valid json" in
    let%bind events_before = Sys.file_exists events_path in
    (* Fresh manager loads "corrupt-wal": must quarantine BOTH files and start a clean fresh room *)
    let mgr2 = Room.Manager.create ~snapshot_interval:50 ~data_dir ~scryfall () in
    let%bind fresh =
      Room.Manager.attach_local_seat mgr2 ~room:"corrupt-wal" ~name:"NewAlice" ~max_seats:2 ()
      >>| Or_error.ok_exn
    in
    let%bind u =
      match%map Pipe.read (Room.Local_seat.updates fresh) with
      | `Ok u -> u
      | `Eof -> failwith "unexpected eof"
    in
    Room.Local_seat.detach fresh;
    let%bind () = Room.Manager.flush_all mgr2 in
    let%bind snap_corrupt = Sys.file_exists (snap_path ^ ".corrupt") in
    let%bind events_corrupt = Sys.file_exists (events_path ^ ".corrupt") in
    let p0 = List.nth_exn u.view.players 0 in
    printf
      "corrupt_quarantine: had_wal=%b snap_q=%b wal_q=%b fresh_name=%s fresh_life=%d players=%d\n"
      (Poly.equal events_before `Yes)
      (Poly.equal snap_corrupt `Yes)
      (Poly.equal events_corrupt `Yes)
      p0.name
      p0.life
      (List.length u.view.players);
    return ());
  [%expect
    {| corrupt_quarantine: had_wal=true snap_q=true wal_q=true fresh_name=NewAlice fresh_life=40 players=1 |}]
;;

let%expect_test "regression R2-L2: orphaned events.jsonl without snapshot.json is quarantined cleanly" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_table_r2l2_" "" in
    let scryfall = Scryfall.create ~cache_dir:(Filename.concat data_dir "cache") () in
    let rooms_dir = Filename.concat data_dir "rooms" in
    Core_unix.mkdir_p rooms_dir;
    let orphan_wal = Filename.concat rooms_dir "orphan-wal.events.jsonl" in
    let%bind () = Writer.save orphan_wal ~contents:"{\"seq\":1,\"payload\":[\"Player_added\",{\"seat\":0,\"name\":\"Ghost\",\"token\":\"tok\"}]}\n" in
    let mgr = Room.Manager.create ~snapshot_interval:50 ~data_dir ~scryfall () in
    let%bind seat0 =
      Room.Manager.attach_local_seat mgr ~room:"orphan-wal" ~name:"FreshAlice" ~max_seats:2 ()
      >>| Or_error.ok_exn
    in
    let%bind u =
      match%map Pipe.read (Room.Local_seat.updates seat0) with
      | `Ok u -> u
      | `Eof -> failwith "unexpected eof"
    in
    Room.Local_seat.detach seat0;
    let%bind () = Room.Manager.flush_all mgr in
    let%bind wal_corrupt = Sys.file_exists (orphan_wal ^ ".corrupt") in
    let p0 = List.nth_exn u.view.players 0 in
    printf
      "orphan_wal: quarantined=%b name=%s players=%d\n"
      (Poly.equal wal_corrupt `Yes)
      p0.name
      (List.length u.view.players);
    return ());
  [%expect {| orphan_wal: quarantined=true name=FreshAlice players=1 |}]
;;

let%expect_test "Import_deck returns Deck_bracket_summary badge payload over WebSocket" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    Log.Global.set_output [];
    let data_dir = Filename_unix.temp_dir "quadrille_table_bracket_" "" in
    let fixture_resolver names =
      let map =
        List.fold names ~init:String.Map.empty ~f:(fun acc name ->
          if String.is_prefix name ~prefix:"Unknown "
          then acc
          else (
            let is_land =
              String.equal name "Island"
              || String.equal name "Swamp"
              || String.equal name "Command Tower"
            in
            let is_mdfc = String.is_substring name ~substring:" // " in
            let type_line =
              if is_mdfc
              then "Sorcery // Land"
              else if is_land
              then "Basic Land"
              else "Spell"
            in
            let mana_cost = if is_mdfc then "{2}{G} // " else "" in
            let cmc =
              if is_land
              then 0
              else if is_mdfc || String.equal name "Rhystic Study"
              then 3
              else 2
            in
            let card =
              Card_ref.simple ~type_line ~mana_cost ~cmc ~is_land name
            in
            let lower = String.lowercase (String.strip name) in
            Map.set acc ~key:lower ~data:card))
      in
      return (map, [])
    in
    let%bind server =
      Quadrille_table_server.start
        ~port:0
        ~static_dir:"/nonexistent_static"
        ~data_dir
        ~scryfall_resolver:fixture_resolver
        ()
    in
    let port = Quadrille_table_server.listening_port server in
    let uri = Uri.of_string (sprintf "http://127.0.0.1:%d/ws" port) in
    let%bind _, ws =
      Cohttp_async_websocket.Client.create ~opcode:`Text uri >>| Or_error.ok_exn
    in
    let r, w = Websocket.pipes ws in
    let send msg = Pipe.write_without_pushback w (Protocol.encode_client_msg msg) in
    let next_msg () =
      match%bind Pipe.read r with
      | `Eof -> failwith "unexpected eof"
      | `Ok raw ->
        (match Protocol.decode_server_msg raw with
         | Ok msg -> return msg
         | Error err -> Error.raise err)
    in
    send
      (Protocol.Client_msg.Hello
         { room = "bracket-room"
         ; name = "Alice"
         ; token = None
         ; max_seats = Some 2
         ; as_spectator = None
         });
    let%bind () =
      let rec wait_welcome () =
        match%bind next_msg () with
        | Protocol.Server_msg.Welcome _ -> return ()
        | _ -> wait_welcome ()
      in
      wait_welcome ()
    in
    let decklist_text =
      "Commander:\n\
       1 Talion, the Kindly Lord\n\n\
       Deck:\n\
       1 Rhystic Study\n\
       1 Demonic Tutor\n\
       1 Thassa's Oracle\n\
       1 Demonic Consultation\n\
       48 Island\n\
       47 Swamp\n"
    in
    send
      (Protocol.Client_msg.Import_deck
         { seq = 1; decklist_text; shuffle_and_draw_opening = true });
    let rec wait_import () =
      match%bind next_msg () with
      | Protocol.Server_msg.Import_result { imported_cards; bracket; _ } ->
        return (imported_cards, bracket)
      | _ -> wait_import ()
    in
    let%bind imported_cards, bracket_opt = wait_import () in
    let bracket = Option.value_exn bracket_opt in
    (* Verify JSON round-trip of Deck_bracket_summary and backwards-compat decode without bracket *)
    let rt =
      Protocol.Deck_bracket_summary.yojson_of_t bracket
      |> Protocol.Deck_bracket_summary.t_of_yojson
    in
    assert (Protocol.Deck_bracket_summary.equal bracket rt);
    let legacy_decoded =
      Protocol.decode_server_msg
        {|["Import_result",{"seq":7,"imported_cards":100,"warnings":[]}]|}
      |> Or_error.ok_exn
    in
    let legacy_ok =
      match legacy_decoded with
      | Protocol.Server_msg.Import_result
          { seq = 7
          ; imported_cards = 100
          ; warnings = []
          ; bracket = None
          ; coverage = None
          } -> true
      | _ -> false
    in
    (* Also verify MDFC spell//land and unresolved placeholders don't corrupt classification *)
    let mdfc_deck =
      "Commander:\n\
       1 Unknown Homebrew Commander\n\n\
       Deck:\n\
       1 Custom MDFC Recovery // Custom MDFC Land\n\
       1 Unknown Placeholder Card\n\
       48 Island\n\
       49 Swamp\n"
    in
    send
      (Protocol.Client_msg.Import_deck
         { seq = 2; decklist_text = mdfc_deck; shuffle_and_draw_opening = false });
    let%bind mdfc_cards, mdfc_bracket_opt = wait_import () in
    let mdfc_bracket = Option.value_exn mdfc_bracket_opt in
    printf
      "import_bracket: cards=%d est=%d (%s) min=%d gc=%s combos=%d legacy_ok=%b mdfc_cards=%d mdfc_est=%d\n"
      imported_cards
      bracket.estimated_bracket
      bracket.tier_name
      bracket.minimum_bracket
      (String.concat bracket.game_changers ~sep:",")
      (List.length bracket.two_card_combos)
      legacy_ok
      mdfc_cards
      mdfc_bracket.estimated_bracket;
    let%bind () = Quadrille_table_server.close server in
    return ());
  [%expect
    {| import_bracket: cards=100 est=4 (High-Power) min=4 gc=Rhystic Study,Demonic Tutor,Thassa's Oracle,Demonic Consultation combos=1 legacy_ok=true mdfc_cards=100 mdfc_est=1 |}]
;;

let%expect_test "static asset Content-Type covers PWA manifest and icons" =
  List.iter
    [ "dist/index.html"
    ; "dist/manifest.webmanifest"
    ; "dist/icons/icon.svg"
    ; "dist/icons/apple-touch-icon.png"
    ; "dist/assets/index-abc123.js"
    ; "dist/assets/index-abc123.css"
    ; "dist/unknown.bin"
    ]
    ~f:(fun path ->
      printf "%s -> %s\n" path (Quadrille_table_server.content_type_for_path path));
  [%expect
    {|
    dist/index.html -> text/html; charset=utf-8
    dist/manifest.webmanifest -> application/manifest+json; charset=utf-8
    dist/icons/icon.svg -> image/svg+xml
    dist/icons/apple-touch-icon.png -> image/png
    dist/assets/index-abc123.js -> application/javascript; charset=utf-8
    dist/assets/index-abc123.css -> text/css; charset=utf-8
    dist/unknown.bin -> application/octet-stream
    |}]
;;

let%expect_test "static caching follows the served file, including SPA fallbacks" =
  Async.Thread_safe.block_on_async_exn (fun () ->
    let open Async in
    let data_dir = Filename_unix.temp_dir "quadrille_static_" "" in
    let static_dir = Filename.concat data_dir "dist" in
    Core_unix.mkdir_p (Filename.concat static_dir "assets");
    Core_unix.mkdir_p (Filename.concat static_dir "icons");
    let%bind () =
      Deferred.List.iter
        [ "index.html", "shell"
        ; "manifest.webmanifest", "manifest"
        ; ".env", "private"
        ; "assets/private.json", "private"
        ; "assets/react-vendor-CAH2-Xdv.js", "vendor"
        ; "assets/index-CPKlt_Wa.css", "styles"
        ; "assets/plain.js", "plain"
        ; "icons/icon-12345678.png", "icon"
        ]
        ~how:`Sequential
        ~f:(fun (path, contents) -> Writer.save (Filename.concat static_dir path) ~contents)
    in
    Core_unix.symlink
      ~target:(Filename.concat static_dir ".env")
      ~link_name:(Filename.concat static_dir "assets/linked.js");
    let%bind server = Quadrille_table_server.start ~port:0 ~static_dir ~data_dir () in
    let port = Quadrille_table_server.listening_port server in
    Monitor.protect
      ~finally:(fun () -> Quadrille_table_server.close server)
      (fun () ->
        Deferred.List.iter
          [ "/"
          ; "/index.html"
          ; "/room/example"
          ; "/manifest.webmanifest"
          ; "/.env"
          ; "/assets/private.json"
          ; "/assets/linked.js"
          ; "/assets/react-vendor-CAH2-Xdv.js"
          ; "/assets/index-CPKlt_Wa.css"
          ; "/assets/plain.js"
          ; "/assets/missing-12345678.js"
          ; "/icons/icon-12345678.png"
          ]
          ~how:`Sequential
          ~f:(fun path ->
            let uri = Uri.of_string (sprintf "http://127.0.0.1:%d%s" port path) in
            let%bind response, body = Cohttp_async.Client.get uri in
            let%map body = Cohttp_async.Body.to_string body in
            let headers = Cohttp.Response.headers response in
            let csp = Cohttp.Header.get headers "content-security-policy" |> Option.value_exn in
            assert (String.is_substring csp ~substring:"script-src 'self'");
            assert (String.is_substring csp ~substring:"frame-ancestors 'none'");
            assert (Poly.equal (Cohttp.Header.get headers "referrer-policy") (Some "no-referrer"));
            let cache = Cohttp.Header.get headers "cache-control" |> Option.value_exn in
            printf "%s -> %s (%s)\n" path body cache)));
  [%expect
    {|
    / -> shell (no-cache)
    /index.html -> shell (no-cache)
    /room/example -> shell (no-cache)
    /manifest.webmanifest -> manifest (no-cache)
    /.env -> shell (no-cache)
    /assets/private.json -> shell (no-cache)
    /assets/linked.js -> shell (no-cache)
    /assets/react-vendor-CAH2-Xdv.js -> vendor (public, max-age=31536000, immutable)
    /assets/index-CPKlt_Wa.css -> styles (public, max-age=31536000, immutable)
    /assets/plain.js -> plain (no-cache)
    /assets/missing-12345678.js -> shell (no-cache)
    /icons/icon-12345678.png -> icon (no-cache)
    |}]
;;

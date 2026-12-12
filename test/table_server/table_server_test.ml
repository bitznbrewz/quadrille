open! Core
open Quadrille_table
open Quadrille_table_server

let%expect_test "server WebSocket lifecycle: two seats + spectator, hidden info, deck import, token reconnect, restart persistence" =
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
    let rec read_until_view reader ~min_version =
      match%bind read_server reader with
      | Protocol.Server_msg.View { version; view; log; can_undo }
        when version >= min_version -> return (version, can_undo, view, log)
      | _ -> read_until_view reader ~min_version
    in
    let rec read_until_import_result reader =
      match%bind read_server reader with
      | Protocol.Server_msg.Import_result { imported_cards; warnings; _ } ->
        return (imported_cards, warnings)
      | _ -> read_until_import_result reader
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
    let%bind _ = read_until_view r_a ~min_version:1 in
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
    let%bind _ = read_until_view r_b ~min_version:1 in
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
    let%bind v_init, _, _, _ = read_until_view r_s ~min_version:1 in
    printf "joined: bob_seat=%d spectator=%s\n"
      bob_seat
      (Sexp.to_string (Viewer.sexp_of_t spec_viewer));
    (* 2. Alice imports a deck with 1 commander, 2 resolved cards, 1 unresolvable plain-text card *)
    let deck_text =
      "Commander:\n1 Aesi, Tyrant of Gyre Strait\nDeck:\n1 Sol Ring\n1 Forest\n1 Mystery Homebrew Card\n"
    in
    send_client
      w_a
      (Protocol.Client_msg.Import_deck
         { seq = 1; decklist_text = deck_text; shuffle_and_draw_opening = false });
    let%bind imported_cards, import_warnings = read_until_import_result r_a in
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
    let%bind _, _, view_a, log_a = read_until_view r_a ~min_version:target_ver in
    let%bind _, _, view_b, log_b = read_until_view r_b ~min_version:target_ver in
    let%bind _, _, view_s, log_s = read_until_view r_s ~min_version:target_ver in
    let alice_in_a = List.nth_exn view_a.players 0 in
    let alice_in_b = List.nth_exn view_b.players 0 in
    let alice_in_s = List.nth_exn view_s.players 0 in
    let drawn_card_name =
      (List.hd_exn alice_in_a.hand).card
      |> Option.value_exn
      |> fun (c : Card_ref.t) -> c.name
    in
    let bob_json = View.yojson_of_t view_b |> Yojson.Safe.to_string in
    let spec_json = View.yojson_of_t view_s |> Yojson.Safe.to_string in
    let alice_log_has_name =
      List.exists log_a ~f:(fun e -> String.is_substring e.text ~substring:drawn_card_name)
    in
    let bob_log_has_name =
      List.exists log_b ~f:(fun e -> String.is_substring e.text ~substring:drawn_card_name)
    in
    let spec_log_has_name =
      List.exists log_s ~f:(fun e -> String.is_substring e.text ~substring:drawn_card_name)
    in
    printf
      "after_draw: alice_hand=%d bob_sees_hand=%d bob_sees_count=%d spec_sees_hand=%d\n"
      (List.length alice_in_a.hand)
      (List.length alice_in_b.hand)
      alice_in_b.hand_count
      (List.length alice_in_s.hand);
    printf
      "hidden_isolation: bob_view_leaks=%b spec_view_leaks=%b alice_log_has=%b bob_log_has=%b spec_log_has=%b\n"
      (String.is_substring bob_json ~substring:drawn_card_name)
      (String.is_substring spec_json ~substring:drawn_card_name)
      alice_log_has_name
      bob_log_has_name
      spec_log_has_name;
    (* 4. Alice disconnects and reconnects with her token *)
    Pipe.close w_a;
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
    let%bind _, _, view_a2, _ = read_until_view r_a2 ~min_version:target_ver in
    let alice_life_reconnected = (List.nth_exn view_a2.players 0).life in
    printf "reconnected: viewer=%s life=%d hand=%d\n"
      (Sexp.to_string (Viewer.sexp_of_t reconnected_viewer))
      alice_life_reconnected
      (List.length (List.nth_exn view_a2.players 0).hand);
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
        let%bind ver3, can_undo3, view_a3, _ = read_until_view r_a3 ~min_version:target_ver in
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
    joined: bob_seat=1 spectator=Spectator
    import: cards=4 warnings=1
    after_draw: alice_hand=1 bob_sees_hand=0 bob_sees_count=1 spec_sees_hand=0
    hidden_isolation: bob_view_leaks=false spec_view_leaks=false alice_log_has=true bob_log_has=false spec_log_has=false
    reconnected: viewer=(Seat 0) life=37 hand=1
    after_restart: viewer=(Seat 0) ver_ge=true can_undo=true life=37 hand=1 cmd=1
    |}]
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
        (* Bob sets auto-pass Until_end_of_turn -> Bob passes -> Alice passes 3 times to resolve all 3 items, then passes through end of turn into Bob's turn 2! *)
        send_client w1 (Protocol.Client_msg.Command { seq = 5; command = Quadrille_table.Command.Set_auto_pass { mode = Auto_pass.Until_end_of_turn } });
        let%bind _ = wait_view r0 ~pred:(fun v -> Option.equal Int.equal v.priority (Some 0)) in
        (* Resolve placeholder, Bolt, and Sol Ring via Alice passing priority *)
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

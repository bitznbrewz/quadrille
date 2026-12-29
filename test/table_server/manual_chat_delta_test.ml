open! Core
open Async
open Quadrille_table
open Quadrille_table_server

let send (_, writer) msg =
  Pipe.write_without_pushback writer (Protocol.encode_client_msg msg)
;;

let read reader =
  match%map Clock_ns.with_timeout (Time_ns.Span.of_sec 5.) (Pipe.read reader) with
  | `Result (`Ok msg) -> msg
  | `Result `Eof -> failwith "Unexpected EOF"
  | `Timeout -> failwith "Timed out waiting for table update"
;;

let rec next ((reader, _) as socket) =
  let%bind raw = read reader in
  match Protocol.decode_server_msg raw |> Or_error.ok_exn with
  | Protocol.Server_msg.Bots _ | Rules_state _ -> next socket
  | msg -> return msg
;;

let view ?(initial = false) ?ack socket =
  match%map next socket with
  | Protocol.Server_msg.View
      { version; view; ack_seq; catalog_reset; card_catalog; log_reset; log; events; _ }
    ->
    assert (Option.equal Int.equal ack ack_seq);
    assert (Bool.equal catalog_reset initial && Bool.equal log_reset initial);
    if initial then assert (List.is_empty events);
    version, view, card_catalog, log
  | _ -> failwith "Expected a full View"
;;

let hello ?token socket viewer =
  send
    socket
    (Hello
       { room = "chat"
       ; name = "Alice"
       ; token
       ; max_seats = Some 4
       ; as_spectator = Some (Viewer.equal viewer Spectator)
       });
  match%bind next socket with
  | Protocol.Server_msg.Welcome w ->
    assert (Viewer.equal viewer w.viewer);
    let%map init = view ~initial:true socket in
    w.token, init
  | _ -> failwith "Expected Welcome"
;;

let command client seq command = send client (Command { seq; command })

let%test_unit "opted-in manual chat matches the legacy View, including after a viewer \
               change"
  =
  Thread_safe.block_on_async_exn (fun () ->
    let data_dir = Filename_unix.temp_dir "quadrille_chat_" "" in
    let%bind server = start ~port:0 ~static_dir:"/nonexistent" ~data_dir ~presets:[] () in
    let connect query =
      let uri =
        Uri.of_string (sprintf "http://127.0.0.1:%d/ws%s" (listening_port server) query)
      in
      let%map _, ws =
        Cohttp_async_websocket.Client.create ~opcode:`Text uri >>| Or_error.ok_exn
      in
      Websocket.pipes ws
    in
    let%bind owner = connect "?manual_chat_delta=1" in
    let%bind legacy = connect "" in
    let%bind watcher = connect "?manual_chat_delta=1" in
    let%bind ambiguous = connect "?manual_chat_delta=1&manual_chat_delta=0" in
    Monitor.protect
      ~finally:(fun () ->
        List.iter [ owner; legacy; watcher; ambiguous ] ~f:(fun (_, w) -> Pipe.close w);
        close server)
      (fun () ->
        let%bind token, (version, base, _, _) = hello owner (Seat 0) in
        (* Same seat, separate connections. Acks belong to just one socket. *)
        let%bind _ = hello ?token legacy (Seat 0) in
        let%bind _ = hello watcher Spectator in
        let expect_chat ?ack ?legacy_ack ~can_undo ~base ~version message =
          match%bind next legacy with
          | Protocol.Server_msg.View old ->
            assert (old.version = version + 1 && Bool.equal old.can_undo can_undo);
            assert (Option.equal Int.equal old.ack_seq legacy_ack);
            assert (
              (not old.catalog_reset)
              && (not old.log_reset)
              && List.is_empty old.card_catalog);
            assert (View.equal base old.view);
            assert (
              List.length old.log = 1 && Log_kind.equal (List.hd_exn old.log).kind Chat);
            assert (
              [%equal: Table_event.t list]
                old.events
                [ Chat_posted { seat = 0; message } ]);
            let check client ack_seq =
              let%map msg = next client in
              let expected =
                Protocol.Server_msg.Manual_chat_delta
                  { version = old.version
                  ; can_undo
                  ; ack_seq
                  ; log = old.log
                  ; events = old.events
                  }
              in
              assert (Protocol.Server_msg.equal msg expected)
            in
            let%bind () = check owner ack in
            check watcher None
          | _ -> failwith "Legacy client must receive View"
        in
        command watcher 1 (Chat { message = "spectators cannot chat" });
        command owner 1 (Chat { message = "   " });
        let%bind () =
          Deferred.List.iter [ watcher; owner ] ~how:`Sequential ~f:(fun c ->
            match%map next c with
            | Error { seq = Some 1; _ } -> ()
            | _ -> failwith "Invalid commands should return a correlated error")
        in
        command owner 2 (Chat { message = "  Hi!  " });
        let%bind () = expect_chat ~ack:2 ~can_undo:false ~base ~version "Hi!" in
        let full seq message =
          send owner message;
          let%bind ((version, board, _, _) as own) = view ~ack:seq owner in
          let%bind peer_version, peer, _, _ = view legacy in
          assert (version = peer_version && View.equal board peer);
          let%map spec = view watcher in
          own, spec
        in
        let apply seq command = full seq (Command { seq; command }) in
        let%bind _ =
          apply
            3
            (Load_deck
               { commanders = []
               ; mainboard = List.init 2 ~f:(fun _ -> Card_ref.simple "Hidden card")
               ; shuffle_and_draw_opening = false
               })
        in
        let%bind (_, drawn, cards, _), (_, hidden, hidden_cards, _) =
          apply 4 (Draw { seat = 0; count = 1 })
        in
        let hand (v : View.t) = (List.hd_exn v.players).hand in
        let card = List.hd_exn (hand drawn) in
        assert (
          List.length cards = 1
          && List.is_empty hidden_cards
          && List.is_empty (hand hidden));
        let%bind (version, base, _, _), (_, spec, _, _) =
          apply 5 (Look_top_library { count = 1 })
        in
        assert (Option.is_some base.library_view && Option.is_none spec.library_view);
        command legacy 6 (Chat { message = "Private peek still open" });
        let%bind () =
          expect_chat
            ~legacy_ack:6
            ~can_undo:true
            ~base
            ~version
            "Private peek still open"
        in
        command owner 7 (Chat { message = "Again" });
        let%bind () =
          expect_chat ~ack:7 ~can_undo:true ~base ~version:(version + 1) "Again"
        in
        (* Repeated Hello must discard the owner's private catalog and log. *)
        let%bind _, (_, watch, catalog, log) = hello ?token owner Spectator in
        assert (View.equal watch spec && List.is_empty catalog);
        assert (
          not
            (List.exists log ~f:(fun e ->
               String.is_substring e.text ~substring:"Hidden card")));
        command legacy 8 (Chat { message = "Watching" });
        let%bind () =
          expect_chat ~legacy_ack:8 ~can_undo:true ~base ~version:(version + 2) "Watching"
        in
        let%bind _, (_, rejoined, catalog, _) = hello ?token owner (Seat 0) in
        assert (View.equal rejoined base && List.length catalog = 1);
        let%bind (_, _, known, _), (_, _, newly_visible, _) =
          apply
            9
            (Move_object
               { object_id = card.id
               ; destination = Battlefield { seat = 0; position = None }
               ; face_down = None
               })
        in
        assert (List.is_empty known && List.length newly_visible = 1);
        let%bind _ = apply 10 Undo in
        let%bind _ = full 11 (Set_rules_mode { seq = 11; mode = Rules_enforced }) in
        let%bind _ = apply 12 (Chat { message = "Rules lobby" }) in
        let%bind (version, base, _, _), _ =
          full 13 (Set_rules_mode { seq = 13; mode = Manual })
        in
        let%bind _ = hello ambiguous Spectator in
        command owner 14 (Chat { message = "Back" });
        let%bind () = expect_chat ~ack:14 ~can_undo:true ~base ~version "Back" in
        let%map _ = view ambiguous in
        ()))
;;

let%test_unit "local chat keeps hydrated updates and bounds a stalled websocket" =
  Thread_safe.block_on_async_exn (fun () ->
    let data_dir = Filename_unix.temp_dir "quadrille_chat_queue_" "" in
    let scryfall = Scryfall.create ~cache_dir:data_dir () in
    let mgr = Room.Manager.create ~data_dir ~scryfall ~presets:[] () in
    let%bind local =
      Room.Manager.attach_local_seat mgr ~room:"chat" ~name:"Local" () >>| Or_error.ok_exn
    in
    let updates = Room.Local_seat.updates local in
    let reader, client_writer = Pipe.create () in
    let client_reader, writer = Pipe.create () in
    let socket = client_reader, client_writer in
    let finished =
      Room.Manager.handle_connection ~manual_chat_delta:true mgr ~reader ~writer
    in
    Monitor.protect
      ~finally:(fun () ->
        Pipe.close client_writer;
        Pipe.close_read client_reader;
        Room.Local_seat.detach local;
        let%bind () = finished in
        Room.Manager.flush_all mgr)
      (fun () ->
        let%bind _ = read updates in
        let apply cmd =
          let%bind () = Room.Local_seat.send_command local cmd >>| Or_error.ok_exn in
          read updates
        in
        let%bind _ =
          apply
            (Load_deck
               { commanders = []
               ; mainboard = [ Card_ref.simple "Local hand" ]
               ; shuffle_and_draw_opening = false
               })
        in
        let%bind before = apply (Draw { seat = 0; count = 1 }) in
        assert (Option.is_some (List.hd_exn (List.hd_exn before.view.players).hand).card);
        let%bind _, (version, _, _, _) = hello socket Spectator in
        (* Drain the initial Bots and Rules_state before stalling the reader. *)
        send socket (Ping { ts = 42 });
        let%bind pong = next socket in
        assert (Protocol.Server_msg.equal pong (Pong { ts = 42 }));
        let limit = Room.Manager.max_outbound_queue in
        let%bind () =
          Deferred.List.iter
            (List.range 1 (limit + 3))
            ~how:`Sequential
            ~f:(fun i ->
              let message = Int.to_string i in
              let%map update = apply (Chat { message }) in
              assert (View.equal before.view update.view && update.version = version + i);
              assert (
                [%equal: Table_event.t list]
                  update.events
                  [ Chat_posted { seat = 0; message } ]);
              assert (Pipe.length writer = Int.min i limit);
              assert (Bool.equal (Pipe.is_closed writer) (i > limit)))
        in
        Deferred.List.iter
          (List.range 1 (limit + 1))
          ~how:`Sequential
          ~f:(fun i ->
            match%map next socket with
            | Manual_chat_delta { version = v; ack_seq = None; _ } ->
              assert (v = version + i)
            | _ -> failwith "Expected a compact unacknowledged update")))
;;

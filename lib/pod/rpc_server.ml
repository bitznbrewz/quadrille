open! Core
open Async
open Quadrille_protocol
open Quadrille_rules

type remote_seat_slot =
  { writer : Rpc_protocol.Server_message.t Pipe.Writer.t
  ; pending_decisions : Action.t Ivar.t Ids.Decision_id.Table.t
  ; pending_speeches : Seat_agent.Speak_result.t Ivar.t Ids.Talk_window_id.Table.t
  }

let remote_slot_to_seat_agent ~agent_name (slot : remote_seat_slot) : Seat_agent.t =
  let send msg =
    if not (Pipe.is_closed slot.writer)
    then Pipe.write_without_pushback slot.writer msg
  in
  let on_seat_assigned ~game_id ~seat ~deck_name ~deck_primer =
    send (Seat_assigned { game_id; seat; deck_name; deck_primer });
    return ()
  in
  let decide ~decision_id ~tier ~view ~prompt ~retry_error =
    let t0 = Time_ns.now () in
    (* A new decision request strictly supersedes any earlier timed-out decision for
       this seat, so drop stale pending Ivars immediately. *)
    Hashtbl.clear slot.pending_decisions;
    let ivar = Ivar.create () in
    Hashtbl.set slot.pending_decisions ~key:decision_id ~data:ivar;
    send (Decision_request { decision_id; tier; view; prompt; retry_error });
    let%map action = Ivar.read ivar in
    let latency_ms = Time_ns.diff (Time_ns.now ()) t0 |> Time_ns.Span.to_ms in
    let meta : Seat_agent.Decision_meta.t =
      { source = Llm
      ; finish_reason = None
      ; latency_ms
      ; prompt_tokens = 0
      ; cached_tokens = 0
      ; completion_tokens = 0
      ; reasoning_tokens = 0
      ; queued_plan = []
      }
    in
    action, meta
  in
  let speak ~window_id ~trigger ~view ~max_chars =
    Hashtbl.clear slot.pending_speeches;
    let ivar = Ivar.create () in
    Hashtbl.set slot.pending_speeches ~key:window_id ~data:ivar;
    send (Talk_request { window_id; trigger; view; max_chars });
    Ivar.read ivar
  in
  let on_deal_agreed ~deal = send (Deal_agreed { deal }) in
  let on_deal_status_changed ~deal ~culprit ~reason =
    send (Deal_status_changed { deal; culprit; reason })
  in
  let on_game_over ~game_id ~outcome =
    Hashtbl.clear slot.pending_decisions;
    Hashtbl.clear slot.pending_speeches;
    send (Game_over { game_id; outcome });
    Pipe.close slot.writer;
    return ()
  in
  { name = agent_name
  ; on_seat_assigned
  ; decide
  ; speak
  ; on_deal_agreed
  ; on_deal_status_changed
  ; on_game_over
  }
;;

module Running_server = struct
  type t =
    { rpc_server : (Socket.Address.Inet.t, int) Tcp.Server.t
    ; json_server : (Socket.Address.Inet.t, int) Tcp.Server.t
    ; match_result : (Match_runner.Match_result.t, string) Result.t Deferred.t
    }

  let rpc_port t = Tcp.Server.listening_on t.rpc_server
  let json_port t = Tcp.Server.listening_on t.json_server
  let wait_for_match_result t = t.match_result

  let close t =
    let%bind () = Tcp.Server.close t.rpc_server in
    Tcp.Server.close t.json_server
  ;;
end

let where_to_listen ~bind_host ~port =
  let bind_addr =
    match String.strip bind_host |> String.lowercase with
    | "" | "127.0.0.1" | "localhost" -> Tcp.Bind_to_address.Localhost
    | "0.0.0.0" | "*" | "::" -> Tcp.Bind_to_address.All_addresses
    | addr -> Tcp.Bind_to_address.Address (Unix.Inet_addr.of_string addr)
  in
  let bind_port =
    if port = 0
    then Tcp.Bind_to_port.On_port_chosen_by_os
    else Tcp.Bind_to_port.On_port port
  in
  Tcp.Where_to_listen.bind_to bind_addr bind_port
;;

let start_single_match_server
      ~game_id
      ~seed
      ?(bind_host = "127.0.0.1")
      ?(rpc_port = 0)
      ?(json_port = 0)
      ?(expected_remote_seats = 4)
      ?(allowed_remote_seats = Seat.all)
      ?(max_turns = 25)
      ?(enable_talk = true)
      ?(engine = Match_runner.Engine_kind.Cr_engine)
      ?(decision_timeout = Time_ns.Span.of_sec 45.0)
      ?(rules_index = Rules_lookup.default ())
      ~decks
      ?(fallback_agents = [])
      ()
  =
  let allowed_seats =
    List.dedup_and_sort allowed_remote_seats ~compare:Seat.compare
  in
  let expected_remote_seats =
    Int.clamp_exn expected_remote_seats ~min:0 ~max:(List.length allowed_seats)
  in
  let claimed_seats : (Seat.t, remote_seat_slot * Seat_agent.t) Hashtbl.t =
    Seat.Table.create ()
  in
  let ready_to_start = Ivar.create () in
  let maybe_trigger_start () =
    if Hashtbl.length claimed_seats >= expected_remote_seats
       && Ivar.is_empty ready_to_start
    then Ivar.fill_exn ready_to_start ()
  in
  let claim_seat ~preferred_seat ~agent_name =
    if Ivar.is_full ready_to_start
    then Error "Match has already started; no additional remote seats accepted"
    else (
      let target =
        match preferred_seat with
        | Some s when not (List.mem allowed_seats s ~equal:Seat.equal) ->
          Error (sprintf "Seat %s is not allowed for remote agents" (Seat.to_string s))
        | Some s when not (Hashtbl.mem claimed_seats s) -> Ok s
        | _ ->
          (match List.find allowed_seats ~f:(fun s -> not (Hashtbl.mem claimed_seats s)) with
           | Some s -> Ok s
           | None -> Error "All allowed remote seats are already claimed")
      in
      match target with
      | Error e -> Error e
      | Ok seat ->
        let reader, writer = Pipe.create () in
        let slot =
          { writer
          ; pending_decisions = Ids.Decision_id.Table.create ()
          ; pending_speeches = Ids.Talk_window_id.Table.create ()
          }
        in
        let agent = remote_slot_to_seat_agent ~agent_name slot in
        Hashtbl.set claimed_seats ~key:seat ~data:(slot, agent);
        maybe_trigger_start ();
        Ok (seat, reader))
  in
  let handle_action seat decision_id action =
    match Hashtbl.find claimed_seats seat with
    | None -> Error "Seat not registered"
    | Some (slot, _) ->
      (match Hashtbl.find_and_remove slot.pending_decisions decision_id with
       | None -> Error "Unknown or already-answered decision_id"
       | Some ivar ->
         Ivar.fill_if_empty ivar action;
         Ok ())
  in
  let handle_speech seat window_id speak_result =
    match Hashtbl.find claimed_seats seat with
    | None -> Error "Seat not registered"
    | Some (slot, _) ->
      (match Hashtbl.find_and_remove slot.pending_speeches window_id with
       | None -> Error "Unknown or already-answered window_id"
       | Some ivar ->
         Ivar.fill_if_empty ivar speak_result;
         Ok ())
  in
  (* 1. Native Jane Street Async_rpc listener — each connection tracks its own bound seat *)
  let implementations =
    Rpc.Implementations.create_exn
      ~implementations:
        [ Rpc.Pipe_rpc.implement
            Rpc_protocol.join_seat_rpc
            (fun conn_seat_ref (preferred_seat, agent_name) ->
              if Option.is_some !conn_seat_ref
              then return (Error "Connection has already joined a seat")
              else (
                match claim_seat ~preferred_seat ~agent_name with
                | Error e -> return (Error e)
                | Ok (seat, reader) ->
                  conn_seat_ref := Some seat;
                  return (Ok reader)))
        ; Rpc.Rpc.implement
            Rpc_protocol.submit_action_rpc
            (fun conn_seat_ref (seat, decision_id, action) ->
              match !conn_seat_ref with
              | Some bound when not (Seat.equal bound seat) ->
                return
                  (Error
                     (sprintf
                        "Seat mismatch: connection owns %s, cannot submit for %s"
                        (Seat.to_string bound)
                        (Seat.to_string seat)))
              | None -> return (Error "Connection has not joined a seat")
              | Some bound -> return (handle_action bound decision_id action))
        ; Rpc.Rpc.implement
            Rpc_protocol.submit_speech_rpc
            (fun conn_seat_ref (seat, window_id, submission, intent) ->
              match !conn_seat_ref with
              | Some bound when not (Seat.equal bound seat) ->
                return
                  (Error
                     (sprintf
                        "Seat mismatch: connection owns %s, cannot speak for %s"
                        (Seat.to_string bound)
                        (Seat.to_string seat)))
              | None -> return (Error "Connection has not joined a seat")
              | Some bound ->
                return (handle_speech bound window_id { Seat_agent.Speak_result.submission; intent }))
        ; Rpc.Rpc.implement Rpc_protocol.lookup_rules_rpc (fun _conn_seat_ref query ->
            return (Rules_lookup.search rules_index query))
        ]
      ~on_unknown_rpc:`Raise
      ~on_exception:Log_on_background_exn
  in
  let%bind rpc_server =
    Rpc.Connection.serve
      ~implementations
      ~initial_connection_state:(fun _addr _conn -> ref None)
      ~where_to_listen:(where_to_listen ~bind_host ~port:rpc_port)
      ()
  in
  let json_error_line e =
    Yojson.Safe.to_string (`Assoc [ "error", `String e ])
  in
  (* 2. Language-agnostic NDJSON TCP listener (for Python / external LLM agents) *)
  let%bind json_server =
    Tcp.Server.create
      ~on_handler_error:`Ignore
      (where_to_listen ~bind_host ~port:json_port)
      (fun _addr reader writer ->
        let my_seat : Seat.t option ref = ref None in
        let rec read_loop () =
          match%bind Reader.read_line reader with
          | `Eof -> return ()
          | `Ok line ->
            let trimmed = String.strip line in
            if String.is_empty trimmed
            then read_loop ()
            else (
              let parsed =
                try
                  Ok
                    (Yojson.Safe.from_string trimmed
                     |> Rpc_protocol.Client_message.t_of_yojson)
                with
                | exn -> Error (Exn.to_string exn)
              in
              match parsed with
              | Error e ->
                Writer.write_line writer (json_error_line e);
                read_loop ()
              | Ok (Register_seat { preferred_seat; agent_name }) ->
                if Option.is_some !my_seat
                then (
                  Writer.write_line writer (json_error_line "Connection has already joined a seat");
                  read_loop ())
                else (
                  match claim_seat ~preferred_seat ~agent_name with
                 | Error e ->
                   Writer.write_line writer (json_error_line e);
                   read_loop ()
                 | Ok (seat, msg_pipe) ->
                   my_seat := Some seat;
                   don't_wait_for
                     (Pipe.iter_without_pushback msg_pipe ~f:(fun msg ->
                        if not (Writer.is_closed writer)
                        then (
                          let json_line =
                            Rpc_protocol.Server_message.yojson_of_t msg
                            |> Yojson.Safe.to_string
                          in
                          Writer.write_line writer json_line)));
                   read_loop ())
              | Ok (Action_response { decision_id; action }) ->
                (match !my_seat with
                 | None -> Writer.write_line writer (json_error_line "Not registered")
                 | Some s ->
                   (match handle_action s decision_id action with
                    | Ok () -> ()
                    | Error e -> Writer.write_line writer (json_error_line e)));
                read_loop ()
              | Ok (Speech_response { window_id; submission }) ->
                (match !my_seat with
                 | None -> Writer.write_line writer (json_error_line "Not registered")
                 | Some s ->
                   (match
                      handle_speech s window_id (Seat_agent.Speak_result.of_submission submission)
                    with
                    | Ok () -> ()
                    | Error e -> Writer.write_line writer (json_error_line e)));
                read_loop ()
              | Ok (Speech_response_with_intent { window_id; submission; intent }) ->
                (match !my_seat with
                 | None -> Writer.write_line writer (json_error_line "Not registered")
                 | Some s ->
                   (match
                      handle_speech s window_id { Seat_agent.Speak_result.submission; intent }
                    with
                    | Ok () -> ()
                    | Error e -> Writer.write_line writer (json_error_line e)));
                read_loop ()
              | Ok (Lookup_rules { query }) ->
                let hits = Rules_lookup.search rules_index query in
                let json =
                  `Assoc
                    [ ( "rules_hits"
                      , `List (List.map hits ~f:Rpc_protocol.Rules_hit.yojson_of_t) )
                    ]
                in
                Writer.write_line writer (Yojson.Safe.to_string json);
                read_loop ())
        in
        read_loop ())
  in
  if expected_remote_seats = 0 then maybe_trigger_start ();
  let match_result =
    let%bind () = Ivar.read ready_to_start in
    let fallback_map = Seat.Map.of_alist_exn fallback_agents in
    let personas =
      [ Seat.Seat_0, Heuristic_agent.Persona.Stack_watcher
      ; Seat.Seat_1, Heuristic_agent.Persona.Aggro_police
      ; Seat.Seat_2, Heuristic_agent.Persona.Politician
      ; Seat.Seat_3, Heuristic_agent.Persona.Ramp_value
      ]
      |> Seat.Map.of_alist_exn
    in
    let agents =
      List.map Seat.all ~f:(fun seat ->
        match Hashtbl.find claimed_seats seat with
        | Some (_, agent) -> seat, agent
        | None ->
          let agent =
            match Map.find fallback_map seat with
            | Some a -> a
            | None -> Heuristic_agent.create ~persona:(Map.find_exn personas seat) ()
          in
          seat, agent)
    in
    Match_runner.run_game_with_engine
      ~engine
      ~game_id
      ~seed
      ~max_turns
      ~enable_talk
      ~decision_timeout
      ~decks
      ~agents
      ()
  in
  return { Running_server.rpc_server; json_server; match_result }
;;

let run_async_rpc_seat_client ~host ~port ?preferred_seat ~(agent : Seat_agent.t) () =
  let where =
    Tcp.Where_to_connect.of_host_and_port (Host_and_port.create ~host ~port)
  in
  match%bind Rpc.Connection.client where with
  | Error exn -> return (Error (Exn.to_string exn))
  | Ok conn ->
    let%bind result =
      match%bind
        Rpc.Pipe_rpc.dispatch
          Rpc_protocol.join_seat_rpc
          conn
          (preferred_seat, agent.name)
      with
      | Error err -> return (Error (Error.to_string_hum err))
      | Ok (Error msg) -> return (Error msg)
      | Ok (Ok (pipe, _metadata)) ->
        let assigned_seat = ref None in
        let final_outcome = ref None in
        let match_ended = ref false in
        let latest_decision_id = ref None in
        let latest_window_id = ref None in
        let%bind () =
          Pipe.iter pipe ~f:(fun msg ->
            match msg with
            | Seat_assigned { game_id; seat; deck_name; deck_primer } ->
              assigned_seat := Some seat;
              agent.on_seat_assigned ~game_id ~seat ~deck_name ~deck_primer
            | Decision_request { decision_id; tier; view; prompt; retry_error } ->
              (* Do not block the pipe reader on a slow or timed-out agent decision so
                 subsequent requests and [Game_over] remain deliverable. Fence stale and
                 post-match completions so superseded callbacks never dispatch or race. *)
              latest_decision_id := Some decision_id;
              don't_wait_for
                (let%bind action, _meta =
                   agent.decide ~decision_id ~tier ~view ~prompt ~retry_error
                 in
                 if !match_ended
                    || Rpc.Connection.is_closed conn
                    || not
                         (Option.equal
                            Ids.Decision_id.equal
                            !latest_decision_id
                            (Some decision_id))
                 then return ()
                 else (
                   let seat = Option.value !assigned_seat ~default:view.for_seat in
                   let%map _ =
                     Rpc.Rpc.dispatch
                       Rpc_protocol.submit_action_rpc
                       conn
                       (seat, decision_id, action)
                   in
                   ()));
              return ()
            | Talk_request { window_id; trigger; view; max_chars } ->
              latest_window_id := Some window_id;
              don't_wait_for
                (let%bind { submission; intent } =
                   agent.speak ~window_id ~trigger ~view ~max_chars
                 in
                 if !match_ended
                    || Rpc.Connection.is_closed conn
                    || not
                         (Option.equal
                            Ids.Talk_window_id.equal
                            !latest_window_id
                            (Some window_id))
                 then return ()
                 else (
                   let seat = Option.value !assigned_seat ~default:view.for_seat in
                   let%map _ =
                     Rpc.Rpc.dispatch
                       Rpc_protocol.submit_speech_rpc
                       conn
                       (seat, window_id, submission, intent)
                   in
                   ()));
              return ()
            | Deal_agreed { deal } ->
              agent.on_deal_agreed ~deal;
              return ()
            | Deal_status_changed { deal; culprit; reason } ->
              agent.on_deal_status_changed ~deal ~culprit ~reason;
              return ()
            | Game_over { game_id; outcome } ->
              match_ended := true;
              final_outcome := Some outcome;
              agent.on_game_over ~game_id ~outcome)
        in
        match_ended := true;
        (match !final_outcome with
         | Some outcome -> return (Ok outcome)
         | None -> return (Error "Server closed stream before Game_over"))
    in
    let%bind () = Rpc.Connection.close conn in
    return result
;;

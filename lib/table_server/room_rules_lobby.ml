open! Core
open Async
open Quadrille_table
open Room_types
open Room_persistence
open Room_broadcast

let evaluate_imported_deck_bracket (t : manager_state) ~commanders ~mainboard =
  let to_input ~is_commander (c : Card_ref.t) =
    let has_resolved_data =
      (not (String.is_empty (String.strip c.type_line)))
      || (not (String.is_empty (String.strip c.oracle_text)))
      || (not (String.is_empty (String.strip c.mana_cost)))
      || c.cmc > 0
      || c.is_land
    in
    let metadata =
      if not has_resolved_data
      then None
      else (
        let front_mana_cost = Quadrille_core.Card_metadata.front_face_name c.mana_cost in
        let mana_cost =
          Quadrille_core.Mana.Cost.of_string front_mana_cost
          |> Result.ok
          |> Option.value ~default:Quadrille_core.Mana.Cost.zero
        in
        let front_type_line = Quadrille_core.Card_metadata.front_face_name c.type_line in
        let type_line = Quadrille_core.Card_metadata.Type_line.parse front_type_line in
        let card_types =
          if not (List.is_empty type_line.card_types)
          then type_line.card_types
          else if c.is_land
          then [ Quadrille_core.Card_metadata.Card_type.Land ]
          else [ Quadrille_core.Card_metadata.Card_type.Creature ]
        in
        Some
          (Quadrille_core.Card_metadata.make
             ~name:c.name
             ~mana_cost
             ~cmc:c.cmc
             ~supertypes:type_line.supertypes
             ~card_types
             ~subtypes:type_line.subtypes
             ~oracle_text:c.oracle_text
             ()))
    in
    Quadrille_core.Bracket.Card_input.make
      ~name:c.name
      ~is_commander
      ~oracle_text:c.oracle_text
      ?metadata
      ()
  in
  let deck_name =
    match commanders with
    | (first : Card_ref.t) :: _ -> first.name
    | [] -> "Imported Deck"
  in
  let inputs =
    List.map commanders ~f:(to_input ~is_commander:true)
    @ List.map mainboard ~f:(to_input ~is_commander:false)
  in
  Quadrille_core.Bracket.evaluate_cards ~deck_name ~catalog:t.bracket_catalog inputs
  |> Protocol.Deck_bracket_summary.of_report
;;

let close_active_rules_session (room : room) =
  match room.rules_session with
  | None -> ()
  | Some sess ->
    room.version_offset
    <- Int.max
         room.version_offset
         (Rules_session.version sess - History.version room.history + 1);
    Rules_session.close sess;
    room.rules_session <- None;
    Hashtbl.iter room.clients ~f:(fun c -> c.has_sent_initial_view <- false)
;;

let preview_cards_of_prepared (prepared : Rules_deck.prepared_deck)
  : Card_ref.t list * Card_ref.t list
  =
  let cmdr =
    Rules_deck.lookup_card_ref ~art_by_name:prepared.card_art prepared.deck.commander
  in
  let main =
    List.map
      prepared.deck.mainboard
      ~f:(Rules_deck.lookup_card_ref ~art_by_name:prepared.card_art)
  in
  [ cmdr ], main
;;

let seat_rules_lobby_bot
  (t : manager_state)
  ~(room : room)
  ~reuse_seat
  ~name
  ~persona
  ~engine
  ~sparky_config
  ~(prepared : Rules_deck.prepared_deck)
  : (Seat.t, string) Result.t
  =
  let clean_name = sanitize_player_name name in
  let seat_res =
    match reuse_seat with
    | Some seat ->
      (match History.rename_player room.history ~seat ~name:clean_name with
       | Ok next_history ->
         ensure_persisted_initialized t room;
         room.history <- next_history;
         record_journal_event
           t
           room
           (Journal_event.Player_renamed { seat; name = clean_name });
         Ok seat
       | Error err -> Error (Error.to_string_hum err))
    | None ->
      if State.player_count (History.state room.history) >= rules_target_seats room
      then Error "No empty seats available in this room"
      else (
        match History.add_player room.history ~name:clean_name with
        | Error err -> Error (Error.to_string_hum err)
        | Ok (next_history, seat) ->
          ensure_persisted_initialized t room;
          let tok = generate_token () in
          room.seat_tokens <- room.seat_tokens @ [ seat, tok ];
          room.history <- next_history;
          record_journal_event
            t
            room
            (Journal_event.Player_added { seat; name = clean_name; token = tok });
          Ok seat)
  in
  match seat_res with
  | Error _ as err -> err
  | Ok seat ->
    if seat < 0 || seat >= 4
    then Error "Rules-Enforced Commander supports seats 1-4 only"
    else (
      room.rules_lobby_bots.(seat)
      <- Some { persona; engine; name = clean_name; deck = prepared; sparky_config };
      room.rules_lobby_decks.(seat) <- Some prepared;
      room.rules_lobby_deck_errors.(seat) <- None;
      let commanders, mainboard = preview_cards_of_prepared prepared in
      room.last_imported_decks.(seat) <- Some (commanders, mainboard);
      let load_cmd =
        Command.Load_deck { commanders; mainboard; shuffle_and_draw_opening = true }
      in
      (match History.apply_with_events room.history ~actor:seat load_cmd with
       | Ok (next_history, _logs, _events) ->
         room.history <- next_history;
         record_journal_event
           t
           room
           (Journal_event.Command_applied { actor = seat; command = load_cmd })
       | Error _ -> ());
      Ok seat)
;;

let start_rules_session_in_room (t : manager_state) ~(room : room) ~seed ~ack_for_conn
  : (unit, string) Deferred.Result.t
  =
  if not (is_active_room t room)
  then return (Error "Room has been closed")
  else if not
            (Protocol.Rules_mode.equal room.rules_mode Protocol.Rules_mode.Rules_enforced)
  then return (Error "Room must be in Rules-Enforced mode to start a rules game")
  else (
    let state = History.state room.history in
    let occupied_seats =
      List.filter_map state.players ~f:(fun p ->
        if is_rules_lobby_occupied_seat room p.seat then Some p.seat else None)
      |> List.sort ~compare:Int.compare
    in
    let occupied_count = List.length occupied_seats in
    if occupied_count < 2 || occupied_count > 4
    then
      return
        (Error
           (sprintf
              "Rules-Enforced Commander requires 2 to 4 seated players (%d seated)"
              occupied_count))
    else (
      let missing_deck =
        List.find occupied_seats ~f:(fun s -> Option.is_none room.rules_lobby_decks.(s))
      in
      let player_name_of s =
        State.find_player state s
        |> Option.value_map ~default:(Seat.to_string s) ~f:(fun p -> p.name)
      in
      match missing_deck with
      | Some s ->
        return
          (Error
             (sprintf
                "Seat %d (%s) does not have a valid deck loaded"
                (s + 1)
                (player_name_of s)))
      | None ->
        let seats =
          List.map occupied_seats ~f:(fun seat ->
            let deck = Option.value_exn room.rules_lobby_decks.(seat) in
            let name = player_name_of seat in
            let bot =
              Option.map room.rules_lobby_bots.(seat) ~f:(fun lb ->
                { Rules_session.Bot_spec.persona = lb.persona
                ; engine = lb.engine
                ; sparky_config = lb.sparky_config
                })
            in
            { Rules_session.Seat_setup.seat; name; deck; bot })
        in
        let initial_version = History.version room.history + room.version_offset + 1 in
        let%map res =
          Rules_session.create
            ~room_code:room.room_code
            ~seed
            ~initial_version
            ~bot_think_delay:t.bot_think_delay
            ~extra_defs:t.cr_dsl_overlay
            ~seats
            ~on_update:(fun ~new_logs ->
              if not room.closed
              then (
                let ack_by_conn =
                  Hashtbl.fold
                    room.pending_rules_acks
                    ~init:Int.Map.empty
                    ~f:(fun ~key ~data acc -> Map.set acc ~key ~data)
                in
                Hashtbl.clear room.pending_rules_acks;
                broadcast_room
                  ~ack_by_conn
                  room
                  ~new_logs
                  ~new_events:[]
                  ~ack_for_conn:None;
                broadcast_rules_state t room))
            ~on_bots_changed:(fun () ->
              if not room.closed
              then (
                broadcast_bots t room;
                broadcast_rules_state t room))
            ()
        in
        (match res with
         | Error _ as err -> err
         | Ok session ->
           if not (is_active_room t room)
           then (
             Rules_session.close session;
             Error "Room has been closed")
           else (
             room.rules_session <- Some session;
             Hashtbl.iter room.clients ~f:(fun c -> c.has_sent_initial_view <- false);
             broadcast_room room ~new_logs:[] ~new_events:[] ~ack_for_conn;
             broadcast_rules_state t room;
             broadcast_bots t room;
             Rules_session.schedule_advance session;
             Ok ()))))
;;

let prioritized_rules_presets (t : manager_state) : Bot_decks.Preset.t list =
  let playgroup, rest =
    List.partition_tf t.presets ~f:(fun p ->
      String.equal p.source_label "playgroup_pod.json"
      || String.is_prefix p.id ~prefix:"playgroup_")
  in
  let other_pod, text =
    List.partition_tf rest ~f:(fun p ->
      match p.kind with
      | `Pod_deck _ -> true
      | `Text_deck _ -> false)
  in
  playgroup @ other_pod @ text
;;

let handle_init_rules_mode (t : manager_state) ~joined ~conn_id ~writer ~seq ~mode =
  match joined with
  | None ->
    ignore
      (send_msg_bounded
         writer
         (Protocol.Server_msg.Error
            { seq = Some seq; message = "Must send Hello before initializing rules mode" }));
    return ()
  | Some (room, client) ->
    if not (is_active_room t room)
    then (
      ignore
        (send_msg_bounded
           writer
           (Protocol.Server_msg.Error { seq = Some seq; message = "Room has been closed" }));
      return ())
    else if is_fresh_uninitialized_room room && can_manage_bots room client
    then (
      (match mode with
       | Protocol.Rules_mode.Rules_enforced ->
         room.max_seats <- Int.clamp_exn room.max_seats ~min:2 ~max:4;
         room.rules_mode <- Protocol.Rules_mode.Rules_enforced
       | Protocol.Rules_mode.Manual -> room.rules_mode <- Protocol.Rules_mode.Manual);
      broadcast_room room ~new_logs:[] ~new_events:[] ~ack_for_conn:(Some (conn_id, seq));
      broadcast_rules_state t room;
      broadcast_bots t room;
      return ())
    else (
      (* Room already has players, bots, or game state: keep existing mode without
         clobbering it, and acknowledge seq with current state. *)
      ignore
        (send_view_to_client room client ~new_logs:[] ~new_events:[] ~ack_seq:(Some seq));
      ignore (send_rules_state_to_client t room client);
      return ())
;;

let handle_set_rules_mode (t : manager_state) ~joined ~conn_id ~writer ~seq ~mode =
  match joined with
  | None ->
    ignore
      (send_msg_bounded
         writer
         (Protocol.Server_msg.Error
            { seq = Some seq; message = "Must send Hello before setting rules mode" }));
    return ()
  | Some (room, client) ->
    let send_err msg =
      ignore
        (send_msg_bounded
           writer
           (Protocol.Server_msg.Error { seq = Some seq; message = msg }))
    in
    if not (is_active_room t room)
    then (
      send_err "Room has been closed";
      return ())
    else if not (can_manage_bots room client)
    then (
      send_err "Spectators cannot change rules mode while human players are seated";
      return ())
    else if room.rules_starting
    then (
      send_err "Cannot change rules mode while starting a game";
      return ())
    else (
      let can_switch =
        match room.rules_session with
        | None -> Ok ()
        | Some sess ->
          (match Rules_session.phase sess with
           | Protocol.Rules_game_phase.Active ->
             Error "Cannot change rules mode while a rules game is active"
           | Lobby | Finished _ ->
             close_active_rules_session room;
             Ok ())
      in
      match can_switch with
      | Error msg ->
        send_err msg;
        return ()
      | Ok () ->
        (match mode with
         | Protocol.Rules_mode.Rules_enforced ->
           let active_human_count = Hash_set.length room.human_seats in
           let has_human_above_4 =
             Hash_set.exists room.human_seats ~f:(fun s -> s >= 4)
           in
           if active_human_count > 4 || has_human_above_4
           then (
             send_err "Rules-Enforced Commander supports at most 4 seats";
             return ())
           else (
             let min_needed =
               Hash_set.fold room.human_seats ~init:2 ~f:(fun acc s ->
                 Int.max acc (s + 1))
             in
             room.max_seats
             <- Int.clamp_exn (Int.max room.max_seats min_needed) ~min:2 ~max:4;
             let manual_bot_seats = Hashtbl.keys room.bots in
             let manual_bots = Hashtbl.data room.bots in
             Hashtbl.clear room.bots;
             List.iter manual_bots ~f:Bot_seat.stop;
             List.iter manual_bot_seats ~f:(fun s ->
               if s >= 0 && s < 4
               then (
                 room.rules_lobby_bots.(s) <- None;
                 room.rules_lobby_decks.(s) <- None;
                 room.rules_lobby_deck_errors.(s) <- None);
               if s >= 0 && s < Array.length room.last_imported_decks
               then room.last_imported_decks.(s) <- None;
               room.seat_tokens
               <- List.filter room.seat_tokens ~f:(fun (ts, _) -> not (Int.equal ts s)));
             for s = 0 to 3 do
               if Hash_set.mem room.human_seats s
                  && Option.is_none room.rules_lobby_decks.(s)
                  && s < Array.length room.last_imported_decks
               then (
                 match room.last_imported_decks.(s) with
                 | None -> ()
                 | Some (commanders, mainboard) ->
                   let deck_name =
                     match commanders with
                     | (first : Card_ref.t) :: _ -> first.name
                     | [] -> "Custom Deck"
                   in
                   (match
                      Rules_deck.of_card_refs ~name:deck_name ~commanders ~mainboard ()
                    with
                    | Ok prepared ->
                      room.rules_lobby_decks.(s) <- Some prepared;
                      room.rules_lobby_deck_errors.(s) <- None
                    | Error err ->
                      room.rules_lobby_decks.(s) <- None;
                      room.rules_lobby_deck_errors.(s) <- Some err))
             done;
             room.rules_mode <- Protocol.Rules_mode.Rules_enforced;
             broadcast_room
               room
               ~new_logs:[]
               ~new_events:[]
               ~ack_for_conn:(Some (conn_id, seq));
             broadcast_rules_state t room;
             broadcast_bots t room;
             return ())
         | Protocol.Rules_mode.Manual ->
           for i = 0 to 3 do
             let was_bot = Option.is_some room.rules_lobby_bots.(i) in
             let is_human = Hash_set.mem room.human_seats i in
             room.rules_lobby_bots.(i) <- None;
             if was_bot || not is_human
             then (
               room.rules_lobby_decks.(i) <- None;
               room.rules_lobby_deck_errors.(i) <- None;
               room.last_imported_decks.(i) <- None;
               room.seat_tokens
               <- List.filter room.seat_tokens ~f:(fun (s, _) -> not (Int.equal s i)))
           done;
           room.rules_mode <- Protocol.Rules_mode.Manual;
           broadcast_room
             room
             ~new_logs:[]
             ~new_events:[]
             ~ack_for_conn:(Some (conn_id, seq));
           broadcast_rules_state t room;
           broadcast_bots t room;
           return ()))
;;

let handle_fill_bots_and_start_rules
  (t : manager_state)
  ~joined
  ~conn_id
  ~writer
  ~seq
  ~engine
  =
  match joined with
  | None ->
    ignore
      (send_msg_bounded
         writer
         (Protocol.Server_msg.Error
            { seq = Some seq; message = "Must send Hello before starting a rules game" }));
    return ()
  | Some (room, client) ->
    let send_err msg =
      ignore
        (send_msg_bounded
           writer
           (Protocol.Server_msg.Error { seq = Some seq; message = msg }))
    in
    if not (is_active_room t room)
    then (
      send_err "Room has been closed";
      return ())
    else if not (can_manage_bots room client)
    then (
      send_err "Spectators cannot start a rules game while human players are seated";
      return ())
    else if not
              (Protocol.Rules_mode.equal
                 room.rules_mode
                 Protocol.Rules_mode.Rules_enforced)
    then (
      send_err "Switch room to Rules-Enforced mode before starting a rules game";
      return ())
    else if room.compiling_cards
    then (
      send_err "Cannot start a rules game while card compilation is in progress";
      return ())
    else if room.rules_starting
    then (
      send_err "Rules game startup is already in progress";
      return ())
    else (
      let session_ok =
        match room.rules_session with
        | None -> Ok false
        | Some sess ->
          (match Rules_session.phase sess with
           | Protocol.Rules_game_phase.Active -> Error "A rules game is already active"
           | Lobby | Finished _ -> Ok true)
      in
      match session_ok with
      | Error msg ->
        send_err msg;
        return ()
      | Ok had_finished_session ->
        let human_deck_err =
          match client.viewer with
          | Viewer.Seat s
            when s >= 0 && s < 4 && Option.is_none room.rules_lobby_decks.(s) ->
            Some "Load a deck (or pick a preset) for your seat before starting."
          | _ ->
            List.find_map [ 0; 1; 2; 3 ] ~f:(fun s ->
              if Hash_set.mem room.human_seats s
                 && Option.is_none room.rules_lobby_decks.(s)
              then Some (sprintf "Seat %d must load a deck before starting." (s + 1))
              else None)
        in
        (match human_deck_err with
         | Some msg ->
           send_err msg;
           return ()
         | None ->
           let ordered_presets = prioritized_rules_presets t in
           if List.is_empty ordered_presets
           then (
             send_err "No preset decks available to fill bot seats";
             return ())
           else (
             if had_finished_session then close_active_rules_session room;
             room.rules_starting <- true;
             Monitor.protect
               ~finally:(fun () ->
                 room.rules_starting <- false;
                 return ())
               (fun () ->
                 let used_commanders = String.Hash_set.create () in
                 for s = 0 to 3 do
                   Option.iter room.rules_lobby_decks.(s) ~f:(fun d ->
                     Hash_set.add
                       used_commanders
                       (String.lowercase (String.strip d.commander_name)))
                 done;
                 let personas =
                   [| Protocol.Bot_persona.Archenemy
                    ; Protocol.Bot_persona.Politician
                    ; Protocol.Bot_persona.Control
                    ; Protocol.Bot_persona.Timmy
                   |]
                 in
                 let persona_cursor = ref 0 in
                 let pick_preset () =
                   let chosen =
                     List.find ordered_presets ~f:(fun p ->
                       not
                         (Hash_set.mem
                            used_commanders
                            (String.lowercase (String.strip p.commander))))
                     |> Option.value ~default:(List.hd_exn ordered_presets)
                   in
                   Hash_set.add
                     used_commanders
                     (String.lowercase (String.strip chosen.commander));
                   chosen
                 in
                 let seats_to_fill =
                   List.filter_map (rules_seat_indices room) ~f:(fun s ->
                     let current_count =
                       State.player_count (History.state room.history)
                     in
                     if s >= current_count
                     then Some (`Add, pick_preset ())
                     else if (not (Hash_set.mem room.human_seats s))
                             && Option.is_none room.rules_lobby_decks.(s)
                     then Some (`Reuse s, pick_preset ())
                     else None)
                 in
                 let%bind resolved_bots =
                   Deferred.List.fold
                     seats_to_fill
                     ~init:(Ok [])
                     ~f:(fun acc (kind, preset) ->
                       match acc with
                       | Error _ as e -> return e
                       | Ok rev_list ->
                         let%map res = Rules_deck.of_preset ~scryfall:t.scryfall preset in
                         (match res with
                          | Error err -> Error err
                          | Ok prepared ->
                            let persona =
                              personas.(!persona_cursor mod Array.length personas)
                            in
                            incr persona_cursor;
                            Ok ((kind, persona, prepared) :: rev_list)))
                 in
                 match resolved_bots with
                 | Error msg ->
                   send_err msg;
                   return ()
                 | Ok bots_rev ->
                   let bots_to_seat = List.rev bots_rev in
                   let%bind seat_all_res =
                     Throttle.enqueue t.room_op_sequencer (fun () ->
                       if not (is_active_room t room)
                       then return (Error "Room has been closed")
                       else if not
                                 (Protocol.Rules_mode.equal
                                    room.rules_mode
                                    Protocol.Rules_mode.Rules_enforced)
                       then
                         return
                           (Error
                              "Room switched out of Rules-Enforced mode while starting")
                       else if Option.is_some room.rules_session
                       then return (Error "A rules game is already active")
                       else (
                         (* Recompute open slots dynamically inside the sequencer in case
                            humans joined or bots changed during Scryfall await. *)
                         let current_count =
                           State.player_count (History.state room.history)
                         in
                         let open_slots =
                           List.filter_map (rules_seat_indices room) ~f:(fun s ->
                             if s >= current_count
                             then Some `Add
                             else if is_vacated_rules_lobby_seat room s
                             then Some (`Reuse s)
                             else None)
                         in
                         let bots_needed =
                           List.take bots_to_seat (List.length open_slots)
                         in
                         if List.length bots_needed < List.length open_slots
                         then
                           return
                             (Error
                                "Open seats changed while resolving bot decks; please \
                                 try again")
                         else (
                           let pairs = List.zip_exn open_slots bots_needed in
                           let res =
                             List.fold_result
                               pairs
                               ~init:()
                               ~f:(fun () (slot, (_orig_kind, persona, prepared)) ->
                                 let bot_name =
                                   sprintf
                                     "%s (%s)"
                                     (short_commander_name prepared.commander_name)
                                     (Protocol.Bot_persona.to_label persona)
                                 in
                                 let reuse_seat =
                                   match slot with
                                   | `Add -> None
                                   | `Reuse s -> Some s
                                 in
                                 seat_rules_lobby_bot
                                   t
                                   ~room
                                   ~reuse_seat
                                   ~name:bot_name
                                   ~persona
                                   ~engine
                                   ~sparky_config:t.sparky_config
                                   ~prepared
                                 |> Result.map ~f:ignore)
                           in
                           if Result.is_error res
                           then (
                             broadcast_bots t room;
                             broadcast_rules_state t room);
                           return res)))
                   in
                   (match seat_all_res with
                    | Error msg ->
                      if had_finished_session && is_active_room t room
                      then (
                        broadcast_room room ~new_logs:[] ~new_events:[] ~ack_for_conn:None;
                        broadcast_bots t room;
                        broadcast_rules_state t room);
                      send_err msg;
                      return ()
                    | Ok () ->
                      let%map start_res =
                        start_rules_session_in_room
                          t
                          ~room
                          ~seed:(t.seed_generator ())
                          ~ack_for_conn:(Some (conn_id, seq))
                      in
                      (match start_res with
                       | Ok () -> ()
                       | Error msg ->
                         if is_active_room t room
                         then (
                           broadcast_room
                             room
                             ~new_logs:[]
                             ~new_events:[]
                             ~ack_for_conn:None;
                           broadcast_bots t room;
                           broadcast_rules_state t room);
                         send_err msg))))))
;;

let handle_start_rules_game (t : manager_state) ~joined ~conn_id ~writer ~seq ~seed =
  match joined with
  | None ->
    ignore
      (send_msg_bounded
         writer
         (Protocol.Server_msg.Error
            { seq = Some seq; message = "Must send Hello before starting a rules game" }));
    return ()
  | Some (room, client) ->
    let send_err msg =
      ignore
        (send_msg_bounded
           writer
           (Protocol.Server_msg.Error { seq = Some seq; message = msg }))
    in
    if not (is_active_room t room)
    then (
      send_err "Room has been closed";
      return ())
    else if not (can_manage_bots room client)
    then (
      send_err "Spectators cannot start a rules game while human players are seated";
      return ())
    else if room.compiling_cards
    then (
      send_err "Cannot start a rules game while card compilation is in progress";
      return ())
    else if room.rules_starting
    then (
      send_err "Rules game startup is already in progress";
      return ())
    else (
      let session_ok =
        match room.rules_session with
        | None -> Ok false
        | Some sess ->
          (match Rules_session.phase sess with
           | Protocol.Rules_game_phase.Active -> Error "A rules game is already active"
           | Lobby | Finished _ ->
             close_active_rules_session room;
             Ok true)
      in
      match session_ok with
      | Error msg ->
        send_err msg;
        return ()
      | Ok had_finished_session ->
        room.rules_starting <- true;
        Monitor.protect
          ~finally:(fun () ->
            room.rules_starting <- false;
            return ())
          (fun () ->
            let effective_seed = Option.value_or_thunk seed ~default:t.seed_generator in
            let%map res =
              start_rules_session_in_room
                t
                ~room
                ~seed:effective_seed
                ~ack_for_conn:(Some (conn_id, seq))
            in
            match res with
            | Ok () -> ()
            | Error msg ->
              if had_finished_session && is_active_room t room
              then (
                broadcast_room room ~new_logs:[] ~new_events:[] ~ack_for_conn:None;
                broadcast_bots t room;
                broadcast_rules_state t room);
              send_err msg))
;;

let handle_rules_action ~joined ~conn_id ~writer ~seq ~action =
  match joined with
  | None ->
    ignore
      (send_msg_bounded
         writer
         (Protocol.Server_msg.Error
            { seq = Some seq; message = "Must send Hello before sending rules actions" }));
    return ()
  | Some (room, client) ->
    (match client.viewer, room.rules_session with
     | Viewer.Spectator, _ ->
       ignore
         (send_msg_bounded
            writer
            (Protocol.Server_msg.Error
               { seq = Some seq; message = "Spectators cannot submit rules actions" }));
       return ()
     | Viewer.Seat _, None ->
       ignore
         (send_msg_bounded
            writer
            (Protocol.Server_msg.Error
               { seq = Some seq; message = "No active rules game in this room" }));
       return ()
     | Viewer.Seat actor, Some sess ->
       Hashtbl.set room.pending_rules_acks ~key:conn_id ~data:seq;
       (match Rules_session.apply_human_action sess ~seat:actor action with
        | Ok () -> ()
        | Error msg ->
          Hashtbl.remove room.pending_rules_acks conn_id;
          ignore
            (send_msg_bounded
               writer
               (Protocol.Server_msg.Error { seq = Some seq; message = msg })));
       return ())
;;

let handle_set_rules_standing_yield ~joined ~conn_id ~writer ~seq ~standing_yield =
  match joined with
  | None ->
    ignore
      (send_msg_bounded
         writer
         (Protocol.Server_msg.Error
            { seq = Some seq; message = "Must send Hello before setting standing yield" }));
    return ()
  | Some (room, client) ->
    (match client.viewer, room.rules_session with
     | Viewer.Spectator, _ ->
       ignore
         (send_msg_bounded
            writer
            (Protocol.Server_msg.Error
               { seq = Some seq; message = "Spectators cannot set standing yield" }));
       return ()
     | Viewer.Seat _, None ->
       ignore
         (send_msg_bounded
            writer
            (Protocol.Server_msg.Error
               { seq = Some seq; message = "No active rules game in this room" }));
       return ()
     | Viewer.Seat actor, Some sess ->
       Hashtbl.set room.pending_rules_acks ~key:conn_id ~data:seq;
       (match Rules_session.set_standing_yield sess ~seat:actor standing_yield with
        | Ok () -> ()
        | Error msg ->
          Hashtbl.remove room.pending_rules_acks conn_id;
          ignore
            (send_msg_bounded
               writer
               (Protocol.Server_msg.Error { seq = Some seq; message = msg })));
       return ())
;;

let handle_set_rules_hold_priority ~joined ~conn_id ~writer ~seq ~hold_priority =
  match joined with
  | None ->
    ignore
      (send_msg_bounded
         writer
         (Protocol.Server_msg.Error
            { seq = Some seq; message = "Must send Hello before setting hold priority" }));
    return ()
  | Some (room, client) ->
    (match client.viewer, room.rules_session with
     | Viewer.Spectator, _ ->
       ignore
         (send_msg_bounded
            writer
            (Protocol.Server_msg.Error
               { seq = Some seq; message = "Spectators cannot set hold priority" }));
       return ()
     | Viewer.Seat _, None ->
       ignore
         (send_msg_bounded
            writer
            (Protocol.Server_msg.Error
               { seq = Some seq; message = "No active rules game in this room" }));
       return ()
     | Viewer.Seat actor, Some sess ->
       Hashtbl.set room.pending_rules_acks ~key:conn_id ~data:seq;
       (match Rules_session.set_hold_priority sess ~seat:actor hold_priority with
        | Ok () -> ()
        | Error msg ->
          Hashtbl.remove room.pending_rules_acks conn_id;
          ignore
            (send_msg_bounded
               writer
               (Protocol.Server_msg.Error { seq = Some seq; message = msg })));
       return ())
;;

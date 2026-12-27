open! Core
open Async
open Quadrille_table
open Room_types
open Room_persistence
open Room_broadcast
open Room_rules_lobby

module Callbacks = struct
  type t =
    { with_or_create_room :
        'a.
        room_code:string
        -> max_seats:int option
        -> f:(room -> 'a Or_error.t)
        -> 'a Deferred.Or_error.t
    ; join_room :
        room:room
        -> conn_id:int
        -> writer:string Pipe.Writer.t
        -> name:string
        -> token:string option
        -> as_spectator:bool option
        -> client_conn
    ; apply_room_command_core :
        room:room
        -> actor:Seat.t
        -> ack_for_conn:(int * int) option
        -> Command.t
        -> unit Or_error.t
    ; attach_local_seat_in_room :
        room:room -> name:string -> is_bot:bool -> Local_seat.t Or_error.t
    }
end

(* Coverage and compilation include auxiliary cards. Brackets and the manual table preview
   continue to use only the starting Commander deck. *)
let coverage_cards (room : room) seat commanders mainboard =
  let auxiliary =
    if seat < 0 || seat >= Array.length room.rules_lobby_decks
    then []
    else (
      match Array.get room.rules_lobby_decks seat with
      | None -> []
      | Some prepared ->
        List.map
          (prepared.deck.attractions @ prepared.deck.wishboard)
          ~f:(Rules_deck.lookup_card_ref ~art_by_name:prepared.card_art))
  in
  commanders @ mainboard @ auxiliary
;;

let resolve_bot_deck (t : manager_state) (deck : Protocol.Bot_deck_source.t) =
  match deck with
  | Protocol.Bot_deck_source.Preset { preset_id } ->
    (match List.find t.presets ~f:(fun p -> String.equal p.id preset_id) with
     | None -> return (Or_error.errorf "Unknown bot preset deck '%s'" preset_id)
     | Some preset ->
       (match%map Bot_decks.resolve_preset ~scryfall:t.scryfall preset with
        | Error err -> Error err
        | Ok (commanders, mainboard, _warnings) ->
          Ok (preset.name, preset.commander, preset.primer, commanders, mainboard)))
  | Protocol.Bot_deck_source.Custom_decklist { decklist_text } ->
    (match%map Scryfall.resolve_decklist t.scryfall decklist_text with
     | Error err -> Error err
     | Ok (commanders, mainboard, _warnings) ->
       let commander_name = Bot_decks.commander_label commanders in
       let deck_name = commander_name in
       let primer = sprintf "Custom Commander deck led by %s." commander_name in
       Ok (deck_name, commander_name, primer, commanders, mainboard))
;;

let handle_command
  (t : manager_state)
  ~(callbacks : Callbacks.t)
  ~joined
  ~conn_id
  ~writer
  ~seq
  ~command
  =
  match joined with
  | None ->
    ignore
      (send_msg_bounded
         writer
         (Protocol.Server_msg.Error
            { seq = Some seq; message = "Must send Hello before commands" }));
    return ()
  | Some (room, client) ->
    (match client.viewer with
     | Viewer.Spectator ->
       ignore
         (send_msg_bounded
            writer
            (Protocol.Server_msg.Error
               { seq = Some seq; message = "Spectators cannot execute commands" }));
       return ()
     | Viewer.Seat actor ->
       (match room.rules_session with
        | Some sess ->
          (match command with
           | Command.Chat { message } ->
             Hashtbl.set room.pending_rules_acks ~key:conn_id ~data:seq;
             (match Rules_session.add_chat_message sess ~seat:actor ~message with
              | Ok () -> ()
              | Error err ->
                Hashtbl.remove room.pending_rules_acks conn_id;
                ignore
                  (send_msg_bounded
                     writer
                     (Protocol.Server_msg.Error { seq = Some seq; message = err })))
           | _ ->
             ignore
               (send_msg_bounded
                  writer
                  (Protocol.Server_msg.Error
                     { seq = Some seq
                     ; message =
                         "Rules-Enforced mode is active: use legal rules actions instead \
                          of manual moves."
                     })));
          return ()
        | None ->
          let%bind archive_res = ensure_archive_ready_for_write t room in
          (match archive_res with
           | Error _ ->
             ignore
               (send_msg_bounded
                  writer
                  (Protocol.Server_msg.Error
                     { seq = Some seq
                     ; message =
                         "Room storage could not archive prior failed recovery files; \
                          cannot apply commands until disk storage is writable."
                     }));
             return ()
           | Ok () ->
             if not (is_active_room t room)
             then (
               ignore
                 (send_msg_bounded
                    writer
                    (Protocol.Server_msg.Error
                       { seq = Some seq; message = "Room has been closed" }));
               return ())
             else if Option.is_some room.rules_session
             then (
               ignore
                 (send_msg_bounded
                    writer
                    (Protocol.Server_msg.Error
                       { seq = Some seq
                       ; message =
                           "Rules-Enforced mode is active: use legal rules actions \
                            instead of manual moves."
                       }));
               return ())
             else (
               (match
                  callbacks.apply_room_command_core
                    ~room
                    ~actor
                    ~ack_for_conn:(Some (conn_id, seq))
                    command
                with
                | Ok () -> ()
                | Error err ->
                  ignore
                    (send_msg_bounded
                       writer
                       (Protocol.Server_msg.Error
                          { seq = Some seq; message = Error.to_string_hum err })));
               return ()))))
;;

let handle_import_deck
  (t : manager_state)
  ~(callbacks : Callbacks.t)
  ~joined
  ~conn_id
  ~writer
  ~seq
  ~decklist_text
  ~shuffle_and_draw_opening
  =
  match joined with
  | None ->
    ignore
      (send_msg_bounded
         writer
         (Protocol.Server_msg.Error
            { seq = Some seq; message = "Must send Hello before importing a deck" }));
    return ()
  | Some (room, client) ->
    (match client.viewer with
     | Viewer.Spectator ->
       ignore
         (send_msg_bounded
            writer
            (Protocol.Server_msg.Error
               { seq = Some seq; message = "Spectators cannot import decks" }));
       return ()
     | Viewer.Seat actor ->
       if Option.is_some room.rules_session || room.rules_starting
       then (
         ignore
           (send_msg_bounded
              writer
              (Protocol.Server_msg.Error
                 { seq = Some seq
                 ; message =
                     "Cannot import a deck while a rules game is starting or in progress"
                 }));
         return ())
       else (
         let auxiliary =
           if Protocol.Rules_mode.equal room.rules_mode Manual then `Ignore else `Rules
         in
         match%map Scryfall.resolve_sections ~auxiliary t.scryfall decklist_text with
         | Error err ->
           ignore
             (send_msg_bounded
                writer
                (Protocol.Server_msg.Error
                   { seq = Some seq; message = Error.to_string_hum err }))
         | Ok (commanders, mainboard, attractions, wishboard, warnings) ->
           if not (is_active_room t room)
           then
             ignore
               (send_msg_bounded
                  writer
                  (Protocol.Server_msg.Error
                     { seq = Some seq; message = "Room has been closed" }))
           else if Option.is_some room.rules_session || room.rules_starting
           then
             ignore
               (send_msg_bounded
                  writer
                  (Protocol.Server_msg.Error
                     { seq = Some seq
                     ; message =
                         "Cannot import a deck while a rules game is starting or in \
                          progress"
                     }))
           else (
             let total = List.length commanders + List.length mainboard in
             let cmd =
               Command.Load_deck { commanders; mainboard; shuffle_and_draw_opening }
             in
             match
               callbacks.apply_room_command_core
                 ~room
                 ~actor
                 ~ack_for_conn:(Some (conn_id, seq))
                 cmd
             with
             | Ok () ->
               if actor >= 0 && actor < Array.length room.last_imported_decks
               then room.last_imported_decks.(actor) <- Some (commanders, mainboard);
               if Protocol.Rules_mode.equal
                    room.rules_mode
                    Protocol.Rules_mode.Rules_enforced
                  && Option.is_none room.rules_session
                  && actor >= 0
                  && actor < 4
               then (
                 let deck_name = Bot_decks.commander_label commanders in
                 (match
                    Rules_deck.of_card_refs
                      ~name:deck_name
                      ~commanders
                      ~mainboard
                      ~attractions
                      ~wishboard
                      ()
                  with
                  | Ok prepared ->
                    room.rules_lobby_decks.(actor) <- Some prepared;
                    room.rules_lobby_deck_errors.(actor) <- None
                  | Error err ->
                    room.rules_lobby_decks.(actor) <- None;
                    room.rules_lobby_deck_errors.(actor) <- Some err);
                 persist_room_snapshot t room;
                 broadcast_rules_state t room)
               else if Option.is_none room.rules_session && actor >= 0 && actor < 4
               then (
                 room.rules_lobby_decks.(actor) <- None;
                 room.rules_lobby_deck_errors.(actor) <- None);
               let bracket =
                 Some (evaluate_imported_deck_bracket t ~commanders ~mainboard)
               in
               let coverage =
                 Some
                   (compute_deck_coverage
                      t
                      (commanders @ mainboard @ attractions @ wishboard))
               in
               ignore
                 (send_msg_bounded
                    writer
                    (Protocol.Server_msg.Import_result
                       { seq; imported_cards = total; warnings; bracket; coverage }))
             | Error err ->
               ignore
                 (send_msg_bounded
                    writer
                    (Protocol.Server_msg.Error
                       { seq = Some seq; message = Error.to_string_hum err })))))
;;

let handle_add_bot
  (t : manager_state)
  ~(callbacks : Callbacks.t)
  ~joined
  ~conn_id
  ~writer
  ~seq
  ~name
  ~persona
  ~engine
  ~deck
  ~spark_host
  =
  match joined with
  | None ->
    ignore
      (send_msg_bounded
         writer
         (Protocol.Server_msg.Error
            { seq = Some seq; message = "Must join a room before adding a bot" }));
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
      send_err "Spectators cannot add bots while human players are seated";
      return ())
    else (
      let sparky_config_res =
        match spark_host with
        | None | Some "" -> Ok t.sparky_config
        | Some raw ->
          (match Bot_seat.Sparky_config.validate_host raw with
           | Error _ as err -> err
           | Ok valid_host ->
             if t.allow_spark_host_override
             then
               if String.equal valid_host t.sparky_config.host
               then Ok t.sparky_config
               else
                 Ok
                   { t.sparky_config with
                     host = valid_host
                   ; api_key = None
                   ; allow_lan_http = false
                   }
             else
               Or_error.error_string
                 "Client-supplied spark_host overrides are disabled on this server")
      in
      match sparky_config_res with
      | Error err ->
        send_err (Error.to_string_hum err);
        return ()
      | Ok sparky_config ->
        if Protocol.Rules_mode.equal room.rules_mode Protocol.Rules_mode.Rules_enforced
        then
          if Option.is_some room.rules_session || room.rules_starting
          then (
            send_err "Cannot add bots while a rules game is starting or in progress";
            return ())
          else (
            let reusable_seat =
              List.find (rules_seat_indices room) ~f:(fun s ->
                s < State.player_count (History.state room.history)
                && (not (Hash_set.mem room.human_seats s))
                && Option.is_none room.rules_lobby_bots.(s)
                && Option.is_none room.rules_lobby_decks.(s))
            in
            if Option.is_none reusable_seat
               && State.player_count (History.state room.history)
                  >= rules_target_seats room
            then (
              send_err "No empty seats available in this room";
              return ())
            else (
              let%bind prepared_res =
                match deck with
                | Protocol.Bot_deck_source.Preset { preset_id } ->
                  (match
                     List.find t.presets ~f:(fun p -> String.equal p.id preset_id)
                   with
                   | None ->
                     return (Error (sprintf "Unknown bot preset deck '%s'" preset_id))
                   | Some preset -> Rules_deck.of_preset ~scryfall:t.scryfall preset)
                | Protocol.Bot_deck_source.Custom_decklist { decklist_text } ->
                  (match%map
                     Scryfall.resolve_sections ~auxiliary:`Rules t.scryfall decklist_text
                   with
                   | Error err -> Error (Error.to_string_hum err)
                   | Ok (commanders, mainboard, attractions, wishboard, _warnings) ->
                     let deck_name = Bot_decks.commander_label commanders in
                     Rules_deck.of_card_refs
                       ~name:deck_name
                       ~commanders
                       ~mainboard
                       ~attractions
                       ~wishboard
                       ())
              in
              match prepared_res with
              | Error msg ->
                send_err msg;
                return ()
              | Ok prepared ->
                let bot_name =
                  match Option.map name ~f:String.strip with
                  | Some s when not (String.is_empty s) -> s
                  | _ ->
                    sprintf
                      "%s (%s)"
                      (short_commander_name prepared.commander_name)
                      (Protocol.Bot_persona.to_label persona)
                in
                let%map seat_res =
                  Throttle.enqueue t.room_op_sequencer (fun () ->
                    if not (is_active_room t room)
                    then return (Error "Room has been closed")
                    else if not
                              (Protocol.Rules_mode.equal
                                 room.rules_mode
                                 Protocol.Rules_mode.Rules_enforced)
                    then
                      return
                        (Error "Room switched out of Rules-Enforced mode while adding bot")
                    else if Option.is_some room.rules_session || room.rules_starting
                    then
                      return
                        (Error
                           "Cannot add bots while a rules game is starting or in progress")
                    else if not (can_manage_bots room client)
                    then
                      return
                        (Error "Spectators cannot add bots while human players are seated")
                    else (
                      let reuse_seat =
                        List.find (rules_seat_indices room) ~f:(fun s ->
                          s < State.player_count (History.state room.history)
                          && (not (Hash_set.mem room.human_seats s))
                          && Option.is_none room.rules_lobby_bots.(s)
                          && Option.is_none room.rules_lobby_decks.(s))
                      in
                      return
                        (seat_rules_lobby_bot
                           t
                           ~room
                           ~reuse_seat
                           ~name:bot_name
                           ~persona
                           ~engine
                           ~sparky_config
                           ~prepared)))
                in
                (match seat_res with
                 | Error msg -> send_err msg
                 | Ok _seat ->
                   broadcast_room
                     room
                     ~new_logs:[]
                     ~new_events:[]
                     ~ack_for_conn:(Some (conn_id, seq));
                   broadcast_bots t room;
                   broadcast_rules_state t room)))
        else if State.player_count (History.state room.history) >= room.max_seats
        then (
          send_err "No empty seats available in this room";
          return ())
        else (
          match%bind resolve_bot_deck t deck with
          | Error err ->
            send_err (Error.to_string_hum err);
            return ()
          | Ok (deck_name, commander_name, deck_primer, commanders, mainboard) ->
            let bot_name =
              match Option.map name ~f:String.strip with
              | Some s when not (String.is_empty s) -> s
              | _ ->
                sprintf
                  "%s (%s)"
                  (short_commander_name commander_name)
                  (Protocol.Bot_persona.to_label persona)
            in
            let%bind local_seat_res =
              let%bind archive_res = ensure_archive_ready_for_write t room in
              match archive_res with
              | Error _ ->
                return
                  (Or_error.error_string
                     "Room storage could not archive prior failed recovery files; cannot \
                      add bots until disk storage is writable.")
              | Ok () ->
                Throttle.enqueue t.room_op_sequencer (fun () ->
                  if not (is_active_room t room)
                  then return (Or_error.error_string "Room has been closed")
                  else if (not
                             (Protocol.Rules_mode.equal
                                room.rules_mode
                                Protocol.Rules_mode.Manual))
                          || Option.is_some room.rules_session
                  then
                    return
                      (Or_error.error_string
                         "Room switched to Rules-Enforced mode while adding bot")
                  else if not (can_manage_bots room client)
                  then
                    return
                      (Or_error.error_string
                         "Spectators cannot add bots while human players are seated")
                  else
                    return
                      (callbacks.attach_local_seat_in_room
                         ~room
                         ~name:bot_name
                         ~is_bot:true))
            in
            (match local_seat_res with
             | Error err ->
               send_err (Error.to_string_hum err);
               return ()
             | Ok local_seat ->
               let transport =
                 Bot_seat.Transport.of_local_seat
                   ~seat:(Local_seat.seat local_seat)
                   ~updates:(Local_seat.updates local_seat)
                   ~unpack:(fun (u : Local_update.t) ->
                     u.version, u.view, u.log, u.events)
                   ~send_command:(Local_seat.send_command local_seat)
                   ~detach:(fun () -> Local_seat.detach local_seat)
               in
               let%map bot =
                 Bot_seat.spawn_with_transport
                   ~room_code:room.room_code
                   ~name:bot_name
                   ~persona
                   ~engine
                   ~deck_name
                   ~deck_primer
                   ~commanders
                   ~mainboard
                   ~sparky_config
                   ~think_delay:t.bot_think_delay
                   ~transport
                   ~on_status_change:(fun ~seat:_ ~status:_ ~paused:_ ->
                     if not room.closed then broadcast_bots t room)
                   ~on_stop:(fun ~seat ->
                     if Hashtbl.mem room.bots seat
                     then (
                       Hashtbl.remove room.bots seat;
                       if not room.closed then broadcast_bots t room))
                   ()
               in
               if not (is_active_room t room)
               then (
                 Bot_seat.stop bot;
                 send_err "Room has been closed")
               else if (not
                          (Protocol.Rules_mode.equal
                             room.rules_mode
                             Protocol.Rules_mode.Manual))
                       || Option.is_some room.rules_session
               then (
                 Bot_seat.stop bot;
                 send_err "Room switched to Rules-Enforced mode while adding bot")
               else if Bot_seat.is_stopped bot
               then send_err "Bot stopped before initialization completed"
               else (
                 let bot_seat = Bot_seat.seat bot in
                 Hashtbl.set room.bots ~key:bot_seat ~data:bot;
                 Hashtbl.set
                   room.manual_bot_configs
                   ~key:bot_seat
                   ~data:
                     { Persisted_manual_bot.seat = bot_seat
                     ; name = bot_name
                     ; persona
                     ; engine
                     ; deck_name
                     ; deck_primer
                     ; commanders
                     ; mainboard
                     ; sparky_config =
                         Rules_session.Persisted_state.Sparky_config_wire.of_config
                           sparky_config
                     ; paused = false
                     ; turn_bookkeeping = Bot_seat.turn_bookkeeping bot
                     };
                 if bot_seat >= 0 && bot_seat < Array.length room.last_imported_decks
                 then room.last_imported_decks.(bot_seat) <- Some (commanders, mainboard);
                 persist_room_snapshot t room;
                 maybe_pause_abandoned_bots room;
                 broadcast_bots t room))))
;;

let handle_control_bot (t : manager_state) ~joined ~writer ~seq ~seat ~action =
  match joined with
  | None ->
    ignore
      (send_msg_bounded
         writer
         (Protocol.Server_msg.Error
            { seq = Some seq; message = "Must join a room before controlling bots" }));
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
      send_err "Spectators cannot control bots while human players are seated";
      return ())
    else (
      match room.rules_session with
      | Some sess ->
        let res =
          match action with
          | Protocol.Bot_control_action.Pause -> Rules_session.pause_bot sess seat
          | Protocol.Bot_control_action.Resume -> Rules_session.resume_bot sess seat
          | Protocol.Bot_control_action.Remove ->
            Error "Cannot remove a bot during an active rules game (pause it instead)"
        in
        (match res with
         | Ok () ->
           broadcast_bots t room;
           broadcast_rules_state t room
         | Error msg -> send_err msg);
        return ()
      | None
        when Protocol.Rules_mode.equal room.rules_mode Protocol.Rules_mode.Rules_enforced
        ->
        if room.rules_starting
        then (
          send_err "Cannot modify lobby bots while starting a rules game";
          return ())
        else if seat < 0 || seat >= 4 || Option.is_none room.rules_lobby_bots.(seat)
        then (
          send_err (sprintf "No lobby bot at seat %d" (seat + 1));
          return ())
        else (
          (match action with
           | Protocol.Bot_control_action.Pause | Resume -> ()
           | Remove ->
             room.rules_lobby_bots.(seat) <- None;
             room.rules_lobby_decks.(seat) <- None;
             room.rules_lobby_deck_errors.(seat) <- None;
             if seat >= 0 && seat < Array.length room.last_imported_decks
             then room.last_imported_decks.(seat) <- None;
             room.seat_tokens
             <- List.filter room.seat_tokens ~f:(fun (s, _) -> not (Int.equal s seat));
             (* Rebuild a clean lobby History for remaining occupied seats so reclaiming
                the vacated seat never inherits the removed bot's hand, library, or logs. *)
             let seats_to_keep = Int.Hash_set.create () in
             for s = 0 to 3 do
               if Hash_set.mem room.human_seats s
                  || Option.is_some room.rules_lobby_bots.(s)
               then Hash_set.add seats_to_keep s
             done;
             Room_rules_lobby.rebuild_clean_lobby_history t room ~seats_to_keep;
             persist_room_snapshot t room;
             broadcast_room room ~new_logs:[] ~new_events:[] ~ack_for_conn:None);
          broadcast_bots t room;
          broadcast_rules_state t room;
          return ())
      | None ->
        (match Hashtbl.find room.bots seat with
         | None ->
           send_err (sprintf "No active bot at seat %d" (seat + 1));
           return ()
         | Some bot ->
           (match action with
            | Protocol.Bot_control_action.Pause ->
              Bot_seat.pause bot;
              Hashtbl.change room.manual_bot_configs seat ~f:(fun opt ->
                Option.map opt ~f:(fun cfg -> { cfg with paused = true }));
              persist_room_snapshot t room;
              broadcast_bots t room
            | Protocol.Bot_control_action.Resume ->
              Bot_seat.resume bot;
              Hashtbl.change room.manual_bot_configs seat ~f:(fun opt ->
                Option.map opt ~f:(fun cfg -> { cfg with paused = false }));
              persist_room_snapshot t room;
              broadcast_bots t room
            | Protocol.Bot_control_action.Remove ->
              (* Remove metadata and bot map entry BEFORE calling [Bot_seat.stop]
                 because [Bot_seat.stop] synchronously invokes [on_stop], which also
                 removes [seat] from [room.bots]. *)
              Hashtbl.remove room.bots seat;
              Hashtbl.remove room.manual_bot_configs seat;
              if seat >= 0 && seat < Array.length room.last_imported_decks
              then room.last_imported_decks.(seat) <- None;
              Bot_seat.stop bot;
              persist_room_snapshot t room;
              broadcast_bots t room);
           return ()))
;;

let handle_load_preset_deck
  (t : manager_state)
  ~(callbacks : Callbacks.t)
  ~joined
  ~conn_id
  ~writer
  ~seq
  ~preset_id
  =
  match joined with
  | None ->
    ignore
      (send_msg_bounded
         writer
         (Protocol.Server_msg.Error
            { seq = Some seq; message = "Must send Hello before loading a preset deck" }));
    return ()
  | Some (room, client) ->
    let send_err msg =
      ignore
        (send_msg_bounded
           writer
           (Protocol.Server_msg.Error { seq = Some seq; message = msg }))
    in
    (match client.viewer with
     | Viewer.Spectator ->
       send_err "Spectators cannot load preset decks";
       return ()
     | Viewer.Seat actor ->
       if Option.is_some room.rules_session || room.rules_starting
       then (
         send_err
           "Cannot load a preset deck while a rules game is starting or in progress";
         return ())
       else (
         match List.find t.presets ~f:(fun p -> String.equal p.id preset_id) with
         | None ->
           send_err (sprintf "Unknown preset deck '%s'" preset_id);
           return ()
         | Some preset ->
           if Protocol.Rules_mode.equal room.rules_mode Protocol.Rules_mode.Rules_enforced
           then
             if actor < 0 || actor >= 4
             then (
               send_err "Rules-Enforced Commander supports seats 1-4 only";
               return ())
             else (
               match%map Rules_deck.of_preset ~scryfall:t.scryfall preset with
               | Error msg ->
                 if is_active_room t room
                    && Option.is_none room.rules_session
                    && (not room.rules_starting)
                    && Protocol.Rules_mode.equal
                         room.rules_mode
                         Protocol.Rules_mode.Rules_enforced
                 then (
                   room.rules_lobby_decks.(actor) <- None;
                   room.rules_lobby_deck_errors.(actor) <- Some msg;
                   if actor >= 0 && actor < Array.length room.last_imported_decks
                   then room.last_imported_decks.(actor) <- None;
                   broadcast_rules_state t room);
                 send_err msg
               | Ok prepared ->
                 if not (is_active_room t room)
                 then send_err "Room has been closed"
                 else if Option.is_some room.rules_session || room.rules_starting
                 then
                   send_err
                     "Cannot load a preset deck while a rules game is starting or in \
                      progress"
                 else if not
                           (Protocol.Rules_mode.equal
                              room.rules_mode
                              Protocol.Rules_mode.Rules_enforced)
                 then send_err "Room mode changed while loading preset deck"
                 else (
                   room.rules_lobby_decks.(actor) <- Some prepared;
                   room.rules_lobby_deck_errors.(actor) <- None;
                   let commanders, mainboard = preview_cards_of_prepared prepared in
                   if actor >= 0 && actor < Array.length room.last_imported_decks
                   then room.last_imported_decks.(actor) <- Some (commanders, mainboard);
                   let total = List.length commanders + List.length mainboard in
                   let cmd =
                     Command.Load_deck
                       { commanders; mainboard; shuffle_and_draw_opening = false }
                   in
                   match
                     callbacks.apply_room_command_core
                       ~room
                       ~actor
                       ~ack_for_conn:(Some (conn_id, seq))
                       cmd
                   with
                   | Ok () ->
                     persist_room_snapshot t room;
                     broadcast_rules_state t room;
                     let bracket =
                       Some (evaluate_imported_deck_bracket t ~commanders ~mainboard)
                     in
                     let coverage =
                       Some
                         (compute_deck_coverage
                            t
                            (coverage_cards room actor commanders mainboard))
                     in
                     ignore
                       (send_msg_bounded
                          writer
                          (Protocol.Server_msg.Import_result
                             { seq
                             ; imported_cards = total
                             ; warnings = []
                             ; bracket
                             ; coverage
                             }))
                   | Error err -> send_err (Error.to_string_hum err)))
           else (
             match%map Bot_decks.resolve_preset ~scryfall:t.scryfall preset with
             | Error err -> send_err (Error.to_string_hum err)
             | Ok (commanders, mainboard, warnings) ->
               if not (is_active_room t room)
               then send_err "Room has been closed"
               else if Option.is_some room.rules_session || room.rules_starting
               then
                 send_err
                   "Cannot load a preset deck while a rules game is starting or in \
                    progress"
               else (
                 if actor >= 0 && actor < Array.length room.last_imported_decks
                 then room.last_imported_decks.(actor) <- Some (commanders, mainboard);
                 if Option.is_none room.rules_session && actor >= 0 && actor < 4
                 then (
                   room.rules_lobby_decks.(actor) <- None;
                   room.rules_lobby_deck_errors.(actor) <- None);
                 let total = List.length commanders + List.length mainboard in
                 let cmd =
                   Command.Load_deck
                     { commanders; mainboard; shuffle_and_draw_opening = true }
                 in
                 match
                   callbacks.apply_room_command_core
                     ~room
                     ~actor
                     ~ack_for_conn:(Some (conn_id, seq))
                     cmd
                 with
                 | Ok () ->
                   broadcast_rules_state t room;
                   let bracket =
                     Some (evaluate_imported_deck_bracket t ~commanders ~mainboard)
                   in
                   let coverage =
                     Some (compute_deck_coverage t (commanders @ mainboard))
                   in
                   ignore
                     (send_msg_bounded
                        writer
                        (Protocol.Server_msg.Import_result
                           { seq
                           ; imported_cards = total
                           ; warnings
                           ; bracket
                           ; coverage
                           }))
                 | Error err -> send_err (Error.to_string_hum err)))))
;;

let handle_set_max_seats (t : manager_state) ~joined ~conn_id ~writer ~seq ~max_seats =
  match joined with
  | None ->
    ignore
      (send_msg_bounded
         writer
         (Protocol.Server_msg.Error
            { seq = Some seq; message = "Must send Hello before changing table size" }));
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
      send_err "Spectators cannot change table size while human players are seated";
      return ())
    else if room.rules_starting
    then (
      send_err "Cannot change table size while starting a rules game";
      return ())
    else (
      let is_rules =
        Protocol.Rules_mode.equal room.rules_mode Protocol.Rules_mode.Rules_enforced
      in
      let min_allowed = Seat.min_seats in
      let max_allowed = if is_rules then 4 else Seat.max_seats in
      let active_session =
        match room.rules_session with
        | Some sess ->
          Protocol.Rules_game_phase.equal
            (Rules_session.phase sess)
            Protocol.Rules_game_phase.Active
        | None -> false
      in
      if active_session
      then (
        send_err "Cannot change table size while a rules game is active";
        return ())
      else if max_seats < min_allowed || max_seats > max_allowed
      then (
        send_err
          (sprintf "Table size must be between %d and %d players" min_allowed max_allowed);
        return ())
      else (
        let has_occupied_above =
          Hash_set.exists room.human_seats ~f:(fun s -> s >= max_seats)
          || Hashtbl.existsi room.bots ~f:(fun ~key:s ~data:_ -> s >= max_seats)
          || (is_rules
              && Array.existsi room.rules_lobby_bots ~f:(fun s b ->
                s >= max_seats && Option.is_some b))
        in
        if has_occupied_above
        then (
          send_err
            (sprintf
               "Remove seated players or bots above seat %d before shrinking table size"
               max_seats);
          return ())
        else (
          room.max_seats <- max_seats;
          ensure_persisted_initialized t room;
          record_journal_event t room (Journal_event.Max_seats_changed { max_seats });
          broadcast_room
            room
            ~new_logs:[]
            ~new_events:[]
            ~ack_for_conn:(Some (conn_id, seq));
          broadcast_rules_state t room;
          broadcast_bots t room;
          return ())))
;;

let max_compile_failure_entries = 512

let classify_compile_failure_diagnostic (err_msg : string) : Engine_upgrade.Diagnostic.t =
  let lower = String.lowercase err_msg in
  if String.is_substring lower ~substring:"unreachable"
     || String.is_substring lower ~substring:"timed out"
     || String.is_substring lower ~substring:"connection failed"
     || String.is_substring lower ~substring:"http "
  then Engine_upgrade.Diagnostic.Model_unavailable
  else if String.is_substring lower ~substring:"json"
          || String.is_substring lower ~substring:"missing choices"
  then Engine_upgrade.Diagnostic.Invalid_model_output
  else Engine_upgrade.Diagnostic.Validation_failed
;;

let record_compile_failure (t : manager_state) ~key (diag : Engine_upgrade.Diagnostic.t) =
  let module Dsl = Quadrille_rules.Cr_card_dsl in
  if not (String.is_empty key)
  then (
    let is_new = not (Hashtbl.mem t.last_compile_failures key) in
    Hashtbl.set t.last_compile_failures ~key ~data:(Dsl.Card_def.schema_version, diag);
    if is_new
    then (
      Queue.enqueue t.last_compile_failure_order key;
      while Queue.length t.last_compile_failure_order > max_compile_failure_entries do
        match Queue.dequeue t.last_compile_failure_order with
        | Some oldest -> Hashtbl.remove t.last_compile_failures oldest
        | None -> ()
      done))
;;

let max_compile_batch_size = 150

let card_face_gameplay_equal (a : Card_face.t) (b : Card_face.t) =
  String.equal a.name b.name
  && String.equal a.type_line b.type_line
  && String.equal a.mana_cost b.mana_cost
  && String.equal a.oracle_text b.oracle_text
  && Option.equal String.equal a.power b.power
  && Option.equal String.equal a.toughness b.toughness
  && Option.equal String.equal a.loyalty b.loyalty
;;

let canonical_card_matches_gameplay_fields ~(submitted : Card_ref.t) ~(canonical : Card_ref.t)
  =
  let module Dsl = Quadrille_rules.Cr_card_dsl in
  String.equal (Dsl.normalize_name submitted.name) (Dsl.normalize_name canonical.name)
  && String.equal submitted.type_line canonical.type_line
  && String.equal submitted.mana_cost canonical.mana_cost
  && String.equal submitted.oracle_text canonical.oracle_text
  && Option.equal String.equal submitted.power canonical.power
  && Option.equal String.equal submitted.toughness canonical.toughness
  && Option.equal String.equal submitted.loyalty canonical.loyalty
  && Int.equal submitted.cmc canonical.cmc
  && List.equal card_face_gameplay_equal submitted.faces canonical.faces
;;

let seat_deck_fingerprint (room : room) (seat : Seat.t) : string option =
  match seat_deck_cards room seat with
  | None -> None
  | Some (commanders, mainboard) ->
    let all_cards = coverage_cards room seat commanders mainboard in
    let raw =
      List.map all_cards ~f:(fun c -> Card_ref.yojson_of_t c |> Yojson.Safe.to_string)
      |> String.concat ~sep:"\n"
    in
    Some (Md5.digest_string raw |> Md5.to_hex)
;;

let report_of_compile_outcome (outcome : Card_compiler.compile_outcome)
  : Protocol.Compiled_card_report.t
  =
  let catalog_added, catalog_roles =
    match outcome.catalog_entry with
    | None -> false, []
    | Some entry ->
      let traits = Quadrille_core.Catalog.Traits.of_entry entry in
      true, List.map traits.roles ~f:Quadrille_core.Catalog.Role.to_string
  in
  let rules_status, rules_omissions =
    match outcome.rules_status with
    | `Already_builtin -> Protocol.Compiled_rules_status.Builtin, None
    | `Compiled_full -> Protocol.Compiled_rules_status.Full, None
    | `Compiled_partial note -> Protocol.Compiled_rules_status.Partial, Some note
    | `Failed _ -> Protocol.Compiled_rules_status.Failed, None
    | `Skipped -> Protocol.Compiled_rules_status.Skipped, None
  in
  { Protocol.Compiled_card_report.card_name = outcome.card_name
  ; catalog_added
  ; catalog_roles
  ; rules_status
  ; rules_omissions
  ; summary = outcome.summary
  ; sexp_preview = outcome.sexp_preview
  ; warnings = outcome.warnings
  }
;;

let handle_compile_missing_cards
  (t : manager_state)
  ~joined
  ~writer
  ~seq
  ~compile_catalog
  ~compile_rules
  ~target_seat
  =
  let send_err msg =
    ignore
      (send_msg_bounded
         writer
         (Protocol.Server_msg.Error { seq = Some seq; message = msg }))
  in
  match joined with
  | None ->
    send_err "Must send Hello before compiling missing cards";
    return ()
  | Some (room, client) ->
    if not (is_active_room t room)
    then (
      send_err "Room has been closed";
      return ())
    else if Option.is_some room.rules_session || room.rules_starting
    then (
      send_err "Cannot compile cards while a rules game is starting or in progress";
      return ())
    else if room.compiling_cards
    then (
      send_err "Card compilation is already in progress for this room";
      return ())
    else (
      let resolved_seat : (Seat.t, string) Result.t =
        match client.viewer, target_seat with
        | Viewer.Spectator, _ ->
          if not (can_manage_bots room client)
          then Error "Spectators cannot compile cards while human players are seated"
          else (
            match target_seat with
            | Some s when s >= 0 && s < Array.length room.last_imported_decks -> Ok s
            | Some _ -> Error "Invalid target seat"
            | None -> Error "Spectators must specify a target_seat to compile bot cards")
        | Viewer.Seat actor, None -> Ok actor
        | Viewer.Seat actor, Some s ->
          if s < 0 || s >= Array.length room.last_imported_decks
          then Error "Invalid target seat"
          else if Int.equal s actor || (can_manage_bots room client && is_bot_seat_in_room room s)
          then Ok s
          else Error "Can only compile cards for your own seat or a bot seat"
      in
      match resolved_seat with
      | Error msg ->
        send_err msg;
        return ()
      | Ok seat ->
        (match seat_deck_cards room seat with
         | None ->
           send_err "No deck is currently loaded for that seat";
           return ()
         | Some (commanders, mainboard) ->
           let module Dsl = Quadrille_rules.Cr_card_dsl in
           let seen = String.Hash_set.create () in
           let candidates =
             List.filter_map (coverage_cards room seat commanders mainboard) ~f:(fun card ->
               let key = Dsl.normalize_name card.name in
               if String.is_empty key || Hash_set.mem seen key
               then None
               else (
                 Hash_set.add seen key;
                 let need_cat =
                   compile_catalog
                   && not (Quadrille_core.Catalog.mem t.bracket_catalog card.name)
                 in
                 let need_rul =
                   if not compile_rules
                   then false
                   else (
                     match Quadrille_rules.Deck_support.resolve
                             ~extra_defs:t.cr_dsl_overlay
                             (Rules_deck.card_ref_to_enriched_oracle card) with
                     | Fallback _ -> true
                     | Builtin _ | Compiled _ -> false)
                 in
                 if need_cat || need_rul then Some (card, need_cat, need_rul) else None))
           in
           if List.is_empty candidates
           then (
             let updated_bracket =
               Some (evaluate_imported_deck_bracket t ~commanders ~mainboard)
             in
             let updated_coverage =
               Some
                 (compute_deck_coverage t (coverage_cards room seat commanders mainboard))
             in
             ignore
               (send_msg_bounded
                  writer
                  (Protocol.Server_msg.Compile_missing_result
                     { seq
                     ; catalog_added = 0
                     ; rules_compiled = 0
                     ; rules_failed = 0
                     ; results = []
                     ; updated_bracket
                     ; updated_coverage
                     ; warnings = []
                     }));
             return ())
           else (
             room.compiling_cards <- true;
             if Protocol.Rules_mode.equal
                  room.rules_mode
                  Protocol.Rules_mode.Rules_enforced
             then broadcast_rules_state t room;
             don't_wait_for
               (Monitor.protect
                  ~finally:(fun () ->
                    room.compiling_cards <- false;
                    if is_active_room t room
                       && Protocol.Rules_mode.equal
                            room.rules_mode
                            Protocol.Rules_mode.Rules_enforced
                    then broadcast_rules_state t room;
                    return ())
                  (fun () ->
                    let last_progress_sent = ref Time_ns.epoch in
                    let send_progress ~completed ~total ~current_card ~stage =
                      let now = Time_ns.now () in
                      let elapsed = Time_ns.diff now !last_progress_sent in
                      let should_send =
                        completed = 0
                        || completed >= total
                        || Time_ns.Span.(elapsed >= Time_ns.Span.of_ms 150.0)
                      in
                      if should_send
                         && is_active_room t room
                         && (not (Pipe.is_closed writer))
                         && Pipe.length writer < max_outbound_queue - 16
                      then (
                        last_progress_sent := now;
                        ignore
                          (send_msg_bounded
                             writer
                             (Protocol.Server_msg.Compile_missing_progress
                                { seq; completed; total; current_card; stage })))
                    in
                    send_progress
                      ~completed:0
                      ~total:(Int.min (List.length candidates) max_compile_batch_size)
                      ~current_card:None
                      ~stage:Protocol.Compile_stage.Fetching_rulings;
                    (* Verify candidates in bounded Scryfall windows BEFORE capping to
                       [max_compile_batch_size] so forged/unverified Load_deck cards can
                       never starve later valid cards or pollute the global cache. *)
                    let rec verify_compile_windows ~verified ~unverified ~warns ~remaining =
                      if List.length verified >= max_compile_batch_size
                         || List.is_empty remaining
                      then
                        return
                          ( List.rev verified
                          , List.rev unverified
                          , List.rev warns
                          , List.length remaining )
                      else (
                        let chunk = List.take remaining max_compile_batch_size in
                        let rest = List.drop remaining max_compile_batch_size in
                        let chunk_names =
                          List.map chunk ~f:(fun ((card : Card_ref.t), _, _) -> card.name)
                        in
                        let%bind resolved_map, _ =
                          Scryfall.resolve_names t.scryfall chunk_names
                        in
                        let v_chunk, u_chunk, w_chunk =
                          List.fold
                            chunk
                            ~init:([], [], [])
                            ~f:(fun
                                 (v_acc, u_acc, w_acc)
                                 ((card : Card_ref.t), need_catalog, need_rules) ->
                              let lookup_key = String.lowercase (String.strip card.name) in
                              let canonical_opt =
                                match Map.find resolved_map lookup_key with
                                | Some canonical
                                  when canonical_card_matches_gameplay_fields
                                         ~submitted:card
                                         ~canonical -> Some canonical
                                | _ -> None
                              in
                              match canonical_opt with
                              | Some canonical ->
                                (canonical, need_catalog, need_rules) :: v_acc, u_acc, w_acc
                              | None ->
                                let msg =
                                  sprintf
                                    "Skipped global compilation for unverified custom \
                                     card %S"
                                    card.name
                                in
                                let outcome : Card_compiler.compile_outcome =
                                  { card_name = card.name
                                  ; source_card = card
                                  ; catalog_entry = None
                                  ; rules_def = None
                                  ; rules_status =
                                      (if need_rules
                                       then `Failed "Unverified custom card metadata"
                                       else `Skipped)
                                  ; summary =
                                      "Unverified custom card (not promoted globally)"
                                  ; sexp_preview = None
                                  ; ir_source = None
                                  ; warnings = [ msg ]
                                  }
                                in
                                v_acc, outcome :: u_acc, msg :: w_acc)
                        in
                        let v_chunk = List.rev v_chunk in
                        let slots_left = max_compile_batch_size - List.length verified in
                        let take_now = List.take v_chunk slots_left in
                        let overflow = List.drop v_chunk slots_left in
                        let verified = List.rev_append take_now verified in
                        let unverified = List.rev_append (List.rev u_chunk) unverified in
                        let warns = List.rev_append (List.rev w_chunk) warns in
                        if List.length verified >= max_compile_batch_size
                        then
                          return
                            ( List.rev verified
                            , List.rev unverified
                            , List.rev warns
                            , List.length overflow + List.length rest )
                        else
                          verify_compile_windows
                            ~verified
                            ~unverified
                            ~warns
                            ~remaining:rest)
                    in
                    let%bind ( verified_candidates
                             , unverified_outcomes
                             , unverified_warnings
                             , remaining_after_batch )
                      =
                      verify_compile_windows
                        ~verified:[]
                        ~unverified:[]
                        ~warns:[]
                        ~remaining:candidates
                    in
                    let batch_warnings =
                      if remaining_after_batch > 0
                      then
                        [ sprintf
                            "Batch capped at %d verified cards (%d additional missing \
                             cards remain — run again to continue)."
                            max_compile_batch_size
                            remaining_after_batch
                        ]
                      else []
                    in
                    let%bind requests =
                      Deferred.List.map
                        ~how:`Sequential
                        verified_candidates
                        ~f:(fun (card, need_catalog, need_rules) ->
                          let%map rulings =
                            if need_rules
                               && (not (Dsl.has_builtin card.name))
                               && Option.is_none (Card_compiler.try_fast_path_rules card)
                            then
                              Scryfall.fetch_rulings
                                t.scryfall
                                ~scryfall_id:card.scryfall_id
                            else return []
                          in
                          { Card_compiler.card; need_catalog; need_rules; rulings })
                    in
                    let%bind compiled_outcomes =
                      Card_compiler.compile_batch
                        t.card_compiler
                        ~on_progress:(fun ~completed ~total ~current_card ~stage ->
                          send_progress ~completed ~total ~current_card ~stage)
                        requests
                    in
                    let outcomes = compiled_outcomes @ unverified_outcomes in
                    let catalog_added = ref 0 in
                    let rules_compiled = ref 0 in
                    let rules_failed = ref 0 in
                    List.iter compiled_outcomes ~f:(fun outcome ->
                      Option.iter outcome.catalog_entry ~f:(fun entry ->
                        Quadrille_core.Catalog.add t.bracket_catalog entry;
                        let key = String.lowercase (String.strip entry.name) in
                        t.catalog_overlay_entries
                        <- Map.set t.catalog_overlay_entries ~key ~data:entry;
                        incr catalog_added);
                      Option.iter outcome.rules_def ~f:(fun def ->
                        let key = Dsl.normalize_name def.name in
                        if not (String.is_empty key)
                        then (
                          t.cr_dsl_overlay <- Map.set t.cr_dsl_overlay ~key ~data:def;
                          Hashtbl.remove t.last_compile_failures key);
                        let card_key = Dsl.normalize_name outcome.source_card.name in
                        if not (String.is_empty card_key)
                        then (
                          t.cr_dsl_overlay
                          <- Map.set t.cr_dsl_overlay ~key:card_key ~data:def;
                          Hashtbl.remove t.last_compile_failures card_key);
                        (match outcome.ir_source with
                         | Some source ->
                           t.cr_dsl_ir_cache
                           <- Map.set
                                t.cr_dsl_ir_cache
                                ~key:card_key
                                ~data:
                                  { card = outcome.source_card
                                  ; source
                                  ; effective_coverage = Some def.coverage
                                  }
                         | None ->
                           (* Drop any stale IR source if a definition was replaced without
                              a reproducible source. *)
                           t.cr_dsl_ir_cache <- Map.remove t.cr_dsl_ir_cache card_key);
                        incr rules_compiled);
                      match outcome.rules_status with
                      | `Failed err ->
                        incr rules_failed;
                        let card_key = Dsl.normalize_name outcome.source_card.name in
                        record_compile_failure
                          t
                          ~key:card_key
                          (classify_compile_failure_diagnostic err)
                      | `Already_builtin
                      | `Compiled_full
                      | `Compiled_partial _
                      | `Skipped -> ());
                    List.iter unverified_outcomes ~f:(fun outcome ->
                      match outcome.rules_status with
                      | `Failed _ -> incr rules_failed
                      | _ -> ());
                    if !rules_compiled > 0
                    then t.cr_dsl_overlay <- Dsl.normalize_extra_defs t.cr_dsl_overlay;
                    let%bind () =
                      if !catalog_added > 0
                      then persist_catalog_overlay t
                      else return ()
                    in
                    let%map persist_warnings =
                      if !rules_compiled > 0
                      then (
                        match%map persist_cr_dsl_state t with
                        | Ok () -> []
                        | Error err ->
                          [ sprintf
                              "Warning: compiled rules could not be saved to disk (%s)"
                              (Error.to_string_hum err)
                          ])
                      else return []
                    in
                    let all_warnings =
                      batch_warnings @ unverified_warnings @ persist_warnings
                    in
                    if is_active_room t room
                    then (
                      let updated_bracket, updated_coverage =
                        match seat_deck_cards room seat with
                        | Some (cur_cmd, cur_main) ->
                          let cov =
                            compute_deck_coverage
                              t
                              (coverage_cards room seat cur_cmd cur_main)
                          in
                          let cov =
                            { cov with
                              upgrade_webhook_configured =
                                can_viewer_request_engine_upgrade
                                  t
                                  room
                                  ~viewer:client.viewer
                                  ~target_seat:seat
                            }
                          in
                          ( Some
                              (evaluate_imported_deck_bracket
                                 t
                                 ~commanders:cur_cmd
                                 ~mainboard:cur_main)
                          , Some cov )
                        | None -> None, None
                      in
                      let results = List.map outcomes ~f:report_of_compile_outcome in
                      if not (Pipe.is_closed writer)
                      then
                        ignore
                          (send_msg_bounded
                             writer
                             (Protocol.Server_msg.Compile_missing_result
                                { seq
                                ; catalog_added = !catalog_added
                                ; rules_compiled = !rules_compiled
                                ; rules_failed = !rules_failed
                                ; results
                                ; updated_bracket
                                ; updated_coverage
                                ; warnings = all_warnings
                                })))));
             return ())))
;;

let handle_request_engine_upgrade
  (t : manager_state)
  ~joined
  ~writer
  ~seq
  ~target_seat
  =
  let send_err msg =
    if not (Pipe.is_closed writer)
    then
      ignore
        (send_msg_bounded
           writer
           (Protocol.Server_msg.Error { seq = Some seq; message = msg }))
  in
  match joined with
  | None ->
    send_err "Must send Hello before requesting an engine upgrade";
    return ()
  | Some (room, client) ->
    if not (is_active_room t room)
    then (
      send_err "Room has been closed";
      return ())
    else if not (Engine_upgrade.is_configured t.engine_upgrade)
    then (
      send_err "Engine upgrade webhook is not configured on this server";
      return ())
    else if not t.allow_seated_engine_upgrade
    then (
      send_err "Engine upgrade requests are not enabled for room clients on this server";
      return ())
    else if Option.is_some room.rules_session || room.rules_starting
    then (
      send_err
        "Cannot request an engine upgrade while a rules game is starting or in progress";
      return ())
    else (
      (* Spectators can never submit engine upgrades, even in rooms with no human seats. *)
      let resolved_seat : (Seat.t, string) Result.t =
        match client.viewer, target_seat with
        | Viewer.Spectator, _ ->
          Error "Only seated players can request engine upgrades"
        | Viewer.Seat actor, None ->
          if can_viewer_request_engine_upgrade t room ~viewer:client.viewer ~target_seat:actor
          then Ok actor
          else Error "Not authorized to request engine upgrades"
        | Viewer.Seat _actor, Some s ->
          if s < 0 || s >= Array.length room.last_imported_decks
          then Error "Invalid target seat"
          else if can_viewer_request_engine_upgrade t room ~viewer:client.viewer ~target_seat:s
          then Ok s
          else Error "Can only request engine upgrades for your own seat or a bot seat"
      in
      match resolved_seat with
      | Error msg ->
        send_err msg;
        return ()
      | Ok seat ->
        (match seat_deck_cards room seat, seat_deck_fingerprint room seat with
         | None, _ | _, None ->
           send_err "No deck is currently loaded for that seat";
           return ()
         | Some (commanders, mainboard), Some initial_deck_fp ->
           let module Dsl = Quadrille_rules.Cr_card_dsl in
           let conn_id = client.id in
           let expected_viewer = client.viewer in
           let validate_still_valid () =
             if not (is_active_room t room)
             then Error "Room has been closed"
             else if Option.is_some room.rules_session || room.rules_starting
             then
               Error
                 "Cannot request an engine upgrade while a rules game is starting or in \
                  progress"
             else (
               match Hashtbl.find room.clients conn_id with
               | None -> Error "Client disconnected before engine upgrade completed"
               | Some cur_client
                 when not (Viewer.equal cur_client.viewer expected_viewer) ->
                 Error "Client seat changed while engine upgrade was preparing"
               | Some cur_client ->
                 if not
                      (can_viewer_request_engine_upgrade
                         t
                         room
                         ~viewer:cur_client.viewer
                         ~target_seat:seat)
                 then Error "No longer authorized to request engine upgrades for this seat"
                 else (
                   match seat_deck_fingerprint room seat with
                   | Some fp when String.equal fp initial_deck_fp -> Ok ()
                   | _ ->
                     Error "Deck changed while preparing engine upgrade; please retry"))
           in
           let diagnostic_if_still_needed (canonical : Card_ref.t) =
             let key = Dsl.normalize_name canonical.name in
             let oracle = Rules_deck.card_ref_to_enriched_oracle canonical in
             match
               Quadrille_rules.Deck_support.resolve ~extra_defs:t.cr_dsl_overlay oracle
             with
             | Fallback _ ->
               let stored =
                 match Hashtbl.find t.last_compile_failures key with
                 | Some (sv, diag) when Int.equal sv Dsl.Card_def.schema_version -> diag
                 | _ -> Engine_upgrade.Diagnostic.Uncompiled_fallback
               in
               Some stored
             | Builtin def | Compiled def ->
               (match def.coverage with
                | Full -> None
                | Partial _ -> Some Engine_upgrade.Diagnostic.Partial_rules_omission
                | Fallback -> Some Engine_upgrade.Diagnostic.Uncompiled_fallback)
           in
           let collect_candidates cards =
             let seen = String.Hash_set.create () in
             List.filter_map cards ~f:(fun (card : Card_ref.t) ->
               let key = Dsl.normalize_name card.name in
               if String.is_empty key || Hash_set.mem seen key
               then None
               else (
                 Hash_set.add seen key;
                 Option.map (diagnostic_if_still_needed card) ~f:(fun _ -> card)))
           in
           let initial_candidates =
             collect_candidates (coverage_cards room seat commanders mainboard)
           in
           let already_names =
             Engine_upgrade.requested_cards_in
               t.engine_upgrade
               (List.map initial_candidates ~f:(fun c -> c.name))
             |> String.Set.of_list
           in
           let unsubmitted_candidates =
             List.filter initial_candidates ~f:(fun c -> not (Set.mem already_names c.name))
           in
           let capped_already = Set.to_list already_names in
           (* Run admission throttle, Scryfall verification, rulings fetch, and webhook
              POST off the WS read loop so the connection stays responsive and bounded. *)
           don't_wait_for
             (match%map
                Monitor.try_with (fun () ->
                  if List.is_empty unsubmitted_candidates
                  then (
                    let message =
                      if List.is_empty capped_already
                      then "No unsupported cards need an engine upgrade"
                      else
                        sprintf
                          "Already requested engine upgrade for %d %s"
                          (List.length capped_already)
                          (if List.length capped_already = 1 then "card" else "cards")
                    in
                    return
                      (Ok
                         { Engine_upgrade.Submit_result.submitted_cards = []
                         ; already_requested_cards = capped_already
                         ; message
                         }))
                  else (
                    match%bind
                      Engine_upgrade.try_acquire_job t.engine_upgrade (fun () ->
                        (* Scan all unsubmitted candidates in bounded 25-card verification
                           windows until [max_batch_size] verified eligible cards are
                           collected, so unverifiable cards can never starve later valid
                           cards regardless of deck size. *)
                        let rec verify_windows ~collected ~rejected ~remaining =
                          if List.length collected >= Engine_upgrade.max_batch_size
                             || List.is_empty remaining
                          then
                            return
                              ( List.rev collected
                              , List.rev rejected
                              , List.length remaining )
                          else (
                            let chunk = List.take remaining Engine_upgrade.max_batch_size in
                            let rest = List.drop remaining Engine_upgrade.max_batch_size in
                            let%bind v_chunk, r_chunk =
                              Engine_upgrade.Verified_card.verify_batch
                                ~scryfall:t.scryfall
                                chunk
                            in
                            let eligible_chunk =
                              List.filter_map v_chunk ~f:(fun vcard ->
                                let canonical =
                                  Engine_upgrade.Verified_card.card_ref vcard
                                in
                                Option.map
                                  (diagnostic_if_still_needed canonical)
                                  ~f:(fun diag -> vcard, diag))
                            in
                            let slots_left =
                              Engine_upgrade.max_batch_size - List.length collected
                            in
                            let take_now = List.take eligible_chunk slots_left in
                            let overflow = List.drop eligible_chunk slots_left in
                            let collected = List.rev_append take_now collected in
                            let rejected = List.rev_append r_chunk rejected in
                            if List.length collected >= Engine_upgrade.max_batch_size
                            then
                              return
                                ( List.rev collected
                                , List.rev rejected
                                , List.length overflow + List.length rest )
                            else verify_windows ~collected ~rejected ~remaining:rest)
                        in
                        let%bind verified_batch, rejected_names, remaining_after_batch =
                          verify_windows
                            ~collected:[]
                            ~rejected:[]
                            ~remaining:unsubmitted_candidates
                        in
                        if List.is_empty verified_batch && not (List.is_empty rejected_names)
                        then
                          return
                            (Error
                               (sprintf
                                  "Could not verify %d card(s) against Scryfall (%s)"
                                  (List.length rejected_names)
                                  (String.concat ~sep:", " (List.take rejected_names 3))))
                        else (
                          let%bind gaps_precheck =
                            Deferred.List.map
                              ~how:`Sequential
                              verified_batch
                              ~f:(fun (card, diagnostic) ->
                                let sid =
                                  Some (Engine_upgrade.Verified_card.scryfall_id card)
                                in
                                let%map rulings =
                                  Scryfall.fetch_rulings t.scryfall ~scryfall_id:sid
                                in
                                { Engine_upgrade.Card_gap.card; diagnostic; rulings })
                          in
                          (* Revalidate room, viewer, authorization, deck fingerprint, AND
                             current coverage immediately before submitting the webhook. *)
                          match validate_still_valid () with
                          | Error _ as err -> return err
                          | Ok () ->
                            let fresh_gaps =
                              List.filter_map gaps_precheck ~f:(fun gap ->
                                let canonical =
                                  Engine_upgrade.Verified_card.card_ref gap.card
                                in
                                Option.map
                                  (diagnostic_if_still_needed canonical)
                                  ~f:(fun diagnostic -> { gap with diagnostic }))
                            in
                            if List.is_empty fresh_gaps
                            then (
                              let message =
                                if List.is_empty capped_already
                                then "All selected cards are now supported"
                                else
                                  sprintf
                                    "Already requested engine upgrade for %d %s"
                                    (List.length capped_already)
                                    (if List.length capped_already = 1
                                     then "card"
                                     else "cards")
                              in
                              return
                                (Ok
                                   { Engine_upgrade.Submit_result.submitted_cards = []
                                   ; already_requested_cards = capped_already
                                   ; message
                                   }))
                            else (
                              match%map
                                Engine_upgrade.submit t.engine_upgrade fresh_gaps
                              with
                              | Error _ as err -> err
                              | Ok res ->
                                let all_already =
                                  capped_already @ res.already_requested_cards
                                  |> List.dedup_and_sort ~compare:String.compare
                                in
                                let notes =
                                  List.filter_opt
                                    [ (if remaining_after_batch > 0
                                       then
                                         Some
                                           (sprintf
                                              "%d more remaining"
                                              remaining_after_batch)
                                       else None)
                                    ; (if not (List.is_empty rejected_names)
                                       then
                                         Some
                                           (sprintf
                                              "%d unverified skipped"
                                              (List.length rejected_names))
                                       else None)
                                    ]
                                in
                                let suffix =
                                  match notes with
                                  | [] -> ""
                                  | parts -> sprintf " (%s)" (String.concat ~sep:", " parts)
                                in
                                Ok
                                  { res with
                                    already_requested_cards = all_already
                                  ; message = res.message ^ suffix
                                  })))
                    with
                    | Error busy_msg -> return (Error busy_msg)
                    | Ok res -> return res))
              with
              | Error exn ->
                Log.Global.error
                  "Unhandled exception in engine upgrade request: %s"
                  (Exn.to_string exn);
                send_err "Engine upgrade request failed unexpectedly"
              | Ok (Error msg) -> send_err msg
              | Ok (Ok { submitted_cards; already_requested_cards; message }) ->
                (match validate_still_valid () with
                 | Error reason ->
                   (* Always deliver a sequence-correlated terminal acknowledgement without
                      stale coverage or card details so the requester's UI never locks. *)
                   if not (Pipe.is_closed writer)
                   then
                     ignore
                       (send_msg_bounded
                          writer
                          (Protocol.Server_msg.Engine_upgrade_result
                             { seq
                             ; submitted_cards = []
                             ; already_requested_cards = []
                             ; message =
                                 sprintf
                                   "Engine upgrade completed, but room state changed (%s)"
                                   reason
                             ; updated_coverage = None
                             }))
                 | Ok () ->
                   let updated_coverage =
                     match seat_deck_cards room seat with
                     | Some (cur_cmd, cur_main) ->
                       let cov =
                         compute_deck_coverage
                           t
                           (coverage_cards room seat cur_cmd cur_main)
                       in
                       Some
                         { cov with
                           upgrade_webhook_configured =
                             can_viewer_request_engine_upgrade
                               t
                               room
                               ~viewer:expected_viewer
                               ~target_seat:seat
                         }
                     | None -> None
                   in
                   if Protocol.Rules_mode.equal
                        room.rules_mode
                        Protocol.Rules_mode.Rules_enforced
                   then broadcast_rules_state t room;
                   if not (Pipe.is_closed writer)
                   then
                     ignore
                       (send_msg_bounded
                          writer
                          (Protocol.Server_msg.Engine_upgrade_result
                             { seq
                             ; submitted_cards
                             ; already_requested_cards
                             ; message
                             ; updated_coverage
                             }))));
           return ()))
;;

let handle_connection (t : manager_state) ~(callbacks : Callbacks.t) ~reader ~writer =
  let conn_id = !(t.next_conn_id) in
  incr t.next_conn_id;
  let joined : (room * client_conn) option ref = ref None in
  let detach () =
    match !joined with
    | Some (room, client) ->
      Hashtbl.remove room.clients client.id;
      Hashtbl.remove room.pending_rules_acks client.id;
      joined := None;
      if room.restored_from_legacy && not (Hashtbl.is_empty room.clients)
      then broadcast_rules_state t room;
      maybe_pause_abandoned_bots room;
      cleanup_room_if_unused t room
    | None -> ()
  in
  Monitor.protect
    ~finally:(fun () ->
      detach ();
      return ())
    (fun () ->
      Pipe.iter reader ~f:(fun raw ->
        if String.length raw > max_inbound_message_bytes
        then (
          ignore
            (send_msg_bounded
               writer
               (Protocol.Server_msg.Error
                  { seq = None
                  ; message =
                      sprintf
                        "Message exceeds maximum size (%d bytes)"
                        max_inbound_message_bytes
                  }));
          return ())
        else (
          match Protocol.decode_client_msg raw with
          | Error err ->
            ignore
              (send_msg_bounded
                 writer
                 (Protocol.Server_msg.Error
                    { seq = None
                    ; message =
                        sprintf "Invalid message JSON: %s" (Error.to_string_hum err)
                    }));
            return ()
          | Ok (Protocol.Client_msg.Ping { ts }) ->
            ignore (send_msg_bounded writer (Protocol.Server_msg.Pong { ts }));
            return ()
          | Ok (Protocol.Client_msg.List_bot_presets { seq = _ }) ->
            (match !joined with
             | Some (room, _) -> ignore (send_msg_bounded writer (bots_msg t room))
             | None ->
               ignore
                 (send_msg_bounded
                    writer
                    (Protocol.Server_msg.Bots
                       { bots = []
                       ; max_seats = 4
                       ; sparky_default_host = sparky_default_host t
                       ; presets = t.preset_summaries
                       ; has_human_players = false
                       })));
            return ()
          | Ok
              (Protocol.Client_msg.Hello
                { room = room_code; name; token; max_seats; as_spectator }) ->
            detach ();
            (match%map
               callbacks.with_or_create_room ~room_code ~max_seats ~f:(fun room ->
                 let client =
                   callbacks.join_room ~room ~conn_id ~writer ~name ~token ~as_spectator
                 in
                 Ok (room, client))
             with
             | Error err ->
               ignore
                 (send_msg_bounded
                    writer
                    (Protocol.Server_msg.Error
                       { seq = None; message = Error.to_string_hum err }))
             | Ok (room, client) -> joined := Some (room, client))
          | Ok (Protocol.Client_msg.Command { seq; command }) ->
            handle_command t ~callbacks ~joined:!joined ~conn_id ~writer ~seq ~command
          | Ok
              (Protocol.Client_msg.Import_deck
                { seq; decklist_text; shuffle_and_draw_opening }) ->
            handle_import_deck
              t
              ~callbacks
              ~joined:!joined
              ~conn_id
              ~writer
              ~seq
              ~decklist_text
              ~shuffle_and_draw_opening
          | Ok
              (Protocol.Client_msg.Add_bot
                { seq; name; persona; engine; deck; spark_host }) ->
            handle_add_bot
              t
              ~callbacks
              ~joined:!joined
              ~conn_id
              ~writer
              ~seq
              ~name
              ~persona
              ~engine
              ~deck
              ~spark_host
          | Ok (Protocol.Client_msg.Control_bot { seq; seat; action }) ->
            handle_control_bot t ~joined:!joined ~writer ~seq ~seat ~action
          | Ok (Protocol.Client_msg.Init_rules_mode { seq; mode }) ->
            handle_init_rules_mode t ~joined:!joined ~conn_id ~writer ~seq ~mode
          | Ok (Protocol.Client_msg.Set_rules_mode { seq; mode }) ->
            handle_set_rules_mode t ~joined:!joined ~conn_id ~writer ~seq ~mode
          | Ok (Protocol.Client_msg.Load_preset_deck { seq; preset_id }) ->
            handle_load_preset_deck
              t
              ~callbacks
              ~joined:!joined
              ~conn_id
              ~writer
              ~seq
              ~preset_id
          | Ok (Protocol.Client_msg.Fill_bots_and_start_rules { seq; engine }) ->
            handle_fill_bots_and_start_rules
              t
              ~joined:!joined
              ~conn_id
              ~writer
              ~seq
              ~engine
          | Ok (Protocol.Client_msg.Start_rules_game { seq; seed }) ->
            handle_start_rules_game t ~joined:!joined ~conn_id ~writer ~seq ~seed
          | Ok (Protocol.Client_msg.Preview_payment { seq; decision_id; payment }) ->
            handle_preview_payment ~joined:!joined ~writer ~seq ~decision_id ~payment
          | Ok (Protocol.Client_msg.Rules_action { seq; decision_id; action }) ->
            handle_rules_action ~joined:!joined ~conn_id ~writer ~seq ~decision_id ~action
          | Ok (Protocol.Client_msg.Set_rules_standing_yield { seq; standing_yield }) ->
            handle_set_rules_standing_yield
              ~joined:!joined
              ~conn_id
              ~writer
              ~seq
              ~standing_yield
          | Ok (Protocol.Client_msg.Set_rules_hold_priority { seq; hold_priority }) ->
            handle_set_rules_hold_priority
              ~joined:!joined
              ~conn_id
              ~writer
              ~seq
              ~hold_priority
          | Ok (Protocol.Client_msg.Set_max_seats { seq; max_seats }) ->
            handle_set_max_seats t ~joined:!joined ~conn_id ~writer ~seq ~max_seats
          | Ok
              (Protocol.Client_msg.Compile_missing_cards
                { seq; compile_catalog; compile_rules; target_seat }) ->
            handle_compile_missing_cards
              t
              ~joined:!joined
              ~writer
              ~seq
              ~compile_catalog
              ~compile_rules
              ~target_seat
          | Ok (Protocol.Client_msg.Request_engine_upgrade { seq; target_seat }) ->
            handle_request_engine_upgrade t ~joined:!joined ~writer ~seq ~target_seat
          | Ok (Protocol.Client_msg.Reset_to_rules_lobby { seq }) ->
            handle_reset_to_rules_lobby t ~joined:!joined ~conn_id ~writer ~seq)))
;;

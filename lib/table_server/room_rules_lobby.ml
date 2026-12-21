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
  let deck_name = Bot_decks.commander_label ~default:"Imported Deck" commanders in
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

let preview_cards_of_prepared = Rules_deck.preview_cards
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
          let tok = generate_token () in
          room.seat_tokens <- room.seat_tokens @ [ seat, tok ];
          room.history <- next_history;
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
       | Ok (next_history, _logs, _events) -> room.history <- next_history
       | Error _ -> ());
      (* Persist player allocation, bot metadata, and deck in a single atomic snapshot
         so a crash mid-creation never leaves an unowned seat in the WAL. *)
      persist_room_snapshot t room;
      Ok seat)
;;

let make_rules_session_callbacks
  (t : manager_state)
  (room : room)
  (session_ref : Rules_session.t option ref)
  =
  let is_current_session () =
    (not room.closed)
    &&
    match !session_ref, room.rules_session with
    | Some expected, Some cur -> phys_equal expected cur
    | _ -> false
  in
  let on_update ~new_logs =
    if is_current_session ()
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
      broadcast_rules_state t room)
  in
  let on_bots_changed () =
    if is_current_session ()
    then (
      broadcast_bots t room;
      broadcast_rules_state t room)
  in
  let on_persist_event (ev : Rules_session.Persist_event.t) =
    if is_current_session ()
    then (
      let payload =
        match ev with
        | Rules_session.Persist_event.Steps { steps; version } ->
          Journal_event.Rules_steps_appended { steps; version = Some version }
        | Rules_session.Persist_event.Chat
            { after_step_count; after_engine_event_seq; seat; message; version } ->
          Journal_event.Rules_chat_added
            { after_step_count
            ; after_engine_event_seq
            ; seat
            ; message
            ; version = Some version
            }
        | Rules_session.Persist_event.Bot_paused { seat; paused } ->
          Journal_event.Rules_bot_paused { seat; paused }
        | Rules_session.Persist_event.Finished { outcome; version } ->
          Journal_event.Rules_session_finished { outcome; version = Some version }
      in
      record_journal_event t room payload)
  in
  on_update, on_bots_changed, on_persist_event
;;

let sanitize_persisted_session_sparky
  (t : manager_state)
  (persisted : Rules_session.Persisted_state.t)
  : Rules_session.Persisted_state.t
  =
  let seats =
    List.map persisted.seats ~f:(fun s ->
      let bot =
        Option.map s.bot ~f:(fun b ->
          let sparky_config =
            resolve_restored_sparky_config t b.sparky_config
            |> Rules_session.Persisted_state.Sparky_config_wire.of_config
          in
          { b with sparky_config })
      in
      { s with bot })
  in
  { persisted with seats }
;;

let restore_rules_session_in_room
  (t : manager_state)
  ~(room : room)
  ~(persisted : Rules_session.Persisted_state.t)
  : (unit, string) Deferred.Result.t
  =
  let session_ref = ref None in
  let on_update, on_bots_changed, on_persist_event =
    make_rules_session_callbacks t room session_ref
  in
  let sanitized = sanitize_persisted_session_sparky t persisted in
  match%map
    Rules_session.restore
      ~room_code:room.room_code
      ~bot_think_delay:t.bot_think_delay
      ~start_bots_auto_paused:true
      ~persisted:sanitized
      ~on_update
      ~on_bots_changed
      ~on_persist_event
      ()
  with
  | Error _ as err -> err
  | Ok session ->
    session_ref := Some session;
    room.rules_session <- Some session;
    Ok ()
;;

let support_error t decks =
  let module Support = Quadrille_rules.Deck_support in
  match
    List.concat_map decks ~f:(fun (d : Rules_deck.prepared_deck) ->
      Support.unsupported_names ~extra_defs:t.cr_dsl_overlay d.deck)
    |> List.dedup_and_sort ~compare:String.compare
  with
  | [] -> None
  | names -> Some (Support.error_message names)
;;

let seated_decks room =
  rules_seat_indices room
  |> List.filter_map ~f:(fun seat ->
    if is_rules_lobby_occupied_seat room seat then room.rules_lobby_decks.(seat) else None)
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
        (match%bind ensure_archive_ready_for_write t room with
         | Error _ ->
           return
             (Error
                "Room storage could not archive prior failed session files; cannot start \
                 a new game until disk storage is writable.")
         | Ok () ->
           if not (is_active_room t room)
           then return (Error "Room has been closed")
           else (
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
             let session_ref = ref None in
             let on_update, on_bots_changed, on_persist_event =
               make_rules_session_callbacks t room session_ref
             in
             let%map res =
               (* Recheck the exact decks and overlay after awaiting the archive. *)
               match support_error t (List.map seats ~f:(fun s -> s.deck)) with
               | Some message -> return (Error message)
               | None ->
                 Rules_session.create
                   ~room_code:room.room_code
                   ~seed
                   ~initial_version
                   ~bot_think_delay:t.bot_think_delay
                   ~extra_defs:t.cr_dsl_overlay
                   ~seats
                   ~on_update
                   ~on_bots_changed
                   ~on_persist_event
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
                  session_ref := Some session;
                  room.recovery_notice <- None;
                  room.restored_from_legacy <- false;
                  room.rules_session <- Some session;
                  persist_room_snapshot t room;
                  Hashtbl.iter room.clients ~f:(fun c -> c.has_sent_initial_view <- false);
                  broadcast_room room ~new_logs:[] ~new_events:[] ~ack_for_conn;
                  broadcast_rules_state t room;
                  broadcast_bots t room;
                  Rules_session.schedule_advance session;
                  Ok ()))))))
;;

let open_rules_slots (room : room) =
  let current_count = State.player_count (History.state room.history) in
  List.filter_map (rules_seat_indices room) ~f:(fun s ->
    if s >= current_count
    then Some `Add
    else if is_vacated_rules_lobby_seat room s
    then Some (`Reuse s)
    else None)
;;

let resolve_fill_bots (t : manager_state) ~(room : room) ~seed ~count =
  let random_state = Random.State.make [| seed |] in
  let unused_personas, seated_personas =
    List.permute Protocol.Bot_persona.all ~random_state
    |> List.partition_tf ~f:(fun persona ->
      not
        (Array.exists room.rules_lobby_bots ~f:(function
          | Some bot -> Protocol.Bot_persona.equal bot.persona persona
          | None -> false)))
  in
  let personas = Array.of_list (unused_personas @ seated_personas) in
  let commander_key name =
    String.lowercase (Quadrille_core.Card_metadata.front_face_name name)
  in
  let used = String.Hash_set.create () in
  let keys (deck : Rules_deck.prepared_deck) =
    Quadrille_rules.Deck.commanders deck.deck
    |> List.map ~f:(fun commander -> commander_key commander.name)
  in
  let remember deck = List.iter (keys deck) ~f:(Hash_set.add used) in
  Array.iter room.rules_lobby_decks ~f:(Option.iter ~f:remember);
  (* Shuffle all sources together, deferring only commanders already seated. *)
  let fresh_presets, seated_presets =
    List.permute t.presets ~random_state
    |> List.partition_tf ~f:(fun p -> not (Hash_set.mem used (commander_key p.commander)))
  in
  (* Resolve only as many decks as needed. A text deck may fail validation offline, or
     resolve to a commander already in play under a different spelling. *)
  let rec draw chosen repeats last_error presets =
    match presets with
    | preset :: rest when List.length chosen < count ->
      (match%bind Rules_deck.of_preset ~scryfall:t.scryfall preset with
       | Error err -> draw chosen repeats err rest
       | Ok deck ->
         match support_error t [ deck ] with
         | Some err -> draw chosen repeats err rest
         | None ->
           if List.exists (keys deck) ~f:(Hash_set.mem used)
           then draw chosen (deck :: repeats) last_error rest
           else (
             remember deck;
             draw (deck :: chosen) repeats last_error rest))
    | _ ->
      let decks = Array.of_list (List.rev chosen @ List.rev repeats) in
      if count > 0 && Array.is_empty decks
      then return (Error last_error)
      else
        return
          (Ok
             (List.init count ~f:(fun i ->
                personas.(i mod Array.length personas), decks.(i mod Array.length decks))))
  in
  draw [] [] "No preset decks available to fill bot seats" (fresh_presets @ seated_presets)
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
      if room.persisted_initialized then persist_room_snapshot t room;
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
    else if Protocol.Rules_mode.equal room.rules_mode mode
            && Option.is_none room.rules_session
    then (
      (* Redundant mode switch is an idempotent no-op so it never bypasses legacy
         recovery or strips Manual bot tokens. *)
      ignore
        (send_view_to_client room client ~new_logs:[] ~new_events:[] ~ack_seq:(Some seq));
      ignore (send_rules_state_to_client t room client);
      ignore (send_msg_bounded writer (bots_msg t room));
      return ())
    else (
      match%bind ensure_archive_ready_for_write t room with
      | Error _ ->
        send_err
          "Room storage could not archive prior failed session files; cannot switch mode \
           until disk storage is writable.";
        return ()
      | Ok () ->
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
        else if Protocol.Rules_mode.equal room.rules_mode mode
                && Option.is_none room.rules_session
        then (
          ignore
            (send_view_to_client
               room
               client
               ~new_logs:[]
               ~new_events:[]
               ~ack_seq:(Some seq));
          ignore (send_rules_state_to_client t room client);
          ignore (send_msg_bounded writer (bots_msg t room));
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
               if room.restored_from_legacy && Option.is_some (effective_recovery_notice room)
               then (
                 send_err
                   "This room was reloaded from a legacy snapshot with disconnected seats. \
                    Use 'Return to Rules Lobby' in the recovery banner to clear disconnected \
                    seats first.";
                 return ())
               else (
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
                   Hashtbl.clear room.manual_bot_configs;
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
                         let deck_name = Bot_decks.commander_label commanders in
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
                   room.recovery_notice <- None;
                   room.restored_from_legacy <- false;
                   persist_room_snapshot t room;
                   broadcast_room
                     room
                     ~new_logs:[]
                     ~new_events:[]
                     ~ack_for_conn:(Some (conn_id, seq));
                   broadcast_rules_state t room;
                   broadcast_bots t room;
                   return ()))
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
               room.recovery_notice <- None;
               room.restored_from_legacy <- false;
               persist_room_snapshot t room;
               broadcast_room
                 room
                 ~new_logs:[]
                 ~new_events:[]
                 ~ack_for_conn:(Some (conn_id, seq));
               broadcast_rules_state t room;
               broadcast_bots t room;
               return ())))
;;

let recover_seat_deck_from_history (room : room) (seat : Seat.t)
  : (Card_ref.t list * Card_ref.t list) option
  =
  let state = History.state room.history in
  let owned_cards =
    List.filter state.objects ~f:(fun o ->
      Int.equal o.owner seat && not o.card.is_token)
  in
  let commanders, mainboard =
    List.partition_map owned_cards ~f:(fun o ->
      if o.is_commander then First o.card else Second o.card)
  in
  if List.is_empty commanders then None else Some (commanders, mainboard)
;;

let rebuild_clean_lobby_history
  (t : manager_state)
  (room : room)
  ~(seats_to_keep : Int.Hash_set.t)
  =
  let prev_state = History.state room.history in
  let kept_names = Int.Table.create () in
  Hash_set.iter seats_to_keep ~f:(fun s ->
    let name =
      State.find_player prev_state s
      |> Option.value_map ~default:(sprintf "Player %d" (s + 1)) ~f:(fun p -> p.name)
    in
    Hashtbl.set kept_names ~key:s ~data:name);
  room.version_offset
  <- Int.max
       room.version_offset
       (History.version room.history + room.version_offset + 1);
  let clean_history =
    ref (History.create (State.create_empty ~seed:(t.seed_generator ())))
  in
  let max_kept_seat = Hash_set.fold seats_to_keep ~init:(-1) ~f:Int.max in
  for s = 0 to max_kept_seat do
    let name =
      match Hashtbl.find kept_names s with
      | Some kept -> kept
      | None -> sprintf "Seat %d" (s + 1)
    in
    match History.add_player !clean_history ~name with
    | Ok (next_h, _) -> clean_history := next_h
    | Error _ -> ()
  done;
  for s = 0 to 3 do
    if Hash_set.mem seats_to_keep s
    then (
      let deck_cards_opt =
        match room.last_imported_decks.(s) with
        | Some _ as hit -> hit
        | None -> Option.map room.rules_lobby_decks.(s) ~f:preview_cards_of_prepared
      in
      Option.iter deck_cards_opt ~f:(fun (commanders, mainboard) ->
        let load_cmd =
          Command.Load_deck { commanders; mainboard; shuffle_and_draw_opening = false }
        in
        match History.apply_with_events !clean_history ~actor:s load_cmd with
        | Ok (next_h, _logs, _events) -> clean_history := next_h
        | Error _ -> ()))
  done;
  room.history <- !clean_history;
  Hashtbl.iter room.clients ~f:(fun c -> c.has_sent_initial_view <- false)
;;

let handle_reset_to_rules_lobby (t : manager_state) ~joined ~conn_id ~writer ~seq =
  match joined with
  | None ->
    ignore
      (send_msg_bounded
         writer
         (Protocol.Server_msg.Error
            { seq = Some seq; message = "Must send Hello before resetting to Rules Lobby" }));
    return ()
  | Some (room, client) ->
    let send_err msg =
      ignore
        (send_msg_bounded
           writer
           (Protocol.Server_msg.Error { seq = Some seq; message = msg }))
    in
    let validate_preconditions () =
      if not (is_active_room t room)
      then Error "Room has been closed"
      else if not (can_manage_bots room client)
      then Error "Spectators cannot reset the room while human players are seated"
      else if room.rules_starting || room.compiling_cards
      then Error "Cannot reset room while game startup or card compilation is in progress"
      else (
        match effective_recovery_notice room with
        | None -> Error "Reset to Rules Lobby is only available when recovery is needed"
        | Some notice when not notice.can_reset_to_rules_lobby ->
          Error "This room does not require a Rules Lobby seat reset"
        | Some notice ->
          let has_active_session =
            match room.rules_session with
            | Some sess ->
              Protocol.Rules_game_phase.equal
                (Rules_session.phase sess)
                Protocol.Rules_game_phase.Active
            | None -> false
          in
          if has_active_session
          then Error "Cannot reset to Rules Lobby while a rules game is active"
          else Ok notice)
    in
    (match validate_preconditions () with
     | Error msg ->
       send_err msg;
       return ()
     | Ok _ ->
       (* Perform any async archival retry BEFORE computing [seats_to_keep], then
          re-validate and compute seat ownership synchronously with zero async yields
          so a reconnecting player can never have their seat revoked mid-reset. *)
       let%bind archive_res = ensure_archive_ready_for_write t room in
       (match archive_res with
        | Error _ ->
          send_err
            "Could not archive prior room recovery files before resetting; original \
             files were preserved.";
          return ()
        | Ok () ->
          (match validate_preconditions () with
           | Error msg ->
             send_err msg;
             return ()
           | Ok notice ->
             let seats_to_keep = Int.Hash_set.create () in
             if room.restored_from_legacy
             then (
               (* Legacy v1 room: human vs bot origins were never persisted, so keep only
                  currently connected human seats and vacate disconnected zombie seats. *)
               Hashtbl.iter room.clients ~f:(fun c ->
                 match c.viewer with
                 | Viewer.Seat s -> Hash_set.add seats_to_keep s
                 | Viewer.Spectator -> ());
               Hashtbl.iter room.local_seats ~f:(fun lc ->
                 if (not lc.is_bot) && not !(lc.detached)
                 then Hash_set.add seats_to_keep lc.seat))
             else (
               (* v2 room with known human seats (e.g. Manual_bots_unavailable): preserve
                  all known human seats and their tokens, evicting only failed/disconnected
                  bots. *)
               let failed_set = Int.Set.of_list notice.disconnected_seats in
               Hash_set.iter room.human_seats ~f:(fun s ->
                 if not (Set.mem failed_set s) then Hash_set.add seats_to_keep s));
             let has_kept_above_4 =
               Hash_set.exists seats_to_keep ~f:(fun s -> s < 0 || s >= 4)
             in
             if Hash_set.length seats_to_keep > 4 || has_kept_above_4
             then (
               send_err "Rules-Enforced Commander supports human seats 1-4 only";
               return ())
             else (
               close_active_rules_session room;
               let manual_bots = Hashtbl.data room.bots in
               Hashtbl.clear room.bots;
               Hashtbl.clear room.manual_bot_configs;
               List.iter manual_bots ~f:Bot_seat.stop;
               Hash_set.clear room.human_seats;
               Hash_set.iter seats_to_keep ~f:(Hash_set.add room.human_seats);
               for s = 0 to 3 do
                 room.rules_lobby_bots.(s) <- None;
                 if not (Hash_set.mem seats_to_keep s)
                 then (
                   room.rules_lobby_decks.(s) <- None;
                   room.rules_lobby_deck_errors.(s) <- None;
                   room.last_imported_decks.(s) <- None)
                 else if Option.is_none room.rules_lobby_decks.(s)
                 then (
                   let deck_cards_opt =
                     match room.last_imported_decks.(s) with
                     | Some _ as hit -> hit
                     | None -> recover_seat_deck_from_history room s
                   in
                   Option.iter deck_cards_opt ~f:(fun (commanders, mainboard) ->
                     room.last_imported_decks.(s) <- Some (commanders, mainboard);
                     let deck_name = Bot_decks.commander_label commanders in
                     match
                       Rules_deck.of_card_refs ~name:deck_name ~commanders ~mainboard ()
                     with
                     | Ok prepared ->
                       room.rules_lobby_decks.(s) <- Some prepared;
                       room.rules_lobby_deck_errors.(s) <- None
                     | Error err ->
                       room.rules_lobby_decks.(s) <- None;
                       room.rules_lobby_deck_errors.(s) <- Some err))
               done;
               for s = 4 to Array.length room.last_imported_decks - 1 do
                 room.last_imported_decks.(s) <- None
               done;
               rebuild_clean_lobby_history t room ~seats_to_keep;
               room.seat_tokens
               <- List.filter room.seat_tokens ~f:(fun (s, _) ->
                    Hash_set.mem seats_to_keep s);
               let min_needed =
                 Hash_set.fold seats_to_keep ~init:2 ~f:(fun acc s -> Int.max acc (s + 1))
               in
               room.max_seats
               <- Int.clamp_exn (Int.max room.max_seats min_needed) ~min:2 ~max:4;
               room.rules_mode <- Protocol.Rules_mode.Rules_enforced;
               room.restored_from_legacy <- false;
               room.recovery_notice <- None;
               persist_room_snapshot t room;
               broadcast_room
                 room
                 ~new_logs:[]
                 ~new_events:[]
                 ~ack_for_conn:(Some (conn_id, seq));
               broadcast_rules_state t room;
               broadcast_bots t room;
               return ()))))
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
        (match Option.first_some human_deck_err (support_error t (seated_decks room)) with
         | Some msg ->
           send_err msg;
           return ()
         | None ->
           if List.is_empty t.presets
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
                 let seed = t.seed_generator () in
                 let count = List.length (open_rules_slots room) in
                 match%bind resolve_fill_bots t ~room ~seed ~count with
                 | Error msg ->
                   send_err msg;
                   return ()
                 | Ok bots_to_seat ->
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
                         let open_slots = open_rules_slots room in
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
                           let decks = seated_decks room @ List.map bots_needed ~f:snd in
                           let pairs = List.zip_exn open_slots bots_needed in
                           let res =
                             let open Result.Let_syntax in
                             let%bind () =
                               match support_error t decks with
                               | Some message -> Error message
                               | None -> Ok ()
                             in
                             List.fold_result
                               pairs
                               ~init:()
                               ~f:(fun () (slot, (persona, prepared)) ->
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
                        persist_room_snapshot t room;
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
                          ~seed
                          ~ack_for_conn:(Some (conn_id, seq))
                      in
                      (match start_res with
                       | Ok () -> ()
                       | Error msg ->
                         if is_active_room t room
                         then (
                           if had_finished_session then persist_room_snapshot t room;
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
                persist_room_snapshot t room;
                broadcast_room room ~new_logs:[] ~new_events:[] ~ack_for_conn:None;
                broadcast_bots t room;
                broadcast_rules_state t room);
              send_err msg))
;;

let handle_preview_payment ~joined ~writer ~seq ~decision_id ~payment =
  let result =
    match joined with
    | None -> Error "Must send Hello before previewing a payment"
    | Some (_, { viewer = Viewer.Spectator; _ }) ->
      Error "Spectators cannot preview payments"
    | Some ({ rules_session = None; _ }, _) -> Error "No active rules game in this room"
    | Some ({ rules_session = Some session; _ }, { viewer = Viewer.Seat seat; _ }) ->
      Rules_session.preview_payment session ~seat ~decision_id payment
  in
  let response : Protocol.Server_msg.t =
    match result with
    | Ok preview -> Payment_preview { seq; decision_id; preview }
    | Error message -> Error { seq = Some seq; message }
  in
  ignore (send_msg_bounded writer response);
  return ()
;;

let handle_rules_action ~joined ~conn_id ~writer ~seq ~decision_id ~action =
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
       (match Rules_session.apply_human_action sess ~seat:actor ~decision_id action with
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

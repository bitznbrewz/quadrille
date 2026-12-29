open! Core
open Async
open Quadrille_table
open Room_types

(* Check before projecting views and again at the write. Closing only the writer lets the
   reader drain the queued updates before EOF. *)
let check_outbound_capacity (writer : _ Pipe.Writer.t) =
  if Pipe.is_closed writer
  then false
  else if Pipe.length writer >= max_outbound_queue
  then (
    Pipe.close writer;
    false)
  else true
;;

let send_msg_bounded_with
  ~encode
  (writer : string Pipe.Writer.t)
  (msg : Protocol.Server_msg.t)
  : bool
  =
  if not (check_outbound_capacity writer)
  then false
  else (
    Pipe.write_without_pushback writer (encode msg);
    true)
;;

let send_msg_bounded = send_msg_bounded_with ~encode:Protocol.encode_server_msg

let send_local_bounded (writer : Local_update.t Pipe.Writer.t) (update : Local_update.t)
  : bool
  =
  if not (check_outbound_capacity writer)
  then false
  else (
    Pipe.write_without_pushback writer update;
    true)
;;

let seat_deck_cards (room : room) (seat : Seat.t)
  : (Card_ref.t list * Card_ref.t list) option
  =
  let from_last =
    if seat >= 0 && seat < Array.length room.last_imported_decks
    then room.last_imported_decks.(seat)
    else None
  in
  match from_last with
  | Some _ as hit -> hit
  | None ->
    if seat >= 0 && seat < Array.length room.rules_lobby_decks
    then
      Option.map room.rules_lobby_decks.(seat) ~f:Rules_deck.preview_cards
    else None
;;

let compute_oracle_coverage
      (t : manager_state)
      ~resolve
      (cards : Quadrille_protocol.Card.Oracle_card.t list)
  : Protocol.Deck_coverage_summary.t
  =
  let module Dsl = Quadrille_rules.Cr_card_dsl in
  let seen = String.Hash_set.create () in
  let unique_cards =
    List.filter cards ~f:(fun c ->
      let key = Dsl.normalize_name c.name in
      if String.is_empty key || Hash_set.mem seen key
      then false
      else (
        Hash_set.add seen key;
        true))
  in
  let catalog_covered = ref 0 in
  let missing_catalog = Queue.create () in
  let rules_full = ref 0 in
  let rules_partial = ref 0 in
  let rules_fallback = ref 0 in
  let rules_runtime_compiled = ref 0 in
  let missing_rules = Queue.create () in
  let partial_rules = Queue.create () in
  List.iter unique_cards ~f:(fun c ->
    if Quadrille_core.Catalog.mem t.bracket_catalog c.name
    then incr catalog_covered
    else Queue.enqueue missing_catalog c.name;
    let coverage =
      match (resolve ~extra_defs:t.cr_dsl_overlay c : Dsl.Resolution.t) with
      | Builtin def | Fallback def -> def.coverage
      | Compiled def ->
        incr rules_runtime_compiled;
        def.coverage
    in
    match coverage with
    | Full -> incr rules_full
    | Partial reason ->
      incr rules_partial;
      Queue.enqueue partial_rules (c.name, reason)
    | Fallback ->
      incr rules_fallback;
      Queue.enqueue missing_rules c.name);
  let missing_rules_cards = Queue.to_list missing_rules in
  let partial_rules_cards = Queue.to_list partial_rules in
  let gap_names = missing_rules_cards @ List.map partial_rules_cards ~f:fst in
  { Protocol.Deck_coverage_summary.total_unique = List.length unique_cards
  ; catalog_covered = !catalog_covered
  ; missing_catalog_cards = Queue.to_list missing_catalog
  ; rules_full = !rules_full
  ; rules_partial = !rules_partial
  ; rules_fallback = !rules_fallback
  ; rules_runtime_compiled = !rules_runtime_compiled
  ; missing_rules_cards
  ; partial_rules_cards
  ; sparky_configured = Card_compiler.sparky_configured t.card_compiler
  ; upgrade_webhook_configured =
      Engine_upgrade.is_configured t.engine_upgrade && t.allow_seated_engine_upgrade
  ; upgrade_requested_cards = Engine_upgrade.requested_cards_in t.engine_upgrade gap_names
  }
;;

let compute_deck_coverage t cards =
  compute_oracle_coverage t ~resolve:Quadrille_rules.Deck_support.resolve
    (List.map cards ~f:Rules_deck.card_ref_to_enriched_oracle)
;;

let compute_seats_readiness (t : manager_state) (room : room)
  : Protocol.Rules_seat_readiness.t list
  =
  let state = History.state room.history in
  List.filter_map state.players ~f:(fun p ->
    if p.seat < 0 || p.seat >= 4
    then None
    else if Option.is_none room.rules_session
            && Protocol.Rules_mode.equal
                 room.rules_mode
                 Protocol.Rules_mode.Rules_enforced
            && not (is_rules_lobby_occupied_seat room p.seat)
    then None
    else if is_vacated_rules_lobby_seat room p.seat
    then None
    else (
      let is_bot =
        match room.rules_session with
        | Some sess -> Rules_session.is_bot_seat sess p.seat
        | None ->
          Option.is_some room.rules_lobby_bots.(p.seat) || Hashtbl.mem room.bots p.seat
      in
      let deck_name, commander_name, deck_error, coverage =
        match room.rules_lobby_decks.(p.seat) with
        | Some prepared ->
          let strict =
            Option.is_none room.rules_session
            && Protocol.Rules_mode.equal room.rules_mode Rules_enforced
          in
          let resolve ~extra_defs oracle =
            if strict
            then Quadrille_rules.Deck_support.resolve ~extra_defs oracle
            else Quadrille_rules.Cr_card_dsl.resolve ~extra_defs oracle
          in
          let deck = prepared.deck in
          let coverage = compute_oracle_coverage t ~resolve (Quadrille_rules.Deck.cards deck) in
          let error =
            match coverage.missing_rules_cards with
            | _ :: _ as names when strict -> Some (Quadrille_rules.Deck_support.error_message names)
            | _ -> None
          in
          Some prepared.deck_name, Some prepared.commander_name, error, Some coverage
        | None ->
          let coverage =
            Option.map (seat_deck_cards room p.seat) ~f:(fun (commanders, mainboard) ->
              compute_deck_coverage t (commanders @ mainboard))
          in
          None, None, room.rules_lobby_deck_errors.(p.seat), coverage
      in
      let deck_valid = Option.is_some deck_name && Option.is_none deck_error in
      Some
        { Protocol.Rules_seat_readiness.seat = p.seat
        ; name = p.name
        ; is_bot
        ; deck_name
        ; commander_name
        ; deck_valid
        ; deck_error
        ; coverage
        }))
;;

let effective_recovery_notice (room : room) : Protocol.Room_recovery_notice.t option =
  match room.recovery_notice with
  | Some _ as explicit -> explicit
  | None ->
    if room.restored_from_legacy
       && Protocol.Rules_mode.equal room.rules_mode Protocol.Rules_mode.Manual
       && Option.is_none room.rules_session
    then (
      let state = History.state room.history in
      if State.player_count state < 2
      then None
      else (
        let live_seats = Int.Hash_set.create () in
        Hashtbl.iter room.clients ~f:(fun c ->
          match c.viewer with
          | Viewer.Seat s -> Hash_set.add live_seats s
          | Viewer.Spectator -> ());
        Hashtbl.iter room.local_seats ~f:(fun lc ->
          if not !(lc.detached) then Hash_set.add live_seats lc.seat);
        Hashtbl.iteri room.bots ~f:(fun ~key:s ~data:_ -> Hash_set.add live_seats s);
        let disconnected_players =
          List.filter state.players ~f:(fun p -> not (Hash_set.mem live_seats p.seat))
          |> List.sort ~compare:(fun a b -> Int.compare a.seat b.seat)
        in
        if List.is_empty disconnected_players
        then None
        else (
          let names =
            List.map disconnected_players ~f:(fun p -> p.name)
            |> String.concat ~sep:", "
          in
          let count = List.length disconnected_players in
          let seat_word = if count = 1 then "seat" else "seats" in
          let message =
            sprintf
              "This room was reloaded from an older snapshot after a server restart. %d \
               %s (%s) have no live bot or connected player attached and will not act or \
               pass priority."
              count
              seat_word
              names
          in
          Some
            { Protocol.Room_recovery_notice.kind =
                Protocol.Room_recovery_kind.Legacy_disconnected_seats
            ; message
            ; disconnected_seats = List.map disconnected_players ~f:(fun p -> p.seat)
            ; can_reset_to_rules_lobby = true
            })))
    else None
;;

let filter_readiness_for_viewer
  (t : manager_state)
  (room : room)
  ~(viewer : Viewer.t)
  (seats : Protocol.Rules_seat_readiness.t list)
  : Protocol.Rules_seat_readiness.t list
  =
  List.map seats ~f:(fun r ->
    let can_request_for_seat =
      can_viewer_request_engine_upgrade t room ~viewer ~target_seat:r.seat
    in
    let coverage =
      Option.map r.coverage ~f:(fun cov ->
        { cov with upgrade_webhook_configured = can_request_for_seat })
    in
    { r with coverage })
;;

let project_room_rules_state_with
  ?base_readiness
  ?recovery_notice
  ?public_snapshot
  (t : manager_state)
  (room : room)
  ~(viewer : Viewer.t)
  : Protocol.Rules_state_view.t
  =
  let base_readiness =
    match base_readiness with
    | Some r -> r
    | None -> compute_seats_readiness t room
  in
  let seats_readiness = filter_readiness_for_viewer t room ~viewer base_readiness in
  let recovery_notice =
    match recovery_notice with
    | Some r -> r
    | None -> effective_recovery_notice room
  in
  match room.rules_session with
  | Some sess ->
    Rules_session.project_rules_state
      ~viewer
      ~seats_readiness
      ?recovery_notice
      ?public_snapshot
      sess
  | None ->
    (match room.rules_mode with
     | Protocol.Rules_mode.Manual ->
       { mode = Protocol.Rules_mode.Manual
       ; phase = Protocol.Rules_game_phase.Lobby
       ; seats_readiness = []
       ; can_start = false
       ; start_blocker = None
       ; awaiting_seat = None
       ; pending_prompt = None
       ; decision_id = None
       ; playable_card_ids = []
       ; playable_library_top_id = None
       ; my_standing_yield = None
       ; my_hold_priority = false
       ; players_meta = []
       ; combat = { attackers = []; blockers = [] }
       ; auto_passes_compressed = 0
       ; mulligan_status = []
       ; recovery_notice
       }
     | Protocol.Rules_mode.Rules_enforced ->
       let can_start, start_blocker =
         if room.compiling_cards
         then false, Some "Card compilation in progress…"
         else (
           let seated = List.length seats_readiness in
           if seated < 2
           then
             false, Some (sprintf "Need at least 2 seated players (%d/2 minimum)" seated)
           else if seated > 4
           then
             ( false
             , Some
                 (sprintf
                    "Rules-Enforced Commander supports 2-4 players (%d seated)"
                    seated) )
           else (
             match List.find seats_readiness ~f:(fun r -> not r.deck_valid) with
             | None -> true, None
             | Some r ->
               let reason =
                 match r.deck_error with
                 | Some err -> sprintf "Seat %d deck error: %s" (r.seat + 1) err
                 | None ->
                   sprintf "Waiting for %s (Seat %d) to load a deck" r.name (r.seat + 1)
               in
               false, Some reason))
       in
       { mode = Protocol.Rules_mode.Rules_enforced
       ; phase = Protocol.Rules_game_phase.Lobby
       ; seats_readiness
       ; can_start
       ; start_blocker
       ; awaiting_seat = None
       ; pending_prompt = None
       ; decision_id = None
       ; playable_card_ids = []
       ; playable_library_top_id = None
       ; my_standing_yield = None
       ; my_hold_priority = false
       ; players_meta = []
       ; combat = { attackers = []; blockers = [] }
       ; auto_passes_compressed = 0
       ; mulligan_status = []
       ; recovery_notice
       })
;;

let project_room_rules_state (t : manager_state) (room : room) ~(viewer : Viewer.t)
  : Protocol.Rules_state_view.t
  =
  project_room_rules_state_with t room ~viewer
;;

let send_rules_state_to_client_with
  ?base_readiness
  ?recovery_notice
  ?public_snapshot
  (t : manager_state)
  (room : room)
  (client : client_conn)
  : bool
  =
  check_outbound_capacity client.writer
  &&
  let state_view =
    project_room_rules_state_with
      ?base_readiness
      ?recovery_notice
      ?public_snapshot
      t
      room
      ~viewer:client.viewer
  in
  send_msg_bounded client.writer (Protocol.Server_msg.Rules_state state_view)
;;

let send_rules_state_to_client
  (t : manager_state)
  (room : room)
  (client : client_conn)
  : bool
  =
  send_rules_state_to_client_with t room client
;;

let broadcast_rules_state (t : manager_state) (room : room) =
  let base_readiness = compute_seats_readiness t room in
  let recovery_notice = effective_recovery_notice room in
  let public_snapshot =
    Option.map room.rules_session ~f:Rules_session.public_rules_snapshot
  in
  let dead_ws = ref [] in
  Hashtbl.iter room.clients ~f:(fun client ->
    if not
         (send_rules_state_to_client_with
            ~base_readiness
            ~recovery_notice
            ?public_snapshot
            t
            room
            client)
    then dead_ws := client.id :: !dead_ws);
  List.iter !dead_ws ~f:(Hashtbl.remove room.clients);
  if not (List.is_empty !dead_ws) then maybe_pause_abandoned_bots room
;;

let visible_changes viewer ~new_logs ~new_events =
  ( List.map new_logs ~f:(fun e -> Log_entry.for_viewer e viewer)
  , List.map new_events ~f:(fun e -> Table_event.for_viewer e viewer) )
;;

let send_versioned ~encode (client : client_conn) ~version msg =
  let sent = send_msg_bounded_with ~encode client.writer msg in
  if sent then client.last_sent_version <- Some version;
  sent
;;

let send_view_to_client_with
  ~encode
  (room : room)
  (client : client_conn)
  ~new_logs
  ~new_events
  ~ack_seq
  : bool
  =
  check_outbound_capacity client.writer
  &&
  let version, can_undo, view, visible_entries, full_log_fn =
    match room.rules_session with
    | Some sess ->
      let view, visible_entries =
        Rules_session.project_view_interned
          ~catalog:client.card_catalog
          ~viewer:client.viewer
          sess
      in
      ( Rules_session.version sess
      , false
      , view
      , visible_entries
      , fun () -> Rules_session.full_log_for_viewer sess client.viewer )
    | None ->
      let state = History.state room.history in
      let view, visible_entries =
        View.for_viewer_interned ~catalog:client.card_catalog state client.viewer
      in
      ( History.version room.history + room.version_offset
      , History.can_undo room.history
      , view
      , visible_entries
      , fun () -> History.log_for_viewer room.history client.viewer )
  in
  let catalog_reset, card_catalog, log_reset, log, events =
    if Option.is_none client.last_sent_version
    then (
      client.sent_card_ids
      <- List.map visible_entries ~f:(fun e -> e.card_id) |> Int.Set.of_list;
      true, visible_entries, true, full_log_fn (), [])
    else (
      let delta_catalog =
        List.filter visible_entries ~f:(fun e ->
          not (Set.mem client.sent_card_ids e.card_id))
      in
      client.sent_card_ids
      <- List.fold delta_catalog ~init:client.sent_card_ids ~f:(fun acc e ->
           Set.add acc e.card_id);
      let delta_logs, delta_events =
        visible_changes client.viewer ~new_logs ~new_events
      in
      false, delta_catalog, false, delta_logs, delta_events)
  in
  send_versioned
    ~encode
    client
    ~version
    (Protocol.Server_msg.View
       { version
       ; can_undo
       ; ack_seq
       ; catalog_reset
       ; card_catalog
       ; log_reset
       ; view
       ; log
       ; events
       })
;;

let send_view_to_client = send_view_to_client_with ~encode:Protocol.encode_server_msg

let broadcast_room
  ?(ack_by_conn = Int.Map.empty)
  ?applied_command
  (room : room)
  ~new_logs
  ~new_events
  ~ack_for_conn
  =
  let version = History.version room.history + room.version_offset in
  let can_undo = History.can_undo room.history in
  (* Even empty deltas can refer to different card IDs after Undo and a late
     join. Compare the entire message after per-client projection. Within this
     synchronous broadcast positions also come from the same board or rules
     layout. Keep just two encodings so interleaved old and new spectators can
     reuse their strings with bounded retention and comparison cost. *)
  let spectator_frames = ref [] in
  let encode_spectator msg =
    match List.Assoc.find !spectator_frames msg ~equal:Protocol.Server_msg.equal with
    | Some encoded -> encoded
    | None ->
      let encoded = Protocol.encode_server_msg msg in
      if List.length !spectator_frames < 2
      then spectator_frames := (msg, encoded) :: !spectator_frames;
      encoded
  in
  let dead_ws = ref [] in
  Hashtbl.iter room.clients ~f:(fun client ->
    let ack_seq =
      match ack_for_conn with
      | Some (cid, seq) when cid = client.id -> Some seq
      | _ -> Map.find ack_by_conn client.id
    in
    let sent =
      (* Manual Chat changes only next_log_id, which is absent from View. A reset or a
         skipped version requires a fresh projection, even on opt-in. *)
      match
        applied_command, room.rules_mode, room.rules_session, client.last_sent_version
      with
      | Some (Command.Chat _), Manual, None, Some prev
        when client.manual_chat_delta && prev + 1 = version ->
        let log, events = visible_changes client.viewer ~new_logs ~new_events in
        send_versioned
          ~encode:Protocol.encode_server_msg
          client
          ~version
          (Protocol.Server_msg.Manual_chat_delta
             { version; can_undo; ack_seq; log; events })
      | _ ->
        let encode =
          match client.viewer with
          | Viewer.Seat _ -> Protocol.encode_server_msg
          | Spectator -> encode_spectator
        in
        send_view_to_client_with ~encode room client ~new_logs ~new_events ~ack_seq
    in
    if not sent then dead_ws := client.id :: !dead_ws);
  List.iter !dead_ws ~f:(Hashtbl.remove room.clients);
  if Option.is_none room.rules_session
  then (
    let state = History.state room.history in
    let dead_local = ref [] in
    let send_update (local : local_conn) =
      let viewer = Viewer.Seat local.seat in
      let log, events = visible_changes viewer ~new_logs ~new_events in
      let update : Local_update.t =
        { version; can_undo; view = View.for_viewer state viewer; log; events }
      in
      send_local_bounded local.writer update
    in
    Hashtbl.iter room.local_seats ~f:(fun local ->
      if not (check_outbound_capacity local.writer && send_update local)
      then (
        local.detached := true;
        dead_local := local.id :: !dead_local));
    List.iter !dead_local ~f:(Hashtbl.remove room.local_seats);
    if (not (List.is_empty !dead_ws)) || not (List.is_empty !dead_local)
    then maybe_pause_abandoned_bots room)
  else if not (List.is_empty !dead_ws)
  then maybe_pause_abandoned_bots room
;;

let bots_msg (t : manager_state) (room : room) : Protocol.Server_msg.t =
  let bots =
    match room.rules_session with
    | Some sess -> Rules_session.bot_infos sess
    | None ->
      (match room.rules_mode with
       | Protocol.Rules_mode.Rules_enforced ->
         Array.to_list room.rules_lobby_bots
         |> List.filter_mapi ~f:(fun seat opt ->
           Option.map opt ~f:(fun lb ->
             { Protocol.Bot_seat_info.seat
             ; name = lb.name
             ; persona = lb.persona
             ; engine = lb.engine
             ; deck_name = lb.deck.deck_name
             ; paused = false
             ; status = "Ready (Lobby)"
             }))
       | Protocol.Rules_mode.Manual ->
         Hashtbl.data room.bots
         |> List.map ~f:Bot_seat.info
         |> List.sort ~compare:(fun a b -> Int.compare a.seat b.seat))
  in
  Protocol.Server_msg.Bots
    { bots
    ; max_seats = room.max_seats
    ; sparky_default_host = sparky_default_host t
    ; presets = t.preset_summaries
    ; has_human_players = has_non_bot_seated_player room
    }
;;

let broadcast_bots (t : manager_state) (room : room) =
  let msg = bots_msg t room in
  Hashtbl.iter room.clients ~f:(fun client -> ignore (send_msg_bounded client.writer msg))
;;

open! Core
open Async
open Quadrille_table
module P_action = Quadrille_protocol.Action
module P_ids = Quadrille_protocol.Ids
module P_rpc = Quadrille_protocol.Rpc_protocol
module P_seat = Quadrille_protocol.Seat
module P_talk = Quadrille_protocol.Table_talk
module P_view = Quadrille_protocol.View

module Sparky_config = struct
  type t =
    { host : string
    ; port : int
    ; model : string
    ; http_timeout : Time_ns.Span.t
    ; cooldown : Time_ns.Span.t
    }
  [@@deriving sexp]

  let default
        ?(host = "192.168.1.179")
        ?(port = 8000)
        ?(model = "inkling-2-mini")
        ?(http_timeout = Time_ns.Span.of_sec 8.0)
        ?(cooldown = Time_ns.Span.of_sec 30.0)
        ()
    =
    { host; port; model; http_timeout; cooldown }
  ;;
end

type t =
  { seat : Seat.t
  ; name : string
  ; persona : Protocol.Bot_persona.t
  ; engine : Protocol.Bot_engine.t
  ; deck_name : string
  ; mutable paused : bool
  ; mutable stopped : bool
  ; mutable status : string
  ; c2s_writer : string Pipe.Writer.t
  ; s2c_reader : string Pipe.Reader.t
  ; wakeup : unit Ivar.t ref
  ; on_status_change : seat:Seat.t -> status:string -> paused:bool -> unit
  }

let seat t = t.seat

let info t : Protocol.Bot_seat_info.t =
  { seat = t.seat
  ; name = t.name
  ; persona = t.persona
  ; engine = t.engine
  ; deck_name = t.deck_name
  ; paused = t.paused
  ; status = t.status
  }
;;

let wake t =
  let iv = !(t.wakeup) in
  if Ivar.is_empty iv then Ivar.fill_exn iv ()
;;

let set_status t new_status =
  if not (String.equal t.status new_status)
  then (
    t.status <- new_status;
    t.on_status_change ~seat:t.seat ~status:t.status ~paused:t.paused)
;;

let pause t =
  if not t.paused
  then (
    t.paused <- true;
    t.status <- "Paused";
    t.on_status_change ~seat:t.seat ~status:t.status ~paused:true)
;;

let resume t =
  if t.paused
  then (
    t.paused <- false;
    t.status <-
      (match t.engine with
       | Protocol.Bot_engine.Heuristic -> "Ready (Heuristic)"
       | Protocol.Bot_engine.Sparky_llm -> "Ready (Sparky)");
    t.on_status_change ~seat:t.seat ~status:t.status ~paused:false;
    wake t)
;;

let stop t =
  if not t.stopped
  then (
    t.stopped <- true;
    t.paused <- true;
    t.status <- "Removed";
    Pipe.close t.c2s_writer;
    Pipe.close_read t.s2c_reader;
    wake t)
;;

let is_deal_message ~bot_name (text : string) =
  let lower = String.lowercase text in
  let bot_lower = String.lowercase (String.strip bot_name) in
  let mentions_me =
    (not (String.is_empty bot_lower)) && String.is_substring lower ~substring:bot_lower
  in
  let deal_keywords =
    [ "truce"; "deal"; "alliance"; "don't attack"; "dont attack"; "team up"; "spare"; "peace" ]
  in
  let has_deal_kw =
    List.exists deal_keywords ~f:(fun kw -> String.is_substring lower ~substring:kw)
  in
  mentions_me || has_deal_kw
;;

let spawn
      ~room_code
      ~name
      ~persona
      ~engine
      ~deck_name
      ~deck_primer
      ~commanders
      ~mainboard
      ~(sparky_config : Sparky_config.t)
      ?(think_delay = Time_ns.Span.of_ms 450.0)
      ~attach_connection
      ~on_status_change
      ()
  : t Deferred.Or_error.t
  =
  let c2s_reader, c2s_writer = Pipe.create () in
  let s2c_reader, s2c_writer = Pipe.create () in
  let send_client (msg : Protocol.Client_msg.t) =
    if not (Pipe.is_closed c2s_writer)
    then Pipe.write_without_pushback c2s_writer (Protocol.encode_client_msg msg)
  in
  don't_wait_for (attach_connection ~reader:c2s_reader ~writer:s2c_writer);
  send_client
    (Protocol.Client_msg.Hello
       { room = room_code
       ; name
       ; token = None
       ; max_seats = None
       ; as_spectator = Some false
       });
  let rec wait_welcome () =
    match%bind Pipe.read s2c_reader with
    | `Eof -> return (Or_error.error_string "Bot pipe closed before Welcome")
    | `Ok raw ->
      (match Protocol.decode_server_msg raw with
       | Ok (Protocol.Server_msg.Welcome { viewer = Viewer.Seat seat; _ }) ->
         return (Ok seat)
       | Ok (Protocol.Server_msg.Welcome { viewer = Viewer.Spectator; _ }) ->
         return (Or_error.error_string "No empty seats available in this room")
       | Ok (Protocol.Server_msg.Error { message; _ }) ->
         return (Or_error.error_string message)
       | _ -> wait_welcome ())
  in
  match%bind wait_welcome () with
  | Error err ->
    Pipe.close c2s_writer;
    Pipe.close_read s2c_reader;
    return (Error err)
  | Ok my_seat ->
    let seq = ref 1 in
    let min_ready_version = ref 0 in
    let inflight_seqs = ref Int.Set.empty in
    let send_command (command : Command.t) =
      let s = !seq in
      incr seq;
      inflight_seqs := Set.add !inflight_seqs s;
      send_client (Protocol.Client_msg.Command { seq = s; command })
    in
    let send_macros ~from_version (macros : Bot_macros.Macro.t list) =
      let cmds = List.concat_map macros ~f:(Bot_macros.to_commands ~seat:my_seat) in
      let count = List.length cmds in
      if count > 0
      then (
        min_ready_version := Int.max !min_ready_version (from_version + count);
        List.iter cmds ~f:send_command)
    in
    (* Load the bot's deck immediately through the standard Command protocol *)
    send_command
      (Command.Load_deck { commanders; mainboard; shuffle_and_draw_opening = true });
    let pod_persona = Protocol.Bot_persona.to_pod_persona persona in
    let heuristic_agent = Quadrille_pod.Heuristic_agent.create ~name ~persona:pod_persona () in
    let telemetry = Quadrille_pod.Openai_agent.Telemetry.create () in
    let llm_agent_opt =
      match engine with
      | Protocol.Bot_engine.Heuristic -> None
      | Protocol.Bot_engine.Sparky_llm ->
        let tier_1 =
          Quadrille_pod.Openai_agent.Endpoint_config.sparky_flare_default
            ~host:sparky_config.host
            ~port:sparky_config.port
            ~model:sparky_config.model
            ~thinking_token_budget:48
            ~max_tokens:368
            ()
        in
        let tier_2 =
          Quadrille_pod.Openai_agent.Endpoint_config.sparky_flare_default
            ~host:sparky_config.host
            ~port:sparky_config.port
            ~model:sparky_config.model
            ~thinking_token_budget:128
            ~max_tokens:512
            ()
        in
        Some
          (Quadrille_pod.Openai_agent.create
             ~name
             ~persona:pod_persona
             ~tier_1
             ~tier_2
             ~http_timeout:sparky_config.http_timeout
             ~telemetry
             ())
    in
    let initial_status =
      match engine with
      | Protocol.Bot_engine.Heuristic -> "Ready (Heuristic)"
      | Protocol.Bot_engine.Sparky_llm -> "Ready (Sparky)"
    in
    let t =
      { seat = my_seat
      ; name
      ; persona
      ; engine
      ; deck_name
      ; paused = false
      ; stopped = false
      ; status = initial_status
      ; c2s_writer
      ; s2c_reader
      ; wakeup = ref (Ivar.create ())
      ; on_status_change
      }
    in
    let game_id = P_ids.Game_id.of_int (Int.abs (String.hash room_code)) in
    let full_primer =
      sprintf
        "%s %s"
        (Protocol.Bot_persona.tabletop_flavor_blurb persona)
        deck_primer
    in
    let initial_proto_seat =
      Option.value (P_seat.of_int my_seat) ~default:P_seat.Seat_0
    in
    let%bind () =
      heuristic_agent.on_seat_assigned
        ~game_id
        ~seat:initial_proto_seat
        ~deck_name
        ~deck_primer:full_primer
    in
    let%bind () =
      match llm_agent_opt with
      | None -> return ()
      | Some llm ->
        llm.on_seat_assigned
          ~game_id
          ~seat:initial_proto_seat
          ~deck_name
          ~deck_primer:full_primer
    in
    let latest_state : (int * View.t * Visible_log_entry.t list) option ref = ref None in
    let sparky_backoff_until : Time_ns.t option ref = ref None in
    let sparky_available () =
      match llm_agent_opt, !sparky_backoff_until with
      | None, _ -> false
      | Some _, None -> true
      | Some _, Some until_ts -> Time_ns.(now () >= until_ts)
    in
    let run_decide ~decision_id ~tier ~seat_view ~prompt =
      match llm_agent_opt with
      | Some llm when sparky_available () ->
        set_status t "Thinking (Sparky)…";
        let before_fb = Quadrille_pod.Openai_agent.Telemetry.fallbacks telemetry in
        let%map action, meta =
          llm.decide ~decision_id ~tier ~view:seat_view ~prompt ~retry_error:None
        in
        let after_fb = Quadrille_pod.Openai_agent.Telemetry.fallbacks telemetry in
        if after_fb > before_fb
        then (
          sparky_backoff_until := Some (Time_ns.add (Time_ns.now ()) sparky_config.cooldown);
          set_status t "Heuristic fallback (Sparky asleep)")
        else (
          sparky_backoff_until := None;
          set_status t "Ready (Sparky)");
        action, meta
      | Some _ ->
        set_status t "Heuristic fallback (Sparky asleep)";
        heuristic_agent.decide ~decision_id ~tier ~view:seat_view ~prompt ~retry_error:None
      | None ->
        set_status t "Ready (Heuristic)";
        heuristic_agent.decide ~decision_id ~tier ~view:seat_view ~prompt ~retry_error:None
    in
    let run_speak ~window_id ~trigger ~seat_view =
      match llm_agent_opt with
      | Some llm when sparky_available () ->
        let before_fb = Quadrille_pod.Openai_agent.Telemetry.fallbacks telemetry in
        let%map res = llm.speak ~window_id ~trigger ~view:seat_view ~max_chars:160 in
        let after_fb = Quadrille_pod.Openai_agent.Telemetry.fallbacks telemetry in
        if after_fb > before_fb
        then (
          sparky_backoff_until := Some (Time_ns.add (Time_ns.now ()) sparky_config.cooldown);
          set_status t "Heuristic fallback (Sparky asleep)")
        else sparky_backoff_until := None;
        res
      | _ -> heuristic_agent.speak ~window_id ~trigger ~view:seat_view ~max_chars:160
    in
    (* Background reader: stores newest View/log snapshot and wakes the actor loop *)
    don't_wait_for
      (let%map () =
         Pipe.iter s2c_reader ~f:(fun raw ->
           (match Protocol.decode_server_msg raw with
            | Ok (Protocol.Server_msg.View { version; view; log; _ }) ->
              latest_state := Some (version, view, log);
              if version >= !min_ready_version then inflight_seqs := Int.Set.empty;
              wake t
            | Ok (Protocol.Server_msg.Error { seq = Some s; _ })
              when Set.mem !inflight_seqs s ->
              inflight_seqs := Set.remove !inflight_seqs s;
              if !min_ready_version > 0 then decr min_ready_version;
              wake t
            | _ -> ());
           return ())
       in
       t.stopped <- true;
       wake t);
    (* Per-bot actor loop (coalesced, strictly driven by View.t) *)
    let decision_seq = ref 1 in
    let talk_seq = ref 1 in
    let last_acted_version = ref (-1) in
    let last_turn_key : (int * Seat.t) option ref = ref None in
    let land_played_this_turn = ref false in
    let attacked_this_turn = ref false in
    let known_bf_ids = ref Int.Set.empty in
    let summoning_sick_ids = ref Int.Set.empty in
    let social_ledger = ref (P_talk.Social_ledger.empty ~self:initial_proto_seat) in
    let last_reconciled_log_id = ref 0 in
    let last_replied_chat_id = ref 0 in
    let talked_turn_key : (int * Seat.t) option ref = ref None in
    let talked_combat_key : (int * Seat.t) option ref = ref None in
    let talked_stack_ids = ref Int.Set.empty in
    let wait_for_wakeup () =
      let iv = !(t.wakeup) in
      let%map () = Ivar.read iv in
      t.wakeup := Ivar.create ()
    in
    let emit_talk ~from_version ~mapping ~seat_view ~trigger ~(view : View.t) =
      let wid = P_ids.Talk_window_id.of_int !talk_seq in
      incr talk_seq;
      let%map res = run_speak ~window_id:wid ~trigger ~seat_view in
      let sanitized = P_talk.Submission.sanitize ~max_chars:160 res.submission in
      match sanitized with
      | P_talk.Submission.Silent -> 0
      | P_talk.Submission.Speak { text; _ } ->
        if (not (String.is_empty (String.strip text)))
           && not (P_talk.Submission.is_echo ~recent:seat_view.recent_talk ~candidate:text)
        then (
          (* Record accepted deal in private Social_ledger *)
          (match res.intent, trigger with
           | Some (P_talk.Deal_intent.Accept { proposer }), P_talk.Trigger.Deal_reply _ ->
             let deal : P_talk.Deal_entry.t =
               { proposer
               ; counterparty = Bot_bridge.Seat_mapping.my_proto_seat mapping
               ; kind = P_talk.Deal_kind.Truce
               ; summary = text
               ; turn_made = view.turn_number
               ; expires_turn = view.turn_number + 2
               ; status = P_talk.Deal_status.Active
               ; created_seq = !last_reconciled_log_id
               }
             in
             social_ledger := P_talk.Social_ledger.record_deal !social_ledger deal;
             heuristic_agent.on_deal_agreed ~deal;
             Option.iter llm_agent_opt ~f:(fun a -> a.on_deal_agreed ~deal)
           | _ -> ());
          send_macros ~from_version [ Bot_macros.Macro.Table_talk { message = text } ];
          1)
        else 0
    in
    let rec actor_loop () =
      if t.stopped
      then return ()
      else (
        match !latest_state with
        | None ->
          let%bind () = wait_for_wakeup () in
          actor_loop ()
        | Some (version, view, log) ->
          (* Update local battlefield / turn / summoning sickness tracking from View.t *)
          let turn_key = view.turn_number, view.active_player in
          (match !last_turn_key with
           | Some prev when Tuple2.equal ~eq1:Int.equal ~eq2:Int.equal prev turn_key -> ()
           | _ ->
             last_turn_key := Some turn_key;
             land_played_this_turn := false;
             attacked_this_turn := false;
             summoning_sick_ids := Int.Set.empty);
          let my_player_opt = List.find view.players ~f:(fun p -> p.seat = my_seat) in
          (match my_player_opt with
           | Some me ->
             let current_bf_ids =
               List.map me.battlefield ~f:(fun o -> o.id) |> Int.Set.of_list
             in
             let newly_entered = Set.diff current_bf_ids !known_bf_ids in
             if not (Set.is_empty newly_entered)
             then summoning_sick_ids := Set.union !summoning_sick_ids newly_entered;
             known_bf_ids := current_bf_ids
           | None -> ());
          let mapping = Bot_bridge.Seat_mapping.create ~my_seat ~players:view.players in
          (* Reconcile public deeds with private Social_ledger *)
          let new_log_entries =
            List.filter log ~f:(fun e -> e.id > !last_reconciled_log_id)
          in
          if not (List.is_empty new_log_entries)
          then (
            let max_seq =
              List.fold new_log_entries ~init:!last_reconciled_log_id ~f:(fun acc e ->
                Int.max acc e.id)
            in
            let deeds =
              Bot_bridge.extract_public_deeds ~mapping ~players:view.players new_log_entries
            in
            let ledger', verdicts =
              P_talk.Social_ledger.reconcile_with_deeds
                !social_ledger
                ~self:(Bot_bridge.Seat_mapping.my_proto_seat mapping)
                ~current_turn:view.turn_number
                ~max_seq
                ~deeds
            in
            social_ledger := ledger';
            last_reconciled_log_id := max_seq;
            List.iter verdicts ~f:(fun (deal, culprit, reason) ->
              heuristic_agent.on_deal_status_changed ~deal ~culprit ~reason;
              Option.iter llm_agent_opt ~f:(fun a ->
                a.on_deal_status_changed ~deal ~culprit ~reason)));
          let deck_loaded =
            match my_player_opt with
            | None -> false
            | Some me ->
              me.hand_count > 0
              || me.library_count > 0
              || not (List.is_empty me.command)
          in
          let enough_players = List.length view.players >= 2 in
          (* Check for incoming deal/table-talk directed at this bot even off-priority *)
          let%bind () =
            if t.paused || not deck_loaded || not enough_players
            then return ()
            else (
              let incoming_deal =
                List.rev log
                |> List.find ~f:(fun e ->
                  e.id > !last_replied_chat_id
                  && Log_kind.equal e.kind Log_kind.Chat
                  && Option.value_map e.actor ~default:false ~f:(fun a -> a <> my_seat)
                  && is_deal_message ~bot_name:name e.text)
              in
              match incoming_deal with
              | None -> return ()
              | Some entry ->
                last_replied_chat_id := entry.id;
                let proposer_proto =
                  Option.bind entry.actor ~f:(Bot_bridge.Seat_mapping.to_proto mapping)
                in
                (match proposer_proto with
                 | None -> return ()
                 | Some proposer ->
                   let seat_view =
                     Bot_bridge.build_seat_view
                       ~game_id
                       ~mapping
                       ~my_seat
                       ~deck_name
                       ~summoning_sick_ids:!summoning_sick_ids
                       ~log
                       view
                   in
                   let trigger =
                     P_talk.Trigger.Deal_reply
                       { proposer; offer_text = entry.text; allow_counter = false }
                   in
                   let%map _sent =
                     emit_talk ~from_version:version ~mapping ~seat_view ~trigger ~view
                   in
                   ()))
          in
          let has_priority =
            match view.priority with
            | Some s -> s = my_seat
            | None -> false
          in
          if t.paused
             || (not deck_loaded)
             || (not enough_players)
             || (not has_priority)
             || version <= !last_acted_version
             || version < !min_ready_version
          then (
            let%bind () = wait_for_wakeup () in
            actor_loop ())
          else (
            (* Pace actions gently so humans can follow along on the tabletop *)
            let is_my_active_turn = view.active_player = my_seat in
            let delay =
              if Time_ns.Span.(think_delay <= zero)
              then Time_ns.Span.zero
              else if is_my_active_turn
              then think_delay
              else Time_ns.Span.min think_delay (Time_ns.Span.of_ms 140.0)
            in
            let%bind () =
              if Time_ns.Span.(delay > zero) then Clock_ns.after delay else return ()
            in
            (* Re-verify we weren't paused/stopped or superseded by a newer View *)
            let superseded =
              match !latest_state with
              | Some (v', _, _) -> v' > version
              | None -> false
            in
            if t.stopped || t.paused || superseded
            then actor_loop ()
            else (
              last_acted_version := version;
              let seat_view =
                Bot_bridge.build_seat_view
                  ~game_id
                  ~mapping
                  ~my_seat
                  ~deck_name
                  ~summoning_sick_ids:!summoning_sick_ids
                  ~log
                  view
              in
              let%bind () =
                (* Case 1: Declare Attackers step on bot's own turn *)
                if view.active_player = my_seat
                   && Step.equal view.step Step.Declare_attackers
                   && List.is_empty view.stack
                   && not !attacked_this_turn
                then (
                  attacked_this_turn := true;
                  let eligible_attackers, legal_defenders =
                    Bot_bridge.eligible_attackers
                      ~mapping
                      ~my_seat
                      ~summoning_sick_ids:!summoning_sick_ids
                      view
                  in
                  if List.is_empty eligible_attackers || List.is_empty legal_defenders
                  then (
                    (* Tier-0 fast pass: no eligible attackers *)
                    send_macros ~from_version:version [ Bot_macros.Macro.Pass_priority ];
                    return ())
                  else (
                    (* Optional combat bargaining table talk *)
                    let%bind talk_cmds =
                      if Option.equal
                           (Tuple2.equal ~eq1:Int.equal ~eq2:Int.equal)
                           !talked_combat_key
                           (Some turn_key)
                      then return 0
                      else (
                        talked_combat_key := Some turn_key;
                        emit_talk
                          ~from_version:version
                          ~mapping
                          ~seat_view
                          ~trigger:
                            (P_talk.Trigger.Attack_bargaining
                               { attacker = Bot_bridge.Seat_mapping.my_proto_seat mapping })
                          ~view)
                    in
                    let did = P_ids.Decision_id.of_int !decision_seq in
                    incr decision_seq;
                    let prompt =
                      P_action.Prompt_kind.Declare_attackers
                        { eligible_attackers; legal_defenders }
                    in
                    let%map action, _meta =
                      run_decide
                        ~decision_id:did
                        ~tier:P_rpc.Decision_tier.Tier_2_strategic
                        ~seat_view
                        ~prompt
                    in
                    let atk_macros =
                      match action with
                      | P_action.Declare_attackers assignments ->
                        (match
                           Bot_bridge.attack_assignments_to_macro
                             ~mapping
                             ~my_seat
                             view
                             assignments
                         with
                         | Some m -> [ m; Bot_macros.Macro.Pass_priority ]
                         | None -> [ Bot_macros.Macro.Pass_priority ])
                      | _ -> [ Bot_macros.Macro.Pass_priority ]
                    in
                    send_macros ~from_version:(version + talk_cmds) atk_macros))
                else (
                  (* Case 2: Priority window (main phase, combat responses, stack responses) *)
                  let%bind talk_cmds =
                    (* Optional high-leverage stack callout *)
                    match view.stack with
                    | top :: _
                      when top.controller <> my_seat
                           && (not (Set.mem !talked_stack_ids top.id))
                           && Option.value_map top.card ~default:false ~f:(fun c ->
                             c.cmc >= 5
                             || String.is_substring
                                  (String.lowercase c.oracle_text)
                                  ~substring:"destroy all") ->
                      talked_stack_ids := Set.add !talked_stack_ids top.id;
                      (match Bot_bridge.Seat_mapping.to_proto mapping top.controller with
                       | None -> return 0
                       | Some caster ->
                         emit_talk
                           ~from_version:version
                           ~mapping
                           ~seat_view
                           ~trigger:
                             (P_talk.Trigger.High_leverage_stack
                                { caster; spell_name = top.label })
                           ~view)
                    | []
                      when view.active_player = my_seat
                           && Step.equal view.step Step.First_main
                           && view.turn_number >= 2
                           && not
                                (Option.equal
                                   (Tuple2.equal ~eq1:Int.equal ~eq2:Int.equal)
                                   !talked_turn_key
                                   (Some turn_key)) ->
                      talked_turn_key := Some turn_key;
                      emit_talk
                        ~from_version:version
                        ~mapping
                        ~seat_view
                        ~trigger:
                          (P_talk.Trigger.Start_of_turn
                             { active = Bot_bridge.Seat_mapping.my_proto_seat mapping })
                        ~view
                    | _ -> return 0
                  in
                  let base_ver = version + talk_cmds in
                  let choices =
                    Bot_bridge.legal_priority_choices
                      ~mapping
                      ~my_seat
                      ~land_played_this_turn:!land_played_this_turn
                      ~summoning_sick_ids:!summoning_sick_ids
                      view
                  in
                  match choices with
                  | [] | [ _ ] ->
                    (* Tier-0 deterministic fast pass: no legal plays *)
                    send_macros ~from_version:base_ver [ Bot_macros.Macro.Pass_priority ];
                    return ()
                  | [ _; (P_action.Legal_choice.Play_land _, land_macro) ] ->
                    (* Tier-0 deterministic land drop: sole non-pass option is a single land *)
                    land_played_this_turn := true;
                    send_macros ~from_version:base_ver [ land_macro ];
                    return ()
                  | _ ->
                    let did = P_ids.Decision_id.of_int !decision_seq in
                    incr decision_seq;
                    let tier =
                      if not (List.is_empty view.stack)
                      then P_rpc.Decision_tier.Tier_2_strategic
                      else P_rpc.Decision_tier.Tier_1_routine
                    in
                    let prompt =
                      P_action.Prompt_kind.Priority (List.map choices ~f:fst)
                    in
                    let%map action, _meta =
                      run_decide ~decision_id:did ~tier ~seat_view ~prompt
                    in
                    let chosen_macro =
                      match action with
                      | P_action.Choose_legal_index { index; _ } ->
                        (match List.nth choices index with
                         | Some (_, m) -> m
                         | None -> Bot_macros.Macro.Pass_priority)
                      | P_action.Pass _ | _ -> Bot_macros.Macro.Pass_priority
                    in
                    (match chosen_macro with
                     | Bot_macros.Macro.Play_land _ -> land_played_this_turn := true
                     | _ -> ());
                    send_macros ~from_version:base_ver [ chosen_macro ])
              in
              actor_loop ())))
    in
    don't_wait_for (actor_loop ());
    return (Ok t)
;;

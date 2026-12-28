open! Core
open Async
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Quadrille_table
module P_seat = Quadrille_protocol.Seat
module P_ids = Quadrille_protocol.Ids
module P_card = Quadrille_protocol.Card
module P_phase = Quadrille_protocol.Phase
module P_action = Quadrille_protocol.Action
module P_stack = Quadrille_protocol.View.Stack_entry_view
module P_event = Quadrille_protocol.Event
module P_talk = Quadrille_protocol.Table_talk
module Cr_engine = Quadrille_rules.Cr_engine
module Cr_types = Quadrille_rules.Cr_types
module Step_result = Quadrille_rules.Engine_intf.Step_result

module Bot_spec = struct
  type t =
    { persona : Protocol.Bot_persona.t
    ; engine : Protocol.Bot_engine.t
    ; sparky_config : Bot_seat.Sparky_config.t
    }
end

module Seat_setup = struct
  type t =
    { seat : Seat.t
    ; name : string
    ; deck : Rules_deck.prepared_deck
    ; bot : Bot_spec.t option
    }
end

module Persist_event = struct
  type t =
    | Steps of
        { steps : Quadrille_pod.Replay_journal.Recorded_step.t list
        ; version : int
        }
    | Chat of
        { after_step_count : int
        ; after_engine_event_seq : int option
        ; seat : Seat.t
        ; message : string
        ; version : int
        }
    | Bot_paused of
        { seat : Seat.t
        ; paused : bool
        }
    | Finished of
        { outcome : P_event.Game_outcome.t
        ; version : int
        }
end

module Persisted_state = struct
  module Sparky_config_wire = struct
    type t =
      { host : string
      ; port : int
      ; model : string
      ; http_timeout_ms : float
      ; cooldown_ms : float
      }
    [@@deriving sexp_of, compare, equal, yojson]

    let of_config (c : Bot_seat.Sparky_config.t) : t =
      { host = c.host
      ; port = c.port
      ; model = c.model
      ; http_timeout_ms = Time_ns.Span.to_ms c.http_timeout
      ; cooldown_ms = Time_ns.Span.to_ms c.cooldown
      }
    ;;

    let to_config (t : t) : Bot_seat.Sparky_config.t =
      { host = t.host
      ; port = t.port
      ; model = t.model
      ; api_key = None
      ; allow_lan_http = false
      ; http_timeout = Time_ns.Span.of_ms t.http_timeout_ms
      ; cooldown = Time_ns.Span.of_ms t.cooldown_ms
      }
    ;;
  end

  module Deck_wire = struct
    type t =
      { deck : Quadrille_rules.Deck.t
      ; card_art : (string * Card_ref.t) list
      ; commander_name : string
      ; deck_name : string
      }
    [@@deriving sexp_of, compare, equal, yojson]

    let of_prepared (d : Rules_deck.prepared_deck) : t =
      { deck = d.deck
      ; card_art = Map.to_alist ~key_order:`Increasing d.card_art
      ; commander_name = d.commander_name
      ; deck_name = d.deck_name
      }
    ;;

    let to_prepared (t : t) : Rules_deck.prepared_deck =
      let card_art =
        List.fold t.card_art ~init:String.Map.empty ~f:(fun acc (k, v) ->
          Map.set acc ~key:k ~data:v)
      in
      { deck = t.deck
      ; card_art
      ; commander_name = t.commander_name
      ; deck_name = t.deck_name
      }
    ;;
  end

  module Bot_wire = struct
    type t =
      { persona : Protocol.Bot_persona.t
      ; engine : Protocol.Bot_engine.t
      ; sparky_config : Sparky_config_wire.t
      ; paused : bool [@yojson.default false]
      }
    [@@deriving sexp_of, compare, equal, yojson]
  end

  module Seat_wire = struct
    type t =
      { seat : Seat.t
      ; name : string
      ; deck : Deck_wire.t
      ; bot : Bot_wire.t option [@yojson.default None]
      }
    [@@deriving sexp_of, compare, equal, yojson]
  end

  module Chat_message = struct
    type t =
      { after_step_count : int
      ; after_engine_event_seq : int option [@yojson.default None]
      ; seat : Seat.t
      ; message : string
      }
    [@@deriving sexp_of, compare, equal, yojson]
  end

  type t =
    { seed : int
    ; max_turns : int
    ; initial_version : int
    ; current_version : int option [@yojson.default None]
    ; initial_log_id : int
    ; seats : Seat_wire.t list
    ; extra_defs : (string * Quadrille_rules.Cr_card_dsl.Card_def.t) list
        [@yojson.default []]
    ; steps : Quadrille_pod.Replay_journal.Recorded_step.t list [@yojson.default []]
    ; chat_messages : Chat_message.t list [@yojson.default []]
    ; expected_outcome : P_event.Game_outcome.t option [@yojson.default None]
    ; round_mulligans : bool [@default false] [@sexp_drop_default.equal] [@yojson.default false]
    ; face_down_id_encoding : Quadrille_pod.Replay_journal.Face_down_id_encoding.t option
        [@yojson.default None]
    ; legacy_pre_track_b_until_step : int option [@yojson.default None]
    ; snapshot_step_count : int option [@yojson.default None]
    ; snapshot_step_digest : string option [@yojson.default None]
    ; snapshot_engine_event_count : int option [@yojson.default None]
    ; snapshot_event_digest : string option [@yojson.default None]
    }
  [@@deriving sexp_of, compare, equal, yojson]
end

type bot_seat_state =
  { seat : Seat.t
  ; proto_seat : P_seat.t
  ; name : string
  ; persona : Protocol.Bot_persona.t
  ; engine : Protocol.Bot_engine.t
  ; deck_name : string
  ; sparky_config : Bot_seat.Sparky_config.t
  ; heuristic_agent : Quadrille_pod.Seat_agent.t
  ; llm_agent : Quadrille_pod.Seat_agent.t option
  ; telemetry : Quadrille_pod.Openai_agent.Telemetry.t
  ; mutable social_ledger : P_talk.Social_ledger.t
  ; mutable opening_bottomed_cards : P_card.Oracle_card.t list
  ; mutable sparky_backoff_until : Time_ns.t option
  ; mutable paused : bool
  ; mutable auto_paused : bool
  ; mutable status : string
  }

type t =
  { game_id : P_ids.Game_id.t
  ; seed : int
  ; max_turns : int
  ; initial_version : int
  ; initial_log_id : int
  ; engine : Cr_engine.t
  ; recorder : Quadrille_pod.Replay_journal.Recorder.t
  ; seats : P_seat.t list
  ; seat_names : string array
  ; seat_decks : Rules_deck.prepared_deck option array
  ; extra_defs_alist : (string * Quadrille_rules.Cr_card_dsl.Card_def.t) list
  ; bot_configs : bot_seat_state option array
  ; art_by_name : Card_ref.t String.Map.t
  ; bot_think_delay : Time_ns.Span.t
  ; stack_names : string Int.Table.t
  ; deed_tracker : P_event.Deed_tracker.t
  ; advance_sequencer : unit Throttle.Sequencer.t
  ; on_update : new_logs:Log_entry.t list -> unit
  ; on_bots_changed : unit -> unit
  ; mutable on_persist_event : Persist_event.t -> unit
  ; mutable phase : Protocol.Rules_game_phase.t
  ; mutable last_event_seq : int
  ; mutable log_entries_rev : Log_entry.t list
  ; mutable next_log_id : int
  ; mutable next_decision_id : P_ids.Decision_id.t
  (* A room version can change during the same decision (chat, yields,
     another opening hand). Count accepted actions separately per seat. *)
  ; decision_serials : int array
  ; mutable next_talk_id : P_ids.Talk_window_id.t
  ; mutable version : int
  ; mutable step_count : int
  ; mutable chat_messages_rev : Persisted_state.Chat_message.t list
  ; mutable in_flight_talk : bool
  ; mutable resumed_pending_talk : (P_talk.Trigger.t * P_seat.t list) option
  ; mutable face_down_id_encoding : Quadrille_pod.Replay_journal.Face_down_id_encoding.t
  ; mutable legacy_pre_track_b_until_step : int option
  ; mutable closed : bool
  }

let ready_status_for_engine = function
  | Protocol.Bot_engine.Heuristic -> "Ready (Heuristic)"
  | Protocol.Bot_engine.Sparky_llm -> "Ready (Sparky)"
;;

let card_has_art (card : Card_ref.t) =
  Option.is_some card.scryfall_id
  || List.exists card.faces ~f:(fun f ->
    Option.is_some f.image_uri
    || Option.is_some f.image_uri_small
    || Option.is_some f.image_uri_large
    || Option.is_some f.art_crop_uri)
;;

let merge_art_maps maps =
  List.fold maps ~init:String.Map.empty ~f:(fun acc m ->
    Map.fold m ~init:acc ~f:(fun ~key ~data acc ->
      Map.update acc key ~f:(function
        | None -> data
        | Some existing ->
          if card_has_art data && not (card_has_art existing) then data else existing)))
;;

let phase_to_step : P_phase.t -> Step.t = function
  | P_phase.Untap -> Step.Untap
  | Upkeep -> Step.Upkeep
  | Draw -> Step.Draw
  | Precombat_main -> Step.First_main
  | Begin_combat -> Step.Beginning_of_combat
  | Declare_attackers -> Step.Declare_attackers
  | Declare_blockers -> Step.Declare_blockers
  | Combat_damage -> Step.Combat_damage
  | End_combat -> Step.End_of_combat
  | Postcombat_main -> Step.Second_main
  | End_step -> Step.End_step
  | Cleanup -> Step.Cleanup
;;

let standing_yield_to_auto_pass = function
  | None -> Auto_pass.Off
  | Some P_action.Standing_yield.Until_my_turn -> Auto_pass.Until_my_next_turn
  | Some Until_combat -> Auto_pass.Until_end_of_turn
  | Some Wake_on_high_leverage -> Auto_pass.Until_stack_changes
;;

let counter_kind_to_string : Cr_types.Counter_kind.t -> string = function
  | Plus_one -> "+1/+1"
  | Minus_one -> "-1/-1"
  | Charge -> "charge"
  | Quest -> "quest"
  | Blood -> "blood"
  | Descent -> "descent"
  | Stun -> "stun"
  | Vow -> "vow"
  | Loyalty -> "loyalty"
  | Generic s -> s
;;

let counters_of_cr_object (obj : Cr_types.Cr_object.t) : Counter_map.t =
  Map.fold obj.counters ~init:Counter_map.empty ~f:(fun ~key ~data acc ->
    if data > 0 then Counter_map.set acc ~key:(counter_kind_to_string key) ~data else acc)
;;

let playable_card_ids_of_prompt (prompt : P_action.Prompt_kind.t) : int list =
  match prompt with
  | Priority choices ->
    let seen = Int.Hash_set.create () in
    List.filter_map choices ~f:(function
      | P_action.Legal_choice.Pass -> None
      | Special_action { card_id; _ } | Play_land { card_id; _ } | Cast_spell { card_id; _ } ->
        let id = P_ids.Card_instance_id.to_int card_id in
        if Hash_set.mem seen id
        then None
        else (
          Hash_set.add seen id;
          Some id))
  | Declare_attackers _ | Declare_blockers _ | Choose_options _ -> []
;;

let proto_seat_of_int seat = P_seat.of_int seat
let is_seated t ps = List.mem t.seats ps ~equal:P_seat.equal

let seat_name_fn t (s : P_seat.t) =
  let idx = P_seat.to_int s in
  if idx >= 0 && idx < Array.length t.seat_names
  then t.seat_names.(idx)
  else P_seat.to_string s
;;

let record_stack_names_from_engine t =
  List.iter (Cr_engine.Inspect.stack_entries t.engine) ~f:(fun item ->
    Hashtbl.set
      t.stack_names
      ~key:(P_ids.Stack_item_id.to_int item.stack_id)
      ~data:item.card_name)
;;

let flush_events ?on_after_event_seq t : Log_entry.t list =
  record_stack_names_from_engine t;
  let all_events = Cr_engine.events t.engine in
  let new_events =
    List.filter all_events ~f:(fun ev -> P_ids.Event_seq.to_int ev.seq > t.last_event_seq)
  in
  let object_name id =
    Cr_engine.Inspect.find_object t.engine id
    |> Option.map ~f:(fun o ->
      if o.face_down
      then (
        let pid =
          Cr_engine.Inspect.public_id_for_viewer t.engine ~viewer:None id
          |> P_ids.Card_instance_id.to_int
        in
        sprintf "Face-down creature (#%d)" pid)
      else Cr_types.Cr_object.physical_name o)
  in
  let stack_name sid = Hashtbl.find t.stack_names (P_ids.Stack_item_id.to_int sid) in
  let seat_names = seat_name_fn t in
  let new_logs =
    List.filter_map new_events ~f:(fun ev ->
      let ev_seq = P_ids.Event_seq.to_int ev.seq in
      t.last_event_seq <- Int.max t.last_event_seq ev_seq;
      (match ev.payload with
       | Spell_cast { stack_id; card_name; _ } ->
         Hashtbl.set
           t.stack_names
           ~key:(P_ids.Stack_item_id.to_int stack_id)
           ~data:card_name
       | _ -> ());
      let id = t.next_log_id in
      let entry_opt =
        match
          Rules_log.event_to_log_entry_with_stack ~id ~seat_names ~object_name ~stack_name ev
        with
        | None -> None
        | Some entry ->
          t.next_log_id <- id + 1;
          t.log_entries_rev <- entry :: t.log_entries_rev;
          Some entry
      in
      Option.iter on_after_event_seq ~f:(fun f -> f ev_seq);
      entry_opt)
  in
  (* Reconcile tracked social deeds and turn-expired deals for bot agents.
     Track [deed_max_seq] strictly from actual deed sequence numbers so live vs restored
     [last_reconciled_seq] never depends on how events were batched into [flush_events]. *)
  let _tracker_max_seq, deeds = P_event.Deed_tracker.advance t.deed_tracker all_events in
  let deed_max_seq =
    List.fold deeds ~init:0 ~f:(fun acc d -> Int.max acc (P_talk.Public_deed.seq d))
  in
  let current_turn = Cr_engine.Inspect.turn t.engine in
  Array.iter t.bot_configs ~f:(function
    | None -> ()
    | Some bot ->
      let has_expired =
        List.exists bot.social_ledger.active_deals ~f:(fun d ->
          current_turn > d.expires_turn)
      in
      if (not (List.is_empty bot.social_ledger.active_deals))
         && ((not (List.is_empty deeds)) || has_expired)
      then (
        let updated, verdicts =
          P_talk.Social_ledger.reconcile_with_deeds
            bot.social_ledger
            ~self:bot.proto_seat
            ~current_turn
            ~max_seq:deed_max_seq
            ~deeds
        in
        bot.social_ledger <- updated;
        List.iter verdicts ~f:(fun (deal, culprit, reason) ->
          bot.heuristic_agent.on_deal_status_changed ~deal ~culprit ~reason;
          Option.iter bot.llm_agent ~f:(fun llm ->
            llm.on_deal_status_changed ~deal ~culprit ~reason))));
  new_logs
;;

(* #24: Register public agreements consistently across ALL seated bot ledgers (including
   witnesses so betrayal penalties apply identically to [Match_runner]) and propagate
   evictions from the 6-deal cap with identical reputation effects in both live play
   and replay. *)
let record_public_deal_in_session (t : t) (deal : P_talk.Deal_entry.t) =
  List.iter t.seats ~f:(fun target_seat ->
    let sidx = P_seat.to_int target_seat in
    Option.iter t.bot_configs.(sidx) ~f:(fun b ->
      let _, evicted =
        P_talk.Social_ledger.record_deal_with_evicted b.social_ledger deal
      in
      let ledger_after_evict =
        List.fold evicted ~init:b.social_ledger ~f:(fun acc ev_deal ->
          P_talk.Social_ledger.apply_deal_verdict
            acc
            ~self:b.proto_seat
            ~deal:ev_deal
            ~culprit:None
            ~reason:"Evicted by active-deal cap")
      in
      b.social_ledger <- P_talk.Social_ledger.record_deal ledger_after_evict deal;
      List.iter evicted ~f:(fun ev_deal ->
        b.heuristic_agent.on_deal_status_changed
          ~deal:ev_deal
          ~culprit:None
          ~reason:"Evicted by active-deal cap";
        Option.iter b.llm_agent ~f:(fun llm ->
          llm.on_deal_status_changed
            ~deal:ev_deal
            ~culprit:None
            ~reason:"Evicted by active-deal cap"));
      b.heuristic_agent.on_deal_agreed ~deal;
      Option.iter b.llm_agent ~f:(fun llm -> llm.on_deal_agreed ~deal)))
;;

let notify_current_version t ~new_logs = if not t.closed then t.on_update ~new_logs

let bump_and_notify t ~new_logs =
  t.version <- t.version + 1;
  notify_current_version t ~new_logs
;;

let push_step_to_recorder t (step : Quadrille_pod.Replay_journal.Recorded_step.t) =
  (match step with
   | Advance_talk { trigger } ->
     Quadrille_pod.Replay_journal.Recorder.record_advance_talk t.recorder ~trigger
   | Action_step { seat; action; expected_ok } ->
     (* Both live submissions and restore pass here, including bot choices
        and a pass caused by setting a standing yield. *)
     if expected_ok then (
       let i = P_seat.to_int seat in
       t.decision_serials.(i) <- t.decision_serials.(i) + 1);
     Quadrille_pod.Replay_journal.Recorder.record_action
       t.recorder
       ~seat
       ~action
       ~expected_ok
   | Talk_step { seat; trigger; submission; intent } ->
     Quadrille_pod.Replay_journal.Recorder.record_talk
       t.recorder
       ~seat
       ~trigger
       ~submission
       ?intent
       ()
   | Reveal_card { card_id; viewer; at_prompt } ->
     Quadrille_pod.Replay_journal.Recorder.record_reveal
       t.recorder
       ~at_prompt
       ~card_id
       ~viewer
       ()
   | Set_standing_yield { seat; standing_yield; at_prompt } ->
     Quadrille_pod.Replay_journal.Recorder.record_standing_yield
       t.recorder
       ~at_prompt
       ~seat
       ~standing_yield
       ()
   | Set_hold_priority { seat; hold_priority; at_prompt } ->
     Quadrille_pod.Replay_journal.Recorder.record_hold_priority
       t.recorder
       ~at_prompt
       ~seat
       ~hold_priority
       ());
  t.step_count <- t.step_count + 1
;;

let record_steps ?version t (steps : Quadrille_pod.Replay_journal.Recorded_step.t list) =
  if not (List.is_empty steps)
  then (
    List.iter steps ~f:(push_step_to_recorder t);
    let version = Option.value version ~default:(t.version + 1) in
    t.on_persist_event (Persist_event.Steps { steps; version }))
;;

let record_step ?version t step = record_steps ?version t [ step ]

let set_bot_status t (bot : bot_seat_state) new_status =
  if (not t.closed) && (not bot.paused) && not (String.equal bot.status new_status)
  then (
    bot.status <- new_status;
    t.on_bots_changed ())
;;

let sparky_available (bot : bot_seat_state) =
  match bot.llm_agent, bot.sparky_backoff_until with
  | None, _ -> false
  | Some _, None -> true
  | Some _, Some until_ts -> Time_ns.(now () >= until_ts)
;;

let bot_decide t (bot : bot_seat_state) ~tier ~prompt ~retry_error =
  let decision_id = t.next_decision_id in
  t.next_decision_id <- P_ids.Decision_id.succ decision_id;
  match bot.llm_agent with
  | Some llm when sparky_available bot ->
    let view = Cr_engine.project_for_seat t.engine bot.proto_seat in
    set_bot_status t bot "Thinking (Sparky)…";
    let before_fb = Quadrille_pod.Openai_agent.Telemetry.fallbacks bot.telemetry in
    let%bind result =
      Clock_ns.with_timeout
        bot.sparky_config.http_timeout
        (Monitor.try_with (fun () ->
           llm.decide ~decision_id ~tier ~view ~prompt ~retry_error))
    in
    (match result with
     | `Result (Ok (action, _meta)) ->
       let after_fb = Quadrille_pod.Openai_agent.Telemetry.fallbacks bot.telemetry in
       if after_fb > before_fb
       then (
         bot.sparky_backoff_until
         <- Some (Time_ns.add (Time_ns.now ()) bot.sparky_config.cooldown);
         set_bot_status t bot "Heuristic fallback (Sparky asleep)")
       else (
         bot.sparky_backoff_until <- None;
         set_bot_status t bot "Ready (Sparky)");
       return action
     | `Timeout | `Result (Error _) ->
       bot.sparky_backoff_until
       <- Some (Time_ns.add (Time_ns.now ()) bot.sparky_config.cooldown);
       set_bot_status t bot "Heuristic fallback (Sparky asleep)";
       let%map action, _meta =
         bot.heuristic_agent.decide ~decision_id ~tier ~view ~prompt ~retry_error
       in
       action)
  | Some _ ->
    let view = Cr_engine.project_for_seat t.engine bot.proto_seat in
    set_bot_status t bot "Heuristic fallback (Sparky asleep)";
    let%map action, _meta =
      bot.heuristic_agent.decide ~decision_id ~tier ~view ~prompt ~retry_error
    in
    action
  | None ->
    set_bot_status t bot "Ready (Heuristic)";
    (match tier, retry_error with
     | Quadrille_protocol.Rpc_protocol.Decision_tier.Tier_2_strategic, None ->
       let pod_persona = Protocol.Bot_persona.to_pod_persona bot.persona in
       let seat_idx = P_seat.to_int bot.proto_seat in
       let start_serial = t.decision_serials.(seat_idx) in
       let session =
         Quadrille_pod.Bot_ismcts.Session.create
           ~config:Quadrille_pod.Bot_ismcts.Config.vtt_default
           ~engine:t.engine
           ~observer:bot.proto_seat
           ~persona:pod_persona
           ~ledger:bot.social_ledger
           ~prompt
           ()
       in
       let rec step_loop () =
         if t.closed || bot.paused || t.decision_serials.(seat_idx) <> start_serial
         then return (P_action.Pass { standing_yield = None })
         else if Quadrille_pod.Bot_ismcts.Session.is_done session
         then return (Quadrille_pod.Bot_ismcts.Session.finish session).action
         else (
           Quadrille_pod.Bot_ismcts.Session.step_batch session ~max_iters:1;
           let%bind () = Scheduler.yield () in
           step_loop ())
       in
       step_loop ()
     | _ ->
       let view = Cr_engine.project_for_seat t.engine bot.proto_seat in
       let%map action, _meta =
         bot.heuristic_agent.decide ~decision_id ~tier ~view ~prompt ~retry_error
       in
       action)
;;

let bot_speak t (bot : bot_seat_state) ~trigger : Quadrille_pod.Seat_agent.Speak_result.t Deferred.t =
  let window_id = t.next_talk_id in
  t.next_talk_id <- P_ids.Talk_window_id.succ window_id;
  let view = Cr_engine.project_for_seat t.engine bot.proto_seat in
  match bot.llm_agent with
  | Some llm when sparky_available bot ->
    let before_fb = Quadrille_pod.Openai_agent.Telemetry.fallbacks bot.telemetry in
    let%bind result =
      Clock_ns.with_timeout
        bot.sparky_config.http_timeout
        (Monitor.try_with (fun () ->
           llm.speak ~window_id ~trigger ~view ~max_chars:160))
    in
    (match result with
     | `Result (Ok res) ->
       let after_fb = Quadrille_pod.Openai_agent.Telemetry.fallbacks bot.telemetry in
       if after_fb > before_fb
       then (
         bot.sparky_backoff_until
         <- Some (Time_ns.add (Time_ns.now ()) bot.sparky_config.cooldown);
         set_bot_status t bot "Heuristic fallback (Sparky asleep)")
       else bot.sparky_backoff_until <- None;
       return res
     | `Timeout | `Result (Error _) ->
       bot.sparky_backoff_until
       <- Some (Time_ns.add (Time_ns.now ()) bot.sparky_config.cooldown);
       set_bot_status t bot "Heuristic fallback (Sparky asleep)";
       bot.heuristic_agent.speak ~window_id ~trigger ~view ~max_chars:160)
  | _ -> bot.heuristic_agent.speak ~window_id ~trigger ~view ~max_chars:160
;;

let outcome_to_phase t (outcome : P_event.Game_outcome.t) : Protocol.Rules_game_phase.t =
  match outcome with
  | Winner seat ->
    let idx = P_seat.to_int seat in
    Protocol.Rules_game_phase.Finished
      { winner = Some idx; reason = sprintf "%s wins!" (seat_name_fn t seat) }
  | Draw_loop_detected _ ->
    Protocol.Rules_game_phase.Finished
      { winner = None; reason = "Draw (infinite loop detected)" }
  | Draw_turn_limit { surviving_seats = []; _ } ->
    Protocol.Rules_game_phase.Finished
      { winner = None; reason = "Draw (all remaining players were eliminated)" }
  | Draw_turn_limit { max_turns; _ } ->
    Protocol.Rules_game_phase.Finished
      { winner = None; reason = sprintf "Draw (turn limit %d reached)" max_turns }
;;

let apply_bot_fallback t (bot : bot_seat_state) action =
  let seat = bot.proto_seat in
  let result = Cr_engine.apply_action t.engine seat action in
  record_step
    ~version:t.version
    t
    (Quadrille_pod.Replay_journal.Recorded_step.Action_step
       { seat; action; expected_ok = Result.is_ok result });
  match result with
  | Ok () -> ()
  | Error reason ->
    (* Leave a rejected final decision in place for inspection, instead of
       asking the same bot for the same action forever. *)
    bot.paused <- true;
    bot.auto_paused <- false;
    bot.status <- "Paused: " ^ reason;
    t.on_persist_event (Persist_event.Bot_paused { seat = P_seat.to_int seat; paused = true });
    t.on_bots_changed ()
;;

(* Declarations wait for earlier seats. Bottom choices are simultaneous,
   so a bot can submit one even when a human has not yet chosen. *)
let next_opening_bot t =
  Array.find_map t.bot_configs ~f:(function
    | Some bot when not bot.paused ->
      Option.map
        (Cr_engine.Inspect.opening_prompt t.engine bot.proto_seat)
        ~f:(fun info -> bot, info)
    | _ -> None)
;;

let apply_bot_opening_async
  t
  (bot : bot_seat_state)
  (info : Cr_engine.Inspect.Opening_prompt.t)
  : unit Deferred.t
  =
  let seat = bot.proto_seat in
  let view = Cr_engine.project_for_seat t.engine seat in
  let known_deck =
    Option.map t.seat_decks.(P_seat.to_int seat) ~f:(fun d -> d.deck.mainboard)
  in
  let mode, mulligans_taken, next_mulligan_free, bottom_if_keep, can_mulligan, hand_card_ids
    =
    match info with
    | Keep_or_mull
        { mulligans_taken
        ; next_mulligan_free
        ; bottom_if_keep
        ; can_mulligan
        ; hand_card_ids
        } ->
      ( `Keep_or_mull
      , mulligans_taken
      , next_mulligan_free
      , bottom_if_keep
      , can_mulligan
      , hand_card_ids )
    | Bottom { mulligans_taken; bottom_count; hand_card_ids } ->
      `Bottom bottom_count, mulligans_taken, false, bottom_count, false, hand_card_ids
  in
  let session =
    Quadrille_pod.Bot_mulligan.Session.create
      ?known_deck
      ~bottomed_cards:bot.opening_bottomed_cards
      ~next_mulligan_free
      view
      ~mulligans_taken
      ~bottom_if_keep
      ~can_mulligan
      ~hand_card_ids
  in
  let rec step_loop () =
    if t.closed || bot.paused
    then return None
    else if Quadrille_pod.Bot_mulligan.Session.is_done session
    then return (Some (Quadrille_pod.Bot_mulligan.Session.finish_action session mode))
    else (
      (* Step a small deterministic batch of Monte Carlo mulligan samples per turn of the
         Async scheduler so paid mulligans never stall unrelated rooms. *)
      Quadrille_pod.Bot_mulligan.Session.step_batch session ~max_samples:2;
      let%bind () = Scheduler.yield () in
      step_loop ())
  in
  let%map action_opt = step_loop () in
  match action_opt with
  | None -> ()
  | Some action ->
    if (not t.closed)
       && (not bot.paused)
       && Option.is_some (Cr_engine.Inspect.opening_prompt t.engine seat)
    then (
      let result = Cr_engine.apply_action t.engine seat action in
      if Result.is_ok result
      then (
        match info, action with
        | Bottom { hand_card_ids; _ }, Choose_option_indices idxs ->
          let id_set =
            List.filter_map idxs ~f:(List.nth hand_card_ids)
            |> P_ids.Card_instance_id.Set.of_list
          in
          let chosen_oracles =
            List.filter_map view.my_hand ~f:(fun c ->
              Option.some_if (Set.mem id_set c.instance_id) c.oracle)
          in
          bot.opening_bottomed_cards <- chosen_oracles
        | Keep_or_mull _, _ -> bot.opening_bottomed_cards <- []
        | _ -> ());
      t.version <- t.version + 1;
      record_step
        ~version:t.version
        t
        (Quadrille_pod.Replay_journal.Recorded_step.Action_step
           { seat; action; expected_ok = Result.is_ok result });
      if Result.is_error result
      then (
        (* The generic pending prompt may belong to a player at a different stage. *)
        let count =
          match info with
          | Keep_or_mull _ -> 1
          | Bottom { bottom_count; _ } -> bottom_count
        in
        apply_bot_fallback t bot (Choose_option_indices (List.init count ~f:Fn.id))))
;;

let rec advance_loop t : unit Deferred.t =
  if t.closed || not (Protocol.Rules_game_phase.equal t.phase Protocol.Rules_game_phase.Active)
  then return ()
  else (
    let step_result =
      match t.resumed_pending_talk with
      | Some (trigger, seats_to_ask) ->
        t.resumed_pending_talk <- None;
        Step_result.Needs_talk { trigger; seats_to_ask }
      | None -> Cr_engine.advance t.engine
    in
    match step_result with
    | Step_result.Finished outcome ->
      let new_logs = flush_events t in
      t.phase <- outcome_to_phase t outcome;
      t.version <- t.version + 1;
      t.on_persist_event (Persist_event.Finished { outcome; version = t.version });
      notify_current_version t ~new_logs;
      Array.iter t.bot_configs ~f:(function
        | None -> ()
        | Some bot ->
          don't_wait_for (bot.heuristic_agent.on_game_over ~game_id:t.game_id ~outcome);
          Option.iter bot.llm_agent ~f:(fun llm ->
            don't_wait_for (llm.on_game_over ~game_id:t.game_id ~outcome)));
      return ()
    | Step_result.Needs_talk { trigger; seats_to_ask } ->
      (* Buffer Advance_talk + all Talk_steps and commit them to the recorder & WAL as one
         atomic batch once all speakers finish, so a crash mid-talk-window never persists a
         partial window that would skip remaining speakers on restore. *)
      t.in_flight_talk <- true;
      let talk_steps_rev =
        ref [ Quadrille_pod.Replay_journal.Recorded_step.Advance_talk { trigger } ]
      in
      let%bind () =
        Monitor.protect
          ~finally:(fun () ->
            t.in_flight_talk <- false;
            return ())
          (fun () ->
            let pre_logs = flush_events t in
            if not (List.is_empty pre_logs) then bump_and_notify t ~new_logs:pre_logs;
            let%map () =
              Deferred.List.iter ~how:`Sequential seats_to_ask ~f:(fun seat ->
                if t.closed
                then return ()
                else (
                  let idx = P_seat.to_int seat in
                  match t.bot_configs.(idx) with
                  | None ->
                    (* Human seat: do not block on automatic talk windows *)
                    Cr_engine.record_speech t.engine seat trigger P_talk.Submission.Silent;
                    talk_steps_rev
                    := Quadrille_pod.Replay_journal.Recorded_step.Talk_step
                         { seat
                         ; trigger
                         ; submission = P_talk.Submission.Silent
                         ; intent = None
                         }
                       :: !talk_steps_rev;
                    return ()
                  | Some bot ->
                    if bot.paused
                    then (
                      Cr_engine.record_speech t.engine seat trigger P_talk.Submission.Silent;
                      talk_steps_rev
                      := Quadrille_pod.Replay_journal.Recorded_step.Talk_step
                           { seat
                           ; trigger
                           ; submission = P_talk.Submission.Silent
                           ; intent = None
                           }
                         :: !talk_steps_rev;
                      return ())
                    else (
                      let register_agreed_deal
                        ~proposer
                        ~counterparty
                        ~kind
                        ~summary
                        ~duration_turns
                        =
                        (* Flush events through the accepting speech step first so
                           [created_seq] matches restore's post-step sequence boundary. *)
                        let step_logs = flush_events t in
                        if not (List.is_empty step_logs)
                        then bump_and_notify t ~new_logs:step_logs;
                        let turn = Cr_engine.Inspect.turn t.engine in
                        let deal : P_talk.Deal_entry.t =
                          { proposer
                          ; counterparty
                          ; kind
                          ; summary
                          ; turn_made = turn
                          ; expires_turn = turn + Int.max 1 duration_turns
                          ; status = P_talk.Deal_status.Active
                          ; created_seq = t.last_event_seq
                          }
                        in
                        record_public_deal_in_session t deal
                      in
                      let%bind speak_res = bot_speak t bot ~trigger in
                      if t.closed
                      then return ()
                      else (
                        let submission = speak_res.submission in
                        let intent = speak_res.intent in
                        Cr_engine.record_speech t.engine seat trigger submission;
                        talk_steps_rev
                        := Quadrille_pod.Replay_journal.Recorded_step.Talk_step
                             { seat; trigger; submission; intent }
                           :: !talk_steps_rev;
                        (* Execute proposal -> Deal_reply -> Accept/Counteroffer flow
                           so negotiated terms are preserved and registered live. *)
                        match submission, intent with
                        | ( P_talk.Submission.Speak { text = offer_text; _ }
                          , Some
                              (P_talk.Deal_intent.Propose
                                 { to_seat; kind; summary; duration_turns }) ) ->
                          let candidate_targets =
                            match to_seat with
                            | Some target -> [ target ]
                            | None ->
                              List.filter t.seats ~f:(fun s ->
                                (not (P_seat.equal s seat))
                                && Cr_engine.Inspect.is_alive t.engine s)
                          in
                          let responder_opt =
                            List.find_map candidate_targets ~f:(fun target ->
                              if P_seat.equal target seat
                                 || not (Cr_engine.Inspect.is_alive t.engine target)
                              then None
                              else (
                                match t.bot_configs.(P_seat.to_int target) with
                                | Some rb when not rb.paused -> Some (target, rb)
                                | _ -> None))
                          in
                          (match responder_opt with
                           | None -> return ()
                           | Some (responder, responder_bot) ->
                             let reply_trigger =
                               P_talk.Trigger.Deal_reply
                                 { proposer = seat; offer_text; allow_counter = true }
                             in
                             let%bind reply_res =
                               bot_speak t responder_bot ~trigger:reply_trigger
                             in
                             if t.closed
                             then return ()
                             else (
                               Cr_engine.record_speech
                                 t.engine
                                 responder
                                 reply_trigger
                                 reply_res.submission;
                               talk_steps_rev
                               := Quadrille_pod.Replay_journal.Recorded_step.Talk_step
                                    { seat = responder
                                    ; trigger = reply_trigger
                                    ; submission = reply_res.submission
                                    ; intent = reply_res.intent
                                    }
                                  :: !talk_steps_rev;
                               match reply_res.submission, reply_res.intent with
                               | _, Some (P_talk.Deal_intent.Accept { proposer })
                                 when P_seat.equal proposer seat ->
                                 register_agreed_deal
                                   ~proposer:seat
                                   ~counterparty:responder
                                   ~kind
                                   ~summary
                                   ~duration_turns;
                                 return ()
                               | ( P_talk.Submission.Speak { text = counter_text; _ }
                                 , Some
                                     (P_talk.Deal_intent.Counteroffer
                                        { kind = c_kind
                                        ; summary = c_summary
                                        ; duration_turns = c_dur
                                        ; _
                                        }) ) ->
                                 let close_trigger =
                                   P_talk.Trigger.Deal_reply
                                     { proposer = responder
                                     ; offer_text = counter_text
                                     ; allow_counter = false
                                     }
                                 in
                                 let%map close_res =
                                   bot_speak t bot ~trigger:close_trigger
                                 in
                                 if not t.closed
                                 then (
                                   Cr_engine.record_speech
                                     t.engine
                                     seat
                                     close_trigger
                                     close_res.submission;
                                   talk_steps_rev
                                   := Quadrille_pod.Replay_journal.Recorded_step.Talk_step
                                        { seat
                                        ; trigger = close_trigger
                                        ; submission = close_res.submission
                                        ; intent = close_res.intent
                                        }
                                      :: !talk_steps_rev;
                                   match close_res.intent with
                                   | Some (P_talk.Deal_intent.Accept { proposer })
                                     when P_seat.equal proposer responder ->
                                     register_agreed_deal
                                       ~proposer:responder
                                       ~counterparty:seat
                                       ~kind:c_kind
                                       ~summary:c_summary
                                       ~duration_turns:c_dur
                                   | _ -> ())
                               | _ -> return ()))
                        | _ -> return ()))))
            in
            let new_logs = flush_events t in
            if not (List.is_empty new_logs) then bump_and_notify t ~new_logs;
            if not t.closed
            then record_steps ~version:t.version t (List.rev !talk_steps_rev))
      in
      advance_loop t
    | Step_result.Needs_decision { seat; _ }
      when Option.is_some (Cr_engine.Inspect.opening_prompt t.engine seat) ->
      (match next_opening_bot t with
       | Some (bot, _info) ->
         (* Yield before each opening mulligan/bottom decision so multi-seat Monte Carlo
            mulligan evaluations never chain synchronously and stall unrelated rooms. *)
         let%bind () = Scheduler.yield () in
         if t.closed || bot.paused
         then return ()
         else (
           match Cr_engine.Inspect.opening_prompt t.engine bot.proto_seat with
           | None -> advance_loop t
           | Some current_info ->
             let%bind () = apply_bot_opening_async t bot current_info in
             if t.closed
             then return ()
             else (
               notify_current_version t ~new_logs:(flush_events t);
               advance_loop t))
       | None ->
         bump_and_notify t ~new_logs:(flush_events t);
         return ())
    | Step_result.Needs_decision { seat; tier; prompt } ->
      let new_logs = flush_events t in
      let idx = P_seat.to_int seat in
      (match t.bot_configs.(idx) with
       | None | Some { paused = true; _ } ->
         bump_and_notify t ~new_logs;
         return ()
       | Some bot ->
         bump_and_notify t ~new_logs;
         let%bind () =
           if Time_ns.Span.(t.bot_think_delay > zero)
           then Clock_ns.after t.bot_think_delay
           else Scheduler.yield ()
         in
         if t.closed || bot.paused
         then return ()
         else (
           let%bind action = bot_decide t bot ~tier ~prompt ~retry_error:None in
           if t.closed || bot.paused
           then return ()
           else (
             let%bind () =
               let res = Cr_engine.apply_action t.engine seat action in
               t.version <- t.version + 1;
               record_step
                 ~version:t.version
                 t
                 (Quadrille_pod.Replay_journal.Recorded_step.Action_step
                    { seat; action; expected_ok = Result.is_ok res });
               match res with
               | Ok () -> return ()
               | Error err ->
                 (* Fallback cleanly to heuristic / safe action so bot never stalls *)
                 let decision_id = t.next_decision_id in
                 t.next_decision_id <- P_ids.Decision_id.succ decision_id;
                 let view = Cr_engine.project_for_seat t.engine seat in
                 let%map retry_action, _ =
                   bot.heuristic_agent.decide
                     ~decision_id
                     ~tier
                     ~view
                     ~prompt
                     ~retry_error:(Some err)
                 in
                 if (not t.closed) && not bot.paused
                 then (
                   let retry_res = Cr_engine.apply_action t.engine seat retry_action in
                   record_step
                     ~version:t.version
                     t
                     (Quadrille_pod.Replay_journal.Recorded_step.Action_step
                        { seat
                        ; action = retry_action
                        ; expected_ok = Result.is_ok retry_res
                        });
                   match retry_res with
                   | Ok () -> ()
                   | Error _ -> apply_bot_fallback t bot (Cr_engine.fallback_action t.engine prompt))
             in
             let post_logs = flush_events t in
             notify_current_version t ~new_logs:post_logs;
             advance_loop t))))
;;

let advance_until_human_or_done t =
  Throttle.enqueue t.advance_sequencer (fun () -> advance_loop t)
;;

let schedule_advance t = don't_wait_for (advance_until_human_or_done t)

let create
      ~room_code
      ~seed
      ?(max_turns = 50)
      ?(initial_version = 1)
      ?(initial_log_id = 1)
      ?(bot_think_delay = Time_ns.Span.of_ms 400.0)
      ?(extra_defs = String.Map.empty)
      ~(seats : Seat_setup.t list)
      ~on_update
      ~on_bots_changed
      ?(on_persist_event = fun _ -> ())
      ()
  : (t, string) Deferred.Result.t
  =
  let by_seat = Array.create ~len:4 None in
  let dup_or_bad = ref None in
  List.iter seats ~f:(fun s ->
    if s.seat < 0 || s.seat >= 4
    then dup_or_bad := Some (sprintf "Invalid rules seat index %d (expected 0..3)" s.seat)
    else if Option.is_some by_seat.(s.seat)
    then dup_or_bad := Some (sprintf "Duplicate seat setup for seat %d" s.seat)
    else by_seat.(s.seat) <- Some s);
  match !dup_or_bad with
  | Some err -> return (Error err)
  | None ->
    let active_seats =
      List.filter_map P_seat.all ~f:(fun ps ->
        let idx = P_seat.to_int ps in
        Option.map by_seat.(idx) ~f:(fun setup -> ps, setup))
    in
    let seat_count = List.length active_seats in
    if seat_count < 2 || seat_count > 4
    then
      return
        (Error
           (sprintf
              "Rules-Enforced Commander requires 2 to 4 seats with valid decks (got %d)"
              seat_count))
    else (
      let seats_list = List.map active_seats ~f:fst in
      let decks = List.map active_seats ~f:(fun (ps, setup) -> ps, setup.deck.deck) in
      let game_id = P_ids.Game_id.of_int (Int.abs (String.hash room_code) lxor seed) in
      match
        Cr_engine.create
          ~game_id
          ~seed
          ~max_turns
          ~enable_talk:true
          ~opening_mulligans:true
          ~extra_defs
          ~decks
          ()
      with
      | Error err -> return (Error err)
      | Ok engine ->
        let recorder =
          Quadrille_pod.Replay_journal.Recorder.create
            ~game_id
            ~seed
            ~max_turns
            ~enable_talk:true
            ~opening_mulligans:true
            ~decks
            ()
        in
        let extra_defs_alist =
          if Map.is_empty extra_defs
          then []
          else (
            let deduped =
              Map.data extra_defs
              |> List.fold
                   ~init:String.Map.empty
                   ~f:(fun acc (def : Quadrille_rules.Cr_card_dsl.Card_def.t) ->
                     let key = Quadrille_rules.Cr_card_dsl.normalize_name def.name in
                     if String.is_empty key then acc else Map.set acc ~key ~data:def)
              |> Map.to_alist ~key_order:`Increasing
            in
            Quadrille_pod.Replay_journal.Recorder.set_extra_defs recorder deduped;
            deduped)
        in
        let seat_names =
          Array.init 4 ~f:(fun idx ->
            let default_name = P_seat.to_string (Option.value_exn (P_seat.of_int idx)) in
            Option.value_map by_seat.(idx) ~default:default_name ~f:(fun s -> s.name))
        in
        let seat_decks =
          Array.init 4 ~f:(fun idx -> Option.map by_seat.(idx) ~f:(fun s -> s.deck))
        in
        let art_by_name =
          List.map active_seats ~f:(fun (_, s) -> s.deck.card_art) |> merge_art_maps
        in
        let%map bot_list =
          Deferred.List.init ~how:`Sequential 4 ~f:(fun idx ->
            match by_seat.(idx) with
            | None -> return None
            | Some setup ->
              (match setup.bot with
               | None -> return None
               | Some spec ->
                 let proto_seat = Option.value_exn (P_seat.of_int idx) in
                 let pod_persona = Protocol.Bot_persona.to_pod_persona spec.persona in
                 let heuristic_agent =
                   Quadrille_pod.Heuristic_agent.create ~name:setup.name ~persona:pod_persona ()
                 in
                 let telemetry = Quadrille_pod.Openai_agent.Telemetry.create () in
                 let llm_agent =
                   match spec.engine with
                   | Protocol.Bot_engine.Heuristic -> None
                   | Protocol.Bot_engine.Sparky_llm ->
                     let tier_1 =
                       Quadrille_pod.Openai_agent.Endpoint_config.sparky_flare_default
                         ~host:spec.sparky_config.host
                         ~port:spec.sparky_config.port
                         ~model:spec.sparky_config.model
                         ?api_key:spec.sparky_config.api_key
                         ~allow_lan_http:spec.sparky_config.allow_lan_http
                         ~reasoning_effort:"none"
                         ~max_tokens:384
                         ()
                     in
                     let tier_2 =
                       Quadrille_pod.Openai_agent.Endpoint_config.sparky_flare_default
                         ~host:spec.sparky_config.host
                         ~port:spec.sparky_config.port
                         ~model:spec.sparky_config.model
                         ?api_key:spec.sparky_config.api_key
                         ~allow_lan_http:spec.sparky_config.allow_lan_http
                         ~reasoning_effort:"low"
                         ~max_tokens:768
                         ()
                     in
                     Some
                       (Quadrille_pod.Openai_agent.create
                          ~name:setup.name
                          ~persona:pod_persona
                          ~tier_1
                          ~tier_2
                          ~http_timeout:spec.sparky_config.http_timeout
                          ~telemetry
                          ())
                 in
                 let deck_name = setup.deck.deck_name in
                 let deck_primer =
                   sprintf
                     "%s %s"
                     (Protocol.Bot_persona.tabletop_flavor_blurb spec.persona)
                     setup.deck.deck.primer
                 in
                 let%bind () =
                   heuristic_agent.on_seat_assigned
                     ~game_id
                     ~seat:proto_seat
                     ~deck_name
                     ~deck_primer
                 in
                 let%map () =
                   match llm_agent with
                   | None -> return ()
                   | Some llm ->
                     llm.on_seat_assigned ~game_id ~seat:proto_seat ~deck_name ~deck_primer
                 in
                 Some
                   { seat = idx
                   ; proto_seat
                   ; name = setup.name
                   ; persona = spec.persona
                   ; engine = spec.engine
                   ; deck_name
                   ; sparky_config = spec.sparky_config
                   ; heuristic_agent
                   ; llm_agent
                   ; telemetry
                   ; social_ledger =
                       P_talk.Social_ledger.empty_for_seats ~seats:seats_list ~self:proto_seat
                   ; opening_bottomed_cards = []
                   ; sparky_backoff_until = None
                   ; paused = false
                   ; auto_paused = false
                   ; status = ready_status_for_engine spec.engine
                   }))
        in
        let t =
          { game_id
          ; seed
          ; max_turns
          ; initial_version
          ; initial_log_id
          ; engine
          ; recorder
          ; seats = seats_list
          ; seat_names
          ; seat_decks
          ; extra_defs_alist
          ; bot_configs = Array.of_list bot_list
          ; art_by_name
          ; bot_think_delay
          ; stack_names = Int.Table.create ()
          ; deed_tracker = P_event.Deed_tracker.create ()
          ; advance_sequencer = Throttle.Sequencer.create ~continue_on_error:true ()
          ; on_update
          ; on_bots_changed
          ; on_persist_event
          ; phase = Protocol.Rules_game_phase.Active
          ; last_event_seq = 0
          ; log_entries_rev = []
          ; next_log_id = initial_log_id
          ; next_decision_id = P_ids.Decision_id.of_int 1
          ; next_talk_id = P_ids.Talk_window_id.of_int 1
          ; version = initial_version
          ; step_count = 0
          ; decision_serials = Array.create ~len:4 initial_version
          ; chat_messages_rev = []
          ; in_flight_talk = false
          ; resumed_pending_talk = None
          ; face_down_id_encoding =
              Quadrille_pod.Replay_journal.Face_down_id_encoding.Disjoint_public_ids_v2
          ; legacy_pre_track_b_until_step = None
          ; closed = false
          }
        in
        ignore (flush_events t : Log_entry.t list);
        Ok t)
;;

let version t = t.version
let phase t = t.phase
let is_closed t = t.closed
let has_pending_prompt t = Option.is_some (Cr_engine.Inspect.pending_prompt t.engine)

let full_log_for_viewer t (viewer : Viewer.t) : Visible_log_entry.t list =
  List.rev_map t.log_entries_rev ~f:(fun entry -> Log_entry.for_viewer entry viewer)
;;

let bot_infos t : Protocol.Bot_seat_info.t list =
  Array.to_list t.bot_configs
  |> List.filter_map ~f:(Option.map ~f:(fun b ->
    { Protocol.Bot_seat_info.seat = b.seat
    ; name = b.name
    ; persona = b.persona
    ; engine = b.engine
    ; deck_name = b.deck_name
    ; paused = b.paused
    ; status = b.status
    }))
;;

let is_bot_seat t seat =
  seat >= 0 && seat < Array.length t.bot_configs && Option.is_some t.bot_configs.(seat)
;;

let object_card_ref t (obj : Cr_types.Cr_object.t) =
  if obj.face_down then Rules_deck.lookup_card_ref ~art_by_name:t.art_by_name (Cr_types.Cr_object.For_view.oracle obj)
  else Rules_deck.lookup_face_ref ~art_by_name:t.art_by_name ~physical:(Cr_types.Cr_object.For_view.oracle obj)
         (Cr_types.Cr_object.For_view.face obj)
;;

let apply_evaluated_characteristics
      (card : Card_ref.t)
      (obj : Cr_types.Cr_object.t)
      (eval_opt : Cr_types.Evaluated_characteristics.t option)
  : Card_ref.t
  =
  let card =
    if obj.is_token && not card.is_token then { card with is_token = true } else card
  in
  match eval_opt with
  | None -> card
  | Some ev ->
    let card =
      match List.find card.faces ~f:(fun face -> String.equal face.name ev.name) with
      | Some face when not (String.equal ev.name card.name) ->
        Rules_deck.show_face card face
      | _ -> { card with name = ev.name }
    in
    let power =
      match ev.power with
      | Some p -> Some (Int.to_string p)
      | None -> card.power
    in
    let toughness =
      match ev.toughness with
      | Some tg -> Some (Int.to_string tg)
      | None -> card.toughness
    in
    let faces =
      match card.faces with
      | front :: rest -> { front with power; toughness } :: rest
      | [] -> []
    in
    { card with
      power
    ; toughness
    ; faces
    ; is_land = Cr_types.Evaluated_characteristics.is_land ev
    }
;;

let can_viewer_see_cr_obj
      ~(viewer : Viewer.t)
      ~eff_controller
      (obj : Cr_types.Cr_object.t)
  =
  if not obj.face_down
  then true
  else (
    match viewer with
    | Viewer.Seat v ->
      v = P_seat.to_int eff_controller
      ||
      (match obj.visibility with
       | Public -> true
       | Hidden_from_all -> false
       | Only seats -> List.exists seats ~f:(fun s -> P_seat.to_int s = v))
    | Viewer.Spectator -> P_card.Visibility.equal obj.visibility Public)
;;

let is_hand_obj_revealed_to ~(viewer : Viewer.t) (obj : Cr_types.Cr_object.t) =
  match obj.visibility with
  | Public -> true
  | Hidden_from_all -> false
  | Only seats ->
    (match viewer with
     | Viewer.Spectator -> false
     | Viewer.Seat v -> List.exists seats ~f:(fun s -> P_seat.to_int s = v))
;;

let note_of_cr_object t (obj : Cr_types.Cr_object.t) =
  let parts = ref [] in
  if obj.damage_marked > 0 then parts := sprintf "dmg %d" obj.damage_marked :: !parts;
  if obj.phased_out then parts := "phased" :: !parts;
  if obj.suspected then parts := "suspected" :: !parts;
  if not (Set.is_empty obj.goaded_by) then (
    let names = List.map (Set.to_list obj.goaded_by) ~f:(seat_name_fn t) in
    parts := ("goaded by " ^ String.concat names ~sep:", ") :: !parts);
  String.concat ~sep:" · " (List.rev !parts)
;;

(* Clean 3-lane battlefield layout in BoardSurface logical units (x in 0..12, y in 0..4):
   - Creatures & commanders: y = 0.12 (wrapping to 0.72)
   - Artifacts / enchantments / other nonlands: y = 1.45 (wrapping to 1.95)
   - Lands: y = 2.75 (wrapping to 3.25)
   Evenly spaced across x = 0.2 .. 10.8. *)
let compute_battlefield_positions
      ~(project_id : P_ids.Card_instance_id.t -> int)
      (eval_map : Cr_types.Evaluated_characteristics.t P_ids.Card_instance_id.Map.t)
      (objs : Cr_types.Cr_object.t list)
  : Position.t Int.Map.t
  =
  let by_id =
    List.fold objs ~init:Int.Set.empty ~f:(fun acc o ->
      Set.add acc (P_ids.Card_instance_id.to_int o.id))
  in
  (* Sort by public entry timestamp, tie-breaking by viewer-projected ID so swapping a
     face-down creature's deck slot never alters board layout (#09 / P2 #9). *)
  let top_level =
    List.filter objs ~f:(fun o ->
      match o.attached_to with
      | Some host_id -> not (Set.mem by_id (P_ids.Card_instance_id.to_int host_id))
      | None -> true)
    |> List.sort ~compare:(fun a b ->
      let c = Int.compare a.timestamp b.timestamp in
      if c <> 0 then c else Int.compare (project_id a.id) (project_id b.id))
  in
  let creatures = ref [] in
  let others = ref [] in
  let lands = ref [] in
  List.iter top_level ~f:(fun o ->
    let is_land, is_creature =
      match Map.find eval_map o.id with
      | Some ev ->
        ( Cr_types.Evaluated_characteristics.is_land ev
        , Cr_types.Evaluated_characteristics.is_creature ev )
      | None -> P_card.Oracle_card.is_land (Cr_types.Cr_object.For_view.oracle o), P_card.Oracle_card.is_creature (Cr_types.Cr_object.For_view.oracle o)
    in
    if is_land
    then lands := o :: !lands
    else if is_creature || o.is_commander
    then creatures := o :: !creatures
    else others := o :: !others);
  let place_lane ~base_y ~wrap_dy (items : Cr_types.Cr_object.t list) acc =
    let items = List.rev items in
    let per_row = 9 in
    let total = List.length items in
    List.foldi items ~init:acc ~f:(fun idx m o ->
      let row = idx / per_row in
      let col = idx mod per_row in
      let row_count = Int.min per_row (total - (row * per_row)) in
      let x =
        if row_count <= 1
        then 0.2
        else (
          let step = Float.min 1.25 ((10.8 -. 0.2) /. Float.of_int (row_count - 1)) in
          0.2 +. (Float.of_int col *. step))
      in
      let y = base_y +. (Float.of_int row *. wrap_dy) in
      let pos = Position.clamp { Position.x; y } in
      Map.set m ~key:(P_ids.Card_instance_id.to_int o.id) ~data:pos)
  in
  let pos_map =
    Int.Map.empty
    |> place_lane ~base_y:0.12 ~wrap_dy:0.60 !creatures
    |> place_lane ~base_y:1.45 ~wrap_dy:0.50 !others
    |> place_lane ~base_y:2.75 ~wrap_dy:0.50 !lands
  in
  List.fold objs ~init:pos_map ~f:(fun acc o ->
    let oid = P_ids.Card_instance_id.to_int o.id in
    if Map.mem acc oid
    then acc
    else (
      let host_pos =
        match o.attached_to with
        | Some hid ->
          Map.find acc (P_ids.Card_instance_id.to_int hid)
          |> Option.value ~default:Position.origin
        | None -> Position.origin
      in
      Map.set acc ~key:oid ~data:host_pos))
;;

let visible_object_of_cr
      t
      ~record_card
      ~viewer
      ~zone
      ~position
      ~hand_index
      ~z_index
      ~eval_opt
      (obj : Cr_types.Cr_object.t)
  : View.Visible_object.t
  =
  let eff_controller =
    match eval_opt with
    | Some (ev : Cr_types.Evaluated_characteristics.t) -> ev.controller
    | None -> obj.controller
  in
  let can_see = can_viewer_see_cr_obj ~viewer ~eff_controller obj in
  let card_id =
    if can_see
    then (
      let native_token =
        if obj.is_token && not obj.face_down
        then Option.bind eval_opt ~f:Rules_token.card_ref
        else None
      in
      let card_ref =
        Option.value_or_thunk native_token ~default:(fun () ->
          apply_evaluated_characteristics (object_card_ref t obj) obj eval_opt)
      in
      Some (record_card card_ref))
    else None
  in
  let revealed_to_all, revealed_to_seats =
    match obj.visibility with
    | Public -> false, []
    | Hidden_from_all -> false, []
    | Only seats ->
      let extra =
        List.filter_map seats ~f:(fun s ->
          let idx = P_seat.to_int s in
          if idx = P_seat.to_int obj.owner then None else Some idx)
      in
      false, extra
  in
  let viewer_seat =
    match viewer with
    | Viewer.Seat v -> proto_seat_of_int v
    | Viewer.Spectator -> None
  in
  let shown_id id =
    P_ids.Card_instance_id.to_int
      (Cr_engine.Inspect.public_id_for_viewer t.engine ~viewer:viewer_seat id)
  in
  { View.Visible_object.id = shown_id obj.id
  ; card_id
  ; card = None
  ; owner = P_seat.to_int obj.owner
  ; controller = P_seat.to_int eff_controller
  ; zone
  ; tapped = obj.tapped
  ; rules_status = Cr_engine.Inspect.object_status t.engine obj
  ; prepared_spell = if can_see then Cr_engine.Inspect.prepared_spell_name t.engine obj else None
  ; does_not_untap =
      Cr_types.Cr_object.counter_count obj Stun > 0
      || Option.exists eval_opt ~f:(fun ev -> Cr_types.Evaluated_characteristics.restricted ev Untap_step)
  ; face_down = obj.face_down
  ; active_face = 0
  ; flipped = false
  ; counters = counters_of_cr_object obj
  ; attached_to = Option.map obj.attached_to ~f:shown_id
  ; note = note_of_cr_object t obj
  ; position
  ; z_index
  ; hand_index
  ; stack_count = 1
  ; is_commander = obj.is_commander
  ; revealed_to_all
  ; revealed_to_seats
  }
;;

(* Both view messages must agree about whose input is needed. Only send a prompt
   (especially a hand or a list of card names) to its own seat. *)
let decision_for_viewer t (viewer : Viewer.t) =
  match t.phase with
  | Lobby | Finished _ -> None, None, []
  | Active ->
    let opening =
      match viewer with
      | Spectator -> None
      | Seat v ->
        Option.bind (proto_seat_of_int v) ~f:(fun ps ->
          Option.map (Cr_engine.Inspect.opening_prompt t.engine ps) ~f:(fun info ->
            v, info))
    in
    (match opening, Cr_engine.Inspect.pending_prompt t.engine with
     | Some (v, info), _ -> Some v, Some (`Opening info), []
     | None, Some (seat, prompt) ->
       let idx = P_seat.to_int seat in
       if Viewer.equal viewer (Seat idx)
       then Some idx, Some (`Regular prompt), playable_card_ids_of_prompt prompt
       else Some idx, None, []
     | None, None -> None, None, [])
;;

let commander_damage_entries t defender =
  List.concat_map t.seats ~f:(fun src ->
    List.filter_map (Cr_engine.Inspect.commanders t.engine src) ~f:(fun obj ->
      let damage = Cr_engine.Inspect.commander_damage_by_id t.engine ~defender obj.id in
      Option.some_if (damage > 0)
        { Commander_damage_entry.from_seat = P_seat.to_int src
        ; commander_name = Cr_types.Cr_object.physical_name obj
        ; damage
        }))
;;

let project_view_interned ~catalog ~(viewer : Viewer.t) t
  : View.t * Card_catalog_entry.t list
  =
  let seen = Int.Table.create () in
  let record_card (card : Card_ref.t) =
    let cid = View.Card_catalog.intern catalog card in
    Hashtbl.set seen ~key:cid ~data:card;
    cid
  in
  let mull_status = Cr_engine.Inspect.mulligan_status t.engine in
  let eval_bf = Cr_engine.Inspect.evaluated_battlefield t.engine in
  let all_bf = Cr_engine.Inspect.battlefield t.engine in
  (* Library cards are inline Card_refs. No catalog or persistent object IDs
     are needed to show a private look or a public reveal. *)
  let library_card top =
    Rules_deck.lookup_card_ref ~art_by_name:t.art_by_name (Cr_types.Cr_object.For_view.oracle top)
  in
  let players =
    List.map t.seats ~f:(fun ps ->
      let seat_idx = P_seat.to_int ps in
      let is_owner =
        match viewer with
        | Viewer.Seat v -> v = seat_idx
        | Viewer.Spectator -> false
      in
      let hand_objs = Cr_engine.Inspect.hand t.engine ps in
      let hand =
        if is_owner
        then
          List.mapi hand_objs ~f:(fun idx obj ->
            visible_object_of_cr
              t
              ~record_card
              ~viewer
              ~zone:(Zone.Hand seat_idx)
              ~position:Position.origin
              ~hand_index:(Some idx)
              ~z_index:idx
              ~eval_opt:None
              obj)
        else []
      in
      let revealed_hand_cards =
        if is_owner
        then []
        else
          List.filter_map hand_objs ~f:(fun obj ->
            if is_hand_obj_revealed_to ~viewer obj
            then Some (Rules_deck.lookup_card_ref ~art_by_name:t.art_by_name (Cr_types.Cr_object.For_view.oracle obj))
            else None)
      in
      let eff_controller_of (o : Cr_types.Cr_object.t) =
        Map.find eval_bf o.id
        |> Option.value_map ~default:o.controller ~f:(fun ev -> ev.controller)
      in
      let seat_bf =
        List.filter all_bf ~f:(fun o -> P_seat.equal (eff_controller_of o) ps)
      in
      let viewer_seat_for_bf =
        match viewer with
        | Viewer.Seat v -> proto_seat_of_int v
        | Viewer.Spectator -> None
      in
      let project_bf_id id =
        Cr_engine.Inspect.public_id_for_viewer t.engine ~viewer:viewer_seat_for_bf id
        |> P_ids.Card_instance_id.to_int
      in
      let pos_map = compute_battlefield_positions ~project_id:project_bf_id eval_bf seat_bf in
      let battlefield =
        List.mapi seat_bf ~f:(fun idx obj ->
          let oid = P_ids.Card_instance_id.to_int obj.id in
          let position = Map.find pos_map oid |> Option.value ~default:Position.origin in
          let eval_opt = Map.find eval_bf obj.id in
          visible_object_of_cr
            t
            ~record_card
            ~viewer
            ~zone:(Zone.Battlefield seat_idx)
            ~position
            ~hand_index:None
            ~z_index:(idx + 1)
            ~eval_opt
            obj)
      in
      let project_public_zone zone objs =
        List.mapi objs ~f:(fun idx obj ->
          visible_object_of_cr
            t
            ~record_card
            ~viewer
            ~zone
            ~position:Position.origin
            ~hand_index:None
            ~z_index:idx
            ~eval_opt:None
            obj)
      in
      let commander_damage = commander_damage_entries t ps in
      let commander_casts =
        let commanders = Cr_engine.Inspect.commanders t.engine ps in
        List.filter_map commanders ~f:(fun obj ->
          let count = Cr_engine.Inspect.commander_casts_by_id t.engine obj.id in
          Option.some_if (count > 0 || List.length commanders > 1)
            { Commander_cast_entry.commander_name = Cr_types.Cr_object.physical_name obj; count })
      in
      let library_count = List.length (Cr_engine.Inspect.library t.engine ps) in
      { View.Player_view.seat = seat_idx
      ; name = t.seat_names.(seat_idx)
      ; life = Cr_engine.Inspect.life t.engine ps
      ; commander_damage
      ; counters = Counter_map.empty
      ; commander_casts
      ; emblems = Cr_engine.Inspect.emblems t.engine ps
      ; rules_status = Cr_engine.Inspect.player_status t.engine ps
      ; auto_pass =
          (match viewer with
           | Viewer.Seat v when v = seat_idx ->
             standing_yield_to_auto_pass (Cr_engine.Inspect.standing_yield t.engine ps)
           | _ -> Auto_pass.Off)
      ; mulligan_count =
          List.find_map mull_status ~f:(fun (s, m, _) ->
            if P_seat.equal s ps then Some m else None)
          |> Option.value ~default:0
      ; library_count
      ; revealed_library_top =
          Option.map (Cr_engine.Inspect.revealed_library_top t.engine ps) ~f:library_card
      ; hand_count = List.length hand_objs
      ; hand
      ; revealed_hand_cards
      ; battlefield
      ; graveyard =
          project_public_zone (Zone.Graveyard seat_idx) (Cr_engine.Inspect.graveyard t.engine ps)
      ; exile =
          project_public_zone (Zone.Exile seat_idx) (Cr_engine.Inspect.exile t.engine ps)
      ; command =
          project_public_zone
            (Zone.Command seat_idx)
            (Cr_engine.Inspect.command_zone t.engine ps)
      })
  in
  let viewer_seat =
    match viewer with
    | Viewer.Seat v -> proto_seat_of_int v
    | Viewer.Spectator -> None
  in
  let project_id id =
    Cr_engine.Inspect.public_id_for_viewer t.engine ~viewer:viewer_seat id
    |> P_ids.Card_instance_id.to_int
  in
  let stack =
    Cr_engine.Inspect.map_stack_entries
      ~viewer:viewer_seat
      t.engine
      ~f:(fun item ~kind ~face:public_face ->
        let label = P_stack.label item in
        let src_obj_opt = Cr_engine.Inspect.find_object t.engine item.source_card_id in
        let card_ref =
          match src_obj_opt, public_face with
          | Some obj, Some face ->
            Rules_deck.lookup_face_ref
              ~art_by_name:t.art_by_name
              ~physical:(Cr_types.Cr_object.For_view.oracle obj)
              face
          | _ -> Card_ref.simple ~oracle_text:item.oracle_text item.card_name
        in
        let cid = record_card card_ref in
        (* [map_stack_entries ~viewer:viewer_seat] already projected [source_card_id]
           and [targets] once for [viewer_seat]; do not double-project (#09 / P2 #7). *)
        let src_id_int = P_ids.Card_instance_id.to_int item.source_card_id in
        let kind =
          match kind with
          | `Spell -> Stack_item_kind.Card src_id_int
          | `Ability ->
            Stack_item_kind.Placeholder
              { label; source_object_id = Some src_id_int }
        in
        let targets =
          List.map (P_stack.targets item) ~f:(function
            | P_action.Target.Player s -> Target.Player (P_seat.to_int s)
            | Permanent cid -> Target.Object (P_ids.Card_instance_id.to_int cid)
            | Stack_item sid -> Target.Stack_item (P_ids.Stack_item_id.to_int sid))
        in
        { View.Visible_stack_item.id = P_ids.Stack_item_id.to_int item.stack_id
        ; controller = P_seat.to_int item.controller
        ; kind
        ; card_id = Some cid
        ; card = None
        ; label
        ; targets
        })
  in
  let stack_arrows =
    List.concat_map stack ~f:(fun (item : View.Visible_stack_item.t) ->
      List.map item.targets ~f:(fun target ->
        { Arrow.source = Arrow_source.Stack_item item.id; target }))
  in
  let attack_arrows =
    Cr_engine.Inspect.combat_attackers t.engine
    |> List.map ~f:(fun (attacker, defender) ->
      { Arrow.source = Arrow_source.Object (project_id attacker)
      ; target = Target.Player (P_seat.to_int defender)
      })
  in
  let block_arrows =
    Cr_engine.Inspect.combat_blockers t.engine
    |> List.map ~f:(fun (blocker, attacker) ->
      { Arrow.source = Arrow_source.Object (project_id blocker)
      ; target = Target.Object (project_id attacker)
      })
  in
  let arrows = stack_arrows @ attack_arrows @ block_arrows in
  let awaiting_seat, _, castable_ids = decision_for_viewer t viewer in
  let priority =
    match t.phase, awaiting_seat with
    | Active, None -> Some (P_seat.to_int (Cr_engine.Inspect.priority_seat t.engine))
    | _ -> awaiting_seat
  in
  let alerts =
    let finish_alert =
      match t.phase with
      | Protocol.Rules_game_phase.Finished { reason; _ } -> [ reason ]
      | Lobby | Active -> []
    in
    let seat_alerts =
      List.concat_map t.seats ~f:(fun ps ->
        let name = seat_name_fn t ps in
        let life = Cr_engine.Inspect.life t.engine ps in
        let life_a =
          if life <= 0 then [ sprintf "%s is at %d life." name life ] else []
        in
        let cmd_a =
          List.filter_map (commander_damage_entries t ps) ~f:(fun entry ->
            Option.some_if (entry.damage >= 21)
              (sprintf "%s has taken %d commander damage from %s (21+)."
                 name entry.damage entry.commander_name))
        in
        (* A reveal such as Gifts Ungiven is public until the cards move.
           Library positions, private looks and pending searches stay hidden. *)
        let revealed =
          Cr_engine.Inspect.library t.engine ps
          |> List.filter_map ~f:(fun obj ->
            Option.some_if (P_card.Visibility.equal obj.visibility Public) (Cr_types.Cr_object.physical_name obj))
          |> List.sort ~compare:String.compare
        in
        let library_a =
          if List.is_empty revealed then []
          else [ sprintf "%s revealed %s." name (String.concat ~sep:", " revealed) ]
        in
        life_a @ cmd_a @ library_a)
    in
    finish_alert @ seat_alerts
  in
  let library_view =
    match viewer with
    | Viewer.Spectator -> None
    | Viewer.Seat seat ->
      List.find t.seats ~f:(fun ps -> P_seat.to_int ps = seat)
      |> Option.bind ~f:(fun ps ->
        Option.map (Cr_engine.Inspect.visible_library_top t.engine ps) ~f:(fun top ->
          let card = library_card top in
          { View.Library_view.seat
          ; total_count = List.length (Cr_engine.Inspect.library t.engine ps)
          ; is_full_search = false
          ; cards = [ { View.Library_peek_card.index = 0; card } ]
          }))
  in
  let view : View.t =
    { viewer
    ; turn_number = Cr_engine.Inspect.turn t.engine
    ; active_player = P_seat.to_int (Cr_engine.Inspect.active_seat t.engine)
    ; step = phase_to_step (Cr_engine.Inspect.phase t.engine)
    ; priority
    ; passed_seats = []
    ; can_reopen_priority = false
    ; players
    ; stack
    ; arrows
    ; library_view
    ; castable_ids
    ; alerts
    }
  in
  let catalog_entries =
    Hashtbl.to_alist seen
    |> List.sort ~compare:(fun (id1, _) (id2, _) -> Int.compare id1 id2)
    |> List.map ~f:(fun (card_id, card) -> { Card_catalog_entry.card_id; card })
  in
  view, catalog_entries
;;

let mana_pool_to_alist (mp : Cr_types.Mana_pool.t) : (string * int) list =
  List.map Cr_types.Mana_symbol.[ Color W; Color U; Color B; Color R; Color G; Colorless ]
    ~f:(fun sym ->
      let label = match sym with Color c -> Quadrille_protocol.Card.Color.to_symbol c | Colorless -> "C" in
      label, Cr_types.Mana_pool.get mp sym)
  |> List.filter ~f:(fun (_, n) -> n > 0)
;;

let current_decision_id t seat =
  (t.decision_serials.(seat) * Array.length t.decision_serials) + seat
;;

module Public_rules_snapshot = struct
  type player_public =
    { proto_seat : P_seat.t
    ; seat_idx : int
    ; alive : bool
    ; open_mana_sources : int
    ; mana_pool : (string * int) list
    }

  type snapshot =
    { owner_session : t
    ; version : int
    ; last_event_seq : int
    ; engine_events_len : int
    ; players : player_public list
    ; raw_attackers : (P_ids.Card_instance_id.t * P_seat.t) list
    ; raw_blockers : (P_ids.Card_instance_id.t * P_ids.Card_instance_id.t) list
    ; auto_passes_compressed : int
    ; mulligan_status : Protocol.Mulligan_seat_status.t list
    }

  type t = snapshot
end

let public_rules_snapshot t : Public_rules_snapshot.t =
  let players =
    List.map t.seats ~f:(fun ps ->
      { Public_rules_snapshot.proto_seat = ps
      ; seat_idx = P_seat.to_int ps
      ; alive = Cr_engine.Inspect.is_alive t.engine ps
      ; open_mana_sources = Cr_engine.Inspect.open_mana_sources t.engine ps
      ; mana_pool = mana_pool_to_alist (Cr_engine.Inspect.mana_pool t.engine ps)
      })
  in
  let raw_attackers = Cr_engine.Inspect.combat_attackers t.engine in
  let raw_blockers = Cr_engine.Inspect.combat_blockers t.engine in
  let mulligan_status =
    Cr_engine.Inspect.mulligan_status t.engine
    |> List.map ~f:(fun (ps, mulligans_taken, kept) ->
      { Protocol.Mulligan_seat_status.seat = P_seat.to_int ps; mulligans_taken; kept })
  in
  { owner_session = t
  ; version = t.version
  ; last_event_seq = t.last_event_seq
  ; engine_events_len = Cr_engine.Inspect.event_revision t.engine
  ; players
  ; raw_attackers
  ; raw_blockers
  ; auto_passes_compressed = (Cr_engine.stats t.engine).auto_passes_compressed
  ; mulligan_status
  }
;;

let project_rules_state
      ~(viewer : Viewer.t)
      ~(seats_readiness : Protocol.Rules_seat_readiness.t list)
      ?recovery_notice
      ?public_snapshot
      t
  : Protocol.Rules_state_view.t
  =
  let pub =
    match public_snapshot with
    | Some (s : Public_rules_snapshot.t) ->
      if (not (phys_equal s.owner_session t))
         || s.version <> t.version
         || s.last_event_seq <> t.last_event_seq
         || s.engine_events_len <> Cr_engine.Inspect.event_revision t.engine
      then
        invalid_arg
          "Rules_session.project_rules_state: public_snapshot does not match this \
           session's current state";
      s
    | None -> public_rules_snapshot t
  in
  let viewer_seat =
    match viewer with
    | Viewer.Seat v -> proto_seat_of_int v
    | Viewer.Spectator -> None
  in
  let project_id id =
    Cr_engine.Inspect.public_id_for_viewer t.engine ~viewer:viewer_seat id
    |> P_ids.Card_instance_id.to_int
  in
  let combat : Protocol.Rules_combat_state.t =
    { attackers =
        List.map pub.raw_attackers ~f:(fun (attacker, defender) ->
          { Protocol.Rules_attack_assignment.attacker = project_id attacker
          ; defender = P_seat.to_int defender
          })
    ; blockers =
        List.map pub.raw_blockers ~f:(fun (blocker, attacker) ->
          { Protocol.Rules_block_assignment.blocker = project_id blocker
          ; attacker = project_id attacker
          })
    }
  in
  let awaiting_seat, decision, playable_card_ids = decision_for_viewer t viewer in
  let playable_library_top_id =
    match viewer, playable_card_ids with
    | Seat seat, _ :: _ ->
      Option.bind (proto_seat_of_int seat) ~f:(fun ps ->
        Option.bind (Cr_engine.Inspect.visible_library_top t.engine ps) ~f:(fun top ->
          let id = P_ids.Card_instance_id.to_int top.id in
          Option.some_if (List.mem playable_card_ids id ~equal:Int.equal) id))
    | Spectator, _ | Seat _, [] -> None
  in
  let pending_prompt =
    Option.map decision ~f:(function
      | `Regular prompt -> Protocol.Rules_prompt.of_protocol prompt
      | `Opening (Keep_or_mull
                    { mulligans_taken
                    ; next_mulligan_free
                    ; bottom_if_keep
                    ; can_mulligan
                    ; hand_card_ids
                    }) ->
        Protocol.Rules_prompt.Opening_hand
          { stage = Decide
          ; mulligans_taken
          ; next_mulligan_free
          ; can_mulligan
          ; bottom_count = bottom_if_keep
          ; hand_card_ids = List.map hand_card_ids ~f:P_ids.Card_instance_id.to_int
          }
      | `Opening (Bottom { mulligans_taken; bottom_count; hand_card_ids }) ->
        Protocol.Rules_prompt.Opening_hand
          { stage = Bottom
          ; mulligans_taken
          ; next_mulligan_free = false
          ; can_mulligan = false
          ; bottom_count
          ; hand_card_ids = List.map hand_card_ids ~f:P_ids.Card_instance_id.to_int
          })
  in
  let my_standing_yield, my_hold_priority =
    match viewer with
    | Viewer.Seat v ->
      (match proto_seat_of_int v with
       | Some ps when is_seated t ps ->
         ( Option.map
             (Cr_engine.Inspect.standing_yield t.engine ps)
             ~f:Protocol.Rules_standing_yield.of_protocol
         , Cr_engine.Inspect.hold_priority t.engine ps )
       | _ -> None, false)
    | Viewer.Spectator -> None, false
  in
  let players_meta =
    List.map pub.players ~f:(fun pp ->
      let ps = pp.proto_seat in
      let seat_idx = pp.seat_idx in
      let is_owner =
        match viewer with
        | Viewer.Seat v -> v = seat_idx
        | Viewer.Spectator -> false
      in
      { Protocol.Rules_player_meta.seat = seat_idx
      ; alive = pp.alive
      ; open_mana_sources = pp.open_mana_sources
      ; mana_pool = pp.mana_pool
      ; wishboard =
          if is_owner then
            List.map (Cr_engine.Inspect.wishboard t.engine ps) ~f:Cr_types.Cr_object.physical_name
          else []
      ; standing_yield =
          if is_owner
          then
            Option.map
              (Cr_engine.Inspect.standing_yield t.engine ps)
              ~f:Protocol.Rules_standing_yield.of_protocol
          else None
      ; hold_priority = if is_owner then Cr_engine.Inspect.hold_priority t.engine ps else false
      })
  in
  { Protocol.Rules_state_view.mode = Protocol.Rules_mode.Rules_enforced
  ; phase = t.phase
  ; seats_readiness
  ; can_start = false
  ; start_blocker = None
  ; awaiting_seat
  ; pending_prompt
  ; decision_id =
      (match viewer, pending_prompt with
       | Seat seat, Some _ -> Some (current_decision_id t seat)
       | _ -> None)
  ; playable_card_ids
  ; playable_library_top_id
  ; my_standing_yield
  ; my_hold_priority
  ; players_meta
  ; combat
  ; auto_passes_compressed = pub.auto_passes_compressed
  ; mulligan_status = pub.mulligan_status
  ; recovery_notice
  }
;;

let checked_action t ~seat ~decision_id (action : Protocol.Rules_action.t) =
  if t.closed
  then Error "Rules session is closed"
  else if not (Protocol.Rules_game_phase.equal t.phase Protocol.Rules_game_phase.Active)
  then Error "Rules game is not active"
  else (
    match proto_seat_of_int seat with
    | Some proto_seat when is_seated t proto_seat ->
      (* Check the projected decision before interpreting an index. Even
         identical successive prompts belong to different decisions. *)
      (match decision_for_viewer t (Seat seat) with
       | None, _, _ -> Error "No pending decision expected"
       | Some _, None, _ -> Error "Out-of-turn rules action"
       | _, Some _, _ when decision_id <> current_decision_id t seat ->
         Error "Stale rules decision. Use the current prompt or reload the table."
       | _, Some _, _ ->
         let open Result.Let_syntax in
         let%bind () =
           match action with
           | Choose_with_mana { index; leave_open } ->
             (match Cr_engine.Inspect.payment_kind t.engine ~index with
              | None -> Error "Select a spell, special action or ability to preview"
              | Some `Ability when not (List.is_empty leave_open) ->
                Error "Mana holds are unavailable for activated abilities"
              | Some (`Ability | `Spell | `Special) -> Ok ())
           | Pass _ | Choose_legal_index _ | Declare_attackers _
           | Declare_blockers _ | Choose_option_indices _ -> Ok ()
         in
         (match Protocol.Rules_action.to_protocol_or_error action with
          | Error err -> Error (Error.to_string_hum err)
          | Ok proto_action -> Ok (proto_seat, proto_action)))
    | _ -> Error (sprintf "Invalid seat %d" seat))
;;

let preview_payment t ~seat ~decision_id (payment : Protocol.Payment_request.t)
  : (Protocol.Payment_preview.t, string) Result.t
  =
  let module I = Cr_engine.Inspect in
  let open Result.Let_syntax in
  let%bind actor, action =
    checked_action t ~seat ~decision_id (Choose_with_mana payment)
  in
  (* Synchronous, with no advance, event flush, journal, or broadcast. Return
     only the costs to the requesting player, never the speculative view. *)
  I.with_saved_state t.engine ~f:(fun engine ->
    let is_activation, is_special_action =
      match I.payment_kind engine ~index:payment.index with
      | Some `Ability -> true, false
      | Some `Special -> false, true
      | None | Some `Spell -> false, false
    in
    let life = I.life engine actor in
    let controlled =
      I.evaluated_battlefield engine
      |> Map.to_alist
      |> List.filter_map ~f:(fun (id, (ev : Cr_types.Evaluated_characteristics.t)) ->
        if P_seat.equal ev.controller actor
        then Option.map (I.find_object engine id) ~f:(fun obj -> id, obj.tapped)
        else None)
    in
    let%map () = Cr_engine.apply_action engine actor action in
    let after = I.evaluated_battlefield engine in
    let tapped, spent =
      List.partition_map controlled ~f:(fun (id, was_tapped) ->
        let number =
          I.public_id_for_viewer engine ~viewer:(Some actor) id
          |> P_ids.Card_instance_id.to_int
        in
        if not (Map.mem after id)
        then Second number
        else
          First
            (Option.some_if
               (not was_tapped
                && Option.exists (I.find_object engine id) ~f:(fun obj -> obj.tapped))
               number))
    in
    { Protocol.Payment_preview.tapped = List.filter_opt tapped
    ; spent
    ; life_paid = Int.max 0 (life - I.life engine actor)
    ; open_sources = I.open_mana_sources engine actor
    ; needs_choice = Option.is_some (I.pending_prompt engine)
    ; is_activation
    ; is_special_action
    })
;;

let apply_human_action t ~seat ~decision_id action : (unit, string) Result.t =
  let open Result.Let_syntax in
  let%bind proto_seat, proto_action = checked_action t ~seat ~decision_id action in
  let res = Cr_engine.apply_action t.engine proto_seat proto_action in
  if Result.is_ok res then t.version <- t.version + 1;
  record_step
    ~version:t.version
    t
    (Quadrille_pod.Replay_journal.Recorded_step.Action_step
       { seat = proto_seat; action = proto_action; expected_ok = Result.is_ok res });
  let%map () = res in
  let new_logs = flush_events t in
  notify_current_version t ~new_logs;
  schedule_advance t
;;

let set_standing_yield
      t
      ~seat
      (standing_yield : Protocol.Rules_standing_yield.t option)
  : (unit, string) Result.t
  =
  if t.closed
  then Error "Rules session is closed"
  else (
    match proto_seat_of_int seat with
    | Some proto_seat when is_seated t proto_seat ->
      let proto_yield = Option.map standing_yield ~f:Protocol.Rules_standing_yield.to_protocol in
      let at_prompt = Option.is_some (Cr_engine.Inspect.pending_prompt t.engine) in
      Cr_engine.Inspect.set_standing_yield t.engine proto_seat proto_yield;
      let should_pass_now =
        match t.phase, proto_yield, Cr_engine.Inspect.pending_prompt t.engine with
        | Protocol.Rules_game_phase.Active, Some y, Some (await_seat, P_action.Prompt_kind.Priority _)
          when P_seat.equal await_seat proto_seat -> Some y
        | _ -> None
      in
      (match should_pass_now with
       | Some y ->
         let pass_action = P_action.Pass { standing_yield = Some y } in
         let res = Cr_engine.apply_action t.engine proto_seat pass_action in
         t.version <- t.version + 1;
         record_steps
           ~version:t.version
           t
           [ Quadrille_pod.Replay_journal.Recorded_step.Set_standing_yield
               { seat = proto_seat; standing_yield = proto_yield; at_prompt }
           ; Quadrille_pod.Replay_journal.Recorded_step.Action_step
               { seat = proto_seat; action = pass_action; expected_ok = Result.is_ok res }
           ];
         (match res with
          | Ok () ->
            let new_logs = flush_events t in
            notify_current_version t ~new_logs;
            schedule_advance t;
            Ok ()
          | Error err ->
            notify_current_version t ~new_logs:[];
            Error err)
       | None ->
         t.version <- t.version + 1;
         record_step
           ~version:t.version
           t
           (Quadrille_pod.Replay_journal.Recorded_step.Set_standing_yield
              { seat = proto_seat; standing_yield = proto_yield; at_prompt });
         notify_current_version t ~new_logs:[];
         Ok ())
    | _ -> Error (sprintf "Invalid seat %d" seat))
;;

let set_hold_priority t ~seat hold_priority : (unit, string) Result.t =
  if t.closed
  then Error "Rules session is closed"
  else (
    match proto_seat_of_int seat with
    | Some proto_seat when is_seated t proto_seat ->
      let at_prompt = Option.is_some (Cr_engine.Inspect.pending_prompt t.engine) in
      Cr_engine.Inspect.set_hold_priority t.engine proto_seat hold_priority;
      t.version <- t.version + 1;
      record_step
        ~version:t.version
        t
        (Quadrille_pod.Replay_journal.Recorded_step.Set_hold_priority
           { seat = proto_seat; hold_priority; at_prompt });
      notify_current_version t ~new_logs:[];
      Ok ()
    | _ -> Error (sprintf "Invalid seat %d" seat))
;;

let pause_bot t seat : (unit, string) Result.t =
  if seat < 0 || seat >= Array.length t.bot_configs
  then Error (sprintf "Invalid seat %d" (seat + 1))
  else (
    match t.bot_configs.(seat) with
    | None -> Error (sprintf "No active bot at seat %d" (seat + 1))
    | Some bot ->
      let was_manually_paused = bot.paused && not bot.auto_paused in
      if not bot.paused
      then (
        bot.paused <- true;
        bot.auto_paused <- false;
        bot.status <- "Paused";
        t.on_bots_changed ())
      else bot.auto_paused <- false;
      if not was_manually_paused
      then t.on_persist_event (Persist_event.Bot_paused { seat; paused = true });
      Ok ())
;;

let resume_bot t seat : (unit, string) Result.t =
  if seat < 0 || seat >= Array.length t.bot_configs
  then Error (sprintf "Invalid seat %d" (seat + 1))
  else (
    match t.bot_configs.(seat) with
    | None -> Error (sprintf "No active bot at seat %d" (seat + 1))
    | Some bot ->
      let was_manually_paused = bot.paused && not bot.auto_paused in
      if bot.paused
      then (
        bot.paused <- false;
        bot.auto_paused <- false;
        bot.status <- ready_status_for_engine bot.engine;
        t.on_bots_changed ();
        schedule_advance t);
      if was_manually_paused
      then t.on_persist_event (Persist_event.Bot_paused { seat; paused = false });
      Ok ())
;;

let pause_all_bots t =
  let any_changed = ref false in
  Array.iter t.bot_configs ~f:(function
    | None -> ()
    | Some bot ->
      if not bot.paused
      then (
        bot.paused <- true;
        bot.auto_paused <- true;
        bot.status <- "Paused (Idle)";
        any_changed := true));
  if !any_changed && not t.closed then t.on_bots_changed ()
;;

let resume_auto_paused_bots t : bool =
  let any_resumed = ref false in
  Array.iter t.bot_configs ~f:(function
    | None -> ()
    | Some bot ->
      if bot.paused && bot.auto_paused
      then (
        bot.paused <- false;
        bot.auto_paused <- false;
        bot.status <- ready_status_for_engine bot.engine;
        any_resumed := true));
  if !any_resumed && not t.closed
  then (
    t.on_bots_changed ();
    schedule_advance t;
    true)
  else false
;;

let append_chat_entry_internal t ~seat ~message =
  let id = t.next_log_id in
  t.next_log_id <- id + 1;
  let entry =
    Log_entry.make
      ~id
      ~actor:seat
      ~kind:Log_kind.Chat
      (sprintf "%s: %s" t.seat_names.(seat) message)
  in
  t.log_entries_rev <- entry :: t.log_entries_rev;
  entry
;;

let add_chat_message t ~seat ~message : (unit, string) Result.t =
  if t.closed
  then Error "Rules session is closed"
  else (
    let clean = String.strip message in
    if String.is_empty clean
    then Error "Chat message cannot be empty"
    else if seat < 0 || seat >= Array.length t.seat_names
    then Error (sprintf "Invalid seat %d" seat)
    else (
      let entry = append_chat_entry_internal t ~seat ~message:clean in
      let after_step_count = t.step_count in
      let after_engine_event_seq = Some t.last_event_seq in
      t.chat_messages_rev
      <- { Persisted_state.Chat_message.after_step_count
         ; after_engine_event_seq
         ; seat
         ; message = clean
         }
         :: t.chat_messages_rev;
      t.version <- t.version + 1;
      t.on_persist_event
        (Persist_event.Chat
           { after_step_count
           ; after_engine_event_seq
           ; seat
           ; message = clean
           ; version = t.version
           });
      notify_current_version t ~new_logs:[ entry ];
      Ok ()))
;;

let export_replay_journal t =
  let expected_outcome = Cr_engine.Inspect.outcome t.engine in
  Quadrille_pod.Replay_journal.Recorder.finalize
    ?expected_outcome
    ~events:(Cr_engine.events t.engine)
    t.recorder
;;

let export_persisted_state t : Persisted_state.t =
  let steps = Quadrille_pod.Replay_journal.Recorder.steps t.recorder in
  let expected_outcome = Cr_engine.Inspect.outcome t.engine in
  let snapshot_engine_event_count, snapshot_event_digest =
    if t.in_flight_talk || Option.is_some t.resumed_pending_talk
    then None, None
    else (
      let trace =
        Quadrille_pod.Replay_journal.engine_event_trace (Cr_engine.events t.engine)
      in
      Some (List.length trace), Some (Quadrille_pod.Replay_journal.snapshot_digest ~legacy_counters:false trace))
  in
  let seats =
    List.filter_map t.seats ~f:(fun ps ->
      let seat = P_seat.to_int ps in
      Option.map t.seat_decks.(seat) ~f:(fun deck ->
        let bot =
          Option.map t.bot_configs.(seat) ~f:(fun b ->
            { Persisted_state.Bot_wire.persona = b.persona
            ; engine = b.engine
            ; sparky_config = Persisted_state.Sparky_config_wire.of_config b.sparky_config
            ; paused = b.paused && not b.auto_paused
            })
        in
        { Persisted_state.Seat_wire.seat
        ; name = t.seat_names.(seat)
        ; deck = Persisted_state.Deck_wire.of_prepared deck
        ; bot
        }))
  in
  let persisted_version =
    if Option.is_some expected_outcome
       || Option.is_some (Cr_engine.Inspect.pending_prompt t.engine)
    then t.version
    else t.version + 1
  in
  { Persisted_state.seed = t.seed
  ; max_turns = t.max_turns
  ; initial_version = t.initial_version
  ; current_version = Some persisted_version
  ; initial_log_id = t.initial_log_id
  ; seats
  ; extra_defs = t.extra_defs_alist
  ; steps
  ; chat_messages = List.rev t.chat_messages_rev
  ; expected_outcome
  ; round_mulligans = true
  ; face_down_id_encoding = Some t.face_down_id_encoding
  ; legacy_pre_track_b_until_step = t.legacy_pre_track_b_until_step
  ; snapshot_step_count = Some (List.length steps)
  ; snapshot_step_digest = Some (Quadrille_pod.Replay_journal.compute_step_digest steps)
  ; snapshot_engine_event_count
  ; snapshot_event_digest
  }
;;

let replay_recorded_steps_into_session
      (t : t)
      ~(steps : Quadrille_pod.Replay_journal.Recorded_step.t list)
      ~(chat_messages : Persisted_state.Chat_message.t list)
      ~(expected_outcome : P_event.Game_outcome.t option)
      ~round_mulligans
      ~public_face_down_ids
      ~(legacy_pre_track_b_until_step : int option)
      ~legacy_at_exact_cutoff
      ~(snapshot_step_count : int option)
      ~(snapshot_step_digest : string option)
      ~(snapshot_engine_event_count : int option)
      ~(snapshot_event_digest : string option)
  : (unit, string) Deferred.Result.t
  =
  let chats_by_event_seq = Int.Table.create () in
  let chats_by_step = Int.Table.create () in
  let total_steps = List.length steps in
  List.iter chat_messages ~f:(fun msg ->
    match msg.after_engine_event_seq with
    | Some ev_seq ->
      Hashtbl.add_multi chats_by_event_seq ~key:(Int.max 0 ev_seq) ~data:msg
    | None ->
      let bucket = Int.clamp_exn msg.after_step_count ~min:0 ~max:total_steps in
      Hashtbl.add_multi chats_by_step ~key:bucket ~data:msg);
  let emit_chat (m : Persisted_state.Chat_message.t) =
    if m.seat >= 0 && m.seat < Array.length t.seat_names
    then (
      ignore (append_chat_entry_internal t ~seat:m.seat ~message:m.message : Log_entry.t);
      t.chat_messages_rev <- m :: t.chat_messages_rev)
  in
  let emit_chats_at_event_seq seq =
    match Hashtbl.find_and_remove chats_by_event_seq seq with
    | None -> ()
    | Some msgs_rev -> List.iter (List.rev msgs_rev) ~f:emit_chat
  in
  let emit_chats_up_to_event_seq max_seq =
    let ready_keys =
      Hashtbl.keys chats_by_event_seq
      |> List.filter ~f:(fun k -> k <= max_seq)
      |> List.sort ~compare:Int.compare
    in
    List.iter ready_keys ~f:emit_chats_at_event_seq
  in
  let emit_chats_at_step step_idx =
    match Hashtbl.find_and_remove chats_by_step step_idx with
    | None -> ()
    | Some msgs_rev -> List.iter (List.rev msgs_rev) ~f:emit_chat
  in
  let on_after_event_seq ev_seq = emit_chats_up_to_event_seq ev_seq in
  (* Note: [create] already flushed initial engine events (Game_started, etc.). *)
  emit_chats_up_to_event_seq t.last_event_seq;
  emit_chats_at_step 0;
  let in_talk_window = ref false in
  (* Track open deal proposals while replaying persisted Talk_steps so restored
     Rules sessions recover live negotiated deals identically to live play. *)
  let pending_proposals
    : (P_seat.t * P_talk.Deal_kind.t * string * int) list ref
    =
    ref []
  in
  let replay_talk_deal_state step =
    match step with
    | Quadrille_pod.Replay_journal.Recorded_step.Talk_step
        { seat; trigger; intent = Some intent; _ } ->
      (match intent, trigger with
       | P_talk.Deal_intent.Propose { kind; summary; duration_turns; _ }, _
       | P_talk.Deal_intent.Counteroffer { kind; summary; duration_turns; _ }, _ ->
         pending_proposals
         := (seat, kind, summary, duration_turns)
            :: List.filter !pending_proposals ~f:(fun (p, _, _, _) ->
              not (P_seat.equal p seat))
       | P_talk.Deal_intent.Accept { proposer }, P_talk.Trigger.Deal_reply _
         when not (P_seat.equal proposer seat) ->
         (match
            List.find !pending_proposals ~f:(fun (p, _, _, _) ->
              P_seat.equal p proposer)
          with
          | None -> ()
          | Some (_, kind, summary, duration_turns) ->
            pending_proposals
            := List.filter !pending_proposals ~f:(fun (p, _, _, _) ->
              not (P_seat.equal p proposer));
            let turn = Cr_engine.Inspect.turn t.engine in
            let deal : P_talk.Deal_entry.t =
              { proposer
              ; counterparty = seat
              ; kind
              ; summary
              ; turn_made = turn
              ; expires_turn = turn + Int.max 1 duration_turns
              ; status = P_talk.Deal_status.Active
              ; created_seq = t.last_event_seq
              }
            in
            record_public_deal_in_session t deal)
       | _ -> ())
    | _ -> ()
  in
  let rec loop idx remaining =
    (* A snapshot may include an advance after its last recorded input.
       It cannot have fewer events than those inputs already produced.
       Check this boundary before replaying a legitimate room-log tail. *)
    match snapshot_step_count, snapshot_engine_event_count with
    | Some steps, Some limit when idx = steps ->
      let actual =
        Quadrille_pod.Replay_journal.engine_event_trace (Cr_engine.events t.engine)
        |> List.length
      in
      if actual > limit
      then return (Error (sprintf
        "Replayed %d events by step %d, exceeding snapshot event count %d" actual idx limit))
      else consume idx remaining
    | _ -> consume idx remaining
  and consume idx = function
    | [] -> return (Ok ())
    | step :: rest ->
      let%bind () =
        if idx > 0 && idx mod 100 = 0 then Scheduler.yield () else return ()
      in
      let legacy_now =
        Option.exists legacy_pre_track_b_until_step ~f:(fun cutoff -> idx < cutoff)
      in
      Cr_engine.Inspect.set_legacy_pre_track_b_rules t.engine legacy_now;
      (* Only translate pre-#09 physical combat IDs for historical steps strictly before
         [legacy_pre_track_b_until_step]; live post-migration steps use opaque public IDs
         strictly (Review #16 P1 #1). *)
      let step_public_face_down_ids =
        public_face_down_ids
        || Option.exists legacy_pre_track_b_until_step ~f:(fun cutoff -> idx >= cutoff)
      in
      let pre_opening_info =
        match step with
        | Quadrille_pod.Replay_journal.Recorded_step.Action_step { seat; _ } ->
          Option.map
            (Cr_engine.Inspect.opening_prompt t.engine seat)
            ~f:(fun prompt ->
              seat, prompt, (Cr_engine.project_for_seat t.engine seat).my_hand)
        | _ -> None
      in
      (match Quadrille_pod.Replay_journal.apply_recorded_step
               ~round_mulligans
               ~public_face_down_ids:step_public_face_down_ids
               t.engine
               ~in_talk_window
               ~idx
               step with
       | Error _ as err -> return err
       | Ok () ->
         (match pre_opening_info, step with
          | ( Some (seat, Bottom { hand_card_ids; _ }, my_hand)
            , Quadrille_pod.Replay_journal.Recorded_step.Action_step
                { action = Choose_option_indices idxs; expected_ok = true; _ } ) ->
            Option.iter t.bot_configs.(P_seat.to_int seat) ~f:(fun bot ->
              let id_set =
                List.filter_map idxs ~f:(List.nth hand_card_ids)
                |> P_ids.Card_instance_id.Set.of_list
              in
              bot.opening_bottomed_cards
              <- List.filter_map my_hand ~f:(fun c ->
                   Option.some_if (Set.mem id_set c.instance_id) c.oracle))
          | ( Some (seat, Keep_or_mull _, _)
            , Quadrille_pod.Replay_journal.Recorded_step.Action_step
                { expected_ok = true; _ } ) ->
            Option.iter t.bot_configs.(P_seat.to_int seat) ~f:(fun bot ->
              bot.opening_bottomed_cards <- [])
          | _ -> ());
         ignore (flush_events ~on_after_event_seq t : Log_entry.t list);
         replay_talk_deal_state step;
         record_step t step;
         emit_chats_at_step (idx + 1);
         loop (idx + 1) rest)
  in
  (* A room log may extend a snapshot. Check exactly its saved prefix,
     including actions with no visible event, before replaying the tail. *)
  let replay =
    match snapshot_step_digest, snapshot_step_count with
    | None, _ -> loop 0 steps (* older snapshots *)
    | Some _, None -> return (Error "Missing snapshot step count")
    | Some _, Some n when n < 0 || n > total_steps ->
      return (Error (sprintf "Invalid snapshot step count %d for %d steps" n total_steps))
    | Some digest, Some n ->
      let prefix = if n = total_steps then steps else List.take steps n in
      if String.equal digest (Quadrille_pod.Replay_journal.compute_step_digest prefix)
      then loop 0 steps
      else return (Error (sprintf "Snapshot step digest mismatch at %d steps" n))
  in
  match%map replay with
  | Error _ as err -> err
  | Ok () ->
    let legacy_finalize =
      Option.exists legacy_pre_track_b_until_step ~f:(fun cutoff ->
        if legacy_at_exact_cutoff then total_steps <= cutoff else total_steps < cutoff)
    in
    Cr_engine.Inspect.set_legacy_pre_track_b_rules t.engine legacy_finalize;
    let finalize_res =
      match expected_outcome with
      | Some exp_out ->
        (try
           match Cr_engine.advance t.engine with
           | Step_result.Finished actual_out ->
             ignore (flush_events ~on_after_event_seq t : Log_entry.t list);
             if P_event.Game_outcome.equal exp_out actual_out
             then (
               t.phase <- outcome_to_phase t actual_out;
               Ok ())
             else
               Error
                 (sprintf
                    "Outcome mismatch: expected %s, replayed %s"
                    (Sexp.to_string (P_event.Game_outcome.sexp_of_t exp_out))
                    (Sexp.to_string (P_event.Game_outcome.sexp_of_t actual_out)))
           | Step_result.Needs_decision { seat; _ } ->
             Error
               (sprintf
                  "Expected finished game (%s), but engine still awaits %s"
                  (Sexp.to_string (P_event.Game_outcome.sexp_of_t exp_out))
                  (P_seat.to_string seat))
           | Step_result.Needs_talk { trigger; _ } ->
             Error
               (sprintf
                  "Expected finished game (%s), but engine awaits talk (%s)"
                  (Sexp.to_string (P_event.Game_outcome.sexp_of_t exp_out))
                  (Sexp.to_string (P_talk.Trigger.sexp_of_t trigger)))
         with
         | exn -> Error (sprintf "Finalization raised exception: %s" (Exn.to_string exn)))
      | None ->
        let cur_trace =
          Quadrille_pod.Replay_journal.engine_event_trace (Cr_engine.events t.engine)
        in
        let has_pending_future_chat =
          Hashtbl.existsi chats_by_event_seq ~f:(fun ~key:k ~data:_ -> k > t.last_event_seq)
        in
        let need_advance_to_snap =
          Option.is_none (Cr_engine.Inspect.pending_prompt t.engine)
          && (has_pending_future_chat
              ||
              match snapshot_step_count, snapshot_engine_event_count with
              | Some snap_steps, Some snap_ev_cnt ->
                Int.equal snap_steps total_steps && List.length cur_trace < snap_ev_cnt
              | _ -> false)
        in
        let adv_res =
          if not need_advance_to_snap
          then Ok ()
          else (
            try
              match Cr_engine.advance t.engine with
              | Step_result.Needs_decision _ -> Ok ()
              | Step_result.Needs_talk { trigger; seats_to_ask } ->
                (* Preserve the unfinished talk window so the normal [advance_loop] runs
                   all speakers on resume instead of silently dropping it. *)
                t.resumed_pending_talk <- Some (trigger, seats_to_ask);
                Ok ()
              | Step_result.Finished actual_out ->
                Error
                  (sprintf
                     "Mid-game snapshot expected active game, but engine finished with %s"
                     (Sexp.to_string (P_event.Game_outcome.sexp_of_t actual_out)))
            with
            | exn -> Error (sprintf "Post-replay advance raised: %s" (Exn.to_string exn)))
        in
        (match adv_res with
         | Error _ as err -> err
         | Ok () ->
           ignore (flush_events ~on_after_event_seq t : Log_entry.t list);
           (match Cr_engine.Inspect.outcome t.engine with
            | Some actual_out -> t.phase <- outcome_to_phase t actual_out
            | None -> ());
           Ok ())
    in
    (* Flush any remaining event-seq-indexed chats in ascending order *)
    let remaining_keys =
      Hashtbl.keys chats_by_event_seq |> List.sort ~compare:Int.compare
    in
    List.iter remaining_keys ~f:emit_chats_at_event_seq;
    (match finalize_res with
     | Error _ as err -> err
     | Ok () ->
       let digest_res =
         match snapshot_engine_event_count, snapshot_event_digest with
         | Some snap_ev_cnt, Some expected_digest ->
           let trace =
             Quadrille_pod.Replay_journal.engine_event_trace (Cr_engine.events t.engine)
           in
           let actual_len = List.length trace in
           if actual_len < snap_ev_cnt
           then
             Error
               (sprintf
                  "Replayed engine event count (%d) fell short of snapshot count (%d)"
                  actual_len
                  snap_ev_cnt)
           else (
             let legacy_counters = not (String.is_prefix expected_digest ~prefix:"v2:") in
             let actual_digest =
               Quadrille_pod.Replay_journal.snapshot_digest
                 ~legacy_counters
                 (List.take trace snap_ev_cnt)
             in
             if String.equal actual_digest expected_digest
             then Ok ()
             else (
               let overrides = Cr_engine.Inspect.legacy_summary_overrides t.engine in
               if not (Map.is_empty overrides)
               then (
                 let legacy_events =
                   List.map (Cr_engine.events t.engine) ~f:(fun ev ->
                     match ev.payload, Map.find overrides ev.seq with
                     | Stack_resolved sr, Some legacy_summary ->
                       { ev with
                         payload =
                           Stack_resolved { sr with effect_summary = legacy_summary }
                       }
                     | _ -> ev)
                 in
                 let legacy_trace =
                   Quadrille_pod.Replay_journal.engine_event_trace legacy_events
                 in
                 let legacy_digest =
                   Quadrille_pod.Replay_journal.snapshot_digest
                     ~legacy_counters
                     (List.take legacy_trace snap_ev_cnt)
                 in
                 if String.equal legacy_digest expected_digest
                 then Ok ()
                 else
                   Error
                     (sprintf
                        "Replayed engine event digest mismatch at %d events (expected %s, \
                         got %s)"
                        snap_ev_cnt
                        expected_digest
                        actual_digest))
               else
                 Error
                   (sprintf
                      "Replayed engine event digest mismatch at %d events (expected %s, \
                       got %s)"
                      snap_ev_cnt
                      expected_digest
                      actual_digest)))
         | _ -> Ok ()
       in
       (match digest_res with
        | Error _ as err -> err
        | Ok () ->
          (try
             Cr_engine.invariant t.engine;
             Ok ()
           with
           | exn ->
             Error (sprintf "Restored Cr_engine invariant failed: %s" (Exn.to_string exn)))))
;;

let restore
      ~room_code
      ?(bot_think_delay = Time_ns.Span.of_ms 400.0)
      ?(start_bots_auto_paused = true)
      ?(resolve_sparky_config = Persisted_state.Sparky_config_wire.to_config)
      ~(persisted : Persisted_state.t)
      ~on_update
      ~on_bots_changed
      ?(on_persist_event = fun _ -> ())
      ()
  : (t, string) Deferred.Result.t
  =
  let extra_defs =
    List.fold persisted.extra_defs ~init:String.Map.empty ~f:(fun acc (k, def) ->
      Map.set acc ~key:k ~data:def)
  in
  let seats =
    List.map persisted.seats ~f:(fun s ->
      let bot =
        Option.map s.bot ~f:(fun b ->
          { Bot_spec.persona = b.persona
          ; engine = b.engine
          ; sparky_config = resolve_sparky_config b.sparky_config
          })
      in
      { Seat_setup.seat = s.seat
      ; name = s.name
      ; deck = Persisted_state.Deck_wire.to_prepared s.deck
      ; bot
      })
  in
  let total_steps = List.length persisted.steps in
  let restore_with_encoding_once
        ?(legacy_pre_track_b_until_step = persisted.legacy_pre_track_b_until_step)
        ?(legacy_at_exact_cutoff = true)
        (encoding : Quadrille_pod.Replay_journal.Face_down_id_encoding.t)
    =
    match%bind
      create
        ~room_code
        ~seed:persisted.seed
        ~max_turns:persisted.max_turns
        ~initial_version:persisted.initial_version
        ~initial_log_id:persisted.initial_log_id
        ~bot_think_delay
        ~extra_defs
        ~seats
        ~on_update
        ~on_bots_changed
        ~on_persist_event:(fun _ -> ())
        ()
    with
    | Error _ as err -> return err
    | Ok session ->
      session.face_down_id_encoding <- encoding;
      session.legacy_pre_track_b_until_step <- legacy_pre_track_b_until_step;
      Quadrille_pod.Replay_journal.Recorder.set_face_down_id_encoding
        session.recorder
        encoding;
      Quadrille_pod.Replay_journal.Recorder.set_legacy_pre_track_b_until_step
        session.recorder
        legacy_pre_track_b_until_step;
      Cr_engine.Inspect.set_public_id_allocator
        session.engine
        (match encoding with
         | Shared_card_allocator -> `Shared_card_no_foretell
         | Physical_legacy | Disjoint_public_ids_v1 -> `Disjoint_no_foretell
         | Disjoint_public_ids | Disjoint_public_ids_v2 -> `Disjoint_all);
      Cr_engine.Inspect.set_record_legacy_summaries
        session.engine
        (match encoding with
         | Physical_legacy | Shared_card_allocator | Disjoint_public_ids_v1 ->
           Some `Pre_redacted
         | Disjoint_public_ids -> Some `Ba0d59a
         | Disjoint_public_ids_v2 -> None);
      let public_face_down_ids =
        match encoding with
        | Physical_legacy -> false
        | Shared_card_allocator
        | Disjoint_public_ids_v1
        | Disjoint_public_ids
        | Disjoint_public_ids_v2 -> true
      in
      (match%map
         replay_recorded_steps_into_session
           session
           ~steps:persisted.steps
           ~chat_messages:persisted.chat_messages
           ~expected_outcome:persisted.expected_outcome
           ~round_mulligans:persisted.round_mulligans
           ~public_face_down_ids
           ~legacy_pre_track_b_until_step
           ~legacy_at_exact_cutoff
           ~snapshot_step_count:persisted.snapshot_step_count
           ~snapshot_step_digest:persisted.snapshot_step_digest
           ~snapshot_engine_event_count:persisted.snapshot_engine_event_count
           ~snapshot_event_digest:persisted.snapshot_event_digest
       with
       | Error _ as err ->
         session.closed <- true;
         err
       | Ok () ->
         (* Replay verification is complete: clear the verification-only legacy summary
            override buffer AND switch live play to current Track B rules while keeping
            [legacy_pre_track_b_until_step] recorded for future re-saves/replays
            (Review #12 P1 #1). *)
         Cr_engine.Inspect.set_record_legacy_summaries session.engine None;
         Cr_engine.Inspect.set_legacy_pre_track_b_rules session.engine false;
         let floor_version =
           persisted.initial_version
           + List.length persisted.steps
           + List.length persisted.chat_messages
         in
         session.version
         <- Int.max
              (Option.value persisted.current_version ~default:persisted.initial_version)
              floor_version;
         let is_active =
           Protocol.Rules_game_phase.equal session.phase Protocol.Rules_game_phase.Active
         in
         List.iter persisted.seats ~f:(fun s ->
           match s.bot with
           | None -> ()
           | Some b ->
             if s.seat >= 0 && s.seat < Array.length session.bot_configs
             then
               Option.iter session.bot_configs.(s.seat) ~f:(fun bot ->
                 if b.paused
                 then (
                   bot.paused <- true;
                   bot.auto_paused <- false;
                   bot.status <- "Paused")
                 else if start_bots_auto_paused && is_active
                 then (
                   bot.paused <- true;
                   bot.auto_paused <- true;
                   bot.status <- "Paused (Idle)")));
         session.on_persist_event <- on_persist_event;
         Ok session)
  in
  let restore_with_encoding
        ?(legacy_pre_track_b_until_step = persisted.legacy_pre_track_b_until_step)
        encoding
    =
    match%bind
      restore_with_encoding_once
        ~legacy_pre_track_b_until_step
        ~legacy_at_exact_cutoff:true
        encoding
    with
    | Ok _ as ok -> return ok
    | Error first_err ->
      if Option.exists legacy_pre_track_b_until_step ~f:(fun cutoff ->
           Int.equal total_steps cutoff)
      then (
        match%map
          restore_with_encoding_once
            ~legacy_pre_track_b_until_step
            ~legacy_at_exact_cutoff:false
            encoding
        with
        | Ok _ as ok -> ok
        | Error _ -> Error first_err)
      else return (Error first_err)
  in
  match persisted.legacy_pre_track_b_until_step with
  | Some cutoff when cutoff < 0 || cutoff > total_steps ->
    return
      (Error
         (sprintf
            "Invalid legacy_pre_track_b_until_step %d (expected 0..%d)"
            cutoff
            total_steps))
  | _ ->
    (match persisted.face_down_id_encoding with
     | Some Disjoint_public_ids ->
       (match%bind restore_with_encoding Disjoint_public_ids with
        | Ok _ as ok -> return ok
        | Error first_err ->
          (match%map restore_with_encoding Disjoint_public_ids_v1 with
           | Ok _ as ok -> ok
           | Error _ -> Error first_err))
     | Some Physical_legacy ->
       (* Saves emitted by intermediate commits (e.g. 7ee197f) may carry
          [Some Physical_legacy] with [legacy_pre_track_b_until_step = None]; infer a
          cutoff at [total_steps] first so restored sessions migrate their physical-ID
          boundary cleanly before any post-migration live steps are appended
          (Review #17 P1 #1). *)
       let legacy_cutoff =
         match persisted.legacy_pre_track_b_until_step with
         | Some _ as explicit -> explicit
         | None -> Some total_steps
       in
       (match%bind
          restore_with_encoding ~legacy_pre_track_b_until_step:legacy_cutoff Physical_legacy
        with
        | Ok _ as ok -> return ok
        | Error first_err ->
          if Option.is_some persisted.legacy_pre_track_b_until_step
          then return (Error first_err)
          else (
            match%map restore_with_encoding Physical_legacy with
            | Ok _ as ok -> ok
            | Error _ -> Error first_err))
     | Some encoding -> restore_with_encoding encoding
     | None ->
       (* Unversioned saves (no [face_down_id_encoding]) predate Track B; prefer
          pre-Track-B [Physical_legacy] across ALL recorded steps (including any
          historical WAL entries after [snapshot_step_count]) before falling back to
          newer unversioned formats (Review #13 P1 #1). *)
       let legacy_cutoff =
         match persisted.legacy_pre_track_b_until_step with
         | Some _ as explicit -> explicit
         | None -> Some total_steps
       in
       (match%bind
          restore_with_encoding ~legacy_pre_track_b_until_step:legacy_cutoff Physical_legacy
        with
        | Ok _ as ok -> return ok
        | Error first_err ->
          (match%bind restore_with_encoding Physical_legacy with
           | Ok _ as ok -> return ok
           | Error _ ->
             (match%bind restore_with_encoding Shared_card_allocator with
              | Ok _ as ok -> return ok
              | Error _ ->
                (match%bind restore_with_encoding Disjoint_public_ids_v1 with
                 | Ok _ as ok -> return ok
                 | Error _ ->
                   (match%map restore_with_encoding Disjoint_public_ids_v2 with
                    | Ok _ as ok -> ok
                    | Error _ -> Error first_err))))))
;;

let verify_replay_journal ?check_invariants journal =
  Quadrille_pod.Replay_journal.verify ?check_invariants journal
;;

let close t =
  if not t.closed
  then (
    t.closed <- true;
    Array.iter t.bot_configs ~f:(function
      | None -> ()
      | Some bot ->
        bot.paused <- true;
        bot.status <- "Removed"))
;;

module For_testing = struct
  let bot_opening_bottomed_cards t seat =
    if seat >= 0 && seat < Array.length t.bot_configs
    then
      Option.value_map t.bot_configs.(seat) ~default:[] ~f:(fun b ->
        b.opening_bottomed_cards)
    else []
  ;;

  let bot_social_ledger t seat =
    if seat >= 0 && seat < Array.length t.bot_configs
    then Option.map t.bot_configs.(seat) ~f:(fun b -> b.social_ledger)
    else None
  ;;

  let record_public_deal = record_public_deal_in_session
end

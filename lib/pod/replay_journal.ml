open! Core
open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Quadrille_protocol
open Quadrille_rules

module Recorded_step = struct
  type t =
    | Advance_talk of { trigger : Table_talk.Trigger.t }
    | Action_step of
        { seat : Seat.t
        ; action : Action.t
        ; expected_ok : bool
        }
    | Talk_step of
        { seat : Seat.t
        ; trigger : Table_talk.Trigger.t
        ; submission : Table_talk.Submission.t
        ; intent : Table_talk.Deal_intent.t option
        }
    | Reveal_card of
        { card_id : Ids.Card_instance_id.t
        ; viewer : Seat.t
        ; at_prompt : bool [@sexp.default false] [@yojson.default false]
        }
    | Set_standing_yield of
        { seat : Seat.t
        ; standing_yield : Action.Standing_yield.t option
        ; at_prompt : bool
        }
    | Set_hold_priority of
        { seat : Seat.t
        ; hold_priority : bool
        ; at_prompt : bool
        }
  [@@deriving sexp, compare, equal, yojson]
end

let is_engine_gameplay_payload : Event.Payload.t -> bool = function
  | Decision_recorded _ | Deal_agreed _ | Deal_status_changed _ -> false
  | Game_started _
  | Turn_started _
  | Phase_changed _
  | Card_drawn _
  | Land_played _
  | Spell_cast _
  | Stack_resolved _
  | Stack_countered _
  | Stack_countered_with_source _
  | Sacrifice_cost_announced _
  | Card_foretold _ | Card_suspended _
  | Dice_rolled _
  | Combat_declared _
  | Blockers_declared _
  | Combat_damage_dealt _
  | Life_changed _
  | Permanent_destroyed _
  | Auto_pass_compressed _
  | Illegal_action_rejected _
  | Talk_spoken _
  | Player_eliminated _
  | Game_ended _
  | Mulligan_taken _
  | Opening_hand_kept _ -> true
;;

let normalize_engine_payload ~engine_seq (payload : Event.Payload.t) : Event.Payload.t =
  match payload with
  | Talk_spoken { utterance; private_plan_audit } ->
    Talk_spoken
      { utterance = { utterance with seq = Ids.Event_seq.of_int engine_seq }
      ; private_plan_audit
      }
  | other -> other
;;

let engine_event_trace (events : Event.t list) : (int * Event.Payload.t) list =
  let engine_seq = ref 0 in
  List.filter_map events ~f:(fun ev ->
    if is_engine_gameplay_payload ev.payload
    then (
      incr engine_seq;
      Some (ev.turn, normalize_engine_payload ~engine_seq:!engine_seq ev.payload))
    else None)
;;

(* Only a journal written before counter sources were recorded can
   compare against this projection. All other payload fields and the
   action checksum are still checked against the recorded values. *)
let legacy_counter_trace trace =
  List.map trace ~f:(function
    | turn, Event.Payload.Stack_countered_with_source { stack_id; card_name; countered_by; _ } ->
      turn, Event.Payload.Stack_countered { stack_id; card_name; countered_by }
    | event -> event)
;;

let digest_trace trace =
  Md5.digest_string (Sexp.to_string_mach ([%sexp_of: (int * Event.Payload.t) list] trace))
  |> Md5.to_hex
;;

let compute_event_digest events = digest_trace (engine_event_trace events)

let snapshot_digest ~legacy_counters trace =
  if legacy_counters
  then digest_trace (legacy_counter_trace trace)
  else "v2:" ^ digest_trace trace
;;

(* A legal choice can change the state without emitting an event. For example,
   accepting and declining a command-zone return can have identical traces.
   Keep the input checksum separate so the gameplay digest remains comparable. *)
let compute_step_digest steps =
  Md5.digest_string (Sexp.to_string_mach ([%sexp_of: Recorded_step.t list] steps))
  |> Md5.to_hex
;;

module Face_down_id_encoding = struct
  type t =
    | Physical_legacy
    | Shared_card_allocator
    | Disjoint_public_ids_v1
    | Disjoint_public_ids
    | Disjoint_public_ids_v2
  [@@deriving sexp, compare, equal, yojson]
end

type t =
  { game_id : Ids.Game_id.t
  ; seed : int
  ; max_turns : int
  ; enable_talk : bool
  ; opening_mulligans : bool [@sexp.default false] [@yojson.default false]
  ; round_mulligans : bool [@default false] [@sexp_drop_default.equal] [@yojson.default false]
  ; public_face_down_ids : bool
      [@default false] [@sexp_drop_default.equal] [@yojson.default false]
  ; face_down_id_encoding : Face_down_id_encoding.t option
      [@sexp.default None] [@yojson.default None]
  ; legacy_pre_track_b_until_step : int option
      [@sexp.option] [@yojson.default None]
  ; extra_defs : (string * Cr_card_dsl.Card_def.t) list
      [@sexp.default []] [@yojson.default []]
  ; decks : (Seat.t * Deck.t) list
  ; steps : Recorded_step.t list
  ; expected_outcome : Event.Game_outcome.t option
  ; events : Event.t list
  ; engine_event_count : int
  ; final_event_digest : string
  ; step_digest : string option [@sexp.default None] [@yojson.default None]
  }
[@@deriving sexp, yojson]

module Recorder = struct
  type journal = t

  type t =
    { game_id : Ids.Game_id.t
    ; seed : int
    ; max_turns : int
    ; enable_talk : bool
    ; opening_mulligans : bool
    ; mutable extra_defs : (string * Cr_card_dsl.Card_def.t) list
    ; mutable face_down_id_encoding : Face_down_id_encoding.t
    ; mutable legacy_pre_track_b_until_step : int option
    ; decks : (Seat.t * Deck.t) list
    ; mutable steps_rev : Recorded_step.t list
    }

  let create
    ~game_id
    ~seed
    ~max_turns
    ~enable_talk
    ?(opening_mulligans = false)
    ~decks
    ()
    =
    { game_id
    ; seed
    ; max_turns
    ; enable_talk
    ; opening_mulligans
    ; extra_defs = []
    ; face_down_id_encoding = Face_down_id_encoding.Disjoint_public_ids_v2
    ; legacy_pre_track_b_until_step = None
    ; decks
    ; steps_rev = []
    }
  ;;

  let set_extra_defs t extra_defs = t.extra_defs <- extra_defs
  ;;

  let set_face_down_id_encoding t encoding = t.face_down_id_encoding <- encoding
  ;;

  let set_legacy_pre_track_b_until_step t cutoff =
    t.legacy_pre_track_b_until_step <- cutoff
  ;;

  let push t step = t.steps_rev <- step :: t.steps_rev
  let record_advance_talk t ~trigger = push t (Recorded_step.Advance_talk { trigger })

  let record_action t ~seat ~action ~expected_ok =
    push t (Recorded_step.Action_step { seat; action; expected_ok })
  ;;

  let record_talk t ~seat ~trigger ~submission ?intent () =
    push t (Recorded_step.Talk_step { seat; trigger; submission; intent })
  ;;

  let record_reveal t ?(at_prompt = false) ~card_id ~viewer () =
    push t (Recorded_step.Reveal_card { card_id; viewer; at_prompt })
  ;;

  let record_standing_yield t ?(at_prompt = false) ~seat ~standing_yield () =
    push t (Recorded_step.Set_standing_yield { seat; standing_yield; at_prompt })
  ;;

  let record_hold_priority t ?(at_prompt = false) ~seat ~hold_priority () =
    push t (Recorded_step.Set_hold_priority { seat; hold_priority; at_prompt })
  ;;

  let steps t = List.rev t.steps_rev

  let finalize ?expected_outcome ?extra_defs ~events t : journal =
    let steps = steps t in
    let trace = engine_event_trace events in
    let final_event_digest = digest_trace trace in
    { game_id = t.game_id
    ; seed = t.seed
    ; max_turns = t.max_turns
    ; enable_talk = t.enable_talk
    ; opening_mulligans = t.opening_mulligans
    ; round_mulligans = t.opening_mulligans
    ; public_face_down_ids =
        not (Face_down_id_encoding.equal t.face_down_id_encoding Physical_legacy)
    ; face_down_id_encoding = Some t.face_down_id_encoding
    ; legacy_pre_track_b_until_step = t.legacy_pre_track_b_until_step
    ; extra_defs = Option.value extra_defs ~default:t.extra_defs
    ; decks = t.decks
    ; steps
    ; expected_outcome
    ; events
    ; engine_event_count = List.length trace
    ; final_event_digest
    ; step_digest = Some (compute_step_digest steps)
    }
  ;;
end

module Verify_report = struct
  type t =
    { game_id : Ids.Game_id.t
    ; seed : int
    ; steps_replayed : int
    ; engine_event_count : int
    ; digest : string
    ; outcome : Event.Game_outcome.t option
    ; stats : Engine_intf.Engine_stats.t
    }
  [@@deriving sexp, compare, equal, yojson]

  let to_summary_string t =
    let outcome_str =
      match t.outcome with
      | None -> "mid-game snapshot"
      | Some o -> Event.Game_outcome.to_display_string o
    in
    sprintf
      "VERIFIED OK | game_id=%d seed=%d steps=%d engine_events=%d turns=%d digest=%s \
       outcome=%s"
      (Ids.Game_id.to_int t.game_id)
      t.seed
      t.steps_replayed
      t.engine_event_count
      t.stats.turns_elapsed
      t.digest
      outcome_str
  ;;
end

let find_first_trace_divergence
  (expected : (int * Event.Payload.t) list)
  (actual : (int * Event.Payload.t) list)
  : string option
  =
  let rec loop idx exp act =
    match exp, act with
    | [], [] -> None
    | e :: er, a :: ar ->
      if [%equal: int * Event.Payload.t] e a
      then loop (idx + 1) er ar
      else
        Some
          (sprintf
             "Engine event trace diverged at index %d:\n  expected: %s\n  actual:   %s"
             idx
             (Sexp.to_string ([%sexp_of: int * Event.Payload.t] e))
             (Sexp.to_string ([%sexp_of: int * Event.Payload.t] a)))
    | e :: _, [] ->
      Some
        (sprintf
           "Engine event trace truncated at index %d (expected %d events, got %d); next \
            expected: %s"
           idx
           (List.length expected)
           (List.length actual)
           (Sexp.to_string ([%sexp_of: int * Event.Payload.t] e)))
    | [], a :: _ ->
      Some
        (sprintf
           "Engine event trace has extra events starting at index %d (expected %d \
            events, got %d); first extra: %s"
           idx
           (List.length expected)
           (List.length actual)
           (Sexp.to_string ([%sexp_of: int * Event.Payload.t] a)))
  in
  loop 0 expected actual
;;

let apply_recorded_step
  ~round_mulligans
  ?(public_face_down_ids = true)
  (engine : Cr_engine.t)
  ~(in_talk_window : bool ref)
  ~idx
  (step : Recorded_step.t)
  : (unit, string) Result.t
  =
  try
    match step with
    | Advance_talk { trigger } ->
      in_talk_window := false;
      (match Cr_engine.advance engine with
       | Needs_talk { trigger = eng_trigger; _ } ->
         if Table_talk.Trigger.equal eng_trigger trigger
         then (
           in_talk_window := true;
           Ok ())
         else
           Error
             (sprintf
                "Step %d (Advance_talk): trigger mismatch (expected %s, engine produced \
                 %s)"
                idx
                (Sexp.to_string (Table_talk.Trigger.sexp_of_t trigger))
                (Sexp.to_string (Table_talk.Trigger.sexp_of_t eng_trigger)))
       | Needs_decision { seat; _ } ->
         Error
           (sprintf
              "Step %d (Advance_talk): expected Needs_talk, engine returned \
               Needs_decision for %s"
              idx
              (Seat.to_string seat))
       | Finished outcome ->
         Error
           (sprintf
              "Step %d (Advance_talk): expected Needs_talk, engine returned Finished (%s)"
              idx
              (Sexp.to_string (Event.Game_outcome.sexp_of_t outcome))))
    | Talk_step { seat; trigger; submission; intent = _ } ->
      let open_res =
        if !in_talk_window
        then Ok ()
        else (
          match Cr_engine.advance engine with
          | Needs_talk { trigger = eng_trigger; _ } ->
            let trigger_ok =
              match trigger with
              | Table_talk.Trigger.Deal_reply _ -> true
              | _ -> Table_talk.Trigger.equal eng_trigger trigger
            in
            if trigger_ok
            then (
              in_talk_window := true;
              Ok ())
            else
              Error
                (sprintf
                   "Step %d (Talk_step for %s): trigger mismatch (expected %s, engine \
                    produced %s)"
                   idx
                   (Seat.to_string seat)
                   (Sexp.to_string (Table_talk.Trigger.sexp_of_t trigger))
                   (Sexp.to_string (Table_talk.Trigger.sexp_of_t eng_trigger)))
          | Needs_decision { seat = exp_seat; _ } ->
            Error
              (sprintf
                 "Step %d (Talk_step for %s): expected Needs_talk, engine returned \
                  Needs_decision for %s"
                 idx
                 (Seat.to_string seat)
                 (Seat.to_string exp_seat))
          | Finished outcome ->
            Error
              (sprintf
                 "Step %d (Talk_step for %s): expected Needs_talk, engine returned \
                  Finished (%s)"
                 idx
                 (Seat.to_string seat)
                 (Sexp.to_string (Event.Game_outcome.sexp_of_t outcome))))
      in
      (match open_res with
       | Error _ as err -> err
       | Ok () ->
         Cr_engine.record_speech engine seat trigger submission;
         Ok ())
    | Action_step { seat; action; expected_ok } ->
      in_talk_window := false;
      (match Cr_engine.advance engine with
       | Needs_decision { seat = exp_seat; _ } ->
         let opening = Cr_engine.Inspect.opening_prompt engine seat in
         (* CR 103.5. A legacy paid redraw waits for Keep, not a card
            index. Both can be [0] and emit no event. Even a prefix ending
            at this redraw would silently resume at the wrong decision. *)
         let legacy_redraw =
           (not round_mulligans)
           && expected_ok
           && (match opening, action with
               | Some (Keep_or_mull { next_mulligan_free = false; _ }),
                 Choose_option_indices [ 1 ] -> true
               | _ -> false)
         in
         if legacy_redraw
         then
           Error
             (sprintf
                "Step %d: legacy paid mulligan needs the original engine to replay its opening decisions"
                idx)
         else if expected_ok && not (Seat.equal seat exp_seat) && Option.is_none opening
         then
           Error
             (sprintf
                "Step %d (Action_step): expected decision for %s, journal has %s"
                idx
                (Seat.to_string exp_seat)
                (Seat.to_string seat))
         else (
           let action =
             if public_face_down_ids
             then action
             else (
               (* Legacy journals predating opaque face-down public IDs recorded physical
                  card IDs in combat assignments; translate them to the viewer's projected
                  IDs while keeping live play strict. *)
               let proj id =
                 Cr_engine.Inspect.public_id_for_viewer engine ~viewer:(Some seat) id
               in
               match action with
               | Action.Declare_attackers attacks ->
                 Action.Declare_attackers
                   (List.map attacks ~f:(fun a -> { a with attacker = proj a.attacker }))
               | Action.Declare_blockers blocks ->
                 Action.Declare_blockers
                   (List.map blocks ~f:(fun (b : Action.Block_assignment.t) ->
                      { Action.Block_assignment.blocker = proj b.blocker
                      ; attacker = proj b.attacker
                      }))
               | other -> other)
           in
           let res = Cr_engine.apply_action engine seat action in
           let actual_ok = Result.is_ok res in
           if Bool.equal actual_ok expected_ok
           then Ok ()
           else
             Error
               (sprintf
                  "Step %d (Action_step for %s): expected_ok=%b, actual=%s (action=%s)"
                  idx
                  (Seat.to_string seat)
                  expected_ok
                  (match res with
                   | Ok () -> "Ok"
                   | Error e -> sprintf "Error(%s)" e)
                  (Sexp.to_string (Action.sexp_of_t action))))
       | Needs_talk { trigger; _ } ->
         Error
           (sprintf
              "Step %d (Action_step for %s): unexpected Needs_talk (%s)"
              idx
              (Seat.to_string seat)
              (Sexp.to_string (Table_talk.Trigger.sexp_of_t trigger)))
       | Finished outcome ->
         Error
           (sprintf
              "Step %d (Action_step for %s): unexpected Finished (%s)"
              idx
              (Seat.to_string seat)
              (Sexp.to_string (Event.Game_outcome.sexp_of_t outcome))))
    | Set_standing_yield { seat; standing_yield; at_prompt } ->
      let prep =
        if at_prompt && Option.is_none (Cr_engine.Inspect.pending_prompt engine)
        then (
          in_talk_window := false;
          match Cr_engine.advance engine with
          | Needs_decision _ -> Ok ()
          | Needs_talk { trigger; _ } ->
            Error
              (sprintf
                 "Step %d (Set_standing_yield for %s): unexpected Needs_talk (%s)"
                 idx
                 (Seat.to_string seat)
                 (Sexp.to_string (Table_talk.Trigger.sexp_of_t trigger)))
          | Finished outcome ->
            Error
              (sprintf
                 "Step %d (Set_standing_yield for %s): unexpected Finished (%s)"
                 idx
                 (Seat.to_string seat)
                 (Sexp.to_string (Event.Game_outcome.sexp_of_t outcome))))
        else Ok ()
      in
      (match prep with
       | Error _ as err -> err
       | Ok () ->
         Cr_engine.Inspect.set_standing_yield engine seat standing_yield;
         Ok ())
    | Set_hold_priority { seat; hold_priority; at_prompt } ->
      let prep =
        if at_prompt && Option.is_none (Cr_engine.Inspect.pending_prompt engine)
        then (
          in_talk_window := false;
          match Cr_engine.advance engine with
          | Needs_decision _ -> Ok ()
          | Needs_talk { trigger; _ } ->
            Error
              (sprintf
                 "Step %d (Set_hold_priority for %s): unexpected Needs_talk (%s)"
                 idx
                 (Seat.to_string seat)
                 (Sexp.to_string (Table_talk.Trigger.sexp_of_t trigger)))
          | Finished outcome ->
            Error
              (sprintf
                 "Step %d (Set_hold_priority for %s): unexpected Finished (%s)"
                 idx
                 (Seat.to_string seat)
                 (Sexp.to_string (Event.Game_outcome.sexp_of_t outcome))))
        else Ok ()
      in
      (match prep with
       | Error _ as err -> err
       | Ok () ->
         Cr_engine.Inspect.set_hold_priority engine seat hold_priority;
         Ok ())
    | Reveal_card { card_id; viewer; at_prompt } ->
      let prep =
        if at_prompt && Option.is_none (Cr_engine.Inspect.pending_prompt engine)
        then (
          in_talk_window := false;
          match Cr_engine.advance engine with
          | Needs_decision _ -> Ok ()
          | Needs_talk { trigger; _ } ->
            Error
              (sprintf
                 "Step %d (Reveal_card for %s): unexpected Needs_talk (%s)"
                 idx
                 (Seat.to_string viewer)
                 (Sexp.to_string (Table_talk.Trigger.sexp_of_t trigger)))
          | Finished outcome ->
            Error
              (sprintf
                 "Step %d (Reveal_card for %s): unexpected Finished (%s)"
                 idx
                 (Seat.to_string viewer)
                 (Sexp.to_string (Event.Game_outcome.sexp_of_t outcome))))
        else Ok ()
      in
      (match prep with
       | Error _ as err -> err
       | Ok () ->
         Cr_engine.reveal_card_to_seat engine ~card_id ~viewer;
         Ok ())
  with
  | exn ->
    Error (sprintf "Step %d raised exception during replay: %s" idx (Exn.to_string exn))
;;

let verify_with_encoding_once
      ?(check_invariants = true)
      ?legacy_pre_track_b_until_step
      ?(legacy_at_exact_cutoff = true)
      (encoding : Face_down_id_encoding.t)
      (journal : t)
  : (Verify_report.t, string) Result.t
  =
  let total_steps = List.length journal.steps in
  let legacy_cutoff =
    match legacy_pre_track_b_until_step with
    | Some _ as explicit -> explicit
    | None -> journal.legacy_pre_track_b_until_step
  in
  match legacy_cutoff with
  | Some cutoff when cutoff < 0 || cutoff > total_steps ->
    Error
      (sprintf
         "Invalid legacy_pre_track_b_until_step %d (expected 0..%d)"
         cutoff
         total_steps)
  | _ ->
    let extra_defs =
      List.fold journal.extra_defs ~init:String.Map.empty ~f:(fun acc (k, def) ->
        Map.set acc ~key:k ~data:def)
    in
    match
      Cr_engine.create
        ~game_id:journal.game_id
        ~seed:journal.seed
        ~max_turns:journal.max_turns
        ~enable_talk:journal.enable_talk
        ~opening_mulligans:journal.opening_mulligans
        ~extra_defs
        ~decks:journal.decks
        ()
    with
    | Error err -> Error (sprintf "Failed to initialize Cr_engine for replay: %s" err)
    | Ok engine ->
      Cr_engine.Inspect.set_public_id_allocator
        engine
        (match encoding with
         | Shared_card_allocator -> `Shared_card_no_foretell
         | Physical_legacy | Disjoint_public_ids_v1 -> `Disjoint_no_foretell
         | Disjoint_public_ids | Disjoint_public_ids_v2 -> `Disjoint_all);
      let legacy_summary_mode =
        match encoding with
        | Physical_legacy | Shared_card_allocator | Disjoint_public_ids_v1 ->
          Some `Pre_redacted
        | Disjoint_public_ids -> Some `Ba0d59a
        | Disjoint_public_ids_v2 -> None
      in
      Cr_engine.Inspect.set_record_legacy_summaries engine legacy_summary_mode;
      let public_face_down_ids =
      match encoding with
      | Physical_legacy -> false
      | Shared_card_allocator
      | Disjoint_public_ids_v1
      | Disjoint_public_ids
      | Disjoint_public_ids_v2 -> true
    in
    if check_invariants then Cr_engine.set_check_invariants engine true;
    let in_talk_window = ref false in
    let rec run_steps idx = function
      | [] -> Ok ()
      | step :: rest ->
        let legacy_now =
          Option.exists legacy_cutoff ~f:(fun cutoff -> idx < cutoff)
        in
        Cr_engine.Inspect.set_legacy_pre_track_b_rules engine legacy_now;
        (* Only translate pre-#09 physical combat IDs for historical steps strictly before
           [legacy_cutoff]; post-migration live steps use opaque public IDs strictly
           (Review #16 P1 #1). *)
        let step_public_face_down_ids =
          public_face_down_ids
          || Option.exists legacy_cutoff ~f:(fun cutoff -> idx >= cutoff)
        in
        (match
           apply_recorded_step
             ~round_mulligans:journal.round_mulligans
             ~public_face_down_ids:step_public_face_down_ids
             engine
             ~in_talk_window
             ~idx
             step
         with
         | Error _ as err -> err
         | Ok () -> run_steps (idx + 1) rest)
    in
    (match run_steps 0 journal.steps with
     | Error _ as err -> err
     | Ok () ->
       let legacy_finalize =
         Option.exists legacy_cutoff ~f:(fun cutoff ->
           if legacy_at_exact_cutoff then total_steps <= cutoff else total_steps < cutoff)
       in
       Cr_engine.Inspect.set_legacy_pre_track_b_rules engine legacy_finalize;
       let final_step_res =
         try
           match journal.expected_outcome with
           | Some exp_out ->
             (match Cr_engine.advance engine with
              | Finished actual_out ->
                if Event.Game_outcome.equal exp_out actual_out
                then Ok ()
                else
                  Error
                    (sprintf
                       "Outcome mismatch: expected %s, replayed %s"
                       (Sexp.to_string (Event.Game_outcome.sexp_of_t exp_out))
                       (Sexp.to_string (Event.Game_outcome.sexp_of_t actual_out)))
              | Needs_decision { seat; _ } ->
                Error
                  (sprintf
                     "Replay incomplete: expected Finished (%s), but engine awaits \
                      decision from %s"
                     (Sexp.to_string (Event.Game_outcome.sexp_of_t exp_out))
                     (Seat.to_string seat))
              | Needs_talk { trigger; _ } ->
                Error
                  (sprintf
                     "Replay incomplete: expected Finished (%s), but engine awaits talk \
                      (%s)"
                     (Sexp.to_string (Event.Game_outcome.sexp_of_t exp_out))
                     (Sexp.to_string (Table_talk.Trigger.sexp_of_t trigger))))
           | None ->
             let cur_trace = engine_event_trace (Cr_engine.events engine) in
             if List.length cur_trace < journal.engine_event_count
                && Option.is_none (Cr_engine.Inspect.pending_prompt engine)
             then (
               match Cr_engine.advance engine with
               | Needs_decision _ | Needs_talk _ -> Ok ()
               | Finished actual_out ->
                 Error
                   (sprintf
                      "Mid-game journal expected active game, but engine finished with %s"
                      (Sexp.to_string (Event.Game_outcome.sexp_of_t actual_out))))
             else Ok ()
         with
         | exn -> Error (sprintf "Finalization raised exception: %s" (Exn.to_string exn))
       in
       (match final_step_res with
        | Error _ as err -> err
        | Ok () ->
          let replayed_events = Cr_engine.events engine in
          let expected_trace = engine_event_trace journal.events in
          let use_legacy_counters =
            List.exists expected_trace ~f:(function _, Stack_countered _ -> true | _ -> false)
            && not
                 (List.exists expected_trace ~f:(function
                   | _, Stack_countered_with_source _ -> true
                   | _ -> false))
          in
          let make_trace evs =
            let tr = engine_event_trace evs in
            if use_legacy_counters then legacy_counter_trace tr else tr
          in
          let check_trace replayed_trace =
            match find_first_trace_divergence expected_trace replayed_trace with
            | Some diff_msg -> Error diff_msg
            | None ->
              let actual_count = List.length replayed_trace in
              let actual_digest = digest_trace replayed_trace in
              if actual_count <> journal.engine_event_count
              then
                Error
                  (sprintf
                     "Engine event count mismatch: journal header has %d, replayed %d"
                     journal.engine_event_count
                     actual_count)
              else if not (String.equal journal.final_event_digest actual_digest)
              then
                Error
                  (sprintf
                     "Event digest mismatch: journal header has %s, replayed %s"
                     journal.final_event_digest
                     actual_digest)
              else if Option.exists journal.step_digest ~f:(fun expected ->
                not (String.equal expected (compute_step_digest journal.steps)))
              then Error "Recorded step digest mismatch"
              else Ok (actual_count, actual_digest)
          in
          let verify_res =
            match check_trace (make_trace replayed_events) with
            | Ok _ as ok -> ok
            | Error first_err ->
              let overrides = Cr_engine.Inspect.legacy_summary_overrides engine in
              if Option.is_some legacy_summary_mode && not (Map.is_empty overrides)
              then (
                let legacy_events =
                  List.map replayed_events ~f:(fun ev ->
                    match ev.payload, Map.find overrides ev.seq with
                    | Stack_resolved sr, Some legacy_summary ->
                      { ev with
                        payload =
                          Stack_resolved { sr with effect_summary = legacy_summary }
                      }
                    | _ -> ev)
                in
                match check_trace (make_trace legacy_events) with
                | Ok _ as ok -> ok
                | Error _ -> Error first_err)
              else Error first_err
          in
          (match verify_res with
           | Error _ as err -> err
           | Ok (actual_count, actual_digest) ->
             (try
                if check_invariants then Cr_engine.invariant engine;
                Ok
                  { Verify_report.game_id = journal.game_id
                  ; seed = journal.seed
                  ; steps_replayed = List.length journal.steps
                  ; engine_event_count = actual_count
                  ; digest = actual_digest
                  ; outcome = journal.expected_outcome
                  ; stats = Cr_engine.stats engine
                  }
              with
              | exn ->
                Error
                  (sprintf "Final Cr_engine invariant failed: %s" (Exn.to_string exn))))))
;;

let verify_with_encoding
      ?(check_invariants = true)
      ?legacy_pre_track_b_until_step
      (encoding : Face_down_id_encoding.t)
      (journal : t)
  : (Verify_report.t, string) Result.t
  =
  let total_steps = List.length journal.steps in
  let effective_cutoff =
    match legacy_pre_track_b_until_step with
    | Some _ as explicit -> explicit
    | None -> journal.legacy_pre_track_b_until_step
  in
  match
    verify_with_encoding_once
      ~check_invariants
      ?legacy_pre_track_b_until_step
      ~legacy_at_exact_cutoff:true
      encoding
      journal
  with
  | Ok _ as ok -> ok
  | Error first_err ->
    (* When a migrated session advances under current rules at the exact cutoff step
       ([total_steps = cutoff]) before the next human action is recorded, finalization
       happened under current rules rather than legacy rules (Review #15 P1 #1). *)
    if Option.exists effective_cutoff ~f:(fun cutoff -> Int.equal total_steps cutoff)
    then (
      match
        verify_with_encoding_once
          ~check_invariants
          ?legacy_pre_track_b_until_step
          ~legacy_at_exact_cutoff:false
          encoding
          journal
      with
      | Ok _ as ok -> ok
      | Error _ -> Error first_err)
    else Error first_err
;;

let verify ?(check_invariants = true) (journal : t) : (Verify_report.t, string) Result.t =
  let total_steps = List.length journal.steps in
  match journal.legacy_pre_track_b_until_step with
  | Some cutoff when cutoff < 0 || cutoff > total_steps ->
    Error
      (sprintf
         "Invalid legacy_pre_track_b_until_step %d (expected 0..%d)"
         cutoff
         total_steps)
  | _ ->
    (match journal.face_down_id_encoding with
     | Some Disjoint_public_ids ->
       (match verify_with_encoding ~check_invariants Disjoint_public_ids journal with
        | Ok _ as ok -> ok
        | Error first_err ->
          (match verify_with_encoding ~check_invariants Disjoint_public_ids_v1 journal with
           | Ok _ as ok -> ok
           | Error _ -> Error first_err))
     | Some Physical_legacy ->
       (match verify_with_encoding ~check_invariants Physical_legacy journal with
        | Ok _ as ok -> ok
        | Error first_err ->
          if Option.is_some journal.legacy_pre_track_b_until_step
          then Error first_err
          else (
            match
              verify_with_encoding
                ~check_invariants
                ~legacy_pre_track_b_until_step:total_steps
                Physical_legacy
                journal
            with
            | Ok _ as ok -> ok
            | Error _ -> Error first_err))
     | Some encoding -> verify_with_encoding ~check_invariants encoding journal
     | None ->
       if journal.public_face_down_ids
       then verify_with_encoding ~check_invariants Disjoint_public_ids_v1 journal
       else (
         (* Unversioned journals may come from pre-#09 physical combat IDs (either with
            current card defs or pre-Track-B historical card defs) OR from the
            intermediate shared next_card_id public-alias allocator. Respect any explicit
            [legacy_pre_track_b_until_step] cutoff and only infer [total_steps] when it is
            absent (Review #11 P1 #1, P2 #5, Review #14 P2 #6). *)
         match verify_with_encoding ~check_invariants Physical_legacy journal with
         | Ok _ as ok -> ok
         | Error first_err ->
           (match verify_with_encoding ~check_invariants Shared_card_allocator journal with
            | Ok _ as ok -> ok
            | Error _ ->
              if Option.is_some journal.legacy_pre_track_b_until_step
              then Error first_err
              else (
                match
                  verify_with_encoding
                    ~check_invariants
                    ~legacy_pre_track_b_until_step:total_steps
                    Physical_legacy
                    journal
                with
                | Ok _ as ok -> ok
                | Error _ -> Error first_err))))
;;

module Loaded_file = struct
  type journal = t

  type t =
    | Journal of journal
    | Legacy_events of Event.t list
end

let save_file path (journal : t) =
  Out_channel.write_all path ~data:(Sexp.to_string_hum (sexp_of_t journal) ^ "\n")
;;

let load_file path : (Loaded_file.t, string) Result.t =
  match Result.try_with (fun () -> Sexp.load_sexp path) with
  | Ok sexp ->
    (match Result.try_with (fun () -> t_of_sexp sexp) with
     | Ok journal -> Ok (Loaded_file.Journal journal)
     | Error journal_exn ->
       (match Result.try_with (fun () -> [%of_sexp: Event.t list] sexp) with
        | Ok events -> Ok (Loaded_file.Legacy_events events)
        | Error legacy_exn ->
          Error
            (sprintf
               "Failed to parse %s as Replay_journal.t (%s) or legacy Event.t list (%s)"
               path
               (Exn.to_string journal_exn)
               (Exn.to_string legacy_exn))))
  | Error sexp_exn ->
    (match Result.try_with (fun () -> Yojson.Safe.from_file path) with
     | Error json_parse_exn ->
       Error
         (sprintf
            "Failed to load replay file %s as Sexp (%s) or Yojson (%s)"
            path
            (Exn.to_string sexp_exn)
            (Exn.to_string json_parse_exn))
     | Ok json ->
       (match Result.try_with (fun () -> t_of_yojson json) with
        | Ok journal -> Ok (Loaded_file.Journal journal)
        | Error json_schema_exn ->
          Error
            (sprintf
               "Failed to decode JSON replay file %s as Replay_journal.t: %s"
               path
               (Exn.to_string json_schema_exn))))
;;
